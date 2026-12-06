// Copyright (c) 2026 Anatoly Ikorsky
//
// Licensed under the Apache License, Version 2.0
// <LICENSE-APACHE or http://www.apache.org/licenses/LICENSE-2.0> or the MIT
// license <LICENSE-MIT or http://opensource.org/licenses/MIT>, at your
// option. All files in the project carrying such notice may not be copied,
// modified, or distributed except according to those terms.

//! `COM_STMT_BULK_EXECUTE` (MariaDB).
//!
//! The command sends an array of parameter rows for a prepared statement. Parameter types are
//! given per column and are shared by all rows of a batch, so all rows must have the same arity
//! and the same [`ColumnType`] per column.

use std::{borrow::Cow, io, mem};

use bytes::BufMut;

use crate::{
    constants::{ColumnType, Command, MariadbBulkIndicator, StmtBulkExecuteFlags, WireType},
    io::ParseBuf,
    misc::{
        raw::{
            Const, RawInt,
            int::{LeU16, LeU32},
            seq::{Seq, Unknown},
        },
        unexpected_buf_eof,
    },
    param::{Param, ParamData, ParamKind, ServerFlavor},
    proto::MySerialize,
    value::Value,
};

use super::stmt_execute::eat_param_value;

define_header!(
    ComStmtBulkExecuteHeader,
    COM_STMT_BULK_EXECUTE,
    InvalidComStmtBulkExecuteHeader
);

/// Errors of bulk execute construction, building and parsing.
#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum BulkExecuteError {
    #[error("bulk execute requires at least one parameter")]
    NoParams,

    #[error("too many parameters per row: {count} > {}", u16::MAX)]
    TooManyParams { count: usize },

    #[error("bulk execute request must contain at least one row")]
    NoRows,

    #[error("row must contain at least one parameter")]
    EmptyRow,

    #[error("row {row}: has {actual} parameters, expected {expected}")]
    RowArity {
        row: usize,
        expected: usize,
        actual: usize,
    },

    #[error("row {row}, parameter {column}: expected {expected:?}, got {actual:?}")]
    CellTypeMismatch {
        row: usize,
        column: usize,
        expected: WireType,
        actual: WireType,
    },

    #[error("row {row}, parameter {column}: field `{field}` is invalid")]
    InvalidParam {
        row: usize,
        column: usize,
        field: &'static str,
    },

    #[error("row {row}, parameter {column}: invalid raw value")]
    InvalidRawValue { row: usize, column: usize },

    #[error("parameter types are required when SEND_TYPES_TO_SERVER is not set")]
    MissingTypes,

    #[error("parameter types count mismatch: expected {expected}, actual {actual}")]
    TypesCountMismatch { expected: usize, actual: usize },

    #[error("unknown bulk execute value indicator {indicator:#04x}")]
    UnknownIndicator { indicator: u8 },

    #[error("max_allowed_packet is too small: needed {needed}, limit {limit}")]
    PacketSizeTooSmall { needed: usize, limit: usize },

    #[error("row does not fit into max_allowed_packet: needed {needed}, limit {limit}")]
    RowTooLarge { needed: usize, limit: usize },
}

/// A single parameter of a bulk execute row.
///
/// The variants correspond to the MariaDB bulk value indicators; the server treats them as
/// follows:
///
/// * [`BulkParam::Value`] — the value is sent inline (indicator `NONE`), or the parameter is
///   `NULL` if the value is [`ParamData::Null`] (indicator
///   `NULL`);
/// * [`BulkParam::Default`] — indicator `DEFAULT`: for `INSERT` and `UPDATE` the server uses the
///   column default; no payload follows;
/// * [`BulkParam::Ignore`] — indicator `IGNORE`: for `INSERT` it behaves like `DEFAULT`; for
///   `UPDATE` the assignment is skipped; no payload follows.
#[derive(Debug, Clone, PartialEq)]
pub enum BulkParam<'a> {
    /// Regular value; the `NONE`/`NULL` indicator is derived from the value.
    Value(Param<'a>),

    /// `DEFAULT` indicator with the kind used for the type array.
    Default(ParamKind),

    /// `IGNORE` indicator with the kind used for the type array.
    Ignore(ParamKind),
}

impl<'a> BulkParam<'a> {
    /// Wraps a regular value.
    pub fn value(param: Param<'a>) -> Self {
        Self::Value(param)
    }

    /// `DEFAULT` indicator for the given kind: no value is sent, the server uses the column
    /// default for `INSERT` and `UPDATE`.
    pub fn default_as(kind: impl Into<ParamKind>) -> Self {
        Self::Default(kind.into())
    }

    /// `IGNORE` indicator for the given kind: no value is sent; for `INSERT` it behaves like
    /// `DEFAULT`, for `UPDATE` the assignment is skipped.
    pub fn ignore_as(kind: impl Into<ParamKind>) -> Self {
        Self::Ignore(kind.into())
    }

    /// Returns the value of a [`BulkParam::Value`] parameter.
    pub fn param(&self) -> Option<&Param<'a>> {
        match self {
            Self::Value(param) => Some(param),
            Self::Default(_) | Self::Ignore(_) => None,
        }
    }

    pub(crate) fn wire_type(&self) -> WireType {
        match self {
            Self::Value(param) => param.wire_type(ServerFlavor::MariaDb),
            Self::Default(kind) | Self::Ignore(kind) => kind.wire_type(ServerFlavor::MariaDb),
        }
    }

    pub(crate) fn indicator(&self) -> MariadbBulkIndicator {
        match self {
            Self::Value(param) if param.data().is_null() => {
                MariadbBulkIndicator::BULK_INDICATOR_NULL
            }
            Self::Value(_) => MariadbBulkIndicator::BULK_INDICATOR_NONE,
            Self::Default(_) => MariadbBulkIndicator::BULK_INDICATOR_DEFAULT,
            Self::Ignore(_) => MariadbBulkIndicator::BULK_INDICATOR_IGNORE,
        }
    }

    pub(crate) fn inline_len(&self, column_type: ColumnType) -> usize {
        match self {
            Self::Value(param) => param.inline_len(column_type),
            Self::Default(_) | Self::Ignore(_) => 0,
        }
    }
}

impl<'a> From<Param<'a>> for BulkParam<'a> {
    fn from(param: Param<'a>) -> Self {
        Self::Value(param)
    }
}

impl<'a> From<&'a Value> for BulkParam<'a> {
    fn from(value: &'a Value) -> Self {
        Self::Value(Param::from(value))
    }
}

impl From<Value> for BulkParam<'static> {
    fn from(value: Value) -> Self {
        Self::Value(Param::from(value))
    }
}

/// A ready-to-send `COM_STMT_BULK_EXECUTE` payload.
///
/// Produced by [`BulkExecuteRequestBuilder`]; rows are already encoded, so this type is only
/// used to bind the statement id and to obtain the command body using
/// [`BulkExecuteRequest::into_body`].
#[derive(Debug, Clone, PartialEq)]
pub struct BulkExecuteRequest {
    body: Vec<u8>,
    flags: StmtBulkExecuteFlags,
    types: Vec<WireType>,
    row_count: usize,
}

impl BulkExecuteRequest {
    pub fn flags(&self) -> StmtBulkExecuteFlags {
        self.flags
    }

    /// Wire types of the columns.
    pub fn types(&self) -> &[WireType] {
        &self.types
    }

    pub fn row_count(&self) -> usize {
        self.row_count
    }

    /// Number of parameters per row.
    pub fn arity(&self) -> usize {
        self.types.len()
    }

    /// Consumes the request and returns the complete command body with the given statement id.
    pub fn into_body(mut self, stmt_id: u32) -> Vec<u8> {
        self.body[1..5].copy_from_slice(&stmt_id.to_le_bytes());
        self.body
    }
}

/// Type information supplied to [`BulkExecuteRequestReader::new`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BulkRequestTypes<'a> {
    /// Use when types are not yet known.
    ///
    /// If `SEND_TYPES_TO_SERVER` is unset, the reader errors
    /// with [`BulkExecuteError::MissingTypes`].
    Unknown { num_params: u16 },

    /// Use when types are known.
    ///
    /// If `SEND_TYPES_TO_SERVER` is set, the types given here are ignored.
    Known(&'a [WireType]),
}

/// Lazy `COM_STMT_BULK_EXECUTE` reader.
#[derive(Debug, Clone, PartialEq)]
pub struct BulkExecuteRequestReader<'a> {
    stmt_id: u32,
    flags: StmtBulkExecuteFlags,
    types: Cow<'a, [WireType]>,
    row_data: &'a [u8],
}

impl<'a> BulkExecuteRequestReader<'a> {
    /// Parses the packet header and returns a new reader.
    ///
    /// Gives no guaranties on the validity of the row section.
    pub fn new(types: BulkRequestTypes<'a>, buf: &mut ParseBuf<'a>) -> io::Result<Self> {
        read_bulk_execute_request(types, buf)
    }

    pub fn stmt_id(&self) -> u32 {
        self.stmt_id
    }

    pub fn flags(&self) -> StmtBulkExecuteFlags {
        self.flags
    }

    /// Wire types of the columns. Types sent in the packet are parsed into a bounded vector;
    /// otherwise this borrows the slice supplied in [`BulkRequestTypes::Known`].
    pub fn types(&self) -> &[WireType] {
        &self.types
    }

    /// Number of parameters per row.
    pub fn arity(&self) -> usize {
        self.types.len()
    }

    /// Encoded row section retained from the original packet.
    pub fn row_data(&self) -> &'a [u8] {
        self.row_data
    }

    /// Iterates through rows.
    ///
    /// Row boundaries are found while scanning the encoded cells. Malformed row data is reported
    /// as an error item, after which the iterator stops.
    pub fn rows(&self) -> BulkExecuteRows<'a, '_> {
        BulkExecuteRows {
            types: &self.types,
            remaining: self.row_data,
            row_index: 0,
            failed: false,
        }
    }
}

/// Iterator over the rows of a [`BulkExecuteRequestReader`].
///
/// This iterator validates the row data.
#[derive(Debug, Clone)]
pub struct BulkExecuteRows<'data, 'types> {
    types: &'types [WireType],
    remaining: &'data [u8],
    row_index: usize,
    failed: bool,
}

impl<'data, 'types> Iterator for BulkExecuteRows<'data, 'types> {
    type Item = io::Result<BulkExecuteRow<'data, 'types>>;

    fn next(&mut self) -> Option<Self::Item> {
        if self.failed || self.remaining.is_empty() {
            return None;
        }

        let row_index = self.row_index;
        let row_bytes = self.remaining;
        let mut buf = ParseBuf(row_bytes);

        for (column, &wire_type) in self.types.iter().enumerate() {
            if let Err(err) = parse_bulk_param(wire_type, &mut buf, row_index, column) {
                self.failed = true;
                return Some(Err(err));
            }
        }

        let consumed = row_bytes.len() - buf.len();
        let (row_data, remaining) = row_bytes.split_at(consumed);
        self.remaining = remaining;
        self.row_index += 1;

        Some(Ok(BulkExecuteRow {
            types: self.types,
            buf: ParseBuf(row_data),
            row_index,
            column: 0,
        }))
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        let max_rows = self.remaining.len().div_ceil(self.types.len());
        (0, Some(max_rows))
    }
}

impl std::iter::FusedIterator for BulkExecuteRows<'_, '_> {}

/// Iterator over the cells of a bulk-execute row.
#[derive(Debug, Clone)]
pub struct BulkExecuteRow<'data, 'types> {
    types: &'types [WireType],
    buf: ParseBuf<'data>,
    row_index: usize,
    column: usize,
}

impl<'data> Iterator for BulkExecuteRow<'data, '_> {
    type Item = BulkParam<'data>;

    fn next(&mut self) -> Option<Self::Item> {
        if self.column == self.types.len() {
            return None;
        }

        let column = self.column;
        self.column += 1;
        Some(
            parse_bulk_param(self.types[column], &mut self.buf, self.row_index, column)
                .expect("BulkExecuteRows validated the row before yielding it"),
        )
    }
}

impl std::iter::FusedIterator for BulkExecuteRow<'_, '_> {}

fn read_bulk_execute_request<'de>(
    type_info: BulkRequestTypes<'de>,
    buf: &mut ParseBuf<'de>,
) -> io::Result<BulkExecuteRequestReader<'de>> {
    let mut sbuf: ParseBuf<'_> = buf.parse(7)?;

    sbuf.parse_unchecked::<ComStmtBulkExecuteHeader>(())?;
    let stmt_id = sbuf.parse_unchecked::<RawInt<LeU32>>(())?.0;
    let flags = sbuf
        .parse_unchecked::<Const<StmtBulkExecuteFlags, LeU16>>(())?
        .0;
    let num_params = match &type_info {
        BulkRequestTypes::Unknown { num_params } => usize::from(*num_params),
        BulkRequestTypes::Known(types) => types.len(),
    };

    if num_params == 0 {
        return Err(bulk_error(BulkExecuteError::NoParams));
    }
    if num_params > usize::from(u16::MAX) {
        return Err(bulk_error(BulkExecuteError::TooManyParams {
            count: num_params,
        }));
    }

    let types = if flags.contains(StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER) {
        let min_types_bytes = num_params.checked_mul(2).ok_or_else(|| {
            io::Error::new(
                io::ErrorKind::InvalidData,
                "the pointer width on your platform is to small to parse this MySql packet ¯\\_(ツ)_/¯",
            )
        })?;
        if buf.len() < min_types_bytes {
            return Err(unexpected_buf_eof());
        }

        Cow::Owned(
            buf.parse::<Seq<WireType, Unknown>>(num_params)?
                .0
                .into_owned(),
        )
    } else {
        match type_info {
            BulkRequestTypes::Known(types) => Cow::Borrowed(types),
            BulkRequestTypes::Unknown { .. } => {
                return Err(bulk_error(BulkExecuteError::MissingTypes));
            }
        }
    };

    if buf.is_empty() {
        return Err(bulk_error(BulkExecuteError::NoRows));
    }
    if buf.len() < num_params {
        return Err(unexpected_buf_eof());
    }

    Ok(BulkExecuteRequestReader {
        stmt_id,
        flags,
        types,
        row_data: buf.eat_all(),
    })
}

fn parse_bulk_param<'de>(
    wire_type: WireType,
    buf: &mut ParseBuf<'de>,
    row: usize,
    column: usize,
) -> io::Result<BulkParam<'de>> {
    let indicator_byte = buf.checked_eat_u8().ok_or_else(unexpected_buf_eof)?;
    let indicator = MariadbBulkIndicator::try_from(indicator_byte).map_err(|_| {
        bulk_error(BulkExecuteError::UnknownIndicator {
            indicator: indicator_byte,
        })
    })?;

    match indicator {
        MariadbBulkIndicator::BULK_INDICATOR_NONE => {
            let raw = eat_param_value(wire_type.column_type(), buf).map_err(|err| {
                if err.kind() == io::ErrorKind::InvalidData {
                    bulk_error(BulkExecuteError::InvalidRawValue { row, column })
                } else {
                    err
                }
            })?;
            Ok(BulkParam::Value(Param::raw(wire_type, raw)))
        }
        MariadbBulkIndicator::BULK_INDICATOR_NULL => {
            Ok(BulkParam::Value(Param::raw_null(wire_type)))
        }
        MariadbBulkIndicator::BULK_INDICATOR_DEFAULT => {
            Ok(BulkParam::Default(ParamKind::Raw(wire_type)))
        }
        MariadbBulkIndicator::BULK_INDICATOR_IGNORE => {
            Ok(BulkParam::Ignore(ParamKind::Raw(wire_type)))
        }
    }
}

fn bulk_error(error: BulkExecuteError) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, error)
}

/// Builder for [`BulkExecuteRequest`].
///
/// Rows are encoded immediately into an internal command buffer. A row that does not fit into
/// `max_allowed_packet` is returned back, so the caller can build the current batch and continue
/// with the returned row.
#[derive(Debug, Clone)]
pub struct BulkExecuteRequestBuilder {
    max_allowed_packet: usize,
    /// Fixed statement arity; `types` remains empty until the first accepted row supplies it.
    num_params: u16,
    flags: StmtBulkExecuteFlags,
    send_types: Option<bool>,
    body: Vec<u8>,
    types: Vec<WireType>,
    row_count: usize,
    types_in_body: bool,
    first_batch: bool,
}

impl BulkExecuteRequestBuilder {
    /// Creates a builder for a statement with the fixed arity `num_params`.
    ///
    /// A zero arity is accepted here but rejected by `add_row` and `build` with
    /// [`BulkExecuteError::NoParams`].
    pub fn new(max_allowed_packet: usize, num_params: u16) -> Self {
        Self {
            max_allowed_packet,
            num_params,
            flags: StmtBulkExecuteFlags::empty(),
            send_types: None,
            body: Self::header(),
            types: Vec::new(),
            row_count: 0,
            types_in_body: false,
            first_batch: true,
        }
    }

    fn header() -> Vec<u8> {
        let mut body = vec![0u8; 7];
        body[0] = Command::COM_STMT_BULK_EXECUTE as u8;
        body
    }

    /// Requests unit results from the server (`SEND_UNIT_RESULTS`).
    ///
    /// Available since MariaDB 11.5.1.
    pub fn with_results(mut self) -> Self {
        self.flags.insert(StmtBulkExecuteFlags::SEND_UNIT_RESULTS);
        self
    }

    /// Forces sending (or not sending) parameter types with a batch.
    ///
    /// By default types are sent with the first batch only: the server remembers them for the
    /// statement.
    ///
    /// The setting participates in the `max_allowed_packet` budget: while types are being sent,
    /// `2 * arity` bytes are reserved for them at `add_row` time. Call this method before adding
    /// rows to the batch (or right after [`BulkExecuteRequestBuilder::build`]). Changing it after
    /// rows were added is allowed, but the budget for those rows was computed with the previous
    /// setting, so the next [`BulkExecuteRequestBuilder::add_row`] or
    /// [`BulkExecuteRequestBuilder::build`] may return
    /// [`BulkExecuteError::PacketSizeTooSmall`] (when types are turned on) or just produce a
    /// smaller packet (when types are turned off).
    pub fn with_types(mut self, with_types: bool) -> Self {
        self.send_types = Some(with_types);
        self
    }

    pub fn has_rows(&self) -> bool {
        self.row_count != 0
    }

    pub fn row_count(&self) -> usize {
        self.row_count
    }

    fn sends_types(&self) -> bool {
        self.send_types.unwrap_or(self.first_batch)
    }

    /// Difference between the type array currently stored in `body` and the one [`Self::build`]
    /// will produce for this batch.
    ///
    /// The array is written into `body` together with the first row of a batch, so the
    /// adjustment is non-zero only before that row and right after [`Self::with_types`] changes
    /// the target layout. In the common case it is zero and the batch size is just `body.len()`.
    fn type_section_adjustment(&self) -> i128 {
        let section = 2 * i128::from(self.num_params);
        match (self.sends_types(), self.types_in_body) {
            (true, false) => section,
            (false, true) => -section,
            _ => 0,
        }
    }

    /// Size of the encoded type array.
    fn types_len(&self) -> usize {
        2 * self.types.len()
    }

    /// Largest command body that may be emitted.
    fn packet_limit(&self) -> usize {
        self.max_allowed_packet.saturating_sub(1)
    }

    /// Writes the type array right after the header of an already encoded batch.
    ///
    /// The encoded rows are shifted to the right to make room. This path is taken only when
    /// [`Self::with_types`] turned the types on after the rows were encoded without them; in the
    /// common case the array is written together with the first row by [`Self::add_row`].
    fn insert_types_after_header(&self, body: &mut Vec<u8>) -> Result<(), BulkExecuteError> {
        let types_len = self.types_len();
        let needed = body.len() as u128 + types_len as u128;
        if needed > self.packet_limit() as u128 {
            return Err(BulkExecuteError::PacketSizeTooSmall {
                needed: needed.min(usize::MAX as u128) as usize,
                limit: self.max_allowed_packet,
            });
        }

        body.reserve(types_len);
        let rows_start = body.len();
        body.resize(rows_start + types_len, 0);
        body.copy_within(7..rows_start, 7 + types_len);
        let mut type_slots = &mut body[7..7 + types_len];
        for &wire_type in &self.types {
            let (slot, rest) = type_slots.split_at_mut(2);
            slot.copy_from_slice(&wire_type.as_bytes());
            type_slots = rest;
        }
        debug_assert!(type_slots.is_empty());

        Ok(())
    }

    /// Adds a row of parameters.
    ///
    /// Returns the row back if adding it would exceed `max_allowed_packet`: build the current
    /// batch and add the returned row to the next one. The row is encoded immediately, so it does
    /// not need to outlive this call.
    ///
    /// Values are validated like in [`StmtExecuteRequestBuilder::add_param`]: out-of-range
    /// temporal fields and time zone offsets that do not fit the wire format are rejected with
    /// [`BulkExecuteError::InvalidParam`].
    ///
    /// Values can be passed directly because [`Param`] implements `Into<BulkParam>`. NULL values
    /// must use the same wire type as other rows of the column, e.g. [`Param::null_as`].
    /// `DEFAULT`/`IGNORE` parameters need a type for the type array; use
    /// [`BulkParam::default_as`] and [`BulkParam::ignore_as`] with a
    /// [`ParamType`](crate::param::ParamType) or an explicit [`ParamKind`].
    pub fn add_row<'p>(
        &mut self,
        params: impl IntoIterator<Item = impl Into<BulkParam<'p>>>,
    ) -> Result<Option<Vec<BulkParam<'p>>>, BulkExecuteError> {
        self.add_row_vec(params.into_iter().map(Into::into).collect())
    }

    /// Non-generic part of [`BulkExecuteRequestBuilder::add_row`].
    fn add_row_vec<'p>(
        &mut self,
        params: Vec<BulkParam<'p>>,
    ) -> Result<Option<Vec<BulkParam<'p>>>, BulkExecuteError> {
        if self.num_params == 0 {
            return Err(BulkExecuteError::NoParams);
        }

        if params.is_empty() {
            return Err(BulkExecuteError::EmptyRow);
        }

        if params.len() != usize::from(self.num_params) {
            return Err(BulkExecuteError::RowArity {
                row: self.row_count,
                expected: usize::from(self.num_params),
                actual: params.len(),
            });
        }

        // Column wire types. They are derived from the row only until the builder learns them;
        // later rows are checked against the stored ones without allocating.
        let derived_types = self.types.is_empty().then(|| {
            params
                .iter()
                .map(|param| param.wire_type())
                .collect::<Vec<_>>()
        });
        let column_types: &[WireType] = match &derived_types {
            Some(types) => types,
            None => &self.types,
        };

        for (column, (param, &expected)) in params.iter().zip(column_types).enumerate() {
            let actual = param.wire_type();
            if actual != expected {
                return Err(BulkExecuteError::CellTypeMismatch {
                    row: self.row_count,
                    column,
                    expected,
                    actual,
                });
            }
        }

        for (column, param) in params.iter().enumerate() {
            let BulkParam::Value(param) = param else {
                continue;
            };
            param
                .validate()
                .map_err(|field| BulkExecuteError::InvalidParam {
                    row: self.row_count,
                    column,
                    field,
                })?;
        }

        for (column, (param, &wire_type)) in params.iter().zip(column_types).enumerate() {
            let BulkParam::Value(value) = param else {
                continue;
            };
            if value.data().is_null() || !value.is_raw() {
                continue;
            }

            let ParamData::Bytes(data) = value.data() else {
                continue;
            };
            let mut raw = ParseBuf(data);
            if eat_param_value(wire_type.column_type(), &mut raw).is_err() || !raw.is_empty() {
                return Err(BulkExecuteError::InvalidRawValue {
                    row: self.row_count,
                    column,
                });
            }
        }

        let sends_types = self.sends_types();

        // Size of the batch as `build` would emit it, before this row: the encoded part plus the
        // type array the target layout adds or drops. Widened beyond `usize` so that the sum
        // cannot overflow on 32-bit targets.
        let fixed_len = self.body.len() as i128 + self.type_section_adjustment();
        debug_assert!(
            fixed_len >= 0,
            "type array accounting is inconsistent with the encoded body"
        );
        let packet_limit = self.packet_limit() as i128;

        if fixed_len > packet_limit {
            return Err(BulkExecuteError::PacketSizeTooSmall {
                needed: usize::try_from(fixed_len).unwrap_or(usize::MAX),
                limit: self.max_allowed_packet,
            });
        }

        let mut packet_len = fixed_len;
        let mut row_exceeds_packet = false;
        for (param, &wire_type) in params.iter().zip(column_types) {
            packet_len =
                packet_len.saturating_add(1 + param.inline_len(wire_type.column_type()) as i128);
            if packet_len > packet_limit {
                row_exceeds_packet = true;
                if self.row_count > 0 {
                    return Ok(Some(params));
                }
            }
        }

        if row_exceeds_packet {
            return Err(BulkExecuteError::RowTooLarge {
                needed: usize::try_from(packet_len).unwrap_or(usize::MAX),
                limit: self.max_allowed_packet,
            });
        }

        // Adopt types when row is accepted.
        if let Some(derived_types) = derived_types {
            self.types = derived_types;
        }

        if self.row_count == 0 {
            self.types_in_body = sends_types;
            if sends_types {
                let types_len = self.types_len();
                self.body.reserve(types_len);
                Seq::<WireType, Unknown>::new(self.types.as_slice()).serialize(&mut self.body);
            }
        }

        for (param, wire_type) in params.iter().zip(&self.types) {
            self.body.put_u8(param.indicator().into());
            if let BulkParam::Value(value) = param
                && !value.data().is_null()
            {
                value.serialize_value(wire_type.column_type(), &mut self.body);
            }
        }

        self.row_count += 1;

        Ok(None)
    }

    /// Builds a batch from the rows added so far.
    ///
    /// The builder can be reused for the next batch of the same statement.
    pub fn build(&mut self) -> Result<BulkExecuteRequest, BulkExecuteError> {
        if self.num_params == 0 {
            return Err(BulkExecuteError::NoParams);
        }
        if self.row_count == 0 {
            return Err(BulkExecuteError::NoRows);
        }

        let sends_types = self.sends_types();
        let mut body = mem::take(&mut self.body);

        if sends_types && !self.types_in_body {
            if let Err(err) = self.insert_types_after_header(&mut body) {
                self.body = body;
                return Err(err);
            }
        } else if !sends_types && self.types_in_body {
            // `types_in_body` means the type array was written right after the header.
            let types_len = self.types_len();
            debug_assert!(body.len() >= 7 + types_len);
            body.drain(7..7 + types_len);
        }

        let mut flags = self.flags;
        if sends_types {
            flags.insert(StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER);
        } else {
            flags.remove(StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER);
        }

        body[0] = Command::COM_STMT_BULK_EXECUTE as u8;
        body[5..7].copy_from_slice(&flags.bits().to_le_bytes());

        let request = BulkExecuteRequest {
            body,
            flags,
            types: self.types.clone(),
            row_count: self.row_count,
        };

        self.body = Self::header();
        self.row_count = 0;
        self.types_in_body = false;
        self.first_batch = false;

        Ok(request)
    }

    /// Convenience wrapper over [`BulkExecuteRequestBuilder::add_row`] and
    /// [`BulkExecuteRequestBuilder::build`] that splits `rows` into requests that fit into
    /// `max_allowed_packet`.
    pub fn build_iter<'s, 'p>(
        &'s mut self,
        rows: impl IntoIterator<Item = impl IntoIterator<Item = impl Into<BulkParam<'p>>>> + 's,
    ) -> impl Iterator<Item = Result<BulkExecuteRequest, BulkExecuteError>> + 's
    where
        'p: 's,
    {
        let mut rows = rows.into_iter();
        let mut stacked: Option<Vec<BulkParam<'p>>> = None;
        let mut done = false;

        std::iter::from_fn(move || {
            if done {
                return None;
            }

            loop {
                let row = match stacked.take() {
                    Some(row) => row,
                    None => match rows.next() {
                        Some(row) => row.into_iter().map(Into::into).collect(),
                        None => {
                            done = true;

                            return if self.has_rows() {
                                Some(self.build())
                            } else {
                                None
                            };
                        }
                    },
                };

                match self.add_row_vec(row) {
                    Ok(None) => continue,
                    Ok(Some(row)) => {
                        stacked = Some(row);
                        return Some(self.build());
                    }
                    Err(err) => {
                        done = true;
                        return Some(Err(err));
                    }
                }
            }
        })
    }
}

#[cfg(test)]
mod tests;

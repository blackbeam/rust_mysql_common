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
    constants::{
        ColumnType, Command, MariadbBulkIndicator, StmtBulkExecuteFlags, StmtExecuteParamFlags,
        WireType,
    },
    io::ParseBuf,
    misc::{
        raw::{
            Const, RawInt,
            int::{LeU16, LeU32},
            seq::{Seq, Unknown},
        },
        unexpected_buf_eof,
    },
    param::{Param, ParamData, ParamKind, ParamType, ServerFlavor},
    proto::MySerialize,
    value::Value,
};

use super::stmt_execute::{eat_param_value, param_value_len};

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

    #[error("parameter {column}: wire type {wire_type:?} is not supported by bulk execute")]
    UnsupportedType { column: usize, wire_type: WireType },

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

    #[error(
        "row {row}, parameter {column}: NULL has no explicit wire type and the column types are \
         not known yet; use `Param::null_as`"
    )]
    NullWithoutType { row: usize, column: usize },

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

    /// `true` for a `NULL` parameter without an explicit wire type.
    ///
    /// Such a parameter borrows the column type from the current binding and therefore cannot
    /// establish the binding itself.
    fn is_untyped_null(&self) -> bool {
        match self {
            Self::Value(param) => param.param_type() == Some(ParamType::Null),
            Self::Default(kind) | Self::Ignore(kind) => *kind == ParamKind::Typed(ParamType::Null),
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
    ///
    /// `stmt_id` must be the id of the statement this request was built for; the request itself
    /// does not store it.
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
    /// If `SEND_TYPES_TO_SERVER` is set, the slice length
    /// is used as `num_params` and the types are ignored.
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
            if let Err(err) = parse_bulk_param_view(wire_type, &mut buf, row_index, column) {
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
    type Item = BulkParamView<'data>;

    fn next(&mut self) -> Option<Self::Item> {
        if self.column == self.types.len() {
            return None;
        }

        let column = self.column;
        self.column += 1;
        Some(
            parse_bulk_param_view(self.types[column], &mut self.buf, self.row_index, column)
                .expect("BulkExecuteRows validated the row boundaries before yielding it"),
        )
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        let remaining = self.types.len() - self.column;
        (remaining, Some(remaining))
    }
}

impl std::iter::ExactSizeIterator for BulkExecuteRow<'_, '_> {}

impl std::iter::FusedIterator for BulkExecuteRow<'_, '_> {}

/// Unchecked cell of a bulk-execute row.
///
/// The reader does not interpret parameter values. Use [`BulkParamView::validate`] to check the
/// value and convert it into a [`BulkParam`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct BulkParamView<'data> {
    indicator: MariadbBulkIndicator,
    wire_type: WireType,
    data: &'data [u8],
    row: usize,
    column: usize,
}

impl<'data> BulkParamView<'data> {
    /// Indicator that tells whether the cell is a value, `NULL`, `DEFAULT` or `IGNORE`.
    pub fn indicator(&self) -> MariadbBulkIndicator {
        self.indicator
    }

    /// Wire type of the cell.
    pub fn wire_type(&self) -> WireType {
        self.wire_type
    }

    /// Raw value bytes; empty for `NULL`, `DEFAULT` and `IGNORE`.
    pub fn data(&self) -> &'data [u8] {
        self.data
    }

    /// Index of the row the cell belongs to.
    pub fn row(&self) -> usize {
        self.row
    }

    /// Index of the column the cell belongs to.
    pub fn column(&self) -> usize {
        self.column
    }

    /// Validates the raw value and returns the corresponding [`BulkParam`].
    ///
    /// Values are written back as is: the check only makes sure that the bytes are a well-formed
    /// value of the cell's wire type.
    pub fn validate(&self) -> io::Result<BulkParam<'data>> {
        match self.indicator {
            MariadbBulkIndicator::BULK_INDICATOR_NONE => {
                let mut buf = ParseBuf(self.data);
                if eat_param_value(self.wire_type.column_type(), &mut buf).is_err()
                    || !buf.is_empty()
                {
                    return Err(bulk_error(BulkExecuteError::InvalidRawValue {
                        row: self.row,
                        column: self.column,
                    }));
                }

                Ok(BulkParam::Value(Param::raw(self.wire_type, self.data)))
            }
            MariadbBulkIndicator::BULK_INDICATOR_NULL => {
                Ok(BulkParam::Value(Param::raw_null(self.wire_type)))
            }
            MariadbBulkIndicator::BULK_INDICATOR_DEFAULT => {
                Ok(BulkParam::Default(ParamKind::Raw(self.wire_type)))
            }
            MariadbBulkIndicator::BULK_INDICATOR_IGNORE => {
                Ok(BulkParam::Ignore(ParamKind::Raw(self.wire_type)))
            }
        }
    }
}

/// Column types accepted by MariaDB in the type array of `COM_STMT_BULK_EXECUTE`.
///
/// Mirrors `parameter_type_sanity_check()` of `sql/sql_prepare.cc`: storage-specific types
/// (`TIMESTAMP2`, `DATETIME2`, `TIME2`) and any type not listed there are rejected by the
/// server.
fn is_bulk_column_type(column_type: ColumnType) -> bool {
    use ColumnType::*;

    matches!(
        column_type,
        MYSQL_TYPE_DECIMAL
            | MYSQL_TYPE_NEWDECIMAL
            | MYSQL_TYPE_TINY
            | MYSQL_TYPE_SHORT
            | MYSQL_TYPE_LONG
            | MYSQL_TYPE_LONGLONG
            | MYSQL_TYPE_INT24
            | MYSQL_TYPE_YEAR
            | MYSQL_TYPE_BIT
            | MYSQL_TYPE_FLOAT
            | MYSQL_TYPE_DOUBLE
            | MYSQL_TYPE_NULL
            | MYSQL_TYPE_VARCHAR
            | MYSQL_TYPE_TINY_BLOB
            | MYSQL_TYPE_MEDIUM_BLOB
            | MYSQL_TYPE_LONG_BLOB
            | MYSQL_TYPE_BLOB
            | MYSQL_TYPE_VAR_STRING
            | MYSQL_TYPE_STRING
            | MYSQL_TYPE_ENUM
            | MYSQL_TYPE_SET
            | MYSQL_TYPE_GEOMETRY
            | MYSQL_TYPE_TIMESTAMP
            | MYSQL_TYPE_DATE
            | MYSQL_TYPE_TIME
            | MYSQL_TYPE_DATETIME
            | MYSQL_TYPE_NEWDATE
    )
}

/// Checks the type array the same way MariaDB does before reading the rows.
///
/// The server validates the whole type array once per command, independently of the value
/// indicators: only the types accepted by [`is_bulk_column_type`] and the `UNSIGNED` flag are
/// allowed.
fn validate_bulk_types(types: &[WireType]) -> io::Result<()> {
    for (column, &wire_type) in types.iter().enumerate() {
        if !is_bulk_column_type(wire_type.column_type())
            || wire_type.flags().bits() & !StmtExecuteParamFlags::UNSIGNED.bits() != 0
        {
            return Err(bulk_error(BulkExecuteError::UnsupportedType {
                column,
                wire_type,
            }));
        }
    }

    Ok(())
}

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

    validate_bulk_types(&types)?;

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

fn parse_bulk_param_view<'de>(
    wire_type: WireType,
    buf: &mut ParseBuf<'de>,
    row: usize,
    column: usize,
) -> io::Result<BulkParamView<'de>> {
    let indicator_byte = buf.checked_eat_u8().ok_or_else(unexpected_buf_eof)?;
    let indicator = MariadbBulkIndicator::try_from(indicator_byte).map_err(|_| {
        bulk_error(BulkExecuteError::UnknownIndicator {
            indicator: indicator_byte,
        })
    })?;

    // The value is not validated: only its size is computed so that the next cell can be found.
    let data = match indicator {
        MariadbBulkIndicator::BULK_INDICATOR_NONE => {
            let len = param_value_len(wire_type.column_type(), buf.0)?;
            buf.checked_eat(len).ok_or_else(unexpected_buf_eof)?
        }
        _ => &[],
    };

    Ok(BulkParamView {
        indicator,
        wire_type,
        data,
        row,
        column,
    })
}

fn bulk_error(error: BulkExecuteError) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, error)
}

/// Builder for [`BulkExecuteRequest`].
///
/// Rows are encoded immediately into an internal command buffer. A row that does not fit into
/// `max_allowed_packet` or changes the type binding is returned back, so the caller can build
/// the current batch and continue with the returned row.
///
/// Rows with the same types should be kept together in the stream: every type change starts
/// a new batch that carries the type array, so grouping rows with equal types is the most
/// efficient way to use the builder.
///
/// # Contract
///
/// The builder is tied to one prepared statement and manages the parameter types of the
/// statement itself. If a batch is not sent or is rejected by the server, or the batches
/// arrive out of order, the type state of the statement is undefined.
///
/// # Errors
///
/// A `NULL` without an explicit type borrows the column type from the current binding and is
/// accepted only while that binding is reused. In a row that establishes a new binding (the
/// first row of the first batch or a row whose other types differ) every `NULL` must use
/// [`Param::null_as`] (or any typed parameter); otherwise
/// [`BulkExecuteError::NullWithoutType`] is returned.
#[derive(Debug, Clone)]
pub struct BulkExecuteRequestBuilder {
    max_allowed_packet: usize,
    /// Fixed statement arity; `types` remains empty until the first accepted row supplies it.
    num_params: u16,
    flags: StmtBulkExecuteFlags,
    body: Vec<u8>,
    /// Current parameter binding; empty until the first accepted row establishes it.
    types: Vec<WireType>,
    row_count: usize,
    /// The type array is part of the body of the current batch.
    types_in_body: bool,
    /// The batch being assembled must carry the type array (`SEND_TYPES_TO_SERVER`).
    send_types: bool,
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
            body: Self::header(),
            types: Vec::new(),
            row_count: 0,
            types_in_body: false,
            send_types: false,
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

    pub fn has_rows(&self) -> bool {
        self.row_count != 0
    }

    pub fn row_count(&self) -> usize {
        self.row_count
    }

    /// Size of the encoded type array.
    fn types_len(&self) -> usize {
        2 * self.types.len()
    }

    /// Largest command body that may be emitted.
    fn packet_limit(&self) -> usize {
        self.max_allowed_packet.saturating_sub(1)
    }

    /// Adds a row of parameters.
    ///
    /// Returns the row back if it does not belong to the current batch: the row would exceed
    /// `max_allowed_packet` (build the current batch and add the row to the next one) or its
    /// parameter types differ from the types of the current batch (the next batch establishes a
    /// new binding and sends the new type array). The row is encoded immediately, so it does not
    /// need to outlive this call.
    ///
    /// Values are validated like in [`StmtExecuteRequestBuilder::add_param`]: out-of-range
    /// temporal fields and time zone offsets that do not fit the wire format are rejected with
    /// [`BulkExecuteError::InvalidParam`].
    ///
    /// Values can be passed directly because [`Param`] implements `Into<BulkParam>`. A `NULL`
    /// without an explicit type ([`Param::null`]) borrows the column type from the current
    /// binding; in a row that establishes a new binding (the first row of the first batch or a
    /// row whose other types differ) use [`Param::null_as`] instead.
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

        let batch_start = self.row_count == 0;
        let mut new_binding: Option<Vec<WireType>> = None;

        if self.types.is_empty() {
            let mut types = Vec::with_capacity(params.len());
            for (column, param) in params.iter().enumerate() {
                if param.is_untyped_null() {
                    return Err(BulkExecuteError::NullWithoutType {
                        row: self.row_count,
                        column,
                    });
                }
                types.push(param.wire_type());
            }
            new_binding = Some(types);
        } else {
            let changed = params.iter().enumerate().any(|(column, param)| {
                !param.is_untyped_null() && param.wire_type() != self.types[column]
            });

            if changed {
                if !batch_start {
                    // The row belongs to the next batch, where it starts a new binding.
                    return Ok(Some(params));
                }

                let mut types = Vec::with_capacity(params.len());
                for (column, param) in params.iter().enumerate() {
                    if param.is_untyped_null() {
                        // The previous binding is replaced, so the column type is unknown.
                        return Err(BulkExecuteError::NullWithoutType {
                            row: self.row_count,
                            column,
                        });
                    }
                    types.push(param.wire_type());
                }
                new_binding = Some(types);
            }
        }

        let column_types: &[WireType] = match &new_binding {
            Some(types) => types,
            None => &self.types,
        };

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
            if param_value_len(wire_type.column_type(), data).ok() != Some(data.len()) {
                return Err(BulkExecuteError::InvalidRawValue {
                    row: self.row_count,
                    column,
                });
            }
        }

        // Size of the batch as `build` would emit it, before this row: the encoded part plus the
        // type array this row adds when it establishes a new binding.
        let fixed_len = self.body.len() as i128
            + if new_binding.is_some() || (self.send_types && !self.types_in_body) {
                2 * i128::from(self.num_params)
            } else {
                0
            };
        let packet_limit = self.packet_limit() as i128;

        if fixed_len > packet_limit {
            return Err(BulkExecuteError::PacketSizeTooSmall {
                needed: usize::try_from(fixed_len).unwrap_or(usize::MAX),
                limit: self.max_allowed_packet,
            });
        }

        // Once a non-empty batch has no room for this row, hand it back immediately so the caller
        // can flush the current batch.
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

        // Adopt the binding when the row is accepted; the type array is written together with
        // the first row of the batch.
        if let Some(types) = new_binding {
            self.types = types;
            self.send_types = true;
            self.types_in_body = false;
        }

        if self.row_count == 0 && self.send_types {
            self.types_in_body = true;
            let types_len = self.types_len();
            self.body.reserve(types_len);
            Seq::<WireType, Unknown>::new(self.types.as_slice()).serialize(&mut self.body);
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
    /// The builder can be reused for the next batch of the same statement. Batches must be sent
    /// in the order they are built and for the same statement; see the contract in the
    /// [`BulkExecuteRequestBuilder`] documentation.
    pub fn build(&mut self) -> Result<BulkExecuteRequest, BulkExecuteError> {
        if self.num_params == 0 {
            return Err(BulkExecuteError::NoParams);
        }
        if self.row_count == 0 {
            return Err(BulkExecuteError::NoRows);
        }

        let mut body = mem::take(&mut self.body);

        let mut flags = self.flags;
        if self.send_types {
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
        self.send_types = false;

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

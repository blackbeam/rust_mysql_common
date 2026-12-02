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

use std::{io, mem};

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
    proto::{MyDeserialize, MySerialize},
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
/// used to bind the statement id and to obtain the command body. Use
/// [`BulkExecuteRequest::into_body`] for that. For a structural representation of the packet
/// (parsing and re-serialization), see [`ComStmtBulkExecute`].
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

/// Structural representation of a `COM_STMT_BULK_EXECUTE` packet.
#[derive(Debug, Clone, PartialEq)]
pub struct ComStmtBulkExecute<'a> {
    __header: ComStmtBulkExecuteHeader,
    stmt_id: u32,
    flags: StmtBulkExecuteFlags,
    types: Vec<WireType>,
    rows: Vec<Vec<BulkParam<'a>>>,
}

impl<'a> ComStmtBulkExecute<'a> {
    /// Builds a command with explicitly given column types and rows.
    ///
    /// Returns an error if the rows cannot be encoded with `types`: empty `types`, empty `rows`,
    /// rows with different arity, cells whose wire type differs from the column type, or raw
    /// values that are not a valid encoding for the column type. `NULL` cells are exempt from
    /// the type check: they are sent with the `NULL` indicator and no value.
    pub fn new(
        stmt_id: u32,
        flags: StmtBulkExecuteFlags,
        types: Vec<WireType>,
        rows: Vec<Vec<BulkParam<'a>>>,
    ) -> Result<Self, BulkExecuteError> {
        Self::validate(&types, &rows)?;

        Ok(Self {
            __header: ComStmtBulkExecuteHeader::new(),
            stmt_id,
            flags,
            types,
            rows,
        })
    }

    fn validate(types: &[WireType], rows: &[Vec<BulkParam<'a>>]) -> Result<(), BulkExecuteError> {
        if types.is_empty() {
            return Err(BulkExecuteError::NoParams);
        }

        if types.len() > usize::from(u16::MAX) {
            return Err(BulkExecuteError::TooManyParams { count: types.len() });
        }

        if rows.is_empty() {
            return Err(BulkExecuteError::NoRows);
        }

        for (row_index, row) in rows.iter().enumerate() {
            if row.len() != types.len() {
                return Err(BulkExecuteError::RowArity {
                    row: row_index,
                    expected: types.len(),
                    actual: row.len(),
                });
            }

            for (column, (param, &wire_type)) in row.iter().zip(types).enumerate() {
                Self::validate_cell(row_index, column, param, wire_type)?;
            }
        }

        Ok(())
    }

    fn validate_cell(
        row: usize,
        column: usize,
        param: &BulkParam<'a>,
        wire_type: WireType,
    ) -> Result<(), BulkExecuteError> {
        let mismatch = |actual| BulkExecuteError::CellTypeMismatch {
            row,
            column,
            expected: wire_type,
            actual,
        };

        match param {
            BulkParam::Value(value) => {
                // NULL has no payload, so its own type does not matter.
                if value.data().is_null() {
                    return Ok(());
                }

                let actual = value.wire_type(ServerFlavor::MariaDb);
                if actual != wire_type {
                    return Err(mismatch(actual));
                }

                if value.is_raw() {
                    let ParamData::Bytes(data) = value.data() else {
                        return Ok(());
                    };

                    let mut buf = ParseBuf(data);
                    if eat_param_value(wire_type.column_type(), &mut buf).is_err()
                        || !buf.is_empty()
                    {
                        return Err(BulkExecuteError::InvalidRawValue { row, column });
                    }
                }

                Ok(())
            }
            BulkParam::Default(kind) | BulkParam::Ignore(kind) => {
                let actual = kind.wire_type(ServerFlavor::MariaDb);
                if actual != wire_type {
                    return Err(mismatch(actual));
                }

                Ok(())
            }
        }
    }

    /// Sets the statement id.
    pub fn set_stmt_id(&mut self, stmt_id: u32) {
        self.stmt_id = stmt_id;
    }

    /// Sets protocol flags.
    pub fn set_flags(&mut self, flags: StmtBulkExecuteFlags) {
        self.flags = flags;
    }

    /// Replaces column types.
    ///
    /// Rows must still match the new types; on error `self` is left unchanged.
    pub fn set_types(&mut self, types: Vec<WireType>) -> Result<(), BulkExecuteError> {
        Self::validate(&types, &self.rows)?;
        self.types = types;

        Ok(())
    }

    /// Replaces rows.
    ///
    /// Rows must match the current column types; on error `self` is left unchanged.
    pub fn set_rows(&mut self, rows: Vec<Vec<BulkParam<'a>>>) -> Result<(), BulkExecuteError> {
        Self::validate(&self.types, &rows)?;
        self.rows = rows;

        Ok(())
    }

    /// Replaces column types and rows atomically.
    ///
    /// On error `self` is left unchanged.
    pub fn set_types_and_rows(
        &mut self,
        types: Vec<WireType>,
        rows: Vec<Vec<BulkParam<'a>>>,
    ) -> Result<(), BulkExecuteError> {
        Self::validate(&types, &rows)?;
        self.types = types;
        self.rows = rows;

        Ok(())
    }

    pub fn stmt_id(&self) -> u32 {
        self.stmt_id
    }

    pub fn flags(&self) -> StmtBulkExecuteFlags {
        self.flags
    }

    /// Wire types of the columns.
    pub fn types(&self) -> &[WireType] {
        &self.types
    }

    pub fn rows(&self) -> &[Vec<BulkParam<'a>>] {
        &self.rows
    }

    pub fn row_count(&self) -> usize {
        self.rows.len()
    }

    /// Number of parameters per row.
    pub fn arity(&self) -> usize {
        self.types.len()
    }

    /// Exact number of bytes that [`MySerialize`] writes.
    pub fn serialized_len(&self) -> usize {
        let mut len = 7;

        if self
            .flags
            .contains(StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER)
        {
            len += 2 * self.types.len();
        }

        for row in &self.rows {
            for (param, wire_type) in row.iter().zip(&self.types) {
                len += 1 + param.inline_len(wire_type.column_type());
            }
        }

        len
    }
}

impl MySerialize for ComStmtBulkExecute<'_> {
    fn serialize(&self, buf: &mut Vec<u8>) {
        buf.reserve(self.serialized_len());
        self.__header.serialize(buf);
        buf.put_u32_le(self.stmt_id);
        buf.put_u16_le(self.flags.bits());

        if self
            .flags
            .contains(StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER)
        {
            Seq::<WireType, Unknown>::new(self.types.as_slice()).serialize(buf);
        }

        for row in &self.rows {
            for (param, wire_type) in row.iter().zip(&self.types) {
                buf.put_u8(param.indicator().into());
                match param {
                    BulkParam::Value(value) if !value.data().is_null() => {
                        value.serialize_value(wire_type.column_type(), buf);
                    }
                    _ => {}
                }
            }
        }
    }
}

/// Context for [`ComStmtBulkExecute`] deserialization.
///
/// The packet does not carry the statement arity, and it omits the parameter types when
/// `SEND_TYPES_TO_SERVER` is not set.
#[derive(Debug, Clone, Copy, Default)]
pub struct ComStmtBulkExecuteCtx<'a> {
    /// Number of parameters per row (the statement arity).
    pub num_params: u16,
    /// Types used when `SEND_TYPES_TO_SERVER` is not set; ignored otherwise.
    pub types: Option<&'a [WireType]>,
}

impl<'a> ComStmtBulkExecuteCtx<'a> {
    pub fn new(num_params: u16) -> Self {
        Self {
            num_params,
            ..Default::default()
        }
    }
}

impl<'de> MyDeserialize<'de> for ComStmtBulkExecute<'de> {
    const SIZE: Option<usize> = None;
    type Ctx = ComStmtBulkExecuteCtx<'de>;

    fn deserialize(ctx: Self::Ctx, buf: &mut ParseBuf<'de>) -> io::Result<Self> {
        let mut sbuf: ParseBuf<'_> = buf.parse(7)?;

        let __header = sbuf.parse_unchecked(())?;
        let stmt_id = sbuf.parse_unchecked::<RawInt<LeU32>>(())?.0;
        let flags = sbuf
            .parse_unchecked::<Const<StmtBulkExecuteFlags, LeU16>>(())?
            .0;

        let num_params = usize::from(ctx.num_params);

        if num_params == 0 {
            return Err(bulk_error(BulkExecuteError::NoParams));
        }

        let types = if flags.contains(StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER) {
            buf.parse::<Seq<WireType, Unknown>>(num_params)?
                .0
                .into_owned()
        } else {
            let types = ctx
                .types
                .ok_or_else(|| bulk_error(BulkExecuteError::MissingTypes))?;

            if types.len() != num_params {
                return Err(bulk_error(BulkExecuteError::TypesCountMismatch {
                    expected: num_params,
                    actual: types.len(),
                }));
            }

            types.to_vec()
        };

        let mut rows = Vec::new();

        while !buf.is_empty() {
            let mut row = Vec::with_capacity(num_params);

            for (column, &wire_type) in types.iter().enumerate() {
                let indicator_byte = buf.checked_eat_u8().ok_or_else(unexpected_buf_eof)?;
                let indicator = MariadbBulkIndicator::try_from(indicator_byte).map_err(|_| {
                    bulk_error(BulkExecuteError::UnknownIndicator {
                        indicator: indicator_byte,
                    })
                })?;

                let param = match indicator {
                    MariadbBulkIndicator::BULK_INDICATOR_NONE => {
                        let raw = eat_param_value(wire_type.column_type(), buf).map_err(|err| {
                            if err.kind() == io::ErrorKind::InvalidData {
                                bulk_error(BulkExecuteError::InvalidRawValue {
                                    row: rows.len(),
                                    column,
                                })
                            } else {
                                err
                            }
                        })?;
                        BulkParam::Value(Param::raw(wire_type, raw))
                    }
                    MariadbBulkIndicator::BULK_INDICATOR_NULL => {
                        BulkParam::Value(Param::raw_null(wire_type))
                    }
                    MariadbBulkIndicator::BULK_INDICATOR_DEFAULT => {
                        BulkParam::Default(ParamKind::Raw(wire_type))
                    }
                    MariadbBulkIndicator::BULK_INDICATOR_IGNORE => {
                        BulkParam::Ignore(ParamKind::Raw(wire_type))
                    }
                };

                row.push(param);
            }

            rows.push(row);
        }

        if rows.is_empty() {
            return Err(bulk_error(BulkExecuteError::NoRows));
        }

        Ok(Self {
            __header,
            stmt_id,
            flags,
            types,
            rows,
        })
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
    flags: StmtBulkExecuteFlags,
    send_types: Option<bool>,
    body: Vec<u8>,
    types: Vec<WireType>,
    row_count: usize,
    types_in_body: bool,
    first_batch: bool,
}

impl BulkExecuteRequestBuilder {
    pub fn new(max_allowed_packet: usize) -> Self {
        Self {
            max_allowed_packet,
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
    /// setting, so the next [`BulkExecuteRequestBuilder::build`] may return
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

    fn types_bytes(&self) -> Vec<u8> {
        let mut bytes = Vec::with_capacity(2 * self.types.len());
        Seq::<WireType, Unknown>::new(self.types.as_slice()).serialize(&mut bytes);
        bytes
    }

    /// Adds a row of parameters.
    ///
    /// Returns the row back if adding it would exceed `max_allowed_packet`: build the current
    /// batch and add the returned row to the next one. The row is encoded immediately, so it does
    /// not need to outlive this call.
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
        if params.is_empty() {
            return Err(BulkExecuteError::EmptyRow);
        }

        if !self.types.is_empty() && self.types.len() != params.len() {
            return Err(BulkExecuteError::RowArity {
                row: self.row_count,
                expected: self.types.len(),
                actual: params.len(),
            });
        }

        let types = params
            .iter()
            .map(|param| param.wire_type())
            .collect::<Vec<_>>();

        for (column, (actual, expected)) in types.iter().zip(&self.types).enumerate() {
            if actual != expected {
                return Err(BulkExecuteError::CellTypeMismatch {
                    row: self.row_count,
                    column,
                    expected: *expected,
                    actual: *actual,
                });
            }
        }

        let sends_types = self.sends_types();
        let target_types_len = if sends_types { 2 * types.len() } else { 0 };
        let current_types_len = if self.types_in_body {
            2 * self.types.len()
        } else {
            0
        };
        let fixed_len = self.body.len() + target_types_len - current_types_len;

        if fixed_len > self.max_allowed_packet {
            return Err(BulkExecuteError::PacketSizeTooSmall {
                needed: fixed_len,
                limit: self.max_allowed_packet,
            });
        }

        let mut row_len = 0;

        for (param, wire_type) in params.iter().zip(&types) {
            row_len += 1 + param.inline_len(wire_type.column_type());
        }

        if fixed_len + row_len > self.max_allowed_packet {
            if self.row_count == 0 {
                return Err(BulkExecuteError::RowTooLarge {
                    needed: fixed_len + row_len,
                    limit: self.max_allowed_packet,
                });
            }

            return Ok(Some(params));
        }

        if self.types.is_empty() {
            self.types = types;
        }

        if self.row_count == 0 {
            // The builder normally sends types with the first batch only. Write them before the
            // first row of the batch, so `build` does not have to move the rows.
            self.types_in_body = sends_types;
            if sends_types {
                let types_bytes = self.types_bytes();
                self.body.extend_from_slice(&types_bytes);
            }
        }

        for (param, wire_type) in params.iter().zip(&self.types) {
            self.body.put_u8(param.indicator().into());
            match param {
                BulkParam::Value(value) if !value.data().is_null() => {
                    value.serialize_value(wire_type.column_type(), &mut self.body);
                }
                _ => {}
            }
        }

        self.row_count += 1;

        Ok(None)
    }

    /// Builds a batch from the rows added so far.
    ///
    /// The builder can be reused for the next batch of the same statement.
    pub fn build(&mut self) -> Result<BulkExecuteRequest, BulkExecuteError> {
        if self.row_count == 0 {
            return Err(BulkExecuteError::NoRows);
        }

        let sends_types = self.sends_types();
        let mut body = mem::take(&mut self.body);

        if sends_types && !self.types_in_body {
            let types_bytes = self.types_bytes();
            let needed = body.len() + types_bytes.len();
            if needed > self.max_allowed_packet {
                self.body = body;
                return Err(BulkExecuteError::PacketSizeTooSmall {
                    needed,
                    limit: self.max_allowed_packet,
                });
            }
            body.splice(7..7, types_bytes);
        } else if !sends_types && self.types_in_body {
            body.drain(7..7 + 2 * self.types.len());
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

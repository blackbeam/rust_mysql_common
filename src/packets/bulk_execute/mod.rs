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
    constants::{
        ColumnType, Command, MariadbBulkIndicator, StmtBulkExecuteFlags, StmtExecuteParamFlags,
    },
    io::ParseBuf,
    misc::{
        raw::{
            Const, RawInt,
            int::{LeU16, LeU32},
        },
        unexpected_buf_eof,
    },
    param::{Param, ParamKind, ServerFlavor},
    proto::{MyDeserialize, MySerialize},
    value::Value,
};

use super::stmt_execute::eat_param_value;

define_header!(
    ComStmtBulkExecuteHeader,
    COM_STMT_BULK_EXECUTE,
    InvalidComStmtBulkExecuteHeader
);

/// Errors of [`BulkExecuteRequestBuilder`].
#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum BulkExecuteError {
    #[error("bulk execute request must contain at least one row")]
    NoRows,

    #[error("row must contain at least one parameter")]
    EmptyRow,

    #[error("mixed row arity: expected {expected}, actual {actual}")]
    MixedArity { expected: usize, actual: usize },

    #[error("parameter {index} type mismatch: expected {expected:?}, actual {actual:?}")]
    TypeMismatch {
        index: usize,
        expected: (ColumnType, StmtExecuteParamFlags),
        actual: (ColumnType, StmtExecuteParamFlags),
    },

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
///   `NULL` if the value is [`ParamData::Null`](crate::param::ParamData::Null) (indicator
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

    pub(crate) fn wire_type(&self) -> (ColumnType, StmtExecuteParamFlags) {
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

/// A batch of rows for `COM_STMT_BULK_EXECUTE`, not yet bound to a statement.
#[derive(Debug, Clone, PartialEq)]
pub struct BulkExecuteRequest<'a> {
    flags: StmtBulkExecuteFlags,
    types: Vec<(ColumnType, StmtExecuteParamFlags)>,
    rows: Vec<Vec<BulkParam<'a>>>,
}

impl<'a> BulkExecuteRequest<'a> {
    pub fn flags(&self) -> StmtBulkExecuteFlags {
        self.flags
    }

    /// Wire types of the columns.
    pub fn types(&self) -> &[(ColumnType, StmtExecuteParamFlags)] {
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
}

/// A fully formed `COM_STMT_BULK_EXECUTE` command.
#[derive(Debug, Clone, PartialEq)]
pub struct ComStmtBulkExecute<'a> {
    __header: ComStmtBulkExecuteHeader,
    stmt_id: u32,
    request: BulkExecuteRequest<'a>,
}

impl<'a> ComStmtBulkExecute<'a> {
    pub fn new(stmt_id: u32, request: BulkExecuteRequest<'a>) -> Self {
        Self {
            __header: ComStmtBulkExecuteHeader::new(),
            stmt_id,
            request,
        }
    }

    pub fn stmt_id(&self) -> u32 {
        self.stmt_id
    }

    pub fn request(&self) -> &BulkExecuteRequest<'a> {
        &self.request
    }

    pub fn into_request(self) -> BulkExecuteRequest<'a> {
        self.request
    }

    /// Exact number of bytes that [`MySerialize`] writes.
    pub fn serialized_len(&self) -> usize {
        let mut len = 7;

        if self
            .request
            .flags
            .contains(StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER)
        {
            len += 2 * self.request.types.len();
        }

        for row in &self.request.rows {
            for (param, (column_type, _)) in row.iter().zip(&self.request.types) {
                len += 1 + param.inline_len(*column_type);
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
        buf.put_u16_le(self.request.flags.bits());

        if self
            .request
            .flags
            .contains(StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER)
        {
            for (column_type, flags) in &self.request.types {
                buf.put_u8(*column_type as u8);
                buf.put_u8(flags.bits());
            }
        }

        for row in &self.request.rows {
            for (param, (column_type, _)) in row.iter().zip(&self.request.types) {
                buf.put_u8(param.indicator().into());
                match param {
                    BulkParam::Value(value) if !value.data().is_null() => {
                        value.serialize_value(*column_type, buf);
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
    pub types: Option<&'a [(ColumnType, StmtExecuteParamFlags)]>,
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

        Ok(Self {
            __header: sbuf.parse_unchecked(())?,
            stmt_id: sbuf.parse_unchecked::<RawInt<LeU32>>(())?.0,
            request: deserialize_request(
                ctx,
                sbuf.parse_unchecked::<Const<StmtBulkExecuteFlags, LeU16>>(())?
                    .0,
                buf,
            )?,
        })
    }
}

fn deserialize_request<'de>(
    ctx: ComStmtBulkExecuteCtx<'_>,
    flags: StmtBulkExecuteFlags,
    buf: &mut ParseBuf<'de>,
) -> io::Result<BulkExecuteRequest<'de>> {
    let num_params = usize::from(ctx.num_params);

    if num_params == 0 {
        return Err(invalid_data("statement has no parameters"));
    }

    let types = if flags.contains(StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER) {
        let mut types_buf = buf
            .checked_eat_buf(num_params * 2)
            .ok_or_else(unexpected_buf_eof)?;
        let mut types = Vec::with_capacity(num_params);

        for _ in 0..num_params {
            let column_type = ColumnType::try_from(types_buf.eat_u8())
                .map_err(|err| io::Error::new(io::ErrorKind::InvalidData, err))?;
            let param_flags = StmtExecuteParamFlags::from_bits_retain(types_buf.eat_u8());
            types.push((column_type, param_flags));
        }

        types
    } else {
        let types = ctx.types.ok_or_else(|| {
            invalid_data("parameter types are required when SEND_TYPES_TO_SERVER is not set")
        })?;

        if types.len() != num_params {
            return Err(invalid_data("parameter types count mismatch"));
        }

        types.to_vec()
    };

    let mut rows = Vec::new();

    while !buf.is_empty() {
        let mut row = Vec::with_capacity(num_params);

        for &(column_type, param_flags) in &types {
            let indicator = MariadbBulkIndicator::try_from(
                buf.checked_eat_u8().ok_or_else(unexpected_buf_eof)?,
            )
            .map_err(|err| io::Error::new(io::ErrorKind::InvalidData, err))?;

            let param = match indicator {
                MariadbBulkIndicator::BULK_INDICATOR_NONE => BulkParam::Value(Param::raw(
                    column_type,
                    param_flags,
                    eat_param_value(column_type, buf)?,
                )),
                MariadbBulkIndicator::BULK_INDICATOR_NULL => {
                    BulkParam::Value(Param::raw_null(column_type, param_flags))
                }
                MariadbBulkIndicator::BULK_INDICATOR_DEFAULT => {
                    BulkParam::Default(ParamKind::Raw {
                        column_type,
                        flags: param_flags,
                    })
                }
                MariadbBulkIndicator::BULK_INDICATOR_IGNORE => BulkParam::Ignore(ParamKind::Raw {
                    column_type,
                    flags: param_flags,
                }),
            };

            row.push(param);
        }

        rows.push(row);
    }

    if rows.is_empty() {
        return Err(invalid_data("bulk execute packet contains no rows"));
    }

    Ok(BulkExecuteRequest { flags, types, rows })
}

fn invalid_data(message: &'static str) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, message)
}

/// Builder for [`BulkExecuteRequest`].
///
/// Rows are added with [`BulkExecuteRequestBuilder::add_row`]. A row that does not fit into
/// `max_allowed_packet` is returned back, so the caller can build the current batch and continue
/// with the returned row.
#[derive(Debug, Clone)]
pub struct BulkExecuteRequestBuilder<'a> {
    max_allowed_packet: usize,
    flags: StmtBulkExecuteFlags,
    send_types: Option<bool>,
    rows: Vec<Vec<BulkParam<'a>>>,
    arity: Option<usize>,
    types: Vec<(ColumnType, StmtExecuteParamFlags)>,
    payload_len: usize,
    first_batch: bool,
}

impl<'a> BulkExecuteRequestBuilder<'a> {
    pub fn new(max_allowed_packet: usize) -> Self {
        Self {
            max_allowed_packet,
            flags: StmtBulkExecuteFlags::empty(),
            send_types: None,
            rows: Vec::new(),
            arity: None,
            types: Vec::new(),
            payload_len: 0,
            first_batch: true,
        }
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
    pub fn with_types(mut self, with_types: bool) -> Self {
        self.send_types = Some(with_types);
        self
    }

    pub fn has_rows(&self) -> bool {
        !self.rows.is_empty()
    }

    pub fn row_count(&self) -> usize {
        self.rows.len()
    }

    fn sends_types(&self) -> bool {
        self.send_types.unwrap_or(self.first_batch)
    }

    /// Adds a row of parameters.
    ///
    /// Returns the row back if adding it would exceed `max_allowed_packet`: build the current
    /// batch and add the returned row to the next one.
    ///
    /// Values can be passed directly because [`Param`] implements `Into<BulkParam>`. NULL values
    /// must use the same wire type as other rows of the column, e.g. [`Param::null_as`].
    /// `DEFAULT`/`IGNORE` parameters need a type for the type array; use
    /// [`BulkParam::default_as`] and [`BulkParam::ignore_as`] with a
    /// [`ParamType`](crate::param::ParamType) or an explicit [`ParamKind`].
    pub fn add_row(
        &mut self,
        params: impl IntoIterator<Item = impl Into<BulkParam<'a>>>,
    ) -> Result<Option<Vec<BulkParam<'a>>>, BulkExecuteError> {
        self.add_row_vec(params.into_iter().map(Into::into).collect())
    }

    /// Non-generic part of [`BulkExecuteRequestBuilder::add_row`].
    fn add_row_vec(
        &mut self,
        params: Vec<BulkParam<'a>>,
    ) -> Result<Option<Vec<BulkParam<'a>>>, BulkExecuteError> {
        if params.is_empty() {
            return Err(BulkExecuteError::EmptyRow);
        }

        if let Some(arity) = self.arity.filter(|arity| *arity != params.len()) {
            return Err(BulkExecuteError::MixedArity {
                expected: arity,
                actual: params.len(),
            });
        }

        let types = params
            .iter()
            .map(|param| param.wire_type())
            .collect::<Vec<_>>();

        for (index, (actual, expected)) in types.iter().zip(&self.types).enumerate() {
            if actual != expected {
                return Err(BulkExecuteError::TypeMismatch {
                    index,
                    expected: *expected,
                    actual: *actual,
                });
            }
        }

        let fixed_len = 7 + if self.sends_types() {
            2 * types.len()
        } else {
            0
        };

        if fixed_len > self.max_allowed_packet {
            return Err(BulkExecuteError::PacketSizeTooSmall {
                needed: fixed_len,
                limit: self.max_allowed_packet,
            });
        }

        let mut row_len = 0;

        for (param, (column_type, _)) in params.iter().zip(&types) {
            row_len += 1 + param.inline_len(*column_type);
        }

        if fixed_len + self.payload_len + row_len > self.max_allowed_packet {
            if self.rows.is_empty() {
                return Err(BulkExecuteError::RowTooLarge {
                    needed: fixed_len + row_len,
                    limit: self.max_allowed_packet,
                });
            }

            return Ok(Some(params));
        }

        if self.arity.is_none() {
            self.arity = Some(params.len());
        }

        if self.types.is_empty() {
            self.types = types;
        }

        self.rows.push(params);
        self.payload_len += row_len;

        Ok(None)
    }

    /// Builds a batch from the rows added so far.
    ///
    /// The builder can be reused for the next batch of the same statement.
    pub fn build(&mut self) -> Result<BulkExecuteRequest<'a>, BulkExecuteError> {
        if self.rows.is_empty() {
            return Err(BulkExecuteError::NoRows);
        }

        let mut flags = self.flags;

        if self.sends_types() {
            flags.insert(StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER);
        }

        let request = BulkExecuteRequest {
            flags,
            types: self.types.clone(),
            rows: mem::take(&mut self.rows),
        };

        self.payload_len = 0;
        self.first_batch = false;

        Ok(request)
    }

    /// Convenience wrapper over [`BulkExecuteRequestBuilder::add_row`] and
    /// [`BulkExecuteRequestBuilder::build`] that splits `rows` into requests that fit into
    /// `max_allowed_packet`.
    pub fn build_iter<'s>(
        &'s mut self,
        rows: impl IntoIterator<Item = impl IntoIterator<Item = impl Into<BulkParam<'a>>>> + 's,
    ) -> impl Iterator<Item = Result<BulkExecuteRequest<'a>, BulkExecuteError>> + 's {
        let mut rows = rows.into_iter();
        let mut stacked: Option<Vec<BulkParam<'a>>> = None;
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

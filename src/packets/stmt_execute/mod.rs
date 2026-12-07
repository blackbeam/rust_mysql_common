// Copyright (c) 2026 Anatoly Ikorsky
//
// Licensed under the Apache License, Version 2.0
// <LICENSE-APACHE or http://www.apache.org/licenses/LICENSE-2.0> or the MIT
// license <LICENSE-MIT or http://opensource.org/licenses/MIT>, at your
// option. All files in the project carrying such notice may not be copied,
// modified, or distributed except according to those terms.

use std::{borrow::Cow, io};

use bytes::BufMut;

use crate::{
    constants::{ColumnType, Command, CursorType, MAX_PAYLOAD_LEN, WireType},
    io::ParseBuf,
    misc::{
        raw::{
            Const, RawInt,
            int::LeU32,
            seq::{Seq, Unknown},
        },
        unexpected_buf_eof,
    },
    packets::ComStmtSendLongData,
    param::{Param, ParamData, ParamError, ParamType, ServerFlavor},
    proto::{MyDeserialize, MySerialize},
    value::Value,
};

mod tests;

/// A single parameter of a prepared statement.
///
/// A [`Param`] together with the long data policy.
#[derive(Debug, Clone, PartialEq)]
pub struct StmtParam<'a> {
    param: Param<'a>,
    long_data: LongDataMode,
}

/// Long data policy of a single parameter.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum LongDataMode {
    /// Inline if it fits into the packet budget; otherwise `COM_STMT_SEND_LONG_DATA`.
    #[default]
    Auto,
    /// Always use `COM_STMT_SEND_LONG_DATA`.
    Always,
    /// Inline only; fails if the parameter does not fit.
    Never,
    /// Data was already sent by the user via `COM_STMT_SEND_LONG_DATA`.
    ///
    /// The driver sends no chunks and excludes the value from the inline section.
    External,
}

/// Errors of [`StmtExecuteRequestBuilder::build`].
#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum StmtExecuteError {
    #[error("too many parameters: {count} > {}", u16::MAX)]
    TooManyParams { count: usize },

    #[error("max_allowed_packet is too small: {value}")]
    PacketSizeTooSmall { value: usize },

    #[error("parameters payload is too large: needed {needed}, limit {limit}")]
    PayloadTooLarge { needed: usize, limit: usize },

    #[error("parameter {index}: type {ty:?} does not support long data")]
    LongDataNotSupported { index: usize, ty: ParamType },

    #[error("parameter {index}: NULL cannot be sent as long data")]
    NullWithLongData { index: usize },

    #[error("parameter {index}: raw parameters cannot use long data")]
    RawWithLongData { index: usize },

    #[error("parameter {index}: External long data parameters must not carry a value")]
    ExternalWithData { index: usize },

    #[error("parameter {index}: field `{field}` is invalid")]
    InvalidParam { index: usize, field: &'static str },

    #[error(transparent)]
    Metadata(#[from] StmtExecuteMetadataError),
}

/// Errors of [`StmtExecuteRequestBuilder::reuse_types`] and
/// [`StmtExecuteRequestBuilder::reuse_types_unchecked`].
#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum StmtExecuteMetadataError {
    #[error("parameter count mismatch: expected {expected}, actual {actual}")]
    ParamCountMismatch { expected: usize, actual: usize },

    #[error("parameter {index} type mismatch")]
    TypeMismatch {
        index: usize,
        expected: WireType,
        actual: WireType,
    },
}

impl<'a> StmtParam<'a> {
    /// SQL `NULL`; the wire type is `MYSQL_TYPE_NULL`.
    pub fn null() -> Self {
        Self::new(Param::null())
    }

    /// SQL `NULL` with an explicit wire type.
    ///
    /// The server ignores the type of a `NULL` parameter, but `NEW_PARAMS_BOUND = 0` reuses the
    /// type from the previous execute. Use this method when a nullable column must keep stable
    /// metadata across a stream (for example, `null_as(ParamType::VarString)`).
    pub fn null_as(ty: ParamType) -> Self {
        Self::new(Param::null_as(ty))
    }

    /// String in the connection encoding (`MYSQL_TYPE_VAR_STRING`).
    pub fn bytes(value: impl Into<Cow<'a, [u8]>>) -> Self {
        Self::new(Param::bytes(value))
    }

    /// Binary data (`MYSQL_TYPE_BLOB`, binary collation).
    pub fn blob(value: impl Into<Cow<'a, [u8]>>) -> Self {
        Self::new(Param::blob(value))
    }

    /// JSON value; `MYSQL_TYPE_JSON` on MySQL, `MYSQL_TYPE_VAR_STRING` on MariaDB.
    pub fn json(value: impl Into<Cow<'a, [u8]>>) -> Self {
        Self::new(Param::json(value))
    }

    /// Signed integer; `LONGLONG` by default.
    pub fn int(value: i64) -> Self {
        Self::new(Param::int(value))
    }

    /// Unsigned integer; `LONGLONG` with the `UNSIGNED` flag by default.
    pub fn uint(value: u64) -> Self {
        Self::new(Param::uint(value))
    }

    pub fn float(value: f32) -> Self {
        Self::new(Param::float(value))
    }

    pub fn double(value: f64) -> Self {
        Self::new(Param::double(value))
    }

    /// Decimal value as a string (`MYSQL_TYPE_NEWDECIMAL`).
    pub fn decimal(value: impl Into<Cow<'a, [u8]>>) -> Self {
        Self::new(Param::decimal(value))
    }

    pub fn date(year: u16, month: u8, day: u8) -> Self {
        Self::new(Param::date(year, month, day))
    }

    #[allow(clippy::too_many_arguments)]
    pub fn datetime(
        year: u16,
        month: u8,
        day: u8,
        hour: u8,
        minute: u8,
        second: u8,
        micros: u32,
    ) -> Self {
        Self::new(Param::datetime(
            year, month, day, hour, minute, second, micros,
        ))
    }

    #[allow(clippy::too_many_arguments)]
    pub fn time(
        negative: bool,
        days: u32,
        hours: u8,
        minutes: u8,
        seconds: u8,
        micros: u32,
    ) -> Self {
        Self::new(Param::time(negative, days, hours, minutes, seconds, micros))
    }

    /// Wraps a parameter with the default long data policy ([`LongDataMode::Auto`]).
    pub fn new(param: Param<'a>) -> Self {
        Self {
            param,
            long_data: LongDataMode::Auto,
        }
    }

    /// Returns the underlying [`Param`].
    pub fn param(&self) -> &Param<'a> {
        &self.param
    }

    /// Consumes the parameter and returns its [`Param`].
    pub fn into_param(self) -> Param<'a> {
        self.param
    }

    /// Sets the long data policy.
    ///
    /// [`LongDataMode::External`] is only valid for parameters that carry no value; use
    /// [`StmtParam::external_long_data`] to create such a parameter. Calling this method with
    /// `External` on a parameter that has a value makes [`StmtExecuteRequestBuilder::build`]
    /// fail with [`StmtExecuteError::ExternalWithData`], because the value would otherwise be
    /// silently omitted both from the inline section and from the generated chunks.
    pub fn long_data(mut self, mode: LongDataMode) -> Self {
        self.long_data = mode;
        self
    }

    /// Marks the parameter as already sent via `COM_STMT_SEND_LONG_DATA`.
    ///
    /// The parameter carries no value; [`StmtExecuteParams::long_data`] emits no chunks for it,
    /// and [`StmtExecuteParams`] excludes it from the inline section. The user must send the data
    /// before execute.
    pub fn external_long_data(ty: ParamType) -> Self {
        Self {
            param: Param::empty(ty),
            long_data: LongDataMode::External,
        }
    }

    /// Escape hatch: the bytes are written to the values section as is.
    ///
    /// `value` must already be encoded exactly as the server expects for `wire_type`,
    /// including the length prefix for strings and temporal types. Long data is not supported
    /// for raw parameters: a chunk boundary would be ambiguous.
    pub fn raw(wire_type: WireType, value: impl Into<Cow<'a, [u8]>>) -> Self {
        Self::new(Param::raw(wire_type, value))
    }

    /// Changes the logical type, checking compatibility and the value range.
    ///
    /// The long data policy is preserved.
    pub fn as_type(self, ty: ParamType) -> Result<Self, ParamError> {
        Ok(Self {
            param: self.param.as_type(ty)?,
            long_data: self.long_data,
        })
    }

    /// Returns the parameter data.
    ///
    /// Parameters created by [`StmtParam::external_long_data`] carry no data and return an empty
    /// `Bytes` variant.
    pub fn data(&self) -> &ParamData<'a> {
        self.param.data()
    }

    /// Returns the logical type, or `None` for a raw parameter.
    pub fn param_type(&self) -> Option<ParamType> {
        self.param.param_type()
    }

    pub fn long_data_policy(&self) -> LongDataMode {
        self.long_data
    }

    /// Converts the parameter into a [`Value`].
    ///
    /// A parameter whose value was sent with `COM_STMT_SEND_LONG_DATA`
    /// ([`LongDataMode::External`]) carries no value and yields an error.
    pub fn value(&self) -> io::Result<Value> {
        if self.long_data == LongDataMode::External {
            return Err(io::Error::new(
                io::ErrorKind::InvalidInput,
                "parameter value was sent as long data",
            ));
        }

        self.param.value()
    }

    pub(crate) fn is_raw(&self) -> bool {
        self.param.is_raw()
    }

    pub(crate) fn wire_type(&self, flavor: ServerFlavor) -> WireType {
        self.param.wire_type(flavor)
    }

    pub(crate) fn inline_len(&self, column_type: ColumnType) -> usize {
        self.param.inline_len(column_type)
    }

    pub(crate) fn validate(&self, index: usize) -> Result<(), StmtExecuteError> {
        self.param
            .validate()
            .map_err(|field| StmtExecuteError::InvalidParam { index, field })
    }

    pub(crate) fn serialize_value(&self, column_type: ColumnType, buf: &mut Vec<u8>) {
        self.param.serialize_value(column_type, buf)
    }
}

impl<'a> From<&'a Value> for StmtParam<'a> {
    fn from(value: &'a Value) -> Self {
        Self::new(Param::from(value))
    }
}

impl From<Value> for StmtParam<'static> {
    fn from(value: Value) -> Self {
        Self::new(Param::from(value))
    }
}

/// Validated parameter section of `COM_STMT_EXECUTE`.
///
/// Contains the null bitmap, the type array, inline values and long data decisions. Can only be
/// constructed by [`StmtExecuteRequestBuilder`].
#[derive(Debug, Clone, PartialEq)]
pub struct StmtExecuteParams<'a> {
    bitmap: Vec<u8>,
    types: Vec<WireType>,
    params: Vec<StmtParam<'a>>,
    long_data: Vec<bool>,
    new_params_bound: bool,
    chunk_size: usize,
    /// Total length of the inline values.
    inline_len: usize,
}

impl<'a> StmtExecuteParams<'a> {
    pub fn len(&self) -> usize {
        self.params.len()
    }

    pub fn is_empty(&self) -> bool {
        self.params.is_empty()
    }

    pub fn is_null(&self, index: usize) -> bool {
        let offset = index;
        self.bitmap[offset / 8] & (1 << (offset % 8)) != 0
    }

    pub fn is_long_data(&self, index: usize) -> bool {
        self.long_data[index]
    }

    /// Client-side null bitmap (offset 0).
    pub fn bitmap(&self) -> &[u8] {
        &self.bitmap
    }

    /// Whether `MySerialize` will write the type array.
    pub fn new_params_bound(&self) -> bool {
        self.new_params_bound
    }

    /// Whether the parameter at `index` is marked [`LongDataMode::External`].
    ///
    /// Unlike [`StmtExecuteParams::is_long_data`], this returns `true` only for parameters
    /// whose data was sent by the user, not for `Auto`/`Always` ones.
    ///
    /// # Panic
    ///
    /// Panics if `index` is out of bounds.
    pub fn is_external_long_data(&self, index: usize) -> bool {
        self.params[index].long_data_policy() == LongDataMode::External
    }

    /// Indices of parameters marked [`LongDataMode::External`].
    pub fn external_long_data_params(&self) -> impl Iterator<Item = u16> + '_ {
        self.params.iter().enumerate().filter_map(|(index, param)| {
            (param.long_data_policy() == LongDataMode::External).then_some(index as u16)
        })
    }

    /// Exact number of bytes that [`MySerialize`] writes for the params section.
    ///
    /// The `COM_STMT_EXECUTE` header is not included.
    pub fn serialized_len(&self) -> usize {
        if self.params.is_empty() {
            return 0;
        }

        let mut len = self.bitmap.len() + 1 + self.inline_len;
        if self.new_params_bound {
            len += 2 * self.types.len();
        }
        len
    }

    /// Wire type of the parameter at `index`, or `None` if it is out of bounds.
    pub fn wire_type(&self, index: usize) -> Option<WireType> {
        self.types.get(index).copied()
    }

    /// Wire types of the parameters.
    pub fn types(&self) -> &[WireType] {
        &self.types
    }

    /// Returns the parameter at `index`, or `None` if it is out of bounds.
    pub fn param(&self, index: usize) -> Option<&StmtParam<'a>> {
        self.params.get(index)
    }

    /// Converts all parameters into [`Value`]s.
    ///
    /// See [`StmtParam::value`]: parameters whose values were sent with
    /// `COM_STMT_SEND_LONG_DATA` yield an error.
    pub fn values(&self) -> io::Result<Vec<Value>> {
        self.params.iter().map(StmtParam::value).collect()
    }

    /// Iterator over `COM_STMT_SEND_LONG_DATA` packets.
    ///
    /// The iterator is lazy and allocates nothing: it scans parameters on demand and borrows
    /// chunk bytes from the request. Packets are yielded in parameter order, chunks in payload
    /// order.
    ///
    /// An empty value yields one empty chunk: the server has to enter the `LONG_DATA_VALUE` state
    /// even for an empty value. [`LongDataMode::External`] parameters produce no chunks.
    ///
    /// This is the low-level primitive: `stmt_id` is supplied by the caller. Normal use goes
    /// through [`ComStmtExecute::long_data`], which takes the id from the command.
    pub fn long_data(&self, stmt_id: u32) -> impl Iterator<Item = ComStmtSendLongData<'_>> + '_ {
        LongDataIter {
            params: self,
            stmt_id,
            index: 0,
            offset: 0,
        }
    }
}

/// Lazy [`StmtExecuteParams::long_data`] iterator.
struct LongDataIter<'p, 'a> {
    params: &'p StmtExecuteParams<'a>,
    stmt_id: u32,
    /// Parameter being emitted.
    index: usize,
    /// Offset of the next chunk inside the current parameter; `1` marks the empty chunk as sent.
    offset: usize,
}

impl<'p, 'a> Iterator for LongDataIter<'p, 'a> {
    type Item = ComStmtSendLongData<'p>;

    fn next(&mut self) -> Option<Self::Item> {
        while self.index < self.params.params.len() {
            let param = &self.params.params[self.index];
            let index = self.index;

            if !self.params.long_data[index] || param.long_data_policy() == LongDataMode::External {
                self.index += 1;
                self.offset = 0;
                continue;
            }

            let data = match param.data() {
                ParamData::Bytes(data) => data.as_ref(),
                _ => {
                    self.index += 1;
                    self.offset = 0;
                    continue;
                }
            };

            if data.is_empty() {
                if self.offset == 0 {
                    self.offset = 1;
                    return Some(ComStmtSendLongData::new(
                        self.stmt_id,
                        index as u16,
                        &[][..],
                    ));
                }
                self.index += 1;
                self.offset = 0;
                continue;
            }

            if self.offset < data.len() {
                let end = (self.offset + self.params.chunk_size).min(data.len());
                let chunk = &data[self.offset..end];
                self.offset = end;
                return Some(ComStmtSendLongData::new(self.stmt_id, index as u16, chunk));
            }

            self.index += 1;
            self.offset = 0;
        }

        None
    }
}

impl MySerialize for StmtExecuteParams<'_> {
    fn serialize(&self, buf: &mut Vec<u8>) {
        if self.params.is_empty() {
            return;
        }

        buf.reserve(self.serialized_len());

        buf.put_slice(&self.bitmap);
        buf.put_u8(u8::from(self.new_params_bound));

        if self.new_params_bound {
            Seq::<WireType, Unknown>::new(self.types.as_slice()).serialize(buf);
        }

        for (index, param) in self.params.iter().enumerate() {
            if self.is_null(index) || self.long_data[index] {
                continue;
            }
            param.serialize_value(self.types[index].column_type(), buf);
        }
    }
}

/// Snapshot of parameter types for a safe `NEW_PARAMS_BOUND = 0`.
///
/// The snapshot is client-side: it proves nothing about the types the server stored for a
/// statement. Reuse is only valid after a successful execute of the target statement with these
/// types.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ParamsMetadata {
    types: Vec<WireType>,
}

impl ParamsMetadata {
    /// Wire types and flags captured from a request.
    pub fn types(&self) -> &[WireType] {
        &self.types
    }

    pub fn len(&self) -> usize {
        self.types.len()
    }

    pub fn is_empty(&self) -> bool {
        self.types.is_empty()
    }
}

/// A ready-to-send `COM_STMT_EXECUTE` packet.
#[derive(Debug, Clone, PartialEq)]
pub struct StmtExecuteRequest {
    body: Vec<u8>,
    metadata: ParamsMetadata,
    long_data: Vec<u16>,
}

impl StmtExecuteRequest {
    /// Complete command body (including the command byte and `stmt_id`).
    pub fn body(&self) -> &[u8] {
        &self.body
    }

    /// Consumes the request and returns the complete command body.
    pub fn into_body(self) -> Vec<u8> {
        self.body
    }

    /// Parameter types captured while building.
    pub fn metadata(&self) -> &ParamsMetadata {
        &self.metadata
    }

    /// Parameters sent through `COM_STMT_SEND_LONG_DATA`.
    ///
    /// This is a declaration made by the builder,
    /// this does not mean the caller actually sent the chunks.
    pub fn long_data_params(&self) -> &[u16] {
        &self.long_data
    }
}

define_header!(
    ComStmtExecuteHeader,
    COM_STMT_EXECUTE,
    InvalidComStmtExecuteHeader
);

/// Structural representation of a `COM_STMT_EXECUTE` packet.
#[derive(Debug, Clone, PartialEq)]
pub struct ComStmtExecute<'a> {
    __header: ComStmtExecuteHeader,
    stmt_id: u32,
    flags: CursorType,
    iteration_count: u32,
    params: StmtExecuteParams<'a>,
}

impl<'a> ComStmtExecute<'a> {
    pub fn new(
        stmt_id: u32,
        flags: CursorType,
        iteration_count: u32,
        params: StmtExecuteParams<'a>,
    ) -> Self {
        Self {
            __header: ComStmtExecuteHeader::new(),
            stmt_id,
            flags,
            iteration_count,
            params,
        }
    }

    pub fn stmt_id(&self) -> u32 {
        self.stmt_id
    }

    pub fn flags(&self) -> CursorType {
        self.flags
    }

    pub fn iteration_count(&self) -> u32 {
        self.iteration_count
    }

    pub fn params(&self) -> &StmtExecuteParams<'a> {
        &self.params
    }

    /// Exact number of bytes that [`MySerialize`] writes, including the command byte.
    pub fn serialized_len(&self) -> usize {
        10 + self.params.serialized_len()
    }
}

impl MySerialize for ComStmtExecute<'_> {
    fn serialize(&self, buf: &mut Vec<u8>) {
        buf.reserve(self.serialized_len());
        self.__header.serialize(buf);
        buf.put_u32_le(self.stmt_id);
        buf.put_u8(self.flags.bits());
        buf.put_u32_le(self.iteration_count);
        self.params.serialize(buf);
    }
}

/// Context for [`ComStmtExecute`] deserialization.
///
/// A `COM_STMT_EXECUTE` packet does not carry the parameter count, omits the parameter types
/// when `NEW_PARAMS_BOUND = 0`, and omits values of the parameters that were sent with
/// `COM_STMT_SEND_LONG_DATA`.
#[derive(Debug, Clone, Copy, Default)]
pub struct ComStmtExecuteCtx<'a> {
    /// Number of parameters of the executed statement.
    pub num_params: u16,
    /// Parameter types for `NEW_PARAMS_BOUND = 0`; ignored when the packet carries types.
    pub types: Option<&'a [WireType]>,
    /// Parameters whose values were sent with `COM_STMT_SEND_LONG_DATA`.
    pub long_data: &'a [u16],
}

impl<'a> ComStmtExecuteCtx<'a> {
    pub fn new(num_params: u16) -> Self {
        Self {
            num_params,
            ..Default::default()
        }
    }
}

impl<'de> MyDeserialize<'de> for ComStmtExecute<'de> {
    const SIZE: Option<usize> = None;
    type Ctx = ComStmtExecuteCtx<'de>;

    fn deserialize(ctx: Self::Ctx, buf: &mut ParseBuf<'de>) -> io::Result<Self> {
        let mut sbuf: ParseBuf<'_> = buf.parse(10)?;

        Ok(Self {
            __header: sbuf.parse_unchecked(())?,
            stmt_id: sbuf.parse_unchecked::<RawInt<LeU32>>(())?.0,
            flags: sbuf.parse_unchecked::<Const<CursorType, u8>>(())?.0,
            iteration_count: sbuf.parse_unchecked::<RawInt<LeU32>>(())?.0,
            params: deserialize_params(ctx, buf)?,
        })
    }
}

/// Parses the parameters section of `COM_STMT_EXECUTE`.
fn deserialize_params<'de>(
    ctx: ComStmtExecuteCtx<'_>,
    buf: &mut ParseBuf<'de>,
) -> io::Result<StmtExecuteParams<'de>> {
    if let Some(&index) = ctx.long_data.iter().find(|&&index| index >= ctx.num_params) {
        return Err(io::Error::new(
            io::ErrorKind::InvalidData,
            format!("long data parameter index {index} is out of bounds"),
        ));
    }

    if ctx.num_params == 0 {
        if !buf.is_empty() {
            return Err(trailing_params_bytes());
        }

        return Ok(StmtExecuteParams {
            bitmap: Vec::new(),
            types: Vec::new(),
            params: Vec::new(),
            long_data: Vec::new(),
            new_params_bound: true,
            // Not known for a parsed packet; chunking does not apply to it.
            chunk_size: MAX_PAYLOAD_LEN - 7,
            inline_len: 0,
        });
    }

    let num_params = usize::from(ctx.num_params);

    let bitmap = buf
        .checked_eat(num_params.div_ceil(8))
        .ok_or_else(unexpected_buf_eof)?
        .to_vec();

    let new_params_bound = buf.checked_eat_u8().ok_or_else(unexpected_buf_eof)? != 0;

    let types = if new_params_bound {
        buf.parse::<Seq<WireType, Unknown>>(num_params)?
            .0
            .into_owned()
    } else {
        let types = ctx.types.ok_or_else(|| {
            io::Error::new(
                io::ErrorKind::InvalidData,
                "parameter types are required when NEW_PARAMS_BOUND is not set",
            )
        })?;

        if types.len() != num_params {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                "parameter types count mismatch",
            ));
        }

        types.to_vec()
    };

    let mut long_data = vec![false; num_params];
    for &index in ctx.long_data {
        long_data[index as usize] = true;
    }

    let mut params = Vec::with_capacity(num_params);
    let mut inline_len = 0;

    for (index, &wire_type) in types.iter().enumerate() {
        let is_null = bitmap[index / 8] & (1 << (index % 8)) != 0;

        let (param, mode) = if long_data[index] {
            (Param::raw_empty(wire_type), LongDataMode::External)
        } else if is_null || wire_type.column_type() == ColumnType::MYSQL_TYPE_NULL {
            (Param::raw_null(wire_type), LongDataMode::Never)
        } else {
            let value = eat_param_value(wire_type.column_type(), buf)?;
            inline_len += value.len();
            (Param::raw(wire_type, value), LongDataMode::Never)
        };

        params.push(StmtParam {
            param,
            long_data: mode,
        });
    }

    if !buf.is_empty() {
        return Err(trailing_params_bytes());
    }

    Ok(StmtExecuteParams {
        bitmap,
        types,
        params,
        long_data,
        new_params_bound,
        chunk_size: MAX_PAYLOAD_LEN - 7,
        inline_len,
    })
}

fn trailing_params_bytes() -> io::Error {
    io::Error::new(
        io::ErrorKind::InvalidData,
        "trailing bytes after the parameters section",
    )
}

/// Canonical lengths of temporal values in the client→server parameter encoding.
///
/// The server reads the length as a length-encoded integer and accepts non-canonical values
/// (e.g. a `DATE` of length 1 becomes a zero date, extra bytes are skipped), but the builders
/// only accept the canonical form that matches the result-set encoding.
fn is_canonical_temporal_len(column_type: ColumnType, len: u8) -> bool {
    match column_type {
        ColumnType::MYSQL_TYPE_DATE | ColumnType::MYSQL_TYPE_NEWDATE => matches!(len, 0 | 4),
        ColumnType::MYSQL_TYPE_TIMESTAMP | ColumnType::MYSQL_TYPE_DATETIME => {
            matches!(len, 0 | 4 | 7 | 11 | 13)
        }
        ColumnType::MYSQL_TYPE_TIME => matches!(len, 0 | 8 | 12),
        _ => false,
    }
}

/// Computes how many bytes a parameter value takes in the wire encoding of `column_type`.
///
/// Unlike [`eat_param_value`], the value itself is not validated: for variable-size types only
/// the length prefix is read (as a length-encoded integer, like the server does). This is used
/// to embed raw parameters as is: as long as `data` matches the returned size exactly, the
/// builder does not inspect the contents.
pub(crate) fn param_value_len(column_type: ColumnType, data: &[u8]) -> io::Result<usize> {
    let mut buf = ParseBuf(data);

    let ok = match column_type {
        ColumnType::MYSQL_TYPE_TINY => buf.checked_eat(1).is_some(),
        ColumnType::MYSQL_TYPE_SHORT | ColumnType::MYSQL_TYPE_YEAR => buf.checked_eat(2).is_some(),
        ColumnType::MYSQL_TYPE_LONG | ColumnType::MYSQL_TYPE_INT24 => buf.checked_eat(4).is_some(),
        ColumnType::MYSQL_TYPE_LONGLONG => buf.checked_eat(8).is_some(),
        ColumnType::MYSQL_TYPE_FLOAT => buf.checked_eat(4).is_some(),
        ColumnType::MYSQL_TYPE_DOUBLE => buf.checked_eat(8).is_some(),
        ColumnType::MYSQL_TYPE_TIMESTAMP
        | ColumnType::MYSQL_TYPE_DATE
        | ColumnType::MYSQL_TYPE_NEWDATE
        | ColumnType::MYSQL_TYPE_DATETIME
        | ColumnType::MYSQL_TYPE_TIME
        | ColumnType::MYSQL_TYPE_STRING
        | ColumnType::MYSQL_TYPE_VAR_STRING
        | ColumnType::MYSQL_TYPE_VARCHAR
        | ColumnType::MYSQL_TYPE_BLOB
        | ColumnType::MYSQL_TYPE_TINY_BLOB
        | ColumnType::MYSQL_TYPE_MEDIUM_BLOB
        | ColumnType::MYSQL_TYPE_LONG_BLOB
        | ColumnType::MYSQL_TYPE_DECIMAL
        | ColumnType::MYSQL_TYPE_NEWDECIMAL
        | ColumnType::MYSQL_TYPE_JSON
        | ColumnType::MYSQL_TYPE_ENUM
        | ColumnType::MYSQL_TYPE_SET
        | ColumnType::MYSQL_TYPE_BIT
        | ColumnType::MYSQL_TYPE_GEOMETRY
        | ColumnType::MYSQL_TYPE_VECTOR => buf.checked_eat_lenenc_str().is_some(),
        _ => {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                format!("unsupported parameter type: {column_type:?}"),
            ));
        }
    };

    if !ok {
        return Err(unexpected_buf_eof());
    }

    Ok(data.len() - buf.len())
}

/// Consumes one parameter value and returns its wire bytes.
pub(crate) fn eat_param_value<'de>(
    column_type: ColumnType,
    buf: &mut ParseBuf<'de>,
) -> io::Result<&'de [u8]> {
    let start = buf.0;

    let ok = match column_type {
        ColumnType::MYSQL_TYPE_TINY => buf.checked_eat(1).is_some(),
        ColumnType::MYSQL_TYPE_SHORT | ColumnType::MYSQL_TYPE_YEAR => buf.checked_eat(2).is_some(),
        ColumnType::MYSQL_TYPE_LONG | ColumnType::MYSQL_TYPE_INT24 => buf.checked_eat(4).is_some(),
        ColumnType::MYSQL_TYPE_LONGLONG => buf.checked_eat(8).is_some(),
        ColumnType::MYSQL_TYPE_FLOAT => buf.checked_eat(4).is_some(),
        ColumnType::MYSQL_TYPE_DOUBLE => buf.checked_eat(8).is_some(),
        ColumnType::MYSQL_TYPE_TIMESTAMP
        | ColumnType::MYSQL_TYPE_DATE
        | ColumnType::MYSQL_TYPE_NEWDATE
        | ColumnType::MYSQL_TYPE_DATETIME
        | ColumnType::MYSQL_TYPE_TIME => match buf.checked_eat_u8() {
            Some(len) if is_canonical_temporal_len(column_type, len) => {
                buf.checked_eat(len as usize).is_some()
            }
            Some(len) => {
                return Err(io::Error::new(
                    io::ErrorKind::InvalidData,
                    format!("invalid length {len} of a {column_type:?} parameter value"),
                ));
            }
            None => false,
        },
        ColumnType::MYSQL_TYPE_STRING
        | ColumnType::MYSQL_TYPE_VAR_STRING
        | ColumnType::MYSQL_TYPE_VARCHAR
        | ColumnType::MYSQL_TYPE_BLOB
        | ColumnType::MYSQL_TYPE_TINY_BLOB
        | ColumnType::MYSQL_TYPE_MEDIUM_BLOB
        | ColumnType::MYSQL_TYPE_LONG_BLOB
        | ColumnType::MYSQL_TYPE_DECIMAL
        | ColumnType::MYSQL_TYPE_NEWDECIMAL
        | ColumnType::MYSQL_TYPE_JSON
        | ColumnType::MYSQL_TYPE_ENUM
        | ColumnType::MYSQL_TYPE_SET
        | ColumnType::MYSQL_TYPE_BIT
        | ColumnType::MYSQL_TYPE_GEOMETRY
        | ColumnType::MYSQL_TYPE_VECTOR => buf.checked_eat_lenenc_str().is_some(),
        _ => {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                format!("unsupported parameter type: {column_type:?}"),
            ));
        }
    };

    if !ok {
        return Err(unexpected_buf_eof());
    }

    let consumed = start.len() - buf.0.len();
    Ok(&start[..consumed])
}

/// A parameter that must be sent through `COM_STMT_SEND_LONG_DATA`.
#[derive(Debug, Clone, PartialEq)]
pub struct LongDataParam<'a> {
    index: u16,
    param: StmtParam<'a>,
}

impl<'a> LongDataParam<'a> {
    pub fn index(&self) -> u16 {
        self.index
    }

    pub fn param(&self) -> &StmtParam<'a> {
        &self.param
    }

    pub fn into_param(self) -> StmtParam<'a> {
        self.param
    }

    /// Splits the value into chunks of at most `chunk_size` bytes.
    ///
    /// An empty value yields one empty chunk: the server has to enter the long data state even
    /// for an empty value.
    pub fn chunks(&self, chunk_size: usize) -> impl Iterator<Item = &[u8]> {
        let data = match self.param.data() {
            ParamData::Bytes(data) => data.as_ref(),
            _ => &[],
        };

        let mut chunks = Vec::new();
        if data.is_empty() {
            chunks.push(&[][..]);
        } else {
            let chunk_size = chunk_size.max(1);
            let mut offset = 0;
            while offset < data.len() {
                let end = (offset + chunk_size).min(data.len());
                chunks.push(&data[offset..end]);
                offset = end;
            }
        }

        chunks.into_iter()
    }
}

/// Type reuse state.
#[derive(Debug, Clone)]
enum Reuse {
    /// Types are sent with the packet.
    Off,
    /// `NEW_PARAMS_BOUND = 0`; the type array was never written into the body.
    ///
    /// `validated` means every already added parameter was checked against `metadata`.
    Before {
        metadata: Option<ParamsMetadata>,
        validated: bool,
    },
    /// `NEW_PARAMS_BOUND = 0`, but the type array is still in the body until `build`.
    After { metadata: Option<ParamsMetadata> },
}

/// Builder for [`StmtExecuteRequest`].
///
/// Rows are encoded directly into the command body. If a parameter must be sent as long data,
/// [`StmtExecuteRequestBuilder::add_param`] returns it back: the caller has to send it with
/// `COM_STMT_SEND_LONG_DATA` before sending the built command.
#[derive(Debug, Clone)]
pub struct StmtExecuteRequestBuilder {
    max_allowed_packet: usize,
    num_params: u16,
    flavor: ServerFlavor,
    body: Vec<u8>,
    types: Vec<WireType>,
    reuse: Reuse,
    long_data: Vec<u16>,
}

impl StmtExecuteRequestBuilder {
    /// Creates a builder for a statement with `num_params` parameters.
    pub fn new(max_allowed_packet: usize, num_params: u16) -> Result<Self, StmtExecuteError> {
        if max_allowed_packet.saturating_sub(1) < 10 {
            return Err(StmtExecuteError::PacketSizeTooSmall {
                value: max_allowed_packet,
            });
        }

        let n = usize::from(num_params);
        let bitmap_len = n.div_ceil(8);
        let fixed_len = if n == 0 {
            10
        } else {
            // 1 command + 4 stmt_id + 1 flags + 4 iteration_count + bitmap + flag + types.
            10 + bitmap_len + 1 + 2 * n
        };

        // The type array is part of the initial layout; `reuse_types` before the first
        // parameter removes it, so a packet that is too small only with types is still usable.
        let mut body = vec![0; fixed_len];
        body[0] = Command::COM_STMT_EXECUTE as u8;
        body[5] = CursorType::CURSOR_TYPE_NO_CURSOR.bits();
        body[6..10].copy_from_slice(&1_u32.to_le_bytes());
        if n > 0 {
            body[10 + bitmap_len] = 1; // NEW_PARAMS_BOUND
        }

        Ok(Self {
            max_allowed_packet,
            num_params,
            flavor: ServerFlavor::MySql,
            body,
            types: Vec::with_capacity(n),
            reuse: Reuse::Off,
            long_data: Vec::new(),
        })
    }

    /// Cursor flags; `CURSOR_TYPE_NO_CURSOR` by default.
    ///
    /// The low-level API accepts any value. Drivers that do not implement `COM_STMT_FETCH`
    /// should reject cursor flags.
    pub fn cursor_type(mut self, flags: CursorType) -> Self {
        self.body[5] = flags.bits();
        self
    }

    /// Server flavor; `ServerFlavor::MySql` by default.
    pub fn server_flavor(mut self, flavor: ServerFlavor) -> Self {
        self.flavor = flavor;
        self
    }

    /// Largest command body that may be emitted.
    fn packet_limit(&self) -> usize {
        self.max_allowed_packet.saturating_sub(1)
    }

    /// Long data chunk size for this packet budget.
    pub fn chunk_size(&self) -> usize {
        self.packet_limit().min(MAX_PAYLOAD_LEN).saturating_sub(7)
    }

    fn bitmap_len(&self) -> usize {
        usize::from(self.num_params).div_ceil(8)
    }

    fn types_offset(&self) -> usize {
        10 + self.bitmap_len() + 1
    }

    fn types_in_body(&self) -> bool {
        self.num_params > 0 && !matches!(self.reuse, Reuse::Before { .. })
    }

    /// Switches the request to `NEW_PARAMS_BOUND = 0` after checking parameter types.
    ///
    /// Call this before the first [`StmtExecuteRequestBuilder::add_param`] to avoid memmoving
    /// already encoded values.
    pub fn reuse_types(&mut self, metadata: &ParamsMetadata) -> Result<(), StmtExecuteError> {
        self.set_reuse(Some(metadata))
    }

    /// Switches the request to `NEW_PARAMS_BOUND = 0` without checking parameter types.
    ///
    /// The caller guarantees that the server saved types for this statement match the types of the
    /// added parameters. If they differ, the server decodes values according to its saved types:
    /// values may be read as a different type, a length-prefixed value may consume the wrong number
    /// of bytes, and the packet parser can desynchronize, breaking the connection.
    ///
    /// Call this before the first [`StmtExecuteRequestBuilder::add_param`] to avoid memmoving
    /// already encoded values.
    pub fn reuse_types_unchecked(&mut self) {
        let _ = self.set_reuse(None);
    }

    fn set_reuse(&mut self, metadata: Option<&ParamsMetadata>) -> Result<(), StmtExecuteError> {
        match metadata {
            Some(metadata) if metadata.len() != usize::from(self.num_params) => {
                return Err(StmtExecuteError::Metadata(
                    StmtExecuteMetadataError::ParamCountMismatch {
                        expected: usize::from(self.num_params),
                        actual: metadata.len(),
                    },
                ));
            }
            _ => {}
        }

        let metadata = metadata.cloned();
        self.reuse = match &self.reuse {
            Reuse::Off if self.num_params == 0 || self.types.is_empty() => {
                if self.num_params > 0 {
                    let types_offset = self.types_offset();
                    let bitmap_len = self.bitmap_len();
                    self.body.truncate(types_offset);
                    self.body[10 + bitmap_len] = 0;
                }
                Reuse::Before {
                    metadata,
                    validated: true,
                }
            }
            Reuse::Off => Reuse::After { metadata },
            Reuse::Before { .. } => Reuse::Before {
                metadata,
                // The already added parameters were checked against the previous metadata.
                validated: self.types.is_empty(),
            },
            Reuse::After { .. } => Reuse::After { metadata },
        };

        Ok(())
    }

    /// Adds one parameter.
    ///
    /// Returns the parameter back if it must be sent through `COM_STMT_SEND_LONG_DATA` before
    /// executing the built command. The returned value is also reflected in the command body
    /// (type and null bitmap), but its inline value is omitted.
    pub fn add_param<'a>(
        &mut self,
        param: StmtParam<'a>,
    ) -> Result<Option<LongDataParam<'a>>, StmtExecuteError> {
        let index = self.types.len();

        if index >= usize::from(self.num_params) {
            return Err(StmtExecuteError::Metadata(
                StmtExecuteMetadataError::ParamCountMismatch {
                    expected: usize::from(self.num_params),
                    actual: index + 1,
                },
            ));
        }

        param.validate(index)?;

        let wire_type = param.wire_type(self.flavor);

        match &self.reuse {
            Reuse::Before {
                metadata: Some(metadata),
                ..
            } if metadata.types().get(index) != Some(&wire_type) => {
                return Err(StmtExecuteError::Metadata(
                    StmtExecuteMetadataError::TypeMismatch {
                        index,
                        expected: metadata.types()[index],
                        actual: wire_type,
                    },
                ));
            }
            _ => {}
        }

        let mode = param.long_data_policy();
        let is_null = param.data().is_null() || param.param_type() == Some(ParamType::Null);
        let is_raw = param.is_raw();
        let supports_long_data = supports_long_data(wire_type.column_type());

        let mut long_data = false;

        match mode {
            LongDataMode::Always | LongDataMode::External => {
                if is_raw {
                    return Err(StmtExecuteError::RawWithLongData { index });
                }
                if is_null {
                    return Err(StmtExecuteError::NullWithLongData { index });
                }
                if !supports_long_data {
                    return Err(StmtExecuteError::LongDataNotSupported {
                        index,
                        ty: param.param_type().unwrap_or(ParamType::Null),
                    });
                }

                if mode == LongDataMode::External
                    && !matches!(param.data(), ParamData::Bytes(data) if data.is_empty())
                {
                    return Err(StmtExecuteError::ExternalWithData { index });
                }

                long_data = true;
            }
            LongDataMode::Auto | LongDataMode::Never => {}
        }

        let inline_len = if is_null {
            0
        } else {
            param.inline_len(wire_type.column_type())
        };

        if !long_data && !is_null && self.body.len() + inline_len > self.packet_limit() {
            if mode == LongDataMode::Auto && !is_raw && supports_long_data {
                long_data = true;
            } else {
                return Err(StmtExecuteError::PayloadTooLarge {
                    needed: self.body.len() + inline_len,
                    limit: self.max_allowed_packet,
                });
            }
        }

        if self.types_in_body() {
            let types_offset = self.types_offset();
            self.body[types_offset + 2 * index] = wire_type.column_type() as u8;
            self.body[types_offset + 2 * index + 1] = wire_type.flags().bits();
        }

        if is_null {
            self.body[10 + index / 8] |= 1 << (index % 8);
        }

        if !long_data && !is_null {
            param.serialize_value(wire_type.column_type(), &mut self.body);
        }

        self.types.push(wire_type);

        if long_data {
            self.long_data.push(index as u16);
            Ok(Some(LongDataParam {
                index: index as u16,
                param,
            }))
        } else {
            if mode == LongDataMode::External {
                self.long_data.push(index as u16);
            }
            Ok(None)
        }
    }

    /// Builds the command body and binds it to `stmt_id`.
    pub fn build(mut self, stmt_id: u32) -> Result<StmtExecuteRequest, StmtExecuteError> {
        if self.types.len() != usize::from(self.num_params) {
            return Err(StmtExecuteError::Metadata(
                StmtExecuteMetadataError::ParamCountMismatch {
                    expected: usize::from(self.num_params),
                    actual: self.types.len(),
                },
            ));
        }

        match &self.reuse {
            Reuse::Off => {}
            Reuse::Before {
                metadata,
                validated,
            } => match metadata {
                Some(metadata) if !validated => self.check_types(metadata)?,
                _ => {}
            },
            Reuse::After { metadata } => {
                if let Some(metadata) = metadata {
                    self.check_types(metadata)?;
                }
                let types_offset = self.types_offset();
                let bitmap_len = self.bitmap_len();
                self.body
                    .drain(types_offset..types_offset + 2 * self.types.len());
                self.body[10 + bitmap_len] = 0;
            }
        }

        if self.body.len() > self.packet_limit() {
            return Err(StmtExecuteError::PayloadTooLarge {
                needed: self.body.len(),
                limit: self.max_allowed_packet,
            });
        }

        self.body[1..5].copy_from_slice(&stmt_id.to_le_bytes());

        Ok(StmtExecuteRequest {
            body: self.body,
            metadata: ParamsMetadata { types: self.types },
            long_data: self.long_data,
        })
    }

    fn check_types(&self, metadata: &ParamsMetadata) -> Result<(), StmtExecuteError> {
        for (index, (actual, expected)) in self.types.iter().zip(metadata.types()).enumerate() {
            if actual != expected {
                return Err(StmtExecuteError::Metadata(
                    StmtExecuteMetadataError::TypeMismatch {
                        index,
                        expected: *expected,
                        actual: *actual,
                    },
                ));
            }
        }
        Ok(())
    }
}

define_header!(
    ComStmtResetHeader,
    COM_STMT_RESET,
    InvalidComStmtResetHeader
);

/// `COM_STMT_RESET`.
///
/// Used to drop long data accumulated for a statement. The server replies with OK, or with ERR if
/// the statement is unknown.
#[derive(Debug, Clone, Copy, Eq, PartialEq)]
pub struct ComStmtReset {
    __header: ComStmtResetHeader,
    pub stmt_id: u32,
}

impl ComStmtReset {
    pub fn new(stmt_id: u32) -> Self {
        Self {
            __header: ComStmtResetHeader::new(),
            stmt_id,
        }
    }
}

impl MySerialize for ComStmtReset {
    fn serialize(&self, buf: &mut Vec<u8>) {
        self.__header.serialize(buf);
        buf.put_u32_le(self.stmt_id);
    }
}

impl<'de> MyDeserialize<'de> for ComStmtReset {
    const SIZE: Option<usize> = None;
    type Ctx = ();

    fn deserialize((): Self::Ctx, buf: &mut ParseBuf<'de>) -> io::Result<Self> {
        let mut sbuf: ParseBuf<'_> = buf.parse(5)?;

        Ok(Self {
            __header: sbuf.parse_unchecked(())?,
            stmt_id: sbuf.parse_unchecked::<RawInt<LeU32>>(())?.0,
        })
    }
}

fn supports_long_data(column_type: ColumnType) -> bool {
    (ColumnType::MYSQL_TYPE_TINY_BLOB as u8..=ColumnType::MYSQL_TYPE_STRING as u8)
        .contains(&(column_type as u8))
}

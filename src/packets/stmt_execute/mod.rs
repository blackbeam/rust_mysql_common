// Copyright (c) 2026 Anatoly Ikorsky
//
// Licensed under the Apache License, Version 2.0
// <LICENSE-APACHE or http://www.apache.org/licenses/LICENSE-2.0> or the MIT
// license <LICENSE-MIT or http://opensource.org/licenses/MIT>, at your
// option. All files in the project carrying such notice may not be copied,
// modified, or distributed except according to those terms.

use std::{borrow::Cow, io, ops::Range};

use bytes::BufMut;

use crate::{
    constants::{ColumnType, Command, CursorType, MAX_PAYLOAD_LEN, WireType},
    io::ParseBuf,
    misc::{
        lenenc_int_len, lenenc_str_len,
        raw::{Const, RawInt, int::LeU32},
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

    #[error("parameter count mismatch: expected {expected}, actual {actual}")]
    ParamCountMismatch { expected: usize, actual: usize },

    #[error("statement id mismatch: expected {expected}, actual {actual}")]
    StatementMismatch { expected: u32, actual: u32 },

    #[error("query attributes require CLIENT_QUERY_ATTRIBUTES to be negotiated")]
    QueryAttributesNotEnabled,

    #[error("attribute {index}: long data is not supported for query attributes")]
    AttributeWithLongData { index: usize },

    #[error("attribute {index}: type {ty:?} is not supported for query attributes")]
    AttributeTypeNotSupported { index: usize, ty: ColumnType },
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

    pub fn long_data_policy(&self) -> LongDataMode {
        self.long_data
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
    /// Number of parameters.
    pub fn len(&self) -> usize {
        self.params.len()
    }

    pub fn is_empty(&self) -> bool {
        self.params.is_empty()
    }

    fn is_null(&self, index: usize) -> bool {
        self.bitmap[index / 8] & (1 << (index % 8)) != 0
    }

    /// Exact number of bytes that [`MySerialize`] writes for the params section.
    ///
    /// The `COM_STMT_EXECUTE` header is not included.
    pub fn serialized_len(&self) -> usize {
        self.serialized_len_with(false)
    }

    fn serialized_len_with(&self, query_attributes: bool) -> usize {
        if self.params.is_empty() {
            return 0;
        }

        let name_len = usize::from(query_attributes);
        let mut len = self.bitmap.len() + 1 + self.inline_len;
        if self.new_params_bound {
            len += (2 + name_len) * self.types.len();
        }
        len
    }

    fn serialize_with(&self, buf: &mut Vec<u8>, query_attributes: bool) {
        if self.params.is_empty() {
            return;
        }

        buf.reserve(self.serialized_len_with(query_attributes));

        buf.put_slice(&self.bitmap);
        buf.put_u8(u8::from(self.new_params_bound));

        if self.new_params_bound {
            for wire_type in &self.types {
                wire_type.serialize(buf);
                if query_attributes {
                    // Empty parameter name.
                    buf.put_u8(0);
                }
            }
        }

        for (index, param) in self.params.iter().enumerate() {
            if self.is_null(index) || self.long_data[index] {
                continue;
            }
            param.serialize_value(self.types[index].column_type(), buf);
        }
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
    /// Parameters whose values were sent with `COM_STMT_SEND_LONG_DATA`
    /// ([`LongDataMode::External`]) carry no value and yield an error; use
    /// [`StmtExecuteParams::param`] to inspect them.
    pub fn values(&self) -> io::Result<Vec<Value>> {
        self.params
            .iter()
            .map(|param| {
                if param.long_data_policy() == LongDataMode::External {
                    return Err(io::Error::new(
                        io::ErrorKind::InvalidInput,
                        "parameter value was sent as long data",
                    ));
                }

                param.param().value()
            })
            .collect()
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

            let data = match param.param().data() {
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
        self.serialize_with(buf, false);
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

    /// Number of parameters.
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
    /// `CLIENT_QUERY_ATTRIBUTES` layout used by the packet.
    query_attributes: bool,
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
            query_attributes: flags.contains(CursorType::PARAMETER_COUNT_AVAILABLE),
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

    /// `true` if the packet uses the `CLIENT_QUERY_ATTRIBUTES` layout.
    pub fn query_attributes(&self) -> bool {
        self.query_attributes
    }

    /// Exact number of bytes that [`MySerialize`] writes, including the command byte.
    pub fn serialized_len(&self) -> usize {
        10 + self.params.serialized_len_with(self.query_attributes)
    }
}

impl MySerialize for ComStmtExecute<'_> {
    fn serialize(&self, buf: &mut Vec<u8>) {
        buf.reserve(self.serialized_len());
        self.__header.serialize(buf);
        buf.put_u32_le(self.stmt_id);
        buf.put_u8(self.flags.bits());
        buf.put_u32_le(self.iteration_count);
        if self.query_attributes {
            put_lenenc_int(self.params.types().len() as u64, buf);
        }
        self.params.serialize_with(buf, self.query_attributes);
    }
}

/// Context for [`ComStmtExecute`] deserialization.
///
/// A `COM_STMT_EXECUTE` packet carries the parameter count only in the
/// `CLIENT_QUERY_ATTRIBUTES` layout, omits the parameter types when `NEW_PARAMS_BOUND = 0`, and
/// omits values of the parameters that were sent with `COM_STMT_SEND_LONG_DATA`.
#[derive(Debug, Clone, Copy, Default)]
pub struct ComStmtExecuteCtx<'a> {
    /// Number of parameters of the executed statement.
    pub num_params: u16,
    /// Parameter types for `NEW_PARAMS_BOUND = 0`; ignored when the packet carries types.
    pub types: Option<&'a [WireType]>,
    /// Parameters whose values were sent with `COM_STMT_SEND_LONG_DATA`.
    pub long_data: &'a [u16],
    /// `CLIENT_QUERY_ATTRIBUTES` was negotiated in the handshake, so the packet carries the
    /// length-encoded parameter count and a name after every parameter type.
    pub query_attributes: bool,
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

        let __header = sbuf.parse_unchecked(())?;
        let stmt_id = sbuf.parse_unchecked::<RawInt<LeU32>>(())?.0;
        let flags = sbuf.parse_unchecked::<Const<CursorType, u8>>(())?.0;
        let iteration_count = sbuf.parse_unchecked::<RawInt<LeU32>>(())?.0;
        let (params, query_attributes) = deserialize_params(ctx, flags, buf)?;

        Ok(Self {
            __header,
            stmt_id,
            flags,
            iteration_count,
            query_attributes,
            params,
        })
    }
}

/// Parses the parameters section of `COM_STMT_EXECUTE`.
///
/// Returns the parsed parameters and whether the packet used the `CLIENT_QUERY_ATTRIBUTES`
/// layout.
fn deserialize_params<'de>(
    ctx: ComStmtExecuteCtx<'_>,
    flags: CursorType,
    buf: &mut ParseBuf<'de>,
) -> io::Result<(StmtExecuteParams<'de>, bool)> {
    if let Some(&index) = ctx.long_data.iter().find(|&&index| index >= ctx.num_params) {
        return Err(io::Error::new(
            io::ErrorKind::InvalidData,
            format!("long data parameter index {index} is out of bounds"),
        ));
    }

    // With the capability negotiated the server always reads the parameter count for
    // statements with parameters; for a statement without parameters the count is present only
    // when the `PARAMETER_COUNT_AVAILABLE` flag is raised.
    let query_attributes = ctx.query_attributes
        && (ctx.num_params > 0 || flags.contains(CursorType::PARAMETER_COUNT_AVAILABLE));

    if query_attributes {
        let count = buf
            .checked_eat_lenenc_int()
            .ok_or_else(unexpected_buf_eof)?;
        if count != u64::from(ctx.num_params) {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                format!(
                    "query attributes are not supported: parameter count {count}, expected {}",
                    ctx.num_params
                ),
            ));
        }
    }

    if ctx.num_params == 0 {
        if !buf.is_empty() {
            return Err(trailing_params_bytes());
        }

        return Ok((
            StmtExecuteParams {
                bitmap: Vec::new(),
                types: Vec::new(),
                params: Vec::new(),
                long_data: Vec::new(),
                new_params_bound: true,
                // Not known for a parsed packet; chunking does not apply to it.
                chunk_size: MAX_PAYLOAD_LEN - 7,
                inline_len: 0,
            },
            query_attributes,
        ));
    }

    let num_params = usize::from(ctx.num_params);

    let bitmap = buf
        .checked_eat(num_params.div_ceil(8))
        .ok_or_else(unexpected_buf_eof)?
        .to_vec();

    let new_params_bound = buf.checked_eat_u8().ok_or_else(unexpected_buf_eof)? != 0;

    let types = if new_params_bound {
        let mut types = Vec::with_capacity(num_params);
        for _ in 0..num_params {
            types.push(buf.parse::<WireType>(())?);
            if query_attributes {
                // Positional parameters carry an empty name; attributes are not supported, so
                // any name is skipped.
                buf.checked_eat_lenenc_str()
                    .ok_or_else(unexpected_buf_eof)?;
            }
        }
        types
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

    Ok((
        StmtExecuteParams {
            bitmap,
            types,
            params,
            long_data,
            new_params_bound,
            chunk_size: MAX_PAYLOAD_LEN - 7,
            inline_len,
        },
        query_attributes,
    ))
}

/// Writes a length-encoded integer.
fn put_lenenc_int(value: u64, buf: &mut Vec<u8>) {
    match lenenc_int_len(value) {
        1 => buf.put_u8(value as u8),
        3 => {
            buf.put_u8(0xfc);
            buf.put_u16_le(value as u16);
        }
        4 => {
            buf.put_u8(0xfd);
            buf.put_slice(&(value as u32).to_le_bytes()[..3]);
        }
        _ => {
            buf.put_u8(0xfe);
            buf.put_u64_le(value);
        }
    }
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
        let data = match self.param.param().data() {
            ParamData::Bytes(data) => data.as_ref(),
            _ => &[],
        };

        let empty_chunk: Option<&[u8]> = data.is_empty().then_some(&[]);
        empty_chunk
            .into_iter()
            .chain(data.chunks(chunk_size.max(1)))
    }
}

/// Builder for [`StmtExecuteRequest`].
///
/// The builder is tied to one prepared statement on one connection and lives longer than one
/// packet: [`StmtExecuteRequestBuilder::build`] does not consume it, so the next execution may
/// omit the parameter types the server remembered from the previous one
/// (`NEW_PARAMS_BOUND = 0`).
///
/// If a parameter must be sent as long data, [`StmtExecuteRequestBuilder::add_param`] returns
/// it back: the caller has to send it with `COM_STMT_SEND_LONG_DATA` before sending the built
/// command.
///
/// # Contract
///
/// Built packets must be sent for the same statement, on the same connection, in the order they
/// are built, and accepted by the server: the builder assumes that every built packet was
/// delivered. Call [`StmtExecuteRequestBuilder::reset`] after `COM_STMT_RESET`, statement
/// re-preparation, reconnection or an execute error.
#[derive(Debug, Clone)]
pub struct StmtExecuteRequestBuilder {
    max_allowed_packet: usize,
    num_params: u16,
    query_attributes: bool,
    flavor: ServerFlavor,
    cursor: CursorType,
    params: Vec<PendingParam>,
    /// Length-encoded names of the parameters in [`PendingParam::name`].
    names: Vec<u8>,
    values: Vec<u8>,
    stmt_id: Option<u32>,
    /// Parameter types the server is expected to remember.
    stored_types: Option<Vec<WireType>>,
}

/// Parameter of one pending execution.
#[derive(Debug, Clone)]
struct PendingParam {
    wire_type: WireType,
    /// Range of the length-encoded name in [`StmtExecuteRequestBuilder::names`].
    ///
    /// Empty for unnamed parameters: a named parameter always has at least the length prefix.
    name: Range<usize>,
    is_null: bool,
    long_data: bool,
}

impl PendingParam {
    /// Size of the length-encoded parameter name (one byte for an unnamed parameter).
    fn name_len(&self) -> usize {
        if self.name.is_empty() {
            1
        } else {
            self.name.len()
        }
    }
}

impl StmtExecuteRequestBuilder {
    /// Creates a builder for a statement prepared on the current connection.
    ///
    /// `num_params` is the number of parameters reported by `COM_STMT_PREPARE`.
    ///
    /// `query_attributes` must be `true` when `CLIENT_QUERY_ATTRIBUTES` was negotiated: the
    /// packets then carry the length-encoded parameter count and parameter names, and
    /// [`StmtExecuteRequestBuilder::add_named_param`] becomes available. The flag is honoured by
    /// MySQL 8.0.26 and later.
    pub fn new(
        max_allowed_packet: usize,
        num_params: u16,
        query_attributes: bool,
    ) -> Result<Self, StmtExecuteError> {
        if max_allowed_packet.saturating_sub(1) < 10 {
            return Err(StmtExecuteError::PacketSizeTooSmall {
                value: max_allowed_packet,
            });
        }

        Ok(Self {
            max_allowed_packet,
            num_params,
            query_attributes,
            flavor: ServerFlavor::MySql,
            cursor: CursorType::CURSOR_TYPE_NO_CURSOR,
            params: Vec::new(),
            names: Vec::new(),
            values: Vec::new(),
            stmt_id: None,
            stored_types: None,
        })
    }

    /// Cursor flags; `CURSOR_TYPE_NO_CURSOR` by default.
    ///
    /// The low-level API accepts any value. Drivers that do not implement `COM_STMT_FETCH`
    /// should reject cursor flags.
    pub fn cursor_type(mut self, flags: CursorType) -> Self {
        self.cursor = flags;
        self
    }

    /// Server flavor; `ServerFlavor::MySql` by default.
    pub fn server_flavor(mut self, flavor: ServerFlavor) -> Self {
        self.flavor = flavor;
        self
    }

    /// Long data chunk size for this packet budget.
    pub fn chunk_size(&self) -> usize {
        self.packet_limit().min(MAX_PAYLOAD_LEN).saturating_sub(7)
    }

    fn packet_limit(&self) -> usize {
        self.max_allowed_packet.saturating_sub(1)
    }

    fn statement_params(&self) -> usize {
        usize::from(self.num_params)
    }

    /// Adds a positional parameter of the statement.
    ///
    /// Returns the parameter back if it must be sent through `COM_STMT_SEND_LONG_DATA` before
    /// executing the built command.
    pub fn add_param<'a>(
        &mut self,
        param: StmtParam<'a>,
    ) -> Result<Option<LongDataParam<'a>>, StmtExecuteError> {
        let num_params = self.statement_params();

        if self.params.len() >= num_params {
            return Err(StmtExecuteError::ParamCountMismatch {
                expected: num_params,
                actual: self.params.len() + 1,
            });
        }

        self.push_param(None, param)
    }

    /// Adds a parameter with a name.
    ///
    /// Requires `CLIENT_QUERY_ATTRIBUTES`. Parameters with an index below `num_params` are
    /// ordinary statement parameters that also become query attributes; parameters beyond
    /// `num_params` are query attributes. Query attributes cannot be sent as long data:
    /// [`StmtExecuteError::AttributeWithLongData`] is returned instead of a
    /// [`LongDataParam`].
    pub fn add_named_param<'a>(
        &mut self,
        name: impl AsRef<str>,
        param: StmtParam<'a>,
    ) -> Result<Option<LongDataParam<'a>>, StmtExecuteError> {
        if !self.query_attributes {
            return Err(StmtExecuteError::QueryAttributesNotEnabled);
        }

        self.push_param(Some(name.as_ref()), param)
    }

    fn push_param<'a>(
        &mut self,
        name: Option<&str>,
        param: StmtParam<'a>,
    ) -> Result<Option<LongDataParam<'a>>, StmtExecuteError> {
        let index = self.params.len();
        let attribute = index >= self.statement_params();

        if index >= usize::from(u16::MAX) {
            return Err(StmtExecuteError::TooManyParams { count: index + 1 });
        }

        param.validate(index)?;

        let wire_type = param.wire_type(self.flavor);

        if attribute && !is_attribute_type(wire_type.column_type()) {
            return Err(StmtExecuteError::AttributeTypeNotSupported {
                index,
                ty: wire_type.column_type(),
            });
        }

        let mode = param.long_data_policy();
        let is_null =
            param.param().data().is_null() || param.param().param_type() == Some(ParamType::Null);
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
                        ty: param.param().param_type().unwrap_or(ParamType::Null),
                    });
                }

                if mode == LongDataMode::External
                    && !matches!(param.param().data(), ParamData::Bytes(data) if data.is_empty())
                {
                    return Err(StmtExecuteError::ExternalWithData { index });
                }

                long_data = true;
            }
            LongDataMode::Auto | LongDataMode::Never => {}
        }

        if long_data && attribute {
            return Err(StmtExecuteError::AttributeWithLongData { index });
        }

        // An empty name is the same as no name.
        let name = name.filter(|name| !name.is_empty());

        let inline_len = if is_null || long_data {
            0
        } else {
            param.inline_len(wire_type.column_type())
        };

        if !long_data && !is_null {
            let extra_name_len = if self.query_attributes {
                name.map_or(1, |name| lenenc_str_len(name.as_bytes()) as usize)
            } else {
                0
            };
            let needed = self.packet_len(1, extra_name_len, inline_len);

            if needed > self.packet_limit() {
                if attribute {
                    return Err(StmtExecuteError::AttributeWithLongData { index });
                }
                if mode == LongDataMode::Auto && !is_raw && supports_long_data {
                    long_data = true;
                } else {
                    return Err(StmtExecuteError::PayloadTooLarge {
                        needed,
                        limit: self.max_allowed_packet,
                    });
                }
            }
        }

        let name = match name {
            Some(name) => {
                let start = self.names.len();
                put_lenenc_int(name.len() as u64, &mut self.names);
                self.names.extend_from_slice(name.as_bytes());
                start..self.names.len()
            }
            None => {
                let end = self.names.len();
                end..end
            }
        };

        self.params.push(PendingParam {
            wire_type,
            name,
            is_null,
            long_data,
        });

        if !long_data && !is_null {
            param.serialize_value(wire_type.column_type(), &mut self.values);
        }

        if long_data {
            Ok(Some(LongDataParam {
                index: index as u16,
                param,
            }))
        } else {
            Ok(None)
        }
    }

    /// Estimated size of the packet that contains the added parameters plus `extra_params`
    /// parameters, `extra_name_len` bytes of their length-encoded names and `extra_values`
    /// bytes of their inline values.
    fn packet_len(&self, extra_params: usize, extra_name_len: usize, extra_values: usize) -> usize {
        let count = self.params.len() + extra_params;

        let mut len = 10;
        if self.query_attributes {
            len += lenenc_int_len(count as u64) as usize;
        }

        if count > 0 {
            len += count.div_ceil(8) + 1 + 2 * count;
            if self.query_attributes {
                len += self
                    .params
                    .iter()
                    .map(PendingParam::name_len)
                    .sum::<usize>()
                    + extra_name_len;
            }
        }

        len + self.values.len() + extra_values
    }

    /// Builds the packet for `stmt_id`.
    ///
    /// The builder remembers the parameter types as sent, so the next execution of the same
    /// statement omits the type array when they did not change. The packet must be delivered
    /// before the next `build`; see the contract in the type documentation.
    pub fn build(&mut self, stmt_id: u32) -> Result<StmtExecuteRequest, StmtExecuteError> {
        let num_params = self.statement_params();

        if self.params.len() < num_params {
            return Err(StmtExecuteError::ParamCountMismatch {
                expected: num_params,
                actual: self.params.len(),
            });
        }

        match self.stmt_id {
            Some(expected) if expected != stmt_id => {
                return Err(StmtExecuteError::StatementMismatch {
                    expected,
                    actual: stmt_id,
                });
            }
            Some(_) => {}
            None => self.stmt_id = Some(stmt_id),
        }

        let count = self.params.len();
        let has_attributes = count > num_params;
        let has_names = self.params.iter().any(|param| !param.name.is_empty());
        let types: Vec<WireType> = self.params.iter().map(|param| param.wire_type).collect();

        let send_types = has_attributes || has_names || self.stored_types.as_ref() != Some(&types);

        let mut body = Vec::with_capacity(self.packet_len(0, 0, 0));
        body.push(Command::COM_STMT_EXECUTE as u8);
        body.extend_from_slice(&stmt_id.to_le_bytes());

        let mut flags = self.cursor.bits() & !CursorType::PARAMETER_COUNT_AVAILABLE.bits();
        if self.query_attributes {
            flags |= CursorType::PARAMETER_COUNT_AVAILABLE.bits();
        }
        body.push(flags);
        body.extend_from_slice(&1_u32.to_le_bytes());

        if self.query_attributes {
            put_lenenc_int(count as u64, &mut body);
        }

        if count > 0 {
            let bitmap_len = count.div_ceil(8);
            let bitmap_start = body.len();
            body.resize(bitmap_start + bitmap_len, 0);
            for (index, param) in self.params.iter().enumerate() {
                if param.is_null {
                    body[bitmap_start + index / 8] |= 1 << (index % 8);
                }
            }

            body.push(u8::from(send_types));

            if send_types {
                for param in &self.params {
                    body.extend_from_slice(&param.wire_type.as_bytes());
                    if self.query_attributes {
                        if param.name.is_empty() {
                            body.push(0);
                        } else {
                            body.extend_from_slice(&self.names[param.name.clone()]);
                        }
                    }
                }
            }

            body.extend_from_slice(&self.values);
        }

        if body.len() > self.packet_limit() {
            return Err(StmtExecuteError::PayloadTooLarge {
                needed: body.len(),
                limit: self.max_allowed_packet,
            });
        }

        if send_types {
            self.stored_types = Some(types.clone());
        }

        let long_data = self
            .params
            .iter()
            .enumerate()
            .filter_map(|(index, param)| param.long_data.then_some(index as u16))
            .collect();

        let request = StmtExecuteRequest {
            body,
            metadata: ParamsMetadata { types },
            long_data,
        };

        self.clear_params();

        Ok(request)
    }

    fn clear_params(&mut self) {
        self.params.clear();
        self.names.clear();
        self.values.clear();
    }

    /// Forgets the remembered types and the statement id.
    ///
    /// Call it after `COM_STMT_RESET`, statement re-preparation, reconnection or a failed
    /// execute: the next `build` will send the parameter types again.
    pub fn reset(&mut self) {
        self.clear_params();
        self.stmt_id = None;
        self.stored_types = None;
    }

    /// Tells the builder that the server already knows these parameter types.
    ///
    /// Use it when the statement was executed on this connection outside of this builder: the
    /// next `build` will omit the type array if the parameter types match.
    pub fn assume_types(&mut self, metadata: &ParamsMetadata) -> Result<(), StmtExecuteError> {
        let num_params = self.statement_params();

        let actual = metadata.len();

        if actual != num_params {
            return Err(StmtExecuteError::ParamCountMismatch {
                expected: num_params,
                actual,
            });
        }

        self.stored_types = Some(metadata.types().to_vec());

        Ok(())
    }
}

/// Column types accepted for query attributes (mirrors `fix_param_bind()` of libmysql).
fn is_attribute_type(column_type: ColumnType) -> bool {
    use ColumnType::*;

    matches!(
        column_type,
        MYSQL_TYPE_NULL
            | MYSQL_TYPE_TINY
            | MYSQL_TYPE_SHORT
            | MYSQL_TYPE_LONG
            | MYSQL_TYPE_LONGLONG
            | MYSQL_TYPE_FLOAT
            | MYSQL_TYPE_DOUBLE
            | MYSQL_TYPE_TIME
            | MYSQL_TYPE_DATE
            | MYSQL_TYPE_DATETIME
            | MYSQL_TYPE_TIMESTAMP
            | MYSQL_TYPE_TINY_BLOB
            | MYSQL_TYPE_MEDIUM_BLOB
            | MYSQL_TYPE_LONG_BLOB
            | MYSQL_TYPE_BLOB
            | MYSQL_TYPE_VARCHAR
            | MYSQL_TYPE_VAR_STRING
            | MYSQL_TYPE_STRING
            | MYSQL_TYPE_DECIMAL
            | MYSQL_TYPE_NEWDECIMAL
            | MYSQL_TYPE_JSON
    )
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

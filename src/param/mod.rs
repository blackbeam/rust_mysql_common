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
    constants::{ColumnFlags, ColumnType, StmtExecuteParamFlags, WireType},
    io::{BufMutExt, ParseBuf},
    misc::lenenc_str_len,
    proto::MyDeserialize,
    value::{BinValue, Value, ValueDeserializer},
};

mod error;

pub use self::error::ParamError;

/// Server behavior that affects the wire type mapping.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum ServerFlavor {
    #[default]
    MySql,
    MariaDb,
}

/// Logical type of a [`Param`].
///
/// This is a curated subset of [`ColumnType`]: the server accepts only some type codes for
/// parameters, and for numeric codes the width of the value must match the code.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ParamType {
    Null,

    Tiny,
    Short,
    Long,
    LongLong,

    UTiny,
    UShort,
    ULong,
    ULongLong,

    Float,
    Double,

    /// `MYSQL_TYPE_NEWDECIMAL`; the value is a length-encoded string.
    Decimal,

    /// `MYSQL_TYPE_DATE`; the value is a length-prefixed date.
    Date,
    /// `MYSQL_TYPE_DATETIME`.
    DateTime,
    /// `MYSQL_TYPE_TIMESTAMP`.
    Timestamp,
    /// `MYSQL_TYPE_TIME`.
    Time,

    /// `MYSQL_TYPE_VAR_STRING`.
    VarString,
    /// `MYSQL_TYPE_STRING`.
    String,
    /// `MYSQL_TYPE_BLOB` (binary collation).
    Blob,
    /// `MYSQL_TYPE_JSON` on MySQL; mapped to `VAR_STRING` on MariaDB.
    Json,
}

/// How the wire type of a parameter is determined.
///
/// [`Param`] stores either a logical [`ParamType`] ([`ParamKind::Typed`]) or an explicit wire
/// type ([`ParamKind::Raw`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ParamKind {
    /// Logical type; the wire type depends on [`ServerFlavor`].
    Typed(ParamType),
    /// Escape hatch: the value (if any) is already in the wire format of the given type.
    Raw(WireType),
}

impl From<ParamType> for ParamKind {
    fn from(ty: ParamType) -> Self {
        Self::Typed(ty)
    }
}

impl ParamKind {
    pub(crate) fn wire_type(&self, flavor: ServerFlavor) -> WireType {
        match self {
            Self::Typed(ty) => ty.wire_type(flavor),
            Self::Raw(wire_type) => *wire_type,
        }
    }
}

/// Value of a [`Param`].
#[derive(Debug, Clone, PartialEq)]
pub enum ParamData<'a> {
    Null,
    Bytes(Cow<'a, [u8]>),
    Int(i64),
    UInt(u64),
    Float(f32),
    Double(f64),
    Date {
        year: u16,
        month: u8,
        day: u8,
    },
    DateTime {
        year: u16,
        month: u8,
        day: u8,
        hour: u8,
        minute: u8,
        second: u8,
        micros: u32,
    },
    Time {
        negative: bool,
        days: u32,
        hours: u8,
        minutes: u8,
        seconds: u8,
        micros: u32,
    },
    /// Datetime with a time zone offset.
    ///
    /// Encoded with the 13-byte form of the binary protocol (`MYSQL_TIMESTAMP_DATETIME_TZ` in
    /// the C API).
    ///
    /// **This is MySQL only.** MySQL 8.0.19+ converts the value from `offset_minutes` to the
    /// session time zone and then drops the offset. Other servers, including MariaDB and MySQL
    /// older than 8.0.19, accept the parameter but ignore the offset, so the local wall time is
    /// used as is.
    DateTimeTz {
        year: u16,
        month: u8,
        day: u8,
        hour: u8,
        minute: u8,
        second: u8,
        micros: u32,
        /// Offset from UTC in minutes, as on the wire; must be within ±14:00 (±840 minutes).
        offset_minutes: i16,
    },
}

/// A parameter value together with its wire type.
#[derive(Debug, Clone, PartialEq)]
pub struct Param<'a> {
    data: ParamData<'a>,
    kind: ParamKind,
}

impl<'a> Param<'a> {
    /// SQL `NULL`; the wire type is `MYSQL_TYPE_NULL`.
    pub fn null() -> Self {
        Self {
            data: ParamData::Null,
            kind: ParamKind::Typed(ParamType::Null),
        }
    }

    /// SQL `NULL` with an explicit wire type.
    ///
    /// The server ignores the type of a `NULL` parameter, but `NEW_PARAMS_BOUND = 0` reuses the
    /// type from the previous execute. Use this method when a nullable column must keep stable
    /// metadata across a stream (for example, `null_as(ParamType::VarString)`).
    pub fn null_as(ty: ParamType) -> Self {
        Self {
            data: ParamData::Null,
            kind: ParamKind::Typed(ty),
        }
    }

    /// String in the connection encoding (`MYSQL_TYPE_VAR_STRING`).
    pub fn bytes(value: impl Into<Cow<'a, [u8]>>) -> Self {
        Self::with_bytes(ParamType::VarString, value)
    }

    /// Binary data (`MYSQL_TYPE_BLOB`, binary collation).
    pub fn blob(value: impl Into<Cow<'a, [u8]>>) -> Self {
        Self::with_bytes(ParamType::Blob, value)
    }

    /// JSON value; `MYSQL_TYPE_JSON` on MySQL, `MYSQL_TYPE_VAR_STRING` on MariaDB.
    pub fn json(value: impl Into<Cow<'a, [u8]>>) -> Self {
        Self::with_bytes(ParamType::Json, value)
    }

    fn with_bytes(ty: ParamType, value: impl Into<Cow<'a, [u8]>>) -> Self {
        Self {
            data: ParamData::Bytes(value.into()),
            kind: ParamKind::Typed(ty),
        }
    }

    /// Signed integer; `LONGLONG` by default.
    pub fn int(value: i64) -> Self {
        Self {
            data: ParamData::Int(value),
            kind: ParamKind::Typed(ParamType::LongLong),
        }
    }

    /// Unsigned integer; `LONGLONG` with the `UNSIGNED` flag by default.
    pub fn uint(value: u64) -> Self {
        Self {
            data: ParamData::UInt(value),
            kind: ParamKind::Typed(ParamType::ULongLong),
        }
    }

    pub fn float(value: f32) -> Self {
        Self {
            data: ParamData::Float(value),
            kind: ParamKind::Typed(ParamType::Float),
        }
    }

    pub fn double(value: f64) -> Self {
        Self {
            data: ParamData::Double(value),
            kind: ParamKind::Typed(ParamType::Double),
        }
    }

    /// Decimal value as a string (`MYSQL_TYPE_NEWDECIMAL`).
    pub fn decimal(value: impl Into<Cow<'a, [u8]>>) -> Self {
        Self::with_bytes(ParamType::Decimal, value)
    }

    pub fn date(year: u16, month: u8, day: u8) -> Self {
        Self {
            data: ParamData::Date { year, month, day },
            kind: ParamKind::Typed(ParamType::Date),
        }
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
        Self {
            data: ParamData::DateTime {
                year,
                month,
                day,
                hour,
                minute,
                second,
                micros,
            },
            kind: ParamKind::Typed(ParamType::DateTime),
        }
    }

    /// Datetime with a time zone offset (the 13-byte `MYSQL_TIMESTAMP_DATETIME_TZ` form).
    ///
    /// **MySQL only**: MySQL 8.0.19+ converts the value from `offset_minutes` to the session
    /// time zone before using it. Other servers, including MariaDB, accept the parameter but
    /// ignore the offset and use the local wall time as is.
    ///
    /// `offset_minutes` is measured in minutes, like in the binary protocol (the C API and
    /// `chrono` work in seconds, so pass `offset_seconds / 60`). It must be within ±14:00
    /// (±840 minutes); the date must be non-zero (`month` and `day` at least 1) because the
    /// server cannot convert a zero date between time zones. These constraints are checked when
    /// the parameter is added to a builder.
    #[allow(clippy::too_many_arguments)]
    pub fn datetime_tz(
        year: u16,
        month: u8,
        day: u8,
        hour: u8,
        minute: u8,
        second: u8,
        micros: u32,
        offset_minutes: i16,
    ) -> Self {
        Self {
            data: ParamData::DateTimeTz {
                year,
                month,
                day,
                hour,
                minute,
                second,
                micros,
                offset_minutes,
            },
            kind: ParamKind::Typed(ParamType::DateTime),
        }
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
        Self {
            data: ParamData::Time {
                negative,
                days,
                hours,
                minutes,
                seconds,
                micros,
            },
            kind: ParamKind::Typed(ParamType::Time),
        }
    }

    /// Changes the logical type, checking compatibility and the value range.
    ///
    /// For example, `Param::int(42).as_type(ParamType::Long)` re-encodes the value as
    /// 4 bytes, while `Param::int(1 << 40).as_type(ParamType::Long)` returns
    /// [`ParamError::OutOfRange`].
    pub fn as_type(self, ty: ParamType) -> Result<Self, ParamError> {
        let Self { data, kind } = self;

        let data = match kind {
            ParamKind::Typed(current) => convert_data(data, current, ty)?,
            ParamKind::Raw(_) => {
                return Err(ParamError::IncompatibleType { ty, kind: "raw" });
            }
        };

        Ok(Self {
            data,
            kind: ParamKind::Typed(ty),
        })
    }

    /// Empty value with the given logical type.
    pub(crate) fn empty(ty: ParamType) -> Self {
        Self {
            data: ParamData::Bytes(Cow::Borrowed(&[])),
            kind: ParamKind::Typed(ty),
        }
    }

    /// NULL parameter with the given wire type.
    ///
    /// Used by deserialization of commands without long data.
    pub(crate) fn raw_null(wire_type: WireType) -> Self {
        Self {
            data: ParamData::Null,
            kind: ParamKind::Raw(wire_type),
        }
    }

    /// Empty value with the given wire type; used for long data markers.
    pub(crate) fn raw_empty(wire_type: WireType) -> Self {
        Self {
            data: ParamData::Bytes(Cow::Borrowed(&[])),
            kind: ParamKind::Raw(wire_type),
        }
    }

    /// Escape hatch: the bytes are written to the values section as is.
    ///
    /// `value` must already be encoded exactly as the server expects for `wire_type`: strings
    /// and temporal values are prefixed with their length, which the server reads as a
    /// length-encoded integer.
    ///
    /// It only checks that the declared size matches the bytes and reports a mismatch as
    /// [`BulkExecuteError::InvalidRawValue`](crate::packets::bulk_execute::BulkExecuteError::InvalidRawValue).
    /// Long data is not supported for raw parameters.
    pub fn raw(wire_type: WireType, value: impl Into<Cow<'a, [u8]>>) -> Self {
        Self {
            data: ParamData::Bytes(value.into()),
            kind: ParamKind::Raw(wire_type),
        }
    }

    /// Returns the parameter data.
    pub fn data(&self) -> &ParamData<'a> {
        &self.data
    }

    /// Returns the logical type, or `None` for a raw parameter.
    pub fn param_type(&self) -> Option<ParamType> {
        match &self.kind {
            ParamKind::Typed(ty) => Some(*ty),
            ParamKind::Raw(_) => None,
        }
    }

    /// Converts the parameter into a [`Value`].
    ///
    /// Typed parameters are converted directly. Raw parameters (including the ones produced by command
    /// deserialization) are decoded from their wire bytes using the stored column type;
    /// unsupported types and malformed bytes are reported as errors, namely
    /// the [`ParamData::DateTimeTz`] parameter since [`Value`] has no place for a time zone offset,
    /// and applying it requires the session time zone, which the client does not know.
    pub fn value(&self) -> io::Result<Value> {
        match &self.data {
            ParamData::Null => Ok(Value::NULL),
            ParamData::Bytes(data) => match &self.kind {
                ParamKind::Raw(wire_type) => decode_raw_value(*wire_type, data),
                ParamKind::Typed(_) => Ok(Value::Bytes(data.to_vec())),
            },
            ParamData::Int(value) => Ok(Value::Int(*value)),
            ParamData::UInt(value) => Ok(Value::UInt(*value)),
            ParamData::Float(value) => Ok(Value::Float(*value)),
            ParamData::Double(value) => Ok(Value::Double(*value)),
            ParamData::Date { year, month, day } => {
                Ok(Value::Date(*year, *month, *day, 0, 0, 0, 0))
            }
            ParamData::DateTime {
                year,
                month,
                day,
                hour,
                minute,
                second,
                micros,
            } => Ok(Value::Date(
                *year, *month, *day, *hour, *minute, *second, *micros,
            )),
            ParamData::Time {
                negative,
                days,
                hours,
                minutes,
                seconds,
                micros,
            } => Ok(Value::Time(
                *negative, *days, *hours, *minutes, *seconds, *micros,
            )),
            ParamData::DateTimeTz { .. } => Err(datetime_tz_value_error()),
        }
    }

    pub(crate) fn is_raw(&self) -> bool {
        matches!(&self.kind, ParamKind::Raw(_))
    }

    pub(crate) fn wire_type(&self, flavor: ServerFlavor) -> WireType {
        self.kind.wire_type(flavor)
    }

    pub(crate) fn inline_len(&self, column_type: ColumnType) -> usize {
        match &self.kind {
            ParamKind::Raw(_) => match &self.data {
                ParamData::Bytes(data) => data.len(),
                _ => 0,
            },
            ParamKind::Typed(_) => self.data.encoded_len(column_type),
        }
    }

    pub(crate) fn validate(&self) -> Result<(), &'static str> {
        match &self.data {
            ParamData::Date { month, day, .. } => {
                validate_date(*month, *day)?;
            }
            ParamData::DateTime {
                month,
                day,
                hour,
                minute,
                second,
                micros,
                ..
            } => {
                validate_date(*month, *day)?;
                if *hour > 23 {
                    return Err("hour");
                }
                if *minute > 59 {
                    return Err("minute");
                }
                if *second > 59 {
                    return Err("second");
                }
                if *micros >= 1_000_000 {
                    return Err("micros");
                }
            }
            ParamData::DateTimeTz {
                month,
                day,
                hour,
                minute,
                second,
                micros,
                offset_minutes,
                ..
            } => {
                // The server cannot convert a value without a date between time zones.
                if *month == 0 || *day == 0 {
                    return Err(if *month == 0 { "month" } else { "day" });
                }
                validate_date(*month, *day)?;
                if *hour > 23 {
                    return Err("hour");
                }
                if *minute > 59 {
                    return Err("minute");
                }
                if *second > 59 {
                    return Err("second");
                }
                if *micros >= 1_000_000 {
                    return Err("micros");
                }
                if *offset_minutes < -MAX_TIME_ZONE_OFFSET_MINUTES
                    || *offset_minutes > MAX_TIME_ZONE_OFFSET_MINUTES
                {
                    return Err("offset_minutes");
                }
            }
            ParamData::Time {
                hours,
                minutes,
                seconds,
                micros,
                ..
            } => {
                if *hours > 23 {
                    return Err("hours");
                }
                if *minutes > 59 {
                    return Err("minutes");
                }
                if *seconds > 59 {
                    return Err("seconds");
                }
                if *micros >= 1_000_000 {
                    return Err("micros");
                }
            }
            _ => {}
        }

        Ok(())
    }

    pub(crate) fn serialize_value(&self, column_type: ColumnType, buf: &mut Vec<u8>) {
        match &self.data {
            ParamData::Null => {}
            ParamData::Bytes(data) if self.is_raw() => buf.put_slice(data),
            ParamData::Bytes(data) => buf.put_lenenc_str(data),
            ParamData::Int(value) => match int_width(column_type) {
                Some(1) => buf.put_i8(*value as i8),
                Some(2) => buf.put_i16_le(*value as i16),
                Some(4) => buf.put_i32_le(*value as i32),
                Some(8) => buf.put_i64_le(*value),
                _ => debug_assert!(false, "invalid integer column type {column_type:?}"),
            },
            ParamData::UInt(value) => match int_width(column_type) {
                Some(1) => buf.put_u8(*value as u8),
                Some(2) => buf.put_u16_le(*value as u16),
                Some(4) => buf.put_u32_le(*value as u32),
                Some(8) => buf.put_u64_le(*value),
                _ => debug_assert!(false, "invalid integer column type {column_type:?}"),
            },
            ParamData::Float(value) => {
                if column_type == ColumnType::MYSQL_TYPE_DOUBLE {
                    buf.put_f64_le(*value as f64);
                } else {
                    buf.put_f32_le(*value);
                }
            }
            ParamData::Double(value) => buf.put_f64_le(*value),
            ParamData::Date { year, month, day } => {
                put_date(*year, *month, *day, buf);
            }
            ParamData::DateTime {
                year,
                month,
                day,
                hour,
                minute,
                second,
                micros,
            } => {
                put_datetime(*year, *month, *day, *hour, *minute, *second, *micros, buf);
            }
            ParamData::Time {
                negative,
                days,
                hours,
                minutes,
                seconds,
                micros,
            } => {
                put_time(*negative, *days, *hours, *minutes, *seconds, *micros, buf);
            }
            ParamData::DateTimeTz {
                year,
                month,
                day,
                hour,
                minute,
                second,
                micros,
                offset_minutes,
            } => {
                put_datetime_tz(
                    *year,
                    *month,
                    *day,
                    *hour,
                    *minute,
                    *second,
                    *micros,
                    *offset_minutes,
                    buf,
                );
            }
        }
    }
}

impl ParamType {
    pub(crate) fn wire_type(self, flavor: ServerFlavor) -> WireType {
        use ColumnType::*;
        use StmtExecuteParamFlags as Flags;

        let (column_type, flags) = match self {
            ParamType::Null => (MYSQL_TYPE_NULL, Flags::empty()),
            ParamType::Tiny => (MYSQL_TYPE_TINY, Flags::empty()),
            ParamType::Short => (MYSQL_TYPE_SHORT, Flags::empty()),
            ParamType::Long => (MYSQL_TYPE_LONG, Flags::empty()),
            ParamType::LongLong => (MYSQL_TYPE_LONGLONG, Flags::empty()),
            ParamType::UTiny => (MYSQL_TYPE_TINY, Flags::UNSIGNED),
            ParamType::UShort => (MYSQL_TYPE_SHORT, Flags::UNSIGNED),
            ParamType::ULong => (MYSQL_TYPE_LONG, Flags::UNSIGNED),
            ParamType::ULongLong => (MYSQL_TYPE_LONGLONG, Flags::UNSIGNED),
            ParamType::Float => (MYSQL_TYPE_FLOAT, Flags::empty()),
            ParamType::Double => (MYSQL_TYPE_DOUBLE, Flags::empty()),
            ParamType::Decimal => (MYSQL_TYPE_NEWDECIMAL, Flags::empty()),
            ParamType::Date => (MYSQL_TYPE_DATE, Flags::empty()),
            ParamType::DateTime => (MYSQL_TYPE_DATETIME, Flags::empty()),
            ParamType::Timestamp => (MYSQL_TYPE_TIMESTAMP, Flags::empty()),
            ParamType::Time => (MYSQL_TYPE_TIME, Flags::empty()),
            ParamType::VarString => (MYSQL_TYPE_VAR_STRING, Flags::empty()),
            ParamType::String => (MYSQL_TYPE_STRING, Flags::empty()),
            ParamType::Blob => (MYSQL_TYPE_BLOB, Flags::empty()),
            ParamType::Json => match flavor {
                ServerFlavor::MySql => (MYSQL_TYPE_JSON, Flags::empty()),
                ServerFlavor::MariaDb => (MYSQL_TYPE_VAR_STRING, Flags::empty()),
            },
        };

        WireType::new(column_type, flags)
    }
}

impl ParamData<'_> {
    pub(crate) fn is_null(&self) -> bool {
        matches!(self, ParamData::Null)
    }

    fn encoded_len(&self, column_type: ColumnType) -> usize {
        match self {
            ParamData::Null => 0,
            ParamData::Bytes(data) => lenenc_str_len(data) as usize,
            ParamData::Int(_) | ParamData::UInt(_) => int_width(column_type).unwrap_or_default(),
            ParamData::Float(_) => {
                if column_type == ColumnType::MYSQL_TYPE_DOUBLE {
                    8
                } else {
                    4
                }
            }
            ParamData::Double(_) => 8,
            ParamData::Date { year, month, day } => {
                if *year == 0 && *month == 0 && *day == 0 {
                    1
                } else {
                    5
                }
            }
            ParamData::DateTime {
                year,
                month,
                day,
                hour,
                minute,
                second,
                micros,
            } => match datetime_form(*year, *month, *day, *hour, *minute, *second, *micros) {
                0 => 1,
                4 => 5,
                7 => 8,
                _ => 12,
            },
            ParamData::Time {
                days,
                hours,
                minutes,
                seconds,
                micros,
                ..
            } => match time_form(*days, *hours, *minutes, *seconds, *micros) {
                0 => 1,
                8 => 9,
                _ => 13,
            },
            ParamData::DateTimeTz { .. } => 14,
        }
    }
}

fn convert_data<'a>(
    data: ParamData<'a>,
    current: ParamType,
    ty: ParamType,
) -> Result<ParamData<'a>, ParamError> {
    use ParamData::*;
    use ParamType as T;

    let kind = data.kind_name();
    let incompatible = || ParamError::IncompatibleType { ty, kind };

    match data {
        Null => match ty {
            // Keep `null_as(ty)` idempotent.
            _ if ty == current || ty == T::Null => Ok(Null),
            _ => Err(incompatible()),
        },
        Bytes(value) => match ty {
            T::VarString | T::String | T::Blob | T::Json | T::Decimal => Ok(Bytes(value)),
            _ => Err(incompatible()),
        },
        Int(value) => match ty {
            T::Tiny => {
                check_range(value, i8::MIN as i64, i8::MAX as i64, ty)?;
                Ok(Int(value))
            }
            T::Short => {
                check_range(value, i16::MIN as i64, i16::MAX as i64, ty)?;
                Ok(Int(value))
            }
            T::Long => {
                check_range(value, i32::MIN as i64, i32::MAX as i64, ty)?;
                Ok(Int(value))
            }
            T::LongLong => Ok(Int(value)),
            T::UTiny => {
                check_range(value, 0, u8::MAX as i64, ty)?;
                Ok(UInt(value as u64))
            }
            T::UShort => {
                check_range(value, 0, u16::MAX as i64, ty)?;
                Ok(UInt(value as u64))
            }
            T::ULong => {
                check_range(value, 0, u32::MAX as i64, ty)?;
                Ok(UInt(value as u64))
            }
            T::ULongLong => {
                check_range(value, 0, i64::MAX, ty)?;
                Ok(UInt(value as u64))
            }
            _ => Err(incompatible()),
        },
        UInt(value) => match ty {
            T::UTiny => {
                check_range(value, 0, u8::MAX as u64, ty)?;
                Ok(UInt(value))
            }
            T::UShort => {
                check_range(value, 0, u16::MAX as u64, ty)?;
                Ok(UInt(value))
            }
            T::ULong => {
                check_range(value, 0, u32::MAX as u64, ty)?;
                Ok(UInt(value))
            }
            T::ULongLong => Ok(UInt(value)),
            _ => Err(incompatible()),
        },
        Float(value) => match ty {
            T::Float => Ok(Float(value)),
            T::Double => Ok(Double(value as f64)),
            _ => Err(incompatible()),
        },
        Double(value) => match ty {
            T::Double => Ok(Double(value)),
            _ => Err(incompatible()),
        },
        Date { year, month, day } => match ty {
            T::Date => Ok(Date { year, month, day }),
            T::DateTime | T::Timestamp => Ok(DateTime {
                year,
                month,
                day,
                hour: 0,
                minute: 0,
                second: 0,
                micros: 0,
            }),
            _ => Err(incompatible()),
        },
        DateTime {
            year,
            month,
            day,
            hour,
            minute,
            second,
            micros,
        } => match ty {
            T::DateTime | T::Timestamp => Ok(DateTime {
                year,
                month,
                day,
                hour,
                minute,
                second,
                micros,
            }),
            T::Date if hour == 0 && minute == 0 && second == 0 && micros == 0 => {
                Ok(Date { year, month, day })
            }
            _ => Err(incompatible()),
        },
        DateTimeTz {
            year,
            month,
            day,
            hour,
            minute,
            second,
            micros,
            offset_minutes,
        } => match ty {
            T::DateTime | T::Timestamp => Ok(DateTimeTz {
                year,
                month,
                day,
                hour,
                minute,
                second,
                micros,
                offset_minutes,
            }),
            _ => Err(incompatible()),
        },
        Time {
            negative,
            days,
            hours,
            minutes,
            seconds,
            micros,
        } => match ty {
            T::Time => Ok(Time {
                negative,
                days,
                hours,
                minutes,
                seconds,
                micros,
            }),
            _ => Err(incompatible()),
        },
    }
}

impl ParamData<'_> {
    fn kind_name(&self) -> &'static str {
        match self {
            ParamData::Null => "null",
            ParamData::Bytes(_) => "bytes",
            ParamData::Int(_) => "int",
            ParamData::UInt(_) => "uint",
            ParamData::Float(_) => "float",
            ParamData::Double(_) => "double",
            ParamData::Date { .. } => "date",
            ParamData::DateTime { .. } => "datetime",
            ParamData::DateTimeTz { .. } => "datetime_tz",
            ParamData::Time { .. } => "time",
        }
    }
}

fn check_range<T>(value: T, min: T, max: T, ty: ParamType) -> Result<(), ParamError>
where
    T: PartialOrd,
{
    if value < min || value > max {
        Err(ParamError::OutOfRange { ty })
    } else {
        Ok(())
    }
}

fn validate_date(month: u8, day: u8) -> Result<(), &'static str> {
    if month > 12 {
        return Err("month");
    }
    if day > 31 {
        return Err("day");
    }
    if month == 0 && day != 0 {
        return Err("day");
    }
    Ok(())
}

fn int_width(column_type: ColumnType) -> Option<usize> {
    use ColumnType::*;

    match column_type {
        MYSQL_TYPE_TINY => Some(1),
        MYSQL_TYPE_SHORT => Some(2),
        MYSQL_TYPE_LONG => Some(4),
        MYSQL_TYPE_LONGLONG => Some(8),
        _ => None,
    }
}

fn datetime_form(
    year: u16,
    month: u8,
    day: u8,
    hour: u8,
    minute: u8,
    second: u8,
    micros: u32,
) -> u8 {
    if year == 0 && month == 0 && day == 0 && hour == 0 && minute == 0 && second == 0 && micros == 0
    {
        0
    } else if hour == 0 && minute == 0 && second == 0 && micros == 0 {
        4
    } else if micros == 0 {
        7
    } else {
        11
    }
}

fn time_form(days: u32, hours: u8, minutes: u8, seconds: u8, micros: u32) -> u8 {
    if days == 0 && hours == 0 && minutes == 0 && seconds == 0 && micros == 0 {
        0
    } else if micros == 0 {
        8
    } else {
        12
    }
}

fn put_date(year: u16, month: u8, day: u8, buf: &mut Vec<u8>) {
    if year == 0 && month == 0 && day == 0 {
        buf.put_u8(0);
    } else {
        buf.put_u8(4);
        buf.put_u16_le(year);
        buf.put_u8(month);
        buf.put_u8(day);
    }
}

#[allow(clippy::too_many_arguments)]
fn put_datetime(
    year: u16,
    month: u8,
    day: u8,
    hour: u8,
    minute: u8,
    second: u8,
    micros: u32,
    buf: &mut Vec<u8>,
) {
    let form = datetime_form(year, month, day, hour, minute, second, micros);
    buf.put_u8(form);

    match form {
        0 => {}
        4 => {
            buf.put_u16_le(year);
            buf.put_u8(month);
            buf.put_u8(day);
        }
        7 => {
            buf.put_u16_le(year);
            buf.put_u8(month);
            buf.put_u8(day);
            buf.put_u8(hour);
            buf.put_u8(minute);
            buf.put_u8(second);
        }
        _ => {
            buf.put_u16_le(year);
            buf.put_u8(month);
            buf.put_u8(day);
            buf.put_u8(hour);
            buf.put_u8(minute);
            buf.put_u8(second);
            buf.put_u32_le(micros);
        }
    }
}

/// The documented time zone offset range, in minutes (±14:00).
///
/// This is the range of offsets in datetime literals and of the `time_zone` variable, and the C
/// API asserts it (in seconds) when it encodes the 13-byte form. The server itself accepts any
/// signed 16-bit minute value in a binary parameter and only fails when the converted value does
/// not fit.
const MAX_TIME_ZONE_OFFSET_MINUTES: i16 = 14 * 60;

/// Writes the 13-byte datetime form with a time zone offset (MySQL only).
#[allow(clippy::too_many_arguments)]
fn put_datetime_tz(
    year: u16,
    month: u8,
    day: u8,
    hour: u8,
    minute: u8,
    second: u8,
    micros: u32,
    offset_minutes: i16,
    buf: &mut Vec<u8>,
) {
    buf.put_u8(13);
    buf.put_u16_le(year);
    buf.put_u8(month);
    buf.put_u8(day);
    buf.put_u8(hour);
    buf.put_u8(minute);
    buf.put_u8(second);
    buf.put_u32_le(micros);
    buf.put_i16_le(offset_minutes);
}

#[allow(clippy::too_many_arguments)]
fn put_time(
    negative: bool,
    days: u32,
    hours: u8,
    minutes: u8,
    seconds: u8,
    micros: u32,
    buf: &mut Vec<u8>,
) {
    let form = time_form(days, hours, minutes, seconds, micros);
    buf.put_u8(form);

    match form {
        0 => {}
        8 => {
            buf.put_u8(u8::from(negative));
            buf.put_u32_le(days);
            buf.put_u8(hours);
            buf.put_u8(minutes);
            buf.put_u8(seconds);
        }
        _ => {
            buf.put_u8(u8::from(negative));
            buf.put_u32_le(days);
            buf.put_u8(hours);
            buf.put_u8(minutes);
            buf.put_u8(seconds);
            buf.put_u32_le(micros);
        }
    }
}
fn datetime_tz_value_error() -> io::Error {
    io::Error::new(
        io::ErrorKind::InvalidInput,
        "datetime with a time zone offset cannot be converted into Value",
    )
}

/// Decodes raw parameter wire bytes into a [`Value`].
fn decode_raw_value(wire_type: WireType, data: &[u8]) -> io::Result<Value> {
    if matches!(
        wire_type.column_type(),
        ColumnType::MYSQL_TYPE_DATETIME | ColumnType::MYSQL_TYPE_TIMESTAMP
    ) && data.first() == Some(&13)
    {
        return Err(datetime_tz_value_error());
    }

    let mut column_flags = ColumnFlags::empty();
    column_flags.set(ColumnFlags::UNSIGNED_FLAG, wire_type.is_unsigned());

    let mut buf = ParseBuf(data);
    let value = ValueDeserializer::<BinValue>::deserialize(
        (wire_type.column_type(), column_flags),
        &mut buf,
    )?
    .0;

    if !buf.is_empty() {
        return Err(io::Error::new(
            io::ErrorKind::InvalidData,
            "trailing bytes after the parameter value",
        ));
    }

    Ok(value)
}

impl<'a> From<&'a Value> for Param<'a> {
    fn from(value: &'a Value) -> Self {
        match value {
            Value::NULL => Self::null(),
            Value::Bytes(value) => Self::bytes(value.as_slice()),
            Value::Int(value) => Self::int(*value),
            Value::UInt(value) => Self::uint(*value),
            Value::Float(value) => Self::float(*value),
            Value::Double(value) => Self::double(*value),
            Value::Date(year, month, day, hour, minute, second, micros) => {
                Self::datetime(*year, *month, *day, *hour, *minute, *second, *micros)
            }
            Value::Time(negative, days, hours, minutes, seconds, micros) => {
                Self::time(*negative, *days, *hours, *minutes, *seconds, *micros)
            }
        }
    }
}

impl From<Value> for Param<'static> {
    fn from(value: Value) -> Self {
        match value {
            Value::NULL => Self::null(),
            Value::Bytes(value) => Self::bytes(value),
            Value::Int(value) => Self::int(value),
            Value::UInt(value) => Self::uint(value),
            Value::Float(value) => Self::float(value),
            Value::Double(value) => Self::double(value),
            Value::Date(year, month, day, hour, minute, second, micros) => {
                Self::datetime(year, month, day, hour, minute, second, micros)
            }
            Value::Time(negative, days, hours, minutes, seconds, micros) => {
                Self::time(negative, days, hours, minutes, seconds, micros)
            }
        }
    }
}

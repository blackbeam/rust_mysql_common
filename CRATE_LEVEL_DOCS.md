This crate is an implementation of basic MySql protocol primitives.

This crate:

* defines basic MySql constants;
* implements necessary functionality for MySql `cached_sha2_password`,
  `mysql_native_password` and legacy authentication plugins;
* implements helper traits for MySql protocol IO;
* implements support of named parameters for prepared statements;
* implements parsers for a subset of MySql/MariaDb protocol packets (including binlog packets);
* defines rust representation of MySql/MariaDb protocol values and rows;
* implements conversion between MySql values and rust types, between MySql rows and tuples
  of rust types.
* implements [FromRow and FromValue derive macros][2]

## Supported rust types

Crate offers conversion from/to MySql values for following types (please see MySql documentation
on supported ranges for numeric types). Following table refers to MySql protocol types
(see `Value` struct) and not to MySql column types. Please see [MySql documentation][1] for
column and protocol type correspondence:

| Type                                 | Notes                                                     |
| ------------------------------------ | -------------------------------------------------------   |
| `{i,u}8..{i,u}128`, `{i,u}size`      | MySql int/uint will be converted, bytes will be parsed.<br>⚠️ Note that range of `{i,u}128` is greater than supported by MySql integer types but it'll be serialized anyway (as decimal bytes string). |
| `f32`                                | MySql float will be converted to `f32`, bytes will be parsed as `f32`.<br>⚠️ MySql double won't be converted to `f32` to avoid precision loss (see #17) |
| `f64`                                | MySql float and double will be converted to `f64`, bytes will be parsed as `f64`. |
| `bool`                               | MySql int {`0`, `1`} or bytes {`"0x30"`, `"0x31"`}        |
| `Vec<u8>`                            | MySql bytes                                               |
| `String`                             | MySql bytes parsed as utf8                                |
| `Duration` (`std` and `time`)        | MySql time or bytes parsed as MySql time string           |
| [`time::PrimitiveDateTime`] (v0.2.x) | MySql date time or bytes parsed as MySql date time string (⚠️ lossy! microseconds are ignored)           |
| [`time::Date`] (v0.2.x)              | MySql date or bytes parsed as MySql date string (⚠️ lossy! microseconds are ignored)           |
| [`time::Time`] (v0.2.x)              | MySql time or bytes parsed as MySql time string (⚠️ lossy! microseconds are ignored)           |
| [`time::Duration`] (v0.2.x)          | MySql time or bytes parsed as MySql time string           |
| [`time::PrimitiveDateTime`] (v0.3.x) | MySql date time or bytes parsed as MySql date time string (⚠️ lossy! microseconds are ignored)           |
| [`time::Date`] (v0.3.x)              | MySql date or bytes parsed as MySql date string (⚠️ lossy! microseconds are ignored)           |
| [`time::Time`] (v0.3.x)              | MySql time or bytes parsed as MySql time string (⚠️ lossy! microseconds are ignored)           |
| [`time::Duration`] (v0.3.x)          | MySql time or bytes parsed as MySql time string           |
| [`chrono::NaiveTime`]                | MySql date or bytes parsed as MySql date string           |
| [`chrono::NaiveDate`]                | MySql date or bytes parsed as MySql date string           |
| [`chrono::NaiveDateTime`]            | MySql date or bytes parsed as MySql date string           |
| [`uuid::Uuid`]                       | MySql bytes parsed using `Uuid::from_slice`               |
| [`serde_json::Value`]                | MySql bytes parsed using `serde_json::from_str`           |
| `mysql_common::Deserialized<T : DeserializeOwned>` | MySql bytes parsed using `serde_json::from_str` |
| `Option<T: FromValue>`               | Must be used for nullable columns to avoid errors         |
| [`rust_decimal::Decimal`]            | MySql int, uint or bytes parsed using `Decimal::from_str`.<br>⚠️ Note that this type doesn't support full range of MySql `DECIMAL` type. |
| [`bigdecimal::BigDecimal`]           | MySql int, uint, floats or bytes parsed using `BigDecimal::parse_bytes`.<br>⚠️ Note that range of this type is greater than supported by MySql `DECIMAL` type but it'll be serialized anyway. |
| `num_bigint::{BigInt, BigUint}`      | MySql int, uint or bytes parsed using `_::parse_bytes`.<br>⚠️ Note that range of this type is greater than supported by MySql integer types but it'll be serialized anyway (as decimal bytes string). |

Also crate provides from-row conversion for the following list of types (see `FromRow` trait):

| Type                                            | Notes                                             |
| ----------------------------------------------- | ------------------------------------------------- |
| `Row`                                           | Trivial conversion for `Row` itself.              |
| `T: FromValue`                                  | For rows with a single column.                    |
| `(T1: FromValue [, ..., T12: FromValue])`       | Row to a tuple of arity 1-12.                     |
| [`frunk::hlist::HList`] types                   | Useful to overcome tuple arity limitation         |

## Supproted auth plugins

Auth plugins are implemented as state machines and exposed as [`AuthProc`] dispatcher
implementing the [`ChallengeResponsePlugin`] trait.

[`AuthProc`]: crate::auth::plugins::AuthProc
[`ChallengeResponsePlugin`]: crate::auth::plugins::ChallengeResponsePlugin

| Name                  | Notes                                                                                |
| --------------------- | ------------------------------------------------------------------------------------ |
| CachingSha2Password   | Default MySql plugin since v8                                                        |
| Parsec                | The most recent MariaDb plugin (behind `client_parsec` feature)                      |
| MysqlNativePassword   | Classic MySql/MariaDb authentication plugin                                          |
| Sha256Password        | An improvement over MysqlNativePassword introduced in v5.6 and deprecated in v8.0.16 |
| ClientEd25519         | Relatively new but controversial MariaDb plugin (behind `client_ed25519` feature)    |
| MysqlOldPassword      | Old md5-based MySql authentication plugin replaced by MysqlNativePassword            |
| MysqlClearPassword    | Client-side plugin that sends the password in clear text                             |

## Crate features

| Feature          | Description                                          | Default |
| ---------------- | ---------------------------------------------------- | ------- |
| `bigdecimal`     | Enables `bigdecimal` >=0.3.x, <0.5.x types support   | 🔴      |
| `chrono`         | Enables `chrono` types support                       | 🔴      |
| `rust_decimal`   | Enables `rust_decimal` types support                 | 🔴      |
| `time`           | Enables `time` v0.3.x types support                  | 🔴      |
| `frunk`          | Enables `FromRow` for `frunk::Hlist!` types          | 🔴      |
| `derive`         | Enables [`FromValue` and `FromRow` derive macros][2] | 🟢      |
| `compression-zlib` | Enables the compressed protocol with zlib       | 🟢      |
| `compression-zstd` | Enables the compressed protocol with zstd       | 🔴      |
| `binlog`         | Binlog-related functionality                         | 🔴      |
| `builtin_crypto` | Built-in crypto primitives used by `mysql_native_password`, `caching_sha2_password` and `sha256_password` | 🟢      |
| `client_ed25519` | Enables [ed25519] authentication plugin support      | 🔴      |
| `client_parsec`  | Enables [parsec] authentication plugin support       | 🔴      |
| `zeroize`        | Best-effort wiping of the packet codec's buffers     | 🔴      |

> `compression-zlib` does not select a `flate2` backend by itself. Default
> features use `flate2/zlib`; if you disable default features, enable one of
> `flate2/zlib`, `flate2/rust_backend`, `flate2/zlib-ng`, etc. together with
> `compression-zlib`. `compression-zstd` is opt-in and requires MySQL 8.0.18+.

### Compression negotiation

`Compression` selects the algorithm and its level: `Compression::zlib(level)`
(0..=9, default 6) or `Compression::zstd(level)` (1..=22, default 3).
`Compression::None` uses the compressed protocol framing with uncompressed
payloads. The algorithm is negotiated per connection through
`CLIENT_COMPRESS` (zlib) or `CLIENT_ZSTD_COMPRESSION_ALGORITHM` (zstd); see
`CompressionAlgorithm::capability()`. If a client advertises both flags, MySQL
prefers zlib.

`HandshakeResponse::with_compression(compression)` sets exactly one capability
flag (clearing the other) and, for zstd, stores the compression level that is
sent as the trailing byte of the handshake response. After authentication pass
the same `Compression` value to `PacketCodec::compress`; it returns
`PacketCodecError::FeatureRequired` if the algorithm's Cargo feature is
disabled and `PacketCodecError::InvalidCompressionLevel` if the level is out of
range. `CompressionAlgorithm::is_available()` reports whether an algorithm is
compiled in.

Without the `builtin_crypto` feature the crate links no digest or cipher implementation.
The `mysql_native_password`, `caching_sha2_password`, `sha256_password` and [parsec] plugins
then return `Error::FeatureRequired`, and the built-in helpers (such as `crypto::encrypt`)
are not available, unless a `CryptoProvider` is supplied. A host that needs its own
digests, KDF, signatures or RSA can implement `CryptoProvider` and keep using the
shipped plugins through `AuthPlugin::init_with_provider` (or the
`*_with_crypto_provider` constructors), even with the `builtin_crypto` feature disabled

`client_parsec` uses the provider for its PBKDF2, Ed25519 and random operations and
brings the `pbkdf2` and `ed25519-dalek` dependencies with it. Without `client_parsec`
the built-in provider does not include PBKDF2 or Ed25519 and the corresponding
operations return an error. `client_ed25519` does not use the provider: it uses the
SHA-512 digest of the password as an already-expanded Ed25519 key, which standard
seed-based Ed25519 APIs do not accept, so it keeps its own `curve25519-dalek`
implementation.

[ed25519]: https://mariadb.com/kb/en/authentication-plugin-ed25519/
[parsec]: https://mariadb.com/kb/en/authentication-plugin-parsec/

# Derive Macros

## `FromValue` Derive

Supported derivations:

*   for enum – you should carefully read the [corresponding section of MySql documentation][4].
*   for newtypes (see [New Type Idiom][3]) – given that the wrapped type itself satisfies
    `FromValue`.

### Enums

#### Container attributes:

*  `#[mysql(crate_name = "some_name")]` – overrides an attempt to guess a crate that provides
   required traits
*  `#[mysql(rename_all = ...)]` – rename all the variants according to the given case
   convention. The possible values are "lowercase", "UPPERCASE", "PascalCase", "camelCase",
   "snake_case", "SCREAMING_SNAKE_CASE", "kebab-case", "SCREAMING-KEBAB-CASE"
*  `#[mysql(is_integer)]` – tells derive macro that the value is an integer rather than MySql
   ENUM. Macro won't warn if variants are sparse or greater than u16 and will not try to parse
   textual representation.
*  `#[mysql(is_string)]` – tells derive macro that the value is a string rather than MySql
   ENUM. Macro won't warn if variants are sparse or greater than u16 and will not try to parse
   integer representation.

#### Example

Given `ENUM('x-small', 'small', 'medium', 'large', 'x-large')` on MySql side:

```no_run
# use mysql_common_derive::FromValue;
# use mysql_common::{row::Row, row::convert::from_row};

fn main() {

/// Note: the `crate_name` attribute should not be necessary.
#[derive(FromValue)]
#[mysql(rename_all = "kebab-case", crate_name = "mysql_common")]
#[repr(u8)]
enum Size {
    XSmall = 1,
    Small,
    Medium,
    Large,
    XLarge,
}

fn assert_from_row_works(x: Row) -> Size {
    from_row(x)
}

}
```

### Newtypes

It is expected, that wrapper value satisfies `FromValue` or `deserialize_with` is given.
Also note, that to support `FromRow` the wrapped value must satisfy `Into<Value>` or
`serialize_with` must be given.

#### Container attributes:

*  `#[mysql(crate_name = "some_name")]` – overrides an attempt to guess a crate to import types from
*  `#[mysql(bound = "Foo: Bar, Baz: Quux")]` – use the following additional bounds
*  `#[mysql(deserialize_with = "some::path")]` – use the following function to deserialize
   the wrapped value. Expected signature is `fn (Value) -> Result<Wrapped, FromValueError>`.
*  `#[mysql(serialize_with = "some::path")]` – use the following function to serialize
   the wrapped value. Expected signature is `fn (Wrapped) -> Value`.

#### Example

```no_run
# use mysql_common::{row::Row, row::convert::from_row, prelude::FromValue, value::Value, value::convert::{from_value, FromValueError}};
# use std::convert::TryFrom;

/// Trivial example
#[derive(FromValue)]
# #[mysql(crate_name = "mysql_common")]
struct Inch(i32);

/// Example of a {serialize|deserialize}_with.
#[derive(FromValue)]
# #[mysql(crate_name = "mysql_common")]
#[mysql(deserialize_with = "neg_de", serialize_with = "neg_ser")]
struct Neg(i64);

/// Wrapped generic. Bounds are inferred.
#[derive(FromValue)]
# #[mysql(crate_name = "mysql_common")]
struct Foo<T>(Option<T>);

/// Example of additional bounds.
#[derive(FromValue)]
# #[mysql(crate_name = "mysql_common")]
#[mysql(bound = "'b: 'a, T: 'a, U: From<String>, V: From<u64>")]
struct Bar<'a, 'b, const N: usize, T, U, V>(ComplexTypeToWrap<'a, 'b, N, T, U, V>);

fn assert_from_row_works<'a, 'b, const N: usize, T, U, V>(x: Row) -> (Inch, Neg, Foo<u8>, Bar<'a, 'b, N, T, U, V>)
where 'b: 'a, T: 'a, U: From<String>, V: From<u64>,
{
    from_row(x)
}


// test boilerplate..


/// Dummy complex type with additional bounds on FromValue impl.
struct ComplexTypeToWrap<'a, 'b, const N: usize, T, U, V>([(&'a T, &'b U, V); N]);

struct FakeIr;

impl TryFrom<Value> for FakeIr {
    // ...
#    type Error = FromValueError;
#    fn try_from(v: Value) -> Result<Self, Self::Error> {
#        unimplemented!();
#    }
}

impl<'a, 'b: 'a, const N: usize, T: 'a, U: From<String>, V: From<u64>> From<FakeIr> for ComplexTypeToWrap<'a, 'b, N, T, U, V> {
    // ...
#    fn from(x: FakeIr) -> Self {
#        unimplemented!();
#    }
}

impl From<FakeIr> for Value {
    // ...
#    fn from(x: FakeIr) -> Self {
#        unimplemented!();
#    }
}

impl<'a, 'b: 'a, const N: usize, T: 'a, U: From<String>, V: From<u64>> FromValue for ComplexTypeToWrap<'a, 'b, N, T, U, V> {
    type Intermediate = FakeIr;
}

fn neg_de(v: Value) -> Result<i64, FromValueError> {
    match v {
        Value::Int(x) => Ok(-x),
        Value::UInt(x) => Ok(-(x as i64)),
        x => Err(FromValueError(x)),
    }
}

fn neg_ser(x: i64) -> Value {
    Value::Int(-x)
}

# fn main() {}
```

## `FromRow` Derive

Also defines some constants on the struct:

*  `const TABLE_NAME: &str` – if `table_name` is given
*  `const {}_FIELD: &str` – for each struct field (`{}` is a SCREAMING_SNAKE_CASE representation
   of a struct field name (not a column name))

Supported derivations:

* for a struct with named fields – field name will be used as a column name to search for a value

### Container attributes:

*  `#[mysql(crate_name = "some_name")]` – overrides an attempt to guess a crate that provides
   required traits
*  `#[mysql(rename_all = ...)]` – rename all column names according to the given case
   convention. The possible values are "lowercase", "UPPERCASE", "PascalCase", "camelCase",
   "snake_case", "SCREAMING_SNAKE_CASE", "kebab-case", "SCREAMING-KEBAB-CASE"
*  `#[mysql(table_name = "some_name")]` – defines `pub const TABLE_NAME: &str` on the struct

### Field attributes:

*  `#[mysql(rename = "some_name")]` – overrides column name of a field
*  `#[mysql(json)]` - column will be interpreted as a JSON string containing
   a value of a field type
*  `#[mysql(deserialize_with = "some::path")]` – the following function
   will be used to deserialize the field (instead of `FromValue`). Expected signature is
   `fn (Value) -> Result<T, FromValueError>`.
*  `#[mysql(serialize_with = "some::path")]` – the following function
   will be used to serialize the field (instead of `Into<Value>`). Expected signature is
   `fn (T) -> Value`.

### Example

```
# use mysql_common_derive::FromRow;
# use mysql_common::{
#     constants::ColumnType,
#     packets::Column,
#     prelude::FromValue,
#     row::{Row, new_row},
#     row::convert::from_row,
#     value::Value,
#     value::convert::from_value,
#     FromValueError,
# };
use time::{
    macros::{datetime, offset}, OffsetDateTime, PrimitiveDateTime, UtcOffset,
};

/// Note: the `crate_name` attribute should not be necessary.
#[derive(Debug, PartialEq, Eq, FromRow)]
#[mysql(table_name = "Foos", crate_name = "mysql_common")]
struct Foo {
    id: u64,
    #[mysql(
        serialize_with = "datetime_to_value",
        deserialize_with = "value_to_datetime",
    )]
    ctime: OffsetDateTime,
    #[mysql(json, rename = "def")]
    definition: Bar,
    child: Option<u64>,
}

fn value_to_datetime(value: Value) -> Result<OffsetDateTime, FromValueError> {
    // assume mysql session timezone has been properly set up
    const OFFSET: UtcOffset = offset!(+3);

    let primitive = PrimitiveDateTime::from_value_opt(value)?;
    Ok(primitive.assume_offset(OFFSET))
}

fn datetime_to_value(datetime: OffsetDateTime) -> Value {
    // assume mysql session timezone has been properly set up
    PrimitiveDateTime::new(datetime.date(), datetime.time()).into()
}

#[derive(Debug, serde::Deserialize, PartialEq, Eq)]
enum Bar {
    Left,
    Right,
}

/// Returns the following row:
///
/// ```
/// +----+-----------+-------+------------------------+
/// | id | def       | child | ctime                  |
/// +----+-----------+-------+------------------------+
/// | 42 | '"Right"' | NULL  | '2015-05-15 12:00:00'  |
/// +----+-----------+-------+------------------------+
/// ```
fn get_row() -> Row {
    // ...
#   let values = vec![
#       Value::Int(42),
#       Value::Bytes(b"\"Right\"".as_slice().into()),
#       Value::NULL,
#       Value::Date(2015, 5, 15, 12, 0, 0, 0),
#   ];
#   let columns = vec![
#       Column::new(ColumnType::MYSQL_TYPE_LONG).with_name(b"id"),
#       Column::new(ColumnType::MYSQL_TYPE_BLOB).with_name(b"def"),
#       Column::new(ColumnType::MYSQL_TYPE_NULL).with_name(b"child"),
#       Column::new(ColumnType::MYSQL_TYPE_STRING).with_name(b"ctime"),
#   ];
#   new_row(values, columns.into_boxed_slice().into())
}

# fn main() {
assert_eq!(Foo::TABLE_NAME, "Foos");
assert_eq!(Foo::ID_FIELD, "id");
assert_eq!(Foo::DEFINITION_FIELD, "def");
assert_eq!(Foo::CHILD_FIELD, "child");

let foo = from_row::<Foo>(get_row());
assert_eq!(
    foo,
    Foo {
        id: 42,
        definition: Bar::Right,
        child: None,
        ctime: datetime!(2015-05-15 12:00 +3),
    }
);
# }
```

[1]: https://dev.mysql.com/doc/internals/en/binary-protocol-value.html
[2]: #derive-macros
[3]: https://doc.rust-lang.org/rust-by-example/generics/new_types.html
[4]: https://dev.mysql.com/doc/refman/8.0/en/enum.html

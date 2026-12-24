#![cfg(test)]

use super::*;
use crate::constants::StmtExecuteParamFlags;

fn text(value: &'static str) -> &'static [u8] {
    value.as_bytes()
}

fn serialize<T: MySerialize>(value: &T) -> Vec<u8> {
    let mut buf = Vec::new();
    value.serialize(&mut buf);
    buf
}

fn builder(num_params: u16, max_allowed_packet: usize) -> StmtExecuteRequestBuilder {
    StmtExecuteRequestBuilder::new(max_allowed_packet, num_params, false).unwrap()
}

fn metadata(types: &[WireType]) -> ParamsMetadata {
    ParamsMetadata {
        types: types.to_vec(),
    }
}

fn longlong() -> WireType {
    WireType::new(
        ColumnType::MYSQL_TYPE_LONGLONG,
        StmtExecuteParamFlags::empty(),
    )
}

fn varstring() -> WireType {
    WireType::new(
        ColumnType::MYSQL_TYPE_VAR_STRING,
        StmtExecuteParamFlags::empty(),
    )
}

#[test]
fn builds_empty_request() {
    let request = builder(0, 1024).build(7).unwrap();

    assert_eq!(
        request.into_body(),
        vec![
            Command::COM_STMT_EXECUTE as u8,
            7,
            0,
            0,
            0,
            CursorType::CURSOR_TYPE_NO_CURSOR.bits(),
            1,
            0,
            0,
            0,
        ]
    );
}

#[test]
fn builds_inline_params() {
    let mut builder = builder(2, 1024);
    assert!(
        builder
            .add_param(StmtParam::new(Param::int(1)))
            .unwrap()
            .is_none()
    );
    assert!(
        builder
            .add_param(StmtParam::new(Param::bytes(text("abc"))))
            .unwrap()
            .is_none()
    );

    let request = builder.build(7).unwrap();
    let body = request.body();

    let mut expected = vec![0x17, 7, 0, 0, 0, 0, 1, 0, 0, 0, 0x00, 0x01];
    expected.extend_from_slice(&[0x08, 0, 0xfd, 0]);
    expected.extend_from_slice(&1_i64.to_le_bytes());
    expected.extend_from_slice(&[3, b'a', b'b', b'c']);

    assert_eq!(body, expected);
    assert_eq!(request.metadata().types(), &[longlong(), varstring()]);
    assert!(request.long_data_params().is_empty());
}

#[test]
fn null_sets_bitmap() {
    let mut builder = builder(1, 1024);
    builder
        .add_param(StmtParam::new(Param::null_as(ParamType::VarString)))
        .unwrap();

    let body = builder.build(1).unwrap().into_body();
    assert_eq!(body.len(), 14);
    assert_eq!(&body[10..], &[0x01, 0x01, 0xfd, 0x00]);
}

#[test]
fn long_data_is_returned_and_omitted_from_body() {
    let mut builder = builder(1, 1024);
    let long = builder
        .add_param(StmtParam::new(Param::bytes(text("abcdef"))).long_data(LongDataMode::Always))
        .unwrap()
        .expect("long data parameter");

    assert_eq!(long.index(), 0);
    assert_eq!(
        long.chunks(2)
            .map(|chunk| chunk.to_vec())
            .collect::<Vec<_>>(),
        vec![b"ab".to_vec(), b"cd".to_vec(), b"ef".to_vec()]
    );

    let request = builder.build(1).unwrap();
    assert_eq!(request.body().len(), 14);
    assert_eq!(&request.body()[10..], &[0x00, 0x01, 0xfd, 0x00]);
    assert_eq!(request.long_data_params(), &[0]);
}

#[test]
fn empty_long_data_yields_one_empty_chunk() {
    let mut builder = builder(1, 1024);
    let long = builder
        .add_param(StmtParam::new(Param::bytes(&[][..])).long_data(LongDataMode::Always))
        .unwrap()
        .expect("long data parameter");

    assert_eq!(
        long.chunks(16)
            .map(|chunk| chunk.to_vec())
            .collect::<Vec<_>>(),
        vec![Vec::<u8>::new()]
    );
}

#[test]
fn chunks_clamp_zero_chunk_size() {
    let bytes = [0u8; 4];
    let mut builder = builder(1, 1024);
    let long = builder
        .add_param(StmtParam::new(Param::bytes(&bytes[..])).long_data(LongDataMode::Always))
        .unwrap()
        .expect("long data parameter");

    assert_eq!(
        long.chunks(0).map(|chunk| chunk.len()).collect::<Vec<_>>(),
        vec![1, 1, 1, 1]
    );
}

#[test]
fn auto_demotes_large_value_to_long_data() {
    let value = [0xab; 16];
    let mut builder = builder(1, 24);
    let long = builder
        .add_param(StmtParam::new(Param::bytes(&value[..])))
        .unwrap()
        .expect("long data parameter");

    assert_eq!(long.index(), 0);
    let request = builder.build(1).unwrap();
    assert_eq!(request.body().len(), 14);
}

#[test]
fn never_rejects_large_value() {
    let value = [0xab; 16];
    let mut builder = builder(1, 24);

    assert_eq!(
        builder.add_param(StmtParam::new(Param::bytes(&value[..])).long_data(LongDataMode::Never)),
        Err(StmtExecuteError::PayloadTooLarge {
            needed: 31,
            limit: 24
        })
    );
}

#[test]
fn assume_types_omits_type_array() {
    let mut builder = builder(1, 1024);
    builder.assume_types(&metadata(&[varstring()])).unwrap();
    builder
        .add_param(StmtParam::new(Param::bytes(text("abc"))))
        .unwrap();

    let request = builder.build(3).unwrap();
    assert_eq!(request.body().len(), 16);
    assert_eq!(&request.body()[10..], &[0x00, 0x00, 3, b'a', b'b', b'c']);
    assert_eq!(request.metadata().types(), &[varstring()]);
}

#[test]
fn second_build_reuses_types() {
    let mut builder = builder(1, 1024);
    builder.add_param(StmtParam::new(Param::int(1))).unwrap();
    let first = builder.build(3).unwrap().into_body();
    assert_eq!(
        first,
        vec![
            0x17, 3, 0, 0, 0, 0, 1, 0, 0, 0,    // header
            0x00, // null bitmap
            0x01, // NEW_PARAMS_BOUND
            0x08, 0x00, // LONGLONG
            1, 0, 0, 0, 0, 0, 0, 0 // value
        ]
    );
    assert_eq!(first.len(), 22);

    builder.add_param(StmtParam::new(Param::int(1))).unwrap();
    let second = builder.build(3).unwrap().into_body();
    assert_eq!(
        second,
        vec![
            0x17, 3, 0, 0, 0, 0, 1, 0, 0, 0,    // header
            0x00, // null bitmap
            0x00, // NEW_PARAMS_BOUND
            1, 0, 0, 0, 0, 0, 0, 0 // value
        ]
    );
}

#[test]
fn assume_types_with_other_types_sends_types() {
    let mut builder = builder(1, 1024);
    builder.assume_types(&metadata(&[varstring()])).unwrap();
    builder.add_param(StmtParam::new(Param::int(1))).unwrap();

    let body = builder.build(3).unwrap().into_body();
    assert_eq!(body[11], 1); // NEW_PARAMS_BOUND
    assert_eq!(&body[12..14], &[0x08, 0x00]);
}

#[test]
fn reset_sends_types_again() {
    let mut builder = builder(1, 1024);
    builder.add_param(StmtParam::new(Param::int(1))).unwrap();
    let first = builder.build(3).unwrap().into_body();
    assert_eq!(first[11], 1);

    builder.add_param(StmtParam::new(Param::int(1))).unwrap();
    let second = builder.build(3).unwrap().into_body();
    assert_eq!(second[11], 0);

    builder.reset();
    builder.add_param(StmtParam::new(Param::int(1))).unwrap();
    let third = builder.build(3).unwrap().into_body();
    assert_eq!(third[11], 1);
}

#[test]
fn build_rejects_other_stmt_id() {
    let mut builder = builder(1, 1024);
    builder.add_param(StmtParam::new(Param::int(1))).unwrap();
    builder.build(3).unwrap();

    builder.add_param(StmtParam::new(Param::int(1))).unwrap();
    assert_eq!(
        builder.build(4),
        Err(StmtExecuteError::StatementMismatch {
            expected: 3,
            actual: 4
        })
    );
}

#[test]
fn build_rejects_wrong_param_count() {
    let mut builder = builder(2, 1024);
    builder.add_param(StmtParam::new(Param::int(1))).unwrap();

    assert_eq!(
        builder.build(1),
        Err(StmtExecuteError::ParamCountMismatch {
            expected: 2,
            actual: 1
        })
    );
}

#[test]
fn add_param_rejects_extra_param() {
    let mut builder = builder(1, 1024);
    builder.add_param(StmtParam::new(Param::int(1))).unwrap();

    assert_eq!(
        builder.add_param(StmtParam::new(Param::int(2))),
        Err(StmtExecuteError::ParamCountMismatch {
            expected: 1,
            actual: 2
        })
    );
}

#[test]
fn new_rejects_too_small_packet() {
    assert_eq!(
        StmtExecuteRequestBuilder::new(5, 0, false).unwrap_err(),
        StmtExecuteError::PacketSizeTooSmall { value: 5 }
    );

    // The smallest empty execute is 10 bytes and the builder keeps one byte of headroom,
    // so a 10-byte limit can never produce a command.
    assert_eq!(
        StmtExecuteRequestBuilder::new(10, 0, false).unwrap_err(),
        StmtExecuteError::PacketSizeTooSmall { value: 10 }
    );
}

#[test]
fn rejects_packet_of_exact_max_allowed_packet() {
    // Header (14) and one int parameter (8) make a 22-byte command.
    let mut exact = builder(1, 22);
    assert_eq!(
        exact.add_param(StmtParam::new(Param::int(1))),
        Err(StmtExecuteError::PayloadTooLarge {
            needed: 22,
            limit: 22
        })
    );

    let mut larger = builder(1, 23);
    larger.add_param(StmtParam::new(Param::int(1))).unwrap();
    assert_eq!(larger.build(1).unwrap().body().len(), 22);
}

#[test]
fn chunk_size_keeps_headroom_below_max_allowed_packet() {
    let small = builder(1, 1024);
    assert_eq!(small.chunk_size() + 7, 1023);

    // The chunk is also capped by the largest payload of a single protocol packet.
    let large = builder(1, MAX_PAYLOAD_LEN + 1);
    assert_eq!(large.chunk_size() + 7, MAX_PAYLOAD_LEN);
}

#[test]
fn serializes_datetime_with_time_zone_offset() {
    let mut builder = builder(1, 1024);
    builder
        .add_param(StmtParam::new(Param::datetime_tz(
            2024, 5, 15, 10, 0, 0, 0, 180,
        )))
        .unwrap();

    let body = builder.build(1).unwrap().into_body();

    // 1 command + 4 stmt_id + 1 flags + 4 iteration count + 1 bitmap + 1 flag byte.
    assert_eq!(
        &body[12..14],
        &[ColumnType::MYSQL_TYPE_DATETIME as u8, 0],
        "wire type"
    );
    // 1 length + 2 years + month + day + hour + minute + second + 4 micros + 2 offset minutes.
    assert_eq!(
        &body[14..],
        &[
            13, 0xe8, 0x07, 0x05, 0x0f, 0x0a, 0, 0, 0, 0, 0, 0, 0xb4, 0x00
        ]
    );
}

#[test]
fn serializes_negative_time_zone_offset() {
    let mut builder = builder(1, 1024);
    builder
        .add_param(StmtParam::new(Param::datetime_tz(
            2024, 5, 15, 10, 0, 0, 0, -480,
        )))
        .unwrap();

    let body = builder.build(1).unwrap().into_body();
    // -08:00 is -480 minutes, i.e. 0xfe20 in little-endian.
    assert_eq!(&body[26..], &[0x20, 0xfe]);
}

#[test]
fn rejects_datetime_tz_with_out_of_range_offset() {
    let mut too_large = builder(1, 1024);
    assert_eq!(
        too_large.add_param(StmtParam::new(Param::datetime_tz(
            2024, 5, 15, 10, 0, 0, 0, 900
        ))),
        Err(StmtExecuteError::InvalidParam {
            index: 0,
            field: "offset_minutes",
        })
    );

    let mut too_small = builder(1, 1024);
    assert_eq!(
        too_small.add_param(StmtParam::new(Param::datetime_tz(
            2024, 5, 15, 10, 0, 0, 0, -900
        ))),
        Err(StmtExecuteError::InvalidParam {
            index: 0,
            field: "offset_minutes",
        })
    );

    // The server cannot convert a zero date between time zones.
    let mut zero_date = builder(1, 1024);
    assert_eq!(
        zero_date.add_param(StmtParam::new(Param::datetime_tz(0, 0, 0, 0, 0, 0, 0, 0))),
        Err(StmtExecuteError::InvalidParam {
            index: 0,
            field: "month",
        })
    );
}

#[test]
fn datetime_tz_cannot_be_converted_into_value() {
    let param = Param::datetime_tz(2024, 5, 15, 10, 0, 0, 0, 180);
    assert_eq!(
        param.value().unwrap_err().kind(),
        io::ErrorKind::InvalidInput
    );

    // A parsed command keeps parameters in their raw form, so `Param::value()` hits the same
    // error coming from the raw decoder.
    let mut builder = builder(1, 1024);
    builder.add_param(StmtParam::new(param)).unwrap();
    let body = builder.build(1).unwrap().into_body();
    let command =
        ComStmtExecute::deserialize(ComStmtExecuteCtx::new(1), &mut ParseBuf(&body)).unwrap();
    assert_eq!(
        command.params().as_slice()[0]
            .as_ref()
            .value()
            .unwrap_err()
            .kind(),
        io::ErrorKind::InvalidInput
    );
}

#[test]
fn structural_command_roundtrip() {
    let mut builder = builder(2, 1024);
    builder.add_param(StmtParam::new(Param::int(1))).unwrap();
    builder
        .add_param(StmtParam::new(Param::bytes(text("abc"))))
        .unwrap();
    let body = builder.build(7).unwrap().into_body();

    let command =
        ComStmtExecute::deserialize(ComStmtExecuteCtx::new(2), &mut ParseBuf(&body)).unwrap();

    assert_eq!(command.stmt_id(), 7);
    let values = command
        .params()
        .as_slice()
        .iter()
        .map(|param| param.as_ref().value().unwrap())
        .collect::<Vec<_>>();
    assert_eq!(values, vec![Value::Int(1), Value::Bytes(b"abc".to_vec())]);
    assert_eq!(serialize(&command), body);
}

#[test]
fn query_attributes_layout() {
    let mut builder = StmtExecuteRequestBuilder::new(1024, 1, true).unwrap();
    builder
        .add_param(StmtParam::new(Param::bytes(text("abc"))))
        .unwrap();
    let body = builder.build(7).unwrap().into_body();

    assert_eq!(
        body,
        vec![
            // Header: command, stmt_id, flags (PARAMETER_COUNT_AVAILABLE), iteration count.
            0x17, 7, 0, 0, 0, 0x08, 1, 0, 0, 0, //
            // Length-encoded parameter count, null bitmap, NEW_PARAMS_BOUND.
            0x01, 0x00, 0x01, //
            // Type, flags and the empty parameter name.
            0xfd, 0x00, 0x00, //
            // Value.
            0x03, b'a', b'b', b'c',
        ]
    );

    let parsed = ComStmtExecute::deserialize(
        ComStmtExecuteCtx {
            query_attributes: true,
            ..ComStmtExecuteCtx::new(1)
        },
        &mut ParseBuf(&body),
    )
    .unwrap();

    assert!(parsed.query_attributes());
    assert_eq!(
        parsed.params().as_slice()[0].as_ref().value().unwrap(),
        Value::Bytes(b"abc".to_vec())
    );
    assert_eq!(serialize(&parsed), body);
}

#[test]
fn query_attributes_layout_reuses_types() {
    let mut builder = StmtExecuteRequestBuilder::new(1024, 1, true).unwrap();

    builder.add_param(StmtParam::new(Param::int(1))).unwrap();
    let first = builder.build(1).unwrap().into_body();
    // Count, null bitmap, NEW_PARAMS_BOUND, LONGLONG type and the empty name.
    assert_eq!(&first[10..16], &[0x01, 0x00, 0x01, 0x08, 0x00, 0x00]);
    assert_eq!(first.len(), 24);
    assert_eq!(first[5] & 0x08, 0x08);

    // The types are remembered: the second packet carries the count and the value only.
    builder.add_param(StmtParam::new(Param::int(1))).unwrap();
    let second = builder.build(1).unwrap().into_body();
    assert_eq!(
        second,
        vec![
            0x17, 1, 0, 0, 0, 0x08, 1, 0, 0, 0, 0x01, 0x00, 0x00, 1, 0, 0, 0, 0, 0, 0, 0
        ]
    );
}

#[test]
fn query_attributes_layout_without_params() {
    let body = StmtExecuteRequestBuilder::new(1024, 0, true)
        .unwrap()
        .build(1)
        .unwrap()
        .into_body();

    assert_eq!(body, vec![0x17, 1, 0, 0, 0, 0x08, 1, 0, 0, 0, 0x00]);

    let parsed = ComStmtExecute::deserialize(
        ComStmtExecuteCtx {
            query_attributes: true,
            ..ComStmtExecuteCtx::new(0)
        },
        &mut ParseBuf(&body),
    )
    .unwrap();

    assert!(parsed.query_attributes());
    assert!(parsed.params().is_empty());
    assert_eq!(serialize(&parsed), body);
}

#[test]
fn named_param_requires_query_attributes() {
    let mut builder = builder(1, 1024);

    assert_eq!(
        builder.add_named_param("a", StmtParam::new(Param::int(1))),
        Err(StmtExecuteError::QueryAttributesNotEnabled)
    );
}

#[test]
fn attributes_in_packet() {
    let mut builder = StmtExecuteRequestBuilder::new(1024, 1, true).unwrap();
    builder.add_param(StmtParam::new(Param::int(1))).unwrap();
    builder
        .add_named_param("a", StmtParam::new(Param::int(2)))
        .unwrap();

    let body = builder.build(1).unwrap().into_body();

    assert_eq!(
        body,
        vec![
            0x17, 1, 0, 0, 0, 0x08, 1, 0, 0, 0,    // header
            0x02, // parameter count
            0x00, // null bitmap
            0x01, // NEW_PARAMS_BOUND
            0x08, 0x00, 0x00, // LONGLONG, empty name
            0x08, 0x00, 0x01, b'a', // LONGLONG, name "a"
            1, 0, 0, 0, 0, 0, 0, 0, // value
            2, 0, 0, 0, 0, 0, 0, 0, // attribute value
        ]
    );

    let parsed = ComStmtExecute::deserialize(
        ComStmtExecuteCtx {
            query_attributes: true,
            num_params: 1,
            ..Default::default()
        },
        &mut ParseBuf(&body),
    );
    // The reader does not support attributes yet.
    assert!(parsed.is_err());
}

#[test]
fn null_attribute() {
    let mut builder = StmtExecuteRequestBuilder::new(1024, 1, true).unwrap();
    builder.add_param(StmtParam::new(Param::int(1))).unwrap();
    builder
        .add_named_param("a", StmtParam::new(Param::null_as(ParamType::LongLong)))
        .unwrap();

    let body = builder.build(1).unwrap().into_body();
    assert_eq!(body[11], 0b10); // null bitmap
    assert_eq!(&body[16..18], &[0x08, 0x00]); // attribute type
    assert_eq!(&body[18..20], &[0x01, b'a']); // attribute name
    assert_eq!(&body[20..], &1_i64.to_le_bytes()); // only the statement param value
}

#[test]
fn attribute_with_long_data_is_rejected() {
    let mut builder = StmtExecuteRequestBuilder::new(1024, 1, true).unwrap();
    builder.add_param(StmtParam::new(Param::int(1))).unwrap();

    assert_eq!(
        builder.add_named_param(
            "a",
            StmtParam::new(Param::bytes(text("abc"))).long_data(LongDataMode::Always)
        ),
        Err(StmtExecuteError::AttributeWithLongData { index: 1 })
    );
}

#[test]
fn attribute_that_does_not_fit_is_rejected() {
    let mut builder = StmtExecuteRequestBuilder::new(30, 1, true).unwrap();
    builder.add_param(StmtParam::new(Param::int(1))).unwrap();

    let value = [0xab; 16];
    assert_eq!(
        builder.add_named_param("a", StmtParam::new(Param::bytes(&value[..]))),
        Err(StmtExecuteError::AttributeWithLongData { index: 1 })
    );
}

#[test]
fn attribute_type_is_validated() {
    let bit = WireType::new(ColumnType::MYSQL_TYPE_BIT, StmtExecuteParamFlags::empty());
    let mut builder = StmtExecuteRequestBuilder::new(1024, 1, true).unwrap();
    builder.add_param(StmtParam::new(Param::int(1))).unwrap();

    assert_eq!(
        builder.add_named_param("a", StmtParam::new(Param::raw(bit, vec![0x01]))),
        Err(StmtExecuteError::AttributeTypeNotSupported {
            index: 1,
            ty: ColumnType::MYSQL_TYPE_BIT
        })
    );
}

#[test]
fn named_param_before_arity_is_allowed() {
    let mut builder = StmtExecuteRequestBuilder::new(1024, 1, true).unwrap();
    builder
        .add_named_param("p", StmtParam::new(Param::int(1)))
        .unwrap();

    let body = builder.build(1).unwrap().into_body();
    // The statement parameter is named too, but it is still a positional parameter.
    assert_eq!(&body[13..16], &[0x08, 0x00, 0x01]);
    assert_eq!(&body[16..17], b"p");
}

#[test]
fn assume_types_rejects_wrong_count() {
    let mut builder = builder(2, 1024);

    assert_eq!(
        builder.assume_types(&metadata(&[varstring()])),
        Err(StmtExecuteError::ParamCountMismatch {
            expected: 2,
            actual: 1
        })
    );
}

#[test]
fn rejects_query_attributes_with_extra_parameters() {
    let body = vec![
        0x17, 1, 0, 0, 0, 0x08, 1, 0, 0, 0,    //
        0x02, // parameter count: one statement parameter + one attribute
        0x00, // null bitmap
        0x01, // NEW_PARAMS_BOUND
        0x08, 0x00, 0x00, // LONGLONG, empty name
        0x08, 0x00, 0x00, // LONGLONG, empty name
        0x01, 0, 0, 0, 0, 0, 0, 0, // value
        0x02, 0, 0, 0, 0, 0, 0, 0, // attribute value
    ];

    let err = ComStmtExecute::deserialize(
        ComStmtExecuteCtx {
            query_attributes: true,
            ..ComStmtExecuteCtx::new(1)
        },
        &mut ParseBuf(&body),
    )
    .unwrap_err();

    assert_eq!(err.kind(), io::ErrorKind::InvalidData);
    assert!(
        err.to_string()
            .contains("query attributes are not supported")
    );
}

#[test]
fn rejects_non_canonical_temporal_parameter_lengths() {
    let date = ColumnType::MYSQL_TYPE_DATE;
    let datetime = ColumnType::MYSQL_TYPE_DATETIME;
    let time = ColumnType::MYSQL_TYPE_TIME;

    // A length-encoded prefix of the 4-byte date: the server reads 4, the builders reject it
    // instead of reading 252 bytes.
    let lenenc = [0xfc, 0x04, 0x00, 0xe8, 0x07, 0x01, 0x0f];
    assert_eq!(
        eat_param_value(date, &mut ParseBuf(&lenenc))
            .unwrap_err()
            .kind(),
        io::ErrorKind::InvalidData
    );

    for (column_type, value) in [
        (date, &[0x01, 0x2a][..]),
        (date, &[0x05, 0xe8, 0x07, 0x01, 0x0f, 0x00][..]),
        (datetime, &[0x05, 0xe8, 0x07, 0x01, 0x0f, 0x00][..]),
        (time, &[0x09, 0, 0, 0, 0, 0, 0, 0, 0, 0][..]),
    ] {
        assert_eq!(
            eat_param_value(column_type, &mut ParseBuf(value))
                .unwrap_err()
                .kind(),
            io::ErrorKind::InvalidData,
            "{column_type:?}"
        );
    }

    let date4 = [0x04, 0xe8, 0x07, 0x01, 0x0f];
    assert_eq!(
        eat_param_value(date, &mut ParseBuf(&date4)).unwrap(),
        &date4
    );

    let datetime13 = [
        0x0d, 0xe8, 0x07, 0x01, 0x0f, 0x0a, 0x1e, 0x00, 0x40, 0xe2, 0x01, 0x00, 0x20, 0xfe,
    ];
    assert_eq!(
        eat_param_value(datetime, &mut ParseBuf(&datetime13)).unwrap(),
        &datetime13
    );

    let time12 = [
        0x0c, 0x00, 0x00, 0x00, 0x00, 0x00, 0x01, 0x02, 0x03, 0x40, 0xe2, 0x01, 0x00,
    ];
    assert_eq!(
        eat_param_value(time, &mut ParseBuf(&time12)).unwrap(),
        &time12
    );

    // A truncated value still reports EOF.
    assert_eq!(
        eat_param_value(date, &mut ParseBuf(&[0x04, 0x01]))
            .unwrap_err()
            .kind(),
        io::ErrorKind::UnexpectedEof
    );
}

#[test]
fn reused_types_are_borrowed() {
    let types = [longlong()];
    let body = vec![
        0x17, 1, 0, 0, 0, 0x00, 1, 0, 0, 0,    // header
        0x00, // null bitmap
        0x00, // NEW_PARAMS_BOUND
        1, 0, 0, 0, 0, 0, 0, 0, // value
    ];

    let command = ComStmtExecute::deserialize(
        ComStmtExecuteCtx {
            types: Some(&types),
            ..ComStmtExecuteCtx::new(1)
        },
        &mut ParseBuf(&body),
    )
    .unwrap();

    assert!(std::ptr::eq(
        command.params().types().as_ptr(),
        types.as_ptr()
    ));
    assert_eq!(serialize(&command), body);
}

#[test]
fn params_structure_holds_one_heap_buffer() {
    // `bitmap` and `types` are borrowed from the packet (or from the caller's types), so the
    // only heap buffer left is the parameter list.
    assert!(std::mem::size_of::<StmtExecuteParams<'_>>() <= 80);
}

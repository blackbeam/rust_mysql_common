use super::*;
use crate::constants::StmtExecuteParamFlags;
use crate::param::ParamType;

fn text(value: &'static str) -> &'static [u8] {
    value.as_bytes()
}

fn serialize<T: MySerialize>(value: &T) -> Vec<u8> {
    let mut buf = Vec::new();
    value.serialize(&mut buf);
    buf
}

fn two_rows() -> BulkExecuteRequest {
    let mut builder = BulkExecuteRequestBuilder::new(1024);
    builder
        .add_row([Param::int(1), Param::bytes(text("abc"))])
        .unwrap();
    builder
        .add_row([Param::int(2), Param::null_as(ParamType::VarString)])
        .unwrap();
    builder.build().unwrap()
}

#[test]
fn serializes_rows_with_types() {
    let request = two_rows();
    let bytes = request.clone().into_body(7);

    let mut expected = vec![0xfa, 7, 0, 0, 0, 0x80, 0x00, 0x08, 0x00, 0xfd, 0x00, 0x00];
    expected.extend_from_slice(&1_i64.to_le_bytes());
    expected.push(0x00);
    expected.extend_from_slice(&[3, b'a', b'b', b'c']);
    expected.push(0x00);
    expected.extend_from_slice(&2_i64.to_le_bytes());
    expected.push(0x01);

    assert_eq!(bytes, expected);
    assert_eq!(request.arity(), 2);
    assert_eq!(request.row_count(), 2);
}

#[test]
fn sends_types_with_first_batch_only() {
    let mut builder = BulkExecuteRequestBuilder::new(1024);

    builder.add_row([Param::int(1)]).unwrap();
    let first = builder.build().unwrap();
    assert!(
        first
            .flags()
            .contains(StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER)
    );

    builder.add_row([Param::int(2)]).unwrap();
    let second = builder.build().unwrap();
    assert!(
        !second
            .flags()
            .contains(StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER)
    );

    assert_eq!(first.into_body(1).len(), 7 + 2 + 9);
    assert_eq!(second.into_body(1).len(), 7 + 9);
}

#[test]
fn with_results_adds_flag() {
    let mut builder = BulkExecuteRequestBuilder::new(1024).with_results();
    builder.add_row([Param::int(1)]).unwrap();

    let request = builder.build().unwrap();
    assert!(
        request
            .flags()
            .contains(StmtBulkExecuteFlags::SEND_UNIT_RESULTS)
    );

    let bytes = request.into_body(1);
    assert_eq!(&bytes[5..7], &[0xc0, 0x00]);
}

#[test]
fn rejects_bad_rows() {
    let mut builder = BulkExecuteRequestBuilder::new(1024);

    assert_eq!(
        builder.add_row(Vec::<BulkParam>::new()).unwrap_err(),
        BulkExecuteError::EmptyRow
    );

    builder.add_row([Param::int(1)]).unwrap();

    assert_eq!(
        builder.add_row([Param::int(1), Param::int(2)]).unwrap_err(),
        BulkExecuteError::RowArity {
            row: 1,
            expected: 1,
            actual: 2
        }
    );

    assert_eq!(
        builder.add_row([Param::uint(1)]).unwrap_err(),
        BulkExecuteError::CellTypeMismatch {
            row: 1,
            column: 0,
            expected: WireType::new(
                ColumnType::MYSQL_TYPE_LONGLONG,
                StmtExecuteParamFlags::empty()
            ),
            actual: WireType::new(
                ColumnType::MYSQL_TYPE_LONGLONG,
                StmtExecuteParamFlags::UNSIGNED
            ),
        }
    );
}

#[test]
fn returns_overflowing_row() {
    let mut builder = BulkExecuteRequestBuilder::new(26);

    assert_eq!(builder.add_row([Param::int(1)]).unwrap(), None);
    let overflow = builder.add_row([Param::int(2)]).unwrap().unwrap();

    let first = builder.build().unwrap();
    assert_eq!(first.row_count(), 1);

    assert_eq!(builder.add_row(overflow).unwrap(), None);
    let second = builder.build().unwrap();
    assert_eq!(second.row_count(), 1);
}

#[test]
fn rejects_row_larger_than_packet() {
    let mut builder = BulkExecuteRequestBuilder::new(10);

    assert_eq!(
        builder.add_row([Param::int(1)]).unwrap_err(),
        BulkExecuteError::RowTooLarge {
            needed: 18,
            limit: 10
        }
    );
}

#[test]
fn build_iter_splits_rows() {
    let mut builder = BulkExecuteRequestBuilder::new(26);
    let requests = builder
        .build_iter((1..=3_i64).map(|i| [Param::int(i)]))
        .map(Result::unwrap)
        .collect::<Vec<_>>();

    assert_eq!(requests.len(), 2);
    assert_eq!(requests[0].row_count(), 1);
    assert_eq!(requests[1].row_count(), 2);
}

#[test]
fn deserializes_batch() {
    let bytes = two_rows().into_body(7);
    let ctx = ComStmtBulkExecuteCtx::new(2);
    let parsed = ComStmtBulkExecute::deserialize(ctx, &mut ParseBuf(&bytes)).unwrap();

    assert_eq!(parsed.stmt_id(), 7);
    assert_eq!(parsed.row_count(), 2);
    assert_eq!(parsed.arity(), 2);
    assert_eq!(
        parsed.rows()[0][0].param().unwrap().value().unwrap(),
        Value::Int(1)
    );
    assert_eq!(
        parsed.rows()[1][1].param().unwrap().value().unwrap(),
        Value::NULL
    );
    assert_eq!(serialize(&parsed), bytes);
}

#[test]
fn deserializes_batch_without_types() {
    let mut builder = BulkExecuteRequestBuilder::new(1024).with_types(false);
    builder.add_row([Param::int(1)]).unwrap();

    let request = builder.build().unwrap();
    let types = request.types().to_vec();
    let bytes = request.into_body(5);

    let ctx = ComStmtBulkExecuteCtx {
        types: Some(&types),
        ..ComStmtBulkExecuteCtx::new(1)
    };
    let parsed = ComStmtBulkExecute::deserialize(ctx, &mut ParseBuf(&bytes)).unwrap();
    assert!(
        !parsed
            .flags()
            .contains(StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER)
    );
    assert_eq!(serialize(&parsed), bytes);
}

#[test]
fn deserialization_errors() {
    let bytes = two_rows().into_body(7);

    let mut bad_header = bytes.clone();
    bad_header[0] = Command::COM_STMT_EXECUTE as u8;
    assert!(
        ComStmtBulkExecute::deserialize(ComStmtBulkExecuteCtx::new(2), &mut ParseBuf(&bad_header))
            .is_err()
    );

    assert!(
        ComStmtBulkExecute::deserialize(
            ComStmtBulkExecuteCtx::new(2),
            &mut ParseBuf(&bytes[..bytes.len() - 1])
        )
        .is_err()
    );

    let mut bad_indicator = bytes.clone();
    bad_indicator[11] = 0x04;
    assert!(
        ComStmtBulkExecute::deserialize(
            ComStmtBulkExecuteCtx::new(2),
            &mut ParseBuf(&bad_indicator)
        )
        .is_err()
    );

    let without_types = {
        let mut builder = BulkExecuteRequestBuilder::new(1024).with_types(false);
        builder.add_row([Param::int(1)]).unwrap();
        builder.build().unwrap().into_body(1)
    };
    assert!(
        ComStmtBulkExecute::deserialize(
            ComStmtBulkExecuteCtx::new(1),
            &mut ParseBuf(&without_types)
        )
        .is_err()
    );
}

#[test]
fn explicit_types_are_preserved() {
    let mut builder = BulkExecuteRequestBuilder::new(1024);
    builder
        .add_row([
            Param::int(1).as_type(ParamType::Tiny).unwrap(),
            Param::blob(&b"\x01\x02"[..]),
        ])
        .unwrap();

    let bytes = builder.build().unwrap().into_body(1);

    assert_eq!(
        &bytes[7..11],
        &[
            ColumnType::MYSQL_TYPE_TINY as u8,
            0,
            ColumnType::MYSQL_TYPE_BLOB as u8,
            0,
        ]
    );
    assert_eq!(&bytes[11..], &[0x00, 1, 0x00, 2, 1, 2]);
}

#[test]
fn with_types_forces_types_on_every_batch() {
    let mut builder = BulkExecuteRequestBuilder::new(1024).with_types(true);

    builder.add_row([Param::int(1)]).unwrap();
    let first = builder.build().unwrap();
    builder.add_row([Param::int(2)]).unwrap();
    let second = builder.build().unwrap();

    assert!(
        first
            .flags()
            .contains(StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER)
    );
    assert!(
        second
            .flags()
            .contains(StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER)
    );
}

#[test]
fn rejects_type_change_between_batches() {
    let mut builder = BulkExecuteRequestBuilder::new(1024);

    builder.add_row([Param::int(1)]).unwrap();
    builder.build().unwrap();

    assert_eq!(
        builder.add_row([Param::uint(2)]).unwrap_err(),
        BulkExecuteError::CellTypeMismatch {
            row: 0,
            column: 0,
            expected: WireType::new(
                ColumnType::MYSQL_TYPE_LONGLONG,
                StmtExecuteParamFlags::empty()
            ),
            actual: WireType::new(
                ColumnType::MYSQL_TYPE_LONGLONG,
                StmtExecuteParamFlags::UNSIGNED
            ),
        }
    );
}

#[test]
fn json_maps_to_var_string() {
    let mut builder = BulkExecuteRequestBuilder::new(1024);
    builder.add_row([Param::json(text("{}"))]).unwrap();

    let request = builder.build().unwrap();
    assert_eq!(
        request.types(),
        &[WireType::new(
            ColumnType::MYSQL_TYPE_VAR_STRING,
            StmtExecuteParamFlags::empty()
        )]
    );
}

#[test]
fn rejects_header_larger_than_packet() {
    let mut builder = BulkExecuteRequestBuilder::new(8);
    assert_eq!(
        builder.add_row([Param::int(1)]).unwrap_err(),
        BulkExecuteError::PacketSizeTooSmall {
            needed: 9,
            limit: 8
        }
    );

    let mut builder = BulkExecuteRequestBuilder::new(6).with_types(false);
    assert_eq!(
        builder.add_row([Param::int(1)]).unwrap_err(),
        BulkExecuteError::PacketSizeTooSmall {
            needed: 7,
            limit: 6
        }
    );
}

#[test]
fn rejects_rowless_batch_on_deserialize() {
    let bytes = two_rows().into_body(7);
    // Header (7 bytes) and types (2 bytes per column) without rows.
    let header_and_types = &bytes[..11];
    assert!(
        ComStmtBulkExecute::deserialize(
            ComStmtBulkExecuteCtx::new(2),
            &mut ParseBuf(header_and_types)
        )
        .is_err()
    );
}

#[test]
fn build_iter_reports_row_errors() {
    let mut builder = BulkExecuteRequestBuilder::new(1024);
    let mut requests =
        builder.build_iter([vec![Param::int(1)], vec![Param::int(2), Param::int(3)]]);

    assert_eq!(
        requests.next().unwrap().unwrap_err(),
        BulkExecuteError::RowArity {
            row: 1,
            expected: 1,
            actual: 2
        }
    );
    assert!(requests.next().is_none());
}

#[test]
fn serializes_default_and_ignore() {
    let mut builder = BulkExecuteRequestBuilder::new(1024);
    builder
        .add_row([
            BulkParam::from(Param::int(1)),
            BulkParam::default_as(ParamType::VarString),
            BulkParam::ignore_as(ParamType::VarString),
        ])
        .unwrap();

    let bytes = builder.build().unwrap().into_body(1);

    // Header (7) and types (3 * 2), then indicators: NONE + value, DEFAULT, IGNORE.
    assert_eq!(&bytes[7..13], &[0x08, 0x00, 0xfd, 0x00, 0xfd, 0x00]);
    assert_eq!(&bytes[13..], &[0x00, 1, 0, 0, 0, 0, 0, 0, 0, 0x02, 0x03]);
    let parsed =
        ComStmtBulkExecute::deserialize(ComStmtBulkExecuteCtx::new(3), &mut ParseBuf(&bytes))
            .unwrap();
    assert_eq!(parsed.serialized_len(), bytes.len());
}

#[test]
fn deserializes_default_and_ignore() {
    let mut builder = BulkExecuteRequestBuilder::new(1024);
    builder
        .add_row([
            BulkParam::from(Param::int(1)),
            BulkParam::default_as(ParamType::VarString),
            BulkParam::ignore_as(ParamType::VarString),
        ])
        .unwrap();

    let bytes = builder.build().unwrap().into_body(7);
    let parsed =
        ComStmtBulkExecute::deserialize(ComStmtBulkExecuteCtx::new(3), &mut ParseBuf(&bytes))
            .unwrap();

    assert_eq!(serialize(&parsed), bytes);
    assert_eq!(
        parsed.rows()[0][1],
        BulkParam::Default(ParamKind::Raw(WireType::new(
            ColumnType::MYSQL_TYPE_VAR_STRING,
            StmtExecuteParamFlags::empty()
        )))
    );
    assert_eq!(
        parsed.rows()[0][2],
        BulkParam::Ignore(ParamKind::Raw(WireType::new(
            ColumnType::MYSQL_TYPE_VAR_STRING,
            StmtExecuteParamFlags::empty()
        )))
    );
}

#[test]
fn bulk_param_from_value() {
    assert_eq!(
        BulkParam::from(Value::NULL),
        BulkParam::Value(Param::null())
    );
    assert_eq!(
        BulkParam::from(&Value::Int(5)),
        BulkParam::Value(Param::int(5))
    );
    assert_eq!(
        ParamKind::from(ParamType::Json)
            .wire_type(ServerFlavor::MariaDb)
            .column_type(),
        ColumnType::MYSQL_TYPE_VAR_STRING
    );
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
fn constructor_builds_valid_command() {
    let types = vec![longlong(), varstring()];
    let rows = vec![vec![
        BulkParam::from(Param::int(1)),
        BulkParam::from(Param::null_as(ParamType::VarString)),
    ]];

    let command =
        ComStmtBulkExecute::new(1, StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER, types, rows)
            .unwrap();
    let bytes = serialize(&command);

    assert_eq!(command.serialized_len(), bytes.len());
    assert_eq!(&bytes[..7], &[0xfa, 1, 0, 0, 0, 0x80, 0x00]);
    assert_eq!(&bytes[7..11], &[0x08, 0x00, 0xfd, 0x00]);
    assert_eq!(&bytes[11..], &[0x00, 1, 0, 0, 0, 0, 0, 0, 0, 0x01]);
}

#[test]
fn constructor_allows_null_with_any_type() {
    let command = ComStmtBulkExecute::new(
        1,
        StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER,
        vec![varstring()],
        vec![vec![BulkParam::from(Param::null())]],
    )
    .unwrap();

    assert_eq!(&serialize(&command)[9..], &[0x01]);
}

#[test]
fn constructor_rejects_invalid_types_and_rows() {
    let flags = StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER;
    let one_row = vec![vec![BulkParam::from(Param::int(1))]];

    assert_eq!(
        ComStmtBulkExecute::new(1, flags, Vec::new(), one_row.clone()).unwrap_err(),
        BulkExecuteError::NoParams
    );

    let too_many = vec![longlong(); usize::from(u16::MAX) + 1];
    assert_eq!(
        ComStmtBulkExecute::new(1, flags, too_many, Vec::new()).unwrap_err(),
        BulkExecuteError::TooManyParams {
            count: usize::from(u16::MAX) + 1
        }
    );

    assert_eq!(
        ComStmtBulkExecute::new(1, flags, vec![longlong()], Vec::new()).unwrap_err(),
        BulkExecuteError::NoRows
    );

    assert_eq!(
        ComStmtBulkExecute::new(1, flags, vec![longlong(), varstring()], one_row.clone())
            .unwrap_err(),
        BulkExecuteError::RowArity {
            row: 0,
            expected: 2,
            actual: 1
        }
    );

    assert_eq!(
        ComStmtBulkExecute::new(1, flags, vec![varstring()], one_row).unwrap_err(),
        BulkExecuteError::CellTypeMismatch {
            row: 0,
            column: 0,
            expected: varstring(),
            actual: longlong(),
        }
    );

    assert_eq!(
        ComStmtBulkExecute::new(
            1,
            flags,
            vec![varstring()],
            vec![vec![BulkParam::default_as(ParamType::LongLong)]],
        )
        .unwrap_err(),
        BulkExecuteError::CellTypeMismatch {
            row: 0,
            column: 0,
            expected: varstring(),
            actual: longlong(),
        }
    );
}

#[test]
fn constructor_validates_raw_values() {
    let long = WireType::new(ColumnType::MYSQL_TYPE_LONG, StmtExecuteParamFlags::empty());

    let raw = Param::raw(long, vec![1, 2]);
    assert_eq!(
        ComStmtBulkExecute::new(
            1,
            StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER,
            vec![long],
            vec![vec![BulkParam::from(raw)]],
        )
        .unwrap_err(),
        BulkExecuteError::InvalidRawValue { row: 0, column: 0 }
    );

    let raw = Param::raw(long, vec![1, 0, 0, 0, 0]);
    assert_eq!(
        ComStmtBulkExecute::new(
            1,
            StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER,
            vec![long],
            vec![vec![BulkParam::from(raw)]],
        )
        .unwrap_err(),
        BulkExecuteError::InvalidRawValue { row: 0, column: 0 }
    );

    let raw = Param::raw(long, vec![1, 0, 0, 0]);
    ComStmtBulkExecute::new(
        1,
        StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER,
        vec![long],
        vec![vec![BulkParam::from(raw)]],
    )
    .unwrap();
}

#[test]
fn parsed_command_can_be_rebuilt_with_constructor() {
    let bytes = two_rows().into_body(7);
    let parsed =
        ComStmtBulkExecute::deserialize(ComStmtBulkExecuteCtx::new(2), &mut ParseBuf(&bytes))
            .unwrap();

    let rebuilt = ComStmtBulkExecute::new(
        parsed.stmt_id(),
        parsed.flags(),
        parsed.types().to_vec(),
        parsed.rows().to_vec(),
    )
    .unwrap();

    assert_eq!(serialize(&rebuilt), bytes);
}

#[test]
fn with_types_after_rows_resyncs_body() {
    let mut builder = BulkExecuteRequestBuilder::new(1024);
    builder.add_row([Param::int(1)]).unwrap();
    builder = builder.with_types(false);
    let bytes = builder.build().unwrap().into_body(1);
    assert_eq!(bytes.len(), 7 + 9);

    let mut builder = BulkExecuteRequestBuilder::new(1024);
    builder.add_row([Param::int(1)]).unwrap();
    builder.build().unwrap();
    builder.add_row([Param::int(2)]).unwrap();
    builder = builder.with_types(true);
    let bytes = builder.build().unwrap().into_body(1);
    assert_eq!(bytes.len(), 7 + 2 + 9);
}

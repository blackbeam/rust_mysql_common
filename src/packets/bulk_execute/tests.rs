use super::*;
use crate::constants::StmtExecuteParamFlags;
use crate::param::ParamType;

fn text(value: &'static str) -> &'static [u8] {
    value.as_bytes()
}

fn bulk_builder(max_allowed_packet: usize, num_params: u16) -> BulkExecuteRequestBuilder {
    BulkExecuteRequestBuilder::new(max_allowed_packet, num_params)
}

fn two_rows() -> BulkExecuteRequest {
    let mut builder = bulk_builder(1024, 2);
    builder
        .add_row([Param::int(1), Param::bytes(text("abc"))])
        .unwrap();
    builder
        .add_row([Param::int(2), Param::null_as(ParamType::VarString)])
        .unwrap();
    builder.build().unwrap()
}

fn null_rows(row_count: usize) -> Vec<u8> {
    let mut builder = bulk_builder(2 * 1024 * 1024, 1);
    for _ in 0..row_count {
        builder
            .add_row([Param::null_as(ParamType::VarString)])
            .unwrap();
    }
    builder.build().unwrap().into_body(1)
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
    let mut builder = bulk_builder(1024, 1);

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
    let mut builder = bulk_builder(1024, 1).with_results();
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
    let mut builder = bulk_builder(1024, 1);

    assert_eq!(
        builder.add_row(Vec::<BulkParam>::new()).unwrap_err(),
        BulkExecuteError::EmptyRow
    );

    assert_eq!(
        builder.add_row([Param::int(1), Param::int(2)]).unwrap_err(),
        BulkExecuteError::RowArity {
            row: 0,
            expected: 1,
            actual: 2
        }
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

    // A different type in the middle of a batch is not an error: the row is returned back and
    // starts a new binding in the next batch.
    assert!(
        builder
            .add_row([Param::uint(1)])
            .unwrap()
            .is_some_and(|row| row == vec![BulkParam::from(Param::uint(1))])
    );
}

#[test]
fn builder_rejects_zero_arity() {
    let mut builder = bulk_builder(1024, 0);

    assert_eq!(
        builder.add_row([Param::int(1)]).unwrap_err(),
        BulkExecuteError::NoParams
    );
    assert_eq!(builder.build().unwrap_err(), BulkExecuteError::NoParams);
}

#[test]
fn returns_overflowing_row() {
    let mut builder = bulk_builder(26, 1);

    assert_eq!(builder.add_row([Param::int(1)]).unwrap(), None);
    let overflow = builder.add_row([Param::int(2)]).unwrap().unwrap();

    let first = builder.build().unwrap();
    assert_eq!(first.row_count(), 1);

    assert_eq!(builder.add_row(overflow).unwrap(), None);
    let second = builder.build().unwrap();
    assert_eq!(second.row_count(), 1);
}

#[test]
fn oversized_rows_do_not_overflow_and_are_returned_for_next_batch() {
    let arity = usize::from(u16::MAX);
    let value = vec![0; 65_536];
    let large_row = || {
        std::iter::repeat_with(|| Param::bytes(value.as_slice()))
            .take(arity)
            .collect::<Vec<_>>()
    };
    let max_allowed_packet = 1024 * 1024 * 1024;

    let mut empty_builder = bulk_builder(max_allowed_packet, u16::MAX);
    let error = empty_builder.add_row(large_row()).unwrap_err();
    assert!(matches!(
        error,
        BulkExecuteError::RowTooLarge { needed, limit }
            if needed > limit && limit == max_allowed_packet
    ));

    let mut builder = bulk_builder(max_allowed_packet, u16::MAX);
    let first_row = (0..arity)
        .map(|_| Param::null_as(ParamType::VarString))
        .collect::<Vec<_>>();
    assert_eq!(builder.add_row(first_row).unwrap(), None);

    let returned_row = builder.add_row(large_row()).unwrap().unwrap();
    assert_eq!(returned_row.len(), arity);
    assert_eq!(builder.build().unwrap().row_count(), 1);
}

#[test]
fn rejects_row_larger_than_packet() {
    let mut builder = bulk_builder(10, 1);

    assert_eq!(
        builder.add_row([Param::int(1)]).unwrap_err(),
        BulkExecuteError::RowTooLarge {
            needed: 18,
            limit: 10
        }
    );
}

#[test]
fn rejects_packet_of_exact_max_allowed_packet() {
    // Header (7) + types (2) + one int row (9) make an 18-byte command.
    let mut builder = bulk_builder(18, 1);
    assert_eq!(
        builder.add_row([Param::int(1)]).unwrap_err(),
        BulkExecuteError::RowTooLarge {
            needed: 18,
            limit: 18
        }
    );

    let mut builder = bulk_builder(19, 1);
    assert_eq!(builder.add_row([Param::int(1)]).unwrap(), None);
    assert_eq!(builder.build().unwrap().into_body(1).len(), 18);
}

#[test]
fn rejected_row_does_not_fix_column_types() {
    // A five-byte blob does not fit even as the only row of the batch.
    let mut builder = bulk_builder(12, 1);
    assert!(matches!(
        builder.add_row([Param::blob(&b"abcde"[..])]).unwrap_err(),
        BulkExecuteError::RowTooLarge { .. }
    ));

    // The rejected row must not have become the source of the column types.
    assert_eq!(
        builder
            .add_row([Param::null_as(ParamType::VarString)])
            .unwrap(),
        None
    );
    assert_eq!(builder.build().unwrap().types(), &[varstring()]);
}

#[test]
fn build_iter_splits_rows() {
    let mut builder = bulk_builder(26, 1);
    let requests = builder
        .build_iter((1..=3_i64).map(|i| [Param::int(i)]))
        .map(Result::unwrap)
        .collect::<Vec<_>>();

    assert_eq!(requests.len(), 2);
    assert_eq!(requests[0].row_count(), 1);
    assert_eq!(requests[1].row_count(), 2);
}

#[test]
fn reader_recovers_builder_rows() {
    let bytes = two_rows().into_body(7);
    let parsed = BulkExecuteRequestReader::new(
        BulkRequestTypes::Unknown { num_params: 2 },
        &mut ParseBuf(&bytes),
    )
    .unwrap();

    assert_eq!(parsed.stmt_id(), 7);
    assert_eq!(parsed.arity(), 2);

    let mut rows = parsed.rows();
    let mut first_row = rows.next().unwrap().unwrap();
    assert_eq!(
        first_row
            .next()
            .unwrap()
            .validate()
            .unwrap()
            .param()
            .unwrap()
            .value()
            .unwrap(),
        Value::Int(1)
    );
    assert!(
        first_row
            .next()
            .unwrap()
            .validate()
            .unwrap()
            .param()
            .is_some()
    );
    assert!(first_row.next().is_none());

    let mut second_row = rows.next().unwrap().unwrap();
    assert_eq!(
        second_row
            .next()
            .unwrap()
            .validate()
            .unwrap()
            .param()
            .unwrap()
            .value()
            .unwrap(),
        Value::Int(2)
    );
    assert_eq!(
        second_row
            .next()
            .unwrap()
            .validate()
            .unwrap()
            .param()
            .unwrap()
            .value()
            .unwrap(),
        Value::NULL
    );
    assert!(second_row.next().is_none());
    assert!(rows.next().is_none());
    assert_eq!(parsed.row_data(), &bytes[11..]);
}

#[test]
fn row_reports_known_size() {
    let bytes = two_rows().into_body(7);
    let parsed = BulkExecuteRequestReader::new(
        BulkRequestTypes::Unknown { num_params: 2 },
        &mut ParseBuf(&bytes),
    )
    .unwrap();

    let mut rows = parsed.rows();
    let mut row = rows.next().unwrap().unwrap();
    assert_eq!(row.size_hint(), (2, Some(2)));
    assert_eq!(row.len(), 2);

    row.next().unwrap();
    assert_eq!(row.size_hint(), (1, Some(1)));
    assert_eq!(row.len(), 1);

    let cells: Vec<_> = row.collect();
    assert_eq!(cells.len(), 1);
}

#[test]
fn deserializes_batch_without_types() {
    let mut builder = bulk_builder(1024, 1);
    builder.add_row([Param::int(1)]).unwrap();

    let request = builder.build().unwrap();
    let types = request.types().to_vec();
    let mut bytes = request.into_body(5);
    // The server keeps the types from the previous batch: drop the array and the flag.
    bytes.drain(7..9);
    bytes[5..7].copy_from_slice(&0_u16.to_le_bytes());

    let parsed =
        BulkExecuteRequestReader::new(BulkRequestTypes::Known(&types), &mut ParseBuf(&bytes))
            .unwrap();
    assert!(
        !parsed
            .flags()
            .contains(StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER)
    );
    assert_eq!(parsed.row_data(), &bytes[7..]);
}

#[test]
fn reader_reports_header_and_deferred_body_errors() {
    let bytes = two_rows().into_body(7);

    let mut bad_header = bytes.clone();
    bad_header[0] = Command::COM_STMT_EXECUTE as u8;
    assert!(
        BulkExecuteRequestReader::new(
            BulkRequestTypes::Unknown { num_params: 2 },
            &mut ParseBuf(&bad_header),
        )
        .is_err()
    );

    let truncated = &bytes[..bytes.len() - 1];
    let parsed = BulkExecuteRequestReader::new(
        BulkRequestTypes::Unknown { num_params: 2 },
        &mut ParseBuf(truncated),
    )
    .unwrap();
    let mut rows = parsed.rows();
    assert!(rows.next().unwrap().is_ok());
    assert_eq!(
        rows.next().unwrap().unwrap_err().kind(),
        std::io::ErrorKind::UnexpectedEof
    );
    assert!(rows.next().is_none());

    let mut bad_indicator = bytes.clone();
    bad_indicator[11] = 0x04;
    let parsed = BulkExecuteRequestReader::new(
        BulkRequestTypes::Unknown { num_params: 2 },
        &mut ParseBuf(&bad_indicator),
    )
    .unwrap();
    assert_eq!(
        parsed.rows().next().unwrap().unwrap_err().kind(),
        std::io::ErrorKind::InvalidData
    );

    let without_types = {
        let mut builder = bulk_builder(1024, 1);
        builder.add_row([Param::int(1)]).unwrap();
        let mut bytes = builder.build().unwrap().into_body(1);
        bytes.drain(7..9);
        bytes[5..7].copy_from_slice(&0_u16.to_le_bytes());
        bytes
    };
    assert!(
        BulkExecuteRequestReader::new(
            BulkRequestTypes::Unknown { num_params: 1 },
            &mut ParseBuf(&without_types),
        )
        .is_err()
    );
}

#[test]
fn reader_uses_only_known_slice_length_when_types_are_in_packet() {
    let request = two_rows();
    let wire_types = request.types().to_vec();
    let bytes = request.into_body(7);
    let supplied_types = [varstring(), varstring()];

    let reader = BulkExecuteRequestReader::new(
        BulkRequestTypes::Known(&supplied_types),
        &mut ParseBuf(&bytes),
    )
    .unwrap();

    assert_eq!(reader.types(), wire_types);
}

#[test]
fn reader_rejects_truncated_type_list_before_seq_allocation() {
    let num_params = u16::MAX;
    let bytes = vec![Command::COM_STMT_BULK_EXECUTE as u8, 0, 0, 0, 0, 0x80, 0x00];

    let error = BulkExecuteRequestReader::new(
        BulkRequestTypes::Unknown { num_params },
        &mut ParseBuf(&bytes),
    )
    .unwrap_err();
    assert_eq!(error.kind(), std::io::ErrorKind::UnexpectedEof);
}

#[test]
fn reader_rejects_short_first_row() {
    let num_params = u16::MAX;
    let types = vec![varstring(); usize::from(num_params)];
    let bytes = [Command::COM_STMT_BULK_EXECUTE as u8, 0, 0, 0, 0, 0, 0, 0x01];
    let error =
        BulkExecuteRequestReader::new(BulkRequestTypes::Known(&types), &mut ParseBuf(&bytes))
            .unwrap_err();
    assert_eq!(error.kind(), std::io::ErrorKind::UnexpectedEof);
}

#[test]
fn reader_iterates_large_batch_without_materializing() {
    let row_count = 1_000_000;
    let bytes = null_rows(row_count);
    let parsed = BulkExecuteRequestReader::new(
        BulkRequestTypes::Unknown { num_params: 1 },
        &mut ParseBuf(&bytes),
    )
    .unwrap();

    assert_eq!(parsed.stmt_id(), 1);
    assert_eq!(parsed.arity(), 1);
    assert_eq!(parsed.row_data().len(), row_count);
    assert_eq!(parsed.row_data().as_ptr(), bytes[9..].as_ptr());

    let mut parsed_rows = 0;
    for row in parsed.rows() {
        let mut parsed_cells = 0;
        for cell in row.unwrap() {
            assert_eq!(cell.indicator(), MariadbBulkIndicator::BULK_INDICATOR_NULL);
            parsed_cells += 1;
        }
        assert_eq!(parsed_cells, 1);
        parsed_rows += 1;
    }
    assert_eq!(parsed_rows, row_count);
}

#[test]
fn reader_borrows_context_types_when_the_packet_omits_them() {
    let mut builder = bulk_builder(1024, 1);
    builder.add_row([Param::int(5)]).unwrap();
    let request = builder.build().unwrap();
    let types = request.types().to_vec();
    let mut bytes = request.into_body(7);
    // The server keeps the types from the previous batch: drop the array and the flag.
    bytes.drain(7..9);
    bytes[5..7].copy_from_slice(&0_u16.to_le_bytes());

    let parsed =
        BulkExecuteRequestReader::new(BulkRequestTypes::Known(&types), &mut ParseBuf(&bytes))
            .unwrap();

    assert_eq!(parsed.types(), types);
    assert_eq!(parsed.row_data(), &bytes[7..]);
    let mut rows = parsed.rows();
    assert_eq!(
        rows.next()
            .unwrap()
            .unwrap()
            .next()
            .unwrap()
            .validate()
            .unwrap()
            .param()
            .unwrap()
            .value()
            .unwrap(),
        Value::Int(5)
    );
    assert!(rows.next().is_none());
}

#[test]
fn reader_rejects_unsupported_type_array() {
    // TIMESTAMP2 with a NULL cell: the server rejects the type array itself and the reader must
    // not wait for a value to notice it.
    let bytes = vec![0xfa, 1, 0, 0, 0, 0x80, 0x00, 0x11, 0x00, 0x01];
    let err = BulkExecuteRequestReader::new(
        BulkRequestTypes::Unknown { num_params: 1 },
        &mut ParseBuf(&bytes),
    )
    .unwrap_err();
    assert_eq!(err.kind(), std::io::ErrorKind::InvalidData);
    assert!(matches!(
        err.get_ref()
            .and_then(|err| err.downcast_ref::<BulkExecuteError>()),
        Some(BulkExecuteError::UnsupportedType { column: 0, .. })
    ));

    // Flag bits other than UNSIGNED are rejected too.
    let bytes = vec![0xfa, 1, 0, 0, 0, 0x80, 0x00, 0x08, 0x01, 0x01];
    assert!(matches!(
        BulkExecuteRequestReader::new(
            BulkRequestTypes::Unknown { num_params: 1 },
            &mut ParseBuf(&bytes),
        )
        .unwrap_err()
        .get_ref()
        .and_then(|err| err.downcast_ref::<BulkExecuteError>()),
        Some(BulkExecuteError::UnsupportedType { column: 0, .. })
    ));

    // Types supplied by the caller are checked as well.
    let bytes = vec![0xfa, 1, 0, 0, 0, 0x00, 0x00, 0x01];
    let timestamps = [WireType::new(
        ColumnType::MYSQL_TYPE_TIMESTAMP2,
        StmtExecuteParamFlags::empty(),
    )];
    assert!(matches!(
        BulkExecuteRequestReader::new(BulkRequestTypes::Known(&timestamps), &mut ParseBuf(&bytes),)
            .unwrap_err()
            .get_ref()
            .and_then(|err| err.downcast_ref::<BulkExecuteError>()),
        Some(BulkExecuteError::UnsupportedType { column: 0, .. })
    ));

    // The UNSIGNED flag is accepted.
    let bytes = vec![
        0xfa, 1, 0, 0, 0, 0x80, 0x00, 0x08, 0x80, 0x00, 1, 2, 3, 4, 5, 6, 7, 8,
    ];
    let parsed = BulkExecuteRequestReader::new(
        BulkRequestTypes::Unknown { num_params: 1 },
        &mut ParseBuf(&bytes),
    )
    .unwrap();
    assert_eq!(parsed.types()[0].flags(), StmtExecuteParamFlags::UNSIGNED);
}

#[test]
fn reader_does_not_validate_values() {
    let date = WireType::new(ColumnType::MYSQL_TYPE_DATE, StmtExecuteParamFlags::empty());
    let raw = [0xfc, 0x04, 0x00, 0xe8, 0x07, 0x01, 0x0f];

    let mut builder = bulk_builder(1024, 1);
    builder.add_row([Param::raw(date, raw.to_vec())]).unwrap();
    let bytes = builder.build().unwrap().into_body(1);

    let parsed = BulkExecuteRequestReader::new(
        BulkRequestTypes::Unknown { num_params: 1 },
        &mut ParseBuf(&bytes),
    )
    .unwrap();

    let mut rows = parsed.rows();
    let mut cells = rows.next().unwrap().unwrap();
    let cell = cells.next().unwrap();
    assert_eq!(cell.indicator(), MariadbBulkIndicator::BULK_INDICATOR_NONE);
    assert_eq!(cell.wire_type(), date);
    assert_eq!(cell.data(), &raw);
    assert_eq!((cell.row(), cell.column()), (0, 0));

    // The value itself is not the canonical encoding, so the explicit validation rejects it.
    let err = cell.validate().unwrap_err();
    assert_eq!(err.kind(), std::io::ErrorKind::InvalidData);
    assert!(matches!(
        err.get_ref()
            .and_then(|err| err.downcast_ref::<BulkExecuteError>()),
        Some(BulkExecuteError::InvalidRawValue { row: 0, column: 0 })
    ));
    assert!(cells.next().is_none());

    // Canonical values are converted into a `BulkParam` by the validation.
    let canonical = [0x04, 0xe8, 0x07, 0x01, 0x0f];
    let mut builder = bulk_builder(1024, 1);
    builder
        .add_row([Param::raw(date, canonical.to_vec())])
        .unwrap();
    let bytes = builder.build().unwrap().into_body(1);
    let parsed = BulkExecuteRequestReader::new(
        BulkRequestTypes::Unknown { num_params: 1 },
        &mut ParseBuf(&bytes),
    )
    .unwrap();
    let mut rows = parsed.rows();
    let mut cells = rows.next().unwrap().unwrap();
    assert_eq!(
        cells.next().unwrap().validate().unwrap(),
        BulkParam::Value(Param::raw(date, canonical.to_vec()))
    );
}

#[test]
fn reader_reports_body_errors_during_iteration() {
    let mut bytes = two_rows().into_body(7);
    bytes[11] = 0x04;

    let parsed = BulkExecuteRequestReader::new(
        BulkRequestTypes::Unknown { num_params: 2 },
        &mut ParseBuf(&bytes),
    )
    .unwrap();
    let mut rows = parsed.rows();

    let error = rows.next().unwrap().unwrap_err();
    assert_eq!(error.kind(), std::io::ErrorKind::InvalidData);
    assert!(rows.next().is_none());
}

#[test]
fn explicit_types_are_preserved() {
    let mut builder = bulk_builder(1024, 2);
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
fn rebinds_types_at_batch_start() {
    let mut builder = bulk_builder(1024, 1);

    builder.add_row([Param::int(1)]).unwrap();
    let first = builder.build().unwrap();
    assert!(
        first
            .flags()
            .contains(StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER)
    );
    assert_eq!(
        &first.into_body(1)[7..9],
        &[ColumnType::MYSQL_TYPE_LONGLONG as u8, 0]
    );

    // The first row of the next batch has another type: the batch carries the new type array.
    builder.add_row([Param::bytes(text("abc"))]).unwrap();
    let second = builder.build().unwrap();
    assert!(
        second
            .flags()
            .contains(StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER)
    );
    assert_eq!(
        &second.into_body(1)[7..9],
        &[ColumnType::MYSQL_TYPE_VAR_STRING as u8, 0]
    );

    // The same type in the following batch is reused: no type array is sent.
    builder.add_row([Param::bytes(text("def"))]).unwrap();
    let third = builder.build().unwrap();
    assert!(
        !third
            .flags()
            .contains(StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER)
    );
    assert_eq!(&third.into_body(1)[7..], &[0x00, 3, b'd', b'e', b'f']);
}

#[test]
fn untyped_null_borrows_known_column_types() {
    let mut builder = bulk_builder(1024, 1);
    builder.add_row([Param::int(1)]).unwrap();

    // `NULL` without a type is accepted while the column type is known.
    assert_eq!(builder.add_row([Param::null()]).unwrap(), None);

    let bytes = builder.build().unwrap().into_body(1);
    assert_eq!(&bytes[7..9], &[ColumnType::MYSQL_TYPE_LONGLONG as u8, 0]);
    // NONE + int64, then the NULL indicator.
    assert_eq!(&bytes[18..], &[1]);

    // A batch that starts with the same `NULL` reuses the known binding and sends no types.
    let mut builder = bulk_builder(1024, 1);
    builder.add_row([Param::int(1)]).unwrap();
    builder.build().unwrap();
    assert_eq!(builder.add_row([Param::null()]).unwrap(), None);
    let second = builder.build().unwrap();
    assert!(
        !second
            .flags()
            .contains(StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER)
    );
    assert_eq!(&second.into_body(1)[7..], &[1]);
}

#[test]
fn untyped_null_requires_known_column_types() {
    let mut builder = bulk_builder(1024, 1);
    assert_eq!(
        builder.add_row([Param::null()]).unwrap_err(),
        BulkExecuteError::NullWithoutType { row: 0, column: 0 }
    );

    let mut builder = bulk_builder(1024, 2);
    assert_eq!(
        builder.add_row([Param::int(1), Param::null()]).unwrap_err(),
        BulkExecuteError::NullWithoutType { row: 0, column: 1 }
    );
}

#[test]
fn untyped_null_cannot_borrow_across_a_new_binding() {
    let mut builder = bulk_builder(1024, 2);
    builder
        .add_row([Param::int(1), Param::bytes(text("abc"))])
        .unwrap();
    builder.build().unwrap();

    // The first row of the next batch changes the first column, so the binding is replaced and
    // the `NULL` column has no type to borrow.
    assert_eq!(
        builder
            .add_row([Param::bytes(text("xyz")), Param::null()])
            .unwrap_err(),
        BulkExecuteError::NullWithoutType { row: 0, column: 1 }
    );

    // With an explicit type the new binding is accepted.
    assert_eq!(
        builder
            .add_row([
                Param::bytes(text("xyz")),
                Param::null_as(ParamType::VarString)
            ])
            .unwrap(),
        None
    );
}

#[test]
fn type_change_in_the_middle_of_a_batch_returns_the_row() {
    let mut builder = bulk_builder(1024, 1);

    builder.add_row([Param::int(1)]).unwrap();
    let returned = builder
        .add_row([Param::bytes(text("abc"))])
        .unwrap()
        .expect("row with other types must be returned back");

    // The current batch keeps the int row and its type array.
    let first = builder.build().unwrap();
    assert_eq!(first.row_count(), 1);

    // The returned row becomes the first row of the next batch and establishes a new binding.
    assert_eq!(builder.add_row(returned).unwrap(), None);
    let second = builder.build().unwrap();
    assert!(
        second
            .flags()
            .contains(StmtBulkExecuteFlags::SEND_TYPES_TO_SERVER)
    );
    assert_eq!(
        &second.into_body(1)[7..9],
        &[ColumnType::MYSQL_TYPE_VAR_STRING as u8, 0]
    );
}

#[test]
fn json_maps_to_var_string() {
    let mut builder = bulk_builder(1024, 1);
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
    let mut builder = bulk_builder(8, 1);
    assert_eq!(
        builder.add_row([Param::int(1)]).unwrap_err(),
        BulkExecuteError::PacketSizeTooSmall {
            needed: 9,
            limit: 8
        }
    );
}

#[test]
fn rejects_rowless_batch_on_deserialize() {
    let bytes = two_rows().into_body(7);
    // Header (7 bytes) and types (2 bytes per column) without rows.
    let header_and_types = &bytes[..11];
    assert!(
        BulkExecuteRequestReader::new(
            BulkRequestTypes::Unknown { num_params: 2 },
            &mut ParseBuf(header_and_types),
        )
        .is_err()
    );
}

#[test]
fn build_iter_reports_row_errors() {
    let mut builder = bulk_builder(1024, 1);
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
    let mut builder = bulk_builder(1024, 3);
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
    let parsed = BulkExecuteRequestReader::new(
        BulkRequestTypes::Unknown { num_params: 3 },
        &mut ParseBuf(&bytes),
    )
    .unwrap();
    assert_eq!(parsed.row_data(), &bytes[13..]);
}

#[test]
fn reader_recovers_default_and_ignore_cells() {
    let mut builder = bulk_builder(1024, 3);
    builder
        .add_row([
            BulkParam::from(Param::int(1)),
            BulkParam::default_as(ParamType::VarString),
            BulkParam::ignore_as(ParamType::VarString),
        ])
        .unwrap();

    let bytes = builder.build().unwrap().into_body(7);
    let parsed = BulkExecuteRequestReader::new(
        BulkRequestTypes::Unknown { num_params: 3 },
        &mut ParseBuf(&bytes),
    )
    .unwrap();

    assert_eq!(parsed.row_data(), &bytes[13..]);
    let mut rows = parsed.rows();
    let mut cells = rows.next().unwrap().unwrap();
    assert_eq!(
        cells
            .next()
            .unwrap()
            .validate()
            .unwrap()
            .param()
            .unwrap()
            .value()
            .unwrap(),
        Value::Int(1)
    );
    let cell = cells.next().unwrap();
    assert_eq!(
        cell.indicator(),
        MariadbBulkIndicator::BULK_INDICATOR_DEFAULT
    );
    assert_eq!(
        cell.validate().unwrap(),
        BulkParam::Default(ParamKind::Raw(WireType::new(
            ColumnType::MYSQL_TYPE_VAR_STRING,
            StmtExecuteParamFlags::empty()
        )))
    );
    let cell = cells.next().unwrap();
    assert_eq!(
        cell.indicator(),
        MariadbBulkIndicator::BULK_INDICATOR_IGNORE
    );
    assert_eq!(
        cell.validate().unwrap(),
        BulkParam::Ignore(ParamKind::Raw(WireType::new(
            ColumnType::MYSQL_TYPE_VAR_STRING,
            StmtExecuteParamFlags::empty()
        )))
    );
    assert!(cells.next().is_none());
    assert!(rows.next().is_none());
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

fn varstring() -> WireType {
    WireType::new(
        ColumnType::MYSQL_TYPE_VAR_STRING,
        StmtExecuteParamFlags::empty(),
    )
}

#[test]
fn builder_enforces_fixed_arity_on_first_row() {
    let mut builder = bulk_builder(1024 * 1024, u16::MAX);
    let params = vec![Param::null(); usize::from(u16::MAX) + 1];

    assert_eq!(
        builder.add_row(params).unwrap_err(),
        BulkExecuteError::RowArity {
            row: 0,
            expected: usize::from(u16::MAX),
            actual: usize::from(u16::MAX) + 1,
        }
    );
}

#[test]
fn builder_validates_raw_values() {
    let long = WireType::new(ColumnType::MYSQL_TYPE_LONG, StmtExecuteParamFlags::empty());
    let mut builder = bulk_builder(1024, 1);

    assert_eq!(
        builder.add_row([Param::raw(long, vec![1, 2])]).unwrap_err(),
        BulkExecuteError::InvalidRawValue { row: 0, column: 0 }
    );
    assert_eq!(
        builder
            .add_row([Param::raw(long, vec![1, 0, 0, 0, 0])])
            .unwrap_err(),
        BulkExecuteError::InvalidRawValue { row: 0, column: 0 }
    );

    builder
        .add_row([Param::raw(long, vec![1, 0, 0, 0])])
        .unwrap();
}

#[test]
fn builder_accepts_raw_temporal_values_with_any_length() {
    let date = WireType::new(ColumnType::MYSQL_TYPE_DATE, StmtExecuteParamFlags::empty());
    let date4 = [0xe8, 0x07, 0x01, 0x0f];

    // The length is read as a length-encoded integer and the value itself is not inspected,
    // so non-canonical lengths are written as is.
    for value in [
        vec![0x00],
        vec![0x01, 0x2a],
        vec![0x04, date4[0], date4[1], date4[2], date4[3]],
        vec![0xfc, 0x04, 0x00, date4[0], date4[1], date4[2], date4[3]],
    ] {
        let mut builder = bulk_builder(1024, 1);
        assert_eq!(builder.add_row([Param::raw(date, value)]).unwrap(), None);
    }

    // The declared length must match the raw bytes exactly.
    for value in [
        vec![0x04, 0x01],
        vec![0x05, date4[0], date4[1], date4[2], date4[3]],
    ] {
        let mut builder = bulk_builder(1024, 1);
        assert_eq!(
            builder.add_row([Param::raw(date, value)]).unwrap_err(),
            BulkExecuteError::InvalidRawValue { row: 0, column: 0 }
        );
    }
}

#[test]
fn builder_validates_params() {
    let mut builder = bulk_builder(1024, 1);
    assert_eq!(
        builder
            .add_row([Param::datetime(2024, 5, 15, 25, 0, 0, 0)])
            .unwrap_err(),
        BulkExecuteError::InvalidParam {
            row: 0,
            column: 0,
            field: "hour"
        }
    );

    // Time zone offsets must fit the wire format, which stores whole minutes.
    let mut builder = bulk_builder(1024, 1);
    assert_eq!(
        builder
            .add_row([Param::datetime_tz(2024, 5, 15, 10, 0, 0, 0, 900)])
            .unwrap_err(),
        BulkExecuteError::InvalidParam {
            row: 0,
            column: 0,
            field: "offset_minutes"
        }
    );

    // A valid time zone offset is accepted.
    let mut builder = bulk_builder(1024, 1);
    assert_eq!(
        builder
            .add_row([Param::datetime_tz(2024, 5, 15, 10, 0, 0, 0, 180)])
            .unwrap(),
        None
    );

    // The row index is reported for later rows too.
    let mut builder = bulk_builder(1024, 1);
    assert_eq!(
        builder
            .add_row([Param::datetime(2024, 5, 15, 10, 0, 0, 0)])
            .unwrap(),
        None
    );
    assert_eq!(
        builder
            .add_row([Param::datetime(2024, 5, 15, 10, 60, 0, 0)])
            .unwrap_err(),
        BulkExecuteError::InvalidParam {
            row: 1,
            column: 0,
            field: "minute"
        }
    );
}

#[test]
fn budget_reserves_the_type_array_when_a_batch_rebinds_types() {
    // A tiny row takes 9 bytes with the type array (7 + 2 + 2) and 9 bytes without it
    // (7 + 2), so both batches fit into `17 - 1`.
    let mut builder = bulk_builder(17, 1);
    let tiny = Param::int(1).as_type(ParamType::Tiny).unwrap();
    builder.add_row([tiny.clone()]).unwrap();
    builder.build().unwrap();
    assert_eq!(builder.add_row([tiny]).unwrap(), None);
    builder.build().unwrap();

    // The first row of the next batch changes the type, so the batch needs the type array:
    // 7 + 2 + 1 + 8 = 18 > 16.
    assert_eq!(
        builder.add_row([Param::int(1)]).unwrap_err(),
        BulkExecuteError::RowTooLarge {
            needed: 18,
            limit: 17
        }
    );
}

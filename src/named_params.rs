// Copyright (c) 2017 Anatoly Ikorsky
//
// Licensed under the Apache License, Version 2.0
// <LICENSE-APACHE or http://www.apache.org/licenses/LICENSE-2.0> or the MIT
// license <LICENSE-MIT or http://opensource.org/licenses/MIT>, at your
// option. All files in the project carrying such notice may not be copied,
// modified, or distributed except according to those terms.

use std::borrow::Cow;

use crate::constants::SqlMode;

/// Appears if a statement have both named and positional parameters.
#[derive(Debug, Clone, Copy, Eq, PartialEq)]
pub struct MixedParamsError;

enum ParserState {
    TopLevel,
    // (string_delimiter, in_escape)
    InStringLiteral(u8, bool),
    MaybeInNamedParam,
    InNamedParam,
    InSharpComment,
    MaybeInDoubleDashComment1,
    MaybeInDoubleDashComment2,
    InDoubleDashComment,
    MaybeInCComment1,
    MaybeInCComment2,
    InCComment,
    MaybeExitCComment,
    InQuotedIdentifier,
    InBracketIdentifier,
    MaybeEndBracketIdentifier,
}

use self::ParserState::*;

/// Parsed named params (see [`ParsedNamedParams::parse`]).
#[derive(Debug, Clone, Eq, PartialEq)]
pub struct ParsedNamedParams<'a> {
    query: Cow<'a, [u8]>,
    params: Vec<Cow<'a, [u8]>>,
}

impl<'a> ParsedNamedParams<'a> {
    /// Parse named params in the given query.
    ///
    /// Parameters must be named according to the following convention:
    ///
    /// * parameter name must start with either `_` or `a..z`
    /// * parameter name may continue with `_`, `a..z` and `0..9`
    ///
    /// # Note
    ///
    /// This function assumes the default `sql_mode`, where a backslash is an escape character
    /// (see [`ParsedNamedParams::parse_with_sql_mode`]).
    pub fn parse(query: &'a [u8]) -> Result<Self, MixedParamsError> {
        Self::parse_with_sql_mode(query, SqlMode::empty())
    }

    /// Same as [`ParsedNamedParams::parse`], but respects the given `sql_mode`.
    ///
    /// Only the modes that affect the lexical structure of a query are taken into account:
    ///
    /// * `MODE_NO_BACKSLASH_ESCAPES` - a backslash is an ordinary character;
    /// * `MODE_ANSI_QUOTES` - a backslash is an ordinary character within double quotes;
    /// * `MODE_MSSQL` - bracket-quoted identifiers (`[...]`) are recognized; implies
    ///   `MODE_ANSI_QUOTES`.
    ///
    /// All other flags are ignored. Pass the effective value of the connection's `@@sql_mode`
    /// (which includes modes implied by composite sql_mode values).
    ///
    /// Note that MariaDB's `ORACLE` SQL mode also treats `:ident` and `:NUM` as server-side
    /// parameter markers. This is not handled here: a lowercase `:ident` is still parsed as a
    /// named parameter (which is valid after being rewritten to `?`), while `:NUM` is left to
    /// the server.
    pub fn parse_with_sql_mode(
        query: &'a [u8],
        sql_mode: SqlMode,
    ) -> Result<Self, MixedParamsError> {
        let no_backslash_escapes = sql_mode.contains(SqlMode::MODE_NO_BACKSLASH_ESCAPES);
        let mssql = sql_mode.contains(SqlMode::MODE_MSSQL);
        let ansi_quotes = sql_mode.contains(SqlMode::MODE_ANSI_QUOTES) || mssql;
        let has_escapes = |separator| !no_backslash_escapes && !(ansi_quotes && separator == b'"');

        let mut state = TopLevel;
        let mut have_positional = false;
        let mut cur_param = 0;
        // Vec<(colon_offset, start_offset, end_offset)>
        let mut params = Vec::new();
        for (i, c) in query.iter().enumerate() {
            let mut rematch = false;
            match state {
                TopLevel => rematch = true,
                InStringLiteral(separator, in_escape) => match c {
                    _ if in_escape => state = InStringLiteral(separator, false),
                    x if *x == separator => state = TopLevel,
                    b'\\' if has_escapes(separator) => state = InStringLiteral(separator, true),
                    _ => state = InStringLiteral(separator, false),
                },
                MaybeInNamedParam => match c {
                    b'a'..=b'z' | b'_' => {
                        params.push((i - 1, i, 0));
                        state = InNamedParam;
                    }
                    _ => rematch = true,
                },
                InNamedParam => {
                    if !matches!(c, b'a'..=b'z' | b'0'..=b'9' | b'_') {
                        params[cur_param].2 = i;
                        cur_param += 1;
                        rematch = true;
                    }
                }
                InSharpComment => {
                    if *c == b'\n' {
                        state = TopLevel
                    }
                }
                MaybeInDoubleDashComment1 => match c {
                    b'-' => state = MaybeInDoubleDashComment2,
                    _ => rematch = true,
                },
                MaybeInDoubleDashComment2 => {
                    if c.is_ascii_whitespace() && *c != b'\n' {
                        state = InDoubleDashComment
                    } else if *c != b'-' {
                        // the last two dashes of `--- ` still open a comment
                        rematch = true
                    }
                }
                InDoubleDashComment => {
                    if *c == b'\n' {
                        state = TopLevel
                    }
                }
                MaybeInCComment1 => match c {
                    b'*' => state = MaybeInCComment2,
                    _ => rematch = true,
                },
                MaybeInCComment2 => match c {
                    b'!' | b'+' => state = TopLevel, // extensions and optimizer hints
                    b'*' => state = MaybeExitCComment,
                    _ => state = InCComment,
                },
                InCComment => {
                    if *c == b'*' {
                        state = MaybeExitCComment
                    }
                }
                MaybeExitCComment => match c {
                    b'/' => state = TopLevel,
                    b'*' => (),
                    _ => state = InCComment,
                },
                InQuotedIdentifier => {
                    if *c == b'`' {
                        state = TopLevel
                    }
                }
                InBracketIdentifier => {
                    if *c == b']' {
                        state = MaybeEndBracketIdentifier
                    }
                }
                MaybeEndBracketIdentifier => {
                    if *c == b']' {
                        // `]]` is an escaped closing bracket.
                        state = InBracketIdentifier
                    } else {
                        rematch = true;
                    }
                }
            }
            if rematch {
                have_positional |= *c == b'?';
                state = match c {
                    b':' => MaybeInNamedParam,
                    b'/' => MaybeInCComment1,
                    b'-' => MaybeInDoubleDashComment1,
                    b'#' => InSharpComment,
                    b'\'' => InStringLiteral(b'\'', false),
                    b'"' => InStringLiteral(b'"', false),
                    b'`' => InQuotedIdentifier,
                    b'[' if mssql => InBracketIdentifier,
                    _ => TopLevel,
                }
            }
        }

        if let InNamedParam = state {
            params[cur_param].2 = query.len();
        }

        if !params.is_empty() {
            if have_positional {
                return Err(MixedParamsError);
            }
            let mut real_query = Vec::with_capacity(query.len());
            let mut last = 0;
            let mut out_params = Vec::with_capacity(params.len());
            for (colon_offset, start, end) in params {
                real_query.extend(&query[last..colon_offset]);
                real_query.push(b'?');
                last = end;
                out_params.push(Cow::Borrowed(&query[start..end]));
            }
            real_query.extend(&query[last..]);
            Ok(Self {
                query: Cow::Owned(real_query),
                params: out_params,
            })
        } else {
            Ok(Self {
                query: Cow::Borrowed(query),
                params: vec![],
            })
        }
    }

    /// Returns a query string to pass to MySql (named parameters have been replaced with `?`).
    pub fn query(&self) -> &[u8] {
        &self.query
    }

    /// Names of named parameters in order of appearance.
    ///
    /// # Note
    ///
    /// * the returned slice might be empty if original query contained
    ///   no named parameters.
    /// * same name may appear multiple times.
    pub fn params(&self) -> &[Cow<'a, [u8]>] {
        &self.params
    }
}

#[cfg(test)]
mod test {
    use super::*;

    macro_rules! cows {
        ($($l:expr_2021),+ $(,)?) => { &[$(Cow::Borrowed(&$l[..]),)*] };
    }

    #[test]
    fn should_parse_named_params() {
        let result = ParsedNamedParams::parse(b":a :b").unwrap();
        assert_eq!(result.query(), b"? ?");
        assert_eq!(result.params(), cows!(b"a", b"b"));

        let result = ParsedNamedParams::parse(b"SELECT (:a-10)").unwrap();
        assert_eq!(result.query(), b"SELECT (?-10)");
        assert_eq!(result.params(), cows!(b"a"));

        let result = ParsedNamedParams::parse(br#"SELECT '"\':a' "'\"':c" :b"#).unwrap();
        assert_eq!(result.query(), br#"SELECT '"\':a' "'\"':c" ?"#);
        assert_eq!(result.params(), cows!(b"b"));

        let result = ParsedNamedParams::parse(br":a_Aa:b").unwrap();
        assert_eq!(result.query(), b"?Aa?");
        assert_eq!(result.params(), cows!(b"a_", b"b"));

        let result = ParsedNamedParams::parse(br"::b").unwrap();
        assert_eq!(result.query(), b":?");
        assert_eq!(result.params(), cows!(b"b"));

        ParsedNamedParams::parse(b":a ?").unwrap_err();
    }

    #[test]
    fn should_allow_numbers_in_param_name() {
        let result = ParsedNamedParams::parse(b":a1 :a2").unwrap();
        assert_eq!(result.query(), b"? ?");
        assert_eq!(result.params(), cows!(b"a1", b"a2"));

        let result = ParsedNamedParams::parse(b":1a :2a").unwrap();
        assert_eq!(result.query(), b":1a :2a");
        assert!(result.params().is_empty());
    }

    #[test]
    fn special_characters_in_query() {
        let result =
            ParsedNamedParams::parse("SELECT 1 FROM été WHERE thing = :param;".as_bytes()).unwrap();
        assert_eq!(
            result.query(),
            "SELECT 1 FROM été WHERE thing = ?;".as_bytes()
        );
        assert_eq!(result.params(), cows!(b"param"));
    }

    #[test]
    fn comments_with_question_marks() {
        let result = ParsedNamedParams::parse(
            "SELECT 1 FROM my_table WHERE thing = :param;/* question\n  mark '?' in multiline\n\
            comment? */\n# ??- sharp comment -??\n-- dash-dash?\n/*! extention param :param2 */\n\
            /*+ optimizer hint :param3 */; select :foo; # another comment?"
                .as_bytes(),
        )
        .unwrap();
        assert_eq!(
            result.query(),
            b"SELECT 1 FROM my_table WHERE thing = ?;/* question\n  mark '?' in multiline\n\
        comment? */\n# ??- sharp comment -??\n-- dash-dash?\n/*! extention param ? */\n\
        /*+ optimizer hint ? */; select ?; # another comment?"
        );
        assert_eq!(
            result.params(),
            cows!(b"param", b"param2", b"param3", b"foo"),
        );
    }

    #[test]
    fn quoted_identifier() {
        let result = ParsedNamedParams::parse(b"INSERT INTO `my:table` VALUES (?)").unwrap();
        assert_eq!(result.query(), b"INSERT INTO `my:table` VALUES (?)");
        assert!(result.params().is_empty());

        let result = ParsedNamedParams::parse(b"INSERT INTO `my:table` VALUES (:foo)").unwrap();
        assert_eq!(result.query(), b"INSERT INTO `my:table` VALUES (?)");
        assert_eq!(result.params(), cows!(b"foo"));
    }

    #[test]
    fn operator_before_quote_or_param() {
        for query in [
            &b"SELECT `price`-`discount` AS `my:name` FROM t"[..],
            b"SELECT `total`/`seats` AS `my:name` FROM t",
            b"SELECT 10-'1:a', 10/\"1:b\", 10--'1:c'",
        ] {
            let result = ParsedNamedParams::parse(query).unwrap();
            assert_eq!(result.query(), query);
            assert!(result.params().is_empty());
        }

        let result = ParsedNamedParams::parse(b"UPDATE t SET a = a-:foo, b = b/:bar").unwrap();
        assert_eq!(result.query(), b"UPDATE t SET a = a-?, b = b/?");
        assert_eq!(result.params(), cows!(b"foo", b"bar"));

        ParsedNamedParams::parse(b"SELECT :a-?").unwrap_err();
    }

    #[test]
    fn comment_next_to_param() {
        let result = ParsedNamedParams::parse(
            b"SELECT :a/* :x */, :b# :x\n, :c-- :x\n, /**/ :d /** :x **/, :e --- :x",
        )
        .unwrap();
        assert_eq!(
            result.query(),
            b"SELECT ?/* :x */, ?# :x\n, ?-- :x\n, /**/ ? /** :x **/, ? --- :x"
        );
        assert_eq!(result.params(), cows!(b"a", b"b", b"c", b"d", b"e"));
    }

    #[test]
    fn issue_179_string_literal_extended_due_to_improper_escape_sequence_handling() {
        let result =
            ParsedNamedParams::parse(br"INSERT INTO `my:table` VALUES (:one, ':two\\', :three)")
                .unwrap();
        assert_eq!(
            result.query(),
            br"INSERT INTO `my:table` VALUES (?, ':two\\', ?)"
        );
        assert_eq!(
            result.params(),
            &[Cow::Borrowed(&b"one"[..]), Cow::Borrowed(b"three")]
        );
    }

    #[test]
    fn backslash_depends_on_sql_mode() {
        let default = SqlMode::empty();
        let no_escapes = SqlMode::MODE_NO_BACKSLASH_ESCAPES;
        let ansi_quotes = SqlMode::MODE_ANSI_QUOTES;

        for (sql_mode, query, expected) in [
            (default, r"'\', ':a', :b", r"'\', '?', :b"),
            (no_escapes, r"'\', ':a', :b", r"'\', ':a', ?"),
            (ansi_quotes, r"'\', ':a', :b", r"'\', '?', :b"),
            (default, r#""\", ":a", :b"#, r#""\", "?", :b"#),
            (no_escapes, r#""\", ":a", :b"#, r#""\", ":a", ?"#),
            (ansi_quotes, r#""\", ":a", :b"#, r#""\", ":a", ?"#),
        ] {
            let result =
                ParsedNamedParams::parse_with_sql_mode(query.as_bytes(), sql_mode).unwrap();
            assert_eq!(result.query(), expected.as_bytes());
        }
    }

    #[test]
    fn mssql_bracket_identifiers() {
        let result = ParsedNamedParams::parse_with_sql_mode(
            b"SELECT [a?b], [c:d], [e]]f], :x",
            SqlMode::MODE_MSSQL,
        )
        .unwrap();
        assert_eq!(result.query(), b"SELECT [a?b], [c:d], [e]]f], ?");
        assert_eq!(result.params(), cows!(b"x"));
    }

    #[test]
    fn mssql_brackets_require_the_flag() {
        let result =
            ParsedNamedParams::parse_with_sql_mode(b"SELECT [a:b], :x", SqlMode::empty()).unwrap();
        assert_eq!(result.query(), b"SELECT [a?], ?");
        assert_eq!(result.params(), cows!(b"b", b"x"));
    }

    #[test]
    fn mssql_implies_ansi_quotes() {
        let result =
            ParsedNamedParams::parse_with_sql_mode(br#"SELECT 1 AS "a\", :x"#, SqlMode::MODE_MSSQL)
                .unwrap();
        assert_eq!(result.query(), br#"SELECT 1 AS "a\", ?"#);
        assert_eq!(result.params(), cows!(b"x"));
    }

    #[test]
    fn mssql_keeps_single_quote_escapes() {
        let result =
            ParsedNamedParams::parse_with_sql_mode(br"'\', ':a', :b", SqlMode::MODE_MSSQL).unwrap();
        assert_eq!(result.query(), br"'\', '?', :b");
        assert_eq!(result.params(), cows!(b"a"));
    }

    #[test]
    fn combined_named_params_flags() {
        let sql_mode =
            SqlMode::MODE_NO_BACKSLASH_ESCAPES | SqlMode::MODE_ANSI_QUOTES | SqlMode::MODE_MSSQL;
        let result =
            ParsedNamedParams::parse_with_sql_mode(br#"SELECT [a?b], '\', "a\b", :x"#, sql_mode)
                .unwrap();
        assert_eq!(result.query(), br#"SELECT [a?b], '\', "a\b", ?"#);
        assert_eq!(result.params(), cows!(b"x"));
    }

    #[test]
    fn unrelated_sql_modes_are_ignored() {
        let sql_mode = SqlMode::MODE_PIPES_AS_CONCAT
            | SqlMode::MODE_IGNORE_SPACE
            | SqlMode::MODE_ONLY_FULL_GROUP_BY;
        let result = ParsedNamedParams::parse_with_sql_mode(br"'\', ':a', :b", sql_mode).unwrap();
        assert_eq!(result.query(), br"'\', '?', :b");
        assert_eq!(result.params(), cows!(b"a"));
    }

    #[cfg(feature = "nightly")]
    mod bench {
        use super::*;

        #[bench]
        fn parse_ten_named_params(bencher: &mut test::Bencher) {
            bencher.iter(|| {
                let result = ParsedNamedParams::parse(
                    r#"
                SELECT :one, :two, :three, :four, :five, :six, :seven, :eight, :nine, :ten
                "#,
                )
                .unwrap();
                test::black_box(result);
            });
        }

        #[bench]
        fn parse_zero_named_params(bencher: &mut test::Bencher) {
            bencher.iter(|| {
                let result = ParsedNamedParams::parse(
                    r"
                SELECT one, two, three, four, five, six, seven, eight, nine, ten
                ",
                )
                .unwrap();
                test::black_box(result);
            });
        }
    }
}

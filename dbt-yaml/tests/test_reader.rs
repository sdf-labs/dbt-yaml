//! Regression tests for the libyaml reader and scanner at the edges of the
//! input: characters that YAML does not allow, invalid UTF-8, byte order
//! marks, and input that stops in the middle of a token.
//! The expected results record the current behavior. If a change to the
//! reader or the scanner changes a result, a test fails.

use dbt_yaml::Value;

/// Parses `input` with `from_slice`, with `from_reader`, and with `from_str`
/// if `input` is valid UTF-8. All of them must give the same result.
///
/// A value shows each node as `node@line:column[index]`, then the end of the
/// span of the root node.
#[track_caller]
fn parse(input: impl AsRef<[u8]>) -> Result<String, String> {
    let input = input.as_ref();
    let result = render_result(dbt_yaml::from_slice(input));
    assert_eq!(render_result(dbt_yaml::from_reader(input)), result);
    if let Ok(input) = std::str::from_utf8(input) {
        assert_eq!(render_result(dbt_yaml::from_str(input)), result);
    }
    result
}

#[track_caller]
fn check(input: impl AsRef<[u8]>, expected: Result<&str, &str>) {
    let input = input.as_ref();
    let expected = expected.map(str::to_owned).map_err(str::to_owned);
    assert_eq!(parse(input), expected, "input: {input:?}");
}

fn render_result(result: Result<Value, dbt_yaml::Error>) -> Result<String, String> {
    match result {
        Ok(value) => {
            let end = value.span().end;
            let root = render(&value);
            Ok(format!(
                "{root} end {}:{}[{}]",
                end.line, end.column, end.index
            ))
        }
        Err(error) => Err(error.to_string()),
    }
}

fn render(value: &Value) -> String {
    let node = match value {
        Value::Null(_) => "null".to_owned(),
        Value::Bool(bool, _) => bool.to_string(),
        Value::Number(number, _) => number.to_string(),
        Value::String(string, _) => format!("{string:?}"),
        Value::Sequence(sequence, _) => {
            let items: Vec<String> = sequence.iter().map(render).collect();
            format!("[{}]", items.join(", "))
        }
        Value::Mapping(mapping, _) => {
            let entries: Vec<String> = mapping
                .iter()
                .map(|(key, value)| format!("{}: {}", render(key), render(value)))
                .collect();
            format!("{{{}}}", entries.join(", "))
        }
        Value::Tagged(tagged, _) => format!("{} {}", tagged.tag, render(&tagged.value)),
        #[cfg(feature = "yaml_11")]
        Value::Timestamp(timestamp, _) => format!("{timestamp:?}"),
    };
    let start = value.span().start;
    format!("{node}@{}:{}[{}]", start.line, start.column, start.index)
}

/// Returns the result of parsing `a: <scalar>` with no line break at the end.
fn single_entry(scalar: &str) -> Result<String, String> {
    let end = "a: ".len() + scalar.len();
    Ok(format!(
        "{{\"a\"@1:1[0]: {scalar:?}@1:4[3]}}@1:1[0] end 2:1[{end}]"
    ))
}

#[test]
fn test_disallowed_characters() {
    for ch in [
        '\u{0}', '\u{1}', '\u{8}', '\u{B}', '\u{C}', '\u{E}', '\u{1F}', '\u{7F}', '\u{80}',
        '\u{84}', '\u{86}', '\u{9F}', '\u{FFFE}', '\u{FFFF}',
    ] {
        check(
            format!("a: {ch}"),
            Err("control characters are not allowed at position 3"),
        );
    }
}

#[test]
fn test_allowed_characters() {
    for ch in [
        '\t',
        ' ',
        '~',
        '\u{A0}',
        '\u{D7FF}',
        '\u{E000}',
        '\u{FFFD}',
        '\u{10000}',
        '\u{10FFFF}',
    ] {
        let scalar = format!("x{ch}y");
        assert_eq!(parse(format!("a: {scalar}")), single_entry(&scalar));
    }
}

#[test]
fn test_disallowed_character_position() {
    check("\x01", Err("control characters are not allowed"));
    check(
        "a: 1\nb: \x01\n",
        Err("control characters are not allowed at position 8"),
    );
    check(
        "a: 1 # \x01\n",
        Err("control characters are not allowed at position 7"),
    );
    check(
        "a: \"\x01\"\n",
        Err("control characters are not allowed at position 4"),
    );
    check(
        "a: '\x01'\n",
        Err("control characters are not allowed at position 4"),
    );
    check(
        "a: |\n  \x01\n",
        Err("control characters are not allowed at position 7"),
    );
}

/// The reader checks each block of 16 KiB before the scanner reads from it.
/// Thus in the first block, an error from the reader comes before a syntax
/// error that is earlier in the input.
#[test]
fn test_reader_error_before_syntax_error() {
    check(
        "]\x01",
        Err("control characters are not allowed at position 1"),
    );

    let control_character_at = |offset: usize| {
        let mut input = b"]".to_vec();
        input.resize(offset, b'x');
        input.push(b'\x01');
        input
    };
    check(
        control_character_at(16383),
        Err("control characters are not allowed at position 16383"),
    );
    check(
        control_character_at(16384),
        Err("did not find expected node content, while parsing a block node"),
    );
}

#[test]
fn test_invalid_utf8() {
    check(b"\x80", Err("invalid leading UTF-8 octet"));
    check(
        b"a: \x80\n",
        Err("invalid leading UTF-8 octet at position 3"),
    );
    check(
        b"a: \xFF\n",
        Err("invalid leading UTF-8 octet at position 3"),
    );
    check(
        b"a: \xF8\x88\x80\x80\x80\n",
        Err("invalid leading UTF-8 octet at position 3"),
    );
    check(
        b"a: 1\nb: 2\nc: \xFF\n",
        Err("invalid leading UTF-8 octet at position 13"),
    );

    check(
        b"a: \xC0\x80\n",
        Err("invalid length of a UTF-8 sequence at position 3"),
    );
    check(
        b"a: \xE0\x80\x80\n",
        Err("invalid length of a UTF-8 sequence at position 3"),
    );
    check(
        b"a: \xF0\x80\x80\x80\n",
        Err("invalid length of a UTF-8 sequence at position 3"),
    );

    check(
        b"a: \xC3a\n",
        Err("invalid trailing UTF-8 octet at position 4"),
    );
    check(
        b"a: \xE2\x82a\n",
        Err("invalid trailing UTF-8 octet at position 5"),
    );
    check(
        b"a: \xF0\x9F\x98a\n",
        Err("invalid trailing UTF-8 octet at position 6"),
    );

    check(
        b"a: \xED\xA0\x80\n",
        Err("invalid Unicode character at position 3"),
    );
    check(
        b"a: \xED\xBF\xBF\n",
        Err("invalid Unicode character at position 3"),
    );
    check(
        b"a: \xF4\x90\x80\x80\n",
        Err("invalid Unicode character at position 3"),
    );
}

#[test]
fn test_truncated_utf8() {
    check(
        b"a: \xC3",
        Err("incomplete UTF-8 octet sequence at position 3"),
    );
    check(
        b"a: \xE2\x82",
        Err("incomplete UTF-8 octet sequence at position 3"),
    );
    check(
        b"a: \xF0\x9F\x98",
        Err("incomplete UTF-8 octet sequence at position 3"),
    );
}

/// The reader reads the input in blocks of 16 KiB. A UTF-8 sequence can
/// start in one block and stop in the next block.
#[test]
#[cfg_attr(miri, ignore = "takes more than a minute in Miri")]
fn test_utf8_across_blocks() {
    for offset in 16381..=16384 {
        let mut scalar = "x".repeat(offset - "a: ".len());
        scalar.push('😀');
        assert_eq!(parse(format!("a: {scalar}")), single_entry(&scalar));

        let mut input = b"a: ".to_vec();
        input.resize(offset, b'x');
        input.extend_from_slice(b"\xF0\x9F\x98");
        assert_eq!(
            parse(&input),
            Err(format!(
                "incomplete UTF-8 octet sequence at position {offset}"
            )),
        );
    }
}

#[test]
fn test_multibyte_character_at_end_of_input() {
    check("é", Ok("\"é\"@1:1[0] end 2:1[2]"));
    check("😀", Ok("\"😀\"@1:1[0] end 2:1[4]"));
    check("a: é", Ok("{\"a\"@1:1[0]: \"é\"@1:4[3]}@1:1[0] end 2:1[5]"));
    check("a: €", Ok("{\"a\"@1:1[0]: \"€\"@1:4[3]}@1:1[0] end 2:1[6]"));
    check(
        "a: 😀",
        Ok("{\"a\"@1:1[0]: \"😀\"@1:4[3]}@1:1[0] end 2:1[7]"),
    );
    check("😀: 1", Ok("{\"😀\"@1:1[0]: 1@1:4[6]}@1:1[0] end 2:1[7]"));
    check("--- 😀", Ok("\"😀\"@1:1[0] end 2:1[8]"));
    check(
        "a: \"é\"",
        Ok("{\"a\"@1:1[0]: \"é\"@1:4[3]}@1:1[0] end 2:1[7]"),
    );
    check(
        "a: 'é'",
        Ok("{\"a\"@1:1[0]: \"é\"@1:4[3]}@1:1[0] end 2:1[7]"),
    );
    check("|\n  é", Ok("\"é\"@1:1[0] end 3:1[6]"));
    check(">\n  😀", Ok("\"😀\"@1:1[0] end 3:1[8]"));
}

#[test]
fn test_comment_at_end_of_input() {
    check("# 😀", Ok("null@1:1[0] end 2:1[6]"));
    check("a: 1 # c", Ok("{\"a\"@1:1[0]: 1@1:4[3]}@1:1[0] end 2:1[8]"));
    check(
        "a: 1 # 😀",
        Ok("{\"a\"@1:1[0]: 1@1:4[3]}@1:1[0] end 2:1[11]"),
    );
}

#[test]
fn test_whitespace_at_end_of_input() {
    check(
        "a: b  ",
        Ok("{\"a\"@1:1[0]: \"b\"@1:4[3]}@1:1[0] end 2:1[6]"),
    );
    check(
        "a: b\t",
        Ok("{\"a\"@1:1[0]: \"b\"@1:4[3]}@1:1[0] end 2:1[5]"),
    );
    check("a: 1\r", Ok("{\"a\"@1:1[0]: 1@1:4[3]}@1:1[0] end 2:1[5]"));
    check("a: 1\r\n", Ok("{\"a\"@1:1[0]: 1@1:4[3]}@1:1[0] end 2:1[6]"));
    check(
        "a: 1\u{85}",
        Ok("{\"a\"@1:1[0]: 1@1:4[3]}@1:1[0] end 2:1[6]"),
    );
    check(
        "a: 1\u{2028}",
        Ok("{\"a\"@1:1[0]: 1@1:4[3]}@1:1[0] end 2:1[7]"),
    );
}

#[test]
fn test_indicator_at_end_of_input() {
    check("---", Ok("null@1:1[0] end 2:1[3]"));
    check(
        "...",
        Err("did not find expected node content, while parsing a block node"),
    );
    check("-", Ok("[null@1:2[1]]@1:1[0] end 2:1[1]"));
    check("- ", Ok("[null@1:2[1]]@1:1[0] end 2:1[2]"));
    check("?", Ok("{null@1:2[1]: null@2:1[1]}@1:1[0] end 2:1[1]"));
    check(
        ":",
        Err("did not find expected key, while parsing a block mapping"),
    );
    check("a:", Ok("{\"a\"@1:1[0]: null@1:3[2]}@1:1[0] end 2:1[2]"));
    check(
        "[",
        Err("did not find expected node content at line 2 column 1, while parsing a flow node"),
    );
    check(
        "{a: 1",
        Err("did not find expected ',' or '}' at line 2 column 1, while parsing a flow mapping"),
    );
    check("&a", Ok("null@1:1[0] end 2:1[2]"));
    check("*a", Err("unknown anchor at line 1 column 1"));
    check("!t", Ok("!t null@2:1[2]@1:1[0] end 2:1[2]"));
    check(
        "%YAML 1.1",
        Err("did not find expected <document start> at line 2 column 1"),
    );
    check(
        "%TAG ! tag:x,2000:",
        Err("did not find expected <document start> at line 2 column 1"),
    );
}

#[test]
fn test_quoted_scalar_at_end_of_input() {
    check("'a'''", Ok("\"a'\"@1:1[0] end 2:1[5]"));
    check("\"\\x41\"", Ok("\"A\"@1:1[0] end 2:1[6]"));
    check(
        "a: \"é",
        Err("found unexpected end of stream at line 1 column 6, while scanning a quoted scalar at line 1 column 4"),
    );
    check(
        "a: 'é",
        Err("found unexpected end of stream at line 1 column 6, while scanning a quoted scalar at line 1 column 4"),
    );
    check(
        "\"a\\\n",
        Err("found unexpected end of stream at line 2 column 1, while scanning a quoted scalar"),
    );
    check(
        "\"\\",
        Err("found unknown escape character at line 1 column 2, while parsing a quoted scalar"),
    );
    check(
        "\"\\x4",
        Err("did not find expected hexadecimal number at line 1 column 4, while parsing a quoted scalar"),
    );
    check(
        "\"\\u00e",
        Err("did not find expected hexadecimal number at line 1 column 4, while parsing a quoted scalar"),
    );
    check(
        "\"\\U0001F60",
        Err("did not find expected hexadecimal number at line 1 column 4, while parsing a quoted scalar"),
    );
}

#[test]
fn test_block_scalar_at_end_of_input() {
    check("|", Ok("\"\"@1:1[0] end 2:1[1]"));
    check("|+\n  a\n\n", Ok("\"a\\n\\n\"@1:1[0] end 4:1[8]"));
}

/// A byte order mark at the start of the input is not part of the document.
/// Byte indexes count it, but columns do not.
#[test]
fn test_byte_order_mark_at_start() {
    check("\u{FEFF}", Ok("null@1:1[0] end 1:1[3]"));
    check("\u{FEFF}a", Ok("\"a\"@1:1[0] end 2:1[4]"));
    check(
        "\u{FEFF}a: 1\nb: 2\n",
        Ok("{\"a\"@1:1[3]: 1@1:4[6], \"b\"@2:1[8]: 2@2:4[11]}@1:1[0] end 3:1[13]"),
    );
    check(
        "\u{FEFF}- a\n- b\n",
        Ok("[\"a\"@1:3[5], \"b\"@2:3[9]]@1:1[0] end 3:1[11]"),
    );
    check(
        "\u{FEFF}---\na: 1\nb: 2\n",
        Ok("{\"a\"@2:1[7]: 1@2:4[10], \"b\"@3:1[12]: 2@3:4[15]}@1:1[0] end 4:1[17]"),
    );
    check(
        "\u{FEFF}# c\na: 1\n",
        Ok("{\"a\"@2:1[7]: 1@2:4[10]}@1:1[0] end 3:1[12]"),
    );
    check(
        "\u{FEFF}{a: 1, b: 2}",
        Ok("{\"a\"@1:2[4]: 1@1:5[7], \"b\"@1:8[10]: 2@1:11[13]}@1:1[0] end 2:1[15]"),
    );

    check(
        "\u{FEFF}a: 'x",
        Err("found unexpected end of stream at line 1 column 6, while scanning a quoted scalar at line 1 column 4"),
    );
    check(
        "\u{FEFF}a: \x01",
        Err("control characters are not allowed at position 6"),
    );
    check(
        b"\xEF\xBB\xBFa: \xFF",
        Err("invalid leading UTF-8 octet at position 6"),
    );
}

/// libyaml skips a byte order mark at the start of a line, but it counts the
/// mark as a column.
#[test]
fn test_second_byte_order_mark_at_start() {
    check(
        "\u{FEFF}\u{FEFF}a: 1\n",
        Ok("{\"a\"@1:2[6]: 1@1:5[9]}@1:1[0] end 2:1[11]"),
    );
}

#[test]
fn test_incomplete_byte_order_mark() {
    check(b"\xEF\xBB", Err("incomplete UTF-8 octet sequence"));
    check(
        b"\xEF\xBBa",
        Err("invalid trailing UTF-8 octet at position 2"),
    );
}

#[test]
fn test_byte_order_mark_inside_document() {
    check(
        "a: x\u{FEFF}y\n",
        Ok("{\"a\"@1:1[0]: \"x\\u{feff}y\"@1:4[3]}@1:1[0] end 2:1[9]"),
    );
    check(
        "a: \u{FEFF}y\n",
        Ok("{\"a\"@1:1[0]: \"\\u{feff}y\"@1:4[3]}@1:1[0] end 2:1[8]"),
    );
    check(
        "a: \"\u{FEFF}\"\n",
        Ok("{\"a\"@1:1[0]: \"\\u{feff}\"@1:4[3]}@1:1[0] end 2:1[9]"),
    );
    check(
        "a: 1\n\u{FEFF}b: 2\n",
        Err("did not find expected key at line 2 column 2, while parsing a block mapping"),
    );
}

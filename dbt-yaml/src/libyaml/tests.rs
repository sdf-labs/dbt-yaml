use crate::libyaml::emitter::{self, Emitter};
use crate::libyaml::parser::{Event, Parser};
use std::borrow::Cow;

/// Parses `input` and returns its events in the notation of the YAML test
/// suite, or the error.
fn events(input: &str) -> Result<Vec<String>, String> {
    let mut parser = Parser::new(Cow::Borrowed(input.as_bytes()));
    let mut events = Vec::new();
    loop {
        let (event, _mark) = parser.next().map_err(|err| err.to_string())?;
        let event = match event {
            Event::StreamStart => "+STR".to_owned(),
            Event::StreamEnd => "-STR".to_owned(),
            Event::DocumentStart => "+DOC".to_owned(),
            Event::DocumentEnd => "-DOC".to_owned(),
            Event::Alias(_) => "=ALI".to_owned(),
            Event::Scalar(scalar) => format!("=VAL :{}", String::from_utf8_lossy(&scalar.value)),
            Event::SequenceStart(_) => "+SEQ".to_owned(),
            Event::SequenceEnd => "-SEQ".to_owned(),
            Event::MappingStart(_) => "+MAP".to_owned(),
            Event::MappingEnd => "-MAP".to_owned(),
        };
        let done = event == "-STR";
        events.push(event);
        if done {
            return Ok(events);
        }
    }
}

/// Parses `input` and returns the number of events, or the error.
fn count_events(input: &str) -> Result<usize, String> {
    events(input).map(|events| events.len())
}

fn nested_block_mappings(depth: usize) -> String {
    (0..depth).map(|i| " ".repeat(i) + "a:\n").collect()
}

#[test]
#[cfg_attr(miri, ignore = "takes more than a minute in Miri")]
fn test_flow_nesting_limit() {
    for (open, close, count) in [("[", "]", 2_004), ("{", "}", 3_003)] {
        let yaml = open.repeat(1_000) + &close.repeat(1_000);
        assert_eq!(Ok(count), count_events(&yaml));

        let yaml = open.repeat(1_001) + &close.repeat(1_001);
        assert_eq!(
            Err(
                "exceeded maximum nesting depth at line 1 column 1001, while increasing flow level"
                    .to_owned()
            ),
            count_events(&yaml),
        );
    }
}

#[test]
fn test_block_sequence_nesting_limit() {
    let yaml = "- ".repeat(999) + "a\n";
    assert_eq!(Ok(2_003), count_events(&yaml));

    let yaml = "- ".repeat(1_000) + "a\n";
    assert_eq!(
        Err(
            "exceeded maximum nesting depth at line 1 column 1999, while increasing block level"
                .to_owned()
        ),
        count_events(&yaml),
    );
}

#[test]
#[cfg_attr(miri, ignore = "takes more than a minute in Miri")]
fn test_block_mapping_nesting_limit() {
    assert_eq!(Ok(3_002), count_events(&nested_block_mappings(999)));
    assert_eq!(
        Err(
            "exceeded maximum nesting depth at line 1000 column 1001, while increasing block level"
                .to_owned()
        ),
        count_events(&nested_block_mappings(1_000)),
    );
}

#[test]
fn test_block_and_flow_nesting_limit() {
    let yaml = "- ".repeat(500) + &"[".repeat(500) + &"]".repeat(500);
    assert_eq!(Ok(2_004), count_events(&yaml));

    let yaml = "- ".repeat(500) + &"[".repeat(501) + &"]".repeat(501);
    assert_eq!(
        Err(
            "exceeded maximum nesting depth at line 1 column 1501, while increasing flow level"
                .to_owned()
        ),
        count_events(&yaml),
    );
}

#[test]
#[cfg_attr(miri, ignore = "takes more than 30 seconds in Miri")]
fn test_nesting_limit_with_simple_keys() {
    // Without the nesting limit, the time to scan this input increases as the
    // square of its length.
    let yaml = "{a: ".repeat(1_001);
    assert_eq!(
        Err(
            "exceeded maximum nesting depth at line 1 column 4001, while increasing flow level"
                .to_owned()
        ),
        count_events(&yaml),
    );
}

#[test]
fn test_explicit_key_before_flow_sequence_end() {
    let expected = [
        "+STR", "+DOC", "+SEQ", "+MAP", "=VAL :", "=VAL :", "-MAP", "-SEQ", "-DOC", "-STR",
    ];
    for yaml in ["[?]", "[? ]", "[ ? ]", "[ ?\n]"] {
        assert_eq!(
            Ok(expected.map(str::to_owned).to_vec()),
            events(yaml),
            "{yaml:?}"
        );
    }

    let expected = [
        "+STR", "+DOC", "+SEQ", "+SEQ", "+MAP", "=VAL :", "=VAL :", "-MAP", "-SEQ", "=VAL :a",
        "-SEQ", "-DOC", "-STR",
    ];
    assert_eq!(Ok(expected.map(str::to_owned).to_vec()), events("[[?], a]"));

    assert_eq!(
        Err("did not find expected <document start> at line 1 column 7".to_owned()),
        events("[ ? ] ]"),
    );
}

#[test]
fn test_explicit_key_in_flow_sequence() {
    let expected = [
        "+STR",
        "+DOC",
        "+SEQ",
        "+MAP",
        "=VAL :foo",
        "=VAL :",
        "-MAP",
        "-SEQ",
        "-DOC",
        "-STR",
    ];
    assert_eq!(Ok(expected.map(str::to_owned).to_vec()), events("[? foo]"));

    let expected = [
        "+STR", "+DOC", "+SEQ", "+MAP", "=VAL :a", "=VAL :b", "-MAP", "-SEQ", "-DOC", "-STR",
    ];
    assert_eq!(
        Ok(expected.map(str::to_owned).to_vec()),
        events("[? a : b]")
    );
}

/// Emits the scalar `x` with `tag`, and returns the YAML.
fn emit_tagged_scalar(tag: &str) -> String {
    let mut output = Vec::new();
    let mut emitter = Emitter::new(Box::new(&mut output));
    let scalar = emitter::Scalar {
        tag: Some(tag.to_owned()),
        value: "x",
        style: emitter::ScalarStyle::Any,
    };
    for event in [
        emitter::Event::StreamStart,
        emitter::Event::DocumentStart,
        emitter::Event::Scalar(scalar),
        emitter::Event::DocumentEnd,
        emitter::Event::StreamEnd,
    ] {
        emitter.emit(event).unwrap();
    }
    emitter.flush().unwrap();
    drop(emitter);
    String::from_utf8(output).unwrap()
}

#[test]
fn test_tag_with_flow_indicators() {
    // In a shorthand tag, the emitter escapes ',', '[', and ']'.
    assert_eq!("!a%2Cb x\n", emit_tagged_scalar("!a,b"));
    assert_eq!("!a%5Bb%5D x\n", emit_tagged_scalar("!a[b]"));
    assert_eq!(
        "!tag:yaml.org%2C2002:str x\n",
        emit_tagged_scalar("!tag:yaml.org,2002:str"),
    );

    // In a verbatim tag, the scanner accepts these characters.
    assert_eq!(
        "!<tag:example.com,2000:[x]> x\n",
        emit_tagged_scalar("tag:example.com,2000:[x]"),
    );
    assert_eq!("!!str x\n", emit_tagged_scalar("tag:yaml.org,2002:str"));
}

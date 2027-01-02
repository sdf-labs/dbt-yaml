#![no_main]
#![allow(clippy::unsafe_removed_from_name)]

//! Differential test of the libyaml wrapper in dbt-yaml. For each input, the
//! events and the error from the internal parser of dbt-yaml must be equal to
//! the events and the error from the `unsafe-libyaml` crate.
//!
//! dbt-yaml has the fixes of libyaml 0.2.6, and `unsafe-libyaml` is libyaml
//! 0.2.5. Thus the target does not compare all inputs in the same way:
//!
//! - If dbt-yaml stops at the nesting limit, its events must be the first
//!   events from `unsafe-libyaml`. The oracle stops after these events,
//!   because without the limit it can need seconds for a deep input.
//! - The target skips inputs with a `?` directly before a `]`, for example
//!   `[?]`.

use dbt_yaml::__internals::{
    self, CollectionStart, Error, ErrorKind, Event, Events, Mark, Scalar, ScalarStyle,
};
use libfuzzer_sys::fuzz_target;
use std::borrow::Cow;
use std::ffi::CStr;
use std::mem::MaybeUninit;
use std::slice;
use unsafe_libyaml as sys;

fuzz_target!(|data: &[u8]| {
    if data.len() > 10240 {
        return;
    }

    if has_explicit_key_before_flow_sequence_end(without_bom(data)) {
        return;
    }

    let borrowed = __internals::parse(Cow::Borrowed(data));
    let owned = __internals::parse(Cow::Owned(data.to_vec()));

    let max_events = stops_at_nesting_limit(&borrowed).then_some(borrowed.events.len());
    let expected = oracle(data, max_events);
    assert_same(&expected, &borrowed, "borrowed input");
    assert_same(&without_repr(expected), &owned, "owned input");
});

fn stops_at_nesting_limit(events: &Events) -> bool {
    events
        .error
        .as_ref()
        .is_some_and(|error| error.problem == b"exceeded maximum nesting depth")
}

fn assert_same(expected: &Events, actual: &Events, input: &str) {
    if stops_at_nesting_limit(actual) {
        assert!(
            expected.events.starts_with(&actual.events),
            "{input}: the events before the nesting limit are different\n\
             expected: {expected:#?}\nactual: {actual:#?}",
        );
    } else {
        assert_eq!(expected, actual, "{input}");
    }
}

fn without_bom(input: &[u8]) -> &[u8] {
    input.strip_prefix(b"\xEF\xBB\xBF").unwrap_or(input)
}

/// Returns true if the tokens of `input` have a KEY token (`?`) directly
/// before a FLOW-SEQUENCE-END token (`]`). libyaml 0.2.5 skips the `]`, and
/// libyaml 0.2.6 does not.
///
/// The scan stops at a flow depth of more than 1000, because dbt-yaml stops
/// there at the latest.
fn has_explicit_key_before_flow_sequence_end(input: &[u8]) -> bool {
    if !input.contains(&b'?') || !input.contains(&b']') {
        return false;
    }
    unsafe {
        let mut parser = MaybeUninit::<sys::yaml_parser_t>::uninit();
        let parser = parser.as_mut_ptr();
        assert!(sys::yaml_parser_initialize(parser).ok);
        sys::yaml_parser_set_encoding(parser, sys::YAML_UTF8_ENCODING);
        sys::yaml_parser_set_input_string(parser, input.as_ptr(), input.len() as u64);
        let mut previous_is_key = false;
        let mut flow_depth = 0_usize;
        let found = loop {
            let mut token = MaybeUninit::<sys::yaml_token_t>::uninit();
            let token = token.as_mut_ptr();
            if sys::yaml_parser_scan(parser, token).fail {
                break false;
            }
            let token_type = (*token).type_;
            sys::yaml_token_delete(token);
            if previous_is_key && token_type == sys::YAML_FLOW_SEQUENCE_END_TOKEN {
                break true;
            }
            if token_type == sys::YAML_FLOW_SEQUENCE_START_TOKEN
                || token_type == sys::YAML_FLOW_MAPPING_START_TOKEN
            {
                flow_depth += 1;
            } else if token_type == sys::YAML_FLOW_SEQUENCE_END_TOKEN
                || token_type == sys::YAML_FLOW_MAPPING_END_TOKEN
            {
                flow_depth = flow_depth.saturating_sub(1);
            }
            if token_type == sys::YAML_STREAM_END_TOKEN || flow_depth > 1000 {
                break false;
            }
            previous_is_key = token_type == sys::YAML_KEY_TOKEN;
        };
        sys::yaml_parser_delete(parser);
        found
    }
}

/// Returns the events from `unsafe-libyaml`. Like the parser of dbt-yaml, the
/// oracle does not give libyaml a byte order mark at the start of the input.
/// Then it moves the positions after the mark.
///
/// If `max_events` is not `None`, the oracle stops after this number of
/// events.
fn oracle(input: &[u8], max_events: Option<usize>) -> Events {
    let rest = without_bom(input);
    let bom_len = input.len() - rest.len();
    let mut events = libyaml_events(rest, max_events);
    for (_event, mark) in &mut events.events {
        mark.index += bom_len as u64;
    }
    if let Some(error) = &mut events.error {
        if error.kind == ErrorKind::Reader {
            error.problem_offset += bom_len as u64;
        } else {
            error.problem_mark.index += bom_len as u64;
            error.context_mark.index += bom_len as u64;
        }
    }
    events
}

fn libyaml_events(input: &[u8], max_events: Option<usize>) -> Events {
    unsafe {
        let mut parser = MaybeUninit::<sys::yaml_parser_t>::uninit();
        let parser = parser.as_mut_ptr();
        assert!(sys::yaml_parser_initialize(parser).ok);
        sys::yaml_parser_set_encoding(parser, sys::YAML_UTF8_ENCODING);
        sys::yaml_parser_set_input_string(parser, input.as_ptr(), input.len() as u64);
        let events = drain(parser, input, max_events);
        sys::yaml_parser_delete(parser);
        events
    }
}

unsafe fn drain(
    parser: *mut sys::yaml_parser_t,
    input: &[u8],
    max_events: Option<usize>,
) -> Events {
    let mut events = Vec::new();
    loop {
        if max_events == Some(events.len()) {
            return Events {
                events,
                error: None,
            };
        }
        let mut event = MaybeUninit::<sys::yaml_event_t>::uninit();
        let event = event.as_mut_ptr();
        if unsafe { sys::yaml_parser_parse(parser, event) }.fail {
            return Events {
                events,
                error: Some(unsafe { convert_error(&*parser) }),
            };
        }
        let (converted, mark) = unsafe {
            let converted = convert_event(&*event, input);
            let mark = convert_mark((*event).start_mark);
            sys::yaml_event_delete(event);
            (converted, mark)
        };
        let end = converted == Event::StreamEnd;
        events.push((converted, mark));
        if end {
            return Events {
                events,
                error: None,
            };
        }
    }
}

unsafe fn convert_event(event: &sys::yaml_event_t, input: &[u8]) -> Event {
    unsafe {
        match event.type_ {
            sys::YAML_STREAM_START_EVENT => Event::StreamStart,
            sys::YAML_STREAM_END_EVENT => Event::StreamEnd,
            sys::YAML_DOCUMENT_START_EVENT => Event::DocumentStart,
            sys::YAML_DOCUMENT_END_EVENT => Event::DocumentEnd,
            sys::YAML_ALIAS_EVENT => Event::Alias(cstr(event.data.alias.anchor).unwrap()),
            sys::YAML_SCALAR_EVENT => {
                let scalar = event.data.scalar;
                Event::Scalar(Scalar {
                    anchor: cstr(scalar.anchor),
                    tag: cstr(scalar.tag),
                    value: slice::from_raw_parts(scalar.value, scalar.length as usize).to_vec(),
                    style: match scalar.style {
                        sys::YAML_PLAIN_SCALAR_STYLE => ScalarStyle::Plain,
                        sys::YAML_SINGLE_QUOTED_SCALAR_STYLE => ScalarStyle::SingleQuoted,
                        sys::YAML_DOUBLE_QUOTED_SCALAR_STYLE => ScalarStyle::DoubleQuoted,
                        sys::YAML_LITERAL_SCALAR_STYLE => ScalarStyle::Literal,
                        sys::YAML_FOLDED_SCALAR_STYLE => ScalarStyle::Folded,
                        style => panic!("unexpected scalar style {style:?}"),
                    },
                    repr: Some(
                        input[event.start_mark.index as usize..event.end_mark.index as usize]
                            .to_vec(),
                    ),
                })
            }
            sys::YAML_SEQUENCE_START_EVENT => Event::SequenceStart(CollectionStart {
                anchor: cstr(event.data.sequence_start.anchor),
                tag: cstr(event.data.sequence_start.tag),
            }),
            sys::YAML_SEQUENCE_END_EVENT => Event::SequenceEnd,
            sys::YAML_MAPPING_START_EVENT => Event::MappingStart(CollectionStart {
                anchor: cstr(event.data.mapping_start.anchor),
                tag: cstr(event.data.mapping_start.tag),
            }),
            sys::YAML_MAPPING_END_EVENT => Event::MappingEnd,
            other => panic!("unexpected event type {other:?}"),
        }
    }
}

unsafe fn convert_error(parser: &sys::yaml_parser_t) -> Error {
    Error {
        kind: match parser.error {
            sys::YAML_NO_ERROR => ErrorKind::None,
            sys::YAML_MEMORY_ERROR => ErrorKind::Memory,
            sys::YAML_READER_ERROR => ErrorKind::Reader,
            sys::YAML_SCANNER_ERROR => ErrorKind::Scanner,
            sys::YAML_PARSER_ERROR => ErrorKind::Parser,
            sys::YAML_WRITER_ERROR => ErrorKind::Writer,
            sys::YAML_EMITTER_ERROR => ErrorKind::Emitter,
            other => panic!("unexpected error type {other:?}"),
        },
        problem: unsafe { cstr(parser.problem.cast()) }
            .unwrap_or_else(|| b"libyaml parser failed but there is no error".to_vec()),
        problem_offset: parser.problem_offset,
        problem_mark: convert_mark(parser.problem_mark),
        context: unsafe { cstr(parser.context.cast()) },
        context_mark: convert_mark(parser.context_mark),
    }
}

fn convert_mark(mark: sys::yaml_mark_t) -> Mark {
    Mark {
        index: mark.index,
        line: mark.line,
        column: mark.column,
    }
}

unsafe fn cstr(ptr: *const u8) -> Option<Vec<u8>> {
    if ptr.is_null() {
        None
    } else {
        Some(unsafe { CStr::from_ptr(ptr.cast()) }.to_bytes().to_vec())
    }
}

fn without_repr(mut events: Events) -> Events {
    for (event, _mark) in &mut events.events {
        if let Event::Scalar(scalar) = event {
            scalar.repr = None;
        }
    }
    events
}

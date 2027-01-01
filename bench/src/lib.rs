//! Parser drivers for the benchmark.
//!
//! L1 drivers consume the event stream only (no tree building). L2 drivers
//! load the document into each library's native DOM type.

use std::borrow::Cow;
use std::mem::MaybeUninit;
#[allow(clippy::unsafe_removed_from_name)]
use unsafe_libyaml as sys;

pub mod corpus;

/// L1: `unsafe-libyaml` event stream.
///
/// Uses the same raw entry points as dbt-yaml's parser wrapper, but does not
/// copy scalar payloads out of events. Returns the number of events.
pub fn events_libyaml(input: &[u8]) -> Result<usize, String> {
    unsafe {
        let mut uninit = MaybeUninit::<sys::yaml_parser_t>::uninit();
        if sys::yaml_parser_initialize(uninit.as_mut_ptr()).fail {
            return Err("yaml_parser_initialize failed".into());
        }
        let parser = uninit.as_mut_ptr();
        sys::yaml_parser_set_encoding(parser, sys::YAML_UTF8_ENCODING);
        sys::yaml_parser_set_input_string(parser, input.as_ptr(), input.len() as u64);
        let result = drain_events(parser);
        sys::yaml_parser_delete(parser);
        result
    }
}

unsafe fn drain_events(parser: *mut sys::yaml_parser_t) -> Result<usize, String> {
    let mut n = 0usize;
    loop {
        let mut event = MaybeUninit::<sys::yaml_event_t>::uninit();
        unsafe {
            if sys::yaml_parser_parse(parser, event.as_mut_ptr()).fail {
                let error = (&*parser).error;
                return Err(format!("libyaml error {error:?}"));
            }
            let event = event.as_mut_ptr();
            let ty = (*event).type_;
            std::hint::black_box(&(*event).start_mark);
            sys::yaml_event_delete(event);
            n += 1;
            if ty == sys::YAML_STREAM_END_EVENT {
                return Ok(n);
            }
        }
    }
}

/// L1: dbt-yaml's own wrapper around libyaml (`dbt_yaml::__internals`).
///
/// Unlike `events_libyaml`, this includes the work the wrapper does per
/// event, such as copying scalar payloads into a `Box`. Returns the number
/// of events.
pub fn events_dbt_yaml(input: &[u8]) -> Result<usize, String> {
    dbt_yaml::__internals::count_events(Cow::Borrowed(input))
        .map_err(|error| format!("dbt-yaml error {error:?}"))
}

/// L1: `saphyr-parser` event stream over the same input. Borrowing API:
/// scalar payloads are slices of the input, no copies. Returns event count.
pub fn events_saphyr(input: &str) -> Result<usize, String> {
    let mut n = 0usize;
    for event in saphyr_parser::Parser::new_from_str(input) {
        let (event, span) = event.map_err(|e| e.to_string())?;
        std::hint::black_box(&event);
        std::hint::black_box(&span);
        n += 1;
    }
    Ok(n)
}

/// L2: dbt-yaml `Value` (libyaml backend + serde-style loader + IndexMap tree).
///
/// Uses the multi-document `Deserializer` so single- and multi-doc inputs go
/// through the same code path (saphyr's `load_from_str` is also multi-doc).
pub fn dom_dbt_yaml(input: &str) -> Result<usize, String> {
    use dbt_yaml::Deserializer;
    use serde::Deserialize;
    let mut n = 0usize;
    for doc in Deserializer::from_str(input) {
        let value = dbt_yaml::Value::deserialize(doc).map_err(|e| e.to_string())?;
        std::hint::black_box(&value);
        n += 1;
    }
    Ok(n)
}

/// L2: saphyr `Yaml` DOM (saphyr-parser backend + hashlink tree).
pub fn dom_saphyr(input: &str) -> Result<(), String> {
    use saphyr::LoadableYamlNode;
    let docs = saphyr::Yaml::load_from_str(input).map_err(|e| e.to_string())?;
    std::hint::black_box(&docs);
    Ok(())
}

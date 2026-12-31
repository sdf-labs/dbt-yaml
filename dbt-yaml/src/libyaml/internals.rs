//! Not public API. This module gives the fuzz targets in `fuzz/` and the
//! benchmarks in `bench/` access to the events of the libyaml parser.

#![allow(missing_docs)]

use crate::libyaml::{error, parser};
use std::borrow::Cow;
use unsafe_libyaml as sys;

#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub struct Mark {
    pub index: u64,
    pub line: u64,
    pub column: u64,
}

#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum ScalarStyle {
    Plain,
    SingleQuoted,
    DoubleQuoted,
    Literal,
    Folded,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Scalar {
    pub anchor: Option<Vec<u8>>,
    pub tag: Option<Vec<u8>>,
    pub value: Vec<u8>,
    pub style: ScalarStyle,
    pub repr: Option<Vec<u8>>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CollectionStart {
    pub anchor: Option<Vec<u8>>,
    pub tag: Option<Vec<u8>>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Event {
    StreamStart,
    StreamEnd,
    DocumentStart,
    DocumentEnd,
    Alias(Vec<u8>),
    Scalar(Scalar),
    SequenceStart(CollectionStart),
    SequenceEnd,
    MappingStart(CollectionStart),
    MappingEnd,
}

#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum ErrorKind {
    None,
    Memory,
    Reader,
    Scanner,
    Parser,
    Composer,
    Writer,
    Emitter,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Error {
    pub kind: ErrorKind,
    pub problem: Vec<u8>,
    pub problem_offset: u64,
    pub problem_mark: Mark,
    pub context: Option<Vec<u8>>,
    pub context_mark: Mark,
}

/// The events of one parse, in order, each with its start mark. The parse
/// stops at `StreamEnd` or at the first error.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Events {
    pub events: Vec<(Event, Mark)>,
    pub error: Option<Error>,
}

pub fn parse(input: Cow<[u8]>) -> Events {
    let mut parser = parser::Parser::new(input);
    let mut events = Vec::new();
    loop {
        match parser.next() {
            Ok((event, mark)) => {
                let event = convert_event(event);
                let end = event == Event::StreamEnd;
                events.push((event, convert_mark(mark)));
                if end {
                    return Events {
                        events,
                        error: None,
                    };
                }
            }
            Err(err) => {
                return Events {
                    events,
                    error: Some(convert_error(&err)),
                }
            }
        }
    }
}

/// Parses `input` to the end of the stream and returns the number of events.
/// Unlike `parse`, this function does not copy the events into the types of
/// this module. Thus a benchmark measures only the parser.
pub fn count_events(input: Cow<[u8]>) -> Result<usize, Error> {
    let mut parser = parser::Parser::new(input);
    let mut count = 0;
    loop {
        let (event, _mark) = parser.next().map_err(|err| convert_error(&err))?;
        count += 1;
        if let parser::Event::StreamEnd = std::hint::black_box(event) {
            return Ok(count);
        }
    }
}

fn convert_event(event: parser::Event) -> Event {
    match event {
        parser::Event::StreamStart => Event::StreamStart,
        parser::Event::StreamEnd => Event::StreamEnd,
        parser::Event::DocumentStart => Event::DocumentStart,
        parser::Event::DocumentEnd => Event::DocumentEnd,
        parser::Event::Alias(anchor) => Event::Alias(anchor.0.into_vec()),
        parser::Event::Scalar(scalar) => Event::Scalar(Scalar {
            anchor: scalar.anchor.map(|anchor| anchor.0.into_vec()),
            tag: scalar.tag.map(|tag| tag.0.into_vec()),
            value: Vec::from(scalar.value),
            style: match scalar.style {
                parser::ScalarStyle::Plain => ScalarStyle::Plain,
                parser::ScalarStyle::SingleQuoted => ScalarStyle::SingleQuoted,
                parser::ScalarStyle::DoubleQuoted => ScalarStyle::DoubleQuoted,
                parser::ScalarStyle::Literal => ScalarStyle::Literal,
                parser::ScalarStyle::Folded => ScalarStyle::Folded,
            },
            repr: scalar.repr.map(<[u8]>::to_vec),
        }),
        parser::Event::SequenceStart(start) => Event::SequenceStart(CollectionStart {
            anchor: start.anchor.map(|anchor| anchor.0.into_vec()),
            tag: start.tag.map(|tag| tag.0.into_vec()),
        }),
        parser::Event::SequenceEnd => Event::SequenceEnd,
        parser::Event::MappingStart(start) => Event::MappingStart(CollectionStart {
            anchor: start.anchor.map(|anchor| anchor.0.into_vec()),
            tag: start.tag.map(|tag| tag.0.into_vec()),
        }),
        parser::Event::MappingEnd => Event::MappingEnd,
    }
}

fn convert_mark(mark: error::Mark) -> Mark {
    Mark {
        index: mark.index(),
        line: mark.line(),
        column: mark.column(),
    }
}

fn convert_error(err: &error::Error) -> Error {
    Error {
        kind: match err.kind {
            sys::YAML_NO_ERROR => ErrorKind::None,
            sys::YAML_MEMORY_ERROR => ErrorKind::Memory,
            sys::YAML_READER_ERROR => ErrorKind::Reader,
            sys::YAML_SCANNER_ERROR => ErrorKind::Scanner,
            sys::YAML_PARSER_ERROR => ErrorKind::Parser,
            sys::YAML_COMPOSER_ERROR => ErrorKind::Composer,
            sys::YAML_WRITER_ERROR => ErrorKind::Writer,
            sys::YAML_EMITTER_ERROR => ErrorKind::Emitter,
            _ => unreachable!(),
        },
        problem: err.problem.to_bytes().to_vec(),
        problem_offset: err.problem_offset,
        problem_mark: convert_mark(err.problem_mark),
        context: err.context.map(|context| context.to_bytes().to_vec()),
        context_mark: convert_mark(err.context_mark),
    }
}

#![allow(clippy::zero_sized_map_values)]

use dbt_yaml::mapping::DuplicateKey;
use dbt_yaml::value::{Tag, TaggedValue};
use dbt_yaml::{Deserializer, Marker, Span, Value};
use indoc::indoc;
use serde::de::Deserialize;
#[cfg(not(miri))]
use serde::de::{SeqAccess, Visitor};
use serde_derive::{Deserialize, Serialize};
#[cfg(not(miri))]
use std::collections::BTreeMap;
#[cfg(not(miri))]
use std::fmt;
use std::fmt::Debug;

fn test_error<'de, T>(yaml: &'de str, expected: &str)
where
    T: Deserialize<'de> + Debug,
{
    let result = dbt_yaml::from_str::<T>(yaml);
    let error = result.unwrap_err();
    assert_eq!(expected, error.to_string());
    assert!(expected.contains(error.display_no_mark().to_string().as_str()));

    let mut deserializer = Deserializer::from_str(yaml);
    if let Some(first_document) = deserializer.next() {
        if deserializer.next().is_none() {
            let result = T::deserialize(first_document);
            assert_eq!(expected, result.unwrap_err().to_string());
        }
    }
}

#[test]
fn test_scan_error() {
    let yaml = ">\n@";
    let expected = "found character that cannot start any token at line 2 column 1, while scanning for the next token";
    test_error::<Value>(yaml, expected);
}

#[test]
fn test_incorrect_type() {
    let yaml = indoc! {"
        ---
        str
    "};
    let expected = "invalid type: string \"str\", expected i16 at line 2 column 1";
    test_error::<i16>(yaml, expected);
}

#[test]
fn test_incorrect_nested_type() {
    #[derive(Deserialize, Debug)]
    pub struct A {
        #[allow(dead_code)]
        pub b: Vec<B>,
    }
    #[derive(Deserialize, Debug)]
    pub enum B {
        C(#[allow(dead_code)] C),
    }
    #[derive(Deserialize, Debug)]
    pub struct C {
        #[allow(dead_code)]
        pub d: bool,
    }
    let yaml = indoc! {"
        b:
          - !C
            d: fase
    "};
    let expected = "b[0].d: invalid type: string \"fase\", expected a boolean at line 3 column 8";
    test_error::<A>(yaml, expected);
}

#[test]
fn test_empty() {
    let expected = "EOF while parsing a value";
    test_error::<String>("", expected);
}

#[test]
fn test_missing_field() {
    #[derive(Deserialize, Debug)]
    pub struct Basic {
        #[allow(dead_code)]
        pub v: bool,
        #[allow(dead_code)]
        pub w: bool,
    }
    let yaml = indoc! {"
        ---
        v: true
    "};
    let expected = "missing field `w` at line 2 column 1";
    test_error::<Basic>(yaml, expected);
}

#[test]
fn test_unknown_anchor() {
    let yaml = indoc! {"
        ---
        *some
    "};
    let expected = "unknown anchor at line 2 column 1";
    test_error::<String>(yaml, expected);
}

#[test]
fn test_duplicate_scalar_anchor() {
    // Two scalar anchors with the same name: the second should be rejected.
    let yaml = indoc! {"
        first: &dup scalar_a
        second: &dup scalar_b
        result: *dup
    "};
    let expected =
        "found duplicate anchor (first occurrence at line 1 column 8) at line 2 column 9";
    test_error::<Value>(yaml, expected);
}

#[test]
fn test_duplicate_scalar_anchor_is_flagged() {
    let yaml = indoc! {"
        first: &dup scalar_a
        second: &dup scalar_b
        result: *dup
    "};
    let err = dbt_yaml::from_str::<Value>(yaml).unwrap_err();
    assert!(
        err.is_duplicate_anchor(),
        "expected is_duplicate_anchor() == true, got error: {err}"
    );
    // Second occurrence location is the error site.
    let loc = err.location().expect("error should carry a location");
    assert_eq!(loc.line(), 2, "second occurrence should be on line 2");
}

#[test]
fn test_duplicate_sequence_anchor() {
    // Two sequence anchors with the same name.
    let yaml = indoc! {"
        first: &dup
          - a
          - b
        second: &dup
          - c
          - d
    "};
    let result = dbt_yaml::from_str::<Value>(yaml);
    let err = result.unwrap_err();
    assert!(err.is_duplicate_anchor());
    let msg = err.to_string();
    assert!(
        msg.contains("found duplicate anchor"),
        "unexpected message: {msg}"
    );
    assert!(
        msg.contains("first occurrence at line 1"),
        "should mention first occurrence line, got: {msg}"
    );
}

#[test]
fn test_duplicate_mapping_anchor() {
    // Two mapping anchors with the same name.
    let yaml = indoc! {"
        first: &dup
          name: id
        second: &dup
          name: other_id
    "};
    let result = dbt_yaml::from_str::<Value>(yaml);
    let err = result.unwrap_err();
    assert!(err.is_duplicate_anchor());
}

#[test]
fn test_non_duplicate_anchor_is_not_flagged() {
    // Sanity check: distinct anchor names must not trigger the error.
    let yaml = indoc! {"
        first: &anchor_a
          - x
        second: &anchor_b
          - y
        use_a: *anchor_a
        use_b: *anchor_b
    "};
    assert!(
        dbt_yaml::from_str::<Value>(yaml).is_ok(),
        "distinct anchors should parse without error"
    );
}

#[test]
fn test_ignored_unknown_anchor() {
    #[derive(Deserialize, Debug)]
    pub struct Wrapper {
        #[allow(dead_code)]
        pub c: (),
    }
    let yaml = indoc! {"
        b: [*a]
        c: ~
    "};
    let expected = "unknown anchor at line 1 column 5";
    test_error::<Wrapper>(yaml, expected);
}

#[test]
fn test_bytes() {
    let expected = "serialization and deserialization of bytes in YAML is not implemented";
    test_error::<&[u8]>("...", expected);
}

#[test]
fn test_two_documents() {
    let yaml = indoc! {"
        ---
        0
        ---
        1
    "};
    let expected = "deserializing from YAML containing more than one document is not supported";
    test_error::<usize>(yaml, expected);
}

#[test]
fn test_second_document_syntax_error() {
    let yaml = indoc! {"
        ---
        0
        ---
        ]
    "};

    let mut de = Deserializer::from_str(yaml);
    let first_doc = de.next().unwrap();
    let result = <usize as serde::Deserialize>::deserialize(first_doc);
    assert_eq!(0, result.unwrap());

    let second_doc = de.next().unwrap();
    let result = <usize as serde::Deserialize>::deserialize(second_doc);
    let expected =
        "did not find expected node content at line 4 column 1, while parsing a block node";
    assert_eq!(expected, result.unwrap_err().to_string());

    assert!(de.next().is_none());
}

#[test]
fn test_no_documents_after_syntax_error() {
    let yaml = indoc! {"
        ---
        0
        ---
        ]
        ---
        1
    "};

    // The limit stops the test if the iterator does not end.
    let results: Vec<_> = Deserializer::from_str(yaml)
        .take(3)
        .map(|document| {
            <usize as serde::Deserialize>::deserialize(document).map_err(|e| e.to_string())
        })
        .collect();
    let expected =
        "did not find expected node content at line 4 column 1, while parsing a block node";
    assert_eq!(vec![Ok(0), Err(expected.to_owned())], results);
}

#[test]
fn test_no_documents_after_io_error() {
    struct FailingReader;

    impl std::io::Read for FailingReader {
        fn read(&mut self, _buf: &mut [u8]) -> std::io::Result<usize> {
            Err(std::io::Error::other("cannot read"))
        }
    }

    let mut de = Deserializer::from_reader(FailingReader);
    let document = de.next().unwrap();
    let result = <usize as serde::Deserialize>::deserialize(document);
    assert_eq!("cannot read", result.unwrap_err().to_string());

    assert!(de.next().is_none());
}

#[test]
fn test_next_document_after_anchor_error() {
    let unknown_anchor = indoc! {"
        a: *x
        b: 1
        ---
        c: 2
    "};
    let duplicate_anchor = indoc! {"
        - &a 1
        - &a 2
        - 3
        ---
        c: 2
    "};

    for (yaml, expected) in [
        (unknown_anchor, "unknown anchor at line 1 column 4"),
        (
            duplicate_anchor,
            "found duplicate anchor (first occurrence at line 1 column 3) at line 2 column 3",
        ),
    ] {
        // The limit stops the test if the iterator does not end.
        let results: Vec<_> = Deserializer::from_str(yaml)
            .take(3)
            .map(|document| Value::deserialize(document).map_err(|e| e.to_string()))
            .collect();
        let next_document = dbt_yaml::from_str::<Value>("c: 2").unwrap();
        assert_eq!(vec![Err(expected.to_owned()), Ok(next_document)], results);
    }
}

#[test]
fn test_missing_enum_tag() {
    #[derive(Deserialize, Debug)]
    pub enum E {
        V(#[allow(dead_code)] usize),
    }
    let yaml = indoc! {r#"
        "V": 16
        "other": 32
    "#};
    let expected = "invalid type: map, expected a YAML tag starting with '!' at line 1 column 1";
    test_error::<E>(yaml, expected);
}

#[test]
fn test_serialize_nested_enum() {
    #[derive(Serialize, Debug)]
    pub enum Outer {
        Inner(Inner),
    }
    #[derive(Serialize, Debug)]
    pub enum Inner {
        Newtype(usize),
        Tuple(usize, usize),
        Struct { x: usize },
    }

    let expected = "serializing nested enums in YAML is not supported yet";

    let e = Outer::Inner(Inner::Newtype(0));
    let error = dbt_yaml::to_string(&e).unwrap_err();
    assert_eq!(error.to_string(), expected);

    let e = Outer::Inner(Inner::Tuple(0, 0));
    let error = dbt_yaml::to_string(&e).unwrap_err();
    assert_eq!(error.to_string(), expected);

    let e = Outer::Inner(Inner::Struct { x: 0 });
    let error = dbt_yaml::to_string(&e).unwrap_err();
    assert_eq!(error.to_string(), expected);

    let e = Value::tagged(TaggedValue {
        tag: Tag::new("Outer"),
        value: Value::tagged(TaggedValue {
            tag: Tag::new("Inner"),
            value: Value::null(),
        }),
    });
    let error = dbt_yaml::to_string(&e).unwrap_err();
    assert_eq!(error.to_string(), expected);
}

#[test]
fn test_deserialize_nested_enum() {
    #[derive(Deserialize, Debug)]
    pub enum Outer {
        Inner(#[allow(dead_code)] Inner),
    }
    #[derive(Deserialize, Debug)]
    pub enum Inner {
        Variant(#[allow(dead_code)] Vec<usize>),
    }

    let yaml = indoc! {"
        ---
        !Inner []
    "};
    let expected = "deserializing nested enum in Outer::Inner from YAML is not supported yet at line 2 column 1";
    test_error::<Outer>(yaml, expected);

    let yaml = indoc! {"
        ---
        !Variant []
    "};
    let expected = "unknown variant `Variant`, expected `Inner`";
    test_error::<Outer>(yaml, expected);

    let yaml = indoc! {"
        ---
        !Inner !Variant []
    "};
    let expected = "deserializing nested enum in Outer::Inner from YAML is not supported yet at line 2 column 1";
    test_error::<Outer>(yaml, expected);
}

#[test]
fn test_variant_not_a_seq() {
    #[derive(Deserialize, Debug)]
    pub enum E {
        V(#[allow(dead_code)] usize),
    }
    let yaml = indoc! {"
        ---
        !V
        value: 0
    "};
    let expected = "invalid type: map, expected usize at line 2 column 1";
    test_error::<E>(yaml, expected);
}

#[test]
fn test_struct_from_sequence() {
    #[derive(Deserialize, Debug)]
    pub struct Struct {
        #[allow(dead_code)]
        pub x: usize,
        #[allow(dead_code)]
        pub y: usize,
    }
    let yaml = indoc! {"
        [0, 0]
    "};
    let expected = "invalid type: sequence, expected struct Struct at line 1 column 1";
    test_error::<Struct>(yaml, expected);
}

#[test]
fn test_bad_bool() {
    let yaml = indoc! {"
        ---
        !!bool str
    "};
    let expected = "invalid value: string \"str\", expected a boolean at line 2 column 1";
    test_error::<bool>(yaml, expected);
}

#[test]
fn test_bad_int() {
    let yaml = indoc! {"
        ---
        !!int str
    "};
    let expected = "invalid value: string \"str\", expected an integer at line 2 column 1";
    test_error::<i64>(yaml, expected);
}

#[test]
fn test_bad_float() {
    let yaml = indoc! {"
        ---
        !!float str
    "};
    let expected = "invalid value: string \"str\", expected a float at line 2 column 1";
    test_error::<f64>(yaml, expected);
}

#[test]
fn test_bad_null() {
    let yaml = indoc! {"
        ---
        !!null str
    "};
    let expected = "invalid value: string \"str\", expected null at line 2 column 1";
    test_error::<()>(yaml, expected);
}

#[test]
fn test_short_tuple() {
    let yaml = indoc! {"
        ---
        [0, 0]
    "};
    let expected = "invalid length 2, expected a tuple of size 3 at line 2 column 1";
    test_error::<(u8, u8, u8)>(yaml, expected);
}

#[test]
fn test_long_tuple() {
    let yaml = indoc! {"
        ---
        [0, 0, 0]
    "};
    let expected = "invalid length 3, expected sequence of 2 elements at line 2 column 1";
    test_error::<(u8, u8)>(yaml, expected);
}

#[test]
fn test_invalid_scalar_type() {
    #[derive(Deserialize, Debug)]
    pub struct S {
        #[allow(dead_code)]
        pub x: [i32; 1],
    }

    let yaml = "x: ''\n";
    let expected = "x: invalid type: string \"\", expected an array of length 1 at line 1 column 4";
    test_error::<S>(yaml, expected);
}

#[cfg(not(miri))]
#[test]
fn test_infinite_recursion_objects() {
    #[derive(Deserialize, Debug)]
    pub struct S {
        #[allow(dead_code)]
        pub x: Option<Box<S>>,
    }

    let yaml = "&a {'x': *a}";
    let expected = "recursion limit exceeded at line 1 column 1";
    test_error::<S>(yaml, expected);
}

#[cfg(not(miri))]
#[test]
fn test_infinite_recursion_arrays() {
    #[derive(Deserialize, Debug)]
    pub struct S(
        #[allow(dead_code)] pub usize,
        #[allow(dead_code)] pub Option<Box<S>>,
    );

    let yaml = "&a [0, *a]";
    let expected = "recursion limit exceeded at line 1 column 1";
    test_error::<S>(yaml, expected);
}

#[cfg(not(miri))]
#[test]
fn test_infinite_recursion_newtype() {
    #[derive(Deserialize, Debug)]
    pub struct S(#[allow(dead_code)] pub Option<Box<S>>);

    let yaml = "&a [*a]";
    let expected = "recursion limit exceeded at line 1 column 1";
    test_error::<S>(yaml, expected);
}

#[cfg(not(miri))]
#[test]
fn test_finite_recursion_objects() {
    #[derive(Deserialize, Debug)]
    pub struct S {
        #[allow(dead_code)]
        pub x: Option<Box<S>>,
    }

    let yaml = "{'x':".repeat(1_000) + &"}".repeat(1_000);
    let expected = "recursion limit exceeded at line 1 column 641";
    test_error::<S>(&yaml, expected);
}

#[cfg(not(miri))]
#[test]
fn test_finite_recursion_arrays() {
    #[derive(Deserialize, Debug)]
    pub struct S(
        #[allow(dead_code)] pub usize,
        #[allow(dead_code)] pub Option<Box<S>>,
    );

    let yaml = "[0, ".repeat(1_000) + &"]".repeat(1_000);
    let expected = "recursion limit exceeded at line 1 column 513";
    test_error::<S>(&yaml, expected);
}

#[test]
fn test_nesting_limit() {
    let yaml = "[".repeat(1_001) + &"]".repeat(1_001);
    let expected =
        "exceeded maximum nesting depth at line 1 column 1001, while increasing flow level";
    test_error::<Value>(&yaml, expected);
}

#[cfg(not(miri))]
#[test]
fn test_billion_laughs() {
    #[derive(Debug)]
    struct X;

    impl<'de> Visitor<'de> for X {
        type Value = X;

        fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
            formatter.write_str("exponential blowup")
        }

        fn visit_unit<E>(self) -> Result<X, E> {
            Ok(X)
        }

        fn visit_seq<S>(self, mut seq: S) -> Result<X, S::Error>
        where
            S: SeqAccess<'de>,
        {
            while let Some(X) = seq.next_element()? {}
            Ok(X)
        }
    }

    impl<'de> Deserialize<'de> for X {
        fn deserialize<D>(deserializer: D) -> Result<X, D::Error>
        where
            D: serde::Deserializer<'de>,
        {
            deserializer.deserialize_any(X)
        }
    }

    let yaml = indoc! {"
        a: &a ~
        b: &b [*a,*a,*a,*a,*a,*a,*a,*a,*a]
        c: &c [*b,*b,*b,*b,*b,*b,*b,*b,*b]
        d: &d [*c,*c,*c,*c,*c,*c,*c,*c,*c]
        e: &e [*d,*d,*d,*d,*d,*d,*d,*d,*d]
        f: &f [*e,*e,*e,*e,*e,*e,*e,*e,*e]
        g: &g [*f,*f,*f,*f,*f,*f,*f,*f,*f]
        h: &h [*g,*g,*g,*g,*g,*g,*g,*g,*g]
        i: &i [*h,*h,*h,*h,*h,*h,*h,*h,*h]
    "};
    let expected = "repetition limit exceeded";
    test_error::<BTreeMap<String, X>>(yaml, expected);
}

macro_rules! assert_values_exact {
    ($actual:expr, $expected:expr) => {
        assert_eq!($actual.len(), $expected.len());
        for (actual, expected) in $actual.iter().zip($expected.iter()) {
            assert_eq!(actual, expected);
            assert_eq!(actual.1.span(), expected.1.span());
        }
    };
}

#[test]
fn test_duplicate_keys() {
    fn test_ignore_duplicate_keys(
        yaml: &str,
        expected_duplicate_keys: &[(String, Value)],
        ignore: &str,
        overwrite: &str,
    ) {
        let mut duplicate_keys = Vec::new();
        let actual = Value::from_str(yaml, |path, key, _| {
            duplicate_keys.push((path.to_string(), key.clone()));
            DuplicateKey::Ignore
        })
        .unwrap();
        assert_eq!(dbt_yaml::to_string(&actual).unwrap(), ignore);
        assert_values_exact!(duplicate_keys, expected_duplicate_keys);
        let mut duplicate_keys = Vec::new();
        let actual = Value::from_str(yaml, |path, key, _| {
            duplicate_keys.push((path.to_string(), key.clone()));
            DuplicateKey::Overwrite
        })
        .unwrap();
        assert_eq!(dbt_yaml::to_string(&actual).unwrap(), overwrite);
        assert_values_exact!(duplicate_keys, expected_duplicate_keys);
    }

    let yaml = indoc! {"
        ---
        thing: true
        thing: false
    "};
    let expected = "duplicate entry with key \"thing\" at line 2 column 1";
    test_error::<Value>(yaml, expected);
    test_ignore_duplicate_keys(
        yaml,
        &[(
            "thing".to_string(),
            Value::String(
                "thing".to_string(),
                Span::new(Marker::new(16, 3, 1), Marker::new(23, 3, 8)),
            ),
        )],
        "thing: true\n",
        "thing: false\n",
    );

    let yaml = indoc! {"
        ---
        null: true
        ~: false
    "};
    let expected = "duplicate entry with null key at line 2 column 1";
    test_error::<Value>(yaml, expected);
    test_ignore_duplicate_keys(
        yaml,
        &[(
            "?".to_string(),
            Value::Null(Span::new(Marker::new(15, 3, 1), Marker::new(18, 3, 4))),
        )],
        "null: true\n",
        "null: false\n",
    );

    let yaml = indoc! {"
        ---
        99: true
        99: false
    "};
    let expected = "duplicate entry with key 99 at line 2 column 1";
    test_error::<Value>(yaml, expected);
    test_ignore_duplicate_keys(
        yaml,
        &[(
            "?".to_string(),
            Value::Number(
                99.into(),
                Span::new(Marker::new(13, 3, 1), Marker::new(17, 3, 5)),
            ),
        )],
        "99: true\n",
        "99: false\n",
    );

    let yaml = indoc! {"
        ---
        {}: true
        {}: false
    "};
    let expected = "duplicate entry in YAML map at line 2 column 1";
    test_error::<Value>(yaml, expected);
    test_ignore_duplicate_keys(
        yaml,
        &[(
            "?".to_string(),
            Value::Mapping(
                dbt_yaml::Mapping::new(),
                Span::new(Marker::new(13, 3, 1), Marker::new(17, 3, 5)),
            ),
        )],
        "{}: true\n",
        "{}: false\n",
    );

    let yaml = indoc! {"
        ---
        - x: true
        - map: 
            key: true
            key: false
    "};
    let expected = ".[1].map: duplicate entry with key \"key\" at line 4 column 5";
    test_error::<Value>(yaml, expected);
    test_ignore_duplicate_keys(
        yaml,
        &[(
            ".[1].map.key".to_string(),
            Value::String(
                "key".to_string(),
                Span::new(Marker::new(40, 5, 5), Marker::new(45, 5, 10)),
            ),
        )],
        "- x: true\n- map:\n    key: true\n",
        "- x: true\n- map:\n    key: false\n",
    );
}

#[test]
fn test_node_path_string_field() {
    #[derive(Debug, Deserialize)]
    #[allow(dead_code)]
    struct MyStruct {
        field_name: String,
    }
    let expected = "field_name: invalid type: map, expected a string at line 2 column 3";
    test_error::<MyStruct>("field_name:\n  nested: value", expected);
}

#[test]
fn test_node_path_u64_field() {
    #[derive(Debug, Deserialize)]
    #[allow(dead_code)]
    struct MyStruct {
        count: u64,
    }
    let expected = "count: invalid type: unit value, expected u64 at line 1 column 8";
    test_error::<MyStruct>("count: ~", expected);
}

#[test]
fn test_node_path_bool_field() {
    #[derive(Debug, Deserialize)]
    #[allow(dead_code)]
    struct MyStruct {
        enabled: bool,
    }
    let expected = "enabled: invalid type: unit value, expected a boolean at line 1 column 10";
    test_error::<MyStruct>("enabled: ~", expected);
}

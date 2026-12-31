#![no_main]

//! Round-trip test of the serializer. If an input parses into a `Value`,
//! `to_string` must give YAML that parses back into an equal `Value`.

use dbt_yaml::Value;
use libfuzzer_sys::fuzz_target;

fuzz_target!(|data: &[u8]| {
    if data.len() > 10240 {
        return;
    }
    let Ok(value) = dbt_yaml::from_slice::<Value>(data) else {
        return;
    };
    if has_tag_with_flow_indicator(&value) {
        return;
    }
    let serialized = match dbt_yaml::to_string(&value) {
        Ok(serialized) => serialized,
        Err(err) => panic!("failed to serialize {value:?}: {err}"),
    };
    let reparsed = match dbt_yaml::from_str::<Value>(&serialized) {
        Ok(reparsed) => reparsed,
        Err(err) => panic!("failed to reparse {serialized:?}: {err}"),
    };
    assert_eq!(value, reparsed, "serialized as {serialized:?}");
});

/// Returns true if `value` has a tag that contains `,`, `[`, or `]`.
///
/// The libyaml emitter writes these characters in a tag without escaping
/// them. Since libyaml 0.2.5, the parser accepts them only in a verbatim tag
/// (`!<...>`), so it cannot read the output again. Remove this skip when the
/// emitter escapes these characters.
fn has_tag_with_flow_indicator(value: &Value) -> bool {
    match value {
        Value::Tagged(tagged, ..) => {
            tagged.tag.to_string().contains([',', '[', ']'])
                || has_tag_with_flow_indicator(&tagged.value)
        }
        Value::Sequence(sequence, ..) => sequence.iter().any(has_tag_with_flow_indicator),
        Value::Mapping(mapping, ..) => mapping.iter().any(|(key, value)| {
            has_tag_with_flow_indicator(key) || has_tag_with_flow_indicator(value)
        }),
        _ => false,
    }
}

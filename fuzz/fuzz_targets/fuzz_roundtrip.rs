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

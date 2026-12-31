# Fuzz targets

| Target | What it tests |
|---|---|
| `fuzz_from_slice` | `from_slice::<Value>` does not panic, hang, or use too much memory. |
| `fuzz_diff_events` | The internal libyaml parser gives the same events and errors as the `unsafe-libyaml` crate. |
| `fuzz_roundtrip` | A `Value` that `to_string` writes parses back into an equal `Value`. |

## Run a target

You must have a nightly toolchain and `cargo-fuzz`. Run these commands from the root of the repository.

```sh
cargo +nightly fuzz run fuzz_roundtrip -- -dict=fuzz/yaml.dict -max_total_time=60
```

`fuzz/yaml.dict` contains YAML tokens. With this dictionary, libFuzzer finds deep paths in the scanner and the parser faster.

To use more CPU cores, add `-fork=N`. To test with the `yaml_11` feature, add `--features yaml_11` before `--`.

## Reproduce a crash

libFuzzer writes each failed input to `fuzz/artifacts/<target>/`. To run the target again on one input, give the path of that input:

```sh
cargo +nightly fuzz run fuzz_roundtrip fuzz/artifacts/fuzz_roundtrip/crash-<hash>
```

# Fuzz targets

| Target | What it tests |
|---|---|
| `fuzz_from_slice` | `from_slice::<Value>` does not panic, hang, or use too much memory. |
| `fuzz_diff_events` | The internal libyaml parser gives the same events and errors as the `unsafe-libyaml` crate, except for the fixes from libyaml 0.2.6. The target documentation tells how it compares these inputs. |
| `fuzz_roundtrip` | A `Value` that `to_string` writes parses back into an equal `Value`. |

## Run a target

You must have a nightly toolchain and `cargo-fuzz`. Run these commands from the root of the repository.

```sh
cargo +nightly fuzz run fuzz_roundtrip -- -dict=fuzz/yaml.dict -max_total_time=60
```

`fuzz/yaml.dict` contains YAML tokens. With this dictionary, libFuzzer finds deep paths in the scanner and the parser faster.

To use more CPU cores, add `-fork=N`. To test with the `yaml_11` feature, add `--features yaml_11` before `--`.

## CI

In the CI workflow, the `Fuzz <target>` jobs run each target, and `fuzz_roundtrip` also runs with `yaml_11`. Each run is 2 minutes on a push or a pull request, and 30 minutes on the weekly schedule. CI sets `-timeout=10`, so an input that takes more than 10 seconds fails as a hang.

If a run fails, CI uploads the failed input as an artifact of the workflow run, with the name `<target>-artifacts` or `<target>-<feature>-artifacts`.

## Reproduce a crash

libFuzzer writes each failed input to `fuzz/artifacts/<target>/`. For a failure in CI, download the artifact from the workflow run. To run the target again on one input, give the path of that input:

```sh
cargo +nightly fuzz run fuzz_roundtrip fuzz/artifacts/fuzz_roundtrip/crash-<hash>
```

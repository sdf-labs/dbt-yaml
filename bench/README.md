# YAML parser benchmark: dbt-yaml, `unsafe-libyaml` and `saphyr-parser`

Two-level comparison:

- **L1 (event stream)**: drives each parser event-by-event with a no-op sink.
  Isolates scanner/parser speed from tree building.
  - `events/libyaml`: `unsafe-libyaml` through its raw API (the same calls
    `dbt-yaml`'s parser wrapper makes, minus the per-scalar `Box` copies).
  - `events/dbt_yaml`: `dbt-yaml`'s parser wrapper, through
    `dbt_yaml::__internals::count_events`. This includes the per-scalar
    copies. The libyaml plan changes this parser, so compare it with
    `events/libyaml`.
  - `events/saphyr`: `saphyr-parser`.
- **L2 (DOM load)**: `dbt_yaml::from_str::<Value>` (libyaml-backed) vs
  `saphyr::Yaml::load_from_str`. End-to-end reality check including tree
  building.

Corpus is synthetic but shaped after dbt workloads (see `src/corpus.rs`).
All documents stay inside the YAML 1.1/1.2 common subset so both parsers
agree on them.

Run:

```sh
cargo bench
# subsets:
cargo bench -- events          # L1 only
cargo bench -- dom             # L2 only
cargo bench -- large           # large inputs only
```

## Baselines

Criterion keeps its results in `target/criterion/`. To compare a change with
a saved baseline, run the benchmark on the same machine before and after the
change:

```sh
cargo bench -- --save-baseline phase0   # before the change
cargo bench -- --baseline phase0        # after the change
```

The results depend on the machine, so compare only results from one machine.
For the same reason, git ignores `baselines/`. Keep local notes on saved
baselines there.

A baseline is comparable only if the corpus documents do not change. If you
edit `src/corpus.rs`, make sure that it still generates the same bytes, or
save a new baseline.

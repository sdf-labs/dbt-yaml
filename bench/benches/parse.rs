use criterion::{criterion_group, criterion_main, BenchmarkId, Criterion, Throughput};
use dbt_yaml_bench::{
    corpus::corpus, dom_dbt_yaml, dom_saphyr, events_dbt_yaml, events_libyaml, events_saphyr,
};
use std::time::Duration;

fn bench_corpus(c: &mut Criterion) {
    for case in corpus() {
        let len = case.doc.len() as u64;

        // Sanity: both parsers must accept every corpus document. If one
        // rejects it, the comparison for that case is meaningless.
        let n_libyaml = events_libyaml(case.doc.as_bytes()).expect("libyaml rejected corpus");
        let n_saphyr = events_saphyr(&case.doc).expect("saphyr rejected corpus");
        assert!(n_libyaml > 0 && n_saphyr > 0);
        let n_dbt_yaml = events_dbt_yaml(case.doc.as_bytes()).expect("dbt-yaml rejected corpus");
        assert_eq!(n_dbt_yaml, n_libyaml);

        let mut group = c.benchmark_group(case.name);
        group.throughput(Throughput::Bytes(len));
        // Large inputs: fewer samples so the run stays manageable.
        if len > 1_000_000 {
            group
                .sample_size(20)
                .measurement_time(Duration::from_secs(4));
        }

        group.bench_function(BenchmarkId::new("events", "libyaml"), |b| {
            b.iter(|| events_libyaml(case.doc.as_bytes()).unwrap());
        });
        group.bench_function(BenchmarkId::new("events", "dbt_yaml"), |b| {
            b.iter(|| events_dbt_yaml(case.doc.as_bytes()).unwrap());
        });
        group.bench_function(BenchmarkId::new("events", "saphyr"), |b| {
            b.iter(|| events_saphyr(&case.doc).unwrap());
        });
        group.bench_function(BenchmarkId::new("dom", "dbt_yaml"), |b| {
            b.iter(|| dom_dbt_yaml(&case.doc).unwrap());
        });
        group.bench_function(BenchmarkId::new("dom", "saphyr"), |b| {
            b.iter(|| dom_saphyr(&case.doc).unwrap());
        });
        group.finish();
    }
}

criterion_group! {
    name = benches;
    config = Criterion::default()
        .warm_up_time(Duration::from_secs(1))
        .measurement_time(Duration::from_secs(3));
    targets = bench_corpus
}
criterion_main!(benches);

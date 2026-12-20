# Project context

This repository compares single-threaded Leibniz implementations and publishes
dated result snapshots under `docs/history/`. An Astro site in `site/` builds from
those snapshots. It runs on a Cloudflare Worker at https://speed-comparison.nheer.io/,
with a static Vercel fallback at https://speed-comparison.vercel.app. The old
GitHub Pages address (`docs/index.html`) only redirects to the primary site.
Read `docs/nix-migration.md` for the project map, contribution integration, and
current validation gates, and `site/README.md` for website deployment.

## Build and execution

`pipeline/languages.py` is the shared source of truth for Nix/Devbox packages,
setup, compiler flags, execution commands, and variant names. Pin package
versions and flake commits. Auxiliary upstream packages must be pinned too.

The primary executor is the homelab's restricted Argo WorkflowTemplate, defined
in the homelab repository under `cluster/apps/speed-comparison/`. It runs one
target at a time on a fixed x86_64 worker using `pipeline/native.py`.
The optional Dagger adapter (`benchmark.py`, `build_images.py`) uses the same
definitions. Both adapters write the same provenance through
`pipeline/evidence.py`: pre-compilation sources and digests, tooling, observed
hardware and limits, and measurement IDs. Pass the measured commit to `native.py`
with `--revision` or `SOURCE_REVISION`, and the suite ID with `--suite-run-id` or
`SUITE_RUN_ID`; publication requires the revision to match `source-revision.txt`. The legacy Earthly, Crystal scmeta, Buildkite and Fly tooling was
removed on 2026-09-20 and remains available in Git history at
https://github.com/niklas-heer/speed-comparison/tree/c2262c17c801abf16fc70b5124c93f304880970a;
do not add new mandatory paid runners.

Commands from the repository root:

```bash
uv run --locked --project pipeline --extra dev pytest pipeline -q
uv run --locked --project pipeline --extra dev ruff check --select F821,F822,F823 pipeline
uv run --locked python scripts/check_report.py
python3 scripts/smoke_target.py c --rounds '7 1000000'
python scripts/argo_bench.py --targets 'c rust go python' --rounds 10000
python scripts/argo_bench.py --targets all --rounds 1000000000
```

Argo submission requires the homelab kubeconfig. Quick/subset runs are validation
artifacts, not performance publications. Review source before submitting a
`codex/` branch. Automated GitHub Actions runs code validation, a smoke check that
builds and runs affected targets (`scripts/smoke_target.py`), and a weekly package
update check; the optional Dagger benchmark is manually dispatched.

## Contributions and methodology

Add source under `src/` and a distinct target in `languages.py`; multi-file
projects may use a source directory. No custom Docker image is required.
Execute setup/compile shell scripts as files through Devbox: inline command
arguments can expand variables before entering the target environment.

Keep computation single-threaded. Explicit SIMD variants have separate names;
auto-vectorization and relaxed math are allowed with accurate metadata.
`result_metadata.py` records math mode, SIMD, summation algorithm, and rounds.
Its convergence check allows historical boundary-term and summation-order
differences; it does not promise bitwise-identical output.

Compilation stays outside timing, and it must not run the benchmark (for
example, a Python module imported to check its build must not call `main()`).
Confirm source consumes `rounds.txt`, prints the computed result, and handles
short/odd inputs as well as one billion rounds. Short runs must equal an exact
finite sum of `rounds + 1` or `rounds + 2` terms, with the same count for odd
and even workloads. `result_metadata.check_finite_sum` and the smoke check
enforce this. `pipeline/test_finite_sums.py` covers SIMD tails and
mixed-precision boundaries. Record f32 work in `MIXED_PRECISION` (`Precision` metadata). Bound
vector allocations so full runs fit the worker's memory limit. Pin and verify a
SHA-256 for every downloaded toolchain archive.

## Analysis and publication

`analyze.py` creates CSV, JSON, chart, and hardware metadata. It always reads
per-target JSON when present, and sorts every output by median.
`scripts/validate_publish.py` requires the complete full-round roster with one
file per target, named after it. Samples and exit codes must match the recorded
statistics, and methodology must match the catalog. Hardware, runner and source
revision must agree across targets. Native and Dagger results need full source
evidence. A `run.json` marked
ineligible blocks publication unless `--approved-promotion` is passed.
`publish.py` copies the snapshot, writes `raw/SHA256SUMS`, and rewrites the
README's latest-run block.
`scripts/publish_results.py` operates from a clean matching source checkout,
regenerates analysis, and optionally commits only `docs/history` and `README.md`
to master. It rejects stale master revisions and never force-pushes.

The homelab publisher alone receives a repository-scoped deploy key from
1Password. Benchmark containers must not receive repository write credentials.
Keep the weekly schedule suspended until the full validation gate passes.

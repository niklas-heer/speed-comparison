# Nix benchmark pipeline

`languages.py` is the source of truth for compiler packages, source files, setup,
compilation, and benchmark commands. Two adapters use those definitions:

- `native.py`: one target per restricted Devbox container, used by homelab Argo.
- `benchmark.py`: portable Dagger adapter for local Docker testing and optional
  manually dispatched GitHub benchmarks.

Both use hyperfine and the MicroPython-compatible `scmeta.py`. Compilation precedes
measurement. `result_metadata.py` validates finite, plausible Leibniz output and
adds actual rounds and math/SIMD/precision labels. Its `check_finite_sum` also
compares short runs with the exact finite sum, which the smoke check enforces.
Both adapters record the same provenance through `evidence.py`: source files and
digests read before compilation, measurement tools, source revision, suite and
measurement IDs, and observed hardware, cgroup and process limits. Results retain
the resolved `devbox.lock`, including transitive Nix inputs.

Both adapters perform one warmup and three measured executions. The warmup
also captures the output for validation, avoiding an extra execution solely for
metadata. Dagger retains setup/build caches but adds a fresh measurement ID before
warmup so requested timings cannot come from an earlier cached run.

`python scripts/affected_targets.py --base origin/master --head HEAD` (from the
repository root) selects affected targets, including shared sources, source
directories, extra files and referenced compiler settings. It parses both catalogs
without executing their Python code. Shared runner/tooling changes select the full
suite; documentation changes do not. Root reporting dependencies and report scripts
select a separate report check, which renders recorded samples and publishes only
to a temporary directory. They do not select benchmark execution. GitHub CI uploads
this plan. Submission to
the homelab must recompute it against the exact authorized revision rather than
trusting a PR-produced artifact.

```bash
# From the repository root:
uv run --locked --project pipeline --extra dev pytest pipeline -q
QUICK_TEST_ROUNDS=10000 USE_LOCAL_IMAGES=1 \
  uv run --locked --project pipeline python pipeline/benchmark.py rust go python
python scripts/argo_bench.py --targets 'rust go python' --rounds 10000
```

Use `just` inside this directory for convenience commands. `uv sync --extra
dev` installs pytest and the development tooling.

The [catalog resolver](../docs/catalog-resolution.md) is integrated into
`benchmark.py --revision FULL_SHA`. This mode uses declarations and sources from
the same Git commit and retains the resolved manifest/tooling. Add `--base BASE_SHA`
to recompute the affected targets (both commits must be available locally for planning).
This is an entry point for an already authorized revision, not automatic PR dispatch.

A suite prepares with bounded concurrency, waits for every build, then measures
serially. `--prepare-jobs` defaults to two. `--measurement-timeout` can bound a
target's combined warmups and samples. Results now go into a new `results/RUN_ID/`
bundle; `--output NEW_DIRECTORY` chooses its location. `run.json` records phase
costs and failures, and successful target files are saved under `targets/` as they
finish. Existing
single-target `run_benchmark()` callers remain supported.

```bash
QUICK_TEST_ROUNDS=10000 uv run --locked --project pipeline python \
  pipeline/benchmark.py --revision FULL_AUTHORIZED_SHA --output /tmp/new-run go
```

The [consolidation plan](../docs/pipeline-consolidation.md) explains the bottlenecks,
implemented execution stages and remaining homelab cutover gates.

For a new language, add a `Language` entry and its source, run the tests, then run
a native smoke test. Validate small odd/even round counts and SIMD tail handling.
Variants need distinct display names. Keep package versions explicit; flake inputs
must reference immutable commits. Capture actual compiler versions in the output.

`cpython-paired-terms` uses the same CPython version and term count as `python`.
It combines each pair as `-1/d + 1/(d+2) = -2/(d*(d+2))` and sums the smallest
contributions first to reduce rounding error. The original loop remains the
baseline for CPython, PyPy and MicroPython. See [#356](https://github.com/niklas-heer/speed-comparison/issues/356).

`goose` and `odin-simd` evaluate adjacent negative and positive terms as one
fraction. They sum the smallest pairs in blocks of 512 in `f32`, widening each
block sum to `f64`. The largest pairs and any odd tail use `f64`. Goose uses
Clang's automatic vectorization with reassociation. Odin uses explicit
vectors and keeps the existing `odin` target as a scalar baseline.

`blood-simd` pairs each positive term with the negative term after it:
`1/(m-1) - 1/(m+1) = 2/(m*m-1)` with `m = 4k+2`. It uses explicit `f64` vectors, no
`f32`, and adds the smallest pairs first. `blood` is the scalar baseline.

`check_versions.py --json` queries the Devbox catalog. Toolchains downloaded from a
GitHub release, such as Goose, Zebra, Blood and HolyC, are declared once in `GITHUB_RELEASES`; the
checker compares their tag with the newest stable release that ships the same asset
and reports that asset's sha256 from GitHub. It skips betas unless the release sets
`allow_beta`, as HolyC does because its project publishes nothing else. Assets may be
`.tar.gz` or `.zip`; a `.zip` target also needs the `unzip` package. `update_versions.py` applies only
literal package-version changes, including shared variants, and release tag/sha256
pairs, while leaving compile/setup commands intact. Proposed upgrades require
native validation.
`VERSION_HOLDS` in `languages.py` keeps a pin at its current spec: the checker
still records the catalog latest, but it does not mark that package as an
available update. Re-evaluate holds when the blocked version or its reason changes.

Registry image builds remain optional (`build_images.py`). Their tags fingerprint
the package/setup/tool configuration. Registry access is not needed by Argo.

See [the project README](../README.md) and [migration tracker](../docs/nix-migration.md)
for hardware, execution commands, and remaining rollout gates.

# [![Speed Comparison](assets/readme-banner.png)](https://speed-comparison.nheer.io/)

[![CI](https://github.com/niklas-heer/speed-comparison/actions/workflows/ci.yml/badge.svg)](https://github.com/niklas-heer/speed-comparison/actions/workflows/ci.yml)

**How much faster can the same calculation run if you rewrite the loop?**

Speed comparison is a single-threaded benchmark. Every program approximates π
with the Leibniz series. Each timing depends on the code, the compiler or
runtime, its settings and the machine. You can compare these implementations,
but you can’t use the results to rank languages for your application.

[Compare results](https://speed-comparison.nheer.io/#results) ·
[How we measure](https://speed-comparison.nheer.io/methodology/) ·
[Journal](https://speed-comparison.nheer.io/journal/) ·
[Run it locally](#quick-start) · [Contribute](#contributing)

## Two loops in Rust

In the [5 September 2026 run](https://speed-comparison.nheer.io/runs/2026-09-05T193245/),
both programs used Rust 1.92.0, the same compiler flags and a billion terms.
Open either loop to see the code that ran.

| Implementation | Median | Fastest to slowest sample |
| --- | ---: | ---: |
| [Rust](https://speed-comparison.nheer.io/results/2026-09-05T193245/rust/#source) | 705.02 ms | 695.51–709.33 ms |
| [Rust with explicit SIMD](https://speed-comparison.nheer.io/results/2026-09-05T193245/rust-simd/#source) | 141.31 ms | 140.73–144.57 ms |

The second loop uses vector instructions (SIMD) to process several values at
once on one thread. It also keeps several sums going in parallel. Both changes
can affect the time, so this comparison alone can’t isolate the effect of SIMD.

## What this measures

```text
π ≈ 4 × (1 − 1/3 + 1/5 − 1/7 + …)
```

The series converges slowly. That makes it a poor choice for computing digits
of π, but it gives us a small loop with plenty of floating-point arithmetic.
You can read the entire calculation in many languages.

| What to check | How to read the result |
| --- | --- |
| Timing | We time the program from startup to exit, including input, output and any just-in-time compilation. We install tools and build executables before timing. |
| Implementation | Some programs combine pairs of terms or sum batches of values. Relaxed math can change how a compiler groups operations. Check the source and build flags. |
| Variation | The median is the middle time after sorting the samples. The range shows the fastest and slowest observations. Small differences can be noise. |
| Scope | The test covers one numerical workload. It says little about web requests, database queries, memory use or scaling across cores. |

We check that the result is finite and close enough to π for the requested
workload. Different summation orders can change the last digits. Before a
program joins, short test runs must also match the exact sum of the series, so a
term counted twice or skipped fails the check.
The [multithreaded Fortran example](src/alt/README.md#fortran-with-openmp)
sits outside the comparison.

## Latest results

<!-- latest-run:start -->
**29 December 2026 · 85 implementations · 1 billion terms per execution**

We timed each program three times on one x86-64 virtual machine (AMD EPYC-Genoa Processor).
The [run details](https://speed-comparison.nheer.io/runs/2026-12-29T081942/)
include raw downloads and explain the 3h 20m 27s spent on the whole workflow.

[Download the chart](https://speed-comparison.nheer.io/report-images/latest.png) ·
[Why a billion terms?](https://speed-comparison.nheer.io/journal/why-a-billion-terms/)
<!-- latest-run:end -->

> **December 2026 update:** Nearly twenty implementations jumped 2x to 17x on the same host. Read [Why the rankings moved in December 2026](https://speed-comparison.nheer.io/journal/why-the-rankings-moved-in-december-2026/) for the before/after breakdown, toolchain upgrades, and the new "Standard only" filter.

The [list of implementations](pipeline/languages.py) can change between runs.
A quick check verifies that a program works. Only a full, validated run
can add new timings to the published results.

<details>
<summary>View the full comparison chart</summary>

[![Median times and observed ranges for each implementation](https://speed-comparison.nheer.io/report-images/latest.png)](https://speed-comparison.nheer.io/report-images/latest.png)

</details>

<details>
<summary>Watch the 59-second film about the September run</summary>

[![Watch the film on YouTube. One loop, 75 ways.](assets/video.webp)](https://youtu.be/MXUVgy7btSo)

</details>

## Quick start

Run these commands from the repository root unless a step says otherwise.

### Check the code without running benchmarks

Install [uv](https://docs.astral.sh/uv/getting-started/installation/) and use Python
3.11 or newer (CI uses 3.12). The regression tests run without Docker or the
language toolchains.

```sh
git clone https://github.com/niklas-heer/speed-comparison.git
cd speed-comparison
uv run --locked --project pipeline --extra dev pytest pipeline -q
```

### Run one implementation

Start Docker, then run a short Go check. The Dagger Python SDK provisions its CLI
and engine. Nix and Devbox run inside the container, so you do not need to install
every compiler on your host. The first run needs network access and may spend much
longer downloading the toolchain than doing the calculation.

```sh
QUICK_TEST_ROUNDS=10000 USE_LOCAL_IMAGES=1 \
  uv run --locked --project pipeline python pipeline/benchmark.py \
  --output ./results/quick-go go
```

`USE_LOCAL_IMAGES=1` builds the environment locally instead of relying on a published
registry image. Choose a **new output directory** for each attempt, or omit `--output`
to create `results/<run-id>/` automatically. Add target names to check several
implementations in one suite. List available target IDs with this command.

```sh
uv run --locked --directory pipeline python -c \
  'from languages import LANGUAGES; print("\n".join(LANGUAGES))'
```

Omitting `QUICK_TEST_ROUNDS` uses [`src/rounds.txt`](src/rounds.txt), currently one
billion terms. Keep the short workload while developing. Some targets require
x86-64 and AVX2 or AVX-512 instructions. Emulation and a busy development machine
can distort timings.

### Inspect and analyze that run

The quick check above writes these files.

```text
results/quick-go/
├── run.json          # Status, protocol, tooling and whole-invocation clock
└── targets/
    ├── go.json       # Samples, output, source, commands and environment
    └── rounds.txt    # The workload actually used
```

Successful targets are saved immediately, including when a later target fails.
Point the analyzer at the **targets directory** and its matching workload file.

```sh
uv run --locked analyze.py \
  --folder ./results/quick-go/targets \
  --rounds ./results/quick-go/targets/rounds.txt \
  --out ./results/quick-go/report
```

This generates local CSV, JSON, metadata and a PNG chart. It does not publish them.
The analyzer reads the sibling `run.json` for the whole-run time. The root
[`pyproject.toml`](pyproject.toml) lists the reporting dependencies.

### Work on the website

Use Node.js 24 and npm.

```sh
cd site
npm ci
npm test
npm run build
npm run dev
```

Astro builds from the committed snapshots. You need neither a benchmark run nor a
database connection to work on the site. See the [site guide](site/README.md) for
browser checks, Cloudflare Workers deployment, journal authoring and archive operations.

## How it works

```mermaid
flowchart TD
    Recipe["Program and build instructions"] --> Dagger["Local Dagger run"]
    Recipe --> Native["Argo job using Devbox"]
    Dagger --> Evidence["Raw samples + output + provenance"]
    Native --> Evidence
    Evidence --> Report["Validate, analyze and publish"]
    Report --> Git["Published Git snapshots"]
    Git --> Astro["Astro static build"]
    Astro --> Browser["Website and downloads on Cloudflare Workers"]
    Git --> Archive["Separate private Cloudflare D1 + R2 archive"]
```

[Language definitions](pipeline/languages.py) pair each program with its toolchain,
build flags and run command. We call each combination a **target**. The local
[Dagger runner](pipeline/README.md) and the [native runner](pipeline/native.py)
use the same definitions.

1. **Prepare.** Nix and Devbox install pinned tools. Dagger can reuse cached builds
   and waits for all builds to finish before it starts timing.
2. **Measure.** [Hyperfine](https://github.com/sharkdp/hyperfine) times one target
   at a time. The current [protocol](pipeline/measurement.py) captures the output
   during one warmup, then starts three fresh processes for timing. The September
   2026 run used two warmups and a separate output capture.
3. **Publish.** The [analyzer](analyze.py) produces the chart and summaries.
   The [publisher](publish.py) keeps the samples in
   [dated snapshots](docs/history/). The website reads those files at build time.

For a reproducible checkout, use the [runner guide](pipeline/README.md) and the
[guide to selecting a source revision](docs/catalog-resolution.md).
The [interactive walkthrough](https://speed-comparison.nheer.io/journal/how-code-becomes-a-benchmark/)
shows how a change reaches the report. The [pipeline notes](docs/pipeline-consolidation.md)
cover deployment and scheduling.

## How the project evolved

The project started in [February 2018](https://github.com/niklas-heer/speed-comparison/commit/54f3cfd38d54f2a049f368fd36d53792b4fa5640).
The [public archive](https://speed-comparison.nheer.io/runs/) goes back to October 2022.
Hardware, workloads and measurement protocols changed over time, so a change
between dates alone can’t tell you whether a program got faster.

Read the [project journal](https://speed-comparison.nheer.io/journal/) or the
[September 2026 migration notes](docs/nix-migration.md) for details.

Tagged versions and their notes are on [GitHub Releases](https://github.com/niklas-heer/speed-comparison/releases).
Each release is named after the date of its change set, such as `v2026.12.19`.

## Contributing

Improvements to implementations, methodology, reporting and documentation are all
welcome. A surprising result is a good starting point for an investigation.

1. **Find the target.** Read its source under `src/` and its declaration in
   [`languages.py`](pipeline/languages.py). For a new language, add both.
2. **Keep the experiment explicit.** Preserve the single-threaded Leibniz workload.
   Give optimized variants distinct target IDs and accurate math/SIMD labels.
   Record compiler flags, pin package versions and use immutable revisions for
   flake inputs.
3. **Check correctness and integration.** Run the regression tests and a small
   native smoke check for affected targets. CI checks affected programs on your
   pull request. Exercise odd/even term counts and
   vector-tail handling when changing those paths. A short timing is not evidence
   of a speedup.
4. **Explain the change.** Include what changed, the commands and environment used
   to validate it, and any limitations. Performance claims need comparable before/
   after samples. Include the underlying evidence.

Report a problem through [GitHub issues](https://github.com/niklas-heer/speed-comparison/issues).
For a result discrepancy, include the run/target link, workload, hardware, compiler
and command when available.

## Find your way around

| Path | Start here for |
| --- | --- |
| [`src/`](src/) | Programs and the reference workload in `rounds.txt`. |
| [`pipeline/`](pipeline/) | Language definitions, execution adapters, measurement helpers and regression tests. |
| [`scripts/`](scripts/) | Target selection, Argo submission, calibration and report utilities. |
| [`results/`](results/) | Local run bundles. These stay on your machine. |
| [`docs/history/`](docs/history/) | Published snapshots and original downloadable artifacts. |
| [`docs/report-evidence/`](docs/report-evidence/) | Separately recovered provenance and historical run context. |
| [`docs/validation/`](docs/validation/) | Recorded migration, calibration and smoke-check evidence. |
| [`site/`](site/) | Astro pages, journal articles, data preparation and browser tests. |

## Credits and license

Created by [Niklas Heer](https://nheer.com) and the
[contributors](https://github.com/niklas-heer/speed-comparison/graphs/contributors).
Thanks to [sharkdp](https://github.com/sharkdp/hyperfine) for Hyperfine, and to
[Thomas Christlieb](https://www.thomaschristlieb.de/performance-vergleich-zwischen-verschiedenen-programmiersprachen-und-systemen/)
for the original inspiration.

Code is available under the [MIT license](LICENSE).

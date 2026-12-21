#!/usr/bin/env python3
"""Build and run one target in the pinned Devbox image, as homelab Argo does.

This is a functional smoke check for pull requests: it installs the declared
toolchain, compiles outside timing, runs the program on short workloads and
applies the same convergence check as a published run. It also requires each
output to equal an exact Leibniz finite sum, which catches boundary terms that
are summed twice or skipped. The timings are on a shared CI runner and are not
benchmark results.
"""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "pipeline"))

from languages import DEFAULT_DEVBOX_IMAGE, LANGUAGES  # noqa: E402
from result_metadata import check_finite_sum  # noqa: E402

# Targets whose programs refuse to run without AVX-512. GitHub's runners do not
# always have it, so these are skipped there and validated on the homelab worker.
REQUIRES_AVX512 = {"csharp-avx512", "fsharp-simd", "rust-simd"}

# Mirrors the benchmark step of the homelab WorkflowTemplate: bootstrap Python,
# then launch native.py outside that Devbox shell so the target gets only its
# own toolchain.
CONTAINER_SCRIPT = r"""
mkdir -p /tmp/bootstrap
cd /tmp/bootstrap
devbox init
devbox add python314@3.14.4
out="$(devbox run -- sh -c 'command -v python3')"
python_bin="$(printf '%s\n' "$out" | tail -n1)"
test -x "$python_bin"
for rounds in $ROUNDS; do
  echo "::group::$TARGET with $rounds rounds"
  "$python_bin" /workspace/repo/pipeline/native.py "$TARGET" \
    --rounds "$rounds" --workspace "/tmp/app-$rounds" --output "/workspace/results/$rounds"
  echo "::endgroup::"
done
"""


def seconds(value: str) -> float:
    """Parse scmeta's durations, such as "0.0019809077s"."""
    return float(value.removesuffix("s"))


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("target", choices=sorted(LANGUAGES))
    parser.add_argument("--rounds", default="7 1000000",
                        help="space-separated workloads (default: a short odd one and a million)")
    parser.add_argument("--output", type=Path, default=ROOT / "smoke-results")
    args = parser.parse_args()
    rounds = args.rounds.split()
    if not rounds or not all(r.isdigit() and 1 <= int(r) <= 1_000_000_000 for r in rounds):
        parser.error("rounds must be integers between 1 and 1,000,000,000")

    cpuinfo = Path("/proc/cpuinfo")
    flags = cpuinfo.read_text().split() if cpuinfo.exists() else []
    if args.target in REQUIRES_AVX512 and "avx512f" not in flags:
        print(f"::warning::{args.target} needs AVX-512, which this runner lacks; "
              "skipped here, validate it on the homelab worker")
        if path := os.environ.get("GITHUB_STEP_SUMMARY"):
            with open(path, "a") as handle:
                handle.write(f"`{args.target}` skipped: this runner has no AVX-512.\n")
        return 0

    output = args.output.resolve()
    output.mkdir(parents=True, exist_ok=True)
    output.chmod(0o777)  # the image runs as its own non-root user
    command = [
        "docker", "run", "--rm",
        "-e", f"TARGET={args.target}", "-e", "ROUNDS=" + " ".join(rounds),
    ]
    if token := os.environ.get("GITHUB_TOKEN"):
        command += ["-e", f"NIX_CONFIG=access-tokens = github.com={token}"]
    command += [
        "-v", f"{ROOT}:/workspace/repo:ro", "-v", f"{output}:/workspace/results",
        os.environ.get("DEVBOX_IMAGE", DEFAULT_DEVBOX_IMAGE), "sh", "-ec", CONTAINER_SCRIPT,
    ]
    subprocess.run(command, check=True)

    lines = [f"### {LANGUAGES[args.target].name} (`{args.target}`)", "",
             "| Rounds | Output | Exact sum | Median | User CPU | Version | Math | Algorithm |",
             "| ---: | --- | --- | ---: | ---: | --- | --- | --- |"]
    errors = []
    conventions = set()
    for count in rounds:
        result = json.loads((output / count / f"{args.target}.json").read_text())
        try:
            convention = check_finite_sum(result, args.target, int(count))
            conventions.add(convention)
            terms = convention.replace("rounds", "n")
        except ValueError as error:
            errors.append(str(error))
            terms = "**no match**"
        lines.append(
            f"| {int(count):,} | `{result['CalculatedPi']}` | {terms} "
            f"| {seconds(result['Median']):.3f} s "
            f"| {seconds(result['UserTime']):.3f} s | {result['Version']} "
            f"| {result['MathMode']} | {result['Algorithm']} |"
        )
    if len(conventions) > 1:
        # A program must sum the same number of terms for odd and even workloads.
        errors.append(f"{args.target}: term count changes with the workload: "
                      + ", ".join(sorted(conventions)))
    lines += ["", "Exact sum names the term count matched: n, n+1 or n+2 terms for n rounds.",
              "CI runner timings show the program ran; they are not benchmark results.", ""]
    summary = "\n".join(lines)
    print(summary)
    if path := os.environ.get("GITHUB_STEP_SUMMARY"):
        with open(path, "a") as handle:
            handle.write(summary + "\n")
    for error in errors:
        print(f"::error::{error}")
    return 1 if errors else 0


if __name__ == "__main__":
    raise SystemExit(main())

#!/usr/bin/env python3
"""Reject partial, quick, mixed-hardware, or malformed benchmark publications.

A publication must hold one full-round result for every declared target, each
with consistent samples, statistics, methodology and provenance. A run record
(`run.json`) that marks the run ineligible blocks publication unless the run
was explicitly approved for promotion.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import math
from pathlib import Path
import statistics
import sys

from affected_targets import CATALOG, declared_targets

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "pipeline"))
from languages import LANGUAGES  # noqa: E402
from measurement import BENCHMARK_RUNS, MEASUREMENT_PROFILE, WARMUP_RUNS  # noqa: E402
from result_metadata import methodology, validate_pi  # noqa: E402

FULL_ROUNDS = 1_000_000_000
# Summary and run files that share the folder with per-target results.
NON_TARGET_FILES = {"combined_results.json", "run_metadata.json", "run.json"}
METHODOLOGY_FIELDS = ("MathMode", "ExplicitSIMD", "Algorithm", "Precision")
# Fields every modern (native or Dagger) result records about its measurement.
MODERN_FIELDS = ("MeasurementProfile", "WarmupRuns", "MeasuredRuns", "OutputCapture")
EXPECTED_OUTPUT_CAPTURE = "first-warmup"
# Statistics are recomputed from samples; allow for decimal formatting only.
STAT_TOLERANCE = 1e-6


def seconds(value: object, label: str) -> float:
    """Parse a duration such as "1.25s" or 1.25 into seconds."""
    if isinstance(value, bool):
        raise ValueError(f"invalid {label}")
    try:
        number = float(str(value).removesuffix("s"))
    except ValueError:
        raise ValueError(f"invalid {label}") from None
    if not math.isfinite(number) or number <= 0:
        raise ValueError(f"invalid {label}")
    return number


def find_run_record(results: Path) -> Path | None:
    """Locate run.json the way analyze.py and publish.py do."""
    record = results / "run.json"
    if not record.exists() and results.name == "targets":
        record = results.parent / "run.json"
    return record if record.exists() else None


def validate_run_record(results: Path, revision: str | None, *, approved: bool) -> None:
    path = find_run_record(results)
    if path is None:
        return
    record = json.loads(path.read_text())
    if not isinstance(record, dict):
        raise ValueError("run.json must be an object")
    recorded = record.get("source_revision")
    if revision and recorded and recorded != revision:
        raise ValueError("run.json source revision does not match source-revision.txt")
    # benchmark.py writes publication_eligible; accept the shorter spelling too.
    for key in ("publication_eligible", "publish_eligible"):
        if record.get(key) is False and not approved:
            raise ValueError(
                f"run.json marks this run ineligible ({key}: false); "
                "pass --approved-promotion only for a run approved for publication"
            )


def sample_seconds(value: object, label: str) -> float:
    """Require a finite positive JSON number for retained per-run samples."""
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"invalid {label}: expected JSON number")
    number = float(value)
    if not math.isfinite(number) or number <= 0:
        raise ValueError(f"invalid {label}")
    return number


def validate_samples(data: dict, target: str) -> None:
    times = data.get("TimesPerRun")
    if not isinstance(times, list) or not times:
        raise ValueError(f"{target}: TimesPerRun must be a non-empty list")
    samples = [sample_seconds(value, f"{target}: TimesPerRun sample") for value in times]
    measured = data.get("MeasuredRuns", BENCHMARK_RUNS)
    if isinstance(measured, bool) or not isinstance(measured, int) or len(samples) != measured:
        raise ValueError(f"{target}: TimesPerRun has {len(samples)} samples, expected {measured}")
    codes = data.get("ExitCodesPerRun")
    if not isinstance(codes, list) or len(codes) != len(samples):
        raise ValueError(f"{target}: ExitCodesPerRun must have one code per sample")
    if any(code != 0 or isinstance(code, bool) for code in codes):
        raise ValueError(f"{target}: non-zero exit code in ExitCodesPerRun")
    expected = {
        "Min": min(samples),
        "Median": statistics.median(samples),
        "Max": max(samples),
    }
    for key, value in expected.items():
        recorded = seconds(data.get(key), f"{target}: {key}")
        if not math.isclose(recorded, value, rel_tol=STAT_TOLERANCE, abs_tol=STAT_TOLERANCE):
            raise ValueError(f"{target}: {key} {recorded} does not match samples ({value})")


def validate_sources(data: dict, target: str) -> None:
    files = data.get("SourceFiles")
    if not isinstance(files, dict) or not files:
        raise ValueError(f"{target}: missing SourceFiles")
    primary = data.get("SourceFile")
    if primary not in files:
        raise ValueError(f"{target}: SourceFile is not among SourceFiles")
    for name, entry in files.items():
        parts = name.split("/")
        if parts[0] != "src" or "\\" in name or any(p in ("", ".", "..") for p in parts):
            raise ValueError(f"{target}: invalid source path {name}")
        content = entry.get("content") if isinstance(entry, dict) else None
        if not isinstance(content, str) or (
            hashlib.sha256(content.encode("utf-8")).hexdigest() != entry.get("sha256")
        ):
            raise ValueError(f"{target}: source checksum mismatch for {name}")


def validate_modern(data: dict, target: str) -> None:
    """Results from the native or Dagger adapter must carry their full evidence."""
    for key in MODERN_FIELDS:
        if data.get(key) in (None, ""):
            raise ValueError(f"{target}: missing {key}")
    if data["MeasurementProfile"] != MEASUREMENT_PROFILE:
        raise ValueError(
            f"{target}: unsupported MeasurementProfile {data['MeasurementProfile']!r} "
            f"(expected {MEASUREMENT_PROFILE!r})"
        )
    if data["WarmupRuns"] != WARMUP_RUNS or data["MeasuredRuns"] != BENCHMARK_RUNS:
        raise ValueError(f"{target}: run counts do not match {MEASUREMENT_PROFILE}")
    if data["OutputCapture"] != EXPECTED_OUTPUT_CAPTURE:
        raise ValueError(
            f"{target}: unexpected OutputCapture {data['OutputCapture']!r} "
            f"(expected {EXPECTED_OUTPUT_CAPTURE!r})"
        )
    validate_sources(data, target)


def validate_result(
    path: Path, data: dict, expected_targets: set[str], *, check_methodology: bool
) -> str:
    if not isinstance(data, dict):
        raise ValueError(f"{path.name}: result must be an object")
    target = data.get("Target")
    if target not in expected_targets:
        raise ValueError(f"Unexpected or duplicate target: {target}")
    if path.stem != target:
        raise ValueError(f"{path.name}: file name does not match target {target}")
    if data.get("Rounds") != FULL_ROUNDS:
        raise ValueError(f"{target}: only full-round results can be published")
    validate_pi(data, target, data["Rounds"])
    validate_samples(data, target)
    for key in ("Version", "Run"):
        if not isinstance(data.get(key), str) or not data[key].strip():
            raise ValueError(f"{target}: missing {key}")
    if check_methodology:
        declared = methodology(target, LANGUAGES[target])
        for key in METHODOLOGY_FIELDS:
            if data.get(key) != declared[key]:
                raise ValueError(
                    f"{target}: {key} {data.get(key)!r} does not match catalog {declared[key]!r}"
                )
    if data.get("ExecutionAdapter"):
        validate_modern(data, target)
    return target


def validate(
    results: Path,
    *,
    expected_targets: set[str] | None = None,
    approved_promotion: bool = False,
) -> None:
    # Compare methodology with this checkout's catalog only when it is the
    # roster. A delayed checkpoint names the measured revision's roster, and
    # methodology may have changed since that revision.
    check_methodology = expected_targets is None
    if expected_targets is None:
        # Weekly checkpoints must recover this exact roster without importing
        # Python from the measured revision.
        expected_targets = set(LANGUAGES)
        if expected_targets != declared_targets((ROOT / CATALOG).read_text()):
            raise ValueError("Declare all publication targets in the LANGUAGES literal")
    revision_file = results / "source-revision.txt"
    revision = revision_file.read_text().strip() if revision_file.exists() else None
    validate_run_record(results, revision, approved=approved_promotion)

    seen: set[str] = set()
    hardware = set()
    revisions = set()
    for path in sorted(results.glob("*.json")):
        if path.name in NON_TARGET_FILES:
            continue
        data = json.loads(path.read_text())
        target = validate_result(
            path, data, expected_targets - seen, check_methodology=check_methodology
        )
        seen.add(target)
        env = data.get("Environment")
        env = env if isinstance(env, dict) else {}
        runner = env.get("runner") or data.get("RunnerID")
        if not env.get("cpu_model") or not env.get("arch") or not runner:
            raise ValueError(f"{target}: missing hardware or runner metadata")
        hardware.add((env["cpu_model"], env["arch"], runner))
        if data.get("ExecutionAdapter"):
            recorded = data.get("SourceRevision")
            if revision and recorded != revision:
                raise ValueError(f"{target}: SourceRevision does not match source-revision.txt")
            revisions.add(recorded)
    if seen != expected_targets:
        raise ValueError(
            "Incomplete suite; missing: " + ", ".join(sorted(expected_targets - seen))
        )
    if len(hardware) != 1:
        raise ValueError("Results mix different hardware or runners")
    if len(revisions) > 1:
        raise ValueError("Results mix different source revisions")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("results", type=Path)
    parser.add_argument(
        "--approved-promotion",
        action="store_true",
        help="Publish a run whose run.json marks it ineligible, after explicit approval",
    )
    args = parser.parse_args()
    validate(args.results, approved_promotion=args.approved_promotion)
    print("Full benchmark publication validated")


if __name__ == "__main__":
    main()

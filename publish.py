#!/usr/bin/env python
# -*- coding: utf-8 -*-
"""Publish benchmark snapshots for the static site and update the README."""

import hashlib
import json
import shutil
from argparse import ArgumentParser
from datetime import datetime
from pathlib import Path
import re


SITE = "https://speed-comparison.nheer.io"
MONTHS = (
    "January", "February", "March", "April", "May", "June", "July",
    "August", "September", "October", "November", "December",
)
SAMPLE_WORDS = {1: "once", 2: "twice", 3: "three times", 4: "four times", 5: "five times"}
# Files that share a results folder with the per-target results.
NON_TARGET_FILES = {"combined_results.json", "run_metadata.json", "run.json"}
CHECKSUMS = "SHA256SUMS"


def format_date(run_id: str) -> str:
    """Format a run ID such as 2026-09-05T193245 as "5 September 2026"."""
    try:
        date = datetime.strptime(run_id[:10], "%Y-%m-%d")
    except ValueError:
        return run_id
    return f"{date.day} {MONTHS[date.month - 1]} {date.year}"


def format_workload(rounds: int | None) -> str:
    if not rounds:
        return "workload not recorded"
    for size, word in ((1_000_000_000, "billion"), (1_000_000, "million")):
        if rounds % size == 0:
            return f"{rounds // size:,} {word} terms per execution"
    return f"{rounds:,} terms per execution"


def format_duration(elapsed: float | None) -> str | None:
    if elapsed is None:
        return None
    seconds = round(elapsed)
    return f"{seconds // 3600}h {(seconds % 3600) // 60}m {seconds % 60}s"


def describe_machine(raw_results: list[dict]) -> str:
    """Describe the measured machine from the per-target environments."""
    envs = [r.get("Environment") or {} for r in raw_results]
    arch = {e.get("arch") for e in envs if e.get("arch")}
    cpu = {e.get("cpu_model") for e in envs if e.get("cpu_model")}
    kind = (
        "virtual machine"
        if envs and all("hypervisor" in str(e.get("cpu_flags", "")).split() for e in envs)
        else "machine"
    )
    if len(arch) != 1:
        return "hardware that was not recorded consistently"
    text = f"one {arch.pop().replace('_', '-')} {kind}"
    return f"{text} ({cpu.pop()})" if len(cpu) == 1 else text


def update_readme(
    readme: Path,
    run_id: str,
    count: int,
    metadata: dict,
    *,
    rounds: int | None = None,
    samples: int | None = None,
    machine: str | None = None,
) -> None:
    """Describe the newly published snapshot in the README's latest-run block."""
    if not readme.exists():
        return
    elapsed = format_duration(metadata.get("execution", {}).get("elapsed_seconds"))
    timed = SAMPLE_WORDS.get(samples, f"{samples} times") if samples else None
    sentence = (
        f"We timed each program {timed} on {machine or 'the recorded hardware'}."
        if timed
        else f"We timed each program on {machine or 'the recorded hardware'}."
    )
    details = f"[run details]({SITE}/runs/{run_id}/)"
    clock = (
        f"include raw downloads and explain the {elapsed} spent on the whole workflow."
        if elapsed
        else "include raw downloads. The whole-run time was not recorded."
    )
    text = (
        "<!-- latest-run:start -->\n"
        f"**{format_date(run_id)} · {count} implementations · {format_workload(rounds)}**\n\n"
        f"{sentence}\n"
        f"The {details}\n"
        f"{clock}\n\n"
        f"[Download the chart]({SITE}/report-images/latest.png) ·\n"
        f"[Why a billion terms?]({SITE}/journal/why-a-billion-terms/)\n"
        "<!-- latest-run:end -->"
    )
    readme.write_text(
        re.sub(
            r"<!-- latest-run:start -->.*?<!-- latest-run:end -->",
            lambda _: text,
            readme.read_text(),
            flags=re.S,
        )
    )


def write_checksums(directory: Path) -> None:
    """List every published raw file's SHA-256 in sha256sum format, by name."""
    lines = [
        f"{hashlib.sha256(path.read_bytes()).hexdigest()}  {path.name}\n"
        for path in sorted(directory.iterdir(), key=lambda p: p.name)
        if path.is_file() and path.name != CHECKSUMS
    ]
    (directory / CHECKSUMS).write_text("".join(lines))


def update_manifest(history_dir: Path, new_run_id: str, lang_count: int) -> None:
    """Update manifest.json with the new run."""
    manifest_path = history_dir / "manifest.json"

    if manifest_path.exists():
        with open(manifest_path) as f:
            manifest = json.load(f)
    else:
        manifest = {"runs": []}

    # Parse date from run_id (format: 2023-02-05T185235)
    date_str = new_run_id.replace("T", " ")
    date_str = f"{date_str[:10]} {date_str[11:13]}:{date_str[13:15]}:{date_str[15:17]}"

    new_run = {
        "id": new_run_id,
        "date": date_str,
        "languages": lang_count,
    }

    # Add new run at the beginning (most recent first)
    manifest["runs"].insert(0, new_run)
    manifest["generated"] = datetime.now().strftime("%Y-%m-%d")

    with open(manifest_path, "w") as f:
        json.dump(manifest, f, indent=2)


def count_languages(csv_path: Path) -> int:
    """Count the number of languages in a results CSV."""
    if not csv_path.exists():
        return 0
    with open(csv_path) as f:
        return len(f.readlines()) - 1  # minus header


def main():
    parser = ArgumentParser(description="Publish benchmark results to docs folder")
    parser.add_argument(
        "--results",
        required=True,
        help="Path to results folder containing CSV and PNG",
    )
    parser.add_argument(
        "--docs",
        default="./docs",
        help="Path to docs folder (default: ./docs)",
    )
    args = parser.parse_args()

    results_dir = Path(args.results)
    docs_dir = Path(args.docs)
    history_dir = docs_dir / "history"

    # Validate input
    csv_file = results_dir / "combined_results.csv"
    png_file = results_dir / "combined_results.png"
    json_file = results_dir / "combined_results.json"
    meta_file = results_dir / "run_metadata.json"

    if not csv_file.exists():
        print(f"Error: {csv_file} not found")
        return 1
    if not png_file.exists():
        print(f"Error: {png_file} not found")
        return 1

    # Generate run ID from current timestamp
    run_id = datetime.now().strftime("%Y-%m-%dT%H%M%S")
    run_dir = history_dir / run_id

    # Create run directory and copy files
    run_dir.mkdir(parents=True, exist_ok=True)
    shutil.copy(csv_file, run_dir / "combined_results.csv")
    shutil.copy(png_file, run_dir / "combined_results.png")
    if json_file.exists():
        shutil.copy(json_file, run_dir / "combined_results.json")
    if meta_file.exists():
        shutil.copy(meta_file, run_dir / "run_metadata.json")

    # Also copy to 'latest' folder for stable URL reference
    latest_dir = history_dir / "latest"
    latest_dir.mkdir(parents=True, exist_ok=True)
    shutil.copy(csv_file, latest_dir / "combined_results.csv")
    shutil.copy(png_file, latest_dir / "combined_results.png")
    if json_file.exists():
        shutil.copy(json_file, latest_dir / "combined_results.json")
    if meta_file.exists():
        shutil.copy(meta_file, latest_dir / "run_metadata.json")
    run_record = results_dir / "run.json"
    if not run_record.exists() and results_dir.name == "targets":
        run_record = results_dir.parent / "run.json"
    if run_record.exists():
        for destination in (run_dir, latest_dir):
            shutil.copy(run_record, destination / "run.json")
    else:
        (latest_dir / "run.json").unlink(missing_ok=True)

    # Keep the original per-target evidence independently of presentation/schema changes.
    raw_results = []
    raw_data = []
    for path in sorted(results_dir.glob("*.json")):
        if path.name in NON_TARGET_FILES:
            continue
        data = json.loads(path.read_text())
        if isinstance(data, dict) and data.get("Target"):
            raw_results.append(path)
            raw_data.append(data)
    # Latest can point to a smaller or historical report: never retain stale raw files.
    latest_raw = latest_dir / "raw"
    if latest_raw.exists():
        shutil.rmtree(latest_raw)
    if raw_results:
        for destination in (run_dir / "raw", latest_raw):
            destination.mkdir(parents=True, exist_ok=True)
            for path in raw_results:
                shutil.copy(path, destination / path.name)
            for name in ("source-revision.txt", "rounds.txt"):
                if (results_dir / name).exists():
                    shutil.copy(results_dir / name, destination / name)
            write_checksums(destination)

    source_revision = results_dir / "source-revision.txt"
    if source_revision.exists():
        shutil.copy(source_revision, run_dir / "source-revision.txt")
        shutil.copy(source_revision, latest_dir / "source-revision.txt")

    # Update manifest
    lang_count = count_languages(csv_file)
    update_manifest(history_dir, run_id, lang_count)
    rounds_file = results_dir / "rounds.txt"
    rounds = {r.get("Rounds") for r in raw_data}
    if rounds_file.exists():
        rounds = {int(rounds_file.read_text().strip())}
    samples = {len(r.get("TimesPerRun") or []) for r in raw_data}
    update_readme(
        docs_dir.parent / "README.md",
        run_id,
        lang_count,
        json.loads(meta_file.read_text()) if meta_file.exists() else {},
        rounds=rounds.pop() if len(rounds) == 1 else None,
        samples=samples.pop() if len(samples) == 1 else None,
        machine=describe_machine(raw_data) if raw_data else None,
    )

    print(f"Published benchmark results:")
    print(f"  Run ID: {run_id}")
    print(f"  Languages: {lang_count}")
    print(f"  Location: {run_dir}")
    print(f"  Latest: {latest_dir}")
    print(f"  URL: {SITE}/runs/{run_id}/")

    return 0


if __name__ == "__main__":
    exit(main())

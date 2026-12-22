"""A publication must be a complete, well-formed full-round suite.

These tests build a synthetic result for every declared target, check that
validation accepts it, that each kind of malformed evidence is rejected, and
that publish.py writes checksums and the README summary for the whole suite.
"""

from __future__ import annotations

import hashlib
import json
from pathlib import Path
import subprocess
import sys
import uuid

import pytest

from evidence import collect_source_files, provenance, resolved_tooling
from languages import LANGUAGES
from measurement import measurement_metadata
from result_metadata import methodology

ROOT = Path(__file__).resolve().parents[1]
SRC = ROOT / "src"
sys.path.insert(0, str(ROOT / "scripts"))
from validate_publish import validate  # noqa: E402

REVISION = "c" * 40
ENVIRONMENT = {
    "cpu_model": "Test CPU",
    "arch": "x86_64",
    "kernel": "Linux 6",
    "cpu_flags": "fpu avx2 hypervisor",
    "runner": "homelab-argo",
}


def full_result(target: str, *, adapter: str | None = "native") -> dict:
    lang = LANGUAGES[target]
    times = [1.25, 1.0, 1.5]
    result = {
        "Target": target,
        "Language": lang.name,
        "Version": "1.0.0",
        "Rounds": 1_000_000_000,
        "CalculatedPi": "3.1415926545880506",
        "Accuracy": 0.9999,
        "TimesPerRun": times,
        "ExitCodesPerRun": [0, 0, 0],
        "Min": "1.0s",
        "Median": "1.25s",
        "Max": "1.5s",
        "Run": lang.run,
        "Compile": lang.compile or "",
        "Environment": dict(ENVIRONMENT),
        **methodology(target, lang),
    }
    if adapter:
        result.update(measurement_metadata())
        result.update(
            provenance(
                lang=lang,
                source_files=collect_source_files(SRC, lang),
                tooling=resolved_tooling(lang),
                adapter=adapter,
                source_revision=REVISION,
                suite_run_id="suite",
                measurement_id=uuid.uuid4().hex,
            )
        )
    return result


@pytest.fixture(scope="module")
def results_template():
    return {target: full_result(target) for target in LANGUAGES}


@pytest.fixture
def suite(tmp_path, results_template):
    """A complete, valid 82-target result folder with its metadata files."""
    folder = tmp_path / "results"
    folder.mkdir()
    for target, result in results_template.items():
        (folder / f"{target}.json").write_text(json.dumps(result))
    (folder / "source-revision.txt").write_text(REVISION + "\n")
    (folder / "rounds.txt").write_text("1000000000\n")
    # Summary and run files share the folder and are not target results.
    (folder / "combined_results.json").write_text("[]")
    (folder / "run_metadata.json").write_text("{}")
    (folder / "run.json").write_text(
        json.dumps({"source_revision": REVISION, "publication_eligible": True})
    )
    return folder


def edit(folder: Path, target: str, change) -> None:
    path = folder / f"{target}.json"
    data = json.loads(path.read_text())
    change(data)
    path.write_text(json.dumps(data))


def test_the_catalog_declares_82_targets():
    assert len(LANGUAGES) == 82


def test_complete_suite_is_accepted(suite):
    validate(suite)


def test_legacy_results_without_an_adapter_need_no_source_evidence(suite):
    for target in LANGUAGES:
        (suite / f"{target}.json").write_text(json.dumps(full_result(target, adapter=None)))
    validate(suite)


def test_dagger_results_may_name_their_runner_by_identity(suite):
    for target in LANGUAGES:
        def change(data):
            data["ExecutionAdapter"] = "dagger"
            del data["Environment"]["runner"]
            data["RunnerID"] = "runner-1"

        edit(suite, target, change)
    validate(suite)


def remove(key):
    return lambda data: data.pop(key)


def setter(key, value):
    return lambda data: data.__setitem__(key, value)


MALFORMED = {
    "full-round": setter("Rounds", 10_000),
    "TimesPerRun must be a non-empty": setter("TimesPerRun", []),
    "TimesPerRun must be a non-empty list": remove("TimesPerRun"),
    "invalid .*TimesPerRun sample": setter("TimesPerRun", [1.0, float("nan"), 1.5]),
    "expected JSON number": setter("TimesPerRun", ["1.0s", "1.25s", "1.5s"]),
    "invalid .*TimesPerRun": setter("TimesPerRun", [1.0, -1.25, 1.5]),
    "2 samples, expected 3": setter("TimesPerRun", [1.0, 1.5]),
    "one code per sample": setter("ExitCodesPerRun", [0, 0]),
    "non-zero exit code": setter("ExitCodesPerRun", [0, 1, 0]),
    "Median .* does not match": setter("Median", "1.0s"),
    "Min .* does not match": setter("Min", "0.5s"),
    "Max .* does not match": setter("Max", "2.0s"),
    "invalid Leibniz result": setter("CalculatedPi", "3.0"),
    "MathMode": setter("MathMode", "made-up"),
    "Precision": setter("Precision", "f16"),
    "ExplicitSIMD": lambda data: data.__setitem__("ExplicitSIMD", not data["ExplicitSIMD"]),
    "Algorithm": setter("Algorithm", "bounded-vector-sum"),
    "missing Version": setter("Version", ""),
    "missing Run": remove("Run"),
    "missing hardware or runner": lambda data: data["Environment"].pop("runner"),
    "missing hardware or runner metadata": lambda data: data["Environment"].pop("cpu_model"),
    "missing SourceFiles": setter("SourceFiles", {}),
    "checksum mismatch": lambda data: next(iter(data["SourceFiles"].values())).update(
        content="tampered"
    ),
    "invalid source path": lambda data: data["SourceFiles"].update(
        {"src/../secret": {"content": "", "sha256": hashlib.sha256(b"").hexdigest()}}
    ),
    "SourceFile is not among": setter("SourceFile", "src/missing.c"),
    "missing MeasurementProfile": remove("MeasurementProfile"),
    "unsupported MeasurementProfile": setter("MeasurementProfile", "made-up-profile"),
    "missing OutputCapture": setter("OutputCapture", ""),
    "unexpected OutputCapture": setter("OutputCapture", "separate-run"),
    "run counts do not match": setter("WarmupRuns", 0),
    "SourceRevision does not match": setter("SourceRevision", "d" * 40),
}


@pytest.mark.parametrize("message,change", MALFORMED.items(), ids=list(MALFORMED))
def test_malformed_results_are_rejected(suite, message, change):
    edit(suite, "rust", change)
    with pytest.raises(ValueError, match=message):
        validate(suite)


def test_file_name_must_match_the_target(suite):
    (suite / "rust.json").rename(suite / "rust-renamed.json")
    with pytest.raises(ValueError, match="does not match target rust"):
        validate(suite)


def test_a_result_filed_under_another_targets_name_is_rejected(suite):
    edit(suite, "go", setter("Target", "rust"))
    with pytest.raises(ValueError, match="go.json: file name does not match target rust"):
        validate(suite)


def test_delayed_checkpoints_skip_the_current_methodology(suite):
    # A checkpoint validates against the measured revision's roster, whose
    # methodology may differ from this checkout's.
    edit(suite, "goose", setter("MathMode", "compiler-default"))
    with pytest.raises(ValueError, match="MathMode"):
        validate(suite)
    validate(suite, expected_targets=set(LANGUAGES))


def test_extra_targets_are_rejected(suite, results_template):
    extra = dict(results_template["rust"], Target="unknown")
    (suite / "unknown.json").write_text(json.dumps(extra))
    with pytest.raises(ValueError, match="Unexpected or duplicate target: unknown"):
        validate(suite)


def test_missing_targets_are_rejected(suite):
    (suite / "zig.json").unlink()
    with pytest.raises(ValueError, match="Incomplete suite; missing: zig"):
        validate(suite)


def test_mixed_source_revisions_are_rejected_without_a_revision_file(suite):
    (suite / "source-revision.txt").unlink()
    (suite / "run.json").write_text(json.dumps({"publication_eligible": True}))
    edit(suite, "rust", setter("SourceRevision", "d" * 40))
    with pytest.raises(ValueError, match="mix different source revisions"):
        validate(suite)


def test_mixed_hardware_is_rejected(suite):
    edit(suite, "rust", lambda data: data["Environment"].update(cpu_model="Other CPU"))
    with pytest.raises(ValueError, match="mix different hardware"):
        validate(suite)


@pytest.mark.parametrize("key", ["publication_eligible", "publish_eligible"])
def test_ineligible_run_records_need_an_approved_promotion(suite, key):
    (suite / "run.json").write_text(json.dumps({"source_revision": REVISION, key: False}))
    with pytest.raises(ValueError, match="ineligible"):
        validate(suite)
    validate(suite, approved_promotion=True)


def test_run_record_revision_must_match(suite):
    (suite / "run.json").write_text(json.dumps({"source_revision": "d" * 40}))
    with pytest.raises(ValueError, match="run.json source revision"):
        validate(suite)


def test_run_record_in_the_parent_of_targets_is_checked(suite):
    targets = suite.parent / "bundle" / "targets"
    targets.parent.mkdir()
    suite.rename(targets)
    (targets / "run.json").rename(targets.parent / "run.json")
    validate(targets)
    (targets.parent / "run.json").write_text(json.dumps({"publication_eligible": False}))
    with pytest.raises(ValueError, match="ineligible"):
        validate(targets)


def test_full_suite_validates_and_publishes_with_checksums(suite, tmp_path):
    validate(suite)
    # Stand in for analyze.py, which needs the report dependencies.
    rows = ["name,target,version,median,min,max,accuracy"] + [
        f"{lang.name.replace(',', ' ')},{target},1.0.0,1250.0,1000.0,1500.0,0.9999"
        for target, lang in LANGUAGES.items()
    ]
    (suite / "combined_results.csv").write_text("\n".join(rows) + "\n")
    (suite / "combined_results.png").write_bytes(b"\x89PNG\r\n\x1a\n")
    (suite / "run_metadata.json").write_text(json.dumps({"execution": {"elapsed_seconds": 3725}}))
    readme = tmp_path / "README.md"
    readme.write_text("Intro\n<!-- latest-run:start -->old<!-- latest-run:end -->\nOutro\n")
    docs = tmp_path / "docs"
    subprocess.run(
        [sys.executable, str(ROOT / "publish.py"), "--results", str(suite), "--docs", str(docs)],
        check=True,
        capture_output=True,
    )
    manifest = json.loads((docs / "history" / "manifest.json").read_text())
    run_id = manifest["runs"][0]["id"]
    assert manifest["runs"][0]["languages"] == 82
    expected = sorted([f"{t}.json" for t in LANGUAGES] + ["rounds.txt", "source-revision.txt"])
    for folder in (run_id, "latest"):
        raw = docs / "history" / folder / "raw"
        lines = (raw / "SHA256SUMS").read_text().splitlines()
        assert [line.split("  ", 1)[1] for line in lines] == expected
        for line in lines:
            digest, name = line.split("  ", 1)
            assert hashlib.sha256((raw / name).read_bytes()).hexdigest() == digest
        assert (docs / "history" / folder / "run.json").exists()
    text = readme.read_text()
    assert text.startswith("Intro\n<!-- latest-run:start -->\n**") and text.endswith("Outro\n")
    assert "· 82 implementations · 1 billion terms per execution**" in text
    assert "We timed each program three times on one x86-64 virtual machine (Test CPU)." in text
    assert f"(https://speed-comparison.nheer.io/runs/{run_id}/)" in text
    assert "explain the 1h 2m 5s spent on the whole workflow." in text
    assert "[Why a billion terms?]" in text


def icon_tables() -> tuple[dict, dict]:
    """Read analyze.py's icon tables without importing its plotting stack."""
    import ast

    tables = {}
    for node in ast.parse((ROOT / "analyze.py").read_text()).body:
        if isinstance(node, ast.Assign) and isinstance(node.targets[0], ast.Name):
            if node.targets[0].id in ("ICON_MAP", "TARGET_ICON_ALIASES"):
                tables[node.targets[0].id] = ast.literal_eval(node.value)
    return tables["ICON_MAP"], tables["TARGET_ICON_ALIASES"]


def test_every_target_with_an_icon_gets_it_on_the_chart():
    icon_map, aliases = icon_tables()
    icons = {path.stem for path in (ROOT / "icons").glob("*.png")}
    missing = {}
    for target, lang in LANGUAGES.items():
        base = target.split("-")[0]
        # The website's rule (site/src/lib/results.mjs iconName).
        available = aliases.get(base, base)
        if available not in icons:
            continue
        # The chart maps display names, so CSV-only reports still get icons.
        if icon_map.get(lang.name) != available:
            missing[lang.name] = available
    assert missing == {}


def test_icon_table_values_exist():
    icon_map, aliases = icon_tables()
    icons = {path.stem for path in (ROOT / "icons").glob("*.png")}
    assert set(icon_map.values()) <= icons
    assert set(aliases.values()) <= icons

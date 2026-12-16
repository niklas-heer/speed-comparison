import json
import math
from pathlib import Path
import subprocess
import sys

import pytest

from languages import LANGUAGES, Language
from result_metadata import enrich_result, methodology
from update_versions import apply_updates
import check_versions


@pytest.mark.parametrize("version", ["", "latest", "*", ">=1.2", "1.2;echo bad"])
def test_unpinned_package_rejected(version):
    with pytest.raises(ValueError):
        Language(name="Example", file="leibniz.c", run="./leibniz", nixpkgs=(f"gcc@{version}",))


@pytest.mark.parametrize("value", ["nan", "inf", "-inf", "0", "4"])
def test_invalid_results_cannot_be_published(value):
    with pytest.raises(ValueError):
        enrich_result({"CalculatedPi": value}, "rust", LANGUAGES["rust"], 10000)


def test_optimized_results_record_methodology_and_rounds():
    result = {"CalculatedPi": str(math.pi - 0.0001)}
    enrich_result(result, "zig-simd", LANGUAGES["zig-simd"], 10000)
    assert result["MathMode"] == "relaxed"
    assert result["ExplicitSIMD"] is True
    assert result["Rounds"] == 10000
    assert methodology("rust", LANGUAGES["rust"])["MathMode"] == "compiler-default"


@pytest.mark.parametrize("rounds", [1, 2, 7, 8, 10_000])
def test_cpython_paired_terms_preserves_the_partial_sum(tmp_path, rounds):
    lang = LANGUAGES["cpython-paired-terms"]
    source = Path(__file__).resolve().parents[1] / "src" / lang.file
    (tmp_path / "rounds.txt").write_text(f"{rounds}\n")
    output = subprocess.check_output([sys.executable, source], cwd=tmp_path, text=True)
    expected = 4 * math.fsum((-1 if i % 2 else 1) / (2 * i + 1) for i in range(rounds + 2))
    assert float(output) == pytest.approx(expected, abs=1e-15)


def test_cpython_variants_share_runtime_but_report_distinct_algorithms():
    paired = LANGUAGES["cpython-paired-terms"]
    baseline = LANGUAGES["python"]
    assert paired.nixpkgs == baseline.nixpkgs
    assert methodology("python", baseline)["Algorithm"] == "leibniz-series"
    assert methodology("cpython-paired-terms", paired) == {
        "Algorithm": "paired-terms",
        "MathMode": "compiler-default",
        "ExplicitSIMD": False,
    }


def test_flake_revisions_are_not_compiler_versions(monkeypatch):
    monkeypatch.setattr(
        check_versions, "get_nixhub_versions", lambda *a, **k: pytest.fail("no lookup")
    )
    info = check_versions.check_language_version("haxe", LANGUAGES["haxe"])
    assert info.package_type == "flake"
    assert not info.update_available


def test_version_checker_sorts_release_numbers(monkeypatch):
    monkeypatch.setattr(check_versions, "get_nixhub_versions", lambda *a, **k: ["1.9.0", "1.100.0"])
    info = check_versions.check_language_version("rust", LANGUAGES["rust"])
    assert info.latest == "1.100.0"
    assert info.update_available


@pytest.mark.parametrize("version", ["1.27rc3", "1.27-rc.3", "1.27beta1", "0.pre+date=2022-04-27"])
def test_version_checker_excludes_prereleases(version):
    assert not check_versions.is_stable_version(version)


def test_version_checker_keeps_hare_on_numbered_releases(monkeypatch):
    monkeypatch.setattr(check_versions, "get_nixhub_versions", lambda *a, **k: [
        "0.26.0.1", "0.26.0", "2024-02-08", "2023-11-27",
    ])
    lang = Language(name="Hare", file="leibniz.ha", run="./leibniz", nixpkgs=("hare@0.26.0",))
    info = check_versions.check_language_version("hare", lang)
    assert info.latest == "0.26.0.1"
    assert info.update_available
    assert not check_versions.compare_versions("0.26.0", "2024-02-08")


def test_version_checker_preserves_calendar_updates(monkeypatch):
    monkeypatch.setattr(check_versions, "get_nixhub_versions", lambda *a, **k: ["2025-11", "2026-07a"])
    lang = Language(name="Odin", file="leibniz.odin", run="./leibniz", nixpkgs=("odin@2025-11",))
    info = check_versions.check_language_version("odin", lang)
    assert info.latest == "2026-07a"
    assert info.update_available


def test_updates_cover_variants_without_rewriting_shell_commands():
    source = 'a = ("rustc@1.92.0",)\nb = ("rustc@1.92.0",)\ncommand = "echo rustc@1.92.0"\n'
    report = [
        {
            "package_type": "devbox",
            "package": "rustc",
            "current": "1.92.0",
            "latest": "1.93.0",
            "update_available": True,
        }
    ]
    updated, count = apply_updates(source, report)
    assert count == 2
    assert updated.count('"rustc@1.93.0"') == 2
    assert 'command = "echo rustc@1.92.0"' in updated


def test_version_cli_imports_without_removed_constant():
    script = Path(__file__).with_name("check_versions.py")
    subprocess.run([sys.executable, str(script), "--help"], check=True, capture_output=True)


def test_new_and_recently_merged_targets_are_available():
    assert {
        "hare",
        "zig-simd",
        "rust-simd",
        "rust-fastmath",
        "octave",
        "octave-vectorised",
        "cpython-numba",
        "sbcl-simd",
        "chezscheme",
        "janet",
    } <= LANGUAGES.keys()


def test_publication_rejects_a_quick_subset(tmp_path):
    sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "scripts"))
    from validate_publish import validate

    result = {"Target": "rust", "Rounds": 10000}
    (tmp_path / "rust.json").write_text(json.dumps(result))
    with pytest.raises(ValueError, match="full-round"):
        validate(tmp_path)


@pytest.mark.parametrize("operation", ["add", "remove"])
def test_publication_rejects_runtime_roster_changes(tmp_path, monkeypatch, operation):
    sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "scripts"))
    from validate_publish import validate

    if operation == "add":
        monkeypatch.setitem(LANGUAGES, "extra-target", LANGUAGES["rust"])
    else:
        monkeypatch.delitem(LANGUAGES, "rust")
    with pytest.raises(ValueError, match="LANGUAGES literal"):
        validate(tmp_path)


def test_publication_rejects_missing_targets(tmp_path):
    sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "scripts"))
    from validate_publish import validate

    with pytest.raises(ValueError, match="Incomplete suite"):
        validate(tmp_path)


def test_publication_accepts_complete_suite_and_rejects_mixed_hardware(tmp_path):
    sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "scripts"))
    from validate_publish import validate

    for target in LANGUAGES:
        result = {
            "Target": target,
            "Rounds": 1000000000,
            "CalculatedPi": str(math.pi),
            "Min": "1s",
            "Median": "2s",
            "Max": "3s",
            "Environment": {"cpu_model": "Test CPU", "arch": "x86_64", "runner": "homelab-argo"},
        }
        (tmp_path / f"{target}.json").write_text(json.dumps(result))
    validate(tmp_path)
    path = tmp_path / "rust.json"
    result = json.loads(path.read_text())
    result["Environment"]["cpu_model"] = "Different CPU"
    path.write_text(json.dumps(result))
    with pytest.raises(ValueError, match="mix different hardware"):
        validate(tmp_path)


def test_argo_rejects_publishing_unreviewed_or_partial_input():
    sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "scripts"))
    from argo_bench import workflow

    with pytest.raises(ValueError, match="Publishing requires"):
        workflow("master", "rust", 1000000000, publish=True)
    with pytest.raises(ValueError, match="Publishing requires"):
        workflow("codex/review", "all", 1000000000, publish=True)
    assert workflow("master", "all", 1000000000, publish=True)


@pytest.mark.parametrize("revision", ["master", "nixos-24.05", "latest", "abc123"])
def test_moving_flake_references_are_rejected(revision):
    with pytest.raises(ValueError, match="immutable"):
        Language(
            name="Test",
            file="leibniz.c",
            run="./leibniz",
            nix_flakes=(f"github:NixOS/nixpkgs/{revision}#gcc",),
        )

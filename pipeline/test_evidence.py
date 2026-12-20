"""Both adapters must record the same provenance for a measurement."""

from __future__ import annotations

import hashlib
import json
from pathlib import Path
import shlex

import pytest

import native
from evidence import (
    collect_source_files,
    declared_source_paths,
    parse_environment,
    provenance,
    resolved_tooling,
    source_entry,
)
from languages import HYPERFINE_VERSION, LANGUAGES, MICROPYTHON_VERSION, get_tool_packages
from measurement import measurement_command

SRC = Path(__file__).resolve().parents[1] / "src"
# Fields the publication validator and website read from every modern result.
PROVENANCE_FIELDS = {
    "SourceFile",
    "SourceFiles",
    "SourceRevision",
    "SuiteRunID",
    "MeasurementID",
    "ExecutionAdapter",
    "NixSetup",
    "Tooling",
    "Environment",
    "MeasurementProfile",
    "WarmupRuns",
    "MeasuredRuns",
    "OutputCapture",
    "MathMode",
    "ExplicitSIMD",
    "Algorithm",
    "Precision",
}


def test_every_target_records_utf8_sources_with_valid_digests():
    for target, lang in LANGUAGES.items():
        files = collect_source_files(SRC, lang)
        assert f"src/{lang.file}" in files, target
        for name, entry in files.items():
            assert name.startswith("src/")
            assert hashlib.sha256(entry["content"].encode()).hexdigest() == entry["sha256"]


def test_directory_targets_and_extra_files_are_included():
    fs = collect_source_files(SRC, LANGUAGES["fsharp"])
    assert set(fs) == {"src/fs/Program.fs", "src/fs/leibniz.fsproj"}
    julia = collect_source_files(SRC, LANGUAGES["julia"])
    assert set(julia) == {"src/julia/Project.toml", "src/julia/src/LeibnizApp.jl"}
    swift = collect_source_files(SRC, LANGUAGES["swift-relaxed"])
    assert set(swift) == {"src/leibniz-relaxed.swift", "src/relaxed.h"}


def test_dagger_glob_listing_selects_the_same_paths():
    lang = LANGUAGES["fsharp"]
    # Dagger's glob lists directories with a trailing slash.
    tree = ["fs/", "fs/Program.fs", "fs/leibniz.fsproj", "fs-simd/Program.fs"]
    assert declared_source_paths(lang, tree) == ["fs/Program.fs", "fs/leibniz.fsproj"]
    native_paths = [name.removeprefix("src/") for name in collect_source_files(SRC, lang)]
    assert declared_source_paths(lang, tree) == native_paths


def test_source_bytes_are_preserved(tmp_path):
    (tmp_path / "leibniz.c").write_bytes(b"int main(){}\r\n// \xc3\xa9\n")
    files = collect_source_files(tmp_path, LANGUAGES["c"])
    entry = files["src/leibniz.c"]
    assert entry["content"] == "int main(){}\r\n// \u00e9\n"
    assert entry == source_entry(entry["content"])
    assert entry["sha256"] == hashlib.sha256((tmp_path / "leibniz.c").read_bytes()).hexdigest()


def test_tool_packages_follow_resolved_versions_and_target_pins():
    c, micro = LANGUAGES["c"], LANGUAGES["micropython"]
    assert get_tool_packages(c) == [f"hyperfine@{HYPERFINE_VERSION}", f"micropython@{MICROPYTHON_VERSION}"]
    assert get_tool_packages(c, hyperfine_version="9.9.9", micropython_version="8.8.8") == [
        "hyperfine@9.9.9",
        "micropython@8.8.8",
    ]
    # MicroPython's own pin wins; never install two micropython versions.
    assert get_tool_packages(micro, micropython_version="8.8.8") == [f"hyperfine@{HYPERFINE_VERSION}"]
    tooling = {"devbox_image": "image", "hyperfine": "9.9.9", "micropython": "8.8.8"}
    assert resolved_tooling(micro, tooling)["micropython"] == micro.nixpkgs[0].split("@")[1]
    assert resolved_tooling(c, tooling) == tooling


class FakeContainer:
    """Record the Dagger calls that build a local Devbox container."""

    def __init__(self):
        self.calls = []

    def __getattr__(self, name):
        def call(*args, **kwargs):
            self.calls.append((name, args, kwargs))
            return self

        return call


class FakeClient:
    def __init__(self):
        self.box = FakeContainer()

    def container(self):
        return self.box


@pytest.mark.parametrize("target", ["micropython", "c"])
def test_dagger_local_build_installs_the_same_tool_packages(target):
    benchmark = pytest.importorskip("benchmark")
    import asyncio

    client = FakeClient()
    tooling = {"devbox_image": "image", "hyperfine": "1.18.0", "micropython": "1.24.1"}
    lang = LANGUAGES[target]
    asyncio.run(benchmark.build_local_devbox_container(client, lang, tooling))
    commands = [args[0] for name, args, _ in client.box.calls if name == "with_exec"]
    added = next(c[-1] for c in commands if "devbox add" in c[-1])
    expected = [*lang.nixpkgs, *get_tool_packages(lang, hyperfine_version="1.18.0",
                                                  micropython_version="1.24.1")]
    assert added == "devbox add " + " ".join(expected)
    assert sum(package.startswith("micropython@") for package in expected) == 1


def test_environment_parser_keeps_values_with_equals_signs():
    parsed = parse_environment("cpu_model=Test CPU\nprocess_limits=a=1;b=2\nnoise\n")
    assert parsed == {"cpu_model": "Test CPU", "process_limits": "a=1;b=2"}


def test_environment_command_observes_limits_on_this_machine():
    environment = native.observe_environment()
    for key in ("cpu_model", "arch", "kernel", "cpu_threads", "runner", "process_limits"):
        assert environment.get(key), key
    assert {"cpu_max", "memory_max", "pids_max", "cpuset_cpus_effective"} <= environment.keys()


def fake_native(monkeypatch, tmp_path):
    """Run native.run without Devbox: answer each command it would execute."""
    scripts = []

    def execute(command, cwd, *, capture=False):
        if command[:2] == ["sh", "-c"]:
            return "cpu_model=Test CPU\narch=x86_64\nkernel=Linux 6\ncpu_max=max\nmemory_max=1\n"
        if command[:2] != ["devbox", "run"]:
            return ""
        script = Path(command[-1]).read_text()
        scripts.append(script)
        if "scmeta.py" in script:
            (cwd / "result.json").write_text(json.dumps({
                "Language": "C (gcc)", "Target": "c", "Version": "14.2.0",
                "CalculatedPi": "3.1415826535897198", "TimesPerRun": [1.0, 1.1, 1.2],
                "ExitCodesPerRun": [0, 0, 0], "Min": "1.0s", "Median": "1.1s", "Max": "1.2s",
            }))
        return "gcc 14.2.0" if capture else ""

    monkeypatch.setattr(native, "execute", execute)
    monkeypatch.setattr(native.os, "environ", dict(native.os.environ))
    return scripts


def test_native_records_the_same_provenance_as_the_dagger_adapter(monkeypatch, tmp_path):
    scripts = fake_native(monkeypatch, tmp_path)
    output = tmp_path / "out"
    native.run(
        "c", SRC, tmp_path / "app", output, 100_000,
        source_revision="a" * 40, suite_run_id="suite-1",
    )
    result = json.loads((output / "c.json").read_text())
    assert PROVENANCE_FIELDS <= result.keys()
    lang = LANGUAGES["c"]
    assert result["ExecutionAdapter"] == "native"
    assert result["SourceRevision"] == "a" * 40
    assert result["SuiteRunID"] == "suite-1"
    assert len(result["MeasurementID"]) == 32
    assert result["SourceFiles"] == collect_source_files(SRC, lang)
    assert result["Tooling"] == resolved_tooling(lang)
    assert result["NixSetup"] == ""
    assert result["Environment"]["runner"] == native.RUNNER
    assert result["Environment"]["memory_max"] == "1"
    # Same command, same output handling as benchmark.py.
    assert any(script.endswith(measurement_command(lang.run) + "\n") for script in scripts)
    assert not any("--show-output" in script for script in scripts)
    # The keys match what benchmark.py writes through the shared helper.
    shared = provenance(
        lang=lang, source_files={}, tooling={}, adapter="dagger",
        source_revision=None, suite_run_id=None, measurement_id="x",
    )
    assert shared.keys() <= result.keys()


def test_native_without_revision_records_null_not_empty(monkeypatch, tmp_path):
    fake_native(monkeypatch, tmp_path)
    native.run("c", SRC, tmp_path / "app", tmp_path / "out", 100)
    result = json.loads((tmp_path / "out" / "c.json").read_text())
    assert result["SourceRevision"] is None
    assert result["SuiteRunID"] is None


def test_native_cli_reads_revision_and_suite_from_the_environment(monkeypatch, tmp_path):
    seen = {}
    monkeypatch.setattr(native, "run", lambda *args, **kwargs: seen.update(kwargs))
    monkeypatch.setenv("SOURCE_REVISION", "b" * 40)
    monkeypatch.setenv("SUITE_RUN_ID", "env-suite")
    monkeypatch.setattr("sys.argv", ["native.py", "c", "--rounds", "10"])
    native.main()
    assert seen == {"source_revision": "b" * 40, "suite_run_id": "env-suite"}
    monkeypatch.setattr(
        "sys.argv",
        ["native.py", "c", *shlex.split("--revision cli --suite-run-id cli-suite")],
    )
    native.main()
    assert seen == {"source_revision": "cli", "suite_run_id": "cli-suite"}


def test_wasi_sdk_download_is_checksum_verified():
    setup = LANGUAGES["wasm"].nix_setup
    assert "sha256sum -c -" in setup
    from languages import WASI_SDK_ARCHIVE, WASI_SDK_SHA256

    assert len(WASI_SDK_SHA256) == 64
    assert setup.index("sha256sum") < setup.index(f"tar -xf {WASI_SDK_ARCHIVE}")

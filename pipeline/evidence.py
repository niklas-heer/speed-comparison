"""Provenance fields shared by the native (Argo) and Dagger adapters.

Both adapters must describe a measurement the same way, so the publication
validator and the website can treat their results alike. This module owns:

- which source files a target declares, and their pre-compilation digests;
- the shell command that observes hardware, cgroup and process limits;
- the measurement tools a target actually ran with;
- the per-target provenance fields written into each result.
"""

from __future__ import annotations

import hashlib
import os
import platform
from collections.abc import Iterable, Mapping
from pathlib import Path

from languages import (
    HYPERFINE_VERSION,
    MICROPYTHON_VERSION,
    Language,
    get_devbox_image,
)

# Observe the machine from inside the measured container. cgroup files and
# `ulimit` show the limits the benchmark process actually ran under.
ENVIRONMENT_COMMAND = (
    "cpu_model=$(awk -F': ' '/model name/{print $2; exit}' /proc/cpuinfo); "
    "cpu_flags=$(awk -F': ' '/flags/{print $2; exit}' /proc/cpuinfo); "
    "cpu_cores=$(awk -F': ' '/cpu cores/{print $2; exit}' /proc/cpuinfo); "
    "cpu_threads=$(grep -c '^processor' /proc/cpuinfo 2>/dev/null || nproc); "
    "arch=$(uname -m); "
    "kernel=$(uname -sr); "
    'os_release=$(awk -F= \'/^PRETTY_NAME=/{gsub(/"/,"",$2); '
    "print $2; exit}' /etc/os-release); "
    "libc=$(getconf GNU_LIBC_VERSION 2>/dev/null || ldd --version 2>&1 | head -n1); "
    'echo "cpu_model=$cpu_model"; '
    'echo "cpu_cores=$cpu_cores"; '
    'echo "cpu_threads=$cpu_threads"; '
    'echo "cpu_flags=$cpu_flags"; '
    'echo "arch=$arch"; '
    'echo "kernel=$kernel"; '
    'echo "os_release=$os_release"; '
    'echo "libc=$libc"; '
    "for field in cpu.max memory.max pids.max cpuset.cpus.effective; do "
    'key=$(echo "$field" | tr . _); '
    'value=$(cat "/sys/fs/cgroup/$field" 2>/dev/null || true); '
    'echo "$key=$value"; done; '
    "echo \"process_limits=$(ulimit -a 2>/dev/null | tr '\\n' ';')\""
)


def parse_environment(output: str) -> dict[str, str]:
    """Parse ENVIRONMENT_COMMAND's `key=value` lines."""
    info: dict[str, str] = {}
    for line in output.splitlines():
        if "=" not in line:
            continue
        key, value = line.split("=", 1)
        info[key.strip()] = value.strip()
    return info


def fallback_environment() -> dict[str, str]:
    """Fill the hardware fields the shell collector could not observe."""
    cpuinfo = Path("/proc/cpuinfo")
    lines = cpuinfo.read_text().splitlines() if cpuinfo.exists() else []
    cpu: dict[str, str] = {}
    for line in lines:
        if ":" in line:
            key, value = line.split(":", 1)
            cpu.setdefault(key.strip(), value.strip())
    return {
        "cpu_model": cpu.get("model name", ""),
        "cpu_flags": cpu.get("flags", ""),
        "cpu_threads": str(os.cpu_count() or ""),
        "arch": platform.machine(),
        "kernel": f"{platform.system()} {platform.release()}".strip(),
    }


def complete_environment(observed: Mapping[str, str], *, runner: str | None = None) -> dict:
    """Merge observed values over fallbacks and record the runner, if known."""
    environment = {key: value for key, value in fallback_environment().items() if value}
    for key, value in observed.items():
        # Keep empty observations (such as an absent cgroup limit), as Dagger does.
        if value or key not in environment:
            environment[key] = value
    if runner:
        environment["runner"] = runner
    return environment


def declared_source_paths(lang: Language, tree: Iterable[str] = ()) -> list[str]:
    """Return the target's source paths relative to `src/`, sorted.

    `tree` lists files below the target's source directory, when its source is
    a directory (for example `fs/Program.fs` brings all of `fs/`).
    """
    paths = {lang.file, *lang.extra_files}
    if "/" in lang.file:
        prefix = lang.file.split("/")[0] + "/"
        paths.update(path for path in tree if path.startswith(prefix) and not path.endswith("/"))
    return sorted(paths)


def source_entry(content: str) -> dict[str, str]:
    """Record one UTF-8 source file with the digest the website re-checks."""
    return {"content": content, "sha256": hashlib.sha256(content.encode("utf-8")).hexdigest()}


def collect_source_files(source: Path, lang: Language) -> dict[str, dict[str, str]]:
    """Read a target's declared sources from a local `src/` directory.

    Read bytes, not text, so line endings and digests match the file exactly.
    """
    tree: list[str] = []
    if "/" in lang.file:
        directory = source / lang.file.split("/")[0]
        tree = [path.relative_to(source).as_posix() for path in directory.rglob("*") if path.is_file()]
    return {
        f"src/{name}": source_entry((source / name).read_bytes().decode("utf-8"))
        for name in declared_source_paths(lang, tree)
    }


def default_tooling() -> dict[str, str]:
    return {
        "devbox_image": get_devbox_image(),
        "hyperfine": HYPERFINE_VERSION,
        "micropython": MICROPYTHON_VERSION,
    }


def resolved_tooling(lang: Language, tooling: Mapping[str, str] | None = None) -> dict[str, str]:
    """Return the measurement tools a target actually installs.

    A target that pins one of the tools itself (MicroPython does) keeps its own
    pin, so the record shows the version that ran scmeta.
    """
    resolved = dict(tooling or default_tooling())
    for package in lang.nixpkgs:
        name, version = package.split("@", 1)
        if name in ("hyperfine", "micropython"):
            resolved[name] = version
    return resolved


def provenance(
    *,
    lang: Language,
    source_files: Mapping[str, Mapping[str, str]],
    tooling: Mapping[str, str],
    adapter: str,
    source_revision: str | None,
    suite_run_id: str | None,
    measurement_id: str,
) -> dict:
    """Return the provenance fields both adapters write for one measurement."""
    return {
        "SourceFile": f"src/{lang.file}",
        "SourceFiles": dict(source_files),
        "SourceRevision": source_revision or None,
        "SuiteRunID": suite_run_id or None,
        "MeasurementID": measurement_id,
        "ExecutionAdapter": adapter,
        "NixSetup": lang.nix_setup or "",
        "Tooling": dict(tooling),
    }

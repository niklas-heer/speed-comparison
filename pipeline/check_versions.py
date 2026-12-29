#!/usr/bin/env python3
"""
Check for available package version updates in nixpkgs.

This script queries the Devbox catalog JSON API to find newer versions of packages
used in languages.py. It handles:
- Devbox packages (nixpkgs with @version syntax)
- Nix flake packages (pinned to immutable commits)
- Toolchains pinned to a GitHub release asset (GITHUB_RELEASES), compared with
  the project's newest stable release on GitHub

Usage:
    python check_versions.py              # Check all packages
    python check_versions.py rust go      # Check specific languages
    python check_versions.py --json       # Output as JSON
"""

from __future__ import annotations

import argparse
import json
import os
import re
import sys
from dataclasses import dataclass
from functools import cache
from urllib.error import HTTPError, URLError
from urllib.parse import quote
from urllib.request import Request, urlopen

from languages import GITHUB_RELEASES, LANGUAGES, VERSION_HOLDS, GitHubRelease, Language


@dataclass
class VersionInfo:
    """Version comparison result."""

    language: str
    package: str
    current: str
    latest: str | None
    update_available: bool
    package_type: str  # "devbox", "flake" or "github-release"
    hold: str | None = None
    # For a GitHub release update: the sha256 GitHub publishes for the new asset.
    sha256: str | None = None
    # For version-suffixed Nix slots (e.g. python314, dotnet-sdk_10, clang_22):
    # next stable major slot available in Devbox, requiring a manual slot switch.
    next_major: str | None = None


# Packages a target installs only to download a pinned release. Their version
# says nothing about the language, so they are not reported as its version.
DOWNLOAD_TOOLS = {"curl", "unzip"}

# A pre-release marker anywhere in a tag, such as v0.9.0-rc9_zig0.17. GitHub's
# prerelease flag is not always set for these. The group captures the marker.
UNSTABLE_TAG_REGEX = re.compile(
    r"(?:^|[-._])(alpha|beta|rc|pre|preview|dev|nightly|snapshot|canary)\d*(?=[-._+]|$)",
    re.IGNORECASE,
)


# Patterns that indicate unstable/preview versions
UNSTABLE_PATTERNS = [
    r"alpha",
    r"beta",
    r"preview",
    r"rc\d*",  # rc, rc1, rc2, etc.
    r"dev",
    r"nightly",
    r"snapshot",
    r"pre",
    r"canary",
    r"insider",
    r"unstable",
    r"experimental",
    r"test",
    r"next",  # e.g., "next" channel releases
]

# Compiled regex for efficiency
UNSTABLE_REGEX = re.compile(
    r"[-._](" + "|".join(UNSTABLE_PATTERNS) + r")[-._\d]*(?:\+.*)?$",
    re.IGNORECASE,
)


def is_stable_version(version: str) -> bool:
    """Check if a version string represents a stable release.

    Filters out:
    - Alpha/beta/preview/RC versions
    - Dev/nightly builds
    - Versions with unstable suffixes

    Args:
        version: Version string to check

    Returns:
        True if the version appears to be stable.
    """
    # Check for unstable patterns
    if UNSTABLE_REGEX.search(version):
        return False

    # Also check for common patterns without separators
    lower = version.lower()
    for pattern in ["alpha", "beta", "preview", "nightly", "dev", "canary"]:
        if pattern in lower:
            return False
    if re.search(r"\d(?:rc\d*|[ab]\d+)$", lower):
        return False

    return True


@cache
def get_nixhub_versions(
    package: str, stable_only: bool = True, *, quiet_404: bool = False
) -> list[str]:
    """Query the public Devbox catalog for available package versions.

    Args:
        package: Package name (without version, e.g., "rustc", "go")
        stable_only: If True, filter out preview/unstable versions
        quiet_404: If True, return [] without logging stderr on HTTP 404

    Returns:
        List of available version strings, newest first.
    """
    url = f"https://search.devbox.sh/v2/pkg?name={quote(package)}"

    try:
        request = Request(
            url,
            headers={
                "Accept": "application/json",
                "User-Agent": "speed-comparison-version-checker/1.0",
            },
        )
        with urlopen(request, timeout=30) as response:
            data = json.load(response)
            if not isinstance(data, dict) or not isinstance(data.get("releases"), list):
                raise ValueError("missing releases list in Devbox v2 response")
            versions = [
                r["version"]
                for r in data["releases"]
                if isinstance(r, dict) and r.get("version")
            ]

            # Filter out unstable versions if requested
            if stable_only:
                versions = [v for v in versions if is_stable_version(v)]

            return versions

    except HTTPError as e:
        if quiet_404 and e.code == 404:
            return []
        print(f"Version lookup failed for {package}: {e}", file=sys.stderr)
        return []
    except (URLError, ValueError, KeyError) as e:
        print(f"Version lookup failed for {package}: {e}", file=sys.stderr)
        return []


def parse_version(version: str) -> tuple:
    """Parse version string into comparable tuple.

    Handles various formats:
    - "1.23.4" -> (1, 23, 4)
    - "2025-11" -> (2025, 11)
    - "nixos-24.11" -> (24, 11)
    """
    # Extract numeric parts
    numbers = re.findall(r"\d+", version)
    return tuple(int(n) for n in numbers) if numbers else (0,)


def compare_versions(current: str, latest: str) -> bool:
    """Check if latest version is newer than current.

    Returns:
        True if latest > current
    """
    # Date snapshots and numbered releases cannot be ordered numerically.
    # For example, Hare 2024-02-08 predates its 0.26.0 release.
    if is_date_version(current) != is_date_version(latest):
        return False
    current_tuple = parse_version(current)
    latest_tuple = parse_version(latest)
    return latest_tuple > current_tuple


def is_date_version(version: str) -> bool:
    """Recognize calendar versions, including Odin's YYYY-MM suffixes."""
    return bool(re.match(r"^\d{4}-\d{2}(?:-|[a-z]|$)", version))


def next_major_slot_candidates(package: str, current: str = "") -> tuple[str, ...]:
    """Return candidate next-major Nix package names for version-suffixed slots."""
    for pattern in (
        r"^(python3)(\d+)$",
        r"^(dotnet-sdk_)(\d+)$",
        r"^(erlang_)(\d+)$",
        r"^(clang_)(\d+)$",
        r"^(lua5_)(\d+)$",
        r"^(jdk)(\d+)$",
    ):
        match = re.match(pattern, package)
        if match:
            prefix, num = match.groups()
            return (f"{prefix}{int(num) + 1}",)
    ghc_match = re.match(r"^(haskell\.compiler\.ghc9)(\d+)$", package)
    if ghc_match:
        prefix, minor = ghc_match.groups()
        n = int(minor)
        # GHC ships even-numbered minor lines (9.12, 9.14, 9.16); probe both +1 and +2.
        return (f"{prefix}{n + 1}", f"{prefix}{n + 2}")
    if package == "jdk" and current:
        major = parse_version(current)[0]
        if major >= 21:
            return (f"jdk{major + 1}",)
    return ()


def find_next_major_slot(
    package: str, current: str, stable_only: bool = True
) -> str | None:
    """Check whether a newer major Nix package slot has a stable release."""
    best: tuple[tuple[int, ...], str, str] | None = None
    for candidate in next_major_slot_candidates(package, current):
        versions = get_nixhub_versions(candidate, stable_only=stable_only, quiet_404=True)
        versions = [v for v in versions if is_date_version(v) == is_date_version(current)]
        if not versions:
            continue
        newest = max(versions, key=parse_version)
        if compare_versions(current, newest):
            parsed = parse_version(newest)
            if best is None or parsed > best[0]:
                best = (parsed, candidate, newest)
    return f"{best[1]}@{best[2]}" if best else None


def check_language_version(target: str, lang: Language, stable_only: bool = True) -> VersionInfo:
    """Check if a language has updates available.

    Args:
        target: Target name (e.g., "rust")
        lang: Language configuration
        stable_only: If True, only consider stable versions

    Returns:
        VersionInfo with comparison results.
    """
    package = lang.primary_package
    current = lang.primary_version
    # Some targets add a flake to a Devbox compiler. The compiler is still the
    # primary package, so check it against the Devbox catalog.
    package_type = "devbox" if lang.nixpkgs else "flake"

    # A flake revision is not a compiler version. Never compare its digits
    # with a release number or automatically replace it with one.
    if package_type == "flake":
        return VersionInfo(target, package, current, None, False, package_type)

    # Get available versions from the Devbox catalog
    versions = get_nixhub_versions(package, stable_only=stable_only)

    versions = [v for v in versions if is_date_version(v) == is_date_version(current)]
    latest = max(versions, key=parse_version) if versions else None

    # Determine if update is available
    update_available = False
    if latest and current:
        update_available = compare_versions(current, latest)

    hold = VERSION_HOLDS.get(f"{package}@{current}")
    if hold is not None:
        update_available = False

    next_major = find_next_major_slot(package, current, stable_only=stable_only)

    return VersionInfo(
        language=target,
        package=package,
        current=current,
        latest=latest,
        update_available=update_available,
        package_type=package_type,
        hold=hold,
        next_major=next_major,
    )


@cache
def get_github_releases(repo: str) -> tuple[dict, ...]:
    """Return the repository's recent published releases, newest first.

    Each entry has the tag, the prerelease flag and a map from asset name to
    the sha256 GitHub records for it. Set GITHUB_TOKEN to avoid the
    unauthenticated rate limit.
    """
    url = f"https://api.github.com/repos/{repo}/releases?per_page=30"
    headers = {
        "Accept": "application/vnd.github+json",
        "User-Agent": "speed-comparison-version-checker/1.0",
    }
    token = os.environ.get("GITHUB_TOKEN")
    if token:
        headers["Authorization"] = f"Bearer {token}"
    try:
        with urlopen(Request(url, headers=headers), timeout=30) as response:
            data = json.load(response)
    except (URLError, HTTPError, ValueError) as e:
        print(f"Release lookup failed for {repo}: {e}", file=sys.stderr)
        return ()
    releases = []
    for release in data:
        if release.get("draft"):
            continue
        assets = {}
        for asset in release.get("assets", []):
            digest = asset.get("digest") or ""
            if digest.startswith("sha256:"):
                assets[asset["name"]] = digest.removeprefix("sha256:")
        releases.append({
            "tag": release["tag_name"],
            "prerelease": bool(release.get("prerelease")),
            "assets": assets,
        })
    return tuple(releases)


def is_stable_tag(tag: str, allow_beta: bool = False) -> bool:
    """Check a release tag for pre-release markers, optionally accepting "beta"."""
    markers = {marker.lower() for marker in UNSTABLE_TAG_REGEX.findall(tag)}
    if allow_beta:
        markers.discard("beta")
    return not markers


def check_github_release(
    target: str, release: GitHubRelease, stable_only: bool = True
) -> VersionInfo:
    """Compare a pinned release with the newest release that ships the same asset.

    A release counts only if it has the asset the target downloads, with a
    sha256 digest, so an update can be pinned without downloading it. Beta tags
    count only for a release that sets `allow_beta`.
    """
    candidates = {}
    for entry in get_github_releases(release.repo):
        tag = entry["tag"]
        if stable_only and (entry["prerelease"] or not is_stable_tag(tag, release.allow_beta)):
            continue
        sha256 = entry["assets"].get(release.asset_for(tag))
        if sha256 and re.fullmatch(r"[0-9a-f]{64}", sha256):
            candidates[tag] = sha256
    latest = max(candidates, key=parse_version) if candidates else None
    update_available = bool(latest) and compare_versions(release.tag, latest)
    return VersionInfo(
        language=target,
        package=release.repo,
        current=release.tag,
        latest=latest,
        update_available=update_available,
        package_type="github-release",
        sha256=candidates[latest] if update_available else None,
    )


def check_all_versions(
    targets: list[str] | None = None, stable_only: bool = True
) -> list[VersionInfo]:
    """Check versions for all or specified languages.

    Args:
        targets: Optional list of language targets to check.
                 If None, checks all languages.
        stable_only: If True, only consider stable versions

    Returns:
        List of VersionInfo results.
    """
    if targets:
        languages = {t: LANGUAGES[t] for t in targets if t in LANGUAGES}
    else:
        languages = LANGUAGES

    results = []
    for target, lang in languages.items():
        release = GITHUB_RELEASES.get(target)
        if release is None or lang.primary_package not in DOWNLOAD_TOOLS:
            results.append(check_language_version(target, lang, stable_only=stable_only))
        if release is not None:
            results.append(check_github_release(target, release, stable_only=stable_only))

    return results


def print_results(results: list[VersionInfo], as_json: bool = False) -> None:
    """Print version check results.

    Args:
        results: List of VersionInfo to display.
        as_json: If True, output as JSON.
    """
    if as_json:
        data = [
            {
                "language": r.language,
                "package": r.package,
                "current": r.current,
                "latest": r.latest,
                "update_available": r.update_available,
                "package_type": r.package_type,
                "hold": r.hold,
                "sha256": r.sha256,
                "next_major": r.next_major,
            }
            for r in results
        ]
        print(json.dumps(data, indent=2))
        return

    # Group by package type
    devbox_results = [r for r in results if r.package_type == "devbox"]
    flake_results = [r for r in results if r.package_type == "flake"]

    # Print Devbox packages
    if devbox_results:
        print("=== Devbox Packages ===")
        print(f"{'Language':<15} {'Package':<20} {'Current':<15} {'Latest':<15} {'Status'}")
        print("-" * 80)

        for r in devbox_results:
            if r.hold:
                print(
                    f"⏸ {r.package}@{r.current} held: {r.hold} "
                    f"(catalog latest {r.latest or 'N/A'})"
                )
                continue
            if r.update_available:
                status = "UPDATE AVAILABLE"
            elif r.next_major:
                status = f"next major: {r.next_major}"
            elif r.latest:
                status = "up to date"
            else:
                status = "(check failed)"

            print(
                f"{r.language:<15} {r.package:<20} {r.current:<15} {r.latest or 'N/A':<15} {status}"
            )

        print()

    release_results = [r for r in results if r.package_type == "github-release"]
    if release_results:
        print("=== GitHub Releases ===")
        print(f"{'Language':<15} {'Repository':<25} {'Current':<18} {'Latest':<18} {'Status'}")
        print("-" * 90)
        for r in release_results:
            if r.update_available:
                status = "UPDATE AVAILABLE"
            elif r.next_major:
                status = f"next major: {r.next_major}"
            elif r.latest:
                status = "up to date"
            else:
                status = "(check failed)"
            print(
                f"{r.language:<15} {r.package:<25} {r.current:<18} {r.latest or 'N/A':<18} {status}"
            )
        print()

    # Print Nix flake packages
    if flake_results:
        print("=== Nix Flake Packages ===")
        print(f"{'Language':<15} {'Package':<25} {'Version':<15} {'Latest':<15} {'Status'}")
        print("-" * 85)

        for r in flake_results:
            if r.hold:
                print(
                    f"⏸ {r.package}@{r.current} held: {r.hold} "
                    f"(catalog latest {r.latest or 'N/A'})"
                )
                continue
            if r.update_available:
                status = "UPDATE AVAILABLE"
            elif r.next_major:
                status = f"next major: {r.next_major}"
            elif r.latest:
                status = "up to date"
            else:
                status = "(check failed)"

            print(
                f"{r.language:<15} {r.package:<25} {r.current:<15} {r.latest or 'N/A':<15} {status}"
            )

        print()


def main() -> int:
    """Main entry point."""
    parser = argparse.ArgumentParser(description="Check for package version updates in nixpkgs")
    parser.add_argument(
        "languages",
        nargs="*",
        help="Specific languages to check (default: all)",
    )
    parser.add_argument(
        "--json",
        action="store_true",
        help="Output as JSON",
    )
    parser.add_argument(
        "--updates-only",
        action="store_true",
        help="Only show packages with updates available",
    )
    parser.add_argument(
        "--include-unstable",
        action="store_true",
        help="Include preview/alpha/beta/RC versions in results",
    )

    args = parser.parse_args()

    # Validate targets
    if args.languages:
        invalid = [t for t in args.languages if t not in LANGUAGES]
        if invalid:
            print(f"Unknown languages: {invalid}", file=sys.stderr)
            print(f"Available: {list(LANGUAGES.keys())}", file=sys.stderr)
            return 1

    stable_only = not args.include_unstable
    results = check_all_versions(args.languages or None, stable_only=stable_only)

    # Filter if requested
    if args.updates_only:
        results = [r for r in results if r.update_available]

    print_results(results, as_json=args.json)

    # Summary
    updates = [r for r in results if r.update_available]
    if updates and not args.json:
        print(f"Total: {len(updates)} update(s) available")
        print("\nTo update a Devbox package version:")
        print('  Edit languages.py: nixpkgs=("package@NEW_VERSION",)')
        print("\nupdate_versions.py also applies GitHub release tags and their sha256.")
        print("\nReview and update immutable nix_flakes revisions in languages.py separately.")

    return 0


if __name__ == "__main__":
    sys.exit(main())

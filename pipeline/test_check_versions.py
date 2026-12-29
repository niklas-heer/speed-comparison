import io
import json

import pytest

import check_versions
from languages import LANGUAGES


def test_held_package_does_not_report_available_update(monkeypatch):
    spec = LANGUAGES["micropython"].nixpkgs[0]
    monkeypatch.setitem(check_versions.VERSION_HOLDS, spec, "held for test")
    monkeypatch.setattr(
        check_versions, "get_nixhub_versions", lambda *a, **k: ["99.0.0", "1.27.0"]
    )
    info = check_versions.check_language_version("micropython", LANGUAGES["micropython"])
    assert info.update_available is False
    assert info.hold == "held for test"
    assert info.latest == "99.0.0"


def test_unheld_package_still_reports_available_update(monkeypatch):
    monkeypatch.setattr(
        check_versions, "get_nixhub_versions", lambda *a, **k: ["99.0.0", "1.0.0"]
    )
    info = check_versions.check_language_version("rust", LANGUAGES["rust"])
    assert info.update_available is True
    assert info.hold is None



# A fixed pin, so these tests do not change when languages.py is updated.
PIN = check_versions.GitHubRelease(
    repo="aardappel/goose",
    tag="v2026.4",
    asset_template="goose-{tag}-linux-x64.tar.gz",
    sha256="0" * 64,
)
NEW_SHA = "a" * 64


def fake_releases(repo):
    assert repo == PIN.repo
    return (
        # Newest by tag, but GitHub does not flag the release candidate.
        {"tag": "v2026.7-rc1", "prerelease": False,
         "assets": {"goose-v2026.7-rc1-linux-x64.tar.gz": "b" * 64}},
        # Stable, but without the Linux asset the target downloads.
        {"tag": "v2026.7", "prerelease": False,
         "assets": {"goose-v2026.7-windows-x64.zip": "c" * 64}},
        {"tag": "v2026.6", "prerelease": False,
         "assets": {"goose-v2026.6-linux-x64.tar.gz": NEW_SHA}},
        {"tag": "v2026.4", "prerelease": False,
         "assets": {"goose-v2026.4-linux-x64.tar.gz": PIN.sha256}},
    )


def test_github_release_reports_newest_stable_release_with_the_asset(monkeypatch):
    monkeypatch.setattr(check_versions, "get_github_releases", fake_releases)
    info = check_versions.check_github_release("goose", PIN)
    assert (info.package, info.current, info.latest) == ("aardappel/goose", "v2026.4", "v2026.6")
    assert info.update_available is True
    assert info.sha256 == NEW_SHA


def test_github_release_without_newer_release_is_up_to_date(monkeypatch):
    monkeypatch.setattr(
        check_versions, "get_github_releases", lambda repo: fake_releases(repo)[3:]
    )
    info = check_versions.check_github_release("goose", PIN)
    assert info.latest == "v2026.4"
    assert info.update_available is False
    assert info.sha256 is None


@pytest.mark.parametrize(
    ("allow_beta", "latest", "update_available"),
    [(True, "v0.0.17-beta-release", True), (False, None, False)],
)
def test_beta_releases_count_only_with_the_opt_in(
    monkeypatch, allow_beta, latest, update_available
):
    def entry(tag, prerelease=False):
        return {"tag": tag, "prerelease": prerelease,
                "assets": {f"hcc-{tag}-linux-x86_64.zip": NEW_SHA}}

    monkeypatch.setattr(check_versions, "get_github_releases", lambda repo: (
        entry("v0.0.22-beta", prerelease=True),
        entry("v0.0.21-nightly"),
        entry("v0.0.20-alpha"),
        entry("v0.0.19-rc1"),
        entry("v0.0.18-beta-rc1"),
        entry("beta-v0.0.12"),
        entry("v0.0.16-beta"),
        entry("v0.0.17-beta-release"),
    ))
    pin = check_versions.GitHubRelease(
        repo="Jamesbarford/holyc-lang",
        tag="v0.0.16-beta",
        asset_template="hcc-{tag}-linux-x86_64.zip",
        sha256="0" * 64,
        allow_beta=allow_beta,
    )
    info = check_versions.check_github_release("holyc", pin)
    assert info.latest == latest
    assert info.update_available is update_available
    assert info.sha256 == (NEW_SHA if update_available else None)


@pytest.mark.parametrize(
    ("flat", "unpack"),
    [
        (False, "unzip -qo tool.zip"),
        (True, "mkdir -p tool-v1-linux\nunzip -qo tool.zip -d tool-v1-linux"),
    ],
)
def test_zip_release_is_unpacked_with_unzip(flat, unpack):
    release = check_versions.GitHubRelease(
        repo="owner/tool",
        tag="v1",
        asset_template="tool-{tag}-linux.zip",
        sha256="0" * 64,
        flat=flat,
    )
    assert release.dist == "tool-v1-linux"
    assert release.setup("tool.zip") == (
        "curl --fail --location --retry 3 -o tool.zip "
        "https://github.com/owner/tool/releases/download/v1/tool-v1-linux.zip\n"
        "printf '%s  %s\\n' " + "0" * 64 + " tool.zip | sha256sum -c -\n" + unpack
    )


def test_release_targets_report_the_release_not_the_download_tool(monkeypatch):
    monkeypatch.setattr(check_versions, "get_nixhub_versions", lambda *a, **k: ["99.0.0"])
    monkeypatch.setattr(check_versions, "get_github_releases", lambda repo: ())
    rows = check_versions.check_all_versions(["goose", "zebra"])
    assert [(r.language, r.package_type, r.package) for r in rows] == [
        # Goose compiles its C output with Clang, so Clang is still checked.
        ("goose", "devbox", "clang_22"),
        ("goose", "github-release", "aardappel/goose"),
        ("zebra", "github-release", "torial/zebra-language"),
    ]


class _FakeResponse:
    def __init__(self, payload: dict):
        self._buf = io.BytesIO(json.dumps(payload).encode("utf-8"))

    def read(self, *args, **kwargs):
        return self._buf.read(*args, **kwargs)

    def __enter__(self):
        return self

    def __exit__(self, *args):
        return False


def test_get_nixhub_versions_parses_v2_pkg_fixture(monkeypatch):
    seen_urls: list[str] = []
    payload = {
        "name": "python314",
        "summary": "High-level dynamically-typed programming language",
        "releases": [
            {"version": "3.14.5-rc1", "last_updated": "2026-12-20T00:00:00Z"},
            {"version": "3.14.4", "last_updated": "2026-12-10T00:00:00Z"},
            {"version": "3.14.3", "last_updated": "2026-11-01T00:00:00Z"},
        ],
    }

    def fake_urlopen(req, timeout=30):
        seen_urls.append(req.full_url)
        return _FakeResponse(payload)

    check_versions.get_nixhub_versions.cache_clear()
    monkeypatch.setattr(check_versions, "urlopen", fake_urlopen)
    try:
        assert check_versions.get_nixhub_versions("python314", stable_only=True) == [
            "3.14.4",
            "3.14.3",
        ]
        assert check_versions.get_nixhub_versions("python314", stable_only=False) == [
            "3.14.5-rc1",
            "3.14.4",
            "3.14.3",
        ]
        assert seen_urls[0] == "https://search.devbox.sh/v2/pkg?name=python314"
    finally:
        check_versions.get_nixhub_versions.cache_clear()


def test_get_nixhub_versions_warns_when_releases_missing(monkeypatch, capsys):
    check_versions.get_nixhub_versions.cache_clear()
    monkeypatch.setattr(
        check_versions, "urlopen", lambda req, timeout=30: _FakeResponse({"name": "python314"})
    )
    try:
        assert check_versions.get_nixhub_versions("python314") == []
        err = capsys.readouterr().err
        assert "missing releases list" in err
    finally:
        check_versions.get_nixhub_versions.cache_clear()


def test_next_major_slot_candidates_cover_versioned_nix_slots():
    assert check_versions.next_major_slot_candidates("python314", "3.14.4") == ("python315",)
    assert check_versions.next_major_slot_candidates("dotnet-sdk_10", "10.0.401") == (
        "dotnet-sdk_11",
    )
    assert check_versions.next_major_slot_candidates("erlang_28", "28.0") == ("erlang_29",)
    assert check_versions.next_major_slot_candidates("clang_22", "22.1.8") == ("clang_23",)
    assert check_versions.next_major_slot_candidates("lua5_4", "5.4.4") == ("lua5_5",)
    assert check_versions.next_major_slot_candidates("haskell.compiler.ghc914", "9.14.1") == (
        "haskell.compiler.ghc915",
        "haskell.compiler.ghc916",
    )
    assert check_versions.next_major_slot_candidates("jdk", "25+36") == ("jdk26",)
    assert check_versions.next_major_slot_candidates("rustc", "1.98.1") == ()


def test_check_language_version_reports_stable_next_major_without_auto_update(monkeypatch):
    catalog = {
        "python314": ["3.14.4", "3.14.3"],
        "python315": ["3.15.0"],
        "dotnet-sdk_10": ["10.0.401"],
        "dotnet-sdk_11": [],  # only RCs exist, filtered out when stable_only=True
    }
    monkeypatch.setattr(
        check_versions,
        "get_nixhub_versions",
        lambda pkg, stable_only=True, quiet_404=False: catalog.get(pkg, []),
    )
    assert check_versions.is_stable_version("3.15.0a7") is False
    assert check_versions.is_stable_version("3.15.0b4") is False
    assert check_versions.is_stable_version("3.15.0rc2") is False
    assert check_versions.is_stable_version("2026-07a") is True

    py = check_versions.check_language_version("python", LANGUAGES["python"])
    assert py.update_available is False
    assert py.next_major == "python315@3.15.0"

    cs = check_versions.check_language_version("csharp", LANGUAGES["csharp"])
    assert cs.update_available is False
    assert cs.next_major is None

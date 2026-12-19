import check_versions
from languages import LANGUAGES


def test_held_micropython_does_not_report_available_update(monkeypatch):
    monkeypatch.setattr(
        check_versions, "get_nixhub_versions", lambda *a, **k: ["1.27.0", "1.26.0"]
    )
    info = check_versions.check_language_version("micropython", LANGUAGES["micropython"])
    assert info.update_available is False
    assert info.hold
    assert info.latest == "1.27.0"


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

def test_release_targets_report_the_release_not_the_download_tool(monkeypatch):
    monkeypatch.setattr(check_versions, "get_nixhub_versions", lambda *a, **k: ["99.0.0"])
    monkeypatch.setattr(check_versions, "get_github_releases", lambda repo: ())
    rows = check_versions.check_all_versions(["goose", "zebra"])
    assert [(r.language, r.package_type, r.package) for r in rows] == [
        # Goose compiles its C output with Clang, so Clang is still checked.
        ("goose", "devbox", "clang"),
        ("goose", "github-release", "aardappel/goose"),
        ("zebra", "github-release", "torial/zebra-language"),
    ]

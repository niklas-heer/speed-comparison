import sys
import types
from pathlib import Path

import pytest

from languages import GITHUB_RELEASES
from update_versions import apply_updates

SOURCE = Path(__file__).with_name("languages.py").read_text()
NEW_SHA = "d" * 64


def release_row(**overrides):
    zebra = GITHUB_RELEASES["zebra"]
    row = {
        "language": "zebra",
        "package": zebra.repo,
        "current": zebra.tag,
        "latest": "v99.0.0_zig0.17",
        "update_available": True,
        "package_type": "github-release",
        "hold": None,
        "sha256": NEW_SHA,
    }
    return row | overrides


def load(source, monkeypatch):
    """Import an updated languages.py source as a separate module."""
    module = types.ModuleType("languages_under_test")
    monkeypatch.setitem(sys.modules, module.__name__, module)
    exec(compile(source, "languages.py", "exec"), module.__dict__)
    return module.__dict__


def test_release_update_changes_the_pinned_download(monkeypatch):
    updated, changed = apply_updates(SOURCE, [release_row()])
    assert changed == 2
    languages = load(updated, monkeypatch)
    zebra = languages["LANGUAGES"]["zebra"]
    assert languages["ZEBRA"].tag == "v99.0.0_zig0.17"
    assert (
        "releases/download/v99.0.0_zig0.17/zebra-99.0.0_zig0.17-linux-x86_64.tar.gz"
        in zebra.nix_setup
    )
    assert f"{NEW_SHA} zebra.tar.gz | sha256sum -c -" in zebra.nix_setup
    assert zebra.compile.startswith("./zebra-99.0.0_zig0.17-linux-x86_64/zebra ")
    # The other release pin is untouched.
    assert languages["GOOSE"].tag == GITHUB_RELEASES["goose"].tag
    assert languages["GOOSE"].sha256 == GITHUB_RELEASES["goose"].sha256


@pytest.mark.parametrize("tag", ["v99.0.0-beta-release", "v99.0.0-beta", "beta-v99.0.0", "Beta2_v99.0.0"])
def test_release_update_accepts_beta_tags(monkeypatch, tag):
    holyc = GITHUB_RELEASES["holyc"]
    row = release_row(
        language="holyc", package=holyc.repo, current=holyc.tag, latest=tag
    )
    updated, changed = apply_updates(SOURCE, [row])
    assert changed == 2
    release = load(updated, monkeypatch)["HOLYC"]
    assert (release.tag, release.sha256) == (tag, NEW_SHA)
    assert release.dist == f"hcc-{tag}-linux-x86_64"


@pytest.mark.parametrize(
    "overrides",
    [
        {"sha256": None},
        {"sha256": "not-a-digest"},
        {"latest": "v1; rm -rf /"},
        {"current": "v0.0.1"},
    ],
)
def test_release_update_rejects_unsafe_or_stale_rows(overrides):
    with pytest.raises(ValueError):
        apply_updates(SOURCE, [release_row(**overrides)])


def test_release_without_update_changes_nothing():
    updated, changed = apply_updates(SOURCE, [release_row(update_available=False)])
    assert (updated, changed) == (SOURCE, 0)

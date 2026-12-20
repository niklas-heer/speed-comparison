"""Exercise scheduling against real Git trees, including reverted history."""

import json
import subprocess
import sys
from pathlib import Path

import pytest

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "scripts"))
from weekly_plan import advance_checkpoint, environment_digest, plan, published_checkpoint

ENV = {
    "runner_id": "isolated-test-worker",
    "profile": "leibniz-1w-3m-v1",
    "cpu_max": "100000 100000",
}


@pytest.fixture
def repo(tmp_path, monkeypatch):
    def git(*args):
        return subprocess.check_output(["git", *args], cwd=tmp_path, text=True).strip()

    git("init", "-q")
    git("config", "user.email", "test@example.invalid")
    git("config", "user.name", "Test")
    (tmp_path / "pipeline").mkdir()
    (tmp_path / "src").mkdir()
    (tmp_path / "site").mkdir()
    (tmp_path / "pipeline/languages.py").write_text(
        "LANGUAGES = {'go': Language(file='go.go'), 'rust': Language(file='rust.rs')}\n"
    )
    (tmp_path / "src/go.go").write_text("original")
    (tmp_path / "src/rust.rs").write_text("original")

    def commit():
        git("add", ".")
        git("commit", "-qm", "change")
        return git("rev-parse", "HEAD")

    base = commit()
    monkeypatch.chdir(tmp_path)
    checkpoint = {
        "schema_version": 1,
        "status": "published",
        "source_revision": base,
        "environment_sha256": environment_digest(ENV),
    }
    return tmp_path, git, commit, checkpoint


def test_website_only_skips_benchmarks_but_rebuilds_report(repo):
    root, git, commit, checkpoint = repo
    (root / "site/index.astro").write_text("new website")
    commit()
    result = plan(checkpoint, "HEAD", ENV)
    assert not result["run_full_suite"]
    assert result["report_check"]


def test_source_change_requires_full_weekly_run_but_identifies_affected_target(repo):
    root, git, commit, checkpoint = repo
    (root / "src/go.go").write_text("changed")
    commit()
    result = plan(checkpoint, "HEAD", ENV)
    assert result["run_full_suite"]
    assert result["affected_targets"] == ["go"]


def test_environment_change_and_missing_checkpoint_trigger_full(repo):
    *_, checkpoint = repo
    assert plan(checkpoint, "HEAD", {**ENV, "cpu_max": "200000 100000"})["run_full_suite"]
    assert plan(None, "HEAD", ENV)["run_full_suite"]
    assert not plan(checkpoint, "HEAD", ENV)["run_full_suite"]
    with pytest.raises(ValueError):
        plan({**checkpoint, "status": "failed"}, "HEAD", ENV)


def test_reverted_history_compares_published_tree_not_merge_base(repo):
    root, git, commit, checkpoint = repo
    base = checkpoint["source_revision"]
    (root / "src/go.go").write_text("measured change")
    checkpoint["source_revision"] = commit()
    assert plan(checkpoint, base, ENV)["run_full_suite"]


@pytest.mark.parametrize("source", ["HEAD", "master", "", "abc123", None, 123])
def test_checkpoint_rejects_moving_refs_and_invalid_source_ids(repo, source):
    *_, checkpoint = repo
    with pytest.raises(ValueError, match="immutable source revision"):
        plan({**checkpoint, "source_revision": source}, "HEAD", ENV)


def test_retry_cannot_replace_a_newer_publication(repo):
    root, _, commit, checkpoint = repo

    def publish(run_id):
        raw = root / "docs/history" / run_id / "raw"
        raw.mkdir(parents=True)
        (raw / "source-revision.txt").write_text(checkpoint["source_revision"])
        return dict(checkpoint, run_id=run_id, publication_revision=commit())

    first = publish("2026-12-15T120000")
    second = publish("2026-12-16T120000")
    (root / "site/index.astro").write_text("later unrelated change")
    latest = commit()
    path = root / "checkpoint.json"
    advance_checkpoint(path, first)
    advance_checkpoint(path, second)
    advance_checkpoint(path, second)
    for revision in (first["publication_revision"], latest):
        with pytest.raises(ValueError, match="newer publication"):
            advance_checkpoint(path, dict(first, publication_revision=revision))
        assert json.loads(path.read_text()) == second


@pytest.mark.parametrize("catalog_dir", ["pipeline", "dagger-poc"])
def test_delayed_checkpoint_uses_exact_measured_targets(repo, catalog_dir, monkeypatch):
    import validate_publish

    root, _, commit, _ = repo
    catalog = root / "pipeline/languages.py"
    if catalog_dir != "pipeline":
        catalog.parent.rename(root / catalog_dir)
        catalog = root / catalog_dir / "languages.py"
    catalog.write_text(
        "GO_FILE = 'go.go'\n"
        "LANGUAGES = {'go': Language(file=GO_FILE), 'rust': Language(file='rust.rs')}\n"
        "raise RuntimeError('must not execute')\n"
    )
    source = commit()
    run_id = "2026-12-16T120000"
    raw = root / "docs/history" / run_id / "raw"
    raw.mkdir(parents=True)
    (raw / "source-revision.txt").write_text(source)
    result = {
        "Rounds": 1_000_000_000, "CalculatedPi": 3.141592653,
        "TimesPerRun": [1, 3, 2], "ExitCodesPerRun": [0, 0, 0],
        "Min": "1s", "Median": "2s", "Max": "3s", "Version": "1.0", "Run": "./leibniz",
        "Environment": {"cpu_model": "test", "arch": "x86_64", "runner": "homelab-argo"},
        "SourceRevision": source, "RunnerEnvironmentSHA256": environment_digest(ENV),
        "MeasurementProfile": ENV["profile"],
    }
    from languages import LANGUAGES
    from result_metadata import methodology

    for target in ("go", "rust"):
        declared = methodology(target, LANGUAGES[target])
        (raw / f"{target}.json").write_text(json.dumps(dict(result, Target=target, **declared)))
    if catalog_dir == "pipeline":
        with monkeypatch.context() as publisher:
            publisher.setattr(validate_publish, "ROOT", root)
            publisher.setattr(
                validate_publish, "LANGUAGES", {t: LANGUAGES[t] for t in ("go", "rust")}
            )
            validate_publish.validate(raw)
    publication = commit()
    catalog.write_text("LANGUAGES = {'go': Language(file='go.go')}\n")
    commit()
    assert published_checkpoint(publication, run_id, ENV)["source_revision"] == source
    with pytest.raises(ValueError, match="runner identity"):
        published_checkpoint(publication, run_id, {**ENV, "runner_id": "other"})

    extra = raw / "extra.json"
    extra.write_text(json.dumps(dict(result, Target="cpython-paired-terms")))
    with pytest.raises(ValueError, match="Unexpected or duplicate target"):
        published_checkpoint(commit(), run_id, ENV)
    extra.unlink()
    (raw / "rust.json").unlink()
    with pytest.raises(ValueError, match="Incomplete suite; missing: rust"):
        published_checkpoint(commit(), run_id, ENV)

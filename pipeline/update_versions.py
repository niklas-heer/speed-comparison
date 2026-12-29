"""Apply explicit updates from the version checker's JSON report.

Devbox rows replace `package@version` literals. GitHub release rows replace a
release's `tag` and `sha256` literals in languages.py; each must occur exactly
once, so a release pin is never changed in only one place.
"""

import ast
import io
import json
from pathlib import Path
import re
import sys
import tokenize


def _release_replacements(row: dict) -> dict[str, str]:
    tag, sha256 = row["latest"], row.get("sha256")
    if not re.fullmatch(r"(?:(?i:beta)\d*[-._])?v?[0-9][0-9A-Za-z.+_-]*", tag or ""):
        raise ValueError(f"Invalid proposed release tag: {tag!r}")
    if not re.fullmatch(r"[0-9a-f]{64}", sha256 or ""):
        raise ValueError(f"Invalid sha256 for {row['package']} {tag}: {sha256!r}")
    from languages import GITHUB_RELEASES

    release = GITHUB_RELEASES[row["language"]]
    if release.repo != row["package"] or release.tag != row["current"]:
        raise ValueError(f"Report row does not match the {row['language']} release pin")
    return {release.tag: tag, release.sha256: sha256}


def _count_string_literals(source: str, values: set[str]) -> dict[str, int]:
    counts = dict.fromkeys(values, 0)
    for token in tokenize.generate_tokens(io.StringIO(source).readline):
        if token.type == tokenize.STRING:
            try:
                value = ast.literal_eval(token.string)
            except (ValueError, SyntaxError):
                continue
            if value in counts:
                counts[value] += 1
    return counts


def apply_updates(source: str, report: list[dict]) -> tuple[str, int]:
    replacements = {}
    release_literals = set()
    for row in report:
        if row["package_type"] == "github-release" and row["update_available"]:
            pairs = _release_replacements(row)
            for old, new in pairs.items():
                if old in replacements and replacements[old] != new:
                    raise ValueError(f"Conflicting updates for {old}")
            replacements.update(pairs)
            release_literals.update(pairs)
            continue
        if row["package_type"] != "devbox" or not row["update_available"]:
            continue
        version = row["latest"]
        if not re.fullmatch(r"[0-9][0-9A-Za-z.+_-]*", version or ""):
            raise ValueError(f"Invalid proposed package version: {version!r}")
        old = f"{row['package']}@{row['current']}"
        new = f"{row['package']}@{version}"
        if old in replacements and replacements[old] != new:
            raise ValueError(f"Conflicting updates for {old}")
        replacements[old] = new
    for value, count in _count_string_literals(source, release_literals).items():
        if count != 1:
            raise ValueError(f"Expected one {value!r} literal in languages.py, found {count}")
    tokens = []
    changed = 0
    for token in tokenize.generate_tokens(io.StringIO(source).readline):
        if token.type == tokenize.STRING:
            try:
                value = ast.literal_eval(token.string)
            except (ValueError, SyntaxError):
                value = None
            if isinstance(value, str) and value in replacements:
                token = token._replace(string=json.dumps(replacements[value]))
                changed += 1
        tokens.append(token)
    updated = tokenize.untokenize(tokens)
    ast.parse(updated)
    return updated, changed


if __name__ == "__main__":
    path = Path(__file__).with_name("languages.py")
    source, count = apply_updates(path.read_text(), json.loads(Path(sys.argv[1]).read_text()))
    path.write_text(source)
    print(f"Updated {count} version literals")

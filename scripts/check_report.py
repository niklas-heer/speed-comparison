#!/usr/bin/env python3
"""Exercise report rendering and local publication using recorded samples only."""

import csv
from datetime import datetime
import hashlib
from io import BytesIO
import json
from pathlib import Path
import shutil
import subprocess
import sys
from tempfile import TemporaryDirectory

import cairosvg
from PIL import Image

ROOT = Path(__file__).resolve().parents[1]
FIXTURE = ROOT / 'docs/validation/2026-09-05-workload-calibration'


def run(script: str, *args: str) -> None:
    subprocess.run([sys.executable, str(ROOT / script), *args], cwd=ROOT, check=True)


def main() -> None:
    with TemporaryDirectory(prefix='speed-report-check-') as name:
        temporary = Path(name)
        results = temporary / 'results'
        results.mkdir()
        expected = {}
        for target in ('c', 'go'):
            source = FIXTURE / target / '100000000' / f'{target}.json'
            expected[target] = json.loads(source.read_text())
            shutil.copyfile(source, results / source.name)
        revision = json.loads((FIXTURE / 'provenance.json').read_text())['source_revision']
        (results / 'source-revision.txt').write_text(revision + '\n')
        rounds = results / 'rounds.txt'
        rounds.write_text('100000000\n')
        # A stale summary from an earlier analysis must not shadow the raw results.
        (results / 'combined_results.csv').write_text(
            'name,target,version,median,min,max,accuracy\nStale,stale,0,1,1,1,1\n'
        )
        run('analyze.py', '--folder', str(results), '--out', str(results), '--rounds', str(rounds))

        rows = json.loads((results / 'combined_results.json').read_text())
        assert {row['target'] for row in rows} == set(expected)
        assert [row['median'] for row in rows] == sorted(row['median'] for row in rows)
        for row in rows:
            source = expected[row['target']]
            for public, raw in (
                ('times_per_run', 'TimesPerRun'), ('exit_codes_per_run', 'ExitCodesPerRun'),
                ('calculated_pi', 'CalculatedPi'), ('warmup_runs', 'WarmupRuns'),
                ('measured_runs', 'MeasuredRuns'), ('output_capture', 'OutputCapture'),
                ('measurement_id', 'MeasurementID'), ('compile', 'Compile'),
                ('devbox_lock', 'DevboxLock'), ('rounds', 'Rounds'),
            ):
                assert row[public] == source.get(raw), (row['target'], public)
        with (results / 'combined_results.csv').open() as stream:
            table = list(csv.DictReader(stream))
        assert {row['target'] for row in table} == set(expected)
        assert [row['target'] for row in table] == [row['target'] for row in rows]
        with Image.open(results / 'combined_results.png') as chart:
            chart.verify()
        metadata = json.loads((results / 'run_metadata.json').read_text())
        assert metadata['source_revision'] == revision

        (temporary / 'README.md').write_text('<!-- latest-run:start -->old<!-- latest-run:end -->')
        docs = temporary / 'docs'
        stale = docs / 'history/latest/raw/stale.json'
        stale.parent.mkdir(parents=True)
        stale.write_text('{}')
        run('publish.py', '--results', str(results), '--docs', str(docs))
        readme = (temporary / 'README.md').read_text()
        manifest = json.loads((docs / 'history/manifest.json').read_text())
        assert len(manifest['runs']) == 1
        assert manifest['runs'][0]['languages'] == len(expected)
        run_id = manifest['runs'][0]['id']
        date = datetime.strptime(run_id[:10], '%Y-%m-%d')
        heading = (f"**{date.day} {date:%B} {date.year} · {len(expected)} implementations"
                   " · 100 million terms per execution**")
        assert heading in readme, readme
        samples = {len(source['TimesPerRun']) for source in expected.values()}
        assert len(samples) == 1
        assert f"We timed each program {['', 'once', 'twice', 'three times'][samples.pop()]} on one" in readme
        assert f"[run details](https://speed-comparison.nheer.io/runs/{run_id}/)" in readme
        assert 'The whole-run time was not recorded.' in readme
        assert '(https://speed-comparison.nheer.io/report-images/latest.png)' in readme
        assert '[Why a billion terms?](https://speed-comparison.nheer.io/journal/why-a-billion-terms/)' in readme
        for folder in ('latest', manifest['runs'][0]['id']):
            published = docs / 'history' / folder
            assert (published / 'source-revision.txt').read_text().strip() == revision
            assert (published / 'combined_results.json').read_bytes() == (
                results / 'combined_results.json'
            ).read_bytes()
            assert {path.stem for path in (published / 'raw').glob('*.json')} == set(expected)
            assert (published / 'raw/source-revision.txt').read_text().strip() == revision
            assert (published / 'raw/rounds.txt').read_text().strip() == '100000000'
            for target in expected:
                assert (published / 'raw' / f'{target}.json').read_bytes() == (
                    results / f'{target}.json'
                ).read_bytes()
            # SHA256SUMS lists every other raw file, sorted, in sha256sum format.
            raw = published / 'raw'
            listed = [line.split('  ', 1) for line in (raw / 'SHA256SUMS').read_text().splitlines()]
            names = sorted(path.name for path in raw.iterdir() if path.name != 'SHA256SUMS')
            assert [name for _, name in listed] == names
            for digest, name in listed:
                assert hashlib.sha256((raw / name).read_bytes()).hexdigest() == digest

        # download_icons.py uses this conversion; the check needs no network/downloads.
        svg = (b'<svg xmlns="http://www.w3.org/2000/svg" width="16" height="16">'
               b'<rect width="16" height="16" fill="#006b76"/></svg>')
        with Image.open(BytesIO(cairosvg.svg2png(bytestring=svg))) as icon:
            assert icon.size == (16, 16)
            icon.load()
    print('Report check passed: rendering, samples, raw evidence, checksums, provenance and local publication')


if __name__ == '__main__':
    main()

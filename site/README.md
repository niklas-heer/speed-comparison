# Inspectable benchmark website

Astro 7 builds static pages from the committed `docs/history` snapshots. Run from
this directory with Node 24:

```sh
npm ci
npm test
npm run build
npm run test:browser
npm run dev
```

If another project is using port 4321, run browser checks with
`PLAYWRIGHT_PORT=4341 npm run test:browser`.

Vercel uses `vercel.json` at the repository root. Keep that directory as its project root. It needs no PostgreSQL credential and stays active as a static
fallback at https://speed-comparison.vercel.app. The primary site runs at
https://speed-comparison.nheer.io/ on a Cloudflare Worker named `speed-comparison`.
Every `/history/...`, `/report-images/...`, `/report-evidence/...`, `/runs/...`,
`/results/...`, and `/journal/...` URL stays intact on both hosts. Published Git
snapshots remain the portable source of truth.

## Refresh the README banner and tab icon

Run these commands from `site/` with Playwright Chromium and ImageMagick installed.
The banner uses the same artwork and local fonts as the homepage. The tab icon
uses a simplified π so the strokes stay visible at 16 pixels.

```sh
npx playwright screenshot --viewport-size 2400,688 \
  "file://$PWD/scripts/readme-banner.html" ../assets/readme-banner.png
magick -background none -density 384 public/favicon.svg \
  -define icon:auto-resize=48,32,16 public/favicon.ico
```

## Daily totals

The site can report seven fixed actions, each at most once per visible page load:

| Action | Counted when |
| --- | --- |
| `view` | a page is visible |
| `compare` | a reader filters or sorts the results table, or switches protocol/terms in the journal measurement lab |
| `source` | a reader scrolls to `#source`, jumps to `#source`, expands a source file, or clicks Copy code |
| `download` | a reader clicks a chart image, raw JSON, CSV, or workflow evidence download link |
| `methodology` | `/methodology/` is visible |
| `github` | a reader clicks a link to the GitHub repository |
| `video` | a reader opens the 59-second film from the footer |

Each event sends an empty `POST` to `/_events/<action>` with `X-Site-Event: 1`, no
credentials, and `no-referrer`. Search queries, page URLs, cookies, and visitor IDs
are never sent. The browser sends nothing for local previews, the Vercel fallback
host, hidden pages, automated browsers, Do Not Track, or Global Privacy Control.

Only `/_events/*` runs `site/worker.mjs`. Static pages, charts, and downloads are
served directly as Cloudflare Workers Static Assets (`not_found_handling: "404-page"`).
The Worker re-checks origin, headers, empty body, and the `EVENT_LIMIT` rate limit
(namespace `16122042`), then calls `COUNTERS.record(action)` on the private
`SpeedComparisonMetrics` entrypoint. Every page and control works normally when
counting is unavailable.

## Cloudflare Workers deployment

The browser tests check file sizes and the total asset count in `site/dist`.
The build includes the original snapshots, charts and workflow evidence.

1. Deploy the private counter Worker with its `SpeedComparisonMetrics` entrypoint first.
2. Run local checks from `site/`:
   ```sh
   npm ci
   npm test
   npm run build
   npm run test:browser
   ```
3. Sign in to Cloudflare with Wrangler, set `COUNTER_SERVICE` to the private counter
   Worker name, and generate `site/.wrangler/production.json` (mode `0600`, ignored
   by Git and Vercel):
   ```sh
   COUNTER_SERVICE="your-counter-worker" node config.mjs
   ```
4. Verify the bundle with a dry run, then deploy with Wrangler 4.171.0:
   ```sh
   npx --yes wrangler@4.171.0 deploy --config .wrangler/production.json --dry-run
   npx --yes wrangler@4.171.0 deploy --config .wrangler/production.json
   ```
5. Open a historical run, filter the table and download a raw result. Compare
   the download with the matching file in `docs/history/`. Keep the Vercel site
   serving old links. GitHub Pages points to the new site through `docs/index.html`.

To undo a Cloudflare deployment, pick the previous working version under
**Deployments** of the `speed-comparison` Worker in Cloudflare and roll back.

## Editing the journal

Add a Markdown or MDX file to `src/content/journal/` with `title`, ISO `date`,
`category`, `summary`, approximate `readingTime` (minutes), and `art` (`flow`,
`samples`, or `evidence`) frontmatter. Use `updated` when substantially revising an
existing story. The filename becomes its URL; retain it when changing a title.
The shared catalog supplies the index, article routes and related reading. H2
headings automatically become the article navigation.

Write for someone meeting the project for the first time: open with a concrete
question, define components when introduced, follow a real example, then explain
the tradeoffs. Link technical claims to the measured snapshot or a pinned source
revision. Distinguish deployed behaviour, implemented code and planned rollout.

MDX stories can import the Astro components in `src/components/journal/` directly.
`PipelineFlow` provides opt-in playback and selectable stages; `MeasurementLab`
explores execution/workload counts without predicting timings. `EvidenceTrail`
and `WorkloadShare` derive their numbers from the named historical snapshot at
build time. Keep data and captions together, and label illustrative diagrams.
These components use plain browser JavaScript, without a client UI framework.
All explanations remain readable without JavaScript; reduced-motion readers get
manual pipeline steps. Browser tests cover those paths and both colour themes.

## Private Postgres archive

The optional archive stores original artifacts as bytes and indexes raw target
JSON in JSONB. It never publishes benchmark results and never promotes partial
runs. Database failure does not prevent the site from serving existing snapshots.

```sh
npm run archive -- plan
# Inside the homelab or over an operator port-forward, using 1Password-backed
# PGHOST, PGPORT, PGDATABASE, PGUSER and PGPASSWORD environment variables:
npm run archive -- import
```

`archive.sql` creates three application-owned tables. Import is transactional per
snapshot, serialized with an advisory lock and idempotent. An existing run ID with
different artifacts is rejected instead of overwritten. Repeated import checks
stored artifact hashes against original bytes. The private database lives in the
shared CNPG cluster and uses its existing backup policy. Git remains an independent
recovery source. Never put database credentials into Vercel or client JavaScript.

## Evidence and limitations

The latest 75-target baseline is source c71e4cd, measured on September 5 with the
native adapter, 1b terms and its historical six-execution protocol. New Dagger
protocols do not rewrite it. Missing legacy target IDs cannot be safely inferred
from display names: those snapshots retain their original downloadable summaries.
Raw times are seconds; old summary times are milliseconds. Pages use raw precision
where available, and download checksums refer to the original files.

## Source, duration and share images

New Dagger results include `SourceFiles` (pre-compilation UTF-8 source and SHA-256),
`SourceFile`, the measurement profile, explicit timeout setting, tooling and SDK/engine
versions. Directory-based inputs include the copied source directory. Environment
collection records OS/libc, CPU information, cgroup limits and process limits where
exposed. Empty historical observations remain unknown.

`run.json` records UTC start/end and `elapsed_seconds` across the Dagger invocation,
including connection, catalog resolution and teardown. This is different from
`total_wall_seconds`, the preparation/measurement phases. The analyzer binds the
record to the exact suite IDs, source and target set before putting it under
`run_metadata.json.execution`. Analyze a bundle's `targets/` directory to discover
its sibling `run.json` automatically. Publication retains the record and updates
the README's marked latest-run block. Scheduler queueing/publication remain outside
that Dagger clock and must be recorded separately by the future Argo adapter.

Historical recovery is separate from immutable `docs/history` artifacts:

```sh
python scripts/export_source.py 2026-09-05T193245
uv run --locked python scripts/render_share_image.py 2026-09-05T193245
```

Run these from the repository root. Source export reads the measured full Git SHA
and uses AST declarations; it does not execute historical Python. Supplements in
`docs/report-evidence/RUN/` carry provenance, source checksums and retained scheduler
timestamps/settings. The site checks revision and source hashes before rendering.
Unsupported highlighting grammars retain readable plain text. Original archived
snapshots and their database digests are unchanged; supplements are retained in Git
and downloadable separately. Future embedded evidence is included in normal archives.

The refreshed PNG in `docs/report-images/RUN.png` is presentation derived from raw
medians, observed min/max and math/SIMD labels. Original historical images remain
available. `/report-images/latest.png` follows the latest published snapshot at each
site build, falling back to its original chart when no refreshed image exists.

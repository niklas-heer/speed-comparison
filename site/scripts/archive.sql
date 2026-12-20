-- Private Cloudflare D1 archive index. Original artifact bytes live in R2 at
-- <run_id>/<path>; the public Astro build reads immutable Git snapshots.
-- No BEGIN/COMMIT: remote `wrangler d1 execute --file` rejects them.
CREATE TABLE IF NOT EXISTS benchmark_runs (
  id TEXT PRIMARY KEY,
  source_revision TEXT,
  snapshot_sha256 TEXT NOT NULL,
  metadata TEXT NOT NULL,
  imported_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%SZ', 'now'))
);
CREATE TABLE IF NOT EXISTS benchmark_artifacts (
  run_id TEXT NOT NULL REFERENCES benchmark_runs(id),
  path TEXT NOT NULL,
  sha256 TEXT NOT NULL,
  size_bytes INTEGER NOT NULL,
  r2_key TEXT NOT NULL,
  PRIMARY KEY (run_id, path)
);
CREATE TABLE IF NOT EXISTS benchmark_results (
  run_id TEXT NOT NULL REFERENCES benchmark_runs(id),
  target TEXT NOT NULL,
  language TEXT NOT NULL,
  version TEXT,
  median_seconds REAL NOT NULL CHECK (median_seconds > 0),
  rounds INTEGER,
  math_mode TEXT,
  algorithm TEXT,
  explicit_simd INTEGER,
  precision TEXT,
  raw TEXT NOT NULL,
  PRIMARY KEY (run_id, target)
);
CREATE INDEX IF NOT EXISTS benchmark_results_target_idx ON benchmark_results(target, run_id);
CREATE INDEX IF NOT EXISTS benchmark_results_method_idx ON benchmark_results(math_mode, algorithm, explicit_simd, precision);

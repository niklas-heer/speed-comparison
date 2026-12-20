// Private benchmark archive: original artifact bytes in Cloudflare R2, an index
// of runs, artifacts and raw target results in Cloudflare D1. Git snapshots stay
// the source of truth; this archive never publishes or promotes results.
import {
  readFileSync,
  readdirSync,
  mkdtempSync,
  writeFileSync,
  rmSync,
} from "node:fs";
import { execFile } from "node:child_process";
import { createHash } from "node:crypto";
import { promisify } from "node:util";
import { fileURLToPath } from "node:url";
import os from "node:os";
import path from "node:path";
import { historyDir, runs, runData } from "../src/lib/results.mjs";

// D1 rejects SQL statements over 100 KB; stay well below it.
export const D1_STATEMENT_LIMIT = 100 * 1024;
export const STATEMENT_BUDGET = 80 * 1024;
export const BATCH_BYTES = 500 * 1024;
export const UPLOAD_CONCURRENCY = 8;
export const WRANGLER = ["--yes", "wrangler@4.176.0"];
export const schemaSql = readFileSync(
  new URL("./archive.sql", import.meta.url),
  "utf8",
);

const hash = (bytes) => createHash("sha256").update(bytes).digest("hex");
const byteLength = (text) => Buffer.byteLength(text, "utf8");
const contentTypes = {
  ".json": "application/json",
  ".csv": "text/csv; charset=utf-8",
  ".png": "image/png",
  ".txt": "text/plain; charset=utf-8",
  ".md": "text/markdown; charset=utf-8",
};
export const contentType = (file) =>
  contentTypes[path.extname(file)] ??
  (path.basename(file) === "SHA256SUMS"
    ? "text/plain; charset=utf-8"
    : "application/octet-stream");
export const r2Key = (runId, file) => `${runId}/${file}`;

export function snapshot(id) {
  const data = runData(id);
  const dir = path.join(historyDir, id);
  const walk = (base, prefix = "") =>
    readdirSync(base, { withFileTypes: true })
      .sort((a, b) => a.name.localeCompare(b.name))
      .flatMap((entry) => {
        const relative = prefix + entry.name;
        const absolute = path.join(base, entry.name);
        if (entry.isSymbolicLink())
          throw new Error("Symlinks are not archive artifacts");
        if (entry.isDirectory()) return walk(absolute, relative + "/");
        const contents = readFileSync(absolute);
        return [
          {
            path: relative,
            absolute,
            contents,
            size: contents.length,
            sha256: hash(contents),
            contentType: contentType(relative),
          },
        ];
      });
  const artifacts = walk(dir);
  return {
    data,
    artifacts,
    digest: hash(JSON.stringify(artifacts.map((a) => [a.path, a.sha256]))),
  };
}

export function sqlValue(value) {
  if (value === null || value === undefined) return "NULL";
  if (typeof value === "boolean") return value ? "1" : "0";
  if (typeof value === "number") {
    if (!Number.isFinite(value)) throw new Error("Non-finite SQL number");
    return String(value);
  }
  if (typeof value === "string") {
    if (value.includes("\0")) throw new Error("NUL byte in SQL text");
    return `'${value.replaceAll("'", "''")}'`;
  }
  throw new Error(`Unsupported SQL value: ${typeof value}`);
}
const insert = (table, row) =>
  `INSERT INTO ${table}(${Object.keys(row).join(",")}) VALUES(${Object.values(row).map(sqlValue).join(",")});`;

// Keep one JSON column within the statement budget. Only an oversized nested
// DevboxLock may be dropped: the unmodified bytes always stay in R2.
function fitJson(build, value, label) {
  const json = JSON.stringify(value);
  const statement = build(json);
  if (byteLength(statement) <= STATEMENT_BUDGET) return { json, statement };
  if (value && typeof value === "object" && "DevboxLock" in value) {
    const { DevboxLock: _omitted, ...rest } = value;
    const trimmedJson = JSON.stringify({ ...rest, _raw_in_r2: true });
    const trimmed = build(trimmedJson);
    if (byteLength(trimmed) <= STATEMENT_BUDGET)
      return { json: trimmedJson, statement: trimmed };
  }
  throw new Error(
    `D1 statement exceeds ${STATEMENT_BUDGET} bytes: ${label} (${byteLength(statement)} bytes)`,
  );
}

export function fitJsonStatement(build, value, label) {
  return fitJson(build, value, label).statement;
}

const recorded = (value) =>
  value === undefined || value === null || value === "unrecorded"
    ? null
    : value;
function integer(value, label) {
  if (value === undefined || value === null) return null;
  const n = Number(value);
  if (!Number.isSafeInteger(n)) throw new Error(`Invalid integer: ${label}`);
  return n;
}

function expectedRunRow({ data, digest }) {
  const base = {
    id: data.id,
    source_revision: data.revision ?? null,
    snapshot_sha256: digest,
  };
  const { json, statement } = fitJson(
    (metadata) => insert("benchmark_runs", { ...base, metadata }),
    data.metadata ?? {},
    `${data.id} metadata`,
  );
  return { row: { ...base, metadata: json }, statement };
}

function expectedResultRows({ data }) {
  return data.results
    .filter((r) => r.raw)
    .map((r) => {
      const base = {
        run_id: data.id,
        target: r.target,
        language: r.name,
        version: r.version ?? null,
        median_seconds: r.median,
        rounds: integer(r.rounds, `${data.id}/${r.target} rounds`),
        math_mode: recorded(r.math),
        algorithm: recorded(r.algorithm),
        explicit_simd: typeof r.simd === "boolean" ? (r.simd ? 1 : 0) : null,
        precision: recorded(r.precision),
      };
      const { json, statement } = fitJson(
        (raw) => insert("benchmark_results", { ...base, raw }),
        r.raw,
        `${data.id}/${r.target}`,
      );
      return { row: { ...base, raw: json }, statement };
    });
}

// All rows for one snapshot, run row first so foreign keys hold. No BEGIN or
// COMMIT: remote `wrangler d1 execute --file` rejects explicit transactions.
export function runStatements(entry) {
  const { data, artifacts } = entry;
  const statements = [
    expectedRunRow(entry).statement,
    ...artifacts.map((a) =>
      insert("benchmark_artifacts", {
        run_id: data.id,
        path: a.path,
        sha256: a.sha256,
        size_bytes: a.size,
        r2_key: r2Key(data.id, a.path),
      }),
    ),
    ...expectedResultRows(entry).map((r) => r.statement),
  ];
  for (const statement of statements)
    if (byteLength(statement) > STATEMENT_BUDGET)
      throw new Error(`D1 statement exceeds ${STATEMENT_BUDGET} bytes`);
  return statements;
}

// Group whole snapshots into SQL files of at most maxBytes; a larger snapshot
// gets a file of its own.
export function batchSql(entries, maxBytes = BATCH_BYTES) {
  const batches = [];
  let current = null;
  for (const entry of entries) {
    const sql = runStatements(entry).join("\n") + "\n";
    const size = byteLength(sql);
    if (!current || (current.entries.length && current.bytes + size > maxBytes))
      batches.push((current = { entries: [], sql: "", bytes: 0 }));
    current.entries.push(entry);
    current.sql += sql;
    current.bytes += size;
  }
  return batches;
}

export async function applySchema(adapter) {
  await adapter.execute(schemaSql);
}

export async function loadArchiveState(adapter, id) {
  const where = (column) =>
    id === undefined ? "" : ` WHERE ${column}=${sqlValue(id)}`;
  const saved = await adapter.query(
    `SELECT id, source_revision, snapshot_sha256, metadata FROM benchmark_runs${where("id")} ORDER BY id`,
  );
  const artifacts = await adapter.query(
    `SELECT run_id, path, sha256, size_bytes, r2_key FROM benchmark_artifacts${where("run_id")} ORDER BY run_id, path`,
  );
  const results = await adapter.query(
    `SELECT run_id, target, language, version, median_seconds, rounds, math_mode, algorithm, explicit_simd, precision FROM benchmark_results${where("run_id")} ORDER BY run_id, target`,
  );
  const state = new Map(
    saved.map((r) => [
      r.id,
      {
        source_revision: r.source_revision ?? null,
        snapshot_sha256: r.snapshot_sha256,
        metadata: r.metadata,
        artifacts: [],
        results: [],
      },
    ]),
  );
  for (const a of artifacts) {
    const run = state.get(a.run_id);
    if (!run) throw new Error(`Archive integrity mismatch: ${a.run_id}`);
    run.artifacts.push(a);
  }
  const runsWithResults = new Set();
  for (const r of results) {
    const run = state.get(r.run_id);
    if (!run) throw new Error(`Archive integrity mismatch: ${r.run_id}`);
    run.results.push(r);
    runsWithResults.add(r.run_id);
  }
  // Fetch raw JSON per run so D1 response payloads stay bounded as history grows.
  await mapLimit([...runsWithResults], UPLOAD_CONCURRENCY, async (runId) => {
    const raws = await adapter.query(
      `SELECT target, raw FROM benchmark_results WHERE run_id=${sqlValue(runId)} ORDER BY target`,
    );
    const byTarget = new Map(raws.map((row) => [row.target, row.raw]));
    const run = state.get(runId);
    for (const r of run.results) r.raw = byTarget.get(r.target);
  });
  return state;
}

const nullableNumber = (value) =>
  value === null || value === undefined ? null : Number(value);

// An archived run must match the local snapshot digest, metadata, artifacts,
// and indexed result rows.
export function verifyArchived(entry, saved) {
  const id = entry.data.id;
  if (saved.snapshot_sha256 !== entry.digest)
    throw new Error(`Immutable snapshot changed: ${id}`);
  const expectedRun = expectedRunRow(entry).row;
  if (
    (saved.source_revision ?? null) !== expectedRun.source_revision ||
    saved.metadata !== expectedRun.metadata
  )
    throw new Error(`Archive integrity mismatch: ${id}`);

  const expectedArtifacts = new Map(entry.artifacts.map((a) => [a.path, a]));
  const seenArtifacts = new Set();
  const artifactsMatch =
    saved.artifacts.length === entry.artifacts.length &&
    saved.artifacts.every((s) => {
      const a = expectedArtifacts.get(s.path);
      if (!a || seenArtifacts.has(s.path)) return false;
      seenArtifacts.add(s.path);
      return (
        s.sha256 === a.sha256 &&
        Number(s.size_bytes) === a.size &&
        s.r2_key === r2Key(id, a.path)
      );
    });
  if (!artifactsMatch) throw new Error(`Archive integrity mismatch: ${id}`);

  const expectedResultsList = expectedResultRows(entry).map((r) => r.row);
  const expectedResults = new Map(
    expectedResultsList.map((r) => [r.target, r]),
  );
  const seenResults = new Set();
  const resultsMatch =
    saved.results.length === expectedResultsList.length &&
    saved.results.every((s) => {
      const r = expectedResults.get(s.target);
      if (!r || seenResults.has(s.target)) return false;
      seenResults.add(s.target);
      return (
        s.language === r.language &&
        (s.version ?? null) === r.version &&
        Number(s.median_seconds) === r.median_seconds &&
        nullableNumber(s.rounds) === r.rounds &&
        (s.math_mode ?? null) === r.math_mode &&
        (s.algorithm ?? null) === r.algorithm &&
        nullableNumber(s.explicit_simd) === r.explicit_simd &&
        (s.precision ?? null) === r.precision &&
        s.raw === r.raw
      );
    });
  if (!resultsMatch) throw new Error(`Archive integrity mismatch: ${id}`);
}

export async function mapLimit(items, limit, fn) {
  let next = 0;
  let failed = false;
  const worker = async () => {
    while (!failed && next < items.length) {
      const index = next++;
      try {
        await fn(items[index], index);
      } catch (error) {
        failed = true;
        throw error;
      }
    }
  };
  await Promise.all(
    Array.from({ length: Math.min(limit, items.length) }, worker),
  );
}

async function uploadArtifacts(adapter, entries, concurrency) {
  const uploads = entries.flatMap((e) =>
    e.artifacts.map((a) => ({ key: r2Key(e.data.id, a.path), artifact: a })),
  );
  await mapLimit(uploads, concurrency, ({ key, artifact }) =>
    adapter.putObject(key, artifact),
  );
}

// Import one snapshot. Uploads to R2 finish before D1 rows are written, so an
// interrupted upload never leaves a run that looks complete.
export async function importSnapshot(
  adapter,
  entry,
  { state, concurrency = UPLOAD_CONCURRENCY } = {},
) {
  const archived = (
    state ?? (await loadArchiveState(adapter, entry.data.id))
  ).get(entry.data.id);
  if (archived) {
    verifyArchived(entry, archived);
    return false;
  }
  const sql = runStatements(entry).join("\n") + "\n";
  await uploadArtifacts(adapter, [entry], concurrency);
  await adapter.execute(sql);
  return true;
}

export async function importArchive(
  adapter,
  entries,
  {
    batchBytes = BATCH_BYTES,
    concurrency = UPLOAD_CONCURRENCY,
    log = () => {},
  } = {},
) {
  const state = await loadArchiveState(adapter);
  // Check every archived run before the first upload or write.
  const fresh = entries.filter((entry) => {
    const archived = state.get(entry.data.id);
    if (archived) verifyArchived(entry, archived);
    return !archived;
  });
  const batches = batchSql(fresh, batchBytes);
  for (const [index, batch] of batches.entries()) {
    await uploadArtifacts(adapter, batch.entries, concurrency);
    await adapter.execute(batch.sql);
    log(
      `batch ${index + 1}/${batches.length}: ${batch.entries.length} runs, ${batch.bytes} SQL bytes`,
    );
  }
  const after = await loadArchiveState(adapter);
  for (const entry of entries) {
    const archived = after.get(entry.data.id);
    if (!archived)
      throw new Error(`Archive integrity mismatch: ${entry.data.id}`);
    verifyArchived(entry, archived);
  }
  return { imported: fresh.length, verified: entries.length };
}

// Check D1 manifests against local snapshots and, with objects, hash every R2
// object. Archived runs absent from this checkout are counted, not rejected.
export async function verifyArchive(
  adapter,
  entries,
  { objects = true, concurrency = UPLOAD_CONCURRENCY } = {},
) {
  const state = await loadArchiveState(adapter);
  for (const entry of entries) {
    const archived = state.get(entry.data.id);
    if (!archived) throw new Error(`Archive is missing run: ${entry.data.id}`);
    verifyArchived(entry, archived);
  }
  const checks = objects
    ? entries.flatMap((e) => e.artifacts.map((a) => ({ id: e.data.id, a })))
    : [];
  await mapLimit(checks, concurrency, async ({ id, a }) => {
    const bytes = await adapter.getObject(r2Key(id, a.path));
    if (!bytes || bytes.length !== a.size || hash(bytes) !== a.sha256)
      throw new Error(`Archive integrity mismatch: ${id} (${a.path})`);
  });
  const local = new Set(entries.map((e) => e.data.id));
  return {
    verified: entries.length,
    objects: checks.length,
    unknown: [...state.keys()].filter((id) => !local.has(id)).length,
  };
}

function parseWranglerJson(stdout) {
  try {
    return JSON.parse(stdout);
  } catch {
    const start = stdout.search(/^\s*\[/m);
    if (start < 0) throw new Error("Wrangler returned no JSON");
    return JSON.parse(stdout.slice(start));
  }
}

const execFileAsync = promisify(execFile);
// Only idempotent calls (D1 reads, R2 put/get of identical bytes) may retry;
// D1 writes run once so a partial failure surfaces on the next import.
async function runWrangler(args, { encoding = "utf8", attempts = 1 } = {}) {
  for (let attempt = 1; ; attempt++) {
    try {
      const { stdout } = await execFileAsync("npx", [...WRANGLER, ...args], {
        encoding,
        maxBuffer: 256 * 1024 * 1024,
        env: { ...process.env, WRANGLER_SEND_METRICS: "false" },
      });
      return stdout;
    } catch (error) {
      if (attempt < attempts) {
        await new Promise((resolve) => setTimeout(resolve, 1000 * attempt));
        continue;
      }
      const detail = String(error.stderr || error.stdout || error.message)
        .trim()
        .split("\n")
        .filter((line) => line.trim() && !line.includes("Logs were written"))
        .slice(-5)
        .join("\n");
      throw new Error(
        `wrangler ${args.slice(0, 4).join(" ")} failed (exit ${error.code ?? error.signal}, ${attempt} attempts): ${detail}`,
      );
    }
  }
}

// Wrangler authenticates through its own login or CLOUDFLARE_API_TOKEN; only
// resource names are configured here.
export function wranglerAdapter({
  database = process.env.CLOUDFLARE_D1_DATABASE || "speed-comparison",
  bucket = process.env.CLOUDFLARE_R2_BUCKET || "speed-comparison-archive",
  run = runWrangler,
} = {}) {
  return {
    database,
    bucket,
    async query(sql) {
      const output = parseWranglerJson(
        await run(
          ["d1", "execute", database, "--remote", "--json", "--command", sql],
          { attempts: 3 },
        ),
      );
      return output.flatMap((result) => {
        if (result.success === false) throw new Error("D1 query failed");
        return result.results ?? [];
      });
    },
    async execute(sql) {
      const dir = mkdtempSync(path.join(os.tmpdir(), "speed-archive-"));
      const file = path.join(dir, "batch.sql");
      try {
        writeFileSync(file, sql);
        await run([
          "d1",
          "execute",
          database,
          "--remote",
          "--yes",
          "--file",
          file,
        ]);
      } finally {
        rmSync(dir, { recursive: true, force: true });
      }
    },
    async putObject(key, artifact) {
      await run(
        [
          "r2",
          "object",
          "put",
          `${bucket}/${key}`,
          "--file",
          artifact.absolute,
          "--remote",
          "--content-type",
          artifact.contentType,
        ],
        { attempts: 3 },
      );
    },
    async getObject(key) {
      return run(
        ["r2", "object", "get", `${bucket}/${key}`, "--remote", "--pipe"],
        {
          encoding: "buffer",
          attempts: 3,
        },
      );
    },
  };
}

async function main() {
  const mode = process.argv[2];
  if (!["plan", "import", "verify"].includes(mode))
    throw new Error("Usage: npm run archive -- plan|import|verify");
  const entries = runs.map((r) => snapshot(r.id));
  if (mode === "plan") {
    // Local only: no network or Cloudflare calls.
    console.log(
      JSON.stringify(
        entries.map((s) => ({
          id: s.data.id,
          artifacts: s.artifacts.length,
          results: s.data.results.filter((r) => r.raw).length,
          sha256: s.digest,
        })),
        null,
        2,
      ),
    );
    return;
  }
  const adapter = wranglerAdapter();
  const log = (line) => console.error(line);
  if (mode === "import") {
    await applySchema(adapter);
    console.log(JSON.stringify(await importArchive(adapter, entries, { log })));
    return;
  }
  console.log(JSON.stringify(await verifyArchive(adapter, entries)));
}
if (process.argv[1] === fileURLToPath(import.meta.url))
  main().catch((error) => {
    console.error(error.message);
    process.exitCode = 1;
  });

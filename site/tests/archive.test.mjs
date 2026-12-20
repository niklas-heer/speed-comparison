import { test } from "node:test";
import assert from "node:assert/strict";
import { DatabaseSync } from "node:sqlite";
import {
  STATEMENT_BUDGET,
  applySchema,
  batchSql,
  importArchive,
  importSnapshot,
  runStatements,
  snapshot,
  verifyArchive,
  wranglerAdapter,
} from "../scripts/archive.mjs";
import { runs } from "../src/lib/results.mjs";

const modernId = "2026-09-05T193245";
const modern = snapshot(modernId);
const legacy = snapshot(runs.at(-1).id);

// Same adapter contract as the Wrangler one: D1 via node:sqlite (foreign keys
// enforced, like D1) and R2 as an in-memory map.
function memoryArchive() {
  const db = new DatabaseSync(":memory:");
  const objects = new Map();
  const calls = [];
  return {
    db,
    objects,
    calls,
    async query(sql) {
      return db.prepare(sql).all();
    },
    async execute(sql) {
      assert.doesNotMatch(sql, /^\s*(BEGIN|COMMIT|ROLLBACK)\b/im);
      calls.push("execute");
      db.exec(sql);
    },
    async putObject(key, artifact) {
      calls.push(`put ${key}`);
      objects.set(key, Buffer.from(artifact.contents));
    },
    async getObject(key) {
      return objects.get(key);
    },
  };
}
const count = (archive, table) =>
  archive.db.prepare(`SELECT COUNT(*) AS n FROM ${table}`).get().n;
async function schemaArchive() {
  const archive = memoryArchive();
  await applySchema(archive);
  archive.calls.length = 0;
  return archive;
}

test("schema applies twice and enforces D1 constraints", async () => {
  const archive = memoryArchive();
  await applySchema(archive);
  await applySchema(archive);
  const { db } = archive;
  db.exec(
    "INSERT INTO benchmark_runs(id,snapshot_sha256,metadata) VALUES('r','d','{}')",
  );
  assert.match(
    db.prepare("SELECT imported_at FROM benchmark_runs").get().imported_at,
    /^\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}Z$/,
  );
  const result = (median) =>
    `INSERT INTO benchmark_results(run_id,target,language,median_seconds,raw) VALUES('r','c','C',${median},'{}')`;
  assert.throws(() => db.exec(result(0)), /CHECK constraint/);
  assert.throws(() => db.exec(result(-1)), /CHECK constraint/);
  db.exec(result(0.5));
  assert.throws(() => db.exec(result(0.6)), /UNIQUE constraint/);
  assert.throws(
    () =>
      db.exec(
        "INSERT INTO benchmark_runs(id,snapshot_sha256,metadata) VALUES('r','e','{}')",
      ),
    /UNIQUE constraint/,
  );
  assert.throws(
    () =>
      db.exec(
        "INSERT INTO benchmark_artifacts(run_id,path,sha256,size_bytes,r2_key) VALUES('missing','a','s',1,'k')",
      ),
    /FOREIGN KEY constraint/,
  );
  const indexes = db
    .prepare(
      "SELECT name FROM sqlite_master WHERE type='index' AND name LIKE 'benchmark_%'",
    )
    .all()
    .map((r) => r.name)
    .sort();
  assert.deepEqual(indexes, [
    "benchmark_results_method_idx",
    "benchmark_results_target_idx",
  ]);
});

test("import uploads every original artifact before writing D1 rows", async () => {
  const archive = await schemaArchive();
  assert.equal(await importSnapshot(archive, modern), true);
  const uploads = archive.calls.filter((c) => c.startsWith("put "));
  assert.equal(uploads.length, modern.artifacts.length);
  assert.equal(archive.calls.indexOf("execute"), uploads.length); // Uploads first.
  for (const a of modern.artifacts)
    assert.deepEqual(archive.objects.get(`${modernId}/${a.path}`), a.contents);
  assert.equal(count(archive, "benchmark_runs"), 1);
  assert.equal(count(archive, "benchmark_artifacts"), modern.artifacts.length);
  assert.equal(count(archive, "benchmark_results"), 75);
  const run = archive.db.prepare("SELECT * FROM benchmark_runs").get();
  assert.equal(run.snapshot_sha256, modern.digest);
  assert.equal(run.source_revision, modern.data.revision);
  assert.deepEqual(JSON.parse(run.metadata), modern.data.metadata);
  const raw = archive.db
    .prepare(
      "SELECT path,sha256,size_bytes,r2_key FROM benchmark_artifacts WHERE path='raw/go.json'",
    )
    .get();
  const go = modern.artifacts.find((a) => a.path === "raw/go.json");
  assert.deepEqual(
    { ...raw },
    {
      path: "raw/go.json",
      sha256: go.sha256,
      size_bytes: go.size,
      r2_key: `${modernId}/raw/go.json`,
    },
  );
  const c = archive.db
    .prepare("SELECT * FROM benchmark_results WHERE target='c'")
    .get();
  assert.equal(c.language, "C (gcc)");
  assert.equal(c.rounds, 1000000000);
  assert.equal(c.math_mode, "relaxed");
  assert.equal(c.algorithm, "leibniz-series");
  assert.equal(c.explicit_simd, 0);
  assert.ok(c.median_seconds > 0);
  const cRaw = modern.artifacts.find((a) => a.path === "raw/c.json");
  assert.deepEqual(JSON.parse(c.raw), JSON.parse(cRaw.contents));
  const methods = archive.db
    .prepare(
      "SELECT COUNT(*) AS n FROM benchmark_results WHERE math_mode IS NOT NULL AND algorithm IS NOT NULL AND explicit_simd IS NOT NULL",
    )
    .get().n;
  assert.equal(methods, 75);
  assert.ok(
    archive.db
      .prepare(
        "SELECT COUNT(*) AS n FROM benchmark_results WHERE explicit_simd=1",
      )
      .get().n > 0,
  );
});

test("repeat import is idempotent and verifies stored objects", async () => {
  const archive = await schemaArchive();
  assert.deepEqual(await importArchive(archive, [modern, legacy]), {
    imported: 2,
    verified: 2,
  });
  const writes = archive.calls.length;
  assert.equal(await importSnapshot(archive, modern), false);
  assert.deepEqual(await importArchive(archive, [modern, legacy]), {
    imported: 0,
    verified: 2,
  });
  assert.equal(archive.calls.length, writes); // No uploads or SQL on repeat.
  assert.equal(count(archive, "benchmark_runs"), 2);
  assert.equal(
    count(archive, "benchmark_artifacts"),
    modern.artifacts.length + legacy.artifacts.length,
  );
  assert.deepEqual(await verifyArchive(archive, [modern, legacy]), {
    verified: 2,
    objects: modern.artifacts.length + legacy.artifacts.length,
    unknown: 0,
  });
  assert.deepEqual(await verifyArchive(archive, [legacy], { objects: false }), {
    verified: 1,
    objects: 0,
    unknown: 1,
  });
});

test("conflicting snapshot digest is rejected before any upload or write", async () => {
  const archive = await schemaArchive();
  archive.db.exec(
    `INSERT INTO benchmark_runs(id,snapshot_sha256,metadata) VALUES('${modernId}','different','{}')`,
  );
  await assert.rejects(
    () => importSnapshot(archive, modern),
    /Immutable snapshot changed: 2026-09-05T193245/,
  );
  await assert.rejects(
    () => importArchive(archive, [legacy, modern]),
    /Immutable snapshot changed/,
  );
  assert.deepEqual(archive.calls, []);
  assert.equal(archive.objects.size, 0);
  assert.equal(count(archive, "benchmark_runs"), 1);
  assert.equal(count(archive, "benchmark_artifacts"), 0);
});

test("tampered D1 manifests and R2 objects are rejected loudly", async (t) => {
  const tamper = {
    "changed hash":
      "UPDATE benchmark_artifacts SET sha256=replace(sha256,substr(sha256,1,1),'x') WHERE path='raw/go.json'",
    "changed size":
      "UPDATE benchmark_artifacts SET size_bytes=size_bytes+1 WHERE path='raw/go.json'",
    "changed key":
      "UPDATE benchmark_artifacts SET r2_key='elsewhere' WHERE path='raw/go.json'",
    "missing artifact row":
      "DELETE FROM benchmark_artifacts WHERE path='raw/go.json'",
    "extra artifact row": `INSERT INTO benchmark_artifacts VALUES('${modernId}','extra','s',1,'${modernId}/extra')`,
    "deleted all result rows": `DELETE FROM benchmark_results WHERE run_id='${modernId}'`,
    "missing result row": `DELETE FROM benchmark_results WHERE run_id='${modernId}' AND target='go'`,
    "extra result row": `INSERT INTO benchmark_results(run_id,target,language,median_seconds,raw) VALUES('${modernId}','phantom','Phantom',1.0,'{}')`,
    "changed result median": `UPDATE benchmark_results SET median_seconds=median_seconds+0.5 WHERE run_id='${modernId}' AND target='go'`,
    "changed result math mode": `UPDATE benchmark_results SET math_mode='relaxed' WHERE run_id='${modernId}' AND target='go'`,
    "changed result raw json": `UPDATE benchmark_results SET raw='{}' WHERE run_id='${modernId}' AND target='go'`,
    "changed run source_revision": `UPDATE benchmark_runs SET source_revision='deadbeef' WHERE id='${modernId}'`,
    "changed run metadata": `UPDATE benchmark_runs SET metadata='{}' WHERE id='${modernId}'`,
  };
  for (const [name, sql] of Object.entries(tamper))
    await t.test(name, async () => {
      const archive = await schemaArchive();
      await importSnapshot(archive, modern);
      archive.db.exec(sql);
      const writes = archive.calls.length;
      await assert.rejects(
        () => importSnapshot(archive, modern),
        /Archive integrity mismatch: 2026-09-05T193245/,
      );
      await assert.rejects(
        () => verifyArchive(archive, [modern]),
        /Archive integrity mismatch/,
      );
      assert.equal(archive.calls.length, writes);
    });
  await t.test("changed R2 object", async () => {
    const archive = await schemaArchive();
    await importSnapshot(archive, modern);
    archive.objects.set(`${modernId}/raw/go.json`, Buffer.from("{}"));
    await assert.rejects(
      () => verifyArchive(archive, [modern]),
      /Archive integrity mismatch: 2026-09-05T193245 \(raw\/go.json\)/,
    );
  });
});

test("oversized DevboxLock is omitted from D1 only, keeping valid JSON", () => {
  const target = modern.data.results.find((r) => r.raw);
  const huge = {
    ...modern,
    data: {
      ...modern.data,
      results: [
        {
          ...target,
          raw: { ...target.raw, DevboxLock: { lock: "x".repeat(200_000) } },
        },
      ],
    },
  };
  const statements = runStatements(huge);
  const result = statements.at(-1);
  assert.ok(Buffer.byteLength(result) <= STATEMENT_BUDGET);
  const db = new DatabaseSync(":memory:");
  db.exec(
    "CREATE TABLE benchmark_runs(id,source_revision,snapshot_sha256,metadata); CREATE TABLE benchmark_artifacts(run_id,path,sha256,size_bytes,r2_key); CREATE TABLE benchmark_results(run_id,target,language,version,median_seconds,rounds,math_mode,algorithm,explicit_simd,precision,raw)",
  );
  db.exec(statements.join("\n"));
  const raw = JSON.parse(
    db.prepare("SELECT raw FROM benchmark_results").get().raw,
  );
  assert.equal(raw._raw_in_r2, true);
  assert.equal(raw.DevboxLock, undefined);
  assert.equal(raw.Target, target.raw.Target);
  const unsplittable = {
    ...huge,
    data: {
      ...huge.data,
      results: [
        { ...target, raw: { ...target.raw, Command: "x".repeat(200_000) } },
      ],
    },
  };
  assert.throws(() => runStatements(unsplittable), /D1 statement exceeds/);
});

test("every archived statement and batch stays within D1 limits", () => {
  const all = runs.map((r) => snapshot(r.id));
  let largest = 0;
  for (const entry of all)
    for (const statement of runStatements(entry))
      largest = Math.max(largest, Buffer.byteLength(statement));
  assert.ok(largest < STATEMENT_BUDGET, `largest statement ${largest} bytes`);
  const batches = batchSql(all);
  assert.equal(batches.flatMap((b) => b.entries).length, all.length);
  for (const batch of batches) {
    assert.doesNotMatch(batch.sql, /^\s*(BEGIN|COMMIT)\b/im);
    assert.ok(batch.entries.length === 1 || batch.bytes <= 500 * 1024);
  }
});

test("Wrangler adapter passes resource names and SQL as arguments", async () => {
  const calls = [];
  const adapter = wranglerAdapter({
    database: "db",
    bucket: "bucket",
    run: async (args) => {
      calls.push(args);
      return '[{"results":[{"id":"a"}],"success":true}]';
    },
  });
  assert.deepEqual(await adapter.query("SELECT 1"), [{ id: "a" }]);
  await adapter.execute("SELECT 1;");
  await adapter.putObject("run/raw/c.json", {
    absolute: "/abs/c.json",
    contentType: "application/json",
  });
  assert.deepEqual(calls[0], [
    "d1",
    "execute",
    "db",
    "--remote",
    "--json",
    "--command",
    "SELECT 1",
  ]);
  assert.deepEqual(calls[1].slice(0, 6), [
    "d1",
    "execute",
    "db",
    "--remote",
    "--yes",
    "--file",
  ]);
  assert.deepEqual(calls[2], [
    "r2",
    "object",
    "put",
    "bucket/run/raw/c.json",
    "--file",
    "/abs/c.json",
    "--remote",
    "--content-type",
    "application/json",
  ]);
});

test("method columns record precision and SIMD from raw metadata", async () => {
  const target = modern.data.results.find((r) => r.target === "c");
  const entry = {
    ...modern,
    data: {
      ...modern.data,
      results: [
        { ...target, simd: true, precision: "f32", math: "unrecorded" },
      ],
    },
  };
  const archive = await schemaArchive();
  await importSnapshot(archive, entry);
  const row = archive.db
    .prepare(
      "SELECT math_mode,algorithm,explicit_simd,precision FROM benchmark_results",
    )
    .get();
  assert.deepEqual(
    { ...row },
    {
      math_mode: null,
      algorithm: "leibniz-series",
      explicit_simd: 1,
      precision: "f32",
    },
  );
});

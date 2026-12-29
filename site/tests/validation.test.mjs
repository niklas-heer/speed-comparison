import { test } from "node:test";
import assert from "node:assert/strict";
import {
  mkdtempSync,
  mkdirSync,
  writeFileSync,
  readFileSync,
  readdirSync,
  rmSync,
} from "node:fs";
import { tmpdir } from "node:os";
import path from "node:path";
import { codeToHtml } from "shiki";
import {
  runs,
  runData,
  isModernRun,
  historyDir,
  searchText,
  releaseTags,
  iconName,
  sourceLanguage,
  isStandardComparison,
  precisionLabel,
} from "../src/lib/results.mjs";
import { GET as fontLicenses } from "../src/pages/font-licenses.txt.ts";

const repoRoot = path.resolve(import.meta.dirname, "../..");
const modernId = "2026-10-01T120000";
const legacyId = "2024-01-01T120000";

// Build a throwaway history tree so each case controls exactly one defect.
function fixture(id, { summary, raw = {} } = {}) {
  const root = mkdtempSync(path.join(tmpdir(), "speed-site-"));
  const roots = {
    history: path.join(root, "history"),
    evidence: path.join(root, "evidence"),
    images: path.join(root, "images"),
  };
  const dir = path.join(roots.history, id);
  mkdirSync(dir, { recursive: true });
  if (summary !== undefined)
    writeFileSync(
      path.join(dir, "combined_results.json"),
      typeof summary === "string" ? summary : JSON.stringify(summary),
    );
  if (Object.keys(raw).length) mkdirSync(path.join(dir, "raw"));
  for (const [name, value] of Object.entries(raw))
    writeFileSync(path.join(dir, "raw", name), JSON.stringify(value));
  return { roots, cleanup: () => rmSync(root, { recursive: true }) };
}
const row = (target) => ({ name: target, target, version: "1.0", median: 1 });
const rawFor = (target) => ({ Target: target, Median: "1.5s" });
function withFixture(id, options, check) {
  const { roots, cleanup } = fixture(id, options);
  try {
    check(roots);
  } finally {
    cleanup();
  }
}

test("every published snapshot still loads, including all legacy exports", () => {
  assert.ok(runs.length >= 110);
  for (const run of runs) assert.doesNotThrow(() => runData(run.id), run.id);
  assert.equal(isModernRun("2026-09-05T193245", historyDir), true);
  assert.equal(
    isModernRun("2022-10-15T164557", path.join(historyDir, "2022-10-15T164557")),
    false,
  );
});

test("a complete modern snapshot loads from its raw evidence", () => {
  withFixture(
    modernId,
    { summary: [row("go")], raw: { "go.json": rawFor("go") } },
    (roots) => {
      const data = runData(modernId, roots);
      assert.equal(data.results.length, 1);
      assert.equal(data.results[0].median, 1.5);
    },
  );
});

test("modern snapshots fail loudly instead of becoming empty reports", () => {
  const cases = [
    [{}, /missing combined_results\.json/],
    [{ summary: "{not json" }, /unreadable combined_results\.json/],
    [{ summary: { go: row("go") } }, /must be a non-empty list/],
    [{ summary: [] }, /must be a non-empty list/],
    [{ summary: [null] }, /row 0 is not an object/],
    [
      { summary: [row("go"), { name: "Go", median: 1 }], raw: { "go.json": rawFor("go") } },
      /row 1 has no target/,
    ],
    [
      { summary: [row("go"), row("rust")], raw: { "go.json": rawFor("go") } },
      /missing raw evidence raw\/rust\.json/,
    ],
    [
      {
        summary: [row("go")],
        raw: { "go.json": rawFor("go"), "zig.json": rawFor("zig") },
      },
      /raw evidence without a summary row: zig\.json/,
    ],
  ];
  for (const [options, message] of cases)
    withFixture(modernId, options, (roots) =>
      assert.throws(() => runData(modernId, roots), message),
    );
});

test("a raw evidence directory marks a snapshot as modern regardless of date", () => {
  withFixture(
    legacyId,
    { summary: [row("go"), row("rust")], raw: { "go.json": rawFor("go") } },
    (roots) => assert.throws(() => runData(legacyId, roots), /raw\/rust\.json/),
  );
});

test("legacy snapshots keep their lenient fallback", () => {
  withFixture(legacyId, {}, (roots) =>
    assert.deepEqual(runData(legacyId, roots).results, []),
  );
  withFixture(
    legacyId,
    { summary: [{ name: "Go", median: 1000 }] },
    (roots) => assert.deepEqual(runData(legacyId, roots).results, []),
  );
  withFixture(legacyId, { summary: [row("go")] }, (roots) => {
    const [go] = runData(legacyId, roots).results;
    assert.equal(go.raw, null);
    assert.equal(go.median, 0.001);
  });
});

test("search covers displayed versions, packages, flakes and release tags", () => {
  const latest = runData("2026-09-05T193245");
  const go = latest.results.find((r) => r.target === "go");
  assert.match(searchText(go), /\b1\.25\.5\b/);
  assert.match(searchText(go), /go@1\.25\.5/);
  const nightly = latest.results.find((r) => r.target === "rust-nightly");
  assert.ok(searchText(nightly).includes(nightly.version));
  assert.ok(searchText(nightly).includes("github:nix-community/fenix/"));
  const setup = [
    "curl --fail --location --retry 3 -o goose.tar.gz https://github.com/aardappel/goose/releases/download/v2026.6/goose-v2026.6-linux-x64.tar.gz",
    "tar -xzf goose.tar.gz",
  ].join("\n");
  assert.deepEqual(releaseTags(setup), [
    { repo: "aardappel/goose", tag: "v2026.6" },
  ]);
  assert.deepEqual(releaseTags(undefined), []);
  const goose = searchText({
    name: "Goose",
    target: "goose",
    version: "2026.6",
    raw: { Nixpkgs: [], NixFlakes: [], NixSetup: setup },
  });
  for (const term of ["goose", "2026.6", "v2026.6", "aardappel/goose@v2026.6"])
    assert.ok(goose.includes(term), term);
  // Historical summaries use snake_case fields.
  assert.match(
    searchText({ name: "C", target: "c", summary: { nixpkgs: ["gcc@13"] } }),
    /gcc@13/,
  );
});

test("the standard comparison is the direct, default-math, non-SIMD f64 cohort", () => {
  const september = runData("2026-09-05T193245").results;
  const standard = september.filter(isStandardComparison).map((r) => r.target);
  // Checked against the recorded fields, not the helper, so the two cannot drift together.
  const expected = september
    .filter(
      ({ raw }) =>
        raw.MathMode === "compiler-default" &&
        raw.Algorithm === "leibniz-series" &&
        raw.ExplicitSIMD === false &&
        raw.Precision !== "mixed-f32-f64",
    )
    .map((r) => r.target);
  assert.deepEqual(standard, expected);
  assert.equal(standard.length, 47);
  for (const target of ["go", "rust", "java"])
    assert.ok(standard.includes(target), target);
  // Relaxed math, explicit SIMD, paired terms and batched sums all stay out.
  for (const target of [
    "c",
    "rust-fastmath",
    "rust-simd",
    "zig-simd",
    "swift",
    "r",
    "octave-vectorised",
  ]) {
    assert.ok(september.some((r) => r.target === target), target);
    assert.ok(!standard.includes(target), target);
  }
  const base = {
    math: "compiler-default",
    algorithm: "leibniz-series",
    simd: false,
    precision: "f64",
  };
  assert.equal(isStandardComparison(base), true);
  assert.equal(isStandardComparison({ ...base, precision: null }), true);
  for (const change of [
    { precision: "mixed-f32-f64" },
    { math: "relaxed" },
    { simd: true },
    { algorithm: "paired-terms" },
    { algorithm: "bounded-vector-sum" },
    // Legacy rows that never recorded their methodology.
    { math: "unrecorded" },
    { algorithm: "unrecorded" },
    { simd: null },
  ])
    assert.equal(isStandardComparison({ ...base, ...change }), false, JSON.stringify(change));
});

test("mixed precision rows get a badge, search terms and leave the standard cohort", () => {
  const raw = (target, Precision) => ({
    Target: target,
    Median: "1.5s",
    MathMode: "compiler-default",
    Algorithm: "leibniz-series",
    ExplicitSIMD: false,
    Precision,
  });
  withFixture(
    modernId,
    {
      summary: [row("goose"), row("go")],
      raw: {
        "goose.json": raw("goose", "mixed-f32-f64"),
        "go.json": raw("go", "f64"),
      },
    },
    (roots) => {
      const { results } = runData(modernId, roots);
      const goose = results.find((r) => r.target === "goose");
      const go = results.find((r) => r.target === "go");
      assert.equal(goose.precision, "mixed-f32-f64");
      assert.equal(precisionLabel(goose.precision), "Mixed f32/f64");
      assert.equal(precisionLabel(go.precision), null);
      assert.equal(precisionLabel(null), null);
      assert.equal(isStandardComparison(goose), false);
      assert.equal(isStandardComparison(go), true);
      for (const term of ["mixed-f32-f64", "mixed f32/f64", "mixed precision"])
        assert.ok(searchText(goose).includes(term), term);
      assert.ok(!searchText(go).includes("mixed"));
    },
  );
});

test("variant targets resolve to their language icon; unknown ones fall back", () => {
  const icons = new Set(
    readdirSync(path.join(repoRoot, "icons"))
      .filter((f) => f.endsWith(".png"))
      .map((f) => f.slice(0, -4)),
  );
  for (const [target, icon] of [
    ["csharp-avx512", "csharp"],
    ["odin-simd", "odin"],
    ["cpython-paired-terms", "python"],
    ["cpp-avx2", "cplusplus"],
    ["objc", "objectivec"],
    ["sbcl-simd", "lisp"],
    ["luajit", "lua"],
    ["deno", "denojs"],
    ["blood-simd", "blood"],
    ["holyc", "holyc"],
  ]) {
    assert.equal(iconName(target), icon);
    assert.ok(icons.has(icon), icon);
  }
  for (const target of ["strict", "goose", "zebra"])
    assert.equal(icons.has(iconName(target)), false, target);
});

test("unsupported source languages render as exact plain text", async () => {
  assert.equal(sourceLanguage("src/leibniz.strict", "strict"), "text");
  assert.equal(sourceLanguage("src/leibniz.goose", "goose"), "text");
  assert.equal(sourceLanguage("src/leibniz.zbr", "zebra"), "text");
  assert.equal(sourceLanguage("src/Makefile", "x"), "text");
  assert.equal(sourceLanguage("src/constructor", "x"), "text");
  assert.equal(sourceLanguage("src/leibniz.m", "objc"), "objective-c");
  assert.equal(sourceLanguage("src/leibniz.go", "go"), "go");
  assert.equal(sourceLanguage("src/leibniz.blood", "blood"), "rust");
  assert.equal(sourceLanguage("src/leibniz.HC", "holyc"), "c");
  const decode = (html) =>
    html
      .replace(/<[^>]+>/g, "")
      .replace(/&#x([0-9a-f]+);/gi, (_, n) => String.fromCodePoint(parseInt(n, 16)))
      .replace(/&#(\d+);/g, (_, n) => String.fromCodePoint(Number(n)))
      .replaceAll("&lt;", "<")
      .replaceAll("&gt;", ">")
      .replaceAll("&quot;", '"')
      .replaceAll("&amp;", "&");
  for (const file of ["leibniz.strict", "leibniz.goose", "leibniz.zbr", "leibniz.blood", "leibniz.HC"]) {
    const code = readFileSync(path.join(repoRoot, "src", file), "utf8");
    const html = await codeToHtml(code, {
      lang: sourceLanguage(file, ""),
      themes: { light: "github-light", dark: "github-dark" },
    });
    assert.equal(decode(html), code, file);
  }
  const tricky = "\tif a < b && c > \"d\" {\n  x = 'y' # 1 & 2  \n}";
  const html = await codeToHtml(tricky, {
    lang: "text",
    themes: { light: "github-light", dark: "github-dark" },
  });
  assert.equal(decode(html), tricky);
});

test("the font license page serves both OFL notices as plain text", async () => {
  const response = fontLicenses();
  assert.equal(
    response.headers.get("Content-Type"),
    "text/plain; charset=utf-8",
  );
  const text = await response.text();
  assert.match(text, /Copyright 2016 The Inter Project Authors/);
  assert.match(text, /Copyright 2024 The Geist Project Authors/);
  assert.equal(text.match(/SIL Open Font License, Version 1\.1/g).length >= 2, true);
});

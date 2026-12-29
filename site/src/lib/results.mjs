import { readFileSync, readdirSync, existsSync } from "node:fs";
import { createHash } from "node:crypto";
import path from "node:path";
export const historyDir = path.resolve(process.cwd(), "../docs/history");
export const evidenceDir = path.resolve(
  process.cwd(),
  "../docs/report-evidence",
);
export const imagesDir = path.resolve(process.cwd(), "../docs/report-images");
export const repo = "https://github.com/niklas-heer/speed-comparison";
export const readJSON = (p) => JSON.parse(readFileSync(p, "utf8"));
export const manifest = readJSON(path.join(historyDir, "manifest.json"));
export const runs = manifest.runs;
export const latest = runs[0];
export function validId(id) {
  if (!/^\d{4}-\d{2}-\d{2}T\d{6}$/.test(id)) throw new Error("Invalid run ID");
  return id;
}
export function seconds(value) {
  const n = Number(String(value).replace(/s$/, ""));
  if (!Number.isFinite(n) || n <= 0) throw new Error("Invalid timing");
  return n;
}
export function timing(n) {
  return n < 1
    ? `${(n * 1000).toFixed(2)} ms`
    : `${n.toFixed(n < 10 ? 3 : 2)} s`;
}
export function recordedTiming(value) {
  return value === undefined || value === null || value === ""
    ? "Not recorded"
    : timing(seconds(value));
}
export function duration(value) {
  if (value === undefined || value === null) return "Not recorded";
  if (typeof value !== "number" || !Number.isFinite(value) || value < 0)
    throw new Error("Invalid run duration");
  const total = Math.round(value);
  const hours = Math.floor(total / 3600);
  const minutes = Math.floor((total % 3600) / 60);
  return [
    hours ? `${hours}h` : "",
    minutes ? `${minutes}m` : "",
    `${total % 60}s`,
  ]
    .filter(Boolean)
    .join(" ");
}
export function validateSources(files) {
  return Object.entries(files ?? {}).map(([name, file]) => {
    if (
      !name.startsWith("src/") ||
      name.split("/").some((p) => !p || p === ".." || p === ".") ||
      name.includes("\\")
    )
      throw new Error("Invalid source path");
    if (
      typeof file.content !== "string" ||
      createHash("sha256").update(file.content).digest("hex") !== file.sha256
    )
      throw new Error(`Source checksum mismatch: ${name}`);
    return { name, ...file };
  });
}
// Snapshots from this date on carry per-target raw evidence. Older exports
// keep a lenient fallback so the historical archive stays readable.
export const modernSince = "2026-09-05";
export function isModernRun(id, dir) {
  return id >= modernSince || existsSync(path.join(dir, "raw"));
}
function loadSummary(id, dir, modern) {
  const file = path.join(dir, "combined_results.json");
  if (!existsSync(file)) {
    if (modern) throw new Error(`Run ${id}: missing combined_results.json`);
    return [];
  }
  let stored;
  try {
    stored = readJSON(file);
  } catch (error) {
    throw new Error(`Run ${id}: unreadable combined_results.json`, {
      cause: error,
    });
  }
  if (!modern)
    // Older exports lacked target identities; retain their downloadable
    // summary, but do not invent target mappings from display names.
    return stored.some((row) => !row.target) ? [] : stored;
  if (!Array.isArray(stored) || !stored.length)
    throw new Error(`Run ${id}: combined_results.json must be a non-empty list`);
  stored.forEach((row, index) => {
    if (!row || typeof row !== "object" || Array.isArray(row))
      throw new Error(`Run ${id}: summary row ${index} is not an object`);
    if (typeof row.target !== "string" || !row.target)
      throw new Error(`Run ${id}: summary row ${index} has no target`);
  });
  const rawDir = path.join(dir, "raw");
  const listed = new Set(stored.map((row) => `${row.target}.json`));
  const unlisted = existsSync(rawDir)
    ? readdirSync(rawDir).filter((f) => f.endsWith(".json") && !listed.has(f))
    : [];
  if (unlisted.length)
    throw new Error(
      `Run ${id}: raw evidence without a summary row: ${unlisted.join(", ")}`,
    );
  return stored;
}
export function runData(
  id,
  roots = { history: historyDir, evidence: evidenceDir, images: imagesDir },
) {
  const dir = path.join(roots.history, validId(id));
  const modern = isModernRun(id, dir);
  const summary = loadSummary(id, dir, modern);
  const metaFile = path.join(dir, "run_metadata.json");
  const metadata = existsSync(metaFile) ? readJSON(metaFile) : {};
  const sourceFile = path.join(dir, "source-revision.txt");
  const revision = existsSync(sourceFile)
    ? readFileSync(sourceFile, "utf8").trim()
    : null;
  const supplementPath = path.join(roots.evidence, id, "report.json");
  const supplement = existsSync(supplementPath) ? readJSON(supplementPath) : {};
  const sourcesPath = path.join(roots.evidence, id, "sources.json");
  const recoveredSources = existsSync(sourcesPath)
    ? readJSON(sourcesPath)
    : null;
  for (const evidence of [supplement, recoveredSources])
    if (evidence?.source_revision && evidence.source_revision !== revision)
      throw new Error("Supplement does not match measured source revision");
  const execution = metadata.execution ?? supplement.execution ?? {};
  duration(execution.elapsed_seconds); // Reject malformed evidence at build time.
  const seen = new Set();
  const results = summary
    .map((row) => {
      if (!/^[a-z0-9][a-z0-9-]*$/.test(row.target) || seen.has(row.target))
        throw new Error(`Run ${id}: invalid or duplicate target ${row.target}`);
      seen.add(row.target);
      const rawPath = path.join(dir, "raw", `${row.target}.json`);
      const rawBytes = existsSync(rawPath) ? readFileSync(rawPath) : null;
      if (modern && !rawBytes)
        throw new Error(`Run ${id}: missing raw evidence raw/${row.target}.json`);
      const raw = rawBytes ? JSON.parse(rawBytes) : null;
      if (raw && raw.Target !== row.target)
        throw new Error("Raw/summary target mismatch");
      if (raw?.SourceRevision && raw.SourceRevision !== revision)
        throw new Error("Raw/source revision mismatch");
      const recoveredTarget = recoveredSources?.targets[row.target];
      const sourceFiles =
        raw?.SourceFiles ??
        row.source_files ??
        (recoveredTarget
          ? Object.fromEntries(
              recoveredTarget.paths.map((p) => [p, recoveredSources.files[p]]),
            )
          : {});
      const median = raw ? seconds(raw.Median) : row.median / 1000; // Historical summaries use milliseconds.
      if (!Number.isFinite(median) || median <= 0)
        throw new Error("Invalid summary timing");
      return {
        target: row.target,
        name: row.name,
        version: row.version,
        median,
        category: raw?.Category ?? row.category ?? "unrecorded",
        math: raw?.MathMode ?? row.math_mode ?? "unrecorded",
        simd: raw?.ExplicitSIMD ?? row.explicit_simd ?? null,
        algorithm: raw?.Algorithm ?? row.algorithm ?? "unrecorded",
        precision: raw?.Precision ?? row.precision ?? null,
        rounds: raw?.Rounds ?? row.rounds ?? null,
        raw,
        sources: validateSources(sourceFiles),
        sourcePrimary:
          raw?.SourceFile ?? row.source_file ?? recoveredTarget?.primary,
        sourceProvenance:
          raw?.SourceFiles || row.source_files
            ? "Recorded before compilation"
            : recoveredSources?.provenance,
        summary: row,
        sha256: rawBytes
          ? createHash("sha256").update(rawBytes).digest("hex")
          : null,
      };
    })
    .sort((a, b) => a.median - b.median);
  return {
    id,
    metadata,
    execution,
    supplement,
    chart: existsSync(path.join(roots.images, `${id}.png`))
      ? `/report-images/${id}.png`
      : `/history/${id}/combined_results.png`,
    revision,
    results,
    files: [
      "combined_results.csv",
      "combined_results.json",
      "combined_results.png",
      "run_metadata.json",
      "run.json",
      "source-revision.txt",
      "raw/SHA256SUMS",
    ].filter((f) => existsSync(path.join(dir, f))),
  };
}
// Toolchains pinned to a GitHub release record their download in NixSetup.
export function releaseTags(setup) {
  const pattern =
    /github\.com\/([\w.-]+\/[\w.-]+)\/releases\/download\/([^/\s]+)\//g;
  return [...String(setup ?? "").matchAll(pattern)].map(([, repo, tag]) => ({
    repo,
    tag: decodeURIComponent(tag),
  }));
}
export const mixedPrecision = "mixed-f32-f64";
export const fixedPoint = "fixed-point";
// The like-for-like cohort: one direct Leibniz loop in full f64 under the
// compiler's default floating-point rules. Rows that never recorded their math
// mode, method or SIMD use cannot show they belong, so they stay out. Precision
// was recorded later, so a missing value counts as the f64 default.
export function isStandardComparison(result) {
  return (
    result.math === "compiler-default" &&
    result.algorithm === "leibniz-series" &&
    result.simd === false &&
    (result.precision === null || result.precision === "f64")
  );
}
// The table badge for a row's precision; plain f64 needs none.
export function precisionLabel(precision) {
  if (precision === mixedPrecision) return "Mixed f32/f64";
  return precision === fixedPoint ? "Fixed point" : null;
}
function precisionTerms(precision) {
  if (!precision) return [];
  if (precision === mixedPrecision)
    return [precision, precisionLabel(precision), "mixed precision"];
  return precision === fixedPoint
    ? [precision, precisionLabel(precision)]
    : [precision];
}
// Everything the table shows or links for a row, so readers can find a row by
// the compiler version, package, flake or release they see on its detail page.
export function searchText(result) {
  const raw = result.raw ?? {};
  const row = result.summary ?? {};
  const list = (value) => (Array.isArray(value) ? value : []);
  return [
    result.name,
    result.target,
    result.version,
    ...precisionTerms(result.precision),
    ...list(raw.Nixpkgs ?? row.nixpkgs),
    ...list(raw.NixFlakes ?? row.nix_flakes),
    ...releaseTags(raw.NixSetup ?? row.nix_setup).flatMap(({ repo, tag }) => [
      repo,
      tag,
      `${repo}@${tag}`,
    ]),
  ]
    .filter((part) => part !== undefined && part !== null && part !== "")
    .join(" ")
    .toLowerCase();
}
// Variant targets share their language's icon: csharp-avx512 uses csharp.
const iconAliases = {
  cpp: "cplusplus",
  objc: "objectivec",
  sbcl: "lisp",
  deno: "denojs",
  cpython: "python",
  mypyc: "python",
  pypy: "python",
  micropython: "python",
  luajit: "lua",
};
export function iconName(target) {
  const [base] = target.split("-");
  return iconAliases[base] ?? base;
}
export const current = runData(latest.id);
export const categories = [
  ...new Set(current.results.map((r) => r.category)),
].sort();
// Shiki grammars by file extension. Blood and HolyC have no Shiki grammar;
// they read like Rust and C, so they borrow those. Anything unknown (Strict,
// Goose, Zebra) renders as plain text, which keeps the recorded bytes and copy
// behavior.
const sourceLanguages = {
  adb:'ada', asm:'asm', ss:'scheme', rs:'rust', blood:'rust', go:'go', c:'c', hc:'c', h:'c', cpp:'cpp', cc:'cpp', cs:'csharp', fs:'fsharp',
  java:'java', kt:'kotlin', scala:'scala', clj:'clojure', groovy:'groovy', py:'python',
  rb:'ruby', pl:'perl', raku:'raku', php:'php', lua:'lua', js:'javascript', ts:'typescript',
  hs:'haskell', ml:'ocaml', ex:'elixir', exs:'elixir', erl:'erlang', gleam:'gleam',
  swift:'swift', zig:'zig', nim:'nim', d:'d', odin:'odin', v:'v', jl:'julia',
  r:'r', m:'matlab', lisp:'common-lisp', lsp:'common-lisp', l:'common-lisp', scm:'scheme',
  dart:'dart', pas:'pascal', pp:'pascal', f90:'fortran-free-form', f:'fortran-fixed-form',
  cob:'cobol', cr:'crystal', hx:'haxe', pony:'text', rkt:'racket', sh:'shellscript',
  json:'json', toml:'toml', xml:'xml', csproj:'xml', fsproj:'xml', txt:'text',
  ha:'text', mojo:'mojo', s:'asm', wat:'wasm', bas:'vb',
};
export function sourceLanguage(fileName, target) {
  if (target === "objc") return "objective-c";
  const extension = fileName.includes(".")
    ? fileName.split(".").pop().toLowerCase()
    : "";
  return Object.hasOwn(sourceLanguages, extension)
    ? sourceLanguages[extension]
    : "text";
}

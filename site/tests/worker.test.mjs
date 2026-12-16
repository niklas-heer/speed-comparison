import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import {
  copyFileSync,
  mkdtempSync,
  readFileSync,
  rmSync,
  statSync,
} from "node:fs";
import { tmpdir } from "node:os";
import path from "node:path";
import test from "node:test";
import { fileURLToPath } from "node:url";
import worker from "../worker.mjs";

const siteDir = fileURLToPath(new URL("..", import.meta.url));
const actions = [
  "view",
  "compare",
  "source",
  "download",
  "methodology",
  "github",
  "video",
];

test("only fixed, empty, same-origin POSTs can reach the private counters", async () => {
  const origin = "https://speed-comparison.nheer.io";
  const calls = [];
  const limits = [];
  const env = {
    COUNTERS: {
      record: async (action) => {
        calls.push(action);
        return true;
      },
    },
    EVENT_LIMIT: {
      limit: async ({ key }) => {
        limits.push(key);
        return { success: true };
      },
    },
  };

  async function send(action, headers = {}, options = {}, base = origin) {
    const request = new Request(base + "/_events/" + action, {
      method: "POST",
      headers: {
        Origin: origin,
        "Sec-Fetch-Site": "same-origin",
        "X-Site-Event": "1",
        ...headers,
      },
      ...options,
    });
    return worker.fetch(request, env);
  }

  for (const headers of [
    { DNT: "1" },
    { "Sec-GPC": "1" },
    { Origin: "https://example.org" },
    { "Sec-Fetch-Site": "same-site" },
    { "User-Agent": "HeadlessChrome" },
    { "User-Agent": "Googlebot/2.1" },
    { "X-Site-Event": "0" },
  ])
    assert.equal((await send("view", headers)).status, 204);

  // Fallback Vercel host must never reach counters.
  assert.equal(
    (
      await send(
        "view",
        { Origin: "https://speed-comparison.vercel.app" },
        {},
        "https://speed-comparison.vercel.app",
      )
    ).status,
    204,
  );
  assert.equal(
    (await send("compare", {}, { body: "go@1.25.5" })).status,
    204,
  );
  assert.equal((await send("view?target=go")).status, 404);
  assert.equal((await send("other")).status, 404);
  const methodNotAllowed = await send("view", {}, { method: "GET" });
  assert.equal(methodNotAllowed.status, 405);
  assert.equal(methodNotAllowed.headers.get("Allow"), "POST");
  assert.deepEqual(calls, []);

  for (const action of actions)
    assert.equal((await send(action)).status, 204);
  assert.deepEqual(calls, actions);
  assert.deepEqual(limits, actions);

  // Empty body with Content-Length: 0 (as workerd can supply) is accepted.
  assert.equal(
    (await send("view", { "Content-Length": "0" }, { body: "" })).status,
    204,
  );
  assert.equal(calls.length, actions.length + 1);

  // Rate limit silently drops the event without touching counters.
  env.EVENT_LIMIT.limit = async () => ({ success: false });
  assert.equal((await send("view")).status, 204);
  assert.equal(calls.length, actions.length + 1);

  // Counter or binding failure returns 503 without leaking details.
  env.EVENT_LIMIT.limit = async () => ({ success: true });
  env.COUNTERS.record = async () => false;
  assert.equal((await send("view")).status, 503);

  env.EVENT_LIMIT.limit = async () => {
    throw Error("unavailable");
  };
  assert.equal((await send("view")).status, 503);
});

test("config.mjs generates private production Wrangler config with SpeedComparisonMetrics", () => {
  const dir = mkdtempSync(path.join(tmpdir(), "speed-comparison-config-"));
  try {
    copyFileSync(path.join(siteDir, "config.mjs"), path.join(dir, "config.mjs"));
    copyFileSync(
      path.join(siteDir, "wrangler.jsonc"),
      path.join(dir, "wrangler.jsonc"),
    );

    assert.throws(() =>
      execFileSync(process.execPath, [path.join(dir, "config.mjs")], {
        env: { PATH: process.env.PATH },
        stdio: "pipe",
      }),
    );
    assert.throws(() =>
      execFileSync(process.execPath, [path.join(dir, "config.mjs")], {
        env: { PATH: process.env.PATH, COUNTER_SERVICE: "Invalid_Name" },
        stdio: "pipe",
      }),
    );

    execFileSync(process.execPath, [path.join(dir, "config.mjs")], {
      env: { PATH: process.env.PATH, COUNTER_SERVICE: "private-counters" },
      stdio: "pipe",
    });

    const outputPath = path.join(dir, ".wrangler", "production.json");
    assert.equal(statSync(outputPath).mode & 0o777, 0o600);
    const config = JSON.parse(readFileSync(outputPath, "utf8"));
    assert.equal(config.name, "speed-comparison");
    assert.equal(config.main, "../worker.mjs");
    assert.equal(config.workers_dev, false);
    assert.equal(config.preview_urls, false);
    assert.deepEqual(config.routes, [
      { pattern: "speed-comparison.nheer.io", custom_domain: true },
    ]);
    assert.deepEqual(config.ratelimits, [
      {
        name: "EVENT_LIMIT",
        namespace_id: "16122042",
        simple: { limit: 120, period: 60 },
      },
    ]);
    assert.deepEqual(config.assets, {
      directory: "../dist",
      run_worker_first: ["/_events/*"],
      not_found_handling: "404-page",
    });
    assert.deepEqual(config.services, [
      {
        binding: "COUNTERS",
        service: "private-counters",
        entrypoint: "SpeedComparisonMetrics",
      },
    ]);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});

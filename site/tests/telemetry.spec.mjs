import { test, expect } from "@playwright/test";
import { existsSync, readdirSync, readFileSync, statSync } from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";

const ORIGIN = "https://speed-comparison.nheer.io";
const distDir = fileURLToPath(new URL("../dist", import.meta.url));
const contentTypes = {
  ".html": "text/html; charset=utf-8",
  ".css": "text/css; charset=utf-8",
  ".js": "text/javascript; charset=utf-8",
  ".json": "application/json; charset=utf-8",
  ".svg": "image/svg+xml",
  ".png": "image/png",
  ".csv": "text/csv; charset=utf-8",
  ".txt": "text/plain; charset=utf-8",
  ".md": "text/markdown; charset=utf-8",
};

function distFiles(dir = distDir) {
  const files = [];
  for (const entry of readdirSync(dir, { withFileTypes: true })) {
    const full = path.join(dir, entry.name);
    if (entry.isDirectory()) files.push(...distFiles(full));
    else files.push(full);
  }
  return files;
}

function resolveDistFile(pathname) {
  const relative = pathname.replace(/^\/+/, "");
  const candidates = relative
    ? [path.join(distDir, relative), path.join(distDir, relative, "index.html")]
    : [path.join(distDir, "index.html")];
  for (const file of candidates) {
    if (existsSync(file) && statSync(file).isFile()) return file;
  }
  return null;
}

async function openProductionMirror(browser, mode = "normal") {
  const context = await browser.newContext({
    viewport: { width: 1440, height: 1050 },
    permissions: ["clipboard-read", "clipboard-write"],
  });
  const page = await context.newPage();
  const errors = [];
  page.on("pageerror", (error) => errors.push(error.message));
  await page.addInitScript((currentMode) => {
    Object.defineProperties(navigator, {
      webdriver: { value: currentMode === "automated" },
      doNotTrack: { value: currentMode === "dnt" ? "1" : null },
      globalPrivacyControl: { value: currentMode === "gpc" },
    });
    if (currentMode === "hidden") {
      let state = "hidden";
      Object.defineProperty(document, "visibilityState", {
        configurable: true,
        get: () => state,
      });
      window.__showPage = () => {
        state = "visible";
        document.dispatchEvent(new Event("visibilitychange"));
      };
    }
    window.__events = [];
    window.fetch = async (url, init) => {
      window.__events.push([url, init]);
      throw new Error("offline");
    };
    document.addEventListener("click", (event) => {
      const link = event.target.closest?.("a[href]");
      if (!link) return;
      const href = link.getAttribute("href") ?? "";
      if (
        href.startsWith("https://") ||
        link.hasAttribute("download") ||
        href.startsWith("/history/") ||
        href.startsWith("/report-images/") ||
        href.startsWith("/report-evidence/")
      )
        event.preventDefault();
    });
  }, mode);

  await page.route(ORIGIN + "/**", (route) => {
    const pathname = new URL(route.request().url()).pathname;
    if (pathname.startsWith("/_events/"))
      throw new Error("Live event request must not leave the browser test");
    const file = resolveDistFile(pathname);
    if (!file)
      return route.fulfill({
        status: 404,
        body: readFileSync(path.join(distDir, "404.html")),
        headers: { "content-type": "text/html; charset=utf-8" },
      });
    return route.fulfill({
      body: readFileSync(file),
      headers: {
        "content-type":
          contentTypes[path.extname(file)] ?? "application/octet-stream",
      },
    });
  });

  return { context, page, errors };
}

test("canonical URLs, catalogue link, count disclosure and static asset limits hold", async ({
  page,
}) => {
  const files = distFiles();
  expect(files.length).toBeGreaterThan(500);
  expect(files.length).toBeLessThan(20_000);
  for (const file of files) {
    expect(statSync(file).size).toBeLessThan(25 * 1024 * 1024);
  }
  expect(existsSync(path.join(distDir, "_headers"))).toBe(true);
  expect(existsSync(path.join(distDir, "robots.txt"))).toBe(true);
  expect(existsSync(path.join(distDir, "404.html"))).toBe(true);
  expect(existsSync(path.join(distDir, "telemetry.js"))).toBe(true);
  expect(existsSync(path.join(distDir, "report-images/latest.png"))).toBe(true);
  expect(
    existsSync(path.join(distDir, "history/2026-09-05T193245/raw/go.json")),
  ).toBe(true);
  expect(
    existsSync(
      path.join(
        distDir,
        "report-evidence/2026-09-05T193245/workflow-timing.json",
      ),
    ),
  ).toBe(true);
  expect(readFileSync(path.join(distDir, "404.html"), "utf8")).not.toContain(
    'rel="canonical"',
  );

  const eventRequests = [];
  page.on("request", (req) => {
    if (new URL(req.url()).pathname.startsWith("/_events/"))
      eventRequests.push(req.url());
  });

  for (const route of [
    "/",
    "/methodology/",
    "/runs/",
    "/runs/2026-09-05T193245/",
    "/results/2026-09-05T193245/go/",
    "/journal/",
    "/journal/how-code-becomes-a-benchmark/",
  ]) {
    await page.goto(route);
    await expect(page.locator('link[rel="canonical"]')).toHaveAttribute(
      "href",
      ORIGIN + route,
    );
    await expect(
      page.locator('footer a[href="https://nheer.io/?v=1"]'),
    ).toBeVisible();
    await expect(page.locator(".footer-counts")).toContainText("daily totals");
  }

  // Local preview and automated browsers must never send telemetry.
  expect(eventRequests).toEqual([]);
});

test("telemetry sends fixed empty POSTs once per action on visible pages and obeys privacy gates", async ({
  browser,
}) => {
  const expectedInit = {
    method: "POST",
    headers: { "X-Site-Event": "1" },
    credentials: "omit",
    referrerPolicy: "no-referrer",
    redirect: "error",
    keepalive: true,
  };

  for (const mode of ["normal", "dnt", "gpc", "automated"]) {
    const { context, page, errors } = await openProductionMirror(browser, mode);
    await page.goto(ORIGIN + "/");
    await page.getByRole("searchbox").fill("go@1.25.5");
    await page.locator("#simd").selectOption("true");
    await page.locator("#sort").selectOption("slow");
    await page.getByRole("link", { name: /Download the results image/ }).click();
    await page.locator(".share-chart-preview").click();
    await page.locator("header .github-link").click();
    await page.locator('footer a[data-count="github"]').click();

    await page.locator('footer a[data-count="video"]').click();
    const homeEvents = await page.evaluate(() => window.__events);
    expect(homeEvents.map(([url]) => url)).toEqual(
      mode === "normal"
        ? [
            "/_events/view",
            "/_events/compare",
            "/_events/download",
            "/_events/github",
            "/_events/video",
          ]
        : [],
    );
    for (const [, init] of homeEvents) expect(init).toEqual(expectedInit);
    expect(errors).toEqual([]);
    await context.close();
  }

  // Methodology page counts view + methodology only once it is visible.
  {
    const { context, page, errors } = await openProductionMirror(
      browser,
      "hidden",
    );
    await page.goto(ORIGIN + "/methodology/");
    expect(await page.evaluate(() => window.__events)).toEqual([]);
    await page.evaluate(() => window.__showPage());
    const events = await page.evaluate(() => window.__events);
    expect(events.map(([url]) => url)).toEqual([
      "/_events/view",
      "/_events/methodology",
    ]);
    for (const [, init] of events) expect(init).toEqual(expectedInit);
    expect(errors).toEqual([]);
    await context.close();
  }

  // Result detail page counts source once across scroll, anchor jump, toggle, and copy.
  {
    const { context, page, errors } = await openProductionMirror(
      browser,
      "normal",
    );
    await page.goto(ORIGIN + "/results/2026-09-05T193245/go/");
    await page.locator('a[href="#source"]').click();
    await page.locator("#source").scrollIntoViewIfNeeded();
    await page.locator(".copy-source").first().click();
    await page.locator(".source-file > summary").first().click();
    await page.getByRole("link", { name: /Download raw JSON/ }).click();
    const events = await page.evaluate(() => window.__events);
    expect(events.map(([url]) => url)).toEqual([
      "/_events/view",
      "/_events/source",
      "/_events/download",
    ]);
    for (const [, init] of events) expect(init).toEqual(expectedInit);
    expect(errors).toEqual([]);
    await context.close();
  }

  // Journal interactive lab and raw evidence/GitHub markdown links map cleanly.
  {
    const { context, page, errors } = await openProductionMirror(
      browser,
      "normal",
    );
    await page.goto(ORIGIN + "/journal/why-a-billion-terms/");
    await page.getByLabel("Protocol", { exact: true }).selectOption("baseline");
    await page
      .getByRole("link", { name: "recorded workflow timing" })
      .click();
    await page.getByRole("link", { name: "pipeline analysis" }).click();
    const events = await page.evaluate(() => window.__events);
    expect(events.map(([url]) => url)).toEqual([
      "/_events/view",
      "/_events/compare",
      "/_events/download",
      "/_events/github",
    ]);
    for (const [, init] of events) expect(init).toEqual(expectedInit);
    expect(errors).toEqual([]);
    await context.close();
  }
});

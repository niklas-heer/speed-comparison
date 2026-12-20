import { test, expect } from "@playwright/test";
import { latest, runData } from "../src/lib/results.mjs";

test("the tab icon and its fallback both load on a nested page", async ({ page }) => {
  await page.goto("/methodology/");
  const icons = page.locator('link[rel="icon"]');
  await expect(icons).toHaveCount(2);
  for (const extension of ["svg", "ico"]) {
    const icon = page.locator(`link[rel="icon"][href*=".${extension}"]`);
    const size = await icon.evaluate(async (link) => {
      const image = new Image();
      image.src = link.href;
      await image.decode();
      return [image.naturalWidth, image.naturalHeight];
    });
    expect(size[0]).toBeGreaterThanOrEqual(16);
    expect(size[1]).toBe(size[0]);
  }
});

test("filter, sort, inspect provenance and download original evidence", async ({
  page,
}, testInfo) => {
  const errors = [];
  page.on("pageerror", (error) => errors.push(error.message));
  await page.goto("/");
  await expect(page.locator("h1")).toContainText(`${latest.languages} ways`);
  await expect(page.locator(".hero")).toContainText("terms of the Leibniz series");
  await expect.poll(() => page.locator(".pi-art img").evaluate((image) => image.naturalWidth)).toBeGreaterThan(0);
  await page.locator(".share-chart img").scrollIntoViewIfNeeded();
  await expect(page.locator(".share-chart img")).toBeVisible();
  await expect
    .poll(() =>
      page.locator(".share-chart img").evaluate((img) => img.naturalWidth),
    )
    .toBeGreaterThan(1000);
  await expect(page.locator("#result-rows tr:visible")).toHaveCount(
    latest.languages,
  );
  await page.goto("/runs/2026-09-05T193245/");
  await expect(page.locator(".run-duration")).toContainText("5h 18m 46s");
  if (testInfo.project.name === "desktop") {
    const rustIcon = page.locator('a[href$="/rust-simd/"] img');
    await rustIcon.scrollIntoViewIfNeeded();
    await expect.poll(() => rustIcon.evaluate((image) => image.naturalWidth)).toBeGreaterThan(0);
  }
  await expect(page.locator("#result-rows tr:visible")).toHaveCount(75);
  await page.getByRole("searchbox").fill("go@1.25.5");
  await expect(page.locator("#result-rows tr:visible")).toHaveCount(1);
  await page.getByRole("searchbox").fill("this-does-not-exist");
  await expect(page.locator("#empty-results")).toBeVisible();
  await page.getByRole("searchbox").fill("");
  await page.locator("#simd").selectOption("true");
  for (const value of await page
    .locator("#result-rows tr:visible")
    .evaluateAll((rows) => rows.map((r) => r.dataset.simd)))
    expect(value).toBe("true");
  await page.locator("#simd").selectOption("");
  await page.locator("#sort").selectOption("slow");
  await expect(page.locator("#result-rows tr:visible").first()).toContainText(
    "Octave",
  );
  await page.getByRole("searchbox").fill("go@1.25.5");
  await page.getByRole("link", { name: "Go, go", exact: true }).click();
  await expect(page.locator("h1")).toContainText("Go");
  const source = runData("2026-09-05T193245").results.find(
    (r) => r.target === "go",
  ).sources[0];
  expect(await page.locator("#source code").first().textContent()).toBe(
    source.content,
  );
  await expect(page.locator("#source pre").first()).toContainText(
    "package main",
  );
  await expect(page.locator("#source pre span[style]").first()).toBeVisible();
  await expect(page.locator("#build")).toContainText(
    "separate-execution-after-measurement",
  );
  await expect(page.locator("#samples")).toContainText("1.165925425");
  await page.getByText("go@1.25.5", { exact: true }).click();
  await expect(
    page
      .getByText("/nix/store/zzvsjgylnphvhms3lgr2qlwdxmc68z66-go-1.25.5", {
        exact: false,
      })
      .first(),
  ).toBeVisible();
  await expect(page.locator("#environment")).toContainText("Not recorded");
  await expect(page.locator("#environment")).toContainText("6.18.38-talos");
  const response = await page.request.get(
    "/history/2026-09-05T193245/raw/go.json",
  );
  expect(response.ok()).toBe(true);
  expect((await response.json()).Version).toBe("1.25.5");
  expect(errors).toEqual([]);
});
test("method filters preserve the observed range and combine with SIMD", async ({ page }) => {
  await page.goto("/runs/2026-09-05T193245/");
  const rows = page.locator("#result-rows tr:visible");
  const method = page.getByLabel("Summation method");
  await method.selectOption("paired-terms");
  await expect(rows).toHaveCount(1);
  await expect(rows).toContainText("Swift");
  await expect(rows).toContainText("Paired terms");
  await expect(rows.locator(".sample-range")).toHaveText("288.21 ms – 291.54 ms");
  await page.locator("#simd").selectOption("true");
  await expect(page.locator("#empty-results")).toBeVisible();
  await method.selectOption("bounded-vector-sum");
  await expect(rows).toHaveCount(1);
  await expect(rows).toContainText("Octave");
  await expect(rows).toContainText("Batched sums");
});

test("the standard comparison filter narrows to like-for-like rows and composes", async ({ page }) => {
  const run = runData("2026-09-05T193245");
  const expected = run.results
    .filter(
      ({ raw }) =>
        raw.MathMode === "compiler-default" &&
        raw.Algorithm === "leibniz-series" &&
        raw.ExplicitSIMD === false &&
        raw.Precision !== "mixed-f32-f64",
    )
    .map((r) => r.target)
    .sort();
  await page.goto(`/runs/${run.id}/`);
  const rows = page.locator("#result-rows tr:visible");
  const toggle = page.getByRole("checkbox", { name: "Standard only" });
  await expect(toggle).toHaveAccessibleDescription(/compiler-default math/);
  await expect(page.locator(".standard-toggle")).toHaveAttribute("title", /no explicit SIMD/);
  await expect(rows).toHaveCount(75);
  await toggle.check();
  await expect(rows).toHaveCount(expected.length);
  await expect(page.locator("#result-count")).toHaveText(`${expected.length} implementations`);
  const visible = async () =>
    (await rows.evaluateAll((all) => all.map((r) => r.querySelector("small").textContent))).sort();
  expect(await visible()).toEqual(expected);
  for (const row of await rows.evaluateAll((all) => all.map((r) => ({ ...r.dataset })))) {
    expect(row.math).toBe("compiler-default");
    expect(row.method).toBe("leibniz-series");
    expect(row.simd).toBe("false");
    expect(row.precision).not.toBe("mixed-f32-f64");
  }
  for (const target of ["c", "rust-fastmath", "rust-simd", "zig-simd", "swift", "r", "octave-vectorised"])
    await expect(page.locator(`#result-rows a[href$="/${target}/"]`)).toBeHidden();
  // It combines with the other filters instead of replacing them.
  await page.getByRole("searchbox").fill("rust");
  await expect(rows).toHaveCount(expected.filter((t) => t.startsWith("rust")).length);
  await page.getByRole("searchbox").fill("");
  await page.locator("#simd").selectOption("true");
  await expect(page.locator("#empty-results")).toBeVisible();
  await page.locator("#simd").selectOption("");
  await page.getByLabel("Summation method").selectOption("paired-terms");
  await expect(page.locator("#empty-results")).toBeVisible();
  await page.getByLabel("Summation method").selectOption("");
  await expect(rows).toHaveCount(expected.length);
  await toggle.uncheck();
  await expect(rows).toHaveCount(75);
  await expect(page.locator("#result-count")).toHaveText("75 implementations");
});

test("mixed precision rows show a badge and stay out of the standard comparison", async ({ page }) => {
  const run = runData("2026-09-05T193245");
  const mixed = run.results.filter((r) => r.precision === "mixed-f32-f64").map((r) => r.target);
  await page.goto(`/runs/${run.id}/`);
  const badges = page.locator("#result-rows .badge", { hasText: "Mixed f32/f64" });
  await expect(badges).toHaveCount(mixed.length);
  await expect(page.locator('#result-rows tr[data-precision="mixed-f32-f64"]')).toHaveCount(mixed.length);
  await page.getByRole("checkbox", { name: "Standard only" }).check();
  await expect(page.locator('#result-rows tr[data-precision="mixed-f32-f64"]:visible')).toHaveCount(0);
  // Every row carries its precision, even where the run never recorded one.
  await expect(page.locator("#result-rows tr:not([data-precision])")).toHaveCount(0);
});

test("the Rust example links to the measured loops without JavaScript", async ({ browser }) => {
  const page = await browser.newPage({ javaScriptEnabled: false });
  const run = runData("2026-09-05T193245");
  for (const id of ["rust", "rust-simd"]) {
    await page.goto("/");
    const result = run.results.find((r) => r.target === id);
    const link = page.locator(`.mini-chart a[href="/results/${run.id}/${id}/#source"]`);
    await expect(link).toContainText(`${(result.median * 1000).toFixed(2)} ms`);
    await link.click();
    await expect(page.locator("#source code").first()).toHaveText(result.sources[0].content);
  }
  await page.close();
});

test("only the results table scrolls horizontally on narrow screens", async ({ page }) => {
  await page.goto("/");
  await page.evaluate(() => document.fonts.ready);
  for (const width of [320, 390, 430]) {
    await page.setViewportSize({ width, height: 840 });
    expect(await page.evaluate(() => document.documentElement.scrollWidth)).toBe(width);
    const table = page.locator(".table-scroll");
    await table.evaluate((element) => { element.scrollLeft = 0; });
    const firstTime = await page.locator(".time-cell").first().boundingBox();
    expect(firstTime.x + firstTime.width).toBeLessThanOrEqual(width);
    await table.evaluate((element) => { element.scrollLeft = element.scrollWidth; });
    expect(await table.evaluate((element) => element.scrollLeft)).toBeGreaterThan(0);
  }
});

test("archive, journal and narrow layouts remain usable", async ({
  page,
}, testInfo) => {
  for (const route of [
    "/",
    "/results/2026-09-05T193245/go/",
    "/runs/2022-10-15T164557/",
    "/journal/a-more-inspectable-benchmark/",
    "/journal/why-a-billion-terms/",
    "/methodology/",
  ]) {
    await page.goto(route);
    await expect(page.locator("h1")).toBeVisible();
    expect(
      await page.evaluate(
        () => document.documentElement.scrollWidth <= innerWidth,
      ),
    ).toBe(true);
  }
  await page.goto("/");
  await page.screenshot({
    path: `test-results/home-${testInfo.project.name}.png`,
    fullPage: false,
  });
  await page.goto("/results/2026-09-05T193245/go/");
  await page.screenshot({
    path: `test-results/detail-${testInfo.project.name}.png`,
    fullPage: false,
  });
  await page.locator("#source").scrollIntoViewIfNeeded();
  await page.screenshot({
    path: `test-results/source-${testInfo.project.name}.png`,
    fullPage: false,
  });
});

test("dark is the default and the reader's theme survives navigation", async ({
  page,
}, testInfo) => {
  await page.emulateMedia({ colorScheme: "light" });
  await page.goto("/");
  await expect(page.locator("html")).toHaveAttribute("data-theme", "dark");
  await expect(page.locator("html")).toHaveCSS("color-scheme", "dark");
  await page.getByRole("button", { name: "Switch to light theme" }).click();
  await expect(page.locator("html")).toHaveCSS("color-scheme", "light");
  await page.reload();
  await expect(page.locator("html")).toHaveAttribute("data-theme", "light");
  await page.screenshot({
    path: `test-results/home-light-${testInfo.project.name}.png`,
  });
  await page.goto("/results/2026-09-05T193245/go/");
  await expect(page.locator("html")).toHaveAttribute("data-theme", "light");
  const code = page.locator("#source pre").first();
  const lightBackground = await code.evaluate(
    (el) => getComputedStyle(el).backgroundColor,
  );
  const token = page.locator("#source pre span[style]").first();
  const lightToken = await token.evaluate((el) => getComputedStyle(el).color);
  await page.getByRole("button", { name: "Switch to dark theme" }).click();
  await expect(code).not.toHaveCSS("background-color", lightBackground);
  await expect(token).not.toHaveCSS("color", lightToken);
  await expect(page.locator('meta[name="theme-color"]')).toHaveAttribute(
    "content",
    "#0c0c10",
  );
  await page.reload();
  await expect(page.locator("html")).toHaveAttribute("data-theme", "dark");
  expect(
    await page.evaluate(
      () => document.documentElement.scrollWidth <= innerWidth,
    ),
  ).toBe(true);
});

test("theme control works when storage is unavailable", async ({ page }) => {
  await page.addInitScript(() => {
    Object.defineProperty(window, "localStorage", {
      get() {
        throw new Error("Storage blocked");
      },
    });
  });
  const errors = [];
  page.on("pageerror", (error) => errors.push(error.message));
  await page.goto("/");
  await expect(page.locator("html")).toHaveAttribute("data-theme", "dark");
  await page.getByRole("button", { name: "Switch to light theme" }).click();
  await expect(page.locator("html")).toHaveAttribute("data-theme", "light");
  expect(errors).toEqual([]);
});

test("search finds displayed compiler versions, flakes and packages", async ({ page }) => {
  await page.goto("/runs/2026-09-05T193245/");
  const rows = page.locator("#result-rows tr:visible");
  const search = page.getByRole("searchbox");
  // Shown in the Compiler / runtime column, absent from the Nixpkgs request.
  await search.fill("1.100.0");
  await expect(rows).toHaveCount(1);
  await expect(rows.getByRole("rowheader")).toContainText("rust-nightly");
  await search.fill("nix-community/fenix");
  await expect(rows).toHaveCount(1);
  await expect(rows.getByRole("rowheader")).toContainText("rust-nightly");
  await search.fill("swiftPackages.Dispatch");
  await expect(rows).toHaveCount(3);
  await search.fill("");
  await page.locator("#sort").selectOption("name");
  const names = await rows.evaluateAll((items) => items.map((r) => r.dataset.name));
  expect(names).toEqual([...names].sort((a, b) => a.localeCompare(b)));
});

test("each result row has one link, named by a row header", async ({ page }) => {
  await page.goto("/");
  const rows = page.locator("#result-rows tr");
  const count = await rows.count();
  await expect(page.locator("#result-rows a")).toHaveCount(count);
  await expect(page.locator('#result-rows th[scope="row"]')).toHaveCount(count);
  await expect(page.locator("#result-rows th a.result-link")).toHaveCount(count);
  await expect(page.getByRole("link", { name: "Go, go", exact: true })).toHaveAttribute(
    "href",
    `/results/${latest.id}/go/`,
  );
});

test("results stay complete and the controls stay hidden without JavaScript", async ({
  browser,
}) => {
  const page = await browser.newPage({ javaScriptEnabled: false });
  await page.goto("/runs/2026-09-05T193245/");
  await expect(page.locator(".filters")).toBeHidden();
  await expect(page.getByRole("searchbox")).toBeHidden();
  await expect(page.locator("#result-rows tr:visible")).toHaveCount(75);
  await expect(page.locator("#result-count")).toHaveText("75 implementations");
  await page.getByRole("link", { name: "Go, go", exact: true }).click();
  await expect(page.locator("h1")).toContainText("Go");
  await page.close();
});

test("the filter controls appear once JavaScript runs", async ({ page }) => {
  await page.goto("/");
  await expect(page.locator(".filters")).toBeVisible();
  await expect(page.getByRole("searchbox")).toBeVisible();
});

test("language icons load, and languages without one show initials", async ({ page }) => {
  await page.goto("/runs/2026-09-05T193245/");
  const symbols = page.locator("#result-rows .language-symbol");
  await expect(symbols).toHaveCount(75);
  for (const symbol of await symbols.all())
    await expect(symbol).toHaveAttribute("aria-hidden", "true");
  const sources = await page
    .locator("#result-rows .language-symbol img")
    .evaluateAll((images) => images.map((image) => [image.getAttribute("src"), image.alt]));
  expect(sources.length).toBeGreaterThan(60);
  for (const [, alt] of sources) expect(alt).toBe("");
  for (const src of new Set(sources.map(([src]) => src)))
    expect((await page.request.get(src)).ok(), src).toBe(true);
  for (const target of ["octave", "mojo", "chezscheme", "nasm"]) {
    const symbol = page.locator(`a[href$="/${target}/"] .language-symbol`);
    await expect(symbol.locator("img")).toHaveCount(0);
    await expect(symbol).toHaveText(/^\S{1,2}$/);
  }
});

test("result pages carry run-specific titles, descriptions and previews", async ({
  page,
}) => {
  await page.goto("/results/2026-09-05T193245/go/");
  await expect(page).toHaveTitle("Go 1.25.5 (go) · Run 2026-09-05 · Speed comparison");
  const description = page.locator('meta[name="description"]');
  await expect(description).toHaveAttribute("content", /^Go 1\.25\.5 took a median .+ 2026-09-05 run/);
  await expect(page.locator('meta[property="og:image"]')).toHaveAttribute(
    "content",
    "https://speed-comparison.nheer.io/report-images/2026-09-05T193245.png",
  );
  await page.goto("/runs/2022-10-15T164557/");
  await expect(page.locator('meta[property="og:image"]')).toHaveAttribute(
    "content",
    "https://speed-comparison.nheer.io/history/2022-10-15T164557/combined_results.png",
  );
  await expect(page.locator('meta[name="description"]')).toHaveAttribute(
    "content",
    /2022-10-15/,
  );
  const image = await page.request.get("/history/2022-10-15T164557/combined_results.png");
  expect(image.ok()).toBe(true);
  await page.goto("/");
  await expect(page.locator('meta[property="og:image"]')).toHaveAttribute(
    "content",
    "https://speed-comparison.nheer.io/report-images/latest.png",
  );
});

test("the built font license file lists both font notices", async ({ request }) => {
  const response = await request.get("/font-licenses.txt");
  expect(response.ok()).toBe(true);
  expect(response.headers()["content-type"]).toMatch(/^text\/plain/);
  const text = await response.text();
  expect(text).toContain("Copyright 2016 The Inter Project Authors");
  expect(text).toContain("Copyright 2024 The Geist Project Authors");
  expect(text).not.toContain("export default");
});

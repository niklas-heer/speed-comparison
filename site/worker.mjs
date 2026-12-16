// Only /_events/* runs this Worker. Pages, charts and downloads are static assets.
const actions = new Set([
  "view",
  "compare",
  "source",
  "download",
  "methodology",
  "github",
  "video",
]);
const ignore = () => new Response(null, { status: 204 });

export default {
  async fetch(request, env) {
    const url = new URL(request.url);
    const action = /^\/_events\/([a-z-]+)$/.exec(url.pathname)?.[1];
    if (!actions.has(action) || url.search)
      return new Response(null, { status: 404 });
    if (request.method !== "POST")
      return new Response(null, { status: 405, headers: { Allow: "POST" } });

    const h = request.headers;
    if (
      url.origin !== "https://speed-comparison.nheer.io" ||
      h.get("Origin") !== url.origin ||
      h.get("Sec-Fetch-Site") !== "same-origin" ||
      h.get("X-Site-Event") !== "1" ||
      h.get("DNT") === "1" ||
      h.get("Sec-GPC") === "1" ||
      /bot|crawler|spider|headless/i.test(h.get("User-Agent") ?? "") ||
      (request.body && h.get("Content-Length") !== "0")
    )
      return ignore();

    try {
      // workerd can give an empty POST a zero-length stream.
      if (request.body && (await request.arrayBuffer()).byteLength)
        return ignore();
      const { success } = await env.EVENT_LIMIT.limit({ key: action });
      if (!success || (await env.COUNTERS.record(action))) return ignore();
    } catch {
      // Never pass a binding failure on to the browser.
    }
    return new Response(null, { status: 503 });
  },
};

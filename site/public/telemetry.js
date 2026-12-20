// Daily totals only: fixed action names, empty POST body, at most once per page.
// No search terms, URLs, cookies, or visitor IDs are ever sent.
const ORIGIN = "https://speed-comparison.nheer.io";
const REPO_PREFIX = "https://github.com/niklas-heer/speed-comparison";
const ACTIONS = new Set([
  "view",
  "compare",
  "source",
  "download",
  "methodology",
  "github",
  "video",
]);
const counted = new Set();

async function countAction(action) {
  if (
    !ACTIONS.has(action) ||
    location.origin !== ORIGIN ||
    document.visibilityState !== "visible" ||
    navigator.webdriver ||
    navigator.globalPrivacyControl ||
    navigator.doNotTrack === "1" ||
    counted.has(action)
  )
    return;
  counted.add(action);
  try {
    await fetch("/_events/" + action, {
      method: "POST",
      headers: { "X-Site-Event": "1" },
      credentials: "omit",
      referrerPolicy: "no-referrer",
      redirect: "error",
      keepalive: true,
    });
  } catch {
    // Everything works offline or when counting fails.
  }
}

let sourceInView = false;

function visiblePage() {
  if (document.visibilityState !== "visible") return;
  countAction("view");
  const pageAction = document.getElementById("main")?.dataset.pageCount;
  if (pageAction) countAction(pageAction);
  if (sourceInView) countAction("source");
  document.removeEventListener("visibilitychange", visiblePage);
}
document.addEventListener("visibilitychange", visiblePage);
visiblePage();

function linkAction(link) {
  if (link.dataset.count) return link.dataset.count;
  const href = link.getAttribute("href") ?? "";
  if (href.startsWith(REPO_PREFIX)) return "github";
  if (
    href.startsWith("/history/") ||
    href.startsWith("/report-evidence/") ||
    href.startsWith("/report-images/")
  )
    return "download";
  return null;
}

document.addEventListener("click", (event) => {
  const link = event.target.closest?.("a[href]");
  if (!link) return;
  const action = linkAction(link);
  if (action) countAction(action);
});

for (const selector of ["#search", "#math", "#simd", "#method", "#sort"]) {
  const control = document.querySelector(selector);
  if (control) control.addEventListener("input", () => countAction("compare"));
}

for (const control of document.querySelectorAll("[data-measurement] select"))
  control.addEventListener("change", () => countAction("compare"));

for (const button of document.querySelectorAll(".copy-source"))
  button.addEventListener("click", () => countAction("source"));

for (const summary of document.querySelectorAll(".source-file > summary"))
  summary.addEventListener("click", () => countAction("source"));

const sourceSection = document.getElementById("source");
if (sourceSection && "IntersectionObserver" in window) {
  const observer = new IntersectionObserver((entries) => {
    sourceInView = entries.some((entry) => entry.isIntersecting);
    if (!sourceInView || document.visibilityState !== "visible") return;
    countAction("source");
    observer.disconnect();
  });
  observer.observe(sourceSection);
}

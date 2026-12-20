import { readFileSync } from "node:fs";
import { fileURLToPath } from "node:url";

// Read the license files at build time. A `?raw` import makes the prerender
// step evaluate the plain-text LICENSE as JavaScript, which fails on CI.
const license = (specifier: string) =>
  readFileSync(fileURLToPath(import.meta.resolve(specifier)), "utf8").trim();

export function GET() {
  const body = [
    license("@fontsource-variable/inter/LICENSE"),
    license("@fontsource-variable/geist-mono/LICENSE"),
  ].join("\n\n\n");
  return new Response(`${body}\n`, {
    headers: { "Content-Type": "text/plain; charset=utf-8" },
  });
}

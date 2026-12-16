import { mkdirSync, readFileSync, writeFileSync } from "node:fs";

const service = process.env.COUNTER_SERVICE;
if (!service || !/^[a-z0-9-]+$/.test(service))
  throw Error("Set COUNTER_SERVICE to the private counter Worker name");
const config = JSON.parse(
  readFileSync(new URL("./wrangler.jsonc", import.meta.url), "utf8"),
);
config.services = [
  { binding: "COUNTERS", service, entrypoint: "SpeedComparisonMetrics" },
];
const directory = new URL("./.wrangler/", import.meta.url);
mkdirSync(directory, { recursive: true });
config.main = "../" + config.main;
config.assets.directory = "../" + config.assets.directory;
writeFileSync(new URL("production.json", directory), JSON.stringify(config), {
  mode: 0o600,
});

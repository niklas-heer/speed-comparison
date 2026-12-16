import { defineConfig } from "astro/config";
import mdx from "@astrojs/mdx";
export default defineConfig({
  site: "https://speed-comparison.nheer.io",
  integrations: [mdx()],
  output: "static",
  trailingSlash: "always",
  devToolbar: { enabled: false },
});

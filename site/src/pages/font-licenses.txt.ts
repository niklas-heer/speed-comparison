import inter from "@fontsource-variable/inter/LICENSE?raw";
import geistMono from "@fontsource-variable/geist-mono/LICENSE?raw";

export function GET() {
  return new Response([inter, geistMono].join("\n\n"));
}

// The built site, as GitHub Pages serves it: http://127.0.0.1:8080/site/   (bash build/build.sh first).   node build/serve.mjs [port]
import { serve } from "../lib/runtime/tests/e2e/lib.mjs";
import { fileURLToPath } from "node:url";

const port = Number(process.argv[2] ?? 8080);
const { server } = await serve(fileURLToPath(new URL("../dist", import.meta.url)), port);
console.log(`http://127.0.0.1:${server.address().port}/site/`);

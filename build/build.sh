#!/usr/bin/env bash
# build.sh — compile the plan editor to WebAssembly GC (dist/PlanEditor.wasm) and assemble the site that runs it (dist/site)
#
#   npm install && bash build/build.sh [--out dist]
#
# The compiler is the .NET tool of .config/dotnet-tools.json (FSharp.Wasm.Cli, command `fsharp-wasm`), restored here (FW_WASM names another, as tools/fw/latest.sh of the core does); the glue and the
# site script come from the npm package @fsharp-wasm/runtime; `wasm-tools` must be on the PATH.  To see it: bash build/serve.sh.
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
OUT="$ROOT/dist"
while [[ $# -gt 0 ]]; do
  case $1 in
    --out) mkdir -p "$2"; OUT="$(cd "$2" && pwd)"; shift 2 ;;
    *) echo "unknown argument: $1" >&2; exit 1 ;;
  esac
done
command -v wasm-tools >/dev/null || { echo "wasm-tools not found (cargo install wasm-tools)" >&2; exit 1; }
GLUE="$ROOT/node_modules/@fsharp-wasm/runtime"
[[ -f "$GLUE/tools/site.mjs" ]] || { echo "no @fsharp-wasm/runtime with tools/site.mjs in node_modules: npm install (before its next release: tools/fw/latest.sh link)" >&2; exit 1; }

PROJECT="$ROOT/src/PlanEditor.Browser"
mkdir -p "$OUT"
cd "$ROOT"
[[ -n "${FW_WASM:-}" ]] || dotnet tool restore > /dev/null   # FW_WASM: the compiler of a checkout, not the tool of the manifest
# the compiler wants the reference assemblies of the project references on disk
dotnet build "$PROJECT" -c Release --nologo -v q > /dev/null
${FW_WASM:-dotnet fsharp-wasm} "$PROJECT" --outDir "$OUT" --noCache
wasm-tools validate "$OUT/PlanEditor.wasm" --features all
# what is served, here and on GitHub Pages
node "$GLUE/tools/site.mjs" "$OUT/site" "$ROOT/web" "$OUT/PlanEditor.wasm" "$GLUE/runtime=runtime" "$ROOT/LICENSE=LICENSE.txt" "$ROOT/NOTICE=NOTICE.txt"
echo "built: $OUT/PlanEditor.wasm ($(wc -c < "$OUT/PlanEditor.wasm") bytes)"

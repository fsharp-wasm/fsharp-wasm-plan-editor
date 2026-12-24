#!/usr/bin/env bash
# test.sh — the scripted session of the editor under .NET:  bash build/test.sh [shots-dir]
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
source "$ROOT/build/env.sh"
exec dotnet run --project "$ROOT/tests/PlanEditor.Session" -c Release -- "${1:-$ROOT/shots}"

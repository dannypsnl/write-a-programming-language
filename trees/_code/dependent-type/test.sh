#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
agda DependentType.agda
for f in rejected/*.agda; do
  if output=$(cd rejected && agda "$(basename "$f")" 2>&1); then
    echo "$f: expected termination checking to fail" >&2
    exit 1
  fi
  grep -q "Termination checking failed" <<<"$output" || { echo "$output" >&2; exit 1; }
  echo "$f: rejected as expected"
done

#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
for f in *.agda; do
  agda "$f"
done
for f in rejected/*/*.agda; do
  kind=$(basename "$(dirname "$f")")
  if output=$(cd "$(dirname "$f")" && agda "$(basename "$f")" 2>&1); then
    echo "$f: expected $kind" >&2
    exit 1
  fi
  grep -qF "error: [$kind]" <<<"$output" || { echo "$output" >&2; exit 1; }
  echo "$f: rejected with $kind"
done

#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
lean Prop.lean
for f in rejected/*/*.lean; do
  kind=$(basename "$(dirname "$f")")
  if output=$(lean "$f" 2>&1); then
    echo "$f: expected $kind" >&2
    exit 1
  fi
  grep -qF "lean.$kind" <<<"$output" || { echo "$output" >&2; exit 1; }
  echo "$f: rejected with $kind"
done

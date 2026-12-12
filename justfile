kodama_version := "v1.4.0"
kodama_target := if os() == "macos" { arch() + "-apple-darwin" } else if arch() == "x86_64" { "x86_64-unknown-linux-gnu" } else { "aarch64-unknown-linux-musl" }
kodama := ".bin/kodama-" + kodama_version + "/kodama"

serve: install-kodama
    {{kodama}} serve

build: install-kodama
    {{kodama}} build

pdf:
    typst compile main.typ main.pdf

install-kodama:
    #!/usr/bin/env bash
    set -euo pipefail
    [ -x {{kodama}} ] && exit 0
    mkdir -p "$(dirname {{kodama}})"
    curl -fsSL https://github.com/kokic/kodama/releases/download/{{kodama_version}}/kodama-{{kodama_version}}-{{kodama_target}}.tar.gz | tar xz -C "$(dirname {{kodama}})" kodama

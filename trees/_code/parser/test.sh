#!/bin/sh
set -eu
cd "$(dirname "$0")"
raku raku/calculator.raku | diff - raku/calculator.out
java java/ManualParser.java | diff - java/ManualParser.out
(cd python && python3 -m unittest -q test_expression)
(cd rust-lexer && cargo test -q)
raco test racket/test.rkt

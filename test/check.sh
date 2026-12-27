#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."

python3 test/check_types.py
dune build @install @js test/native/run.exe test/native/bench.exe
# Primitive JS equality cannot distinguish an identity export from re-encoding.
node <<'JS'
const { Utf16 } = require('./_build/default/test/melange/js/node_modules/moji-melange/moji.js');
const token = new String('A😀');
require('node:assert/strict').strictEqual(Utf16.to_js_string(token), token);
JS
mkdir -p _build/ucd
while read -r digest name; do
  file="_build/ucd/$name"
  if [[ ! -f "$file" ]]; then
    mkdir -p "$(dirname "$file")"
    curl -fsSL --retry 3 "https://www.unicode.org/Public/17.0.0/ucd/$name" -o "$file.part"
    mv "$file.part" "$file"
  fi
done < test/ucd.sha256
(cd _build/ucd && shasum -a 256 -c ../../test/ucd.sha256)
LC_ALL=C _build/default/test/native/run.exe > _build/native.out
LANG=tr_TR.UTF-8 node _build/default/test/melange/js/test/melange/run.js > _build/melange.out
diff -u _build/native.out _build/melange.out
tail -1 _build/native.out

export OCAMLPATH="$PWD/_build/install/default/lib${OCAMLPATH:+:$OCAMLPATH}"
client=$(mktemp -d)
trap 'rm -rf "$client"' EXIT
cd "$client"
mkdir native melange
printf '(lang dune 3.20)\n(using melange 1.0)\n(name client)\n(package (name client))\n' > dune-project
echo '(executable (name main) (libraries moji))' > native/dune
echo '(melange.emit (target js) (alias js) (libraries moji-melange))' > melange/dune
echo 'let () = print_endline Moji.unicode_version' > native/main.ml
cp native/main.ml melange/main.ml
dune build --root . @js native/main.exe
test "$(_build/default/native/main.exe)" = "17.0.0"
test "$(node _build/default/melange/js/melange/main.js)" = "17.0.0"

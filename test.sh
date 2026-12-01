#!/usr/bin/env bash
# No arguments: run the library suite, then the examples' suite (the Host's wire
# protocol with mock-llm-server.py). With arguments: forward them to elm-test
# for the library project only.
set -e
cd "$(dirname "$0")"
if [ "$#" -eq 0 ]; then
  ./node_modules/.bin/elm-test --compiler ./node_modules/.bin/elm
  cd examples && ../node_modules/.bin/elm-test --compiler ../node_modules/.bin/elm
else
  exec ./node_modules/.bin/elm-test --compiler ./node_modules/.bin/elm "$@"
fi

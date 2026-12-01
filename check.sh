#!/usr/bin/env bash
# Type-check the library module and the examples application; clean the
# carriage-return progress noise. Pass file paths to check just those instead.
#
# elm.json is an application pointing at ../elm-superstep/src until it is
# published (elm-ai is the published the-sett/elm-ai) — a package elm.json cannot name source directories.
cd "$(dirname "$0")"
ELM=./node_modules/.bin/elm
clean() { tr '\r' '\n' | grep -avE '^(Compiling|Verifying|Dependencies ready|Starting downloads|  [●○]|$)'; }
status=0

if [ "$#" -eq 0 ]; then
  $ELM make src/Superstep/Ai.elm --output=/dev/null 2>&1 | clean
  [ "${PIPESTATUS[0]}" -eq 0 ] || status=1
  (cd examples && ../node_modules/.bin/elm make src/Example/*.elm --output=/dev/null 2>&1) | clean
  [ "${PIPESTATUS[0]}" -eq 0 ] || status=1
else
  $ELM make "$@" --output=/dev/null 2>&1 | clean
  [ "${PIPESTATUS[0]}" -eq 0 ] || status=1
fi
echo "EXIT=$status"

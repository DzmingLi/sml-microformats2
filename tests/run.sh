#!/usr/bin/env sh
set -eu
if [ "$#" -gt 1 ]; then
  echo "Usage: tests/run.sh [path-to-microformats-tests]" >&2
  exit 2
fi
suite=
if [ "$#" -eq 1 ]; then
  suite=$(cd "$1" && pwd)
  test -d "$suite/tests/microformats-v2" && test -d "$suite/tests/microformats-v2-unit" ||
    { echo "Expected a microformats/tests checkout" >&2; exit 2; }
fi
cd "$(dirname "$0")/.."
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
# Keep the sibling layout and both CM caches out of the source directories.
mkdir -p "$tmp/sml-microformats2/tests" "$tmp/sml-html/cm" "$tmp/Calendar"
cp *.cm *.sml *.mlb "$tmp/sml-microformats2/"
cp tests/*.sml tests/compare.py "$tmp/sml-microformats2/tests/"
cp ../sml-html/cm/*.cm ../sml-html/cm/*.sml "$tmp/sml-html/cm/"
cp ../sml-html/html-lib.cm ../sml-html/html-lib.mlb ../sml-html/html.g ../sml-html/html.l ../sml-html/*.sml "$tmp/sml-html/"
cp ../Calendar/calendar.sml ../Calendar/calendar.mlb "$tmp/Calendar/"
for dir in date time; do
  mkdir "$tmp/Calendar/$dir"
  cp ../Calendar/"$dir"/*.mlb ../Calendar/"$dir"/*.sig ../Calendar/"$dir"/*.sml "$tmp/Calendar/$dir/"
done
cd "$tmp/sml-microformats2"
: > manifest
if [ -n "$suite" ]; then
  find "$suite/tests/microformats-v2" "$suite/tests/microformats-v2-unit" -name '*.json' |
    sed 's/\.json$/.html/' | LC_ALL=C sort > manifest
fi

tested=no
if command -v sml >/dev/null; then
  cat > load.sml <<'SML'
val () = if CM.make "../sml-html/html-lib.cm" andalso CM.make "microformats2-lib.cm"
         then () else raise Fail "CM.make";
SML
  cat > check.sml <<'SML'
use "load.sml";
use "example.sml";
use "tests/microformats2-test.sml";
use "tests/fixtures.sml";
val () = print "Tests passed\n";
SML
  sml < check.sml > sml.log 2>&1
  if grep -Eq 'Error:|uncaught exception' sml.log || ! grep -q 'Tests passed' sml.log; then
    cat sml.log >&2
    exit 1
  fi
  if [ -n "$suite" ]; then python3 tests/compare.py; fi
  printf 'use "load.sml";\nuse "tests/duplicate-class.sml";\n' | sml > negative.log 2>&1 || :
  grep -Eq 'duplicate-class.sml:.*Error: .*(do not agree|don.t agree|tycon mismatch)' negative.log ||
    { cat negative.log >&2; exit 1; }
  echo "SML/NJ tests passed"
  tested=yes
fi

if command -v mlton >/dev/null; then
  cat > check.mlb <<'MLB'
example.mlb
tests/microformats2-test.sml
tests/fixtures.sml
MLB
  mlton -output check check.mlb
  ./check > example.json
  if [ -n "$suite" ]; then python3 tests/compare.py; fi
  printf 'example.mlb\ntests/duplicate-class.sml\n' > negative.mlb
  if mlton -stop tc negative.mlb > negative.log 2>&1; then
    echo "MLton accepted duplicate class attributes" >&2
    exit 1
  fi
  grep -q 'expects:' negative.log || { cat negative.log >&2; exit 1; }
  echo "MLton tests passed"
  tested=yes
fi
[ "$tested" = yes ] || { echo "Install SML/NJ or MLton" >&2; exit 1; }

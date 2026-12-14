#!/usr/bin/env bash
# Build HeidiSQL through lazbuild, with the current commit count of the
# branch plus 10000 injected as BuildNr in heidisql.lpi. The committed BuildNr
# is 0, which means "derive from commit count". The offset keeps v13 build
# numbers above the v12 revisions (r6783), as the v12 updater only offers a
# release with a higher revision than its own. Major, minor and revision numbers
# are managed manually in heidisql.lpi and are not touched here.
#
# The Lazarus IDE does not write BuildNr=0 (the default value) back into the
# lpi, so after saving the project in the IDE the <BuildNr> element can be
# missing entirely. The injection below therefore also inserts the element
# when it is absent.
#
# The original heidisql.lpi is restored byte-exactly afterwards, also when
# lazbuild or this script fails, so no build number is ever committed.
#
# Usage: ./lazbuild-with-buildnr.sh <lazbuild-and-args...>
# Override the injected number with BUILDNR=<n> if ever needed.
set -euo pipefail

cd "$(dirname "$0")"

if [ $# -eq 0 ] || ! command -v "$1" >/dev/null 2>&1; then
  echo "ERROR: lazbuild not found (got '${1:-}'). Put lazbuild into PATH or pass LAZBUILD=/path/to/lazbuild to make." >&2
  exit 1
fi
LPI=heidisql.lpi
BUILDNR="${BUILDNR:-$(( $(git rev-list --count HEAD 2>/dev/null || echo 0) + 10000 ))}"

backup="$(mktemp)"
trap 'mv -f "$backup" "$LPI"' EXIT
cp "$LPI" "$backup"

# Avoid "sed -i": its argument handling differs between GNU and BSD sed.
# Instead, transform the backup into the lpi. awk rather than sed, because
# the element may be missing (see header comment) and then has to be
# inserted, not just replaced.
awk -v buildnr="$BUILDNR" '
  {
    if (!seen && $0 ~ /<BuildNr[ \t]/) {
      seen = 1
      sub(/<BuildNr Value="[0-9]*"\/>/, "<BuildNr Value=\"" buildnr "\"/>")
    } else if (!seen && $0 ~ /<\/VersionInfo>/) {
      eol = ($0 ~ /\r$/) ? "\r" : ""
      print "      <BuildNr Value=\"" buildnr "\"/>" eol
      seen = 1
    }
    print
  }
' "$backup" > "$LPI"
if ! grep -q "<BuildNr Value=\"$BUILDNR\"/>" "$LPI"; then
  echo "ERROR: could not inject BuildNr=$BUILDNR into $LPI (no <BuildNr> element and no </VersionInfo> found)" >&2
  exit 1
fi
echo "=== Building with BuildNr=$BUILDNR"

"$@"

# Overwrite the exe's manifest resource with res/manifest.xml (adds the
# DWrite.dll hijacking guard the IDE template cannot emit). No-op when the
# build did not produce a Windows exe. Must happen before any signing.
# Invoked via "bash" so it also works on unix runners where the checkout
# may lack the executable bit.
bash ./patch-manifest.sh

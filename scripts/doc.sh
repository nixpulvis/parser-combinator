#!/usr/bin/env bash
# Build the manual as a standalone site in _site/.
set -euo pipefail

cd "$(dirname "$0")/.."

# The examples in the manual require modules from parser-combinator. So
# make this checkout the parser-combinator collection, whatever the name
# of its directory is. Racket searches PLTCOLLECTS before installed
# packages, so this checkout wins over an installed copy of the package.
collects=$(mktemp -d)
trap 'rm -rf "$collects"' EXIT
ln -s "$PWD" "$collects/parser-combinator"
export PLTCOLLECTS="$collects:"

rm -rf _site

# Point links into the Racket docs at docs.racket-lang.org, not at the
# local installation.
raco scribble --htmls \
  --dest . --dest-name _site \
  --redirect-main https://docs.racket-lang.org/ \
  ++main-xref-in \
  scribblings/parser-combinator.scrbl

# Stop Pages from running Jekyll over the built site.
touch _site/.nojekyll

#!/usr/bin/env bash
# Build and test every app (a directory with a miso.yml), and collect their
# public/ directories in _site/, with a generated index page.
set -euo pipefail
cd "$(dirname "$0")"

rm -rf _site
mkdir _site
links=""
for yml in */miso.yml; do
  app=${yml%/miso.yml}
  echo "=== $app"
  (
    cd "$app"
    rm -rf public # leftovers of miso dev
    miso build
    if grep -q '^tests:' miso.yml; then miso test; fi
  )
  cp -r "$app/public" "_site/$app"
  title=$(sed -n 's:.*<title>\(.*\)</title>.*:\1:p' "$app/static/index.html")
  links+="    <li><a href=\"$app/\">${title:-$app}</a></li>"$'\n'
done

cat > _site/index.html <<HTML
<!DOCTYPE html>
<html lang="en">
  <head>
    <meta charset="utf-8">
    <meta name="viewport" content="width=device-width, initial-scale=1">
    <meta name="color-scheme" content="light dark">
    <title>miso playground</title>
  </head>
  <body>
    <h1>miso playground</h1>
    <ul>
$links    </ul>
  </body>
</html>
HTML

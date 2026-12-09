#!/bin/sh
# scripts/ogp/icon.svg から, リンクのカードの画像 (images/ogp-square.png, 1200x1200),
# favicon (favicon.ico, 16/32/48px) と apple-touch-icon (images/apple-touch-icon.png, 180px) を作る.
# headless Chrome と ImageMagick (magick) を使う. repo の root で実行する.
set -e
chrome="/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
"$chrome" --headless=new --hide-scrollbars --window-size=1200,1200 \
  --screenshot=images/ogp-square.png "file://$PWD/scripts/ogp/icon.svg" 2>/dev/null
magick images/ogp-square.png -resize 180x180 images/apple-touch-icon.png
magick images/ogp-square.png -define icon:auto-resize=48,32,16 favicon.ico

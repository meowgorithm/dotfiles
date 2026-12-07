#!/usr/bin/env bash
set -euo pipefail

url="https://mail.google.com"
args=(--app="$url" --class=gmail)

if [[ "$(uname)" == Darwin ]]; then
	exec open -na "Google Chrome" --args "${args[@]}" "$@"
fi

for browser in google-chrome-stable google-chrome chromium; do
	if command -v "$browser" &>/dev/null; then
		exec "$browser" "${args[@]}" "$@"
	fi
done

echo "error: no Chrome or Chromium found in PATH" >&2
exit 1

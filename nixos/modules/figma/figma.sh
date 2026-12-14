#!/usr/bin/env bash
set -euo pipefail

exec @chromium@ --ozone-platform=wayland --app=https://www.figma.com "$@"

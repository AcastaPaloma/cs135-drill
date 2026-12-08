#!/bin/bash
# Double-click (macOS) or run ./start.command
cd "$(dirname "$0")"
RACKET="$(command -v racket)"
if [ -z "$RACKET" ]; then RACKET="$(ls -d /Applications/Racket*/bin/racket 2>/dev/null | tail -1)"; fi
if [ -z "$RACKET" ]; then echo "Racket not found. Install it from https://racket-lang.org"; exit 1; fi
URL="http://localhost:${PORT:-8135}"
( sleep 2; (command -v open >/dev/null && open "$URL") || (command -v xdg-open >/dev/null && xdg-open "$URL") ) >/dev/null 2>&1 &
exec "$RACKET" racket/server.rkt

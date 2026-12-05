#!/usr/bin/env bash
# =============================================================================
# Starts the PUBLIC HoloViz explorer (Panel) on 127.0.0.1 only, to be
# published by nginx at https://<host>/<prefix>/ (see README.md).
# Run as the user that owns the Python environment (e.g. ecor), directly or
# through the systemd unit spatiotemporal-public.service.
#
# Settings (environment variables, with defaults):
#   STDB_PYTHON         Python with panel + psycopg  (~/.virtualenvs/r-reticulate/bin/python)
#   STDB_ENV_FILE       .env of the read-only user   (inst/docker/.env.www)
#   STDB_PUBLIC_HOST    public host name             (rendena103.cloud)
#   STDB_PUBLIC_PREFIX  URL path                     (spatiotemporal)
#   STDB_PUBLIC_PORT    local port                   (5010)
#   STDB_PUBLIC_PROCS   Panel worker processes       (2)
#   STDB_CACHE_TTL      seconds before stations and availability are read again (3600)
#   STDB_DYNAMIC        1 = tabs computed only when opened (default 1 here)
# =============================================================================
set -euo pipefail

APP_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"          # inst/holoviz-bd
PYTHON="${STDB_PYTHON:-$HOME/.virtualenvs/r-reticulate/bin/python}"
ENV_FILE="${STDB_ENV_FILE:-$APP_DIR/../docker/.env.www}"
HOST="${STDB_PUBLIC_HOST:-rendena103.cloud}"
PREFIX="${STDB_PUBLIC_PREFIX:-spatiotemporal}"
PORT="${STDB_PUBLIC_PORT:-5010}"
PROCS="${STDB_PUBLIC_PROCS:-2}"
export STDB_DYNAMIC="${STDB_DYNAMIC:-1}"

[ -x "$PYTHON" ] || { echo "Python not found: $PYTHON (set STDB_PYTHON)" >&2; exit 1; }
[ -f "$ENV_FILE" ] || { echo ".env file not found: $ENV_FILE (see deploy/env.www.example)" >&2; exit 1; }

cd "$APP_DIR"
echo "Public explorer: 127.0.0.1:$PORT/$PREFIX/ -> https://$HOST/$PREFIX/  (env: $ENV_FILE)"
exec "$PYTHON" -m panel serve app.py \
  --address 127.0.0.1 --port "$PORT" \
  --prefix "$PREFIX" --index app \
  --use-xheaders \
  --allow-websocket-origin "$HOST" \
  --num-procs "$PROCS" \
  --args --env "$ENV_FILE" --public

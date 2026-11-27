#!/usr/bin/env bash
# Midden development Postgres.
#
#   scripts/dev.sh start-pg   # initialize/start PG :5438, create db midden
#   scripts/dev.sh stop-pg    # stop, keeping the cluster
#   scripts/dev.sh status
#   scripts/dev.sh clean      # stop and DELETE the cluster
#
# Env:
#   MIDDEN_DATA_DIR  cluster dir          default /tmp/midden-pgsup
#   MIDDEN_DEV_DIR   logs and pid files   default /tmp/midden-dev
#   MIDDEN_DB_HOST   socket dir           default /tmp
#   MIDDEN_DB_PORT   port                 default 5438
#   MIDDEN_DB_NAME   database             default midden
#   MIDDEN_DB_USER   local trust user     default midden
#
# This cluster is deliberately separate from tuna's: midden owns one write
# truth and must not share a database with another project.

set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
DATA_DIR="${MIDDEN_DATA_DIR:-/tmp/midden-pgsup}"
DEV_DIR="${MIDDEN_DEV_DIR:-/tmp/midden-dev}"
SOCKET_DIR="${MIDDEN_DB_HOST:-/tmp}"
DB_PORT="${MIDDEN_DB_PORT:-5438}"
DB_NAME="${MIDDEN_DB_NAME:-midden}"
DB_USER="${MIDDEN_DB_USER:-midden}"

mkdir -p "$DEV_DIR"
pidfile="$DEV_DIR/pg.pid"

psql_db() {
  psql -h "$SOCKET_DIR" -p "$DB_PORT" -U "$DB_USER" -d "$DB_NAME" "$@"
}

psql_admin() {
  psql -h "$SOCKET_DIR" -p "$DB_PORT" -U "$DB_USER" -d postgres "$@"
}

ensure_db() {
  if ! psql_admin -tAc "SELECT 1" >/dev/null 2>&1; then
    echo "[midden] postgres is not reachable at $SOCKET_DIR:$DB_PORT" >&2
    exit 1
  fi
  if ! psql_db -tAc "SELECT 1" >/dev/null 2>&1; then
    psql_admin -q -c "CREATE DATABASE $DB_NAME" >/dev/null
  fi
}

start_pg() {
  if [ -f "$pidfile" ] && kill -0 "$(cat "$pidfile")" 2>/dev/null; then
    echo "[midden] pg already running (pid $(cat "$pidfile"))"
    ensure_db
    return
  fi
  if [ -d "$DATA_DIR" ] && pg_ctl -D "$DATA_DIR" status >/dev/null 2>&1; then
    echo "[midden] pg already running"
    ensure_db
    return
  fi
  if [ ! -d "$DATA_DIR" ]; then
    echo "[midden] initializing $DATA_DIR"
    initdb -D "$DATA_DIR" -U "$DB_USER" --auth=trust >/dev/null
  fi
  echo "[midden] starting pg on $SOCKET_DIR:$DB_PORT"
  pg_ctl -D "$DATA_DIR" -o "-k $SOCKET_DIR -p $DB_PORT" -l "$DEV_DIR/pg.log" start >/dev/null
  for _ in $(seq 1 40); do
    if psql_admin -tAc "SELECT 1" >/dev/null 2>&1; then break; fi
    sleep 0.25
  done
  ensure_db
  echo "[midden] ready (db=$DB_NAME)"
}

stop_pg() {
  if pg_ctl -D "$DATA_DIR" status >/dev/null 2>&1; then
    pg_ctl -D "$DATA_DIR" -m fast stop >/dev/null
    echo "[midden] pg stopped"
  else
    echo "[midden] pg not running"
  fi
}

status() {
  if pg_ctl -D "$DATA_DIR" status >/dev/null 2>&1; then
    echo "  running  pg on $SOCKET_DIR:$DB_PORT (db $DB_NAME)"
  else
    echo "  stopped  pg"
  fi
}

clean() {
  stop_pg
  rm -rf "$DATA_DIR"
  echo "[midden] cluster deleted ($DATA_DIR)"
}

case "${1:-}" in
  start-pg) start_pg ;;
  stop-pg) stop_pg ;;
  status) status ;;
  clean) clean ;;
  *) sed -n '2,20p' "$0" | sed 's/^# \{0,1\}//'; exit 1 ;;
esac

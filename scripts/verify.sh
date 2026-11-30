#!/usr/bin/env bash
# midden/scripts/verify.sh - receipt-compatible test gate for Midden.
#
#   bash midden/scripts/verify.sh          # 20 pure conformance suites
#   bash midden/scripts/verify.sh --store  # pure suites + Postgres store_integration
#
# Forces fresh execution (--force) so cached dune runs never emit an empty
# log, preserves raw test output verbatim, and appends a COUNTS line for
# tuna/scripts/gate-receipts/adapt.sh. Never fail-open: nonzero exits force
# failed >= 1, skipped suites are reported in skipped=, and an empty run
# prints no COUNTS line (unparsed -> unverified).

set -euo pipefail

MODE="pure"
case "${1:-}" in
  "") ;;
  --store) MODE="store" ;;
  *) echo "usage: verify.sh [--store]" >&2; exit 2 ;;
esac

ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
cd "$ROOT"

TMP_LOG="$(mktemp "${TMPDIR:-/tmp}/midden-verify.XXXXXX.log")"
TEST_DB=""
PSQL="psql"
command -v psql >/dev/null 2>&1 || PSQL="$HOME/pg/bin/psql"
SOCKET_DIR="${MIDDEN_DB_HOST:-/tmp}"
DB_PORT="${MIDDEN_DB_PORT:-5438}"
DB_USER="${MIDDEN_DB_USER:-midden}"

cleanup() {
  rm -f "$TMP_LOG"
  if [ -n "$TEST_DB" ]; then
    "$PSQL" -h "$SOCKET_DIR" -p "$DB_PORT" -U "$DB_USER" -d postgres -q \
      -c "DROP DATABASE IF EXISTS \"$TEST_DB\" WITH (FORCE)" >/dev/null 2>&1 \
      || "$PSQL" -h "$SOCKET_DIR" -p "$DB_PORT" -U "$DB_USER" -d postgres -q \
           -c "DROP DATABASE IF EXISTS \"$TEST_DB\"" >/dev/null 2>&1 \
      || true
  fi
}
trap cleanup EXIT

rc=0
set +e
dune build --root=. --display=quiet @@midden/runtest @midden/test/runtest --force \
  >"$TMP_LOG" 2>&1
pure_rc=$?
set -e
cat "$TMP_LOG"
if [ "$pure_rc" -ne 0 ]; then
  rc=$pure_rc
fi

if [ "$MODE" = "store" ]; then
  DATA_DIR="${MIDDEN_DATA_DIR:-$HOME/.cache/midden-pg}"
  DEV_DIR="${MIDDEN_DEV_DIR:-$HOME/.cache/midden-pg-dev}"
  mkdir -p "$DEV_DIR"
  pg_ready=0
  if "$PSQL" -h "$SOCKET_DIR" -p "$DB_PORT" -U "$DB_USER" -d postgres -tAc "SELECT 1" >/dev/null 2>&1; then
    pg_ready=1
  else
    set +e
    MIDDEN_DATA_DIR="$DATA_DIR" MIDDEN_DEV_DIR="$DEV_DIR" \
      MIDDEN_DB_HOST="$SOCKET_DIR" MIDDEN_DB_PORT="$DB_PORT" MIDDEN_DB_USER="$DB_USER" \
      flock -w 60 "$DEV_DIR/start-pg.lock" bash "$ROOT/midden/scripts/dev.sh" start-pg >/dev/null
    boot_rc=$?
    set -e
    if [ "$boot_rc" -eq 0 ] && "$PSQL" -h "$SOCKET_DIR" -p "$DB_PORT" -U "$DB_USER" -d postgres -tAc "SELECT 1" >/dev/null 2>&1; then
      pg_ready=1
    fi
  fi

  if [ "$pg_ready" -eq 1 ]; then
    TEST_DB="midden_test_$$_${RANDOM:-0}"
    "$PSQL" -h "$SOCKET_DIR" -p "$DB_PORT" -U "$DB_USER" -d postgres -q \
      -c "CREATE DATABASE \"$TEST_DB\"" >/dev/null
    STORE_LOG="$(mktemp "${TMPDIR:-/tmp}/midden-store.XXXXXX.log")"
    set +e
    MIDDEN_TEST_PG=1 MIDDEN_DB_HOST="$SOCKET_DIR" MIDDEN_DB_PORT="$DB_PORT" \
      MIDDEN_DB_USER="$DB_USER" MIDDEN_DB_NAME="$TEST_DB" \
      dune build --root=. --display=quiet @midden/store/runtest --force \
      >"$STORE_LOG" 2>&1
    store_rc=$?
    set -e
    cat "$STORE_LOG"
    cat "$STORE_LOG" >>"$TMP_LOG"
    rm -f "$STORE_LOG"
    if [ "$store_rc" -ne 0 ]; then
      rc=$store_rc
    fi
  else
    echo "store-integration: SKIP (postgres unavailable at $SOCKET_DIR:$DB_PORT)" | tee -a "$TMP_LOG"
    rc=1
  fi
fi

counts="$(LC_ALL=C awk -v rc="$rc" '
  /^[a-z0-9_-]+: ok([[:space:]]|$)/ { passed++; next }
  /^[a-z0-9_-]+: [0-9]+ failure\(s\)/ { failed += ($2 + 0); next }
  /^[a-z0-9_-]+: SKIP([[:space:]]|$)/ { skipped++; next }
  END {
    if (rc != 0 && failed == 0 && skipped == 0) failed = 1
    run = passed + failed + skipped
    if (run > 0) printf "COUNTS run=%d passed=%d failed=%d skipped=%d\n", run, passed, failed, skipped
  }
' "$TMP_LOG")"

if [ -n "$counts" ]; then
  printf '%s\n' "$counts"
fi

exit "$rc"

#!/usr/bin/env bash
#
# Agent-access script for the Relentless Groove deployment.
#
# Provides the coding agent with a single, documented way to:
#   1. Read Cloud Run application logs.
#   2. Run a SQL query against the Neon Postgres database.
#
# Requirements (installed + authenticated once, see README / ADR 0001):
#   - gcloud  (gcloud auth login + gcloud config set project)
#   - psql    (or `docker run` as fallback)
#
# Usage:
#   scripts/agent.sh logs [--tail N]
#   scripts/agent.sh sql "<query>" [--write]
#
set -euo pipefail

PROJECT="${GCP_PROJECT:-}"
REGION="us-central1"
SERVICE="relentless-groove-api"
TAIL=100
WRITE=0

log() { printf 'agent> %s\n' "$*" >&2; }

usage() {
  cat >&2 <<'EOF'
Usage:
  scripts/agent.sh logs [--tail N]
  scripts/agent.sh sql "<query>" [--write]

  logs   Read the API's Cloud Run logs.
  sql    Run one SQL query against the production Neon database.

  --tail N   Number of log lines to read (default: 100).
  --write    Open a read-write SQL session (default: read-only).

The sql command reads DATABASE_URL_PROD and its session is read-only unless
--write is given.
EOF
}

die() {
  log "$*"
  usage
  exit 2
}

args=()
while [[ $# -gt 0 ]]; do
  case "$1" in
    --tail)
      [[ $# -ge 2 ]] || die "--tail requires a number"
      TAIL="$2"
      shift 2
      ;;
    --tail=*)
      TAIL="${1#--tail=}"
      shift
      ;;
    --write)
      WRITE=1
      shift
      ;;
    --)
      shift
      args+=("$@")
      break
      ;;
    -*)
      die "unknown option: $1"
      ;;
    *)
      args+=("$1")
      shift
      ;;
  esac
done
set -- "${args[@]}"

[[ "$TAIL" =~ ^[0-9]+$ ]] || die "--tail requires a non-negative number"
[[ $# -gt 0 ]] || die "missing command (logs|sql)"
cmd="$1"
shift

case "$cmd" in
  logs)
    ((WRITE)) && die "--write is only valid for sql"
    [[ $# -eq 0 ]] || die "unexpected argument: $1"
    [[ -n "$PROJECT" ]] || die "GCP_PROJECT is not set."
    log "Reading logs for ${SERVICE}"
    gcloud run services logs read "$SERVICE" \
      --project "$PROJECT" \
      --region "$REGION" \
      --limit "$TAIL"
    ;;
  sql)
    [[ $# -gt 0 ]] || die "sql requires a query string"
    query="$1"
    shift
    [[ $# -eq 0 ]] || die "unexpected argument: $1"

    url="${DATABASE_URL_PROD:-}"
    [[ -n "$url" ]] || die "DATABASE_URL_PROD is not set."

    if ((WRITE)); then
      session="read-write"
      write_note=" (--write)"
    else
      session="read-only"
      write_note=""
      # Refuse writes at the server, however the query is worded. A deliberate
      # write needs --write; see docs/specs/agent-access-script.md.
      export PGOPTIONS="-c default_transaction_read_only=on"
    fi
    log "Running SQL against Neon (${session} session${write_note}): ${query}"

    if command -v psql >/dev/null 2>&1; then
      psql "$url" -c "$query"
    else
      log "psql not found; using Docker."
      docker run --rm -i -e PGOPTIONS postgres:16-alpine psql "$url" -c "$query"
    fi
    ;;
  *)
    die "unknown command: ${cmd} (expected logs|sql)"
    ;;
esac

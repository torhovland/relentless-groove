# Agent access script

`scripts/agent.sh` gives the coding agent read access to deployed state without
a database client:

- `scripts/agent.sh logs api` reads the current Cloud Run logs.
- `scripts/agent.sh sql "SELECT ..."` opens a read-only session against
  `DATABASE_URL_PROD`.

`--tail N` changes the log line limit and `--write` is the maintainer's explicit
opt-in to a read-write SQL session. The script reads `GCP_PROJECT` for logs and
`DATABASE_URL_PROD` for SQL, and never echoes the connection string.

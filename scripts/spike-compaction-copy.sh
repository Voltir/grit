#!/usr/bin/env bash
# Spike (result compaction, not for main): copy a kept bench coder database to <target> and
# lay this build's schema drift over the copy (attestations.membership, the links and authors
# views, tool_requests.classification_id), so `scripts/eval compact` can read a turn recorded
# before them. The source is never written. Drop the copy with `dropdb` when done.
#
#   scripts/spike-compaction-copy.sh <source-db> <target-db>
set -euo pipefail
[ $# -eq 2 ] || { sed -n '2,7p' "$0" >&2; exit 2; }
here=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
main=$(cd "$(git -C "$here" rev-parse --path-format=absolute --git-common-dir)/.." && pwd)
c() { docker compose --project-directory "$main" exec -T postgres "$@"; }
c createdb -U grit -T "$1" "$2" < /dev/null
{
  cat <<'SQL'
ALTER TABLE grit.attestations ADD COLUMN IF NOT EXISTS membership TEXT;
UPDATE grit.attestations SET membership = CASE WHEN member THEN 'full' ELSE 'none' END;
ALTER TABLE grit.tool_requests ADD COLUMN IF NOT EXISTS classification_id SMALLINT;
DROP VIEW IF EXISTS grit.links CASCADE;
SQL
  awk '/CREATE OR REPLACE VIEW grit.links/{p=1} p{print} p&&/;[[:space:]]*$/{exit}' "$here/core/dbos/resources/schema.sql"
  awk '/CREATE OR REPLACE VIEW grit.authors/{p=1} p{print} p&&/;[[:space:]]*$/{exit}' "$here/core/dbos/resources/schema.sql"
} | c psql -U grit -d "$2" -q -v ON_ERROR_STOP=1
echo "copied $1 to $2"

-- One-off, for a database whose grit.attestations was made with `member BOOLEAN`, before a realm
-- could attest a program it installed: replaces it with `membership`, `full` where it was true and
-- `none` where it was false or null, under the CHECK schema.sql now creates. grit.links reads the
-- column and grit.authors reads grit.links, so both views are dropped here, and the next engine
-- start recreates them from schema.sql. Run once, in one transaction, with no engine running on the
-- database, before an engine of the build that reads `membership` starts; running it again changes
-- nothing.
-- AttestationsMembershipMigrationTests runs this file.
BEGIN;

DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM information_schema.columns
                WHERE table_schema = 'grit' AND table_name = 'attestations'
                  AND column_name = 'member') THEN
        DROP VIEW IF EXISTS grit.authors;
        DROP VIEW IF EXISTS grit.links;
        ALTER TABLE grit.attestations ADD COLUMN membership TEXT;
        UPDATE grit.attestations SET membership = CASE WHEN member THEN 'full' ELSE 'none' END;
        ALTER TABLE grit.attestations
            ALTER COLUMN membership SET NOT NULL,
            ADD CONSTRAINT attestations_membership_check
                CHECK (membership IN ('full', 'automated', 'none')),
            DROP COLUMN member;
    END IF;
END $$;

COMMIT;

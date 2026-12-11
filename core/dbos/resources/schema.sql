-- grit app schema, applied idempotently at startup.
-- DBOS system tables (dbos.*) are managed separately by DBOS's own migrations.
-- No migrations yet: until a database holds real data, change this file and run
-- scripts/reset-db. IF NOT EXISTS never reshapes a
-- table, so a changed table needs the reset.

CREATE SCHEMA IF NOT EXISTS grit;

-- BM25 ranking (ADR 0005). The image preloads the library; this makes it usable here.
CREATE EXTENSION IF NOT EXISTS pg_textsearch;

-- The searchable text of a stored payload (PayloadJson): a message's user text, its
-- assistant text blocks, a tool result's content; a heard message's text; a post's text; a summary's text; a closing entry's
-- flows (ClosingJson): its prose, its outcome, the lines it added, resolved or dropped and
-- how or why. Never the balance it carries, which repeats in every closing: the closing
-- that added a line holds it in its flows. Never reasoning,
-- tool-call arguments, or any other kind of payload. IMMUTABLE, so the generated column
-- below may call it.
CREATE OR REPLACE FUNCTION grit.entry_text(payload jsonb) RETURNS text
LANGUAGE sql IMMUTABLE PARALLEL SAFE STRICT
RETURN CASE payload ->> 'kind'
    WHEN 'message' THEN concat_ws(' ',
        payload #>> '{message,text}',
        (SELECT string_agg(b ->> 'text', ' ')
           FROM jsonb_array_elements(
                  CASE WHEN jsonb_typeof(payload #> '{message,blocks}') = 'array'
                       THEN payload #> '{message,blocks}' ELSE '[]'::jsonb END) AS b
          WHERE b ->> 'type' = 'text'),
        payload #>> '{message,content}')
    WHEN 'heard' THEN payload ->> 'text'
    WHEN 'posted' THEN payload ->> 'text'
    WHEN 'summary' THEN payload ->> 'text'
    WHEN 'closed' THEN concat_ws(' ',
        payload #>> '{closing,flows,prose}',
        payload #>> '{closing,flows,outcome}',
        (SELECT string_agg(concat_ws(' ',
                  change #>> '{added,text}',
                  change #>> '{resolved,text}', change ->> 'how',
                  change #>> '{dropped,text}',
                  CASE WHEN change ? 'dropped' THEN change ->> 'why' END), ' ')
           FROM jsonb_array_elements(
                  CASE WHEN jsonb_typeof(payload #> '{closing,flows,changes}') = 'array'
                       THEN payload #> '{closing,flows,changes}' ELSE '[]'::jsonb END) AS change))
END;

-- Visibility labels (ADR 0030), as the lattice they are: a level, the rank of
-- grit.core.visibility.Level (0 for public, up to 3 for restricted), and the compartments a
-- deployment declared, in canonical form (grit.canonical_compartments). One label dominates
-- another when its level is at least the other's and it holds each of the other's
-- compartments. Scala's Label and these functions are bound by LabelContract; LabelParts is the
-- one translation between them.
DO $$ BEGIN
    CREATE TYPE grit.classification AS (level SMALLINT, compartments TEXT[]);
EXCEPTION WHEN duplicate_object THEN NULL;
END $$;

-- Compartments in canonical form: distinct, sorted bytewise (as Scala's String order sorts
-- them), no NULL, and no level's name. IMMUTABLE, so a CHECK may call it.
CREATE OR REPLACE FUNCTION grit.canonical_compartments(compartments TEXT[]) RETURNS TEXT[]
LANGUAGE sql IMMUTABLE PARALLEL SAFE
RETURN ARRAY(
    SELECT c FROM (SELECT DISTINCT c FROM unnest(compartments) AS c
                    WHERE c IS NOT NULL
                      AND c NOT IN ('public', 'internal', 'confidential', 'restricted')) AS d
     ORDER BY c COLLATE "C");

CREATE OR REPLACE FUNCTION grit.classification_dominates(a grit.classification, b grit.classification) RETURNS BOOLEAN
LANGUAGE sql IMMUTABLE PARALLEL SAFE
RETURN (a).level >= (b).level AND (b).compartments <@ (a).compartments;

-- The least label dominating both.
CREATE OR REPLACE FUNCTION grit.classification_join(a grit.classification, b grit.classification) RETURNS grit.classification
LANGUAGE sql IMMUTABLE PARALLEL SAFE
RETURN ROW(greatest((a).level, (b).level),
           grit.canonical_compartments((a).compartments || (b).compartments))::grit.classification;

-- The greatest label both dominate.
CREATE OR REPLACE FUNCTION grit.classification_meet(a grit.classification, b grit.classification) RETURNS grit.classification
LANGUAGE sql IMMUTABLE PARALLEL SAFE
RETURN ROW(least((a).level, (b).level),
           grit.canonical_compartments(ARRAY(SELECT unnest((a).compartments)
                                             INTERSECT
                                             SELECT unnest((b).compartments))))::grit.classification;

-- The join of every label aggregated; public over none.
CREATE OR REPLACE AGGREGATE grit.classification_join_agg(grit.classification) (
    SFUNC = grit.classification_join,
    STYPE = grit.classification,
    INITCOND = '(0,{})'
);

-- The compartment sets this database has run under (grit.core.visibility.Compartments), one
-- row per compartment of each version; the current set is the highest version. Levels are
-- grit's and are not stored here. A start declaring a superset of the current set writes it as
-- the next version; a start dropping one is refused (SqlLabels.reconcile).
-- Retention: kept: versions × compartments, tens of rows; a version is added only when a
-- deployment declares a new compartment.
CREATE TABLE IF NOT EXISTS grit.compartments (
    version     INTEGER NOT NULL CHECK (version >= 1),
    compartment TEXT NOT NULL,
    PRIMARY KEY (version, compartment)
);

-- Labels in use, interned (grit.intern_classification, their one writer), and the compartment set's
-- version each was first interned under. Id 1 is public, every classification_id column's default.
-- Retention: kept: tens of rows; never deleted, as rows of other tables name them. An intern
-- past SMALLINT fails, and what was being labelled with it is not written.
CREATE TABLE IF NOT EXISTS grit.classifications (
    id           SMALLINT GENERATED BY DEFAULT AS IDENTITY (START WITH 2) PRIMARY KEY,
    level        SMALLINT NOT NULL CHECK (level BETWEEN 0 AND 3),
    compartments TEXT[] NOT NULL
                 CHECK (compartments = grit.canonical_compartments(compartments)),
    made_under   INTEGER NOT NULL DEFAULT 1,
    UNIQUE (level, compartments)
);

INSERT INTO grit.classifications (id, level, compartments) OVERRIDING SYSTEM VALUE VALUES (1, 0, '{}')
    ON CONFLICT DO NOTHING;

-- `l`'s id in grit.classifications, interned on first use under the newest compartment set's version.
-- Refused (by grit.classifications' CHECKs) when `l` is not in canonical form. Looked up before it
-- inserts, so a label already interned takes no identity value; a concurrent intern of the
-- same label is waited for and its row returned.
CREATE OR REPLACE FUNCTION grit.intern_classification(l grit.classification) RETURNS SMALLINT
LANGUAGE plpgsql VOLATILE
AS $$
DECLARE
    interned SMALLINT;
BEGIN
    LOOP
        SELECT id INTO interned FROM grit.classifications
         WHERE level = (l).level AND compartments = (l).compartments;
        IF interned IS NOT NULL THEN
            RETURN interned;
        END IF;
        INSERT INTO grit.classifications (level, compartments, made_under)
        VALUES ((l).level, (l).compartments,
                coalesce((SELECT max(version) FROM grit.compartments), 1))
        ON CONFLICT (level, compartments) DO NOTHING
        RETURNING id INTO interned;
        IF interned IS NOT NULL THEN
            RETURN interned;
        END IF;
    END LOOP;
END
$$;

-- Integrity labels (ADR 0036), the Biba lattice beside the classifications: a level, the rank of
-- grit.core.visibility.Integrity.Level (0 for untrusted, 1 outside, 2 member, 3 authority), and
-- the compartments it is endorsed in, in canonical form (grit.canonical_compartments). One
-- dominates another when its level is at least the other's and it holds each of the other's
-- compartments; what is made from several is believed at their meet. Scala's Integrity and these
-- functions are bound by IntegrityLatticeContract. Never a row-hiding predicate.
DO $$ BEGIN
    CREATE TYPE grit.integrity AS (level SMALLINT, compartments TEXT[]);
EXCEPTION WHEN duplicate_object THEN NULL;
END $$;

CREATE OR REPLACE FUNCTION grit.integrity_dominates(a grit.integrity, b grit.integrity) RETURNS BOOLEAN
LANGUAGE sql IMMUTABLE PARALLEL SAFE
RETURN (a).level >= (b).level AND (b).compartments <@ (a).compartments;

-- The greatest integrity both dominate. STRICT, so integrity_meet_agg starts from its first value.
CREATE OR REPLACE FUNCTION grit.integrity_meet(a grit.integrity, b grit.integrity) RETURNS grit.integrity
LANGUAGE sql IMMUTABLE STRICT PARALLEL SAFE
RETURN ROW(least((a).level, (b).level),
           grit.canonical_compartments(ARRAY(SELECT unnest((a).compartments)
                                             INTERSECT
                                             SELECT unnest((b).compartments))))::grit.integrity;

-- The meet of every integrity aggregated; NULL over none, since the meet's identity (grit's own
-- level, authority in every declared compartment) is the deployment's, not this database's.
CREATE OR REPLACE AGGREGATE grit.integrity_meet_agg(grit.integrity) (
    SFUNC = grit.integrity_meet,
    STYPE = grit.integrity
);

-- Integrity labels in use, interned (grit.intern_integrity, their one writer). Id 1 is untrusted
-- and id 2 member, each with no compartment.
-- Retention: kept: at most the four levels times the compartment sets endorsed, tens of rows;
-- never deleted, as rows of other tables name them. An intern past SMALLINT fails, and what was
-- being labelled with it is not written.
CREATE TABLE IF NOT EXISTS grit.integrity_labels (
    id           SMALLINT GENERATED BY DEFAULT AS IDENTITY (START WITH 3) PRIMARY KEY,
    level        SMALLINT NOT NULL CHECK (level BETWEEN 0 AND 3),
    compartments TEXT[] NOT NULL
                 CHECK (compartments = grit.canonical_compartments(compartments)),
    UNIQUE (level, compartments)
);

INSERT INTO grit.integrity_labels (id, level, compartments) OVERRIDING SYSTEM VALUE
    VALUES (1, 0, '{}'), (2, 2, '{}')
    ON CONFLICT DO NOTHING;

-- `i`'s id in grit.integrity_labels, interned on first use. Refused (by grit.integrity_labels'
-- CHECKs) when `i` is not in canonical form. Looked up before it inserts, so an integrity already
-- interned takes no identity value; a concurrent intern of the same one is waited for and its row
-- returned.
CREATE OR REPLACE FUNCTION grit.intern_integrity(i grit.integrity) RETURNS SMALLINT
LANGUAGE plpgsql VOLATILE
AS $$
DECLARE
    interned SMALLINT;
BEGIN
    LOOP
        SELECT id INTO interned FROM grit.integrity_labels
         WHERE level = (i).level AND compartments = (i).compartments;
        IF interned IS NOT NULL THEN
            RETURN interned;
        END IF;
        INSERT INTO grit.integrity_labels (level, compartments)
        VALUES ((i).level, (i).compartments)
        ON CONFLICT (level, compartments) DO NOTHING
        RETURNING id INTO interned;
        IF interned IS NOT NULL THEN
            RETURN interned;
        END IF;
    END LOOP;
END
$$;

-- Where conversations happen (grit.core.place.Place, ADR 0013): one containment tree whose
-- root is everywhere. A path runs from its namespace down: {fs,home,nick,Projects,grit},
-- {slack,acme,#grit-dev,1712.3}, {task,m0,main}, {machine,desktop,home,a} (/home/a on the
-- machine desktop), {direct,slack,T0123/U0456,1712.3} (a direct message's thread, under its
-- person's account); segments verbatim, never empty or NULL. A
-- place is recorded with its first conversation, from that conversation's origin
-- (Origin.place), or with its first grit.rooms row, and never changes; so is a conversation's
-- room (Origin.room). Which place is within which is Place.within's alone: nothing here tests it.
-- Retention: ledger: deleted when no conversation names it by place_id or room_id, and no
-- document, plugin's document, schedule or grit.rooms row by room_id or place_id (Target.Quiet).
CREATE TABLE IF NOT EXISTS grit.places (
    id   UUID PRIMARY KEY DEFAULT uuidv7(),
    path TEXT[] NOT NULL UNIQUE
         CHECK (cardinality(path) >= 1 AND array_position(path, '') IS NULL
                AND array_position(path, NULL) IS NULL)
);

-- The places of direct messages (Place.direct), which every clearance-filtered read lists
-- (SqlClearance's `direct`) so it reads their rows only in their own room: one row per direct
-- message's room and thread.
CREATE INDEX IF NOT EXISTS idx_places_direct ON grit.places (id) WHERE path[1] = 'direct';

-- The engine holding this database's lock (EngineLock, ADR 0015), as it described itself.
-- The lock is the truth; this row says who holds it. It is current only while its
-- backend_pid holds the advisory lock (pg_locks): a row a dead engine left is overwritten by
-- the next holder, and never reported, since only a process refused the lock reads it.
-- Where grit runs (a directory) is an edge's, and not here. `machine` is the holder's
-- MachineName: its host's first DNS label, lower-cased, unless GRIT_MACHINE names another.
-- Retention: kept: one row, overwritten by each holder.
CREATE TABLE IF NOT EXISTS grit.engines (
    slot         BOOLEAN PRIMARY KEY DEFAULT true CHECK (slot),
    machine      TEXT NOT NULL,
    pid          BIGINT NOT NULL,
    backend_pid  INTEGER NOT NULL,
    epoch        TEXT NOT NULL,
    started_at   TIMESTAMPTZ NOT NULL,
    heartbeat_at TIMESTAMPTZ NOT NULL
);

-- Every engine start on this database (grit.dbos.engine.Build.Started): which process, under
-- which epoch, running which grit build. Written with grit.engines' row, in one statement, so
-- a start that did not take the lock leaves none. grit.engines says who holds the lock now;
-- this is the history. `commit` and `dirty` are NULL together when the build is not known
-- (Build.Unknown). `machine` is the process's MachineName, as grit.engines'.
-- Retention: kept: one small row per start.
CREATE TABLE IF NOT EXISTS grit.engine_starts (
    id         UUID PRIMARY KEY DEFAULT uuidv7(),
    started_at TIMESTAMPTZ NOT NULL,
    machine    TEXT NOT NULL,
    pid        BIGINT NOT NULL,
    epoch      TEXT NOT NULL,
    commit     TEXT,
    dirty      BOOLEAN,
    CHECK ((commit IS NULL) = (dirty IS NULL))
);

-- Who actions are done for (grit.core.id.PrincipalId): a person, under an id minted here
-- (uuidv7), or grit itself; `local` is the person the local edge acts for (ADR 0071). A person
-- is one account's home (grit.identities) or one claimed email's person (grit.emails). Other
-- tables name a principal here, never by a free string.
-- Retention: kept; deleted by nothing (parked: forgetting a person). One row per account seen,
-- one per claimed address attested, and local and grit.
CREATE TABLE IF NOT EXISTS grit.principals (
    id   TEXT PRIMARY KEY,
    kind TEXT NOT NULL CHECK (kind IN ('person', 'grit'))
);

INSERT INTO grit.principals (id, kind) VALUES ('local', 'person'), ('grit', 'grit')
    ON CONFLICT (id) DO NOTHING;

-- Each account an action has come through (grit.core.identity.Account, as Account.written
-- spells it; never an email address), its home, and the name its source gives it
-- (Principals.name), and the zone its source places it in (Principals.zoned): an IANA id as the
-- account's source reports it, never validated by Postgres (the store writes only one
-- `ZoneId.of` reads, and reads one it does not as none). Its home is the person of its own
-- minted when it was first seen (SqlIdentities.enroll, under an advisory lock on the account,
-- so two first sightings make one person), which holds no other account. Holds PII
-- (`account`, `name`, `zone`).
-- Retention: kept; deleted by nothing yet (parked: forgetting a person). One row per account
-- seen.
CREATE TABLE IF NOT EXISTS grit.identities (
    account TEXT PRIMARY KEY,
    home    TEXT NOT NULL UNIQUE REFERENCES grit.principals(id),
    name    TEXT,
    zone    TEXT
);

-- A realm's accounts by prefix (`slack:T0123/%`): the key's default collation cannot serve
-- LIKE.
CREATE INDEX IF NOT EXISTS idx_identities_account_prefix
    ON grit.identities (account text_pattern_ops);

-- local's and grit's one account each, spelled as their ids, each its own home; no realm
-- holds either, so neither is ever attested.
INSERT INTO grit.identities (account, home) VALUES ('local', 'local'), ('grit', 'grit')
    ON CONFLICT (account) DO NOTHING;

-- The person of each claimed address a trusted realm has attested (ADR 0071): minted the first
-- time any realm attests it, under an advisory lock on the address, and every account whose
-- attestation holds it is that person. Holds PII (`email`).
-- Retention: kept; never cleared, even once no attestation holds the address (parked:
-- forgetting a person, and a new person for a reused address). One row per claimed address ever
-- attested.
CREATE TABLE IF NOT EXISTS grit.emails (
    email        TEXT PRIMARY KEY,
    principal_id TEXT NOT NULL UNIQUE REFERENCES grit.principals(id)
);

-- What its trusted realm last said of an account, and when (Voucher.vouch): `email`, the
-- address its source verified, kept only in a domain the deployment claims, else NULL;
-- `membership`, what the realm attests it: `full`, a full member; `automated`, a program it
-- installed; `none`, neither (grit.core.identity.Membership). It stands whatever its age;
-- `seen_at` only makes it due to be asked again. Holds PII (`email`). A renewal changes only
-- `seen_at`, which no index covers, so with the page's free space it is a HOT update: keep
-- `seen_at` unindexed.
-- Retention: kept, overwritten by each answer; deleted by nothing yet (parked: forgetting a
-- person). At most one row per account a trusted realm has held.
CREATE TABLE IF NOT EXISTS grit.attestations (
    account    TEXT PRIMARY KEY REFERENCES grit.identities(account),
    email      TEXT REFERENCES grit.emails(email),
    membership TEXT NOT NULL CHECK (membership IN ('full', 'automated', 'none')),
    seen_at    TIMESTAMPTZ NOT NULL
) WITH (fillfactor = 90);

CREATE INDEX IF NOT EXISTS idx_attestations_email ON grit.attestations (email);

-- Who each account is now: the person of its attestation's email, else its home; whether that
-- is by a vouching; and what its attestation says it is (`none` with none). The one definition
-- every reader joins (the opener, grit.authors). Two arms, so a read by person id or by account
-- uses an index in each (emails.principal_id or identities.home; the primary keys).
CREATE OR REPLACE VIEW grit.links AS
    -- Linked: its attestation holds a claimed email, so it is that email's person.
    SELECT a.account, i.home, e.principal_id, true AS vouched, a.membership
      FROM grit.attestations a
      JOIN grit.emails e ON e.email = a.email
      JOIN grit.identities i ON i.account = a.account
    UNION ALL
    -- At home: no attestation, or one holding no email.
    SELECT i.account, i.home, i.home AS principal_id, false AS vouched,
           COALESCE(a.membership, 'none') AS membership
      FROM grit.identities i
      LEFT JOIN grit.attestations a ON a.account = i.account
     WHERE a.email IS NULL;

-- One row per origin; `origin` is the Origin ADT as JSON, and jsonb equality
-- ignores key order, so the unique index is on the value, not its spelling. Its place is
-- its origin's, set when it is created, and so is its room (Origin.room: by identity, never by
-- containment); `created_by` the account whose message created it, and `classification_id` the
-- label it was created at (ADR 0030; SqlRooms: its room's, or for a direct message its person's
-- clearance then, which a read meets with their clearance now), each kept whoever finds it
-- later. `next_turn` and `next_seq` are past every turn and
-- entry ever written in it, purged ones included: each entry's insert raises them, under the
-- row's lock (EntryStore.lockNext), so no position is taken twice.
-- Retention: ledger: deleted whole once quiet past the ledger window (Target.Quiet).
CREATE TABLE IF NOT EXISTS grit.conversations (
    id         UUID PRIMARY KEY DEFAULT uuidv7(),
    origin     JSONB NOT NULL UNIQUE,
    place_id   UUID NOT NULL REFERENCES grit.places(id),
    room_id    UUID NOT NULL REFERENCES grit.places(id),
    created_by TEXT NOT NULL REFERENCES grit.identities(account),
    classification_id   SMALLINT NOT NULL DEFAULT 1 REFERENCES grit.classifications(id),
    created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
    next_turn  BIGINT NOT NULL DEFAULT 0,
    next_seq   BIGINT NOT NULL DEFAULT 0
);

CREATE INDEX IF NOT EXISTS idx_conversations_place ON grit.conversations (place_id);
CREATE INDEX IF NOT EXISTS idx_conversations_room ON grit.conversations (room_id);
-- Containment on the origin (`origin @> …`), which the unique index's equality does not serve:
-- a parent turn's spawned children, found by the parent named in their origin (SpawnInbox.granted).
CREATE INDEX IF NOT EXISTS idx_conversations_origin ON grit.conversations
    USING gin (origin jsonb_path_ops);

-- A room grit knows beyond its conversations (ADR 0033): its access as its edge last reported
-- it, the label people set for it through grit (NULL: none), whether it is quiet, its baseline,
-- and its edge's bot's membership: joined_at, left_at (each kept only when later than the other's
-- event, Joins.Kept), and backfilled_join, the joined_at whose backfill is done or was skipped.
-- Every transaction reads every row when it opens (SqlRecorded).
-- Retention: kept, until an edge's open forgets a room its bot left over a day ago
-- (Joins.KeptLeft) and has not rejoined, unless someone labelled, quieted or set a baseline for
-- it (Joins.forget); kept that long so a join reported late is still ordered against the leave.
-- Bounded by the rooms the bots are in, those left within the day, and those people decided
-- anything of, places labelled from elsewhere among them (a service's folder, which no bot is
-- in, labelled at its place; never forgotten, as it was decided): tens to hundreds. Its place is
-- kept while it exists.
CREATE TABLE IF NOT EXISTS grit.rooms (
    place_id        UUID PRIMARY KEY REFERENCES grit.places(id),
    name            TEXT,   -- the name its edge last reported (`meeting-notes`)
    access          TEXT CHECK (access IN ('open', 'invited')),
    classification_id        SMALLINT REFERENCES grit.classifications(id),
    quiet           BOOLEAN NOT NULL DEFAULT false,
    -- The least grade the room's turns are routed to, set by an administrator (`baseline
    -- <grade>`); NULL: no floor. The words copy Grade's (grit.core.model). That is fine: a new
    -- grade needs an ALTER of this CHECK anyway, and until then writing it fails loudly.
    baseline        TEXT CHECK (baseline IN ('light', 'standard', 'strong')),
    joined_at       TIMESTAMPTZ,
    left_at         TIMESTAMPTZ,
    backfilled_join TIMESTAMPTZ,
    CHECK (backfilled_join IS NULL OR backfilled_join <= joined_at)
);

-- People added to a group through grit (`clear @person for <compartment>`), by account
-- (ADR 0071). Counted only while the deployment declares the group; never toward its
-- administrators group (Visibility.of refuses one that is a compartment's own). Every
-- transaction reads every row when it opens (SqlRecorded). Holds PII (`account`).
-- Retention: kept until removed (`remove`): one row per person per compartment group; tens.
CREATE TABLE IF NOT EXISTS grit.group_members (
    group_name TEXT NOT NULL,
    account    TEXT NOT NULL REFERENCES grit.identities(account),
    PRIMARY KEY (group_name, account)
);

-- Every change made through a command (ADR 0033): who made it, when, and the change with what
-- it replaced (ChangeJson: {"kind": "relabel"|"quiet"|"clear"|"remove"|"baseline", …}; labels
-- in their written form, accounts as written, no names or addresses; a later kind is added, never a
-- reuse). A change repeated keeps nothing, and refusals are not kept. `turn` is the workflow id of
-- the turn the change was asked in (Administration.runFor), NULL for a slash command's; no foreign
-- key, since turns are DBOS's. Holds PII (`by`, and the accounts in `change`).
-- Retention: kept: one row per change a person makes, at human rate (a few a week); no audit
-- window yet.
CREATE TABLE IF NOT EXISTS grit.visibility_changes (
    id     UUID PRIMARY KEY DEFAULT uuidv7(),
    at     TIMESTAMPTZ NOT NULL,
    by     TEXT NOT NULL REFERENCES grit.identities(account),
    change JSONB NOT NULL,
    turn   TEXT
);

-- Retention: journal: a closed period's raw entries after the raw window (Target.Raw); its closing
-- entry is ledger (Target.Superseded, Target.Quiet).
CREATE TABLE IF NOT EXISTS grit.entries (
    id              TEXT PRIMARY KEY,
    conversation_id UUID NOT NULL REFERENCES grit.conversations(id) ON DELETE CASCADE,
    turn_seq        BIGINT NOT NULL,
    parent_id       TEXT,
    seq             BIGINT NOT NULL,
    payload         JSONB NOT NULL DEFAULT '{}'::jsonb,
    created_at      TIMESTAMPTZ NOT NULL DEFAULT now(),
    -- What EntrySearch ranks; NULL for a payload with nothing searchable.
    search_text     TEXT GENERATED ALWAYS AS (grit.entry_text(payload)) STORED,
    -- Its conversation's label, copied by the insert (SqlEntryStore.insert).
    classification_id        SMALLINT NOT NULL DEFAULT 1 REFERENCES grit.classifications(id),
    -- How far it may be believed (ADR 0036), fixed when written: what its writer gave, met with
    -- its conversation's room's cap (SqlEntryStore.insert). No default: every writer says.
    integrity_id    SMALLINT NOT NULL REFERENCES grit.integrity_labels(id),
    -- One entry per position. Writers allocate seq under the conversation's row lock
    -- (EntryStore.lockNext); this makes a writer that skipped the lock fail, not interleave.
    CONSTRAINT entries_conversation_seq UNIQUE (conversation_id, seq)
);

-- A conversation's entries, and its turns': every query that names a conversation, and a
-- period's purge, which deletes by its turns' range.
CREATE INDEX IF NOT EXISTS idx_entries_turn ON grit.entries (conversation_id, turn_seq);
-- The index's statistics span every row it holds, so conversations sharing it affect
-- each other's ranking (ADR 0005). Queries name it: to_bm25query(q, 'grit.idx_entries_bm25').
CREATE INDEX IF NOT EXISTS idx_entries_bm25 ON grit.entries
    USING bm25 (search_text) WITH (text_config = 'english');

-- Who wrote each inbound entry: the account it came through (Inbox.ingest). Every other entry
-- is grit's own. A table beside `entries` rather than a column on it, so no entry needs an
-- author it does not have. `link` opens the message where it was said, as its edge recorded it
-- with the message (Inbox.ingest; read back by Principals.speakers): NULL from an edge that links
-- none, and for a message recorded before links were kept. At most Href.Chars characters.
-- Retention: journal: with its entry (Target.Raw), by cascade; one row per inbound entry, its
-- link a hundred or so bytes.
CREATE TABLE IF NOT EXISTS grit.inbound (
    entry_id TEXT PRIMARY KEY REFERENCES grit.entries(id) ON DELETE CASCADE,
    account  TEXT NOT NULL REFERENCES grit.identities(account),
    link     TEXT CHECK (length(link) <= 500)
);

-- Who wrote each inbound entry, as linked now (grit.links): the one definition every reader of
-- an author joins (the opener, a desk's asker, a room's reads, speakers).
CREATE OR REPLACE VIEW grit.authors AS
    SELECT i.entry_id, i.account, l.principal_id, p.kind
      FROM grit.inbound i
      JOIN grit.links l ON l.account = i.account
      JOIN grit.principals p ON p.id = l.principal_id;

-- One row per model response: what it cost. Keyed by the entry that holds the response,
-- so the turn's append writes both in one transaction and a replay cannot count twice. Not a
-- foreign key: the row outlives the entry's purge, and goes with its period's closing, by
-- the turn it was made for (a close's, its period's last).
-- Retention: ledger: with its period's closing (Target.Superseded, Target.Quiet).
CREATE TABLE IF NOT EXISTS grit.usage_ledger (
    entry_id            TEXT PRIMARY KEY,
    conversation_id     UUID NOT NULL,
    turn_seq            BIGINT NOT NULL,
    workflow_id         TEXT NOT NULL,
    model               TEXT NOT NULL,
    -- Who served it, as its provider reported (Message.Assistant.upstream); NULL when none was.
    upstream            TEXT,
    -- The grade of the pin the call was made under (grit.core.model.Grade's word); NULL when
    -- it was made under none.
    grade               TEXT CHECK (grade IN ('light', 'standard', 'strong')),
    input_tokens        BIGINT NOT NULL,
    output_tokens       BIGINT NOT NULL,
    cached_input_tokens BIGINT NOT NULL,
    -- The provider's own figure; NULL when it reports none.
    cost_usd            NUMERIC,
    -- grit's estimate of input_tokens for the same request (TokenEstimator): the two
    -- side by side are how an estimator is checked.
    estimated_input_tokens BIGINT NOT NULL,
    created_at          TIMESTAMPTZ NOT NULL DEFAULT now(),
    -- Record order, which UsageLedger.of reads in. created_at cannot say it: now() is the
    -- transaction's start, the same for every row one transaction records.
    ordinal             BIGINT GENERATED ALWAYS AS IDENTITY,
    -- Of input_tokens, those written to the provider's prompt cache (Usage.cacheWrite); 0 where
    -- the provider does not say. Last, where an existing table's ADD COLUMN puts it.
    cache_write_tokens  BIGINT NOT NULL DEFAULT 0
);

-- A turn's costs, read by edges (UsageLedger.of).
CREATE INDEX IF NOT EXISTS idx_usage_ledger_workflow ON grit.usage_ledger (workflow_id, ordinal);
CREATE INDEX IF NOT EXISTS idx_usage_ledger_turn ON grit.usage_ledger (conversation_id, turn_seq);
-- A day's spend, read before each new message when a daily cap is set (Spending.on).
CREATE INDEX IF NOT EXISTS idx_usage_ledger_created ON grit.usage_ledger (created_at);

-- Every distinct profile a turn ran under (grit.core.model.TurnProfile): the model, budget,
-- upstream and settings each role's calls were made under. Keyed by its content hash, so
-- it is written once however many turns share it, and never changed.
-- Retention: kept: content-addressed, one per distinct profile a turn ran under.
CREATE TABLE IF NOT EXISTS grit.model_profiles (
    id         TEXT PRIMARY KEY,
    profile    JSONB NOT NULL,
    created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

-- Which profile each turn ran under, set once when the turn starts.
-- Retention: ledger: with its period's closing (Target.Superseded, Target.Quiet).
CREATE TABLE IF NOT EXISTS grit.turn_model_profiles (
    workflow_id      TEXT PRIMARY KEY,
    model_profile_id TEXT NOT NULL REFERENCES grit.model_profiles(id),
    created_at       TIMESTAMPTZ NOT NULL DEFAULT now()
);

-- Every distinct system-prompt fragment a turn was sent or an edge advertised
-- (grit.core.prompt.Fragment), keyed by its content hash, so it is written once however many
-- turns and conversations share it, and never changed. Kept forever: a turn's recorded
-- first step names these ids, and its replay reads the texts back from here. Nothing deletes
-- a row, even one no turn names any more.
-- Retention: kept: content-addressed; replay reads fragments by id.
CREATE TABLE IF NOT EXISTS grit.prompt_fragments (
    id         TEXT PRIMARY KEY,
    layer      TEXT NOT NULL,
    source     TEXT NOT NULL,
    text       TEXT NOT NULL,
    created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

-- The fragments each turn's system prompt was built from, in order: for the turn panel and
-- the eval. Set once when the turn starts.
-- Retention: ledger: with its period's closing (Target.Superseded, Target.Quiet).
CREATE TABLE IF NOT EXISTS grit.turn_prompts (
    workflow_id TEXT PRIMARY KEY,
    fragments   JSONB NOT NULL,
    created_at  TIMESTAMPTZ NOT NULL DEFAULT now()
);

-- Every distinct tool set a turn was offered (grit.core.tool.ToolSet): each tool's name,
-- description, schema, whether it asks first, and its retry. Keyed by its content hash, so
-- it is written once however many turns share it, and never changed; a turn's recorded
-- first step names it, and its replay reads it back from here.
-- Retention: kept: content-addressed; replay reads a set by id.
CREATE TABLE IF NOT EXISTS grit.tool_sets (
    id         TEXT PRIMARY KEY,
    tools      JSONB NOT NULL,
    created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

-- A turn's reply an edge is to post outside grit (Deliveries): where it goes (the edge's own
-- address, such as a Slack channel and thread), and whether it is wholly delivered; each part
-- begun is a row of delivery_parts, `posted_as` NULL while it is being posted. What lets an
-- edge that restarts post every reply and none twice.
-- Retention: journal: with its turn's period (Target.Raw), by PeriodStore.purge.
CREATE TABLE IF NOT EXISTS grit.deliveries (
    workflow        TEXT PRIMARY KEY,
    conversation_id UUID NOT NULL REFERENCES grit.conversations(id) ON DELETE CASCADE,
    turn_seq        BIGINT NOT NULL,
    address         TEXT NOT NULL,
    delivered       BOOLEAN NOT NULL DEFAULT false,
    awaited         BIGSERIAL NOT NULL
);

CREATE INDEX IF NOT EXISTS idx_deliveries_pending ON grit.deliveries (awaited) WHERE NOT delivered;
CREATE INDEX IF NOT EXISTS idx_deliveries_turn ON grit.deliveries (conversation_id, turn_seq);

-- Retention: journal: with its delivery, by cascade.
CREATE TABLE IF NOT EXISTS grit.delivery_parts (
    workflow  TEXT NOT NULL REFERENCES grit.deliveries(workflow) ON DELETE CASCADE,
    part      INTEGER NOT NULL,
    posted_as TEXT,
    PRIMARY KEY (workflow, part)
);

-- A message an edge marks as being answered while the turn answering it runs
-- (Acknowledgements): the turn, the edge's own address of the message, and how far the mark
-- has got: wanted, shown, or taken down or never to be shown (cleared), with when. What lets an
-- edge that restarts take down every mark it put up, and put up none after its turn has ended.
-- Retention: journal: with its turn's period (Target.Raw), by PeriodStore.purge.
CREATE TABLE IF NOT EXISTS grit.acknowledgements (
    workflow        TEXT PRIMARY KEY,
    conversation_id UUID NOT NULL REFERENCES grit.conversations(id) ON DELETE CASCADE,
    turn_seq        BIGINT NOT NULL,
    address         TEXT NOT NULL,
    stage           TEXT NOT NULL CHECK (stage IN ('wanted', 'shown', 'cleared')),
    wanted_at       TIMESTAMPTZ NOT NULL,
    shown_at        TIMESTAMPTZ,
    cleared_at      TIMESTAMPTZ,
    wanted          BIGSERIAL NOT NULL,
    CHECK ((stage = 'cleared') = (cleared_at IS NOT NULL)
       AND (stage <> 'shown' OR shown_at IS NOT NULL))
);

CREATE INDEX IF NOT EXISTS idx_acknowledgements_standing
    ON grit.acknowledgements (wanted) WHERE stage <> 'cleared';
CREATE INDEX IF NOT EXISTS idx_acknowledgements_turn
    ON grit.acknowledgements (conversation_id, turn_seq);

-- An edge's registration (ADR 0017): the principal it acts for, the machine it runs on, and
-- the places it hosts (edge_places). A live edge holds the advisory lock (EdgeLock.Class,
-- lock_key) on its desk's connection: "live" is read from pg_locks, never from heartbeat_at,
-- which the desk writes every beat for a person to read. `session` names its current
-- incarnation, so a claim made by an earlier one is known for an orphan. A registration is
-- reused when the same principal hosts the same places on the same machine again (`key`),
-- unless it is live: then the new edge takes another slot. `machine` is the process's
-- MachineName, as grit.engines'; `key` is principal|machine|places.
-- Retention: kept: bounded by the places opened on each machine, and the edges open at once.
CREATE TABLE IF NOT EXISTS grit.edges (
    id           UUID PRIMARY KEY DEFAULT uuidv7(),
    lock_key     INTEGER GENERATED ALWAYS AS IDENTITY UNIQUE,
    key          TEXT NOT NULL,
    principal    TEXT NOT NULL REFERENCES grit.principals(id),
    machine      TEXT NOT NULL,
    pid          BIGINT NOT NULL,
    session      UUID NOT NULL,
    protocol     INTEGER NOT NULL,
    started_at   TIMESTAMPTZ NOT NULL,
    heartbeat_at TIMESTAMPTZ NOT NULL
);

CREATE INDEX IF NOT EXISTS idx_edges_key ON grit.edges (key);

-- The places an edge registered, and what it offers in each: the tool set it runs there,
-- and the instruction files it read there (fragment ids, farthest first; their texts in
-- prompt_fragments).
-- Retention: kept: with its edge.
CREATE TABLE IF NOT EXISTS grit.edge_places (
    edge_id   UUID NOT NULL REFERENCES grit.edges(id) ON DELETE CASCADE,
    place_id  UUID NOT NULL REFERENCES grit.places(id),
    tools     TEXT REFERENCES grit.tool_sets(id),
    fragments JSONB NOT NULL DEFAULT '[]'::jsonb,
    PRIMARY KEY (edge_id, place_id)
);

-- One hosted tool call (ADR 0017): written by the engine's turn, claimed and answered by an
-- edge that hosts `workspace`. Keyed by the call's slot (CallSlot.key), so a rerun of the
-- turn finds its own request. A claimed request is never run again by another claim: the
-- claim is the attempt marker; an orphan is settled by its `retry`. Each phase is one
-- conditional UPDATE: open -> claimed -> answered, or open|claimed -> expired, and nothing
-- after expired or answered.
-- Retention: journal: with its period's raw entries (Target.Raw): PeriodStore.purge deletes
-- the requests of the period's turns with their entries.
CREATE TABLE IF NOT EXISTS grit.tool_requests (
    key             TEXT PRIMARY KEY,
    protocol        INTEGER NOT NULL,
    workflow_id     TEXT NOT NULL,
    conversation_id UUID NOT NULL REFERENCES grit.conversations(id) ON DELETE CASCADE,
    turn_seq        BIGINT NOT NULL,
    workspace_id    UUID NOT NULL REFERENCES grit.places(id),
    principal       TEXT NOT NULL REFERENCES grit.principals(id),
    tool            TEXT NOT NULL,
    permit          TEXT NOT NULL CHECK (permit IN ('free', 'approved')),
    retry           TEXT NOT NULL CHECK (retry IN ('rerun', 'interrupt')),
    arguments       JSONB NOT NULL,
    repairs         JSONB NOT NULL,
    state           TEXT NOT NULL CHECK (state IN ('open', 'claimed', 'answered', 'expired')),
    claimed_by      UUID REFERENCES grit.edges(id),
    claim_session   UUID,
    outcome         JSONB,
    created_at      TIMESTAMPTZ NOT NULL DEFAULT clock_timestamp(),
    claimed_at      TIMESTAMPTZ,
    answered_at     TIMESTAMPTZ,
    -- The place a writing tool's call writes to outside grit; NULL for a tool that declares none.
    destination_id  UUID REFERENCES grit.places(id),
    -- What its turn had read when the call was made (ADR 0031), at which its edge judges what it
    -- runs. NULL only on a row written before requests carried it, read as uncleared
    -- (LabelParts.classification), never as public.
    classification_id SMALLINT REFERENCES grit.classifications(id),
    CHECK ((state = 'answered') = (outcome IS NOT NULL)),
    CHECK ((claimed_by IS NULL) = (claim_session IS NULL))
);

CREATE INDEX IF NOT EXISTS idx_tool_requests_waiting ON grit.tool_requests (workspace_id)
    WHERE state IN ('open', 'claimed');
CREATE INDEX IF NOT EXISTS idx_tool_requests_turn ON grit.tool_requests (conversation_id, turn_seq);

-- Settings of model pairs learned while grit runs, each approved by a person: the
-- database's layer over the checked-in seed catalog (extensions/models/resources/catalog.json).
-- Append-only; `settings` is a partial profile in the seed's form (CatalogJson.writeProfile).
-- Retention: kept: approved by a person, the catalog's runtime layer.
CREATE TABLE IF NOT EXISTS grit.model_settings (
    ordinal     BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    settings    JSONB NOT NULL,
    approved_by TEXT NOT NULL,
    approved_at TIMESTAMPTZ NOT NULL
);

-- A conversation's periods (ADR 0011): a run of its turns, from `first_turn` to the turn
-- before the next period's first. An entry's period follows from its turn_seq. A closed
-- period has its closing entry, written in the same transaction as the seal, its reason,
-- its last turn and its place in close order: all four, or none (PeriodState.Closed).
-- When it closes, and when it is asked whether anyone is waiting, are never stored or computed
-- here: Deadline is their one definition.
-- Retention: ledger: with its closing (Target.Superseded, Target.Quiet).
CREATE TABLE IF NOT EXISTS grit.periods (
    conversation_id UUID NOT NULL REFERENCES grit.conversations(id) ON DELETE CASCADE,
    seq             BIGINT NOT NULL CHECK (seq >= 1),
    first_turn      BIGINT NOT NULL,
    opened_at       TIMESTAMPTZ NOT NULL,
    last_turn       BIGINT,
    closed_at       TIMESTAMPTZ,
    reason          TEXT CONSTRAINT periods_reason_check
                    CHECK (reason IN ('resolved', 'lapsed', 'unearned', 'ran', 'rolled')),
    -- A resolved close's probability that nobody was waiting (CloseReason.Resolved); none for a
    -- lapse.
    confidence      DOUBLE PRECISION CHECK (confidence BETWEEN 0 AND 1),
    -- UNIQUE: a period has one closing, and the index serves the check each entry's delete
    -- makes against it.
    closing_id      TEXT UNIQUE REFERENCES grit.entries(id),
    -- Close order across conversations, what plugin cursors count. Taken under a lock held
    -- to commit (SqlPeriodStore.seal), so no seal commits before one with a lower number.
    close_ordinal   BIGINT UNIQUE,
    purged_at       TIMESTAMPTZ,
    PRIMARY KEY (conversation_id, seq),
    CHECK ((closed_at IS NULL) = (reason IS NULL)
       AND (closed_at IS NULL) = (closing_id IS NULL)
       AND (closed_at IS NULL) = (last_turn IS NULL)
       AND (closed_at IS NULL) = (close_ordinal IS NULL)),
    CHECK (purged_at IS NULL OR closed_at IS NOT NULL),
    CHECK ((confidence IS NOT NULL) = (reason IS NOT DISTINCT FROM 'resolved'))
);

-- Close order, taken by each seal (SqlPeriodStore.seal): never the greatest kept, so an
-- ordinal whose period was deleted is never taken again.
CREATE SEQUENCE IF NOT EXISTS grit.close_ordinals;

-- At most one open period per conversation.
CREATE UNIQUE INDEX IF NOT EXISTS idx_periods_open ON grit.periods (conversation_id)
    WHERE closed_at IS NULL;

-- What the classifier made of each period once it went quiet (grit.core.period.Verdict):
-- whether anyone is waiting on anything, the tuning data for when a period closes, deleted
-- with the period's raw entries (ADR 0011). A verdict is about the period as it stood with
-- `last_turn` its newest turn; weighed, with a probability for each answer (nobody, the
-- person, something else) and the model, or unanswered, with why.
-- Retention: journal: with its period's raw entries (Target.Raw).
CREATE TABLE IF NOT EXISTS grit.verdicts (
    ordinal          BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    conversation_id  UUID NOT NULL,
    seq              BIGINT NOT NULL,
    last_turn        BIGINT NOT NULL,
    at               TIMESTAMPTZ NOT NULL,
    nobody           DOUBLE PRECISION CHECK (nobody BETWEEN 0 AND 1),
    waiting_person   DOUBLE PRECISION CHECK (waiting_person BETWEEN 0 AND 1),
    waiting_other    DOUBLE PRECISION CHECK (waiting_other BETWEEN 0 AND 1),
    model            TEXT,
    unanswered       TEXT,
    FOREIGN KEY (conversation_id, seq) REFERENCES grit.periods(conversation_id, seq)
        ON DELETE CASCADE,
    CHECK ((unanswered IS NULL) = (nobody IS NOT NULL)
       AND (nobody IS NULL) = (waiting_person IS NULL)
       AND (nobody IS NULL) = (waiting_other IS NULL)
       AND (nobody IS NULL) = (model IS NULL))
);

CREATE INDEX IF NOT EXISTS idx_verdicts_period ON grit.verdicts (conversation_id, seq, at);

-- What triage made of each heard message (grit.core.triage.Tags): its question set's answers,
-- each under its question's name in the order asked (grit.core.classify.AnswersJson), the
-- model and what the call consumed; or unanswered, with why. A message triaged before named
-- answers holds v1's: kind, waiting, durable and helps.
-- Retention: journal: deleted with its entry, so with its period's raw entries (Target.Raw).
CREATE TABLE IF NOT EXISTS grit.triage (
    entry_id        TEXT PRIMARY KEY REFERENCES grit.entries(id) ON DELETE CASCADE,
    at              TIMESTAMPTZ NOT NULL,
    answers         JSONB CHECK (answers IS NULL OR jsonb_typeof(answers) = 'array'),
    model           TEXT,
    input_tokens    BIGINT CHECK (input_tokens >= 0),
    output_tokens   BIGINT CHECK (output_tokens >= 0),
    cached_tokens   BIGINT CHECK (cached_tokens >= 0),
    cost_usd        NUMERIC,
    unanswered      TEXT,
    CHECK ((unanswered IS NULL) = (answers IS NOT NULL)
       AND (answers IS NULL) = (model IS NULL)
       AND (answers IS NULL) = (input_tokens IS NULL)
       AND (answers IS NULL) = (output_tokens IS NULL)
       AND (answers IS NULL) = (cached_tokens IS NULL)
       AND (answers IS NOT NULL OR cost_usd IS NULL))
);

-- What each declared shadow variant made of a heard message already triaged
-- (grit.core.triage.Shadowed), one row per message and variant: recorded, never acted on. The
-- request's digest, and either every answer (keys and probabilities, grit.core.triage.ShadowedJson),
-- what the call consumed and the models requested and answering, or which kind of failure;
-- and how long the call took. Not grit.shadows: speech's shadow mode is another thing.
-- Retention: journal: deleted with its entry, so with its period's raw entries (Target.Raw).
CREATE TABLE IF NOT EXISTS grit.triage_shadows (
    entry_id        TEXT NOT NULL REFERENCES grit.entries(id) ON DELETE CASCADE,
    name            TEXT NOT NULL CHECK (name ~ '^[a-z0-9-]+$'),
    at              TIMESTAMPTZ NOT NULL,
    request         TEXT NOT NULL,
    latency_ms      BIGINT NOT NULL CHECK (latency_ms >= 0),
    failure         TEXT CHECK (failure IN ('unavailable', 'unreadable', 'refused')),
    answers         JSONB,
    requested       TEXT,
    answered        TEXT,
    input_tokens    BIGINT CHECK (input_tokens >= 0),
    output_tokens   BIGINT CHECK (output_tokens >= 0),
    cached_tokens   BIGINT CHECK (cached_tokens >= 0),
    cost_usd        NUMERIC,
    PRIMARY KEY (entry_id, name),
    CHECK ((failure IS NULL) = (answers IS NOT NULL)
       AND (answers IS NULL) = (requested IS NULL)
       AND (answers IS NULL) = (answered IS NULL)
       AND (answers IS NULL) = (input_tokens IS NULL)
       AND (answers IS NULL) = (output_tokens IS NULL)
       AND (answers IS NULL) = (cached_tokens IS NULL)
       AND (answers IS NOT NULL OR cost_usd IS NULL))
);

CREATE INDEX IF NOT EXISTS idx_triage_shadows_name_at ON grit.triage_shadows (name, at);

-- Where a reply to each heard message could go, and whom it names (grit.core.speech.Reach): its
-- edge's own address in its thread, NULL when it is never answered (a past message), and at its
-- room's top level (`room_to`, grit.core.speech.ReplyTo.room; NULL where the edge has none, and
-- whenever `reply_to` is), the thread it is in (`within`, grit.core.speech.ReplyTo.within, the
-- key the thread rate counts by; NULL likewise), and the principals it names besides the
-- assistant. Written by
-- Inbox.hear; the first kept stands. One row a heard message; an address is a few dozen bytes.
-- Retention: journal: deleted with its entry, so with its period's raw entries (Target.Raw).
CREATE TABLE IF NOT EXISTS grit.heard (
    entry_id        TEXT PRIMARY KEY REFERENCES grit.entries(id) ON DELETE CASCADE,
    conversation_id UUID NOT NULL,
    turn_seq        BIGINT NOT NULL,
    reply_to        TEXT,
    asked           JSONB NOT NULL DEFAULT '[]'::jsonb,
    room_to         TEXT,
    within          TEXT,
    UNIQUE (conversation_id, turn_seq),
    CONSTRAINT heard_room_to_check CHECK (room_to IS NULL OR reply_to IS NOT NULL),
    CONSTRAINT heard_within_check CHECK (within IS NULL OR reply_to IS NOT NULL)
);

-- The hosted call whose post a conversation begins with (Inbox.posted): a thread under a
-- post of grit's, its first entry that post. `request` is the call's slot key (CallSlot.key),
-- which names the turn that asked for it.
-- Retention: journal: deleted with its entry, so with its period's raw entries (Target.Raw).
CREATE TABLE IF NOT EXISTS grit.posted (
    entry_id        TEXT PRIMARY KEY REFERENCES grit.entries(id) ON DELETE CASCADE,
    conversation_id UUID NOT NULL UNIQUE REFERENCES grit.conversations(id) ON DELETE CASCADE,
    request         TEXT NOT NULL
);

-- Where each stitchable conversation's first message was placed among its room's exchanges
-- (grit.core.stitch.Placed, ADR 0060): it follows `root`'s exchange, begins something new, or
-- was not read; `placed` is its StitchJson form, with what the classifier was shown, each
-- exchange offered and why, and the tuning in force. `root` is set for a follows alone.
-- Retention: journal: deleted with its entry, so with its period's raw entries (Target.Raw),
-- or with the conversation it follows.
CREATE TABLE IF NOT EXISTS grit.stitches (
    entry_id        TEXT PRIMARY KEY REFERENCES grit.entries(id) ON DELETE CASCADE,
    conversation_id UUID NOT NULL REFERENCES grit.conversations(id) ON DELETE CASCADE,
    kind            TEXT NOT NULL CHECK (kind IN ('follows', 'begins', 'unread')),
    root            UUID REFERENCES grit.conversations(id) ON DELETE CASCADE,
    at              TIMESTAMPTZ NOT NULL,
    placed          JSONB NOT NULL,
    CHECK ((kind = 'follows') = (root IS NOT NULL))
);

CREATE INDEX IF NOT EXISTS idx_stitches_conversation ON grit.stitches (conversation_id);
CREATE INDEX IF NOT EXISTS idx_stitches_root ON grit.stitches (root);

-- grit's decision on each heard message that reached it (grit.core.speech.Decision): held,
-- with why (`silence`), or drafting in the heard message's own turn (`workflow`), `answering`
-- when the message was put to grit and its turn runs as an addressed one does (counted in no
-- rate and in no speech spend); and, once the turn settles, what became of it (`outcome`), the
-- judge's scores and model (an unprompted draft's; a named draft or a reply is not judged, its
-- `grounded` and `worth` NULL), an excerpt of the draft or reply, and a posted reply's
-- position; and the cues code read around the message when it was decided (`cues`,
-- grit.core.triage.Cues; NULL on a decision kept before cues, read as none); and, for a draft
-- placed at its room's top level (grit.core.speech.Venue.Room), the address it goes to
-- (`room_to`, NULL in its thread, a few dozen bytes; cleared when the room's rate was spent by
-- the time it was posted, SpeechStore.toThread). Triage's answers
-- are in grit.triage. Forms in SpeechJson and CuesJson. No foreign key: it outlives the heard
-- entry's purge, so the rates and the day's speech spend count every decision, and each post
-- can be stated with its approval.
-- Retention: ledger: with its period's usage (SpeechStore.forget, beside UsageLedger.forget),
-- or its conversation.
CREATE TABLE IF NOT EXISTS grit.speech (
    workflow        TEXT PRIMARY KEY,
    conversation_id UUID NOT NULL REFERENCES grit.conversations(id) ON DELETE CASCADE,
    turn_seq        BIGINT NOT NULL,
    room            TEXT NOT NULL,
    decided_at      TIMESTAMPTZ NOT NULL,
    drafting        BOOLEAN NOT NULL,
    silence         JSONB,
    outcome         JSONB,
    outcome_kind    TEXT,
    grounded        DOUBLE PRECISION CHECK (grounded BETWEEN 0 AND 1),
    worth           DOUBLE PRECISION CHECK (worth BETWEEN 0 AND 1),
    post_at         DOUBLE PRECISION CHECK (post_at BETWEEN 0 AND 1),
    judge_model     TEXT,
    excerpt         TEXT,
    posted_seq      BIGINT,
    judged_at       TIMESTAMPTZ,
    answering       BOOLEAN NOT NULL DEFAULT false,
    cues            JSONB CHECK (cues IS NULL OR jsonb_typeof(cues) = 'object'),
    room_to         TEXT,
    CONSTRAINT speech_room_to_check CHECK (room_to IS NULL OR (drafting AND NOT answering)),
    CHECK (drafting = (silence IS NULL)
       AND (drafting OR NOT answering)
       AND (outcome IS NULL) = (outcome_kind IS NULL)
       AND (outcome IS NULL OR drafting)
       AND (outcome IS NULL) = (judged_at IS NULL)
       AND (posted_seq IS NULL OR outcome_kind = 'posted'))
);

CREATE INDEX IF NOT EXISTS idx_speech_decided ON grit.speech (decided_at);
-- A turn's decisions: what SpeechStore.forget deletes, and a conversation's removal cascades.
CREATE INDEX IF NOT EXISTS idx_speech_turn ON grit.speech (conversation_id, turn_seq);

-- Each heard message a review considered against a shadow (grit.core.review.Considered): the
-- reason the two gates gave (NULL when either could not be read), when it was considered,
-- and when it was picked, if it was; a picked message's prompt, where its edge posted it (its
-- own address form) and when, or when it was dropped unposted (its message gone from its
-- edge); and the verdict its rater reacted with, the latest standing.
-- Every message considered is kept, picked or not, so what was picked can be weighed against
-- what was not. No text: neither the message's nor a draft's. No foreign key to the entry: a
-- label outlives the raw text it was given on (ADR 0022).
-- Retention: ledger: with its conversation (Target.Quiet), by cascade.
CREATE TABLE IF NOT EXISTS grit.reviews (
    entry_id        TEXT PRIMARY KEY,
    conversation_id UUID NOT NULL REFERENCES grit.conversations(id) ON DELETE CASCADE,
    shadow          TEXT NOT NULL CHECK (shadow ~ '^[a-z0-9-]+$'),
    reason          TEXT CHECK (reason IN ('shadow-only', 'live-only', 'both', 'neither')),
    considered_at   TIMESTAMPTZ NOT NULL,
    picked_at       TIMESTAMPTZ,
    address         TEXT UNIQUE,
    posted_at       TIMESTAMPTZ,
    verdict         TEXT CHECK (verdict IN ('welcome', 'interruption', 'cut-in')),
    rater           TEXT,
    labelled_at     TIMESTAMPTZ,
    dropped_at      TIMESTAMPTZ,
    CHECK ((picked_at IS NULL OR reason IS NOT NULL)
       AND (address IS NULL) = (posted_at IS NULL)
       AND (address IS NULL OR picked_at IS NOT NULL)
       AND (verdict IS NULL) = (rater IS NULL)
       AND (verdict IS NULL) = (labelled_at IS NULL)
       AND (verdict IS NULL OR address IS NOT NULL)),
    CHECK (dropped_at IS NULL OR (picked_at IS NOT NULL AND address IS NULL))
);

CREATE INDEX IF NOT EXISTS idx_reviews_considered ON grit.reviews (considered_at);
-- What a conversation's removal cascades to.
CREATE INDEX IF NOT EXISTS idx_reviews_conversation ON grit.reviews (conversation_id);

-- The lifecycle's settings in force (LifecycleSettings): one row, or none for the defaults.
-- Seeded on first start, then changed by /set or by hand. Their rules are checked where
-- they are read (LifecycleSettings.of), not here, so they have one home.
-- Retention: kept: one row, changed by people.
CREATE TABLE IF NOT EXISTS grit.lifecycle_settings (
    one       BOOLEAN PRIMARY KEY DEFAULT true CHECK (one),
    idle        INTERVAL NOT NULL,
    retention   INTERVAL NOT NULL,
    ledger      INTERVAL NOT NULL,
    balance     INTEGER NOT NULL,
    settle      INTERVAL NOT NULL,
    resolve_at DOUBLE PRECISION NOT NULL,
    asks        INTEGER NOT NULL,
    -- How far a window's own conversation's hits outweigh those elsewhere.
    weight      DOUBLE PRECISION NOT NULL
);

-- How grit talks to the person (Voice): one of grit's named voices, by key, or the person's
-- own words. One row, or none for the default (plain). Read by a turn's offer step into the
-- person layer of its system prompt; a key this build does not know reads as the default.
-- Retention: kept: one row, changed by people.
CREATE TABLE IF NOT EXISTS grit.voice (
    one  BOOLEAN PRIMARY KEY DEFAULT true CHECK (one),
    kind TEXT NOT NULL CHECK (kind IN ('named', 'own')),
    text TEXT NOT NULL
);

-- Each plugin's documents, under keys it chooses (grit.core.plugin): a plugin builds only from
-- closed periods, and reaches only its own rows. Each is of the generation of the plugin's
-- cursor it was written under, and is read only while that is the cursor's; `source` is the
-- close ordinal of the period it was posted from, and it is deleted with that closing.
-- `classification_id` is the label it is kept at, its posting's floor (ADR 0030); `room_id` the room it
-- was kept in, its posting's own (grit.core.visibility.Item.Kept), NULL for none.
-- Retention: cache: with the closing each was posted from, or the generation it was written in
-- (Target.Superseded, Target.Quiet, Target.Restarted, Target.Disabled).
CREATE TABLE IF NOT EXISTS grit.plugin_docs (
    plugin     TEXT NOT NULL,
    generation BIGINT NOT NULL,
    key        TEXT NOT NULL,
    doc        JSONB NOT NULL,
    source     BIGINT NOT NULL,
    classification_id   SMALLINT NOT NULL DEFAULT 1 REFERENCES grit.classifications(id),
    room_id    UUID REFERENCES grit.places(id),
    -- How far it may be believed (ADR 0036): the closing it was posted from's.
    integrity_id SMALLINT NOT NULL REFERENCES grit.integrity_labels(id),
    PRIMARY KEY (plugin, generation, key)
);

CREATE INDEX IF NOT EXISTS idx_plugin_docs_source ON grit.plugin_docs (source);

-- How far each plugin has posted, in close order (grit.periods.close_ordinal), and at
-- which version: another version starts again at 0, in the next generation.
-- Retention: cache: with a plugin no longer enabled (Target.Disabled).
CREATE TABLE IF NOT EXISTS grit.plugin_cursors (
    plugin     TEXT PRIMARY KEY,
    version    INTEGER NOT NULL,
    ordinal    BIGINT NOT NULL,
    generation BIGINT NOT NULL
);

-- Each plugin's documents (grit.core.document, ADR 0028), one row per version: a version is
-- never edited; the next written under its key supersedes it (`superseded_at`). A version
-- with `body` NULL withdraws its key: never shelved, listed, searched or counted toward the
-- bound. `version` is numbered across every plugin, never reused, and alone names a version
-- (a window's record, a tombstone). `place` is Place's segments (not a grit.places row, which
-- goes with its last conversation). `body` is what a window shows and what DocumentSearch
-- ranks; `data` is the plugin's own, never shown or searched. `pointer` is the call that reads
-- what it stands for (Pointer), {"arguments":{…},"tool":…} with every key sorted, NULL for
-- none; a write holding the same body, place, data and pointer writes nothing (JSONB equality,
-- so key order never makes a new version). `placed` and `last_placed` count the windows that held it (DocumentStore.placed); `last_placed` starts at `written_at`.
-- `followed` and `last_followed` count the turns whose calls followed its pointer
-- (DocumentStore.followed); `last_followed` is NULL while `followed` is 0.
-- `classification_id` is the label it is kept at (ADR 0030), and a key has one current version per
-- label; `room_id` the room it was kept in (grit.core.visibility.Item.Kept), NULL for none.
-- Writes to one plugin's documents are serialized by its posting; a concurrent write to one
-- key at one label fails on idx_documents_current.
-- Retention: ledger: a version no longer current, its plugin's declared retention after
-- (Target.Document); every version of a plugin no longer enabled (Target.Disabled).
CREATE TABLE IF NOT EXISTS grit.documents (
    version       BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    plugin        TEXT NOT NULL,
    key           TEXT NOT NULL,
    place         TEXT[] NOT NULL
                  CHECK (array_position(place, '') IS NULL AND array_position(place, NULL) IS NULL),
    body          TEXT,
    data          JSONB NOT NULL DEFAULT '{}'::jsonb,
    pointer       JSONB,
    written_at    TIMESTAMPTZ NOT NULL,
    superseded_at TIMESTAMPTZ,
    placed        BIGINT NOT NULL DEFAULT 0,
    last_placed   TIMESTAMPTZ NOT NULL,
    followed      BIGINT NOT NULL DEFAULT 0,
    last_followed TIMESTAMPTZ,
    classification_id      SMALLINT NOT NULL DEFAULT 1 REFERENCES grit.classifications(id),
    room_id       UUID REFERENCES grit.places(id),
    -- How far it may be believed (ADR 0036), as its writer gave it; a withdrawal's, its document's.
    integrity_id  SMALLINT NOT NULL REFERENCES grit.integrity_labels(id),
    -- DocText.Most; and Document.DataMost compact, which JSONB's text form may grow by half.
    CONSTRAINT documents_body_most CHECK (octet_length(body) <= 65536),
    CONSTRAINT documents_data_most CHECK (octet_length(data::text) <= 65536)
);

CREATE UNIQUE INDEX IF NOT EXISTS idx_documents_current ON grit.documents (plugin, key, classification_id)
    WHERE superseded_at IS NULL;
CREATE INDEX IF NOT EXISTS idx_documents_plugin ON grit.documents (plugin, written_at);
-- A key's history at a label, superseded versions included (DocumentShelf.asOf, .versions).
CREATE INDEX IF NOT EXISTS idx_documents_history ON grit.documents (plugin, key, classification_id, written_at DESC);
-- Its own statistics, apart from the entries' (ADR 0005): scores are scaled by each plugin's
-- weight before they rank beside entries. Queries name it:
-- to_bm25query(q, 'grit.idx_documents_bm25').
CREATE INDEX IF NOT EXISTS idx_documents_bm25 ON grit.documents
    USING bm25 (body) WITH (text_config = 'english');

-- What a document version refers to outside it (DocRef), in its plugin's own terms; read by
-- DocumentShelf.referring. At most 256 per version, each ref 1 to 8192 characters. Unique per
-- version and kind, and looked up, by the ref's md5; equality on the ref is checked beside it.
-- A withdrawal holds none.
-- Retention: ledger: with its version (Target.Document), by cascade.
CREATE TABLE IF NOT EXISTS grit.document_refs (
    version BIGINT NOT NULL REFERENCES grit.documents(version) ON DELETE CASCADE,
    kind    TEXT NOT NULL CHECK (kind ~ '^[a-z0-9]+(-[a-z0-9]+)*$'),
    ref     TEXT NOT NULL CHECK (length(ref) BETWEEN 1 AND 8192)
);
CREATE UNIQUE INDEX IF NOT EXISTS document_refs_key ON grit.document_refs (version, kind, md5(ref));
CREATE INDEX IF NOT EXISTS idx_document_refs_ref ON grit.document_refs (kind, md5(ref));

-- Each plugin's claims (grit.core.claim.Claims): `holder` works the plugin's `subject` as
-- `role`, made by `principal_id` at `made_at`. At each label (`classification_id`, its maker's
-- label joined with their transaction's floor) a plugin holds one claim per subject and one per
-- holder among those not lapsed; `room_id` is the room it was made in
-- (grit.core.visibility.Item.Kept), NULL for none. `session_harness` and `session_local` name
-- the session working it (grit.sessions' harness and local), NULL until a session of its holder
-- starts and takes it, and again once that session's end frees it; never a foreign key, since
-- either may be deleted first. Its lease is computed when read, never written
-- (grit.core.claim.Claim.active, plus grit.core.claim.Claims.Lease). A claim whose session's
-- row is gone reads `made_at` alone, lapses and is swept. Never versioned: a release deletes its row.
-- Retention: expiring: deleted by its release, by a claim taking it over once lapsed, by the
-- sweep once lapsed longer than grit.core.session.Session.Unended, and with a plugin no longer
-- enabled (Target.Disabled). Steady state: one row of about 250 bytes per live claim, tens of
-- rows.
CREATE TABLE IF NOT EXISTS grit.claims (
    plugin            TEXT NOT NULL,
    subject           TEXT NOT NULL CHECK (length(subject) BETWEEN 1 AND 200),
    holder            TEXT NOT NULL CHECK (length(holder) BETWEEN 1 AND 160),
    role              TEXT NOT NULL CHECK (length(role) BETWEEN 1 AND 64),
    principal_id      TEXT NOT NULL REFERENCES grit.principals(id),
    made_at           TIMESTAMPTZ NOT NULL,
    classification_id SMALLINT NOT NULL REFERENCES grit.classifications(id),
    room_id           UUID REFERENCES grit.places(id),
    -- Last, where the ALTER that added them puts them.
    session_harness   TEXT CHECK (session_harness ~ '^[a-z][a-z0-9-]{0,63}$'),
    session_local     TEXT CHECK (length(session_local) BETWEEN 1 AND 200),
    PRIMARY KEY (plugin, subject, classification_id),
    CONSTRAINT claims_holder UNIQUE (plugin, holder, classification_id),
    CONSTRAINT claims_session CHECK ((session_harness IS NULL) = (session_local IS NULL))
);

-- Each working session's record (grit.core.session.Sessions): a grit turn's or a harness's,
-- named by `harness` and the harness's own id for it, `local`; `parent` the session that started
-- it, when one did (a subagent's), never a foreign key, since either may be deleted first. Kept
-- at its label (`classification_id`, its writer's label joined with the transaction's floor) in
-- `room_id`, the writing transaction's own room, NULL when it has none (an edge's), as
-- grit.claims keeps one. `place` is where it worked (Session.Header.at), segments as
-- grit.documents.place holds them: no grit.places row, and no label meaning. `holder` is the
-- claim holder it works as (grit.claims.holder), set by the first recording naming one and
-- never changed after, so it keeps updates HOT. `next_seq` is its log's next line, past
-- grit.core.session.Log.HardCap once the log is full; the counters count its logged events.
-- Each recording locks its row. The counters and times are unindexed, and the sweep reads the
-- table whole, so updates leave the page's free space to them.
-- Retention: expiring: deleted by the collector (Target.Session) once a tombstone names it,
-- which the sweep writes Session.Kept after the session ends: at `ended_at`, or Session.Unended
-- after `last_event_at`. Steady state: about 2 KB a row (its summary), ten sessions a day,
-- about 4 MB.
CREATE TABLE IF NOT EXISTS grit.sessions (
    id                BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    harness           TEXT NOT NULL CHECK (harness ~ '^[a-z][a-z0-9-]{0,63}$'),
    local             TEXT NOT NULL CHECK (length(local) BETWEEN 1 AND 200),
    parent_harness    TEXT,
    parent_local      TEXT,
    principal_id      TEXT NOT NULL REFERENCES grit.principals(id),
    classification_id SMALLINT NOT NULL REFERENCES grit.classifications(id),
    room_id           UUID REFERENCES grit.places(id),
    place             TEXT[] NOT NULL
                      CHECK (array_position(place, '') IS NULL AND array_position(place, NULL) IS NULL),
    holder            TEXT CHECK (length(holder) BETWEEN 1 AND 160),
    started_at        TIMESTAMPTZ NOT NULL,
    ended_at          TIMESTAMPTZ,
    last_event_at     TIMESTAMPTZ NOT NULL,
    summary           TEXT CHECK (length(summary) BETWEEN 1 AND 2000),
    next_seq          INTEGER NOT NULL DEFAULT 1 CHECK (next_seq BETWEEN 1 AND 5001),
    tool_calls        BIGINT NOT NULL DEFAULT 0 CHECK (tool_calls >= 0),
    edits             BIGINT NOT NULL DEFAULT 0 CHECK (edits >= 0),
    commits           BIGINT NOT NULL DEFAULT 0 CHECK (commits >= 0),
    bytes_read        BIGINT NOT NULL DEFAULT 0 CHECK (bytes_read >= 0),
    UNIQUE (harness, local),
    CHECK ((parent_harness IS NULL) = (parent_local IS NULL))
) WITH (fillfactor = 90);

-- The sessions that worked at a place, as who is there reads them.
CREATE INDEX IF NOT EXISTS idx_sessions_place ON grit.sessions (place);

-- The sessions working as a claim holder, whose last events are a claim's lease.
CREATE INDEX IF NOT EXISTS idx_sessions_holder ON grit.sessions (holder) WHERE holder IS NOT NULL;

-- The agents' sessions by the session that started them, whose last events renew the claims that
-- session works (grit.core.claim.Claim.active). Its columns are written once, at insert, so a
-- recording's update stays HOT. Deleted with its session's row, by the collector after the
-- session sweep; one entry of about 100 bytes per agent's session kept.
CREATE INDEX IF NOT EXISTS idx_sessions_parent ON grit.sessions (parent_harness, parent_local)
    WHERE parent_local IS NOT NULL;

-- Each working session's log (grit.core.session.Log): a line at each `seq` from 1, the source's
-- own ordinal `n` for its event (unique in the session, so an event recorded again is known),
-- its `kind` in grit's words (Log.Line.kind) and `shape`, what it was and never its content,
-- kept as written (json, not jsonb, whose text form adds spaces). At most Log.HardCap lines, the
-- last an `overflow` when more were offered.
-- Retention: expiring: deleted by the collector (Target.SessionEvents) once a tombstone names its
-- session, which the sweep writes Session.LogKept after the session ends; with its session's row
-- by cascade. Steady state: about 420 bytes a line, two long sessions of about 4,500 lines and
-- 25 of about 100 a day, kept a month: about 150 MB; 1.7 GB if every session filled its log.
-- Deleted a whole session at a time, so dead rows are vacuumed early.
CREATE TABLE IF NOT EXISTS grit.session_events (
    session BIGINT NOT NULL REFERENCES grit.sessions(id) ON DELETE CASCADE,
    seq     INTEGER NOT NULL CHECK (seq BETWEEN 1 AND 5000),
    n       BIGINT NOT NULL CHECK (n > 0),
    at      TIMESTAMPTZ NOT NULL,
    kind    TEXT NOT NULL CHECK (kind IN ('started', 'read', 'edited', 'ran', 'commit', 'closing',
                                          'ended', 'overflow')),
    shape   JSON NOT NULL CHECK (octet_length(shape::text) <= 300),
    PRIMARY KEY (session, seq),
    CONSTRAINT session_events_n UNIQUE (session, n)
) WITH (autovacuum_vacuum_scale_factor = 0.05);

-- A session's newest events of one kind (Sessions.lately): its last commits, edits and reads.
-- Steady state: about 40 bytes a line beside the table's.
CREATE INDEX IF NOT EXISTS idx_session_events_kind ON grit.session_events (session, kind, seq DESC);

-- Each version of a compartment's declassification policy (DeclassificationPolicy): operator
-- text addressed to the rewriting model, saying what to remove and what to write in its place,
-- and `checks`, the steward's signals a rewrite is screened for and the examples they are
-- benched on, as grit.core.screen.Checks reads them (the questions each signal is asked:
-- Screen.absent and Screen.present; how to write them: docs/declassification-signals.md).
-- `over` 'compartment:<c>'; `text` NULL for a revocation. A version is a `draft` or
-- `published`; only the newest published version is in force, and only when it is not a
-- revocation (SqlDeclassifications.PolicyInForce): a draft changes nothing that crosses.
-- A version rewrites nothing until the job's bench of its checks passes
-- (grit.declassification_benches); one whose checks do not read never does. Kept at its
-- compartment's own group's grant (`classification_id`, interned by
-- grit.intern_classification), read only under a clearance dominating it. Written by its
-- compartment's steward or an administrator; until commands exist, by the operator, as a draft
-- (`status` defaults to 'draft'):
--   INSERT INTO grit.declassification_policies (over, version, classification_id, text, checks, set_at, set_by)
--   VALUES ('compartment:<c>', <n>,
--           grit.intern_classification(ROW(2, ARRAY['<c>'])::grit.classification), -- its grant
--           '<policy text>', '<checks JSON>', now(), '<steward account>');
-- `checks` are signals and examples, as grit.core.screen.Checks reads them; how to write them:
-- docs/declassification-signals.md. While a version of its compartment is in force over a
-- card, the job benches the latest draft above it as it does the version in force (once for its
-- checks as they are; again when they change). Publish it, choosing what happens
-- to rewrites made under earlier versions:
--   UPDATE grit.declassification_policies p SET status = 'published', on_publish = '<keep|withdraw>'
--    WHERE p.over = 'compartment:<c>' AND p.version = <n> AND p.status = 'draft'
--      AND EXISTS (SELECT 1 FROM grit.declassification_benches b
--                   WHERE b.over = p.over AND b.policy_version = p.version AND b.passed);
-- (0 rows: not benched, or failed.) 'keep' (a refinement): each earlier rewrite goes on being
-- shared until this version rewrites its document (the new rewrite replaces it) or withholds it
-- (it is withdrawn), from the newest version published to withdraw on (Declassified.Made.stands).
-- 'withdraw' (a tightening): they stop crossing at the next run, and their documents are
-- rewritten under this version. A compartment's first version, or the first after a revocation,
-- is drafted, benched and published like any other, published with on_publish 'withdraw'.
-- A revocation is a published version with `text` NULL (on_publish 'withdraw'): the job's next
-- run withdraws every rewrite.
-- Retention: kept: a version below a published one (a draft never published, or one since
-- outranked), named by no grit.declassifications row, and not its compartment's newest published
-- to withdraw, is deleted each collector sweep (SqlDeclassifications.forget); the rest, one row
-- per version at human rate: tens.
CREATE TABLE IF NOT EXISTS grit.declassification_policies (
    over              TEXT NOT NULL CHECK (over ~ '^compartment:[a-z0-9-]{1,32}$'),
    version           INTEGER NOT NULL CHECK (version >= 1),
    classification_id SMALLINT NOT NULL REFERENCES grit.classifications(id),
    text              TEXT CHECK (char_length(text) <= 4000),
    checks            JSONB CHECK (checks IS NULL OR octet_length(checks::text) <= 32768),
    status            TEXT NOT NULL DEFAULT 'draft' CHECK (status IN ('draft', 'published')),
    on_publish        TEXT CHECK (on_publish IN ('withdraw', 'keep')),
    set_at            TIMESTAMPTZ NOT NULL,
    set_by            TEXT NOT NULL REFERENCES grit.identities(account),
    PRIMARY KEY (over, version),
    CONSTRAINT declassification_policies_published
        CHECK ((status = 'draft') = (on_publish IS NULL) AND (text IS NOT NULL OR on_publish = 'withdraw'))
);

-- Each version of the application of a policy to one document (PolicyApplication), by the
-- pointer that reads it, as grit.documents.pointer holds it: the compartment whose policy
-- rewrites it, or NULL when it is removed. The current is the highest version, so a document has
-- at most one. Only documents an application names are ever rewritten. Until commands exist,
-- the operator copies the card's own pointer, so it cannot drift:
--   INSERT INTO grit.declassification_applications (pointer, version, over, set_at, set_by)
--   SELECT pointer, 1, 'compartment:<c>', now(), '<account>'
--     FROM grit.documents
--    WHERE plugin = 'knowledge' AND key = '<card key>' AND superseded_at IS NULL;
-- A removal is a row of the next version with `over` NULL. The job's next run withdraws the
-- document's earlier rewrite.
-- Retention: kept: as grit.declassification_policies: tens.
CREATE TABLE IF NOT EXISTS grit.declassification_applications (
    pointer    JSONB NOT NULL,
    version    INTEGER NOT NULL CHECK (version >= 1),
    over       TEXT CHECK (over ~ '^compartment:[a-z0-9-]{1,32}$'),
    set_at     TIMESTAMPTZ NOT NULL,
    set_by     TEXT NOT NULL REFERENCES grit.identities(account),
    PRIMARY KEY (pointer, version)
);

-- Each declassified document version (DocumentKeeper.declassified): the document version it was
-- made from, that document's pointer, the policy and application versions it was made under,
-- its screen's judged probability (Screened.judged), and which attempt passed (1, or 2 for
-- the one retry).
-- Retention: ledger: with its version (Target.Document), by cascade; at most the plugin's
-- document bound current.
CREATE TABLE IF NOT EXISTS grit.declassifications (
    document_version    BIGINT PRIMARY KEY REFERENCES grit.documents(version) ON DELETE CASCADE,
    source_version      BIGINT NOT NULL,
    pointer             JSONB NOT NULL,
    over                TEXT NOT NULL,
    policy_version      INTEGER NOT NULL,
    application_version INTEGER NOT NULL,
    judged              REAL NOT NULL CHECK (judged >= 0 AND judged <= 1),
    attempt             SMALLINT NOT NULL CHECK (attempt IN (1, 2)),
    made_at             TIMESTAMPTZ NOT NULL,
    FOREIGN KEY (over, policy_version) REFERENCES grit.declassification_policies (over, version),
    FOREIGN KEY (pointer, application_version)
        REFERENCES grit.declassification_applications (pointer, version)
);
CREATE INDEX IF NOT EXISTS idx_declassifications_over
    ON grit.declassifications (over, policy_version);
CREATE INDEX IF NOT EXISTS idx_declassifications_pointer ON grit.declassifications (pointer);

-- The bench of a policy version's examples (Bench): whether every accept example passed the
-- version's signals and every refuse example was refused, under `screening` (the digest of the
-- version's checks and the screen's code); per example, by position, its deciding signal and that
-- signal's probability of yes. It holds no text and nothing labelled, so it has no label of its own.
-- A version is rewritten under only with a passing row under its current screening.
-- Written only by the bench move (DocumentKeeper.keepBenched).
-- Retention: kept: with its policy version, by cascade: tens.
CREATE TABLE IF NOT EXISTS grit.declassification_benches (
    over           TEXT NOT NULL,
    policy_version INTEGER NOT NULL,
    screening      TEXT NOT NULL CHECK (screening ~ '^[0-9a-f]{64}$'),
    passed         BOOLEAN NOT NULL,
    examples       JSONB NOT NULL CHECK (octet_length(examples::text) <= 2048),
    benched_at     TIMESTAMPTZ NOT NULL,
    PRIMARY KEY (over, policy_version),
    FOREIGN KEY (over, policy_version)
        REFERENCES grit.declassification_policies (over, version) ON DELETE CASCADE
);

-- A plugin's document put up for review on a day (DocumentKeeper.forReview), and what became
-- of its prompt (DocumentReviews): posted at `address`, or dropped; the verdict its rater gave,
-- the latest standing. Keyed by the document's key, label and day, so a label outlives the
-- version (`version` set NULL when it is deleted), as grit.reviews' outlive their entries.
-- Retention: ledger: rows put up before the ledger window are deleted each collector sweep
-- (DocumentReviews.forget, beside Tombstones.forget); every row of a plugin removed
-- (DocumentStore.remove).
CREATE TABLE IF NOT EXISTS grit.document_reviews (
    plugin            TEXT NOT NULL,
    key               TEXT NOT NULL,
    classification_id SMALLINT NOT NULL REFERENCES grit.classifications(id),
    day               DATE NOT NULL,
    version           BIGINT REFERENCES grit.documents(version) ON DELETE SET NULL,
    queued_at         TIMESTAMPTZ NOT NULL,
    address           TEXT UNIQUE,
    posted_at         TIMESTAMPTZ,
    dropped_at        TIMESTAMPTZ,
    verdict           TEXT CHECK (verdict ~ '^[a-z]+(-[a-z]+)*$'),
    rater             TEXT,
    labelled_at       TIMESTAMPTZ,
    PRIMARY KEY (plugin, key, classification_id, day),
    CHECK ((address IS NULL) = (posted_at IS NULL)
       AND (verdict IS NULL) = (rater IS NULL)
       AND (verdict IS NULL) = (labelled_at IS NULL)
       AND (verdict IS NULL OR address IS NOT NULL)
       AND (dropped_at IS NULL OR address IS NULL))
);
CREATE INDEX IF NOT EXISTS idx_document_reviews_queued ON grit.document_reviews (queued_at);
CREATE INDEX IF NOT EXISTS idx_document_reviews_version ON grit.document_reviews (version);

-- The terms each plugin declared for its documents (DocumentTerms), written at every engine
-- start: `enabled` for the plugins that start enabled, false for one declared before and not
-- now; the newest start wins. Not versioned: readers use the terms in force.
-- Retention: cache: with a plugin no longer enabled (Target.Disabled).
CREATE TABLE IF NOT EXISTS grit.document_terms (
    plugin    TEXT PRIMARY KEY,
    label     TEXT NOT NULL,
    weight    DOUBLE PRECISION NOT NULL CHECK (weight > 0),
    retention INTERVAL NOT NULL,
    bound     INTEGER NOT NULL CHECK (bound >= 1),
    enabled   BOOLEAN NOT NULL,
    -- DocumentTerms.keepLast and DocumentTerms.Full.
    keep_last INTEGER NOT NULL DEFAULT 0 CHECK (keep_last >= 0),
    when_full TEXT NOT NULL DEFAULT 'withdraw' CHECK (when_full IN ('withdraw', 'refuse'))
);

-- A job's schedule (grit.core.job, ADR 0029): its job by name, its slot rule (SlotRuleJson), its
-- parameters as its job wrote them, the principal it runs for, and where its runs report besides
-- their own conversations (ReportJson). `source` 'declared' (a deployment's or a plugin's, its id
-- `declared:…`, reconciled at every start) or 'asked' (never reconciled: written by a plugin's
-- tool from the call `asked_in`, a CallSlot.key, or booked by a job's run, `asked_in` its id
-- `booked:…`). `next_at` is its next slot's nominal instant,
-- NULL when it has none left; `started_at` the nominal instant of the newest slot started, and
-- `running` the job version that slot's run was started at, NULL once it replied. `ended` says how
-- it ended (Ending), with `ended_at`; an ended schedule has no slot left. `classification_id` is what its
-- runs read beyond their own conversations, and are kept at: a declared one's clearance.
-- `room_id` is the room an asked one was asked in, the own room of the transaction that wrote it
-- (grit.core.visibility.Item.Kept, as a document's): who may list or cancel it is decided by it
-- and `classification_id`; NULL for a declared one, and for one asked by a transaction with no own room.
-- Retention: journal: an ended schedule, after the raw window (Target.Schedule).
CREATE TABLE IF NOT EXISTS grit.schedules (
    id          TEXT PRIMARY KEY,
    source      TEXT NOT NULL CHECK (source IN ('declared', 'asked')),
    job         TEXT NOT NULL,
    rule        JSONB NOT NULL,
    params      JSONB NOT NULL,
    principal   TEXT NOT NULL REFERENCES grit.principals(id),
    report      JSONB NOT NULL,
    asked_in    TEXT UNIQUE,
    created_at  TIMESTAMPTZ NOT NULL,
    next_at     TIMESTAMPTZ,
    started_at  TIMESTAMPTZ,
    running     INTEGER,
    ended       TEXT CHECK (ended IN ('ran', 'missed', 'failed', 'cancelled', 'undeclared')),
    ended_at    TIMESTAMPTZ,
    classification_id    SMALLINT NOT NULL DEFAULT 1 REFERENCES grit.classifications(id),
    room_id     UUID REFERENCES grit.places(id),
    -- What its runs start believed at (ADR 0036): an asked one's, its asking turn's then; a
    -- declared one's, grit's own.
    integrity_id SMALLINT NOT NULL REFERENCES grit.integrity_labels(id),
    CHECK ((source = 'asked') = (asked_in IS NOT NULL)),
    CONSTRAINT schedules_room_asked CHECK (source = 'asked' OR room_id IS NULL),
    CHECK ((ended IS NULL) = (ended_at IS NULL)),
    CHECK (ended IS NULL OR next_at IS NULL)
);

-- What the clock edge reads each pass: a slot due, or a run not yet replied.
CREATE INDEX IF NOT EXISTS idx_schedules_waiting ON grit.schedules (next_at)
    WHERE ended IS NULL;
CREATE INDEX IF NOT EXISTS idx_schedules_running ON grit.schedules (id)
    WHERE running IS NOT NULL;
-- A person's pending asked schedules: the desk's cap, `reminders`, `cancel_reminder`.
CREATE INDEX IF NOT EXISTS idx_schedules_asker ON grit.schedules (principal, job)
    WHERE source = 'asked' AND ended IS NULL;

-- What grit has decided to delete (grit.core.store.Tombstones, ADR 0014): nothing deletes a row
-- or a workflow history no tombstone names. One row per target, `kind` and `target` as
-- grit.core.retention.Target stores them. Pending until the collector deletes the target
-- (`collected_at`) or finds it alive (`collected_at` and `spared`); `deferred_at` is when it
-- last could not be collected, which puts it behind the ones due since.
-- Retention: ledger: forgotten once collected or spared longer ago than the ledger window.
CREATE TABLE IF NOT EXISTS grit.tombstones (
    kind         TEXT NOT NULL,
    target       TEXT NOT NULL,
    written_at   TIMESTAMPTZ NOT NULL,
    deferred_at  TIMESTAMPTZ,
    collected_at TIMESTAMPTZ,
    spared       BOOLEAN NOT NULL DEFAULT false,
    PRIMARY KEY (kind, target),
    CHECK (NOT spared OR collected_at IS NOT NULL)
);

CREATE INDEX IF NOT EXISTS idx_tombstones_due ON grit.tombstones
    (kind, (coalesce(deferred_at, written_at)), target COLLATE "C") WHERE collected_at IS NULL;
-- What Tombstones.forget deletes each sweep: the rows collected or spared before a time.
CREATE INDEX IF NOT EXISTS idx_tombstones_collected ON grit.tombstones (collected_at)
    WHERE collected_at IS NOT NULL;

-- Files kept in the area (grit.core.files, ADR 0045): the catalog; each file's bytes are a blob on
-- the engine's machine, named by sha256. A handle is f<id>. `put_key` is cleared when a put
-- under it finds its file expired, so the key puts afresh.
-- Retention: expiring: deleted by the collector once a tombstone names it (Target.File), which
-- the area's sweep writes when expires_at passes or its blob is missing; its blob goes when no
-- row names it. Steady state: the files put in one expiry (24 hours by default), a few hundred
-- bytes a row; their blobs at most 2 GiB.
CREATE TABLE IF NOT EXISTS grit.files (
    id          BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    put_key     TEXT UNIQUE CHECK (length(put_key) <= 1024),
    sha256      BYTEA NOT NULL CHECK (length(sha256) = 32),
    bytes       BIGINT NOT NULL CHECK (bytes BETWEEN 0 AND 104857600),
    name        TEXT NOT NULL CHECK (length(name) BETWEEN 1 AND 8192),
    claimed     TEXT CHECK (length(claimed) <= 255),
    edge        TEXT NOT NULL,
    ref         TEXT NOT NULL CHECK (length(ref) <= 8192),
    revision    TEXT CHECK (length(revision) <= 1024),
    fetched_at  TIMESTAMPTZ NOT NULL,
    expires_at  TIMESTAMPTZ NOT NULL,
    place       TEXT[] NOT NULL
                CHECK (array_position(place, '') IS NULL AND array_position(place, NULL) IS NULL),
    originator  TEXT,                       -- Readers.Originator's email; NULL for Readers.AtPlace
    vouched_id  SMALLINT NOT NULL REFERENCES grit.integrity_labels(id)
);
CREATE INDEX IF NOT EXISTS idx_files_sha256 ON grit.files (sha256);

-- A kept file's pieces at one revision, as a plugin keeps them (grit.core.files.PieceKeeper):
-- the file as the plugin names it (`ref`), as a person does (`name`), its source's `revision`,
-- the kind its source classes it as (`kind`, grit.core.files.Kind's case name: a deck read as its
-- PDF is GoogleSlides) and the reader that made its tree (`format` at `format_version`);
-- `pointer`, the call that reads it again (SqlDocuments.pointerJson, as a document's); `target`,
-- the tokens a piece was cut to (Pieces.Target then: a set cut to another is pieced again); `cut`,
-- its pieces past Pieces.PerFile, dropped. Kept at `classification_id` in `room_id` as a document is
-- (grit.core.visibility.Item.Kept); one current set per plugin, ref and label. `last_placed`
-- is when a window last held one of its pieces (PieceStore.placed), from `written_at`. A set
-- with `unread` holds no pieces, no kind, no reader and no pointer: its file was read and none
-- kept, and why (PieceKeeper.unread), so a sync does not read it again for its pieces until it changes.
-- Retention: ledger: a set no longer current, its plugin's declared retention after
-- (Target.PieceSet); every set of a plugin no longer enabled (Target.Disabled). Bounded in bytes
-- per plugin (PieceKeeper.Bound, 128 MiB by default, its pieces' `bytes`, current sets and those
-- awaiting collection alike): a keep past it deletes whole sets at once.
CREATE TABLE IF NOT EXISTS grit.piece_sets (
    id                BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    plugin            TEXT NOT NULL,
    ref               TEXT NOT NULL CHECK (length(ref) BETWEEN 1 AND 8192),
    name              TEXT NOT NULL CHECK (length(name) BETWEEN 1 AND 8192),
    revision          TEXT NOT NULL CHECK (length(revision) <= 1024),
    kind              TEXT CHECK (length(kind) BETWEEN 1 AND 64),
    format            TEXT CHECK (length(format) BETWEEN 1 AND 255),
    format_version    INT,
    pointer           JSONB CHECK (octet_length(pointer::text) <= 4096),
    target            INT CHECK (target > 0),
    place             TEXT[] NOT NULL
                      CHECK (array_position(place, '') IS NULL AND array_position(place, NULL) IS NULL),
    classification_id SMALLINT NOT NULL REFERENCES grit.classifications(id),
    room_id           UUID REFERENCES grit.places(id),
    integrity_id      SMALLINT NOT NULL REFERENCES grit.integrity_labels(id),
    written_at        TIMESTAMPTZ NOT NULL,
    superseded_at     TIMESTAMPTZ,
    last_placed       TIMESTAMPTZ NOT NULL,
    cut               INT NOT NULL DEFAULT 0 CHECK (cut >= 0),
    unread            TEXT CHECK (length(unread) BETWEEN 1 AND 1024),
    CHECK ((unread IS NULL) =
           (format IS NOT NULL AND format_version IS NOT NULL AND pointer IS NOT NULL
            AND target IS NOT NULL AND kind IS NOT NULL))
);
CREATE UNIQUE INDEX IF NOT EXISTS idx_piece_sets_current ON grit.piece_sets (plugin, ref, classification_id)
    WHERE superseded_at IS NULL;
CREATE INDEX IF NOT EXISTS idx_piece_sets_plugin ON grit.piece_sets (plugin);

-- One piece of a set (grit.core.files.Piece): its heading path, its tree (ProseJson, a page
-- noted {"page": n}), the SHA-256 of its normalised words (`fingerprint`; a piece kept again
-- with the same words moves to the new set, keeping its id), where it lies in its file's text
-- (`anchor`, Anchor.written), the text it is searched by (`search_text`, PieceIndex.of) and what
-- it takes (`bytes`, Piece.size).
-- Retention: ledger: with its set, by cascade.
CREATE TABLE IF NOT EXISTS grit.pieces (
    id          BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    set_id      BIGINT NOT NULL REFERENCES grit.piece_sets(id) ON DELETE CASCADE,
    ordinal     INT NOT NULL CHECK (ordinal >= 0),
    heading     TEXT[] NOT NULL,
    tree        JSONB NOT NULL CHECK (octet_length(tree::text) <= 16384),
    fingerprint BYTEA NOT NULL CHECK (length(fingerprint) = 32),
    anchor      TEXT NOT NULL CHECK (length(anchor) BETWEEN 9 AND 200),
    search_text TEXT NOT NULL CHECK (length(search_text) <= 4000),
    bytes       INT NOT NULL CHECK (bytes >= 0),
    UNIQUE (set_id, ordinal)
);
-- Its own statistics, apart from entries' and documents' (ADR 0005). Queries name it:
-- to_bm25query(q, 'grit.idx_pieces_bm25').
CREATE INDEX IF NOT EXISTS idx_pieces_bm25 ON grit.pieces
    USING bm25 (search_text) WITH (text_config = 'english');

-- The bench's trials (grit.dbos.internal.TrialRows): one harness's go at a frozen task, holding
-- only what its session lacks. The session is named by `harness` and `local`, never by a key:
-- whichever edge saw it records it, perhaps in another database, under its own retention.
-- `id` is the order recorded, which the cap reads. `calls_before_edit` and `read_before_edit`
-- are NULL together: the trial made no edit. `thinking_tokens` is NULL where some call did not
-- report its thinking (the trial's usage sums it only when every call did), and counts within
-- `output_tokens` where set. `standing` is the sha256 of the standing text its coder's brief
-- began with, kept as a blob of the bench's own store under it; NULL for a harness with none
-- (Claude Code's). Its blob is removed by the next prune once no trial or trajectory names it.
-- Retention: capped: every trial but the newest TrialRows.MostTrials (60) is deleted by the record
-- that passes it. Steady state: 60 rows of about 272 bytes; standing blobs at most 60 × 32 MiB,
-- in practice a few of a few KB, since trials share a standing text by its digest.
CREATE TABLE IF NOT EXISTS grit.bench_trials (
    id                 BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    harness            TEXT NOT NULL CHECK (harness ~ '^[a-z][a-z0-9-]{0,63}$'),
    local              TEXT NOT NULL CHECK (length(local) BETWEEN 1 AND 200),
    task               TEXT NOT NULL CHECK (task ~ '^[a-z0-9][a-z0-9-]{0,79}$'),
    model              TEXT NOT NULL CHECK (length(model) BETWEEN 1 AND 200),
    input_tokens       BIGINT NOT NULL CHECK (input_tokens >= 0),
    cache_read_tokens  BIGINT NOT NULL CHECK (cache_read_tokens >= 0),
    cache_write_tokens BIGINT NOT NULL CHECK (cache_write_tokens >= 0),
    output_tokens      BIGINT NOT NULL CHECK (output_tokens >= 0),
    thinking_tokens    BIGINT CHECK (thinking_tokens >= 0),
    cost_usd           NUMERIC CHECK (cost_usd >= 0),
    calls              INT NOT NULL CHECK (calls >= 0),
    wall_ms            BIGINT NOT NULL CHECK (wall_ms >= 0),
    read_before_edit   BIGINT CHECK (read_before_edit >= 0),
    calls_before_edit  INT CHECK (calls_before_edit BETWEEN 0 AND calls),
    passed             BOOLEAN NOT NULL,
    distance           BIGINT CHECK (distance >= 0),
    standing           TEXT CHECK (standing ~ '^[0-9a-f]{64}$'),
    UNIQUE (harness, local),
    CHECK (cache_read_tokens + cache_write_tokens <= input_tokens),
    CONSTRAINT bench_trials_thinking_le_output CHECK (thinking_tokens IS NULL OR thinking_tokens <= output_tokens),
    CHECK ((read_before_edit IS NULL) = (calls_before_edit IS NULL))
);

-- A trial's trajectory, a row a part (`kind`, TrialRows.Part): its harness's transcript, and its
-- diff from its task's base as the rig measures it, each kept as a blob of the bench's own store
-- under `sha256`, at most TrialRows.MostBytes (32 MiB) bytes, `clipped` when the part ran past
-- them. `room_id` is never set: it is there so SqlClearance.kept reads the row by its label.
-- Retention: capped: with its trial, by cascade; its blob is removed by the next prune once no
-- row names it. Steady state: 120 rows of about 110 bytes; blobs at most 120 × 32 MiB.
CREATE TABLE IF NOT EXISTS grit.bench_trajectories (
    trial_id          BIGINT NOT NULL REFERENCES grit.bench_trials(id) ON DELETE CASCADE,
    kind              TEXT NOT NULL CHECK (kind IN ('transcript', 'diff')),
    sha256            TEXT NOT NULL CHECK (sha256 ~ '^[0-9a-f]{64}$'),
    bytes             BIGINT NOT NULL CHECK (bytes BETWEEN 0 AND 33554432),
    clipped           BOOLEAN NOT NULL,
    classification_id SMALLINT NOT NULL REFERENCES grit.classifications(id),
    room_id           UUID,
    PRIMARY KEY (trial_id, kind)
);

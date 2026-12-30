BEGIN;
CREATE TABLE IF NOT EXISTS puzzle_players (
    credential_hash text PRIMARY KEY,
    rating double precision NOT NULL DEFAULT 1500,
    deviation double precision NOT NULL DEFAULT 350 CHECK (deviation > 0 AND deviation <= 350),
    volatility double precision NOT NULL DEFAULT 0.06 CHECK (volatility > 0),
    last_attempt timestamptz
);

CREATE TABLE IF NOT EXISTS rated_puzzles (
    id text NOT NULL,
    version integer NOT NULL CHECK (version > 0),
    payload jsonb NOT NULL,
    published boolean NOT NULL DEFAULT true,
    rating double precision NOT NULL DEFAULT 1500,
    deviation double precision NOT NULL DEFAULT 350 CHECK (deviation > 0 AND deviation <= 350),
    volatility double precision NOT NULL DEFAULT 0.06 CHECK (volatility > 0),
    PRIMARY KEY (id, version)
);

CREATE TABLE IF NOT EXISTS puzzle_attempts (
    credential_hash text NOT NULL REFERENCES puzzle_players,
    puzzle_id text NOT NULL,
    puzzle_version integer NOT NULL,
    solved boolean NOT NULL,
    actions jsonb NOT NULL,
    attempted_at timestamptz NOT NULL DEFAULT now(),
    PRIMARY KEY (credential_hash, puzzle_id, puzzle_version),
    FOREIGN KEY (puzzle_id, puzzle_version) REFERENCES rated_puzzles (id, version)
);
COMMIT;

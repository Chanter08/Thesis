CREATE TABLE IF NOT EXISTS match (
  season INTEGER NOT NULL,           -- year the season starts in
  league TEXT NOT NULL,
  home TEXT NOT NULL,
  away TEXT NOT NULL,
  date TEXT NOT NULL,
  result TEXT NOT NULL CHECK (result IN ('H','D','A')),
  home_goals INTEGER,
  away_goals INTEGER,
  market_h REAL, market_d REAL, market_a REAL,   -- bookmakers' average probabilities
  PRIMARY KEY (season, league, home, away)
);
-- One prediction per match: 'live' if stored before kick-off, 'backtest' if worked out
-- afterwards by a model that had only seen earlier seasons.
CREATE TABLE IF NOT EXISTS prediction (
  season INTEGER NOT NULL,
  league TEXT NOT NULL,
  home TEXT NOT NULL,
  away TEXT NOT NULL,
  kind TEXT NOT NULL CHECK (kind IN ('live','backtest')),
  kickoff TEXT NOT NULL,             -- UTC; date only for backtests
  made_at TEXT NOT NULL,             -- UTC
  h REAL NOT NULL, d REAL NOT NULL, a REAL NOT NULL,
  market_h REAL NOT NULL, market_d REAL NOT NULL, market_a REAL NOT NULL,
  PRIMARY KEY (season, league, home, away, kind),
  CHECK (kind = 'backtest' OR made_at < kickoff)
);
-- The track record is only worth something if live predictions cannot change.
CREATE TRIGGER IF NOT EXISTS live_no_update BEFORE UPDATE ON prediction
WHEN OLD.kind = 'live' BEGIN SELECT RAISE(ABORT, 'live predictions are final'); END;
CREATE TRIGGER IF NOT EXISTS live_no_delete BEFORE DELETE ON prediction
WHEN OLD.kind = 'live' BEGIN SELECT RAISE(ABORT, 'live predictions are final'); END;

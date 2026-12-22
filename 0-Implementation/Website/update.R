# Refreshes results, predicts upcoming matches and writes the file the page reads.
# Usage: Rscript Website/update.R <state folder> [--offline]     (from 0-Implementation)
#
# Model: the "forward" design of the study. For each league, a neural network is
# trained on the five seasons before the current one, from average market odds.
source("R/functions.R")
suppressPackageStartupMessages({library(DBI); library(RSQLite); library(jsonlite)})

SITE <- "https://www.football-data.co.uk/"
FIRST_TEST <- FIRST_SEASON + 5

utc <- function(t) format(t, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

# ---- Downloads -------------------------------------------------------------
# A failed or damaged download never replaces a good file.
fetch <- function(url, dest, played = TRUE) {
  tmp <- paste0(dest, ".part"); on.exit(unlink(tmp))
  tryCatch({
    if (download.file(url, tmp, quiet = TRUE, mode = "wb") != 0) stop("download failed")
    new <- read_raw(tmp, played)
    if (!all(c("Div", "HomeTeam", "AwayTeam") %in% names(new))) stop("not a match file")
    if (played && file.exists(dest) && nrow(new) < nrow(read_raw(dest))) stop("fewer matches than before")
    file.rename(tmp, dest)
  }, error = function(e) { message("Kept the old copy of ", basename(dest), ": ", conditionMessage(e)); FALSE },
     warning = function(w) { message("Kept the old copy of ", basename(dest), ": ", conditionMessage(w)); FALSE })
}

raw_file <- function(raw, code, y) file.path(raw, sprintf("%s_%02d%02d.csv", code, y %% 100, (y + 1) %% 100))

# The previous season is included so that its last matches are not missed.
download_all <- function(raw, year) {
  ok <- FALSE
  for (y in c(year - 1, year)) for (code in LEAGUES$code)
    ok <- fetch(sprintf("%smmz4281/%02d%02d/%s.csv", SITE, y %% 100, (y + 1) %% 100, code), raw_file(raw, code, y)) || ok
  fetch(paste0(SITE, "fixtures.csv"), file.path(raw, "fixtures.csv"), played = FALSE) && ok
}

# ---- Data ------------------------------------------------------------------
# Average probability over the bookmakers that priced each match.
market <- function(r) {
  sum <- matrix(0, nrow(r), 3); n <- numeric(nrow(r))
  for (b in BOOKMAKERS) {
    if (!all(odds_cols(b) %in% names(r))) next
    p <- 1 / vapply(odds_cols(b), function(k) clean_odds(r[[k]]), numeric(nrow(r)))
    p <- matrix(p, nrow(r), 3); p <- p / rowSums(p)
    ok <- !is.na(rowSums(p)); sum[ok, ] <- sum[ok, ] + p[ok, ]; n[ok] <- n[ok] + 1
  }
  m <- sum / n; m[n == 0, ] <- NA
  data.frame(market_h = m[, 1], market_d = m[, 2], market_a = m[, 3])
}

load_matches <- function(con, raw, years) {
  for (y in years) for (i in seq_len(nrow(LEAGUES))) {
    f <- raw_file(raw, LEAGUES$code[i], y)
    if (!file.exists(f)) next
    r <- read_raw(f)
    if (!nrow(r)) next
    d <- cbind(data.frame(season = y, league = LEAGUES$folder[i], home = r$HomeTeam, away = r$AwayTeam,
      date = format(r$Date), result = r$FTR, home_goals = as.integer(r$FTHG), away_goals = as.integer(r$FTAG)), market(r))
    dbExecute(con, "INSERT OR REPLACE INTO match VALUES (?,?,?,?,?,?,?,?,?,?,?)", params = unname(as.list(d)))
  }
}

read_fixtures <- function(raw, now) {
  f <- file.path(raw, "fixtures.csv")
  if (!file.exists(f)) return(NULL)
  r <- read_raw(f, played = FALSE)
  r <- r[r$Div %in% LEAGUES$code, , drop = FALSE]
  if (!nrow(r)) return(NULL)
  # Kick-off times are UK time. Without one, midnight is the only safe assumption.
  time <- if (is.null(r$Time)) "" else r$Time
  time <- ifelse(grepl("^\\d{1,2}:\\d{2}$", time), time, "00:00")
  kick <- as.POSIXct(paste(r$Date, time), format = "%Y-%m-%d %H:%M", tz = "Europe/London")
  open <- as.numeric(kick) > as.numeric(now)
  d <- cbind(data.frame(season = vapply(r$Date, function(x) as.integer(current_season(as.Date(x, "1970-01-01"))), 1L),
    league = LEAGUES$folder[match(r$Div, LEAGUES$code)], home = r$HomeTeam, away = r$AwayTeam,
    kickoff = utc(kick), stringsAsFactors = FALSE), market(r))
  d[!is.na(d$market_h) & open, , drop = FALSE]
}

# ---- Predictions -----------------------------------------------------------
as_features <- function(d) {
  x <- as.matrix(d[c("market_h", "market_d", "market_a")]); colnames(x) <- OUTCOMES; x
}

train_model <- function(con, league, season) {
  tr <- dbGetQuery(con, "SELECT * FROM match WHERE league = ? AND season BETWEEN ? AND ? AND market_h IS NOT NULL
                         ORDER BY date, home", params = list(league, season - 5, season - 1))
  if (length(unique(tr$season)) < 5) return(NULL)
  fit_nn(as_features(tr), tr$result)
}

store <- function(con, d, p, kind, now) {
  dbExecute(con, "INSERT OR IGNORE INTO prediction VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?)", params = list(
    d$season, d$league, d$home, d$away, rep(kind, nrow(d)), d$kickoff, rep(utc(now), nrow(d)),
    p[, 1], p[, 2], p[, 3], d$market_h, d$market_d, d$market_a))
}

# Matches played without a stored backtest: all of them on the first run.
backtest <- function(con, now) {
  todo <- dbGetQuery(con, "SELECT m.*, m.date AS kickoff FROM match m LEFT JOIN prediction p
    ON p.season = m.season AND p.league = m.league AND p.home = m.home AND p.away = m.away AND p.kind = 'backtest'
    WHERE p.home IS NULL AND m.market_h IS NOT NULL AND m.season >= ?", params = list(FIRST_TEST))
  for (g in split(todo, paste(todo$league, todo$season))) {
    f <- train_model(con, g$league[1], g$season[1])
    if (!is.null(f)) store(con, g, f(as_features(g)), "backtest", now)
  }
}

predict_live <- function(con, fx, now) {
  if (is.null(fx) || !nrow(fx)) return(0)
  n <- 0
  for (g in split(fx, paste(fx$league, fx$season))) {
    f <- train_model(con, g$league[1], g$season[1])
    if (!is.null(f)) n <- n + store(con, g, f(as_features(g)), "live", now)
  }
  n
}

# ---- Output for the page ---------------------------------------------------
JOINED <- "FROM prediction p JOIN match m USING (season, league, home, away)"
pick <- function(d, cols) OUTCOMES[max.col(as.matrix(d[cols]), "first")]

record <- function(con, kind) {
  d <- dbGetQuery(con, paste("SELECT p.*, m.result", JOINED, "WHERE p.kind = ?"), params = list(kind))
  one <- function(d) list(matches = nrow(d), model = mean(pick(d, c("h", "d", "a")) == d$result),
    favourite = mean(pick(d, c("market_h", "market_d", "market_a")) == d$result), home = mean(d$result == "H"))
  if (!nrow(d)) return(list(matches = 0))
  s <- split(d, d$season)
  c(one(d), list(seasons = unname(lapply(names(s), function(k) c(list(season = season_tag(as.integer(k))), one(s[[k]]))))))
}

export <- function(con, path, now, fresh) {
  upcoming <- dbGetQuery(con, "SELECT p.league, p.home, p.away, p.kickoff, p.h, p.d, p.a FROM prediction p
    LEFT JOIN match m USING (season, league, home, away)
    WHERE p.kind = 'live' AND m.home IS NULL AND p.kickoff > ? ORDER BY p.kickoff, p.league, p.home",
    params = list(utc(now)))
  # A match that was predicted live is shown with that prediction, never the backtest.
  recent <- dbGetQuery(con, paste("SELECT p.league, p.home, p.away, m.date, m.home_goals, m.away_goals, m.result, p.kind,
    p.h, p.d, p.a", JOINED, "WHERE p.kind = 'live' OR NOT EXISTS (SELECT 1 FROM prediction l WHERE l.kind = 'live'
    AND l.season = p.season AND l.league = p.league AND l.home = p.home AND l.away = p.away)
    ORDER BY m.date DESC, p.league, p.home LIMIT 100"))
  out <- list(updated = utc(now), fresh = fresh, upcoming = upcoming, recent = recent,
              live = record(con, "live"), backtest = record(con, "backtest"))
  tmp <- paste0(path, ".part")
  write_json(out, tmp, auto_unbox = TRUE, digits = 4, na = "null", dataframe = "rows")
  file.rename(tmp, path)
}

open_db <- function(path) {
  con <- dbConnect(SQLite(), path)
  sql <- paste(sub("--.*", "", readLines("Website/schema.sql")), collapse = "\n")
  for (s in regmatches(sql, gregexpr("(?s)CREATE TABLE.*?\\);|CREATE TRIGGER.*?END;", sql, perl = TRUE))[[1]]) dbExecute(con, s)
  con
}

update <- function(state, offline = FALSE, now = Sys.time()) {
  raw <- file.path(state, "raw"); year <- current_season(as.Date(now))
  dir.create(file.path(state, "public"), recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(raw)) {                      # first start: seed with the study's data
    dir.create(raw); file.copy(list.files("Data/Raw", "^[A-Z0-9]+_\\d{4}\\.csv$", full.names = TRUE), raw)
  }
  fresh <- !offline && download_all(raw, year)
  con <- open_db(file.path(state, "football.db")); on.exit(dbDisconnect(con))
  first <- dbGetQuery(con, "SELECT COUNT(*) n FROM match")$n == 0
  dbWithTransaction(con, load_matches(con, raw, if (first) FIRST_SEASON:year else (year - 1):year))
  n <- dbWithTransaction(con, { backtest(con, now); predict_live(con, read_fixtures(raw, now), now) })
  export(con, file.path(state, "public", "data.json"), now, fresh)
  message(utc(now), " updated: ", dbGetQuery(con, "SELECT COUNT(*) n FROM match")$n, " matches, ", n, " new predictions")
  if (!fresh && !offline) message("Warning: not all downloads succeeded")
}

if (sys.nframe() == 0) {
  args <- commandArgs(TRUE)
  update(args[1], "--offline" %in% args)
}

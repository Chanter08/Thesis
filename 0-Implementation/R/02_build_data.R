# Turns the raw downloads into model files with the 2019 names and columns:
#   Season, date, Home, Away, FTR, [ELOH, ELOA], then H/D/A odds per bookmaker.
# Usage: Rscript R/02_build_data.R [data folder]
source("R/functions.R")
args <- commandArgs(TRUE); root <- if (length(args)) args[1] else "Data"
MIN_COVERAGE <- 0.9     # a bookmaker is kept if it priced 90% of a file's matches
MAX_ELO_AGE  <- 31      # days; an older rating counts as missing

elo <- read.csv(file.path(root, "Raw/elo_snapshots.csv"), stringsAsFactors = FALSE)
elo$date <- as.Date(elo$date)
# Clubs the rating file spells differently (for some of the years).
ALIASES <- c("MGladbach" = "M'gladbach", "Nottm Forest" = "Nott'm Forest",
             "Gazelec" = "Ajaccio GFCO", "Tarragona" = "Gimnastic")
hit <- elo$club %in% names(ALIASES); elo$club[hit] <- ALIASES[elo$club[hit]]
elo <- elo[order(elo$date), ]
elo <- split(elo[c("date", "elo")], elo$club)

# Latest rating published on or before the match day, so never one from the future.
elo_on <- function(team, date) {
  mapply(function(t, d) {
    e <- elo[[t]]; if (is.null(e)) return(NA_real_)
    i <- findInterval(d, as.numeric(e$date))
    if (i == 0 || d - as.numeric(e$date[i]) > MAX_ELO_AGE) NA_real_ else e$elo[i]
  }, team, as.numeric(date), USE.NAMES = FALSE)
}

keep_books <- function(d) {
  good <- vapply(BOOKMAKERS, function(b) mean(complete.cases(d[odds_cols(b)])) >= MIN_COVERAGE, NA)
  d[c("Season", "date", "Home", "Away", "FTR", "ELOH", "ELOA", unlist(lapply(BOOKMAKERS[good], odds_cols)))]
}

write_model <- function(d, y, league = NULL) {
  for (with_elo in c(FALSE, TRUE)) {
    p <- model_path(file.path(root, "Models"), y, league, with_elo)
    dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
    out <- if (with_elo) d else d[setdiff(names(d), c("ELOH", "ELOA"))]
    out$date <- format(out$date, "%d/%m/%Y")
    write.csv(out, p, row.names = FALSE, quote = FALSE, na = "")
  }
}

summary <- list()
for (y in FIRST_SEASON:current_season()) {
  season <- list()
  for (i in seq_len(nrow(LEAGUES))) {
    f <- file.path(root, sprintf("Raw/%s_%02d%02d.csv", LEAGUES$code[i], y %% 100, (y + 1) %% 100))
    if (!file.exists(f)) next
    r <- read_raw(f)
    d <- data.frame(Season = sprintf("%d-%d", y, y + 1), date = r$Date,
                    Home = gsub(" ", "_", r$HomeTeam), Away = gsub(" ", "_", r$AwayTeam), FTR = r$FTR,
                    ELOH = elo_on(r$HomeTeam, r$Date), ELOA = elo_on(r$AwayTeam, r$Date),
                    stringsAsFactors = FALSE)
    for (cc in unlist(lapply(BOOKMAKERS, odds_cols)))
      d[[cc]] <- if (cc %in% names(r)) clean_odds(r[[cc]]) else NA_real_
    d <- d[order(d$date, d$Home), ]
    stopifnot(!anyDuplicated(d[c("Home", "Away")]))
    season[[i]] <- d
    write_model(keep_books(d), y, LEAGUES$folder[i])
    n_teams <- length(unique(d$Home))
    summary[[length(summary) + 1]] <- data.frame(
      season = season_tag(y), league = LEAGUES$folder[i], matches = nrow(d),
      expected = n_teams * (n_teams - 1), elo_missing = sum(is.na(d$ELOH) | is.na(d$ELOA)),
      last_match = max(d$date), bookmakers = paste(books_in(keep_books(d)), collapse = " "))
  }
  if (length(season)) write_model(keep_books(do.call(rbind, season)), y)
}
summary <- do.call(rbind, summary)
write.csv(summary, file.path(root, "coverage.csv"), row.names = FALSE)
odd <- summary[summary$matches != summary$expected | summary$elo_missing > 0, ]
cat(sum(summary$matches), "matches in", nrow(summary), "league seasons\n")
if (nrow(odd)) { cat("Incomplete:\n"); print(odd[1:6], row.names = FALSE) }

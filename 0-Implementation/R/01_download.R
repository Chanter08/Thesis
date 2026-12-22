# Downloads every season from football-data.co.uk, and club ratings
# (Elo) from a public GitHub copy of ClubElo.
# Usage: Rscript R/01_download.R        (run from 0-Implementation)
# Finished seasons already on disk are skipped; the current one is refreshed.
source("R/functions.R")
dir.create("Data/Raw", recursive = TRUE, showWarnings = FALSE)

fetch <- function(url, dest) {
  tmp <- paste0(dest, ".part"); on.exit(unlink(tmp))
  for (i in 1:3) {
    ok <- tryCatch(download.file(url, tmp, quiet = TRUE, mode = "wb") == 0,
                   error = function(e) FALSE, warning = function(w) FALSE)
    if (ok) return(file.rename(tmp, dest))
    Sys.sleep(2 * i)
  }
  FALSE
}

failed <- character()
for (y in FIRST_SEASON:current_season()) for (code in LEAGUES$code) {
  yy <- sprintf("%02d%02d", y %% 100, (y + 1) %% 100)
  dest <- sprintf("Data/Raw/%s_%s.csv", code, yy)
  if (file.exists(dest) && y < current_season()) next
  if (!fetch(sprintf("https://www.football-data.co.uk/mmz4281/%s/%s.csv", yy, code), dest))
    failed <- c(failed, dest)
}

# Club ratings: twice-monthly ClubElo snapshots, already using football-data names.
# From 15 June 2025 they are the publisher's own continuation of ClubElo's figures.
elo <- "https://raw.githubusercontent.com/xgabora/Club-Football-Match-Data-2000-2025/main/data/EloRatings.csv"
if (fetch(elo, "Data/Raw/elo_all.csv")) {
  e <- read.csv("Data/Raw/elo_all.csv", stringsAsFactors = FALSE)
  e <- e[e$country %in% c("ENG", "GER", "ESP", "FRA", "ITA"), c("date", "club", "elo")]
  write.csv(e, "Data/Raw/elo_snapshots.csv", row.names = FALSE, quote = FALSE)
  unlink("Data/Raw/elo_all.csv")
} else failed <- c(failed, "Data/Raw/elo_snapshots.csv")

if (length(failed)) stop("Could not download:\n  ", paste(failed, collapse = "\n  "))

# Checks the website's data path on made-up fixtures. Usage: Rscript Website/tests.R
source("Website/update.R")
ok <- function(what, cond) { if (!isTRUE(cond)) stop("FAILED: ", what); cat("ok  ", what, "\n") }
state <- tempfile(); dir.create(file.path(state, "raw"), recursive = TRUE); raw <- file.path(state, "raw")
file.copy(list.files("Data/Raw", "^E0_\\d{4}\\.csv$", full.names = TRUE), raw)
now <- as.POSIXct("2026-12-22 12:00", tz = "UTC")
fixture <- function(rows) writeLines(c("Div,Date,Time,HomeTeam,AwayTeam,B365H,B365D,B365A,BWH,BWD,BWA", rows), file.path(raw, "fixtures.csv"))
q <- function(sql) { con <- dbConnect(SQLite(), file.path(state, "football.db")); on.exit(dbDisconnect(con)); dbGetQuery(con, sql) }
json <- function() read_json(file.path(state, "public", "data.json"), simplifyVector = TRUE)

fixture(c("E0,26/12/2026,15:00,Everton,Arsenal,1.3,5.5,9,1.3,5.5,9.5", "E0,22/12/2026,11:00,Hull,Leeds,2,3,4,,,",
          "E0,27/12/2026,,Chelsea,Fulham,,,,,,", "SC1,26/12/2026,15:00,Ayr,Morton,2,3,4,,,"))
update(state, TRUE, now); j <- json()
ok("only priced matches of our leagues that have not kicked off", nrow(j$upcoming) == 1 && j$upcoming$home == "Everton")
ok("probabilities add up and follow the odds", abs(sum(j$upcoming[c("h", "d", "a")]) - 1) < .001 && j$upcoming$h > .6)
ok("winter kick-off stored in UTC", j$upcoming$kickoff == "2026-12-26T15:00:00Z")
ok("live record starts empty", j$live$matches == 0)
ok("backtest is close to the study", abs(j$backtest$model - .545) < .02 && j$backtest$matches > 8000)

fixture("E0,26/12/2026,15:00,Everton,Arsenal,5,4,1.6,5,4,1.6")
update(state, TRUE, now + 3600)
ok("a stored live prediction does not change", json()$upcoming$h == j$upcoming$h)
ok("nor can it be edited or deleted", all(vapply(c("UPDATE prediction SET h = 0 WHERE kind = 'live'", "DELETE FROM prediction WHERE kind = 'live'"),
  function(s) inherits(try(q(s), silent = TRUE), "try-error"), NA)))

f <- file.path(raw, "E0_2627.csv"); l <- readLines(f); h <- strsplit(sub("^[^D]*Div", "Div", l[1]), ",")[[1]]
new <- setNames(rep("", length(h)), h)
new[c("Div", "Date", "Time", "HomeTeam", "AwayTeam", "FTHG", "FTAG", "FTR", "B365H", "B365D", "B365A")] <-
  c("E0", "26/12/2026", "15:00", "Everton", "Arsenal", "2", "0", "H", "1.3", "5.5", "9")
writeLines(c(l, paste(new, collapse = ",")), f)
update(state, TRUE, as.POSIXct("2026-12-27 12:00", tz = "UTC")); j <- json()
ok("result moves the match to the live record", j$live$matches == 1 && j$live$model == 1 && length(j$upcoming) == 0)
ok("shown once, as live", sum(j$recent$home == "Everton" & j$recent$away == "Arsenal") == 1 && j$recent$kind[j$recent$home == "Everton" & j$recent$away == "Arsenal"] == "live")
writeLines("<html>error</html>", bad <- tempfile())
ok("a damaged download keeps the old file", !suppressMessages(fetch(paste0("file://", bad), f)) && nrow(read_raw(f)) == 161)

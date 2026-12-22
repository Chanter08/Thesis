# Checks for the mistakes found in the 2019 code. Usage: Rscript R/tests.R [data folder]
source("R/functions.R")
args <- commandArgs(TRUE); root <- if (length(args)) args[1] else "Data"
ok <- function(what, cond) { if (!isTRUE(cond)) stop("FAILED: ", what); cat("ok  ", what, "\n") }

# Splitting: no shared rows, no training on the future
dates <- as.Date("2020-01-01") + rep(0:49, each = 4)
s <- chrono_split(dates); check_split(dates, s)
ok("split uses every row once", identical(sort(c(s$train, s$test)), seq_along(dates)))
ok("overlapping split is rejected",
   inherits(try(check_split(dates, list(train = 1:120, test = 1:120)), silent = TRUE), "try-error"))

# Boosting really runs, and pure noise is not "predicted"
set.seed(1); x <- matrix(rnorm(2000), 400, dimnames = list(NULL, letters[1:5]))
y <- sample(OUTCOMES, 400, TRUE)
y2 <- ifelse(x[, 1] + rnorm(400) > .4, "H", ifelse(x[, 2] + rnorm(400) > 0, "D", "A"))
ok("boosting uses more than one tree", C50::C5.0(as.data.frame(x), factor(y2), trials = 100)$trials[["Actual"]] > 1)
acc <- score(fit_nn(x[1:200, ], y[1:200])(x[201:400, ]), y[201:400])[["accuracy"]]
ok("network scores near chance on noise", acc < 0.45)

# Scoring against hand-worked values
ok("perfect forecast", all(score(diag(3), OUTCOMES) == c(1, 0, 0)))
u <- score(matrix(1/3, 1, 3), "H"); ok("uniform forecast", all(abs(u[2:3] - c(2/3, 5/18)) < 1e-9))

# Parsing
f <- tempfile(); writeLines(c("Date,HomeTeam,AwayTeam,FTR,BWH,BWD,BWA", "14/08/04,A,B,H,1.5,3.5,6,,,", "13/08/2005,C,D,A,0,,2", ",,,,,,"), f)
r <- read_raw(f)
ok("both date formats", identical(r$Date, as.Date(c("2004-08-14", "2005-08-13"))))
ok("missing odds are NA, not 0", identical(clean_odds(r$BWH), c(1.5, NA)))

f <- tempfile(); writeLines(c("Date,HomeTeam,AwayTeam,FTR,Referee,WHH,WHD,WHA", '14/08/01,A,B,H,"Barry, N",1.5,3.5,6'), f)
ok("comma inside quotes does not shift columns", identical(unlist(read_raw(f)[c("WHH", "WHD", "WHA")], use.names = FALSE), c("1.5", "3.5", "6")))

# The built files
files <- list.files(file.path(root, "Models"), "csv$", recursive = TRUE, full.names = TRUE)
ok("model files exist", length(files) > 0)
for (p in files) {
  d <- read_model(p); b <- books_in(d)
  first <- if (grepl("ELO", p)) 8 else 6
  if (!identical(names(d)[-(1:(first - 1))], as.character(unlist(lapply(b, odds_cols))))) stop("columns: ", p)
  if (anyDuplicated(d[c("Home", "Away")]) || !all(d$FTR %in% OUTCOMES) || is.unsorted(d$date) && !grepl("Season", p)) stop("rows: ", p)
  for (k in b) {
    o <- d[complete.cases(d[odds_cols(k)]), odds_cols(k)]
    if (mean(o[[3]] == o[[2]]) > .5 || mean(o[[3]] == o[[1]]) > .5) stop("copied odds column: ", k, " in ", p)
    # Bookmakers hardly ever make the draw the favourite: many of them means shifted columns
    if (mean(o[[2]] < pmin(o[[1]], o[[3]])) > .05) stop("draws favoured: ", k, " in ", p)
    m <- median(rowSums(1 / o)); if (m < 0.98 || m > 1.25) stop("implausible margin ", m, ": ", k, " in ", p)
  }
}
ok(paste(length(files), "model files: columns, rows, odds not copied, plausible margins"), TRUE)
league <- grepl("/League(ELO)?/", files)
in_file <- vapply(files[league], function(p) grepl(basename(dirname(p)), p, fixed = TRUE), NA)
teams <- lapply(LEAGUES$folder, function(l) unique(unlist(lapply(files[league & basename(dirname(files)) == l], function(p) read_model(p)$Home))))
ok("no team appears in two leagues", !anyDuplicated(unlist(teams)))

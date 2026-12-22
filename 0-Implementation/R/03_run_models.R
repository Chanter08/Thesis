# Reruns the thesis experiments. Usage: Rscript R/03_run_models.R [data folder] [results folder]
#
# within   2019 design, split by date: first 60% of a season trains, the rest tests.
#          Per league and all leagues together; all bookmakers and each one alone;
#          with and without Elo.
# forward  train on the previous five seasons of a league, test on the whole next one,
#          using average market probabilities. Far more matches per test.
source("R/functions.R"); library(parallel)
args <- commandArgs(TRUE)
root <- if (length(args)) args[1] else "Data"; out <- if (length(args) > 1) args[2] else "Results"
dir.create(out, showWarnings = FALSE)
MIN_TEST <- 50
MIN_ELO  <- 0.9   # Elo variants run only if 90% of matches have a rating
models <- file.path(root, "Models"); seasons <- FIRST_SEASON:current_season()

within_job <- function(j) {
  f <- model_path(models, j$y, if (j$league != "All") j$league, elo = TRUE)
  if (!file.exists(f)) return(NULL)
  d <- read_model(f); books <- books_in(d)
  if (!length(books)) return(NULL)
  # Every variant uses the same matches: those priced by all bookmakers and, unless
  # ratings are largely missing (the current season), rated by Elo.
  d <- d[complete.cases(d[unlist(lapply(books, odds_cols))]), ]
  if (nrow(d) == 0) return(NULL)
  rated <- complete.cases(d[c("ELOH", "ELOA")]); with_elo <- mean(rated) >= MIN_ELO
  if (with_elo) d <- d[rated, ]
  s <- chrono_split(d$date)
  if (length(s$test) < MIN_TEST) return(NULL)
  check_split(d$date, s)
  sets <- c(list(All = books), if (length(books) > 1) setNames(as.list(books), books))
  res <- list()
  for (b in names(sets)) for (elo in if (with_elo) c(FALSE, TRUE) else FALSE)
    res[[length(res) + 1]] <- cbind(design = "within", season = season_tag(j$y), league = j$league,
      bookmaker = b, elo = elo, evaluate(d[s$train, ], d[s$test, ], sets[[b]], elo))
  do.call(rbind, res)
}

# One consistent price across years: the mean implied probability of the bookmakers present.
market_file <- function(y, league) {
  f <- model_path(models, y, league, elo = TRUE)
  if (!file.exists(f)) return(NULL)
  d <- read_model(f); books <- books_in(d)
  if (!length(books)) return(NULL)
  d <- d[complete.cases(d[unlist(lapply(books, odds_cols))]), ]
  if (nrow(d) == 0) return(NULL)
  p <- Reduce(`+`, lapply(books, function(b) implied(d, b))) / length(books)
  cbind(d[c("date", "Home", "Away", "FTR", "ELOH", "ELOA")], MKTH = 1 / p[, 1], MKTD = 1 / p[, 2], MKTA = 1 / p[, 3])
}

forward_job <- function(j) {
  test <- market_file(j$y, j$league)
  train <- do.call(rbind, lapply(j$y - 5:1, market_file, j$league))
  if (j$y - 5 < FIRST_SEASON || is.null(test) || is.null(train) || nrow(test) < MIN_TEST) return(NULL)
  stopifnot(max(train$date) < min(test$date))
  with_elo <- mean(complete.cases(test)) >= MIN_ELO
  train <- train[complete.cases(train), ]
  if (with_elo) test <- test[complete.cases(test), ]
  do.call(rbind, lapply(if (with_elo) c(FALSE, TRUE) else FALSE, function(elo)
    cbind(design = "forward", season = season_tag(j$y), league = j$league, bookmaker = "Market", elo = elo,
          evaluate(train, test, "MKT", elo, use_teams = FALSE))))
}

grid <- function(leagues) {
  g <- expand.grid(league = leagues, y = seasons, stringsAsFactors = FALSE)
  split(g, seq_len(nrow(g)))
}
run <- function(jobs, f) {
  r <- mclapply(jobs, f, mc.cores = max(1, detectCores()), mc.preschedule = FALSE)
  bad <- vapply(r, inherits, NA, "try-error")
  if (any(bad)) stop(r[[which(bad)[1]]])
  do.call(rbind, r)
}
res <- rbind(run(grid(c(LEAGUES$folder, "All")), within_job), run(grid(LEAGUES$folder), forward_job))
num <- vapply(res, is.numeric, NA); res[num] <- lapply(res[num], round, 4)
write.csv(res, file.path(out, "results.csv"), row.names = FALSE)
cat(nrow(res), "results written\n")

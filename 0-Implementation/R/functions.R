# Shared code for the odds study. Replaces the 432 copy-pasted scripts of 2019.
library(nnet)   # C50 is also needed, but only for the tree models

LEAGUES <- data.frame(
  folder = c("BPL", "Bundesliga", "La Liga", "Ligue 1", "Serie A"),
  code   = c("E0", "D1", "SP1", "F1", "I1"),
  prefix = c("BPL", "", "", "", ""),      # 2019 file names: BPL16-17.csv, 16-17.csv
  stringsAsFactors = FALSE)
BOOKMAKERS <- c("B365", "BW", "GB", "IW", "LB", "PS", "SB", "SY", "WH", "VC")
OUTCOMES   <- c("H", "D", "A")            # ordered, as RPS needs
FIRST_SEASON <- 2000

odds_cols  <- function(book) paste0(book, OUTCOMES)
season_tag <- function(y) sprintf("%02d-%02d", y %% 100, (y + 1) %% 100)
# A season is named after the year it starts in. 2019/20 ran into August 2020.
current_season <- function(today = Sys.Date()) {
  y <- as.integer(format(today, "%Y"))
  if (as.integer(format(today, "%m")) >= 7) y else y - 1L
}

# ---- Reading ---------------------------------------------------------------
# football-data.co.uk files: some quoted fields ("Barry, N"), rows longer than
# the header, trailing blank rows, and dates as dd/mm/yy or dd/mm/yyyy.
read_raw <- function(path, played = TRUE) {
  lines <- readLines(path, warn = FALSE, encoding = "latin1")
  lines <- iconv(lines, "latin1", "ASCII", sub = "")
  # Commas inside quotes are not separators; left in, they shift the odds columns.
  quoted <- grepl('"', lines, fixed = TRUE)
  lines[quoted] <- vapply(strsplit(lines[quoted], '"', fixed = TRUE), function(p) {
    inside <- seq_along(p) %% 2 == 0
    p[inside] <- gsub(",", " ", p[inside], fixed = TRUE)
    paste(p, collapse = "")
  }, "")
  cells <- strsplit(paste0(lines, ","), ",", fixed = TRUE)
  header <- trimws(cells[[1]])
  k <- which(header != "")
  m <- t(vapply(cells[-1], function(r) trimws(r[k]), character(length(k))))
  d <- as.data.frame(m, stringsAsFactors = FALSE)
  names(d) <- header[k]
  # The fixtures file has the same layout but no results yet.
  d <- d[if (played) d$FTR %in% OUTCOMES else d$HomeTeam != "", , drop = FALSE]
  d$Date <- parse_date(d$Date)
  d
}

parse_date <- function(x) {
  short <- grepl("^\\d+/\\d+/\\d{2}$", x)
  out <- as.Date(x, "%d/%m/%Y")
  out[short] <- as.Date(x[short], "%d/%m/%y")
  if (anyNA(out)) stop("Unreadable date: ", x[is.na(out)][1])
  out
}

# Missing or impossible odds become NA, never 0.
clean_odds <- function(x) {
  v <- suppressWarnings(as.numeric(x))
  v[!is.na(v) & v <= 1] <- NA
  v
}

model_path <- function(root, y, league = NULL, elo = FALSE) {
  if (is.null(league))
    return(file.path(root, if (elo) "SeasonELO" else "Season",
                     paste0(if (elo) "ELO" else "AllLeagues", season_tag(y), ".csv")))
  file.path(root, if (elo) "LeagueELO" else "League", league,
            paste0(LEAGUES$prefix[LEAGUES$folder == league], if (elo) "ELO", season_tag(y), ".csv"))
}

read_model <- function(path) {
  d <- read.csv(path, stringsAsFactors = FALSE, colClasses = c(FTR = "character"))
  d$date <- as.Date(d$date, "%d/%m/%Y")
  d
}

books_in <- function(d) BOOKMAKERS[vapply(BOOKMAKERS, function(b) all(odds_cols(b) %in% names(d)), NA)]

# ---- Features --------------------------------------------------------------
# Odds are used as implied probabilities (1/odds): the same order, so trees are
# unaffected, but a sensible scale for the network. Columns are chosen by name.
implied <- function(d, book) {
  p <- 1 / as.matrix(d[odds_cols(book)])
  colnames(p) <- OUTCOMES
  p / rowSums(p)
}

features <- function(d, books, elo = FALSE, teams = NULL) {
  x <- do.call(cbind, lapply(books, function(b) {
    p <- 1 / as.matrix(d[odds_cols(b)]); colnames(p) <- odds_cols(b); p }))
  if (elo) x <- cbind(x, as.matrix(d[c("ELOH", "ELOA")]))
  if (!is.null(teams)) {
    h <- outer(d$Home, teams, "==") + 0; colnames(h) <- paste0("home_", make.names(teams))
    a <- outer(d$Away, teams, "==") + 0; colnames(a) <- paste0("away_", make.names(teams))
    x <- cbind(x, h, a)
  }
  x
}

# ---- Splitting -------------------------------------------------------------
# Earlier matches train, later matches test. Whole match days stay together, so
# no test match is played on or before the last training day.
chrono_split <- function(date, share = 0.6) {
  cut <- sort(date)[floor(length(date) * share)]
  list(train = which(date <= cut), test = which(date > cut))
}

check_split <- function(date, s) {
  stopifnot(length(intersect(s$train, s$test)) == 0,
            length(s$train) > 0, length(s$test) > 0,
            max(date[s$train]) < min(date[s$test]))
}

# ---- Models: each returns a function(x) giving an n x 3 probability matrix --
fit_tree <- function(x, y, trials) {
  m <- C50::C5.0(as.data.frame(x), factor(y, OUTCOMES), trials = trials)   # not "trails"
  function(new) predict(m, as.data.frame(new), type = "prob")[, OUTCOMES, drop = FALSE]
}

fit_nn <- function(x, y, size = 5, decay = 0.5, seed = 123) {
  mu <- colMeans(x); s <- apply(x, 2, sd); s[is.na(s) | s == 0] <- 1  # training rows only
  z <- function(x) scale(x, mu, s)
  set.seed(seed)
  m <- nnet(z(x), class.ind(factor(y, OUTCOMES)), size = size, decay = decay,
            softmax = TRUE, maxit = 300, MaxNWts = 1e5, trace = FALSE)
  function(new) { p <- predict(m, z(new)); colnames(p) <- OUTCOMES; p }
}

MODELS <- list(
  "Tree"         = function(x, y) fit_tree(x, y, 1),
  "Boosted tree" = function(x, y) fit_tree(x, y, 100),
  "Neural net"   = function(x, y) fit_nn(x, y))

# ---- Scoring ---------------------------------------------------------------
score <- function(p, y) {
  stopifnot(nrow(p) == length(y), all(abs(rowSums(p) - 1) < 1e-4))
  o <- outer(y, OUTCOMES, "==") + 0
  cp <- cbind(p[, 1], p[, 1] + p[, 2]); co <- cbind(o[, 1], o[, 1] + o[, 2])
  c(accuracy = mean(OUTCOMES[max.col(p, "first")] == y),
    brier = mean(rowSums((p - o)^2)),
    rps = mean(rowSums((cp - co)^2) / 2))
}

# Scores every model and both baselines on exactly the same test matches.
evaluate <- function(train, test, books, elo = FALSE, use_teams = TRUE, models = MODELS) {
  teams <- if (use_teams) sort(unique(c(train$Home, train$Away, test$Home, test$Away)))
  xtr <- features(train, books, elo, teams); xte <- features(test, books, elo, teams)
  stopifnot(!anyNA(xtr), !anyNA(xte))
  freq <- as.numeric(prop.table(table(factor(train$FTR, OUTCOMES))))
  home <- matrix(freq, nrow(test), 3, byrow = TRUE)
  market <- Reduce(`+`, lapply(books, function(b) implied(test, b))) / length(books)
  row <- function(name, p, train_acc = NA)
    data.frame(model = name, n_train = nrow(train), n_test = nrow(test),
               t(score(p, test$FTR)), train_accuracy = train_acc)
  # "Always home" is scored as a pick; its probabilities are training frequencies.
  h <- row("Always home", home); h$accuracy <- mean(test$FTR == "H")
  out <- list(h, row("Bookmaker favourite", market))
  for (m in names(models)) {
    f <- models[[m]](xtr, train$FTR)
    out[[length(out) + 1]] <- row(m, f(xte), score(f(xtr), train$FTR)[["accuracy"]])
  }
  do.call(rbind, out)
}

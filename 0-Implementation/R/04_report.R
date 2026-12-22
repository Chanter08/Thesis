# Summary tables and figures. Usage: Rscript R/04_report.R [results folder]
args <- commandArgs(TRUE); out <- if (length(args)) args[1] else "Results"
r <- read.csv(file.path(out, "results.csv"), stringsAsFactors = FALSE)
ORDER <- c("Bookmaker favourite", "Always home", "Tree", "Boosted tree", "Neural net")

# Averages weight every test match equally; se is for the pooled accuracy.
pool <- function(d, by) {
  g <- split(d, d[by], drop = TRUE)
  o <- do.call(rbind, lapply(g, function(x) {
    w <- x$n_test / sum(x$n_test); acc <- sum(w * x$accuracy)
    cbind(x[1, by, drop = FALSE], tests = nrow(x), matches = sum(x$n_test), accuracy = acc,
          se = sqrt(acc * (1 - acc) / sum(x$n_test)), brier = sum(w * x$brier), rps = sum(w * x$rps),
          train_accuracy = sum(w * x$train_accuracy))
  }))
  o[do.call(order, c(unname(o[setdiff(by, "model")]), list(match(o$model, ORDER)))), ]
}
save <- function(d, name) {
  n <- vapply(d, is.numeric, NA); d[n] <- lapply(d[n], round, 4)
  write.csv(d, file.path(out, name), row.names = FALSE)
  cat("\n==", name, "\n"); print(d, row.names = FALSE)
}
# Elo is judged only on tests that were run both with and without it.
r$both <- ave(r$elo, r$design, r$season, r$league, r$bookmaker, r$model, FUN = length) == 2
lg <- r[r$league != "All", ]
w <- lg[lg$design == "within", ]; f <- lg[lg$design == "forward", ]
save(pool(r[r$both & r$bookmaker %in% c("All", "Market"), ] |> transform(scope = ifelse(design == "forward", "forward", ifelse(league == "All", "within, leagues pooled", "within, per league"))),
          c("scope", "elo", "model")), "summary.csv")
save(pool(f[!f$elo, ], c("league", "model")), "by_league.csv")
save(pool(f[!f$elo, ], c("season", "model")), "by_season.csv")
save(pool(w[!w$elo & w$bookmaker != "All", ], c("bookmaker", "model")), "by_bookmaker.csv")
# Bookmakers cover different seasons, so compare each with Bet365 on shared matches only.
bf <- w[!w$elo & w$model == "Bookmaker favourite", ]
b365 <- bf[bf$bookmaker == "B365", ]
m <- merge(bf, b365, by = c("season", "league", "n_test"), suffixes = c("", "_b365"))
m <- m[!m$bookmaker %in% c("All", "B365"), ]
save(do.call(rbind, lapply(split(m, m$bookmaker), function(x) data.frame(bookmaker = x$bookmaker[1],
  matches = sum(x$n_test), accuracy = weighted.mean(x$accuracy, x$n_test), b365_accuracy = weighted.mean(x$accuracy_b365, x$n_test),
  rps = weighted.mean(x$rps, x$n_test), b365_rps = weighted.mean(x$rps_b365, x$n_test)))), "bookmakers_vs_b365.csv")
# Has the favourite become more reliable over the years?
s <- pool(f[!f$elo & f$model == "Bookmaker favourite", ], c("season", "model")); s$t <- seq_len(nrow(s))
for (v in c("accuracy", "rps")) { k <- summary(lm(s[[v]] ~ s$t))$coefficients[2, ]
  cat(sprintf("\nTrend in favourite %s per season: %.5f (se %.5f, p = %.3f)\n", v, k[1], k[2], k[4])) }

INK <- "#191919"; MUTED <- "#666666"; GRID <- "#e7e7e7"
COL <- c("Bookmaker favourite" = "#257de0", "Neural net" = "#f47230", "Boosted tree" = "#00b894", "Always home" = "#8c8c8c")
PCH <- c(16, 17, 15, 18)
fig <- function(name, h, code) { png(file.path(out, name), 1800, h, res = 200); par(family = "sans", col.axis = MUTED, col.lab = MUTED, fg = MUTED, las = 1); code; dev.off() }

fig("accuracy_by_season.png", 1050, {
  s <- pool(f[!f$elo, ], c("season", "model")); ss <- sort(unique(s$season))
  ss <- ss[order(as.integer(substr(ss, 1, 2)))]
  par(mar = c(4, 4, 5, 1))
  plot(NA, xlim = c(1, length(ss)), ylim = c(35, 60), axes = FALSE, xlab = "Season tested", ylab = "Correct results (%)")
  abline(h = seq(35, 60, 5), col = GRID); axis(2, seq(35, 60, 5), lwd = 0); axis(1, seq_along(ss), ss, lwd = 0, cex.axis = .7, las = 2)
  for (i in seq_along(COL)) { d <- s[s$model == names(COL)[i], ]; d <- d[match(ss, d$season), ]
    lines(seq_along(ss), 100 * d$accuracy, col = COL[i], lwd = 2, type = "o", pch = PCH[i]) }
  legend("top", names(COL), col = COL, pch = PCH, lwd = 2, horiz = TRUE, bty = "n", text.col = INK, inset = c(0, -.13), xpd = TRUE, cex = .85)
  title("Overall, no model beats backing the favourite", adj = 0, line = 3.4, col.main = INK)
})
fig("accuracy_by_league.png", 900, {
  s <- pool(f[!f$elo, ], c("league", "model")); fav <- s[s$model == "Bookmaker favourite", ]
  ls <- fav$league[order(fav$accuracy)]
  par(mar = c(4, 6, 5, 1))
  plot(NA, xlim = c(40, 58), ylim = c(.6, length(ls) + .4), axes = FALSE, xlab = "Correct results (%)", ylab = "")
  abline(v = seq(40, 58, 2), col = GRID); axis(1, seq(40, 58, 2), lwd = 0); axis(2, seq_along(ls), ls, lwd = 0, col.axis = INK)
  off <- c(.24, .08, -.08, -.24)
  for (i in seq_along(COL)) { d <- s[s$model == names(COL)[i], ]; y <- match(d$league, ls) + off[i]
    segments(100 * (d$accuracy - 1.96 * d$se), y, 100 * (d$accuracy + 1.96 * d$se), y, col = COL[i], lwd = 2)
    points(100 * d$accuracy, y, col = COL[i], pch = PCH[i], cex = 1.2) }
  legend("top", names(COL), col = COL, pch = PCH, horiz = TRUE, bty = "n", text.col = INK, inset = c(0, -.17), xpd = TRUE, cex = .85)
  title("Accuracy by league, with 95% intervals", adj = 0, line = 3.4, col.main = INK)
})

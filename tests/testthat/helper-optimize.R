# A dataset shaped like the GPSS November case: ten target variables, and a
# sample far enough from the population that the plain rake has a design
# effect around 4, so exact raking cannot meet max_deff = 2.
make_hard_fixture <- function(n = 1918, shift = -1.6, seed = 20261116) {
  set.seed(seed)
  z <- rnorm(n)
  nlev <- c(2, 3, 4, 5, 3, 4, 2, 5, 3, 4)
  df <- data.frame(row.names = seq_len(n))
  targets <- list()
  for (j in seq_along(nlev)) {
    k <- nlev[j]
    slope <- seq(-1.2, 1.2, length.out = k) * (0.6 + 0.08 * j)
    eta <- outer(z, slope) + matrix(rnorm(n * k, sd = 0.3), n)
    p <- exp(eta) / rowSums(exp(eta))
    x <- apply(p, 1, function(pr) sample.int(k, 1, prob = pr))
    lv <- paste0("L", seq_len(k))
    df[[paste0("v", j)]] <- factor(lv[x], levels = lv)
    zp <- rnorm(20000, mean = shift)
    etap <- outer(zp, slope)
    pp <- colMeans(exp(etap) / rowSums(exp(etap)))
    targets[[paste0("v", j)]] <- stats::setNames(round(pp / sum(pp) * 100, 4), lv)
  }
  df$initial_weight <- exp(rnorm(n, sd = 0.35))
  list(data = df, targets = targets)
}

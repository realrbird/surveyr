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

# A dataset shaped like the GPSS ABS Experiment 1 case: overlapping target
# variables (an education margin and an age-by-education margin, an age
# margin and a region-by-age margin), each rounded separately to one decimal
# place, as published targets are, so the redundant margins agree only to
# rounding. survey::rake() handles this; the calibration model matrix is
# rank-deficient and survey::calibrate() does not converge on it.
make_redundant_fixture <- function(n = 1968, seed = 11, digits = 1, wsd = 0.75) {
  set.seed(seed)
  z <- rnorm(n)
  age <- cut(z + rnorm(n, sd = 0.8), c(-Inf, -0.3, 0.6, Inf),
             labels = c("18-34", "35-54", "55+"))
  edu <- cut(z + rnorm(n, sd = 0.8), c(-Inf, -0.6, 0.5, Inf),
             labels = c("HS", "Some", "BA"))
  sex <- factor(sample(c("F", "M"), n, TRUE))
  reg <- factor(sample(c("NE", "MW", "S", "W"), n, TRUE, prob = c(.25, .25, .3, .2)))
  df <- data.frame(age, edu, sex, reg)
  df$age_edu <- interaction(df$age, df$edu, sep = ":")
  df$reg_age <- interaction(df$reg, df$age, sep = ":")
  df$initial_weight <- exp(rnorm(n, sd = wsd))
  pa <- c(.30, .33, .37)
  pe <- c(.38, .30, .32)
  pr <- c(.17, .21, .38, .24)
  j <- outer(pa, pe) * matrix(c(1.3, 1, .7, 1, 1, 1, .8, 1, 1.2), 3, byrow = TRUE)
  j <- j / sum(j)
  pe <- colSums(j)
  pa <- rowSums(j)
  jr <- outer(pr, pa)
  r <- function(p) round(p * 100, digits)
  targets <- list(
    edu = stats::setNames(r(pe), levels(df$edu)),
    age = stats::setNames(r(pa), levels(df$age)),
    sex = c(F = 51.3, M = 48.7),
    reg_age = stats::setNames(r(as.vector(jr)), levels(df$reg_age)),
    age_edu = stats::setNames(r(as.vector(j)), levels(df$age_edu))
  )
  list(data = df, targets = targets)
}

# Sparse but nonempty categories: a handful of cases stand for a large share
# of the population, so exact raking needs very large weights.
make_sparse_fixture <- function(n = 900, seed = 3) {
  set.seed(seed)
  df <- data.frame(
    reg = factor(sample(c("A", "B", "C", "D"), n, TRUE, prob = c(.45, .35, .193, .007)),
                 levels = c("A", "B", "C", "D")),
    age = factor(sample(c("Y", "M", "O"), n, TRUE, prob = c(.06, .34, .6)),
                 levels = c("Y", "M", "O")),
    edu = factor(sample(c("L", "H"), n, TRUE, prob = c(.3, .7)), levels = c("L", "H"))
  )
  df$initial_weight <- 1
  targets <- list(
    reg = c(A = 30, B = 30, C = 32, D = 8),
    age = c(Y = 28, M = 35, O = 37),
    edu = c(L = 60, H = 40)
  )
  list(data = df, targets = targets)
}

# make_fast_raker() replacements for simulating failures of the accelerated
# engine. `fail_after` successful rakes are allowed before every later call
# fails.
failing_fast_raker <- function(fail_after = 0L) {
  real <- surveyr:::make_fast_raker
  calls <- 0L
  function(data, targets, maxit, epsilon) {
    f <- real(data, targets, maxit, epsilon)
    problem <- NULL
    function(bw) {
      calls <<- calls + 1L
      if (calls > fail_after) {
        problem <<- "simulated failure"
        return(NULL)
      }
      f(bw)
    }
  }
}

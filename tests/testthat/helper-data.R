# Deterministic synthetic datasets & helpers shared across tests

with_null_device <- function(expr) {
  grDevices::pdf(file = NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  force(expr)
}

make_normal_data <- function(n = 360L, seed = 101L) {
  set.seed(seed)
  age   <- stats::runif(n, 5, 15)
  mu    <- 20 + 4 * age - 0.12 * age^2
  sigma <- exp(1.2 + 0.05 * (age - 10))
  raw   <- stats::rnorm(n, mean = mu, sd = sigma)
  data.frame(age = age, raw = raw)
}

make_shash_data <- function(n = 420L, seed = 202L) {
  set.seed(seed)
  age     <- stats::runif(n, 4, 14)
  mu      <- 30 + 5 * age - 0.15 * age^2
  sigma   <- 5 + 0.4 * age
  epsilon <- -0.4 + 0.08 * (age - 9)
  delta   <- 1.0
  raw     <- rshash(n, mu = mu, sigma = sigma, epsilon = epsilon, delta = delta)
  data.frame(age = age, raw = raw)
}

make_bb_data <- function(n = 360L, max_items = 25L, seed = 303L) {
  set.seed(seed)
  age <- rep_len(seq(6, 11, by = 1), length.out = n)
  a_std <- (age - mean(age)) / stats::sd(age)
  alpha <- exp(1.2 + 0.45 * a_std)
  beta  <- exp(1.3 - 0.40 * a_std)
  p     <- stats::rbeta(n, shape1 = alpha, shape2 = beta)
  raw   <- stats::rbinom(n, size = max_items, prob = p)
  data.frame(age = age, raw = raw)
}

make_cmp_data <- function(n = 360L, max_score = 60L, seed = 404L) {
  set.seed(seed)
  age <- stats::runif(n, 7, 11)
  a_std <- (age - mean(age)) / stats::sd(age)
  mu  <- exp(2.8 + 0.35 * a_std)
  nu  <- exp(0.4) # under-dispersed (speeded task)
  raw <- rcmp(n, mu = mu, nu = nu, max_score = max_score)
  data.frame(age = age, count = raw)
}

make_skewed_continuous_data <- function(n = 480L, seed = 505L) {
  set.seed(seed)
  group <- rep(c(1, 2, 3, 4), each = n / 4L)
  z     <- stats::rnorm(n)
  # Strongly right-skewed positive raw score (mode clearly below median)
  raw   <- 3 * group + exp(1.6 + 0.55 * z)
  data.frame(group = group, raw = raw)
}

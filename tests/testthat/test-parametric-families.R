test_that("SHASH distribution functions satisfy density/CDF/quantile identities", {
  x <- seq(-3, 5, length.out = 25)
  p <- pshash(x, mu = 1, sigma = 2, epsilon = 0.5, delta = 1.2)
  expect_true(all(diff(p) > 0))
  expect_equal(qshash(p, mu = 1, sigma = 2, epsilon = 0.5, delta = 1.2), x, tolerance = 1e-8)

  # Reduces to Normal when epsilon = 0, delta = 1
  expect_equal(dshash(x, mu = 2, sigma = 3, epsilon = 0, delta = 1),
               stats::dnorm(x, mean = 2, sd = 3), tolerance = 1e-12)
  expect_equal(pshash(x, mu = 2, sigma = 3, epsilon = 0, delta = 1),
               stats::pnorm(x, mean = 2, sd = 3), tolerance = 1e-12)
  expect_equal(qshash(c(0.1, 0.5, 0.9), mu = 2, sigma = 3, epsilon = 0, delta = 1),
               stats::qnorm(c(0.1, 0.5, 0.9), mean = 2, sd = 3), tolerance = 1e-12)
})

test_that("CMP distribution functions satisfy PMF/CDF/quantile and Poisson identities", {
  xs <- 0:30
  # Reduces to Poisson when nu = 1
  expect_equal(dcmp(xs, mu = 8, nu = 1), stats::dpois(xs, lambda = 8), tolerance = 1e-10)
  expect_equal(pcmp(xs, mu = 8, nu = 1), stats::ppois(xs, lambda = 8), tolerance = 1e-10)
  expect_equal(qcmp(c(0.1, 0.5, 0.9), mu = 8, nu = 1),
               stats::qpois(c(0.1, 0.5, 0.9), lambda = 8))

  # Right-truncated PMF sums to 1 on 0:max_score and is 0 above max_score
  pmf_trunc <- dcmp(0:15, mu = 10, nu = 1.3, max_score = 15)
  expect_equal(sum(pmf_trunc), 1, tolerance = 1e-10)
  expect_equal(dcmp(16, mu = 10, nu = 1.3, max_score = 15), 0)
  expect_equal(pcmp(15, mu = 10, nu = 1.3, max_score = 15), 1, tolerance = 1e-10)
})

test_that("descend = TRUE inverts percentiles symmetrically across all parametric families", {
  # Beta-binomial (mode 2)
  d_bb <- make_bb_data(n = 300L, max_items = 25L)
  m_bb_asc  <- cnorm(raw ~ age, data = d_bb, family = "betabinomial", n = 25,
                     alpha = 2, beta = 2, plot = FALSE)
  m_bb_desc <- cnorm(raw ~ age, data = d_bb, family = "betabinomial", n = 25,
                     alpha = 2, beta = 2, descend = TRUE, plot = FALSE)
  p_asc  <- predict(m_bb_asc,  age = c(7, 9), score = c(10, 18), type = "percentile")
  p_desc <- predict(m_bb_desc, age = c(7, 9), score = c(10, 18), type = "percentile")
  expect_equal(p_asc + p_desc, c(100, 100), tolerance = 1e-6)

  # Normal
  d_norm <- make_normal_data(n = 300L)
  m_n_asc  <- cnorm(raw ~ age, data = d_norm, family = "normal",
                    mu_degree = 2, sigma_degree = 1, plot = FALSE)
  m_n_desc <- cnorm(raw ~ age, data = d_norm, family = "normal",
                    mu_degree = 2, sigma_degree = 1, descend = TRUE, plot = FALSE)
  expect_equal(
    predict(m_n_asc,  age = 10, score = 45, type = "z"),
    -predict(m_n_desc, age = 10, score = 45, type = "z"),
    tolerance = 1e-6
  )

  # SHASH
  d_sh <- make_shash_data(n = 300L)
  m_sh_asc  <- cnorm(raw ~ age, data = d_sh, family = "shash",
                     mu_degree = 2, sigma_degree = 1, epsilon_degree = 1,
                     delta_degree = NULL, plot = FALSE)
  m_sh_desc <- cnorm(raw ~ age, data = d_sh, family = "shash",
                     mu_degree = 2, sigma_degree = 1, epsilon_degree = 1,
                     delta_degree = NULL, descend = TRUE, plot = FALSE)
  expect_equal(
    predict(m_sh_asc,  age = c(6, 10), score = c(50, 70), type = "percentile") +
      predict(m_sh_desc, age = c(6, 10), score = c(50, 70), type = "percentile"),
    c(100, 100),
    tolerance = 1e-5
  )

  # CMP
  d_cmp <- make_cmp_data(n = 240L, max_score = 60L)
  m_c_asc  <- cnorm(count ~ age, data = d_cmp, family = "cmp", max_score = 60,
                    mu_degree = 2, nu_degree = 0, plot = FALSE)
  m_c_desc <- cnorm(count ~ age, data = d_cmp, family = "cmp", max_score = 60,
                    mu_degree = 2, nu_degree = 0, descend = TRUE, plot = FALSE)
  expect_equal(
    predict(m_c_asc,  age = c(8, 10), score = c(15, 25), type = "percentile") +
      predict(m_c_desc, age = c(8, 10), score = c(15, 25), type = "percentile"),
    c(100, 100),
    tolerance = 1e-6
  )
})

test_that("all norm scale specifications work consistently across parametric models", {
  d <- make_normal_data(n = 240L)
  m_T   <- cnorm(raw ~ age, data = d, family = "normal", scale = "T",  mu_degree = 2, sigma_degree = 1, plot = FALSE)
  m_IQ  <- cnorm(raw ~ age, data = d, family = "normal", scale = "IQ", mu_degree = 2, sigma_degree = 1, plot = FALSE)
  m_z   <- cnorm(raw ~ age, data = d, family = "normal", scale = "z",  mu_degree = 2, sigma_degree = 1, plot = FALSE)
  m_w   <- cnorm(raw ~ age, data = d, family = "normal", scale = c(10, 3), mu_degree = 2, sigma_degree = 1, plot = FALSE)
  m_pct <- cnorm(raw ~ age, data = d, family = "normal", scale = "percentile", mu_degree = 2, sigma_degree = 1, plot = FALSE)

  z_val <- predict(m_z, age = 10, score = 50)
  expect_equal(predict(m_T,  age = 10, score = 50), 50  + 10 * z_val, tolerance = 1e-6)
  expect_equal(predict(m_IQ, age = 10, score = 50), 100 + 15 * z_val, tolerance = 1e-6)
  expect_equal(predict(m_w,  age = 10, score = 50), 10  +  3 * z_val, tolerance = 1e-6)
  expect_equal(predict(m_pct, age = 10, score = 50), stats::pnorm(z_val) * 100, tolerance = 1e-6)
})

test_that("Bug 1.4: parametric fits and autoselect are invariant to constant weight scaling", {
  # Normal
  d_n <- make_normal_data(n = 240L)
  w_var <- stats::runif(nrow(d_n), 0.5, 3.0)

  m_unw <- cnorm.normal(d_n$age, d_n$raw, mu_degree = 2, sigma_degree = 1, plot = FALSE)
  m_c20 <- cnorm.normal(d_n$age, d_n$raw, weights = rep(20, nrow(d_n)),
                        mu_degree = 2, sigma_degree = 1, plot = FALSE)
  expect_equal(coef(m_unw), coef(m_c20), tolerance = 1e-5)
  expect_equal(as.numeric(logLik(m_unw)), as.numeric(logLik(m_c20)), tolerance = 1e-4)
  expect_equal(BIC(m_unw), BIC(m_c20), tolerance = 1e-4)
  expect_equal(vcov(m_unw), vcov(m_c20), tolerance = 1e-4)

  m_w1  <- cnorm.normal(d_n$age, d_n$raw, weights = w_var, mu_degree = 2, sigma_degree = 1, plot = FALSE)
  m_w10 <- cnorm.normal(d_n$age, d_n$raw, weights = 10 * w_var, mu_degree = 2, sigma_degree = 1, plot = FALSE)
  expect_equal(as.numeric(logLik(m_w1)), as.numeric(logLik(m_w10)), tolerance = 1e-4)
  expect_equal(vcov(m_w1), vcov(m_w10), tolerance = 1e-4)

  # autoselect.normal makes the exact same choice with constant weight 20
  a_unw <- autoselect.normal(d_n$age, d_n$raw, min_mu = 1, max_mu = 3,
                             min_sigma = 0, max_sigma = 2,
                             parallel = FALSE, verbose = FALSE, plot = FALSE)
  a_c20 <- autoselect.normal(d_n$age, d_n$raw, weights = rep(20, nrow(d_n)),
                             min_mu = 1, max_mu = 3, min_sigma = 0, max_sigma = 2,
                             parallel = FALSE, verbose = FALSE, plot = FALSE)
  expect_equal(a_unw$mu_degree, a_c20$mu_degree)
  expect_equal(a_unw$sigma_degree, a_c20$sigma_degree)
  expect_equal(BIC(a_unw), BIC(a_c20), tolerance = 1e-3)

  # Beta-binomial (mode 2)
  d_bb <- make_bb_data(n = 240L, max_items = 25L)
  mb_1  <- cnorm.betabinomial(d_bb$age, d_bb$raw, n = 25, alpha = 2, beta = 2, plot = FALSE)
  mb_20 <- cnorm.betabinomial(d_bb$age, d_bb$raw, n = 25, weights = rep(20, nrow(d_bb)),
                              alpha = 2, beta = 2, plot = FALSE)
  expect_equal(as.numeric(logLik(mb_1)), as.numeric(logLik(mb_20)), tolerance = 1e-4)
  expect_equal(BIC(mb_1), BIC(mb_20), tolerance = 1e-4)

  # SHASH
  d_sh <- make_shash_data(n = 240L)
  ms_1  <- cnorm.shash(d_sh$age, d_sh$raw, mu_degree = 2, sigma_degree = 1,
                       epsilon_degree = 1, delta_degree = NULL, plot = FALSE)
  ms_20 <- cnorm.shash(d_sh$age, d_sh$raw, weights = rep(20, nrow(d_sh)),
                       mu_degree = 2, sigma_degree = 1, epsilon_degree = 1,
                       delta_degree = NULL, plot = FALSE)
  expect_equal(as.numeric(logLik(ms_1)), as.numeric(logLik(ms_20)), tolerance = 1e-3)
  expect_equal(BIC(ms_1), BIC(ms_20), tolerance = 1e-3)

  # CMP
  d_c <- make_cmp_data(n = 200L, max_score = 60L)
  mc_1  <- cnorm.cmp(d_c$age, d_c$count, max_score = 60, mu_degree = 2, nu_degree = 0, plot = FALSE)
  mc_20 <- cnorm.cmp(d_c$age, d_c$count, weights = rep(20, nrow(d_c)),
                     max_score = 60, mu_degree = 2, nu_degree = 0, plot = FALSE)
  expect_equal(as.numeric(logLik(mc_1)), as.numeric(logLik(mc_20)), tolerance = 1e-3)
  expect_equal(BIC(mc_1), BIC(mc_20), tolerance = 1e-3)
})

test_that("Bug 1.5: cnorm.cmp() checks weight length before filtering & betabinomial infers n after filtering", {
  d_c <- make_cmp_data(n = 150L, max_score = 60L)

  # Longer or shorter weights vector must error (not pad with NA or recycle)
  expect_error(
    cnorm.cmp(d_c$age, d_c$count, weights = rep(1, nrow(d_c) + 10L),
              max_score = 60, mu_degree = 1, nu_degree = NULL, plot = FALSE),
    "Length of 'weights'"
  )
  expect_error(
    cnorm.cmp(d_c$age, d_c$count, weights = rep(1, nrow(d_c) - 10L),
              max_score = 60, mu_degree = 1, nu_degree = NULL, plot = FALSE),
    "Length of 'weights'"
  )

  # Beta-binomial: zero-weighted outlier or Inf score must NOT corrupt inferred n
  d_bb <- make_bb_data(n = 180L, max_items = 20L)
  age_ext   <- c(d_bb$age, 8, 9)
  score_ext <- c(d_bb$raw, 99, Inf)
  w_ext     <- c(rep(1, nrow(d_bb)), 0, 1)

  expect_warning(
    m_bb <- suppressMessages(
      cnorm.betabinomial(age_ext, score_ext, n = NULL, weights = w_ext,
                         alpha = 2, beta = 2, plot = FALSE)
    ),
    "non-positive"
  )
  expect_equal(attr(m_bb$result, "max"), max(d_bb$raw))

  expect_warning(
    m_bb_auto <- suppressMessages(
      autoselect.betabinomial(age_ext, score_ext, n = NULL, weights = w_ext,
                              min_alpha = 1, max_alpha = 2, min_beta = 1, max_beta = 2,
                              parallel = FALSE, verbose = FALSE, plot = FALSE)
    ),
    "non-positive"
  )
  expect_equal(attr(m_bb_auto$result, "max"), max(d_bb$raw))
})

test_that("autoselect.*() runs cleanly and attaches $selection metadata for all parametric families", {
  d_bb   <- make_bb_data(n = 240L, max_items = 25L)
  d_norm <- make_normal_data(n = 240L)
  d_sh   <- make_shash_data(n = 240L)
  d_cmp  <- make_cmp_data(n = 200L, max_score = 60L)

  a_bb <- autoselect.betabinomial(d_bb$age, d_bb$raw, n = 25,
                                  min_alpha = 1, max_alpha = 2, min_beta = 1, max_beta = 2,
                                  parallel = FALSE, verbose = FALSE, plot = FALSE)
  expect_true(is.data.frame(a_bb$selection$evaluated))
  expect_equal(nrow(a_bb$selection$evaluated), 4L)

  a_norm <- autoselect.normal(d_norm$age, d_norm$raw,
                              min_mu = 1, max_mu = 2, min_sigma = 0, max_sigma = 1,
                              parallel = FALSE, verbose = FALSE, plot = FALSE)
  expect_equal(nrow(a_norm$selection$evaluated), 4L)

  a_sh <- autoselect.shash(d_sh$age, d_sh$raw,
                           min_mu = 1, max_mu = 2, min_sigma = 1, max_sigma = 1,
                           min_epsilon = 1, max_epsilon = 1, min_delta = -1, max_delta = 0,
                           parallel = FALSE, verbose = FALSE, plot = FALSE)
  expect_equal(nrow(a_sh$selection$evaluated), 4L)

  a_cmp <- autoselect.cmp(d_cmp$age, d_cmp$count, max_score = 60,
                          min_mu = 1, max_mu = 2, min_nu = -1, max_nu = 0,
                          parallel = FALSE, verbose = FALSE, plot = FALSE)
  expect_equal(nrow(a_cmp$selection$evaluated), 4L)
})

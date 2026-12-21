test_that("full S3 parity holds across all 6 model classes", {
  d_bb   <- make_bb_data(n = 240L, max_items = 25L)
  d_norm <- make_normal_data(n = 240L)
  d_sh   <- make_shash_data(n = 240L)
  d_cmp  <- make_cmp_data(n = 200L, max_score = 60L)

  models <- list(
    poly = cnorm(raw ~ group, data = elfe, plot = FALSE),
    bb1  = cnorm.betabinomial(d_bb$age, d_bb$raw, n = 25, mode = 1,
                              alpha = 2, beta = 1, plot = FALSE),
    bb2  = cnorm(raw ~ age, data = d_bb, family = "betabinomial", n = 25,
                 alpha = 2, beta = 2, plot = FALSE),
    norm = cnorm(raw ~ age, data = d_norm, family = "normal",
                 mu_degree = 2, sigma_degree = 1, plot = FALSE),
    sh   = cnorm(raw ~ age, data = d_sh, family = "shash",
                 mu_degree = 2, sigma_degree = 1, epsilon_degree = 1,
                 delta_degree = NULL, plot = FALSE),
    cmp  = cnorm(count ~ age, data = d_cmp, family = "cmp", max_score = 60,
                 mu_degree = 2, nu_degree = 0, plot = FALSE)
  )

  for (nm in names(models)) {
    m <- models[[nm]]
    expect_s3_class(m, "cnormFit")

    cf <- coef(m)
    expect_true(is.numeric(cf) && !is.null(names(cf)))

    V <- vcov(m)
    expect_true(is.matrix(V) && nrow(V) == length(cf) && ncol(V) == length(cf))

    ll <- logLik(m)
    expect_s3_class(ll, "logLik")
    expect_true(is.finite(AIC(m)) && is.finite(BIC(m)))
    expect_true(is.integer(nobs(m)) && nobs(m) > 0L)

    # Zero-arg predict, fitted, residuals
    pr <- predict(m)
    ft <- fitted(m)
    rs <- residuals(m)
    expect_length(pr, nobs(m))
    expect_length(ft, nobs(m))
    expect_length(rs, nobs(m))

    # print, summary, diagnostics
    expect_no_error(utils::capture.output(print(m)))
    expect_no_error(utils::capture.output(summary(m)))
    dg <- diagnostics(m)
    expect_type(dg, "list")

    # normTable accepts both (age, model) and (model, age)
    a_test <- if (nm == "poly") 3 else 8
    nt1 <- normTable(a_test, m, CI = 0.9, reliability = 0.9)
    nt2 <- normTable(m, a_test, CI = 0.9, reliability = 0.9)
    expect_equal(nt1, nt2)

    # predictMoments returns 6-column data.frame
    pm <- predictMoments(m, age = if (nm == "poly") c(2.5, 4.0) else c(7.5, 10.0))
    expect_s3_class(pm, "data.frame")
    expect_equal(names(pm), c("age", "mean", "sd", "variance", "skewness", "kurtosis"))
    expect_true(all(is.finite(pm$mean) & pm$sd >= 0))
  }
})

test_that("Bug 1.7: predict() handles range = NULL as Inf and rejects invalid range across all parametric families", {
  d_bb   <- make_bb_data(n = 200L, max_items = 25L)
  d_norm <- make_normal_data(n = 200L)
  d_sh   <- make_shash_data(n = 200L)
  d_cmp  <- make_cmp_data(n = 200L, max_score = 60L)

  m_bb1  <- cnorm.betabinomial(d_bb$age, d_bb$raw, n = 25, mode = 1, alpha = 2, beta = 1, plot = FALSE)
  m_bb2  <- cnorm.betabinomial(d_bb$age, d_bb$raw, n = 25, mode = 2, alpha = 2, beta = 1, plot = FALSE)
  m_norm <- cnorm.normal(d_norm$age, d_norm$raw, mu_degree = 2, sigma_degree = 1, plot = FALSE)
  m_sh   <- cnorm.shash(d_sh$age, d_sh$raw, mu_degree = 2, sigma_degree = 1,
                        epsilon_degree = 1, delta_degree = NULL, plot = FALSE)
  m_cmp  <- cnorm.cmp(d_cmp$age, d_cmp$count, max_score = 60, mu_degree = 2, nu_degree = 0, plot = FALSE)

  cases <- list(
    list(m = m_bb1,  a = c(7, 9), s = c(5, 22)),
    list(m = m_bb2,  a = c(7, 9), s = c(5, 22)),
    list(m = m_norm, a = c(7, 12), s = c(10, 90)),
    list(m = m_sh,   a = c(6, 12), s = c(20, 110)),
    list(m = m_cmp,  a = c(8, 10), s = c(5, 50))
  )

  for (cs in cases) {
    p_null <- predict(cs$m, age = cs$a, score = cs$s, range = NULL)
    p_inf  <- predict(cs$m, age = cs$a, score = cs$s, range = Inf)
    expect_length(p_null, 2L)
    expect_equal(p_null, p_inf)

    expect_error(predict(cs$m, age = cs$a, score = cs$s, range = -1), "range")
    expect_error(predict(cs$m, age = cs$a, score = cs$s, range = NA), "range")
  }
})

test_that("Bug 2.6: fitted(m) + residuals(m, type = 'response') equals observed score for all 6 classes", {
  d_bb   <- make_bb_data(n = 200L, max_items = 25L)
  d_norm <- make_normal_data(n = 200L)
  d_sh   <- make_shash_data(n = 240L)
  d_cmp  <- make_cmp_data(n = 200L, max_score = 60L)

  m_poly <- cnorm(raw ~ group, data = elfe, plot = FALSE)
  m_bb1  <- cnorm.betabinomial(d_bb$age, d_bb$raw, n = 25, mode = 1, alpha = 2, beta = 1, plot = FALSE)
  m_bb2  <- cnorm.betabinomial(d_bb$age, d_bb$raw, n = 25, mode = 2, alpha = 2, beta = 1, plot = FALSE)
  m_norm <- cnorm.normal(d_norm$age, d_norm$raw, mu_degree = 2, sigma_degree = 1, plot = FALSE)
  m_sh   <- cnorm.shash(d_sh$age, d_sh$raw, mu_degree = 2, sigma_degree = 1,
                        epsilon_degree = 1, delta_degree = NULL, plot = FALSE)
  m_cmp  <- cnorm.cmp(d_cmp$age, d_cmp$count, max_score = 60, mu_degree = 2, nu_degree = 0, plot = FALSE)

  expect_equal(fitted(m_poly) + residuals(m_poly, type = "response"), m_poly$data$raw, tolerance = 1e-8)
  expect_equal(fitted(m_bb1)  + residuals(m_bb1,  type = "response"), m_bb1$data$score, tolerance = 1e-8)
  expect_equal(fitted(m_bb2)  + residuals(m_bb2,  type = "response"), m_bb2$data$score, tolerance = 1e-8)
  expect_equal(fitted(m_norm) + residuals(m_norm, type = "response"), m_norm$data$score, tolerance = 1e-8)
  expect_equal(fitted(m_sh)   + residuals(m_sh,   type = "response"), m_sh$data$score, tolerance = 1e-8)
  expect_equal(fitted(m_cmp)  + residuals(m_cmp,  type = "response"), m_cmp$data$score, tolerance = 1e-6)
})

test_that("Bug 2.5: zero-arg predict(m) matches predict(m, newdata = d) for continuous-age cnorm(raw ~ age)", {
  d_cont <- make_normal_data(n = 360L, seed = 88L)
  m_poly <- cnorm(raw ~ age, data = d_cont, plot = FALSE)

  expect_equal(predict(m_poly), predict(m_poly, newdata = d_cont), tolerance = 1e-10)
})

test_that("Bug 2.8: randomized quantile residuals preserve .Random.seed and CMP guards negative scores", {
  d_bb  <- make_bb_data(n = 180L, max_items = 25L)
  d_cmp <- make_cmp_data(n = 180L, max_score = 60L)
  m_bb  <- cnorm.betabinomial(d_bb$age, d_bb$raw, n = 25, alpha = 2, beta = 1, plot = FALSE)
  m_cmp <- cnorm.cmp(d_cmp$age, d_cmp$count, max_score = 60, mu_degree = 2, nu_degree = 0, plot = FALSE)

  set.seed(1234L)
  seed_before <- .GlobalEnv$.Random.seed
  r_bb1 <- residuals(m_bb, type = "quantile", seed = 42L)
  expect_identical(.GlobalEnv$.Random.seed, seed_before)
  r_bb2 <- residuals(m_bb, type = "quantile", seed = 42L)
  expect_equal(r_bb1, r_bb2)

  r_cmp1 <- residuals(m_cmp, type = "quantile", seed = 42L)
  expect_identical(.GlobalEnv$.Random.seed, seed_before)
  r_cmp2 <- residuals(m_cmp, type = "quantile", seed = 42L)
  expect_equal(r_cmp1, r_cmp2)

  # Negative score in residuals.cnormCMP warns and returns NA
  expect_warning(
    r_neg <- residuals(m_cmp, age = c(8, 9), score = c(-2, 15), type = "z"),
    "negative"
  )
  expect_true(is.na(r_neg[1L]) && is.finite(r_neg[2L]))
})

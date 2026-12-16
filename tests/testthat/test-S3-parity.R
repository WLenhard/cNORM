test_that("All 6 model families support unified S3 generics (coef, vcov, logLik, nobs, AIC, BIC, fitted, residuals, predict)", {
  set.seed(2026)
  df_e <- elfe[sample(nrow(elfe), 350), ]
  df_s <- speed[sample(nrow(speed), 300), ]

  m_poly <- cnorm(raw ~ group, data = df_e, plot = FALSE)
  m_bb1  <- cnorm(raw ~ group, data = df_e, family = "betabinomial",
                  n = 28, mode = 1, alpha = 2, beta = 2, plot = FALSE)
  m_bb2  <- cnorm(raw ~ group, data = df_e, family = "betabinomial",
                  n = 28, mode = 2, alpha = 2, beta = 2, plot = FALSE)
  m_norm <- cnorm(raw ~ group, data = df_e, family = "normal",
                  mu_degree = 2, sigma_degree = 1, plot = FALSE)
  m_sh   <- cnorm(raw ~ group, data = df_e, family = "shash",
                  mu_degree = 2, sigma_degree = 1, epsilon_degree = 1,
                  delta_degree = NULL, delta = 1, plot = FALSE)
  m_cmp  <- cnorm(fluency ~ age, data = df_s, family = "cmp",
                  mu_degree = 2, nu_degree = 0, plot = FALSE)

  models <- list(
    poly = m_poly, bb1 = m_bb1, bb2 = m_bb2,
    normal = m_norm, shash = m_sh, cmp = m_cmp
  )

  for (nm in names(models)) {
    m <- models[[nm]]
    n_expected <- if (nm == "cmp") nrow(df_s) else nrow(df_e)

    # coef & vcov
    cf <- coef(m)
    expect_true(is.numeric(cf) && length(cf) >= 2L && !is.null(names(cf)), info = nm)
    V <- vcov(m)
    expect_true(is.matrix(V) && nrow(V) == length(cf) && ncol(V) == length(cf), info = nm)
    expect_equal(rownames(V), names(cf), info = nm)

    # logLik, nobs, AIC, BIC
    ll <- logLik(m)
    expect_s3_class(ll, "logLik")
    expect_true(is.finite(as.numeric(ll)), info = nm)
    expect_equal(nobs(m), n_expected, info = nm)
    expect_true(is.finite(AIC(m)), info = nm)
    expect_true(is.finite(BIC(m)), info = nm)

    # zero-arg predict, fitted, residuals
    p_norm <- predict(m)
    p_z    <- predict(m, type = "z")
    p_pr   <- predict(m, type = "percentile")
    expect_length(p_norm, n_expected)
    expect_length(p_z, n_expected)
    expect_length(p_pr, n_expected)
    expect_true(all(p_pr >= 0 & p_pr <= 100, na.rm = TRUE), info = nm)

    f_val <- fitted(m)
    expect_length(f_val, n_expected)

    r_val <- residuals(m)
    expect_length(r_val, n_expected)
  }

  # Base R multi-model AIC / BIC comparison works natively
  aic_cmp <- AIC(m_norm, m_sh)
  bic_cmp <- BIC(m_norm, m_sh)
  expect_equal(nrow(aic_cmp), 2L)
  expect_equal(nrow(bic_cmp), 2L)
})

test_that("predict() works with newdata and type = 'raw' for cnorm", {
  set.seed(99)
  df_e <- elfe[sample(nrow(elfe), 350), ]
  new_df <- data.frame(group = c(2.5, 3.5, 4.5), raw = c(10, 15, 20))

  m_poly <- cnorm(raw ~ group, data = df_e, plot = FALSE)
  m_norm <- cnorm(raw ~ group, data = df_e, family = "normal",
                  mu_degree = 2, sigma_degree = 1, plot = FALSE)

  # newdata (named & positional) matches explicit vectors
  expect_equal(
    predict(m_poly, newdata = new_df),
    predict(m_poly, age = new_df$group, score = new_df$raw)
  )
  expect_equal(
    predict(m_norm, new_df),
    predict(m_norm, age = new_df$group, score = new_df$raw)
  )

  # predict(m_poly, ..., type = "raw") matches predictRaw()
  expect_equal(
    predict(m_poly, age = c(3, 4), norm = c(50, 60), type = "raw"),
    predictRaw(norm = c(50, 60), age = c(3, 4), coefficients = m_poly,
               minRaw = m_poly$model$minRaw, maxRaw = m_poly$model$maxRaw)
  )

  # plotNorm() works with zero extra arguments on parametric models
  expect_s3_class(plotNorm(m_norm), "ggplot")
})

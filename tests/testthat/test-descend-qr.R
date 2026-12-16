test_that("QR back-transformed vcov() matches SEs across all parametric families", {
  set.seed(101)
  df_e <- elfe[sample(nrow(elfe), 350), ]
  df_s <- speed[sample(nrow(speed), 300), ]

  models <- list(
    bb1    = cnorm(raw ~ group, data = df_e, family = "betabinomial",
                   n = 28, mode = 1, alpha = 2, beta = 2, plot = FALSE),
    bb2    = cnorm(raw ~ group, data = df_e, family = "betabinomial",
                   n = 28, mode = 2, alpha = 2, beta = 2, plot = FALSE),
    normal = cnorm(raw ~ group, data = df_e, family = "normal",
                   mu_degree = 3, sigma_degree = 2, plot = FALSE),
    shash  = cnorm(raw ~ group, data = df_e, family = "shash",
                   mu_degree = 2, sigma_degree = 1, epsilon_degree = 1,
                   delta_degree = NULL, delta = 1, plot = FALSE),
    cmp    = cnorm(fluency ~ age, data = df_s, family = "cmp",
                   mu_degree = 2, nu_degree = 0, plot = FALSE)
  )

  for (nm in names(models)) {
    m <- models[[nm]]
    expect_false(is.null(m$vcov), info = nm)
    V <- vcov(m)
    expect_equal(unname(sqrt(diag(V))), unname(m$se), tolerance = 1e-10, info = nm)
  }
})

test_that("descend = TRUE is mathematically exact across all parametric families", {
  set.seed(202)
  df_e <- elfe[sample(nrow(elfe), 350), ]
  df_s <- speed[sample(nrow(speed), 300), ]

  # 1. Exact reflection invariance of Beta-Binomial: errors = n - raw
  df_err <- df_e
  df_err$errors <- 28 - df_e$raw
  m_bb_asc  <- cnorm(raw ~ group, data = df_e, family = "betabinomial",
                     n = 28, alpha = 2, beta = 2, plot = FALSE)
  m_bb_desc <- cnorm(errors ~ group, data = df_err, family = "betabinomial",
                     n = 28, alpha = 2, beta = 2, descend = TRUE, plot = FALSE)

  expect_equal(as.numeric(logLik(m_bb_asc)), as.numeric(logLik(m_bb_desc)), tolerance = 1e-4)
  expect_equal(
    predict(m_bb_asc, age = df_e$group, score = df_e$raw),
    predict(m_bb_desc, age = df_err$group, score = df_err$errors),
    tolerance = 1e-3
  )

  # 2. Exact sign-flip on identical data for Normal, SHASH, Beta-Binomial, CMP, Poisson
  pairs <- list(
    bb = list(
      asc  = m_bb_asc,
      desc = cnorm(raw ~ group, data = df_e, family = "betabinomial",
                   n = 28, alpha = 2, beta = 2, descend = TRUE, plot = FALSE)
    ),
    normal = list(
      asc  = cnorm(raw ~ group, data = df_e, family = "normal",
                   mu_degree = 2, sigma_degree = 1, plot = FALSE),
      desc = cnorm(raw ~ group, data = df_e, family = "normal",
                   mu_degree = 2, sigma_degree = 1, descend = TRUE, plot = FALSE)
    ),
    shash = list(
      asc  = cnorm(raw ~ group, data = df_e, family = "shash",
                   mu_degree = 2, sigma_degree = 1, epsilon_degree = 1,
                   delta_degree = NULL, delta = 1, plot = FALSE),
      desc = cnorm(raw ~ group, data = df_e, family = "shash",
                   mu_degree = 2, sigma_degree = 1, epsilon_degree = 1,
                   delta_degree = NULL, delta = 1, descend = TRUE, plot = FALSE)
    ),
    cmp = list(
      asc  = cnorm(fluency ~ age, data = df_s, family = "cmp",
                   mu_degree = 2, nu_degree = 0, plot = FALSE),
      desc = cnorm(fluency ~ age, data = df_s, family = "cmp",
                   mu_degree = 2, nu_degree = 0, descend = TRUE, plot = FALSE)
    ),
    poisson = list(
      asc  = cnorm(fluency ~ age, data = df_s, family = "poisson",
                   mu_degree = 2, plot = FALSE),
      desc = cnorm(fluency ~ age, data = df_s, family = "poisson",
                   mu_degree = 2, descend = TRUE, plot = FALSE)
    )
  )

  for (nm in names(pairs)) {
    m_a <- pairs[[nm]]$asc
    m_d <- pairs[[nm]]$desc

    # Identical likelihood (distribution of Y|a is unchanged)
    expect_equal(as.numeric(logLik(m_a)), as.numeric(logLik(m_d)), tolerance = 1e-6, info = nm)

    # Exact z-score negation and percentile complement
    expect_equal(predict(m_d, type = "z"), -predict(m_a, type = "z"), tolerance = 1e-6, info = nm)
    expect_equal(predict(m_d, type = "percentile"), 100 - predict(m_a, type = "percentile"),
                 tolerance = 1e-6, info = nm)

    # normTable() decreases monotonically with raw score when descend = TRUE
    age_mid <- mean(m_d$data$age)
    nt <- normTable(age_mid, m_d)[[1L]]
    expect_true(all(diff(nt$Percentile) <= 1e-9), info = nm)
    expect_true(all(diff(nt$norm) <= 1e-9), info = nm)

    # diagnostics() aligns manifest ranking with descending orientation
    dg <- diagnostics(m_d, age = m_d$data$age, score = m_d$data$score)
    expect_gt(dg$R2, 0.85)

    # Plots work cleanly
    expect_s3_class(plot(m_d), "ggplot")
    expect_s3_class(plotNormCurves(m_d), "ggplot")
  }

  # 3. CMP non-mid-p descending: P(Y >= 0) == 1 (PR == 100)
  m_cmp_d <- pairs$cmp$desc
  expect_equal(predict(m_cmp_d, age = 8, score = 0, mid_p = FALSE, type = "percentile"), 100)

  # 4. compare() aligns Taylor and parametric models when both are descend = TRUE
  m_poly_d <- cnorm(raw ~ group, data = df_e, descend = TRUE, plot = FALSE)
  expect_s3_class(compare(m_poly_d, pairs$normal$desc), "ggplot")
})

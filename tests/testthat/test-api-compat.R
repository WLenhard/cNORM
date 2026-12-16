test_that("Legacy vector calls to cnorm() remain 100% compatible", {
  m_named <- cnorm(raw = elfe$raw, group = elfe$group, plot = FALSE)
  expect_s3_class(m_named, "cnorm")
  expect_s3_class(m_named, "cnormFit")
  expect_equal(m_named$family, "poly")

  # Legacy positional call: cnorm(raw, group)
  m_pos <- cnorm(elfe$raw, elfe$group, plot = FALSE)
  expect_s3_class(m_pos, "cnorm")
  expect_equal(coef(m_pos$model), coef(m_named$model))

  # Legacy conventional norming (no group / age)
  m_conv <- cnorm(raw = elfe$raw, plot = FALSE)
  expect_s3_class(m_conv, "cnorm")
  expect_false(m_conv$model$useAge)

  # Legacy sliding window
  sub_ppvt <- ppvt[seq(1, nrow(ppvt), by = 5), ]
  m_win <- cnorm(raw = sub_ppvt$raw, age = sub_ppvt$age, width = 1, plot = FALSE)
  expect_s3_class(m_win, "cnorm")
  expect_true(m_win$model$useAge)
})

test_that("Unified formula interface works for family = 'poly' and matches legacy", {
  m_leg <- cnorm(raw = elfe$raw, group = elfe$group, plot = FALSE)
  m_frm <- cnorm(raw ~ group, data = elfe, plot = FALSE)

  expect_s3_class(m_frm, "cnorm")
  expect_s3_class(m_frm, "cnormFit")
  expect_equal(m_frm$family, "poly")
  expect_equal(m_frm$formula, raw ~ group)
  expect_equal(coef(m_frm$model), coef(m_leg$model))

  # Conventional norming via raw ~ 1
  m_conv <- cnorm(raw ~ 1, data = elfe, plot = FALSE)
  expect_s3_class(m_conv, "cnorm")
  expect_false(m_conv$model$useAge)

  # Aliases ("taylor")
  m_tay <- cnorm(raw ~ group, data = elfe, family = "taylor", plot = FALSE)
  expect_equal(m_tay$family, "poly")
})

test_that("Unified formula interface dispatches to all parametric families", {
  # Small subsample for fast tests
  set.seed(42)
  idx_e <- sample(nrow(elfe), 350)
  df_e  <- elfe[idx_e, ]
  idx_s <- sample(nrow(speed), 300)
  df_s  <- speed[idx_s, ]

  # Beta-binomial (also testing max_score alias)
  m_bb <- cnorm(raw ~ group, data = df_e, family = "betabinomial",
                max_score = 28, alpha = 2, beta = 2, plot = FALSE)
  expect_s3_class(m_bb, "cnormBetaBinomial2")
  expect_s3_class(m_bb, "cnormFit")
  expect_equal(m_bb$family, "betabinomial")
  expect_false(is.null(m_bb$data))
  expect_s3_class(plot(m_bb), "ggplot")
  expect_output(print(m_bb), "Beta-Binomial")

  # Normal
  m_norm <- cnorm(raw ~ group, data = df_e, family = "normal",
                  mu_degree = 2, sigma_degree = 1, plot = FALSE)
  expect_s3_class(m_norm, "cnormNormal")
  expect_s3_class(m_norm, "cnormFit")
  expect_equal(m_norm$family, "normal")
  expect_s3_class(plot(m_norm), "ggplot")
  expect_s3_class(plotNormCurves(m_norm), "ggplot")
  expect_s3_class(plotDensity(m_norm), "ggplot")

  # SHASH
  m_sh <- cnorm(raw ~ group, data = df_e, family = "shash",
                mu_degree = 2, sigma_degree = 1, epsilon_degree = 1,
                delta_degree = NULL, delta = 1, plot = FALSE)
  expect_s3_class(m_sh, "cnormShash")
  expect_s3_class(m_sh, "cnormFit")
  expect_equal(m_sh$family, "shash")
  expect_s3_class(plot(m_sh), "ggplot")

  # CMP
  m_cmp <- cnorm(fluency ~ age, data = df_s, family = "cmp",
                 mu_degree = 2, nu_degree = 0, plot = FALSE)
  expect_s3_class(m_cmp, "cnormCMP")
  expect_s3_class(m_cmp, "cnormFit")
  expect_equal(m_cmp$family, "cmp")
  expect_s3_class(plot(m_cmp), "ggplot")

  # Poisson (fixed nu = 1 via CMP)
  m_pois <- cnorm(fluency ~ age, data = df_s, family = "poisson",
                  mu_degree = 2, plot = FALSE)
  expect_s3_class(m_pois, "cnormCMP")
  expect_s3_class(m_pois, "cnormFit")
  expect_equal(m_pois$family, "poisson")
  expect_null(m_pois$nu_degree)
  expect_equal(m_pois$nu, 1)
})

test_that("cnorm() validates family-specific arguments and errors clearly", {
  expect_error(
    cnorm(raw ~ group, data = elfe, family = "unknown_fam", plot = FALSE),
    "Unknown family"
  )
  expect_error(
    cnorm(raw ~ group, data = elfe, family = "shash", nonexistent_arg = 1, plot = FALSE),
    "Unused argument"
  )
  expect_error(
    cnorm(raw ~ 1, data = elfe, family = "normal", plot = FALSE),
    "requires an explanatory variable"
  )
  expect_error(
    cnorm(fluency ~ age, data = speed, family = "poisson", nu_degree = 1, plot = FALSE),
    "nu_degree"
  )
})

test_that("Milestone 1 bug fixes: normTable, diagnostics, NA-safe predict, predictNorm", {
  set.seed(123)
  df_e <- elfe[sample(nrow(elfe), 300), ]

  m_norm <- cnorm(raw ~ group, data = df_e, family = "normal",
                  mu_degree = 2, sigma_degree = 1, plot = FALSE)
  # Both argument orders for normTable()
  nt1 <- normTable(c(2.5, 3.5), m_norm)
  nt2 <- normTable(m_norm, c(2.5, 3.5))
  expect_equal(nt1, nt2)
  expect_length(nt1, 2)

  # NA-safe prediction for normal and shash
  p_na <- predict(m_norm, age = c(2.5, NA, 3.5), score = c(10, 12, 15))
  expect_true(is.finite(p_na[1]) && is.na(p_na[2]) && is.finite(p_na[3]))

  # diagnostics() preserves convergence message when age/score omitted
  d_norm <- diagnostics(m_norm)
  expect_true(grepl("convergence|iterations|Convergence", d_norm$message, ignore.case = TRUE))
  expect_false(is.null(d_norm$note))

  # predictNorm() works on inner cnormModel without minNorm/maxNorm
  m_poly <- cnorm(raw ~ group, data = df_e, plot = FALSE)
  expect_true(is.finite(predictNorm(15, 3.0, m_poly$model)))
  expect_type(diagnostics(m_poly), "list")
})

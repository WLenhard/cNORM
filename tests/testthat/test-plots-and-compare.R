test_that("Bug 2.3: bb_quantile_mid() inverts mid-p percentiles and preserves full beta-binomial variance", {
  n_max <- 20L
  a <- 4.0
  b <- 4.0
  dist <- cNORM:::bb_distribution(a, b, n_max)

  # Exact inverse of mid-p percentiles on the support 0:n
  q_rec <- cNORM:::bb_quantile_mid(dist$perc, a, b, n_max)
  expect_equal(q_rec, as.numeric(0:n_max), tolerance = 1e-8)

  # Strictly wider than n * qbeta() in the upper tail (includes binomial variance)
  p_hi <- stats::pnorm(2)
  q_mid  <- cNORM:::bb_quantile_mid(p_hi, a, b, n_max)
  q_beta <- stats::qbeta(p_hi, a, b) * n_max
  expect_gt(q_mid, q_beta)
})

test_that("Bug 2.4: plotDensity() for Taylor models applies the Jacobian (normalized, mode shifted on skewed data)", {
  d_skew <- make_skewed_continuous_data(n = 600L, seed = 606L)
  m_skew <- cnorm(raw ~ group, data = d_skew, plot = FALSE)

  p <- plotDensity(m_skew, group = c(2, 3))
  expect_s3_class(p, "ggplot")

  built <- with_null_device(ggplot2::ggplot_build(p))
  dat   <- built$data[[1L]]

  # Check numerical integral and mode < median for each plotted curve
  for (g_id in unique(dat$group)) {
    sub <- dat[dat$group == g_id, ]
    sub <- sub[order(sub$x), ]
    dx  <- diff(sub$x)
    area <- sum(0.5 * (sub$y[-1L] + sub$y[-nrow(sub)]) * dx)
    expect_gt(area, 0.75)
    expect_lt(area, 1.20)

    mode_x <- sub$x[which.max(sub$y)]
    g_val  <- c(2, 3)[g_id]
    med_x  <- stats::median(d_skew$raw[d_skew$group == g_val])
    expect_lt(mode_x, med_x)
  }

  # Also verify percentile-scaled Taylor model and descending Taylor model
  m_pct <- cnorm(raw ~ group, data = elfe, scale = "percentile", plot = FALSE)
  expect_no_error(with_null_device(ggplot2::ggplot_build(plotDensity(m_pct))))

  df_desc <- elfe
  df_desc$raw <- 28 - df_desc$raw
  m_desc <- cnorm(raw ~ group, data = df_desc, descend = TRUE, plot = FALSE)
  expect_no_error(with_null_device(ggplot2::ggplot_build(plotDensity(m_desc))))
})

test_that("Bug 1.8 & 2.5: compare() guards incompatible AIC/BIC and is symmetric for continuous-age models", {
  d_cont <- make_normal_data(n = 360L, seed = 99L)
  m_poly <- cnorm(raw ~ age, data = d_cont, plot = FALSE)
  m_norm <- cnorm(raw ~ age, data = d_cont, family = "normal",
                  mu_degree = 2, sigma_degree = 1, plot = FALSE)
  m_sh   <- cnorm(raw ~ age, data = d_cont, family = "shash",
                  mu_degree = 2, sigma_degree = 1, epsilon_degree = 1,
                  delta_degree = NULL, plot = FALSE)

  # Incompatible: Taylor vs Normal -> AIC/BIC Difference is NA
  out_incomp <- with_null_device(utils::capture.output(
    p_12 <- compare(m_poly, m_norm)
  ))
  expect_s3_class(p_12, "ggplot")
  expect_true(any(grepl("AIC/BIC differences are NA", out_incomp)))
  aic_line <- grep("^\\s*AIC\\s+", out_incomp, value = TRUE)[1L]
  expect_true(grepl("NA\\s*$", aic_line))

  # Argument-order symmetry (Bug 2.5): compare(m_poly, m_norm) vs compare(m_norm, m_poly)
  out_21 <- with_null_device(utils::capture.output(
    p_21 <- compare(m_norm, m_poly)
  ))
  parse_row <- function(lines, metric) {
    ln <- grep(paste0("^\\s*", metric, "\\b"), lines, value = TRUE)[1L]
    toks <- strsplit(trimws(ln), "\\s+")[[1L]]
    as.numeric(toks[2:3])
  }
  expect_equal(parse_row(out_12 <- out_incomp, "RMSE"), rev(parse_row(out_21, "RMSE")), tolerance = 1e-4)
  expect_equal(parse_row(out_12, "R2"), rev(parse_row(out_21, "R2")), tolerance = 1e-4)

  # Compatible: Normal vs SHASH -> finite AIC/BIC Difference
  out_comp <- with_null_device(utils::capture.output(
    p_ns <- compare(m_norm, m_sh)
  ))
  expect_false(any(grepl("AIC/BIC differences are NA", out_comp)))
  aic_comp <- grep("^\\s*AIC\\s+", out_comp, value = TRUE)[1L]
  expect_false(grepl("NA\\s*$", aic_comp))

  # Incompatible: BB mode 1 vs BB mode 2
  d_bb <- make_bb_data(n = 240L, max_items = 25L)
  m_bb1 <- cnorm.betabinomial(d_bb$age, d_bb$raw, n = 25, mode = 1, alpha = 2, beta = 1, plot = FALSE)
  m_bb2 <- cnorm.betabinomial(d_bb$age, d_bb$raw, n = 25, mode = 2, alpha = 2, beta = 1, plot = FALSE)
  out_bb <- with_null_device(utils::capture.output(compare(m_bb1, m_bb2)))
  expect_true(any(grepl("AIC/BIC differences are NA", out_bb)))
})

test_that("all plotting functions build cleanly without error across families", {
  d_bb   <- make_bb_data(n = 200L, max_items = 25L)
  d_norm <- make_normal_data(n = 200L)
  d_sh   <- make_shash_data(n = 200L)
  d_cmp  <- make_cmp_data(n = 180L, max_score = 60L)

  m_poly <- cnorm(raw ~ group, data = elfe, plot = FALSE)
  m_conv <- cnorm(raw ~ 1, data = elfe, plot = FALSE)
  m_bb   <- cnorm.betabinomial(d_bb$age, d_bb$raw, n = 25, alpha = 2, beta = 1, plot = FALSE)
  m_norm <- cnorm.normal(d_norm$age, d_norm$raw, mu_degree = 2, sigma_degree = 1, plot = FALSE)
  m_sh   <- cnorm.shash(d_sh$age, d_sh$raw, mu_degree = 2, sigma_degree = 1,
                        epsilon_degree = 1, delta_degree = NULL, plot = FALSE)
  m_cmp  <- cnorm.cmp(d_cmp$age, d_cmp$count, max_score = 60, mu_degree = 2, nu_degree = 0, plot = FALSE)

  plots <- with_null_device(list(
    plot(m_poly, "percentiles"),
    plot(m_poly, "raw"),
    plot(m_poly, "norm"),
    plot(m_poly, "curves"),
    plot(m_poly, "density"),
    plot(m_poly, "subset", type = 0),
    plot(m_poly, "subset", type = 3),
    plot(m_poly, "derivative"),
    plot(m_conv, "percentiles"),
    plot(m_bb),
    plot(m_bb, discrete = FALSE),
    plot(m_bb, "norm"),
    plot(m_bb, "curves"),
    plot(m_bb, "density"),
    plot(m_norm),
    plot(m_norm, "norm"),
    plot(m_norm, "curves"),
    plot(m_norm, "density"),
    plot(m_sh),
    plot(m_sh, "curves"),
    plot(m_sh, "density"),
    plot(m_cmp),
    plot(m_cmp, "curves"),
    plot(m_cmp, "density")
  ))

  for (p in plots) {
    expect_s3_class(p, "ggplot")
    expect_no_error(with_null_device(ggplot2::ggplot_build(p)))
  }
})

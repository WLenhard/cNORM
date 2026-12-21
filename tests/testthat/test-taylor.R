test_that("Taylor pipeline, consistency check, derivatives, and averaging work end-to-end", {
  m <- cnorm(raw ~ group, data = elfe, plot = FALSE)

  expect_false(checkConsistency(m, silent = TRUE))
  expect_false(checkConsistency(m, method = "grid", silent = TRUE))

  sub_tbl <- printSubset(m)
  expect_true(is.data.frame(sub_tbl))
  expect_true(all(c("R2adj", "BIC", "RMSE", "consistent") %in% names(sub_tbl)))

  d1 <- derive(m, order = 1)
  expect_true(is.numeric(d1) && length(d1) >= 1L)

  se1 <- getNormScoreSE(m, type = 1)
  se2 <- getNormScoreSE(m, type = 2)
  expect_true(is.finite(se1) && se1 > 0)
  expect_true(is.finite(se2) && se2 > 0)

  rc <- rangeCheck(m)
  expect_type(rc, "character")

  # BIC-weighted model averaging preserves consistency
  m_avg <- cnorm(raw ~ group, data = elfe, averaging = TRUE, plot = FALSE)
  expect_true(isTRUE(m_avg$model$averaged))
  expect_false(checkConsistency(m_avg, silent = TRUE))
})

test_that("Bug 1.2: bestModel() and plotPercentileSeries() honor custom weight column names", {
  df <- elfe
  df$wt <- ifelse(df$raw > 14, 3.0, 1.0)

  d <- prepareData(df, weights = "wt", silent = TRUE)
  expect_equal(attr(d, "weights"), "wt")

  m_auto <- bestModel(d, terms = 4, plot = FALSE)
  m_expl <- bestModel(d, terms = 4, weights = d$wt, plot = FALSE)
  m_char <- bestModel(d, terms = 4, weights = "wt", plot = FALSE)
  m_unwt <- bestModel(d, terms = 4, weights = FALSE, plot = FALSE)

  expect_equal(m_auto$coefficients, m_expl$coefficients, tolerance = 1e-10)
  expect_equal(m_char$coefficients, m_expl$coefficients, tolerance = 1e-10)
  expect_false(isTRUE(all.equal(m_auto$coefficients, m_unwt$coefficients)))

  obj <- buildCnormObject(d, m_auto)
  plts <- with_null_device(suppressMessages(
    plotPercentileSeries(obj, start = 3, end = 4)
  ))
  expect_length(plts, 2L)
  expect_s3_class(plts[[1L]], "ggplot")
})

test_that("Bug 1.5: rankByGroup(), rankBySlidingWindow(), and prepareData() filter non-positive weights", {
  df <- elfe[1:200, ]
  w  <- ifelse(df$raw > 14, 3.0, 1.0)
  w[1] <- 0
  w[2] <- -1

  # rankByGroup filters non-positive rows and keeps weighting on remaining rows
  expect_warning(
    r_grp <- rankByGroup(df, group = "group", raw = "raw", weights = w, silent = TRUE),
    "non-positive"
  )
  expect_equal(nrow(r_grp), nrow(df) - 2L)

  r_grp_unw <- rankByGroup(df[-(1:2), ], group = "group", raw = "raw", silent = TRUE)
  expect_false(isTRUE(all.equal(r_grp$normValue, r_grp_unw$normValue)))

  # rankBySlidingWindow filters non-positive rows and keeps weighting
  d_cont <- make_normal_data(n = 120L)
  wc <- ifelse(d_cont$raw > stats::median(d_cont$raw), 3.0, 1.0)
  wc[1] <- 0
  expect_warning(
    r_win <- rankBySlidingWindow(d_cont, age = "age", raw = "raw",
                                 width = 3, weights = wc, silent = TRUE),
    "non-positive"
  )
  expect_equal(nrow(r_win), nrow(d_cont) - 1L)

  # prepareData propagates filtering
  expect_warning(
    p_dat <- prepareData(df, weights = w, silent = TRUE),
    "non-positive"
  )
  expect_equal(nrow(p_dat), nrow(df) - 2L)

  # All non-positive weights errors cleanly
  expect_error(
    suppressWarnings(rankByGroup(df, weights = rep(0, nrow(df)), silent = TRUE)),
    "No observations remain"
  )
})

test_that("Bug 1.3: predict.cnorm(..., type = 'raw') handles zero-arg, newdata, and norm safely", {
  m <- cnorm(raw ~ group, data = elfe, plot = FALSE)

  # Zero-argument call uses normValue (NOT raw scores!)
  pred_in <- predict(m, type = "raw")
  expect_length(pred_in, nrow(m$data))
  expect_gt(stats::cor(pred_in, m$data$raw), 0.95)
  expect_equal(
    pred_in,
    predictRaw(m$data$normValue, m$data$group, m,
               minRaw = m$model$minRaw, maxRaw = m$model$maxRaw)
  )

  # newdata with only raw (no norm/normValue column) must error instead of misusing raw
  expect_error(
    predict(m, newdata = elfe[1:5, ], type = "raw"),
    "norm"
  )

  # newdata with norm column works
  nd <- data.frame(group = c(2.5, 3.5), norm = c(50, 60))
  pred_nd <- predict(m, newdata = nd, type = "raw")
  expect_length(pred_nd, 2L)
  expect_equal(
    pred_nd,
    predictRaw(c(50, 60), c(2.5, 3.5), m,
               minRaw = m$model$minRaw, maxRaw = m$model$maxRaw)
  )

  # Supplying norm without age on an age-based model must error (not expand to N rows)
  expect_error(predict(m, type = "raw", norm = 50), "age")

  # Supplying age + norm returns scalar
  pred_1 <- predict(m, age = 3, norm = 50, type = "raw")
  expect_length(pred_1, 1L)

  # Conventional model allows norm without age
  m_conv <- cnorm(raw ~ 1, data = elfe, plot = FALSE)
  pred_conv <- predict(m_conv, type = "raw", norm = c(40, 50, 60))
  expect_length(pred_conv, 3L)
  expect_true(all(diff(pred_conv) >= 0))
})

test_that("Bug 2.1: rawTable(), derivationTable(), and normTable() handle non-integer steps cleanly", {
  m <- cnorm(raw ~ group, data = elfe, plot = FALSE)

  # Previously crashed with 'numbers of columns of arguments do not match'
  rt <- rawTable(3, m, minRaw = 1, maxRaw = 1.3, step = 0.1, pretty = FALSE)
  expect_s3_class(rt, "data.frame")
  expect_equal(nrow(rt), 4L)
  expect_equal(rt$raw, seq(1, 1.3, by = 0.1))

  dt <- derivationTable(3, m, minNorm = 1, maxNorm = 1.3, step = 0.1)
  expect_s3_class(dt, "data.frame")
  expect_equal(nrow(dt), 4L)

  nt <- normTable(3, m, minNorm = 40, maxNorm = 40.3, step = 0.1, pretty = FALSE)
  expect_s3_class(nt, "data.frame")
  expect_equal(nrow(nt), 4L)

  expect_error(rawTable(3, m, minRaw = 10, maxRaw = 5), "minRaw")
  expect_error(rawTable(3, m, step = -1), "step")
  expect_error(derivationTable(3, m, step = 0), "step")
})

test_that("Bug 2.2: cnorm() reduces t after getGroups() discretisation to prevent rank deficiency", {
  # 240 rows -> getGroups() produces 3 groups (max identifiable t = 2)
  d_small <- make_normal_data(n = 240L, seed = 77L)

  m_def <- cnorm(raw ~ age, data = d_small, plot = FALSE)
  expect_equal(attr(m_def$data, "t"), 2L)
  expect_false(anyNA(coef(m_def)))

  expect_warning(
    m_exp <- cnorm(raw ~ age, data = d_small, t = 3, plot = FALSE),
    "identifiability"
  )
  expect_equal(attr(m_exp$data, "t"), 2L)
  expect_false(anyNA(coef(m_exp)))
})

test_that("Bug 1.1: cnorm.cv() preserves descend, k/t, scale, weights, and rejects parametric models", {
  # Descending model CV matches ascending accuracy
  df_desc <- elfe
  df_desc$raw <- 28 - df_desc$raw

  m_asc  <- cnorm(raw ~ group, data = elfe, plot = FALSE)
  m_desc <- cnorm(raw ~ group, data = df_desc, descend = TRUE, plot = FALSE)

  set.seed(11L)
  with_null_device(utils::capture.output(
    cv_asc <- cnorm.cv(m_asc$data, min = 3, max = 5, repetitions = 1)
  ))
  set.seed(11L)
  with_null_device(utils::capture.output(
    cv_desc <- cnorm.cv(m_desc$data, min = 3, max = 5, repetitions = 1)
  ))

  expect_true(all(cv_desc$R2.norm.test > 0.90))
  expect_true(all(cv_desc$RMSE.norm.test < 4.0))
  expect_equal(cv_desc$RMSE.norm.test, cv_asc$RMSE.norm.test, tolerance = 1.0)

  # Default k = 5 works with cv = 'full' without stale L5 or missing columns
  expect_no_error(with_null_device(utils::capture.output(
    cv_k5 <- cnorm.cv(m_asc, repetitions = 1)
  )))
  expect_s3_class(cv_k5, "data.frame")

  # Weighted CV runs without error
  w_elfe <- ifelse(elfe$raw > 14, 2.0, 1.0)
  m_w <- cnorm(raw ~ group, data = elfe, weights = w_elfe, plot = FALSE)
  expect_no_error(with_null_device(utils::capture.output(
    cv_w <- cnorm.cv(m_w, repetitions = 1)
  )))
  expect_s3_class(cv_w, "data.frame")

  # IQ scale preserved in full CV
  m_iq <- cnorm(raw ~ group, data = elfe, scale = "IQ", plot = FALSE)
  expect_no_error(with_null_device(utils::capture.output(
    cv_iq <- cnorm.cv(m_iq, repetitions = 1)
  )))
  expect_true(is.finite(cv_iq$R2.norm.test[1L]) && cv_iq$R2.norm.test[1L] > 0.90)

  # Parametric model rejected cleanly
  m_norm <- cnorm(raw ~ group, data = elfe, family = "normal",
                  mu_degree = 2, sigma_degree = 1, plot = FALSE)
  expect_error(cnorm.cv(m_norm), "Taylor polynomial")
})

test_that("Bug 2.7: Taylor workflow produces no partial attribute matching warnings", {
  old_opt <- options(warnPartialMatchAttr = TRUE)
  on.exit(options(old_opt), add = TRUE)

  expect_no_warning({
    d <- prepareData(elfe, silent = TRUE)
    m_inner <- bestModel(d, plot = FALSE)
    m <- buildCnormObject(d, m_inner)
    nt <- normTable(3, m)
    rt <- rawTable(3, m)
    pm <- predictMoments(m, age = c(2.5, 3.5))
    with_null_device(suppressMessages(plotPercentileSeries(m, start = 3, end = 3)))
  })
})

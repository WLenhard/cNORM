# ===========================================================================
# parametric_core.R - Shared internal infrastructure for parametric models
#   (Beta-Binomial, Normal, SHASH, Conway-Maxwell-Poisson / Poisson)
# ===========================================================================


# ---------------------------------------------------------------------------
# Design matrices & QR orthogonalization
# ---------------------------------------------------------------------------

#' NA-safe raw polynomial design matrix with intercept (supports degree 0)
#'
#' @param x Numeric vector of (standardized) predictor values.
#' @param degree Non-negative integer polynomial degree (NULL treated as 0).
#' @return Numeric matrix with columns 1, x, x^2, ..., x^degree.
#' @keywords internal
#' @noRd
.cnorm_poly_design <- function(x, degree) {
  if (is.null(degree) || degree < 1L) {
    matrix(1, nrow = length(x), ncol = 1L)
  } else {
    cbind(1, outer(x, seq_len(degree), `^`))
  }
}

#' Orthogonalized QR basis of a polynomial design matrix
#'
#' Factorizes X = Z T where Z has orthogonal columns scaled to unit mean
#' square (first column = constant 1) and T is upper triangular with positive
#' diagonal. Parameters satisfy beta_Z = T beta_raw, beta_raw = T^{-1} beta_Z.
#'
#' @param X Numeric design matrix (n x p).
#' @return List with elements \code{Z} (n x p) and \code{T} (p x p).
#' @keywords internal
#' @noRd
.cnorm_qr_basis <- function(X) {
  n <- nrow(X)
  p <- ncol(X)
  qrX <- qr(X, tol = 1e-10)
  if (qrX$rank < p || any(qrX$pivot != seq_len(p))) {
    stop("The polynomial design matrix is rank deficient. Reduce the polynomial degree.",
         call. = FALSE)
  }
  R <- qr.R(qrX)
  Q <- qr.Q(qrX)
  s <- sign(diag(R))
  s[s == 0] <- 1
  list(
    Z = sweep(Q, 2L, s, "*") * sqrt(n),
    T = (s * R) / sqrt(n)
  )
}

#' Back-transform QR-basis MLEs and Hessian to the raw polynomial scale
#'
#' @param par_Z Numeric parameter vector from \code{optim()} in the QR basis.
#' @param hessian_Z Hessian matrix in the QR basis (may be NULL).
#' @param bases Named list of QR basis objects (one per parameter block).
#' @param param_names Optional character vector of names for \code{vcov}.
#' @return List with \code{est} (named list of raw coefficient vectors),
#'   \code{se}, \code{vcov}, \code{hessian_Z} (symmetrized), and \code{hessian_cond}.
#' @keywords internal
#' @noRd
.cnorm_qr_backtransform <- function(par_Z, hessian_Z, bases, param_names = NULL) {
  n_param <- length(par_Z)
  est <- vector("list", length(bases))
  names(est) <- names(bases)

  B <- matrix(0, nrow = n_param, ncol = n_param)
  offset <- 0L
  for (k in seq_along(bases)) {
    T_k <- bases[[k]]$T
    p_k <- ncol(T_k)
    idx <- offset + seq_len(p_k)
    est[[k]] <- drop(backsolve(T_k, par_Z[idx]))
    B[idx, idx] <- backsolve(T_k, diag(p_k))
    offset <- offset + p_k
  }

  H <- NULL
  hessian_cond <- NA_real_
  vcov_raw <- NULL
  se <- rep(NA_real_, n_param)

  if (!is.null(hessian_Z)) {
    H <- (hessian_Z + t(hessian_Z)) / 2
    hessian_cond <- tryCatch({
      ev <- eigen(H, symmetric = TRUE, only.values = TRUE)$values
      if (min(ev) > 0) max(ev) / min(ev) else Inf
    }, error = function(e) NA_real_)

    cov_Z <- tryCatch(solve(H), error = function(e) NULL)
    if (is.null(cov_Z) || any(!is.finite(cov_Z))) {
      warning("Could not compute standard errors: Hessian matrix issue")
    } else {
      vcov_raw <- B %*% cov_Z %*% t(B)
      vcov_raw <- (vcov_raw + t(vcov_raw)) / 2
      if (!is.null(param_names) && length(param_names) == n_param) {
        dimnames(vcov_raw) <- list(param_names, param_names)
      }
      d <- diag(vcov_raw)
      if (any(d < 0, na.rm = TRUE)) {
        warning("Hessian is not positive definite; standard errors are set to NA where invalid.")
        d[d < 0] <- NA_real_
      }
      se <- sqrt(d)
    }
  }

  list(
    est          = est,
    se           = se,
    vcov         = vcov_raw,
    hessian_Z    = H,
    hessian_cond = hessian_cond
  )
}


# ---------------------------------------------------------------------------
# Scale resolution & data validation
# ---------------------------------------------------------------------------

#' Resolve a norm scale specification consistently across parametric models
#'
#' @param scale "T", "IQ", "z", "percentile", or numeric vector c(M, SD) with SD > 0.
#' @return List with numeric scalars \code{M} and \code{SD} (\code{NA_real_} for percentile).
#' @keywords internal
#' @noRd
.cnorm_resolve_scale <- function(scale) {
  if (is.numeric(scale) && length(scale) == 2L && all(is.finite(scale)) && scale[2L] > 0) {
    return(list(M = as.numeric(scale[1L]), SD = as.numeric(scale[2L])))
  }
  if (is.character(scale) && length(scale) == 1L) {
    res <- switch(
      scale,
      "T"          = list(M = 50,       SD = 10),
      "IQ"         = list(M = 100,      SD = 15),
      "z"          = list(M = 0,        SD = 1),
      "percentile" = list(M = NA_real_, SD = NA_real_),
      NULL
    )
    if (!is.null(res)) return(res)
    stop("Unknown scale '", scale,
         "'. Use 'T', 'IQ', 'z', 'percentile', or a numeric vector c(M, SD).",
         call. = FALSE)
  }
  stop("'scale' must be 'T', 'IQ', 'z', 'percentile', or a numeric vector c(M, SD) with SD > 0.",
       call. = FALSE)
}


#' Identify and warn about non-positive case weights
#' @keywords internal
#' @noRd
.cnorm_weight_keep <- function(weights) {

  if (is.null(weights)) {
    return(NULL)
  }

  if (!is.numeric(weights) || is.complex(weights)) {
    stop("'weights' must be a real numeric vector.", call. = FALSE)
  }

  # NA/NaN values are retained here and handled by the
  # existing non-finite-value filtering.
  nonpositive <- !is.na(weights) & weights <= 0

  n_removed <- sum(nonpositive)

  if (n_removed > 0L) {
    warning(
      sprintf(
        paste0(
          "Removed %d observation(s) with non-positive ",
          "case weights (<= 0)."
        ),
        n_removed
      ),
      call. = FALSE
    )
  }

  !nonpositive
}


#' Shared input validation and finite-case cleaning for parametric models
#'
#' @param age Numeric predictor vector.
#' @param score Numeric response vector.
#' @param weights Optional non-negative numeric weights vector.
#' @param integer_only Logical; require integer scores.
#' @param non_negative Logical; require score >= 0.
#' @param max_degree Highest polynomial degree to be fitted (distinct age check).
#' @return List with \code{age}, \code{score}, \code{weights}, and \code{data}.
#' @keywords internal
#' @noRd
.cnorm_prepare_parametric <- function(age, score, weights = NULL,
                                      integer_only = FALSE,
                                      non_negative = FALSE,
                                      max_degree = 0L) {
  if (!is.numeric(age) || !is.numeric(score)) {
    stop("'age' and 'score' must be numeric vectors.", call. = FALSE)
  }
  if (length(age) != length(score)) {
    stop("Length of 'age' and 'score' must be the same.", call. = FALSE)
  }
  if (!is.null(weights)) {
    if (!is.numeric(weights)) {
      stop("'weights' must be a numeric vector.", call. = FALSE)
    }
    if (length(weights) != length(age)) {
      stop("Length of 'weights' must match length of 'age' and 'score'.", call. = FALSE)
    }
  }

  # Remove observations with non-positive weights
  if (!is.null(weights)) {
    keep <- .cnorm_weight_keep(weights)

    age     <- age[keep]
    score   <- score[keep]
    weights <- weights[keep]

    if (length(age) == 0L) {
      stop(
        "No observations remain after removing cases with non-positive weights.",
        call. = FALSE
      )
    }
  }

  vecs <- list(age = age, score = score)
  if (!is.null(weights)) vecs$weights <- weights

  if (any(vapply(vecs, function(x) any(!is.finite(x)), logical(1)))) {
    message("Vector(s) contained non-finite values (NA, NaN, Inf). These cases will be removed.")
    tmp <- do.call(filter_complete, vecs)
    age   <- tmp[[1L]]
    score <- tmp[[2L]]
    if (!is.null(weights)) weights <- tmp[[3L]]
  }

  if (length(age) < 2L) {
    stop("Insufficient valid observations after removing non-finite cases.", call. = FALSE)
  }
  if (!is.finite(stats::sd(score)) || stats::sd(score) <= 0) {
    stop("'score' has zero or undefined variance. The model cannot be fitted.", call. = FALSE)
  }
  if (max_degree > 0L && (!is.finite(stats::sd(age)) || stats::sd(age) <= 0)) {
    stop("'age' has zero variance. Age-dependent modelling requires variability in the predictor.",
         call. = FALSE)
  }
  if (max_degree > 0L && length(unique(age)) <= max_degree) {
    stop("Too few distinct age values (", length(unique(age)),
         ") for a polynomial of degree ", max_degree, ". Reduce the polynomial degree.",
         call. = FALSE)
  }
  if (!is.null(weights)) {
    if (sum(weights) <= 0) {
      stop("'weights' must have a positive sum.", call. = FALSE)
    }
    # Normalize post-stratification weights to mean 1 (sum == N) so logLik,
    # AIC, BIC, autoselect, and SEs remain invariant to constant weight scaling.
    weights <- weights * (length(weights) / sum(weights))
  }

  if (non_negative && any(score < 0)) {
    stop("'score' contains negative values. This model requires non-negative scores.",
         call. = FALSE)
  }
  if (integer_only) {
    if (any(abs(score - round(score)) > 1e-8)) {
      stop("'score' contains non-integer values. This model requires integer counts.",
           call. = FALSE)
    }
    score <- round(score)
  }

  fit_data <- data.frame(age = age, score = score)
  if (!is.null(weights)) fit_data$weights <- weights

  list(age = age, score = score, weights = weights, data = fit_data)
}


# ---------------------------------------------------------------------------
# Kelley true-score confidence intervals for normTable.*()
# ---------------------------------------------------------------------------

#' Validate CI and reliability and compute Kelley z-scale margin of error
#' @keywords internal
#' @noRd
.cnorm_ci_setup <- function(CI = .9, reliability = NULL) {
  if (is.null(CI) || is.na(CI)) {
    return(list(enabled = FALSE, se = NA_real_))
  }
  if (CI > .99999 || CI < .00001) {
    stop("Confidence coefficient (CI) out of range. Please specify a value between 0 and 1.",
         call. = FALSE)
  }
  if (is.null(reliability)) {
    return(list(enabled = FALSE, se = NA_real_))
  }
  if (reliability > .9999 || reliability < .0001) {
    stop("Reliability coefficient out of range. Please specify a value between 0 and 1.",
         call. = FALSE)
  }
  se <- stats::qnorm(1 - ((1 - CI) / 2)) * sqrt(reliability * (1 - reliability))
  list(enabled = TRUE, se = se, reliability = reliability)
}

#' Append Kelley true-score confidence intervals to a norm table data frame
#' @keywords internal
#' @noRd
.cnorm_add_ci <- function(df, z, mScale, sdScale, ci_info) {
  if (!isTRUE(ci_info$enabled)) return(df)
  z_pred <- ci_info$reliability * z
  has_scale <- !is.null(mScale) && !is.na(mScale) &&
    !is.null(sdScale) && !is.na(sdScale)
  if (has_scale) {
    df$lowerCI <- (z_pred - ci_info$se) * sdScale + mScale
    df$upperCI <- (z_pred + ci_info$se) * sdScale + mScale
  } else {
    df$lowerCI <- NA_real_
    df$upperCI <- NA_real_
  }
  df$lowerCI_PR <- pmax(0, pmin(100, stats::pnorm(z_pred - ci_info$se) * 100))
  df$upperCI_PR <- pmax(0, pmin(100, stats::pnorm(z_pred + ci_info$se) * 100))
  df
}


# ---------------------------------------------------------------------------
# Shared grouping, manifest fit diagnostics, and percentile plotting
# ---------------------------------------------------------------------------

#' Construct age groups for manifest percentiles and diagnostics (capped at 30)
#' @keywords internal
#' @noRd
.cnorm_age_groups <- function(age) {
  if (length(age) / length(unique(age)) > 50 && min(table(age)) > 30) {
    grp <- age
  } else {
    grp <- getGroups(age)
  }
  if (length(unique(grp)) > 30L) {
    grp <- getGroups(age, n = 30L)
  }
  grp
}

#' Compute R2, RMSE, and bias against manifest norm scores for a parametric model
#' @keywords internal
#' @noRd
.cnorm_manifest_fit <- function(object, age, score, weights = NULL) {
  if (length(age) != length(score)) {
    stop("The lengths of 'age' and 'score' must be the same.", call. = FALSE)
  }
  if (!is.null(weights)) {
    if (!is.numeric(weights) || length(weights) != length(age)) {
      stop("Length of 'weights' must match length of 'age' and 'score'.", call. = FALSE)
    }
  }

  keep <- is.finite(age) & is.finite(score)
  if (!is.null(weights)) {
    keep <- keep & is.finite(weights) & (weights > 0)
  }
  age   <- age[keep]
  score <- score[keep]
  if (!is.null(weights)) weights <- weights[keep]

  if (length(age) < 2L) {
    return(list(R2 = NA_real_, rmse = NA_real_, bias = NA_real_))
  }

  mScale  <- attr(object$result, "scaleMean")
  sdScale <- attr(object$result, "scaleSD")
  is_perc_scale <- is.null(mScale) || is.na(mScale) ||
    is.null(sdScale) || is.na(sdScale)
  scale_arg <- if (is_perc_scale) "percentile" else c(mScale, sdScale)
  descend <- isTRUE(attr(object$result, "descend"))

  n_unique_age <- length(unique(age))
  use_group <- n_unique_age == 1L ||
    (length(age) / n_unique_age > 50 && min(table(age)) > 30)

  if (use_group) {
    dat <- data.frame(group = age, raw = score)
    dat <- rankByGroup(
      data    = dat,
      raw     = "raw",
      group   = "group",
      weights = weights,
      scale   = scale_arg,
      descend = descend,
      silent  = TRUE
    )
    norm_scores <- stats::predict(object, dat$group, dat$raw)
  } else {
    dat <- data.frame(age = age, raw = score)
    dat$groups <- getGroups(age)
    width <- diff(range(age)) / length(unique(dat$groups))
    dat <- rankBySlidingWindow(
      data    = dat,
      age     = "age",
      raw     = "raw",
      width   = width,
      weights = weights,
      scale   = scale_arg,
      descend = descend,
      silent  = TRUE
    )
    norm_scores <- stats::predict(object, dat$age, dat$raw)
  }

  norm_manifest <- if (identical(scale_arg, "percentile")) dat$normValue * 100 else dat$normValue
  list(
    R2   = stats::cor(norm_scores, norm_manifest, use = "pairwise.complete.obs")^2,
    rmse = sqrt(mean((norm_scores - norm_manifest)^2, na.rm = TRUE)),
    bias = mean(norm_scores - norm_manifest, na.rm = TRUE)
  )
}


#' Shared ggplot2 percentile plot builder for all parametric models
#'
#' @param model Fitted parametric model object.
#' @param args List of arguments from \code{plot.cnorm*(x, ...)}.
#' @param title Plot title string.
#' @param quantile_fn Function \code{function(pred_ages, q_probs)} returning an
#'   \code{n_points x length(q_probs)} numeric matrix of raw-score quantiles.
#' @param discrete Logical; draw \code{geom_step} (TRUE) or \code{geom_line} (FALSE).
#' @param y_limits Optional numeric length-2 vector for y-axis limits.
#' @return A \code{ggplot} object.
#' @keywords internal
#' @noRd
.cnorm_plot_parametric <- function(model,
                                   args,
                                   title,
                                   quantile_fn,
                                   discrete = FALSE,
                                   y_limits = NULL) {
  nms <- names(args)
  if (is.null(nms)) nms <- rep("", length(args))
  pos_idx <- which(!nzchar(nms))

  # Support cnorm-style string plot-type selector: plot(m, "norm" | "curves" | "density" | "percentiles")
  if (length(pos_idx) >= 1L && is.character(args[[pos_idx[1L]]]) &&
      length(args[[pos_idx[1L]]]) == 1L) {
    ptype <- tolower(trimws(args[[pos_idx[1L]]]))
    rest  <- args[-pos_idx[1L]]
    if (ptype == "norm") {
      return(do.call(plotNorm, c(list(model = model), rest)))
    } else if (ptype == "curves") {
      return(do.call(plotNormCurves, c(list(model = model), rest)))
    } else if (ptype == "density") {
      return(do.call(plotDensity, c(list(model = model), rest)))
    } else if (ptype == "percentiles") {
      args <- rest
      nms  <- names(args)
      if (is.null(nms)) nms <- rep("", length(args))
      pos_idx <- which(!nzchar(nms))
    } else {
      stop("Unknown plot type '", ptype, "' for parametric models. ",
           "Supported types are: 'percentiles', 'norm', 'curves', and 'density'.",
           call. = FALSE)
    }
  }

  pos <- args[pos_idx]

  age         <- if ("age"         %in% nms) args$age         else if (length(pos) >= 1L) pos[[1L]] else NULL
  score       <- if ("score"       %in% nms) args$score       else if (length(pos) >= 2L) pos[[2L]] else NULL
  weights     <- if ("weights"     %in% nms) args$weights     else NULL
  percentiles <- if ("percentiles" %in% nms) args$percentiles else c(0.025, 0.1, 0.25, 0.5, 0.75, 0.9, 0.975)
  points      <- if ("points"      %in% nms) args$points      else TRUE

  if (is.null(age) && is.null(score) && !is.null(model$data)) {
    age   <- model$data$age
    score <- model$data$score
    if (is.null(weights) && "weights" %in% colnames(model$data)) {
      weights <- model$data$weights
    }
  }

  if (is.null(age) || is.null(score)) {
    stop("Please provide 'age' and 'score' vectors.", call. = FALSE)
  }
  if (length(age) != length(score)) {
    stop("Length of 'age' and 'score' must be the same.", call. = FALSE)
  }
  if (!is.null(weights) && length(weights) != length(age)) {
    stop("Length of 'weights' must match length of 'age' and 'score'.", call. = FALSE)
  }

  data <- data.frame(age = age, score = score)
  data$w <- if (is.null(weights)) rep(1, nrow(data)) else weights

  keep <- is.finite(data$age) & is.finite(data$score) &
    is.finite(data$w) & (data$w > 0)
  if (!all(keep)) {
    message("Vector(s) contained non-finite or non-positive weight values. ",
            "These cases will be excluded from plotting.")
    data <- data[keep, , drop = FALSE]
  }
  if (nrow(data) == 0L) {
    stop("No valid observations with positive weights remain for plotting.", call. = FALSE)
  }
  age <- data$age

  descend <- isTRUE(attr(model$result, "descend"))
  q_probs <- if (descend) 1 - percentiles else percentiles
  NAMES   <- paste0("PR", percentiles * 100)

  n_points  <- 100L
  age_range <- range(age)
  pred_ages <- seq(age_range[1L], age_range[2L], length.out = n_points)

  q_mat <- quantile_fn(pred_ages, q_probs)
  if (is.null(dim(q_mat))) {
    q_mat <- matrix(q_mat, nrow = n_points, ncol = length(percentiles))
  }

  plot_data_long <- data.frame(
    age        = rep(pred_ages, times = length(percentiles)),
    value      = as.vector(q_mat),
    percentile = factor(rep(NAMES, each = n_points), levels = NAMES)
  )

  data$group <- .cnorm_age_groups(age)
  manifest_mat <- do.call("rbind", lapply(split(data, data$group), function(df) {
    c(age = stats::weighted.mean(df$age, w = df$w),
      weighted.quantile(df$score, probs = q_probs, weights = df$w))
  }))
  n_grp <- nrow(manifest_mat)
  manifest_data_long <- data.frame(
    age        = rep(manifest_mat[, 1L], times = length(percentiles)),
    value      = as.vector(manifest_mat[, -1L, drop = FALSE]),
    percentile = factor(rep(NAMES, each = n_grp), levels = NAMES)
  )

  p <- ggplot()
  if (isTRUE(points)) {
    p <- p + geom_point(
      data  = data,
      aes(x = .data$age, y = .data$score),
      alpha = 0.2,
      size  = 0.6
    )
  }

  if (isTRUE(discrete)) {
    p <- p + geom_step(
      data      = plot_data_long,
      aes(x = .data$age, y = .data$value, color = .data$percentile),
      direction = "mid",
      linewidth = 0.6,
      na.rm     = TRUE
    )
  } else {
    p <- p + geom_line(
      data      = plot_data_long,
      aes(x = .data$age, y = .data$value, color = .data$percentile),
      linewidth = 0.6,
      na.rm     = TRUE
    )
  }

  p <- p +
    geom_point(
      data  = manifest_data_long,
      aes(x = .data$age, y = .data$value, color = .data$percentile),
      size  = 2,
      shape = 18,
      na.rm = TRUE
    ) +
    theme_minimal() +
    labs(
      title = title,
      x     = "Age",
      y     = "Score",
      color = "Percentile"
    ) +
    scale_color_manual(
      values = stats::setNames(rainbow(length(percentiles)), NAMES),
      breaks = NAMES,
      labels = paste0(percentiles * 100, "%")
    ) +
    guides(color = guide_legend(override.aes = list(
      linetype = rep("solid", length(NAMES)),
      shape    = rep(18, length(NAMES))
    ))) +
    theme(
      plot.title       = element_text(hjust = 0.5, size = 16, face = "bold"),
      plot.subtitle    = element_text(hjust = 0.5, size = 12),
      axis.title       = element_text(size = 12, face = "bold"),
      axis.title.x     = element_text(margin = margin(t = 10)),
      axis.title.y     = element_text(margin = margin(r = 10)),
      axis.text        = element_text(size = 10),
      legend.position  = "right",
      legend.title     = element_text(size = 12, face = "bold"),
      legend.text      = element_text(size = 10),
      panel.grid.major = element_line(color = "gray90"),
      panel.grid.minor = element_line(color = "gray95")
    )

  if (!is.null(y_limits)) {
    p <- p + scale_y_continuous(limits = y_limits)
  }
  p
}

# ---------------------------------------------------------------------------
# Shared parallel / sequential grid-search runner for autoselect.*()
# ---------------------------------------------------------------------------

#' Run a parallel (with dev-mode fallback) or sequential candidate grid search
#'
#' @param pairs List of candidate parameter vectors.
#' @param fit_worker Worker function taking one candidate vector and returning a result list.
#' @param report_fn Function printing one candidate result.
#' @param check_fns Character vector of cNORM function names to probe on workers.
#' @param export_vars Character vector of variable names to export from \code{export_env}.
#' @param export_env Environment containing \code{export_vars}.
#' @param parallel Logical; attempt parallel execution.
#' @param n_cores Optional core count (defaults to logical cores minus one).
#' @param verbose Logical; print progress.
#' @return List of result records (one per candidate).
#' @keywords internal
#' @noRd
.cnorm_grid_search <- function(pairs,
                               fit_worker,
                               report_fn,
                               check_fns = character(0),
                               export_vars = character(0),
                               export_env = parent.frame(),
                               parallel = TRUE,
                               n_cores = NULL,
                               verbose = TRUE) {
  say <- function(...) {
    if (verbose) { cat(..., sep = ""); utils::flush.console() }
  }

  use_parallel <- FALSE
  cl <- NULL
  is_dev_loaded <- "devtools_shims" %in% search() ||
    exists(".__DEVTOOLS__", envir = asNamespace("cNORM"))

  if (isTRUE(parallel) && !is_dev_loaded && length(pairs) > 1L) {
    avail <- tryCatch(parallel::detectCores(logical = TRUE), error = function(e) 1L)
    if (is.na(avail)) avail <- 1L
    if (is.null(n_cores)) n_cores <- max(1L, avail - 1L)
    n_cores <- max(1L, min(as.integer(n_cores), length(pairs), avail))

    if (n_cores > 1L) {
      cl <- tryCatch(parallel::makeCluster(n_cores), error = function(e) NULL)
      if (!is.null(cl)) {
        worker_ok <- tryCatch({
          res <- parallel::clusterCall(cl, function(fns) {
            requireNamespace("cNORM", quietly = TRUE) &&
              all(vapply(fns, exists, logical(1), envir = asNamespace("cNORM")))
          }, check_fns)
          all(vapply(res, isTRUE, logical(1)))
        }, error = function(e) FALSE)

        if (worker_ok) {
          use_parallel <- TRUE
          on.exit(try(parallel::stopCluster(cl), silent = TRUE), add = TRUE)
          if (length(export_vars) > 0L) {
            parallel::clusterExport(cl, varlist = export_vars, envir = export_env)
          }
          say(sprintf("Parallel mode: using %d cores.\n", n_cores))
        } else {
          try(parallel::stopCluster(cl), silent = TRUE); cl <- NULL
          say("Note: cNORM is not installed in the worker library path. ",
              "Falling back to sequential execution.\n")
        }
      }
    }
  } else if (isTRUE(parallel) && is_dev_loaded && length(pairs) > 1L) {
    say("Note: cNORM is loaded via devtools::load_all(); ",
        "running sequentially to use in-memory code.\n")
  }

  say(sprintf("Evaluating %d model%s ...\n",
              length(pairs), if (length(pairs) == 1L) "" else "s"))

  results <- vector("list", length(pairs))
  idx <- 0L
  if (use_parallel) {
    chunks <- split(pairs, ceiling(seq_along(pairs) / n_cores))
    for (chunk in chunks) {
      chunk_res <- parallel::parLapply(cl, chunk, fit_worker)
      for (r in chunk_res) {
        idx <- idx + 1L
        results[[idx]] <- r
        report_fn(r)
      }
    }
  } else {
    for (p in pairs) {
      r <- fit_worker(p)
      idx <- idx + 1L
      results[[idx]] <- r
      report_fn(r)
    }
  }

  results
}

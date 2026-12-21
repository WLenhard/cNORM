# ===========================================================================
# s3methods.R - Unified S3 methods & cross-family dispatchers for cNORM
# ===========================================================================

#' Resolve age / score inputs for predict() methods
#'
#' Supports:
#'   1. predict(m)                              -> in-sample object$data
#'   2. predict(m, newdata = df) or predict(m, df) -> columns from data.frame
#'   3. predict(m, age, score, ...)             -> positional or named vectors
#' @keywords internal
#' @noRd
.cnorm_extract_predict_args <- function(object, args,
                                        allowed_types = c("norm", "z", "percentile"),
                                        default_range = 3) {
  nms <- names(args)
  if (is.null(nms)) nms <- rep("", length(args))
  pos <- args[!nzchar(nms)]

  newdata <- if ("newdata" %in% nms) args$newdata else NULL
  if (is.null(newdata) && length(pos) == 1L && is.data.frame(pos[[1L]])) {
    newdata <- pos[[1L]]
    pos <- list()
  }

  type <- if ("type" %in% nms) match.arg(args$type, allowed_types) else allowed_types[1L]

  age <- if ("age" %in% nms) args$age else if (length(pos) >= 1L) pos[[1L]] else NULL

  if (type == "raw") {
    score <- if ("norm" %in% nms) {
      args$norm
    } else if ("score" %in% nms) {
      args$score
    } else if (length(pos) >= 2L) {
      pos[[2L]]
    } else {
      NULL
    }
  } else {
    score <- if ("score" %in% nms) {
      args$score
    } else if ("raw" %in% nms) {
      args$raw
    } else if (length(pos) >= 2L) {
      pos[[2L]]
    } else {
      NULL
    }
  }

  range <- if ("range" %in% nms) {
    args$range
  } else if (length(pos) >= 3L) {
    pos[[3L]]
  } else {
    default_range
  }

  if (!is.na(default_range)) {
    if (is.null(range)) range <- Inf
    if (!is.numeric(range) || length(range) != 1L || is.na(range) || range <= 0) {
      stop("'range' must be a single positive number (or NULL / Inf).", call. = FALSE)
    }
  }

  if (!is.null(newdata)) {
    if (!is.data.frame(newdata)) {
      newdata <- as.data.frame(newdata)
    }
    pred_candidates <- unique(c(object$var_names$predictor, "age", "group"))
    resp_candidates <- if (type == "raw") {
      c("norm", "normValue")
    } else {
      unique(c(object$var_names$response, "score", "raw"))
    }

    pred_col <- pred_candidates[pred_candidates %in% colnames(newdata)][1L]
    resp_col <- resp_candidates[resp_candidates %in% colnames(newdata)][1L]

    if (is.null(age) && !is.na(pred_col))   age   <- newdata[[pred_col]]
    if (is.null(score) && !is.na(resp_col)) score <- newdata[[resp_col]]
  } else if (is.null(age) && is.null(score) && !is.null(object$data)) {
    if (isTaylor(object)) {
      m <- object$model
      score <- if (type == "raw") object$data$normValue else object$data[[m$raw]]
      if (isTRUE(m$useAge)) {
        age_col <- if ("age" %in% colnames(object$data) && is.numeric(object$data[["age"]])) {
          "age"
        } else {
          m$age %||% attr(object$data, "age") %||% attr(object$data, "group")
        }
        age <- object$data[[age_col]]
      } else {
        age <- rep(0, nrow(object$data))
      }
    } else {
      age   <- object$data$age
      score <- object$data$score
    }
  }

  list(age = age, score = score, range = range, type = type, newdata = newdata)
}



#' Compute symmetric inverse Hessian with named dimensions
#' @keywords internal
#' @noRd
.cnorm_hessian_vcov <- function(hessian, param_names) {
  p <- length(param_names)
  na_mat <- matrix(NA_real_, nrow = p, ncol = p,
                   dimnames = list(param_names, param_names))
  if (is.null(hessian)) {
    warning("Hessian matrix is not available; returning NA covariance matrix.")
    return(na_mat)
  }
  V <- tryCatch({
    H <- (hessian + t(hessian)) / 2
    inv <- solve(H)
    inv <- (inv + t(inv)) / 2
    dimnames(inv) <- list(param_names, param_names)
    inv
  }, error = function(e) {
    warning("Could not invert Hessian matrix; returning NA covariance matrix.")
    na_mat
  })
  V
}


# ---------------------------------------------------------------------------
# Cross-family dispatchers (diagnostics, normTable, plotCnorm)
# ---------------------------------------------------------------------------

#' Model diagnostics for cNORM models
#'
#' Computes diagnostic and fit statistics for fitted cNORM models across all
#' parametric families (\code{cnormBetaBinomial}, \code{cnormBetaBinomial2},
#' \code{cnormShash}, \code{cnormCMP}, \code{cnormNormal}) as well as
#' distribution-free Taylor polynomial models (\code{cnorm}).
#'
#' @param model A fitted model object from \code{\link{cnorm}} or any
#'   \code{cnorm.*} constructor.
#' @param ... Further arguments (e.g., \code{age}, \code{score}, \code{weights})
#'   passed to the family-specific diagnostics function.
#' @return A list of model diagnostic metrics.
#' @export
#' @family model
diagnostics <- function(model, ...) {
  if (isBeta(model)) {
    diagnostics.betabinomial(model, ...)
  } else if (isSHASH(model)) {
    diagnostics.shash(model, ...)
  } else if (isCMP(model)) {
    diagnostics.cmp(model, ...)
  } else if (isNormal(model)) {
    diagnostics.normal(model, ...)
  } else if (isTaylor(model) || inherits(model, "cnormModel")) {
    m <- if (isTaylor(model)) model$model else model
    n_obs <- if (isTaylor(model)) nrow(model$data) else length(m$fitted.values)
    n_terms <- length(m$coefficients) - 1L
    adj_r2 <- if (!is.null(m$subsets) && !is.null(m$ideal.model)) {
      m$subsets$adjr2[m$ideal.model]
    } else {
      NA_real_
    }
    bic <- if (!is.null(m$subsets) && !is.null(m$ideal.model)) {
      m$subsets$bic[m$ideal.model]
    } else {
      NA_real_
    }
    list(
      type = "cnorm",
      n_obs = n_obs,
      n_terms = n_terms,
      n_params = length(m$coefficients),
      adj_R2 = adj_r2,
      rmse_raw = m$rmse,
      BIC = bic,
      consistent = !isTRUE(checkConsistency(m, silent = TRUE)),
      averaged = isTRUE(m$averaged),
      coefficients = m$coefficients
    )
  } else {
    stop("No diagnostics available for objects of class '", class(model)[1], "'.")
  }
}

#' Generate norm tables for all model types
#'
#' Convenience dispatcher that generates norm tables for any fitted cNORM model
#' (\code{cnorm}, \code{cnormModel}, \code{cnormBetaBinomial},
#' \code{cnormBetaBinomial2}, \code{cnormShash}, \code{cnormCMP}, or
#' \code{cnormNormal}). Accepts either the classical argument order
#' \code{normTable(A, model, ...)} or the model-first order
#' \code{normTable(model, A, ...)} (including named \code{ages = ...}).
#'
#' @param A Age / grouping value(s), or a fitted model object (if using model-first order).
#' @param model A fitted model object, or age / grouping value(s) (if \code{A} is the model).
#' @param ... Further arguments passed to the family-specific implementation
#'   (e.g., \code{start}/\code{end} or \code{minRaw}/\code{maxRaw}, \code{step},
#'   \code{minNorm}, \code{maxNorm}, \code{range}, \code{CI}, \code{reliability},
#'   \code{pretty}, \code{mid_p}).
#' @return A data frame (single age for Taylor models) or a named list of data frames
#'   (one per age).
#' @seealso \code{\link{rawTable}}, \code{\link{normTable.betabinomial}},
#'   \code{\link{normTable.normal}}, \code{\link{normTable.cmp}},
#'   \code{\link{normTable.shash}}
#' @export
#' @family model
normTable <- function(A, model = NULL, ...) {
  dots <- list(...)

  if (missing(A)) {
    if ("ages" %in% names(dots)) {
      A <- dots$ages
      dots$ages <- NULL
    } else if (!is.null(model) &&
               ((isTaylor(model) && !isTRUE(model$model$useAge)) ||
                (inherits(model, "cnormModel") && !isTRUE(model$useAge)))) {
      A <- 0
    } else {
      stop("Please provide numeric age/group value(s) together with the model.",
           call. = FALSE)
    }
  } else if (isCnormFit(A) || inherits(A, "cnormModel")) {
    if (is.numeric(model)) {
      tmp <- A; A <- model; model <- tmp
    } else if (is.null(model) && "ages" %in% names(dots)) {
      model <- A
      A <- dots$ages
      dots$ages <- NULL
    } else if (is.null(model) &&
               ((isTaylor(A) && !isTRUE(A$model$useAge)) ||
                (inherits(A, "cnormModel") && !isTRUE(A$useAge)))) {
      model <- A
      A <- 0
    } else {
      stop("Please provide numeric age/group value(s) together with the model.",
           call. = FALSE)
    }
  }

  if (is.null(model)) {
    stop("Please provide a fitted cNORM model object.", call. = FALSE)
  }

  if (isParametric(model) && (!is.numeric(A) || length(A) == 0L || any(!is.finite(A)))) {
    stop("'ages' must be a non-empty vector of finite numbers.", call. = FALSE)
  }

  if (isBeta(model)) {
    do.call(normTable.betabinomial, c(list(model = model, ages = A), dots))
  } else if (isSHASH(model)) {
    do.call(normTable.shash, c(list(model = model, ages = A), dots))
  } else if (isCMP(model)) {
    do.call(normTable.cmp, c(list(model = model, ages = A), dots))
  } else if (isNormal(model)) {
    do.call(normTable.normal, c(list(model = model, ages = A), dots))
  } else {
    do.call(.normTable_taylor, c(list(A = A, model = model), dots))
  }
}

#' General convenience plotting function
#'
#' @param x a cnorm object
#' @param y The type of plot as a string or index: 'raw' (1), 'norm' (2),
#' 'curves' (3), 'percentiles' (4), 'density' (5), 'series' (6),
#' 'subset' (7) or 'derivative' (8). Defaults to 'percentiles'.
#' @param ... additional parameters for the specific plotting function
#'
#' @export
plotCnorm <- function(x, y, ...) {
  if (!isTaylor(x)) {
    message("Please provide a cnorm object as x.")
    return(invisible(NULL))
  }
  if (!is.character(y) && !is.numeric(y)) {
    message("y must be a plot-type string or integer index.")
    return(invisible(NULL))
  }
  if (y == "raw"         || y == 1)
    plotRaw(x, ...)
  else if (y == "norm"        || y == 2)
    plotNorm(x, ...)
  else if (y == "curves"      || y == 3)
    plotNormCurves(x, ...)
  else if (y == "percentiles" || y == 4)
    plotPercentiles(x, ...)
  else if (y == "density"     || y == 5)
    plotDensity(x, ...)
  else if (y == "series"      || y == 6)
    plotPercentileSeries(x, ...)
  else if (y == "subset"      || y == 7)
    plotSubset(x, ...)
  else if (y == "derivative"  || y == 8)
    plotDerivative(x, ...)
  else
    stop("Unknown plot type")
}


# ---------------------------------------------------------------------------
# Base generics for cnorm (Taylor polynomial)
# ---------------------------------------------------------------------------

#' @rdname printSubset
#' @export
print.cnorm <- function(x, ...) {
  print(printSubset(x, ...))
  invisible(x)
}


#' @rdname modelSummary
#' @export
summary.cnorm <- function(object, ...) modelSummary(object, ...)

#' @rdname plotCnorm
#' @export
plot.cnorm <- function(x, y = "percentiles", ...) {
  plotCnorm(x, y, ...)
}

#' Predict Norm Scores, z-Scores, Percentiles, or Raw Scores for a Taylor cnorm Model
#'
#' S3 \code{predict} method for distribution-free \code{cnorm} objects, bringing
#' them in line with the parametric model families. Accepts positional
#' \code{(age, score)}, named \code{age}/\code{score}, a \code{newdata} data frame,
#' or zero arguments (in-sample predictions on \code{object$data}).
#'
#' @param object A fitted model object of class \code{"cnorm"}.
#' @param ... Additional arguments:
#'   \itemize{
#'     \item \code{age}: Numeric vector of ages/groups (optional for conventional norming).
#'     \item \code{score}: Numeric vector of raw scores (or norm scores when \code{type = "raw"}).
#'     \item \code{norm}: Alias for \code{score} when \code{type = "raw"}.
#'     \item \code{newdata}: Optional data frame containing predictor and response columns.
#'     \item \code{type}: Output type: \code{"norm"} (default; norm scores on the model's scale),
#'       \code{"z"} (standardized z-scores), \code{"percentile"} (percentile ranks 0-100),
#'       or \code{"raw"} (predicted raw scores from norm scores via \code{\link{predictRaw}}).
#'     \item \code{minNorm, maxNorm, minRaw, maxRaw, force, silent}: Passed to
#'       \code{\link{predictNorm}} or \code{\link{predictRaw}}.
#'   }
#' @return A numeric vector of predictions.
#' @export
#' @family predict
predict.cnorm <- function(object, ...) {
  if (!isTaylor(object)) {
    stop("Wrong object. Please provide an object of class 'cnorm'.")
  }

  args <- list(...)
  m <- object$model

  parsed <- .cnorm_extract_predict_args(
    object,
    args,
    allowed_types = c("norm", "z", "percentile", "raw"),
    default_range = NA_real_
  )
  age   <- parsed$age
  score <- parsed$score
  type  <- parsed$type

  # Conventional norming: age is unused (defaults to 0)
  if (!isTRUE(m$useAge) && is.null(age) && !is.null(score)) {
    age <- rep(0, length(score))
  }

  if (type == "raw") {
    if (is.null(score)) {
      stop("For type = 'raw', please provide norm scores via 'norm' (or a 'norm'/'normValue' column in 'newdata').",
           call. = FALSE)
    }
    if (is.null(age)) {
      stop("Please provide 'age' (or a predictor column in 'newdata').", call. = FALSE)
    }
    minRaw <- if ("minRaw" %in% names(args)) args$minRaw else m$minRaw
    maxRaw <- if ("maxRaw" %in% names(args)) args$maxRaw else m$maxRaw
    return(predictRaw(norm = score, age = age, coefficients = object,
                      minRaw = minRaw, maxRaw = maxRaw))
  }

  if (is.null(age) || is.null(score)) {
    stop("Please provide 'age' and 'score' (or 'newdata').")
  }

  minNorm <- if ("minNorm" %in% names(args)) args$minNorm else NULL
  maxNorm <- if ("maxNorm" %in% names(args)) args$maxNorm else NULL
  force   <- if ("force"   %in% names(args)) args$force   else TRUE
  silent  <- if ("silent"  %in% names(args)) args$silent  else TRUE

  norm_vals <- predictNorm(
    raw     = score,
    A       = age,
    model   = object,
    minNorm = minNorm,
    maxNorm = maxNorm,
    force   = force,
    silent  = silent
  )

  if (type == "norm") {
    return(norm_vals)
  }

  scM  <- m$scaleM %||% attr(object$data, "scaleMean", exact = TRUE)
  scSD <- m$scaleSD %||% attr(object$data, "scaleSD", exact = TRUE)

  if (is.null(scM) || is.na(scM) || is.null(scSD) || is.na(scSD)) {
    if (type == "percentile") return(norm_vals * 100)
    return(stats::qnorm(pmin(pmax(norm_vals, 1e-12), 1 - 1e-12)))
  }

  z_vals <- (norm_vals - scM) / scSD
  if (type == "z") return(z_vals)
  stats::pnorm(z_vals) * 100
}


# ---------------------------------------------------------------------------
# print() methods for Beta-Binomial models
# ---------------------------------------------------------------------------

#' Print method for Beta-Binomial model objects
#'
#' @param x A \code{cnormBetaBinomial} or \code{cnormBetaBinomial2} object.
#' @param ... Additional arguments (unused).
#' @export
print.cnormBetaBinomial <- function(x, ...) {
  cat("Beta-Binomial Regression Model for Continuous Norming\n")
  cat("=====================================================\n\n")

  if (inherits(x, "cnormBetaBinomial2")) {
    cat("Mode: 2 (direct alpha / beta modeling)\n")
    cat("- Alpha polynomial degree:", x$alpha_degree, "\n")
    cat("- Beta polynomial degree:", x$beta_degree, "\n")
  } else {
    cat("Mode: 1 (mu / sigma approximation)\n")
    cat("- Location (mu) polynomial degree:", x$mu, "\n")
    cat("- Scale (sigma) polynomial degree:", x$sigma, "\n")
  }
  cat("- Maximum score (n):", attr(x$result, "max"), "\n")
  if (isTRUE(attr(x$result, "descend"))) {
    cat("- Direction: Descending (lower raw scores = higher norm scores)\n")
  }
  cat("\n")

  cat("Sample size:", attr(x$result, "N"), "\n")
  cat("Age range:", attr(x$result, "ageMin"), "to", attr(x$result, "ageMax"), "\n\n")

  cat("Optimization:\n")
  cat("- Convergence:", ifelse(x$result$convergence == 0, "Successful", "Failed"), "\n")
  cat("- Log-likelihood:", -x$result$value, "\n")
  cat("- AIC:", 2 * length(x$result$par) + 2 * x$result$value, "\n")
  invisible(x)
}


#' @rdname print.cnormBetaBinomial
#' @export
print.cnormBetaBinomial2 <- print.cnormBetaBinomial


# ---------------------------------------------------------------------------
# coef() methods across all 6 model classes
# ---------------------------------------------------------------------------

#' Extract Model Coefficients from cNORM Models
#'
#' Returns the named vector of estimated regression coefficients for any fitted
#' cNORM model (\code{cnorm}, \code{cnormBetaBinomial}, \code{cnormBetaBinomial2},
#' \code{cnormNormal}, \code{cnormShash}, or \code{cnormCMP}).
#'
#' @param object A fitted cNORM model object.
#' @param ... Not used.
#' @return A named numeric vector of estimated parameters.
#' @name coef.cnormFit
#' @export
coef.cnorm <- function(object, ...) {
  object$model$coefficients
}

#' @rdname coef.cnormFit
#' @export
coef.cnormBetaBinomial <- function(object, ...) {
  nms <- c(
    paste0("beta_",  seq_along(object$beta_est)  - 1L),
    paste0("gamma_", seq_along(object$gamma_est) - 1L)
  )
  stats::setNames(c(object$beta_est, object$gamma_est), nms)
}

#' @rdname coef.cnormFit
#' @export
coef.cnormBetaBinomial2 <- function(object, ...) {
  nms <- c(
    paste0("alpha_", seq_along(object$alpha_est) - 1L),
    paste0("beta_",  seq_along(object$beta_est)  - 1L)
  )
  stats::setNames(c(object$alpha_est, object$beta_est), nms)
}

#' @rdname coef.cnormFit
#' @export
coef.cnormNormal <- function(object, ...) {
  nms <- c(
    paste0("mu_",         seq_along(object$mu_est)    - 1L),
    paste0("log(sigma)_", seq_along(object$sigma_est) - 1L)
  )
  stats::setNames(c(object$mu_est, object$sigma_est), nms)
}

#' @rdname coef.cnormFit
#' @export
coef.cnormShash <- function(object, ...) {
  nms <- c(
    paste0("mu_",         seq_along(object$mu_est)      - 1L),
    paste0("log(sigma)_", seq_along(object$sigma_est)   - 1L),
    paste0("epsilon_",    seq_along(object$epsilon_est) - 1L)
  )
  est <- c(object$mu_est, object$sigma_est, object$epsilon_est)
  if (!is.null(object$delta_est)) {
    nms <- c(nms, paste0("log(delta)_", seq_along(object$delta_est) - 1L))
    est <- c(est, object$delta_est)
  }
  stats::setNames(est, nms)
}

#' @rdname coef.cnormFit
#' @export
coef.cnormCMP <- function(object, ...) {
  nms <- paste0("log(mu)_", seq_along(object$mu_est) - 1L)
  est <- object$mu_est
  if (!is.null(object$nu_est)) {
    nms <- c(nms, paste0("log(nu)_", seq_along(object$nu_est) - 1L))
    est <- c(est, object$nu_est)
  }
  stats::setNames(est, nms)
}


# ---------------------------------------------------------------------------
# vcov() methods across all 6 model classes
# ---------------------------------------------------------------------------

#' Extract Variance-Covariance Matrix from cNORM Models
#'
#' Returns the estimated variance-covariance matrix of the regression parameters
#' for any fitted cNORM model.
#'
#' @param object A fitted cNORM model object.
#' @param ... Not used.
#' @return A named numeric matrix of parameter covariances.
#' @name vcov.cnormFit
#' @export
vcov.cnorm <- function(object, ...) {
  m <- object$model
  if (isTRUE(m$averaged)) {
    warning("Model coefficients were obtained via BIC-weighted averaging; ",
            "vcov() reflects the union OLS design matrix.")
  }
  m_lm <- m
  class(m_lm) <- "lm"
  stats::vcov(m_lm)
}

#' @rdname vcov.cnormFit
#' @export
vcov.cnormBetaBinomial <- function(object, ...) .cnorm_parametric_vcov(object)

.cnorm_parametric_vcov <- function(object) {
  nms <- names(stats::coef(object))
  if (!is.null(object$vcov)) {
    V <- object$vcov
    dimnames(V) <- list(nms, nms)
    return(V)
  }
  .cnorm_hessian_vcov(object$result$hessian, nms)
}

#' @rdname vcov.cnormFit
#' @export
vcov.cnormBetaBinomial2 <- function(object, ...) .cnorm_parametric_vcov(object)

#' @rdname vcov.cnormFit
#' @export
vcov.cnormNormal <- function(object, ...) .cnorm_parametric_vcov(object)

#' @rdname vcov.cnormFit
#' @export
vcov.cnormShash <- function(object, ...) .cnorm_parametric_vcov(object)



#' @rdname vcov.cnormFit
#' @export
vcov.cnormCMP <- function(object, ...) {
  nms <- names(stats::coef(object))
  p <- length(nms)
  if (is.null(object$vcov)) {
    warning("Covariance matrix is not available for this cnormCMP model.")
    return(matrix(NA_real_, nrow = p, ncol = p, dimnames = list(nms, nms)))
  }
  V <- object$vcov
  dimnames(V) <- list(nms, nms)
  V
}


# ---------------------------------------------------------------------------
# logLik() and nobs() methods (enables AIC() / BIC() natively across families)
# ---------------------------------------------------------------------------

#' Log-Likelihood and Number of Observations for cNORM Models
#'
#' Implements \code{\link[stats]{logLik}} and \code{\link[stats]{nobs}} across
#' all cNORM model classes, enabling base R \code{\link[stats]{AIC}} and
#' \code{\link[stats]{BIC}} directly on fitted objects.
#'
#' @details
#' Note that log-likelihood, AIC, and BIC values are only directly comparable
#' across models sharing the same distributional support and likelihood type:
#' \itemize{
#'   \item Continuous densities: \code{cnormNormal} and \code{cnormShash} are directly comparable.
#'   \item Discrete count/accuracy PMFs: \code{cnormBetaBinomial2}, \code{cnormCMP}, and
#'     \code{poisson} (fitted on the same integer scores) are directly comparable.
#'   \item Distribution-free \code{cnorm} models maximize a Gaussian OLS likelihood on
#'     raw scores given manifest norm scores and are not comparable via AIC/BIC to
#'     parametric distributional models.
#' }
#'
#' @param object A fitted cNORM model object.
#' @param ... Not used.
#' @return A \code{"logLik"} object (for \code{logLik}) or an integer (for \code{nobs}).
#' @name logLik.cnormFit
#' @export
logLik.cnorm <- function(object, ...) {
  m <- object$model
  res <- m$residuals
  n <- length(res)
  w <- if (is.null(m$weights)) rep(1, n) else m$weights
  nz <- w > 0 & is.finite(res)
  n_eff <- sum(nz)
  val <- 0.5 * (sum(log(w[nz])) - n_eff * (log(2 * pi) + 1 - log(n_eff) + log(sum(w[nz] * res[nz]^2))))
  df <- length(m$coefficients) + 1L
  structure(val, nall = n, nobs = n_eff, df = df, class = "logLik")
}

#' @rdname logLik.cnormFit
#' @export
nobs.cnorm <- function(object, ...) {
  as.integer(nrow(object$data))
}

#' @rdname logLik.cnormFit
#' @export
logLik.cnormBetaBinomial <- function(object, ...) {
  structure(
    -object$result$value,
    df   = length(object$result$par),
    nobs = as.integer(attr(object$result, "N")),
    class = "logLik"
  )
}

#' @rdname logLik.cnormFit
#' @export
nobs.cnormBetaBinomial <- function(object, ...) {
  as.integer(attr(object$result, "N"))
}

#' @rdname logLik.cnormFit
#' @export
logLik.cnormBetaBinomial2 <- logLik.cnormBetaBinomial

#' @rdname logLik.cnormFit
#' @export
nobs.cnormBetaBinomial2 <- nobs.cnormBetaBinomial

#' @rdname logLik.cnormFit
#' @export
logLik.cnormNormal <- logLik.cnormBetaBinomial

#' @rdname logLik.cnormFit
#' @export
nobs.cnormNormal <- nobs.cnormBetaBinomial

#' @rdname logLik.cnormFit
#' @export
logLik.cnormShash <- logLik.cnormBetaBinomial

#' @rdname logLik.cnormFit
#' @export
nobs.cnormShash <- nobs.cnormBetaBinomial


# ---------------------------------------------------------------------------
# fitted() methods across all 6 model classes
# ---------------------------------------------------------------------------

#' Extract Fitted Values from cNORM Models
#'
#' Returns model-implied fitted values on the training sample: either predicted
#' raw scores / conditional means (\code{type = "mean"} or \code{"raw"}, treated
#' as synonyms across all model families) or fitted norm scores (\code{type = "norm"}).
#'
#' @param object A fitted cNORM model object.
#' @param type Character string: \code{"raw"} / \code{"mean"} (predicted raw scores
#'   or conditional means), or \code{"norm"} (fitted norm scores).
#' @param ... Additional arguments passed to \code{predict()} when \code{type = "norm"}.
#' @return A numeric vector of fitted values.
#' @name fitted.cnormFit
#' @export
fitted.cnorm <- function(object, type = c("raw", "mean", "norm"), ...) {
  type <- match.arg(type)
  if (type %in% c("raw", "mean")) {
    return(as.numeric(object$model$fitted.values))
  }
  predict.cnorm(object, type = "norm", ...)
}


#' @rdname fitted.cnormFit
#' @export
fitted.cnormBetaBinomial <- function(object, type = c("mean", "raw", "norm"), ...) {
  type <- match.arg(type)
  if (is.null(object$data)) {
    stop("Training data are not stored in this model object.")
  }
  if (type == "norm") {
    return(stats::predict(object, age = object$data$age, score = object$data$score, ...))
  }
  preds <- if (inherits(object, "cnormBetaBinomial2")) {
    predictCoefficients2(object, object$data$age)
  } else {
    predictCoefficients(object, object$data$age)
  }
  as.numeric(preds$mu)
}

#' @rdname fitted.cnormFit
#' @export
fitted.cnormBetaBinomial2 <- fitted.cnormBetaBinomial

#' @rdname fitted.cnormFit
#' @export
fitted.cnormNormal <- function(object, type = c("mean", "raw", "norm"), ...) {
  type <- match.arg(type)
  if (is.null(object$data)) {
    stop("Training data are not stored in this model object.")
  }
  if (type == "norm") {
    return(stats::predict(object, age = object$data$age, score = object$data$score, ...))
  }
  as.numeric(predictCoefficients_normal(object, object$data$age)$mu)
}

#' @rdname fitted.cnormFit
#' @export
fitted.cnormShash <- function(object, type = c("mean", "raw", "norm"), ...) {
  type <- match.arg(type)
  if (is.null(object$data)) {
    stop("Training data are not stored in this model object.")
  }
  if (type == "norm") {
    return(stats::predict(object, age = object$data$age, score = object$data$score, ...))
  }
  u_ages <- unique(object$data$age)
  moms <- predictMoments(object, age = u_ages)
  as.numeric(moms$mean[match(object$data$age, u_ages)])
}

#' @rdname fitted.cnormFit
#' @export
fitted.cnormCMP <- function(object, type = c("mean", "raw", "norm"), ...) {
  type <- match.arg(type)
  if (is.null(object$data)) {
    stop("Training data are not stored in this model object.")
  }
  if (type == "norm") {
    return(stats::predict(object, age = object$data$age, score = object$data$score, ...))
  }
  u_ages <- unique(object$data$age)
  moms <- predictMoments(object, age = u_ages, censor = FALSE)
  as.numeric(moms$mean[match(object$data$age, u_ages)])
}


# ---------------------------------------------------------------------------
# residuals() methods for cnorm, Beta-Binomial, Normal, and SHASH
# (residuals.cnormCMP lives in R/cmp.R)
# ---------------------------------------------------------------------------

#' Extract Residuals from cNORM Models
#'
#' Computes diagnostic residuals across all cNORM model classes. For continuous
#' parametric models (\code{cnormNormal}, \code{cnormShash}), \code{type = "z"}
#' returns exact standard-normal probability integral transform residuals. For
#' discrete parametric models (\code{cnormBetaBinomial}, \code{cnormBetaBinomial2},
#' \code{cnormCMP}), \code{type = "quantile"} returns randomized quantile residuals
#' (Dunn & Smyth, 1996) and \code{type = "z"} returns deterministic mid-p z-scores.
#' When \code{age} and \code{score} are omitted, stored training data (\code{object$data})
#' are used automatically.
#'
#' @param object A fitted cNORM model object.
#' @param age Optional numeric vector of ages (defaults to stored \code{object$data$age}).
#' @param score Optional numeric vector of raw scores (defaults to stored \code{object$data$score}).
#' @param type Residual type:
#'   \itemize{
#'     \item For \code{cnorm}: \code{"response"} (default; raw minus fitted raw) or \code{"z"}
#'       (predicted minus manifest norm z-score).
#'     \item For \code{cnormNormal}, \code{cnormShash}: \code{"z"} (default; exact standard
#'       normal quantile residual) or \code{"response"} (score minus conditional location \code{mu}).
#'     \item For \code{cnormBetaBinomial}, \code{cnormBetaBinomial2}: \code{"quantile"}
#'       (default; Dunn & Smyth randomized quantile residuals), \code{"z"} (mid-p z-scores),
#'       or \code{"response"} (score minus conditional mean).
#'   }
#' @param seed Optional RNG seed for randomized quantile residuals.
#' @param ... Not used.
#' @return A numeric vector of residuals.
#' @references Dunn, P. K., & Smyth, G. K. (1996). Randomized quantile residuals.
#'   \emph{Journal of Computational and Graphical Statistics}, 5(3), 236-244.
#' @name residuals.cnormFit
#' @export
residuals.cnorm <- function(object, type = c("response", "z"), ...) {
  type <- match.arg(type)
  if (type == "response") {
    return(as.numeric(object$model$residuals))
  }
  m <- object$model
  pred_z <- predict.cnorm(object, type = "z")
  scM  <- m$scaleM %||% attr(object$data, "scaleMean")
  scSD <- m$scaleSD %||% attr(object$data, "scaleSD")
  if (is.null(scM) || is.na(scM) || is.null(scSD) || is.na(scSD)) {
    obs_z <- stats::qnorm(pmin(pmax(object$data$normValue, 1e-12), 1 - 1e-12))
  } else {
    obs_z <- (object$data$normValue - scM) / scSD
  }
  as.numeric(pred_z - obs_z)
}

#' @rdname residuals.cnormFit
#' @export
residuals.cnormNormal <- function(object, age = NULL, score = NULL,
                                  type = c("z", "response"), ...) {
  type <- match.arg(type)
  if (is.null(age) && is.null(score) && !is.null(object$data)) {
    age   <- object$data$age
    score <- object$data$score
  }
  if (is.null(age) || is.null(score)) {
    stop("Please provide 'age' and 'score' vectors.")
  }
  if (length(age) != length(score)) {
    stop("The lengths of 'age' and 'score' must be the same.")
  }
  pr <- predictCoefficients_normal(object, age)
  if (type == "response") return(as.numeric(score - pr$mu))
  as.numeric((score - pr$mu) / pr$sigma)
}

#' @rdname residuals.cnormFit
#' @export
residuals.cnormShash <- function(object, age = NULL, score = NULL,
                                 type = c("z", "response"), ...) {
  type <- match.arg(type)
  if (is.null(age) && is.null(score) && !is.null(object$data)) {
    age   <- object$data$age
    score <- object$data$score
  }
  if (is.null(age) || is.null(score)) {
    stop("Please provide 'age' and 'score' vectors.")
  }
  if (length(age) != length(score)) {
    stop("The lengths of 'age' and 'score' must be the same.")
  }
  if (type == "response") {
    cond_mean <- rep(NA_real_, length(age))
    ok_age <- is.finite(age)
    if (any(ok_age)) {
      u_ages <- unique(age[ok_age])
      moms   <- predictMoments(object, age = u_ages)
      cond_mean[ok_age] <- moms$mean[match(age[ok_age], u_ages)]
    }
    return(as.numeric(score - cond_mean))
  }
  pr <- predictCoefficients_shash(object, age)
  # Exact probability integral transform onto N(0, 1) without tail underflow:
  z <- (score - pr$mu) / pr$sigma
  as.numeric(sinh(pr$delta * asinh(z) + pr$epsilon))
}

#' @rdname residuals.cnormFit
#' @export
residuals.cnormBetaBinomial <- function(object, age = NULL, score = NULL,
                                        type = c("quantile", "z", "response"),
                                        seed = NULL, ...) {
  type <- match.arg(type)
  if (is.null(age) && is.null(score) && !is.null(object$data)) {
    age   <- object$data$age
    score <- object$data$score
  }
  if (is.null(age) || is.null(score)) {
    stop("Please provide 'age' and 'score' vectors.")
  }
  if (length(age) != length(score)) {
    stop("The lengths of 'age' and 'score' must be the same.")
  }

  n <- attr(object$result, "max")
  u_ages <- unique(age)
  idx <- match(age, u_ages)
  preds <- if (inherits(object, "cnormBetaBinomial2")) {
    predictCoefficients2(object, u_ages, n)
  } else {
    predictCoefficients(object, u_ages, n)
  }

  if (type == "response") {
    return(as.numeric(score - preds$mu[idx]))
  }

  valid <- is.finite(score) & score >= 0 & score <= n & score == floor(score)
  u <- rep(NA_real_, length(age))

  if (type == "quantile" && !is.null(seed)) {
    has_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    if (has_seed) {
      old_seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
      on.exit(assign(".Random.seed", old_seed, envir = .GlobalEnv), add = TRUE)
    } else {
      on.exit(if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
        rm(".Random.seed", envir = .GlobalEnv)
      }, add = TRUE)
    }
    set.seed(seed)
  }

  for (k in seq_along(u_ages)) {
    rows <- which(idx == k & valid)
    if (length(rows) == 0L) next
    dist <- bb_distribution(preds$a[k], preds$b[k], n)
    sc_idx <- score[rows] + 1L
    pmf <- dist$Px[sc_idx]
    cdf_prev <- dist$cum[sc_idx] - pmf
    if (type == "quantile") {
      u[rows] <- cdf_prev + stats::runif(length(rows)) * pmf
    } else {
      u[rows] <- cdf_prev + 0.5 * pmf
    }
  }
  stats::qnorm(pmin(pmax(u, 1e-12), 1 - 1e-12))
}

#' @rdname residuals.cnormFit
#' @export
residuals.cnormBetaBinomial2 <- residuals.cnormBetaBinomial

#' Internal function for retrieving regression function coefficients at specific
#' age
#'
#' The function is an inline for searching zeros in the inverse regression
#' function. It collapses the regression function at a specific age and
#' simplifies the coefficients. Optimized version of the prior 'calcPolyInLBase'
#' @param raw The raw value (subtracted from the intercept)
#' @param age The age
#' @param coeff The cNORM regression model coefficients
#' @param k The cNORM regression model power parameter
#'
#' @return The coefficients
calcPolyInLBase2 <- function(raw, age, coeff, k) {
  nam <- names(coeff)
  coeff <- as.numeric(coeff)

  # use regex to identify powers of A
  positionsA <- regexpr("A\\d", nam)
  positionsA[positionsA == -1] <- 0
  powerA <- as.numeric(gsub("A", "", regmatches(nam, positionsA)))
  powerA[is.na(powerA)] <- 0

  # modify coefficients by powers of A
  coeff <- coeff * (age^powerA)

  # use regex to identify powers of L
  positionsL <- rep("", length(nam))
  indices <- grep("^L", nam)
  positionsL[indices] <- substr(nam[indices], start=2, stop=2)
  positionsL[positionsL==""] <- "0"
  positionsL <- as.numeric(positionsL)
  coefficients <- rep(0, k + 1)

  # iterate through coefficients
  for(j in 0:k)
    coefficients[j + 1] <- sum(coeff[positionsL==j])

  coefficients[1] <-  coefficients[1] - raw
  return(coefficients)
}


predictNormByRoots <- function(raw, age, model,
                               minNorm, maxNorm,
                               polynom = NULL,
                               force = TRUE) {

  # Build the polynomial in L (norm) at the requested age.
  if (is.null(polynom)) {
    polynomForPrediction <- calcPolyInLBase2(
      raw   = raw,
      age   = age,
      coeff = model$coefficients,
      k     = model$k
    )
  } else {
    polynomForPrediction    <- polynom
    polynomForPrediction[1] <- polynomForPrediction[1] - raw
  }

  # Guard against degenerate polynomials (e.g. intercept-only models).
  if (length(polynomForPrediction) < 2L ||
      all(polynomForPrediction[-1L] == 0)) {
    return(NA_real_)
  }

  # Real roots only.
  roots  <- polyroot(polynomForPrediction)
  output <- Re(roots[abs(Im(roots)) < 1e-7])

  # Single in-range real root: done.
  if (length(output) == 1L && output >= minNorm && output <= maxNorm) {
    return(output)
  }

  # Direction of search: which side of the model's prediction at the scale center
  # is `raw` on? IMPORTANT: do NOT clip, otherwise the comparison flips near
  # the clipping boundary. Respect `descend` (lower raw = higher norm score).
  center_norm <- if (!is.null(model$scaleM) && is.finite(model$scaleM)) {
    model$scaleM
  } else {
    (minNorm + maxNorm) / 2
  }
  raw_at_center <- predictRaw(center_norm, age, model$coefficients)

  if (raw == raw_at_center) {
    return(center_norm)
  }

  descend <- isTRUE(model$descend)
  above_center <- if (descend) raw < raw_at_center else raw > raw_at_center

  if (above_center) {
    output <- output[output > center_norm & output <= maxNorm]
  } else {
    output <- output[output < center_norm & output >= minNorm]
  }

  if (length(output) == 1L) {
    return(output)
  } else if (length(output) > 1L) {
    # Multiple plausible roots: take the one closest to the scale center.
    return(output[which.min((output - center_norm)^2)])
  }

  # ------------------------------------------------------------------
  # Fallback: numerical search. optimize() always returns a value in
  # [minNorm, maxNorm], so we judge success by the objective residual.
  # ------------------------------------------------------------------
  functionToMinimize <- function(norm) {
    currentRawValue <- predictRaw(norm = norm, age = age,
                                  coefficients = model$coefficients)
    (currentRawValue - raw)^2
  }

  optimum <- optimize(functionToMinimize,
                      lower = minNorm, upper = maxNorm,
                      tol   = .Machine$double.eps^0.5)

  raw_residual_tol <- 1e-3

  if (sqrt(optimum$objective) <= raw_residual_tol) {
    return(optimum$minimum)
  }

  # The raw score is not reachable on [minNorm, maxNorm] at this age.
  msg <- paste0("No plausible norm score available for raw = ", raw,
                " at age ", age, "; ")

  if (!force) {
    warning(msg, "returning NA.")
    return(NA_real_)
  }

  # force = TRUE: clip to the bound on the side of the distribution
  # that the raw score lies on.
  if (above_center) {
    return(maxNorm)
  } else {
    return(minNorm)
  }
}

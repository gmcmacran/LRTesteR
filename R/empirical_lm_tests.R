#' Nonparametric test for coefficients of a linear model.
#'
#' @param formula a formula for the linear model, as in \code{\link[stats]{lm}}.
#' @param data a data frame containing the variables in `formula`.
#' @param b0 a numeric vector of hypothesized values, one for each entry of `param`.
#' @param param coefficients to test, given by name (character) or by position
#' (numeric, 1-based) in the fitted model.
#' @param alternative a character string specifying the alternative hypothesis, must be one of "two.sided" (default), "greater" or "less".
#' One-sided alternatives are only supported when a single coefficient is tested.
#' @param conf.level confidence level of the likelihood interval.
#' @return An S3 class containing the test statistic, p value, likelihood based confidence interval, and alternative
#' hypothesis. The confidence interval is computed only when a single
#' coefficient is tested; otherwise it is c(NA, NA).
#' @source \itemize{
#' \item Owen. Empirical Likelihood. Chapman & Hall/CRC.
#' \item \url{https://www.statsmodels.org/stable/emplike.html}
#' }
#' @details
#' The model is fitted with \code{\link[stats]{lm}}, so complete cases
#' are used by default. The estimating equations are x_i * (y_i - x_i' beta)
#' for each observation, as in OLSResults.el_test in statsmodels with
#' stochastic regressors. The coefficients named in `param` are held at
#' `b0` and the remaining coefficients are profiled out by optimization
#' in units of their least squares standard errors. The test statistic
#' is asymptotically chi-square with degrees of freedom equal to the
#' number of tested coefficients under the null. A formula without an
#' intercept (for example \code{y ~ x + 0}) is the regression-through-
#' the-origin model and is tested the same way.
#'
#' When a single coefficient is tested, its confidence interval is
#' obtained by inverting the test. An endpoint that cannot be bracketed
#' is NA. When several coefficients are tested no one-dimensional
#' interval is defined and c(NA, NA) is returned.
#'
#' A hypothesis outside the convex hull of the estimating equations has
#' no positive weights meeting it; the statistic is then Inf and the
#' p-value is 0. If the optimization over the nuisance coefficients
#' fails mechanically, an error is raised rather than returning a
#' statistic from an unsuccessful search.
#' @examples
#' library(LRTesteR)
#'
#' # Null is true
#' set.seed(1)
#' dat <- data.frame(y = rnorm(50), x = rnorm(50))
#' empirical_lm_test(y ~ x, data = dat, b0 = 0, param = "x")
#'
#' # Null is false
#' set.seed(1)
#' dat <- data.frame(y = 1 + 2 * (x <- rnorm(50)) + rnorm(50), x = x)
#' empirical_lm_test(y ~ x, data = dat, b0 = 0, param = "x", "greater")
#' @export
empirical_lm_test <- function(formula, data, b0, param, alternative = "two.sided", conf.level = .95) {
  if (missing(formula) || !inherits(formula, "formula")) {
    stop("Argument formula should be a formula.")
  }
  if (missing(data) || !is.data.frame(data)) {
    stop("Argument data should be a data frame.")
  }
  if (!is.numeric(b0) || length(b0) < 1) {
    stop("Argument b0 should be numeric with positive length.")
  }
  if (any(!is.finite(b0))) {
    stop("Argument b0 should not contain NA or non-finite values.")
  }
  if (length(param) < 1) {
    stop("Argument param should have positive length.")
  }
  if (length(b0) != length(param)) {
    stop("Argument b0 and param should have the same length.")
  }
  if (length(alternative) != 1) {
    stop("Argument alternative should have length one.")
  }
  if (!is.character(alternative)) {
    stop("Argument alternative should be a character.")
  }
  if (!(alternative %in% c("two.sided", "less", "greater"))) {
    stop("Argument alternative should be 'two.sided', 'less', or 'greater.'")
  }
  if (length(conf.level) != 1) {
    stop("conf.level should have length one.")
  }
  if (!is.numeric(conf.level)) {
    stop("conf.level should be numeric.")
  }
  if (conf.level <= 0 || conf.level >= 1) {
    stop("conf.level should between zero and one.")
  }

  fit <- tryCatch(
    stats::lm(formula, data = data),
    error = function(e) stop(paste0("Fitting the linear model failed: ", conditionMessage(e)), call. = FALSE)
  )
  X <- stats::model.matrix(fit)
  y <- stats::model.response(stats::model.frame(fit))
  beta_hat <- unname(stats::coef(fit))
  coef_names <- names(stats::coef(fit))
  if (length(beta_hat) != ncol(X) || any(!is.finite(beta_hat))) {
    stop("The fitted model is rank deficient.")
  }
  if (fit$rank < ncol(X)) {
    stop("The fitted model is rank deficient.")
  }
  if (length(y) != nrow(X) || any(!is.finite(y)) || any(!is.finite(X))) {
    stop("The fitted model should not contain NA or non-finite values.")
  }
  if (nrow(X) <= ncol(X)) {
    stop("The fitted model should have more observations than coefficients.")
  }

  if (is.character(param)) {
    if (any(!nzchar(param)) || anyDuplicated(param) > 0 || !all(param %in% coef_names)) {
      stop("Argument param should contain only distinct names of coefficients in the fitted model.")
    }
    tested_idx <- match(param, coef_names)
  } else if (is.numeric(param)) {
    if (any(!is.finite(param)) || any(param != floor(param)) || anyDuplicated(param) > 0 ||
      any(param < 1) || any(param > ncol(X))) {
      stop("Argument param should contain only distinct positions between 1 and the number of coefficients.")
    }
    tested_idx <- as.integer(param)
  } else {
    stop("Argument param should be a character vector of names or a numeric vector of positions.")
  }

  if (length(tested_idx) > 1 && alternative != "two.sided") {
    stop("Argument alternative should be 'two.sided' when testing more than one coefficient.")
  }

  # Scales for the nuisance search: least squares standard errors.
  scales <- sqrt(diag(stats::vcov(fit)))
  bad_scale <- !is.finite(scales) | scales <= 0
  scales[bad_scale] <- 1 + abs(beta_hat[bad_scale])
  nuisance_idx <- setdiff(seq_along(beta_hat), tested_idx)

  calc_W <- function(b0_values, tested_idx) {
    make_beta <- function(par) {
      beta <- beta_hat
      if (length(nuisance_idx) > 0) {
        beta[nuisance_idx] <- beta_hat[nuisance_idx] + scales[nuisance_idx] * par
      }
      beta[tested_idx] <- b0_values
      return(beta)
    }
    make_est <- function(par) {
      beta <- make_beta(par)
      return(X * as.vector(y - X %*% beta))
    }
    if (length(nuisance_idx) == 0) {
      sol <- tryCatch(calc_el_solution(make_est(numeric(0))), error = function(e) NULL)
      if (is.null(sol) || !is.finite(sol$W) || min(sol$p) <= 0 || abs(sum(sol$p) - 1) > .1^4) {
        return(Inf)
      }
      return(pmax(sol$W, 0))
    }
    extra_starts <- list()
    for (i in seq_along(nuisance_idx)) {
      for (sg in c(1, -1)) {
        st <- rep(0, length(nuisance_idx))
        st[i] <- sg
        extra_starts[[length(extra_starts) + 1]] <- st
      }
    }
    W <- tryCatch(
      calc_profile_el_W(make_est, identity, rep(0, length(nuisance_idx)), extra_starts),
      error = function(e) stop(paste0("Optimization over the nuisance coefficients failed: ", conditionMessage(e)), call. = FALSE)
    )
    return(W)
  }

  W <- calc_W(b0, tested_idx)

  if (length(tested_idx) == 1 && alternative != "two.sided") {
    signed <- sign(beta_hat[tested_idx] - b0) * sqrt(W)
    if (alternative == "less") {
      p.value <- stats::pnorm(q = signed, lower.tail = TRUE)
    } else {
      p.value <- stats::pnorm(q = signed, lower.tail = FALSE)
    }
  } else {
    p.value <- stats::pchisq(q = W, df = length(tested_idx), lower.tail = FALSE)
  }

  if (length(tested_idx) == 1) {
    alpha <- 1 - conf.level
    crit <- stats::qchisq(1 - alpha, df = 1)
    Wfun <- function(theta) calc_W(theta, tested_idx)
    both <- invert_el_W(Wfun, beta_hat[tested_idx], crit, step0 = scales[tested_idx])
    if (alternative == "less") {
      CI <- c(NA_real_, both[2])
    } else if (alternative == "greater") {
      CI <- c(both[1], NA_real_)
    } else {
      CI <- both
    }
  } else {
    CI <- c(NA_real_, NA_real_)
  }

  out <- list(statistic = W, p.value = p.value, conf.int = CI, conf.level = conf.level, alternative = alternative)
  class(out) <- c("one_sample_case_three", "lrtest")
  return(out)
}

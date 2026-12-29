#' @keywords internal
#' Population (n denominator) moment skewness and excess kurtosis.
sample_moments <- function(x) {
  mu <- mean(x)
  m2 <- mean((x - mu)^2)
  skewness <- mean((x - mu)^3) / m2^1.5
  kurtosis <- mean((x - mu)^4) / m2^2 - 3
  return(c(skewness = skewness, kurtosis = kurtosis))
}

#' @keywords internal
#' Profile the mean and variance out of a one-parameter moment test.
#' `make_est` maps (mu, variance) to the estimating equations, with the
#' hypothesized moment already built in.
profile_mean_var_W <- function(x, make_est) {
  m0 <- mean(x)
  v0 <- mean((x - m0)^2)
  s0 <- sqrt(v0)
  transform <- function(par) c(m0 + s0 * par[1], v0 * exp(par[2]))
  extra_starts <- list(
    c(1, 0), c(-1, 0), c(0, 1), c(0, -1),
    c(.5, -.5), c(-.5, -.5), c(1, 1), c(-1, 1)
  )
  return(calc_profile_el_W(function(nuis) make_est(nuis[1], nuis[2]), transform, c(0, 0), extra_starts))
}

#' @keywords internal
#' Validate the arguments shared by the skewness, kurtosis and joint tests.
check_moment_args <- function(x, alternative, conf.level) {
  if (length(x) < 5) {
    stop("Argument x should have at least five observations.")
  }
  if (!is.numeric(x)) {
    stop("Argument x should be numeric.")
  }
  if (any(!is.finite(x))) {
    stop("Argument x should not contain NA or non-finite values.")
  }
  if (length(unique(x)) < 3) {
    stop("Argument x should have at least three unique values.")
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
  invisible(NULL)
}

#' @keywords internal
#' Check a single hypothesized moment value.
check_moment_value <- function(value, name = "The tested parameter") {
  if (length(value) != 1) {
    stop(paste0(name, " should have length one."))
  }
  if (!is.numeric(value)) {
    stop(paste0(name, " should be numeric."))
  }
  if (!is.finite(value)) {
    stop(paste0(name, " should not be NA or non-finite."))
  }
  invisible(NULL)
}

#' @keywords internal
#' p-value for a scalar moment test from the unsigned statistic and the
#' sample estimate, mirroring the signed-statistic convention of the
#' other one-sample tests.
moment_p_value <- function(W, estimate, value, alternative) {
  if (alternative == "two.sided") {
    return(stats::pchisq(q = W, df = 1, lower.tail = FALSE))
  }
  signed <- sign(estimate - value) * sqrt(W)
  if (alternative == "less") {
    return(stats::pnorm(q = signed, lower.tail = TRUE))
  }
  return(stats::pnorm(q = signed, lower.tail = FALSE))
}

#' @keywords internal
#' Confidence interval by inverting a scalar moment test. `Wfun` returns
#' the unsigned statistic for a hypothesized value.
moment_CI <- function(Wfun, centre, alternative, conf.level, step0, lower_bound = -Inf, upper_bound = Inf) {
  # The chi-square critical value is qchisq(1 - alpha, 1): squaring the
  # two-sided normal quantile z_{1 - alpha / 2} gives exactly this.
  alpha <- 1 - conf.level
  crit <- stats::qchisq(1 - alpha, df = 1)
  if (alternative == "two.sided") {
    return(invert_el_W(Wfun, centre, crit, step0, lower_bound, upper_bound))
  }
  both <- invert_el_W(Wfun, centre, crit, step0, lower_bound, upper_bound)
  if (alternative == "less") {
    return(c(NA_real_, both[2]))
  }
  return(c(both[1], NA_real_))
}

#' Nonparametric test for the skewness of an unknown distribution.
#'
#' @param x a numeric vector.
#' @param skewness a number indicating the tested value of the skewness.
#' @param alternative a character string specifying the alternative hypothesis, must be one of "two.sided" (default), "greater" or "less".
#' @param conf.level confidence level of the likelihood interval.
#' @return An S3 class containing the test statistic, p value, likelihood based confidence interval, and alternative
#' hypothesis.
#' @source \itemize{
#' \item Owen. Empirical Likelihood. Chapman & Hall/CRC.
#' \item \url{https://www.statsmodels.org/stable/emplike.html}
#' }
#' @details
#' The mean and variance are nuisance parameters and are profiled out of
#' the likelihood. The estimating equations are x - mu, (x - mu)^2 - sigma^2
#' and ((x - mu) / sigma)^3 - skewness, as in DescStatUV.test_skew in
#' statsmodels. The test statistic is asymptotically chi-square with one
#' degree of freedom under the null.
#'
#' For confidence intervals, an endpoint may not be computable. In this case,
#' NA is returned. Reducing confidence or collecting more data
#' will make the CI computable.
#' @examples
#' library(LRTesteR)
#'
#' # Null is true
#' set.seed(1)
#' x <- rnorm(100, 0, 1)
#' empirical_skewness_test(x, 0, "two.sided")
#'
#' # Null is false
#' set.seed(2)
#' x <- rgamma(100, 2, 1)
#' empirical_skewness_test(x, 0, "greater")
#' @export
empirical_skewness_test <- function(x, skewness, alternative = "two.sided", conf.level = .95) {
  check_moment_args(x, alternative, conf.level)
  check_moment_value(skewness)

  calc_W <- function(skewness) {
    make_est <- function(mu, variance) {
      cbind(
        x - mu,
        (x - mu)^2 - variance,
        (x - mu)^3 / variance^1.5 - skewness
      )
    }
    return(profile_mean_var_W(x, make_est))
  }

  W <- calc_W(skewness)
  estimate <- unname(sample_moments(x)["skewness"])
  p.value <- moment_p_value(W, estimate, skewness, alternative)
  CI <- moment_CI(calc_W, estimate, alternative, conf.level, step0 = max(sqrt(6 / length(x)), .1))

  out <- list(statistic = W, p.value = p.value, conf.int = CI, conf.level = conf.level, alternative = alternative)
  class(out) <- c("one_sample_case_three", "lrtest")
  return(out)
}

#' Nonparametric test for the excess kurtosis of an unknown distribution.
#'
#' @param x a numeric vector.
#' @param kurtosis a number indicating the tested value of the excess kurtosis.
#' @param alternative a character string specifying the alternative hypothesis, must be one of "two.sided" (default), "greater" or "less".
#' @param conf.level confidence level of the likelihood interval.
#' @return An S3 class containing the test statistic, p value, likelihood based confidence interval, and alternative
#' hypothesis.
#' @source \itemize{
#' \item Owen. Empirical Likelihood. Chapman & Hall/CRC.
#' \item \url{https://www.statsmodels.org/stable/emplike.html}
#' }
#' @details
#' The mean and variance are nuisance parameters and are profiled out of
#' the likelihood. The estimating equations are x - mu, (x - mu)^2 - sigma^2
#' and ((x - mu) / sigma)^4 - 3 - kurtosis, as in DescStatUV.test_kurt in
#' statsmodels. The test statistic is asymptotically chi-square with one
#' degree of freedom under the null.
#'
#' Excess kurtosis is at least -2 for every distribution. A hypothesized
#' value below -2 cannot be met by any weights, so the statistic is Inf
#' and the p-value is 0, as in statsmodels.
#'
#' For confidence intervals, an endpoint may not be computable. In this case,
#' NA is returned. Reducing confidence or collecting more data
#' will make the CI computable.
#' @examples
#' library(LRTesteR)
#'
#' # Null is true
#' set.seed(1)
#' x <- rnorm(100, 0, 1)
#' empirical_kurtosis_test(x, 0, "two.sided")
#'
#' # Null is false
#' set.seed(2)
#' x <- rgamma(100, 2, 1)
#' empirical_kurtosis_test(x, 0, "greater")
#' @export
empirical_kurtosis_test <- function(x, kurtosis, alternative = "two.sided", conf.level = .95) {
  check_moment_args(x, alternative, conf.level)
  check_moment_value(kurtosis)

  calc_W <- function(kurtosis) {
    make_est <- function(mu, variance) {
      cbind(
        x - mu,
        (x - mu)^2 - variance,
        (x - mu)^4 / variance^2 - 3 - kurtosis
      )
    }
    return(profile_mean_var_W(x, make_est))
  }

  W <- calc_W(kurtosis)
  estimate <- unname(sample_moments(x)["kurtosis"])
  p.value <- moment_p_value(W, estimate, kurtosis, alternative)
  CI <- moment_CI(
    calc_W, estimate, alternative, conf.level,
    step0 = max(sqrt(24 / length(x)), .2), lower_bound = -2
  )

  out <- list(statistic = W, p.value = p.value, conf.int = CI, conf.level = conf.level, alternative = alternative)
  class(out) <- c("one_sample_case_three", "lrtest")
  return(out)
}

#' Nonparametric joint test for the skewness and excess kurtosis of an unknown distribution.
#'
#' @param x a numeric vector.
#' @param skewness a number indicating the tested value of the skewness.
#' @param kurtosis a number indicating the tested value of the excess kurtosis.
#' @param conf.level confidence level of the likelihood interval.
#' @return An S3 class containing the test statistic, p value, likelihood based confidence interval, and alternative
#' hypothesis. The confidence interval is c(NA, NA): inverting a joint test gives a
#' confidence region in the (skewness, kurtosis) plane, not a one-dimensional
#' interval, so no interval is computed.
#' @source \itemize{
#' \item Owen. Empirical Likelihood. Chapman & Hall/CRC.
#' \item \url{https://www.statsmodels.org/stable/emplike.html}
#' }
#' @details
#' The mean and variance are nuisance parameters and are profiled out of
#' the likelihood. The estimating equations are x - mu, (x - mu)^2 - sigma^2,
#' ((x - mu) / sigma)^3 - skewness and ((x - mu) / sigma)^4 - 3 - kurtosis,
#' as in DescStatUV.test_joint_skew_kurt in statsmodels. The test statistic
#' is asymptotically chi-square with two degrees of freedom under the null.
#' The alternative is always two-sided.
#'
#' Every distribution has excess kurtosis at least skewness^2 - 2. A
#' hypothesized pair below that bound cannot be met by any weights, so the
#' statistic is Inf and the p-value is 0, as in statsmodels.
#' @examples
#' library(LRTesteR)
#'
#' # Null is true
#' set.seed(1)
#' x <- rnorm(100, 0, 1)
#' empirical_skewness_kurtosis_test(x, 0, 0)
#'
#' # Null is false
#' set.seed(2)
#' x <- rgamma(100, 2, 1)
#' empirical_skewness_kurtosis_test(x, 0, 0)
#' @export
empirical_skewness_kurtosis_test <- function(x, skewness, kurtosis, conf.level = .95) {
  # alternative is always "two.sided"
  check_moment_args(x, "two.sided", conf.level)
  check_moment_value(skewness, "The skewness parameter")
  check_moment_value(kurtosis, "The kurtosis parameter")

  make_est <- function(mu, variance) {
    cbind(
      x - mu,
      (x - mu)^2 - variance,
      (x - mu)^3 / variance^1.5 - skewness,
      (x - mu)^4 / variance^2 - 3 - kurtosis
    )
  }
  W <- profile_mean_var_W(x, make_est)
  p.value <- stats::pchisq(q = W, df = 2, lower.tail = FALSE)

  out <- list(statistic = W, p.value = p.value, conf.int = c(NA_real_, NA_real_), conf.level = conf.level, alternative = "two.sided")
  class(out) <- c("one_sample_case_three", "lrtest")
  return(out)
}

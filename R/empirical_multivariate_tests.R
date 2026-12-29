#' @keywords internal
#' Coerce x to a numeric matrix for the multivariate tests.
as_numeric_matrix <- function(x, arg = "x") {
  if (is.data.frame(x)) {
    if (!all(vapply(x, is.numeric, logical(1)))) {
      stop(paste0("Argument ", arg, " should be numeric."))
    }
    x <- as.matrix(x)
  } else if (!is.matrix(x) || !is.numeric(x)) {
    stop(paste0("Argument ", arg, " should be a numeric matrix or data frame."))
  }
  if (any(!is.finite(x))) {
    stop(paste0("Argument ", arg, " should not contain NA or non-finite values."))
  }
  return(x)
}

#' @keywords internal
#' Multivariate mean statistic: inner calc_el_solution on x - mu, Inf when
#' mu is outside the convex hull of the rows (no positive weights meet it).
calc_mv_mean_W <- function(x, mu) {
  # sweep, not x - mu: vector recycling would subtract down columns.
  sol <- tryCatch(calc_el_solution(sweep(x, 2, mu, "-")), error = function(e) NULL)
  if (is.null(sol) || !is.finite(sol$W) || min(sol$p) <= 0 || abs(sum(sol$p) - 1) > .1^4) {
    return(Inf)
  }
  return(pmax(sol$W, 0))
}

#' Nonparametric test for the mean vector of an unknown distribution.
#'
#' @param x a numeric matrix or data frame with k >= 2 columns.
#' @param mu a numeric vector of length k with the tested mean for each column.
#' @param alternative a character string specifying the alternative hypothesis. Only "two.sided" is supported for a multivariate mean.
#' @param conf.level confidence level of the likelihood interval.
#' @return An S3 class containing the test statistic, p value, likelihood based confidence interval, and alternative
#' hypothesis. The confidence interval is a k x 2 matrix with one interval per coordinate.
#' @source \itemize{
#' \item Owen. Empirical Likelihood. Chapman & Hall/CRC.
#' \item \url{https://www.statsmodels.org/stable/emplike.html}
#' }
#' @details
#' The estimating equations are x_ij - mu_j for each observation i and
#' column j, as in DescStatMV.mv_test_mean in statsmodels. The test
#' statistic is asymptotically chi-square with k degrees of freedom under
#' the null. The alternative is always two-sided.
#'
#' Each coordinate interval is obtained by inverting the multivariate
#' test along that coordinate: the other coordinates are held at the
#' hypothesized values in `mu` while the coordinate being inverted varies,
#' and the interval endpoints are where the multivariate statistic equals
#' the chi-square critical value. These are axis sections of the joint
#' confidence region, not profile intervals over the other coordinates.
#' An endpoint that cannot be bracketed inside the observed range of its
#' column is NA.
#' @examples
#' library(LRTesteR)
#'
#' # Null is true
#' set.seed(1)
#' x <- matrix(rnorm(100), ncol = 2)
#' empirical_mv_mean_test(x, c(0, 0))
#'
#' # Null is false
#' set.seed(1)
#' x <- matrix(rnorm(100, 1), ncol = 2)
#' empirical_mv_mean_test(x, c(0, 0))
#' @export
empirical_mv_mean_test <- function(x, mu, alternative = "two.sided", conf.level = .95) {
  x <- as_numeric_matrix(x)
  if (ncol(x) < 2) {
    stop("Argument x should have at least two columns.")
  }
  if (nrow(x) < ncol(x) + 1) {
    stop("Argument x should have more observations than columns.")
  }
  if (length(mu) != ncol(x)) {
    stop("Argument mu should have length equal to the number of columns of x.")
  }
  if (!is.numeric(mu)) {
    stop("Argument mu should be numeric.")
  }
  if (any(!is.finite(mu))) {
    stop("Argument mu should not contain NA or non-finite values.")
  }
  if (length(alternative) != 1) {
    stop("Argument alternative should have length one.")
  }
  if (!is.character(alternative)) {
    stop("Argument alternative should be a character.")
  }
  if (alternative != "two.sided") {
    stop("Argument alternative should be 'two.sided' for this test.")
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

  k <- ncol(x)
  W <- calc_mv_mean_W(x, mu)
  p.value <- stats::pchisq(q = W, df = k, lower.tail = FALSE)

  centres <- colMeans(x)
  alpha <- 1 - conf.level
  crit <- stats::qchisq(1 - alpha, df = k)
  CI <- matrix(NA_real_, nrow = k, ncol = 2, dimnames = list(colnames(x), c("lower", "upper")))
  if (is.null(rownames(CI))) {
    rownames(CI) <- paste0("V", seq_len(k))
  }
  for (j in seq_len(k)) {
    # Capture j by value: a default argument j = j would refer to itself.
    Wfun <- local({
      jj <- j
      function(theta) {
        mu_j <- mu
        mu_j[jj] <- theta
        calc_mv_mean_W(x, mu_j)
      }
    })
    range_j <- max(x[, j]) - min(x[, j])
    # Search from the minimizer of the axis statistic: with the other
    # coordinates fixed at mu, that minimizer need not be the sample
    # mean of this column, and the statistic there can exceed the
    # critical value at the sample mean.
    centre_j <- tryCatch(
      stats::optimize(Wfun, lower = min(x[, j]) + 1e-8 * range_j, upper = max(x[, j]) - 1e-8 * range_j, tol = 1e-8)$minimum,
      error = function(e) centres[j]
    )
    CI[j, ] <- invert_el_W(
      Wfun, centre_j, crit,
      step0 = max(.25 * stats::sd(x[, j]), .01 * range_j),
      lower_bound = min(x[, j]), upper_bound = max(x[, j])
    )
  }

  out <- list(statistic = W, p.value = p.value, conf.int = CI, conf.level = conf.level, alternative = alternative)
  class(out) <- c("one_sample_case_three", "lrtest")
  return(out)
}

#' Nonparametric test for the correlation of an unknown distribution.
#'
#' @param x a numeric matrix or data frame with exactly two columns.
#' @param rho a number indicating the tested value of the correlation.
#' @param alternative a character string specifying the alternative hypothesis, must be one of "two.sided" (default), "greater" or "less".
#' @param conf.level confidence level of the likelihood interval.
#' @return An S3 class containing the test statistic, p value, likelihood based confidence interval, and alternative
#' hypothesis.
#' @source \itemize{
#' \item Owen. Empirical Likelihood. Chapman & Hall/CRC.
#' \item \url{https://www.statsmodels.org/stable/emplike.html}
#' }
#' @details
#' The two means and two variances are nuisance parameters and are
#' profiled out of the likelihood. With u and v the data standardized by
#' the nuisance means and variances and d = v - sign(rho) * u, the
#' estimating equations are u, d, u^2 - 1, d * (d + 2 * sign(rho) * u)
#' and d^2 - 2 * (1 - sign(rho) * rho). These are invertible linear
#' combinations of the estimating equations for the two means, the two
#' variances and u * v - rho, so they give the same weights as the
#' correlation equation ((x1 - mu1) / sd1) * ((x2 - mu2) / sd2) - rho,
#' while staying numerically stable when the data lie near a line. This
#' is the system used by DescStatMV.test_corr in statsmodels. The test
#' statistic is asymptotically chi-square with one degree of freedom
#' under the null.
#'
#' For confidence intervals, an endpoint may not be computable. In this case,
#' NA is returned. Reducing confidence or collecting more data
#' will make the CI computable.
#' @examples
#' library(LRTesteR)
#'
#' # Null is true
#' set.seed(1)
#' x <- matrix(rnorm(100), ncol = 2)
#' empirical_correlation_test(x, 0)
#'
#' # Null is false
#' set.seed(1)
#' x <- matrix(rnorm(200), ncol = 2)
#' x[, 2] <- x[, 1] + rnorm(100)
#' empirical_correlation_test(x, 0, "greater")
#' @export
empirical_correlation_test <- function(x, rho, alternative = "two.sided", conf.level = .95) {
  x <- as_numeric_matrix(x)
  if (ncol(x) != 2) {
    stop("Argument x should have exactly two columns.")
  }
  if (nrow(x) < 5) {
    stop("Argument x should have at least five observations.")
  }
  if (any(vapply(seq_len(2), function(j) length(unique(x[, j])) < 2, logical(1)))) {
    stop("Each column of x should have at least two unique values.")
  }
  if (length(rho) != 1) {
    stop("The tested parameter should have length one.")
  }
  if (!is.numeric(rho)) {
    stop("The tested parameter should be numeric.")
  }
  if (!is.finite(rho)) {
    stop("The tested parameter should not be NA or non-finite.")
  }
  if (rho <= -1 || rho >= 1) {
    stop("The tested parameter must be greater than -1 and less than 1.")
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

  calc_W <- function(rho) {
    m1 <- mean(x[, 1])
    m2 <- mean(x[, 2])
    v1 <- mean((x[, 1] - m1)^2)
    v2 <- mean((x[, 2] - m2)^2)
    s1 <- sqrt(v1)
    s2 <- sqrt(v2)
    transform <- function(par) c(m1 + s1 * par[1], v1 * exp(par[2]), m2 + s2 * par[3], v2 * exp(par[4]))
    make_est <- function(nuis) {
      u <- (x[, 1] - nuis[1]) / sqrt(nuis[2])
      v <- (x[, 2] - nuis[3]) / sqrt(nuis[4])
      sign_rho <- if (rho < 0) -1 else 1
      d <- v - sign_rho * u
      cbind(u, d, u^2 - 1, d * (d + 2 * sign_rho * u), d^2 - 2 * (1 - sign_rho * rho))
    }
    extra_starts <- list(
      c(1, 0, 0, 0), c(-1, 0, 0, 0), c(0, 0, 1, 0), c(0, 0, -1, 0),
      c(0, 1, 0, 0), c(0, -1, 0, 0), c(0, 0, 0, 1), c(0, 0, 0, -1)
    )
    return(calc_profile_el_W(make_est, transform, c(0, 0, 0, 0), extra_starts))
  }

  W <- calc_W(rho)
  estimate <- stats::cor(x[, 1], x[, 2])
  p.value <- moment_p_value(W, estimate, rho, alternative)
  step0 <- max((1 - estimate^2) / sqrt(max(nrow(x) - 3, 1)), .05)
  CI <- moment_CI(calc_W, estimate, alternative, conf.level, step0 = step0, lower_bound = -1, upper_bound = 1)

  out <- list(statistic = W, p.value = p.value, conf.int = CI, conf.level = conf.level, alternative = alternative)
  class(out) <- c("one_sample_case_three", "lrtest")
  return(out)
}

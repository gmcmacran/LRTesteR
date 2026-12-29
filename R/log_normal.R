#' @keywords internal
calc_test_stat_log_normal_mu <- function(x, mu, alternative) {
  if (base::any(x <= 0)) {
    stop("All values in x must be positive.")
  }
  x <- base::log(x = x)
  W <- calc_test_stat_normal_mu(x = x, mu = mu, alternative = alternative)
  return(W)
}

#' Test the mean of a log normal distribution.
#'
#' @inheritParams gaussian_mu_test
#' @inherit gaussian_mu_test return
#' @inherit gaussian_mu_test source
#' @examples
#' library(LRTesteR)
#'
#' # Null is true
#' set.seed(1)
#' x <- rlnorm(100, 0, 1)
#' log_normal_mu_test(x, 0, "two.sided")
#'
#' # Null is false
#' set.seed(1)
#' x <- rlnorm(100, 3, 1)
#' log_normal_mu_test(x, 0, "greater")
#' @export
log_normal_mu_test <- function(x, mu, alternative = "two.sided", conf.level = 0.95) {
  if (length(x) < 15) {
    stop(paste0("Argument x should have at least ", 15, " data points."))
  }
  if (!is.numeric(x)) {
    stop("Argument x should be numeric.")
  }
  if (length(mu) != 1) {
    stop("The tested parameter should have length one.")
  }
  if (!is.numeric(mu)) {
    stop("The tested parameter should be numeric.")
  }
  if (mu <= -Inf) {
    stop(paste("The tested parameter should be above ", -Inf, ".", sep = ""))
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

  calc_CI <- function(x, alternative, conf.level) {
    alpha <- 1 - conf.level

    calc_left_side_CI <- function(alpha) {
      helper <- function(param) {
        W <- calc_test_stat_log_normal_mu(x, param, "less")
        out <- W - stats::qnorm(p = alpha, lower.tail = FALSE)
        return(out)
      }
      side_one <- helper(pmax(-9999999, -Inf + 20 * .Machine$double.eps))
      side_two <- helper(9999999)
      if (sign(side_one) != sign(side_two)) {
        out <- stats::uniroot(helper, lower = pmax(-9999999, -Inf + 20 * .Machine$double.eps), upper = 9999999, tol = .Machine$double.eps^.50)$root
      } else {
        out <- NA_real_
      }
      return(out)
    }
    calc_right_side_CI <- function(alpha) {
      helper <- function(param) {
        W <- calc_test_stat_log_normal_mu(x, param, "less")
        out <- W - stats::qnorm(p = alpha, lower.tail = TRUE)
        return(out)
      }
      side_one <- helper(pmax(-9999999, -Inf + 20 * .Machine$double.eps))
      side_two <- helper(9999999)
      if (sign(side_one) != sign(side_two)) {
        out <- stats::uniroot(helper, lower = pmax(-9999999, -Inf + 20 * .Machine$double.eps), upper = 9999999, tol = .Machine$double.eps^.50)$root
      } else {
        out <- NA_real_
      }
      return(out)
    }

    if (alternative == "two.sided") {
      alpha <- alpha / 2
      CI <- c(calc_left_side_CI(alpha), calc_right_side_CI(alpha))
    } else if (alternative == "less") {
      CI <- c(-Inf, calc_right_side_CI(alpha))
    } else {
      CI <- c(calc_left_side_CI(alpha), Inf)
    }

    return(CI)
  }

  W <- calc_test_stat_log_normal_mu(x, mu, alternative)

  # calculate p value
  if (alternative == "two.sided") {
    p.value <- stats::pchisq(q = W, df = 1, lower.tail = FALSE)
  } else if (alternative == "less") {
    p.value <- stats::pnorm(q = W, lower.tail = TRUE)
  } else {
    p.value <- stats::pnorm(q = W, lower.tail = FALSE)
  }

  CI <- calc_CI(x, alternative, conf.level)

  out <- list(statistic = W, p.value = p.value, conf.int = CI, conf.level = conf.level, alternative = alternative)
  class(out) <- c("one_sample_case_one", "lrtest")
  return(out)
}

#' @keywords internal
calc_test_stat_log_normal_sigma.squared <- function(x, sigma.squared, alternative) {
  if (base::any(x <= 0)) {
    stop("All values in x must be positive.")
  }
  x <- base::log(x = x)
  W <- calc_test_stat_normal_sigma.squared(x = x, sigma.squared = sigma.squared, alternative = alternative)
  return(W)
}

#' Test the variance of a log normal distribution.
#'
#' @inheritParams gaussian_mu_test
#' @param sigma.squared a number indicating the tested value of sigma squared.
#' @inherit gaussian_mu_test return
#' @inherit gaussian_mu_test source
#' @examples
#' library(LRTesteR)
#'
#' # Null is true
#' set.seed(1)
#' x <- rlnorm(100, 0, 1)
#' log_normal_variance_test(x, 1, "two.sided")
#'
#' # Null is false
#' set.seed(1)
#' x <- rlnorm(100, 0, 2)
#' log_normal_variance_test(x, 1, "greater")
#' @export
log_normal_variance_test <- function(x, sigma.squared, alternative = "two.sided", conf.level = 0.95) {
  if (length(x) < 45) {
    stop(paste0("Argument x should have at least ", 45, " data points."))
  }
  if (!is.numeric(x)) {
    stop("Argument x should be numeric.")
  }
  if (length(sigma.squared) != 1) {
    stop("The tested parameter should have length one.")
  }
  if (!is.numeric(sigma.squared)) {
    stop("The tested parameter should be numeric.")
  }
  if (sigma.squared <= 0) {
    stop(paste("The tested parameter should be above ", 0, ".", sep = ""))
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

  calc_CI <- function(x, alternative, conf.level) {
    alpha <- 1 - conf.level

    calc_left_side_CI <- function(alpha) {
      helper <- function(param) {
        W <- calc_test_stat_log_normal_sigma.squared(x, param, "less")
        out <- W - stats::qnorm(p = alpha, lower.tail = FALSE)
        return(out)
      }
      side_one <- helper(pmax(-9999999, 0 + 20 * .Machine$double.eps))
      side_two <- helper(9999999)
      if (sign(side_one) != sign(side_two)) {
        out <- stats::uniroot(helper, lower = pmax(-9999999, 0 + 20 * .Machine$double.eps), upper = 9999999, tol = .Machine$double.eps^.50)$root
      } else {
        out <- NA_real_
      }
      return(out)
    }
    calc_right_side_CI <- function(alpha) {
      helper <- function(param) {
        W <- calc_test_stat_log_normal_sigma.squared(x, param, "less")
        out <- W - stats::qnorm(p = alpha, lower.tail = TRUE)
        return(out)
      }
      side_one <- helper(pmax(-9999999, 0 + 20 * .Machine$double.eps))
      side_two <- helper(9999999)
      if (sign(side_one) != sign(side_two)) {
        out <- stats::uniroot(helper, lower = pmax(-9999999, 0 + 20 * .Machine$double.eps), upper = 9999999, tol = .Machine$double.eps^.50)$root
      } else {
        out <- NA_real_
      }
      return(out)
    }

    if (alternative == "two.sided") {
      alpha <- alpha / 2
      CI <- c(calc_left_side_CI(alpha), calc_right_side_CI(alpha))
    } else if (alternative == "less") {
      CI <- c(0, calc_right_side_CI(alpha))
    } else {
      CI <- c(calc_left_side_CI(alpha), Inf)
    }

    return(CI)
  }

  W <- calc_test_stat_log_normal_sigma.squared(x, sigma.squared, alternative)

  # calculate p value
  if (alternative == "two.sided") {
    p.value <- stats::pchisq(q = W, df = 1, lower.tail = FALSE)
  } else if (alternative == "less") {
    p.value <- stats::pnorm(q = W, lower.tail = TRUE)
  } else {
    p.value <- stats::pnorm(q = W, lower.tail = FALSE)
  }

  CI <- calc_CI(x, alternative, conf.level)

  out <- list(statistic = W, p.value = p.value, conf.int = CI, conf.level = conf.level, alternative = alternative)
  class(out) <- c("one_sample_case_one", "lrtest")
  return(out)
}

#' @keywords internal
calc_test_stat_log_normal_mu_one_way <- function(x, fctr) {
  if (base::any(x <= 0)) {
    stop("All values in x must be positive.")
  }
  x <- base::log(x = x)
  W <- calc_test_stat_normal_mu_one_way(x = x, fctr = fctr)
  return(W)
}

#' Test the equality of means of log normal distributions.
#'
#' @inheritParams gaussian_mu_one_way_test
#' @inherit gaussian_mu_one_way_test return
#' @inherit gaussian_mu_one_way_test source
#' @details
#' \itemize{
#' \item Null: All mus are equal. (mu1 = mu2 ... muk).
#' \item Alternative: At least one mu is not equal.
#' }
#' The variance of the logged data is assumed to be equal across all groups.
#' @examples
#' library(LRTesteR)
#'
#' # Null is true
#' set.seed(1)
#' x <- rlnorm(150, 1, 1)
#' fctr <- c(rep(1, 50), rep(2, 50), rep(3, 50))
#' fctr <- factor(fctr, levels = c("1", "2", "3"))
#' log_normal_mu_one_way_test(x, fctr, .95)
#'
#' # Null is false
#' set.seed(1)
#' x <- c(rlnorm(50, 1, 1), rlnorm(50, 2, 1), rlnorm(50, 3, 1))
#' fctr <- c(rep(1, 50), rep(2, 50), rep(3, 50))
#' fctr <- factor(fctr, levels = c("1", "2", "3"))
#' log_normal_mu_one_way_test(x, fctr, .95)
#' @export
log_normal_mu_one_way_test <- function(x, fctr, conf.level = 0.95) {
  if (length(x) < 30) {
    stop(paste0("Argument x should have at least ", 30, " data points."))
  }
  if (!is.numeric(x)) {
    stop("Argument x should be numeric.")
  }
  if (length(fctr) != length(x)) {
    stop("Argument fctr should have same length as x.")
  }
  if (!is.factor(fctr)) {
    stop("Argument fctr should be a factor.")
  }
  if (length(base::unique(fctr)) < 2) {
    stop("Argument fctr should have at least two unique values.")
  }
  if (length(unique(fctr)) != length(unique(levels(fctr)))) {
    stop("Each level in fctr needs to be present.")
  }
  if (any(as.vector(by(x, fctr, length)) < 30 / 2)) {
    stop(paste0("Each group needs to contain at least ", 30 / 2, " data points for CIs to be accurate."))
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

  W <- calc_test_stat_log_normal_mu_one_way(x, fctr)

  # Under null, 1 parameter (overall value) is allowed to vary
  # Under alternative, parameter for each group is allowed to vary
  df <- length(levels(fctr)) - 1

  p.value <- stats::pchisq(q = W, df = df, lower.tail = FALSE)

  # Bonferroni correction and convert back to confidence
  alpha <- 1 - conf.level
  alpha <- alpha / length(levels(fctr))
  individual.conf.level <- 1 - alpha

  CI <- list()
  for (i in seq_along(levels(fctr))) {
    l <- levels(fctr)[i]
    index <- which(fctr == l)
    tempX <- x[index]
    tempCI <- log_normal_mu_test(tempX, 1, "two.sided", individual.conf.level)
    tempCI <- tempCI$conf.int
    CI[[l]] <- tempCI
  }

  out <- list(statistic = W, p.value = p.value, conf.ints = CI, overall.conf = conf.level, individ.conf = individual.conf.level, alternative = "two.sided")
  class(out) <- c("one_way_case_one", "lrtest")
  return(out)
}

#' @keywords internal
calc_test_stat_log_normal_sigma.squared_one_way <- function(x, fctr) {
  if (base::any(x <= 0)) {
    stop("All values in x must be positive.")
  }
  x <- base::log(x = x)
  W <- calc_test_stat_normal_sigma.squared_one_way(x = x, fctr = fctr)
  return(W)
}

#' Test the equality of variance parameters of log normal distributions.
#'
#' @inheritParams gaussian_mu_one_way_test
#' @inherit gaussian_mu_one_way_test return
#' @inherit gaussian_mu_one_way_test source
#' @details
#' \itemize{
#' \item Null: All variances are equal. (o^2_1 = o^2_2 ... o^2_k).
#' \item Alternative: At least one variance is not equal.
#' }
#' The means of the logged data are treated as nuisance parameters and are
#' estimated separately for each group.
#' @examples
#' library(LRTesteR)
#'
#' # Null is true
#' set.seed(1)
#' x <- rlnorm(150, 1, 1)
#' fctr <- c(rep(1, 50), rep(2, 50), rep(3, 50))
#' fctr <- factor(fctr, levels = c("1", "2", "3"))
#' log_normal_variance_one_way_test(x, fctr, .95)
#'
#' # Null is false
#' set.seed(1)
#' x <- c(rlnorm(50, 1, 1), rlnorm(50, 1, 2), rlnorm(50, 1, 3))
#' fctr <- c(rep(1, 50), rep(2, 50), rep(3, 50))
#' fctr <- factor(fctr, levels = c("1", "2", "3"))
#' log_normal_variance_one_way_test(x, fctr, .95)
#' @export
log_normal_variance_one_way_test <- function(x, fctr, conf.level = 0.95) {
  if (length(x) < 90) {
    stop(paste0("Argument x should have at least ", 90, " data points."))
  }
  if (!is.numeric(x)) {
    stop("Argument x should be numeric.")
  }
  if (length(fctr) != length(x)) {
    stop("Argument fctr should have same length as x.")
  }
  if (!is.factor(fctr)) {
    stop("Argument fctr should be a factor.")
  }
  if (length(base::unique(fctr)) < 2) {
    stop("Argument fctr should have at least two unique values.")
  }
  if (length(unique(fctr)) != length(unique(levels(fctr)))) {
    stop("Each level in fctr needs to be present.")
  }
  if (any(as.vector(by(x, fctr, length)) < 90 / 2)) {
    stop(paste0("Each group needs to contain at least ", 90 / 2, " data points for CIs to be accurate."))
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

  W <- calc_test_stat_log_normal_sigma.squared_one_way(x, fctr)

  # Under null, 1 parameter (overall value) is allowed to vary
  # Under alternative, parameter for each group is allowed to vary
  df <- length(levels(fctr)) - 1

  p.value <- stats::pchisq(q = W, df = df, lower.tail = FALSE)

  # Bonferroni correction and convert back to confidence
  alpha <- 1 - conf.level
  alpha <- alpha / length(levels(fctr))
  individual.conf.level <- 1 - alpha

  CI <- list()
  for (i in seq_along(levels(fctr))) {
    l <- levels(fctr)[i]
    index <- which(fctr == l)
    tempX <- x[index]
    tempCI <- log_normal_variance_test(tempX, 1, "two.sided", individual.conf.level)
    tempCI <- tempCI$conf.int
    CI[[l]] <- tempCI
  }

  out <- list(statistic = W, p.value = p.value, conf.ints = CI, overall.conf = conf.level, individ.conf = individual.conf.level, alternative = "two.sided")
  class(out) <- c("one_way_case_one", "lrtest")
  return(out)
}

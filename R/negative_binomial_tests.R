#' @keywords internal
calc_MLE_negative_binomial_prob <- function(arg1, arg2) {
  obs_prob <- arg2 / (arg2 + arg1)
  return(obs_prob)
}

#' @keywords internal
calc_test_stat_negative_binomial_prob <- function(arg1, arg2, prob, alternative) {
  obs_prob <- calc_MLE_negative_binomial_prob(arg1, arg2)
  W <- 2 * (sum(stats::dnbinom(x = arg1, size = arg2, prob = obs_prob, log = TRUE)) -
    sum(stats::dnbinom(x = arg1, size = arg2, prob = prob, log = TRUE)))
  W <- pmax(W, 0)

  if (alternative != "two.sided") {
    W <- sign(obs_prob - prob) * (W^.5)
  }

  return(W)
}

#' Test the prob parameter of a negative binomial distribution.
#'
#' @param num_failures Number of failures.
#' @param num_successes Number of successes.
#' @inheritParams binomial_prob_test
#' @inherit gaussian_mu_test return
#' @inherit gaussian_mu_test source
#' @examples
#' library(LRTesteR)
#'
#' # Null is true. 48 failures before 52 successes.
#' negative_binomial_prob_test(48, 52, .50, "two.sided")
#'
#' # Null is false. 25 failures before 75 successes.
#' negative_binomial_prob_test(25, 75, .50, "two.sided")
#' @export
negative_binomial_prob_test <- function(num_failures, num_successes, prob, alternative = "two.sided", conf.level = 0.95) {
  if (length(num_failures) != 1) {
    stop("First argument should have length 1.")
  }
  if (!is.numeric(num_failures)) {
    stop("First argument should be numeric.")
  }
  if (num_failures != as.integer(num_failures)) {
    stop("First argument should be an integer.")
  }
  if (num_failures < 0) {
    stop("First argument should be 0 or above.")
  }
  if (length(num_successes) != 1) {
    stop("Second argument should have length 1.")
  }
  if (!is.numeric(num_successes)) {
    stop("Second argument should be numeric.")
  }
  if (num_successes != as.integer(num_successes)) {
    stop("Second argument should be an integer.")
  }
  if (num_successes < 0) {
    stop("Second argument should be 0 or above.")
  }
  if (sum(num_failures + num_successes) < 30) {
    stop("num_failures plus num_successes should be at least 30 for likelihood ratio test.")
  }
  if (num_successes < 1) {
    stop("There must be at least one success.")
  }

  if (!is.numeric(prob)) {
    stop("Argument prob should be numeric.")
  }
  if (length(prob) != 1) {
    stop("Argument prob should have length one.")
  }
  if (prob < 0 || prob > 1) {
    stop("Argument prob should be between 0 and 1.")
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

  calc_CI <- function(num_failures, num_successes, alternative, conf.level) {
    alpha <- 1 - conf.level
    obs_prob <- calc_MLE_negative_binomial_prob(num_failures, num_successes)

    calc_left_side_CI <- function(alpha) {
      helper <- function(param) {
        W <- calc_test_stat_negative_binomial_prob(num_failures, num_successes, param, "less")
        out <- W - stats::qnorm(p = alpha, lower.tail = FALSE)
        return(out)
      }
      searchLB <- 0 + 10 * .Machine$double.eps
      searchUB <- 1 - 10 * .Machine$double.eps
      side_one <- helper(searchLB)
      side_two <- helper(searchUB)

      if (sign(side_one) != sign(side_two)) {
        out <- stats::uniroot(helper, lower = searchLB, upper = searchUB, tol = .Machine$double.eps^.50)$root
      } else {
        out <- NA_real_
      }
      return(out)
    }
    calc_right_side_CI <- function(alpha) {
      helper <- function(param) {
        W <- calc_test_stat_negative_binomial_prob(num_failures, num_successes, param, "less")
        out <- W - stats::qnorm(p = alpha, lower.tail = TRUE)
        return(out)
      }
      searchLB <- 0 + 10 * .Machine$double.eps
      searchUB <- 1 - 10 * .Machine$double.eps
      side_one <- helper(searchLB)
      side_two <- helper(searchUB)

      if (sign(side_one) != sign(side_two)) {
        out <- stats::uniroot(helper, lower = searchLB, upper = searchUB, tol = .Machine$double.eps^.50)$root
      } else {
        out <- NA_real_
      }
      return(out)
    }

    if (alternative == "two.sided") {
      alpha <- alpha / 2
      # deal with edge case of MLE on boundary
      if (obs_prob == 1) {
        CI <- c(calc_left_side_CI(alpha), 1)
      } else if (obs_prob == 0) {
        CI <- c(0, calc_right_side_CI(alpha))
      } else {
        CI <- c(calc_left_side_CI(alpha), calc_right_side_CI(alpha))
      }
    } else if (alternative == "less") {
      if (obs_prob == 1) {
        CI <- c(calc_left_side_CI(alpha), 1)
      } else {
        CI <- c(0, calc_right_side_CI(alpha))
      }
    } else {
      if (obs_prob == 0) {
        CI <- c(0, calc_right_side_CI(alpha))
      } else {
        CI <- c(calc_left_side_CI(alpha), 1)
      }
    }

    return(CI)
  }

  W <- calc_test_stat_negative_binomial_prob(num_failures, num_successes, prob, alternative)

  # calculate p value
  if (alternative == "two.sided") {
    p.value <- stats::pchisq(q = W, df = 1, lower.tail = FALSE)
  } else if (alternative == "less") {
    p.value <- stats::pnorm(q = W, lower.tail = TRUE)
  } else {
    p.value <- stats::pnorm(q = W, lower.tail = FALSE)
  }

  CI <- calc_CI(num_failures, num_successes, alternative, conf.level)

  out <- list(statistic = W, p.value = p.value, conf.int = CI, conf.level = conf.level, alternative = alternative)
  class(out) <- c("one_sample_case_two", "lrtest")
  return(out)
}

#' @keywords internal
calc_test_stat_negative_binomial_prob_one_way <- function(num_failures, num_successes, fctr) {
  # Null
  obs_prob <- sum(num_successes) / (sum(num_successes) + sum(num_failures))

  W1 <- sum(stats::dnbinom(x = num_failures, size = num_successes, prob = obs_prob, log = TRUE))

  # alt
  likelihoods <- vector(mode = "numeric", length = length(levels(fctr)))
  for (i in seq_along(levels(fctr))) {
    l <- levels(fctr)[i]
    index <- which(fctr == l)
    tempFailure <- num_failures[index]
    tempSuccess <- num_successes[index]
    tempProb <- tempSuccess / (tempSuccess + tempFailure)
    likelihoods[i] <- sum(stats::dnbinom(x = tempFailure, size = tempSuccess, prob = tempProb, log = TRUE))
  }

  W2 <- sum(likelihoods)

  W <- 2 * (W2 - W1)
  W <- pmax(W, 0)

  return(W)
}

#' Test the equality of prob parameters of negative binomial distributions.
#'
#' @param num_failures a numeric vector indicating number of failures per group.
#' @param num_successes a numeric vector indicating number of successes per group.
#' @inheritParams gaussian_mu_one_way_test
#' @inherit gaussian_mu_one_way_test return
#' @inherit gaussian_mu_one_way_test source
#' @details
#' \itemize{
#' \item Null: All probs are equal. (prob_1 = prob_2 ... prob_k).
#' \item Alternative: At least one prob is not equal.
#' }
#' @examples
#' library(LRTesteR)
#'
#' # Null is true.
#' set.seed(1)
#' num_failures <- rnbinom(3, 50, .5)
#' num_successes <- rep(50, length(num_failures))
#' fctr <- factor(1:length(num_failures))
#' negative_binomial_prob_one_way_test(num_failures, num_successes, fctr, .95)
#'
#'
#' # Null is false
#' set.seed(1)
#' num_failures <- rnbinom(3, 50, c(.25, .50, .75))
#' num_successes <- rep(50, length(num_failures))
#' fctr <- factor(1:length(num_failures))
#' negative_binomial_prob_one_way_test(num_failures, num_successes, fctr, .95)
#' @export
negative_binomial_prob_one_way_test <- function(num_failures, num_successes, fctr, conf.level = 0.95) {
  if (length(num_failures) != length(num_successes)) {
    stop("The first two arguments should have the same length.")
  }
  if (length(num_failures) < 1) {
    stop("First argument should have positive length.")
  }
  if (!is.numeric(num_failures)) {
    stop("First argument should be numeric.")
  }
  if (any(num_failures != as.integer(num_failures))) {
    stop("First argument should only contain integers.")
  }
  if (any(num_failures < 0)) {
    stop("All elements in first argument should be 0 or above.")
  }
  if (length(num_successes) < 1) {
    stop("Second argument should have positive length.")
  }
  if (!is.numeric(num_successes)) {
    stop("Second argument should be numeric.")
  }
  if (any(num_successes != as.integer(num_successes))) {
    stop("Second argument should only contain integers.")
  }
  if (any(num_successes < 0)) {
    stop("All elements in second argument should be 0 or above.")
  }
  if (sum(num_failures + num_successes) < 60) {
    stop("num_failures plus num_successes should be at least 60 for likelihood ratio test.")
  }
  if (any(num_successes < 1)) {
    stop("There must be at least one success in num_successes per group.")
  }
  if (length(fctr) != length(num_failures)) {
    stop("Argument fctr should have same length as first argument.")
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
  if (length(conf.level) != 1) {
    stop("conf.level should have length one.")
  }
  if (!is.numeric(conf.level)) {
    stop("conf.level should be numeric.")
  }
  if (conf.level <= 0 || conf.level >= 1) {
    stop("conf.level should between zero and one.")
  }

  W <- calc_test_stat_negative_binomial_prob_one_way(num_failures, num_successes, fctr)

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
    tempOne <- num_failures
    tempOne <- tempOne[index]
    tempTwo <- num_successes
    tempTwo <- tempTwo[index]
    tempCI <- negative_binomial_prob_test(tempOne, tempTwo, .5, "two.sided", individual.conf.level)
    tempCI <- tempCI$conf.int
    CI[[l]] <- tempCI
  }

  out <- list(statistic = W, p.value = p.value, conf.ints = CI, overall.conf = conf.level, individ.conf = individual.conf.level, alternative = "two.sided")
  class(out) <- c("one_way_case_two", "lrtest")
  return(out)
}

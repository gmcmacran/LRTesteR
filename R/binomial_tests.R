#' @keywords internal
calc_MLE_binomial_prob <- function(arg1, arg2) {
  obs_prob <- arg1 / arg2
  return(obs_prob)
}

#' @keywords internal
calc_test_stat_binomial_prob <- function(arg1, arg2, prob, alternative) {
  obs_prob <- calc_MLE_binomial_prob(arg1, arg2)
  W <- 2 * (sum(stats::dbinom(x = arg1, size = arg2, prob = obs_prob, log = TRUE)) -
    sum(stats::dbinom(x = arg1, size = arg2, prob = prob, log = TRUE)))
  W <- pmax(W, 0)

  if (alternative != "two.sided") {
    W <- sign(obs_prob - prob) * W^.5
  }

  return(W)
}

#' Test the prob parameter of a binomial distribution.
#'
#' @inheritParams gaussian_mu_test
#' @param x Number of successes.
#' @param size Number of trials.
#' @param prob Hypothesized probability of success.
#' @inherit gaussian_mu_test return
#' @inherit gaussian_mu_test source
#' @examples
#' library(LRTesteR)
#'
#' # Null is true. 52 successes. 100 trials
#' binomial_prob_test(52, 100, .50, "two.sided")
#'
#' # Null is false. 75 successes. 100 trials
#' binomial_prob_test(75, 100, .50, "two.sided")
#' @export
binomial_prob_test <- function(x, size, prob, alternative = "two.sided", conf.level = 0.95) {
  if (length(x) != 1) {
    stop("First argument should have length 1.")
  }
  if (!is.numeric(x)) {
    stop("First argument should be numeric.")
  }
  if (x != as.integer(x)) {
    stop("First argument should be an integer.")
  }
  if (x < 0) {
    stop("First argument should be 0 or above.")
  }
  if (length(size) != 1) {
    stop("Second argument should have length 1.")
  }
  if (!is.numeric(size)) {
    stop("Second argument should be numeric.")
  }
  if (size != as.integer(size)) {
    stop("Second argument should be an integer.")
  }
  if (size < 0) {
    stop("Second argument should be 0 or above.")
  }
  if (size < 25) {
    stop("At least 25 trials should be done for likelihood ratio test.")
  }
  if (x > size) {
    stop("Argument x cannot be larger than size.")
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

  calc_CI <- function(x, size, alternative, conf.level) {
    alpha <- 1 - conf.level
    obs_prob <- calc_MLE_binomial_prob(x, size)

    calc_left_side_CI <- function(alpha) {
      helper <- function(param) {
        W <- calc_test_stat_binomial_prob(x, size, param, "less")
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
        W <- calc_test_stat_binomial_prob(x, size, param, "less")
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

  W <- calc_test_stat_binomial_prob(x, size, prob, alternative)

  # calculate p value
  if (alternative == "two.sided") {
    p.value <- stats::pchisq(q = W, df = 1, lower.tail = FALSE)
  } else if (alternative == "less") {
    p.value <- stats::pnorm(q = W, lower.tail = TRUE)
  } else {
    p.value <- stats::pnorm(q = W, lower.tail = FALSE)
  }

  CI <- calc_CI(x, size, alternative, conf.level)

  out <- list(statistic = W, p.value = p.value, conf.int = CI, conf.level = conf.level, alternative = alternative)
  class(out) <- c("one_sample_case_two", "lrtest")
  return(out)
}

#' @keywords internal
calc_test_stat_prob_one_way <- function(x, size, fctr) {
  # Null
  obs_prob <- base::sum(x) / sum(size)

  W1 <- sum(stats::dbinom(x = x, size = size, prob = obs_prob, log = TRUE))

  # alt
  likelihoods <- vector(mode = "numeric", length = length(levels(fctr)))
  for (i in seq_along(levels(fctr))) {
    l <- levels(fctr)[i]
    index <- which(fctr == l)
    tempX <- x[index]
    tempSize <- size[index]
    tempProb <- tempX / tempSize
    likelihoods[i] <- sum(stats::dbinom(x = tempX, size = tempSize, prob = tempProb, log = TRUE))
  }

  W2 <- sum(likelihoods)

  W <- 2 * (W2 - W1)
  W <- pmax(W, 0)

  return(W)
}

#' Test the equality of prob parameters of binomial distributions.
#'
#' @inheritParams gaussian_mu_one_way_test
#' @param x a numeric vector indicating number of successes per group.
#' @param size a numeric vector indicating number of attempts per group.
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
#' x <- rbinom(3, 50, .5)
#' size <- rep(50, length(x))
#' fctr <- factor(1:length(x))
#' binomial_prob_one_way_test(x, size, fctr, .95)
#'
#' # Null is false
#' set.seed(1)
#' x <- rbinom(3, 50, c(.25, .50, .75))
#' size <- rep(50, length(x))
#' fctr <- factor(1:length(x))
#' binomial_prob_one_way_test(x, size, fctr, .95)
#' @export
binomial_prob_one_way_test <- function(x, size, fctr, conf.level = 0.95) {
  if (length(x) != length(size)) {
    stop("The first two arguments should have the same length.")
  }
  if (length(x) < 1) {
    stop("First argument should have positive length.")
  }
  if (!is.numeric(x)) {
    stop("First argument should be numeric.")
  }
  if (any(x != as.integer(x))) {
    stop("First argument should only contain integers.")
  }
  if (any(x < 0)) {
    stop("All elements in first argument should be 0 or above.")
  }
  if (length(size) < 1) {
    stop("Second argument should have positive length.")
  }
  if (!is.numeric(size)) {
    stop("Second argument should be numeric.")
  }
  if (any(size != as.integer(size))) {
    stop("Second argument should only contain integers.")
  }
  if (any(size < 0)) {
    stop("All elements in second argument should be 0 or above.")
  }
  if (sum(size) < 50) {
    stop("At least 50 trials should be done for likelihood ratio test.")
  }
  if (any(x > size)) {
    stop("No values in x can be larger than values in size.")
  }
  if (length(fctr) != length(x)) {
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

  W <- calc_test_stat_prob_one_way(x, size, fctr)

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
    tempOne <- x
    tempOne <- tempOne[index]
    tempTwo <- size
    tempTwo <- tempTwo[index]
    tempCI <- binomial_prob_test(tempOne, tempTwo, .5, "two.sided", individual.conf.level)
    tempCI <- tempCI$conf.int
    CI[[l]] <- tempCI
  }

  out <- list(statistic = W, p.value = p.value, conf.ints = CI, overall.conf = conf.level, individ.conf = individual.conf.level, alternative = "two.sided")
  class(out) <- c("one_way_case_two", "lrtest")
  return(out)
}

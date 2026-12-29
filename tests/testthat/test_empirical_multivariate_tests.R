###############################################
# Multivariate mean: Null True
###############################################
set.seed(1)
x <- matrix(rnorm(200), ncol = 2)
test <- empirical_mv_mean_test(x, c(0, 0))

test_that("Check structure.", {
  expect_true(all(class(test) == c("one_sample_case_three", "lrtest")))
  expect_true(length(test) == 5)
  expect_true(all(names(test) == c("statistic", "p.value", "conf.int", "conf.level", "alternative")))
  expect_true(is.matrix(test$conf.int))
  expect_equal(dim(test$conf.int), c(2, 2))
})

test_that("Check contents", {
  expect_true(test$p.value > .05)
  expect_true(test$statistic >= 0)
  expect_true(all(test$conf.int[, 1] < 0 & 0 < test$conf.int[, 2]))
  expect_output(print(test))
})

test_that("Data frame input matches matrix input", {
  expect_equal(
    empirical_mv_mean_test(data.frame(x1 = x[, 1], x2 = x[, 2]), c(0, 0))$statistic,
    test$statistic
  )
})

###############################################
# Multivariate mean: Null False
###############################################
set.seed(1)
x <- matrix(rnorm(200, 1), ncol = 2)
test <- empirical_mv_mean_test(x, c(0, 0))

test_that("Check contents", {
  expect_true(test$p.value < .05)
  expect_true(test$statistic > 0)
})

###############################################
# Multivariate mean: cross-check against emplik
###############################################
set.seed(3)
x <- matrix(rnorm(120), ncol = 3)
mu <- c(.1, -.2, .3)
test_that("Statistic matches emplik", {
  expect_equal(
    empirical_mv_mean_test(x, mu)$statistic,
    unname(emplik::el.test(sweep(x, 2, mu, "-"), mu = rep(0, 3))$"-2LLR"),
    tolerance = .1^6
  )
})

test_that("Statistic is zero at the sample mean vector", {
  expect_equal(empirical_mv_mean_test(x, colMeans(x))$statistic, 0, tolerance = .1^4)
})

###############################################
# Correlation: Null True
###############################################
set.seed(1)
x <- matrix(rnorm(200), ncol = 2)
test <- empirical_correlation_test(x, 0)

test_that("Check structure.", {
  expect_true(all(class(test) == c("one_sample_case_three", "lrtest")))
  expect_true(length(test) == 5)
  expect_true(all(names(test) == c("statistic", "p.value", "conf.int", "conf.level", "alternative")))
})

test_that("Check contents", {
  expect_true(test$p.value > .05)
  expect_true(test$statistic >= 0)
  expect_true(test$conf.int[1] < 0 && 0 < test$conf.int[2])
  expect_output(print(test))
})

###############################################
# Correlation: Null False
###############################################
set.seed(1)
x <- matrix(rnorm(200), ncol = 2)
x[, 2] <- x[, 1] + rnorm(100)
test <- empirical_correlation_test(x, 0, "greater")

test_that("Check contents", {
  expect_true(test$p.value < .05)
  expect_true(test$statistic > 0)
  expect_true(test$conf.int[1] > 0)
  expect_true(is.na(test$conf.int[2]))
})

set.seed(1)
x <- matrix(rnorm(200), ncol = 2)
x[, 2] <- -x[, 1] + rnorm(100)
test_that("Check less alternative", {
  expect_true(empirical_correlation_test(x, 0, "less")$p.value < .05)
  expect_true(empirical_correlation_test(x, 0, "greater")$p.value > .95)
})

###############################################
# Correlation: profiling can only improve on sample moments
###############################################
set.seed(1)
x <- matrix(rnorm(200), ncol = 2)
x[, 2] <- .5 * x[, 1] + rnorm(100, 0, sqrt(.75))
test_that("Profiled statistic is no larger than at sample moments", {
  m1 <- mean(x[, 1])
  m2 <- mean(x[, 2])
  v1 <- mean((x[, 1] - m1)^2)
  v2 <- mean((x[, 2] - m2)^2)
  u <- (x[, 1] - m1) / sqrt(v1)
  v <- (x[, 2] - m2) / sqrt(v2)
  fixed <- cbind(u, v, u^2 - 1, v^2 - 1, u * v - .5)
  expect_true(
    empirical_correlation_test(x, .5)$statistic <=
      LRTesteR:::calc_el_solution(fixed)$W + .1^4
  )
})

test_that("Stacked correlation equations match emplik at fixed nuisance parameters", {
  m1 <- mean(x[, 1])
  m2 <- mean(x[, 2])
  v1 <- mean((x[, 1] - m1)^2)
  v2 <- mean((x[, 2] - m2)^2)
  u <- (x[, 1] - m1) / sqrt(v1)
  v <- (x[, 2] - m2) / sqrt(v2)
  fixed <- cbind(u, v, u^2 - 1, v^2 - 1, u * v - .5)
  expect_equal(
    LRTesteR:::calc_el_solution(fixed)$W,
    unname(emplik::el.test(fixed, mu = rep(0, 5))$"-2LLR"),
    tolerance = .1^6
  )
})

###############################################
# Input checking
###############################################
test_that("mv mean input checking works", {
  expect_error(empirical_mv_mean_test(rnorm(50), c(0)), "Argument x should be a numeric matrix or data frame.")
  expect_error(empirical_mv_mean_test(matrix(rnorm(50), ncol = 1), c(0)), "Argument x should have at least two columns.")
  expect_error(empirical_mv_mean_test(matrix(rnorm(6), ncol = 3), c(0, 0, 0)), "Argument x should have more observations than columns.")
  expect_error(empirical_mv_mean_test(matrix(rnorm(100), ncol = 2), c(0)), "Argument mu should have length equal to the number of columns of x.")
  expect_error(empirical_mv_mean_test(matrix(rnorm(100), ncol = 2), c("a", "b")), "Argument mu should be numeric.")
  expect_error(empirical_mv_mean_test(matrix(rnorm(100), ncol = 2), c(0, NA)), "Argument mu should not contain NA or non-finite values.")
  expect_error(empirical_mv_mean_test(matrix(c(rnorm(49), NA, rnorm(50)), ncol = 2), c(0, 0)), "Argument x should not contain NA or non-finite values.")
  expect_error(empirical_mv_mean_test(matrix(rnorm(100), ncol = 2), c(0, 0), "greater"), "Argument alternative should be 'two.sided' for this test.")
  expect_error(empirical_mv_mean_test(matrix(rnorm(100), ncol = 2), c(0, 0), "two.sided", 1), "conf.level should between zero and one.")
  expect_error(empirical_mv_mean_test(data.frame(a = rnorm(50), b = letters[1:50]), c(0, 0)), "Argument x should be numeric.")
})

set.seed(1)
x <- matrix(rnorm(100), ncol = 2)
test_that("correlation input checking works", {
  expect_error(empirical_correlation_test(matrix(rnorm(50), ncol = 1), 0), "Argument x should have exactly two columns.")
  expect_error(empirical_correlation_test(matrix(rnorm(150), ncol = 3), 0), "Argument x should have exactly two columns.")
  expect_error(empirical_correlation_test(cbind(rnorm(50), rep(1, 50)), 0), "Each column of x should have at least two unique values.")
  expect_error(empirical_correlation_test(x, c(0, .5)), "The tested parameter should have length one.")
  expect_error(empirical_correlation_test(x, "foo"), "The tested parameter should be numeric.")
  expect_error(empirical_correlation_test(x, NA_real_), "The tested parameter should not be NA or non-finite.")
  expect_error(empirical_correlation_test(x, -1), "The tested parameter must be greater than -1 and less than 1.")
  expect_error(empirical_correlation_test(x, 1), "The tested parameter must be greater than -1 and less than 1.")
  expect_error(empirical_correlation_test(x, 1.5), "The tested parameter must be greater than -1 and less than 1.")
  expect_error(empirical_correlation_test(x, 0, "lesss"), "Argument alternative should be 'two.sided', 'less', or 'greater.'")
  expect_error(empirical_correlation_test(x, 0, "less", "foo"), "conf.level should be numeric.")
})

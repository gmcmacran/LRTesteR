###############################################
# Skewness: Null True
###############################################
set.seed(1)
x <- rnorm(100, 0, 1)
test <- empirical_skewness_test(x, 0, "two.sided")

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
# Skewness: Null False
###############################################
set.seed(2)
x <- rgamma(100, 2, 1)
test <- empirical_skewness_test(x, 0, "greater")

test_that("Check contents", {
  expect_true(test$p.value < .05)
  expect_true(test$statistic > 0)
  expect_true(test$conf.int[1] > 0)
  expect_true(is.na(test$conf.int[2]))
})

set.seed(2)
x <- -rgamma(100, 2, 1)
test_that("Check less alternative", {
  expect_true(empirical_skewness_test(x, 0, "less")$p.value < .05)
  expect_true(empirical_skewness_test(x, 0, "greater")$p.value > .95)
})

###############################################
# Skewness: profiled statistic is zero at the sample moments
###############################################
set.seed(7)
x <- rgamma(60, 2, 1)
moments <- LRTesteR:::sample_moments(x)
test_that("W is zero at the sample skewness", {
  expect_equal(empirical_skewness_test(x, moments[["skewness"]])$statistic, 0, tolerance = .1^4)
  # Profiling can only improve on the sample mean and variance.
  mu <- mean(x)
  v <- mean((x - mu)^2)
  fixed <- cbind(x - mu, (x - mu)^2 - v, (x - mu)^3 / v^1.5 - 0)
  expect_true(empirical_skewness_test(x, 0)$statistic <= LRTesteR:::calc_el_solution(fixed)$W + .1^4)
})

###############################################
# Kurtosis: Null True
###############################################
set.seed(1)
x <- rnorm(100, 0, 1)
test <- empirical_kurtosis_test(x, 0, "two.sided")

test_that("Check structure.", {
  expect_true(all(class(test) == c("one_sample_case_three", "lrtest")))
  expect_true(length(test) == 5)
  expect_true(all(names(test) == c("statistic", "p.value", "conf.int", "conf.level", "alternative")))
})

test_that("Check contents", {
  expect_true(test$p.value > .05)
  expect_true(test$statistic >= 0)
  expect_true(test$conf.int[1] < 0 && 0 < test$conf.int[2])
})

###############################################
# Kurtosis: Null False
###############################################
set.seed(2)
x <- rgamma(100, 2, 1)
test <- empirical_kurtosis_test(x, 0, "greater")

test_that("Check contents", {
  expect_true(test$p.value < .05)
  expect_true(test$statistic > 0)
})


###############################################
# Kurtosis: W is zero at the sample excess kurtosis
###############################################
set.seed(7)
x <- rgamma(60, 2, 1)
moments <- LRTesteR:::sample_moments(x)
test_that("W is zero at the sample kurtosis", {
  expect_equal(empirical_kurtosis_test(x, moments[["kurtosis"]])$statistic, 0, tolerance = .1^4)
})

test_that("Hypothesized kurtosis below -2 gives Inf", {
  set.seed(1)
  x <- rnorm(50)
  test <- empirical_kurtosis_test(x, -2.5)
  expect_true(is.infinite(test$statistic))
  expect_equal(test$p.value, 0)
})

###############################################
# Joint skewness and kurtosis: Null True
###############################################
set.seed(1)
x <- rnorm(100, 0, 1)
test <- empirical_skewness_kurtosis_test(x, 0, 0)

test_that("Check structure.", {
  expect_true(all(class(test) == c("one_sample_case_three", "lrtest")))
  expect_true(length(test) == 5)
  expect_true(all(names(test) == c("statistic", "p.value", "conf.int", "conf.level", "alternative")))
  expect_equal(test$alternative, "two.sided")
  expect_true(all(is.na(test$conf.int)))
})

test_that("Check contents", {
  expect_true(test$p.value > .05)
  expect_true(test$statistic >= 0)
  expect_output(print(test))
})

###############################################
# Joint skewness and kurtosis: Null False
###############################################
set.seed(2)
x <- rgamma(100, 2, 1)
test_that("Check contents", {
  expect_true(empirical_skewness_kurtosis_test(x, 0, 0)$p.value < .05)
  expect_true(empirical_skewness_kurtosis_test(x, 0, 3)$p.value < .05)
})

test_that("W is zero at the sample moments", {
  set.seed(7)
  x <- rgamma(60, 2, 1)
  moments <- LRTesteR:::sample_moments(x)
  expect_equal(
    empirical_skewness_kurtosis_test(x, moments[["skewness"]], moments[["kurtosis"]])$statistic,
    0, tolerance = .1^4
  )
})

test_that("Pair below the Pearson bound gives Inf", {
  set.seed(1)
  x <- rnorm(50)
  test <- empirical_skewness_kurtosis_test(x, 2, 0)
  expect_true(is.infinite(test$statistic))
  expect_equal(test$p.value, 0)
})

###############################################
# Input checking
###############################################
test_that("x input checking works", {
  expect_error(empirical_skewness_test(c(1, 2, 3, 4), 0), "Argument x should have at least five observations.")
  expect_error(empirical_skewness_test(rep("foo", 50), 0), "Argument x should be numeric.")
  expect_error(empirical_skewness_test(c(rnorm(49), NA), 0), "Argument x should not contain NA or non-finite values.")
  expect_error(empirical_skewness_test(rep(1, 50), 0), "Argument x should have at least three unique values.")
  expect_error(empirical_kurtosis_test(c(1, 2, 3, 4), 0), "Argument x should have at least five observations.")
  expect_error(empirical_kurtosis_test(rep("foo", 50), 0), "Argument x should be numeric.")
  expect_error(empirical_kurtosis_test(c(rnorm(49), Inf), 0), "Argument x should not contain NA or non-finite values.")
  expect_error(empirical_skewness_kurtosis_test(rep(1, 50), 0, 0), "Argument x should have at least three unique values.")
})

set.seed(1)
x <- rnorm(50)
test_that("tested parameter input checking works", {
  expect_error(empirical_skewness_test(x, c(0, 1)), "The tested parameter should have length one.")
  expect_error(empirical_skewness_test(x, "foo"), "The tested parameter should be numeric.")
  expect_error(empirical_skewness_test(x, Inf), "The tested parameter should not be NA or non-finite.")
  expect_error(empirical_kurtosis_test(x, c(0, 1)), "The tested parameter should have length one.")
  expect_error(empirical_kurtosis_test(x, "foo"), "The tested parameter should be numeric.")
  expect_error(empirical_skewness_kurtosis_test(x, 0, "foo"), "The kurtosis parameter should be numeric.")
  expect_error(empirical_skewness_kurtosis_test(x, "foo", 0), "The skewness parameter should be numeric.")
})

test_that("alternative and conf.level input checking works", {
  expect_error(empirical_skewness_test(x, 0, c("two.sided", "less")), "Argument alternative should have length one.")
  expect_error(empirical_skewness_test(x, 0, 1), "Argument alternative should be a character.")
  expect_error(empirical_skewness_test(x, 0, "lesss"), "Argument alternative should be 'two.sided', 'less', or 'greater.'")
  expect_error(empirical_skewness_test(x, 0, "less", c(.50, .75)), "conf.level should have length one.")
  expect_error(empirical_skewness_test(x, 0, "less", "foo"), "conf.level should be numeric.")
  expect_error(empirical_skewness_test(x, 0, "less", 0), "conf.level should between zero and one.")
  expect_error(empirical_kurtosis_test(x, 0, "lesss"), "Argument alternative should be 'two.sided', 'less', or 'greater.'")
  expect_error(empirical_skewness_kurtosis_test(x, 0, 0, 1), "conf.level should between zero and one.")
})

###############################################
# Fixed nuisance cross-check against emplik
###############################################
# At fixed mu and variance the stacked equations are an emplik problem.
set.seed(7)
x <- rgamma(40, 2, 1)
mu <- mean(x)
v <- mean((x - mu)^2)
moments <- LRTesteR:::sample_moments(x)
skew_fixed <- cbind(x - mu, (x - mu)^2 - v, (x - mu)^3 / v^1.5)
kurt_fixed <- cbind(x - mu, (x - mu)^2 - v, (x - mu)^4 / v^2 - 3)
# Shifted from the sample moments so that 0 is inside the convex hull.
joint_fixed <- cbind(
  x - mu, (x - mu)^2 - v,
  (x - mu)^3 / v^1.5 - (moments[["skewness"]] - .5),
  (x - mu)^4 / v^2 - 3 - (moments[["kurtosis"]] + .5)
)
test_that("Stacked equations match emplik at fixed nuisance parameters", {
  expect_equal(LRTesteR:::calc_el_solution(skew_fixed)$W, unname(emplik::el.test(skew_fixed, mu = c(0, 0, 0))$"-2LLR"), tolerance = .1^6)
  expect_equal(LRTesteR:::calc_el_solution(kurt_fixed)$W, unname(emplik::el.test(kurt_fixed, mu = c(0, 0, 0))$"-2LLR"), tolerance = .1^6)
  expect_equal(LRTesteR:::calc_el_solution(joint_fixed)$W, unname(emplik::el.test(joint_fixed, mu = rep(0, 4))$"-2LLR"), tolerance = .1^6)
})

###############################################
# Invariance: skewness and kurtosis do not depend on location or scale
###############################################
set.seed(5)
x <- rgamma(50, 3, 2)
test_that("Check invariance", {
  expect_equal(
    empirical_skewness_test(x, 1)$statistic,
    empirical_skewness_test(10 + 7 * x, 1)$statistic,
    tolerance = .1^4
  )
  expect_equal(
    empirical_kurtosis_test(x, 1)$statistic,
    empirical_kurtosis_test(10 + 7 * x, 1)$statistic,
    tolerance = .1^4
  )
})

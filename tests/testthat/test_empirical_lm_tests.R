###############################################
# Null True
###############################################
set.seed(3)
dat <- data.frame(y = rnorm(100), x = rnorm(100))
test <- empirical_lm_test(y ~ x, data = dat, b0 = 0, param = "x")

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
# Null False, by name and by position
###############################################
set.seed(2)
dat <- data.frame(y = 1 + 2 * (x <- rnorm(100)) + rnorm(100), x = x)
test <- empirical_lm_test(y ~ x, data = dat, b0 = 0, param = "x")

test_that("Check contents", {
  expect_true(test$p.value < .05)
  expect_true(test$statistic > 0)
  expect_true(test$conf.int[1] > 0)
})

test_that("Position and name agree", {
  expect_equal(
    empirical_lm_test(y ~ x, data = dat, b0 = 0, param = 2)$statistic,
    test$statistic
  )
  expect_true(empirical_lm_test(y ~ x, data = dat, b0 = 0, param = "x", "greater")$p.value < .05)
  expect_true(empirical_lm_test(y ~ x, data = dat, b0 = 0, param = "x", "less")$p.value > .95)
  expect_true(empirical_lm_test(y ~ x, data = dat, b0 = 2, param = "x")$p.value > .05)
})

###############################################
# Joint test of all coefficients
###############################################
set.seed(2)
dat <- data.frame(y = 1 + 2 * (x <- rnorm(100)) + rnorm(100), x = x)
fit <- stats::lm(y ~ x, data = dat)
X <- stats::model.matrix(fit)
y <- stats::model.response(stats::model.frame(fit))
b <- stats::coef(fit) + c(.05, -.1)
ev <- X * as.vector(y - X %*% b)

test_that("Testing all coefficients matches emplik", {
  test <- empirical_lm_test(y ~ x, data = dat, b0 = b, param = c("(Intercept)", "x"))
  expect_equal(test$statistic, unname(emplik::el.test(ev, mu = c(0, 0))$"-2LLR"), tolerance = .1^6)
  expect_true(all(is.na(test$conf.int)))
  expect_true(test$p.value > .05)
})

test_that("Joint test rejects a false pair", {
  expect_true(empirical_lm_test(y ~ x, data = dat, b0 = c(0, 0), param = c(1, 2))$p.value < .05)
})

###############################################
# Profiled statistic is no larger than at the OLS nuisance estimate
###############################################
test_that("Profiled statistic is no larger than at OLS nuisance values", {
  # Intercept fixed at its OLS value, slope tested at 0.
  ev_fixed <- X * as.vector(y - X %*% c(stats::coef(fit)[1], 0))
  expect_true(
    empirical_lm_test(y ~ x, data = dat, b0 = 0, param = "x")$statistic <=
      LRTesteR:::calc_el_solution(ev_fixed)$W + .1^4
  )
})

###############################################
# Regression through the origin (no intercept)
###############################################
set.seed(2)
dat <- data.frame(y = 2 * (x <- rnorm(100)) + rnorm(100), x = x)
test_that("No-intercept model works", {
  expect_true(empirical_lm_test(y ~ x + 0, data = dat, b0 = 2, param = "x")$p.value > .05)
  expect_true(empirical_lm_test(y ~ x + 0, data = dat, b0 = 0, param = "x")$p.value < .05)
})

###############################################
# Complete cases: NA rows are dropped by lm
###############################################
set.seed(2)
dat <- data.frame(y = 1 + 2 * (x <- rnorm(100)) + rnorm(100), x = x)
dat$y[1] <- NA
test_that("One NA row does not break the test", {
  test <- empirical_lm_test(y ~ x, data = dat, b0 = 2, param = "x")
  expect_true(is.finite(test$statistic))
  expect_true(test$p.value > .05)
})

###############################################
# Input checking
###############################################
set.seed(1)
dat <- data.frame(y = rnorm(50), x = rnorm(50))
test_that("formula and data input checking works", {
  expect_error(empirical_lm_test("y ~ x", data = dat, b0 = 0, param = "x"), "Argument formula should be a formula.")
  expect_error(empirical_lm_test(y ~ x, data = dat$x, b0 = 0, param = "x"), "Argument data should be a data frame.")
  expect_error(empirical_lm_test(y ~ x, data = dat, b0 = "foo", param = "x"), "Argument b0 should be numeric with positive length.")
  expect_error(empirical_lm_test(y ~ x, data = dat, b0 = NA_real_, param = "x"), "Argument b0 should not contain NA or non-finite values.")
  expect_error(empirical_lm_test(y ~ x, data = dat, b0 = c(0, 1), param = "x"), "Argument b0 and param should have the same length.")
  expect_error(empirical_lm_test(y ~ x, data = dat, b0 = 0, param = character(0)), "Argument param should have positive length.")
})

test_that("param input checking works", {
  expect_error(empirical_lm_test(y ~ x, data = dat, b0 = 0, param = "z"), "distinct names of coefficients")
  expect_error(empirical_lm_test(y ~ x, data = dat, b0 = 0, param = 0), "distinct positions between 1 and the number of coefficients.")
  expect_error(empirical_lm_test(y ~ x, data = dat, b0 = 0, param = 3), "distinct positions between 1 and the number of coefficients.")
  expect_error(empirical_lm_test(y ~ x, data = dat, b0 = 0, param = 1.5), "distinct positions between 1 and the number of coefficients.")
  expect_error(empirical_lm_test(y ~ x, data = dat, b0 = c(0, 0), param = c("x", "x")), "distinct names of coefficients")
  expect_error(empirical_lm_test(y ~ x, data = dat, b0 = c(0, 0), param = c("x", "(Intercept)"), "less"), "should be 'two.sided' when testing more than one coefficient.")
  expect_error(empirical_lm_test(y ~ x, data = dat, b0 = 0, param = TRUE), "Argument param should be a character vector of names or a numeric vector of positions.")
})

test_that("alternative and conf.level input checking works", {
  expect_error(empirical_lm_test(y ~ x, data = dat, b0 = 0, param = "x", "lesss"), "Argument alternative should be 'two.sided', 'less', or 'greater.'")
  expect_error(empirical_lm_test(y ~ x, data = dat, b0 = 0, param = "x", "less", c(.5, .75)), "conf.level should have length one.")
  expect_error(empirical_lm_test(y ~ x, data = dat, b0 = 0, param = "x", "less", 1), "conf.level should between zero and one.")
})

test_that("Rank deficient model fails loudly", {
  dat$x2 <- 2 * dat$x
  expect_error(empirical_lm_test(y ~ x + x2, data = dat, b0 = 0, param = "x"), "rank deficient")
})

#' @keywords internal
#' Probabilities under the null for the variance tests. Two constraints. One
#' for the mean (nuisance) and one for the variance. Matches _opt_var in
#' statsmodels' emplike module. The nuisance mean is profiled out. It must
#' stay strictly inside the range of x for the mean constraint to be solvable.
#' The profile can have disjoint feasible regions in mu, so a coarse grid
#' search brackets the minimum before Brent polishes it.
calc_null_p_variance <- function(x, sigma.squared) {
  build_est_vect <- function(mu) {
    est_vect <- cbind(x - mu, (x - mu)^2 - sigma.squared)
    return(est_vect)
  }
  profile_helper <- function(mu) {
    out <- calc_el_solution(build_est_vect(mu))$W
    return(out)
  }
  buffer <- (max(x) - min(x)) * .Machine$double.eps^.5
  mus <- seq(min(x) + buffer, max(x) - buffer, length.out = 21)
  Ws <- vapply(mus, profile_helper, numeric(1))
  i <- which.min(Ws)
  opt <- stats::optim(
    par = mus[i], fn = profile_helper, method = "Brent",
    lower = mus[max(i - 1, 1)], upper = mus[min(i + 1, length(mus))]
  )

  p <- calc_el_solution(build_est_vect(opt$par))$p

  # division by near zero numbers can cause -Inf and Inf
  # underflow
  p <- pmax(p, .Machine$double.eps)
  p <- pmin(p, 1 - .Machine$double.eps)

  return(p)
}

#' @keywords internal
#' One group's -2 log empirical likelihood ratio at a hypothesized value.
#' Used by the one way tests. Not checked here because candidate values
#' during the outer optimization may be infeasible for a group. An infeasible
#' value produces a large W, steering the optimizer away.
calc_group_W <- function(x, value, calc_null_p) {
  obs_p <- rep(1 / length(x), length(x))
  null_p <- calc_null_p(x, value)
  W <- 2 * (sum(log(obs_p)) - sum(log(null_p)))
  W <- pmax(W, 0) # underflow
  return(W)
}

#' @keywords internal
#' Helper to solve the inner empirical likelihood problem for a matrix of
#' estimating equations. Each row of est_vect is an observation. Each column
#' is a constraint. Lambda (one element per constraint) is found by maximizing
#' the log star objective with Newton's method. The log star function extends
#' log below 1/n so the objective is defined for all lambda.
#' Based on chapter 12 of Owen's Empirical Likelihood book and the
#' emplike module of statsmodels.
calc_el_solution <- function(est_vect) {
  n <- nrow(est_vect)

  log_star <- function(z) {
    ifelse(z >= 1 / n, log(pmax(z, 1 / n)), log(1 / n) - 1.5 + 2 * n * z - (n * z)^2 / 2)
  }
  log_star_d1 <- function(z) {
    ifelse(z >= 1 / n, 1 / pmax(z, 1 / n), 2 * n - n^2 * z)
  }
  log_star_d2 <- function(z) {
    ifelse(z >= 1 / n, -1 / pmax(z, 1 / n)^2, -n^2)
  }

  calc_objective <- function(lambda) {
    z <- as.vector(1 + est_vect %*% lambda)
    return(sum(log_star(z)))
  }

  lambda <- rep(0, ncol(est_vect))
  for (i in seq_len(100)) {
    z <- as.vector(1 + est_vect %*% lambda)
    grad <- as.vector(crossprod(est_vect, log_star_d1(z)))
    if (max(abs(grad)) < .Machine$double.eps^.5) {
      break
    }

    neg_hess <- crossprod(est_vect * sqrt(-log_star_d2(z)))
    step <- tryCatch(as.vector(solve(neg_hess, grad)), error = function(e) NULL)
    if (is.null(step)) {
      # The Hessian is singular when the estimating equations are
      # linearly dependent (for example, only two distinct rows). Use
      # the Moore-Penrose pseudoinverse, which gives the minimum-norm
      # Newton step in the row space, instead of stopping with the
      # current lambda.
      eig <- tryCatch(eigen(neg_hess, symmetric = TRUE), error = function(e) NULL)
      if (is.null(eig)) {
        break
      }
      keep <- eig$values > max(eig$values) * .Machine$double.eps^.5
      if (!any(keep)) {
        break
      }
      step <- as.vector(eig$vectors[, keep, drop = FALSE] %*% ((t(eig$vectors[, keep, drop = FALSE]) %*% grad) / eig$values[keep]))
    }

    step_size <- 1
    while (calc_objective(lambda + step_size * step) < calc_objective(lambda) && step_size > .1^4) {
      step_size <- step_size / 2
    }
    lambda <- lambda + step_size * step
  }

  z <- as.vector(1 + est_vect %*% lambda)
  p <- 1 / (n * z)
  W <- 2 * sum(log_star(z))

  return(list(p = p, W = W))
}

#' @keywords internal
#' Profile an empirical likelihood statistic over nuisance parameters.
#' `make_est` maps a nuisance parameter vector to an n x k matrix of
#' estimating equations and `transform` maps the unconstrained optimizer
#' parameters to a nuisance parameter vector, so that constraints such as a
#' positive variance are handled by the transformation (typically exp()).
#' The inner problem is solved with calc_el_solution. In regions where no
#' positive weights meet the estimating equations the pseudo-likelihood
#' objective still returns a finite value, so the objective adds a penalty
#' growing with the distance of the weights from summing to one. If the
#' first search does not end at a feasible solution (positive weights
#' summing to one), the remaining starting values are tried and the best
#' feasible statistic is kept. Inf is returned when no feasible solution
#' is found at any start, which is the limiting statistic when the
#' hypothesis is outside the convex hull of the estimating equations.
calc_profile_el_W <- function(make_est, transform, start, extra_starts = list()) {
  eval_sol <- function(par) {
    sol <- tryCatch(calc_el_solution(make_est(transform(par))), error = function(e) NULL)
    return(sol)
  }
  feasible <- function(sol) {
    !is.null(sol) && is.finite(sol$W) && min(sol$p) > 0 && abs(sum(sol$p) - 1) <= .1^4
  }
  objective <- function(par) {
    sol <- eval_sol(par)
    if (is.null(sol) || !is.finite(sol$W)) {
      return(1e10)
    }
    if (!feasible(sol)) {
      # Steer the search back toward weights that sum to one instead of
      # following the pseudo-likelihood into an infeasible region.
      return(sol$W + 1000 * abs(log(max(sum(sol$p), 1e-300))))
    }
    return(sol$W)
  }
  run_from <- function(st) {
    cur <- st
    best <- NULL
    for (r in 1:2) {
      opt <- tryCatch(
        suppressWarnings(stats::optim(cur, objective, method = "Nelder-Mead", control = list(maxit = 400, reltol = 1e-10))),
        error = function(e) NULL
      )
      if (is.null(opt)) {
        break
      }
      if (!is.null(best) && opt$value >= best$value - 1e-9) {
        cur <- opt$par
        break
      }
      best <- opt
      cur <- opt$par
    }
    return(best)
  }

  first <- run_from(start)
  if (!is.null(first) && feasible(eval_sol(first$par))) {
    return(first$value)
  }

  best_W <- Inf
  for (st in extra_starts) {
    opt <- run_from(st)
    if (!is.null(opt) && feasible(eval_sol(opt$par)) && opt$value < best_W) {
      best_W <- opt$value
    }
  }
  return(best_W)
}

#' @keywords internal
#' Invert a profiled empirical likelihood statistic to get a two-sided
#' confidence interval. `Wfun` returns the (unsigned) statistic for a
#' hypothesized value and `crit` is the chi-square critical value for the
#' desired side. The search expands geometrically from `centre` (the
#' sample estimate, where the statistic is near zero) until the
#' statistic exceeds `crit`, then refines with uniroot. `lower_bound` and
#' `upper_bound` are hard limits that the parameter must stay strictly
#' inside; an endpoint that cannot be bracketed inside the limits is NA.
invert_el_W <- function(Wfun, centre, crit, step0, lower_bound = -Inf, upper_bound = Inf) {
  f <- function(theta) {
    W <- tryCatch(Wfun(theta), error = function(e) Inf)
    if (!is.finite(W)) {
      return(Inf)
    }
    return(W - crit)
  }
  if (!is.finite(centre)) {
    return(c(NA_real_, NA_real_))
  }
  f_centre <- f(centre)
  if (is.na(f_centre) || f_centre > 0) {
    return(c(NA_real_, NA_real_))
  }
  if (!is.finite(step0) || step0 <= 0) {
    step0 <- max(1, .1 * (1 + abs(centre)))
  }

  find_side <- function(direction) {
    limit <- if (direction < 0) lower_bound else upper_bound
    step <- step0
    for (i in 1:80) {
      cand <- centre + direction * step
      if (is.finite(limit) && ((direction < 0 && cand <= limit) || (direction > 0 && cand >= limit))) {
        # Clamp just inside the hard limit and test there.
        inward <- max(1e-8, 1e-9 * (1 + abs(limit)))
        cand <- if (direction < 0) limit + inward else limit - inward
        if (f(cand) > 0) {
          out <- tryCatch(
            stats::uniroot(f, lower = min(cand, centre), upper = max(cand, centre), tol = .Machine$double.eps^.5)$root,
            error = function(e) NA_real_
          )
          return(out)
        }
        return(NA_real_)
      }
      if (f(cand) > 0) {
        out <- tryCatch(
          stats::uniroot(f, lower = min(cand, centre), upper = max(cand, centre), tol = .Machine$double.eps^.5)$root,
          error = function(e) NA_real_
        )
        return(out)
      }
      step <- step * 2
      if (step > 1e12 * (1 + abs(centre))) {
        return(NA_real_)
      }
    }
    return(NA_real_)
  }

  return(c(find_side(-1), find_side(1)))
}

# noise_fun functions with the attribute all_designs = TRUE get the whole
# simulation data at once and return one variance per design.

all_designs <- function(f) {
  attr(f, "all_designs") <- TRUE
  f
}
# an all-designs function that just loops over the designs
looped <- function(per_design) all_designs(function(dat) sapply(dat, per_design))

search_nf <- function(seed, noise_fun, simfun = function(n) stats::rnorm(1, n / 200),
                      boundaries = c(20, 200), power = .5, surrogate = "gpr", ...) {
  set.seed(seed)
  ds <- suppressMessages(suppressWarnings(find.design(simfun = simfun, boundaries = boundaries,
                                     power = power, evaluations = 300, aggregate_fun = lin_agg,
                                     noise_fun = noise_fun, surrogate = surrogate, silent = TRUE, ...)))
  list(final = ds$final, dat = ds$dat, n_updates = ds$n_updates,
       sd = simulations_data(ds), after = stats::runif(1))
}

test_that("all designs: a looping function gives the per-design results exactly", {
  for (seed in 1:3) {
    a <- search_nf(seed, lin_noise)
    b <- search_nf(seed, looped(lin_noise))
    expect_identical(a, b, info = paste("seed", seed))
  }
})

test_that("all designs: identical with two design parameters", {
  sim2 <- function(n, k) stats::rnorm(1, n / 200 + k / 20)
  a <- search_nf(1, lin_noise, simfun = sim2, boundaries = list(n = c(20, 200), k = c(1, 10)),
                 power = 1, costfun = function(n, k) n + 5 * k)
  b <- search_nf(1, looped(lin_noise), simfun = sim2, boundaries = list(n = c(20, 200), k = c(1, 10)),
                 power = 1, costfun = function(n, k) n + 5 * k)
  expect_identical(a, b)
})

test_that("all designs: identical in the SE-only GPR (ci rule, other surrogates) and with continue", {
  a <- search_nf(2, lin_noise, surrogate = "logreg", ci = .001)
  b <- search_nf(2, looped(lin_noise), surrogate = "logreg", ci = .001)
  expect_identical(a, b)
  run_continue <- function(nf) {
    set.seed(5)
    ds <- suppressWarnings(find.design(simfun = sim_ttest, boundaries = c(20, 200), power = .8,
                                       evaluations = 200, surrogate = "gpr", noise_fun = nf,
                                       silent = TRUE))
    ds2 <- suppressWarnings(find.design(continue = ds, evaluations = 200, silent = TRUE))
    list(final = ds2$final, dat = ds2$dat, keeps = attr(ds2$settings$noise_fun, "all_designs"))
  }
  nf <- function(e) stats::var(e$y) / length(e$y) + 1e-4
  a <- run_continue(nf)
  b <- run_continue(looped(nf))
  expect_null(a$keeps)
  expect_true(b$keeps)
  a$keeps <- b$keeps <- NULL
  expect_identical(a, b)
})

test_that("all designs: the function is called once per fit with the whole simulation data", {
  calls <- list()
  nf <- all_designs(function(dat) {
    calls[[length(calls) + 1]] <<- dat
    vapply(dat, function(e) stats::var(e$y) / length(e$y) + 1e-4, numeric(1))
  })
  set.seed(1)
  ds <- suppressWarnings(find.design(simfun = sim_ttest, boundaries = c(20, 200), power = .8,
                                     evaluations = 600, surrogate = "gpr", noise_fun = nf, silent = TRUE))
  expect_gt(length(calls), 1)
  # every call got a list of list(x, y) designs; the last fit saw all of them
  expect_true(all(vapply(calls, function(d) all(vapply(d, function(e)
    identical(names(e), c("x", "y")), logical(1))), logical(1))))
  expect_identical(calls[[length(calls)]], ds$dat)
  # simulations_data() calls it once more, with the same data
  n_before <- length(calls)
  simulations_data(ds)
  expect_identical(length(calls), n_before + 1L)
  expect_identical(calls[[length(calls)]], ds$dat)
})

test_that("all designs: the attribute must be TRUE; anything else keeps the per-design calls", {
  d <- lapply(c(10, 20, 30), function(n) list(x = c(n = n), y = c(1, 0, 1, 1)))
  pd <- function(e) length(e$y) / 100
  for (val in list(NULL, FALSE, NA, "yes")) {
    f <- pd
    attr(f, "all_designs") <- val
    expect_identical(mlpwr:::noise_variances(d, NULL, f), rep(.04, 3))
  }
  expect_identical(mlpwr:::noise_variances(d, NULL, looped(pd)), rep(.04, 3))
})

test_that("all designs: wrong return values give a clear error", {
  d <- lapply(c(10, 20, 30), function(n) list(x = c(n = n), y = c(1, 0, 1, 1)))
  nv <- function(f) mlpwr:::noise_variances(d, NULL, all_designs(f))
  expect_error(nv(function(dat) 0.01), "one variance per design \\(3\\), not one of length 1")
  expect_error(nv(function(dat) rep(0.01, 4)), "one variance per design \\(3\\), not one of length 4")
  expect_error(nv(function(dat) as.list(rep(0.01, 3))), "not an object of class list")
  expect_error(nv(function(dat) c(0.01, NA, 0.01)), "missing or negative")
  expect_error(nv(function(dat) c(0.01, -1, 0.01)), "missing or negative")
  # in a search
  set.seed(1)
  expect_error(suppressWarnings(find.design(simfun = sim_ttest, boundaries = c(20, 200), power = .8,
                                            evaluations = 200, silent = TRUE,
                                            noise_fun = all_designs(function(dat) 0.01))),
               "one variance per design")
})

test_that("all designs: identical with parallel workers", {
  skip_on_cran()
  skip_if_not_installed("future")
  skip_if_not_installed("future.apply")
  skip_if_not_installed("parallelly")
  a <- search_nf(3, lin_noise, parallel = 2)
  b <- search_nf(3, looped(lin_noise), parallel = 2)
  expect_identical(a, b)
})

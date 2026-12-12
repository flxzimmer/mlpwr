init_designs <- function(ds, k) {
  # designs in the order they were first simulated: the initial ones come first
  sapply(utils::head(ds$dat, k), function(p) p$x)
}

test_that("start_range = NULL gives the same result as not giving it", {
  set.seed(1)
  a <- suppressWarnings(find.design(simfun = sim_ttest, boundaries = c(20, 200),
    power = .8, evaluations = 300, surrogate = "gpr", silent = TRUE))
  set.seed(1)
  b <- suppressWarnings(find.design(simfun = sim_ttest, boundaries = c(20, 200),
    power = .8, evaluations = 300, surrogate = "gpr", silent = TRUE,
    start_range = NULL))
  a$time_used <- b$time_used <- NULL
  a$call <- b$call <- NULL
  expect_identical(a$final, b$final)
  expect_identical(a$dat, b$dat)
  expect_identical(a$settings, b$settings)
  expect_null(a$settings$start_range)
})

test_that("start_range equal to the boundaries gives the default search", {
  set.seed(3)
  a <- suppressWarnings(find.design(simfun = sim_ttest, boundaries = c(20, 200),
    power = .8, evaluations = 300, surrogate = "gpr", silent = TRUE))
  set.seed(3)
  b <- suppressWarnings(find.design(simfun = sim_ttest, boundaries = c(20, 200),
    power = .8, evaluations = 300, surrogate = "gpr", silent = TRUE,
    start_range = c(20, 200)))
  expect_identical(a$final, b$final)
  expect_identical(a$dat, b$dat)
})

test_that("initial designs lie in start_range, the search covers the boundaries", {
  set.seed(2)
  ds <- suppressWarnings(find.design(simfun = sim_ttest, boundaries = c(10, 400),
    power = .8, evaluations = 400, surrogate = "gpr", n.startsets = 4,
    silent = TRUE, start_range = c(30, 60)))
  x0 <- init_designs(ds, 4)
  expect_true(all(x0 >= 30 & x0 <= 60))
  expect_true(all(c(30, 60) %in% x0))
  expect_identical(ds$boundaries, list(n = c(10, 400)))
  expect_identical(ds$settings$start_range, list(n = c(30, 60)))
  # the answer (about n = 90 for d = 0.3) lies above the start range
  expect_gt(ds$final$design$n, 60)
  # same seed, start designs over the whole range: different initial designs
  set.seed(2)
  d2 <- suppressWarnings(find.design(simfun = sim_ttest, boundaries = c(10, 400),
    power = .8, evaluations = 400, surrogate = "gpr", n.startsets = 4,
    silent = TRUE))
  expect_true(all(c(10, 400) %in% init_designs(d2, 4)))
})

test_that("start_range works for several design parameters (list, any order)", {
  sim2 <- function(n, k) stats::rbinom(1, 1, stats::plogis(-3 + 0.02 * n + 0.1 * k))
  set.seed(4)
  ds <- suppressWarnings(find.design(simfun = sim2,
    boundaries = list(n = c(10, 200), k = c(1, 30)), power = .8,
    evaluations = 300, costfun = function(n, k) n + 5 * k, silent = TRUE,
    start_range = list(k = c(5, 10), n = c(50, 100))))
  x0 <- t(sapply(utils::head(ds$dat, 8), function(p) p$x))
  expect_true(all(x0[, "n"] >= 50 & x0[, "n"] <= 100))
  expect_true(all(x0[, "k"] >= 5 & x0[, "k"] <= 10))
  expect_identical(names(ds$settings$start_range), c("n", "k"))
})

test_that("start_range is validated", {
  f <- function(...) find.design(simfun = sim_ttest, boundaries = c(20, 200),
    power = .8, evaluations = 100, silent = TRUE, ...)
  expect_error(f(start_range = c(10, 100)), "within the boundaries")
  expect_error(f(start_range = c(50, 300)), "within the boundaries")
  expect_error(f(start_range = c(100, 50)), "lower bound below")
  expect_error(f(start_range = c(50, 50)), "lower bound below")
  expect_error(f(start_range = c(50.2, 50.8)), "after rounding")
  expect_error(f(start_range = 50), "two finite numbers")
  expect_error(f(start_range = c(NA, 50)), "two finite numbers")
  expect_error(f(start_range = "a"), "two finite numbers")
  expect_error(f(start_range = list(m = c(30, 60))), "names of start_range")
  expect_error(f(start_range = list(c(30, 60), c(1, 2))), "one c\\(lower, upper\\)")
  sim2 <- function(n, k) TRUE
  expect_error(find.design(simfun = sim2, boundaries = list(n = c(10, 200), k = c(1, 30)),
    power = .8, costfun = function(n, k) n + k, evaluations = 100, silent = TRUE,
    start_range = c(20, 50)), "must be a list")
})

test_that("start_range is rounded inwards for integer designs, kept otherwise", {
  set.seed(5)
  ds <- suppressWarnings(find.design(simfun = sim_ttest, boundaries = c(20, 200),
    power = .8, evaluations = 100, surrogate = "gpr", silent = TRUE,
    start_range = c(30.2, 59.7)))
  expect_identical(ds$settings$start_range, list(n = c(31, 59)))
  x0 <- init_designs(ds, 4)
  expect_true(all(x0 == round(x0)))
  expect_true(all(x0 >= 31 & x0 <= 59))
  simc <- function(x) stats::rbinom(1, 1, stats::plogis(-2 + 2 * x))
  set.seed(5)
  dc <- suppressWarnings(find.design(simfun = simc, boundaries = c(0, 4),
    power = .8, evaluations = 200, surrogate = "gpr", integer = FALSE,
    silent = TRUE, start_range = c(0.5, 1.5)))
  expect_identical(dc$settings$start_range, list(x = c(0.5, 1.5)))
  expect_true(all(init_designs(dc, 4) >= 0.5 & init_designs(dc, 4) <= 1.5))
})

test_that("start_range is ignored with a warning when continuing", {
  set.seed(6)
  ds1 <- suppressWarnings(find.design(simfun = sim_ttest, boundaries = c(20, 200),
    power = .8, evaluations = 200, surrogate = "gpr", silent = TRUE))
  set.seed(7)
  expect_warning(ds2 <- find.design(continue = ds1, evaluations = 50, silent = TRUE,
    start_range = c(30, 60)), "start_range is ignored")
  expect_null(ds2$settings$start_range)
})

# The 1.2.0 fixes together with start_range and the all-designs noise_fun.

all_designs_nf <- function(f) {
  attr(f, "all_designs") <- TRUE
  f
}
# variance p(1 - p)/k per design, computed for all designs in one call
bern_all <- all_designs_nf(function(dat) vapply(dat, function(d) {
  p <- mean(d$y); max(p * (1 - p), .01) / length(d$y)
}, numeric(1)))

test_that("start_range with non-integer boundaries: both are rounded inwards", {
  set.seed(1)
  ds <- suppressWarnings(find.design(simfun = sim_ttest, boundaries = c(10.2, 80.8),
    start_range = c(20.5, 40.5), power = .5, evaluations = 200, surrogate = "gpr",
    silent = TRUE))
  expect_equal(unname(ds$boundaries[[1]]), c(11, 80))
  expect_identical(ds$settings$start_range, list(n = c(21, 40)))
  init <- vapply(utils::head(ds$dat, 4), function(d) as.numeric(d$x), 1)
  expect_true(all(init >= 21 & init <= 40))
  expect_true(all(c(21, 40) %in% init))
  xs <- vapply(ds$dat, function(d) as.numeric(d$x), 1)
  expect_true(all(xs >= 11 & xs <= 80 & xs == round(xs)))
  # a start_range that lies within the given boundaries lies within the
  # rounded ones (both ends are whole numbers after rounding)
  expect_error(find.design(simfun = sim_ttest, boundaries = c(10.2, 80.8),
    start_range = c(10, 40), power = .5, evaluations = 200, silent = TRUE),
    "start_range for n (10 to 40) must lie within the boundaries (11 to 80).", fixed = TRUE)
  expect_error(find.design(simfun = sim_ttest, boundaries = c(10.2, 80.8),
    start_range = c(30.2, 30.8), power = .5, evaluations = 200, silent = TRUE),
    "after rounding to whole numbers", fixed = TRUE)
})

test_that("start_range absent: the boundaries are only rounded (start_range code not used)", {
  set.seed(2)
  a <- suppressWarnings(find.design(simfun = sim_ttest, boundaries = c(10.2, 80.8),
    power = .5, evaluations = 200, surrogate = "gpr", silent = TRUE))
  set.seed(2)
  b <- suppressWarnings(find.design(simfun = sim_ttest, boundaries = c(11, 80),
    power = .5, evaluations = 200, surrogate = "gpr", silent = TRUE))
  expect_identical(a$final, b$final)
  expect_identical(a$dat, b$dat)
  expect_null(a$settings$start_range)
})

test_that("all-designs noise_fun: an NA from simfun stops the search with the same error", {
  sf <- function(n) if (n > 150) NA else stats::runif(1) < n / 200
  set.seed(1)
  expect_error(find.design(simfun = sf, boundaries = c(20, 200), power = .5,
                           noise_fun = bern_all, surrogate = "gpr",
                           evaluations = 200, silent = TRUE),
               "simfun returned a missing or non-finite value (NA, NaN or Inf) at design (200), replication 1 of",
               fixed = TRUE)
  # with start_range as well: the NA is caught at the first simulation step
  set.seed(1)
  expect_error(find.design(simfun = sf, boundaries = c(20, 400), start_range = c(100, 200),
                           power = .5, noise_fun = bern_all, surrogate = "gpr",
                           evaluations = 200, silent = TRUE),
               "at design (200), replication 1 of", fixed = TRUE)
})

test_that("all-designs noise_fun: the budget rule and its warning hold", {
  for (opt in c("auto", "genoud")) {
    set.seed(1)
    ds <- suppressWarnings(find.design(simfun = sim_ttest, boundaries = c(10, 100),
      costfun = function(n) 1e8 + n, cost = 1e8 + 35, evaluations = 300,
      surrogate = "gpr", noise_fun = bern_all, optimizer = opt, silent = TRUE))
    expect_lte(ds$final$cost, 1e8 + 35)
  }
  set.seed(1)
  w <- capture_warnings(ds <- find.design(simfun = sim_ttest, boundaries = c(40, 100),
    costfun = function(n) 1000 + 10 * n, cost = 1350, evaluations = 200,
    surrogate = "gpr", noise_fun = bern_all, silent = TRUE))
  expect_match(w, "No design within the boundaries costs 1350 or less: the reported design costs",
               all = FALSE, fixed = TRUE)
  expect_gt(ds$final$cost, 1350)
})

test_that("summary() notes the optimism bonus for GPR power targets only", {
  set.seed(1)
  g <- suppressWarnings(find.design(simfun = sim_ttest, boundaries = c(20, 200),
    power = .8, evaluations = 200, surrogate = "gpr", silent = TRUE))
  expect_output(print(summary(g)), "optimism bonus", fixed = TRUE)
  set.seed(1)
  l <- suppressWarnings(find.design(simfun = sim_ttest, boundaries = c(20, 200),
    power = .8, evaluations = 200, silent = TRUE))
  expect_false(any(grepl("optimism", capture.output(print(summary(l))))))
  g$settings$use_noise <- FALSE
  expect_false(mlpwr:::optimism_note(g))
})

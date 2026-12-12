# Fixes on top of 1.2.0: missing simfun results, cost threshold, scale of
# custom criteria, integer boundaries, RNG state in autosave.

# --- missing simulation results ----------------------------------------------

test_that("an NA from simfun stops the search, naming design and replication", {
  calls <- 0
  sf <- function(n) {
    calls <<- calls + 1
    if (n == 200 && calls %% 7 == 3) return(NA)
    sim_ttest(n)
  }
  set.seed(1)
  expect_error(find.design(simfun = sf, boundaries = c(20, 200), power = .8,
                           evaluations = 200, silent = TRUE),
               paste0("simfun returned a missing or non-finite value \\(NA, NaN or Inf\\) at design \\(200\\), ",
                      "replication [0-9]+ of [0-9]+ in this step( \\([0-9]+ such values\\))?\\. It must return a number"))
  # 2-D, NA at every evaluation of one design
  sf2 <- function(n, k) if (n == 10 && k == 5) NA else stats::runif(1) < .5
  set.seed(1)
  expect_error(find.design(simfun = sf2, boundaries = list(n = c(10, 50), k = c(5, 20)),
                           costfun = function(n, k) n + k, power = .8,
                           evaluations = 200, silent = TRUE),
               "at design \\(10, 5\\), replication 1 of [0-9]+ in this step \\([0-9]+ such values\\)")
  # also with a custom aggregate_fun and noise_fun (as in mlpwr for Python),
  # and for Inf and NaN
  set.seed(1)
  expect_error(find.design(simfun = function(n) if (n > 100) NaN else mean(stats::rnorm(n)),
                           boundaries = c(20, 200), power = .5,
                           aggregate_fun = function(y) mean(y, na.rm = TRUE),
                           noise_fun = function(x) 1e-3, surrogate = "gpr",
                           evaluations = 100, silent = TRUE),
               "simfun returned a missing or non-finite value")
})

test_that("check_new_results: exact text, first bad replication, count", {
  expect_silent(mlpwr:::check_new_results(c(TRUE, FALSE, TRUE), c(10, 5)))
  expect_silent(mlpwr:::check_new_results(c(.3, 1.5), 7))
  expect_error(mlpwr:::check_new_results(c(1, NA, Inf, 0), c(10.5, 1e6)),
               paste0("simfun returned a missing or non-finite value (NA, NaN or Inf) at design ",
                      "(10.5, 1000000), replication 2 of 4 in this step (2 such values). It must return ",
                      "a number, e.g. TRUE/FALSE for significance."), fixed = TRUE)
  expect_error(mlpwr:::check_new_results(c(1, 0, NaN), 200),
               "at design (200), replication 3 of 3 in this step. It must", fixed = TRUE)
})

# --- custom criteria on their own scale --------------------------------------

test_that("repeated aggregated values keep their scale outside [0, 1]", {
  set.seed(1)
  y <- c(1.5, 1.5, -2, -2, 1, 1, 0, 0, .5)
  ind <- duplicated(y)
  j <- mlpwr:::jitter_duplicates(y[ind])
  expect_equal(j, y[ind], tolerance = 1e-5)
  expect_true(all(j[y[ind] %in% c(0, 1)] >= 0 & j[y[ind] %in% c(0, 1)] <= 1))
  # values in [0, 1]: the same numbers as before (reflection into [0, 1])
  old <- function(a) {
    a <- a + stats::rnorm(length(a), sd = 1e-07)
    a[a > 1] <- 1 - (a[a > 1] - 1)
    a[a < 0] <- -a[a < 0]
    a
  }
  p <- c(1, 1, 0, 0, .3, 1, 0)
  set.seed(2); a1 <- old(p)
  set.seed(2); a2 <- mlpwr:::jitter_duplicates(p)
  expect_identical(a1, a2)
})

test_that("a ratio criterion with repeated values above 1 is fitted on its scale", {
  # every design gives the same ratio 1.5 except the smallest: the GPR must
  # see 1.5 at all of them (it saw about 0.5 at all but one before)
  sf <- function(n) if (n < 30) 1 else 1.5
  set.seed(1)
  ds <- find.design(simfun = sf, boundaries = c(20, 200), power = 1.4,
                    aggregate_fun = mean, noise_fun = function(x) 1e-4,
                    surrogate = "gpr", evaluations = 120, silent = TRUE)
  ns <- vapply(ds$dat, function(d) as.numeric(d$x), 1)
  pr <- vapply(ns, function(n) ds$fit$fitfun(n), 1)
  expect_equal(pr[ns >= 30], rep(1.5, sum(ns >= 30)), tolerance = 1e-3)
})

# --- integer designs with non-integer boundaries ------------------------------

test_that("integer designs round non-integer boundaries inwards", {
  set.seed(1)
  ds <- suppressWarnings(find.design(simfun = sim_ttest, boundaries = c(10.2, 20.8),
                    power = .3, evaluations = 100, silent = TRUE))
  xs <- vapply(ds$dat, function(d) as.numeric(d$x), 1)
  expect_true(all(xs >= 11 & xs <= 20 & xs == round(xs)))
  expect_equal(unname(ds$boundaries[[1]]), c(11, 20))
  expect_error(find.design(simfun = sim_ttest, boundaries = c(10.2, 10.8), power = .3,
                           evaluations = 100, silent = TRUE),
               "The boundaries of n (10.2, 10.8) contain no whole number. For a continuous design parameter use integer = FALSE.",
               fixed = TRUE)
  expect_error(mlpwr:::integer_boundaries(list(n = c(10, 50), k = c(4.5, 5.4))),
               paste0("The boundaries of k (4.5, 5.4) contain only one whole number (5). To keep k fixed, ",
                      "set it inside simfun (e.g. a default argument) and leave it out of boundaries; ",
                      "for a continuous design parameter use integer = FALSE."), fixed = TRUE)
  # whole-number boundaries are kept as they are (also integer storage)
  b <- mlpwr:::integer_boundaries(list(n = c(10L, 20L), k = c(1.5, 3)))
  expect_identical(b$n, c(10L, 20L))
  expect_identical(b$k, c(2, 3))
  # continuous designs keep their boundaries
  set.seed(1)
  ds <- suppressWarnings(find.design(simfun = sim_ttest, boundaries = c(10.2, 20.8),
                    power = .3, evaluations = 100, integer = FALSE, silent = TRUE))
  expect_equal(unname(ds$boundaries[[1]]), c(10.2, 20.8))
})

# --- cost threshold -----------------------------------------------------------

test_that("high fixed costs: an affordable design always beats an unaffordable one", {
  # budget for n <= 35; the penalty relative to the budget (65 / (1e8 + 35)
  # * 1e5 = .065 at n = 100) was smaller than the power gain, so 1.2.0
  # recommended n = 100
  for (sg in c("logreg", "gpr")) for (opt in c("auto", "genoud")) {
    set.seed(1)
    ds <- suppressWarnings(find.design(simfun = sim_ttest, boundaries = c(10, 100),
                                       costfun = function(n) 1e8 + n, cost = 1e8 + 35,
                                       evaluations = 300, surrogate = sg, optimizer = opt,
                                       silent = TRUE))
    expect_lte(ds$final$cost, 1e8 + 35)
  }
  expect_identical(mlpwr:::over_budget(c(10, 10 + 1e-12, 10.001), 10), c(0, 0, 1e5))
  # very high fixed costs: an overshoot of 65 on 1e11 is still over the budget
  set.seed(1)
  ds <- suppressWarnings(find.design(simfun = sim_ttest, boundaries = c(10, 100),
                                     costfun = function(n) 1e11 + n, cost = 1e11 + 35,
                                     evaluations = 300, silent = TRUE))
  expect_lte(ds$final$cost, 1e11 + 35)
})

test_that("no affordable design: a warning with both costs", {
  # with costs this far above the threshold relative to it, the smallest overshoot is reported
  set.seed(1)
  w <- capture_warnings(ds <- find.design(simfun = sim_ttest, boundaries = c(40, 100),
                                         costfun = function(n) 1000 + 10 * n, cost = 1350,
                                         evaluations = 200, silent = TRUE))
  expect_match(w, "No design within the boundaries costs 1350 or less: the reported design costs 1400. Raise cost or lower the boundaries.",
               all = FALSE, fixed = TRUE)
  expect_identical(ds$final$design$n, 40)
})

# --- autosave and resuming ----------------------------------------------------

test_that("the autosave file holds the RNG state; restoring it resumes the stream", {
  dir <- tempfile("autosave_rng")
  on.exit(unlink(dir, recursive = TRUE))
  f <- file.path(dir, "dat_autosave.RData")
  run <- function(...) suppressWarnings(find.design(simfun = sim_ttest,
    boundaries = c(20, 200), power = .8, surrogate = "gpr", setsize = 25,
    silent = TRUE, ...))
  set.seed(7)
  full <- run(evaluations = 300)
  # the same search, interrupted after 200 evaluations
  calls <- 0
  crash <- function(n) { calls <<- calls + 1
    if (calls > 200) stop("interrupted"); sim_ttest(n) }
  set.seed(7)
  expect_error(suppressWarnings(find.design(simfun = crash, boundaries = c(20, 200),
    power = .8, surrogate = "gpr", setsize = 25, silent = TRUE,
    evaluations = 300, autosave_dir = dir)), "interrupted")
  env <- new.env()
  load(f, envir = env)
  expect_true(is.integer(env$rng_state))
  used <- sum(vapply(env$dat, function(d) length(d$y), 1))
  assign(".Random.seed", env$rng_state, envir = globalenv())
  resumed <- run(evaluations = 300 - used, dat = env$dat)
  expect_identical(resumed$dat, full$dat)
  expect_identical(resumed$final$design, full$final$design)
})

# --- IRT example --------------------------------------------------------------

test_that("example.simfun('irt1') tests equal slopes of items 1-4 only", {
  txt <- paste(deparse(body(example.simfun("irt1"))), collapse = "\n")
  expect_match(txt, "F = 1-10", fixed = TRUE)
  expect_match(txt, "CONSTRAIN = (1-4, a1)", fixed = TRUE)
})

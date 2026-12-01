test_that("detrend_linear() matches lm() and keeps NAs and means", {
  set.seed(1)
  t <- rep(seq(0, 46, 2), each = 3)
  x <- matrix(rnorm(10 * length(t)), 10) + outer(runif(10, -0.05, 0.05), t) + 5
  x <- x + outer(runif(10, 0, 2), cos(2 * pi * t / 24 - 1))
  x[3, c(2, 10, 40)] <- NA
  x[5, ] <- NA
  x[5, 1:2] <- c(1, 2) # Only one time point observed: unchanged

  ref_fun <- function(joint) {
    t(apply(x, 1, function(y) {
      o <- !is.na(y)
      to <- t[o]
      if (length(unique(to)) < 2) return(y)
      fit <- if (joint) {
        stats::lm(y[o] ~ to + cos(2 * pi * to / 24) + sin(2 * pi * to / 24))
      } else {
        stats::lm(y[o] ~ to)
      }
      y[o] <- y[o] - stats::coef(fit)[["to"]] * (to - mean(to))
      y
    }))
  }

  d <- detrend_linear(x, t, period = 24)
  expect_equal(d, ref_fun(TRUE), ignore_attr = TRUE)
  expect_identical(attr(d, "detrend_fit"), "joint")
  expect_identical(is.na(d), is.na(x))
  expect_equal(rowMeans(d, na.rm = TRUE), rowMeans(x, na.rm = TRUE))

  d_line <- detrend_linear(x, t)
  expect_equal(d_line, ref_fun(FALSE), ignore_attr = TRUE)
  expect_identical(attr(d_line, "detrend_fit"), "line")
})

test_that("the joint fit keeps the rhythm and removes the trend", {
  t <- seq(0, 23, 1)
  for (phase in c(0, 6, 15)) {
    rhythm <- cosine(t, 0, 1, phase)
    x <- rbind(rhythm, rhythm + 0.05 * t)

    # The rhythm is kept and the trend removed exactly (no noise)
    d <- detrend_linear(x, t, period = 24)
    expect_equal(d[1, ], rhythm, ignore_attr = TRUE)
    expect_equal(d[2, ], rhythm + 0.05 * mean(t), ignore_attr = TRUE)
  }

  # A line fitted on its own takes part of a rhythm peaking at 6 h
  d_line <- detrend_linear(rbind(cosine(t, 0, 1, 6)), t)
  amp <- sqrt(sum(stats::coef(stats::lm(
    d_line[1, ] ~ cos(2 * pi * t / 24) + sin(2 * pi * t / 24)
  ))[2:3]^2))
  expect_lt(amp, 0.5)
})

test_that("a cosinor on joint-detrended data matches a model with a time term", {
  set.seed(5)
  t <- rep(seq(0, 22, 2), each = 2)
  y <- cosine(t, 3, 0.8, 5) + 0.04 * t + rnorm(length(t), sd = 0.3)
  d <- detrend_linear(rbind(y), t, period = 24)[1, ]
  cs <- cbind(cos(2 * pi * t / 24), sin(2 * pi * t / 24))
  expect_equal(
    unname(stats::coef(stats::lm(d ~ cs))[2:3]),
    unname(stats::coef(stats::lm(y ~ t + cs))[3:4])
  )
})

test_that("detrend_linear() falls back to the line alone with too few time points", {
  t <- rep(c(0, 8, 16), each = 2)
  x <- rbind(c(1, 1.2, 2, 2.1, 3, 2.9))
  d <- detrend_linear(x, t, period = 24)
  expect_identical(attr(d, "detrend_fit"), "line")
  expect_equal(d, detrend_linear(x, t), ignore_attr = TRUE)

  cd <- make_synth_cd(x, t)
  expect_warning(cd_det <- detrend_dataset(cd), "fitted on its own")
  expect_identical(attr(cd_det, "detrend_fit"), "line")
  expect_identical(
    get_results(
      run_quiet(cd, "diffCircadian", detrend = TRUE),
      "diffCircadian",
      type = "settings"
    )$detrend_type,
    "data_line"
  )
})

test_that("detrend = TRUE removes trends before the analysis but keeps the data", {
  set.seed(2)
  times <- rep(seq(0, 46, 2), each = 2)
  mat <- matrix(rnorm(20 * length(times), sd = 0.3), 20) +
    outer(seq(-0.05, 0.05, length.out = 20), times) + 8
  cd <- make_synth_cd(mat, times)

  cd_det <- run_quiet(cd, "diffCircadian", detrend = TRUE)
  expect_identical(get_dataset(cd_det), get_dataset(cd))

  # Same as running on data detrended by hand
  cd_manual <- cd
  dataset(cd_manual) <- detrend_linear(get_dataset(cd), times, period = 24)
  expect_equal(
    get_results(cd_det, "diffCircadian")$pval,
    get_results(run_quiet(cd_manual, "diffCircadian"), "diffCircadian")$pval
  )
})

test_that("LimoRhyde with detrend = TRUE adds a time term to the model", {
  set.seed(3)
  times <- rep(seq(0, 46, 2), each = 2)
  mat <- matrix(rnorm(20 * length(times), sd = 0.3), 20) +
    outer(seq(-0.05, 0.05, length.out = 20), times) + 8
  cd <- make_synth_cd(mat, times)

  res <- get_results(run_quiet(cd, "LimoRhyde", detrend = TRUE), "LimoRhyde")
  w <- 2 * pi / 24
  design <- cbind(1, sin(w * times), cos(w * times), times)
  colnames(design) <- c("(Intercept)", "time_sin", "time_cos", "time")
  fit <- limma::eBayes(limma::lmFit(mat, design), trend = TRUE, robust = TRUE)
  ref <- limma::topTable(
    fit,
    coef = c("time_sin", "time_cos"),
    number = Inf,
    sort.by = "none"
  )
  expect_equal(res$pval, ref$P.Value)
})

test_that("detrend = TRUE works with groups", {
  cd <- make_cd(subject = FALSE)
  res_limo <- get_results(run_quiet(cd, "LimoRhyde", detrend = TRUE))
  expect_equal(nrow(res_limo), 20)
  expect_false(anyNA(res_limo$pval))

  # Pre-detrending is done per group
  cd_det <- detrend_dataset(cd)
  meta <- get_metadata(cd)
  for (grp in unique(meta$group)) {
    idx <- meta$group == grp
    expect_equal(
      get_dataset(cd_det)[, idx],
      detrend_linear(get_dataset(cd)[, idx], meta$time[idx], period = 24),
      ignore_attr = TRUE
    )
  }
})

test_that("detrend must be logical and is not available for count data", {
  cd <- make_cd(subject = FALSE)
  expect_error(clockworks(cd, "JTK_CYCLE", detrend = "linear"), "TRUE or FALSE")

  counts <- matrix(rpois(10 * 24, 50), 10)
  cd_count <- make_synth_cd(counts, rep(seq(0, 22, 2), each = 2), data_type = "count")
  expect_error(
    clockworks(cd_count, "JTK_CYCLE", detrend = TRUE),
    "only implemented for normalised data"
  )
})

test_that("the settings of the analysis are stored with the results", {
  set.seed(4)
  times <- rep(seq(0, 46, 2), each = 2)
  mat <- matrix(rnorm(10 * length(times)), 10) + 8
  cd <- make_synth_cd(mat, times)

  cd <- run_quiet(cd, "LimoRhyde", detrend = TRUE)
  cd <- run_quiet(cd, "JTK_CYCLE", detrend = TRUE)
  cd <- run_quiet(cd, "diffCircadian", method_args = list(method = "LR"))

  s_limo <- get_results(cd, "LimoRhyde", type = "settings")
  expect_identical(s_limo$detrend, TRUE)
  expect_identical(s_limo$detrend_type, "model")
  expect_identical(s_limo$batch_correction, NA) # LimoRhyde models subjects

  s_jtk <- get_results(cd, "JTK_CYCLE", type = "settings")
  expect_identical(s_jtk$detrend_type, "data_joint")
  expect_identical(s_jtk$batch_correction, TRUE)

  s_diff <- get_results(cd, "diffCircadian", type = "settings")
  expect_identical(s_diff$detrend, FALSE)
  expect_identical(s_diff$detrend_type, NA_character_)
  expect_identical(s_diff$method_args, list(method = "LR"))

  # Settings of all methods, and the settings are not in the formatted results
  expect_named(
    get_results(cd, type = "settings"),
    c("LimoRhyde", "JTK_CYCLE", "diffCircadian")
  )
  expect_false("detrend" %in% colnames(get_results(cd, "JTK_CYCLE")))
})

test_that("detrend = TRUE doesn't change the results of ARSER", {
  set.seed(6)
  times <- seq(0, 46, 2)
  mat <- matrix(rnorm(10 * length(times), sd = 0.3), 10) +
    outer(seq(-0.05, 0.05, length.out = 10), times) + 8
  mat[1:5, ] <- mat[1:5, ] + cosine(times, 0, 1, 7)
  cd <- make_synth_cd(mat, times)
  expect_equal(
    get_results(run_quiet(cd, "ARSER", detrend = TRUE), "ARSER")$pval,
    get_results(run_quiet(cd, "ARSER"), "ARSER")$pval
  )
})

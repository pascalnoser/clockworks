#' Remove a Linear Trend from Every Feature
#'
#' Fits `y ~ time + cos(2 * pi * time / period) + sin(2 * pi * time / period)`
#' to each row (all samples, so replicates are included) and subtracts only the
#' time term, keeping the row mean. Fitting the rhythm together with the line
#' keeps the line from absorbing part of the rhythm: over about one cycle, a
#' line fitted on its own removes up to ~60 % of a cosine's amplitude,
#' depending on the phase. Without a `period`, or if the design cannot separate
#' the line from the cosine (e.g. fewer than four distinct time points), a line
#' `y ~ time` is fitted on its own.
#'
#' Rows with missing values are fitted on their non-missing values (NAs stay
#' NA). Rows with fewer than two non-missing values, or with only one distinct
#' time point, are returned unchanged.
#'
#' @param x Numeric matrix, features x samples.
#' @param time Numeric vector with the time of every sample (same order as the
#'   columns of `x`).
#' @param period A single positive number, or `NULL` to fit the line on its
#'   own.
#'
#' @returns The detrended matrix (same dimensions and names as `x`), with the
#'   attribute `"detrend_fit"`: `"joint"` if every detrended row was fitted
#'   together with the cosine, `"line"` if every detrended row was fitted with
#'   the line alone, `"mixed"` otherwise (or `NA` if no row was detrended).
#'
#' @keywords internal
detrend_linear <- function(x, time, period = NULL) {
  stopifnot(is.matrix(x), length(time) == ncol(x))
  if (!is.null(period)) {
    stopifnot(is.numeric(period), length(period) == 1, period > 0)
  }

  out <- x
  fits <- character(0)
  complete <- rowSums(is.na(x)) == 0

  # Rows without NAs: one QR decomposition for all of them
  if (any(complete)) {
    res <- detrend_rows(x[complete, , drop = FALSE], time, period)
    if (!is.null(res)) {
      out[complete, ] <- res$x
      fits <- c(fits, res$fit)
    }
  }

  # Rows with NAs: fit on the observed values only
  for (i in which(!complete)) {
    obs <- !is.na(x[i, ])
    res <- detrend_rows(x[i, obs, drop = FALSE], time[obs], period)
    if (!is.null(res)) {
      out[i, obs] <- res$x
      fits <- c(fits, res$fit)
    }
  }

  fits <- unique(fits)
  attr(out, "detrend_fit") <- if (length(fits) == 0) {
    NA_character_
  } else if (length(fits) == 1) {
    fits
  } else {
    "mixed"
  }
  out
}


#' Detrend Rows Sharing the Same Time Points
#'
#' Helper of `detrend_linear()`.
#'
#' @param x Numeric matrix without missing values.
#' @param time Numeric vector with the time of every column of `x`.
#' @param period A single positive number or `NULL`.
#'
#' @returns `NULL` if the line cannot be fitted (fewer than two distinct time
#'   points), otherwise a list with the detrended matrix `x` and `fit`
#'   (`"joint"` or `"line"`).
#'
#' @keywords internal
detrend_rows <- function(x, time, period) {
  if (length(unique(time)) < 2) {
    return(NULL)
  }

  # With centered time, subtracting slope * time keeps the row mean
  time_c <- time - mean(time)
  design_line <- cbind(1, time_c)
  design <- design_line
  fit <- "line"
  if (!is.null(period)) {
    w <- 2 * pi / period
    design_joint <- cbind(design_line, cos(w * time), sin(w * time))
    if (qr(design_joint)$rank == ncol(design_joint)) {
      design <- design_joint
      fit <- "joint"
    }
  }

  slope <- qr.coef(qr(design), t(x))[2, ]
  list(x = x - outer(slope, time_c), fit = fit)
}


#' Remove Linear Trends from a CircadianData Object
#'
#' Applies `detrend_linear()` to the data set, separately for each group (groups
#' can have different trends). The rhythm is fitted together with the line at
#' the period of `cd` (the mean if it is a range). Without a period, the line is
#' fitted on its own.
#'
#' @param cd A `CircadianData` object with `data_type = "norm"`.
#'
#' @returns The `CircadianData` object with the detrended data set and the
#'   attribute `"detrend_fit"` (see `detrend_linear()`).
#'
#' @keywords internal
detrend_dataset <- function(cd) {
  if (cd$data_type != "norm") {
    stop(
      "Detrending is only implemented for normalised data (`data_type = ",
      "\"norm\"`).",
      call. = FALSE
    )
  }

  dat <- get_dataset(cd)
  mdata <- get_metadata(cd)
  grp <- if ("group" %in% colnames(mdata)) {
    as.character(mdata$group)
  } else {
    rep("all", nrow(mdata))
  }
  period <- if (is_no_period(cd$period)) NULL else mean(cd$period)

  fits <- character(0)
  for (idx in split(seq_len(ncol(dat)), grp)) {
    res <- detrend_linear(dat[, idx, drop = FALSE], mdata$time[idx], period)
    dat[, idx] <- res
    fits <- c(fits, attr(res, "detrend_fit"))
  }
  fits <- unique(stats::na.omit(fits))

  if ("line" %in% fits || "mixed" %in% fits) {
    warning(
      "The line could not be fitted together with the rhythm for all features ",
      "(no period, or too few distinct time points), so a line was fitted on ",
      "its own for some features. This can remove part of the rhythm.",
      call. = FALSE
    )
  }

  dataset(cd) <- dat
  attr(cd, "detrend_fit") <- if (length(fits) == 1) fits else if (length(fits) == 0) NA_character_ else "mixed"
  cd
}

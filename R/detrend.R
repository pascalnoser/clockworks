#' Remove a Linear Trend from Every Feature
#'
#' Fits `y ~ time` to each row (all samples, so replicates are included) and
#' subtracts the fitted line, keeping the row mean. Rows with missing values are
#' fitted on their non-missing values (NAs stay NA). Rows with fewer than two
#' non-missing values, or with only one distinct time point, are returned
#' unchanged.
#'
#' @param x Numeric matrix, features x samples.
#' @param time Numeric vector with the time of every sample (same order as the
#'   columns of `x`).
#'
#' @returns The detrended matrix (same dimensions and names as `x`).
#'
#' @keywords internal
detrend_linear <- function(x, time) {
  stopifnot(is.matrix(x), length(time) == ncol(x))

  out <- x
  complete <- rowSums(is.na(x)) == 0

  # Rows without NAs: one matrix product (slope = cov(y, t) / var(t)). With
  # centered time, subtracting slope * time keeps the row mean.
  if (any(complete) && length(unique(time)) > 1) {
    time_c <- time - mean(time)
    slope <- drop(x[complete, , drop = FALSE] %*% time_c) / sum(time_c^2)
    out[complete, ] <- x[complete, , drop = FALSE] - outer(slope, time_c)
  }

  # Rows with NAs: fit on the observed values only
  for (i in which(!complete)) {
    obs <- !is.na(x[i, ])
    if (sum(obs) < 2 || length(unique(time[obs])) < 2) {
      next
    }
    time_c <- time[obs] - mean(time[obs])
    slope <- sum(x[i, obs] * time_c) / sum(time_c^2)
    out[i, obs] <- x[i, obs] - slope * time_c
  }

  out
}


#' Remove Linear Trends from a CircadianData Object
#'
#' Applies `detrend_linear()` to the data set, separately for each group (groups
#' can have different trends).
#'
#' @param cd A `CircadianData` object with `data_type = "norm"`.
#'
#' @returns The `CircadianData` object with the detrended data set.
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

  for (idx in split(seq_len(ncol(dat)), grp)) {
    dat[, idx] <- detrend_linear(dat[, idx, drop = FALSE], mdata$time[idx])
  }

  dataset(cd) <- dat
  cd
}

#' Streamlined Rhythmicity Analysis of Time Series Data
#'
#' The main `clockworks()` function is used to detect rhythms in time series
#' data using a variety of rhythmicity analysis methods. The function takes care
#' of the data wrangling and formatting internally, allowing to use different
#' methods by using the same input and changing just one parameter.
#'
#' @param cd A `CircadianData` object with added experiment info.
#' @param method A string specifying the rhythmicity detection method to use.
#'   Supported methods include "ARSER", "diffCircadian", "dryR",
#'   "GeneCycle", "JTK_CYCLE", "RepeatedCircadian", "LimoRhyde" (limma or
#'   voomLmFit), "LS" (Lomb-Scargle), "MetaCycle", "RAIN", and "TimeCycle".
#' @param method_args A list of additional arguments to be passed directly to
#'   the chosen analysis method. This allows for more advanced customisation of
#'   the analysis.
#' @param batch_correction Logical. If `TRUE` (default) and the data contain
#'   repeated measures (`colname_subject`), subject effects are removed with
#'   `limma::removeBatchEffect()` before running methods that cannot model
#'   subjects themselves. Ignored by methods that model subjects (LimoRhyde,
#'   RepeatedCircadian, MetaCycle/meta3d). For dryR with count data, the
#'   correction is skipped with a warning because it can produce negative
#'   counts.
#' @param detrend Logical. If `TRUE`, linear trends are removed before the
#'   analysis (default `FALSE`). LimoRhyde adds a linear time term to its model
#'   instead (`group:time` with groups). For all other methods, the line is
#'   fitted to every feature together with a cosine at the period of `cd` (the
#'   mean if it is a range), `y ~ time + cos + sin` (separately per group, on
#'   all samples), and only the time term is subtracted, keeping the feature
#'   mean. Fitting the rhythm with the line keeps the line from absorbing part of
#'   the rhythm, which a line fitted on its own does over about one cycle.
#'   Without a period, or with fewer than four distinct time points, the line is
#'   fitted on its own (with a warning). The methods are then run on these data,
#'   meaning the degree of freedom of the line is not accounted for, making
#'   methods less conservative. ARSER detrends internally with a line fitted on
#'   its own, so its results are the same with and without `detrend`. The data in the returned object are not
#'   changed. Only implemented for normalised data (`data_type = "norm"`). With
#'   repeated measures, the trend is removed before the subject batch effects.
#'
#' @details Additional details coming soon...
#'
#' @returns A `CircadianData` object including the results of a rhythmicity
#'   analysis using the chosen `method`. Besides the original and formatted
#'   results, the results of each method contain the `settings` of the analysis
#'   (see `get_results(type = "settings")`): `method_args`, `batch_correction`
#'   (as passed, so it only had an effect with repeated measures; `NA` for
#'   methods that model subjects themselves), `detrend` and
#'   `detrend_type` (`"model"` if the trend was part of the model, as in
#'   LimoRhyde; `"data_joint"` if the data were detrended before the analysis
#'   with the line fitted together with the rhythm, `"data_line"` with the line
#'   fitted on its own, `"data_mixed"` if both were used for different features
#'   or groups; `NA` without detrending). Before version 0.2.73, `"data"` meant
#'   a line fitted on its own.
#'
#' @export
#'
clockworks <- function(
  cd,
  method,
  method_args = list(),
  batch_correction = TRUE,
  detrend = FALSE
) {
  if (!is.logical(detrend) || length(detrend) != 1 || is.na(detrend)) {
    stop("`detrend` must be TRUE or FALSE.", call. = FALSE)
  }

  #  === Define analysis function ===
  method <- match.arg(
    method,
    choices = c(
      # "auto",
      "ARSER",
      # "CircaN",
      "diffCircadian",
      "dryR",
      "GeneCycle",
      "JTK_CYCLE",
      "RepeatedCircadian",
      "LimoRhyde",
      "LS",
      "MetaCycle",
      "meta2d",
      "meta3d",
      "RAIN",
      "TimeCycle"
    )
  )

  # Use function dispatch
  method_str <- gsub("[_-]", "", tolower(method)) # Remove "-" and "_" from method names
  analyze_fn <- get((paste0("analyze_", method_str)), mode = "function")

  # === Ensure required experiment info is present ===
  validate_exp_info(cd)

  # === Ensure a period is defined for methods that need one ===
  if (is_no_period(cd$period) && method != "GeneCycle") {
    stop(
      "The method '",
      method,
      "' requires a period, but no period is defined ",
      "(`period = NA`). Please set a single period or a range of periods ",
      "(e.g. with `add_experiment_info()`), or use a method that does not need ",
      "a period (GeneCycle).",
      call. = FALSE
    )
  }

  # === Add wave parameters if not already present ===
  # TODO: Can probably remove this since `esimtate_wave_params()` is ran
  # whenever a new CD object is created now.
  w_params <- get_wave_params(cd)
  if (length(w_params) == 0 && !is_no_period(cd$period)) {
    wave_params(cd) <- estimate_wave_params(cd)
  }

  # === Sort to ensure format of input ===
  # Sort by group, time, and subject ID
  sort_cols <- intersect(
    c("time", "group", "subject_ID"),
    colnames(get_metadata(cd))
  )
  cd <- order_samples(cd, sort_cols)

  # === Detrend ===
  # Methods that can model the trend (LimoRhyde) get `detrend` and keep the
  # original data. For all others, the data are detrended first. `cd_run` is
  # only used for the analysis, so the returned object keeps the original data.
  model_trend <- "detrend" %in% names(formals(analyze_fn))
  cd_run <- cd
  if (isTRUE(detrend)) {
    if (cd$data_type != "norm") {
      stop(
        "`detrend = TRUE` is only implemented for normalised data ",
        "(`data_type = \"norm\"`).",
        call. = FALSE
      )
    }
    if (!model_trend) {
      cd_run <- detrend_dataset(cd)
    }
  }

  # === Run analysis ===
  # Run rhythmicity detection with chosen method
  # Only methods that cannot model subjects themselves remove batch effects
  analyze_args <- list(cd_run, method_args)
  if ("batch_correction" %in% names(formals(analyze_fn))) {
    analyze_args$batch_correction <- batch_correction
  }
  if (model_trend) {
    analyze_args$detrend <- detrend
  }
  rhythmicity_results <- do.call(analyze_fn, analyze_args)

  # Store the settings of the analysis with the results
  rhythmicity_results$settings <- list(
    method_args = method_args,
    batch_correction = if (is.null(analyze_args$batch_correction)) {
      NA
    } else {
      batch_correction
    },
    detrend = detrend,
    detrend_type = if (!detrend) {
      NA_character_
    } else if (model_trend) {
      "model"
    } else {
      paste0("data_", attr(cd_run, "detrend_fit"))
    }
  )

  # Add to CD object
  cd@results[[method]] <- rhythmicity_results

  return(cd)
}

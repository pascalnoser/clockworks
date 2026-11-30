#' Detect rhythmicity with LimoRhyde
#'
#' This function runs rhythmicity detection with LimoRhyde
#'
#' @param cd A `CircadianData` object.
#' @param method_args Additional parameters passed to `limma::lmfit()` or
#'   `edgeR::voomLmFit()`. If included, `robust` is passed to `limma::eBayes()`.
#' @param detrend Logical. If `TRUE`, a linear time term is added to the model
#'   (see `prepare_limorhyde()`).
#'
#' @returns A list with the original and formatted results of the LimoRhyde analysis.
analyze_limorhyde <- function(cd, method_args = list(), detrend = FALSE) {
  # Check if cd object contains necessary columns and add them if not
  cd_local <- check_limorhyde(cd)

  # Prepare inputs
  inputs <- prepare_limorhyde(cd_local, detrend = detrend)

  # Run rhythmicity analysis
  groups <- unique(get_metadata(cd_local)[["group"]])
  df_res <- execute_limorhyde(inputs, groups, method_args)

  # Postprocessing
  ls_res <- format_limorhyde(
    res_original = df_res,
    w_params = get_wave_params(cd_local),
    period = cd_local$period
  )

  return(ls_res)
}

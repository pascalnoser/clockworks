#' RepeatedCircadian prep
#'
#' This function is used to create the input required to run rhythmicity
#' detection with RepeatedCircadian.
#'
#' @param cd A `CircadianData` object
#' @param grp A string specifying a value in the "group" column of the metadata
#'   slot of `cd` which is used for filtering.
#'
#' @returns A list with inputs for `execute_repeatedcircadian()`
prepare_repeatedcircadian <- function(cd, grp) {
  # Filter CD object by group
  cd_filt <- filter_samples(cd, group == .env$grp, renormalise = FALSE)

  # Create named list to return
  inputs <- list(
    dat = get_dataset(cd_filt),
    tt = get_metadata(cd_filt)[["time"]],
    id = get_metadata(cd_filt)[["subject_ID"]],
    period = cd_filt$period,
    method = "F" # Changed from default LR because of lower false positive rate (see benchmark)
  )

  return(inputs)
}

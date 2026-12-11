#' Remove batch effect from repeated measures
#'
#' Removes subject-level batch effects from a CircadianData object using
#' limma's removeBatchEffect function. Handles both single and multiple group designs.
#' Groups that share subjects are corrected together; groups whose subjects
#' appear nowhere else are corrected separately (see [subject_group_blocks()]),
#' so differences between such blocks of groups are kept as observed.
#'
#' @param cd A `CircadianData` object with repeated measures
#' @param verbose Logical, whether a message should be printed
#'
#' @importFrom limma removeBatchEffect
#'
#' @returns A `CircadianData` object with batch effects removed from the dataset
#'
remove_batch_effects <- function(cd, verbose = TRUE) {
  # Check if cd object contains repeated measures
  if (!experiment_info(cd)$repeated_measures) {
    stop(
      "Cannot remove batch effects because no repeated measures (subject_ID) found in metadata.",
      call. = FALSE
    )
  }

  # If there is only one subject, we cannot remove batch effects, so return the original object
  if (length(unique(get_metadata(cd)$subject_ID)) == 1) {
    warning(
      "Not removing batch effects because only one subject found in metadata."
    )
    return(cd)
  }

  if (verbose == TRUE) {
    message("\nRemoving subject batch effects")
  }

  dat <- get_dataset(cd)
  mdata <- get_metadata(cd)
  if ("group" %in% colnames(mdata)) {
    grp <- as.character(mdata$group)
  } else {
    grp <- rep("tmp", nrow(mdata))
  }

  # Split the samples into blocks of groups that share subjects (connected
  # components of the subject-group graph: two groups are in the same block if
  # a subject appears in both). Within a block, group and time contrasts can be
  # estimated next to the subject effects. Differences between blocks are
  # confounded with subjects: fitting all blocks jointly would make subject
  # coefficients non-estimable, and setting them to zero shifts the block
  # means. Removing subject effects within each block keeps those differences
  # as observed. If every subject belongs to one group, each group is a block;
  # in fully crossed designs, all samples form one block.
  blocks <- subject_group_blocks(subject = mdata$subject_ID, group = grp)
  if (verbose == TRUE && length(blocks) > 1 && any(lengths(blocks) > 1)) {
    message(
      "Subjects nested in ", length(blocks), " blocks of groups: ",
      paste0("{", vapply(blocks, paste, character(1), collapse = ", "), "}",
             collapse = ", ")
    )
  }
  idx_list <- lapply(blocks, function(g) which(grp %in% g))

  out <- character(0)
  for (idx in idx_list) {
    # Drop subjects from other groups (unused factor levels)
    subject <- droplevels(factor(mdata$subject_ID[idx]))

    # Nothing to remove in a group with only one subject
    if (nlevels(subject) < 2) {
      next
    }
    design <- batch_effect_design(
      time = mdata$time[idx],
      group = grp[idx],
      subject = subject,
      period = mean(cd$period)
    )
    out <- c(out, utils::capture.output(
      dat[, idx] <- limma::removeBatchEffect(
        x = dat[, idx, drop = FALSE],
        batch = subject,
        design = design
      )
    ))
  }

  if (verbose == TRUE) {
    cat(out, sep = "\n")
  }

  dataset(cd) <- dat
  return(cd)
}


#' Design matrix of the signal to keep when removing subject batch effects
#'
#' Without a design, `limma::removeBatchEffect()` estimates each subject effect
#' as that subject's mean. If a subject is not observed at all time points
#' (missing values or unbalanced sampling), its mean also contains part of the
#' rhythm, which is then removed together with the subject effect. To prevent
#' this, the subject effects are estimated together with one mean per time point
#' (and group). This does not assume any wave shape. If the time point means and
#' subject effects cannot be estimated together (e.g. because subjects share no
#' time points), a harmonic regression design (cosine and sine at the mean
#' period) is used instead.
#'
#' @param time Numeric vector of sample times
#' @param group Vector of sample groups
#' @param subject Vector of subject IDs
#' @param period Period used for the fallback harmonic regression design
#'   (`NA` if no period is defined, then this fallback is skipped)
#'
#' @returns A design matrix
batch_effect_design <- function(time, group, subject, period) {
  # Subject columns as constructed by `limma::removeBatchEffect()`
  batch <- droplevels(factor(subject))
  stats::contrasts(batch) <- stats::contr.sum(levels(batch))
  x_batch <- stats::model.matrix(~batch)[, -1, drop = FALSE]
  is_estimable <- function(design) {
    X <- cbind(design, x_batch)
    qr(X)$rank == ncol(X)
  }

  # One mean per time point (and group)
  cells <- interaction(factor(group), factor(time), drop = TRUE)
  if (nlevels(cells) > 1) {
    design <- stats::model.matrix(~cells)
  } else {
    design <- matrix(1, nrow = length(time), ncol = 1)
  }
  if (is_estimable(design)) {
    return(design)
  }

  # Fallback: harmonic regression (per group if there are several groups).
  # Not possible without a period.
  if (!is_no_period(period)) {
    cos_t <- cos(2 * pi * time / period)
    sin_t <- sin(2 * pi * time / period)
    if (length(unique(group)) > 1) {
      design <- stats::model.matrix(~ factor(group) * (cos_t + sin_t))
    } else {
      design <- stats::model.matrix(~ cos_t + sin_t)
    }
  }
  if (is_no_period(period) || !is_estimable(design)) {
    warning(
      "Subject effects are confounded with time and cannot be separated ",
      "from the rhythm. They are removed without accounting for time.",
      call. = FALSE
    )
    if (length(unique(group)) > 1) {
      design <- stats::model.matrix(~ factor(group))
    } else {
      design <- matrix(1, nrow = length(time), ncol = 1)
    }
  }

  # Safeguard: never pass a rank-deficient design to removeBatchEffect(), which
  # would set non-estimable subject coefficients to zero and shift group means.
  # Within one connected block of groups (see subject_group_blocks()) this
  # cannot happen.
  if (!is_estimable(design)) {
    stop(
      "Subject effects are confounded with groups and cannot be removed: ",
      "some groups share no subjects with the others. ",
      "Use batch_correction = FALSE or check the subject IDs.",
      call. = FALSE
    )
  }

  return(design)
}


#' Blocks of groups connected by shared subjects
#'
#' Finds the connected components of the bipartite graph between subjects and
#' groups: two groups are in the same block if at least one subject has samples
#' in both (directly or through a chain of subjects). Subject effects and group
#' differences can be estimated together within a block, but differences
#' between blocks are confounded with subjects. For example, with groups
#' `NGT_CTL`, `NGT_PAL`, `T2D_CTL`, `T2D_PAL` and subjects that each have one
#' disease but both treatments, the blocks are `{NGT_CTL, NGT_PAL}` and
#' `{T2D_CTL, T2D_PAL}`.
#'
#' @param subject Vector of subject IDs (one per sample)
#' @param group Vector of groups (one per sample)
#'
#' @returns A list of character vectors, each holding the groups of one block
#'   (in order of first appearance)
subject_group_blocks <- function(subject, group) {
  subject <- as.character(subject)
  group <- as.character(group)
  grp_levels <- unique(group)
  block <- stats::setNames(seq_along(grp_levels), grp_levels)
  ok <- !is.na(subject)
  grps_of_subject <- split(group[ok], subject[ok])
  for (g in grps_of_subject) {
    b <- unique(block[unique(g)])
    if (length(b) > 1) {
      block[block %in% b] <- min(b)
    }
  }
  blocks <- split(names(block), factor(block, levels = unique(block)))
  unname(blocks)
}

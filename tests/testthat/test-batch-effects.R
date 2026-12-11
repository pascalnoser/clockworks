# Small simulated repeated-measures design. `subj_groups` maps each subject to
# the groups it has samples in; every subject is sampled at every time point in
# each of its groups.
make_batch_cd <- function(subj_groups, times = seq(0, 20, by = 4), n_feat = 5,
                          seed = 1) {
  set.seed(seed)
  meta <- do.call(rbind, lapply(names(subj_groups), function(s) {
    expand.grid(
      subject = s, group = subj_groups[[s]], time = times,
      stringsAsFactors = FALSE
    )
  }))
  meta$sample <- paste0("S", seq_len(nrow(meta)))
  grp_eff <- stats::setNames(seq_along(unique(meta$group)), unique(meta$group))
  subj_eff <- stats::setNames(rnorm(length(subj_groups), sd = 2), names(subj_groups))
  mat <- t(vapply(seq_len(n_feat), function(i) {
    10 + grp_eff[meta$group] + subj_eff[meta$subject] +
      cosine(meta$time, 0, 1, 4 * i) + rnorm(nrow(meta), sd = 0.3)
  }, numeric(nrow(meta))))
  rownames(mat) <- paste0("F", seq_len(n_feat))
  colnames(mat) <- meta$sample
  suppressMessages(CircadianData(
    dataset = mat, metadata = meta,
    colname_sample = "sample", colname_time = "time",
    colname_group = "group", colname_subject = "subject",
    log_transformed = TRUE, period = 24
  ))
}

# Mean of each feature per level of `f`
row_means_by <- function(mat, f) {
  vapply(split(seq_len(ncol(mat)), f), function(i) rowMeans(mat[, i, drop = FALSE]),
         numeric(nrow(mat)))
}

# Subjects nested in disease, crossed with treatment
nested_crossed_groups <- function() {
  c(
    stats::setNames(rep(list(c("NGT_CTL", "NGT_PAL")), 3), paste0("n", 1:3)),
    stats::setNames(rep(list(c("T2D_CTL", "T2D_PAL")), 3), paste0("t", 1:3))
  )
}

test_that("subject_group_blocks() finds connected groups", {
  # Nested in disease, crossed with treatment
  subj <- c("a", "a", "b", "b", "c", "c")
  grp <- c("N_C", "N_P", "N_C", "N_P", "T_C", "T_P")
  expect_equal(
    subject_group_blocks(subj, grp),
    list(c("N_C", "N_P"), c("T_C", "T_P"))
  )
  # Fully crossed: one block
  expect_equal(
    subject_group_blocks(c("a", "a", "b", "b"), c("A", "B", "A", "B")),
    list(c("A", "B"))
  )
  # One group per subject: one block per group
  expect_equal(
    subject_group_blocks(c("a", "b", "c"), c("A", "B", "A")),
    list("A", "B")
  )
  # Groups linked through a chain of subjects (A-B via a, B-C via b)
  expect_equal(
    subject_group_blocks(c("a", "a", "b", "b", "c"), c("A", "B", "B", "C", "D")),
    list(c("A", "B", "C"), "D")
  )
  expect_equal(
    subject_group_blocks(c("a", "b", "b", "a"), c("C", "A", "B", "A")),
    list(c("C", "A", "B"))
  )
})

test_that("nested-and-crossed subjects: block means and within-block differences are kept", {
  cd <- make_batch_cd(nested_crossed_groups())
  md <- get_metadata(cd)
  disease <- sub("_.*", "", md$group)
  before <- get_dataset(cd)

  expect_no_warning(
    msgs <- capture.output(
      expect_message(
        cd_bc <- remove_batch_effects(cd),
        "Subjects nested in 2 blocks of groups: \\{NGT_CTL, NGT_PAL\\}, \\{T2D_CTL, T2D_PAL\\}"
      )
    )
  )
  # limma reports nothing non-estimable
  expect_false(any(grepl("not estimable|NA coefficients", msgs)))
  after <- get_dataset(cd_bc)
  expect_false(anyNA(after))

  # Disease (block) means are kept
  expect_equal(row_means_by(after, disease), row_means_by(before, disease))
  # Treatment differences within each disease are kept
  diff_trt <- function(mat, d) {
    m <- row_means_by(mat, md$group)
    m[, paste0(d, "_PAL")] - m[, paste0(d, "_CTL")]
  }
  for (d in c("NGT", "T2D")) {
    expect_equal(diff_trt(after, d), diff_trt(before, d))
  }
  # Subject effects are removed: all subjects of a disease have the same mean
  subj_means <- row_means_by(after, md$subject_ID)
  for (d in c("n", "t")) {
    m <- subj_means[, startsWith(colnames(subj_means), d)]
    expect_equal(m - m[, 1], m * 0)
  }
})

test_that("fully crossed subjects: all samples are corrected together as before", {
  cd <- make_batch_cd(stats::setNames(rep(list(c("A", "B")), 4), paste0("s", 1:4)))
  md <- get_metadata(cd)
  expect_no_message(cd_bc <- remove_batch_effects(cd, verbose = FALSE))
  expected <- limma::removeBatchEffect(
    get_dataset(cd),
    batch = factor(md$subject_ID),
    design = batch_effect_design(md$time, md$group, md$subject_ID, 24)
  )
  expect_equal(get_dataset(cd_bc), expected)
})

test_that("one group per subject: each group is corrected separately as before", {
  cd <- make_batch_cd(list(s1 = "A", s2 = "A", s3 = "A", s4 = "B", s5 = "B", s6 = "B"))
  md <- get_metadata(cd)
  # No block message: every block holds one group
  expect_no_message(cd_bc <- remove_batch_effects(cd, verbose = TRUE), message = "nested")
  expected <- get_dataset(cd)
  for (g in c("A", "B")) {
    i <- md$group == g
    expected[, i] <- limma::removeBatchEffect(
      expected[, i],
      batch = factor(md$subject_ID[i]),
      design = batch_effect_design(md$time[i], md$group[i], md$subject_ID[i], 24)
    )
  }
  expect_equal(get_dataset(cd_bc), expected)
  # Group means are kept
  expect_equal(row_means_by(get_dataset(cd_bc), md$group),
               row_means_by(get_dataset(cd), md$group))
})

test_that("batch_effect_design() stops instead of returning a rank-deficient design", {
  # Groups A and B share no subjects, so subject and group are confounded
  expect_error(
    suppressWarnings(batch_effect_design(
      time = rep(c(0, 12), 4),
      group = rep(c("A", "B"), each = 4),
      subject = rep(c("a", "b", "c", "d"), each = 2),
      period = 24
    )),
    "confounded with groups"
  )
})

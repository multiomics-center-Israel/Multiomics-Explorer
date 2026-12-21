# Synthetic metabolomics payloads with the optional `qc_views` block, shaped as
# section 5.3 of the pipeline's SHINY_PAYLOAD_HANDOFF.md (multiomics-core,
# R/modules/metabolomics/01b_mod_qc_views.R). Every value is invented and
# seeded. Sourced by tests/test_metab_qc_views.R (after functions_shiny.R).
#
# Samples: biological S1..S11 plus one biological sample named "QC_bio", and
# pooled-QC samples named "Ref1".."Ref3" (never "QC"): pooled-QC identity is
# the exported is_pooled_qc flag, not the name.

.qcv_seeded <- function(seed, code) {
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv())
  on.exit(if (is.null(old)) rm(".Random.seed", envir = globalenv()) else
    assign(".Random.seed", old, envir = globalenv()))
  set.seed(seed)
  code
}

#' Base data: normalized working matrix and sample metadata
#'
#' @param n_bio   Number of biological samples (the last one is "QC_bio").
#' @param n_pool  Number of pooled-QC samples ("Ref1", ...).
#' @param id_col  Name of the sample-ID column.
#' @return list(mat, meta, bio_ids, qc_ids, id_col)
qcv_base <- function(n_bio = 12, n_pool = 3, id_col = "sample_id", seed = 7) {
  .qcv_seeded(seed, {
    bio_ids <- c(sprintf("S%d", seq_len(n_bio - 1)), "QC_bio")
    qc_ids  <- if (n_pool > 0) sprintf("Ref%d", seq_len(n_pool)) else character(0)
    ids <- c(bio_ids, qc_ids)
    cond <- c(rep(c("A", "B"), length.out = n_bio), rep("Pool", n_pool))
    mat <- matrix(stats::rnorm(40 * length(ids), 10, 1), nrow = 40,
                  dimnames = list(sprintf("m%d", 1:40), ids))
    mat[1:10, cond == "B"] <- mat[1:10, cond == "B"] + 2
    if (n_pool > 0) mat[11:20, qc_ids] <- mat[11:20, qc_ids] + 3
    mat["m40", ids[1]] <- NA          # one feature not observed everywhere
    meta <- data.frame(id = ids, condition = cond,
                       batch = rep(c("b1", "b2"), length.out = length(ids)),
                       kind = ifelse(ids %in% qc_ids, "pooled", "bio"),
                       stringsAsFactors = FALSE)
    names(meta)[1] <- id_col
    list(mat = mat, meta = meta, bio_ids = bio_ids, qc_ids = qc_ids, id_col = id_col)
  })
}

# 3D PCA widget tagged with a marker string, as the pipeline stores it.
qcv_p3d <- function(pr, tag) {
  plotly::layout(
    plotly::plot_ly(x = pr$x[, 1], y = pr$x[, 2], z = pr$x[, 3], text = rownames(pr$x),
                    type = "scatter3d", mode = "markers"),
    title = tag)
}

#' One available view, built as the pipeline builds it
#'
#' @param b     qcv_base() result.
#' @param ids   Samples of the population.
#' @param pre_ids Samples of the payload's analysed matrices.
#' @param tag   Marker for the 3D widget title.
#' @param hm    Draw the stored heatmap (pheatmap) when TRUE.
qcv_view <- function(b, ids, pre_ids, tag, hm = TRUE) {
  m  <- b$mat[, ids, drop = FALSE]
  pr <- stats::prcomp(t(m[stats::complete.cases(m), , drop = FALSE]))
  meta <- b$meta[match(ids, b$meta[[b$id_col]]), , drop = FALSE]
  rownames(meta) <- ids
  meta$is_pooled_qc <- ids %in% b$qc_ids
  meta$in_pre <- ids %in% pre_ids
  complete <- m[stats::complete.cases(m), , drop = FALSE]
  d <- as.matrix(stats::dist(t(complete)))
  scores <- data.frame(PC1 = pr$x[, 1], PC2 = pr$x[, 2], sample = ids,
                       meta[, setdiff(names(meta), c("is_pooled_qc", "in_pre")), drop = FALSE],
                       stringsAsFactors = FALSE, row.names = NULL)
  ph <- if (hm) pheatmap::pheatmap(d, clustering_distance_rows = stats::as.dist(d),
                                   clustering_distance_cols = stats::as.dist(d),
                                   silent = TRUE)
  list(status = "available", reason = NULL, sample_meta = meta,
       pca_object = pr, pca_scores = scores,
       pca_3d = if (length(ids) >= 10) qcv_p3d(pr, tag),
       samples_hm = ph, sample_dist = d,
       sample_dist_n_features = nrow(complete))
}

qcv_empty <- function(status, reason) {
  v <- stats::setNames(vector("list", 9), .METAB_QC_VIEW_FIELDS)
  v["status"] <- list(status)
  v["reason"] <- list(reason)
  v
}

#' A metabolomics payload with qc_views
#'
#' @param scenario One of:
#'   "both"            QC kept through normalization: both views available,
#'                     canonical population = with QC.
#'   "after_norm"      QC removed after normalization: both views available,
#'                     canonical population = without QC (QC not in_pre).
#'   "no_qc"           no pooled QC samples: with_qc "no_qc_samples".
#'   "before_norm"     QC removed before normalization: with_qc unavailable.
#'   "conflict"        sample_filter and QC definition disagree: without_qc
#'                     unavailable, with_qc available.
#'   "none"            both views unavailable.
#' @param b qcv_base() result (defaults to the standard base).
qcv_payload <- function(scenario = "both", b = NULL) {
  if (is.null(b)) b <- qcv_base(n_pool = if (scenario == "no_qc") 0 else 3)
  all_ids <- c(b$bio_ids, b$qc_ids)
  canon_ids <- switch(scenario,
    both = all_ids, conflict = all_ids, none = all_ids,
    after_norm = b$bio_ids, no_qc = b$bio_ids, before_norm = b$bio_ids)
  pre_ids <- canon_ids
  qv <- list(qc_flag_column = if (scenario == "no_qc") NULL else "kind",
             qc_flag_value  = if (scenario == "no_qc") NULL else "pooled")
  qv$without_qc <- switch(scenario,
    conflict = qcv_empty("unavailable", paste("3 sample(s) the QC definition names as pooled QC",
                                              "remain among the analysed samples.",
                                              "sample_filter and the QC definition disagree.")),
    none = qcv_empty("unavailable", "the QC module drew no PCA (its colour column is not in the metadata)."),
    qcv_view(b, b$bio_ids, pre_ids, "MARK-3D-WITHOUT"))
  qv$with_qc <- switch(scenario,
    no_qc = qcv_empty("no_qc_samples", "the config declares no pooled QC samples (both qc keys are null)."),
    before_norm = qcv_empty("unavailable", paste("the pooled QC samples were removed before",
                                                 "normalization (sample_filter without",
                                                 "exclude_after_norm); they are not reconstructed.")),
    none = qcv_empty("unavailable", "the QC module drew no PCA (its colour column is not in the metadata)."),
    qcv_view(b, all_ids, pre_ids, "MARK-3D-WITH"))

  m <- b$mat[, canon_ids, drop = FALSE]
  m[is.na(m)] <- 10                                  # display fill
  pr <- stats::prcomp(t(m))
  meta <- b$meta[match(canon_ids, b$meta[[b$id_col]]), , drop = FALSE]
  rownames(meta) <- canon_ids
  list(
    sample_meta = meta,
    expr_raw    = 2^m,
    expr_norm   = m,
    expr_long   = data.frame(feature_id = rep(rownames(m), ncol(m)),
                             sample_id = rep(colnames(m), each = nrow(m)),
                             value = as.vector(m), condition = rep(meta$condition, each = nrow(m)),
                             stringsAsFactors = FALSE),
    pca_object  = pr,
    pca_3d      = qcv_p3d(pr, "MARK-3D-CANONICAL"),
    color       = "condition",
    qc_views    = qv
  )
}

#' Legacy payload: no qc_views; canonical PCA with or without QC samples, and
#' the stored heatmaps samples_hm (without QC) / samples_hm_w_qc (all).
qcv_legacy_payload <- function(with_qc_in_canonical = TRUE, set_null = FALSE) {
  p <- qcv_payload(if (with_qc_in_canonical) "both" else "after_norm")
  qv <- p$qc_views
  p$qc_views <- NULL
  if (set_null) p["qc_views"] <- list(NULL)
  p$samples_hm <- qv$without_qc$samples_hm
  p$samples_hm_w_qc <- qv$with_qc$samples_hm
  p
}

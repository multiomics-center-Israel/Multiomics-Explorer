# Synthetic metabolomics payload for tests/test_metab_pipeline_de.R, shaped as
# section 5 of the pipeline's SHINY_PAYLOAD_HANDOFF.md ("Pipeline-based volcano
# and MA plots for metabolomics"). Every value is invented; the builder is
# seeded, so each call returns the same statistics.
#
# The DE statistics are made the way the pipeline makes them: a limma fit
# (fit_metab_limma_contrasts()), then build_de_summary() and add_exact_log2fc(),
# copied below from multiomics-core as the reference
# (R/domain/metabolomics/03_differential.R, R/core/de_summary_counts.R).
# Sourced after functions_shiny.R; needs limma.

# ---- reference copies of the pipeline (multiomics-core) ----
ref_fit_metab_limma_contrasts <- function(mat, condition, contrasts, labels) {
  design <- stats::model.matrix(~ 0 + condition)
  colnames(design) <- levels(condition)
  fit <- limma::lmFit(mat, design)
  contrast_matrix <- limma::makeContrasts(contrasts = contrasts, levels = design)
  colnames(contrast_matrix) <- labels
  fit2 <- limma::eBayes(limma::contrasts.fit(fit, contrast_matrix))
  de_tables <- lapply(labels, function(label) {
    tt <- limma::topTable(fit2, coef = label, number = Inf, sort.by = "none")
    data.frame(feature_id = rownames(tt), logFC = tt$logFC, AveExpr = tt$AveExpr,
               statistic = tt$t, P.Value = tt$P.Value, adj.P.Val = tt$adj.P.Val,
               stringsAsFactors = FALSE)
  })
  names(de_tables) <- labels
  list(de_tables = de_tables, fit = fit2)
}

ref_build_de_summary <- function(de_tables, padj_cutoff, log2fc_cut, use_adjusted_pval = TRUE) {
  first <- de_tables[[1]]
  summary_df <- data.frame(feature_id = first$feature_id, stringsAsFactors = FALSE)
  for (ctr in names(de_tables)) {
    tbl <- de_tables[[ctr]]
    lfc <- tbl$logFC
    linear_fc_signed <- ifelse(lfc >= 0, 2^lfc, -(2^abs(lfc)))
    summary_df[[paste0("linearFC.", ctr)]] <- signif(linear_fc_signed, 3)
    summary_df[[paste0("AveExpr.", ctr)]]  <- tbl$AveExpr
    summary_df[[paste0("pvalue.", ctr)]]   <- tbl$P.Value
    summary_df[[paste0("padj.", ctr)]]     <- tbl$adj.P.Val
    pcol <- if (isTRUE(use_adjusted_pval)) tbl$adj.P.Val else tbl$P.Value
    summary_df[[paste0("pass.", ctr)]] <- as.integer(
      !is.na(pcol) & pcol < padj_cutoff & abs(tbl$logFC) >= log2fc_cut)
  }
  pass_cols <- grep("^pass\\.", colnames(summary_df), value = TRUE)
  summary_df$pass_any_contrast <- as.integer(
    rowSums(summary_df[, pass_cols, drop = FALSE], na.rm = TRUE) > 0)
  summary_df
}

ref_add_exact_log2fc <- function(summary_df, de_tables) {
  ids <- as.character(summary_df$feature_id)
  for (label in names(de_tables)) {
    tbl <- de_tables[[label]]
    summary_df[[paste0("log2FC.", label)]] <- tbl$logFC[match(ids, as.character(tbl$feature_id))]
  }
  summary_df
}

#' Build a synthetic metabolomics payload
#'
#' 240 metabolites, three groups (A, B, C) of six samples, two contrasts:
#' B_vs_A, where a block of metabolites shifts by a moderate amount (some pass
#' a raw-p rule, none survive the BH adjustment), and C_vs_A, with no effect.
#'
#' @param use_adjusted_pval The pipeline's de$use_adjusted_pval.
#' @param record_rule  TRUE: de_rule is written (as Lipidomics); FALSE: no
#'   de_rule (current metabolomics payloads).
#' @param paired TRUE: a paired run as exported (de_model NULL, paired = TRUE).
#' @param legacy TRUE: a payload from before the per-contrast pipeline columns
#'   (no log2FC., no analysis_info); the app draws it from de_model.
#' @param seed RNG seed.
make_metab_de_payload <- function(use_adjusted_pval = TRUE, record_rule = TRUE,
                                  paired = FALSE, legacy = FALSE, seed = 8) {
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv())
  on.exit(if (is.null(old)) rm(".Random.seed", envir = globalenv()) else
    assign(".Random.seed", old, envir = globalenv()))
  set.seed(seed)

  n <- 240L
  ids <- sprintf("M%03d", seq_len(n))
  samples <- sprintf("S%02d", 1:18)
  group <- factor(rep(c("A", "B", "C"), each = 6))
  meta <- data.frame(sample_id = samples, Group = as.character(group),
                     Subject = rep(sprintf("P%d", 1:6), 3), stringsAsFactors = FALSE)
  rownames(meta) <- samples

  mat <- matrix(stats::rnorm(n * 18, mean = 20, sd = 1), n, 18, dimnames = list(ids, samples))
  shift <- c(rep(c(0.9, -0.9), 20), rep(0, n - 40))
  mat[, group == "B"] <- mat[, group == "B"] + shift

  fitres <- ref_fit_metab_limma_contrasts(mat, group, c("B - A", "C - A"), c("B_vs_A", "C_vs_A"))
  padj_cutoff <- 0.05
  fc_lin      <- 1.5
  log2fc_cut  <- log2(fc_lin)
  sdf <- ref_build_de_summary(fitres$de_tables, padj_cutoff, log2fc_cut,
                              use_adjusted_pval = use_adjusted_pval)
  sdf <- ref_add_exact_log2fc(sdf, fitres$de_tables)

  contrasts <- data.frame(Factor = "Group", Numerator = c("B", "C"), Denominator = "A",
                          Contrast_name = c("B_vs_A", "C_vs_A"), stringsAsFactors = FALSE)

  p <- list(
    payload_version = "2.0",
    payload_source  = "metabolomics",
    sample_meta     = meta,
    expr_norm       = mat,
    contrasts       = contrasts,
    de_model        = if (paired) NULL else fitres$fit,
    de_stats        = sdf,
    padj_cutoff     = padj_cutoff,
    log_fc_cutoff   = log2fc_cut,
    fc_cutoff       = fc_lin,
    analysis_info   = list(
      de_method = "limma", de_test = if (paired) "Paired limma (blocked)" else "limma moderated t-test",
      fold_change_from = "expr_unscaled", paired = paired,
      pairing_column = if (paired) "Subject",
      pairing_per_contrast = NULL,
      ave_expr_is_log2 = TRUE,
      ave_expr_description = paste(
        "Mean over every biological sample in the fit (all groups, so the same value in every",
        "contrast), missing values left out, of log2(intensity + pseudocount)."))
  )
  if (record_rule) {
    p$de_rule <- list(p_cutoff = padj_cutoff, use_adjusted_p = use_adjusted_pval,
                      log2fc_cutoff = log2fc_cut, linear_fc_cutoff = fc_lin,
                      label = paste0(if (use_adjusted_pval) "adjusted" else "raw",
                                     " p < 0.05 and |FC| >= 1.5"))
  }
  if (legacy) {
    p$de_stats <- sdf[, !grepl("^log2FC\\.", names(sdf)), drop = FALSE]
    p$analysis_info <- NULL
    p$de_rule <- NULL
  }
  p
}

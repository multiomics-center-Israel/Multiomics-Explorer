# Synthetic lipidomics payload for the Lipidomics tests, shaped as section 9 of
# the pipeline's SHINY_PAYLOAD_HANDOFF.md. Every value is invented; the builder
# is seeded, so each call returns the same payload. Sourced by
# tests/test_lipidomics_*.R (after functions_shiny.R).

#' Build a synthetic lipidomics payload
#'
#' Three groups (A, B, C) of three samples, eight lipids, two contrasts
#' (B_vs_A with significant lipids, C_vs_A with none). The working matrix has
#' missing values, filled in expr_norm for display as the pipeline does.
#' Lipids L7 and L8 share one display name, as duplicated annotations do.
#'
#' @param seed RNG seed.
#' @return A named list (the payload).
make_lipid_payload <- function(seed = 42) {
  withr_seed <- function(code) {
    old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv())
    on.exit(if (is.null(old)) rm(".Random.seed", envir = globalenv()) else
      assign(".Random.seed", old, envir = globalenv()))
    set.seed(seed)
    code
  }
  withr_seed({
    samples <- paste0("S", 1:9)
    lipids  <- c("PC 34:1", "PC 36:2", "PE 38:4", "TG 52:2", "SM d18:1/16:0",
                 "Cer d18:1/24:0", "LPC 16:0", "LPC 16:0 (b)")
    lipid_ids <- paste0("L", seq_along(lipids))
    meta <- data.frame(sample_id = samples, Group = rep(c("A", "B", "C"), each = 3),
                       Subject = rep(paste0("P", 1:3), 3), stringsAsFactors = FALSE)
    rownames(meta) <- samples

    work <- matrix(round(rnorm(length(lipid_ids) * 9, 20, 2), 3), length(lipid_ids), 9,
                   dimnames = list(lipid_ids, samples))
    work["L3", "S2"] <- NA
    work["L6", "S8"] <- NA
    filled <- work
    fill_rows <- which(is.na(filled), arr.ind = TRUE)
    for (k in seq_len(nrow(fill_rows))) {
      i <- fill_rows[k, 1]
      filled[i, fill_rows[k, 2]] <- stats::median(work[i, ], na.rm = TRUE)
    }
    display_fill <- data.frame(feature_id = lipid_ids[fill_rows[, 1]],
                               sample_id = samples[fill_rows[, 2]], stringsAsFactors = FALSE)
    raw <- 2^work

    # expr_long as build_expr_long() makes it: long form of every cell, merged
    # with the metadata by sample_id (merge() reorders the rows).
    long <- data.frame(feature_id = rep(lipid_ids, times = 9),
                       sample_id = rep(samples, each = length(lipid_ids)),
                       value = as.vector(work), stringsAsFactors = FALSE)
    long <- merge(long, transform(meta, sample_id = rownames(meta)), by = "sample_id", all.x = TRUE)

    lfc_ba <- c(2, -1.5, 0.1, 1.2, -0.0001, 0.3, 0.8, 0.8)
    lfc_ca <- c(0.2, -0.1, 0.05, 0, 0.1, -0.2, 0.3, 0.3)
    signed_linear <- function(l) signif(ifelse(l >= 0, 2^l, -(2^abs(l))), 3)
    de_stats <- data.frame(
      feature_id = lipid_ids,
      linearFC.B_vs_A = signed_linear(lfc_ba),
      log2FC.B_vs_A   = lfc_ba,
      AveExpr.B_vs_A  = unname(rowMeans(work, na.rm = TRUE)),
      pvalue.B_vs_A   = c(0, 0.001, 0.4, 0.02, 0.001, NA, 0.6, 0.6),
      padj.B_vs_A     = c(0, 0.004, 0.6, 0.05, 0.004, NA, 0.7, 0.7),
      pass.B_vs_A     = c(1, 1, 0, 1, 1, NA, 0, 0),
      linearFC.C_vs_A = signed_linear(lfc_ca),
      log2FC.C_vs_A   = lfc_ca,
      AveExpr.C_vs_A  = unname(rowMeans(work, na.rm = TRUE)),
      pvalue.C_vs_A   = c(0.5, 0.6, 0.7, 0.8, 0.9, 0.3, 0.4, 0.4),
      padj.C_vs_A     = c(0.9, 0.9, 0.9, 0.9, 0.9, 0.9, 0.9, 0.9),
      pass.C_vs_A     = rep(0, 8),
      check.names = FALSE, stringsAsFactors = FALSE)
    de_stats$pass_any_contrast <- pmax(de_stats$pass.B_vs_A, de_stats$pass.C_vs_A, na.rm = TRUE)

    # A real (empty) ggplot titled with its name, so the session tests draw it
    # on the device rather than printing a placeholder string.
    fig <- function(name) list(plot = ggplot2::ggplot() + ggplot2::labs(title = name),
                               width = 6, height = 4)
    list(
      payload_version = "2.0",
      payload_source  = "lipidomics",
      sample_meta     = meta,
      feature_annot   = data.frame(feature_id = lipid_ids,
                                   lipid_name = c(lipids[1:6], "LPC 16:0", "LPC 16:0"),
                                   lipid_class = c("PC", "PC", "PE", "TG", "SM", "Cer", "LPC", "LPC"),
                                   row.names = lipid_ids, stringsAsFactors = FALSE),
      expr_raw        = raw,
      expr_norm       = filled,
      expr_long       = long,
      contrasts       = data.frame(Contrast_name = c("B_vs_A", "C_vs_A"),
                                   Expression = c("B - A", "C - A"), Factor = "Group",
                                   Numerator = c("B", "C"), Denominator = "A",
                                   stringsAsFactors = FALSE),
      de_stats        = de_stats,
      de_summary      = data.frame(contrast = c("B_vs_A", "C_vs_A"), up = c(2L, 0L),
                                   down = c(2L, 0L), total = c(4L, 0L), tested = c(7L, 8L)),
      padj_cutoff     = 0.05,
      log_fc_cutoff   = 0,
      fc_cutoff       = 1,
      norm_method     = "pqn/log2/none",
      color           = "Group",
      group           = "Group",
      de_rule         = list(p_cutoff = 0.05, use_adjusted_p = TRUE, log2fc_cutoff = 0,
                             linear_fc_cutoff = 1, label = "adjusted p < 0.05"),
      analysis_info   = list(
        de_method = "limma", de_test = "limma moderated t-test",
        fold_change_from = "limma_model", paired = FALSE, pairing_column = NULL,
        pairing_per_contrast = NULL, ave_expr_is_log2 = TRUE,
        preprocessing = list(sample_norm = "pqn", transform = "log2", scaling = "none",
                             pseudocount = 1, na_policy = "keep",
                             input_already_normalized = FALSE),
        display_fill = display_fill),
      qc_all_samples  = NULL,
      lipid_class     = list(
        contrasts = data.frame(label = c("B_vs_A", "C_vs_A"), expression = c("B - A", "C - A")),
        class_summary = c(PC = 2L, PE = 1L),
        abundance = list(stats = data.frame(category = c("PC", "PC"), contrast = c("B_vs_A", "C_vs_A"),
                                            log2FC = c(1, 0.1), p_value = c(0.001, 0.5),
                                            fdr = c(0.01, 0.6)),
                         figs = list(all = fig("abund_all"), B_vs_A = fig("abund_BA"))),
        saturation = NULL,
        fdr_cutoff = 0.05, test_phrase = "Welch t-test on log2(total + 1)",
        notes = list(class_ora = "See the <a href='#lipid-nomenclature-guide'>guide</a>.")),
      lipid_nomenclature = list(
        guide = c(intro = "<p>Intro</p>", symbols = "<p>Symbols</p>", syntax = "<p>Syntax</p>"),
        guide_titles = c(symbols = "Symbols", syntax = "Annotation syntax"),
        glossary = data.frame(lipid_class = c("PC", "XYZ"), full_name = c("Phosphatidylcholine", "x"),
                              category = c("GP", "GP"), lipidsearch = c("PC", ""),
                              standing = c("verified", "unresolved"), note = c("", "n"),
                              in_dictionary = c(TRUE, FALSE), n_lipids = c(2L, 0L)),
        glossary_note = "<p>How to read</p>",
        coverage = list(n_features = 8L, n_matched = 2L, n_unmatched = 6L, n_classes_present = 1L,
                        unmatched = data.frame(lipid_class = "<b>odd</b>", n_lipids = 6L)))
    )
  })
}

#' Load a payload list into a fresh environment the way global.R does
#'
#' @param p Payload list.
#' @return list(env, problems).
load_lipid_list <- function(p) {
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  saveRDS(p, path)
  env <- new.env(parent = emptyenv())
  list(env = env, problems = load_lipid_payload(path, env))
}

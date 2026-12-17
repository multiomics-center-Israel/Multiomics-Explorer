# Focused tests for the Lipidomics differential-analysis views: the "pipeline"
# volcano/MA backend, the MA axis rule, the Explorer's pipeline call, labels and
# captions; plus regression checks that other omics keep their behaviour.
# Synthetic data only (tests/helper_lipidomics_payload.R). Run from the
# repository root:
#   Rscript tests/test_lipidomics_pipeline_calls.R
suppressPackageStartupMessages(library(plotly))  # %>% in the plot helpers
source("functions_shiny.R")
source("tests/helper_lipidomics_payload.R")

failed <- character(0)
check <- function(label, expr) {
  ok <- tryCatch(isTRUE(expr), error = function(e) {
    message("    error: ", conditionMessage(e)); FALSE })
  cat(if (ok) "PASS" else "FAIL", label, "\n")
  if (!ok) failed <<- c(failed, label)
}
# TRUE when evaluating `expr` stops (shiny::validate() signals a condition).
fails <- function(expr) {
  tryCatch({ force(expr); FALSE }, error = function(e) TRUE)
}
env_from <- function(p) list2env(p, envir = new.env(parent = emptyenv()))
# The pipeline's lipid_de_direction() (multiomics-core,
# R/domain/lipidomics/03_differential.R), copied as the reference.
ref_direction <- function(sdf, contrast) {
  pass <- sdf[[paste0("pass.", contrast)]]
  fc   <- sdf[[paste0("linearFC.", contrast)]]
  flagged <- !is.na(pass) & pass == 1 & !is.na(fc)
  ifelse(flagged & fc > 0, "Up", ifelse(flagged & fc < 0, "Down", "NS"))
}

p   <- make_lipid_payload()
env <- env_from(p)
ds  <- p$de_stats

# ---- backend: the pipeline's statistics, nothing refit ----
res <- get_de_results_from_env(env, "B_vs_A", backend = "pipeline")
check("[backend] one row per lipid, row names = feature_id",
      identical(rownames(res), ds$feature_id))
check("[backend] x = exact log2FC", identical(res$log2FoldChange, ds$log2FC.B_vs_A))
check("[backend] AveExpr kept as stored (no 2^)", identical(res$baseMean, ds$AveExpr.B_vs_A))
check("[backend] p-values unchanged (incl. 0)", identical(res$pvalue, ds$pvalue.B_vs_A))
check("[backend] unknown contrast -> validation message",
      fails(get_de_results_from_env(env, "D_vs_A", backend = "pipeline")))

# ---- volcano: red = pass == 1, per contrast ----
for (ct in c("B_vs_A", "C_vs_A")) {
  vdf <- make_volcano_df_from_env(env, ct, backend = "pipeline")
  pass <- ds[[paste0("pass.", ct)]]
  want <- ds$feature_id[!is.na(pass) & pass == 1 & !is.na(ds[[paste0("pvalue.", ct)]])]
  check(sprintf("[volcano %s] red points are exactly pass == 1", ct),
        setequal(vdf$gene[vdf$sig_lab == "Significant"], want))
}
vdf <- make_volcano_df_from_env(env, "B_vs_A", backend = "pipeline")
check("[volcano] lipid without a p-value is not drawn", !"L6" %in% vdf$gene)
check("[volcano] contrast with no significant lipid: all black, no error",
      all(make_volcano_df_from_env(env, "C_vs_A", backend = "pipeline")$sig_lab == "Not significant"))
check("[volcano] p = 0 drawn at the largest finite -log10(p)",
      is.finite(vdf$neglog10[vdf$gene == "L1"]) &&
        vdf$neglog10[vdf$gene == "L1"] == max(-log10(ds$pvalue.B_vs_A[ds$pvalue.B_vs_A > 0]), na.rm = TRUE))
check("[volcano] p = 0 flagged for the hover",
      isTRUE(vdf$p_zero[vdf$gene == "L1"]) && sum(vdf$p_zero) == 1)

p0 <- p
p0$de_stats$pvalue.B_vs_A <- ifelse(is.na(p0$de_stats$pvalue.B_vs_A), NA, 0)
v0 <- make_volcano_df_from_env(env_from(p0), "B_vs_A", backend = "pipeline")
check("[volcano] every p = 0: finite, at -log10 of the smallest normal double",
      all(is.finite(v0$neglog10)) && all(v0$neglog10 == -log10(.Machine$double.xmin)))
pna <- p
pna$de_stats$pvalue.B_vs_A <- NA_real_
check("[volcano] no p-value at all -> 'No rows to plot' message",
      fails(make_volcano_df_from_env(env_from(pna), "B_vs_A", backend = "pipeline")))
check("[volcano] plotly object builds with p = 0",
      inherits(plot_volcano_plotly_from_env(env, "B_vs_A", backend = "pipeline"), "plotly"))

# ---- DE status ----
check("[de status] complete payload is ok", isTRUE(lipid_de_status(env)$ok))
pn <- p; pn[c("de_stats", "contrasts", "de_rule")] <- list(NULL)
st <- lipid_de_status(env_from(pn))
check("[de status] DE not run", !st$ok && !st$ran)
pb <- p; pb$de_stats$pass.C_vs_A <- NULL
check("[de status] missing pass column", !lipid_de_status(env_from(pb))$ok)
pb <- p; pb$de_stats$pvalue.B_vs_A <- as.character(pb$de_stats$pvalue.B_vs_A)
check("[de status] character p-values (invalid type)", !lipid_de_status(env_from(pb))$ok)
pb <- p; pb$de_stats$pvalue.B_vs_A[2] <- 1.5
check("[de status] p-value outside 0-1", !lipid_de_status(env_from(pb))$ok)
pb <- p; pb$de_stats$pass.B_vs_A[1] <- 2
check("[de status] pass not 0/1", !lipid_de_status(env_from(pb))$ok)
pb <- p; pb$de_rule$use_adjusted_p <- NULL
check("[de status] incomplete de_rule", !lipid_de_status(env_from(pb))$ok)
pb <- p; pb$de_stats$feature_id[2] <- "L1"
check("[de status] duplicated lipid IDs", !lipid_de_status(env_from(pb))$ok)

# ---- MA axis: drawn only when the metadata say AveExpr is log2 ----
ma_env <- function(method, transform, flag, fcf = NULL, paired = FALSE, scaling = "none",
                   sample_norm = "pqn", upstream = FALSE, drop_info = FALSE) {
  q <- p
  if (drop_info) { q["analysis_info"] <- list(NULL); return(env_from(q)) }
  if (is.null(fcf)) fcf <- if (method == "limma" && transform == "log2") {
    if (paired) "limma_blocked_model" else "limma_model"
  } else if (paired) "paired_expr_norm_lin" else "expr_norm_lin"
  q$analysis_info$de_method <- method
  q$analysis_info$paired <- paired
  q$analysis_info$fold_change_from <- fcf
  q$analysis_info["ave_expr_is_log2"] <- list(flag)
  q$analysis_info$preprocessing$transform <- transform
  q$analysis_info$preprocessing$scaling <- scaling
  q$analysis_info$preprocessing$sample_norm <- sample_norm
  q$analysis_info$preprocessing$input_already_normalized <- upstream
  env_from(q)
}
ok <- function(e) isTRUE(lipid_ma_axis(e)$valid)
check("[ma] limma + log2 -> drawn", ok(ma_env("limma", "log2", TRUE)))
check("[ma] limma + log2 + autoscaling -> drawn (scaling does not reach AveExpr)",
      ok(ma_env("limma", "log2", TRUE, scaling = "auto")))
check("[ma] limma + log2, no sample normalization -> drawn",
      ok(ma_env("limma", "log2", TRUE, sample_norm = "none")))
check("[ma] limma + log2, input normalized upstream -> drawn",
      ok(ma_env("limma", "log2", TRUE, sample_norm = "none", upstream = TRUE)))
check("[ma] paired limma (blocked) -> drawn", ok(ma_env("limma", "log2", TRUE, paired = TRUE)))
for (tr in c("none", "log10", "glog10")) {
  check(sprintf("[ma] limma + %s -> hidden, reason names the scale", tr),
        !ok(ma_env("limma", tr, FALSE)) &&
          grepl(tr, lipid_ma_axis(ma_env("limma", tr, FALSE))$reason, fixed = TRUE))
}
for (m in c("t_test", "t_test_equal", "wilcoxon")) {
  check(sprintf("[ma] %s, untransformed data -> drawn", m), ok(ma_env(m, "none", TRUE)))
}
check("[ma] paired t-test -> drawn, paired label",
      grepl("paired", lipid_ma_axis(ma_env("t_test", "log2", TRUE, paired = TRUE))$x_title))
check("[ma] analysis_info missing -> hidden", !ok(ma_env(drop_info = TRUE)))
check("[ma] flag NULL -> hidden", !ok(ma_env("limma", "log2", NULL)))
check("[ma] inconsistent: flag TRUE for limma + none -> hidden", !ok(ma_env("limma", "none", TRUE)))
check("[ma] inconsistent fold_change_from -> hidden",
      !ok(ma_env("limma", "log2", TRUE, fcf = "expr_norm_lin")))
check("[ma] fold_change_from missing -> hidden", !ok(ma_env("limma", "log2", TRUE, fcf = NA_character_)))
check("[ma] limma label names AveExpr and the pseudocount",
      grepl("AveExpr", lipid_ma_axis(env)$x_title) && grepl("+ 1", lipid_ma_axis(env)$x_title, fixed = TRUE))
check("[ma] backend refuses an invalid axis",
      fails(make_ma_df_from_env(ma_env("limma", "none", FALSE), "B_vs_A", backend = "pipeline")))
mdf <- make_ma_df_from_env(env, "B_vs_A", backend = "pipeline")
check("[ma] x = AveExpr as stored, red = pass == 1",
      identical(mdf$baseMean, ds$AveExpr.B_vs_A[match(mdf$gene, ds$feature_id)]) &&
        setequal(mdf$gene[mdf$sig_lab == "Significant"], c("L1", "L2", "L4", "L5")))
pl <- plot_ma_plotly_from_env(env, "B_vs_A", backend = "pipeline", x_title = "t",
                              x_type = "linear", x_hover = "AveExpr")
check("[ma] linear x axis when asked",
      identical(plotly::plotly_build(pl)$x$layout$xaxis$type, "linear"))

# ---- Explorer: pipeline call = lipid_de_direction() ----
one <- function(id, flag, sdf = ds) {
  get_protein_de_stats_for_table(sdf, p$contrasts, id, with_pipeline_call = flag)
}
check("[table] default: no pipeline_call column", !"pipeline_call" %in% names(one("L1", FALSE)))
for (ct in c("B_vs_A", "C_vs_A")) {
  calls <- vapply(ds$feature_id, function(i) {
    t <- one(i, TRUE); t$pipeline_call[t$Contrast == ct] }, "")
  ref <- ref_direction(ds, ct)
  ref[is.na(ds[[paste0("pvalue.", ct)]])] <- "Not tested"
  check(sprintf("[table %s] calls equal lipid_de_direction() (untested -> Not tested)", ct),
        identical(unname(calls), ref))
}
check("[table] tiny negative log2FC rounded to linearFC -1 is Down, as the exact log2FC",
      identical(one("L5", TRUE)$pipeline_call[1], "Down") && ds$log2FC.B_vs_A[5] < 0 &&
        ds$linearFC.B_vs_A[5] == -1)
sdf0 <- ds; sdf0$log2FC.C_vs_A[4] <- 0; sdf0$linearFC.C_vs_A[4] <- 1; sdf0$pass.C_vs_A[4] <- 1
check("[table] log2FC exactly 0 passing (cutoff 0) follows the pipeline's direction",
      identical(one("L4", TRUE, sdf = sdf0)$pipeline_call[2], ref_direction(sdf0, "C_vs_A")[4]))
sdf1 <- ds; sdf1$pass.B_vs_A[3] <- NA
check("[table] tested lipid with NA pass is NS (pipeline rule)",
      identical(one("L3", TRUE, sdf = sdf1)$pipeline_call[1], "NS"))

tbl <- do.call(rbind, lapply(ds$feature_id, function(i) {
  t <- one(i, TRUE); t[t$Contrast == "B_vs_A", ] }))
flags <- function(dt) as.character(dt$x$data$color_flag)
dt_default <- render_de_stats_dt(tbl, sig_thr = NULL, fc_thr = NULL,
                                 sig_default = 0.05, fc_default = 1, sig_mode = "padj",
                                 pipeline_default = TRUE, sig_mode_default = "padj")
check("[dt] at the defaults the highlight equals the Pipeline call",
      identical(flags(dt_default), unname(c(Up = "up", Down = "down", NS = "none",
                                            `Not tested` = "none")[tbl$pipeline_call])))
check("[dt] the call is shown as 'Pipeline call'", "Pipeline call" %in% names(dt_default$x$data))
check("[dt] the table keeps the reported p-value (0 stays 0)", tbl$pvalue[1] == 0)
dt_moved <- render_de_stats_dt(tbl, sig_thr = 0.0001, fc_thr = 1,
                               sig_default = 0.05, fc_default = 1, sig_mode = "padj",
                               pipeline_default = TRUE, sig_mode_default = "padj")
check("[dt] a moved cutoff uses the exploratory rule, not the calls",
      !identical(flags(dt_moved), flags(dt_default)))

# ---- caption ----
cap <- function(e, ct) paste(as.character(lipid_de_caption_ui(e, ct)), collapse = "")
check("[caption] counts of the contrast",
      grepl("7 lipids tested", cap(env, "B_vs_A")) && grepl("2 up, 2 down", cap(env, "B_vs_A")))
check("[caption] no significant lipid is stated", grepl("no lipid is significant", cap(env, "C_vs_A")))
check("[caption] p = 0 is mentioned", grepl("reported as 0", cap(env, "B_vs_A")))
pp <- p
pp$analysis_info$paired <- TRUE
pp$analysis_info$pairing_column <- "Subject"
pp$analysis_info$pairing_per_contrast <- data.frame(contrast = c("B_vs_A", "C_vs_A"),
                                                    subjects_in_both = c(3L, 2L), features_tested = 8L)
check("[caption] paired: column and subjects of the selected contrast",
      grepl("Paired by Subject: 2 subject", cap(env_from(pp), "C_vs_A")))
check("[caption] unpaired: no pairing sentence", !grepl("Paired by", cap(env, "B_vs_A")))
check("[caption] DE not run: says so", grepl("not run", cap(env_from(pn), NULL)))

# ---- labels ----
lab <- function(sn, tr, sc, up = FALSE) {
  q <- p
  q$analysis_info$preprocessing[c("sample_norm", "transform", "scaling", "input_already_normalized")] <-
    list(sn, tr, sc, up)
  lipid_intensity_label(env_from(q))
}
check("[label] pqn/log2/none", identical(lab("pqn", "log2", "none"), "Log2 intensity (PQN-normalized)"))
check("[label] no normalization, no transform: never 'normalized'",
      identical(lab("none", "none", "none"),
                "Intensity (no sample normalization in the pipeline, untransformed)"))
check("[label] autoscaling",
      identical(lab("sum", "log2", "auto"), "Log2 intensity (sum-normalized), autoscaled per lipid"))
check("[label] input normalized upstream",
      identical(lab("none", "log2", "none", TRUE), "Log2 intensity (input normalized upstream)"))
pq <- p; pq$analysis_info <- NULL
check("[label] no analysis_info -> norm_method",
      identical(lipid_intensity_label(env_from(pq)), "Log2 intensity (PQN-normalized)"))
pq$norm_method <- NULL
check("[label] nothing recorded -> 'Intensity (preprocessing not recorded)'",
      identical(lipid_intensity_label(env_from(pq)), "Intensity (preprocessing not recorded)"))
check("[raw label] not 'before normalization' when normalized upstream", {
  q <- p; q$analysis_info$preprocessing$input_already_normalized <- TRUE
  l <- lipid_raw_matrix_label(env_from(q))
  grepl("normalized upstream", l) && !grepl("before normalization", l)
})
check("[raw label] default", grepl("Filtered input intensities", lipid_raw_matrix_label(env)))

# ---- regression: other omics keep their behaviour ----
res_limma <- data.frame(log2FoldChange = c(2, 2), baseMean = c(1, 1),
                        pvalue = c(0.01, 0), padj = c(0.01, 0.2), row.names = c("a", "b"))
v_limma <- make_volcano_df(res_limma, 1, 0.05)
check("[regression] limma-style volcano: cutoff rule, no p_zero column, p = 0 untouched",
      identical(v_limma$sig_lab, c("Significant", "Not significant")) &&
        !"p_zero" %in% names(v_limma) && is.infinite(v_limma$neglog10[2]))
check("[regression] limma-style MA: cutoff rule",
      identical(make_ma_df(res_limma, 0.05)$sig_lab, c("Significant", "Not significant")))
check("[regression] plot_ma_plotly_from_env defaults keep the log axis and title",
      identical(formals(plot_ma_plotly_from_env)$x_type, "log") &&
        identical(formals(plot_ma_plotly_from_env)$x_title, "mean of normalized counts (log10)"))
check("[regression] boxplot default y label unchanged",
      identical(build_norm_boxplot_static(
        data.frame(SampleID = c("S1", "S2"), value = c(1, 2), G = c("A", "B")), "G")$labels$y,
        "log2 (normalized intensity)"))
metab_stats <- data.frame(feature_id = "M1", linearFC.B_vs_A = 2, pvalue.B_vs_A = 0.01,
                          padj.B_vs_A = 0.02, check.names = FALSE)
check("[regression] metabolomics-shaped table (no pass.): no call column even when asked",
      !"pipeline_call" %in% names(get_protein_de_stats_for_table(
        metab_stats, data.frame(Contrast_name = "B_vs_A"), "M1", with_pipeline_call = TRUE)))
prot_stats <- data.frame(Protein = "P1", linearFC.imputs.B_vs_A = -2, pvalue.imputs.B_vs_A = 0.01,
                         padj.imputs.B_vs_A = 0.02, check.names = FALSE)
check("[regression] legacy proteomics naming still read",
      identical(get_protein_de_stats_for_table(prot_stats, data.frame(Contrast_name = "B_vs_A"),
                                               "P1")$linearFC, -2))
dt_other <- render_de_stats_dt(tbl[, c("Contrast", "linearFC", "pvalue", "padj")], sig_thr = NULL,
                               fc_thr = NULL, sig_default = 0.05, fc_default = 1, sig_mode = "padj")
check("[regression] render_de_stats_dt without the new arguments: no Pipeline call column",
      !"Pipeline call" %in% names(dt_other$x$data))

if (length(failed) > 0) {
  stop(length(failed), " check(s) failed: ", paste(failed, collapse = "; "), call. = FALSE)
}
cat("All checks passed.\n")

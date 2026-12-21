# Focused tests for the Metabolomics differential-analysis views: the volcano
# and MA plots read the pipeline's statistics and pass flags from de_stats (raw
# or adjusted p-value rule, de_model NULL or not), the MA axis rule, the
# significance-rule text, the Explorer's pipeline calls at the default and reset
# cutoffs, and the legacy (de_model) path of older payloads; plus regression
# checks that the shared helpers keep their defaults for the other omics.
# Synthetic data only (tests/helper_metab_pipeline_de_payload.R). Run from the
# repository root:
#   Rscript tests/test_metab_pipeline_de.R
suppressPackageStartupMessages({
  library(plotly)  # %>% in the plot helpers
  library(shiny)
})
source("functions_shiny.R")
source("tests/helper_metab_pipeline_de_payload.R")

failed <- character(0)
check <- function(label, expr) {
  ok <- tryCatch(isTRUE(expr), error = function(e) {
    message("    error: ", conditionMessage(e)); FALSE })
  cat(if (ok) "PASS" else "FAIL", label, "\n")
  if (!ok) failed <<- c(failed, label)
}
fails <- function(expr) tryCatch({ force(expr); FALSE }, error = function(e) TRUE)
env_from <- function(p) list2env(p, envir = new.env(parent = emptyenv()))
html <- function(tag) paste(as.character(tag), collapse = "")
call_flag <- c(Up = "up", Down = "down", NS = "none", `Not tested` = "none")
dt_flags <- function(dt) as.character(dt$x$data$color_flag)

# The pipeline's calls of a contrast, as the Explorer table and the plots must show them.
pass_ids <- function(ds, ct) {
  pass <- ds[[paste0("pass.", ct)]]
  ds$feature_id[!is.na(pass) & pass == 1 & !is.na(ds[[paste0("pvalue.", ct)]])]
}
# The Explorer's per-contrast table for every metabolite, as wire_protein_explorer() builds it.
explorer_table <- function(p, ct) {
  do.call(rbind, lapply(p$de_stats$feature_id, function(i) {
    t <- get_protein_de_stats_for_table(p$de_stats, p$contrasts, i, with_pipeline_call = TRUE)
    t[t$Contrast == ct, ]
  }))
}

# ---- the four payload variants: rule x de_model ----
variants <- list(
  adj_model   = make_metab_de_payload(use_adjusted_pval = TRUE),
  adj_null    = make_metab_de_payload(use_adjusted_pval = TRUE,  paired = TRUE),
  raw_model   = make_metab_de_payload(use_adjusted_pval = FALSE),
  raw_null    = make_metab_de_payload(use_adjusted_pval = FALSE, paired = TRUE),
  # Current payloads: no de_rule recorded.
  raw_norule  = make_metab_de_payload(use_adjusted_pval = FALSE, record_rule = FALSE),
  adj_norule  = make_metab_de_payload(use_adjusted_pval = TRUE,  record_rule = FALSE)
)
check("[fixture] paired variants have de_model NULL",
      is.null(variants$adj_null$de_model) && is.null(variants$raw_null$de_model))
check("[fixture] unpaired variants have a limma fit",
      inherits(variants$adj_model$de_model, "MArrayLM"))

# ---- validation scenario: same 240 metabolites, adjusted vs raw rule ----
ds_adj <- variants$adj_model$de_stats
ds_raw <- variants$raw_model$de_stats
check("[scenario] 240 metabolites tested in B_vs_A in both modes",
      sum(!is.na(ds_adj$pvalue.B_vs_A)) == 240 && sum(!is.na(ds_raw$pvalue.B_vs_A)) == 240)
check("[scenario] adjusted mode: 0 significant", sum(ds_adj$pass.B_vs_A) == 0)
check("[scenario] raw mode: 25 pass raw p < 0.05 and |FC| >= 1.5",
      sum(ds_raw$pass.B_vs_A) == 25 &&
        sum(ds_raw$pvalue.B_vs_A < 0.05 & abs(ds_raw$log2FC.B_vs_A) >= log2(1.5)) == 25)
check("[scenario] same statistics in both modes (only pass differs)",
      identical(ds_adj$pvalue.B_vs_A, ds_raw$pvalue.B_vs_A) &&
        identical(ds_adj$padj.B_vs_A, ds_raw$padj.B_vs_A))

# ---- backend choice ----
for (nm in names(variants)) {
  check(sprintf("[source %s] pipeline backend, no message", nm),
        identical(metab_de_source(env_from(variants[[nm]]), "B_vs_A"),
                  list(backend = "pipeline", msg = NULL)))
}
legacy <- make_metab_de_payload(use_adjusted_pval = TRUE, legacy = TRUE)
check("[source legacy] payload without log2FC. -> previous limma path",
      identical(metab_de_source(env_from(legacy), "B_vs_A")$backend, "limma"))
check("[source] unknown contrast -> limma path (its own 'not found' message)",
      identical(metab_de_source(env_from(variants$adj_model), "X_vs_Y")$backend, "limma"))
bad <- variants$adj_model; bad$de_stats$pass.B_vs_A[1] <- 2
check("[source] pass outside 0/1 -> message, not drawn",
      grepl("pass.B_vs_A must be 0 or 1", metab_de_source(env_from(bad), "B_vs_A")$msg))
bad <- variants$adj_model; bad$de_stats$padj.B_vs_A[1] <- 1.5
check("[source] padj outside 0-1 -> message",
      grepl("outside 0-1", metab_de_source(env_from(bad), "B_vs_A")$msg))
bad <- variants$adj_model; bad$de_stats$pvalue.B_vs_A <- as.character(bad$de_stats$pvalue.B_vs_A)
check("[source] non-numeric column -> message",
      grepl("must be numeric", metab_de_source(env_from(bad), "B_vs_A")$msg))

# ---- volcano and MA: red points are exactly pass == 1 ----
for (nm in names(variants)) {
  p <- variants[[nm]]; env <- env_from(p); ds <- p$de_stats
  ax <- metab_ma_axis(env)
  for (ct in c("B_vs_A", "C_vs_A")) {
    vdf <- make_volcano_df_from_env(env, ct, backend = "pipeline", keep_p = TRUE)
    mdf <- make_ma_df_from_env(env, ct, backend = "pipeline", ma_axis = ax, keep_p = TRUE)
    want <- pass_ids(ds, ct)
    check(sprintf("[volcano %s %s] red = pass == 1 (%d)", nm, ct, length(want)),
          setequal(vdf$gene[vdf$sig_lab == "Significant"], want) && nrow(vdf) == 240)
    check(sprintf("[ma %s %s] red = pass == 1", nm, ct),
          setequal(mdf$gene[mdf$sig_lab == "Significant"], want))
    i <- match(vdf$gene, ds$feature_id)
    check(sprintf("[volcano %s %s] x = exact log2FC, y = -log10(raw p)", nm, ct),
          identical(vdf$log2FoldChange, ds[[paste0("log2FC.", ct)]][i]) &&
            isTRUE(all.equal(vdf$neglog10, -log10(ds[[paste0("pvalue.", ct)]][i]))))
    check(sprintf("[volcano %s %s] raw and adjusted p kept as reported", nm, ct),
          identical(vdf$pvalue, ds[[paste0("pvalue.", ct)]][i]) &&
            identical(vdf$padj, ds[[paste0("padj.", ct)]][i]))
    j <- match(mdf$gene, ds$feature_id)
    check(sprintf("[ma %s %s] x = AveExpr as stored (no 2^)", nm, ct),
          identical(mdf$baseMean, ds[[paste0("AveExpr.", ct)]][j]))
  }
}
# The old rule (padj cutoff) disagrees with the raw-p pipeline: the fix matters.
res_raw <- get_de_results_from_env(env_from(variants$raw_model), "B_vs_A", backend = "pipeline")
res_raw$pipeline_pass <- NULL
check("[volcano raw] the former padj cutoff rule would show 0, the pipeline calls 25",
      sum(make_volcano_df(res_raw, log2(1.5), 0.05)$signif) == 0 &&
        sum(make_volcano_df_from_env(env_from(variants$raw_model), "B_vs_A",
                                     backend = "pipeline")$sig_lab == "Significant") == 25)
check("[volcano raw, de_model NULL] same calls as with a de_model",
      identical(make_volcano_df_from_env(env_from(variants$raw_null), "B_vs_A", backend = "pipeline"),
                make_volcano_df_from_env(env_from(variants$raw_model), "B_vs_A", backend = "pipeline")))

# Untested metabolite (NA statistics, pass 0): not drawn, 'Not tested' in the table.
pu <- variants$raw_null
pu$de_stats[1, paste0(c("log2FC.", "AveExpr.", "pvalue.", "padj."), "B_vs_A")] <- NA
pu$de_stats$pass.B_vs_A[1] <- 0L
check("[untested] not drawn on the volcano",
      !"M001" %in% make_volcano_df_from_env(env_from(pu), "B_vs_A", backend = "pipeline")$gene)
check("[untested] 'Not tested' in the Explorer table",
      identical(get_protein_de_stats_for_table(pu$de_stats, pu$contrasts, "M001",
                                               with_pipeline_call = TRUE)$pipeline_call[1], "Not tested"))

# ---- plotly objects and hover ----
env <- env_from(variants$raw_null); ax <- metab_ma_axis(env)
vb <- plotly::plotly_build(plot_volcano_plotly_from_env(env, "B_vs_A", backend = "pipeline",
                                                         source_id = "metab_de_volcano", hover_p = TRUE))
cd <- unlist(lapply(vb$x$data, `[[`, "customdata"))
check("[hover volcano] raw and adjusted p-values in every point's hover",
      length(cd) == 240 && all(grepl("raw p-value: .*adjusted p-value \\(padj\\): ", cd)) &&
        all(grepl("%{customdata}", vb$x$data[[1]]$hovertemplate, fixed = TRUE)))
r1 <- variants$raw_null$de_stats[1, ]
check("[hover volcano] values as reported (3 significant digits), not swapped",
      any(cd == de_hover_p_lines(r1$pvalue.B_vs_A, r1$padj.B_vs_A)))
mb <- plotly::plotly_build(plot_ma_plotly_from_env(env, "B_vs_A", backend = "pipeline",
                                                    x_title = ax$x_title, x_type = "linear",
                                                    x_hover = ax$x_hover, ma_axis = ax, hover_p = TRUE))
check("[hover ma] raw and adjusted p-values in the hover; linear AveExpr axis",
      length(unlist(lapply(mb$x$data, `[[`, "customdata"))) == 240 &&
        identical(mb$x$layout$xaxis$type, "linear") &&
        identical(unlist(mb$x$layout$xaxis$title)[[1]], ax$x_title))
check("[hover] NA shown as NA", grepl("raw p-value: NA", de_hover_p_lines(NA, 0.5)))

# ---- MA axis rule (analysis_info$ave_expr_is_log2) ----
with_info <- function(f) { q <- variants$adj_model; q$analysis_info <- f(q$analysis_info); env_from(q) }
check("[ma axis] TRUE -> drawn, description kept",
      isTRUE(ax$valid) && grepl("log2\\(intensity", ax$description))
check("[ma axis] NA -> not drawn, says why",
      { a <- metab_ma_axis(with_info(function(i) { i$ave_expr_is_log2 <- NA; i }))
        !a$valid && grepl("not confirm", a$reason) })
check("[ma axis] NULL -> not drawn (not applicable)",
      { a <- metab_ma_axis(with_info(function(i) { i["ave_expr_is_log2"] <- list(NULL); i }))
        !a$valid && grepl("does not apply", a$reason) })
check("[ma axis] no analysis_info -> not drawn",
      !metab_ma_axis(with_info(function(i) NULL))$valid)
check("[ma axis] NA -> make_ma_df_from_env stops with the reason",
      fails(make_ma_df_from_env(with_info(function(i) { i$ave_expr_is_log2 <- NA; i }), "B_vs_A",
                                backend = "pipeline",
                                ma_axis = metab_ma_axis(with_info(function(i) { i$ave_expr_is_log2 <- NA; i })))))

# ---- significance rule: read, never inferred ----
r <- function(nm) metab_de_rule(env_from(variants[[nm]]))
check("[rule] adjusted recorded -> padj mode", identical(r("adj_model"), list(use_adjusted_p = TRUE, sig_mode0 = "padj")))
check("[rule] raw recorded -> pvalue mode", identical(r("raw_model"), list(use_adjusted_p = FALSE, sig_mode0 = "pvalue")))
check("[rule] not recorded (raw run) -> NA, padj mode: not inferred from the 25 calls",
      identical(r("raw_norule"), list(use_adjusted_p = NA, sig_mode0 = "padj")))
check("[rule] not recorded (adjusted run) -> the same answer as the raw run",
      identical(r("adj_norule"), r("raw_norule")))
rt <- function(nm) metab_de_rule_text(env_from(variants[[nm]]))
check("[rule text] raw", grepl("raw \\(nominal\\) p-value < 0.05 and absolute fold change >= 1.5", rt("raw_model")))
check("[rule text] adjusted", grepl("adjusted p-value \\(padj\\) < 0.05", rt("adj_model")))
check("[rule text] not recorded, says so",
      grepl("not recorded in this payload", rt("raw_norule")) && identical(rt("raw_norule"), rt("adj_norule")))

# ---- caption ----
cap <- function(p, ct = "B_vs_A") html(metab_de_caption_ui(env_from(p), ct))
check("[caption raw] 240 tested, 25 significant, raw rule, pipeline calls",
      grepl("240 metabolites tested in this contrast; 25 significant", cap(variants$raw_model)) &&
        grepl("raw (nominal) p-value", cap(variants$raw_model), fixed = TRUE) &&
        grepl("pass = 1", cap(variants$raw_model)))
check("[caption adjusted] 0 significant",
      grepl("240 metabolites tested in this contrast; 0 significant", cap(variants$adj_model)))
check("[caption] up + down = significant",
      { d <- variants$raw_model$de_stats; s <- d$pass.B_vs_A == 1
        grepl(sprintf("(%d up, %d down)", sum(s & d$linearFC.B_vs_A > 0), sum(s & d$linearFC.B_vs_A < 0)),
              cap(variants$raw_model), fixed = TRUE) })
check("[caption paired] test and pairing column", grepl("paired by Subject", cap(variants$raw_null)))
check("[caption] rule not recorded is stated", grepl("not recorded", cap(variants$raw_norule)))
check("[caption] AveExpr description shown", grepl("MA plot x axis", cap(variants$adj_model)))
check("[caption legacy] says the limma path and its padj rule",
      grepl("drawn from the limma model", cap(legacy)) && grepl("padj &lt;= 0.05", cap(legacy)))
check("[caption] invalid pipeline data -> the message", {
  b <- variants$adj_model; b$de_stats$pass.B_vs_A[1] <- 2; grepl("invalid", cap(b)) })

# ---- Explorer: default and reset cutoffs reproduce the pipeline's calls ----
for (nm in names(variants)) {
  p <- variants[[nm]]; rule <- metab_de_rule(env_from(p))
  for (ct in c("B_vs_A", "C_vs_A")) {
    tbl <- explorer_table(p, ct)
    dt <- render_de_stats_dt(tbl, sig_thr = p$padj_cutoff, fc_thr = p$fc_cutoff,
                             sig_default = p$padj_cutoff, fc_default = p$fc_cutoff,
                             sig_mode = rule$sig_mode0, pipeline_default = TRUE,
                             sig_mode_default = rule$sig_mode0)
    ref <- unname(call_flag[tbl$pipeline_call])
    check(sprintf("[explorer %s %s] default cutoffs highlight exactly the pass calls", nm, ct),
          identical(dt_flags(dt), ref) &&
            sum(ref != "none") == length(pass_ids(p$de_stats, ct)))
  }
}
p <- variants$raw_norule; tbl <- explorer_table(p, "B_vs_A")
moved <- render_de_stats_dt(tbl, sig_thr = 0.001, fc_thr = 1.5, sig_default = 0.05, fc_default = 1.5,
                            sig_mode = "pvalue", pipeline_default = TRUE, sig_mode_default = "padj")
check("[explorer] moved cutoffs are exploratory: the cutoff rule, not the calls",
      !identical(dt_flags(moved), unname(call_flag[tbl$pipeline_call])) &&
        identical(sum(dt_flags(moved) != "none"),
                  sum(tbl$pvalue < 0.001 & abs(tbl$linearFC) >= 1.5)))
moved2 <- render_de_stats_dt(tbl, sig_thr = 0.05, fc_thr = 1.5, sig_default = 0.05, fc_default = 1.5,
                             sig_mode = "padj", pipeline_default = FALSE)
check("[explorer] the padj cutoff rule alone shows 0 for this raw-p run (why defaults read pass)",
      all(dt_flags(moved2) == "none"))
check("[explorer] 'Pipeline call' column shown", "Pipeline call" %in% names(moved$x$data))

check("[at default] same test as render_de_stats_dt",
      de_cutoffs_at_default("padj", NULL, NA, "padj", 0.05, 1.5) &&
        de_cutoffs_at_default("padj", 0.05, 1.5, "padj", 0.05, 1.5) &&
        !de_cutoffs_at_default("pvalue", 0.05, 1.5, "padj", 0.05, 1.5) &&
        !de_cutoffs_at_default("padj", 0.01, 1.5, "padj", 0.05, 1.5) &&
        !de_cutoffs_at_default("padj", 0.05, 2, "padj", 0.05, 1.5))

# Reset button: sends the defaults; the status line distinguishes the two states.
run_reset <- function(p, sig_mode0) {
  sent <- new.env()
  # Stands in for the session update*Input() writes to; records each message.
  rec_session <- structure(
    list(sendInputMessage = function(inputId, message) assign(inputId, message, envir = sent)),
    class = "ShinySession")
  out <- NULL
  shiny::testServer(function(input, output, session) {
    wire_de_cutoffs_reset(rec_session, input, output, env_from(p),
                          id_reset = "rst", id_status = "st",
                          id_sig_mode = "mode", id_sig_cutoff = "sig", id_fc_cutoff = "fc",
                          sig_mode0 = sig_mode0, pipeline_calls = TRUE,
                          note = metab_de_rule_text(env_from(p)))
  }, {
    session$setInputs(mode = sig_mode0, sig = p$padj_cutoff, fc = p$fc_cutoff)
    s_default <- html(output$st$html)
    session$setInputs(mode = "pvalue", sig = 0.2, fc = 1.1)
    s_moved <- html(output$st$html)
    session$setInputs(rst = 1)
    out <<- list(default = s_default, moved = s_moved, sent = as.list(sent))
  })
  out
}
rr <- run_reset(variants$raw_norule, "padj")
check("[reset] status at defaults: the pipeline's calls", grepl("the pipeline's significance calls", rr$default))
check("[reset] status after moving: exploratory, not the pipeline's calls", grepl("exploratory cutoffs", rr$moved))
check("[reset] note: the rule is not recorded", grepl("not recorded in this payload", rr$default))
check("[reset] Reset sends mode, p cutoff and FC cutoff defaults",
      identical(rr$sent$mode$value, "padj") && identical(as.numeric(rr$sent$sig$value), 0.05) &&
        identical(as.numeric(rr$sent$fc$value), 1.5))
rr2 <- run_reset(variants$raw_model, "pvalue")
check("[reset raw rule] Reset sends the pvalue mode", identical(rr2$sent$mode$value, "pvalue"))
pnp <- variants$raw_model; pnp$de_stats <- pnp$de_stats[, !grepl("^pass\\.", names(pnp$de_stats))]
check("[reset] payload without pass flags: says the cutoffs are used",
      grepl("no pipeline significance calls", run_reset(pnp, "padj")$default))

# ---- legacy payload: previous behaviour ----
lenv <- env_from(legacy)
lv <- make_volcano_df_from_env(lenv, "B_vs_A", backend = "limma")
tt <- limma::topTable(legacy$de_model, coef = "B_vs_A", number = Inf, sort.by = "none")
check("[legacy] volcano from de_model with the previous cutoff rule",
      identical(lv$sig_lab == "Significant",
                (abs(tt$logFC) > legacy$log_fc_cutoff & tt$adj.P.Val <= legacy$padj_cutoff)[
                  match(lv$gene, rownames(tt))]))
check("[legacy] MA keeps the previous log axis",
      identical(plotly::plotly_build(plot_ma_plotly_from_env(lenv, "B_vs_A", backend = "limma",
                                                             hover_p = TRUE))$x$layout$xaxis$type, "log"))
check("[legacy] Explorer table: pass flags still give a Pipeline call column",
      "pipeline_call" %in% names(get_protein_de_stats_for_table(legacy$de_stats, legacy$contrasts,
                                                               "M001", with_pipeline_call = TRUE)))

# ---- regression: shared helpers keep their defaults (other omics) ----
# The default plots, built as before this change (a direct plot_ly() call,
# copied from the previous code): identical traces and layout.
old_volcano <- function(env, ct) {
  df <- make_volcano_df_from_env(env, ct, backend = "limma")
  plotly::plot_ly(data = df, x = ~log2FoldChange, y = ~neglog10, type = "scattergl",
                  mode = "markers", key = ~gene, text = df$gene, color = ~sig_lab,
                  colors = c("Not significant" = "black", "Significant" = "red"),
                  source = "de_volcano", marker = list(size = 6, opacity = 0.85),
                  selected = list(marker = list(opacity = 0.85)),
                  unselected = list(marker = list(opacity = 0.85)),
                  hovertemplate = paste("<b>%{text}</b><br>", "log2FC: %{x}<br>",
                                        "-log10(p): %{y}<extra></extra>")) %>%
    plotly::event_register("plotly_click") %>% plotly::event_register("plotly_selected") %>%
    plotly::layout(clickmode = "event", xaxis = list(title = "log2 fold change"),
                   yaxis = list(title = "-log10 p-value"))
}
old_ma <- function(env, ct) {
  df <- make_ma_df_from_env(env, ct, backend = "limma")
  plotly::plot_ly(data = df, x = ~baseMean, y = ~log2FoldChange, type = "scattergl",
                  mode = "markers", key = ~gene, text = ~gene, color = ~sig_lab,
                  colors = c("Not significant" = "gray70", "Significant" = "red"),
                  source = "de_ma", marker = list(size = 6, opacity = 0.9),
                  selected = list(marker = list(opacity = 0.9)),
                  unselected = list(marker = list(opacity = 0.9)),
                  hovertemplate = paste("<b>%{text}</b><br>", "baseMean: %{x}<br>",
                                        "log2FC: %{y}<extra></extra>")) %>%
    plotly::event_register("plotly_click") %>% plotly::event_register("plotly_selected") %>%
    plotly::layout(clickmode = "event",
                   xaxis = list(title = "mean of normalized counts (log10)", type = "log"),
                   yaxis = list(title = "log fold change"))
}
built <- function(pl) { b <- plotly::plotly_build(pl)$x; list(data = b$data, layout = b$layout) }
e_reg <- env_from(variants$adj_model)
check("[regression] volcano default: same traces and layout as the previous call",
      identical(built(plot_volcano_plotly_from_env(e_reg, "B_vs_A", backend = "limma")),
                built(old_volcano(e_reg, "B_vs_A"))))
check("[regression] MA default: same traces and layout as the previous call",
      identical(built(plot_ma_plotly_from_env(e_reg, "B_vs_A", backend = "limma")),
                built(old_ma(e_reg, "B_vs_A"))))
check("[regression] volcano df default columns unchanged",
      identical(names(make_volcano_df_from_env(env_from(variants$adj_model), "B_vs_A", backend = "limma")),
                c("gene", "log2FoldChange", "neglog10", "sig_lab")))
check("[regression] MA df default columns unchanged",
      identical(names(make_ma_df_from_env(env_from(variants$adj_model), "B_vs_A", backend = "limma")),
                c("gene", "baseMean", "log2FoldChange", "sig_lab")))
check("[regression] pipeline MA without ma_axis still uses lipid_ma_axis() (fails on metabolomics metadata)",
      fails(make_ma_df_from_env(env_from(variants$adj_model), "B_vs_A", backend = "pipeline")))
check("[regression] build_de_cutoffs_ui default: identical markup, no reset button",
      { u <- html(build_de_cutoffs_ui("m", "s", "f"))
        !grepl("Reset to pipeline cutoffs", u) && grepl("^<div style=\"display:flex", u) })
check("[regression] build_de_cutoffs_ui with reset: button and status slot",
      { u <- html(build_de_cutoffs_ui("m", "s", "f", reset_btn_id = "r", status_ui_id = "st"))
        grepl("Reset to pipeline cutoffs", u) && grepl("id=\"st\"", u) })
check("[regression] wire functions default to no reset",
      isFALSE(formals(wire_protein_explorer)$reset_cutoffs) &&
        isFALSE(formals(wire_multi_gene_explorer)$reset_cutoffs))

# ---- ui.R: the caption slot sits under the Metabolomics volcano plot ----
ui_lines <- readLines("ui.R", warn = FALSE)
i_volc <- grep('plotlyOutput("metab_volcano_plot"', ui_lines, fixed = TRUE)
i_cap  <- grep('uiOutput("metab_de_caption")', ui_lines, fixed = TRUE)
i_ma   <- grep('plotlyOutput("metab_ma_plot"', ui_lines, fixed = TRUE)
check("[ui] one caption slot, between the volcano and the MA plot",
      length(i_cap) == 1L && i_volc < i_cap && i_cap < i_ma)

# ---- App: real global.R / ui.R / server.R with a metabolomics payload ----
# Same loader as tests/test_metab_qc_views.R (bcrypt serves only the
# authentication gate, which is not exercised).
APP_FILES <- c("global.R", "ui.R", "server.R", "functions_shiny.R")
load_app <- function(payloads) {
  d <- tempfile("app_"); dir.create(file.path(d, "data"), recursive = TRUE)
  file.copy(APP_FILES, d)
  file.copy("www", d, recursive = TRUE)
  file.copy("data/home_info.example.txt", file.path(d, "data", "home_info.txt"))
  for (nm in names(payloads))
    saveRDS(payloads[[nm]], file.path(d, "data", sprintf("shiny_payload_%s.rds", nm)))
  old <- setwd(d); on.exit(setwd(old))
  g <- new.env(parent = globalenv())
  ex <- parse("global.R", keep.source = FALSE)
  if (!requireNamespace("bcrypt", quietly = TRUE))
    ex <- ex[!vapply(ex, function(x) identical(x, quote(library(bcrypt))), logical(1))]
  warns <- character(0)
  withCallingHandlers(for (x in ex) eval(x, g),
    message = function(m) invokeRestart("muffleMessage"),
    warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") })
  u <- new.env(parent = g); sys.source("ui.R", envir = u)
  s <- new.env(parent = g); sys.source("server.R", envir = s)
  list(dir = d, g = g, html = as.character(htmltools::renderTags(u$ui)$html),
       app_server = s$app_server, warns = warns)
}
startup_warnings <- function(a)
  grep("Data & Files manifest not found|Matching_genes_proteins.txt not found",
       a$warns, invert = TRUE, value = TRUE)
run_server <- function(a, expr) {
  res <- NULL
  old <- setwd(a$dir); on.exit(setwd(old))
  shiny::testServer(a$app_server, { res <<- eval(expr) })
  res
}
out_state <- function(x) tryCatch({ force(x); "ok" }, error = function(e)
  if (inherits(e, c("shiny.silent.error", "validation"))) paste("msg:", conditionMessage(e))
  else conditionMessage(e))
red_ids <- function(json) {
  tr <- jsonlite::fromJSON(json, simplifyVector = FALSE)$x$data
  unlist(lapply(tr, function(t) if (identical(t$name, "Significant")) unlist(t$key)))
}
# The app needs the expression keys too (global.R, Explorers).
app_payload <- function(p) {
  p$expr_raw <- p$expr_norm
  p$expr_long <- data.frame(feature_id = rep(rownames(p$expr_norm), ncol(p$expr_norm)),
                            sample_id = rep(colnames(p$expr_norm), each = nrow(p$expr_norm)),
                            value = as.vector(p$expr_norm), stringsAsFactors = FALSE)
  p$color <- "Group"
  p
}
app_cases <- list(raw_null_norule = make_metab_de_payload(FALSE, record_rule = FALSE, paired = TRUE),
                  raw_model       = make_metab_de_payload(FALSE),
                  adj_model       = make_metab_de_payload(TRUE),
                  legacy          = legacy)
for (nm in names(app_cases)) {
  p <- app_payload(app_cases[[nm]])
  a <- load_app(list(metabolomics = p))
  check(sprintf("[app %s] starts without new warnings", nm), length(startup_warnings(a)) == 0)
  check(sprintf("[app %s] UI has the caption slot", nm), grepl('id="metab_de_caption"', a$html, fixed = TRUE))
  res <- run_server(a, quote({
    session$setInputs(metab_de_contrast = "B_vs_A")
    v <- out_state(output$metab_volcano_plot); m <- out_state(output$metab_ma_plot)
    list(v = v, m = m,
         v_red = if (v == "ok") red_ids(output$metab_volcano_plot),
         m_red = if (m == "ok") red_ids(output$metab_ma_plot),
         cap = paste(as.character(output$metab_de_caption$html), collapse = ""),
         st1 = paste(as.character(output$metab_explorer_cutoffs_status$html), collapse = ""),
         st2 = paste(as.character(output$mme_de_cutoffs_status$html), collapse = ""),
         cut1 = paste(as.character(output$metab_explorer_cutoffs_ui$html), collapse = ""),
         cut2 = paste(as.character(output$mme_de_cutoffs_ui$html), collapse = ""))
  }))
  want <- pass_ids(p$de_stats, "B_vs_A")
  if (nm == "legacy") {
    check("[app legacy] volcano and MA drawn from de_model, caption says so",
          res$v == "ok" && res$m == "ok" && grepl("limma model", res$cap))
  } else {
    check(sprintf("[app %s] volcano and MA red points = pass == 1 (%d)", nm, length(want)),
          res$v == "ok" && res$m == "ok" && setequal(res$v_red, want) && setequal(res$m_red, want))
  }
  check(sprintf("[app %s] both Explorers render the reset button and status", nm),
        grepl("Reset to pipeline cutoffs", res$cut1) && grepl("Reset to pipeline cutoffs", res$cut2) &&
          grepl("significance calls", res$st1) && grepl("significance calls", res$st2))
  sel <- if (identical(metab_de_rule(env_from(p))$sig_mode0, "pvalue")) "pvalue" else "padj"
  check(sprintf("[app %s] Explorer default mode follows the recorded rule (%s)", nm, sel),
        grepl(sprintf('<option value="%s" selected>', sel), res$cut1, fixed = TRUE))
}
check("[app paired, rule not recorded] caption says the rule is not recorded",
      { p <- app_payload(app_cases$raw_null_norule); a <- load_app(list(metabolomics = p))
        grepl("not recorded", run_server(a, quote({
          session$setInputs(metab_de_contrast = "B_vs_A")
          paste(as.character(output$metab_de_caption$html), collapse = "") }))) })

if (length(failed) > 0) {
  stop(length(failed), " check(s) failed: ", paste(failed, collapse = "; "), call. = FALSE)
}
cat("All checks passed.\n")

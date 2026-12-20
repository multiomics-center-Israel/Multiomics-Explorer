# Focused tests for the before/after batch-correction tabs of the Data
# structure sub-tab (optional payload block batch_qc), RNA-seq and Proteomics.
# Both canonical layouts of the payload contract are covered, chosen by
# batch_qc$qc_keys_corrected (never by omics type):
#   FALSE / absent: canonical keys uncorrected, other side in batch_qc$corrected;
#   TRUE:           canonical keys corrected, other side in batch_qc$uncorrected.
# Synthetic data only. Run from the repository root:
#   Rscript tests/test_batch_corrected_qc.R
source("functions_shiny.R")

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

# ---- synthetic payload with a real, sample-specific batch effect ----
# Two conditions crossed with two batches. The batch effect is a per-feature
# shift applied to the samples of batch b2 only, so it changes sample
# distances and PCA scores (a constant shift of every value would not).
samples <- paste0("S", 1:8)
condition <- rep(c("A", "B"), each = 4)
batch <- rep(c("b1", "b2"), 4)
set.seed(1)
n_feat <- 30
bio <- matrix(rnorm(n_feat * 8, sd = 0.5), nrow = n_feat,
              dimnames = list(paste0("f", seq_len(n_feat)), samples))
bio[1:8, condition == "B"] <- bio[1:8, condition == "B"] + 2
batch_shift <- rnorm(n_feat, sd = 3)
expr_unc <- bio + outer(batch_shift, as.numeric(batch == "b2"))  # uncorrected
expr_cor <- bio                                                  # batch-corrected
sample_meta <- data.frame(SampleID = samples, Condition = condition, Batch = batch,
                          row.names = samples, stringsAsFactors = FALSE)
pca_unc <- stats::prcomp(t(expr_unc))
pca_cor <- stats::prcomp(t(expr_cor))
p3d <- function(tag) plotly::layout(
  plotly::plot_ly(x = 1:3, y = 1:3, z = 1:3, type = "scatter3d", mode = "markers"),
  title = tag)
p3d_unc <- p3d("MARK-3D-UNCORRECTED")
p3d_cor <- p3d("MARK-3D-CORRECTED")

dist_of <- function(m) as.matrix(stats::dist(t(m)))
check("[fixture] the batch effect changes sample distances",
      max(abs(dist_of(expr_unc) - dist_of(expr_cor))) > 1)
check("[fixture] the batch effect changes PCA scores (up to sign)",
      max(abs(abs(pca_unc$x[, 1]) - abs(pca_cor$x[, 1]))) > 0.5)
check("[fixture] uncorrected PC1 separates the batches",
      abs(stats::cor(pca_unc$x[, 1], as.numeric(batch == "b2"))) > 0.9)

# Payload layouts. `bq_false`: canonical uncorrected (RNA-seq default and
# older blocks). `bq_true`: canonical corrected (proteomics, RNA-seq ADR 0013).
bq_false <- list(method = "limma", batch_cols = "Batch", group_col = "Condition",
                 qc_keys_corrected = FALSE,
                 corrected = list(pca_object = pca_cor, pca_3d = p3d_cor, expr_norm = expr_cor))
bq_true <- list(method = "combat", batch_cols = "Batch", group_col = NA_character_,
                qc_keys_corrected = TRUE,
                uncorrected = list(pca_object = pca_unc, pca_3d = p3d_unc, expr_norm = expr_unc),
                corrected = list(pca_object = NULL, pca_3d = NULL, expr_norm = NULL))
payload_for <- function(bq, set_batch_qc = TRUE) {
  canon_cor <- is.list(bq) && isTRUE(bq$qc_keys_corrected)
  p <- list(
    sample_meta = sample_meta,
    expr_raw    = expr_unc,
    expr_norm   = if (canon_cor) expr_cor else expr_unc,
    expr_long   = data.frame(feature_id = rep(rownames(expr_unc), 8),
                             sample_id = rep(samples, each = n_feat),
                             value = as.vector(expr_unc), stringsAsFactors = FALSE),
    pca_object  = if (canon_cor) pca_cor else pca_unc,
    pca_3d      = if (canon_cor) p3d_cor else p3d_unc,
    color       = "Condition"
  )
  if (set_batch_qc) p["batch_qc"] <- list(bq)
  p
}
make_env <- function(batch_qc, set_batch_qc = TRUE) {
  env <- new.env(parent = emptyenv())
  list2env(payload_for(batch_qc, set_batch_qc), envir = env)
  env
}
drop_entry <- function(bq, side, name) { bq[[side]][name] <- list(NULL); bq }

# ---- get_batch_corrected_obj: unchanged, each entry on its own ----
env_none  <- make_env(NULL, set_batch_qc = FALSE)   # payload without the key
env_null  <- make_env(NULL)                         # no correction ran
env_old   <- make_env(list(method = "limma", batch_cols = "Batch"))  # before `corrected`
env_full  <- make_env(drop_entry(bq_false, "corrected", "pca_3d"))
env_true  <- make_env(bq_true)

for (nm in c("pca_object", "pca_3d", "expr_norm")) {
  check(sprintf("[avail] %s: no batch_qc key -> NULL", nm),
        is.null(get_batch_corrected_obj(env_none, nm)))
  check(sprintf("[avail] %s: batch_qc NULL -> NULL", nm),
        is.null(get_batch_corrected_obj(env_null, nm)))
  check(sprintf("[avail] %s: batch_qc without corrected -> NULL", nm),
        is.null(get_batch_corrected_obj(env_old, nm)))
}
check("[avail] present entries are returned",
      identical(get_batch_corrected_obj(env_full, "pca_object"), pca_cor) &&
        identical(get_batch_corrected_obj(env_full, "expr_norm"), expr_cor))
check("[avail] a missing entry does not hide the others",
      is.null(get_batch_corrected_obj(env_full, "pca_3d")))

# ---- layout flag and counterpart: by qc_keys_corrected, never a fallback ----
env_noflag <- make_env(bq_false[setdiff(names(bq_false), "qc_keys_corrected")])
env_false  <- make_env(bq_false)
check("[layout] canonical corrected only when the flag is TRUE",
      batch_qc_canonical_corrected(env_true) && !batch_qc_canonical_corrected(env_false) &&
        !batch_qc_canonical_corrected(env_noflag) && !batch_qc_canonical_corrected(env_none) &&
        !batch_qc_canonical_corrected(env_null) && !batch_qc_canonical_corrected(env_old))
check("[layout] non-logical flag values are not TRUE",
      !batch_qc_canonical_corrected(make_env(c(bq_true[-4], list(qc_keys_corrected = "TRUE")))) &&
        !batch_qc_canonical_corrected(make_env(c(bq_true[-4], list(qc_keys_corrected = NA)))))
for (nm in c("pca_object", "pca_3d", "expr_norm")) {
  exp_cor <- list(pca_object = pca_cor, pca_3d = p3d_cor, expr_norm = expr_cor)[[nm]]
  exp_unc <- list(pca_object = pca_unc, pca_3d = p3d_unc, expr_norm = expr_unc)[[nm]]
  check(sprintf("[counterpart] %s: flag FALSE -> batch_qc$corrected", nm),
        identical(get_batch_qc_counterpart(env_false, nm), exp_cor))
  check(sprintf("[counterpart] %s: flag absent -> batch_qc$corrected", nm),
        identical(get_batch_qc_counterpart(env_noflag, nm), exp_cor))
  check(sprintf("[counterpart] %s: flag TRUE -> batch_qc$uncorrected", nm),
        identical(get_batch_qc_counterpart(env_true, nm), exp_unc))
  check(sprintf("[counterpart] %s: no batch_qc / NULL / older block -> NULL", nm),
        is.null(get_batch_qc_counterpart(env_none, nm)) &&
          is.null(get_batch_qc_counterpart(env_null, nm)) &&
          is.null(get_batch_qc_counterpart(env_old, nm)))
  # Flag TRUE with only the (wrong) corrected side filled: never used.
  bad <- bq_true; bad$uncorrected <- NULL
  bad$corrected <- list(pca_object = pca_cor, pca_3d = p3d_cor, expr_norm = expr_cor)
  check(sprintf("[counterpart] %s: flag TRUE without uncorrected -> NULL, no fallback", nm),
        is.null(get_batch_qc_counterpart(make_env(bad), nm)))
  check(sprintf("[counterpart] %s: missing entry -> NULL, the others still returned", nm),
        is.null(get_batch_qc_counterpart(make_env(drop_entry(bq_true, "uncorrected", nm)), nm)) &&
          all(vapply(setdiff(c("pca_object", "pca_3d", "expr_norm"), nm), function(o)
            !is.null(get_batch_qc_counterpart(make_env(drop_entry(bq_true, "uncorrected", nm)), o)),
            logical(1))))
}

# ---- tab placement in rendered HTML ----
html_of <- function(x) as.character(htmltools::renderTags(x)$html)
# Innermost tab pane enclosing the first occurrence of `pattern`: its
# data-value, and whether it is the active (default) pane. "<none>" outside
# any pane.
pane_starts <- function(html) {
  m <- gregexpr("<div class=\"tab-pane[^\"]*\"[^>]*>", html)[[1]]
  if (m[1] < 0) return(data.frame(pos = integer(0), value = character(0), active = logical(0)))
  tags <- regmatches(html, list(m))[[1]]
  data.frame(pos = as.integer(m),
             value = sub(".*data-value=\"([^\"]*)\".*", "\\1", tags),
             active = grepl("\\bactive\\b", sub(".*class=\"([^\"]*)\".*", "\\1", tags)),
             stringsAsFactors = FALSE)
}
pane_of <- function(html, pattern) {
  at <- regexpr(pattern, html, fixed = TRUE)[1]
  if (at < 0) return(NA_character_)
  # Walk the <div> openings and closings before `at`, keeping the stack of
  # open divs, so a pane that has already closed is not taken as enclosing.
  opens  <- gregexpr("<div\\b[^>]*>", html)[[1]]
  closes <- gregexpr("</div>", html, fixed = TRUE)[[1]]
  ev <- rbind(
    if (opens[1] > 0) data.frame(pos = as.integer(opens), open = TRUE,
                                 tag = regmatches(html, list(opens))[[1]]),
    if (closes[1] > 0) data.frame(pos = as.integer(closes), open = FALSE, tag = ""))
  ev <- ev[ev$pos < at, , drop = FALSE]
  ev <- ev[order(ev$pos), , drop = FALSE]
  stack <- character(0)
  for (i in seq_len(nrow(ev))) {
    if (ev$open[i]) stack <- c(stack, ev$tag[i]) else stack <- utils::head(stack, -1)
  }
  panes <- stack[grepl("class=\"tab-pane", stack, fixed = TRUE)]
  if (length(panes) == 0) return("<none>")
  sub(".*data-value=\"([^\"]*)\".*", "\\1", panes[length(panes)])
}
active_pane_is <- function(html, value) {
  ps <- pane_starts(html)
  any(ps$value == value & ps$active) && !any(ps$value == "Batch-corrected" & ps$active)
}
NOTE_TXT <- "fitted separately from the uncorrected one"
canon <- shiny::div(id = "CANON")
other <- shiny::div(id = "OTHER")
ui_for <- function(env, name, note = BATCH_CORRECTED_PCA_NOTE)
  html_of(batch_qc_tabs_ui(env, name, canonical = canon, counterpart = other,
                           note = note, label_id = "LBL"))

for (nm in c("pca_object", "pca_3d", "expr_norm")) {
  h <- ui_for(env_false, nm)
  check(sprintf("[ui] %s flag FALSE: canonical under Uncorrected, other side under Batch-corrected", nm),
        identical(pane_of(h, "id=\"CANON\""), "Uncorrected") &&
          identical(pane_of(h, "id=\"OTHER\""), "Batch-corrected"))
  check(sprintf("[ui] %s flag FALSE: Uncorrected is the default tab; note and label under Batch-corrected", nm),
        active_pane_is(h, "Uncorrected") && identical(pane_of(h, NOTE_TXT), "Batch-corrected") &&
          identical(pane_of(h, "id=\"LBL\""), "Batch-corrected"))
  h <- ui_for(env_true, nm)
  check(sprintf("[ui] %s flag TRUE: other side under Uncorrected, canonical under Batch-corrected", nm),
        identical(pane_of(h, "id=\"OTHER\""), "Uncorrected") &&
          identical(pane_of(h, "id=\"CANON\""), "Batch-corrected"))
  check(sprintf("[ui] %s flag TRUE: Uncorrected is the default tab; note and label under Batch-corrected", nm),
        active_pane_is(h, "Uncorrected") && identical(pane_of(h, NOTE_TXT), "Batch-corrected") &&
          identical(pane_of(h, "id=\"LBL\""), "Batch-corrected"))
  h <- ui_for(env_noflag, nm)
  check(sprintf("[ui] %s flag absent: read as FALSE", nm),
        identical(pane_of(h, "id=\"CANON\""), "Uncorrected") &&
          identical(pane_of(h, "id=\"OTHER\""), "Batch-corrected"))
  # Missing counterpart: the canonical view alone, no tabs, no other output.
  for (lay in list(list("FALSE", bq_false, "corrected"), list("TRUE", bq_true, "uncorrected"))) {
    h <- ui_for(make_env(drop_entry(lay[[2]], lay[[3]], nm)), nm)
    check(sprintf("[ui] %s flag %s, counterpart missing: canonical alone, no tabs", nm, lay[[1]]),
          grepl("id=\"CANON\"", h, fixed = TRUE) && !grepl("id=\"OTHER\"", h, fixed = TRUE) &&
            nrow(pane_starts(h)) == 0 && !grepl("Uncorrected", h, fixed = TRUE))
  }
}
h <- ui_for(make_env(drop_entry(bq_true, "uncorrected", "pca_3d")), "pca_3d")
check("[ui] flag TRUE, counterpart missing: canonical labelled as batch-corrected, with the label",
      grepl("Computed on batch-corrected values.", h, fixed = TRUE) &&
        grepl("id=\"LBL\"", h, fixed = TRUE) && !grepl(NOTE_TXT, h, fixed = TRUE))
h <- ui_for(make_env(drop_entry(bq_false, "corrected", "pca_3d")), "pca_3d")
check("[ui] flag FALSE, counterpart missing: canonical exactly as before (no label, no text)",
      identical(h, html_of(canon)))
# Canonical and counterpart both absent (e.g. a 3D PCA skipped upstream for
# both sides): canonical view as before, no tabs, no batch-corrected text.
for (lay in list(list("FALSE", bq_false, "corrected"), list("TRUE", bq_true, "uncorrected"))) {
  e <- make_env(drop_entry(lay[[2]], lay[[3]], "pca_3d"))
  assign("pca_3d", NULL, envir = e)
  check(sprintf("[ui] pca_3d flag %s, canonical and counterpart NULL: canonical exactly as before", lay[[1]]),
        identical(ui_for(e, "pca_3d"), html_of(canon)))
}
for (e in list(env_none, env_null, env_old)) {
  check("[ui] no batch_qc / NULL / older block: canonical exactly as before",
        identical(ui_for(e, "pca_object"), html_of(canon)))
}
check("[ui] no PCA note unless given",
      !grepl(NOTE_TXT, ui_for(env_true, "expr_norm", note = NULL), fixed = TRUE))

# ---- batch_corrected_tabs_ui: unchanged ----
unc <- shiny::div("uncorrected-content")
check("[ui] batch_corrected_tabs_ui unavailable -> the uncorrected content, unchanged",
      identical(batch_corrected_tabs_ui(unc, shiny::div("c"), available = FALSE), unc))
tabs_html <- as.character(batch_corrected_tabs_ui(unc, shiny::div("corrected-content"),
                                                  available = TRUE, note = "PCA note",
                                                  label_id = "lbl"))
check("[ui] batch_corrected_tabs_ui available -> both tabs",
      grepl("Uncorrected", tabs_html, fixed = TRUE) &&
        grepl("Batch-corrected", tabs_html, fixed = TRUE) &&
        grepl("corrected-content", tabs_html, fixed = TRUE))
check("[ui] batch_corrected_tabs_ui note and label placeholder in the corrected tab",
      identical(pane_of(tabs_html, "PCA note"), "Batch-corrected") &&
        identical(pane_of(tabs_html, "id=\"lbl\""), "Batch-corrected"))

# ---- batch_correction_label: from payload metadata ----
check("[label] one batch column, then method",
      identical(batch_correction_label(env_false), "Batch column: Batch; correction method: limma"))
env_two <- make_env(list(method = "combat", batch_cols = c("Batch", "Lane")))
check("[label] several batch columns, then method",
      identical(batch_correction_label(env_two),
                "Batch columns: Batch, Lane; correction method: combat"))
check("[label] method only -> starts with a capital",
      identical(batch_correction_label(make_env(list(method = "limma"))),
                "Correction method: limma"))
check("[label] nothing recorded -> NULL",
      is.null(batch_correction_label(env_none)) && is.null(batch_correction_label(env_null)))
check("[label] proteomics-style block (group_col NA) -> batch column and method",
      identical(batch_correction_label(env_true), "Batch column: Batch; correction method: combat"))

# ---- plotted values ----
# PCA scores per sample, from plotly traces (lists or vectors): a matrix with
# rows = sample names (read from the hover text), columns x, y.
scores_from_traces <- function(traces) {
  rows <- lapply(traces, function(tr) {
    s <- sub("^Sample: ([^<]+).*$", "\\1", unlist(tr$text))
    cbind(x = as.numeric(unlist(tr$x)), y = as.numeric(unlist(tr$y)))[, , drop = FALSE] |>
      `rownames<-`(s)
  })
  do.call(rbind, rows)
}
built_traces <- function(p) plotly::plotly_build(p)$x$data
same_scores <- function(got, pr, pcs) {
  exp <- pr$x[, paste0("PC", pcs)]
  identical(sort(rownames(got)), sort(rownames(exp))) &&
    max(abs(got[rownames(exp), , drop = FALSE] - exp)) < 1e-8
}
# Heatmap: labels and distances as drawn, compared with dist() of `m`.
heat_from_trace <- function(tr) {
  lab <- unlist(tr$x)
  z <- tr$z
  z <- if (is.list(z)) do.call(rbind, lapply(z, function(r) as.numeric(unlist(r)))) else z
  dimnames(z) <- list(lab, lab)
  z
}
same_dist <- function(z, m) {
  exp <- dist_of(m)
  setequal(rownames(z), colnames(m)) && max(abs(z - exp[rownames(z), colnames(z)])) < 1e-8
}

for (pcs in list(c(1, 2), c(1, 3))) {
  tag <- paste0("PC", pcs[1], "/PC", pcs[2])
  check(sprintf("[pca] %s default call draws env$pca_object (scores match)", tag),
        same_scores(scores_from_traces(built_traces(make_pca_plotly(env_true, pcs[1], pcs[2]))),
                    pca_cor, pcs))
  check(sprintf("[pca] %s counterpart (flag TRUE) draws the uncorrected scores", tag),
        same_scores(scores_from_traces(built_traces(make_pca_plotly(
          env_true, pcs[1], pcs[2], pca = get_batch_qc_counterpart(env_true, "pca_object")))),
          pca_unc, pcs))
  check(sprintf("[pca] %s counterpart (flag FALSE) draws the corrected scores", tag),
        same_scores(scores_from_traces(built_traces(make_pca_plotly(
          env_false, pcs[1], pcs[2], pca = get_batch_qc_counterpart(env_false, "pca_object")))),
          pca_cor, pcs))
}
pca_swapped <- pca_cor
pca_swapped$x <- pca_swapped$x[rev(samples), ]
check("[pca] supplied PCA with other sample order -> validation message",
      fails(make_pca_plotly(env_false, 1, 2, pca = pca_swapped)))
check("[pca] supplied object that is not a prcomp -> validation message",
      fails(make_pca_plotly(env_false, 1, 2, pca = list(x = pca_cor$x))))
check("[dist] default call draws env$expr_norm (distances match)",
      same_dist(heat_from_trace(built_traces(make_sample_corr_plotly(env_true))[[1]]), expr_cor))
check("[dist] counterpart (flag TRUE) draws uncorrected distances",
      same_dist(heat_from_trace(built_traces(make_sample_corr_plotly(
        env_true, expr = get_batch_qc_counterpart(env_true, "expr_norm")))[[1]]), expr_unc))
check("[dist] counterpart (flag FALSE) draws corrected distances",
      same_dist(heat_from_trace(built_traces(make_sample_corr_plotly(
        env_false, expr = get_batch_qc_counterpart(env_false, "expr_norm")))[[1]]), expr_cor))
check("[dist] supplied matrix with permuted samples: labels keep their own distances",
      same_dist(heat_from_trace(built_traces(make_sample_corr_plotly(
        env_true, expr = expr_unc[, rev(samples)]))[[1]]), expr_unc))
check("[dist] supplied matrix with other samples -> validation message",
      fails(make_sample_corr_plotly(env_true, expr = expr_unc[, -1])) &&
        fails(make_sample_corr_plotly(env_true, expr = `colnames<-`(expr_unc, paste0("X", 1:8)))))
check("[dist] supplied non-matrix -> validation message",
      fails(make_sample_corr_plotly(env_true, expr = as.data.frame(expr_unc))))

# ==== the app as Shiny starts it: global.R, ui.R, server.R ====
# Each case runs in a fresh copy of the application with its own data/ folder.
APP_FILES <- c("global.R", "ui.R", "server.R", "functions_shiny.R")
load_app <- function(payloads = list()) {
  d <- tempfile("app_"); dir.create(file.path(d, "data"), recursive = TRUE)
  file.copy(APP_FILES, d)
  file.copy("www", d, recursive = TRUE)
  file.copy("data/home_info.example.txt", file.path(d, "data", "home_info.txt"))
  for (nm in names(payloads))
    saveRDS(payloads[[nm]], file.path(d, "data", sprintf("shiny_payload_%s.rds", nm)))
  old <- setwd(d); on.exit(setwd(old))
  g <- new.env(parent = globalenv())
  ex <- parse("global.R", keep.source = FALSE)
  # bcrypt is used only by the authentication gate (server()), not exercised here.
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
# Startup warnings, without those for the optional inputs these scratch app
# folders do not have (Data & Files manifest, gene-protein matching table).
startup_warnings <- function(a)
  grep("Data & Files manifest not found|Matching_genes_proteins.txt not found",
       a$warns, invert = TRUE, value = TRUE)
out_state <- function(x) tryCatch({ force(x); "ok" }, error = function(e)
  if (inherits(e, c("shiny.silent.error", "validation"))) "msg" else conditionMessage(e))
run_server <- function(a, expr) {
  res <- NULL
  srv <- a$app_server
  old <- setwd(a$dir); on.exit(setwd(old))
  shiny::testServer(srv, { res <<- eval(expr) })
  res
}
json_traces <- function(json) jsonlite::fromJSON(json, simplifyVector = FALSE)$x$data

# Output IDs of each omics tab: canonical, counterpart, correction labels.
IDS <- list(
  rnaseq = list(
    sec = list(
      pca_3d     = c(canon = "pca_3d_ui", other = "pca_3d_bc_ui", label = "pca_3d_bc_label"),
      pca_object = c(canon = "pca_pc1_pc2_plot", canon2 = "pca_pc1_pc3_plot",
                     other = "pca_pc1_pc2_bc_plot", other2 = "pca_pc1_pc3_bc_plot",
                     label = "pca_2d_bc_label"),
      expr_norm  = c(canon = "sample_corr_heatmap", other = "sample_corr_bc_heatmap",
                     label = "sample_dist_bc_label"))),
  proteomics = list(
    sec = list(
      pca_3d     = c(canon = "prot_pca_3d_ui", other = "prot_pca_3d_cp_ui",
                     label = "prot_pca_3d_bc_label"),
      pca_object = c(canon = "prot_pca_pc1_pc2_plot", canon2 = "prot_pca_pc1_pc3_plot",
                     other = "prot_pca_pc1_pc2_cp_plot", other2 = "prot_pca_pc1_pc3_cp_plot",
                     label = "prot_pca_2d_bc_label"),
      expr_norm  = c(canon = "prot_sample_corr_heatmap", other = "prot_sample_corr_cp_heatmap",
                     label = "prot_sample_dist_bc_label"))))
idq <- function(id) sprintf("id=\"%s\"", id)

# Both omics in one app; each layout on each omics.
for (lay in list(list(name = "FALSE", bq = bq_false), list(name = "TRUE", bq = bq_true))) {
  for (om in c("rnaseq", "proteomics")) {
    other_om <- setdiff(c("rnaseq", "proteomics"), om)
    a <- load_app(setNames(list(payload_for(lay$bq), payload_for(NULL, set_batch_qc = FALSE)),
                           c(om, other_om)))
    tag <- sprintf("[app %s flag %s]", om, lay$name)
    check(sprintf("%s startup without warnings", tag), length(startup_warnings(a)) == 0)
    canon_pane <- if (lay$name == "TRUE") "Batch-corrected" else "Uncorrected"
    other_pane <- if (lay$name == "TRUE") "Uncorrected" else "Batch-corrected"
    for (sec in names(IDS[[om]]$sec)) {
      ids <- IDS[[om]]$sec[[sec]]
      check(sprintf("%s %s: canonical in %s, other side in %s, label under Batch-corrected",
                    tag, sec, canon_pane, other_pane),
            identical(pane_of(a$html, idq(ids[["canon"]])), canon_pane) &&
              identical(pane_of(a$html, idq(ids[["other"]])), other_pane) &&
              identical(pane_of(a$html, idq(ids[["label"]])), "Batch-corrected") &&
              (!"canon2" %in% names(ids) ||
                 (identical(pane_of(a$html, idq(ids[["canon2"]])), canon_pane) &&
                    identical(pane_of(a$html, idq(ids[["other2"]])), other_pane))))
    }
    # The other omics (no batch_qc) keeps its views without tabs.
    o_ids <- unlist(lapply(IDS[[other_om]]$sec, function(x) x[c("canon", "other")]))
    check(sprintf("%s %s without batch_qc: canonical views only, outside comparison tabs", tag, other_om),
          all(vapply(o_ids[grepl("canon", names(o_ids))], function(i)
            identical(pane_of(a$html, idq(i)), "Data structure"), logical(1))) &&
            !any(vapply(o_ids[grepl("other", names(o_ids))], function(i)
              grepl(idq(i), a$html, fixed = TRUE), logical(1))))
    # Server: the plotted values of each side.
    canon_pca <- if (lay$name == "TRUE") pca_cor else pca_unc
    other_pca <- if (lay$name == "TRUE") pca_unc else pca_cor
    canon_m   <- if (lay$name == "TRUE") expr_cor else expr_unc
    other_m   <- if (lay$name == "TRUE") expr_unc else expr_cor
    canon_3d  <- if (lay$name == "TRUE") "MARK-3D-CORRECTED" else "MARK-3D-UNCORRECTED"
    other_3d  <- if (lay$name == "TRUE") "MARK-3D-UNCORRECTED" else "MARK-3D-CORRECTED"
    ids <- IDS[[om]]$sec
    r <- tryCatch(run_server(a, quote({
      g <- function(id) output[[id]]
      list(
        c12 = scores_from_traces(json_traces(g(ids$pca_object[["canon"]]))),
        c13 = scores_from_traces(json_traces(g(ids$pca_object[["canon2"]]))),
        o12 = scores_from_traces(json_traces(g(ids$pca_object[["other"]]))),
        o13 = scores_from_traces(json_traces(g(ids$pca_object[["other2"]]))),
        ch  = heat_from_trace(json_traces(g(ids$expr_norm[["canon"]]))[[1]]),
        oh  = heat_from_trace(json_traces(g(ids$expr_norm[["other"]]))[[1]]),
        c3d = g(ids$pca_3d[["canon"]]), o3d = g(ids$pca_3d[["other"]]),
        lab = vapply(c(ids$pca_3d[["label"]], ids$pca_object[["label"]], ids$expr_norm[["label"]]),
                     function(i) as.character(g(i)$html), character(1)))
    })), error = function(e) { message("    server error: ", conditionMessage(e)); NULL })
    check(sprintf("%s server: canonical PCA scores (PC1/2, PC1/3) are the canonical side", tag),
          !is.null(r) && same_scores(r$c12, canon_pca, c(1, 2)) && same_scores(r$c13, canon_pca, c(1, 3)))
    check(sprintf("%s server: counterpart PCA scores (PC1/2, PC1/3) are the other side", tag),
          !is.null(r) && same_scores(r$o12, other_pca, c(1, 2)) && same_scores(r$o13, other_pca, c(1, 3)))
    check(sprintf("%s server: heatmap distances of each side", tag),
          !is.null(r) && same_dist(r$ch, canon_m) && same_dist(r$oh, other_m))
    check(sprintf("%s server: 3D widgets of each side", tag),
          !is.null(r) && grepl(canon_3d, r$c3d, fixed = TRUE) && !grepl(other_3d, r$c3d, fixed = TRUE) &&
            grepl(other_3d, r$o3d, fixed = TRUE) && !grepl(canon_3d, r$o3d, fixed = TRUE))
    exp_lab <- batch_correction_label(make_env(lay$bq))
    check(sprintf("%s server: correction label under each section", tag),
          !is.null(r) && all(grepl(exp_lab, r$lab, fixed = TRUE)))
  }
}

# Missing counterparts, one section at a time, in each omics and layout.
for (lay in list(list(name = "FALSE", bq = bq_false, side = "corrected"),
                 list(name = "TRUE", bq = bq_true, side = "uncorrected"))) {
  for (om in c("rnaseq", "proteomics")) {
    for (missing in c("pca_3d", "pca_object", "expr_norm")) {
      a <- load_app(setNames(list(payload_for(drop_entry(lay$bq, lay$side, missing))), om))
      tag <- sprintf("[app %s flag %s, no %s counterpart]", om, lay$name, missing)
      ids <- IDS[[om]]$sec
      check(sprintf("%s that section: canonical only, no tabs, no comparison output", tag),
            identical(pane_of(a$html, idq(ids[[missing]][["canon"]])), "Data structure") &&
              !grepl(idq(ids[[missing]][["other"]]), a$html, fixed = TRUE) &&
              (lay$name == "TRUE") == grepl(idq(ids[[missing]][["label"]]), a$html, fixed = TRUE))
      check(sprintf("%s the other sections keep their tabs", tag),
            all(vapply(setdiff(names(ids), missing), function(s)
              identical(pane_of(a$html, idq(ids[[s]][["other"]])),
                        if (lay$name == "TRUE") "Uncorrected" else "Batch-corrected"), logical(1))))
      st <- run_server(a, quote(c(
        other = out_state(output[[ids[[missing]][["other"]]]]),
        canon = out_state(output[[ids[[missing]][["canon"]]]]))))
      check(sprintf("%s server: comparison output gives a message, canonical still renders", tag),
            identical(unname(st), c("msg", "ok")))
    }
  }
}

# Canonical and counterpart 3D PCA both NULL, in each omics and layout (and
# without batch_qc): no 3D tabs or text, the other sections keep theirs, and
# every Data structure output renders or gives its message without an error.
for (lay in list(list(name = "FALSE", bq = bq_false, side = "corrected"),
                 list(name = "TRUE", bq = bq_true, side = "uncorrected"),
                 list(name = "none", bq = NULL, side = NULL))) {
  p <- payload_for(if (is.null(lay$bq)) NULL else drop_entry(lay$bq, lay$side, "pca_3d"))
  p["pca_3d"] <- list(NULL)
  for (om in c("rnaseq", "proteomics")) {
    a <- load_app(setNames(list(p), om))
    tag <- sprintf("[app %s flag %s, 3D PCA NULL on both sides]", om, lay$name)
    ids <- IDS[[om]]$sec
    after_3d <- substr(a$html, regexpr(idq(ids$pca_3d[["canon"]]), a$html, fixed = TRUE),
                       regexpr("2D PCA", a$html, fixed = TRUE))
    check(sprintf("%s 3D section: canonical only, no tabs, label or comparison output", tag),
          identical(pane_of(a$html, idq(ids$pca_3d[["canon"]])), "Data structure") &&
            !grepl(idq(ids$pca_3d[["other"]]), a$html, fixed = TRUE) &&
            !grepl(idq(ids$pca_3d[["label"]]), a$html, fixed = TRUE) &&
            !grepl("Computed on batch-corrected values.", after_3d, fixed = TRUE) &&
            startup_warnings(a) |> length() == 0)
    if (lay$name != "none")
      check(sprintf("%s the 2D PCA and heatmap keep their tabs", tag),
            all(vapply(c("pca_object", "expr_norm"), function(s)
              identical(pane_of(a$html, idq(ids[[s]][["other"]])),
                        if (lay$name == "TRUE") "Uncorrected" else "Batch-corrected"), logical(1))))
    shown <- unlist(lapply(ids, function(x) x[names(x) != "label"]))
    shown <- shown[vapply(shown, function(i) grepl(idq(i), a$html, fixed = TRUE), logical(1))]
    st <- run_server(a, quote(vapply(shown, function(i) out_state(output[[i]]), "")))
    check(sprintf("%s server: every shown Data structure output renders, no error", tag),
          all(st == "ok"))
  }
}

# Older and partial payloads.
old_layouts <- list(
  "no batch_qc key"                = payload_for(NULL, set_batch_qc = FALSE),
  "batch_qc NULL"                  = payload_for(NULL),
  "block before `corrected`"       = payload_for(list(method = "limma", batch_cols = "Batch")),
  "flag TRUE, no `uncorrected`"    = payload_for(bq_true[setdiff(names(bq_true), "uncorrected")]))
for (nm in names(old_layouts)) {
  for (om in c("rnaseq", "proteomics")) {
    a <- load_app(setNames(list(old_layouts[[nm]]), om))
    tag <- sprintf("[app %s, %s]", om, nm)
    ids <- IDS[[om]]$sec
    check(sprintf("%s: no comparison tabs, canonical views shown", tag),
          length(startup_warnings(a)) == 0 && nrow(pane_starts(a$html)) > 0 &&
            !any(pane_starts(a$html)$value %in% c("Uncorrected", "Batch-corrected")) &&
            all(vapply(ids, function(x) grepl(idq(x[["canon"]]), a$html, fixed = TRUE), logical(1))))
    st <- run_server(a, quote(vapply(ids, function(x) out_state(output[[x[["canon"]]]]), "")))
    check(sprintf("%s: canonical outputs render", tag), all(st == "ok"))
  }
}
a <- load_app(list(rnaseq = payload_for(bq_false[setdiff(names(bq_false), "qc_keys_corrected")])))
check("[app rnaseq, block without qc_keys_corrected] read as FALSE: canonical under Uncorrected",
      identical(pane_of(a$html, idq("pca_pc1_pc2_plot")), "Uncorrected") &&
        identical(pane_of(a$html, idq("pca_pc1_pc2_bc_plot")), "Batch-corrected"))

# Sample identity in the comparison views.
bad_pca <- bq_true; bad_pca$uncorrected$pca_object$x <- pca_unc$x[rev(samples), ]
bad_mat <- bq_true; bad_mat$uncorrected$expr_norm <- expr_unc[, -1]
perm    <- bq_true; perm$uncorrected$expr_norm <- expr_unc[, rev(samples)]
a <- load_app(list(proteomics = payload_for(bad_pca)))
check("[app proteomics] counterpart PCA in another sample order -> message, not a mislabelled plot",
      identical(run_server(a, quote(out_state(output$prot_pca_pc1_pc2_cp_plot))), "msg"))
a <- load_app(list(proteomics = payload_for(bad_mat)))
check("[app proteomics] counterpart matrix with other samples -> message",
      identical(run_server(a, quote(out_state(output$prot_sample_corr_cp_heatmap))), "msg"))
a <- load_app(list(proteomics = payload_for(perm)))
check("[app proteomics] counterpart matrix in another column order: each label keeps its distances",
      same_dist(run_server(a, quote(heat_from_trace(json_traces(output$prot_sample_corr_cp_heatmap)[[1]]))),
                expr_unc))

# Unique output IDs and cache keys.
a <- load_app(list(rnaseq = payload_for(bq_false), proteomics = payload_for(bq_true)))
all_ids <- unlist(lapply(IDS, function(o) unlist(o$sec)))
check("[ids] every Data structure output ID is unique and appears once in the UI",
      !anyDuplicated(all_ids) &&
        all(vapply(all_ids, function(i)
          length(gregexpr(idq(i), a$html, fixed = TRUE)[[1]]) == 1, logical(1))))
ui_ids <- regmatches(a$html, gregexpr(" id=\"[^\"]+\"", a$html))[[1]]
check("[ids] no duplicated element IDs in the rendered UI", !anyDuplicated(ui_ids))
srv_src <- readLines("server.R", warn = FALSE)
keys <- unlist(regmatches(srv_src, gregexpr("bindCache\\(\"[^\"]+\"\\)", srv_src)))
check("[ids] bindCache keys in server.R are distinct",
      length(keys) > 0 && !anyDuplicated(keys))
check("[ids] Data structure cache keys include each counterpart with its own key",
      all(sprintf("bindCache(\"%s\")", c("rna_pca_3d_bc", "rna_pca_12_bc", "rna_pca_13_bc",
                                           "rna_corr_heatmap_bc", "prot_pca_3d_cp", "prot_pca_12_cp",
                                           "prot_pca_13_cp", "prot_corr_heatmap_cp")) %in% keys))

# Metabolomics: no batch-correction tabs, whatever its payload holds.
a <- load_app(list(metabolomics = payload_for(bq_true)))
check("[cross-omics] Metabolomics ignores batch_qc: no comparison tabs",
      !any(pane_starts(a$html)$value %in% c("Uncorrected", "Batch-corrected")))

if (length(failed) > 0) {
  stop(length(failed), " check(s) failed: ", paste(failed, collapse = "; "), call. = FALSE)
}
cat("All checks passed.\n")

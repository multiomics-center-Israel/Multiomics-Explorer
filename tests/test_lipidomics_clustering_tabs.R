# Regression tests for the Lipidomics Clustering sub-tab visibility
# (SHOW_LIPID_CLUST in global.R, lipid_clustering_visibility() in
# functions_shiny.R, the gated nav_panels in ui.R): each clustering sub-tab is
# shown only when the payload holds its results, and the Clustering tab only
# when at least one is shown. Covers the availability predicates, all eight
# availability combinations, legacy / empty / partial / missing payloads, the
# server with the sub-tabs absent, heatmap zoom -> Multi-Lipid Explorer, and
# the unchanged Clustering tabs of the other omics types.
# Synthetic data only. Run from the repository root:
#   Rscript tests/test_lipidomics_clustering_tabs.R
suppressPackageStartupMessages({
  library(shiny); library(plotly); library(bslib)
})
source("functions_shiny.R")
source("tests/helper_lipidomics_payload.R")

failed <- character(0)
check <- function(label, expr) {
  ok <- tryCatch(isTRUE(expr), error = function(e) {
    message("    error: ", conditionMessage(e)); FALSE })
  cat(if (ok) "PASS" else "FAIL", label, "\n")
  if (!ok) failed <<- c(failed, label)
}
env_from <- function(p) list2env(p, envir = new.env(parent = emptyenv()))

# ---- synthetic clustering results, shaped as the payload stores them ----
# hc: clust_heatmap_hier (pheatmap object) + its static figure;
# pc: clust_partition (named cluster vector) + its static figure;
# bp: clust_patterns + clust_heatmaps_by_pattern.
# de_expr_norm (the DE-filtered matrix) is added whenever hc or pc is.
add_clustering <- function(p, hc = TRUE, pc = TRUE, bp = TRUE) {
  den <- p$expr_norm[1:6, , drop = FALSE]
  scaled <- t(scale(t(den)))
  if (hc || pc) p$de_expr_norm <- den
  if (hc) {
    ph <- pheatmap::pheatmap(scaled, silent = TRUE)
    p$clust_heatmap_hier     <- ph
    p$clust_heatmap_hier_fig <- ph$gtable
  }
  if (pc) {
    p$clust_partition <- setNames(c(1L, 1L, 2L, 2L, 3L, 3L), rownames(den))
    p$clust_heatmap_partition_fig <- pheatmap::pheatmap(scaled, cluster_rows = FALSE,
                                                        silent = TRUE)$gtable
  }
  if (bp) {
    pats <- c("pattern_1", "pattern_1", "pattern_1", "pattern_2", "pattern_2", "pattern_2")
    p$clust_patterns <- data.frame(feature_id = rownames(den), best_pattern = pats,
                                   stringsAsFactors = FALSE)
    p$clust_heatmaps_by_pattern <- lapply(split(rownames(den), pats), function(ids) {
      m <- scaled[ids, , drop = FALSE]
      list(mat = m, gtable = pheatmap::pheatmap(m, cluster_rows = FALSE, silent = TRUE)$gtable)
    })
  }
  p
}
legacy <- make_lipid_payload()          # no clustering field at all
full   <- add_clustering(legacy)
vis    <- function(p) lipid_clustering_visibility(env_from(p))
flags  <- function(v) unlist(v[c("hc", "pc", "bp", "any")])

# ---- availability predicates: missing, NULL, empty, partial, malformed ----
e_full <- env_from(full)
check("[predicates] full payload: hc, partition and binary pattern available",
      hc_data_available_env(e_full) && partition_data_available_env(e_full) &&
        bp_data_available_env(e_full))
e_leg <- env_from(legacy)
check("[predicates] legacy payload (no clustering fields): all FALSE",
      !hc_data_available_env(e_leg) && !partition_data_available_env(e_leg) &&
        !bp_data_available_env(e_leg) &&
        !clust_static_fig_available_env(e_leg, "clust_heatmap_hier_fig"))
null_cases <- list(
  hc_hier_null = list(set = list(clust_heatmap_hier = NULL), f = hc_data_available_env),
  hc_den_null  = list(set = list(de_expr_norm = NULL),       f = hc_data_available_env),
  pc_null      = list(set = list(clust_partition = NULL),    f = partition_data_available_env),
  pc_den_null  = list(set = list(de_expr_norm = NULL),       f = partition_data_available_env),
  bp_pat_null  = list(set = list(clust_patterns = NULL),     f = bp_data_available_env),
  bp_hm_null   = list(set = list(clust_heatmaps_by_pattern = NULL), f = bp_data_available_env),
  fig_null     = list(set = list(clust_heatmap_hier_fig = NULL),
                      f = function(e) clust_static_fig_available_env(e, "clust_heatmap_hier_fig"))
)
for (nm in names(null_cases)) {
  e <- env_from(full)
  for (k in names(null_cases[[nm]]$set)) assign(k, NULL, envir = e)
  check(sprintf("[predicates] NULL field (%s): FALSE, no error", nm),
        identical(null_cases[[nm]]$f(e), FALSE))
}
for (k in c("clust_heatmap_hier", "de_expr_norm", "clust_partition",
            "clust_patterns", "clust_heatmaps_by_pattern")) {
  e <- env_from(full); rm(list = k, envir = e)
  f <- switch(k, clust_heatmap_hier = hc_data_available_env,
              clust_partition = partition_data_available_env,
              de_expr_norm = function(e) hc_data_available_env(e) || partition_data_available_env(e),
              bp_data_available_env)
  check(sprintf("[predicates] missing field (%s): FALSE", k), identical(f(e), FALSE))
}
empty_cases <- list(
  "partition: empty vector"           = list(clust_partition = integer(0)),
  "partition: unnamed vector"         = list(clust_partition = c(1L, 2L)),
  "partition: no ID overlap"          = list(clust_partition = c(X1 = 1L, X2 = 2L)),
  "partition: empty de_expr_norm"     = list(de_expr_norm = matrix(numeric(0), 0, 9)),
  "binary: empty heatmap list"        = list(clust_heatmaps_by_pattern = list()),
  "binary: empty pattern table"       = list(clust_patterns = data.frame(best_pattern = character(0))),
  "binary: all patterns NA / blank"   = list(clust_patterns = data.frame(best_pattern = c(NA, "", " "))),
  "binary: table without best_pattern" = list(clust_patterns = data.frame(x = 1:2)),
  "binary: heatmaps match no pattern" = list(clust_heatmaps_by_pattern = list(pattern_9 = list(mat = matrix(1)))),
  "hierarchical: no row dendrogram"   = list(clust_heatmap_hier = list(tree_row = NULL)),
  "hierarchical fig: not a figure"    = list(clust_heatmap_hier_fig = "not a figure")
)
for (nm in names(empty_cases)) {
  e <- env_from(full)
  for (k in names(empty_cases[[nm]])) assign(k, empty_cases[[nm]][[k]], envir = e)
  f <- if (startsWith(nm, "partition")) partition_data_available_env else
    if (startsWith(nm, "binary")) bp_data_available_env else
      if (startsWith(nm, "hierarchical fig")) function(e) clust_static_fig_available_env(e, "clust_heatmap_hier_fig") else
        hc_data_available_env
  check(sprintf("[predicates] empty / unusable (%s): FALSE", nm), identical(f(e), FALSE))
}
e <- env_from(full)
assign("clust_patterns", data.frame(best_pattern = c("pattern_1", "pattern_7")), envir = e)
check("[predicates] binary: partial (one pattern of two has a heatmap) -> TRUE, that pattern only",
      bp_data_available_env(e) &&
        identical(bp_available_patterns(e$clust_patterns, e$clust_heatmaps_by_pattern), "pattern_1"))
e <- env_from(full)
assign("clust_partition", c(L1 = 1L, L2 = 2L, X9 = 3L), envir = e)
check("[predicates] partition: partial ID overlap -> TRUE", partition_data_available_env(e))
check("[predicates] binary: plain character pattern vector accepted",
      length(bp_available_patterns(c("pattern_1", NA), full$clust_heatmaps_by_pattern)) == 1)

# ---- lipid_clustering_visibility(): all eight combinations ----
combos <- expand.grid(hc = c(FALSE, TRUE), pc = c(FALSE, TRUE), bp = c(FALSE, TRUE))
for (i in seq_len(nrow(combos))) {
  cb <- unlist(combos[i, ])
  v <- vis(add_clustering(legacy, cb[["hc"]], cb[["pc"]], cb[["bp"]]))
  check(sprintf("[visibility] hc=%s pc=%s bp=%s", cb[["hc"]], cb[["pc"]], cb[["bp"]]),
        identical(flags(v), c(cb, any = any(cb))))
}
check("[visibility] legacy payload: nothing shown, Clustering tab hidden",
      identical(flags(vis(legacy)), c(hc = FALSE, pc = FALSE, bp = FALSE, any = FALSE)))
q <- full; q$clust_heatmap_hier <- NULL; q$clust_partition <- NULL
check("[visibility] static figures only (no interactive inputs): hc and pc still shown",
      identical(flags(vis(q))[c("hc", "pc")], c(hc = TRUE, pc = TRUE)))
q <- full; q$clust_heatmap_hier_fig <- NULL; q$clust_heatmap_partition_fig <- NULL
check("[visibility] interactive inputs only (no static figures): hc and pc still shown",
      identical(flags(vis(q))[c("hc", "pc")], c(hc = TRUE, pc = TRUE)))
q <- full; q$de_expr_norm <- NULL; q$clust_heatmap_hier_fig <- NULL
q$clust_heatmap_partition_fig <- NULL
check("[visibility] dendrogram / partition without de_expr_norm: hc and pc hidden",
      identical(flags(vis(q)), c(hc = FALSE, pc = FALSE, bp = TRUE, any = TRUE)))
q <- legacy; q$clust_patterns <- data.frame(best_pattern = character(0))
q$clust_heatmaps_by_pattern <- list()
check("[visibility] binary pattern run with no pattern: hidden",
      identical(flags(vis(q)), c(hc = FALSE, pc = FALSE, bp = FALSE, any = FALSE)))
q <- full; q$clust_heatmap_hier <- "malformed"   # `$` on an atomic vector errors
w <- NULL
v <- withCallingHandlers(vis(q), warning = function(x) {
  w <<- conditionMessage(x); invokeRestart("muffleWarning") })
check("[visibility] malformed object: sub-tab kept (as before), warning names it",
      isTRUE(v$hc) && grepl("hierarchical", w))
check("[visibility] always four single logicals",
      all(vapply(vis(legacy), function(x) is.logical(x) && length(x) == 1, logical(1))))

# ---- the app as Shiny starts it: global.R, ui.R, server.R ----
# Each case runs in a fresh copy of the application with its own data/ folder.
APP_FILES <- c("global.R", "ui.R", "server.R", "functions_shiny.R")
load_app <- function(payloads = list(), lipid_rds = NULL) {
  d <- tempfile("app_"); dir.create(file.path(d, "data"), recursive = TRUE)
  file.copy(APP_FILES, d)
  file.copy("www", d, recursive = TRUE)
  file.copy("data/home_info.example.txt", file.path(d, "data", "home_info.txt"))
  for (nm in names(payloads))
    saveRDS(payloads[[nm]], file.path(d, "data", sprintf("shiny_payload_%s.rds", nm)))
  if (!is.null(lipid_rds)) writeBin(lipid_rds, file.path(d, "data", "shiny_payload_lipidomics.rds"))
  old <- setwd(d); on.exit(setwd(old))
  g <- new.env(parent = globalenv())
  ex <- parse("global.R", keep.source = FALSE)
  # bcrypt is used only by the authentication gate (server()), not exercised here.
  if (!requireNamespace("bcrypt", quietly = TRUE))
    ex <- ex[!vapply(ex, function(x) identical(x, quote(library(bcrypt))), logical(1))]
  msgs <- character(0); warns <- character(0)
  withCallingHandlers(for (x in ex) eval(x, g),
    message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") },
    warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") })
  u <- new.env(parent = g); sys.source("ui.R", envir = u)
  s <- new.env(parent = g); sys.source("server.R", envir = s)
  list(dir = d, g = g, html = as.character(htmltools::renderTags(u$ui)$html),
       app_server = s$app_server, msgs = msgs, warns = warns)
}
# Number of navigation links with this label (one per omics tab that has it).
n_links <- function(html, label)
  length(gregexpr(sprintf("<a[^>]*data-value=\"%s\"", label), html)[[1]] |> (\(x) x[x > 0])())
clust_links <- function(html) c(
  Clustering = n_links(html, "Clustering"),
  hc = n_links(html, "Hierarchical Clustering"),
  pc = n_links(html, "Partition Clustering"),
  bp = n_links(html, "Binary Pattern"))

for (i in seq_len(nrow(combos))) {
  cb <- unlist(combos[i, ])
  a <- load_app(list(lipidomics = add_clustering(legacy, cb[["hc"]], cb[["pc"]], cb[["bp"]])))
  lbl <- sprintf("hc=%s pc=%s bp=%s", cb[["hc"]], cb[["pc"]], cb[["bp"]])
  check(sprintf("[app] %s: SHOW_LIPID_CLUST matches", lbl),
        identical(unlist(a$g$SHOW_LIPID_CLUST), c(cb, any = any(cb))))
  check(sprintf("[app] %s: ui.R shows exactly these sub-tabs", lbl),
        identical(clust_links(a$html),
                  c(Clustering = as.integer(any(cb)), hc = as.integer(cb[["hc"]]),
                    pc = as.integer(cb[["pc"]]), bp = as.integer(cb[["bp"]]))) &&
          grepl("lipid_clustering_subtab", a$html) == any(cb))
  check(sprintf("[app] %s: Lipidomics tab and its other sub-tabs still shown", lbl),
        n_links(a$html, "Lipidomics") == 1 && n_links(a$html, "Exploratory Analyses") == 1 &&
          n_links(a$html, "Lipid Class Analysis") == 1 && n_links(a$html, "Multi-Lipid Explorer") == 1)
  check(sprintf("[app] %s: startup logs the shown sub-tabs, no clustering warning", lbl),
        any(grepl("^Lipidomics clustering sub-tabs: ", a$msgs)) &&
          !any(grepl("clustering", a$warns, ignore.case = TRUE)))
}
a <- load_app(list(lipidomics = legacy))
check("[app] legacy payload: Clustering tab hidden, rest of the tab unchanged",
      identical(unname(clust_links(a$html)), c(0L, 0L, 0L, 0L)) &&
        n_links(a$html, "Lipidomics") == 1 && n_links(a$html, "Lipid Explorer") == 1 &&
        any(grepl("none \\(Clustering tab hidden\\)", a$msgs)))
a <- load_app()
check("[app] no Lipidomics payload: no Lipidomics tab, flags all FALSE, no error",
      n_links(a$html, "Lipidomics") == 0 && !any(unlist(a$g$SHOW_LIPID_CLUST)) &&
        identical(unname(clust_links(a$html)), c(0L, 0L, 0L, 0L)))
a <- load_app(lipid_rds = charToRaw("not an rds"))
check("[app] unreadable Lipidomics payload: error panel as before, flags all FALSE",
      n_links(a$html, "Lipidomics") == 1 && !any(unlist(a$g$SHOW_LIPID_CLUST)) &&
        !grepl("lipid_clustering_subtab", a$html))

# ---- other omics types: Clustering tabs unchanged ----
# Minimal payloads without any clustering field: their three sub-tabs are
# still always shown (the visibility rule is Lipidomics only).
core <- legacy[c("sample_meta", "expr_raw", "expr_norm", "expr_long")]
others <- list(rnaseq = core, proteomics = core, metabolomics = core)
a <- load_app(c(others, list(lipidomics = legacy)))
check("[cross-omics] RNA-seq/Proteomics/Metabolomics without clustering data: 3 sub-tabs each",
      identical(clust_links(a$html), c(Clustering = 3L, hc = 3L, pc = 3L, bp = 3L)) &&
        all(vapply(c("clustering_subtab", "prot_clustering_subtab", "metab_clustering_subtab"),
                   function(id) grepl(sprintf("id=\"%s\"", id), a$html), logical(1))))
a <- load_app(c(others, list(lipidomics = full)))
check("[cross-omics] with full Lipidomics clustering: 4 of each",
      identical(clust_links(a$html), c(Clustering = 4L, hc = 4L, pc = 4L, bp = 4L)))
other_blocks <- function(file) {
  # The RNA-seq, Proteomics and Metabolomics parts of ui.R (everything before
  # the Lipidomics tab) must be byte-identical to the main branch's.
  x <- readLines(file, warn = FALSE)
  x <- x[seq_len(grep("if (SHOW_TAB$lipidomics) tabPanel(", x, fixed = TRUE)[1] - 1)]
  # Except the RNA-seq and Proteomics "Data structure" sub-tabs (the first two
  # in ui.R), changed on purpose by the before/after batch-correction tabs and
  # covered by tests/test_batch_corrected_qc.R, and the Metabolomics one (the
  # third), changed on purpose by the with/without pooled-QC views and covered
  # by tests/test_metab_qc_views.R. Also the Metabolomics "DE Metabolite"
  # sub-tab, changed on purpose by the pipeline-call caption and covered by
  # tests/test_metab_pipeline_de.R. The rest of Metabolomics is compared whole.
  ds  <- c(utils::head(grep("## ---- Subtab: Data structure ----", x, fixed = TRUE), 3),
           grep("## ---- Subtab: DE Metabolite ----", x, fixed = TRUE))
  sub <- grep("## ---- Subtab: ", x, fixed = TRUE)
  drop <- unlist(lapply(ds, function(i) i:(min(c(sub[sub > i], length(x) + 1L)) - 1)))
  if (length(drop)) x[-drop] else x
}
main_ui <- tryCatch(suppressWarnings(system2("git", c("show", "main:ui.R"), stdout = TRUE, stderr = FALSE)),
                    error = function(e) NULL)
if (length(main_ui)) {
  f <- tempfile(); writeLines(main_ui, f)
  check("[cross-omics] ui.R before the Lipidomics tab identical to main",
        identical(other_blocks("ui.R"), other_blocks(f)))
} else cat("SKIP [cross-omics] ui.R comparison with main (git or main branch not available)\n")

# ---- server: clustering UI absent, heatmap zoom -> Multi-Lipid Explorer ----
# Runs app_server() as the app does; nav_select() messages are recorded.
# A y-axis zoom to [0, 1] shows the first two heatmap rows.
nav_log <- character(0)
trace_nav <- function() suppressMessages(trace(
  "nav_select", where = asNamespace("bslib"), print = FALSE,
  tracer = quote(nav_log <<- c(nav_log, paste(id, selected, sep = ":")))))
environment(trace_nav) <- globalenv()
invisible(trace_nav())
out_state <- function(x) tryCatch({ force(x); "ok" }, error = function(e)
  if (inherits(e, c("shiny.silent.error", "validation"))) "msg" else conditionMessage(e))
relayout <- function(lo, hi) as.character(jsonlite::toJSON(
  list(`yaxis.range[0]` = lo, `yaxis.range[1]` = hi), auto_unbox = TRUE))
run_server <- function(a, expr) {
  res <- NULL
  srv <- a$app_server
  old <- setwd(a$dir); on.exit(setwd(old))
  shiny::testServer(srv, { res <<- eval(expr) })
  res
}
for (i in seq_len(nrow(combos))) {
  cb <- unlist(combos[i, ])
  lbl <- sprintf("hc=%s pc=%s bp=%s", cb[["hc"]], cb[["pc"]], cb[["bp"]])
  a <- load_app(list(lipidomics = add_clustering(legacy, cb[["hc"]], cb[["pc"]], cb[["bp"]])))
  r <- tryCatch(run_server(a, quote({
    session$flushReact()
    st <- c(
      hc_static = out_state(output$hc_static_fig_lipid),
      pc_static = out_state(output$pc_static_fig_lipid),
      bp_title  = out_state(output$lipid_bp_static_title_ui),
      bp_pick   = out_state(output$lipid_bp_pattern_ui),
      zoom_msg  = out_state(output$lipid_bp_zoom_msg_ui))
    # Pressing a zoom button of an absent sub-tab must not change the selection.
    session$setInputs(lipid_bp_zoom_open_btn = 1, lipid_hc_zoom_open_btn = 1,
                      lipid_pc_zoom_open_btn = 1)
    list(states = st, sel = lme_controller$current())
  })), error = function(e) conditionMessage(e))
  check(sprintf("[server] %s: starts and renders the clustering outputs without error", lbl),
        is.list(r) && all(r$states %in% c("ok", "msg")))
  check(sprintf("[server] %s: zoom buttons with nothing zoomed leave the selection empty", lbl),
        is.list(r) && length(r$sel) == 0)
}

a <- load_app(list(lipidomics = full))
zoom_case <- function(src, prefix, pre = quote(NULL)) {
  nav_log <<- character(0)
  run_server(a, bquote({
    session$flushReact()
    .(pre)
    do.call(session$setInputs, setNames(list(relayout(0, 1)), .(paste0("plotly_relayout-", src))))
    msg <- as.character(output[[.(paste0(prefix, "_msg_ui"))]]$html)
    do.call(session$setInputs, setNames(list(1), .(paste0(prefix, "_open_btn"))))
    list(msg = msg, sel = lme_controller$current())
  }))
}
z <- zoom_case("lipid_clust_bp", "lipid_bp_zoom",
               quote(session$setInputs(lipid_bp_pattern_ui_pattern = "pattern_1")))
check("[zoom] binary pattern: visible rows counted, opened in Multi-Lipid Explorer",
      grepl("Visible genes in zoom: 2", z$msg) && length(z$sel) == 2 &&
        all(z$sel %in% c("L1", "L2", "L3")) && "lipid_tabs:Multi-Lipid Explorer" %in% nav_log)
z <- zoom_case("lipid_clust_hc", "lipid_hc_zoom")
check("[zoom] hierarchical: visible rows opened in Multi-Lipid Explorer",
      length(z$sel) == 2 && all(z$sel %in% rownames(full$de_expr_norm)) &&
        "lipid_tabs:Multi-Lipid Explorer" %in% nav_log)
z <- zoom_case("lipid_clust_pc", "lipid_pc_zoom",
               quote({ session$setInputs(lipid_pc_cluster_pick = "1")
                       session$elapse(200) }))  # the cluster pick is debounced (150 ms)
check("[zoom] partition: visible rows opened in Multi-Lipid Explorer",
      length(z$sel) == 2 && all(z$sel %in% rownames(full$de_expr_norm)) &&
        "lipid_tabs:Multi-Lipid Explorer" %in% nav_log)
a <- load_app(list(lipidomics = add_clustering(legacy, TRUE, TRUE, FALSE)))
z <- zoom_case("lipid_clust_bp", "lipid_bp_zoom")
check("[zoom] binary pattern not run: a relayout event selects nothing, no navigation",
      length(z$sel) == 0 && !("lipid_tabs:Multi-Lipid Explorer" %in% nav_log))
a <- load_app(list(lipidomics = full))
r <- run_server(a, quote({
  session$flushReact()
  session$setInputs(lipid_bp_pattern_ui_pattern = "pattern_2")
  c(static = out_state(output$lipid_bp_static), interactive = out_state(output$lipid_bp_interactive))
}))
check("[server] binary pattern shown: static and interactive heatmaps draw", all(r == "ok"))
suppressMessages(untrace("nav_select", where = asNamespace("bslib")))

if (length(failed) > 0) {
  stop(length(failed), " check(s) failed: ", paste(failed, collapse = "; "), call. = FALSE)
}
cat("All checks passed.\n")

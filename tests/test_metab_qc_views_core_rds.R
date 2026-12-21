# Integration check of the Metabolomics Data structure views with payloads
# written by the pipeline's own exporter (tests/make_metab_qc_views_fixtures.R).
# Each RDS is loaded into the app as data/shiny_payload_metabolomics.rds and
# the Data structure outputs are checked against the file's qc_views block.
# Skipped when no fixture folder is given. Run from the repository root:
#   Rscript tests/make_metab_qc_views_fixtures.R <multiomics-core> <dir>
#   Rscript tests/test_metab_qc_views_core_rds.R <dir>
source("functions_shiny.R")
dir <- commandArgs(TRUE)[1]
if (is.na(dir) || !dir.exists(dir)) {
  cat("SKIP no fixture folder given (see the header of this file)\n"); quit(status = 0)
}
failed <- character(0)
check <- function(label, expr) {
  ok <- tryCatch(isTRUE(expr), error = function(e) {
    message("    error: ", conditionMessage(e)); FALSE })
  cat(if (ok) "PASS" else "FAIL", label, "\n")
  if (!ok) failed <<- c(failed, label)
}
`%||%` <- function(a, b) if (is.null(a)) b else a

APP_FILES <- c("global.R", "ui.R", "server.R", "functions_shiny.R")
load_app <- function(rds) {
  d <- tempfile("app_"); dir.create(file.path(d, "data"), recursive = TRUE)
  file.copy(APP_FILES, d); file.copy("www", d, recursive = TRUE)
  file.copy("data/home_info.example.txt", file.path(d, "data", "home_info.txt"))
  file.copy(rds, file.path(d, "data", "shiny_payload_metabolomics.rds"))
  old <- setwd(d); on.exit(setwd(old))
  g <- new.env(parent = globalenv())
  ex <- parse("global.R", keep.source = FALSE)
  if (!requireNamespace("bcrypt", quietly = TRUE))
    ex <- ex[!vapply(ex, function(x) identical(x, quote(library(bcrypt))), logical(1))]
  warns <- character(0)
  withCallingHandlers(for (x in ex) eval(x, g),
    message = function(m) invokeRestart("muffleMessage"),
    warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") })
  s <- new.env(parent = g); sys.source("server.R", envir = s)
  u <- new.env(parent = g); sys.source("ui.R", envir = u)
  list(dir = d, g = g, app_server = s$app_server,
       warns = grep("Data & Files manifest not found|Matching_genes_proteins.txt not found",
                    warns, invert = TRUE, value = TRUE))
}
run_server <- function(a, expr) {
  res <- NULL; old <- setwd(a$dir); on.exit(setwd(old))
  shiny::testServer(a$app_server, { res <<- eval(expr) }); res
}
out_state <- function(x) tryCatch({ force(x); "ok" }, error = function(e)
  if (inherits(e, c("shiny.silent.error", "validation"))) "msg" else conditionMessage(e))
tr <- function(json) jsonlite::fromJSON(json, simplifyVector = FALSE)$x$data
pca_ids <- function(json) unlist(lapply(tr(json), function(t)
  if (!is.null(t$text)) sub("<br>.*$", "", sub("^Sample: ", "", unlist(t$text)))))
pca_axis <- function(json) {
  t <- jsonlite::fromJSON(json, simplifyVector = FALSE)$x$layout$xaxis$title
  if (is.list(t)) t$text else t
}
ds <- c("metab_pca_3d_ui", "metab_pca_pc1_pc2_plot", "metab_pca_pc1_pc3_plot",
        "metab_sample_corr_heatmap", "metab_samples_hm_static")

for (f in sort(list.files(dir, pattern = "\\.rds$", full.names = TRUE))) {
  nm <- sub("\\.rds$", "", basename(f)); tag <- sprintf("[core %s]", nm)
  p <- readRDS(f); qv <- p$qc_views
  a <- load_app(f)
  q <- a$g$METAB_QC_VIEWS
  exp_av <- Filter(function(v) identical(qv[[v]]$status, "available"), c("without_qc", "with_qc"))
  check(paste(tag, "starts without warnings; usable views = the available ones"),
        length(a$warns) == 0 && identical(q$mode, "views") && identical(q$available, exp_av))
  canon <- as.list(a$g$metabolomics_env, all.names = TRUE)
  for (v in exp_av) {
    r <- run_server(a, bquote({
      session$setInputs(metab_qc_view = .(v))
      list(st = vapply(ds, function(i) out_state(output[[i]]), ""),
           pc12 = output$metab_pca_pc1_pc2_plot, hm = output$metab_sample_corr_heatmap,
           info = as.character(output$metab_qc_view_info$html))
    }))
    vw <- qv[[v]]; ids <- rownames(vw$sample_meta)
    exp_st <- c(if (is.null(vw$pca_3d)) "msg" else "ok", "ok", "ok",
                if (is.null(vw$sample_dist)) "msg" else "ok",
                if (is.null(vw$samples_hm)) "msg" else "ok")
    check(sprintf("%s %s: each output drawn or explained as its field allows", tag, v),
          identical(unname(r$st), exp_st))
    pv <- 100 * vw$pca_object$sdev^2 / sum(vw$pca_object$sdev^2)
    check(sprintf("%s %s: PCA shows the view's samples, explained variance of its own fit", tag, v),
          setequal(pca_ids(r$pc12), ids) && length(pca_ids(r$pc12)) == length(ids) &&
            identical(pca_axis(r$pc12),
                      sprintf("PC1: %1.2f%% of variance", pv[1])))
    if (!is.null(vw$sample_dist)) {
      h <- tr(r$hm)[[1]]; o <- unlist(h$x)
      z <- matrix(unlist(h$z), nrow = length(o), byrow = TRUE)
      check(sprintf("%s %s: heatmap = exported distances, sample labels", tag, v),
            setequal(o, ids) && isTRUE(all.equal(z, unname(vw$sample_dist[o, o]), tolerance = 1e-6)))
    }
    check(sprintf("%s %s: sample and pooled-QC counts from is_pooled_qc", tag, v),
          grepl(sprintf("%d samples, %d pooled QC.", length(ids), sum(vw$sample_meta$is_pooled_qc)),
                r$info, fixed = TRUE))
  }
  check(paste(tag, "metabolomics_env unchanged"), identical(canon, as.list(a$g$metabolomics_env, all.names = TRUE)))
}
cat(sprintf("\n%d check(s) failed\n", length(failed)))
if (length(failed)) { cat(paste("-", failed), sep = "\n"); quit(status = 1) }

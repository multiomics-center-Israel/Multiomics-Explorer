# Focused tests for the batch-corrected tabs of the Data structure sub-tab
# (optional payload field batch_qc$corrected). Synthetic data only. Run from the
# repository root:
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

# ---- synthetic payload ----
samples <- paste0("S", 1:6)
set.seed(1)
expr <- matrix(rnorm(60), nrow = 10, dimnames = list(paste0("f", 1:10), samples))
expr_bc <- expr + 0.5
sample_meta <- data.frame(SampleID = samples, Condition = rep(c("A", "B"), 3),
                          row.names = samples, stringsAsFactors = FALSE)
pca <- stats::prcomp(t(expr))
pca_bc <- stats::prcomp(t(expr_bc))

make_env <- function(batch_qc, set_batch_qc = TRUE) {
  env <- new.env(parent = emptyenv())
  env$sample_meta <- sample_meta
  env$expr_norm <- expr
  env$pca_object <- pca
  env$color <- "Condition"
  if (set_batch_qc) assign("batch_qc", batch_qc, envir = env)
  env
}
full_bq <- list(method = "limma", batch_cols = "Batch",
                corrected = list(pca_object = pca_bc, pca_3d = NULL, expr_norm = expr_bc))

# ---- get_batch_corrected_obj: each entry on its own, older payloads ----
env_none  <- make_env(NULL, set_batch_qc = FALSE)   # payload without the key
env_null  <- make_env(NULL)                         # no correction ran
env_old   <- make_env(list(method = "limma", batch_cols = "Batch"))  # before `corrected`
env_full  <- make_env(full_bq)

for (nm in c("pca_object", "pca_3d", "expr_norm")) {
  check(sprintf("[avail] %s: no batch_qc key -> NULL", nm),
        is.null(get_batch_corrected_obj(env_none, nm)))
  check(sprintf("[avail] %s: batch_qc NULL -> NULL", nm),
        is.null(get_batch_corrected_obj(env_null, nm)))
  check(sprintf("[avail] %s: batch_qc without corrected -> NULL", nm),
        is.null(get_batch_corrected_obj(env_old, nm)))
}
check("[avail] present entries are returned",
      identical(get_batch_corrected_obj(env_full, "pca_object"), pca_bc) &&
        identical(get_batch_corrected_obj(env_full, "expr_norm"), expr_bc))
check("[avail] a missing entry does not hide the others",
      is.null(get_batch_corrected_obj(env_full, "pca_3d")))

# ---- batch_corrected_tabs_ui: layout kept when unavailable ----
unc <- shiny::div("uncorrected-content")
check("[ui] unavailable -> the uncorrected content, unchanged",
      identical(batch_corrected_tabs_ui(unc, shiny::div("c"), available = FALSE), unc))
tabs_html <- as.character(batch_corrected_tabs_ui(unc, shiny::div("corrected-content"),
                                                  available = TRUE, note = "PCA note",
                                                  label_id = "lbl"))
check("[ui] available -> both tabs", grepl("Uncorrected", tabs_html, fixed = TRUE) &&
        grepl("Batch-corrected", tabs_html, fixed = TRUE) &&
        grepl("corrected-content", tabs_html, fixed = TRUE))
check("[ui] note and label placeholder in the corrected tab",
      grepl("PCA note", tabs_html, fixed = TRUE) && grepl("id=\"lbl\"", tabs_html, fixed = TRUE))
check("[ui] no PCA note unless given",
      !grepl("PCA note", as.character(batch_corrected_tabs_ui(unc, shiny::div("c"), TRUE)),
             fixed = TRUE))

# ---- batch_correction_label: from payload metadata ----
check("[label] one batch column, then method",
      identical(batch_correction_label(env_full), "Batch column: Batch; correction method: limma"))
env_two <- make_env(list(method = "combat", batch_cols = c("Batch", "Lane")))
check("[label] several batch columns, then method",
      identical(batch_correction_label(env_two),
                "Batch columns: Batch, Lane; correction method: combat"))
check("[label] method only -> starts with a capital",
      identical(batch_correction_label(make_env(list(method = "limma"))),
                "Correction method: limma"))
check("[label] nothing recorded -> NULL",
      is.null(batch_correction_label(env_none)) && is.null(batch_correction_label(env_null)))

# ---- plotting helpers reuse the existing code ----
check("[pca] default call unchanged (draws env$pca_object)",
      inherits(make_pca_plotly(env_full, 1, 2), "plotly"))
check("[pca] supplied PCA is drawn",
      inherits(make_pca_plotly(env_full, 1, 3, pca = pca_bc), "plotly"))
pca_swapped <- pca_bc
pca_swapped$x <- pca_swapped$x[rev(samples), ]
check("[pca] supplied PCA with other sample order -> validation message",
      fails(make_pca_plotly(env_full, 1, 2, pca = pca_swapped)))
check("[pca] supplied object that is not a prcomp -> validation message",
      fails(make_pca_plotly(env_full, 1, 2, pca = list(x = pca_bc$x))))
check("[dist] default call unchanged (draws env$expr_norm)",
      inherits(make_sample_corr_plotly(env_full), "plotly"))
check("[dist] supplied matrix is drawn",
      inherits(make_sample_corr_plotly(env_full, expr = expr_bc), "plotly"))
check("[dist] supplied non-matrix -> validation message",
      fails(make_sample_corr_plotly(env_full, expr = as.data.frame(expr_bc))))

if (length(failed) > 0) {
  stop(length(failed), " check(s) failed: ", paste(failed, collapse = "; "), call. = FALSE)
}
cat("All checks passed.\n")

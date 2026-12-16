# DRAFT - NOT YET EXECUTED. Generates pipeline-built lipidomics Shiny payloads
# for the manual acceptance matrix, reproducibly, from the synthetic example
# data shipped with multiomics-core and a set of config variants. It is kept
# here with the Explorer tests, but it must be run from a multiomics-core
# checkout because it reuses that repository's end-to-end test helper
# (run_omic_e2e() in tests/testthat/helper-e2e.R). Neither repository is
# modified: every run builds the pipeline in a temporary sandbox.
#
# The generated .rds files are test fixtures, not data to commit: write them
# outside this repository (or under data/, which is gitignored).
#
# Usage, from the multiomics-core root, with its renv library:
#   Rscript <path-to-explorer>/tests/make_lipidomics_fixtures.R <out_dir>
# Needs targets, yaml, withr, tidyselect, testthat and limma (as the core
# e2e tests do). Not picked up by test runners: the name has no test_ prefix.

suppressPackageStartupMessages(library(testthat))
source("tests/testthat/helper-e2e.R")

out_dir <- commandArgs(trailingOnly = TRUE)[1]
if (is.na(out_dir)) stop("Usage: Rscript make_lipidomics_fixtures.R <out_dir>", call. = FALSE)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

shipped <- e2e_stage_shipped("example_lipidomics/lipidomics", "lipidomics")

# Shipped data plus a subject column: the i-th Control and the i-th Treatment
# sample are one subject (synthetic pairing, for the paired variants).
paired_stage <- function(raw_dir, repo_root) {
  dest <- shipped(raw_dir, repo_root)
  f <- file.path(dest, "metadata.csv")
  m <- utils::read.csv(f, check.names = FALSE, stringsAsFactors = FALSE)
  m$subject <- paste0("P", stats::ave(seq_len(nrow(m)), m$condition, FUN = seq_along))
  utils::write.csv(m, f, row.names = FALSE)
}

set_cfg <- function(...) {
  edits <- list(...)
  function(cfg) {
    for (path in names(edits)) {
      keys <- strsplit(path, ".", fixed = TRUE)[[1]]
      cfg <- utils::modifyList(cfg, Reduce(function(v, k) stats::setNames(list(v), k),
                                           rev(keys), init = edits[[path]]))
    }
    cfg
  }
}
variants <- list(
  F1_limma_log2_autoscaled     = list(stage = shipped,      edit = NULL),
  F2_no_norm_no_transform      = list(stage = shipped,      edit = NULL),
  F3_input_normalized_upstream = list(stage = shipped,      edit = NULL),
  F4_paired_t_test             = list(stage = paired_stage, edit = NULL),
  F4b_paired_limma             = list(stage = paired_stage, edit = NULL),
  F5_wilcoxon_raw_p            = list(stage = shipped,      edit = NULL),
  F6_no_significant_lipid      = list(stage = shipped,      edit = NULL)
)
# Config edits (paths under modes$lipidomics), written out plainly:
variants$F2_no_norm_no_transform$edit <- set_cfg(
  modes.lipidomics.normalization.sample_norm = "none",
  modes.lipidomics.normalization.transform   = "none",
  modes.lipidomics.normalization.scaling     = "none")
variants$F3_input_normalized_upstream$edit <- set_cfg(
  modes.lipidomics.normalization.input_already_normalized = TRUE,
  modes.lipidomics.normalization.sample_norm = "none")
variants$F4_paired_t_test$edit <- set_cfg(
  modes.lipidomics.de.method = "t_test", modes.lipidomics.de.paired = TRUE,
  modes.lipidomics.de.pairing_col = "subject")
variants$F4b_paired_limma$edit <- set_cfg(
  modes.lipidomics.de.paired = TRUE, modes.lipidomics.de.pairing_col = "subject")
variants$F5_wilcoxon_raw_p$edit <- set_cfg(
  modes.lipidomics.de.method = "wilcoxon", modes.lipidomics.de.use_adjusted_pval = FALSE)
variants$F6_no_significant_lipid$edit <- set_cfg(modes.lipidomics.de.p_cutoff = 1e-300)

for (nm in names(variants)) {
  v <- variants[[nm]]
  message("== ", nm)
  res <- tryCatch(
    run_omic_e2e("e2e_lipidomics_config.yaml", v$stage, "lipid_shiny_payload",
                 config_edit = v$edit),
    error = function(e) { message("   failed: ", conditionMessage(e)); NULL })
  if (is.null(res)) next
  file.copy(res$values[["lipid_shiny_payload"]],
            file.path(out_dir, paste0("shiny_payload_lipidomics_", nm, ".rds")), overwrite = TRUE)
  unlink(res$proj, recursive = TRUE, force = TRUE)
}

# F7: an older 2.x payload: F1 without the keys added later in 2.x.
f1 <- file.path(out_dir, "shiny_payload_lipidomics_F1_limma_log2_autoscaled.rds")
if (file.exists(f1)) {
  p <- readRDS(f1)
  p[c("lipid_nomenclature", "qc_all_samples", "analysis_info")] <- NULL
  saveRDS(p, file.path(out_dir, "shiny_payload_lipidomics_F7_older_2x.rds"))
}
message("Fixtures in ", out_dir, ". They are synthetic; still do not commit them to the app repository.")

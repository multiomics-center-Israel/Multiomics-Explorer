# Focused tests for the Lipidomics payload path: guarded loading and
# validation, expr_long matrix downloads, the all-samples QC view, the class
# analysis and nomenclature helpers, and Shiny sessions of the class panel.
# Synthetic data only (tests/helper_lipidomics_payload.R). Run from the
# repository root:
#   Rscript tests/test_lipidomics_payload.R
suppressPackageStartupMessages(library(plotly))
source("functions_shiny.R")
source("tests/helper_lipidomics_payload.R")

failed <- character(0)
check <- function(label, expr) {
  ok <- tryCatch(isTRUE(expr), error = function(e) {
    message("    error: ", conditionMessage(e)); FALSE })
  cat(if (ok) "PASS" else "FAIL", label, "\n")
  if (!ok) failed <<- c(failed, label)
}
fails <- function(expr) {
  tryCatch({ force(expr); FALSE }, error = function(e) TRUE)
}
env_from <- function(p) list2env(p, envir = new.env(parent = emptyenv()))

p <- make_lipid_payload()
# ggplot objects carry their own environments, so two builds are never
# identical() as a whole: compare the data, and each figure by its title.
fixture_signature <- function(x) {
  if (inherits(x, "ggplot")) {
    return(paste("ggplot:", tryCatch(x$labels$title, error = function(e) "?")))
  }
  if (is.list(x) && !is.data.frame(x)) {
    x[] <- lapply(x, fixture_signature)
  }
  x
}
check("[fixture] the builder is reproducible",
      identical(fixture_signature(make_lipid_payload()), fixture_signature(make_lipid_payload())))

# ---- loading: every step guarded ----
ld <- load_lipid_list(p)
check("[load] valid payload: no problem, env filled",
      length(ld$problems) == 0 && exists("expr_norm", envir = ld$env, inherits = FALSE))
check("[load] sample metadata adapted (SampleID mirrored into expr_long)",
      "SampleID" %in% names(ld$env$expr_long))

bad_file <- tempfile(fileext = ".rds")
writeBin(as.raw(c(0x1f, 0x8b, 0x08, 0:40)), bad_file)
env_bad <- new.env(parent = emptyenv())
pr <- load_lipid_payload(bad_file, env_bad)
check("[load] corrupt RDS: problem returned, no error, env left empty",
      length(pr) == 1 && grepl("could not be read", pr) && length(ls(env_bad)) == 0)
writeBin(charToRaw("not an rds"), bad_file)
check("[load] plain text file: problem returned", length(load_lipid_payload(bad_file, env_bad)) == 1)
unlink(bad_file)
for (obj in list(data.frame(a = 1), "text", 1:3, list(1, 2))) {
  r <- load_lipid_list(obj)
  check(sprintf("[load] invalid object type (%s): problem, env empty", class(obj)[1]),
        length(r$problems) >= 1 && length(ls(r$env)) == 0)
}

# ---- validation: required fields only ----
probs <- function(q) validate_lipid_payload(q)
check("[validate] valid payload", length(probs(p)) == 0)
q <- p; q$payload_source <- "metabolomics"
check("[validate] wrong source", any(grepl("payload_source", probs(q))))
q <- p; q$payload_version <- "3.0"
check("[validate] unsupported major version", any(grepl("not supported", probs(q))))
q <- p; q$payload_version <- "2.7"
check("[validate] any 2.x minor version accepted", length(probs(q)) == 0)
q <- p; q$payload_version <- 2
check("[validate] numeric version (invalid type)", any(grepl("payload_version", probs(q))))
q <- p; q$payload_version <- NULL
check("[validate] version missing", any(grepl("payload_version", probs(q))))
q <- p; rownames(q$sample_meta) <- NULL
check("[validate] sample_meta without sample IDs", any(grepl("sample_meta", probs(q))))
q <- p; colnames(q$expr_norm)[2] <- colnames(q$expr_norm)[1]
check("[validate] duplicate sample IDs in expr_norm", any(grepl("expr_norm", probs(q))))
q <- p; q$expr_norm <- q$expr_norm[, rev(colnames(q$expr_norm))]
check("[validate] samples out of order", any(grepl("same order", probs(q))))
q <- p; storage.mode(q$expr_norm) <- "character"
check("[validate] character matrix (invalid field type)", any(grepl("numeric matrix", probs(q))))
q <- p; q$expr_raw <- as.data.frame(q$expr_raw)
check("[validate] data frame instead of matrix", any(grepl("expr_raw", probs(q))))
q <- p; rownames(q$expr_norm)[2] <- rownames(q$expr_norm)[1]
check("[validate] duplicate lipid IDs", any(grepl("unique", probs(q))))
q <- p; q$expr_raw <- q$expr_raw[-1, ]
check("[validate] expr_norm lipid missing from expr_raw", any(grepl("expr_raw", probs(q))))
q <- p; q$feature_annot <- q$feature_annot[-1, ]
check("[validate] feature_annot missing a lipid", any(grepl("feature_annot", probs(q))))
q <- p; q$expr_long <- NULL; q$lipid_class <- NULL; q$lipid_nomenclature <- NULL
q$analysis_info <- NULL; q$de_stats <- NULL
check("[validate] module fields absent: still valid (checked by their panels)", length(probs(q)) == 0)
q <- p; q$payload_source <- "x"; q$expr_norm <- "x"
all_msgs <- paste(probs(q), collapse = " ")
check("[validate] messages name fields, never data values",
      !grepl("\\bS[0-9]\\b|\\bL[0-9]\\b", all_msgs))
check("[validate] error UI lists every problem", {
  ui <- as.character(lipid_payload_error_ui(c("first problem", "second problem")))
  grepl("first problem", ui) && grepl("second problem", ui)
})

# ---- expr_long: module check ----
env <- ld$env
check("[expr_long] complete payload: usable", is.null(lipid_expr_long_problem(env)))
el_case <- function(el) { e <- env_from(p); e$expr_long <- el; lipid_expr_long_problem(e) }
check("[expr_long] missing record -> 'incomplete'", grepl("incomplete", el_case(p$expr_long[-5, ])))
check("[expr_long] duplicated record", grepl("more than once", el_case(rbind(p$expr_long, p$expr_long[1, ]))))
el_u <- p$expr_long; el_u$sample_id[1] <- "S99"
check("[expr_long] unknown sample", grepl("not in the analysed matrix", el_case(el_u)))
el_c <- p$expr_long; el_c$value <- as.character(el_c$value)
check("[expr_long] character values (invalid type)", grepl("not numeric", el_case(el_c)))
check("[expr_long] absent", grepl("not in this payload", el_case(NULL)))

# ---- matrix downloads: exact cells of expr_long, order and IDs kept ----
en <- p$expr_norm
work <- en
fill <- p$analysis_info$display_fill
work[cbind(match(fill$feature_id, rownames(en)), match(fill$sample_id, colnames(en)))] <- NA
m <- lipid_long_to_matrix(env$expr_long, rownames(en), colnames(en))
el <- env$expr_long
check("[download] every cell equals its expr_long record (NA included)",
      identical(m[cbind(match(el$feature_id, rownames(m)), match(el$sample_id, colnames(m)))], el$value))
check("[download] rows = expr_norm order, columns = sample_meta order",
      identical(rownames(m), rownames(en)) && identical(colnames(m), rownames(p$sample_meta)))
check("[download] the display fill is not exported (filled cells stay NA)",
      identical(m, work) && all(is.na(m[cbind(fill$feature_id, fill$sample_id)])))
check("[download] a missing record is an error, not an NA",
      fails(lipid_long_to_matrix(el[-3, ], rownames(en), colnames(en))))
check("[download] a duplicated record is an error",
      fails(lipid_long_to_matrix(rbind(el, el[3, ]), rownames(en), colnames(en))))

ids_ba <- lipid_sig_ids(env, "B_vs_A")
check("[download] significant lipids of B_vs_A = pass == 1, expr_norm order",
      identical(ids_ba, c("L1", "L2", "L4", "L5")))
m_ba <- lipid_long_to_matrix(el, ids_ba, colnames(en))
sub_el <- el[el$feature_id %in% ids_ba, ]
check("[download] significant-lipid matrix equals that contrast's subset of expr_long",
      identical(m_ba, work[ids_ba, , drop = FALSE]) &&
        identical(m_ba[cbind(match(sub_el$feature_id, ids_ba), match(sub_el$sample_id, colnames(en)))],
                  sub_el$value))
check("[download] contrast without significant lipids -> no IDs",
      identical(lipid_sig_ids(env, "C_vs_A"), character(0)))
check("[download] unknown contrast -> NULL", is.null(lipid_sig_ids(env, "D_vs_A")))
check("[download] lipids sharing a display name stay separate rows",
      all(c("L7", "L8") %in% rownames(m)) &&
        identical(p$feature_annot["L7", "lipid_name"], p$feature_annot["L8", "lipid_name"]))

tsv <- tempfile(fileext = ".txt")
lipid_write_matrix_tsv(m, tsv)
back <- utils::read.delim(tsv, check.names = FALSE, stringsAsFactors = FALSE, na.strings = "NA")
check("[tsv] header Name + samples, IDs and order kept",
      identical(names(back), c("Name", colnames(m))) && identical(back$Name, rownames(m)))
check("[tsv] values and NA positions round-trip",
      identical(unname(is.na(as.matrix(back[-1]))), unname(is.na(m))) &&
        isTRUE(all.equal(unname(as.matrix(back[-1])), unname(m))))
odd <- matrix(c(1, NA), 2, 1, dimnames = list(c("PC 34:1", "SM d18:1/16:0"), "S1"))
lipid_write_matrix_tsv(odd, tsv)
check("[tsv] lipid IDs with spaces, colons and slashes kept",
      identical(utils::read.delim(tsv, check.names = FALSE, stringsAsFactors = FALSE)$Name,
                rownames(odd)))
unlink(tsv)

# ---- all-samples QC view: separate environment ----
check("[qc view] absent -> NULL, no problem",
      is.null(lipid_qc_view_env(env)) && is.null(lipid_qc_view_problem(env)))
qc_meta <- rbind(transform(p$sample_meta, analysed = TRUE),
                 data.frame(sample_id = c("Pool1", "Pool2"), Group = "Pool", Subject = NA,
                            analysed = FALSE, row.names = c("Pool1", "Pool2")))
pca_all <- stats::prcomp(t(cbind(p$expr_norm, Pool1 = rowMeans(p$expr_norm),
                                 Pool2 = rowMeans(p$expr_norm) + 0.1)))
env_qc <- env_from(p)
apply_sample_meta_aes(env_qc)
env_qc$qc_all_samples <- list(sample_meta = qc_meta, pca_object = pca_all, pca_3d = NULL)
before <- as.list(env_qc, all.names = TRUE)
qe <- lipid_qc_view_env(env_qc)
check("[qc view] all samples, the tab's colour column, separate environment",
      is.environment(qe) && nrow(qe$sample_meta) == 11 && identical(qe$color, "Group") &&
        !identical(qe, env_qc))
check("[qc view] building the view leaves lipidomics_env unchanged",
      identical(as.list(env_qc, all.names = TRUE)[sort(names(before))], before[sort(names(before))]))
bad_qc <- env_from(p)
bad_qc$qc_all_samples <- list(sample_meta = qc_meta[rev(rownames(qc_meta)), ], pca_object = pca_all)
check("[qc view] PCA rows not matching its samples -> NULL with a reason",
      is.null(lipid_qc_view_env(bad_qc)) && grepl("does not match", lipid_qc_view_problem(bad_qc)))
check("[qc view] heatmap note states the display fill and its effect",
      grepl("2 missing value", paste(as.character(lipid_interactive_heatmap_note(env)), collapse = "")))

# ---- class analysis helpers ----
figs <- list(all = list(plot = "p_all"), B_vs_A = list(plot = "p_ba"))
s <- lipid_fig_select(figs, "B_vs_A", 2)
check("[figs] the contrast's own figure", identical(s$fig$plot, "p_ba") && is.null(s$note))
s <- lipid_fig_select(figs, "C_vs_A", 2)
check("[figs] missing contrast figure: no fallback, explicit reason",
      is.null(s$fig) && grepl("no figure for this contrast", s$reason))
s <- lipid_fig_select(figs, NULL, 2)
check("[figs] all groups: labelled", identical(s$fig$plot, "p_all") && identical(s$note, "All groups."))
s <- lipid_fig_select(list(all = list(plot = "p_all")), "B_vs_A", 1)
check("[figs] two-group study: the all-groups figure, labelled as the contrast's",
      identical(s$fig$plot, "p_all") && grepl("two groups", s$note))
s <- lipid_fig_select(list(all = list(plot = "p_all")), "B_vs_A", 2)
check("[figs] only an all-groups figure but several contrasts: no fallback", is.null(s$fig))
check("[figs] no figures", is.null(lipid_fig_select(NULL, "B_vs_A", 1)$fig))

lc <- p$lipid_class
check("[notes] guide link opens the guide tab (Shiny input)",
      grepl("Shiny.setInputValue('open_guide'", lipid_note_html(lc, "class_ora", "open_guide"), fixed = TRUE))
check("[notes] no guide: plain text", identical(lipid_note_html(lc, "class_ora"), "See the guide."))
check("[notes] missing note -> NULL", is.null(lipid_note_html(lc, "structure_map")))

st <- data.frame(fdr = c(0.01, 0.2))
check("[stats] some significant", grepl("1 of 2", lipid_stats_summary(st, 0.05)))
check("[stats] tested, none significant", grepl("no class statistic", lipid_stats_summary(st, 0.001)))
check("[stats] no cutoff recorded", grepl("not recorded", lipid_stats_summary(st, NULL)))
check("[stats] nothing to summarise", is.null(lipid_stats_summary(st[0, , drop = FALSE], 0.05)))
check("[class summary] named counts -> table",
      identical(.lipid_class_summary_df(c(PC = 2L))$lipid_class, "PC"))

ln <- p$lipid_nomenclature
g <- lipid_glossary_display(ln$glossary, ln$coverage)
check("[glossary] report columns, with dataset counts",
      identical(names(g), c("Category", "Class", "Full name", "LipidSearch", "Standing",
                            "In class dictionary", "Lipids in this dataset", "Note")) &&
        identical(g[["In class dictionary"]], c("yes", "no")))
check("[glossary] no coverage -> no count column",
      !"Lipids in this dataset" %in% names(lipid_glossary_display(ln$glossary, NULL)))
check("[glossary] absent -> NULL", is.null(lipid_glossary_display(NULL)))
check("[guide] available", lipid_guide_available(env))
q <- p; q$lipid_nomenclature <- NULL
check("[guide] older payload without the guide", !lipid_guide_available(env_from(q)))

# ---- Shiny sessions of the class panel ----
srv <- function(input, output, session) {
  wire_lipid_class(session, input, output, env, "cls", link_input = "open_guide")
}
plot_state <- function(output_value) {
  tryCatch({ force(output_value); "drawn" }, error = function(e) conditionMessage(e))
}
check("[session] contrast switch: a contrast without its figure shows a reason, not another figure", {
  out <- NULL
  shiny::testServer(srv, {
    session$setInputs(cls_contrast = "B_vs_A")
    a <- plot_state(output$cls_abundance_plot)
    session$setInputs(cls_contrast = "C_vs_A")
    b <- plot_state(output$cls_abundance_plot)
    session$setInputs(cls_contrast = "B_vs_A")
    c2 <- plot_state(output$cls_abundance_plot)
    out <<- c(a, b, c2)
  })
  identical(out[1], "drawn") && grepl("no figure for this contrast", out[2]) &&
    identical(out[3], "drawn")
})
check("[session] chain saturation not run: says so in every selection", {
  out <- NULL
  shiny::testServer(srv, {
    session$setInputs(cls_contrast = "B_vs_A")
    out <<- plot_state(output$cls_saturation_plot)
  })
  grepl("not run", out)
})
# testServer() cannot be nested, so sessions run one after another: a fresh
# session must start from the same state whatever an earlier session selected.
# Truly simultaneous sessions are covered by the manual two-browser-tab check.
fresh_fignote <- function() {
  out <- NULL
  shiny::testServer(srv, {
    out <<- as.character(output$cls_abundance_fignote$html)
  })
  out
}
check("[session] a new session is not affected by an earlier one", {
  before <- fresh_fignote()
  earlier <- NULL
  shiny::testServer(srv, {
    session$setInputs(cls_contrast = "C_vs_A")
    earlier <<- plot_state(output$cls_abundance_plot)
  })
  after <- fresh_fignote()
  grepl("no figure for this contrast", earlier) && identical(before, after) &&
    grepl("All groups", after)
})
check("[session] guide renders the coverage line", {
  out <- NULL
  shiny::testServer(function(input, output, session) {
    wire_lipid_nomenclature(output, env, "g")
  }, {
    out <<- as.character(output$g_coverage_ui$html)
  })
  grepl("of 8 analysed lipid features", out)
})

if (length(failed) > 0) {
  stop(length(failed), " check(s) failed: ", paste(failed, collapse = "; "), call. = FALSE)
}
cat("All checks passed.\n")

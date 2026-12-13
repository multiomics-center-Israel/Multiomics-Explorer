# Focused regression tests for the Mummichog GSEA Evidence tab and the unchanged
# ORA evidence. Synthetic data only. Run from the repository root:
#   Rscript tests/test_mummichog_gsea_evidence.R
source("functions_shiny.R")

failed <- character(0)
check <- function(label, expr) {
  ok <- tryCatch(isTRUE(expr), error = function(e) {
    message("    error: ", conditionMessage(e)); FALSE })
  cat(if (ok) "PASS" else "FAIL", label, "\n")
  if (!ok) failed <<- c(failed, label)
}
df <- function(...) data.frame(..., check.names = FALSE, stringsAsFactors = FALSE)

# ---- synthetic contrast entry (pre-#488 shape) ----
ora_table  <- df(Pathway = c("PW1", "PW2"), Overlap = c(1, 1), "Pathway size" = c(5, 5),
                 p.value = c(0.01, 0.2), "adj.p Holm FET" = c(0.02, 0.4))
gsea_table <- df(Pathway = c("PWG", "PWN"), ES = c(0.4, -0.4), NES = c(1.1, -1.1),
                 P.Value = c(0.01, NA), padj = c(0.03, NA))
overview   <- df(Pathway = c("PW1", "PW2", "PWG", "PWN"),
                 "Pathway ID" = c("map00001", "map00002", "map00003", "map00004"))
ora_ft <- df(Pathway = c("PW1", "PW1", "PW2"), EmpiricalCompound = c("E1", "E1", "E2"),
             Feature = c("F1", "F2", "F3"), "m/z" = c(100.1, 100.2, 200.1),
             "Feature p-value" = c(0.01, 0.02, 0.03), Agreement = c("Match", "Not assessed", "Match"))
ora_ec <- df(Pathway = c("PW1", "PW2"), EmpiricalCompound = c("E1", "E2"),
             "# Features" = c(2, 1), Agreement = c("Mixed", "Match"))
ora_pw <- df(Pathway = c("PW1", "PW2"), "Supporting ECs" = c(1, 1))
old_entry <- list(title = "T", subtitle = "S", summary_table = NULL, ora_table = ora_table,
                  gsea_table = gsea_table, overview_table = overview,
                  evidence_pathway_table = ora_pw, evidence_ec_table = ora_ec,
                  evidence_feature_table = ora_ft, p_cutoff = 0.05)

# ---- [ORA] today's behaviour: must pass BEFORE and AFTER the change ----
p_old <- mummichog_entry_parts(old_entry)
check("[ORA] entry parts keep the result tables",
      identical(p_old$ora_table, ora_table) && identical(p_old$gsea_table, gsea_table) &&
      is.null(p_old$summary_table) && isTRUE(p_old$evidence_present) && p_old$p_cutoff == 0.05)
e_ora <- mummichog_pathway_evidence(p_old, "PW1", "A_vs_B")
check("[ORA] evidence status ok", identical(e_ora$status, "ok"))
check("[ORA] evidence data columns",
      identical(names(e_ora$data), c("Contrast", "Pathway", "Pathway ID", "Feature",
        "Empirical compound", "Features in EC", "m/z", "Feature p-value",
        "Link agreement", "EC Agreement")))
check("[ORA] evidence display columns",
      identical(names(e_ora$display), c("Feature", "Empirical compound", "Features in EC",
        "m/z", "Feature p-value", "Link agreement")))
check("[ORA] one row per feature, stored order",
      identical(e_ora$data$Feature, c("F1", "F2")) && identical(e_ora$data[["Features in EC"]], c(2, 2)))
check("[ORA] evidence file name",
      identical(mummichog_evidence_filename("A_vs_B", "map00001"), "mummichog_A_vs_B_map00001_evidence.xlsx"))
check("[ORA] GSEA tint p-values",
      identical(mummichog_sig_pvalues("gsea", gsea_table)$adjusted, c(0.03, NA)))

# ---- synthetic GSEA Evidence (post-#488 shape) ----
g_pw <- df(Pathway = c("PWG", "PWN"), ES = c(0.4, -0.4), NES = c(1.1, -1.1),
           "GSEA raw p" = c(0.01, NA), "GSEA BH FDR" = c(0.03, NA),
           "GSEA p-value available" = c(TRUE, FALSE), "Leading edge tie-sensitive" = c(NA, TRUE),
           "Ranked ECs" = c(3, 3), "Leading-edge ECs" = c(2, 0))
g_ec <- df(Pathway = rep(c("PWG", "PWN"), each = 3), EmpiricalCompound = rep(c("E1", "E2", "E3"), 2),
           "In leading edge" = c(FALSE, TRUE, TRUE, FALSE, FALSE, FALSE),
           "EC score" = rep(c(5, 1, 3), 2), "# Features" = c(1, 2, 1, 1, 1, 1),
           "Score-determining features" = rep(1, 6), Agreement = rep("Match", 6))
g_ft <- df(Pathway = c("PWG", "PWG", "PWG", "PWG", "PWN", "PWN", "PWN"),
           EmpiricalCompound = c("E1", "E2", "E2", "E3", "E1", "E2", "E3"),
           "In leading edge" = c(FALSE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE),
           Feature = c("F1", "F2b", "F2a", "F3", "F1", "F2b", "F3"),
           "Feature statistic (MetaboAnalyst input)" = c(5, 1, 0.5, 3, 5, 1, 3),
           "EC score" = c(5, 1, 1, 3, 5, 1, 3),
           "Determines EC score" = c(TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE),
           "Feature log2FC (DE)" = c(1, NA, 0.2, 0.5, 1, NA, 0.5),
           Agreement = rep("Match", 7))
gev <- function(pw = g_pw, ec = g_ec, ft = g_ft, note = NULL)
  list(gsea_evidence_pathway_table = pw, gsea_evidence_ec_table = ec,
       gsea_evidence_feature_table = ft, gsea_evidence_note = note)
entry_with <- function(fields, gsea = gsea_table) { e <- c(old_entry, fields); e["gsea_table"] <- list(gsea); e }
st <- function(e) mummichog_gsea_evidence_state(mummichog_entry_parts(e))

# ---- [GSEA] payload shapes ----
check("[GSEA] A: older payload -> hidden", identical(st(old_entry), "hidden"))
check("[GSEA] B: GSEA not run -> hidden", identical(st(entry_with(gev(NULL, NULL, NULL), gsea = NULL)), "hidden"))
check("[GSEA] C: not built -> not_built", identical(st(entry_with(gev(NULL, NULL, NULL, "reason"))), "not_built"))
check("[GSEA] C: no table, no note -> unavailable", identical(st(entry_with(gev(NULL, NULL, NULL))), "unavailable"))
check("[GSEA] D: built -> ok", identical(st(entry_with(gev())), "ok"))
check("[GSEA] E: broken feature table -> unusable", identical(mummichog_evidence_status(
  mummichog_gsea_evidence_view(mummichog_entry_parts(entry_with(gev(ft = g_ft[, -4]))))), "unusable"))
for (n in list(character(0), NA_character_, "   "))
  check("[GSEA] empty note -> NA", is.na(mummichog_entry_parts(entry_with(gev(NULL, NULL, NULL, n)))$gsea_evidence_note))
p_new <- mummichog_entry_parts(entry_with(gev()))
keep  <- grep("^gsea_evidence", names(p_old), value = TRUE, invert = TRUE)
check("[GSEA] pre-existing parts unchanged by the new fields", identical(p_new[keep], p_old[keep]))

# ---- [GSEA] display order (presentation only) ----
or_null <- function(expr) tryCatch(expr, error = function(e) NULL)  # keeps the script running before the change
v <- or_null(mummichog_gsea_evidence_view(p_new))
ord <- function(pw) v$evidence_feature$Feature[v$evidence_feature$Pathway == pw]
check("[GSEA] ES > 0: leading edge first, score descending; features keep stored order",
      identical(ord("PWG"), c("F3", "F2b", "F2a", "F1")))
check("[GSEA] ES < 0: score ascending", identical(ord("PWN"), c("F2b", "F3", "F1")))
na_pw <- g_pw; na_pw$ES <- c(NA, 0)
v_na <- or_null(mummichog_gsea_evidence_view(mummichog_entry_parts(entry_with(gev(pw = na_pw)))))
check("[GSEA] ES NA/0: EC id within groups",
      identical(v_na$evidence_feature$Feature[v_na$evidence_feature$Pathway == "PWG"], c("F2b", "F2a", "F3", "F1")))
check("[GSEA] ordering keeps every row", nrow(v$evidence_feature) == nrow(g_ft))

# ---- [GSEA] pathway evidence: compare source values by key ----
e_g <- or_null(mummichog_pathway_evidence(v, "PWG", "A_vs_B", visible = .MUMMICHOG_GSEA_EV_VISIBLE,
                                          ec_skip = .MUMMICHOG_GSEA_EV_EC_SKIP))
s  <- g_ft[g_ft$Pathway == "PWG", ]
ks <- paste(s$Pathway, s$EmpiricalCompound, s$Feature, sep = "\r")
ke <- paste(e_g$data$Pathway, e_g$data[["Empirical compound"]], e_g$data$Feature, sep = "\r")
i  <- match(ke, ks)
check("[GSEA] no row lost or duplicated",
      identical(e_g$status, "ok") && length(ke) == length(ks) && !anyDuplicated(ke) && !anyNA(i))
for (cl in c("In leading edge", "EC score", "Determines EC score",
             "Feature statistic (MetaboAnalyst input)", "Feature log2FC (DE)"))
  check(paste("[GSEA] source values agree:", cl), identical(e_g$data[[cl]], s[[cl]][i]))
j <- match(paste(e_g$data$Pathway, e_g$data[["Empirical compound"]]), paste(g_ec$Pathway, g_ec$EmpiricalCompound))
check("[GSEA] EC values joined by key", identical(e_g$data[["Features in EC"]], g_ec[["# Features"]][j]) &&
      identical(e_g$data[["Score-determining features in EC"]], g_ec[["Score-determining features"]][j]))
check("[GSEA] missing log2FC stays NA (not 0)", anyNA(e_g$data[["Feature log2FC (DE)"]]) &&
      !any(e_g$data[["Feature log2FC (DE)"]] == 0, na.rm = TRUE))
check("[GSEA] no redundant EC copies", !any(c("EC In leading edge", "EC EC score") %in% names(e_g$data)))
check("[GSEA] ORA defaults unchanged by the new arguments",
      identical(e_ora, mummichog_pathway_evidence(p_old, "PW1", "A_vs_B",
                visible = .MUMMICHOG_EV_VISIBLE, ec_skip = "# Features")))

# ---- [GSEA] tint (GSEA results table unchanged), file names ----
check("[GSEA] GSEA results table tint unchanged",
      identical(mummichog_sig_pvalues("gsea", gsea_table)$adjusted, c(0.03, NA)) &&
      identical(mummichog_padj_label("gsea"), "padj cutoff (FDR)"))
check("[GSEA] evidence file name",
      identical(mummichog_evidence_filename("A_vs_B", "map00003", suffix = "gsea_evidence"),
                "mummichog_A_vs_B_map00003_gsea_evidence.xlsx"))

# ---- [GSEA] Pathway Details under the GSEA table (needs shiny + DT) ----
# Matches ASCII text only, so the checks do not depend on the R session locale.
if (requireNamespace("shiny", quietly = TRUE) && requireNamespace("DT", quietly = TRUE)) {
  ids  <- list(dt = "x_dt", action = "x_act", download = "x_dl")
  html <- function(kind, ev, ...) as.character(mummichog_details_ui(kind, ev, ids, handoff = FALSE, ...))
  has  <- function(x, txt) grepl(txt, x, fixed = TRUE)
  h_ora  <- html("gsea", e_ora)
  h_gsea <- html("gsea", e_g, gsea_evidence = TRUE)
  check("[GSEA] GSEA table, no GSEA Evidence: ORA evidence + note (as before)",
        has(h_ora, "ORA pathway evidence") && has(h_ora, MUMMICHOG_GSEA_EVIDENCE_NOTE) &&
        !has(h_ora, MUMMICHOG_GSEA_NOT_BUILT_MSG))
  check("[GSEA] GSEA table with GSEA Evidence: GSEA wording, no ORA note",
        has(h_gsea, "GSEA pathway evidence") && !has(h_gsea, "ORA pathway evidence") &&
        !has(h_gsea, MUMMICHOG_GSEA_EVIDENCE_NOTE))
  check("[GSEA] not built: reason shown under the ORA evidence",
        has(html("gsea", e_ora, gsea_note = "too few ECs"), "too few ECs"))
  check("[GSEA] ORA table never shows GSEA wording or the reason",
        !has(html("ora", e_ora, gsea_evidence = TRUE, gsea_note = "too few ECs"), "too few ECs") &&
        !has(html("ora", e_ora, gsea_evidence = TRUE), "GSEA pathway evidence"))
  e_n <- or_null(mummichog_pathway_evidence(v, "PWN", "A_vs_B", visible = .MUMMICHOG_GSEA_EV_VISIBLE,
                                            ec_skip = .MUMMICHOG_GSEA_EV_EC_SKIP))
  h_n <- html("gsea", e_n, gsea_evidence = TRUE)
  check("[GSEA] flags: tie-sensitive and empty leading edge",
        has(h_n, "Tie-sensitive") && has(h_n, "Empty leading edge"))
  check("[GSEA] no flags when not recorded (NA) / leading edge not empty",
        !has(h_gsea, "Tie-sensitive") && !has(h_gsea, "Empty leading edge"))
} else cat("SKIP Pathway Details checks (shiny/DT not installed)\n")

if (length(failed)) { cat("\n", length(failed), "check(s) failed\n"); quit(status = 1) }
cat("\nAll checks passed\n")

# Tests for the Metabolomics Data structure views with and without pooled-QC
# samples (optional payload block `qc_views`, SHINY_PAYLOAD_HANDOFF.md 5.3):
# population and per-figure validation, sample alignment by ID, the distance
# heatmap drawn from the exported matrix, PCA from each view's own fit,
# consistent group colours, the legacy path, cache keys across view switches
# and sessions, no change to metabolomics_env, and unchanged shared helpers.
# Synthetic data only. Run from the repository root:
#   Rscript tests/test_metab_qc_views.R
source("functions_shiny.R")
source("tests/helper_metab_qc_views_payload.R")

failed <- character(0)
check <- function(label, expr) {
  ok <- tryCatch(isTRUE(expr), error = function(e) {
    message("    error: ", conditionMessage(e)); FALSE })
  cat(if (ok) "PASS" else "FAIL", label, "\n")
  if (!ok) failed <<- c(failed, label)
}

prep <- function(p) {
  e <- new.env(parent = emptyenv())
  list2env(p, envir = e)
  apply_sample_meta_aes(e)
  list(env = e, q = metab_qc_views_prepare(e))
}
ok_view <- function(q, nm) !is.null(q$views[[nm]]$env)
probs <- function(q, nm) q$views[[nm]]$problems
traces <- function(p) plotly::plotly_build(p)$x$data
# Scores per sample from PCA traces (text "Sample: <id><br>...").
scores_of <- function(p) {
  tr <- traces(p)
  do.call(rbind, lapply(tr, function(t) {
    if (is.null(t$x) || is.null(t$text)) return(NULL)
    data.frame(id = sub("<br>.*$", "", sub("^Sample: ", "", t$text)),
               x = as.numeric(t$x), y = as.numeric(t$y),
               name = sub("<br.*$", "", t$name %||% NA),
               color = if (is.null(t$marker$color)) NA else as.character(t$marker$color)[1],
               stringsAsFactors = FALSE)
  }))
}
`%||%` <- function(a, b) if (is.null(a)) b else a
plain <- function(x) { attributes(x) <- NULL; x }
title_of <- function(t) if (is.list(t)) t$text else t
zmat <- function(z, n) if (is.matrix(z)) matrix(as.numeric(z), nrow = nrow(z)) else
  matrix(unlist(z), nrow = n, byrow = TRUE)

# ---- 1. Populations and statuses -------------------------------------------
r <- prep(qcv_payload("both"))
check("[both] mode views, both usable, without_qc first",
      identical(r$q$mode, "views") && identical(r$q$available, c("without_qc", "with_qc")))
sm_wo <- get("sample_meta", envir = r$q$views$without_qc$env)
sm_w  <- get("sample_meta", envir = r$q$views$with_qc$env)
check("[both] Ref1 is pooled QC, QC_bio is biological (flag only, not the name)",
      sm_w["Ref1", "is_pooled_qc"] && !sm_w["QC_bio", "is_pooled_qc"] &&
        "QC_bio" %in% rownames(sm_wo) && !"Ref1" %in% rownames(sm_wo))
check("[both] counts from the exported flags",
      identical(unname(r$q$views$without_qc$counts), c(12L, 0L)) &&
        identical(unname(r$q$views$with_qc$counts), c(15L, 3L)) &&
        identical(metab_qc_view_count_label(r$q, "with_qc"),
                  "Including pooled-QC: 15 samples, 3 pooled QC."))
check("[both] no notes, every figure valid",
      length(r$q$notes) == 0 &&
        all(vapply(c(probs(r$q, "without_qc"), probs(r$q, "with_qc")), is.null, TRUE)))
check("[both] SampleID mirrors the rownames in each view",
      identical(sm_wo$SampleID, rownames(sm_wo)) && identical(sm_w$SampleID, rownames(sm_w)))

r <- prep(qcv_payload("after_norm"))
check("[after_norm] QC removed after normalization: both views, QC not in_pre",
      identical(r$q$available, c("without_qc", "with_qc")) &&
        all(!get("sample_meta", envir = r$q$views$with_qc$env)[c("Ref1", "Ref2", "Ref3"), "in_pre"]))

r <- prep(qcv_payload("no_qc"))
check("[no_qc] only without_qc, with a note that there is no pooled QC",
      identical(r$q$available, "without_qc") &&
        length(r$q$notes) == 1 && grepl("no pooled-QC samples", r$q$notes))
check("[no_qc] selected view is without_qc whatever the input",
      identical(metab_qc_selected_view(r$q, "with_qc"), "without_qc") &&
        identical(metab_qc_selected_view(r$q, NULL), "without_qc"))

r <- prep(qcv_payload("before_norm"))
check("[before_norm] QC removed before normalization: with_qc reason shown",
      identical(r$q$available, "without_qc") &&
        grepl("'Including pooled-QC' view is not available: the pooled QC samples were removed",
              r$q$notes, fixed = TRUE))

r <- prep(qcv_payload("conflict"))
check("[conflict] without_qc unavailable, with_qc shown, reason shown",
      identical(r$q$available, "with_qc") &&
        grepl("'Without pooled-QC' view is not available", r$q$notes[1], fixed = TRUE) &&
        identical(metab_qc_selected_view(r$q, "without_qc"), "with_qc"))

r <- prep(qcv_payload("none"))
check("[none] both unavailable: no view, both reasons and a summary note",
      identical(r$q$mode, "views") && length(r$q$available) == 0 && length(r$q$notes) == 3 &&
        is.na(metab_qc_selected_view(r$q, "without_qc")))

# ---- 2. Legacy and malformed top level --------------------------------------
for (case in list(list("absent", qcv_legacy_payload()),
                  list("NULL", qcv_legacy_payload(set_null = TRUE)))) {
  r <- prep(case[[2]])
  check(sprintf("[legacy %s] legacy mode, no notes", case[[1]]),
        identical(r$q$mode, "legacy") && length(r$q$notes) == 0)
}
for (bad in list(list("string", "oops"), list("no views", list(qc_flag_column = "kind")))) {
  p <- qcv_payload("both"); p$qc_views <- bad[[2]]
  r <- prep(p)
  check(sprintf("[malformed top level: %s] legacy mode with an explanation", bad[[1]]),
        identical(r$q$mode, "legacy") && length(r$q$notes) == 1)
}

# ---- 3. Malformed views and population validation ---------------------------
mod <- function(f) { p <- qcv_payload("both"); p$qc_views <- f(p$qc_views); p }
cases <- list(
  "view not a list"        = list(function(q) { q$with_qc <- "x"; q }, "with_qc"),
  "missing field"          = list(function(q) { q$with_qc$sample_dist_n_features <- NULL; q }, "with_qc"),
  "bad status"             = list(function(q) { q$with_qc$status <- "ok"; q }, "with_qc"),
  "no_qc_samples on without" = list(function(q) { q$without_qc$status <- "no_qc_samples"; q }, "without_qc"),
  "no sample table"        = list(function(q) { q$with_qc["sample_meta"] <- list(NULL); q }, "with_qc"),
  "automatic rownames"     = list(function(q) { rownames(q$with_qc$sample_meta) <- NULL; q }, "with_qc"),
  "is_pooled_qc NA"        = list(function(q) { q$with_qc$sample_meta$is_pooled_qc[2] <- NA; q }, "with_qc"),
  "is_pooled_qc character" = list(function(q) {
    q$with_qc$sample_meta$is_pooled_qc <- as.character(q$with_qc$sample_meta$is_pooled_qc); q }, "with_qc"),
  "in_pre missing"         = list(function(q) { q$with_qc$sample_meta$in_pre <- NULL; q }, "with_qc"),
  "pooled QC in without"   = list(function(q) { q$without_qc$sample_meta$is_pooled_qc[1] <- TRUE; q }, "without_qc"),
  "no pooled QC in with"   = list(function(q) { q$with_qc$sample_meta$is_pooled_qc[] <- FALSE; q }, "with_qc"),
  "sample-ID column mismatch" = list(function(q) {
    q$with_qc$sample_meta$sample_id[1:2] <- q$with_qc$sample_meta$sample_id[2:1]; q }, "with_qc"),
  "conflicting SampleID"   = list(function(q) {
    q$without_qc$sample_meta$SampleID <- paste0("x", rownames(q$without_qc$sample_meta)); q }, "without_qc")
)
for (nm in names(cases)) {
  r <- prep(mod(cases[[nm]][[1]]))
  bad_view <- cases[[nm]][[2]]
  other <- setdiff(c("without_qc", "with_qc"), bad_view)
  check(sprintf("[malformed: %s] that view refused with a note, the other kept", nm),
        !ok_view(r$q, bad_view) && ok_view(r$q, other) &&
          any(grepl(METAB_QC_VIEW_LABELS[[bad_view]], r$q$notes, fixed = TRUE)))
}
# Matching SampleID column is accepted.
r <- prep(mod(function(q) { q$without_qc$sample_meta$SampleID <- rownames(q$without_qc$sample_meta); q }))
check("[SampleID] an existing SampleID equal to the rownames is accepted",
      identical(r$q$available, c("without_qc", "with_qc")))
# Cross-view disagreement: a biological sample missing from with_qc.
r <- prep(mod(function(q) {
  keep <- rownames(q$with_qc$sample_meta) != "S3"
  q$with_qc$sample_meta <- q$with_qc$sample_meta[keep, ]
  q$with_qc$pca_object$x <- q$with_qc$pca_object$x[keep, ]
  q$with_qc$pca_scores <- q$with_qc$pca_scores[keep, ]
  q$with_qc$sample_dist <- q$with_qc$sample_dist[keep, keep]
  q }))
check("[cross-view] non-QC populations differ: neither view shown, explained",
      length(r$q$available) == 0 && any(grepl("do not list the same samples", r$q$notes)))

# Custom sample-ID column name, validated against the rownames.
b_custom <- qcv_base(id_col = "Injection_Name")
r <- prep(qcv_payload("both", b = b_custom))
check("[custom ID column] resolved column is Injection_Name and both views usable",
      identical(get("sample_id", envir = r$env), "Injection_Name") &&
        identical(r$q$available, c("without_qc", "with_qc")))
p <- qcv_payload("both", b = b_custom)
p$qc_views$with_qc$sample_meta$Injection_Name[3] <- "S99"
r <- prep(p)
check("[custom ID column] a mismatching Injection_Name value refuses the view",
      !ok_view(r$q, "with_qc") && ok_view(r$q, "without_qc") &&
        any(grepl("'Injection_Name'", r$q$notes, fixed = TRUE)))

# ---- 4. Alignment: metadata row order differs from the PCA -----------------
p <- qcv_payload("both")
sm <- p$qc_views$with_qc$sample_meta
p$qc_views$with_qc$sample_meta <- sm[rev(seq_len(nrow(sm))), ]
r <- prep(p)
e <- r$q$views$with_qc$env
pl <- make_pca_plotly(e, 1, 2, pca = get("pca_object", envir = e), color_levels = r$q$color_levels)
sc <- scores_of(pl)
pr <- p$qc_views$with_qc$pca_object
check("[alignment] reversed metadata rows: each sample keeps its own PCA score",
      ok_view(r$q, "with_qc") && nrow(sc) == 15 &&
        isTRUE(all.equal(sc$x, unname(pr$x[sc$id, 1]))) &&
        isTRUE(all.equal(sc$y, unname(pr$x[sc$id, 2]))))
check("[alignment] each sample keeps its own group",
      all(sc$name == sm[sc$id, "condition"]))

# ---- 5. Per-figure validation, independent of each other -------------------
fig <- function(f, nm = "with_qc") { p <- qcv_payload("both"); p$qc_views[[nm]] <- f(p$qc_views[[nm]]); prep(p) }
r <- fig(function(v) { v["pca_object"] <- list(NULL); v })
check("[figure] PCA NULL: PCA plots disabled, distances and heatmap kept, view usable",
      ok_view(r$q, "with_qc") && !is.null(probs(r$q, "with_qc")$pca12) &&
        is.null(probs(r$q, "with_qc")$dist) && is.null(probs(r$q, "with_qc")$hm))
r <- fig(function(v) { rownames(v$pca_object$x)[1] <- "ZZZ"; v })
check("[figure] PCA of other samples: PCA disabled, distances kept",
      !is.null(probs(r$q, "with_qc")$pca12) && is.null(probs(r$q, "with_qc")$dist))
r <- fig(function(v) { v$pca_scores$sample[1] <- "ZZZ"; v })
check("[figure] pca_scores$sample not the view's samples: PCA disabled",
      !is.null(probs(r$q, "with_qc")$pca12) && is.null(probs(r$q, "with_qc")$dist))
r <- fig(function(v) { v$pca_object$x <- v$pca_object$x[, 1:2]; v })
check("[figure] only two PCs: PC1 vs PC2 drawn, PC1 vs PC3 explained",
      is.null(probs(r$q, "with_qc")$pca12) && !is.null(probs(r$q, "with_qc")$pca13))
r <- fig(function(v) { v$pca_object <- list(x = v$pca_object$x); v })
check("[figure] pca_object not a prcomp: PCA disabled, distances kept",
      !is.null(probs(r$q, "with_qc")$pca12) && is.null(probs(r$q, "with_qc")$dist))
r <- fig(function(v) { v["samples_hm"] <- list(NULL); v })
check("[figure] stored heatmap NULL: interactive heatmap and PCA kept",
      !is.null(probs(r$q, "with_qc")$hm) && is.null(probs(r$q, "with_qc")$dist) &&
        is.null(probs(r$q, "with_qc")$pca12))
r <- fig(function(v) { v["sample_dist"] <- list(NULL); v["sample_dist_n_features"] <- list(NULL); v })
check("[figure] sample_dist NULL: PCA kept, distance message",
      !is.null(probs(r$q, "with_qc")$dist) && is.null(probs(r$q, "with_qc")$pca12) &&
        grepl("not available", probs(r$q, "with_qc")$dist))
r <- fig(function(v) { v["pca_3d"] <- list(NULL); v })
check("[figure] 3D PCA NULL: message, no fallback to the other view",
      !is.null(probs(r$q, "with_qc")$pca3d) && is.null(probs(r$q, "without_qc")$pca3d))

# Fewer than 10 samples: no 3D widget in the view, everything else drawn.
r <- prep(qcv_payload("both", b = qcv_base(n_bio = 6, n_pool = 2)))
check("[small] <10 samples: 3D message in both views, PCA and distances valid",
      !is.null(probs(r$q, "without_qc")$pca3d) && !is.null(probs(r$q, "with_qc")$pca3d) &&
        is.null(probs(r$q, "with_qc")$pca13) && is.null(probs(r$q, "with_qc")$dist))

# ---- 6. Distance matrix validation -----------------------------------------
d0 <- qcv_payload("both")$qc_views$with_qc$sample_dist
ids0 <- rownames(d0)
bad_d <- list(
  "not numeric"   = matrix(as.character(d0), nrow(d0), dimnames = dimnames(d0)),
  "not square"    = d0[, -1],
  "no labels"     = unname(d0),
  "labels differ" = { x <- d0; colnames(x)[1:2] <- colnames(x)[2:1]; x },
  "other samples" = { x <- d0; dimnames(x) <- list(sub("S1$", "S99", ids0), sub("S1$", "S99", ids0)); x },
  "NA value"      = { x <- d0; x[1, 2] <- x[2, 1] <- NA; x },
  "Inf value"     = { x <- d0; x[1, 2] <- x[2, 1] <- Inf; x },
  "asymmetric"    = { x <- d0; x[1, 2] <- x[1, 2] + 1; x },
  "diagonal"      = { x <- d0; x[1, 1] <- 0.5; x },
  "negative"      = { x <- d0; x[1, 2] <- x[2, 1] <- -1; x }
)
for (nm in names(bad_d)) {
  check(sprintf("[dist] %s: refused", nm), !is.null(metab_qc_dist_problem(bad_d[[nm]], ids0)))
}
check("[dist] valid matrix and tiny numerical noise accepted",
      is.null(metab_qc_dist_problem(d0, ids0)) &&
        is.null(metab_qc_dist_problem({ x <- d0; x[1, 2] <- x[1, 2] + 1e-13; x[3, 3] <- 1e-14; x }, ids0)))
check("[dist] rows in another order than the sample table are accepted (matched by ID)",
      is.null(metab_qc_dist_problem(d0[rev(ids0), rev(ids0)], ids0)))
r <- fig(function(v) { v$sample_dist[1, 2] <- v$sample_dist[1, 2] + 1; v })
check("[dist] invalid matrix in a view: heatmap disabled, PCA kept",
      !is.null(probs(r$q, "with_qc")$dist) && is.null(probs(r$q, "with_qc")$pca12) &&
        is.null(probs(r$q, "with_qc")$pca3d))
check("[n_features] valid count kept; invalid counts dropped",
      identical(metab_qc_dist_n_features(39), 39L) && is.null(metab_qc_dist_n_features(0)) &&
        is.null(metab_qc_dist_n_features(2.5)) && is.null(metab_qc_dist_n_features(NA)) &&
        is.null(metab_qc_dist_n_features("39")) && is.null(metab_qc_dist_n_features(c(1, 2))))
r <- prep(qcv_payload("both"))
check("[n_features] exported count reaches the view", identical(r$q$views$with_qc$n_features, 39L))

# ---- 7. Interactive heatmap: exported values, labels, order ----------------
v <- qcv_payload("both")$qc_views$with_qc
hz <- traces(metab_qc_dist_heatmap(v$sample_dist, hm = v$samples_hm))[[1]]
stored_ord <- v$samples_hm$tree_row$labels[v$samples_hm$tree_row$order]
zm <- zmat(hz$z, length(hz$y))
check("[heatmap] labels follow the stored heatmap's clustering order",
      identical(plain(hz$x), stored_ord) && identical(plain(hz$y), stored_ord))
check("[heatmap] values are the exported distances, unchanged, 15 x 15",
      all(dim(zm) == c(15, 15)) && isTRUE(all.equal(zm, unname(v$sample_dist[stored_ord, stored_ord]))))
check("[heatmap] hover names the Euclidean distance",
      grepl("Euclidean distance: %{z:.2f}", hz$hovertemplate, fixed = TRUE))
# Stored order mapped by ID even when the matrix rows are in another order.
dperm <- v$sample_dist[rev(rownames(v$sample_dist)), rev(rownames(v$sample_dist))]
hz2 <- traces(metab_qc_dist_heatmap(dperm, hm = v$samples_hm))[[1]]
zm2 <- zmat(hz2$z, length(hz2$y))
check("[heatmap] stored order mapped by sample ID, not by position",
      identical(plain(hz2$x), stored_ord) && isTRUE(all.equal(zm2, unname(v$sample_dist[stored_ord, stored_ord]))))
# Without a stored heatmap: complete-linkage clustering of the distances.
hz3 <- traces(metab_qc_dist_heatmap(v$sample_dist, hm = NULL))[[1]]
hc_ord <- rownames(v$sample_dist)[stats::hclust(stats::as.dist(v$sample_dist), "complete")$order]
check("[heatmap] no stored heatmap: complete-linkage order of the exported distances",
      identical(plain(hz3$x), hc_ord))
# Stored heatmap of other samples: its order is not used.
o <- metab_qc_dist_order(v$samples_hm, v$sample_dist[1:5, 1:5])
check("[heatmap] stored order of other samples is ignored", identical(o$source, "computed"))

# ---- 8. PCA: populations, explained variance, colours ---------------------
r <- prep(qcv_payload("both"))
pca_of <- function(q, nm, pcx, pcy) {
  e <- q$views[[nm]]$env
  make_pca_plotly(e, pcx, pcy, pca = get("pca_object", envir = e), color_levels = q$color_levels)
}
for (nm in c("without_qc", "with_qc")) {
  pr <- get("pca_object", envir = r$q$views[[nm]]$env)
  pv <- 100 * pr$sdev^2 / sum(pr$sdev^2)
  for (pcs in list(c(1, 2), c(1, 3))) {
    pl <- pca_of(r$q, nm, pcs[1], pcs[2])
    b <- plotly::plotly_build(pl)
    sc <- scores_of(pl)
    exp_ids <- rownames(get("sample_meta", envir = r$q$views[[nm]]$env))
    check(sprintf("[pca %s PC%d/PC%d] the view's own samples and scores", nm, pcs[1], pcs[2]),
          setequal(sc$id, exp_ids) && nrow(sc) == length(exp_ids) &&
            isTRUE(all.equal(sc$x, unname(pr$x[sc$id, pcs[1]]))) &&
            isTRUE(all.equal(sc$y, unname(pr$x[sc$id, pcs[2]]))))
    check(sprintf("[pca %s PC%d/PC%d] explained variance from the view's own sdev", nm, pcs[1], pcs[2]),
          identical(title_of(b$x$layout$xaxis$title),
                    sprintf("PC%d: %1.2f%% of variance", pcs[1], pv[pcs[1]])) &&
            identical(title_of(b$x$layout$yaxis$title),
                      sprintf("PC%d: %1.2f%% of variance", pcs[2], pv[pcs[2]])))
  }
}
check("[pca] the two views are different fits (different PC1 variance)",
      {
        a1 <- get("pca_object", envir = r$q$views$without_qc$env)$sdev
        a2 <- get("pca_object", envir = r$q$views$with_qc$env)$sdev
        abs(a1[1]^2 / sum(a1^2) - a2[1]^2 / sum(a2^2)) > 1e-6
      })
col_by_group <- function(pl) {
  sc <- scores_of(pl)
  tapply(sc$color, sc$name, function(x) x[1])
}
c_wo <- col_by_group(pca_of(r$q, "without_qc", 1, 2))
c_w  <- col_by_group(pca_of(r$q, "with_qc", 1, 2))
check("[colours] built traces: each group has the same colour in both views",
      all(c("A", "B") %in% names(c_wo)) && identical(c_wo[c("A", "B")], c_w[c("A", "B")]) &&
        !c_w[["Pool"]] %in% c_wo)
# Without color_levels the with-QC view's colours would depend on its own level
# order; with a Pool sample first that would recolour A and B.
p <- qcv_payload("both")
sm <- p$qc_views$with_qc$sample_meta
p$qc_views$with_qc$sample_meta <- sm[c(13:15, 1:12), ]
r2 <- prep(p)
c_w2 <- col_by_group(pca_of(r2$q, "with_qc", 1, 2))
check("[colours] still consistent when the pooled samples come first in the metadata",
      identical(c_wo[c("A", "B")], c_w2[c("A", "B")]))
e2 <- r2$q$views$with_qc$env
c_w2_default <- col_by_group(make_pca_plotly(e2, 1, 2, pca = get("pca_object", envir = e2)))
check("[colours] (sensitivity) without color_levels those colours would differ",
      !identical(c_wo[c("A", "B")], c_w2_default[c("A", "B")]))

# ---- 9. Shared helpers: outputs unchanged for other callers -----------------
build_json <- function(p) {
  b <- plotly::plotly_build(p)$x
  as.character(jsonlite::toJSON(list(b$data, b$layout), auto_unbox = TRUE, digits = NA, null = "null",
                                  force = TRUE))
}
old_src <- tryCatch(system2("git", c("show", "437dc5e:functions_shiny.R"), stdout = TRUE, stderr = FALSE),
                    error = function(e) NULL, warning = function(w) NULL)
if (is.null(old_src) || !length(old_src)) {
  cat("SKIP [shared] reference implementation (git commit 437dc5e) not available\n")
} else {
  old <- new.env()
  ex <- parse(text = old_src, keep.source = FALSE)
  keep <- vapply(ex, function(x) is.call(x) && identical(x[[1]], as.name("<-")) &&
                   as.character(x[[2]]) %in% c("make_pca_plotly", "make_sample_correlation_heatmap_plotly",
                                               "get_pca_aesthetics"), logical(1))
  for (x in ex[keep]) eval(x, old)
  set.seed(3)
  m <- matrix(rnorm(200), 20, dimnames = list(paste0("f", 1:20), paste0("X", 1:10)))
  check("[shared] make_sample_correlation_heatmap_plotly output identical to before",
        identical(build_json(make_sample_correlation_heatmap_plotly(m)),
                  build_json(old$make_sample_correlation_heatmap_plotly(m))))
  for (shape in list(NULL, "batch")) {
    e <- new.env(parent = emptyenv())
    list2env(qcv_payload("both"), e); apply_sample_meta_aes(e)
    if (!is.null(shape)) assign("shape", shape, envir = e)
    for (pcs in list(c(1, 2), c(1, 3))) {
      check(sprintf("[shared] make_pca_plotly default output identical to before (shape %s, PC%d/PC%d)",
                    if (is.null(shape)) "none" else shape, pcs[1], pcs[2]),
            identical(build_json(make_pca_plotly(e, pcs[1], pcs[2])),
                      build_json(old$make_pca_plotly(e, pcs[1], pcs[2]))))
    }
    check("[shared] make_pca_plotly with a supplied pca: identical to before",
          identical(build_json(make_pca_plotly(e, 1, 2, pca = e$pca_object)),
                    build_json(old$make_pca_plotly(e, 1, 2, pca = e$pca_object))))
  }
}

# ---- 10. App: UI, server, cache, isolation, legacy --------------------------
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
out_state <- function(x) tryCatch({ force(x); "ok" }, error = function(e)
  if (inherits(e, c("shiny.silent.error", "validation"))) "msg" else conditionMessage(e))
run_server <- function(a, expr) {
  res <- NULL
  old <- setwd(a$dir); on.exit(setwd(old))
  shiny::testServer(a$app_server, { res <<- eval(expr) })
  res
}
json_traces <- function(json) jsonlite::fromJSON(json, simplifyVector = FALSE)$x$data
json_scores <- function(json) {
  do.call(rbind, lapply(json_traces(json), function(t) {
    if (is.null(t$x) || is.null(t$text)) return(NULL)
    txt <- unlist(t$text)
    data.frame(id = sub("<br>.*$", "", sub("^Sample: ", "", txt)),
               x = as.numeric(unlist(t$x)), y = as.numeric(unlist(t$y)),
               name = sub("<br.*$", "", t$name %||% NA),
               color = as.character(unlist(t$marker$color))[1],
               stringsAsFactors = FALSE)
  }))
}
DS_IDS <- c("metab_pca_3d_ui", "metab_pca_pc1_pc2_plot", "metab_pca_pc1_pc3_plot",
            "metab_sample_corr_heatmap")

p_both <- qcv_payload("both")
a <- load_app(list(metabolomics = p_both))
check("[app both] starts without warnings", length(startup_warnings(a)) == 0)
check("[app both] UI has the selector and stored-heatmap placeholders",
      all(vapply(c("metab_qc_view_selector", "metab_qc_view_info", "metab_samples_hm_ui",
                   "metab_sample_dist_note"), function(i) grepl(sprintf("id=\"%s\"", i), a$html,
                                                               fixed = TRUE), TRUE)))
canon_before <- as.list(a$g$metabolomics_env, all.names = TRUE)
res <- run_server(a, quote({
  snap <- function() list(
    pc12 = json_scores(output$metab_pca_pc1_pc2_plot),
    pc13 = json_scores(output$metab_pca_pc1_pc3_plot),
    p3d  = output$metab_pca_3d_ui,
    hm   = json_traces(output$metab_sample_corr_heatmap)[[1]],
    info = as.character(output$metab_qc_view_info$html),
    sel  = as.character(output$metab_qc_view_selector$html),
    stat = out_state(output$metab_samples_hm_static))
  s0 <- snap()
  session$setInputs(metab_qc_view = "with_qc");    s1 <- snap()
  session$setInputs(metab_qc_view = "without_qc"); s2 <- snap()
  session$setInputs(metab_qc_view = "with_qc");    s3 <- snap()
  list(s0 = s0, s1 = s1, s2 = s2, s3 = s3)
}))
ids_wo <- rownames(p_both$qc_views$without_qc$sample_meta)
ids_w  <- rownames(p_both$qc_views$with_qc$sample_meta)
check("[app both] default view is without pooled QC (selector shows both labels)",
      setequal(res$s0$pc12$id, ids_wo) && grepl("Without pooled-QC", res$s0$sel) &&
        grepl("Including pooled-QC", res$s0$sel) && grepl("checked", res$s0$sel))
check("[app both] info: separate-fit note and the selected view's counts",
      grepl("separate PCA fits", res$s0$info) && grepl("Without pooled-QC: 12 samples, 0 pooled QC.", res$s0$info, fixed = TRUE) &&
        grepl("Including pooled-QC: 15 samples, 3 pooled QC.", res$s1$info, fixed = TRUE))
check("[app both] switching to with_qc: every output shows the with-QC population",
      setequal(res$s1$pc12$id, ids_w) && setequal(res$s1$pc13$id, ids_w) &&
        grepl("MARK-3D-WITH\"", res$s1$p3d, fixed = TRUE) &&
        setequal(unlist(res$s1$hm$x), ids_w))
check("[app both] switching back and forth: no stale cached output",
      identical(res$s0, res$s2) && identical(res$s1, res$s3) &&
        setequal(unlist(res$s2$hm$x), ids_wo) && grepl("MARK-3D-WITHOUT", res$s2$p3d, fixed = TRUE) &&
        !grepl("MARK-3D-CANONICAL", paste(res$s0$p3d, res$s1$p3d)))
check("[app both] heatmap values are the exported matrix of the selected view",
      {
        z <- matrix(unlist(res$s1$hm$z), nrow = length(res$s1$hm$y), byrow = TRUE)
        o <- unlist(res$s1$hm$x)
        isTRUE(all.equal(z, unname(p_both$qc_views$with_qc$sample_dist[o, o]), tolerance = 1e-6))
      })
check("[app both] the stored heatmap draws in both views", res$s0$stat == "ok" && res$s1$stat == "ok")
check("[app both] PCA colours of A and B equal in both views (built output)",
      {
        cw <- tapply(res$s0$pc12$color, res$s0$pc12$name, `[`, 1)
        cq <- tapply(res$s1$pc12$color, res$s1$pc12$name, `[`, 1)
        identical(cw[c("A", "B")], cq[c("A", "B")])
      })
check("[app both] metabolomics_env unchanged after switching views",
      identical(canon_before, as.list(a$g$metabolomics_env, all.names = TRUE)))
# A second session starting on the other view (shared app cache).
res2 <- run_server(a, quote({
  session$setInputs(metab_qc_view = "with_qc")
  s1 <- list(pc12 = json_scores(output$metab_pca_pc1_pc2_plot),
             hm = json_traces(output$metab_sample_corr_heatmap)[[1]])
  session$setInputs(metab_qc_view = "without_qc")
  s0 <- list(pc12 = json_scores(output$metab_pca_pc1_pc2_plot),
             hm = json_traces(output$metab_sample_corr_heatmap)[[1]])
  list(s0 = s0, s1 = s1)
}))
check("[app both] second session: same outputs per view, no cross-session staleness",
      identical(res2$s1$pc12, res$s1$pc12) && identical(res2$s0$pc12, res$s0$pc12) &&
        identical(res2$s1$hm, res$s1$hm) && identical(res2$s0$hm, res$s0$hm))
# The rest of the tab does not follow the view.
res3 <- run_server(a, quote({
  d0 <- out_state(output$metab_density_plot)
  session$setInputs(metab_qc_view = "with_qc")
  list(d0 = d0, sel = metab_view())
}))
check("[app both] view selection is local to this sub-tab (reactive only here)",
      identical(res3$sel, "with_qc"))

# Single-view, none and per-figure payloads in the app.
for (sc in c("no_qc", "before_norm", "conflict", "none")) {
  a <- load_app(list(metabolomics = qcv_payload(sc)))
  st <- run_server(a, quote(list(
    sel = tryCatch(output$metab_qc_view_selector, error = function(e) NULL), info = as.character(output$metab_qc_view_info$html),
    st = vapply(DS_IDS, function(i) out_state(output[[i]]), ""),
    pc = tryCatch(json_scores(output$metab_pca_pc1_pc2_plot), error = function(e) NULL))))
  shown <- metab_qc_views_prepare(a$g$metabolomics_env)$available
  check(sprintf("[app %s] no selector; notes shown; no error", sc),
        is.null(st$sel) && length(startup_warnings(a)) == 0 &&
          all(st$st %in% c("ok", "msg")) && nzchar(st$info))
  if (sc == "none") {
    check("[app none] every plot gives a message; canonical PCA not substituted",
          all(st$st == "msg") && grepl("not available", st$info))
  } else {
    exp_ids <- rownames(qcv_payload(sc)$qc_views[[shown]]$sample_meta)
    check(sprintf("[app %s] the usable view is drawn and labelled", sc),
          setequal(st$pc$id, exp_ids) &&
            grepl(METAB_QC_VIEW_LABELS[[shown]], st$info, fixed = TRUE) &&
            all(st$st[c("metab_pca_pc1_pc2_plot", "metab_sample_corr_heatmap")] == "ok"))
  }
}

p <- qcv_payload("both")
p$qc_views$with_qc["samples_hm"] <- list(NULL)
p$qc_views$with_qc$pca_object <- "broken"
p$qc_views$without_qc["sample_dist"] <- list(NULL)
p$qc_views$without_qc["sample_dist_n_features"] <- list(NULL)
a <- load_app(list(metabolomics = p))
st <- run_server(a, quote({
  w0 <- c(vapply(DS_IDS, function(i) out_state(output[[i]]), ""),
          static = out_state(output$metab_samples_hm_static))
  session$setInputs(metab_qc_view = "with_qc")
  w1 <- c(vapply(DS_IDS, function(i) out_state(output[[i]]), ""),
          static = out_state(output$metab_samples_hm_static))
  list(w0 = w0, w1 = w1)
}))
check("[app figures] without_qc: no distances -> heatmap message, PCA and 3D drawn",
      identical(unname(st$w0), c("ok", "ok", "ok", "msg", "ok")))
check("[app figures] with_qc: broken PCA and no stored heatmap -> messages, distances drawn",
      identical(unname(st$w1), c("ok", "msg", "msg", "ok", "msg")))

# Legacy payloads.
for (case in list(list("with QC in canonical", qcv_legacy_payload(TRUE)),
                  list("without QC in canonical", qcv_legacy_payload(FALSE)),
                  list("NULL qc_views", qcv_legacy_payload(TRUE, set_null = TRUE)))) {
  a <- load_app(list(metabolomics = case[[2]]))
  env <- a$g$metabolomics_env
  r <- run_server(a, quote(list(
    sel = tryCatch(output$metab_qc_view_selector, error = function(e) NULL), info = as.character(output$metab_qc_view_info$html),
    hm_ui = as.character(output$metab_samples_hm_ui$html),
    st = c(vapply(DS_IDS, function(i) out_state(output[[i]]), ""),
           s1 = out_state(output$metab_samples_hm_static),
           s2 = out_state(output$metab_samples_hm_w_qc_static)),
    pc = json_scores(output$metab_pca_pc1_pc2_plot),
    hm = json_traces(output$metab_sample_corr_heatmap)[[1]],
    p3d = output$metab_pca_3d_ui)))
  tag <- sprintf("[legacy %s]", case[[1]])
  check(paste(tag, "no selector; note says separate QC views are not available in this payload"),
        is.null(r$sel) && grepl("not available in this payload", r$info) &&
          !grepl("older|old payload", r$info, ignore.case = TRUE))
  check(paste(tag, "canonical PCA and 3D unchanged"),
        setequal(r$pc$id, rownames(case[[2]]$sample_meta)) &&
          grepl("MARK-3D-CANONICAL", r$p3d, fixed = TRUE) && all(r$st == "ok"))
  check(paste(tag, "interactive heatmap as before: canonical expr_norm, name-filtered"),
        setequal(unlist(r$hm$x), colnames(env$expr_norm)) && !"QC_bio" %in% unlist(r$hm$x))
  check(paste(tag, "stored heatmaps shown with conservative labels"),
        grepl("Stored heatmap of all normalized samples (may include pooled-QC samples if retained through normalization)",
              r$hm_ui, fixed = TRUE) && grepl("samples_hm", r$hm_ui, fixed = TRUE))
}
p <- qcv_legacy_payload(TRUE); p$samples_hm <- NULL; p$samples_hm_w_qc <- NULL
a <- load_app(list(metabolomics = p))
r <- run_server(a, quote(output$metab_samples_hm_ui))
check("[legacy no stored heatmaps] no stored section", is.null(r) || !nzchar(as.character(r$html)))

# Other omics tabs unaffected: no qc_views outputs or notes elsewhere, and the
# metabolomics tab absent leaves the app without errors.
a <- load_app(list())
check("[no metabolomics payload] starts without warnings; METAB_QC_VIEWS is legacy",
      length(startup_warnings(a)) == 0 && identical(a$g$METAB_QC_VIEWS$mode, "legacy"))

cat(sprintf("\n%d check(s) failed\n", length(failed)))
if (length(failed)) { cat(paste("-", failed), sep = "\n"); quit(status = 1) }

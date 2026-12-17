# Focused regression tests for the Mummichog "Download all Mummichog results
# (Excel)" button (optional payload field mummichog_results_xlsx). Synthetic data
# only. Run from the repository root:
#   Rscript tests/test_mummichog_all_results_xlsx.R
source("functions_shiny.R")

failed <- character(0)
check <- function(label, expr) {
  ok <- tryCatch(isTRUE(expr), error = function(e) {
    message("    error: ", conditionMessage(e)); FALSE })
  cat(if (ok) "PASS" else "FAIL", label, "\n")
  if (!ok) failed <<- c(failed, label)
}
make_env <- function(...) list2env(list(...), envir = new.env(parent = emptyenv()))

# Synthetic workbook bytes: ZIP magic + arbitrary content (the app never parses them).
wb_bytes <- c(as.raw(c(0x50, 0x4b, 0x03, 0x04)), as.raw(0:255), as.raw(c(0x00, 0xff)))

# ---- status helper: the payload contract ----
st <- mummichog_results_xlsx_status(make_env(mummichog_results_xlsx = wb_bytes))
check("[status] valid raw bytes -> returned unchanged, no problem",
      identical(st$bytes, wb_bytes) && is.null(st$problem))
# Field present with a NULL value, built as global.R loads a payload: a list whose
# element is kept as NULL (`p[name] <- list(NULL)`; `p[[name]] <- NULL` would
# remove it), saved and read back as an .rds file, then list2env().
p_null <- list(expr_norm = matrix(1)); p_null["mummichog_results_xlsx"] <- list(NULL)
rds <- tempfile(fileext = ".rds"); saveRDS(p_null, rds); p_null <- readRDS(rds); unlink(rds)
env_null <- list2env(p_null, envir = new.env(parent = emptyenv()))
p_absent <- list(expr_norm = matrix(1))
env_absent <- list2env(p_absent, envir = new.env(parent = emptyenv()))
check("[fixture] NULL case: field present in the payload and the environment, value NULL",
      "mummichog_results_xlsx" %in% names(p_null) &&
      exists("mummichog_results_xlsx", envir = env_null, inherits = FALSE) &&
      is.null(get("mummichog_results_xlsx", envir = env_null)))
check("[fixture] absent case: field missing from the payload and the environment",
      !"mummichog_results_xlsx" %in% names(p_absent) &&
      !exists("mummichog_results_xlsx", envir = env_absent, inherits = FALSE))
st <- mummichog_results_xlsx_status(env_absent)
check("[status] field absent (older payload) -> no bytes, no problem",
      is.null(st$bytes) && is.null(st$problem))
st <- mummichog_results_xlsx_status(env_null)
check("[status] field NULL (no workbook written) -> no bytes, no problem",
      is.null(st$bytes) && is.null(st$problem))
st <- mummichog_results_xlsx_status(make_env(mummichog_results_xlsx = raw(0)))
check("[status] empty raw vector -> no bytes, problem named",
      is.null(st$bytes) && grepl("empty raw vector", st$problem, fixed = TRUE))
for (bad in list(data.frame(a = 1), "file.xlsx", 1:3, list(wb_bytes))) {
  st <- mummichog_results_xlsx_status(make_env(mummichog_results_xlsx = bad))
  check(sprintf("[status] unexpected type [%s] -> no bytes, class named", class(bad)[1]),
        is.null(st$bytes) && grepl(class(bad)[1], st$problem, fixed = TRUE))
}
check("[status] not an environment -> no bytes, no error",
      is.null(mummichog_results_xlsx_status(NULL)$bytes))

# ---- file name: fixed, never the selected contrast ----
check("[filename] fixed all-contrast name",
      identical(MUMMICHOG_ALL_RESULTS_FILENAME, "mummichog_all_contrasts_results.xlsx"))

# ---- tab visibility unchanged: the workbook alone never shows the tab ----
check("[visibility] workbook without contrasts -> tab still hidden",
      !mummichog_data_available_env(make_env(mummichog_results_xlsx = wb_bytes)))

# ---- server wiring (button + download) ----
if (all(vapply(c("shiny", "DT", "plotly"), requireNamespace, logical(1), quietly = TRUE))) {
  # testServer() quotes its body, so it is called directly with this app function.
  wire_app <- function(env) function(input, output, session)
    wire_mummichog(session, input, output, env, "mm")
  html_of <- function(x) if (is.null(x)) "" else paste(unlist(x), collapse = " ")

  shiny::testServer(wire_app(make_env(mummichog_results_xlsx = wb_bytes)), {
    h <- html_of(output$mm_all_results_ui)
    check("[ui] valid bytes -> button with label and note",
          grepl("download_mm_all_results", h, fixed = TRUE) &&
          grepl("Download all Mummichog results (Excel)", h, fixed = TRUE) &&
          grepl("Includes all contrasts, ORA, GSEA and summary results.", h, fixed = TRUE))
    f <- output$download_mm_all_results
    check("[download] byte-for-byte identical to the payload workbook",
          identical(readBin(f, what = "raw", n = file.info(f)$size), wb_bytes))
    check("[download] file name is the fixed all-contrast name",
          identical(basename(f), MUMMICHOG_ALL_RESULTS_FILENAME))
  })
  # With a real contrast selected, the per-contrast download follows it while the
  # all-results file name and bytes stay the same.
  df <- function(...) data.frame(..., check.names = FALSE, stringsAsFactors = FALSE)
  entry <- list(title = "T", subtitle = "S", summary_table = NULL,
                ora_table = df(Pathway = "PW1", Overlap = 1, "Pathway size" = 5,
                               p.value = 0.01, "adj.p Holm FET" = 0.02),
                gsea_table = NULL, p_cutoff = 0.05)
  env_ct <- make_env(mummichog = list(A_vs_B = entry), mummichog_results_xlsx = wb_bytes)
  check("[visibility] contrast present -> tab shown as before", mummichog_data_available_env(env_ct))
  shiny::testServer(wire_app(env_ct), {
    session$setInputs(mm_contrast = "A_vs_B")
    f_ora <- output$download_mm_ora_table
    f2 <- output$download_mm_all_results
    check("[download] per-contrast download follows the selected contrast",
          grepl("A_vs_B", basename(f_ora), fixed = TRUE))
    check("[download] all-results file independent of the selected contrast",
          identical(basename(f2), MUMMICHOG_ALL_RESULTS_FILENAME) &&
          identical(readBin(f2, what = "raw", n = file.info(f2)$size), wb_bytes))
  })
  for (case in list(list("absent", env_absent),
                    list("NULL", env_null),
                    list("empty raw", make_env(mummichog_results_xlsx = raw(0))),
                    list("data.frame", make_env(mummichog_results_xlsx = data.frame(a = 1))))) {
    msgs <- character(0)
    withCallingHandlers(shiny::testServer(wire_app(case[[2]]), {
      check(sprintf("[ui] %s -> no button", case[[1]]),
            !grepl("download_mm_all_results", html_of(output$mm_all_results_ui), fixed = TRUE))
      check(sprintf("[download] %s -> error, no file", case[[1]]),
            tryCatch({ output$download_mm_all_results; FALSE }, error = function(e) TRUE))
    }), message = function(m) {
      if (grepl("Mummichog all-results download", conditionMessage(m), fixed = TRUE))
        msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    })
    expected <- if (case[[1]] %in% c("absent", "NULL")) 0L else 1L
    check(sprintf("[log] %s -> %d console message(s)", case[[1]], expected), length(msgs) == expected)
  }
} else cat("SKIP server wiring checks (shiny/DT/plotly not installed)\n")

if (length(failed)) { cat("\n", length(failed), "check(s) failed\n"); quit(status = 1) }
cat("\nAll checks passed\n")

# CLAUDE.md — Multiomics Explorer

Shared instructions for every developer and AI coding assistant working on
Multiomics Explorer. Read this file completely before changing anything. It assumes
no prior knowledge of the project. `README.md` covers installation and the formats
of the files in `data/`; this file covers architecture and development rules.

**Rule levels**
- **MUST / MUST NOT** — mandatory. Exceptions require explicit approval.
- **SHOULD** — strong recommendation; deviate only with a stated reason.
- **Convention** — how the project currently works; follow it where practical.

---

## 1. What Multiomics Explorer is

Multiomics Explorer is an R Shiny web application that presents a researcher's
**pre-computed** multi-omics results: RNA-seq, Proteomics and Metabolomics, with
MultiOmics and Lipidomics modules under development.

- The application does **not** run the primary bioinformatics analysis. Upstream
  analysis pipelines (a separate project) produce one `.rds` **payload** per omics
  type; the app loads, displays and lets users explore them.
- The same code serves every researcher. Everything researcher-specific lives in
  `data/` and is never committed.
- **Shared architecture and consistency between omics tabs are intentional design
  principles**, not accidents of the current implementation. They MUST be preserved
  as the application grows (§9).

## 2. Two kinds of development — decide first

Before any task, determine which kind it is. If unclear, **ask the developer**.

**A. Generic application development** (may be proposed to the public repository):
new shared functionality, new omics types, the MultiOmics tab, new analyses or
visualizations, improvements to shared functionality, general bug fixes.
- MUST keep the application generic and backward compatible, preserve the shared
  architecture and keep omics tabs consistent.
- MUST NOT hard-code researcher-specific assumptions in shared code: researcher or
  project names, organism-specific assumptions (unless scientifically required),
  condition / factor / level names, fixed numbers of groups, samples or contrasts,
  feature IDs, machine-specific paths, or anything derived from one dataset. Read
  these from the payload, metadata, configuration or function parameters.

**B. Researcher-specific customization** (stays in the researcher's local copy):
changing the top-level tab structure, showing several datasets of the same omics
type (e.g. several metabolomics datasets as separate tabs), researcher-specific
analyses, visualizations or UI.
- Does not need to preserve the generic structure, but SHOULD still reuse existing
  shared functions where practical.
- MUST NOT be submitted to the public repository as-is. A generic improvement found
  during such work may be proposed separately as a generic change.

## 3. Technology and requirements

- **R:** developed and tested with R 4.5 on Windows. The code uses the native pipe
  `|>`, so R ≥ 4.1 is the theoretical minimum; versions below 4.5 have **not** been
  tested, and current package versions may require a newer R.
- **Shiny two-file mode:** `ui.R` + `server.R`, with `global.R` loaded first. There is
  intentionally no `app.R`.
- **Packages loaded at startup** (`global.R`): `shiny`, `shinythemes`, `bslib`,
  `shinycssloaders`, `DT`, `ggplot2`, `plotly`, `heatmaply`, `pheatmap`,
  `RColorBrewer`, `dplyr`, `writexl`, `openxlsx`, `grid`, `bcrypt`.
  Needed for specific views: `DESeq2` (RNA-seq volcano/MA), `limma`
  (Proteomics/Metabolomics volcano/MA), `ggridges` (enrichment ridge plot);
  optional: `patchwork`. Installation commands: `README.md` → Requirements.

## 4. Repository structure

| Path | Responsibility |
|---|---|
| `global.R` | Libraries, authentication settings, `source("functions_shiny.R")`, reads `data/` inputs, loads payloads into per-omics environments, decides which tabs are shown |
| `ui.R` | User interface only. Generic content only — it is sent to the browser before authentication |
| `server.R` | `app_server()` contains all application logic; `server()` at the end is the authentication gate |
| `functions_shiny.R` | All reusable logic: data access, plot/table builders, availability checks and the `wire_*()` functions that implement each sub-tab |
| `www/` | Generic static images. Publicly downloadable — never put data here |
| `data/*.example.*` | Synthetic templates for the local researcher files (see README) |
| `README.md` | Installation, local setup, `data/` file formats, troubleshooting |

## 5. Architecture

This section describes the **current implementation**. It may evolve; the mandatory
development principles that every change must respect are in §8–§12.

### 5.1 Startup and data loading (`global.R`)
1. Load packages and authentication constants; `source("functions_shiny.R")`.
2. Read `data/home_info.txt` (required) and the optional tab-delimited text inputs
   (`experiment_design.txt`, `Matching_genes_proteins.txt`, the Data & Files manifest).
   All tabular inputs are **tab-delimited UTF-8 TXT** read by `read_input_txt()`.
   There are no Excel inputs (Excel is used only for downloads).
3. Payload file names are fixed and defined once in `PAYLOAD_FILES`:
   `data/shiny_payload_<rnaseq|proteomics|metabolomics|lipidomics|multiomics>.rds`.
   Each existing RNA-seq / Proteomics / Metabolomics payload is loaded with
   `list2env(readRDS(...))` into `rnaseq_env`, `proteomics_env` or `metabolomics_env`.
   The Lipidomics payload goes through `load_lipid_payload()` into `lipidomics_env`:
   reading, validation (`validate_lipid_payload()`) and loading are guarded, and any
   problem is kept in `LIPID_PAYLOAD_PROBLEMS`, shown in the tab instead of results,
   so a bad file never stops the app or another tab.
4. `apply_sample_meta_aes(env)` resolves the sample-ID column and the experimental
   design aesthetics (`env$color`, `env$shape`, `env$group`) from `sample_meta`.
5. Metabolomics only: samples whose names contain "QC" are removed from the
   expression matrices and `expr_long` used for display (`sample_meta` is kept whole
   because the stored PCA was computed on all samples). Then
   `metab_qc_views_prepare()` reads the optional `qc_views` block into
   `METAB_QC_VIEWS` (one isolated environment per usable view; `metabolomics_env`
   is not changed). The name filter is not used for those views.
6. Tab visibility (`SHOW_TAB`) depends on **file existence only**:
   an omics tab appears when its payload file exists; MultiOmics appears when at least
   two of the four individual payloads exist. Missing analyses *inside* a payload are
   handled by each sub-tab's own "not available" message — a separate mechanism.

`ui.R` and `server.R` are sourced in **separate environments** that share only
`global.R`. `ui.R` must end with `ui <- ...` and `server.R` with
`server <- function(...)`.

### 5.2 How the pieces interact
- `ui.R` builds a `navbarPage`: Home · Experiment design · Data & Files · RNAseq ·
  Proteomics · Metabolomics · Lipidomics · MultiOmics. Each omics tab is wrapped in
  `if (SHOW_TAB$<omics>)`. Most sub-tab markup comes from helper functions
  (e.g. `enrichment_panel_ui()`, `keyword_search_panel_ui()`).
- `server.R` → `app_server()` calls the shared `wire_*()` functions once per omics,
  passing that omics' environment, an `id_prefix` (`rna_*`, `prot_*`, `metab_*`), the
  tab-set ID and labels. The wire functions create the outputs and observers.
- Plot and table builders in `functions_shiny.R` read only from the environment they
  are given; they never refer to a specific omics by name.
- Plots are interactive Plotly widgets; tables are `DT` tables; downloads use
  `writexl`/`openxlsx` or image export.

### 5.3 Omics tab anatomy and shared functions

| Sub-tab | Shared implementation |
|---|---|
| Exploratory Analyses — distributions, sample structure (PCA, correlation), DE volcano + MA | plot helpers; `plot_volcano_plotly_from_env()`, `plot_ma_plotly_from_env()` via `get_de_results_from_env()` |
| Stats results | `wire_stats_results()` |
| Clustering — Hierarchical, Partition, Binary Pattern | `wire_clustering()`; heatmap zoom → Multi-Explorer via `wire_heatmap_zoom_to_multi_gene_explorer()` |
| Enrichment — ORA / GSEA | `enrichment_panel_ui()` + `wire_enrichment()` (same code for all omics) |
| Mummichog — Metabolomics only | `mummichog_panel_ui()` + `wire_mummichog()` |
| Keyword Search | `keyword_search_panel_ui()` + `wire_keyword_search()` |
| Single-feature Explorer | `wire_gene_explorer()` (RNA-seq); `wire_protein_explorer()` (Proteomics and Metabolomics) |
| Multi-feature Explorer | `wire_multi_gene_explorer()` (all three) |
| Annotation tables in the Explorers | `wire_feature_annotation()` |
| Plot/table → Explorer navigation | `wire_click_to_explorer()`, `wire_multi_select_to_explorer()`, `wire_explorer_handoff()` |
| Downloads | `wire_downloads()` and per-feature download handlers |

Shared table helpers that keep tabs identical: `render_de_stats_dt()`,
`build_de_cutoffs_ui()`, `de_table_legend_html()`, `build_explorer_wide_df()`,
`render_explorer_wide_dt()`, `render_feature_annot_dt()`.
Availability checks: `hc_data_available_env()`, `partition_data_available_env()`,
`bp_data_available_env()`, `enrichment_data_available_env()`,
`mummichog_data_available_env()`, `keyword_search_status()`.

### 5.4 Legitimate differences between omics types
Passed as arguments — never hard-coded inside shared functions:
- DE backend: RNA-seq uses `DESeq2`; Proteomics uses `limma`;
  Lipidomics uses `"pipeline"` (the pipeline's `de_stats` columns and its
  `pass.<contrast>` calls; `de_model` is not used). Metabolomics uses
  `"pipeline"` when `de_stats` has those columns for the contrast, otherwise
  `limma` (older payloads; `metab_de_source()`).
- Feature-ID column in `de_stats`: `FeatureID` (RNA-seq), `Protein` (Proteomics),
  `feature_id` (Metabolomics); Proteomics statistics may carry an extra `imputs.`
  segment in column names (`linearFC.imputs.<contrast>`).
- Feature labels: Gene / Protein / Metabolite.
- Metabolomics: QC-sample removal; normalization shown as a read-only label.
  Data structure: optional with/without pooled-QC views (`qc_views`, §6, §11).
- Mummichog exists only for Metabolomics.

### 5.5 Module status
- RNA-seq, Proteomics, Metabolomics: currently supported; they continue to evolve.
- Enrichment: generic for all three omics; active only when the payload contains an
  `enrichment` component.
- MultiOmics: gene↔protein view (paired plots, combined tables, gene–protein
  correlation) driven by `data/Matching_genes_proteins.txt`; under development.
- Lipidomics: V1, under development. Reuses the Metabolomics layout (no Enrichment
  or Mummichog) plus "Lipid Class Analysis" and "Lipid Nomenclature Guide" sub-tabs;
  no QC filter (the payload holds the analysed samples; `qc_all_samples` is the
  all-samples QC view, in its own environment, used by the Data structure sub-tab
  only). Version policy: payload major version 2 (`LIPID_PAYLOAD_MAJOR`), any minor;
  keys added within 2.x are optional.

### 5.6 Authentication (behavior only)
On the team's Shiny Server an Appstream cookie check runs in `server()` before
`app_server()` starts; locally it is off (`Appstream authentication: OFF (local run)`).
- All application logic MUST be inside `app_server()`.
- MUST NOT use `shiny::stopApp()` for access control (it stops the app for all users).
- Researcher-specific content MUST NOT be written into `ui.R`; use an empty
  placeholder filled from `app_server()` (as done for the Home page).

## 6. Payload contract and compatibility

Payloads are lists saved with `saveRDS()`; each element becomes a variable in the
omics environment. There is no formal schema validator: the contract is defined by
the upstream export and by how the app reads each component. The classification
below reflects the current code.

**Initialization.** The payload file must contain a named list. Nothing else is
checked at load time; `sample_meta` is used, when present, to resolve the
experimental-design aesthetics.

**Core data — needed by most views of an omics tab.** These are read directly; a tab
without them is not meaningful and its views may fail.

| Component | Content / requirement |
|---|---|
| `sample_meta` | One row per sample; sample-ID column plus arbitrary design columns |
| `expr_raw`, `expr_norm` | Features × samples matrices; rownames = feature IDs, colnames = sample IDs |
| `expr_long` | Long-format expression for the distribution plots |

**View-specific — needed only by particular analyses or views.**

| Component | Needed by | Content / requirement |
|---|---|---|
| `pca_object`, `pca_3d` | Sample-structure views | Pre-computed PCA objects |
| `contrasts` | DE views, Stats results, Explorer DE tables, contrast-based sorting | Columns `Factor`, `Numerator`, `Denominator`, `Contrast_name` |
| `de_stats` | Explorer DE tables, sorting by significance / fold change | Feature-ID column (§5.4) + `linearFC.<contrast>`, `pvalue.<contrast>`, `padj.<contrast>` |
| `de_model` | Volcano and MA plots | RNA-seq: `DESeqDataSet`. limma omics: `MArrayLM` whose coefficient names equal `contrasts$Contrast_name` **exactly** (`topTable(coef = <Contrast_name>)`) |
| `padj_cutoff`, `log_fc_cutoff` | Volcano / MA significance colouring, DE tables | Numeric display thresholds |
| `de_summary`, `de_final_table`, `all_final_xlsx`, `de_final_xlsx` | Stats results (tables and Excel downloads) | Pre-formatted by the upstream pipeline |
| `de_expr_norm` | Clustering, selected-features heatmap | DE-filtered expression matrix |
| `clust_*` | Individual clustering views | Clustering results; each view checks its own inputs |

**Optional — features appear only when present.**

| Component | Effect |
|---|---|
| `feature_annot` | Annotation tables and Keyword Search. data.frame; **rownames = the feature IDs used in the expression matrices**; columns = annotation fields. May be missing or have zero columns |
| `enrichment` | Enrichment sub-tab. Requires `available = TRUE` and a `manifest` with `analysis`, `database`, `group`, `item`, `status`, `n_significant` |
| `mummichog` | Mummichog sub-tab (Metabolomics); one entry per contrast with result tables |
| `mummichog_results_xlsx` | "Download all Mummichog results (Excel)" button in the Mummichog sub-tab. Non-empty raw bytes of the pipeline's all-contrast workbook, written verbatim; `NULL` or absent → no button |
| `color`, `shape`, `group` | Pre-set design aesthetics (validated against `sample_meta`; inferred when absent) |
| `fc_cutoff`, `norm_method`, `chosen_norm` | Display defaults and labels |
| `de_rule` | Metabolomics (as Lipidomics): `use_adjusted_p` states whether the run's significance rule used the raw or the adjusted p-value; sets the Explorer's default significance mode. Missing → the app says the rule is not recorded (never inferred) |
| `qc_views` | Metabolomics Data structure: "Without pooled-QC" / "Including pooled-QC" selector. `list(qc_flag_column, qc_flag_value, without_qc, with_qc)`; each view has `status` (`available` / `no_qc_samples` (with_qc only) / `unavailable`), `reason`, `sample_meta` (rownames = sample IDs, logical `is_pooled_qc`, `in_pre`), `pca_object`, `pca_scores`, `pca_3d`, `samples_hm`, `sample_dist`, `sample_dist_n_features`; figure fields may be `NULL` on their own (pipeline contract 5.3). Missing / `NULL` → legacy Data structure display |

**Missing vs invalid data**
- A **missing optional** component (or an analysis that was not run) MUST be handled
  gracefully: a friendly "not available" message in that view only, without
  affecting unrelated functionality.
- **Invalid or malformed required data** MUST produce a clear, informative error or
  validation message that names the problem. It MUST NOT be silently ignored or
  produce misleading results (e.g. a plot drawn from mismatched IDs or contrasts).

**Compatibility rules** — payloads may come from different versions of the upstream
pipelines:
- **MUST** understand the existing contract before changing it.
- **MUST** treat new payload components as **optional** whenever possible.
- **MUST NOT** add a mandatory component unless genuinely necessary; report any
  unavoidable backward-compatibility limitation explicitly.
- **MUST NOT** rely on properties of the dataset you happen to be developing with
  (number of contrasts, groups, factor names, ID formats).
- **MUST NOT** modify the upstream pipeline as part of a Shiny task unless separately
  requested.

## 7. Running locally

```bash
git clone https://github.com/multiomics-center-Israel/Multiomics-Explorer.git
```
Create the local files from the examples (README → Quick start), then in R:
`shiny::runApp("path/to/Multiomics-Explorer")`.
- Without payloads only Home, Experiment design and Data & Files are shown. To work
  on an omics tab, place a payload you are authorized to use in `data/` under its
  standard name. Payloads MUST NOT be committed.
- Restart the app after changing payloads, `home_info.txt` or the matching table.

## 8. Protect existing functionality — MANDATORY

New functionality must never come at the expense of existing working functionality.
**A request to add a feature or fix a bug is not permission to redesign the
surrounding code.**

- Make the **smallest change** that accomplishes the task.
- Read the relevant code **and its call sites** before modifying it.
- Preserve existing functionality, architecture and behavior. Prefer targeted edits
  over rewriting functions, files or modules.
- MUST NOT delete an existing function — even if it appears unused — without
  explicit approval.
- MUST NOT remove features, controls, download options, navigation behavior or
  other functionality without explicit approval.
- MUST NOT rename functions or remove arguments without justification and explicit
  approval. MUST NOT change a function's interface or return structure without
  checking every caller; disruptive changes need approval.
- To extend a function, add **optional parameters with backward-compatible
  defaults** so existing call sites keep working.
- MUST NOT remove guards, error handling, validation or comments because their
  purpose is not obvious. Many unusual lines are deliberate (§11).
- MUST NOT perform unrelated refactoring, cleanup, formatting, renaming or
  restructuring. Do not silently fix unrelated issues — report them separately.
- Avoid new dependencies; adding a package requires approval.
- Broad, destructive or architectural changes require explicit approval **before**
  implementation.

A developer may approve implementation decisions within their own task. That is not
approval to integrate the change into the public repository: **the project
maintainer has final authority over what is accepted.**

## 9. Cross-omics consistency and shared functionality — MANDATORY

For every omics-related task, state which category applies:
1. **Specific to one omics type** — explain why it does not apply to the others.
2. **Applicable to several omics types** — list them.
3. **A change to shared functionality** — list every affected call site and tab.

**Before changing or adding functionality:** read the equivalent implementation in
the other omics tabs; search `functions_shiny.R` for existing functions and
components; check whether the functionality already exists elsewhere; find all call
sites of any shared function you will touch; decide which omics types should
support the change.

**Rules**
- Reuse existing shared functions; extend them through parameters rather than
  copying code per omics.
- MUST NOT create a new function duplicating existing functionality without first
  evaluating whether the existing one can be reused or safely extended. If a separate
  implementation is necessary, explain why.
- No omics-specific assumptions inside shared functions.
- Preserve legitimate scientific, statistical, biological and data-structure
  differences (§5.4).
- When changing a shared function, evaluate the impact on **every** call site and
  tab, and keep existing callers working.
- Consistency covers: layout and structure, plot appearance, table behavior
  (sorting, filtering, selection), terminology and labels, download buttons and
  formats, navigation between plots/tables/Explorers, handling of missing data and
  unavailable analyses, interactive controls.
- If a task is requested for one omics type but should apply to others, say so in
  the plan and **get approval before expanding the scope**.
- Do not force generalization that adds complexity or large out-of-scope changes.
  Propose refactoring of existing duplicated code separately.

The goal is maximum practical reuse and consistency — not uniformity at the expense
of scientific correctness or safe development.

## 10. Extending the application

Guiding principle: **implement only what is genuinely new; reuse the existing
infrastructure for everything else.** Do not add abstraction layers or extra
functions when a simpler implementation fits the existing architecture.

### 10.1 Adding a new omics type
1. Study the RNA-seq, Proteomics and Metabolomics implementations end to end
   (`global.R` loading, `ui.R` tab, `server.R` wiring).
2. Reuse the existing mechanisms: `PAYLOAD_FILES` / `SHOW_TAB` for loading and
   visibility, a dedicated environment, `apply_sample_meta_aes()`, and the shared
   `wire_*()` / `*_panel_ui()` functions with a new `id_prefix`.
3. Decide which existing analyses are **scientifically applicable**; an omics type
   need not support every analysis.
4. Identify legitimate differences (data structures, statistics, interpretation,
   visualization) and pass them as parameters.
5. Define the payload structure, aligned with §6, and agree it with the upstream
   pipeline owners.
6. Existing omics tabs MUST behave exactly as before.

Reuse, where applicable: data loading and availability checks, exploratory plots,
statistics tables, clustering, enrichment, annotation and Keyword Search, single and
multi-feature Explorers, plot/table rendering, downloads, navigation and selection,
missing-data handling. Do not build a parallel implementation without a justified
technical or scientific reason.

### 10.2 Adding a new analysis or feature
- Separate what is genuinely new from what can reuse existing UI, plots, tables,
  downloads, navigation, selection and error handling.
- **Preferred pattern** (SHOULD, when it fits): a `*_panel_ui(id_prefix)` + `wire_*()`
  pair in `functions_shiny.R`, one UI call in `ui.R` and one wiring call per omics in
  `server.R` inside `app_server()`. A small feature may fit directly into an existing
  helper instead — choose the simplest option consistent with the architecture.
- Consider whether it is useful to other omics types; parameterize when appropriate.
- Keep omics-specific scientific logic separate from generic application code.
- New payload components are optional (§6): their absence must not break anything.

### 10.3 Developing the MultiOmics tab
MultiOmics analyses may need different data structures, methods, visualizations and
interactions. That flexibility is allowed. Still:
- reuse generic UI and visualization helpers where applicable;
- keep application styling, terminology and user experience consistent;
- never change single-omics behavior as a side effect;
- avoid duplicating existing infrastructure, but do not force single-omics
  abstractions where they are not scientifically or technically appropriate.

## 11. Protected design decisions

These are intentional. Do not change them without approval.

**Explorer navigation and reactive ordering**
- Any flow that navigates to a single-feature Explorer and then pre-selects a
  feature writes the selection in a deferred observer with `priority = -100`.
  Otherwise the Explorer's own choice refresh can run last and clear the selection.
  Registration order is not a reliable substitute. New flows MUST follow this pattern.
- When updating a server-side selectize, always pass `choices` together with `selected`.
- Flows that **replace** a Multi-Explorer selection use its controller's `$set()`;
  flows that **append** use `$add()`.
- Wiring calls that need another sub-tab's controller are registered after it
  (e.g. Keyword Search, Enrichment and Mummichog after the Explorers).
- Every Plotly (event, source) pair used is pre-registered at the top of
  `app_server()`; register new sources there.

**Multi-feature Explorer**
- Maximum 100 features; page size 20. The selected-features heatmap uses the full
  selection and is unaffected by sorting and paging.

**Contrasts and DE**
- RNA-seq results use `DESeq2::results(dds, contrast = c(Factor, Numerator, Denominator))`.
  Do not rebuild coefficient names manually.
- limma volcano/MA require `de_model` coefficients named exactly as
  `contrasts$Contrast_name` (§6).

**Experimental design factors**
- Shared code reads design factors only from the resolved `env$color` / `env$shape`
  (never from guessed column names or hard-coded factor/level names).
- Partition "Cluster Profiles": with two valid factors, X-axis = `shape` and
  series = `color`; anything else falls back to the one-factor plot, never an error.

**Annotation and Keyword Search**
- Annotation tables read only `env$feature_annot`; rows are matched by its rownames.
- Keyword Search searches **every annotation column** (text and numeric), with no
  exclusions — even a column whose values look like IDs. It **never** searches the
  technical feature IDs (the rownames) themselves; without searchable annotation it
  shows an "unavailable" message rather than falling back to an ID search.
- Matching is case-insensitive literal substring (`tolower()` + `grepl(fixed = TRUE)`);
  search runs only on the Search button; minimum 2 characters; large result sets show
  a warning but are never truncated.
- `render_feature_annot_dt()` optional arguments (`selection`, `searching`, `escape`,
  `length_menu`) default to `NULL` so existing annotation tables stay unchanged.
- `escape = FALSE` in a DT table is allowed only after the content has been escaped by
  `build_keyword_highlight_df()`.

**Enrichment**
- One generic implementation for all omics types; availability is decided by
  `enrichment_data_available_env()`. Displays pipeline results; Shiny does not
  recompute enrichment statistics.

**Mummichog**
- Availability and plots are derived from the result tables only; stored plot objects
  in the payload are never read. Table row order comes from the pipeline. ORA uses the
  Holm-adjusted p-value (FWER — never label it FDR); GSEA uses FDR.

**Lipidomics** (contract: the pipeline's SHINY_PAYLOAD_HANDOFF.md, section 9)
- Significance shown is the pipeline's (`pass.<contrast> == 1`, direction by the sign
  of `linearFC`, as `lipid_de_direction()`); the app never derives it from
  `padj_cutoff`. User-moved Explorer cutoffs are exploratory; at the defaults the
  highlight equals the pipeline's calls. Tables and downloads keep the reported
  p-values; only the volcano draws p = 0 at the top of its axis.
- The MA plot draws `AveExpr` as stored, on a linear axis, only when
  `lipid_ma_axis()` accepts the payload's metadata (`ave_expr_is_log2`, `de_method`,
  transform, `fold_change_from`); otherwise it says why it is not drawn.
- Labels come from `lipid_intensity_label()` (never "normalized" unless a
  normalization is recorded); the shared "counts" label helpers are not used.
- Matrix downloads of the working matrix are rebuilt from `expr_long`
  (`lipid_long_to_matrix()`): NA kept, no display fill, `expr_norm` row and
  `sample_meta` column order; a missing or duplicated record is an error.
- The class figures are the HTML report's stored ggplot objects, rendered as stored
  (unlike Mummichog). A contrast without its own figure shows a message, never
  another selection's figure. Class tables tint `fdr < lipid_class$fdr_cutoff`.
- Trust boundary: the payload is trusted pipeline output. The guide, glossary note
  and section notes are the pipeline's static HTML (`shiny::HTML()`); data strings
  (class tokens, IDs) appear only in escaped tables or plain text.

**Metabolomics DE results** (contract: SHINY_PAYLOAD_HANDOFF.md 5)
- `de_stats` and `pass.<contrast>` are authoritative: volcano and MA points are
  red exactly where `pass == 1`, for raw- and adjusted-p runs, paired or not
  (`de_model` may be `NULL`); nothing is refit or recomputed. Older payloads
  without the pipeline columns keep the `limma` path.
- The raw/adjusted rule is read only from `de_rule$use_adjusted_p` (default
  mode `"pvalue"` when FALSE, else `"padj"`); never inferred from the results.
- The MA plot draws `AveExpr` as stored, on a linear axis, only when
  `analysis_info$ave_expr_is_log2` is TRUE (`metab_ma_axis()`).
- Explorer tables show the pipeline call; at the default cutoffs (and after
  "Reset to pipeline cutoffs") the highlight equals the calls, whatever the
  rule; moved cutoffs are exploratory and the status line says so. Tables,
  hovers and downloads keep both the raw and the adjusted p-value.

**Metabolomics Data structure QC views** (contract: SHINY_PAYLOAD_HANDOFF.md 5.3)
- Pooled-QC identity is `sample_meta$is_pooled_qc` of each view only; never sample
  names or metadata heuristics. The name-based filter of §5.1 is not used for the
  views and is not changed by them.
- Each view is drawn from its own sample table, PCA fit and exported distances, in
  its own environment; `metabolomics_env`, the canonical PCA and `expr_norm` are
  never used for a view and never substituted for an unavailable one. No PCA or
  distance is computed in the app (complete-linkage clustering of the exported
  distances only orders the heatmap when there is no stored heatmap order).
- Population validity (status, sample IDs, QC flags, agreement of the two views'
  non-QC samples) is checked apart from each plot; each plot is checked against the
  view's sample table on its own, so one bad field hides only its plot.
- Every view-dependent `bindCache()` key includes the selected view. The legacy
  path (no usable `qc_views`) keeps the previous outputs and cache keys.

**Missing data and performance**
- Sub-tabs guard their inputs with availability checks; strict `prepare_*()` helpers
  may `stop()` and are called only behind those checks.
- Existing caps (e.g. `MAX_HEATMAP_GENES`, the 100-feature Explorer limit) protect
  performance; do not remove them without measuring the impact.

## 12. Scientific correctness — MANDATORY

The application mainly presents pre-computed results. Existing approved display
calculations, interactive filtering and data preparation are legitimate. However,
developers MUST NOT silently change: statistical definitions, significance thresholds,
multiple-testing methods, contrast definitions or direction, biological interpretation,
scientific filtering rules, or the meaning of displayed values. Any such change must be
explicitly justified and approved. Labels must state exactly what is shown (e.g.
nominal vs adjusted p-value, FDR vs FWER).

## 13. Workflow for AI coding assistants

**Investigation vs implementation:** if the developer asks for an explanation,
investigation, review or proposal only, do **not** edit files. Small, clearly requested
changes do not need extra approval rounds.

**Before implementation**
1. Read this file. Decide: generic development or researcher-specific customization (§2).
2. In the shared repository: check the Git branch and working tree (§15).
3. Inspect the relevant code and the equivalent code in the other omics tabs.
4. Identify the root cause (bug) or the exact requirement (feature).
5. List affected files, functions, call sites and omics tabs; state the §9 category.
6. Search for reusable functionality.
7. Present a concise plan. Request approval before broad, destructive, architectural
   or potentially disruptive changes, or before expanding scope.

**During implementation**
- Stay within the approved scope; minimal, focused changes; existing architecture.
- Do not silently change requirements or take significant architectural decisions.
- If the request conflicts with these rules, explain the conflict and propose a safer way.

**After implementation** — review the complete diff (no unrelated changes), validate
(§14), then report:
- what was implemented and why; files and functions modified or added;
- existing functionality affected; shared functions reused or extended;
- cross-omics impact and call sites checked;
- tests and checks **actually performed**, with results and any failures;
- what was **not** verified; remaining limitations;
- assumptions and decisions made without explicit guidance;
- current Git status and any Git actions performed.

Never claim a test was run or behavior verified unless it actually was.

## 14. Testing and validation — MANDATORY

There is currently no shared automated test suite and no standardized test dataset.
Use datasets you are authorized to access. Before requesting review, perform the
checks relevant to the change:

- **Syntax:** all four R files parse (`parse("<file>")`).
- **Startup:** the app starts with `runApp()`; no new errors or warnings in the console.
- **Requested functionality:** exercised in the browser.
- **Regression:** existing behavior of the touched sub-tabs and their neighbors.
- **Cross-omics:** the same sub-tab in every omics tab that uses the changed code.
- **UI consistency:** layout, labels and controls match the sibling tabs.
- **Interaction:** controls, plot/table selection and navigation to the Explorers.
- **Downloads:** files are produced with the expected content and names.
- **Missing/optional data:** absent component, single vs several contrasts, empty
  results — friendly messages, no errors.
- **Data and scientific correctness:** displayed values match the payload.
- **Performance:** when relevant (large payloads, heatmaps, startup time).

When practical, run the relevant checks **before** implementing as well, to separate
pre-existing problems from new regressions.

- MUST NOT delete, disable, skip or weaken an existing test to make new code pass. If
  intended behavior changed explicitly, change the test and justify it.
- MUST report explicitly every relevant check that could not be performed. If you lack
  data to validate an affected omics type, say so; do not claim it was verified. The
  lack of a standard test environment is not permission to ignore cross-omics
  compatibility.

## 15. Git workflow

**Project maintainer (exception):** the maintainer develops in a private environment
and may synchronize approved changes to `main` directly. This exception applies to the
maintainer only and is **not** permission for anyone else to bypass the rules below.

**All other developers and their AI assistants — MANDATORY:**
1. Check the current branch and working tree before starting.
2. MUST NOT develop on `main` or any protected branch; use a separate branch per task.
3. Base each new branch on the latest `main`, without overwriting or discarding
   existing local work.
4. MUST NOT overwrite or discard existing work (including uncommitted changes) without
   explicit permission; MUST NOT force-push shared branches.
5. Keep each branch focused on its task.
6. Review the complete diff, including staged changes, before committing or submitting.
7. Validate (§14) before requesting integration.
8. Submit changes through a Pull Request. Integration into `main` requires the
   maintainer's approval. MUST NOT bypass branch protection or review requirements.
9. AI assistants MUST NOT commit, push, open a Pull Request or merge without explicit
   authorization for that specific action.

## 16. Security and repository hygiene — MANDATORY

- Never commit researcher data or real payloads: `data/` files other than the
  `*.example.*` templates are excluded by `.gitignore`. Check `git status` before
  every commit.
- Never commit credentials, tokens, cookies, access files or local configuration
  (`.env`, `.Renviron`, keys).
- Respect `.gitignore`; MUST NOT force-add ignored files.
- Do not expose confidential data through logs, `www/` (publicly downloadable) or
  external services. Do not add external network calls or telemetry.
- No machine-specific absolute paths; paths are relative to the application folder.
- Preserve the existing authentication behavior (§5.6).

## 17. Conventions

Follow the existing structure, naming patterns and implementation style where practical:
UI in `ui.R`; wiring in `server.R` inside `app_server()`; reusable logic in
`functions_shiny.R`; IDs built from `id_prefix`; availability checks before rendering.
Do not reformat or rename existing code for consistency's sake.

**All new code comments MUST be in English.** Comments added or updated should be
clear, useful and generic (no researcher-specific or dataset-specific details).

## 18. Known limitations

- Lipidomics is V1 and under development; MultiOmics is gene↔protein only and under
  development.
- Multi-feature Explorers: 100 features maximum, 20 per page.
- The paste-list parser splits on spaces and commas, so feature IDs containing them
  must be added through the search box.
- Clustering-heatmap zoom → Explorer relies on Plotly's categorical-axis range
  convention; a Plotly upgrade could break it silently.
- Keyword Search and annotation tables are only as good as `feature_annot`.
- Large payloads may increase application startup time.

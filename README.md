# Multiomics Explorer

A reusable R Shiny application for presenting a researcher's multi-omics analysis
results: RNA-seq, Proteomics and Metabolomics, plus MultiOmics and Lipidomics modules.

> **The MultiOmics and Lipidomics modules are currently under development.**
> Their tabs can appear in the app (see [Which tabs are shown](#which-tabs-are-shown)),
> but they are not complete.

The same code is used for every researcher. Everything researcher-specific lives in
`data/`: the researcher's details, the experiment design table, the analysis payloads
(`.rds`) produced by the upstream pipelines, and optional supporting files.
**No R code changes are needed to create a new researcher instance.**

This README covers running the application on your own computer. Deployment to the
team's Shiny Server is described in a separate guide.

---

## Repository structure

```text
Multiomics-Explorer/
├── global.R              # packages, settings and data loading (shared by ui.R and server.R)
├── ui.R                  # user interface
├── server.R              # server logic (also contains the access check used on the server)
├── functions_shiny.R     # analysis and plotting helpers
├── www/                  # generic images used by the interface
├── data/
│   ├── home_info.example.txt                    # example for data/home_info.txt
│   ├── experiment_design.example.txt            # example for data/experiment_design.txt
│   ├── Matching_genes_proteins.example.txt      # example for data/Matching_genes_proteins.txt
│   └── Data_and_Files/
│       ├── Data_and_Files_manifest.example.txt  # example for Data_and_Files_manifest.txt
│       └── *.example.txt                        # small example files listed in that manifest
├── .github/
│   └── CODEOWNERS        # GitHub: whose approval pull requests into main require
├── .gitignore            # keeps researcher files out of Git
└── README.md
```

The app runs in Shiny's two-file mode (`ui.R` + `server.R`, with `global.R` loaded
first). There is intentionally no `app.R`.

### Shared template files vs. local researcher files

| Shared template files (in Git; do not edit per researcher) | Local researcher files (never in Git) |
|---|---|
| `global.R`, `ui.R`, `server.R`, `functions_shiny.R` | `data/home_info.txt` |
| `www/` | `data/experiment_design.txt` |
| `data/*.example.*` and `data/Data_and_Files/*.example.txt` | `data/Matching_genes_proteins.txt` |
| `README.md`, `.gitignore`, `.github/CODEOWNERS` | `data/Data_and_Files/Data_and_Files_manifest.txt` and the files it lists |
| | `data/shiny_payload_*.rds` |

The local files are created from the examples (see [Quick start](#quick-start)) and
are ignored by `.gitignore`, so a researcher's information is not picked up by
`git add`. Still, always check `git status` before committing.

---

## Requirements

### R

- Developed and tested with **R 4.5** (R 4.5.2 on Windows).
- The code needs at least **R 4.1** (it uses the native pipe `|>`), but versions older
  than 4.5 have not been tested. Use a current R release; if you must use an older
  one, check that the app works before relying on it.

### R packages

| Group | Packages | Without them |
|---|---|---|
| **Required to start** (loaded by `global.R`) | `shiny`, `shinythemes`, `bslib`, `shinycssloaders`, `DT`, `ggplot2`, `plotly`, `heatmaply`, `pheatmap`, `RColorBrewer`, `dplyr`, `writexl`, `openxlsx`, `bcrypt` | The app does not start |
| **Required for specific plots** (Bioconductor) | `DESeq2` (RNA-seq volcano and MA plots), `limma` (Proteomics and Metabolomics volcano and MA plots) | Those plots show an error |
| **Required for a specific plot** (CRAN) | `ggridges` (enrichment ridge plot) | That plot shows an error |
| **Used directly, installed automatically** | `gridExtra`, `scales`, `tibble`, `jsonlite`, `htmltools`: dependencies of the required packages, listed for completeness | Cannot be missing once the required packages are installed |
| **Optional** | `patchwork` | The enrichment running-score plot is shown without its extra panels |

Install whatever is missing (already installed packages are not reinstalled or
upgraded):

```r
# CRAN packages
pkgs <- c(
  # required to start
  "shiny", "shinythemes", "bslib", "shinycssloaders", "DT",
  "ggplot2", "plotly", "heatmaply", "pheatmap", "RColorBrewer",
  "dplyr", "writexl", "openxlsx", "bcrypt",
  # required for a specific plot
  "ggridges",
  # used directly (normally already installed as dependencies)
  "gridExtra", "scales", "tibble", "jsonlite", "htmltools",
  # optional
  "patchwork"
)
install.packages(setdiff(pkgs, rownames(installed.packages())))

# Bioconductor packages
if (!requireNamespace("BiocManager", quietly = TRUE)) install.packages("BiocManager")
BiocManager::install(setdiff(c("DESeq2", "limma"), rownames(installed.packages())),
                     update = FALSE)
```

**Platform notes**

- **Windows and macOS:** CRAN and Bioconductor normally provide pre-built packages, so
  no extra tools are needed (the app is developed on Windows; macOS has not been tested).
- **Linux:** packages are usually compiled from source, which needs a compiler and the
  system libraries that the packages declare, among them libcurl, OpenSSL and zlib
  (on Debian/Ubuntu: `sudo apt install r-base-dev libcurl4-openssl-dev libssl-dev zlib1g-dev`).

---

## Quick start

```bash
git clone https://github.com/multiomics-center-Israel/Multiomics-Explorer.git
```

1. **Create the local files from the examples.** The commands never overwrite an
   existing file. Run them from the repository folder:

   ```r
   # R (any OS): returns FALSE instead of overwriting if the file already exists
   # required
   file.copy("data/home_info.example.txt", "data/home_info.txt", overwrite = FALSE)
   file.copy("data/experiment_design.example.txt", "data/experiment_design.txt", overwrite = FALSE)
   # optional
   file.copy("data/Matching_genes_proteins.example.txt",
             "data/Matching_genes_proteins.txt", overwrite = FALSE)
   file.copy("data/Data_and_Files/Data_and_Files_manifest.example.txt",
             "data/Data_and_Files/Data_and_Files_manifest.txt", overwrite = FALSE)
   ```

   ```bash
   # Linux / macOS / Git Bash (-n = do not overwrite)
   cp -n data/home_info.example.txt data/home_info.txt
   cp -n data/experiment_design.example.txt data/experiment_design.txt
   cp -n data/Matching_genes_proteins.example.txt data/Matching_genes_proteins.txt                       # optional
   cp -n data/Data_and_Files/Data_and_Files_manifest.example.txt data/Data_and_Files/Data_and_Files_manifest.txt  # optional
   ```

   The example manifest lists the small `*.example.txt` files that are already in
   `data/Data_and_Files/`, so the Data & Files tab works right after copying it.

2. Edit `data/home_info.txt` with the researcher's details ([format](#home_infotxt-required)).
3. Edit `data/experiment_design.txt`: replace the example rows with the researcher's
   samples ([format](#experiment_designtxt-required)).
4. Copy the researcher's payload files into `data/` using the
   [standard names](#omics-payloads-standard-file-names).
5. Optional:
   - `data/Matching_genes_proteins.txt`: replace the example rows with the real
     gene–protein table ([format](#matching_genes_proteinstxt-optional)), or delete
     the file if there is none.
   - Data & Files: edit `data/Data_and_Files/Data_and_Files_manifest.txt` and put the
     listed files under `data/Data_and_Files/` ([format](#data--files-manifest-optional)),
     or delete the manifest if not needed.
6. Run the app from R / RStudio:

   ```r
   shiny::runApp("path/to/Multiomics-Explorer")
   ```

   The R console should print:

   ```text
   Appstream authentication: OFF (local run)
   Omics tabs shown: rnaseq, proteomics, multiomics      # depends on your payloads
   ```

   Access control (Appstream) applies only on the team's server. It is off when the
   app runs on your own computer.

> **Do not commit researcher information.** The local files, payloads and all other
> researcher files in `data/` are ignored by Git; only the `*.example.*` files are
> tracked. Never force-add ignored files (`git add -f`), and do not put real
> information into the example files.

---

## The `data/` directory

All paths are relative to the application folder and the file names are fixed
(capitalisation included: Linux servers are case-sensitive).

| File | Required | Used for | If missing |
|---|---|---|---|
| `data/home_info.txt` | **Yes** | Home page (researcher, project, description, team) | **The app does not start** |
| `data/experiment_design.txt` | **Yes** (for a complete instance) | Experiment design tab (sample table) | The app starts; the tab shows "Experiment design table not available" (or "Experiment design file could not be loaded." if the file cannot be read) |
| `data/shiny_payload_rnaseq.rds` | No | RNAseq tab | Tab hidden |
| `data/shiny_payload_proteomics.rds` | No | Proteomics tab | Tab hidden |
| `data/shiny_payload_metabolomics.rds` | No | Metabolomics tab | Tab hidden |
| `data/shiny_payload_lipidomics.rds` | No | Lipidomics tab (module under development) | Tab hidden |
| `data/shiny_payload_multiomics.rds` | No | Reserved for the MultiOmics module (under development); not used by the current version | No effect |
| `data/Matching_genes_proteins.txt` | No | Gene–protein links for the MultiOmics module | The MultiOmics tab shows a "not available" message |
| `data/Data_and_Files/Data_and_Files_manifest.txt` | No | Data & Files tab (downloadable files) | "No Data & files are available right now." |
| `data/Data_and_Files/<files listed in the manifest>` | No | Downloads in the Data & Files tab | Entry shown as "Missing file" |

**When changes take effect:** `home_info.txt`, the payloads and
`Matching_genes_proteins.txt` are read once when the app starts, so restart the app
after changing them. `experiment_design.txt` and the Data & Files manifest are read
each time the app is opened in the browser, so reloading the page is enough.

### Tab-delimited text files

`experiment_design.txt`, `Matching_genes_proteins.txt` and the Data & Files manifest are
plain-text tables:

- **UTF-8** text; the first line (after the manifest's `#` lines) holds the column names,
  then one row per line.
- Columns are separated by a **TAB character** — not commas or spaces. Use an editor that
  keeps TAB characters (e.g. RStudio, Notepad++).
- Every value is read as text, exactly as written: IDs keep leading zeros and are never
  turned into numbers or dates. Spaces at the start and end of a value are removed.
- An empty cell is empty (missing). There is no quoting: quote characters and `#` inside a
  value are shown as they are. A value cannot contain a TAB or a line break.
- Avoid saving these files from Excel: it can change IDs (for example `01.A` or `1-2`) into
  numbers or dates. If you edit them in Excel, save as *Text (Tab delimited)* and check the
  result in a text editor.

### `home_info.txt` (required)

Plain text, one field per line, **field name, a TAB character, then the value**:

```text
Researcher<TAB>Researcher Name
Project<TAB>Project title
Description<TAB>Short description of the experiment and its aims.\nSecond paragraph of the description.
Bioinformatics_Team<TAB>vered,oz,michal,shelly,or,dor
```

- The four field names must stay exactly as shown.
- In `Description`, type the two characters `\n` where a new line should start.
- `Bioinformatics_Team` is a comma-separated list of team-member keys
  (`vered`, `michal`, `oz`, `shelly`, `or`, `dor`, `ifat`), shown in the given order.
  If it is empty, all members are shown.
- Use an editor that keeps the TAB characters (e.g. RStudio, Notepad++).

### `experiment_design.txt` (required)

The sample table shown in the **Experiment design** tab. Every researcher instance
should have one; prepare it when setting up a new researcher. Without it the app
still starts, but the tab only shows "Experiment design table not available".

- **Location:** directly inside `data/` (not in a sub-folder), named exactly
  `experiment_design.txt`.
- **Format:** a [tab-delimited text file](#tab-delimited-text-files).
- **Layout:** line 1 holds the column names; then one line per sample.
- **Descriptive columns** (for example `SampleID`, `Group`, `Replicate`): any names and
  any number of them. They are displayed as they are, in the same order.
- **Assay columns:** `RNAseq`, `Proteomics`, `Metabolomics`, `Lipidomics`, with
  exactly these names (case-sensitive).
  - Write `YES` (upper case) when the sample was measured with that omics; it is shown
    as a green check mark.
  - Leave the cell empty when it was not measured. Any other value is shown as an
    empty cell.
  - Include only the assay columns you need; any subset works. Each assay column that
    is present is shown with check marks. A misspelled assay column is treated as a
    descriptive column and shows its plain values.
- All sample rows are always shown, without paging.
- Use the same sample names as in the analysis, so the table matches the plots. (The
  app does not cross-check them.)
- If the file cannot be read, the tab shows "Experiment design file could not be
  loaded.", the rest of the app keeps working, and the R console shows the reason.
  After fixing the file, reload the page.

The example file (`experiment_design.example.txt`) contains (empty cells are empty
between two TABs):

| SampleID | Group | Replicate | RNAseq | Proteomics | Metabolomics | Lipidomics |
|---|---|---|---|---|---|---|
| S01 | Control | 1 | YES | YES | YES | |
| S02 | Control | 2 | YES | YES | YES | |
| S03 | Control | 3 | YES | YES | YES | |
| S04 | Control | 4 | YES | YES | | |
| S05 | Treatment | 1 | YES | YES | YES | |
| S06 | Treatment | 2 | YES | YES | YES | |
| S07 | Treatment | 3 | YES | YES | YES | |
| S08 | Treatment | 4 | YES | YES | | |

### Omics payloads: standard file names

Payloads are produced by the upstream multi-omics pipelines and must use exactly these
names (no other names are recognised):

```text
shiny_payload_rnaseq.rds
shiny_payload_proteomics.rds
shiny_payload_metabolomics.rds
shiny_payload_lipidomics.rds
shiny_payload_multiomics.rds
```

### Which tabs are shown

- **Home, Experiment design, Data & Files:** always.
- **RNAseq / Proteomics / Metabolomics / Lipidomics:** when the matching payload file
  exists. Only the file's presence is checked; analyses missing *inside* a payload show
  their own "not available" messages.
- **Metabolomics → Mummichog** (sub-tab): when the metabolomics payload contains
  Mummichog results with at least one usable Summary, ORA or GSEA table. Otherwise
  the sub-tab is hidden and the rest of the Metabolomics tab works as usual. The
  ORA and GSEA plots are drawn from the result tables; stored plot objects in the
  payload are not needed.
  When the payload also carries `mummichog_results_xlsx` (the pipeline's
  all-contrast Excel workbook, as raw bytes), a "Download all Mummichog results
  (Excel)" button appears under the sub-tab's heading; without it (older
  payloads, or `NULL`) there is no button and nothing else changes.
- **Metabolomics → Exploratory Analyses → Data structure: with and without
  pooled-QC samples.** When the metabolomics payload carries the optional
  `qc_views` block (pipeline contract `SHINY_PAYLOAD_HANDOFF.md`, section 5.3), a
  selector at the top of the sub-tab switches every plot of the sub-tab (stored
  and interactive sample-distance heatmaps, 3D PCA, PC1 vs PC2, PC1 vs PC3)
  between **Without pooled-QC** (default) and **Including pooled-QC**. See
  [Metabolomics Data structure views](#metabolomics-data-structure-views-qc_views).
- **MultiOmics:** when **at least two** of the four individual payloads exist.
  `shiny_payload_multiomics.rds` is not required and is not counted.

| Payloads present | Omics tabs shown |
|---|---|
| RNA-seq | RNAseq |
| RNA-seq + Proteomics | RNAseq, Proteomics, MultiOmics |
| Proteomics + Lipidomics | Proteomics, Lipidomics, MultiOmics |
| none | (none) |

These rules only decide whether a tab appears. They do not mean that the module
behind it is complete: **the MultiOmics and Lipidomics modules are currently under
development.**

### Metabolomics Data structure views (`qc_views`)

`qc_views` is optional. It holds two sample populations of the same normalized
matrix, each with **its own PCA fit**: `without_qc` (every normalized sample that
is not pooled QC) and `with_qc` (every normalized sample). Each view has nine
fields: `status`, `reason`, `sample_meta`, `pca_object`, `pca_scores`, `pca_3d`,
`samples_hm`, `sample_dist`, `sample_dist_n_features`.

- **Pooled-QC identity** is the view's `sample_meta$is_pooled_qc` flag, set by the
  pipeline. Sample names are never read for these views (a pooled sample called
  `Ref1` is QC, a biological sample called `QC_bio` is not). The name-based QC
  filter applied to the other Metabolomics sub-tabs (samples whose names contain
  "QC") is not used here and is unchanged.
- **Population status:** `available`; `no_qc_samples` (`with_qc` only: the
  experiment has no pooled QC; the without-QC view is shown alone, with a note,
  and no selector); `unavailable` (the pipeline's `reason` is shown). With one
  usable view, that view is shown and labelled, and the other's reason is shown;
  with none, the reasons are shown and the payload's canonical PCA is **not**
  shown in their place.
- **Per-plot availability:** inside an available view each figure field can be
  `NULL` on its own (`pca_3d` below 10 samples; `samples_hm` when the report drew
  no heatmap; `sample_dist` above 1000 samples or when no metabolite is observed in
  every sample of the view). Only that plot shows a "not available" message.
- **Validation:** each view's sample table must have unique sample IDs as rownames;
  the sample-ID column (whatever its name) and any `SampleID` column must equal
  them; `is_pooled_qc` and `in_pre` must be logical without missing values;
  `without_qc` may hold no pooled-QC sample and `with_qc` must hold some; both
  views must list the same samples that are not pooled QC. A view that fails is
  not shown, with an explanation. Each plot is then checked against that sample
  table on its own (PCA rows and `pca_scores$sample`; distance matrix numeric,
  finite, square, symmetric, zero diagonal, non-negative, same sample labels), so
  a bad PCA does not hide valid distances and the reverse.
- **Distances:** the interactive heatmap draws the exported `sample_dist`
  (Euclidean) as it is; nothing is recomputed. Samples are ordered like the stored
  heatmap (matched by sample ID) or, without it, by complete-linkage clustering of
  those distances. The distances use only metabolites observed in every sample of
  the view (`sample_dist_n_features`, shown under the heatmap), so the feature set
  can differ between the two views.
- **PCA:** PC1 vs PC2 and PC1 vs PC3 are drawn from the view's own `pca_object`,
  with percentages of explained variance from its own `sdev`; the two views'
  axes and percentages are not comparable. Group colours are kept the same in both
  views. The 3D PCA is the stored widget, drawn as exported (its colours are the
  pipeline's).
- **Scope:** the selector changes this sub-tab only. Differential analysis,
  clustering, enrichment, Mummichog, the Explorers, the other plots and the
  downloads are unchanged.
- **Payloads without `qc_views`** (missing or `NULL`: an earlier payload, a QC
  module that did not run, or views that could not be built) keep the previous
  display: the payload's canonical PCA, 3D PCA and interactive heatmap, with a note
  that separate pooled-QC views are not available. The stored heatmaps
  `samples_hm` and `samples_hm_w_qc` are shown when present.

### `Matching_genes_proteins.txt` (optional)

A table linking RNA-seq genes to Proteomics proteins, used by the MultiOmics module.
The app works without it.

- **Location:** directly inside `data/`, named exactly `Matching_genes_proteins.txt`.
  Create it by copying `data/Matching_genes_proteins.example.txt` (Quick start,
  step 1) and replacing the example rows.
- **Format:** a [tab-delimited text file](#tab-delimited-text-files).
- **Columns:** `genes` and `proteins`, with exactly these lower-case names. Other columns
  are not used.
- **Rows:** one gene–protein pair per row.
  - `genes` must use the same IDs as the RNA-seq payload.
  - `proteins` must use the same IDs as the Proteomics payload. A trailing version
    suffix such as `.1` or `.2` is ignored when matching, so `PROT0004.1` in the file
    matches `PROT0004` or `PROT0004.2` in the data.
- **When it is used:** it is read when the app starts, and kept only if the RNA-seq
  and Proteomics payloads are both present and at least one gene and one protein ID in
  the file match them. Otherwise the R console shows a warning, the file is ignored,
  and the MultiOmics tab shows "No relevant multiomics matching information is
  available for the currently loaded datasets."

The example file uses synthetic IDs that do not match any real data:

| genes | proteins |
|---|---|
| EXGENE_0001 | EXPROT0001 |
| EXGENE_0002 | EXPROT0002 |
| EXGENE_0003 | EXPROT0003 |
| EXGENE_0004 | EXPROT0004.1 |
| EXGENE_0005 | EXPROT0005 |
| EXGENE_0006 | EXPROT0006 |

### Data & Files manifest (optional)

`data/Data_and_Files/Data_and_Files_manifest.txt` lists the files offered for download
in the **Data & Files** tab. It is a [tab-delimited text file](#tab-delimited-text-files)
that starts with seven documentation lines beginning with `#`; the app skips them. Keep
them at the top (above the column names): further down, a line starting with `#` is
read as a data row. Column names are not case-sensitive. One row per file:

| Column | Required | Meaning | If the cell is empty |
|---|---|---|---|
| `title` | **Yes** | Link text | The row is hidden |
| `file_path` | **Yes** | **Where the actual file is**: its path relative to `data/Data_and_Files/`, including the file name and extension (not a descriptive title) | Shown in grey with "Missing file" |
| `description` | No | Text shown above the link | Nothing is shown |
| `category` | No | Section heading; rows with the same category are grouped under it, in order of first appearance | Listed above the category groups, without a heading |
| `updated_at` | No | Last update date, **`DD/MM/YYYY` only** (for example `15/03/2026`) | No date is shown |

All five columns must be present in the column-name line, even when their cells are
empty. A file with a `title` and a valid `file_path` is always listed and downloadable,
whatever optional values are missing; no placeholder (such as "NA") is shown.

**Dates (`updated_at`):** only `DD/MM/YYYY` is accepted: two-digit day and month, a
four-digit year, and a date that exists in the calendar. Anything else — for example
`2026-03-15`, `15-03-2026`, `5/3/2026`, `03/15/2026` or `31/02/2026` — is never guessed
or corrected: the date is not shown, the file stays listed and downloadable, and the
R console / server log shows a warning naming the data row, title and `file_path`
(once per manifest version, not once per visitor). Empty dates produce no warning.

**How `file_path` is resolved:** the app joins `data/Data_and_Files/` and the value of
`file_path`, and offers that file for download under its own file name. Examples:

| File on disk | `file_path` |
|---|---|
| `data/Data_and_Files/methods.pdf` | `methods.pdf` |
| `data/Data_and_Files/reports/analysis_report.html` | `reports/analysis_report.html` |
| `data/Data_and_Files/presentations/project_overview.pptx` | `presentations/project_overview.pptx` |

- Sub-folders are supported. Use forward slashes (`/`); backslashes work only on
  Windows.
- Match the capitalisation of folder and file names exactly. Windows ignores case,
  but other systems do not.
- Keep all files inside `data/Data_and_Files/`. Absolute paths (such as `C:/...`) are not
  supported, and do not use `..` to point outside the folder.
- If `file_path` is empty or does not point to an existing file, the entry is shown in
  grey with "Missing file" and cannot be downloaded.

The example manifest (`Data_and_Files_manifest.example.txt`) lists the three small
example files in the same folder; the last row leaves all optional cells empty:

| title | file_path | description | category | updated_at |
|---|---|---|---|---|
| Methods | `methods.example.txt` | Description of the experimental and computational methods. | Documentation | 01/01/2026 |
| Analysis report | `analysis_report.example.txt` | Full report of the bioinformatic analysis. | Results | 01/01/2026 |
| Project notes | `project_notes.example.txt` | | | |

Replace these rows with the researcher's files in your local copy.

---

## Troubleshooting

| Symptom | Likely cause / fix |
|---|---|
| App fails at startup with `cannot open file 'data/home_info.txt'` | `data/home_info.txt` has not been created. Copy it from `data/home_info.example.txt` (Quick start, step 1) |
| App fails at startup with `there is no package called ...` | Install the missing package (see [Requirements](#requirements)) |
| Home page shows empty researcher/project | Field names in `home_info.txt` changed, or spaces used instead of a TAB |
| Experiment design tab shows "Experiment design table not available" | `data/experiment_design.txt` is missing or misnamed |
| Experiment design tab shows "Experiment design file could not be loaded." | `data/experiment_design.txt` could not be read (the R console shows the reason). Fix the file and reload the page |
| Experiment design tab shows "Experiment design table is empty." | `data/experiment_design.txt` has no content |
| A table shows all values in one column, or columns are shifted | The file uses commas or spaces instead of TAB characters, or a value contains a TAB (see [Tab-delimited text files](#tab-delimited-text-files)) |
| An assay column in the Experiment design table has no check marks | The column name is not exactly `RNAseq`, `Proteomics`, `Metabolomics` or `Lipidomics` (it is then shown with its plain values), or the cells do not contain exactly `YES` |
| An omics tab is missing | Payload file name is not exactly `shiny_payload_<omics>.rds`, or it is not in `data/` |
| MultiOmics tab is missing | Fewer than two of the four individual payloads are present |
| MultiOmics tab shows "No relevant multiomics matching information…" | `Matching_genes_proteins.txt` is missing, its columns are not named `genes` and `proteins`, or its IDs do not match the RNA-seq and Proteomics payloads (see the warning in the R console) |
| A plot shows an error mentioning `DESeq2` or `limma` | Install the Bioconductor packages (see [Requirements](#requirements)) |
| Data & Files entry shows "Missing file" | `file_path` does not point to an existing file under `data/Data_and_Files/`. Check folders, spelling, capitalisation and forward slashes |
| Data & Files entry shows no date, and the R console shows "invalid updated_at" | The date is not exactly `DD/MM/YYYY` or does not exist (the warning names the row). The file itself stays available |
| Changes in `data/` are not visible | Restart the app (`home_info.txt`, payloads, matching table) or reload the browser page (experiment design, Data & Files manifest) |

## Contact

For further information, please contact [haimlich@bgu.ac.il](mailto:haimlich@bgu.ac.il).

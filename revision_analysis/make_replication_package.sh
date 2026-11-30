#!/usr/bin/env bash
# make_replication_package.sh -----------------------------------------------------------------
# Builds replication_package/ (and replication_package.zip) from the scripts in this repository.
# The package holds only the scripts that run from the replication table (03 to 05), their helpers, a data
# dictionary, run_all.R and a README. It does NOT contain the data: add replication_data.csv yourself.
# Run from the repository root:  bash revision_analysis/make_replication_package.sh
set -euo pipefail
SRC=revision_analysis
OUT=replication_package
rm -rf "$OUT" "$OUT.zip"
mkdir -p "$OUT/scripts" "$OUT/output"
cp $SRC/helpers.R $SRC/run_logged.R $SRC/03_main_models.R $SRC/04_wave_and_robustness.R \
   $SRC/05_descriptives_and_figures.R "$OUT/scripts/"
cp $SRC/replication_data_dictionary.csv "$OUT/"
touch "$OUT/output/.gitkeep"

cat > "$OUT/run_all.R" <<'RSCRIPT'
# run_all.R ---------------------------------------------------------------------------------
# Runs the analysis from the replication table. Run this file from the folder that contains it:
#   Rscript run_all.R        (or open the folder in RStudio and source this file)
# Input : replication_data.csv (in this folder, or set the environment variable REPLICATION_DATA)
# Output: tables (csv), figures (png) and a log of each script in output/

RA_DIR <- "scripts"
Sys.setenv(OUTPUT_DIR = "output")
if (!nzchar(Sys.getenv("REPLICATION_DATA"))) Sys.setenv(REPLICATION_DATA = "replication_data.csv")
stopifnot(file.exists(Sys.getenv("REPLICATION_DATA")))

pkgs <- c("dplyr", "ggplot2", "sandwich", "lmtest")
missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs)) stop("Install the missing packages first: install.packages(c(",
                               paste0("\"", missing_pkgs, "\"", collapse = ", "), "))")

source("scripts/run_logged.R")
for (s in c("03_main_models.R", "04_wave_and_robustness.R", "05_descriptives_and_figures.R"))
  run_logged(file.path("scripts", s), log_dir = "output")
writeLines(capture.output(sessionInfo()), "output/session_info.txt")
message("Done. Results are in the folder 'output'.")
RSCRIPT

cat > "$OUT/README.md" <<'README'
# Replication materials

Code to reproduce the statistical results, tables and figures of the manuscript
"The more news sources, the better for democracy? Diversity of information exposure and feelings of internal political
efficacy" from the shared analysis table.

## Contents
| File | Content |
|---|---|
| `replication_data.csv` | Analysis table, one row per participant (**add this file**, it is shared separately with the data) |
| `replication_data_dictionary.csv` | Description of every column of the table |
| `run_all.R` | Runs all scripts and saves the results |
| `scripts/helpers.R` | Shared settings and functions, including `load_replication_data()` which reads the table and builds the derived variables |
| `scripts/03_main_models.R` | Main models: controls only, linear, quadratic, natural cubic spline, and diversity only; nested tests, fitted curves (Figure 2), contrasts |
| `scripts/04_wave_and_robustness.R` | Robustness analyses: survey wave, extra controls, alternative diversity measures, tracking-coverage restrictions, minimum number of valid visits |
| `scripts/05_descriptives_and_figures.R` | Summary by diversity quartile, Figure 1 (efficacy), distribution of the diversity score |
| `scripts/run_logged.R` | Saves everything a script prints to a log file |

## The data
`replication_data.csv` contains one row per participant who had at least one qualifying news visit and complete data on
the model variables. It holds only the variables used in the models and **one hashed participant id**. Raw survey
items, dates, birth year and the original ids are not included. The main analysis sample are the participants with more than
30 valid visits (`n_visits > 30`, N = 694 in the manuscript); the other rows are used for the minimum-visits analysis.
Standardised variables are computed by the scripts, within each analysis sample.

## How to run
1. Put `replication_data.csv` in this folder (or set the environment variable `REPLICATION_DATA` to its path).
2. Install the packages: `install.packages(c("dplyr", "ggplot2", "sandwich", "lmtest"))`. `splines` is part of R.
3. Run `Rscript run_all.R` from this folder (or source `run_all.R` in R or RStudio).

Results are written to `output/`: model comparison, coefficients, contrasts, robustness tables (csv), figures (png), a log
for each script and `session_info.txt`. Running takes a few minutes (the cross-validation is the slowest step).

## What is not included
The steps that need the raw survey and web tracking data (data cleaning, tracking download, article retrieval and
classification, computation of the diversity scores, and the figure of news types) cannot be shared because of participant
privacy. Their results enter the analysis through the columns of the table (for example `FunRao`, `n_visits`).

## Software
Developed with R 4.4. Packages: dplyr, ggplot2, sandwich, lmtest (and splines, which is part of R). The exact versions of a run
are saved in `output/session_info.txt`.
README
(cd "$OUT" && zip -qr "../$OUT.zip" .)
echo "Built $OUT/ and $OUT.zip"

# 08_export_replication_table.R ----------------------------------------------------------
# Builds the ONE table that scripts 03 to 05 need (the replication table) from the full pipeline.
# For the authors only: it needs the raw data objects. The replication materials contain the resulting table,
# not this step.
#
# What it does
#   1. Re-runs 01_prepare_data.R and 02_alt_diversity_measures.R in a separate environment with no minimum number
#      of visits (MIN_VIEWS_MAIN = 0), so the table holds every participant with at least one qualifying visit and
#      complete data. The main analysis keeps the participants with MORE than 30 visits (n_visits > 30), which
#      load_replication_data() in helpers.R does; the minimum-visits sensitivity analysis (04, section E) uses the rest.
#   2. Keeps only the variables used in the models (REPLICATION_COLUMNS in helpers.R). Raw exposure and frequency
#      items, dates, birth year and both original id columns are dropped.
#   3. Replaces the ids by ONE hashed id (SHA-256 of a secret salt and the tracking id). Keep the salt private and
#      do not share it: without it the hashes cannot be linked back to the original ids.
#   4. Writes replication_data.csv. Save it OUTSIDE the git repository (the repository is public).
#
# Needed in the session (as for 01): comm_all and traits_mat (from 00b_get_tracking_data.R),
# total_tracking_activity_0_total_june2025, mapping_consolidated, and survey_data_v2.Rds (SURVEY_V2).
# Set the environment variables REPLICATION_SALT (secret) and REPLICATION_OUT (output file path) first.

source(file.path(if (exists("RA_DIR")) RA_DIR else "revision_analysis", "helpers.R"))
suppressPackageStartupMessages(library(digest))

# Selects the model variables, replaces the ids by a salted hash and checks the result.
make_replication_table <- function(d, salt) {
  stopifnot(nzchar(salt))
  need <- setdiff(REPLICATION_COLUMNS, "id")
  missing_cols <- setdiff(need, names(d))
  if (length(missing_cols)) stop("analysis_data lacks: ", paste(missing_cols, collapse = ", "))
  out <- d[, need, drop = FALSE]
  out$wave   <- as.character(d$wave)
  out$gender <- as.character(d$gender)
  out$id <- vapply(as.character(d$psid_tracking),
                   function(x) digest::digest(paste0(salt, x), algo = "sha256", serialize = FALSE), character(1))
  out <- out[, REPLICATION_COLUMNS, drop = FALSE]
  rownames(out) <- NULL
  stopifnot(!anyDuplicated(out$id),
            !anyNA(out[, c("id", "wave", "Internal", "age", "gender", "edu", "unique_days",
                           "offline_freq", "offline_missing", "FunRao", "n_visits", "n_outlets")]),
            all(out$wave %in% c("W1", "W4")), all(out$gender %in% c("not female", "female")))
  out
}

if (!exists("SKIP_EXPORT_RUN")) {   # set SKIP_EXPORT_RUN <- TRUE to load only make_replication_table()
  SALT <- Sys.getenv("REPLICATION_SALT")
  OUT  <- Sys.getenv("REPLICATION_OUT", "")
  if (!nzchar(SALT) || !nzchar(OUT)) stop("Set REPLICATION_SALT and REPLICATION_OUT (output file, outside the repository).")
  stopifnot(exists("comm_all"), exists("traits_mat"))

  env <- new.env(parent = globalenv())
  env$comm_all <- comm_all; env$traits_mat <- traits_mat
  env$MIN_VIEWS_MAIN <- 0; env$RA_DIR <- RA_DIR; env$SKIP_OUTPUT <- TRUE   # SKIP_OUTPUT: 02 must not overwrite its csv
  invisible(utils::capture.output(suppressMessages(suppressWarnings({
    source(file.path(RA_DIR, "01_prepare_data.R"), local = env)
    source(file.path(RA_DIR, "02_alt_diversity_measures.R"), local = env)
  }))))

  tab <- make_replication_table(env$analysis_data, SALT)
  message("Replication table: ", nrow(tab), " participants with at least one qualifying visit; ",
          sum(tab$n_visits > 30), " with more than 30 (main analysis; the manuscript reports 694).")
  dir.create(dirname(OUT), showWarnings = FALSE, recursive = TRUE)
  write.csv(tab, OUT, row.names = FALSE)
  message("Saved: ", OUT, "  (outside the repository; do not commit it)")
}

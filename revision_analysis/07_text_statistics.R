# 07_text_statistics.R -------------------------------------------------------
# Collects, in one place, the descriptive statistics that are quoted in the manuscript text and footnotes,
# so that each number can be re-checked after a re-run. Prints them and writes `text_statistics.csv`.
# Run after 01 and 02 (02 adds rao_type, rao_ideol, n_visits, n_outlets). Needs `comm_all` and `domain_attributes`
# in the session (made by 00b_get_tracking_data.R). No participant-level data are written.

source(file.path(if (exists("RA_DIR")) RA_DIR else "revision_analysis", "helpers.R"))
suppressPackageStartupMessages(library(dplyr))
stopifnot(exists("analysis_data"), exists("comm_all"), exists("domain_attributes"),
          all(c("rao_type", "rao_ideol", "n_visits") %in% names(analysis_data)))
d   <- analysis_data
ids <- unique(as.character(d$psid_tracking))
res <- list()
add <- function(name, value) { res[[name]] <<- value; message(sprintf("%-48s %s", name, format(value))) }

# ---- Diversity score (Methods, footnote on highly diverse diets, Appendix D) -----------------
q <- quantile(d$FunRao, c(.25, .5, .75))
add("rao_mean", round(mean(d$FunRao), 3)); add("rao_sd", round(sd(d$FunRao), 3))
add("rao_min", round(min(d$FunRao), 3));   add("rao_max", round(max(d$FunRao), 3))
add("rao_p25", round(q[[1]], 3)); add("rao_median", round(q[[2]], 3)); add("rao_p75", round(q[[3]], 3))
add("n_above_p75", sum(d$FunRao > q[[3]]));  add("pct_above_p75", round(100 * mean(d$FunRao > q[[3]]), 1))

# ---- Ideological coding (Methods: "only hyperpartisan outlets were coded left or right") ------
m   <- comm_all[rownames(comm_all) %in% ids, , drop = FALSE]
ori <- domain_attributes %>% filter(!(domain == "yahoo.com" & news_type == "portal")) %>%
  distinct(domain, news_type, Orientation)
ori <- ori[match(colnames(m), ori$domain), ]
stopifnot(!anyNA(ori$Orientation))
is_lr <- ori$Orientation != "Center"
add("pct_visits_on_left_right_outlets", round(100 * sum(m[, is_lr, drop = FALSE]) / sum(m), 2))
add("n_left_right_outlets", sum(is_lr));  add("n_outlets_in_matrix", ncol(m))
add("pct_outlets_left_right", round(100 * mean(is_lr), 1))
print(table(ori$Orientation, ori$news_type))
n_orient <- apply(m, 1, function(v) length(unique(ori$Orientation[v > 0])))
add("pct_participants_no_ideological_variation", round(100 * mean(n_orient == 1), 1))
add("pct_rao_ideol_zero", round(100 * mean(d$rao_ideol == 0, na.rm = TRUE), 1))
add("cor_rao_vs_news_type_only", round(cor(d$FunRao, d$rao_type, use = "complete.obs"), 4))

# ---- Domains (Methods: number of outlets visited) -----------------------------------------------
add("n_domains_in_matrix_all_participants", ncol(comm_all))
add("n_domains_in_matrix_analysis_sample", sum(colSums(m) > 0))
add("n_visits_in_matrix_analysis_sample", sum(m))

# ---- Efficacy items (Methods: distribution of the sum score) --------------------------------------
add("pct_identical_answers_to_both_items", round(100 * mean(d$poleffic2 == d$poleffic4, na.rm = TRUE), 1))
add("pct_answers_within_one_point", round(100 * mean(abs(d$poleffic2 - d$poleffic4) <= 1, na.rm = TRUE), 1))
print(table(item2_odd = d$poleffic2 %% 2, item4_odd = d$poleffic4 %% 2))
add("efficacy_mean", round(mean(d$Internal), 2)); add("efficacy_sd", round(sd(d$Internal), 2))

# ---- Mean Rao by minimum number of valid visits (footnote: lighter users have lower scores) -------
f <- file.path(OUT_DIR, "min_visits_sensitivity.csv")
if (file.exists(f)) print(read.csv(f)[, intersect(c("rule", "n", "mean_rao", "sd_rao"), names(read.csv(f)))])

out <- data.frame(statistic = names(res), value = unlist(lapply(res, function(x) as.numeric(x)[1])))
write.csv(out, file.path(OUT_DIR, "text_statistics.csv"), row.names = FALSE)
message("Saved text_statistics.csv to ", OUT_DIR)

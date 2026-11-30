# 05_descriptives_and_figures.R ---------------------------------------------
# Table 2 (summary by Rao quartile) and the figures for the manuscript.
# Input: the replication table (see helpers.R). Figure 2 (fitted curves)
# is made by 03_main_models.R (output/fitted_curves.png).
#   Figure 1: distribution of internal efficacy  -> output/fig1_efficacy_distribution.png
#   Figure S: distribution of the Rao score      -> output/fig_rao_distribution.png
#   Table 2 : by Rao quartile                    -> output/table2_by_quartile.csv
#   Figure 4: news types in the diversity matrix  -> output/fig_news_type_distribution.png (+ csv)
#   Devices : desktop only / mobile only / both   -> output/device_supply.csv (counts and shares only)

source(file.path(if (exists("RA_DIR")) RA_DIR else "revision_analysis", "helpers.R"))
# Table 2 and Figures 1 and 3 use only the replication table. Figure 4 and the device shares also need the raw
# tracking objects (comm_all, domain_attributes, device_modes) and the original participant ids (analysis_data made
# by 01_prepare_data.R). They are skipped when these are not in the session (e.g. with the replication materials only).
d <- load_replication_data()
ids_raw <- if (exists("analysis_data", inherits = FALSE) && "psid_tracking" %in% names(analysis_data))
  unique(as.character(analysis_data$psid_tracking)) else NULL
library(ggplot2)

# ---- Table 2: summary by quartile of Rao ---------------------------------------
qs <- quantile(d$FunRao, c(.25, .5, .75))
d$quartile <- cut(d$FunRao, c(-Inf, qs, Inf), labels = paste0("Q", 1:4), right = TRUE)
sm <- function(x) c(mean = mean(x), sd = sd(x), median = median(x))
table2 <- do.call(rbind, lapply(split(d, d$quartile), function(g) {
  data.frame(quartile = g$quartile[1], n = nrow(g),
             rao_min = min(g$FunRao), rao_max = max(g$FunRao),
             visits_min = min(g$n_visits), visits_max = max(g$n_visits),
             visits_mean = mean(g$n_visits), visits_sd = sd(g$n_visits), visits_median = median(g$n_visits),
             outlets_min = min(g$n_outlets), outlets_max = max(g$n_outlets),
             outlets_mean = mean(g$n_outlets), outlets_sd = sd(g$n_outlets), outlets_median = median(g$n_outlets),
             efficacy_mean = mean(g$Internal), efficacy_sd = sd(g$Internal))
}))
print(table2, digits = 3, row.names = FALSE)
write.csv(table2, file.path(OUT_DIR, "table2_by_quartile.csv"), row.names = FALSE)
cat("Quartile cut-points of Rao:", round(qs, 3), "\n")

# ---- Figure 1: distribution of internal efficacy --------------------------------
f1 <- ggplot(d, aes(Internal)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 1, boundary = -0.5,
                 fill = "grey70", colour = "white") +
  geom_density(linewidth = 1) +
  scale_x_continuous(breaks = seq(0, 20, 2), limits = c(-0.5, 20.5)) +
  labs(x = "Internal political efficacy (0-20)", y = "Density",
       caption = paste0("N = ", nrow(d))) +
  theme_minimal()
ggsave(file.path(OUT_DIR, "fig1_efficacy_distribution.png"), f1, width = 7, height = 4.5, dpi = 300)

# ---- Distribution of the Rao diversity score --------------------------------------
f_rao <- ggplot(d, aes(FunRao)) +
  geom_histogram(bins = 30, fill = "grey70", colour = "white") +
  geom_vline(xintercept = qs, linetype = "dashed") +
  labs(x = "Diversity of news diet (Rao's quadratic entropy)", y = "Participants",
       caption = "Dashed lines: quartile cut-points") +
  theme_minimal()
ggsave(file.path(OUT_DIR, "fig_rao_distribution.png"), f_rao, width = 7, height = 4.5, dpi = 300)

# ---- Figure 4: distribution of news types in the diversity matrix ----------------------------
# Share of the political news visits that enter the diversity score, and share of participants with at
# least one visit, by outlet type (analysis sample).
if (!is.null(ids_raw) && exists("comm_all") && exists("domain_attributes")) {
  library(dplyr)
  ids <- ids_raw
  m   <- comm_all[rownames(comm_all) %in% ids, , drop = FALSE]
  ty  <- domain_attributes %>% filter(!(domain == "yahoo.com" & news_type == "portal")) %>%
    distinct(domain, news_type)
  ty  <- ty[match(colnames(m), ty$domain), ]
  stopifnot(!anyNA(ty$news_type))
  by_type <- do.call(rbind, lapply(unique(ty$news_type), function(t) {
    mt <- m[, ty$news_type == t, drop = FALSE]
    data.frame(news_type = t, domains = sum(colSums(mt) > 0), visits = sum(mt), users = sum(rowSums(mt) > 0))
  }))
  by_type$share_visits_pct       <- 100 * by_type$visits / sum(by_type$visits)
  by_type$share_participants_pct <- 100 * by_type$users / length(ids)
  by_type <- by_type[order(-by_type$visits), ]
  print(by_type, digits = 3, row.names = FALSE)
  write.csv(by_type, file.path(OUT_DIR, "news_type_distribution.csv"), row.names = FALSE)

  long <- data.frame(news_type = rep(by_type$news_type, 2),
                     measure = rep(c("Share of visits (%)", "Share of participants (%)"), each = nrow(by_type)),
                     pct = c(by_type$share_visits_pct, by_type$share_participants_pct))
  long$news_type <- factor(long$news_type, levels = by_type$news_type,
                           labels = tools::toTitleCase(by_type$news_type))
  f4 <- ggplot(long, aes(news_type, pct, fill = measure)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.7) +
    scale_fill_manual(values = c("Share of visits (%)" = "#08306B", "Share of participants (%)" = "#6BAED6")) +
    labs(x = "News type", y = "Percent", fill = NULL,
         caption = paste0("Participants: N = ", length(ids), "; visits: ", format(sum(by_type$visits), big.mark = ","))) +
    theme_minimal() + theme(axis.text.x = element_text(angle = 45, hjust = 1))
  ggsave(file.path(OUT_DIR, "fig_news_type_distribution.png"), f4, width = 8, height = 5, dpi = 300)
} else {
  message("Skipping Figure 4: needs comm_all, domain_attributes and analysis_data from the full pipeline (00b, 01).")
}
# ---- Device types supplied (desktop only / mobile only / both) --------------------------------
# (a) all tracked visits of the analysis sample (from device_modes, made by 00b); (b) only the political news
# visits used in the diversity score (from tracking_data_0). Only counts and percentages are written.
device_share <- function(df, label) {
  df <- df[df$psid_tracking %in% ids_raw & !is.na(df$mode), ]
  if (!nrow(df)) { message("Device types (", label, "): no rows for the analysis sample."); return(NULL) }
  by_p <- tapply(as.character(df$mode), df$psid_tracking, function(x) paste(sort(unique(x)), collapse = " + "))
  tab <- table(by_p)
  out <- data.frame(basis = label, devices = names(tab), n = as.integer(tab),
                    pct = round(100 * as.numeric(prop.table(tab)), 1), n_participants = length(by_p))
  print(out, row.names = FALSE); out
}
if (!exists("device_modes", inherits = FALSE) && exists("TRACKING_OUT_DIR") &&
    file.exists(file.path(TRACKING_OUT_DIR, "device_modes.rds")))
  device_modes <- readRDS(file.path(TRACKING_OUT_DIR, "device_modes.rds"))
dev_out <- if (is.null(ids_raw)) NULL else rbind(
  if (exists("device_modes", inherits = FALSE) && !is.null(device_modes)) device_share(device_modes, "all tracked visits"),
  if (exists("tracking_data_0", inherits = FALSE)) device_share(tracking_data_0, "political news visits (>= 3 s)"))
if (!is.null(dev_out)) write.csv(dev_out, file.path(OUT_DIR, "device_supply.csv"), row.names = FALSE) else
  message("Skipping device types: needs the raw tracking objects from the full pipeline (00b, 01).")

message("Saved Table 2 and the figures to ", OUT_DIR)

# 06_scraping_coverage.R ------------------------------------------------------
# How much of what participants actually read could be used in the diversity score?
# Answers the reviewer's request to report, by outlet type, how much of the intended content was retrieved
# (cf. Dahlke et al., 2025). For the participants in `analysis_data` it counts, by outlet type,
# the news deep-link visits (>= MIN_ACTIVE_SECONDS) on domains of the outlet list, and of these:
#   Text        = pages whose URL is in the scraping list (CLEANED: the URLs that were submitted for scraping)
#   Scraped     = pages found in the content database (content_new, i.e. text was retrieved)
#   Political   = pages classified political (is_pol_ml = 'political'): the visits that enter the score
# Each stage is reported as number of domains and number of visits.
#
# The political label exists only for scraped pages, so the visits are NOT filtered on it; otherwise
# the pages that could not be scraped would silently disappear.
#
# Needs in the R session: analysis_data (from 01_prepare_data.R), domains_df (outlet list, column `domain`).
# Needs files (placeholders below): the CLEANED url list. Nothing participant-level is written:
# the outputs are counts by domain and outlet type. Run from the repository root.
#
# Packages: data.table, DBI, RPostgres.

source(file.path(if (exists("RA_DIR")) RA_DIR else "revision_analysis", "helpers.R"))
suppressPackageStartupMessages({ library(data.table); library(DBI) })
stopifnot(exists("analysis_data"), exists("domains_df"))

# ---- Settings and PLACEHOLDERS ---------------------------------------------------
MIN_ACTIVE_SECONDS <- if (exists("MIN_ACTIVE_SECONDS")) MIN_ACTIVE_SECONDS else 3
DB_NAME <- "<DATABASE_NAME>"; DB_HOST <- "<SERVER_HOST_OR_IP>"; DB_PORT <- 5432; DB_USER <- "<READ_ONLY_USER>"
DB_PWD  <- Sys.getenv("<NAME_OF_PASSWORD_ENV_VARIABLE>")
CLEANED_FILE <- "<PATH/TO/CLEANED.csv>"          # columns: url, n, PERMANENT_ID, DOMAIN (ignored if `CLEANED` is in the session)
TYPE_ORDER <- c("legacy press", "public broadcaster", "tabloid newspaper", "portal",
                "digital-born news outlet", "commercial broadcaster", "hyperpartisan news")

# ---- 1. Visited news deep-link pages of the analysis participants ----------------------------
if (!exists("con_tracking") || !DBI::dbIsValid(con_tracking)) {
  stopifnot(!grepl("^<", c(DB_NAME, DB_HOST, DB_USER)), nzchar(DB_PWD))
  con_tracking <- dbConnect(RPostgres::Postgres(), dbname = DB_NAME, host = DB_HOST, port = DB_PORT,
                            user = DB_USER, password = DB_PWD)
}
ids     <- unique(as.character(analysis_data$psid_tracking))
id_list <- paste(dbQuoteString(con_tracking, ids), collapse = ",")
domains <- paste(dbQuoteString(con_tracking, trimws(domains_df$domain)), collapse = ",")
visited <- as.data.table(dbGetQuery(con_tracking, paste0("
  SELECT v.url_hash, MIN(v.url_cleaned) AS url_cleaned, MIN(v.domain) AS domain,
         MIN(v.news_type) AS news_type, COUNT(*)::float8 AS n_visits,
         MAX(CASE WHEN c.url_hash IS NOT NULL THEN 1 ELSE 0 END) AS in_content_new,
         MAX(CASE WHEN c.is_pol_ml = 'political' THEN 1 ELSE 0 END) AS political
  FROM views_new v LEFT JOIN content_new c ON v.url_hash = c.url_hash
  WHERE v.panelist_id IN (", id_list, ") AND v.domain IN (", domains, ")
    AND v.is_news_deep_link = TRUE AND v.active_seconds >= ", MIN_ACTIVE_SECONDS, "
  GROUP BY v.url_hash")))
message("Participants: ", length(ids), "; distinct pages: ", nrow(visited), "; visits: ", sum(visited$n_visits))

# ---- 2. Is the page in the scraping list (CLEANED)? ----------------------------------------
if (exists("CLEANED")) {
  cleaned_urls <- as.data.table(CLEANED)$url
} else {
  stopifnot(!grepl("^<", CLEANED_FILE), file.exists(CLEANED_FILE))
  cleaned_urls <- fread(CLEANED_FILE, select = "url")$url
}
# The URLs in the two sources are written differently (scheme, www., query strings, trailing slash)
norm_url <- function(x) sub("/$", "", sub("^(https?://)?(www\\.)?", "", tolower(sub("[?#].*$", "", x))))
visited[, in_cleaned := norm_url(url_cleaned) %chin% unique(norm_url(cleaned_urls))]
rm(cleaned_urls)

# ---- 3. The table: domains / visits at each stage, by outlet type -------------------------------
stage <- function(d) c(domains = uniqueN(d$domain), visits = sum(d$n_visits))
one_row <- function(d, label) {
  s <- list(total = stage(d), text = stage(d[in_cleaned == TRUE]),
            scraped = stage(d[in_content_new == 1]), political = stage(d[political == 1]))
  data.table(outlet_type = label,
             domains_total = s$total[1],   visits_total = s$total[2],
             domains_text = s$text[1],     visits_text = s$text[2],
             domains_scraped = s$scraped[1], visits_scraped = s$scraped[2],
             domains_political = s$political[1], visits_political = s$political[2])
}
types <- intersect(TYPE_ORDER, unique(visited$news_type))
tab <- rbindlist(c(lapply(types, function(t) one_row(visited[news_type == t], t)),
                   list(one_row(visited, "All types (distinct domains)"))))
fmt <- function(a, b) sprintf("%s / %s", format(a, big.mark = ","), format(b, big.mark = ","))
tab_fmt <- tab[, .(`Outlet type` = outlet_type,
                   `Total (domains / visits)`     = fmt(domains_total, visits_total),
                   `Text`                         = fmt(domains_text, visits_text),
                   `Successfully scraped content` = fmt(domains_scraped, visits_scraped),
                   `Political content`            = fmt(domains_political, visits_political))]
print(tab_fmt)
write.csv(tab,     file.path(OUT_DIR, "scraping_coverage_by_outlet_type.csv"),           row.names = FALSE)
write.csv(tab_fmt, file.path(OUT_DIR, "scraping_coverage_by_outlet_type_formatted.csv"), row.names = FALSE)

# By domain (counts only), for the supplementary table
by_domain <- visited[, .(news_type = news_type[1], visits = sum(n_visits),
                         visits_in_scraping_list = sum(n_visits * in_cleaned),
                         visits_in_content_new   = sum(n_visits * in_content_new),
                         visits_political        = sum(n_visits * political)), by = domain][order(-visits)]
by_domain[, `:=`(pct_in_content_new = round(100 * visits_in_content_new / visits, 1),
                 pct_political_of_scraped = round(100 * visits_political / pmax(visits_in_content_new, 1), 1))]
write.csv(by_domain, file.path(OUT_DIR, "scraping_coverage_by_domain.csv"), row.names = FALSE)

# ---- 4. Checks -------------------------------------------------------------------------------------------
# Each stage can only shrink (visits)
stopifnot(all(tab$visits_text <= tab$visits_total), all(tab$visits_scraped <= tab$visits_total),
          all(tab$visits_political <= tab$visits_scraped))
# Domains with two outlet types are counted once per type, so the sum over types can exceed the distinct total
message("Sum of domains over types: ", sum(tab$domains_political[tab$outlet_type != "All types (distinct domains)"]),
        "; distinct political domains: ", tab$domains_political[tab$outlet_type == "All types (distinct domains)"])
multi <- visited[, .(types = uniqueN(news_type)), by = domain][types > 1]
message("Domains with more than one outlet type: ", paste(multi$domain, collapse = ", "))
# Political visits should equal the visits in the diversity matrix for the same participants
# (comm_all may contain participants with fewer than 31 visits who are not in the analysis sample)
if (exists("comm_all")) {
  m <- comm_all[rownames(comm_all) %in% ids, , drop = FALSE]
  message("Political visits here: ", sum(visited$n_visits * visited$political),
          "; visits in comm_all for the same participants: ", sum(m),
          "; domains with political visits: ", sum(colSums(m) > 0))
}
dbDisconnect(con_tracking)

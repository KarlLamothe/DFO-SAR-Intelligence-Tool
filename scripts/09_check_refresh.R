################################################################################
# 09_check_refresh.R
#
# PURPOSE   Sanity-check a refresh by counting the rows in each dataset that
#           08 wrote to app/data/, so a broken scrape is noticed before it
#           is committed.
# RUN       Last step of run_full_refresh.R (after 08).
# NEEDS     app/data/*.rds from 08
################################################################################

library(dplyr)
library(tibble)

# species_master.rds is a list(data, scrape_date); the others are tables
species_master <- readRDS("app/data/species_master.rds")$data

current <- tibble(
  metric = c("species_records",
             "registry_documents",
             "csas_publications",
             "science_publications",
             "csas_species_links",
             "science_species_links"),
  value = c(nrow(species_master),
            nrow(readRDS("app/data/species_documents.rds")),
            nrow(readRDS("app/data/csas_publications.rds")),
            nrow(readRDS("app/data/all_science_publications.rds")),
            nrow(readRDS("app/data/csas_species_links.rds")),
            nrow(readRDS("app/data/all_species_links.rds"))))

# COMPARE WITH THE PREVIOUS REFRESH
# refresh_log.csv holds one row per metric per successful refresh.
log_file <- "app/data/refresh_log.csv"
max_drop <- 0.10   # fail if any dataset shrinks by more than 10%

previous <- if (file.exists(log_file)) {
  readr::read_csv(log_file, show_col_types = FALSE) %>%
    group_by(metric) %>%
    slice_tail(n = 1) %>%          # latest entry for each metric
    ungroup() %>%
    select(metric, previous = value)
} else {
  tibble(metric = character(), previous = integer())   # first ever run
}

comparison <- current %>%
  left_join(previous, by = "metric") %>%
  mutate(change = (value - previous) / previous,
         problem = value == 0 | (!is.na(change) & change < -max_drop))

print(comparison)

stale <- if (file.exists("data_processed/stale_series.txt"))
  readLines("data_processed/stale_series.txt", warn = FALSE) else character(0)
if (length(stale) > 0)
  message("WARNING: reused last run's rows for: ", paste(stale, collapse = ", "))

# On GitHub Actions, show the comparison table on the run's summary page
summary_file <- Sys.getenv("GITHUB_STEP_SUMMARY")
if (nzchar(summary_file)) {
  lines <- c("| Metric | Now | Previous | Change |",
             "|---|---|---|---|",
             paste0("| ", comparison$metric, " | ", comparison$value, " | ",
                    comparison$previous, " | ",
                    ifelse(is.na(comparison$change), "-",
                           sprintf("%+.1f%%", 100 * comparison$change)),
                    " |"))
  writeLines(lines, summary_file)
}

if (any(comparison$problem)) {
  bad <- comparison %>% filter(problem)
  stop("Refresh check failed. Datasets that shrank or are empty: ",
       paste(bad$metric, collapse = ", "),
       ". Not recording this refresh.", call. = FALSE)
}

# Only reached when every check passed, so the log never records a bad run
new_log <- current %>% mutate(date = Sys.Date(), .before = 1)
readr::write_csv(new_log,
                 log_file,
                 append = file.exists(log_file))
message("Refresh check passed. Log updated.")
# ---- Workshop 2 keystone: Estuary Data Rescue Mission ----

library(tidyverse)   # data tools
library(readxl)      # read Excel files
library(lubridate)   # dates and times

# ---- Helper functions (used several times below) ----
# tidy_text(): trim spaces, make lowercase, turn spaces and symbols into single underscores
tidy_text <- function(x) {
  x |>
    as.character() |>
    str_trim() |>
    str_to_lower() |>
    str_replace_all("[^a-z0-9]+", "_") |>
    str_remove_all("^_|_$")
}
# parse_any_datetime(): read dates written in several formats (day first)
parse_any_datetime <- function(x) {
  parse_date_time(as.character(x),
                  orders = c("dmy HMS", "dmy HM", "ymd HMS", "ymd HM", "dmy", "ymd"),
                  quiet = TRUE)
}

# ================= PHASE 1: INGESTION AND DECONTAMINATION =================

# ---- 1a. Catch log: read every Excel tab and stack them into one table ----
catch_path <- here::here("data/workshop2/estuary_catch_log.xlsx")
tab_names <- excel_sheets(catch_path)     # the names of all tabs
print(tab_names)

catch_raw <- tab_names |>
  set_names() |>                                              # label each tab by its name
  map(\(tab) read_excel(catch_path, sheet = tab) |>           # read one tab
        mutate(across(everything(), as.character))) |>        # keep everything as text so the tabs can stack
  bind_rows(.id = "tab_name")                                 # stack all tabs, keeping the tab name
names(catch_raw)     

# ---- 1b. Give the catch columns standard names ----
# Your catch tabs already use the names site, date, species and count, so no renaming is needed
catch <- catch_raw |>
  select(site, date, species, count)   # keep the four columns

# ---- 1c. Clean the catch log ----
catch <- catch |>
  mutate(
    site = tidy_text(site),                        # standard site names
    species = tidy_text(species),                  # standard species names (e.g. mangrove_jack)
    date = as_date(parse_any_datetime(date)),      # text becomes a proper Date
    count = as.numeric(count)                      # text becomes a number
  ) |>
  select(date, site, species, count)

catch |>                                           # quick checks
  summarise(rows = n(), bad_dates = sum(is.na(date)), blank_counts = sum(is.na(count)))
distinct(catch, site)                              # should list each site once
distinct(catch, species)                           # should list each species once
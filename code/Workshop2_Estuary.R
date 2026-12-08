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

# ---- 1d. Metadata (site locations and zones) ----
# The metadata site column is called site_name, so it is renamed to site (zone already matches)
metadata <- read_csv(here::here("data/workshop2/estuary_metadata.csv")) |>
  rename(site = "site_name") |>                    # the metadata calls the site column site_name
  mutate(site = tidy_text(site),                   # same site format as the catch log
         zone = str_squish(zone))                  # remove stray spaces from zone names
# Put the zones in order from upstream to downstream
print(distinct(metadata, zone))
zone_order <- c("Upstream", "Middle", "Downstream", "Marine")
stopifnot(setequal(zone_order, unique(metadata$zone)))    # stops with an error if the names do not match
metadata <- metadata |>
  mutate(zone = factor(zone, levels = zone_order))

# ---- 1e. Sonde (water quality sensor) data ----
# The sonde time column is called timestamp, so it is renamed to datetime
sonde <- read_csv(here::here("data/workshop2/estuary_sonde_data.csv")) |>
  rename(datetime = "timestamp")   # the other columns already have the right names

cat("Turbidity values of -999 found:", sum(sonde$turbidity == -999, na.rm = TRUE), "\n")

sonde <- sonde |>
  mutate(
    site = tidy_text(site),                                  # same site format as the other tables
    datetime = parse_any_datetime(datetime),                 # messy text becomes a proper date-time
    across(where(is.numeric), \(x) na_if(x, -999))           # sensor error code -999 becomes NA
  )
cat("Missing turbidity values now:", sum(is.na(sonde$turbidity)), "\n")   # should be at least the number above
cat("Date-times that failed to parse:", sum(is.na(sonde$datetime)), "\n") # should be 0

# ---- 1f. Species dictionary (common name to scientific name) ----
# The dictionary already has common_name and scientific_name, so no renaming is needed
species_dictionary <- read_csv(here::here("data/workshop2/species_dictionary.csv")) |>
  mutate(common_name = tidy_text(common_name),       # same species format as the catch log
         scientific_name = str_squish(scientific_name)) |>
  distinct(common_name, scientific_name)

# ================= PHASE 2: RELATIONAL ARCHITECTURE =================

# ---- 2a. Daily summary of the water quality (the sensor logs every 15 minutes) ----
sonde_daily <- sonde |>
  mutate(date = as_date(floor_date(datetime, unit = "day"))) |>   # the day each reading belongs to
  group_by(site, date) |>
  summarise(
    temperature = mean(temperature, na.rm = TRUE),                 # daily mean temperature
    salinity    = mean(salinity, na.rm = TRUE),                    # daily mean salinity
    .groups = "drop"
  ) |>
  mutate(across(c(temperature, salinity), \(x) if_else(is.nan(x), NA_real_, x)))  # all-missing days become NA

# ---- 2b. Taxonomic translation: common names to scientific names ----
# Diagnostic: which catch species are NOT in the dictionary? (this should print 0 rows)
catch |>
  anti_join(species_dictionary, by = join_by(species == common_name)) |>
  distinct(species)

catch_scientific <- catch |>
  left_join(species_dictionary, by = join_by(species == common_name)) |>   # add the scientific name
  select(date, site, scientific_name, count)                              # drop the common name

# One row per site, day and species (adds up any repeated records)
catch_scientific <- catch_scientific |>
  group_by(site, date, scientific_name) |>
  summarise(count = sum(count, na.rm = TRUE), .groups = "drop")

# ================= PHASE 3: THE ZERO-CATCH FRAMEWORK =================
# Every species at every site on every sampling day: missing combinations appear as NA
catch_complete <- catch_scientific |>
  complete(site, date, scientific_name) |>             # every site x day x species combination
  mutate(count = coalesce(count, 0))               # coalesce(): replace each NA with 0 (no fish caught)

# ---- The grand join: catch + site metadata + daily water quality ----
master <- catch_complete |>
  left_join(metadata, by = join_by(site)) |>
  left_join(sonde_daily, by = join_by(site, date))

# Checks before moving on
anti_join(catch_complete, metadata, by = join_by(site)) |> distinct(site)   # sites without metadata (0 rows)
cat("Rows in master dataset:", nrow(master), "\n")
cat("Rows with missing salinity:", sum(is.na(master$salinity)), "\n")
glimpse(master)

# ================= PHASE 4: STATISTICAL EXTRACTION =================
# Mean, standard deviation and standard error of fish catch and salinity
summary_table <- master |>
  group_by(scientific_name, zone) |>
  summarise(
    n_samples     = n(),
    mean_count    = mean(count, na.rm = TRUE),
    sd_count      = sd(count, na.rm = TRUE),
    se_count      = sd(count, na.rm = TRUE) / sqrt(sum(!is.na(count))),
    mean_salinity = mean(salinity, na.rm = TRUE),
    sd_salinity   = sd(salinity, na.rm = TRUE),
    se_salinity   = sd(salinity, na.rm = TRUE) / sqrt(sum(!is.na(salinity))),
    .groups = "drop"
  ) |>
  mutate(across(where(is.numeric), \(x) round(x, 2)))     # round for easy reading
print(summary_table, n = Inf)

# ================= PHASE 5: VISUAL COMMUNICATION =================
# Italic facet labels: wrap each scientific name in italic('...') and use label_parsed
plot_data <- master |>
  mutate(species_label = paste0("italic('", scientific_name, "')"))

estuary_plot <- ggplot(plot_data, aes(x = salinity, y = count, colour = zone)) +
  geom_point(size = 2, alpha = 0.8) +                                         # one point per site-day
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              colour = "grey30", linewidth = 0.6) +                           # simple trend line
  facet_wrap(~ species_label, labeller = label_parsed) +                      # one panel per species, italic names
  scale_colour_viridis_d(name = "Estuary zone\n(upstream to downstream)") +   # colour-blind friendly colours
  labs(
    title = "Fish abundance along the Ross River Estuary salinity gradient",
    x = "Daily mean salinity (ppt)",
    y = "Fish caught (count per site-day)"
  ) +
  theme_minimal() +
  theme(strip.text = element_text(size = 11))
estuary_plot

# ---- Save the outputs ----
if (!dir.exists(here::here("output/figures"))) dir.create(here::here("output/figures"))
if (!dir.exists(here::here("output/tables"))) dir.create(here::here("output/tables"))
write_csv(master, here::here("output/tables/estuary_master_dataset.csv"))
write_csv(summary_table, here::here("output/tables/estuary_summary_table.csv"))
ggsave(here::here("output/figures/estuary_abundance_salinity.png"), plot = estuary_plot,
       width = 200, height = 150, units = "mm", dpi = 300)
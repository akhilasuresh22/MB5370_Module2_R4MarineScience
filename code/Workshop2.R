#--------------------WORKSHOP 2 ----------------------------

library(tidyverse)
library(palmerpenguins)  # penguin dataset
library(lubridate)       # dates and times (already inside tidyverse, safe to load)

# ---- 2.4 Lengthening: values stored in column names ----
# billboard has one column per week (wk1, wk2, ...). Stack them into week + rank.
billboard_long <- billboard |>
  pivot_longer(
    cols = starts_with("wk"),   # the columns to stack
    names_to = "week",          # new column that holds the old column names
    values_to = "rank",         # new column that holds the cell values
    values_drop_na = TRUE       # drop NAs that only exist because of the wide layout
  )
head(billboard_long)

# ---- 2.5 Widening: one observation spread over several rows ----
cms_wide <- cms_patient_experience |>
  pivot_wider(
    id_cols = starts_with("org"),   # columns that identify each organisation
    names_from = measure_cd,        # these values become the new column names
    values_from = prf_rate          # these values fill the new columns
  )
head(cms_wide)

#-------------------------------------------------------------------------------------------#

# ---- 2.6 Penguin pivots ----
# Stack the four measurements into two columns so we can plot them together
penguins_long <- penguins |>
  pivot_longer(
    cols = c(bill_length_mm, bill_depth_mm, flipper_length_mm, body_mass_g),
    names_to = "measurement_type",   # which measurement it is
    values_to = "value"              # the measured number
  )
head(penguins_long)

# One histogram panel per measurement
penguins_long |>
  drop_na(value) |>                                         # remove missing values
  ggplot(aes(x = value, fill = species)) +
  geom_histogram(bins = 30, alpha = 0.7, colour = "black") +
  facet_wrap(~ measurement_type, scales = "free_x") +       # separate x-axis for each panel
  theme_minimal() +
  labs(title = "Morphometric distributions across penguin species",
       x = "Measurement value", y = "Frequency")

# Mean body mass for each species on each island (long format)
mass_summary <- penguins |>
  drop_na(body_mass_g) |>
  group_by(species, island) |>
  summarise(mean_mass = mean(body_mass_g), .groups = "drop")
head(mass_summary)

# Widen it into a species-by-island table (NA = species not found on that island)
mass_matrix <- mass_summary |>
  pivot_wider(names_from = island, values_from = mean_mass)
head(mass_matrix)

# ---- 2.7 Separate and unite ----
# Split the "rate" column (cases/population) into two numeric columns
table3 |>
  separate(rate, into = c("cases", "population"), sep = "/", convert = TRUE)

# Join century and year back together (sep = "" means no separator)
table5 |>
  unite(new, century, year, sep = "")

# ---- 2.8 Cleaning text and dates ----
messy_sites <- tibble(
  site_id = c(" Nelly Bay", "nelly_bay", "NELLY BAY", " Geoffrey_Bay ", "geoffrey bay")
)

# CORRECT ORDER: trim spaces first, otherwise leading spaces turn into underscores
clean_sites <- messy_sites |>
  mutate(
    site_clean = str_trim(site_id),                                              # 1. remove spaces at the ends
    site_clean = str_to_lower(site_clean),                                       # 2. make lowercase
    site_clean = str_replace_all(site_clean, pattern = " ", replacement = "_")   # 3. spaces become underscores
  )
print(clean_sites)
distinct(clean_sites, site_clean)   # should show exactly 2 sites

# dmy() reads day/month/year and ymd() reads year-month-day
date_1 <- dmy("25/12/2026")
date_2 <- ymd("2026-12-25")
date_1 == date_2                    # TRUE means R sees the same date

# Date-times: add _hms for hours, minutes and seconds
sensor_data <- tibble(
  raw_time = c("14-05-2026 08:30:00", "14-05-2026 08:45:00", "14-05-2026 09:00:00"),
  temperature = c(24.5, 24.6, 24.4)
)
sensor_clean <- sensor_data |>
  mutate(true_time = dmy_hms(raw_time))   # text becomes a real date-time
print(sensor_clean)

# ---- 2.9 Joining tables ----
observations <- tibble(
  site_code = c("NB", "GB", "MI", "NB", "HB"),
  species = c("Trout", "Snapper", "Trout", "Cod", "Trout"),
  count = c(5, 2, 1, 3, 8)
)
site_metadata <- tibble(
  site_code = c("NB", "GB", "MI", "RP", "WP"),
  zone = c("Marine National Park", "Conservation Park", "Habitat Protection",
           "General Use", "Other Use"),
  lat = c(-19.16, -19.15, -19.14, -19.12, -19.11)
)

# left_join keeps every observation and adds zone and lat (NA where there is no match)
joined_data <- observations |>
  left_join(site_metadata, by = join_by(site_code))
print(joined_data)

# inner_join keeps only the rows that match in both tables
matched_data <- observations |>
  inner_join(site_metadata, by = join_by(site_code))
glimpse(matched_data)

# anti_join shows the observations with NO match (here: site HB)
missing_context <- observations |>
  anti_join(site_metadata, by = join_by(site_code))
print(missing_context)

# ---- 2.10 Missing values ----
# na_if(): turn a fake value (-999 = sensor error) into a real NA
logger_data <- tibble(
  depth_m = c(10, 20, 30, 40),
  temp_c = c(24.5, 24.1, -999, 23.5)
)
fixed_logger <- logger_data |>
  mutate(temp_c = na_if(temp_c, -999))
print(fixed_logger)

# coalesce(): replace NA with a known value (a blank cell meant zero sharks)
shark_counts <- tibble(
  site = c("Reef_A", "Reef_B", "Reef_C"),
  shark_count = c(3, NA, 5)
)
shark_fixed <- shark_counts |>
  mutate(shark_count = coalesce(shark_count, 0))
print(shark_fixed)

# NaN: 0 divided by 0 is "not a number" (Bay_2 will show NaN)
cpue_data <- tibble(
  site = c("Bay_1", "Bay_2"),
  catch = c(10, 0),
  effort_hours = c(2, 0)
)
cpue_calc <- cpue_data |>
  mutate(cpue = catch / effort_hours)   # catch per unit effort
print(cpue_calc)

# complete(): add the hidden zero rows (Reef_2 had no Pleopardus)
raw_catch <- tibble(
  site = c("Reef_1", "Reef_1", "Reef_2"),
  species = c("Pmaculatus", "Pleopardus", "Pmaculatus"),
  count = c(5, 2, 8)
)
full_catch_matrix <- raw_catch |>
  complete(site, species, fill = list(count = 0))
print(full_catch_matrix)

# drop_na(): remove rows where the key measurement is missing
sensor_log <- tibble(day = 1:4, salinity = c(35.2, 35.1, NA, 35.3))
clean_log <- sensor_log |>
  drop_na(salinity)
print(clean_log)

# ---- 2.11 Exercise 1: clean the messy island metadata ----
island_metadata <- tibble(
  island_name = c(" biscoe", "Dream ", "Torgersen"),
  station_install = c("15/01/2003", "22-03-2004", "05/11/2001"),
  latitude = c(-64.81, -64.73, -64.76)
)

clean_metadata <- island_metadata |>
  mutate(
    island_name = str_trim(island_name),       # remove hidden spaces
    island_name = str_to_title(island_name),   # "biscoe" becomes "Biscoe" to match penguins
    station_install = dmy(station_install)     # day-month-year text becomes a real Date
  )
print(clean_metadata)
all(clean_metadata$island_name %in% penguins$island)   # TRUE means the names now match

# ---- 2.11 Exercise 2: relational join ----
# The column is called island in penguins but island_name in the metadata, so we say so
penguins_spatial <- penguins |>
  left_join(clean_metadata, by = join_by(island == island_name))
head(penguins_spatial)   # scroll to the right to see station_install and latitude

# ---- 2.11 Exercise 3: wide summary matrix ----
max_mass_matrix <- penguins_spatial |>
  drop_na(body_mass_g) |>                                          # 1. drop missing body masses
  group_by(species, island) |>                                     # 2. group by species and island
  summarise(max_mass_g = max(body_mass_g), .groups = "drop") |>    # 3. maximum body mass in each group
  pivot_wider(names_from = island, values_from = max_mass_g)       # 4. species as rows, islands as columns
print(max_mass_matrix)
# ---- Housekeeping: start every script with an empty memory ----
objects()          # list everything stored in R's memory right now
rm(list = ls())    # delete everything stored in memory
objects()          # check it is empty: R prints character(0)

# ---- Load the packages we need ----
library(tidyverse) # data tools: dplyr, ggplot2, readr, tidyr and more
library(readxl)    # lets R read Excel (.xlsx) files

# ---- 1.4 Import data ----
# here::here() builds the file path from the project folder, so it works on any computer
benthic_cover <- read_csv(here::here("data/workshop1/reef_cover_log.csv"))               # comma-separated file
acoustic_stream <- read_tsv(here::here("data/workshop1/acoustic_telemetry_stream.txt"))  # tab-separated file
fisheries_annual <- read_excel(here::here("data/workshop1/fish_catch_data.xlsx"),
                               sheet = "Commercial_2026")                      # one sheet of an Excel file

# The mangrove file has 5 lines of field notes above the real column names,
# and uses different symbols for missing data. We tell R about both.
mangrove_data <- read_csv(
  here::here("data/workshop1/mangrove_survey_raw.csv"),
  skip = 5,                                         # skip the first 5 lines of notes
  na = c(".", "NA", "9999", "ND", "blank"))        # treat these entries as missing (NA)

# ---- 1.5 Tibble versus data frame ----
benthic_cover_df <- as.data.frame(benthic_cover) # convert the tibble to an old-style data frame
print(benthic_cover_df) # a data frame prints every row
print(benthic_cover)    # a tibble prints 10 rows and shows column types

#---------------------------------------------------------------------------------------------------------

# ---- 1.6 Palmer Penguins: look at a new dataset ----
library(palmerpenguins)# package that contains the penguin data
data("penguins")          # load the dataset into memory
glimpse(penguins)         # compact view: every column and its type
str(penguins)             # base R version of the same view
summary(penguins)         # quick statistics per column, including NA counts

# ---- 1.7 select(): choose columns ----
morphology_metrics <- select(penguins, species, bill_length_mm, bill_depth_mm, body_mass_g)
glimpse(morphology_metrics)
spatial_block <- select(penguins, species:island)    # a block of neighbouring columns
clean_scientific_fields <- select(penguins, -year)   # everything except year

# ---- filter(): choose rows ----
adelie_cohort <- filter(penguins, species == "Adelie")                          # one species
heavy_penguins <- filter(penguins, body_mass_g > 4500)                          # heavier than 4500 g
biscoe_gentoo <- filter(penguins, species == "Gentoo" & island == "Biscoe")     # both conditions true
sub_islands <- filter(penguins, island %in% c("Dream", "Torgersen"))            # either island

# ---- arrange(): sort rows ----
lightest_first <- arrange(penguins, body_mass_g)                                # smallest first
heaviest_first <- arrange(penguins, desc(body_mass_g))                          # largest first
stratified_morphology <- arrange(penguins, species, desc(bill_length_mm))       # by species, then bill length

# ---- The pipe |> passes the result of one step into the next ----
penguins_final <- penguins |>
  mutate(bill_ratio = bill_length_mm / bill_depth_mm) |>   # make a new column
  filter(species == "Adelie")                              # keep only Adelie

# ---- mutate(): calculate new columns ----
penguin_ratios <- penguins |>
  mutate(body_mass_kg = body_mass_g / 1000,                # grams to kilograms
         bill_ratio = bill_length_mm / bill_depth_mm)      # bill length divided by bill depth
glimpse(penguin_ratios)

#-----------------------------------------------------------------------------------------------------------------------

# ---- 1.8 Summaries by group ----
grouped_penguins <- group_by(penguins, species)   # split the data into one bucket per species
print(grouped_penguins)
species_mass_summary <- summarise(grouped_penguins, mean_mass_g = mean(body_mass_g))
print(species_mass_summary)   # two species show NA: the missing value trap

# na.rm = TRUE tells R to ignore missing values when it calculates
biological_signal <- penguins |>
  group_by(species, sex) |>
  summarise(
    sample_size = n(),                               # number of penguins in each group
    mean_mass_g = mean(body_mass_g, na.rm = TRUE),   # average body mass
    sd_mass_g = sd(body_mass_g, na.rm = TRUE),       # standard deviation of body mass
    .groups = "drop")                                # remove the grouping afterwards
print(biological_signal)

# ---- 1.9.2 Summarise and plot in one pipeline ----
mass_compare_plot <- penguins |>
  group_by(species, island) |>
  summarise(
    mean_mass = mean(body_mass_g, na.rm = TRUE),
    sd_mass = sd(body_mass_g, na.rm = TRUE),
    n = n(),
    .groups = "drop") |>
  ggplot(aes(x = species, y = mean_mass, colour = island)) +      # axes and colours
  geom_point(size = 3) +                                           # one dot per group mean
  geom_errorbar(aes(ymin = mean_mass - sd_mass,                   # error bars: mean +/- 1 SD
                    ymax = mean_mass + sd_mass),
                width = 0.2) +
  labs(title = "Mean Body Mass by Species and Island",
       subtitle = "Error bars represent standard deviation",
       y = "Mean Body Mass (g)", x = "Species") +                 # titles with units
  theme_minimal()                                                 # clean white background
mass_compare_plot    # show the plot

# ---- 1.10 Save the results ----
# here::here() always points to the project folder, even when this script is
# run from the report in docs/, so files always land in the right place
if (!dir.exists(here::here("output/figures"))) dir.create(here::here("output/figures"))
if (!dir.exists(here::here("output/tables"))) dir.create(here::here("output/tables"))
if (!dir.exists(here::here("Rdata"))) dir.create(here::here("Rdata"))

write_csv(biological_signal, here::here("output/tables/penguin_species_mass_summary.csv"))  # table as CSV
saveRDS(biological_signal, here::here("output/tables/penguin_species_mass_summary.rds"))    # table as R file
ggsave(here::here("output/figures/mass_compare_plot.png"), plot = mass_compare_plot,
       width = 120, height = 120, units = "mm", dpi = 300)                                   # figure as PNG
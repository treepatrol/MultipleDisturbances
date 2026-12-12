library(readxl)
library(dplyr)
library(janitor)

path <- "/Users/jennifercribbs/Documents/SEKI_beetles/SEKI_WPBR_IRMA/SEKI_WPBR_Data_1993_2017_20200130.xlsx"
excel_sheets(path)

# load relevant sheets
trees <- read_excel(path, sheet = "ModelDataTable") |> clean_names()
plots <- read_excel(path, sheet = "Plot_Details") |> clean_names()

# Is plot + tree ID unique? Also check for missing IDs.
trees |> count(plot_id, tree_id) |> filter(n > 1)
trees |> filter(is.na(plot_id) | is.na(tree_id))

# Does every tree link to exactly one source plot?
plots |> count(plot_id) |> filter(n > 1)
anti_join(trees |> distinct(plot_id), plots |> distinct(plot_id),
          by = "plot_id")

# Inspect the original codes before recoding blanks, mortality, or ingrowth.
trees |> count(era95_status, era13_status, era13_mort,
               era13_ingrowth, sort = TRUE)
trees |> count(tree_species, era95_wpbr, era13_wpbr, sort = TRUE)

trees |>
  group_by(plot_id) |>
  summarise(
    n_years_95 = n_distinct(era95_year, na.rm = TRUE),
    n_years_13 = n_distinct(era13_year, na.rm = TRUE),
    .groups = "drop"
  ) |>
  filter(n_years_95 != 1L | n_years_13 != 1L)

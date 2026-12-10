library(readxl)
library(dplyr)
library(janitor)

path <- "/Users/jennifercribbs/Documents/SEKI_beetles/SEKI_WPBR_IRMA/SEKI_WPBR_Data_1993_2017_20200130.xlsx"
excel_sheets(path)

# Replace these with the actual sheet names printed above.
trees <- read_excel(path, sheet = "Trees") |> clean_names()
plots <- read_excel(path, sheet = "Plots") |> clean_names()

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
# 17_stage4f_authorities.R ------------------------------------------------------------------
# Stage 4F. Build the list of authorities to search. The list is NOT hard-coded: it is the union of
# the authority values (col 3) in the prefilled workbook and the authority field (organizaci) of the
# full RUNAP shapefile. Acronyms (used only to build search queries) come from the hand-kept file
# data/manual/stage4f_authority_acronyms.csv; authorities missing from it are flagged.
#
# Output: data/intermediate/stage4f_authorities.csv
# Run from the project root:  Rscript scripts/17_stage4f_authorities.R

source("scripts/helpers.R")
library(sf)
library(openxlsx2)

wb <- wb_load(file.path(dir_out, "Colombia_PA_data_request_prefilled.xlsx"))
datos <- wb_to_df(wb, sheet = "Datos", start_row = 4, col_names = FALSE)
in_workbook <- datos |> count(authority = C, name = "n_workbook_rows") |> filter(!is.na(authority))

runap <- st_read(file.path(dir_raw, "runap", "runap.shp"), quiet = TRUE) |> st_drop_geometry()
in_runap <- runap |> count(authority = organizaci, name = "n_runap_all")

acr <- read_csv("data/manual/stage4f_authority_acronyms.csv", show_col_types = FALSE) |>
  rename(authority = 1)

# Authorities with no RUNAP area and no workbook row (CSB, urban authorities) come only from the acronym file
authorities <- full_join(in_workbook, in_runap, by = "authority") |>
  full_join(acr, by = "authority") |>
  mutate(across(starts_with("n_"), \(x) replace_na(x, 0L))) |>
  arrange(desc(n_workbook_rows))

if (any(is.na(authorities$acronym))) {
  cat("WARNING: no acronym for:\n"); print(filter(authorities, is.na(acronym))$authority)
}
write_excel_csv(authorities, file.path(dir_int, "stage4f_authorities.csv"), na = "")
print(as.data.frame(authorities[c("acronym", "n_workbook_rows", "n_runap_all")]))

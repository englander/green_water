# 18h_urban_to_car.R -----------------------------------------------------------------------
# User decision of 23/12/2026: no data request is sent to the urban environmental authorities (AMVA, DAGMA,
# EPA Cartagena, SDA, Barranquilla Verde): their areas are inside city limits, outside the scope of the study.
# Their rows stay in the master workbook; 22_split_by_authority.R writes no file for them. A protected area that
# falls under a CAR must still reach that CAR, so such rows are COPIED to the CAR (new row ID URB-...).
#   data/intermediate/urban_authority_rows.csv  every urban row and what was done with it (for review)
#   data/intermediate/urban_new_rows.csv        row IDs of the copies (read by 02)
#   data/intermediate/urban_fills.csv           their cells (read by 02)
# Run after 18g and before 02:  Rscript scripts/18h_urban_to_car.R

source("scripts/helpers.R")
read_chr <- \(f) read_csv(f, show_col_types = FALSE, col_types = cols(.default = col_character()))

acro   <- read_chr("data/manual/stage4f_authority_acronyms.csv")
urban  <- acro$authority[acro$acronym %in% c("AMVA", "DAGMA", "EPA Cartagena", "SDA", "Barranquilla Verde")]
stopifnot(length(urban) == 5)

# cells of the earlier stages (the copies written by an earlier run are left out)
cells <- read_chr(file.path(dir_int, "stage1_fills.csv")) |> filter(!str_starts(row_id, "URB-"))
rows  <- cells |> filter(col == "3", value %in% urban) |> select(row_id, authority = value)

# Decision for every urban row (the script stops if a new urban row appears without one)
decisions <- tribble(
  ~row_id,                    ~copy_to, ~new_row_id,   ~reason,
  "RUNAP-418",                NA,       NA,            "Cerro Nutibara: urban hill in Medellín declared by AMVA (Resolución 511 of 2009); no CAR involved.",
  "RUNAP-593",                NA,       NA,            "Cerro El Volador: urban hill in Medellín declared by AMVA (Resolución 510 of 2009); no CAR involved.",
  "HUM-16",                   NA,       NA,            "Trianón - Heliodora (Envigado): AMVA area; the only CAR mention is Humboldt's duplicate row under CDMB (in Santander), which is misfiled.",
  "WEB-BARRANQUILLAVERDE-01", "CRA",    "URB-CRA-01",  "Ciénaga de Mallorquín: the proposed polygon exceeds Barranquilla Verde's jurisdiction; the CRA said it intends to join the declaration (Minambiente diagnosis, 2024) and contracted a management plan.",
  "WEB-DAGMA-01",             NA,       NA,            "Cuenca Media del Río Lili (Cali): the CVC stated that the declaration of the reserve is DAGMA's (El País, 06/07/2026); not copied, please confirm.")
stopifnot("an urban row has no decision" = setequal(rows$row_id, decisions$row_id))

name_of <- \(id) cells$value[cells$row_id == id & cells$col == "2"]
report <- rows |> left_join(decisions, by = "row_id") |> mutate(area = map_chr(row_id, name_of), .after = row_id)
write_excel_csv(report, file.path(dir_int, "urban_authority_rows.csv"), na = "")

copies <- filter(report, !is.na(copy_to))
fills <- map(seq_len(nrow(copies)), \(i) {
  r <- copies[i, ]
  car <- acro$authority[acro$acronym == r$copy_to]
  orig <- filter(cells, row_id == r$row_id, col != "34")
  obs <- paste0("Fila copiada de ", r$authority, " (autoridad ambiental urbana, a la que no se envía esta solicitud). ",
                "Según las fuentes, esa entidad adelanta la ruta de declaratoria, el polígono propuesto supera su jurisdicción y la ",
                r$copy_to, " manifestó su intención de participar. Si la ", r$copy_to, " no participa en este proceso, por favor indíquelo aquí.")
  tpl <- filter(orig, col == "2")
  bind_rows(
    orig |> mutate(value = if_else(col == "3", car, value),
                   note = paste0("Copied from row ", r$row_id, " (", r$authority, "; decision of 23/12/2026). ", r$reason, " ", note)),
    tpl |> mutate(col = "34", value = obs, note = paste0("Note added for the CAR when the row was copied from ", r$row_id, ". ", r$reason))
  ) |>
    transmute(row_id = r$new_row_id, col = as.integer(col), value, source, accessed, note) |>
    arrange(col)
}) |> list_rbind()

write_excel_csv(fills, file.path(dir_int, "urban_fills.csv"), na = "")
write_excel_csv(tibble(row_id = copies$new_row_id), file.path(dir_int, "urban_new_rows.csv"), na = "")
cat("Urban rows:", nrow(report), "| copied to a CAR:", nrow(copies), "\n")
print(as.data.frame(select(report, row_id, area, authority, copy_to)), right = FALSE)

# 02_write_stage1_workbook.R -------------------------------------------------------
# Stage 1 output: write the RUNAP values into the rebuilt template and add the "Fuentes" sheet.
#
# Inputs : data/intermediate/runap_public_areas.csv (from 01_runap_shapefile.R)
# Output : data/intermediate/prefilled_before_stage5.xlsx (34 columns, unsorted; Stage 5 makes the final files)
#
# Filled columns of "Datos": 2 name, 3 environmental authority, 6 category, 20 RUNAP code,
# 21 RUNAP inscription date, 30 declared-boundary shapefile name, 32 declared area (ha).
# Columns 4-5 (department, municipality) stay blank: the RUNAP shapefile has no such fields.
# The template file is never touched; the workbook is rebuilt by build_template().

source("scripts/helpers.R")
source("scripts/00_build_template.R")      # defines build_template(); does not run it

TEMPLATE_FILE <- "Colombia_PA_data_request_template.xlsx"
# Stage 5 (21_build_master.R) sorts, shades and trims this workbook and writes the final master to
# output/Colombia_PA_data_request_prefilled.xlsx; this unsorted 34-column version stays in data/intermediate/.
OUT_FILE      <- file.path(dir_int, "prefilled_before_stage5.xlsx")
stopifnot(normalizePath(OUT_FILE, mustWork = FALSE) != normalizePath(TEMPLATE_FILE, mustWork = FALSE))

RUNAP_ZIP_URL <- "https://storage.googleapis.com/pnn_geodatabase/runap/latest.zip"
accessed <- access_date(RUNAP_ZIP_URL)

areas <- read_csv(
  file.path(dir_int, "runap_public_areas.csv"),
  col_types = cols(.default = col_character(), declared_area_ha = col_double(), geographic_area_ha = col_double())
) |>
  arrange(as.integer(runap_code))                       # provisional order; Stage 5 sorts the rows
areas <- areas |> mutate(datos_row = 3L + row_number())  # data starts on row 4

# Rows added by later stages (candidate or pipeline areas that are not in RUNAP): one file per stage with
# a row_id column, placed below the RUNAP rows in this order. Stage 3 = PNN pipeline, Stage 4 = Humboldt, Stage 4F = web-search
# candidates, Stage 4G = MADS zonas de protección, urban = rows of urban authorities copied to a CAR (18h).
extra_files <- file.path(dir_int, c("stage3_new_rows.csv", "stage4_new_rows.csv", "stage4f_new_rows.csv",
                                    "stage4g_new_rows.csv", "urban_new_rows.csv"))
extra_rows  <- map(extra_files[file.exists(extra_files)],
                   \(f) read_csv(f, col_types = cols(.default = col_character())) |> select(row_id)) |>
  list_rbind() |>
  mutate(datos_row = 3L + nrow(areas) + row_number())
stopifnot(!anyDuplicated(c(areas$row_id, extra_rows$row_id)))
row_map <- bind_rows(select(areas, row_id, datos_row), extra_rows)              # row_id -> row of "Datos"

# ---- 1. Category list: template regional categories + national ones in RUNAP ---------
national_order <- CATEGORIAS_NACIONALES        # defined in 00_build_template.R
national_in_data <- areas |> filter(nivel == "Nacional") |> pull(categoria) |> unique()
# every national category in the data must be in the list; the list may hold more (e.g. "Vía Parque",
# whose only area is excluded as marine) so the dropdown keeps all the national categories of RUNAP
stopifnot(all(national_in_data %in% national_order))
categorias <- c(head(CATEGORIAS_TEMPLATE, -1), national_order, "Otra")   # "Otra" stays last

wb <- build_template(categorias = categorias, n_data_rows = max(200L, nrow(row_map)))

# ---- 2. What goes where, and where it came from ---------------------------------------
src_note <- "Public RUNAP shapefile (latest.zip), runap.shp"
fill_spec <- tribble(
  ~col, ~field,             ~source_field, ~note,
  2L,   "name",             "ap_nombre",   NA,
  3L,   "authority",        "organizaci",  NA,
  6L,   "categoria",        "ap_categor",  "RUNAP category name mapped to the dropdown value",
  20L,  "runap_code",       "ap_id",       "RUNAP area ID (same number as in the runap.parquesnacionales.gov.co/area-protegida/ URL)",
  21L,  "inscription_date", "fecha_insc",  "Date of inscription in RUNAP; this is NOT the declaration date",
  30L,  "shp_file",         NA,            "Declared boundary exported from the RUNAP shapefile (output/shapefiles/declared/)",
  32L,  "declared_area_ha", "area_ha_to",  "Area from the administrative acts (RUNAP 'Area actos administrativos'), not the GIS-measured area"
)

fills <- pmap(fill_spec, \(col, field, source_field, note) {
  areas |>
    transmute(
      row_id, datos_row, col = col,
      value = as.character(.data[[field]]),
      source = if (is.na(source_field)) paste0(src_note, " geometry, ", RUNAP_ZIP_URL)
               else paste0(RUNAP_ZIP_URL, " | runap.shp field ", source_field),
      accessed = accessed,
      note = note,
      condition = condition, registro_date = registro_date, inscription_date = inscription_date
    )
}) |> list_rbind() |>
  filter(!is.na(value)) |>
  mutate(
    # extra context kept in the notes, not in the cells sent to the authorities
    note = case_when(
      col == 2L  ~ paste0("RUNAP condition: ", coalesce(condition, "(blank)")),
      col == 21L & !is.na(registro_date) & registro_date != inscription_date ~
        paste0(note, "; fecha_regi (registro) is ", registro_date),
      TRUE ~ note
    )
  ) |>
  select(row_id, datos_row, col, value, source, accessed, note) |>
  arrange(datos_row, col)

# Later stages hand their cells over as data/intermediate/stage<N>_fills.csv (no sheet row:
# the row is looked up here). Stage 2 adds cols 7, 18, 19 (04_scrape_runap_acts.R) and cols 4, 5 (05_fetch_runap_geography.R);
# Stage 3 adds the cells of the PNN pipeline rows (07_pnn_pipeline.R).
# Stage 4 (Humboldt) adds cols 15-17, 33, 34 and the candidate rows (16_write_humboldt_to_prefilled.R).
# stage1_fills.csv then holds all cells written so far (02b compares the workbook with it).
for (extra in file.path(dir_int, c("stage2_fills.csv", "stage2_geo_fills.csv", "stage3_fills.csv", "stage4_fills.csv",
                                   "stage4f_fills.csv", "stage4g_fills.csv", "urban_fills.csv"))) {
  if (!file.exists(extra)) next
  more <- read_csv(extra, col_types = cols(.default = col_character())) |>
    mutate(col = as.integer(col)) |>
    left_join(row_map, by = "row_id") |>
    select(row_id, datos_row, col, value, source, accessed, note)
  stopifnot(!anyNA(more$datos_row))
  # later stages fill blank cells only; they never overwrite an earlier value
  stopifnot("a later stage would overwrite a filled cell" = !nrow(semi_join(more, fills, by = c("row_id", "col"))))
  fills <- bind_rows(fills, more) |> arrange(datos_row, col)
}

write_csv(fills, file.path(dir_int, "stage1_fills.csv"))

# ---- 3. Write into "Datos" -------------------------------------------------------------
# Write only non-NA values, one contiguous run at a time, so empty cells stay truly empty.
write_runs <- function(wb, sheet, col, rows, values) {
  keep <- !is.na(values); rows <- rows[keep]; values <- values[keep]
  if (!length(rows)) return(invisible(wb))
  run <- cumsum(c(TRUE, diff(rows) != 1))
  for (g in unique(run)) {
    wb$add_data(sheet, values[run == g], dims = paste0(int2col(col), rows[run == g][1]), col_names = FALSE)
  }
  invisible(wb)
}

for (cc in sort(unique(fills$col))) {            # stage 1 columns plus any added by later stages
  f <- filter(fills, col == cc)
  # the area is a number; everything else (dates, codes, names) is text, as in the template
  vals <- if (cc == 32L) as.numeric(f$value) else f$value
  write_runs(wb, "Datos", cc, f$datos_row, vals)
}

# ---- 4. "Fuentes": one row per filled cell ---------------------------------------------
fuentes_cols <- c("ID de fila (Row ID)", "Columna (Column no.)", "Valor (Value)",
                  "Fuente: URL o archivo (Source)", "Fecha de acceso (Date accessed)", "Notas (Notes)")
wb$add_worksheet("Fuentes")
for (j in seq_along(fuentes_cols)) wb$add_data("Fuentes", fuentes_cols[j], dims = paste0(int2col(j), "1"), col_names = FALSE)
n_f <- nrow(fills)
write_runs(wb, "Fuentes", 1, 2:(n_f + 1), fills$row_id)
write_runs(wb, "Fuentes", 2, 2:(n_f + 1), fills$col)
write_runs(wb, "Fuentes", 3, 2:(n_f + 1), fills$value)
write_runs(wb, "Fuentes", 4, 2:(n_f + 1), fills$source)
write_runs(wb, "Fuentes", 5, 2:(n_f + 1), fills$accessed)
write_runs(wb, "Fuentes", 6, 2:(n_f + 1), fills$note)

# Humboldt statements about cells left blank (stage4_blank_notes.csv): formerly Fuentes rows with an empty value (now off, see below)
# Decision 22/12/2026: these notes are NOT written to the workbook. The authorities who receive it do not need
# to know that Humboldt did not review an area (or other internal reasons); a blank cell already tells them
# to fill it in. The notes stay in stage4_blank_notes.csv as an internal record only.
WRITE_BLANK_NOTES <- FALSE
blank_file <- file.path(dir_int, "stage4_blank_notes.csv")
if (WRITE_BLANK_NOTES && file.exists(blank_file)) {
  bn <- read_csv(blank_file, col_types = cols(.default = col_character()))
  r2 <- n_f + 1 + seq_len(nrow(bn))
  write_runs(wb, "Fuentes", 1, r2, bn$row_id)
  write_runs(wb, "Fuentes", 2, r2, bn$col)            # text, e.g. "15-17" or "unlisted"
  write_runs(wb, "Fuentes", 4, r2, bn$source)
  write_runs(wb, "Fuentes", 5, r2, bn$accessed)
  write_runs(wb, "Fuentes", 6, r2, bn$note)
  n_f <- n_f + nrow(bn)
}

wb <- wb |>
  wb_add_font("Fuentes", paste0("A1:F", n_f + 1), name = "Arial", size = 11) |>
  wb_add_font("Fuentes", "A1:F1", name = "Arial", size = 11, bold = TRUE, color = wb_color(hex = "FFFFFFFF")) |>
  wb_add_fill("Fuentes", "A1:F1", color = wb_color(hex = "FF1F4E78")) |>
  wb_add_cell_style("Fuentes", "A1:F1", vertical = "center", wrap_text = TRUE) |>
  wb_set_col_widths("Fuentes", cols = 1:6, widths = c(16, 12, 40, 70, 16, 70)) |>
  wb_freeze_pane("Fuentes", first_row = TRUE) |>
  wb_add_filter("Fuentes", rows = 1, cols = 1:6)

wb_save(wb, OUT_FILE, overwrite = TRUE)
cat("Saved", OUT_FILE, "|", nrow(areas), "areas,", nrow(fills), "filled cells\n")
# scripts/02b_check_stage1.R reads the file back and reports what it contains

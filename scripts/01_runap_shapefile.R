# 01_runap_shapefile.R ------------------------------------------------------------
# Stage 1. Download the RUNAP shapefile, describe it, drop the private reserves (RNSC) and the
# mostly-marine areas, tidy the public areas and export one declared-boundary shapefile per area.
#
# Inputs : https://storage.googleapis.com/pnn_geodatabase/runap/latest.zip (cached in data/raw/runap/)
# Outputs: data/intermediate/runap_public_areas.csv   one row per public area (no geometry)
#          data/intermediate/runap_counts_*.csv       condition / category counts
#          output/shapefiles/declared/*.shp           one shapefile per public area
#          data/intermediate/issues_log.csv           values left blank because the source is unclear
#
# Run from the project root:  Rscript scripts/01_runap_shapefile.R

source("scripts/helpers.R")
library(sf)

RUNAP_ZIP_URL <- "https://storage.googleapis.com/pnn_geodatabase/runap/latest.zip"
RNSC <- "Reserva Natural de la Sociedad Civil"      # private reserves: excluded entirely
MARINE_SHARE_MAX <- 0.5      # marine protected areas are excluded: more than 50 % of the declared area is marine

# ---- 1. Download (cached) and read ---------------------------------------------
runap_dir <- file.path(dir_raw, "runap")
zip_path  <- file.path(runap_dir, "latest.zip")
cached_download(RUNAP_ZIP_URL, zip_path)
unzip(zip_path, exdir = runap_dir)
runap <- st_read(file.path(runap_dir, "runap.shp"), quiet = TRUE)

# ---- 2. Describe the file ------------------------------------------------------
cat("Rows:", nrow(runap), "| CRS:", st_crs(runap)$input, "\n\nField names:\n")
print(names(runap))

runap_tbl <- runap |> st_drop_geometry() |> as_tibble()     # attributes only, for printing

cat("\nCounts by condition (condicion):\n")
cond_counts <- count(runap_tbl, condicion, sort = TRUE)
print(cond_counts)

cat("\nCounts by management category (ap_categor):\n")
cat_counts <- count(runap_tbl, ap_categor, sort = TRUE)
print(cat_counts, n = Inf)

cat("\nCondition by category:\n")
runap_tbl |> count(ap_categor, condicion) |>
  pivot_wider(names_from = condicion, values_from = n, values_fill = 0) |>
  print(n = Inf, width = Inf)

write_csv(cond_counts, file.path(dir_int, "runap_counts_condition.csv"))
write_csv(cat_counts,  file.path(dir_int, "runap_counts_category.csv"))

# ---- 3. Drop RNSC, map categories ----------------------------------------------
stopifnot(!anyNA(runap$ap_categor))
public <- runap |> filter(ap_categor != RNSC)
cat("\nDropped RNSC:", nrow(runap) - nrow(public), "| public areas:", nrow(public), "\n")

# Marine areas are out of scope. area_ha_to = total and area_ha_ma = marine hectares of the
# administrative acts (the area behind col 32; area_ha_te + area_ha_ma = area_ha_to in every row).
# An area is dropped when more than MARINE_SHARE_MAX of that area is marine. The full list of
# dropped areas is printed and saved so it can be reviewed.
public <- public |> mutate(marine_share = area_ha_ma / na_if(area_ha_to, 0))
marine <- public |> st_drop_geometry() |> as_tibble() |> filter(marine_share > MARINE_SHARE_MAX) |>
  transmute(ap_id, ap_nombre, ap_categor, organizaci, declared_ha = area_ha_to,
            marine_ha = area_ha_ma, marine_share = round(marine_share, 3)) |>
  arrange(desc(marine_share))
cat("\nDropped marine areas (more than ", MARINE_SHARE_MAX * 100, "% marine): ", nrow(marine), "\n", sep = "")
print(marine, n = Inf, width = Inf)
cat("Areas just below the cutoff (marine share 30-50 %, kept):\n")
public |> st_drop_geometry() |> as_tibble() |>
  filter(marine_share >= 0.3, marine_share <= MARINE_SHARE_MAX) |>
  transmute(ap_id, ap_nombre, marine_share = round(marine_share, 3)) |> print(n = Inf)
write_csv(marine, file.path(dir_int, "runap_marine_dropped.csv"))
public <- public |> filter(is.na(marine_share) | marine_share <= MARINE_SHARE_MAX) |> select(-marine_share)
cat("Kept public land / mixed areas:", nrow(public), "\n")

# RUNAP category (plural, as in the shapefile) -> dropdown value ("Listas" column A)
category_map <- tribble(
  ~ap_categor,                                    ~categoria,                                   ~nivel,
  "Parques Naturales Regionales",                 "Parque Natural Regional (PNR)",              "Regional",
  "Reservas Forestales Protectoras Regionales",   "Reserva Forestal Protectora Regional (RFPR)", "Regional",
  "Distritos Regionales de Manejo Integrado",     "Distrito Regional de Manejo Integrado (DRMI)", "Regional",
  "Distritos de Conservación de Suelos",          "Distrito de Conservación de Suelos (DCS)",   "Regional",
  "Áreas de Recreación",                          "Área de Recreación",                         "Regional",
  "Parque Nacional Natural",                      "Parque Nacional Natural",                    "Nacional",
  "Santuario de Fauna y Flora",                   "Santuario de Fauna y Flora",                 "Nacional",
  "Santuario de Flora",                           "Santuario de Flora",                         "Nacional",
  "Reservas Forestales Protectoras Nacionales",   "Reserva Forestal Protectora Nacional",       "Nacional",
  "Distritos Nacionales de Manejo Integrado",     "Distrito Nacional de Manejo Integrado",      "Nacional",
  "Vía Parque",                                   "Vía Parque",                                 "Nacional",
  "Área Natural Única",                           "Área Natural Única",                         "Nacional",
  "Reserva Natural",                              "Reserva Natural",                            "Nacional"
)
unmapped <- setdiff(unique(public$ap_categor), category_map$ap_categor)
if (length(unmapped)) stop("Unmapped RUNAP categories (never guess): ", toString(unmapped))

# ---- 4. Tidy the public areas --------------------------------------------------
areas <- public |>
  left_join(category_map, by = "ap_categor") |>
  mutate(
    row_id           = paste0("RUNAP-", ap_id),
    runap_code       = as.character(as.integer(ap_id)),      # same number as in the RUNAP page URL
    inscription_date = ymd(fecha_insc, quiet = TRUE),         # "NaT" and blanks become NA
    registro_date    = ymd(fecha_regi, quiet = TRUE),
    declared_area_ha = area_ha_to,                            # "Area actos administrativos" on the RUNAP page
    shp_file         = sprintf("runap_%s_%s.shp", runap_code, slugify(ap_nombre))
  )
stopifnot(!anyDuplicated(areas$shp_file), !anyDuplicated(areas$row_id))

# Values that are missing or odd in the source: leave blank / keep as is, and log them
issues <- bind_rows(
  areas |> st_drop_geometry() |> filter(is.na(condicion)) |>
    transmute(row_id, column = "condicion", issue = "Condition is blank in RUNAP"),
  areas |> st_drop_geometry() |> filter(condicion == "REGISTRADO") |>
    transmute(row_id, column = "condicion", issue = "Condition 'REGISTRADO' (not 'REGISTRADA'); recorded as in the source"),
  areas |> st_drop_geometry() |> filter(is.na(inscription_date)) |>
    transmute(row_id, column = "21", issue = paste0("Inscription date missing or unreadable (fecha_insc = '", fecha_insc, "')")),
  areas |> st_drop_geometry() |> filter(is.na(declared_area_ha) | declared_area_ha <= 0) |>
    transmute(row_id, column = "32", issue = "Declared area (area_ha_to) is missing or zero")
)
write_issues(issues, "stage1")
cat("\nIssues logged:", nrow(issues), "\n")

# ---- 5. One declared-boundary shapefile per area -------------------------------
shp_dir <- file.path(dir_out, "shapefiles", "declared")
dir.create(shp_dir, recursive = TRUE, showWarnings = FALSE)

for (i in seq_len(nrow(areas))) {
  path <- file.path(shp_dir, areas$shp_file[i])
  areas[i, ] |>
    transmute(ap_id, nombre = ap_nombre, categoria = ap_categor, condicion, area_ha = declared_area_ha) |>
    st_write(path, delete_dsn = file.exists(path), quiet = TRUE,   # overwrite on re-runs
             layer_options = "ENCODING=UTF-8")
  if (i %% 100 == 0) cat("  shapefiles written:", i, "of", nrow(areas), "\n")
}
# Remove shapefiles left over from earlier runs for areas that are no longer kept
stems <- tools::file_path_sans_ext(areas$shp_file)
existing <- list.files(shp_dir, full.names = TRUE)
stale <- existing[!(tools::file_path_sans_ext(basename(existing)) %in% stems)]
if (length(stale)) {
  unlink(stale)
  cat("Removed", n_distinct(tools::file_path_sans_ext(basename(stale))), "leftover shapefiles of excluded areas\n")
}
cat("Shapefiles in", shp_dir, ":", length(list.files(shp_dir, pattern = "\\.shp$")), "\n")

# ---- 6. Save the tidy table ----------------------------------------------------
areas_tbl <- areas |>
  st_drop_geometry() |>
  as_tibble() |>
  transmute(
    row_id, runap_code, name = ap_nombre, condition = condicion,
    runap_category = ap_categor, categoria, nivel,
    authority = organizaci, declared_area_ha, geographic_area_ha = area_ha__1,
    inscription_date = fmt_date(inscription_date), registro_date = fmt_date(registro_date),
    territorial = territoria, url, shp_file
  )
write_csv(areas_tbl, file.path(dir_int, "runap_public_areas.csv"))

# ---- 7. Summaries for review ---------------------------------------------------
cat("\nPublic areas by level and category:\n")
print(count(areas_tbl, nivel, categoria), n = Inf)

cat("\nPublic areas by condition:\n")
print(count(areas_tbl, condition, sort = TRUE))

cat("\nAuthority by level (national areas not run by PNN are worth a look):\n")
print(count(areas_tbl, nivel, authority) |> filter(nivel == "Nacional" | n >= 10), n = Inf, width = Inf)

cat("\nInscription date vs registro date (public areas):\n")
cat("  different:", sum(areas_tbl$inscription_date != areas_tbl$registro_date, na.rm = TRUE),
    "| registro missing:", sum(is.na(areas_tbl$registro_date)), "\n")
cat("  inscription year:\n")
print(count(areas_tbl, year = str_sub(inscription_date, -4)), n = Inf)

# Cols 4-5 (department, municipality): checked against the real field names, not assumed
geo_fields <- str_subset(names(runap), regex("depart|dpto|munic|mpio", ignore_case = TRUE))
if (length(geo_fields)) {
  cat("\nPossible department / municipality fields in the shapefile:", toString(geo_fields),
      "\n  -> review before filling cols 4-5.\n")
} else {
  cat("\nDepartment / municipality fields in the shapefile: NONE (checked all", ncol(runap),
      "field names above). Cols 4-5 stay blank.\n")
}

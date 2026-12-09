# 05_fetch_runap_geography.R --------------------------------------------------------------
# Stage 2 (added): department(s) and municipality(ies), cols 4 and 5 of "Datos".
# The RUNAP shapefile has no such fields, but the RUNAP area page loads them from a public
# JSON API (found with 03_probe_runap_pages.R):
#   https://runapbackend.parquesnacionales.gov.co/v2/contextos/area/{id}
# Its items with categoria == "DIVISION_POLITICA" are the departments (clase DEPARTAMENTO) and
# municipalities (clase MUNICIPIO) that the area's boundary overlaps, each with the
# overlapping area in hectares.
#
# Inputs : data/intermediate/runap_public_areas.csv  (from 01_runap_shapefile.R)
# Outputs: data/raw/runap_geo/{id}.json                  cached API responses (1 request/second)
#          data/intermediate/runap_geography.csv         every department/municipality entry
#          data/intermediate/runap_geography_slivers.csv tiny overlaps (< 1 % of the area): left out of the cells
#          data/intermediate/stage2_geo_fills.csv        cells for cols 4 and 5 (read by script 02)
#          data/intermediate/issues_log.csv              stage "stage2_geo" rows
#
# Values are written as RUNAP spells them (upper case), largest overlap first, separated by "; ".
# SLIVERS: RUNAP lists every department/municipality the boundary touches, even by a fraction of
# a hectare (usually a mismatch between the park and the political boundaries). To keep the
# cells clear for the authorities, an entry whose overlap is under SLIVER_SHARE (1 %) of the
# area's total overlap is LEFT OUT OF THE CELL (the largest entry is always kept). Nothing is
# lost: left-out entries, with their hectares, are in the Fuentes note of the cell and in
# runap_geography_slivers.csv. Areas for which RUNAP lists nothing stay blank and are logged.
# MARINE LABEL: for areas with a sea part RUNAP also lists a "department" and "municipality"
# called MARINO. That is a label for the sea, not a place, so it is never written to the cells
# (it is kept in the Fuentes note and in the slivers file, and not counted in the shares).
#
# Run from the project root, then re-run 02 and 02b so the workbook picks up the cells:
#   Rscript scripts/05_fetch_runap_geography.R

source("scripts/helpers.R")

API_BASE  <- "https://runapbackend.parquesnacionales.gov.co/v2/contextos/area/"
PAGE_BASE <- "https://runap.parquesnacionales.gov.co/area-protegida/"
TEST_IDS  <- c("6", "484", "3478")
geo_dir   <- file.path(dir_raw, "runap_geo")
dir.create(geo_dir, recursive = TRUE, showWarnings = FALSE)
SLIVER_SHARE <- 0.01                      # entries below 1 % of the area's total overlap are left out of the cells

areas <- read_csv(file.path(dir_int, "runap_public_areas.csv"), col_types = cols(.default = col_character()))

# ---- 1. Download (cached; test pages first) ----------------------------------------------
fetch_geo <- function(code) {
  url  <- paste0(API_BASE, code)
  dest <- file.path(geo_dir, paste0(code, ".json"))
  tryCatch({ cached_download(url, dest); NA_character_ }, error = \(e) conditionMessage(e))
}
codes <- c(intersect(TEST_IDS, areas$runap_code), setdiff(areas$runap_code, TEST_IDS))
fetch_error <- character(length(codes))
for (i in seq_along(codes)) {
  fetch_error[i] <- fetch_geo(codes[i])
  if (i %% 50 == 0) cat("  requested", i, "of", length(codes), "areas\n")
}
fetch_status <- tibble(runap_code = codes, fetch_error = fetch_error)
cat("API requests failed:", sum(!is.na(fetch_status$fetch_error)), "of", nrow(fetch_status), "\n")

# ---- 2. Parse the political-division entries ----------------------------------------------
pick <- \(x) if (is.null(x) || length(x) == 0) NA else x

parse_geo <- function(code) {
  path <- file.path(geo_dir, paste0(code, ".json"))
  if (!file.exists(path)) return(tibble())
  items <- jsonlite::read_json(path, simplifyVector = FALSE)$items
  items <- keep(items, \(it) identical(it$categoria, "DIVISION_POLITICA"))
  map(items, \(it) tibble(
    runap_id = code,
    clase    = as.character(pick(it$clase)),                       # DEPARTAMENTO / MUNICIPIO
    name     = as.character(pick(it$termino)),
    ha       = sum(as.numeric(pick(it$area$geografica$terrestre)),
                   as.numeric(pick(it$area$geografica$maritima)), na.rm = TRUE)
  )) |> list_rbind()
}

parse_error <- character()
geo <- map(codes, \(code) tryCatch(parse_geo(code), error = \(e) {
  parse_error[code] <<- conditionMessage(e); tibble()
})) |> list_rbind() |>
  filter(!is.na(name)) |>
  group_by(runap_id, clase, name) |> summarise(ha = max(ha), .groups = "drop") |>
  mutate(is_sea = str_to_upper(name) == "MARINO") |>        # RUNAP's label for the sea, not a place
  group_by(runap_id, clase) |>
  mutate(share = if_else(is_sea, NA_real_, ha / na_if(sum(if_else(is_sea, 0, ha)), 0))) |>
  arrange(runap_id, clase, is_sea, desc(ha), name) |>        # real places first, largest overlap first
  mutate(in_cell = !is_sea & (row_number() == 1 | is.na(share) | share >= SLIVER_SHARE),   # largest place always kept
         why_left_out = case_when(is_sea ~ "marine label, not a place", !in_cell ~ "sliver, under 1 %", TRUE ~ NA_character_)) |>
  ungroup()
cat("Unreadable JSON files:", length(parse_error), "\n")
stopifnot("Unexpected class values" = all(geo$clase %in% c("DEPARTAMENTO", "MUNICIPIO")))

write_csv(geo, file.path(dir_int, "runap_geography.csv"))
slivers <- geo |> filter(!in_cell) |>
  left_join(select(areas, runap_code, row_id, area = name), by = c("runap_id" = "runap_code")) |>
  select(row_id, runap_id, area, clase, name, ha, share, why_left_out)
write_csv(slivers, file.path(dir_int, "runap_geography_slivers.csv"))

cat("\nTest pages:\n")
geo |> filter(runap_id %in% TEST_IDS) |> print(n = Inf)

# ---- 3. One value per area for cols 4 and 5 ---------------------------------------------------
collapse_names <- \(d, cl) {
  d   <- filter(d, clase == cl)
  fmt <- \(x) format(round(x, 2), nsmall = 2, trim = TRUE)
  kept <- d |> filter(in_cell) |> group_by(runap_id) |>
    summarise(value  = paste(name, collapse = "; "),
              detail = paste0(name, " ", fmt(ha), " ha", collapse = ", "),
              n = n(), .groups = "drop")
  left <- d |> filter(!in_cell) |> group_by(runap_id) |>
    summarise(left_out = paste0(name, " ", fmt(ha), " ha (", why_left_out, ")", collapse = ", "), n_left = n(), .groups = "drop")
  left_join(kept, left, by = "runap_id") |> mutate(n_left = coalesce(n_left, 0L))
}
deps <- collapse_names(geo, "DEPARTAMENTO")
muns <- collapse_names(geo, "MUNICIPIO")

log_dl <- read_csv(download_log_path, show_col_types = FALSE) |> group_by(url) |> slice_tail(n = 1) |> ungroup()
base <- areas |> select(row_id, runap_code) |>
  mutate(url      = paste0(API_BASE, runap_code),
         accessed = log_dl$accessed[match(url, log_dl$url)],
         source   = paste0(url, " (data behind ", PAGE_BASE, runap_code, "), items with categoria DIVISION_POLITICA"))

mk <- \(d, col, label) {
  base |> inner_join(d, by = c("runap_code" = "runap_id")) |>
    transmute(row_id, col = col, value, source, accessed,
              note = paste0("RUNAP lists ", n + n_left, " ", label, " overlapping the boundary. In the cell (", n,
                            ", each at least ", SLIVER_SHARE * 100, "% of the total overlap, largest first): ", detail, ".",
                            if_else(n_left > 0,
                                    paste0(" Left out of the cell (a sliver is an overlap under ", SLIVER_SHARE * 100,
                                           "%, probably a boundary mismatch; MARINO is RUNAP's label for the sea): ", left_out,
                                           ". See data/intermediate/runap_geography_slivers.csv."), "")))
}
fills_geo <- bind_rows(mk(deps, 4L, "department(s)"), mk(muns, 5L, "municipality(ies)")) |>
  mutate(col = as.integer(col)) |> arrange(row_id, col)
write_csv(fills_geo, file.path(dir_int, "stage2_geo_fills.csv"))

cat("\nCells prepared:\n"); print(count(fills_geo, col), n = Inf)
cat("\nDepartments per area:\n");     print(count(deps, n), n = Inf)
cat("\nMunicipalities per area (top):\n"); print(head(count(muns, n), 15), n = Inf)
cat("\nEntries left out of the cells (slivers under ", SLIVER_SHARE * 100, "% and MARINO labels): ", nrow(slivers),
    " entries in ", n_distinct(slivers$row_id), " areas; of which MARINO labels: ", sum(slivers$why_left_out == "marine label, not a place"),
    " (see runap_geography_slivers.csv)\n", sep = "")

# ---- 4. Issues -------------------------------------------------------------------------------
failed <- fetch_status$runap_code[!is.na(fetch_status$fetch_error)]
issues <- bind_rows(
  areas |> filter(runap_code %in% failed) |>
    transmute(row_id, column = "4, 5", issue = "RUNAP API request failed; left blank"),
  areas |> filter(!(runap_code %in% failed), !(runap_code %in% deps$runap_id)) |>
    transmute(row_id, column = "4", issue = "RUNAP lists no department for this area; left blank"),
  areas |> filter(!(runap_code %in% failed), runap_code %in% deps$runap_id, !(runap_code %in% muns$runap_id)) |>
    transmute(row_id, column = "5", issue = "RUNAP lists a department but no municipality; left blank")
)
write_issues(issues, "stage2_geo")
cat("Issues logged:", nrow(issues), "\n")
cat("\nNext: re-run scripts/02_write_stage1_workbook.R and scripts/02b_check_stage1.R\n")

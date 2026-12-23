# 18g_stage4g_write_handover.R ------------------------------------------------------------
# Stage 4G, steps 6 and 7. Turns the reviewed files into the hand-over files that 02_write_stage1_workbook.R reads
# (re-run 02 and 02b afterwards):
#   data/intermediate/stage4g_new_rows.csv     row IDs of the new rows (approve = yes in stage4g_candidates.csv)
#   data/intermediate/stage4g_fills.csv        one row per filled cell (row_id, col, value, source, accessed, note)
#   data/intermediate/stage4g_fills_basis.csv  every value written into an EXISTING row and its basis
# Rules: name col 2 (corrected_name if filled), authority col 3, departments and municipalities cols 4-5, category col 6
# and process type col 7 only when the source states them; cols 1, 24, 25 stay blank; only blank cells are filled.
#
# Exception decided by the user on 23/12/2026: where the source names no department or municipality, cols 4-5 of
# existing rows are derived by intersecting the zone geometry with a municipal layer (internal check).
# A zona de protección y desarrollo is NOT the boundary of a protected area: its geometry and file names never go
# into the request files.
#
# Run from the project root:  Rscript scripts/18g_stage4g_write_handover.R

source("scripts/helpers.R")
suppressPackageStartupMessages({ library(sf); library(httr2) })
sf_use_s2(FALSE)

SHARE_MIN <- 0.01      # a municipality or department counts if it covers at least 1 % of the zone (as in Stage 2)
today <- format(Sys.Date(), "%d/%m/%Y")
read_chr <- \(f) read_csv(f, show_col_types = FALSE, col_types = cols(.default = col_character()))

cands  <- read_chr("data/manual/stage4g_candidates.csv")
fillc  <- read_chr("data/manual/stage4g_fill_candidates.csv")
pol    <- read_chr(file.path(dir_int, "stage4g_polygons.csv"))
fills1 <- read_chr(file.path(dir_int, "stage1_fills.csv"))
log_path <- file.path(dir_int, "stage4g_downloads.csv")

yes <- \(x) str_to_lower(str_trim(coalesce(x, ""))) == "yes"
akey <- \(x) x |> stringi::stri_trans_general("Latin-ASCII") |> str_to_lower() |> str_replace_all("[^a-z0-9]", "")

# ---- Municipal layer: OCHA/HDX COD-AB Colombia (source DANE, CC BY-IGO) -----------------------------------------
# The DANE geoportal (MGN) refuses scripted requests (HTTP 403 "Forbidden Bots"; logged below), so it is not used.
DANE_URL <- "https://geoportal.dane.gov.co/mparcgis/rest/services/MGN2025/Serv_CapasMGN_2025/MapServer/317/query"
COD_PAGE <- "https://data.humdata.org/dataset/cod-ab-col"
COD_URL  <- paste0("https://data.humdata.org/dataset/50ea7fee-f9af-45a7-8a52-abb9c790a0b6/resource/",
                   "474649c6-58a5-497d-9502-e49adc8d0bb0/download/col_admin_boundaries.shp.zip")
dir_mun <- file.path(dir_raw, "stage4g", "municipios")
dir.create(dir_mun, recursive = TRUE, showWarnings = FALSE)
cod_zip <- file.path(dir_mun, "col_admin_boundaries.shp.zip")

log_download <- function(id, url, final, file, status, ctype, note) {
  log <- read_chr(log_path)
  row <- tibble(id = id, original_url = url, final_url = final, saved_file = file, http_status = status,
                content_type = ctype, accessed = today, note = note)
  write_excel_csv(bind_rows(filter(log, .data$id != !!id), row), log_path, na = "")
}
if (!"dane_mgn2025_municipio" %in% read_chr(log_path)$id) {
  log_download("dane_mgn2025_municipio", DANE_URL, NA, NA, "403", "text/html",
               "failed: 'Forbidden Bots' for scripted requests; access restriction not circumvented")
}
if (!file.exists(cod_zip) || !"hdx_cod_ab_col" %in% read_chr(log_path)$id) {
  r <- request(COD_URL) |> req_user_agent(USER_AGENT) |> req_timeout(900) |> req_retry(max_tries = 3) |> req_perform(path = cod_zip)
  log_download("hdx_cod_ab_col", COD_URL, str_remove(r$url, "\\?.*$"), cod_zip, as.character(resp_status(r)), resp_content_type(r),
               paste("municipal boundaries, OCHA COD-AB Colombia, source DANE, CC BY-IGO;", COD_PAGE))
}
cod_accessed <- { l <- read_chr(log_path); l$accessed[l$id == "hdx_cod_ab_col"] }
tmp <- file.path(tempdir(), "cod_ab")
unzip(cod_zip, files = paste0("col_admin2.", c("shp", "shx", "dbf", "prj", "cpg")), exdir = tmp)
munis <- st_read(file.path(tmp, "col_admin2.shp"), quiet = TRUE) |> st_make_valid()
dv <- st_drop_geometry(munis) |> transmute(muni = adm2_name, dept = adm1_name)
stopifnot(nrow(dv) > 1100)

dep_official <- \(x) { h <- unique(dv$dept[akey(dv$dept) == akey(x)]); if (length(h) == 1) h else x }
# spellings in the resolutions (or their scanned text) that differ from the official DIVIPOLA name
MUN_FIX <- c("Ragonvali" = "Ragonvalia", "Zulia" = "El Zulia", "E Salazar" = "Salazar",
             "San Juan" = "San Juan de Urabá", "San Pedro" = "San Pedro de Urabá")
split_names <- \(x) if (is.na(x)) character() else str_squish(str_split(x, "\\s*[;,]\\s*|\\s+y\\s+")[[1]]) |> discard(\(v) v == "")
clean_munis <- function(x, deps) {
  if (is.na(x)) return(NA_character_)
  d <- dv
  if (!is.na(deps)) d <- filter(dv, akey(dept) %in% akey(split_names(deps)))
  map_chr(split_names(x), \(m) {
    if (m %in% names(MUN_FIX)) m <- MUN_FIX[[m]]
    h <- unique(d$muni[akey(d$muni) == akey(m)])
    if (length(h) == 1) h else m
  }) |> paste(collapse = "; ")
}
clean_deps <- \(x) if (is.na(x)) NA_character_ else paste(map_chr(split_names(str_remove_all(x, "\\bj\\s")), dep_official), collapse = "; ")

# ---- MADS layers ---------------------------------------------------------------------------------------------------
LAYER <- list(
  reservas = list(file = "data/raw/stage4g/layers/reservas_temporales.geojson", field = "nombre",
                  title = "Capa MADS 'Reservas Temporales'", url = "https://www.arcgis.com/home/item.html?id=15169b5844314a908db326f2493165e3"),
  otl = list(file = "data/raw/stage4g/layers/zonas_proteccion_otl.geojson", field = "etiqueta",
             title = "Capa MADS 'OTL Zonas de Protección y Desarrollo'", url = "https://www.arcgis.com/home/item.html?id=2d56682f6be043b78d94470acf73fa20"))
zones <- map(LAYER, \(l) st_read(l$file, quiet = TRUE) |>
               mutate(number = str_match(.data[[l$field]], "^Pol[ií]gono\\s+(\\d+)")[, 2]) |> st_make_valid())

# Share of the zone covered by each municipality, computed in an equal-unit projection (Origen Nacional)
munis_p <- st_transform(munis, 9377)
overlap_munis <- function(number, layer) {
  z <- zones[[layer]] |> filter(number %in% !!number) |> st_union() |> st_transform(9377) |> st_make_valid()
  stopifnot(length(z) == 1)
  hit <- munis_p[lengths(st_intersects(munis_p, z)) > 0, ]
  inter <- suppressWarnings(st_intersection(hit, z))
  tibble(muni = inter$adm2_name, dept = inter$adm1_name, share = as.numeric(st_area(inter)) / as.numeric(st_area(z))) |>
    filter(share > 0) |> arrange(desc(share))
}
pct <- \(s) if_else(s < 0.001, "<0,1", str_replace(sprintf("%.1f", 100 * s), "\\.", ","))

# Departments left out although the zone geometry reaches them above the threshold (user decision of 23/12/2026)
DROP <- tribble(~workbook_row, ~name,       ~why,
                "485",         "Risaralda", "la fuente solo nombra el municipio de Villamaría (Caldas)")

# ---- Task A: existing rows ---------------------------------------------------------------------------------------
ok <- fillc |> filter(yes(approve))
prev <- if (file.exists(file.path(dir_int, "stage4g_fills.csv"))) read_chr(file.path(dir_int, "stage4g_fills.csv")) else
  tibble(row_id = character(), col = character())
existing <- fills1 |> anti_join(prev, by = c("row_id", "col"))     # cells filled by the earlier stages
ok <- ok |> mutate(row_id = map_chr(workbook_row, \(r) unique(existing$row_id[existing$datos_row == r])))
for (i in seq_len(nrow(ok))) {
  e <- filter(existing, row_id == ok$row_id[i])
  stopifnot("workbook row moved: name or authority differ" =
              identical(e$value[e$col == "2"], ok$workbook_area_name[i]) && identical(e$value[e$col == "3"], ok$authority[i]))
}
blank <- \(id, col) !any(existing$row_id == id & existing$col == col)

# The latest document whose text names these departments or municipalities
stated_doc <- function(pk, field) {
  r <- pol |> filter(poly_key == pk, !is.na(.data[[field]]), .data[[field]] != "") |> arrange(dmy(document_date)) |> slice_tail(n = 1)
  if (!nrow(r) && str_starts(pk, "N-")) r <- pol |> filter(poly_key == pk, doc_id == "res_1628_2015") |> slice_head(n = 1)
  stopifnot(nrow(r) == 1)
  r
}
dl <- read_chr(log_path) |> filter(http_status == "200", !is.na(text_file), !str_detect(coalesce(note, ""), "ICBF|Registration wall|Generic"))
# The official MADS attachment comes first: the copy logged as res_2157_2017_acmineria is really the 1987 de 2018 draft text
doc_src <- function(doc_id) {
  r <- dl |> filter(str_starts(id, fixed(doc_id))) |>
    mutate(support = str_detect(id, regex("t[eé]cnico|estudio|anexo|informe|documento", ignore_case = TRUE)), n = as.numeric(n_chars)) |>
    arrange(support, !str_detect(id, "_att1"), desc(n)) |> slice_head(n = 1)
  stopifnot(nrow(r) == 1)
  list(source = paste0(r$original_url, " | saved copy: ", r$saved_file), accessed = r$accessed)
}

existing_cells <- list(); basis <- list()
add <- function(row, col, value, src, accessed, note, kind, detail) {
  existing_cells[[length(existing_cells) + 1]] <<- tibble(row_id = row$row_id, col = col, value = value, source = src, accessed = accessed, note = note)
  basis[[length(basis) + 1]] <<- tibble(workbook_row = row$workbook_row, row_id = row$row_id, area = row$workbook_area_name, authority = row$authority,
                                        polygon = row$polygon, col = col, value = value, basis = kind, detail = detail, source = src, accessed = accessed)
}

for (i in seq_len(nrow(ok))) {
  r <- ok[i, ]; pk <- r$polygon
  stopifnot("approved fill rows may only fill cols 4-5" = is.na(r$fill_col6_category) && is.na(r$fill_col7_process_type))
  num <- as.character(as.integer(str_remove(pk, "^[A-Z]-")))
  stated <- list("4" = r$fill_col4_departments, "5" = r$fill_col5_municipalities)
  geo <- NULL
  for (col in c("4", "5")) {
    if (!blank(r$row_id, col)) next
    if (!is.na(stated[[col]])) {
      doc <- stated_doc(pk, if (col == "4") "departments" else "municipalities")
      s <- doc_src(doc$doc_id)
      value <- if (col == "4") clean_deps(stated[[col]]) else clean_munis(stated[[col]], doc$departments)
      note <- paste0("Stated in ", doc$document, " (MADS), polygon ", doc$number_as_written, " \"", doc$name_as_written,
                     "\", as written: \"", stated[[col]], "\".")
      add(r, col, value, s$source, s$accessed, note, "stated by the source", doc$document)
    } else {
      if (is.null(geo)) geo <- map(names(LAYER), \(l) overlap_munis(num, l)) |> set_names(names(LAYER))
      shares_by <- \(x) if (col == "4") x |> summarise(.by = dept, share = sum(share)) |> arrange(desc(share)) |> transmute(name = dept, label = dept, share) else
        x |> transmute(name = muni, label = paste0(muni, " (", dept, ")"), share)
      keep <- \(x) { s <- shares_by(x); s$name[s$share >= SHARE_MIN | s$share == max(s$share)] }
      stopifnot("the two MADS layers disagree" = setequal(keep(geo$reservas), keep(geo$otl)))
      s <- shares_by(geo$reservas) |> mutate(in_cell = share >= SHARE_MIN | share == max(share))
      drop <- if (col == "4") filter(DROP, workbook_row == r$workbook_row) else filter(DROP, FALSE)
      stopifnot("a department to drop is not one the geometry found" = all(drop$name %in% s$name[s$in_cell]))
      s <- mutate(s, dropped = name %in% drop$name, in_cell = in_cell & !dropped)
      list_sh <- \(d) paste0(d$label, " ", pct(d$share), " %", collapse = "; ")
      shares <- list_sh(filter(s, in_cell))
      left <- if (any(!s$in_cell & !s$dropped)) list_sh(filter(s, !in_cell, !dropped)) else ""
      dropped <- if (nrow(drop)) paste0(list_sh(filter(s, dropped)), " (", paste(drop$why, collapse = "; "), ")") else ""
      note <- paste0("derivado de la geometría de la zona (comprobación interna). Parte de la zona en cada ",
                     if (col == "4") "departamento: " else "municipio: ", shares, ". Se incluyen los que cubren al menos ",
                     100 * SHARE_MIN, " % de la zona", if (nzchar(left)) paste0("; quedan fuera: ", left) else "",
                     if (nzchar(dropped)) paste0(". Se deja fuera además ", dropped) else "",
                     ". Nombre y autoridad de la zona según ", LAYER$reservas$title, ". Capa municipal: OCHA COD-AB Colombia (fuente DANE).")
      add(r, col, paste(s$name[s$in_cell], collapse = "; "), paste0(LAYER$reservas$url, " | ", COD_PAGE), cod_accessed, note,
          "derivado de la geometría de la zona (comprobación interna)",
          paste0("threshold ", 100 * SHARE_MIN, " % of zone area; included: ", shares, if (nzchar(left)) paste0("; excluded: ", left) else "",
                 if (nzchar(dropped)) paste0("; left out by user decision of 23/12/2026: ", dropped) else ""))
    }
  }
}

# ---- Step 6: new rows --------------------------------------------------------------------------------------------
CATEGORIAS <- c("Parque Natural Regional (PNR)", "Reserva Forestal Protectora Regional (RFPR)",
                "Distrito Regional de Manejo Integrado (DRMI)", "Distrito de Conservación de Suelos (DCS)", "Área de Recreación")
PROCESOS <- c("Nueva declaratoria", "Ampliación", "Recategorización")

# Phase stated in the MADS documents, found in the row-by-row review (see review_note in stage4g_candidates.csv)
CORPONOR_T4 <- paste0("ZPD-R-", c(26, 27, 29, 32, 33, 35, 36, 38, 39))
phase_info <- bind_rows(
  tibble(candidate_id = CORPONOR_T4, doc = "res_2157_2017",
         phase = "Preparación (Resolución 2157 de 2017, Tabla 4, 23/10/2017). CORPONOR informed MADS (oficio E1-2017-021501 of 18/08/2017) that these processes \"no presentaron avances ni son posibles de gestión para su declaratoria\"; the polygon was not extended"),
  tibble(candidate_id = "ZPD-R-23", doc = "res_1125_2021",
         phase = "Aprestamiento; released from the zones by Resolución 1125 de 2021 (21/10/2021): after preparation and aprestamiento, CORPOURABA concluded that the area does not have an acceptable degree of naturalness"),
  tibble(candidate_id = "ZPD-R-37", doc = "res_1125_2021",
         phase = "Aprestamiento; released from the zones by Resolución 1125 de 2021 (21/10/2021): CORPONOR does not plan to run the declaration process and considers conservation agreements instead"))

new <- cands |> filter(yes(approve))
stopifnot(!anyDuplicated(new$candidate_id), !anyNA(new$authority))
# A temporary reserve approved for several authorities gets one row per authority
new <- new |> mutate(authority = str_split(authority, "\\s*/\\s*"), n_auth = lengths(authority)) |> unnest(authority) |>
  mutate(.by = candidate_id, row_id = if_else(n_auth > 1, paste0(candidate_id, "-", row_number()), candidate_id))
# A corrected name on a temporary reserve names another area (a proposal inside it): the reserve's municipalities,
# phase and passage do not apply to it. The department does, since the reserve that includes the proposal lies in it.
new <- new |> mutate(other_area = str_starts(candidate_id, "ZPD-TEMP") & !is.na(corrected_name),
                     municipalities = if_else(other_area, NA_character_, municipalities))

# What the act says about each proposal named inside a temporary reserve
OTHER_AREA <- tribble(
  ~candidate_id, ~act, ~phase, ~passage,
  "ZPD-TEMP-0221-2025", "Resolución 221 de 2025",
  "not stated, and no date is given for it. The act calls it a proposal of an \"Área de Reserva Forestal\" of the CDMB, among areas identified for protection through rutas de declaratoria",
  "«10.319,69 hectáreas de áreas complementarias para la conservación, que involucran áreas que han sido identificadas para su protección a través de rutas de declaratoria de áreas protegidas, como es el caso de la propuesta de Área de Reserva Forestal propuesta por la CDMB (Bosques de Matanza - Suratá)»")
stopifnot("a proposal inside a temporary reserve has no description" = all(new$candidate_id[new$other_area] %in% OTHER_AREA$candidate_id))

clean_ocr <- \(x) str_replace_all(x, c("Autónoma Es\\s+Regional" = "Autónoma Regional", "de j\\s+Santander" = "de Santander",
                                       "de ta\\s+Corporación" = "de la Corporación", " - ! CORPONOR" = " - CORPONOR", "E Salazar" = "Salazar"))
new_cells <- map(seq_len(nrow(new)), \(i) {
  r <- new[i, ]
  pk <- str_remove(r$candidate_id, "^ZPD-")
  p <- pol |> filter(poly_key == pk, listed_in_articles == "TRUE") |> arrange(dmy(document_date))
  ph <- filter(phase_info, candidate_id == r$candidate_id)
  src <- paste0(r$source_url, " | saved copy: ", r$saved_file)
  if (nrow(ph)) src <- paste0(src, " | phase: ", doc_src(ph$doc)$source)
  with_loc <- filter(p, !is.na(location_text))
  ev <- paste0("Source of name, authority and location: ", if (nrow(with_loc)) tail(with_loc$document, 1) else "the Minambiente act",
               " (MADS). Passage: ", clean_ocr(r$evidence_passage))
  name_note <- paste0(
    "Candidate area from the MADS zonas de protección y desarrollo de los recursos naturales (Stage 4G; ",
    if (is.na(r$corrected_name)) "name as written in the source" else "name corrected after review", "). ",
    if (nrow(p)) paste0("Listed in: ", paste(unique(paste0(p$document, " [", p$document_date, "]")), collapse = "; "), ". ") else "",
    "Phase stated: ", if (nrow(ph)) ph$phase else paste0(r$phase_stated, " (", r$phase_stated_date, ")"), ". ", ev)
  if (r$other_area) {
    o <- filter(OTHER_AREA, candidate_id == r$candidate_id)
    ev <- paste0("Source of name, authority and department: ", o$act, " (MADS). Passage: ", o$passage)
    name_note <- paste0("Candidate area named in ", o$act, " (MADS, a temporary reserve of renewable natural resources; Stage 4G). ",
                        "The row is this proposal, not the temporary reserve. Phase stated: ", o$phase, ". ", ev)
  }
  deps <- clean_deps(r$departments)
  munis_value <- clean_munis(r$municipalities, deps)
  reworded <- !is.na(munis_value) && !identical(munis_value, paste(split_names(r$municipalities), collapse = "; "))
  tibble(row_id = r$row_id, col = as.character(2:7),
         value = c(coalesce(r$corrected_name, r$area_name_in_source), r$authority, deps, munis_value,
                   CATEGORIAS[match(str_to_lower(coalesce(r$proposed_category, "")), str_to_lower(CATEGORIAS))],
                   PROCESOS[match(str_to_lower(coalesce(r$process_type, "")), str_to_lower(PROCESOS))]),
         source = src, accessed = r$access_date) |>
    mutate(note = case_when(col == "2" ~ name_note,
                            col == "3" & r$other_area ~ paste0("Authority that the source says proposed the area. ", ev),
                            col == "3" ~ paste0("Authority under whose jurisdiction the source lists the area. ", ev),
                            col == "4" & r$other_area ~ paste0("Stated in the source for the temporary reserve that includes the proposal. ", ev),
                            col == "5" & reworded ~ paste0("Stated in the source, written with the official DANE spelling (source: \"", r$municipalities, "\"). ", ev),
                            TRUE ~ paste0("Stated in the source. ", ev))) |>
    filter(!is.na(value))
}) |> list_rbind()

# ---- Write -------------------------------------------------------------------------------------------------------
fills_out <- bind_rows(bind_rows(existing_cells), new_cells) |>
  mutate(col = as.integer(col)) |> arrange(row_id, col)
stopifnot(!anyDuplicated(fills_out[c("row_id", "col")]), !any(fills_out$col %in% c(1L, 24L, 25L)),
          "a 4G value would overwrite a filled cell" = !nrow(semi_join(mutate(fills_out, col = as.character(col)), existing, by = c("row_id", "col"))),
          "a zone file is cited" = !any(str_detect(c(fills_out$source, fills_out$note), "geojson|zonas_proteccion|reservas_temporales\\.")))
write_excel_csv(fills_out, file.path(dir_int, "stage4g_fills.csv"), na = "")
write_excel_csv(tibble(row_id = unique(new_cells$row_id)), file.path(dir_int, "stage4g_new_rows.csv"), na = "")
basis <- bind_rows(basis) |> arrange(as.integer(workbook_row), col)
write_excel_csv(basis, file.path(dir_int, "stage4g_fills_basis.csv"), na = "")

cat("New rows:", n_distinct(new_cells$row_id), "| cells in new rows:", nrow(new_cells), "\n")
cat("Existing rows filled:", n_distinct(basis$workbook_row), "| cells:", nrow(basis), "\n")
print(as.data.frame(count(basis, basis)))
print(as.data.frame(select(basis, workbook_row, area, col, value)), right = FALSE)
print(as.data.frame(filter(basis, str_starts(basis, "derivado")) |> select(workbook_row, col, detail)), right = FALSE)
print(as.data.frame(fills_out |> filter(row_id %in% new$row_id, col %in% c(2L, 4L, 5L, 6L)) |> select(row_id, col, value)), right = FALSE)

# 18f_stage4g_candidates.R ------------------------------------------------------------------
# Stage 4G, step 5. Build the review files from stage4g_polygons.csv, stage4g_polygon_master.csv and stage4g_matches.csv:
#   data/manual/stage4g_candidates.csv        same 29 columns as stage4f_candidates.csv (source_type "zona de protección MADS")
#   data/manual/stage4g_fill_candidates.csv   existing workbook rows whose blank identifying cells (cols 4-7) a matched polygon
#                                             could fill (nothing is written to the workbook here)
#   data/intermediate/stage4g_polygon_status.csv  disposition of every polygon (why it is or is not a candidate)
#
# Candidates = polygons with no RUNAP area (spatial overlap >= 20 % or same-authority name match) and no workbook row.
# A zona de protección y desarrollo is NOT the boundary of a protected area: its geometry is used only to check overlaps,
# and the notes never describe it as a boundary. Name, authority and region come from the text of the act / MADS layer.
#
# The newer temporary reserves (Res. 855/2025, 460/2026, 221/2025, 220/2025, 280 and 663/2026) form a separate section
# (candidate_id starts with ZPD-TEMP-); status_guess is "desconocido" and notes say whether the considerandos link the reserve to a
# ruta de declaratoria ("no link found" otherwise). The user approves them one by one.
#
# Run from the project root:  Rscript scripts/18f_stage4g_candidates.R

source("scripts/helpers.R")
library(stringdist)
MATCH_MIN <- 0.85

# The two review files are rebuilt, but the review decisions already in them are carried over (by row key)
keep_review <- function(new, file, key) {
  if (!file.exists(file)) return(new)
  old <- read_csv(file, show_col_types = FALSE, col_types = cols(.default = col_character()))
  new <- mutate(new, across(all_of(key), as.character))
  stopifnot("a reviewed row would disappear from the review file" = !nrow(anti_join(filter(old, !is.na(approve)), new, by = key)))
  review <- intersect(c("approve", "corrected_name", "review_note", "recommendation"), names(old))
  new |> select(-any_of(review)) |> left_join(select(old, all_of(c(key, review))), by = key)
}

pol <- read_csv(file.path(dir_int, "stage4g_polygons.csv"), show_col_types = FALSE, col_types = cols(.default = col_character()))
mas <- read_csv(file.path(dir_int, "stage4g_polygon_master.csv"), show_col_types = FALSE, col_types = cols(.default = col_character()))
mat <- read_csv(file.path(dir_int, "stage4g_matches.csv"), show_col_types = FALSE, col_types = cols(.default = col_character())) |>
  mutate(across(c(share_of_zone, share_of_target, name_score), as.numeric), is_match = as.logical(is_match), same_authority = as.logical(same_authority),
         in_layer_otl = as.logical(in_layer_otl), in_layer_reservas = as.logical(in_layer_reservas))
dl <- read_csv(file.path(dir_int, "stage4g_downloads.csv"), show_col_types = FALSE, col_types = cols(.default = col_character())) |>
  filter(http_status == "200", !is.na(text_file), !str_detect(coalesce(note, ""), "ICBF|Registration wall|Generic")) |> mutate(n = as.numeric(n_chars))
acr <- read_csv("data/manual/stage4f_authority_acronyms.csv", show_col_types = FALSE, col_types = cols(.default = col_character()))
akey <- \(x) x |> stringi::stri_trans_general("Latin-ASCII") |> str_to_lower() |> str_replace_all("[^a-z0-9]", "")
acr_full <- \(a) map_chr(a, \(x) { if (is.na(x) || !nzchar(x)) return(NA_character_); j <- which(akey(acr$acronym) == akey(x) | akey(acr$authority) == akey(x)); if (length(j)) acr$authority[j[1]] else NA_character_ })

wb_rows <- workbook_before_4g() |>
  transmute(row = as.integer(datos_row), name = `2`, authority = `3`, dept = `4`, muni = `5`, cat = `6`, proc = `7`) |> filter(!is.na(name))

# ---- Source of a document: the official MADS attachment if there is one, else the saved copy with the most text ----------
# (the copy logged as res_2157_2017_acmineria is really the draft of Res. 1987 de 2018)
doc_src <- function(doc_id) {
  r <- dl |> filter(str_starts(id, fixed(doc_id))) |> mutate(support = str_detect(id, regex("t[eé]cnico|estudio|anexo|informe|documento", ignore_case = TRUE))) |> arrange(support, !str_detect(id, "_att1"), desc(n)) |> slice_head(n = 1)
  if (!nrow(r)) tibble(source_url = NA_character_, saved_file = NA_character_, access_date = NA_character_) else tibble(source_url = r$original_url, saved_file = r$saved_file, access_date = r$accessed)
}

# ---- Disposition of every polygon ------------------------------------------------------------------------------------
disp <- mat |> group_by(poly_key) |> summarise(
  runap_hit = list(unique(target_id[target_type == "RUNAP" & flag %in% c("traslape >= 20 % con un área RUNAP", "coincidencia de nombre/autoridad", "coincidencia marcada a mano")])),
  runap_other = list(unique(target_id[target_type == "RUNAP" & flag == "coincidencia de nombre en OTRA autoridad"])),
  wb_hit = list(unique(target_id[target_type == "libro" & flag %in% c("traslape >= 20 % con un área RUNAP", "coincidencia de nombre/autoridad", "coincidencia marcada a mano")])),
  wb_other = list(unique(target_id[target_type == "libro" & flag == "coincidencia de nombre en OTRA autoridad"])), .groups = "drop")
dep_clean <- \(z) str_squish(str_remove(z, regex("^(del?|de la|de los)\\s+", ignore_case = TRUE)))
nat_loc <- pol |> filter(str_starts(poly_key, "N-"), !is.na(location_text), doc_id == "res_1628_2015") |> distinct(poly_key, location_text) |>
  mutate(depts_n = map_chr(location_text, \(l) paste(unique(str_match_all(l, "Departamentos? (?:de(?:l)? )?([A-ZÁÉÍÓÚÑ][a-záéíóúñ]+)")[[1]][, 2]), collapse = "; ")),
         munis_n = map_chr(location_text, \(l) paste(unlist(str_split(unlist(str_match_all(l, "municipios? de ([^.;]+?)(?=;|\\.|$| y en el)")[[1]][, 2]), ",\\s*| y ")), collapse = "; ")))
mas <- mas |> left_join(nat_loc |> select(poly_key, depts_n, munis_n), by = "poly_key") |>
  mutate(canonical_departments = if_else(str_starts(poly_key, "N-") & nzchar(coalesce(depts_n, "")), depts_n, dep_clean(canonical_departments)),
         canonical_municipalities = if_else(str_starts(poly_key, "N-") & nzchar(coalesce(munis_n, "")), munis_n, canonical_municipalities),
         authority_full = case_when(str_starts(poly_key, "N-") ~ "Parques Nacionales Naturales de Colombia", poly_key == "R-43" ~ acr_full("CORMACARENA"), TRUE ~ acr_full(canonical_authority)))
st <- mas |> left_join(disp, by = "poly_key") |>
  mutate(across(c(runap_hit, runap_other, wb_hit, wb_other), \(x) map(x, \(v) if (is.null(v)) character() else v)),
         in_layer = as.logical(in_layer_otl) | as.logical(in_layer_reservas),
         disposition = case_when(lengths(runap_hit) > 0 & lengths(wb_hit) > 0 ~ "ya en RUNAP y en el libro",
                                 lengths(runap_hit) > 0 ~ "ya en RUNAP (no está en el libro)",
                                 lengths(wb_hit) > 0 ~ "ya en el libro (no está en RUNAP)",
                                 str_starts(poly_key, "T-") ~ "capa sin número (ver reservas temporales / zona Pisba)",
                                 TRUE ~ "candidata"),
         possible_other_auth = lengths(runap_other) > 0 | lengths(wb_other) > 0)
write_excel_csv(st |> transmute(poly_key, series, number, canonical_name, authority = canonical_authority, first_date, last_date, in_layer, disposition,
                                runap_ids = map_chr(runap_hit, \(x) paste(x, collapse = "; ")), workbook_rows = map_chr(wb_hit, \(x) paste(x, collapse = "; ")),
                                other_authority_name_match = map2_chr(runap_other, wb_other, \(a, b) paste(c(a, paste0("libro ", b)[length(b) > 0]), collapse = "; "))),
                file.path(dir_int, "stage4g_polygon_status.csv"), na = "")
cat("Disposition of the 77 polygons:\n"); print(table(st$disposition))

# ---- Candidate rows: zonas (numbered polygons) ---------------------------------------------------------------------------
cat_from_name <- function(n) case_when(
  str_detect(n, regex("\\bPNR\\b|parque natural regional", ignore_case = TRUE)) ~ "Parque Natural Regional (PNR)",
  str_detect(n, regex("\\bDR?MR?I\\b|distrito regional de manejo integrado", ignore_case = TRUE)) ~ "Distrito Regional de Manejo Integrado (DRMI)",
  str_detect(n, regex("\\bDCS\\b|distrito de conservaci", ignore_case = TRUE)) ~ "Distrito de Conservación de Suelos (DCS)",
  str_detect(n, regex("reserva forestal protectora", ignore_case = TRUE)) ~ "Reserva Forestal Protectora Regional (RFPR)",
  TRUE ~ NA_character_)
best_name <- function(pk, type) {
  r <- mat |> filter(poly_key == pk, target_type == type, method == "autoridad + nombre aproximado") |> arrange(desc(name_score)) |> slice_head(n = 1)
  if (!nrow(r) || r$name_score < 0.5) tibble(id = NA_character_, nm = NA_character_, sc = NA_real_, au = NA_character_, same = NA) else tibble(id = r$target_id, nm = r$target_name, sc = r$name_score, au = r$target_authority, same = r$same_authority)
}
# Earlier Stage 4F candidates (approved or not): same name normalisation and score as 17c
src17 <- readLines("scripts/17c_stage4f_check_candidates.R", encoding = "UTF-8")
eval(parse(text = src17[grep("^drop_words <- ", src17):(grep("^best_match <- ", src17) - 1)], encoding = "UTF-8"))
f4 <- read_csv("data/manual/stage4f_candidates.csv", show_col_types = FALSE, col_types = cols(.default = col_character())) |> mutate(name_norm = norm_name(area_name_in_source))
# Hand-made pointers to rows that are probably the same area although the names differ too much for the score (checked in RUNAP / the workbook)
see_also <- tribble(~poly_key, ~text,
  "R-46", "[Posiblemente la misma área que RUNAP 1877 'UMPALA - Cañón del Chicamocha' (DCS, CDMB, inscrita; fila 415 del libro) o relacionada con la fila 469 (CAS, 'bosque seco del cañón del río Chicamocha') y la fila 451 (Corpoboyacá, 'Bosques secos Chicamocha'): revisar.]",
  "R-48", "[Posiblemente la misma área que RUNAP 1826 'El Aburrido' (DRMI, CDMB, inscrita; fila 411 del libro): revisar.]")
cand_poly <- st |> filter(disposition == "candidata", !str_starts(poly_key, "T-"))
rows_zone <- map_dfr(seq_len(nrow(cand_poly)), \(i) {
  p <- cand_poly[i, ]; pk <- p$poly_key
  pr <- pol |> filter(poly_key == pk, listed_in_articles == "TRUE") |> mutate(d = dmy(document_date)) |> arrange(d)
  with_loc <- pr |> filter(!is.na(location_text), nzchar(location_text)) |> slice_tail(n = 1)
  src_row <- if (nrow(with_loc)) with_loc else slice_tail(pr, n = 1)
  src <- doc_src(src_row$doc_id)
  last <- slice_tail(pr, n = 1); first <- slice_head(pr, n = 1)
  phases <- pr |> filter(!is.na(phase_as_written)) |> slice_tail(n = 1)
  last_year <- year(dmy(p$last_date))
  dropped <- !p$in_layer
  tier <- if (any(!is.na(pr$phase_as_written))) "A" else "B"
  nm_first <- coalesce(first$name_as_written, p$canonical_name)
  nm_first_ <- nm_first
  weak <- mat |> filter(poly_key == pk, method == "autoridad + nombre aproximado", same_authority %in% TRUE, name_score >= 0.5, !is_match) |> arrange(desc(name_score))
  sa <- see_also$text[see_also$poly_key == pk]
  s4 <- f4 |> mutate(sc = map_dbl(name_norm, \(z) max(name_score(norm_name(nm_first_), z)))) |> filter(sc >= 0.5) |> arrange(desc(sc)) |> slice_head(n = 2)
  status <- case_when(p$possible_other_auth | nrow(weak) > 0 | length(sa) > 0 | any(s4$sc >= MATCH_MIN) ~ "posible coincidencia", last_year <= 2021 ~ "posiblemente estancado", dropped ~ "desconocido", TRUE ~ "en proceso")
  rn <- best_name(pk, "RUNAP"); wn <- best_name(pk, "libro")
  others <- setdiff(unique(na.omit(pr$name_as_written)), nm_first)
  spat <- mat |> filter(poly_key == pk, method == "traslape espacial (capa MADS)", !is.na(target_id), share_of_zone > 0) |> arrange(desc(share_of_zone)) |> slice_head(n = 2)
  stated_phase <- if (nrow(phases)) paste0(str_to_sentence(phases$phase_as_written), " (", phases$document, ")") else paste0("Incluida en la zona de protección y desarrollo; sin fase indicada (", last$document, ")")
  chain <- pr |> distinct(document, document_date) |> mutate(x = paste0(document, " [", document_date, "]")) |> pull(x) |> paste(collapse = "; ")
  prio <- dropped && n_distinct(pr$doc_id) >= 1
  other_auth_note <- if (p$possible_other_auth) {
    o <- mat |> filter(poly_key == pk, flag == "coincidencia de nombre en OTRA autoridad") |> distinct(target_type, target_id, target_name, target_authority)
    paste0(" [Coincidencia de nombre con un área de OTRA autoridad, no se trata como nueva: ", paste0(o$target_type, " ", o$target_id, " '", o$target_name, "' (", o$target_authority, ")", collapse = "; "), ".]")
  } else ""
  tibble(
    candidate_id = paste0("ZPD-", pk),
    authority = coalesce(p$authority_full, acr_full(p$canonical_authority), p$canonical_authority),
    area_name_in_source = nm_first, other_names = paste(others, collapse = "; "),
    departments = coalesce(last(na.omit(pr$departments[nzchar(coalesce(pr$departments, ""))])), p$canonical_departments), municipalities = coalesce(last(na.omit(pr$municipalities[nzchar(coalesce(pr$municipalities, ""))])), p$canonical_municipalities),
    proposed_category = cat_from_name(nm_first), process_type = if_else(str_detect(nm_first, regex("ampliaci", ignore_case = TRUE)), "Ampliación", NA_character_),
    phase_stated = stated_phase, phase_stated_date = if (nrow(phases)) phases$document_date else last$document_date,
    status_guess = status, evidence_tier = tier,
    earliest_evidence_date = first$document_date, latest_evidence_date = last$document_date,
    evidence_passage = paste0("«Polígono ", src_row$number_as_written, " ", src_row$name_as_written, ": ", coalesce(src_row$location_text, "(sin ubicación en el texto)"), "»"),
    source_url = src$source_url, source_type = "zona de protección MADS", source_date = src_row$document_date, access_date = src$access_date, saved_file = src$saved_file,
    runap_match_id = rn$id, runap_match_name = rn$nm, runap_match_score = rn$sc, workbook_match_row = wn$id, workbook_match_score = wn$sc,
    example_suitable = "no",
    notes = paste0(
      if (prio) paste0("[PRIORIDAD ALTA: aparece en ", n_distinct(pr$doc_id), " documento(s) (", first$document_date, "-", last$document_date, ") pero ya no está en la capa actual del MADS (09/04/2026 y 09/11/2026) y no está declarada.] ") else "",
      "Fuente de nombre, autoridad y región: ", src_row$document, " (", src_row$source_type, "). Una zona de protección y desarrollo NO es el límite de un área protegida: no se pide ni se describe como tal. ",
      "Documentos que la listan: ", chain, ". ",
      if (!length(na.omit(pr$municipalities[nzchar(coalesce(pr$municipalities, ""))])) && (is.na(p$canonical_municipalities) || !nzchar(p$canonical_municipalities))) "Ningún documento nombra municipios. " else "",
      if (!length(na.omit(pr$departments[nzchar(coalesce(pr$departments, ""))])) && (is.na(p$canonical_departments) || !nzchar(p$canonical_departments))) "Ningún documento nombra departamentos. " else "",
      if (!is.na(rn$sc) && rn$sc >= 0.7 && !isTRUE(rn$same)) paste0("[Mejor coincidencia RUNAP de otra autoridad: ", rn$nm, " (score ", rn$sc, ").] ") else "",
      if (!is.na(wn$sc) && wn$sc >= 0.7) paste0("[Libro: fila ", wn$id, " '", wn$nm, "' (score ", wn$sc, ").] ") else "",
      if (nrow(spat)) paste0("[Traslape espacial (solo comprobación interna): ", paste0(round(100 * spat$share_of_zone), " % con RUNAP ", spat$target_id, " '", spat$target_name, "'", collapse = "; "), ".] ") else "",
      other_auth_note,
      if (nrow(weak)) paste0("[Posible coincidencia (misma autoridad, nombre parecido pero no igual; score ", weak$name_score[1], "): ", paste0(weak$target_type, " ", weak$target_id, " '", weak$target_name, "'", collapse = "; "), ". Revisar si es la misma área.] ") else "",
      if (length(sa)) paste0(sa, " ") else "",
      if (nrow(s4)) paste0("[Ya aparece en el Lote 4F como ", paste0(s4$candidate_id, " '", s4$area_name_in_source, "' (score ", round(s4$sc, 2), ", approve=", coalesce(s4$approve, "vacío"), ")", collapse = "; "), ".] ") else "",
      if (p$last_phase_stated %in% "Liberado" || str_detect(coalesce(p$last_phase_stated, ""), regex("liberad", ignore_case = TRUE))) "La Res. 1125 de 2021 la declara liberada de la zona. " else ""),
    approve = NA_character_, corrected_name = NA_character_,
    .prio = prio, .order = as.integer(dmy(last$document_date)))
})

# ---- Pisba zone (Res. 1501 de 2018; no polygon number) -------------------------------------------------------------------
pis <- pol |> filter(poly_key == "T-RT-32")
src1501 <- dl |> filter(str_starts(id, "res_1501_2018_att1")) |> slice_head(n = 1)
row_pisba <- tibble(
  candidate_id = "ZPD-1501-2018-PISBA", authority = "Corporación Autónoma Regional de Boyacá", area_name_in_source = pis$name_as_written[1],
  other_names = "Polígono en inmediaciones del PNN Pisba y la RFPN Cuenca del Cravo Sur (capa OTL)", departments = "Boyacá; Casanare", municipalities = "Chita; Gámeza; Jericó; Mongua; Socha; Socotá",
  proposed_category = NA_character_, process_type = NA_character_,
  phase_stated = "Zona de protección y desarrollo declarada y delimitada temporalmente (Res. 1501 de 2018)", phase_stated_date = "06/08/2018",
  status_guess = "desconocido", evidence_tier = "B", earliest_evidence_date = "06/08/2018", latest_evidence_date = "09/11/2026",
  evidence_passage = "«Por la cual se declara y delimita temporalmente una zona de protección y desarrollo de los recursos naturales renovables y del medio ambiente en inmediaciones del Parque Nacional Natural Pisba y la Reserva Forestal Protectora Nacional Cuenca del Cravo Sur»",
  source_url = src1501$original_url, source_type = "zona de protección MADS", source_date = "06/08/2018", access_date = src1501$accessed, saved_file = src1501$saved_file,
  runap_match_id = "152", runap_match_name = "Pisba", runap_match_score = NA_real_, workbook_match_row = "49", workbook_match_score = NA_real_, example_suitable = "no",
  notes = "Zona de la Res. 1501 de 2018 (no pertenece a la cadena de la Res. 1814 de 2015); sigue en las dos capas del MADS (capa 'Reservas Temporales': autoridad CORPOBOYACÁ). La resolución se comunica a Corpoboyacá y Corporinoquía, pero no dice cuál lidera una declaratoria; la autoridad de la fila sale de la capa. Traslape espacial (solo comprobación interna): 27 % de la zona con RUNAP 152 Pisba (PNN, fila 49 del libro), y el resto 'en inmediaciones'. Una zona NO es el límite de un área protegida. Municipios de la lista de comunicaciones de la resolución. No se encontró texto que la vincule a una ruta de declaratoria: confirmar si procede.",
  approve = NA_character_, corrected_name = NA_character_, .prio = FALSE, .order = 20180806L)

# ---- Separate section: newer temporary reserves --------------------------------------------------------------------------
tr_src <- \(prefix) { r <- dl |> filter(str_starts(id, prefix)) |> arrange(desc(n)) |> slice_head(n = 1); tibble(source_url = r$original_url, saved_file = r$saved_file, access_date = r$accessed) }
tmp_def <- tribble(
  ~candidate_id, ~prefix, ~authority, ~area_name_in_source, ~other_names, ~departments, ~municipalities, ~phase_stated, ~date, ~passage, ~link,
  "ZPD-TEMP-0855-2025", "res_0855_2025", "Corporación Autónoma Regional del Centro de Antioquia",
    "Zona Reserva Temporal Suroeste Antioquia PG_A y PG_B (capa MADS)", "Zona de Reserva de Recursos Naturales Renovables de carácter temporal en el Suroeste Antioqueño", "Antioquia", "Jericó; Támesis; Valparaíso; Santa Bárbara; Fredonia; La Pintada",
    "Zona de Reserva de Recursos Naturales Renovables de carácter temporal declarada (Res. 855 de 2025)", "20/06/2025",
    "«Por la cual se declara una Zona de Reserva de Recursos Naturales Renovables de carácter temporal en los municipios de Jericó, Támesis, Valparaíso, Santa Bárbara, Fredonia y La Pintada, del Suroeste Antioqueño, y se toman otras determinaciones»",
    "no link found. Los considerandos hablan de conservar ecosistemas estratégicos 'no solo los del SINAP, sino también los de otras categorías de conservación in situ' y el parágrafo 1 del artículo sobre efectos dice que las autoridades ambientales que 'hayan avanzado en estudios para la declaratoria de áreas protegidas u otras estrategias de conservación in situ' deben continuarlos (exhorto del Consejo de Estado): es una frase general, no nombra ninguna ruta ni área. La única 'hoja de ruta' del texto es hidrogeológica.",
  "ZPD-TEMP-0460-2026", "res_0460_2026", "Corporación Autónoma Regional de Santander / Corporación Autónoma Regional de la Frontera Nororiental",
    "Reserva Temporal Almozadero 1 y 2 (capa MADS); Páramo Almorzadero (resolución)", "Zona de reserva de recursos naturales renovables de carácter temporal en el Páramo Almorzadero", "Santander; Norte de Santander", NA_character_,
    "Zona de reserva de recursos naturales renovables de carácter temporal declarada (Res. 460 de 2026)", "13/05/2026",
    "«Por la cual se declara una zona de reserva de recursos naturales renovables de carácter temporal en el Páramo Almorzadero, en los departamentos de Santander y Norte de Santander, y se toman otras determinaciones»",
    "no link found (el texto no contiene la palabra 'ruta'; cita el art. 2.2.2.1.3.8 del Decreto 1076 de 2015 sobre designar páramos como áreas protegidas, que es una norma general). Ojo: el polígono 40 'PNR Almorzadero este' de la Res. 1814 ya está en el libro (fila 471, Corponor), no es el mismo instrumento.",
  "ZPD-TEMP-0221-2025", "res_0221_2025", "Corporación Autónoma Regional para la Defensa de la Meseta de Bucaramanga",
    "Reserva Temporal Santurban (capa MADS)", "Zona de reserva de recursos naturales renovables de carácter temporal (Santurbán)", "Santander", "Suratá; Matanza; California; Vetas; Charta; Tona; Bucaramanga",
    "Zona de reserva de recursos naturales renovables de carácter temporal declarada (Res. 221 de 2025; corregida por la Res. 239 de 2025, modificada por la Res. 970 de 2026 y esta revocada por la Res. 1277 de 2026, según la capa)", "03/03/2025",
    "«Por la cual se declara una Zona de Reserva de Recursos Naturales Renovables de carácter temporal [...] en el departamento de Santander y se toman otras determinaciones»",
    "enlace indirecto. Los considerandos dicen que el área incluye 10.319,69 ha 'de áreas complementarias para la conservación, que involucran áreas que han sido identificadas para su protección a través de rutas de declaratoria de áreas protegidas, como es el caso de la propuesta de Área de Reserva Forestal propuesta por la CDMB (Bosques de Matanza - Suratá), el AICA Cerro La Judía y suelos de protección del municipio de Bucaramanga'. La reserva en sí no es la ruta; el posible candidato real es la propuesta de reserva forestal de la CDMB (Bosques de Matanza-Suratá), que el texto menciona sin fase ni fecha. No es la delimitación del páramo de Santurbán (rechazada en el Lote 8): esta es una reserva temporal por el art. 47 del Decreto 2811 de 1974; los PNR Santurbán Mutiscua-Pamplona y Santurbán-Arboledas ya están en RUNAP (1036, 1035).",
  "ZPD-TEMP-0220-2025", "res_0220_2025", "Corporación Autónoma Regional del Cesar",
    "Reserva temporal 1 y 2 (capa MADS); área reservada de carácter temporal en Becerril, El Paso y La Jagua de Ibirico", "Zona de protección y desarrollo de los recursos naturales renovables (Resolución conjunta Minambiente-Minenergía)", "Cesar", "Becerril; El Paso; La Jagua de Ibirico",
    "Área reservada de carácter temporal declarada (Res. conjunta 220 de 2025)", "03/03/2025",
    "«Por medio de la cual se declara reservada un área de carácter temporal como zona de protección y desarrollo de los recursos naturales renovables y del medio ambiente, en áreas de los municipios Becerril, El Paso, La Jagua de Ibirico del Departamento del Cesar»",
    "no link found. La reserva se declara para 'organizar o facilitar a futuro la prestación de un servicio público' (evaluar alternativas de transición energética, FNCER), solo para estudios; no habla de áreas protegidas ni de ruta de declaratoria. Probablemente fuera de alcance.",
  "ZPD-TEMP-0280-2026", "res_0280_2026", "Corporación Autónoma Regional del Magdalena / Corporación Autónoma Regional del Cesar / Corporación Autónoma Regional de la Guajira",
    "Reserva de los Recursos Naturales Renovables en la Sierra Nevada de Santa Marta de Carácter Temporal (Res. 280 de 2026); Reserva 'Corazón del Mundo, Sierra Nevada de Santa Marta - Gonawindua' (Res. 663 de 2026)", "Zona de protección y desarrollo en inmediaciones del PNN Sierra Nevada de Santa Marta (Res. 504 de 2018 y prórrogas); capa OTL: polígonos sin nombre '1', '2' y '3'", NA_character_, NA_character_,
    "Reserva temporal declarada (Res. 280 de 2026, 27/03/2026); pasa a reserva definitiva con la Res. 663 de 2026, 02/06/2026", "27/03/2026",
    "«[Corpocesar y Corpoguajira] manifestaron la necesidad de mantener la reserva del área con el fin de continuar con las respectivas rutas de declaratoria de áreas protegidas y la implementación de estrategias complementarias de conservación»",
    "vínculo encontrado en la Res. 280 de 2026 (considerandos, mesas técnicas del 27 y 28/11/2025): el pasaje de arriba. La Res. 663 de 2026 (reserva definitiva) no usa la palabra 'ruta': se limita a decir que la reserva de la Res. 280 'delimitó un área orientada principalmente a prevenir nuevas presiones sobre zonas estratégicas que no contaban con figuras formales de protección dentro del SINAP' y amplía el área. Los polígonos sin nombre '1', '2' y '3' de la capa OTL caen 89-95 % dentro del área 'que pasa a la reserva definitiva de la Resolución 663 de 2026' (zona de la Res. 504 de 2018 y prórrogas)."
)
rows_tmp <- pmap_dfr(tmp_def, \(candidate_id, prefix, authority, area_name_in_source, other_names, departments, municipalities, phase_stated, date, passage, link) {
  s <- tr_src(prefix)
  tibble(candidate_id = candidate_id, authority = authority, area_name_in_source = area_name_in_source, other_names = other_names, departments = departments, municipalities = municipalities,
         proposed_category = NA_character_, process_type = NA_character_, phase_stated = phase_stated, phase_stated_date = date, status_guess = "desconocido",
         evidence_tier = "C", earliest_evidence_date = date, latest_evidence_date = "09/11/2026", evidence_passage = passage,
         source_url = s$source_url, source_type = "zona de protección MADS", source_date = date, access_date = s$access_date, saved_file = s$saved_file,
         runap_match_id = NA_character_, runap_match_name = NA_character_, runap_match_score = NA_real_, workbook_match_row = NA_character_, workbook_match_score = NA_real_,
         example_suitable = "no",
         notes = paste0("[SECCIÓN APARTE: reserva temporal reciente; aprobar una por una.] Vínculo con la ruta de declaratoria: ", link,
                        " La autoridad de la fila es la que da la capa del MADS para el área; la resolución la expide el Ministerio y no dice que esa autoridad lidere una declaratoria. Una reserva temporal no es un área protegida ni un límite de área protegida."),
         approve = NA_character_, corrected_name = NA_character_, .prio = FALSE, .order = 99999999L)
})
rows_tmp$evidence_tier[rows_tmp$candidate_id == "ZPD-TEMP-0280-2026"] <- "B"

# ---- Assemble and write ------------------------------------------------------------------------------------------------
cols <- names(read_csv("data/manual/stage4f_candidates.csv", n_max = 0, show_col_types = FALSE))
main <- bind_rows(rows_zone, row_pisba) |> arrange(desc(.prio), .order, candidate_id)
out <- bind_rows(main, rows_tmp) |> mutate(across(c(runap_match_score, workbook_match_score), as.character)) |> select(all_of(cols))
stopifnot("every candidate needs a source URL and an evidence passage" = !anyNA(out$source_url) && !anyNA(out$evidence_passage))
out <- keep_review(out, "data/manual/stage4g_candidates.csv", "candidate_id")
write_excel_csv(out, "data/manual/stage4g_candidates.csv", na = "")
cat("\nCandidates:", nrow(out), "| zonas:", nrow(main), "(priority:", sum(main$.prio), ") | temporary reserves:", nrow(rows_tmp), "\n")
print(table(out$status_guess)); print(table(out$evidence_tier))

# ---- Workbook rows whose blank identifying cells a matched polygon could fill --------------------------------------------
fillable <- mat |> filter(target_type == "libro", flag %in% c("traslape >= 20 % con un área RUNAP", "coincidencia de nombre/autoridad", "coincidencia marcada a mano")) |>
  distinct(poly_key, target_id, target_name, name_score, method) |> mutate(row = as.integer(target_id)) |>
  left_join(wb_rows, by = "row") |> left_join(mas |> select(poly_key, canonical_name, canonical_departments, canonical_municipalities, last_document, last_date, last_phase_stated), by = "poly_key")
fill <- fillable |> mutate(
  blank_cols = pmap_chr(list(dept, muni, cat, proc), \(d, m, c, p) paste(c("4"[is.na(d)], "5"[is.na(m)], "6"[is.na(c)], "7"[is.na(p)]), collapse = ",")),
  dept_stated = canonical_departments, muni_stated = str_squish(str_remove(canonical_municipalities, regex(",?\\s*en (las|los|la|el) (veredas?|corregimientos?|sectores?|zona).*$", ignore_case = TRUE))),
  fill_4 = if_else(is.na(dept), dept_stated, NA_character_), fill_5 = if_else(is.na(muni), muni_stated, NA_character_),
  fill_6 = if_else(is.na(cat), cat_from_name(canonical_name), NA_character_),
  fill_7 = if_else(is.na(proc) & str_detect(canonical_name, regex("ampliaci", ignore_case = TRUE)), "Ampliación", NA_character_),
  can_fill_any = !is.na(fill_4) | !is.na(fill_5) | !is.na(fill_6) | !is.na(fill_7),
  source_names_no_municipality = is.na(muni) & is.na(muni_stated)) |>
  filter(blank_cols != "", can_fill_any | str_detect(blank_cols, "[45]"))
fill_out <- fill |> transmute(workbook_row = row, workbook_area_name = name, authority, polygon = poly_key, polygon_name_as_written = canonical_name, match_basis = method, match_score = name_score,
                              blank_cells_original_numbering = blank_cols, fill_col4_departments = fill_4, fill_col5_municipalities = fill_5, fill_col6_category = fill_6, fill_col7_process_type = fill_7,
                              source_names_no_municipality, last_phase_stated = last_phase_stated, last_document = last_document, last_document_date = last_date,
                              note = "Texto del nombre/autoridad/ubicación tal como lo escribe la resolución; sin usar la geometría de la zona. Solo se llenarían celdas vacías.",
                              approve = NA_character_)
fill_out <- keep_review(fill_out, "data/manual/stage4g_fill_candidates.csv", c("workbook_row", "polygon"))
write_excel_csv(fill_out, "data/manual/stage4g_fill_candidates.csv", na = "")
cat("\nWorkbook rows with a matched polygon and at least one blank cell (cols 4-7):", n_distinct(fill_out$workbook_row), "\n")
cat("  rows where the source could fill at least one cell:", n_distinct(fill_out$workbook_row[fill$can_fill_any]), "\n")
cat("  rows whose col 5 (municipios) is blank and the source names NO municipality:", n_distinct(fill_out$workbook_row[fill$source_names_no_municipality]), "\n")
cat("  rows whose col 4 (departamentos) is blank and the source names NO department:", n_distinct(fill_out$workbook_row[is.na(fill$dept) & is.na(fill$dept_stated)]), "\n")

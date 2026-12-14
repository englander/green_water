# 16_write_humboldt_to_prefilled.R -------------------------------------------------------
# Stage 4 (revised), Stage E. Turns Humboldt's reply table (after the user's corrections) into cells
# of the prefilled workbook. This script does not touch the workbook: it writes three hand-over files
# that 02_write_stage1_workbook.R reads (re-run 02 afterwards, as after script 07):
#   data/intermediate/stage4_fills.csv        one row per filled cell (row_id, col, value, source, accessed, note)
#   data/intermediate/stage4_new_rows.csv     row IDs of the 8 candidate rows added below the RUNAP rows
#   data/intermediate/stage4_blank_notes.csv  Humboldt statements about cells left blank (go to Fuentes only)
# Reports: humboldt_applied.csv (every Humboldt row: original and corrected values, join result, what was done).
#
# Rules (decisions of the user, see Instructions.txt, Stage 4 revised):
#  * L -> col 15, M -> col 16, N -> col 17, PDF file name -> col 33, radicado/oficio -> col 34 ("Oficio Humboldt N° x").
#  * Humboldt's values change only through data/manual/humboldt_corrections.csv.
#  * Join to the prefilled rows by RUNAP code only (no fuzzy matching).
#  * "No disponible" and values outside the col 17 dropdown are never written; the cell stays blank and is logged.
#  * Areas with several conceptos: the corrections file says which row fills cols 15-17.
source("scripts/helpers.R")

HUMBOLDT_XLSX <- "Solicitud_Conceptos_U.Rosario_Resp.I.Humboldt - shared by Humboldt on Dec 7 2026.xlsx"
PDF_DIR       <- "data/raw/humboldt/Conceptos - shared by Humboldt on Dec 7 2026"
REPLY_DATE    <- "07/12/2026"            # date of Humboldt's email
DECISION_DATE <- "14/12/2026"            # date of the user's corrections
DROPDOWN_17   <- c("Favorable", "Favorable con recomendaciones", "No favorable", "Pendiente", "No solicitado", "No disponible")
col_letter    <- c(`15` = "L", `16` = "M", `17` = "N", `33` = "P", `34` = "O")   # column of the reply table

rd <- \(f) read_csv(f, show_col_types = FALSE, col_types = cols(.default = col_character()))
h     <- rd(file.path(dir_int, "humboldt_conceptos.csv")) |> mutate(humboldt_row = as.integer(excel_row))
corr  <- rd("data/manual/humboldt_corrections.csv") |> mutate(humboldt_row = as.integer(humboldt_row))
cands <- rd("data/manual/humboldt_candidates.csv") |> mutate(humboldt_row = as.integer(humboldt_row))
# Links decided by the user for Humboldt rows that came without a RUNAP code (data/manual/humboldt_row_links.csv).
# The only use of this file: row 25 is the same area as RUNAP 1221 (row 24); the earliest concepto (row 25) fills cols 15-17.
links <- rd("data/manual/humboldt_row_links.csv") |> mutate(humboldt_row = as.integer(humboldt_row))
areas <- rd(file.path(dir_int, "runap_public_areas.csv")) |> select(row_id, runap_code, name)

h <- h |> left_join(links |> select(humboldt_row, link_code = runap_code), by = "humboldt_row") |>
  mutate(runap_code = coalesce(runap_code, link_code)) |> select(-link_code)

# ---- 1. Apply the corrections (keep the original value next to the corrected one) -------------------
# field in the corrections file -> column of humboldt_conceptos.csv and workbook column
field_map <- tribble(~field, ~hcol, ~col,
                     "request_date", "L_parsed", 15L, "issue_date", "M_parsed", 16L,
                     "result", "result", 17L, "pdf_file", "pdf_file", 33L, "oficio", "radicado", 34L)
cell_corr <- corr |> inner_join(field_map, by = "field") |>
  mutate(corrected = if_else(corrected_value == "<blank>", NA_character_, corrected_value))
stopifnot(!anyDuplicated(cell_corr[c("humboldt_row", "field")]))

# PDF names confirmed in Stage B (column P has typos for 6 rows; the folder name is the right one)
confirmed_pdf <- read_csv(file.path(dir_int, "humboldt_pdf_files.csv"), show_col_types = FALSE,
                          col_types = cols(.default = col_character())) |>
  filter(!is.na(excel_row)) |> transmute(humboldt_row = as.integer(excel_row), confirmed = pdf_file)
h <- h |> left_join(confirmed_pdf, by = "humboldt_row")

# Humboldt's own values, "No disponible" turned into NA (it is a statement of the reply, never a data value)
orig <- h |>
  transmute(humboldt_row, `15` = L_parsed, `16` = M_parsed, `17` = result, `33` = coalesce(confirmed, pdf_file), `34` = radicado) |>
  mutate(across(-humboldt_row, \(x) if_else(str_detect(x %||% "", regex("^no disponible$", ignore_case = TRUE)), NA_character_, x)))
vals <- orig |> pivot_longer(-humboldt_row, names_to = "col", values_to = "humboldt_value") |> mutate(col = as.integer(col))
vals <- vals |>
  left_join(cell_corr |> transmute(humboldt_row, col, corrected, was_corrected = TRUE, corr_source = source, corr_reason = reason),
            by = c("humboldt_row", "col")) |>
  mutate(was_corrected = coalesce(was_corrected, FALSE),
         value = if_else(was_corrected, corrected, humboldt_value))

# PDF names: exact spelling of the file in the folder (accents are Unicode-normalised before comparing)
nfc <- \(x) stringi::stri_trans_nfc(enc2utf8(x))
folder_files <- list.files(PDF_DIR)
folder_nfc <- setNames(nfc(folder_files), folder_files)
vals <- vals |> mutate(value = if_else(col == 33L & !is.na(value), unname(folder_files[match(nfc(value), folder_nfc)]), value))
missing_pdf <- vals |> filter(col == 33L, !is.na(humboldt_value), !was_corrected, is.na(value))
cat("PDF names not found in the folder:", nrow(missing_pdf), "\n")

# ---- 2. Which Humboldt row fills each area ----------------------------------------------------------
multi <- h |> filter(!is.na(runap_code)) |> count(runap_code) |> filter(n > 1)
choice <- corr |> filter(field == "concepto_for_cols_15_17") |>
  transmute(runap_code = str_extract(humboldt_value, "(?<=RUNAP )\\d+"),
            use_row = if_else(corrected_value == "none", NA_integer_, as.integer(str_extract(corrected_value, "\\d+"))))
choice <- bind_rows(choice, links |> transmute(runap_code, use_row = humboldt_row))   # user choice: the linked row fills the cells
stopifnot(setequal(choice$runap_code, multi$runap_code))               # every multi-concepto area has a decision
h <- h |>
  left_join(choice, by = "runap_code") |>
  mutate(role = case_when(
    is.na(runap_code) ~ "no_runap_code",
    runap_code %in% multi$runap_code & is.na(use_row) ~ "not_used_no_data",
    runap_code %in% multi$runap_code & humboldt_row == use_row ~ "used",
    runap_code %in% multi$runap_code ~ "other_concepto_not_used",
    TRUE ~ "used"))

# ---- 3. Join to the prefilled rows by RUNAP code only ----------------------------------------------
h <- h |> left_join(areas |> select(row_id, runap_code), by = "runap_code")
unjoined_codes <- h |> filter(!is.na(runap_code), is.na(row_id))
stopifnot(nrow(unjoined_codes) == 0)                                   # every Humboldt RUNAP code is in the prefilled file
# candidate rows (new rows): one per row of humboldt_candidates.csv
cands <- cands |> mutate(row_id = sprintf("HUM-%02d", humboldt_row))
h <- h |> left_join(cands |> select(humboldt_row, cand_id = row_id), by = "humboldt_row") |>
  mutate(target = coalesce(row_id, cand_id))

# rows that get cells: used rows (RUNAP) and the candidates, when Humboldt issued something
fill_status <- c("issued", "concepto_no_copy", "issued_no_competence")
fill_rows <- h |> filter(!is.na(target), status %in% fill_status, role %in% c("used", "no_runap_code"))
stopifnot(!anyDuplicated(fill_rows$target))

# ---- 4. Evidence from the PDFs (for the notes in Fuentes) ------------------------------------------
pc <- rd(file.path(dir_int, "humboldt_pdf_check.csv")) |> mutate(humboldt_row = as.integer(humboldt_row))
src_label <- \(x) case_when(x == "text" ~ "PDF text layer",
                            str_detect(x, "user") ~ "read by the user from the PDF",
                            str_detect(x, "ocr") ~ "ocr (digits may be misread)", TRUE ~ x)
ev <- bind_rows(
  pc |> filter(!is.na(pdf_value)) |> transmute(humboldt_row, field, pdf_value, src = src_label(read_from)),
  rd(file.path(dir_int, "humboldt_pdf_ocr_check.csv")) |> filter(!is.na(pdf_value)) |>
    transmute(humboldt_row = as.integer(humboldt_row), field, pdf_value, src = src_label(read_from)),
  rd(file.path(dir_int, "humboldt_pdf_ocr_check2.csv")) |> filter(!is.na(value)) |>
    transmute(humboldt_row = as.integer(humboldt_row), field, pdf_value = value, src = "ocr (digits may be misread)"),
  rd("data/manual/humboldt_pdf_manual_reads.csv") |> transmute(humboldt_row = as.integer(humboldt_row), field, pdf_value, src = "read by the user from the PDF")
) |> distinct()
norm_v <- \(x) str_to_lower(str_remove_all(x, "[^A-Za-z0-9?]"))
status_of <- pc |> distinct(humboldt_row, field, pdf_status, comparison)

# Text for the "Notes" of one cell: what the PDF says about the value
pdf_note <- function(row, field, value, no_pdf_named) {
  if (row == 164L) return("Not checked against PDF (the only PDF in Humboldt's folder is the 2021 ampliacion; there is no PDF for the 2015 concepto)")
  e <- filter(ev, humboldt_row == row, field == !!field)
  hit <- filter(e, norm_v(pdf_value) == norm_v(value))
  if (nrow(hit)) {
    s <- paste(sort(unique(hit$src)), collapse = " + ")
    return(paste0("Value confirmed in the PDF (", s, ")"))
  }
  if (nrow(e)) {
    return(paste0("PDF shows ", paste(unique(e$pdf_value), collapse = " / "), " (", paste(unique(e$src), collapse = " + "),
                  "); table value kept"))
  }
  st <- filter(status_of, humboldt_row == row, field == !!field)
  why <- if (no_pdf_named) "no PDF named by Humboldt"
         else if (!nrow(st)) "PDF not in the Stage B check"
         else if (str_detect(st$pdf_status[1], "no_text_layer")) "image-only PDF, not OCRed"
         else if (st$comparison[1] %in% "ambiguous_several_dates_in_pdf") "the PDF names several dates, none confirmed"
         else if (st$comparison[1] %in% "pdf_has_only_oficio_date") "the PDF has only the authority's oficio date"
         else if (st$comparison[1] %in% "not_found_in_pdf") "value not found in the (noisy) PDF text layer"
         else "no PDF value to compare"
  paste0("Not checked against PDF (", why, ")")
}

# Flags the user already knows about (Stage C), repeated next to the cells they affect
flags <- tribble(~humboldt_row, ~flag,
  44L,  "no PDF copy; receipt date (03/09/2022) is after the issue date (28/07/2022); receipt date left blank at the user's request",
  65L,  "kept as Humboldt gave it (user decision)",
  85L,  "no PDF copy",
  86L,  "concepto issued after the RUNAP declaration act (Humboldt itself says the area was declared in 2011)",
  87L,  "concepto issued after the RUNAP declaration act",
  186L, "no date on page 1 of the PDF; table date 12/05/2017 kept but may be after the 05/05/2017 act",
  164L, "table mixes two conceptos: cols 15-17 use the 2015 original (oficio 1152, no PDF, declaration 01/07/2015); the 2021 ampliacion (received 16/03/2021, issued 28/04/2021, Concepto_Previo_Ampliacion_DRMI_Los_Cedros.pdf) is not entered here",
  29L,  "no copy of the concepto received", 30L, "no copy of the concepto received", 89L, "no copy of the concepto received",
  25L,  "Humboldt added this row without a RUNAP code; the user linked it to RUNAP 1221 (same area as row 24) and asked for the earliest dates, so this row (2016-2017) is used and row 24 (2017) is not",
  75L,  "Humboldt abstained from issuing a concepto (areas already declared); result left blank; dates are those of the request and reply")

# ---- 5. Build the cells -----------------------------------------------------------------------------
src_cell <- \(row, col) paste0(HUMBOLDT_XLSX, ", sheet Solicitud, row ", row, ", column ", col_letter[as.character(col)],
                               " (Humboldt reply, email of ", REPLY_DATE, ")")

cells <- vals |>
  inner_join(fill_rows |> select(humboldt_row, target, status, role, pdf_file_P = pdf_file, nota_Q), by = "humboldt_row") |>
  filter(!is.na(value))
# col 17: only dropdown values; col 17 stays blank when Humboldt declined (no competence)
cells <- cells |> filter(!(col == 17L & (!value %in% DROPDOWN_17 | value == "No disponible")))
cells <- cells |> filter(!(col == 17L & status == "issued_no_competence"))
# row 16 (HUM-16): col 17 stays blank, the same PDF is 'No favorable' in row 13 (conflict)
cells <- cells |> filter(!(humboldt_row == 16L & col == 17L))
# row 44: the user asked to leave col 15 blank (receipt after issue, no PDF to check)
cells <- cells |> filter(!(humboldt_row == 44L & col == 15L))
# col 34 text, as decided: "Oficio Humboldt N° <number>"
cells <- cells |> mutate(value = if_else(col == 34L, paste0("Oficio Humboldt N° ", value), value))

cells <- cells |>
  mutate(
    no_pdf = is.na(pdf_file_P) | str_detect(pdf_file_P, regex("^no disponible$", ignore_case = TRUE)),
    field = c(`15` = "request_date", `16` = "issue_date", `17` = "result", `33` = "pdf_file", `34` = "oficio")[as.character(col)],
    pdfnote = pmap_chr(list(humboldt_row, field, str_remove(value, "^Oficio Humboldt N° "), no_pdf),
                       \(r, f, v, np) if (f == "pdf_file") "PDF file name as in Humboldt's folder" else pdf_note(r, f, v, np)),
    pdfnote = if_else(col == 33L & !is.na(pdf_file_P) & !was_corrected & nfc(pdf_file_P) != nfc(value),
                      paste0(pdfnote, "; the table's column P has a typo ('", pdf_file_P, "')"), pdfnote),
    source = if_else(was_corrected,
                     paste0("Corrected by the user (", DECISION_DATE, ") from: ", corr_source),
                     map2_chr(humboldt_row, col, src_cell)),
    accessed = if_else(was_corrected, DECISION_DATE, REPLY_DATE),
    note = paste0("Humboldt reply row ", humboldt_row,
                  if_else(was_corrected, paste0(". Humboldt's table value: ", coalesce(humboldt_value, "(blank)"), ". Correction: ", corr_reason), ""),
                  ". ", pdfnote),
    note = if_else(status == "concepto_no_copy" & col %in% c(15L, 16L, 17L), paste0(note, ". No copy of the concepto received"), note),
    note = if_else(status == "issued_no_competence" & col %in% c(15L, 16L, 33L, 34L),
                   paste0(note, ". Humboldt answered 'No tiene competencia' (no concepto issued); the dates are those of the request and the reply"), note)
  ) |>
  left_join(flags, by = "humboldt_row") |>
  mutate(note = if_else(!is.na(flag), paste0(note, ". FLAG: ", flag), note))

# receipt date after issue date: flag (the user reviewed these in Stage C; cells are not changed)
dd <- \(x) as.Date(x, "%d/%m/%Y")
late <- cells |> filter(col %in% c(15L, 16L)) |> select(target, col, value) |>
  pivot_wider(names_from = col, values_from = value, names_prefix = "c") |>
  filter(!is.na(c15), !is.na(c16), dd(c15) > dd(c16)) |> pull(target)
cells <- cells |> mutate(note = if_else(target %in% late & col %in% c(15L, 16L) & !str_detect(note, "after the issue date"),
                                        paste0(note, ". FLAG: receipt date is after the issue date"), note))

# other conceptos of the same area that were not used (in the note of col 16)
other <- h |> filter(role == "other_concepto_not_used" | role == "not_used_no_data") |>
  group_by(runap_code) |>
  summarise(other = paste0("row ", humboldt_row, " (received ", coalesce(L_parsed, "n/a"), ", issued ", coalesce(M_parsed, "n/a"),
                           ", oficio ", coalesce(radicado, "n/a"), ")", collapse = "; "), .groups = "drop")
cells <- cells |> left_join(h |> select(humboldt_row, runap_code), by = "humboldt_row") |>
  left_join(other, by = "runap_code") |>
  mutate(note = if_else(!is.na(other) & col == 16L, paste0(note, ". The area has other Humboldt concepto(s) not entered (user choice): ", other), note))

# ---- 6. New rows (candidates): name, authority, category, location, from the table and the PDF -------
# Category, department and municipality only where the concepto states them (read in Stage D)
cand_info <- tribble(
  ~humboldt_row, ~categoria,                                          ~departamento,       ~municipio,                                ~info_note,
  5L,  "Distrito Regional de Manejo Integrado (DRMI)",                 "Boyacá",            "Boavita; Soatá; Tipacoque",               "PDF: 'Distrito Regional de Manejo Integrado Bosques Secos del Chicamocha, en los municipios de Boavita, Soatá y Tipacoque (Boyacá)'",
  7L,  "Distrito Regional de Manejo Integrado (DRMI)",                 "Caldas; Risaralda", "Villamaría; Santa Rosa de Cabal",         "PDF: DRMI Cuchilla de Corozal in Villamaría (Caldas); the area also covers part of Santa Rosa de Cabal (Risaralda)",
  8L,  "Reserva Forestal Protectora Regional (RFPR)",                  "Caldas",            "Villamaría",                              "PDF (ocr, digits may be misread): 'Reserva Forestal Protectora Cuchilla de Corozal en el municipio de Villamaría, Departamento de Caldas'",
  9L,  "Distrito de Conservación de Suelos (DCS)",                     "Caldas",            "Manizales",                               "PDF (ocr): 'Distrito de Conservación de Suelos Microcuenca Alta de la Quebrada el Perro, municipio de Manizales, departamento de Caldas'",
  10L, "Distrito Regional de Manejo Integrado (DRMI)",                 "Huila",             "Acevedo",                                 "PDF: 'Distrito de Manejo Integrado municipio de Acevedo, departamento del Huila' (the PDF omits 'Regional'; Humboldt's file name says DRMI)",
  12L, "Parque Natural Regional (PNR)",                                NA,                  "San Juan Nepomuceno",                     "PDF (ocr): 'declaratoria del Parque Natural Regional Perico y Laguna, en jurisdicción del municipio de San Juan Nepomuceno'; department not stated",
  15L, NA,                                                             NA,                  NA,                                        "Concepto not read (Humboldt declined; the user read it): category and location left blank",
  16L, NA,                                                             NA,                  "Envigado",                                "PDF (ocr, noisy): the text speaks of the municipio de Envigado; category and department not stated"
)
cand_cells <- cands |>
  left_join(cand_info, by = "humboldt_row") |>
  left_join(h |> select(humboldt_row, authority_h = authority), by = "humboldt_row") |>
  pivot_longer(c(area_name, authority_h, departamento, municipio, categoria), names_to = "what", values_to = "value", values_drop_na = TRUE) |>
  mutate(col = c(area_name = 2L, authority_h = 3L, departamento = 4L, municipio = 5L, categoria = 6L)[what],
         source = case_when(
           what == "authority_h" ~ paste0(HUMBOLDT_XLSX, ", sheet Solicitud, row ", humboldt_row, ", column D (Humboldt reply, email of ", REPLY_DATE, ")"),
           what == "area_name"   ~ paste0("Title of the concepto (PDF) and Humboldt reply row ", humboldt_row, "; decision of ", decision_date),
           TRUE                  ~ paste0("Concepto previo PDF named in Humboldt reply row ", humboldt_row)),
         accessed = if_else(what == "authority_h", REPLY_DATE, decision_date),
         note = case_when(
           what == "area_name" ~ paste0("Candidate area (no RUNAP match). ", str_remove(str_replace(reason, " so the result needs review in Stage E\\.", "; see the note on col 17"), "\\.$")),
           what == "authority_h" ~ "Authority as written in Humboldt's reply table",
           TRUE ~ info_note)) |>
  select(row_id, col, value, source, accessed, note)
# Candidate rows: the Humboldt cells (cols 15-17, 33, 34) come from `cells`; rows 7 and 8 need an extra note
extra_note <- tribble(~target, ~extra,
  "HUM-07", "Two separate Humboldt conceptos on 'Cuchilla de Corozal' (rows 7 and 8: a DRMI in 2022 and a Reserva Forestal Protectora in 2010) are two processes that may be one area; the CAR should confirm",
  "HUM-08", "Two separate Humboldt conceptos on 'Cuchilla de Corozal' (rows 7 and 8: a DRMI in 2022 and a Reserva Forestal Protectora in 2010) are two processes that may be one area; the CAR should confirm",
  "HUM-10", "Possible link to RUNAP 1312 Serrania de Penas Blancas (its acts name Acevedo); the CAR should confirm. Not joined (no RUNAP code in Humboldt's table)",
  "HUM-16", "Same PDF and radicado 2109 as Humboldt row 13 (CDMB, 'Trianon') but the table says Favorable here and No favorable in row 13: col 17 left blank until the CAR or Humboldt resolves the conflict",
  "HUM-15", "Humboldt declined (no competence). Humboldt row 14 (CDMB, 'humdales Mitu', no PDF, no dates, no result) is treated as a duplicate and not added")
extra_note <- extra_note |> bind_rows(tibble(target = c("HUM-07", "HUM-08"), extra = NA)) |> drop_na()

# ---- 7. Combine and write the hand-over files -------------------------------------------------------
fills4 <- bind_rows(
  cells |> transmute(row_id = target, col, value, source, accessed, note),
  cand_cells
) |>
  left_join(extra_note |> group_by(target) |> summarise(extra = paste(unique(extra), collapse = "; ")), by = c("row_id" = "target")) |>
  mutate(note = if_else(!is.na(extra) & col == 2L, paste0(note, ". ", extra), note)) |>
  select(-extra) |>
  arrange(row_id, col)
stopifnot(!anyDuplicated(fills4[c("row_id", "col")]))
write_csv(fills4, file.path(dir_int, "stage4_fills.csv"))
write_csv(tibble(row_id = cands$row_id), file.path(dir_int, "stage4_new_rows.csv"))

# ---- 8. Humboldt statements about cells left blank (Fuentes only) ------------------------------------
cells_filled <- fills4 |> filter(col %in% c(15L, 16L, 17L, 33L, 34L)) |> select(row_id, col)
# (a) rows that Humboldt did not review / is not competent for / areas with no concepto data
stmt <- h |>
  filter(!is.na(target), !(status %in% fill_status), role != "other_concepto_not_used") |>
  transmute(row_id = target, col = "15-17", humboldt_row,
            note = paste0("Left blank. Humboldt reply row ", humboldt_row, " (", status, "): ",
                          coalesce(if_else(str_detect(L_raw, "^El Instituto"), L_raw, NA_character_), nota_Q, result, "no data")))
# (b) cells of rows that were filled but where one column is blank, with the reason
blank_cells <- fill_rows |>
  select(humboldt_row, target, status, L_raw, M_raw, result, pdf_file, radicado, radicado_raw) |>
  crossing(col = c(15L, 16L, 17L, 33L, 34L)) |>
  anti_join(cells_filled, by = c("target" = "row_id", "col")) |>
  left_join(cell_corr |> select(humboldt_row, col, corr_reason = reason), by = c("humboldt_row", "col")) |>
  mutate(raw_v = case_when(col == 15L ~ L_raw, col == 16L ~ M_raw, col == 17L ~ result, col == 33L ~ pdf_file, col == 34L ~ radicado_raw),
         note = case_when(
           humboldt_row == 44L & col == 15L ~ "Left blank at the user's request: Humboldt's receipt date (03/09/2022) is after the issue date (28/07/2022) and there is no PDF to check",
           humboldt_row == 164L & col == 15L ~ "Left blank (user decision): 16/03/2021 in the table is the request date of the 2021 ampliacion; the receipt date of the 2015 original is unknown",
           humboldt_row == 164L & col == 33L ~ "Left blank (user decision): the PDF in the table is the 2021 ampliacion; there is no PDF for the 2015 concepto",
           humboldt_row == 75L & col == 17L ~ "Left blank: Humboldt abstained from issuing a concepto because both areas were already declared (Acuerdo 254 de 2015 Corralito; Acuerdo 236 de 2013 Bano); the table said 'No favorable', corrected to blank by the user",
           !is.na(corr_reason) ~ paste0("Left blank after the user's correction (corrected to blank): ", corr_reason),
           status == "issued_no_competence" & col == 17L ~ "Left blank: Humboldt answered 'No tiene competencia' (no concepto issued; decision of the user)",
           humboldt_row == 16L & col == 17L ~ "Left blank: the table says Favorable here but No favorable for row 13, whose PDF and radicado (2109) are identical; conflict to resolve",
           humboldt_row == 75L & col == 17L ~ "Left blank: Humboldt abstained from issuing a concepto because the areas were already declared (table said 'No favorable'; corrected to blank by the user)",
           humboldt_row == 30L & col == 17L ~ "Left blank: Humboldt's table says 'No disponible' for the result (no copy of the concepto received)",
           col == 17L & !is.na(raw_v) & !raw_v %in% DROPDOWN_17 ~ paste0("Left blank: '", raw_v, "' is not a value of the dropdown"),
           is.na(raw_v) ~ "Left blank: Humboldt's table gives no value",
           TRUE ~ paste0("Left blank: Humboldt's table says '", raw_v, "' (not a data value)"))) |>
  transmute(row_id = target, col = as.character(col), humboldt_row, note = paste0("Humboldt reply row ", humboldt_row, ". ", note))
# (c) the rows that are not used for any cell, and unlisted conceptos
dups <- tribble(~row_id, ~col, ~humboldt_row, ~note,
  "RUNAP-1510", "15-17", 6L,  "Humboldt reply row 6 ('Bosques', Corpocaldas, Group 1) is the same concepto as row 17 (El Gigante, RUNAP 1510): same PDF, radicado 1346, same dates. Duplicate, not entered twice (it has no RUNAP code, so it is not joined)",
  "RUNAP-1157", "15-17", 11L, "Humboldt reply row 11 ('DMI Oceras', CAM, Group 1) is the same concepto as row 180 (Paramo de las Oseras, RUNAP 1157): same dates, oficio 2062. Duplicate; row 180 is the older concepto not used for cols 15-17 (row 179 is, user choice)",
  "HUM-16",    "15-17", 13L, "Humboldt reply row 13 (CDMB, 'Trianon') has the identical PDF (Heliodora, Envigado) and radicado 2109 as row 16, but the table says No favorable (row 13) and Favorable (row 16). Not added as a row; the conflict is the reason col 17 of HUM-16 is blank",
  "(no row)",  "15-17", 14L, "Humboldt reply row 14 (CDMB, 'humdales Mitu') has no PDF, no dates and no result (not reviewed). Not added",
  "RUNAP-966", "unlisted", 164L, "Second concepto of Cuchilla Los Cedros, not in the table: ampliacion, received 16/03/2021, issued 28/04/2021, file Concepto_Previo_Ampliacion_DRMI_Los_Cedros.pdf. Not entered in cols 15-17",
  "RUNAP-969", "unlisted", NA_integer_, "Second concepto of Yeguas, not in the table: ampliacion, issued 28/04/2021, file Concepto_RFPR_Yeguas.pdf. Not entered in cols 15-17",
  "RUNAP-688", "unlisted", 198L, "The file 'Concepto previo CDMB Santurban 2.pdf' (spaces in the name) is byte-identical to the row 198 file: not a separate concepto")
dups$humboldt_row <- as.integer(dups$humboldt_row)
blank_notes <- bind_rows(stmt, blank_cells, dups) |>
  mutate(value = NA_character_, source = paste0(HUMBOLDT_XLSX, " (Humboldt reply, email of ", REPLY_DATE, ")"), accessed = REPLY_DATE) |>
  select(row_id, col, value, source, accessed, note)
write_csv(blank_notes, file.path(dir_int, "stage4_blank_notes.csv"))

# ---- 9. Reports ----------------------------------------------------------------------------------------
applied <- h |>
  left_join(vals |> select(humboldt_row, col, humboldt_value, value, was_corrected) |>
              mutate(col = paste0("col", col)) |> pivot_wider(names_from = col, values_from = c(humboldt_value, value, was_corrected)),
            by = "humboldt_row") |>
  select(humboldt_row, authority, concepto_title, runap_code, status, role, target, starts_with("humboldt_value_"), starts_with("value_"), starts_with("was_corrected_"))
write_excel_csv(applied, file.path(dir_int, "humboldt_applied.csv"), na = "")

cat("\nCells per column (cols 15-17, 33, 34) in the RUNAP rows and the new rows:\n")
print(fills4 |> mutate(kind = if_else(str_starts(row_id, "HUM-"), "new row", "RUNAP row")) |> count(col, kind) |> pivot_wider(names_from = kind, values_from = n), n = Inf)
cat("\nRUNAP rows filled:", n_distinct(fills4$row_id[!str_starts(fills4$row_id, "HUM-")]),
    "| new rows:", nrow(cands), "| Fuentes notes on blank cells:", nrow(blank_notes), "\n")
cat("\nHumboldt rows by role and status:\n"); print(count(h, role, status), n = Inf)
cat("\nHumboldt rows with no RUNAP code (not joined):", toString(h$humboldt_row[is.na(h$runap_code)]), "\n")
cat("Humboldt RUNAP codes not in the prefilled file:", nrow(unjoined_codes), "\n")
cat("Receipt after issue date (flagged):", toString(late), "\n")
cat("Pdf names written that are not in the folder:", sum(!is.na(vals$value[vals$col == 33L]) & !(vals$value[vals$col == 33L] %in% folder_files)), "\n")

# 09_check_humboldt_pdfs.R ----------------------------------------------------------------
# Stage 4 (revised), Stage B: check Humboldt's table against the concepto PDFs.
# Nothing is written to the prefilled workbook, and Humboldt's values are never changed.
# This script
#   1. matches the file names in column P to the files in the PDF folder (exact match only;
#      probable matches for the leftovers are PROPOSED with a stringdist score, not applied),
#   2. extracts the text of every PDF with pdftools (cached) and lists PDFs without a text layer,
#   3. (in section 3, added below) extracts request date, issue date, result and oficio number,
#   4. writes data/intermediate/humboldt_pdf_check.csv.
# The PDFs of Excel rows 15 and 168 are skipped (read manually by the user; decision 3).
#
# Run from the project root:  Rscript scripts/09_check_humboldt_pdfs.R
# Inputs : data/intermediate/humboldt_conceptos.csv (script 08), data/raw/humboldt/Conceptos - .../*.pdf
# Outputs: data/intermediate/humboldt_pdf_files.csv, humboldt_pdf_text.rds, humboldt_pdf_check.csv

source("scripts/helpers.R")
library(pdftools)
library(stringdist)

PDF_DIR <- file.path(dir_raw, "humboldt", "Conceptos - shared by Humboldt on Dec 7 2026")
SKIP_ROWS <- c(15, 168)                      # read by the user; they state no result

conceptos <- read_csv(file.path(dir_int, "humboldt_conceptos.csv"), show_col_types = FALSE,
                      col_types = cols(.default = col_character())) |>
  mutate(excel_row = as.integer(excel_row))

# Name matches confirmed by the user (14/12/2026): column P name -> file in the folder.
# They are typos in column P (DMRI/DRMI, Cerro/Cerros, "Copia de ...CEIBAL"). Applied before anything else.
confirmed_names <- c(
  "Concepto_previo_DMRI_ Delta_Río_Ranchería.pdf"   = "Concepto_previo_DRMI_ Delta_Río_Ranchería.pdf",
  "Concepto_DRMI_Cerro_San_Nicolas.pdf"            = "Concepto_DRMI_Cerros_San_Nicolas.pdf",
  "Concepto_Previo_DMRI_Cuervos.pdf"               = "Concepto_Previo_DRMI_Cuervos.pdf",
  "Concepto_Previo_DMRI_El_Capiro.pdf"             = "Concepto_Previo_DRMI_El_Capiro.pdf",
  "Copia de Concepto_PNR_CEIBAL.pdf"               = "Concepto_PNR_Ceibal.pdf",
  "Concepto_Previo_DMRI_Cienaga_de_Chiqueros.pdf"  = "Concepto_Previo_DRMI_Cienaga_de_Chiqueros.pdf")
conceptos <- conceptos |>
  mutate(pdf_file_in_P = pdf_file,
         pdf_file = if_else(pdf_file %in% names(confirmed_names), unname(confirmed_names[pdf_file]), pdf_file))

# ---- 1. Match column P to the folder ---------------------------------------------------------------------
folder_files <- list.files(PDF_DIR, pattern = "\\.pdf$", ignore.case = TRUE)
listed <- conceptos |> filter(!is.na(pdf_file), pdf_file != "No disponible")

# Windows file names are case-insensitive, but we compare exactly and report any case-only difference
exact <- listed |> filter(pdf_file %in% folder_files)
missing_in_folder <- listed |> filter(!pdf_file %in% folder_files) |> distinct(pdf_file)
extra_in_folder <- tibble(file = setdiff(folder_files, listed$pdf_file))

# Normalized name for fuzzy comparison: no accents, lower case, "concepto/previo/copia de/pdf" removed
norm_name <- function(x) {
  x |> stringi::stri_trans_general("Latin-ASCII") |> str_to_lower() |>
    str_remove("\\.pdf$") |> str_remove("\\.docx$") |>
    str_replace_all("drmi|dmri", "drmi") |>
    str_remove_all("copia de|concepto|previo") |>
    str_replace_all("[^a-z0-9]+", " ") |> str_squish()
}

# For each unmatched name in column P, the 3 closest unmatched folder files (Jaro-Winkler distance;
# jw similarity = 1 - distance). Only a proposal: the user confirms each one.
# (none are left after the user-confirmed matches above; kept so the check still runs on new data)
proposals <- if (nrow(missing_in_folder) == 0) tibble(rows = character(), column_P_name = character(), rank = integer(),
                                                     candidate_file = character(), similarity = double()) else missing_in_folder |>
  mutate(rows = map_chr(pdf_file, \(f) paste(listed$excel_row[listed$pdf_file == f], collapse = ", "))) |>
  mutate(cand = map(pdf_file, \(f) {
    s <- 1 - stringdist(norm_name(f), norm_name(extra_in_folder$file), method = "jw", p = 0.1)
    tibble(candidate_file = extra_in_folder$file, similarity = round(s, 3)) |>
      slice_max(similarity, n = 3, with_ties = FALSE) |> mutate(rank = row_number())
  })) |>
  unnest(cand) |>
  select(rows, column_P_name = pdf_file, rank, candidate_file, similarity)

files_tbl <- bind_rows(
  exact |> transmute(excel_row, pdf_file, file_status = "matched_exactly"),
  listed |> filter(!pdf_file %in% folder_files) |> transmute(excel_row, pdf_file, file_status = "name_in_P_not_in_folder"),
  extra_in_folder |> transmute(excel_row = NA_integer_, pdf_file = file, file_status = "in_folder_not_in_P")
)
write_csv(files_tbl, file.path(dir_int, "humboldt_pdf_files.csv"))
write_csv(proposals, file.path(dir_int, "humboldt_pdf_name_proposals.csv"))

cat("Files in folder:", length(folder_files), "| distinct names in column P:", n_distinct(listed$pdf_file),
    "| rows with a name:", nrow(listed), "\n")
cat("Rows whose column-P name matches a file:", nrow(exact), "\n")
cat("\nNames in column P with NO file in the folder (", nrow(missing_in_folder), "):\n", sep = "")
print(missing_in_folder, n = Inf)
cat("\nFiles in the folder that NO column-P name matches (", nrow(extra_in_folder), "):\n", sep = "")
print(extra_in_folder, n = Inf)
cat("\nProposed matches (to confirm; nothing is auto-matched):\n")
print(proposals, n = Inf, width = Inf)
cat("\nNames used in more than one row:\n")
print(listed |> group_by(pdf_file) |> filter(n() > 1) |>
        summarise(rows = paste(excel_row, collapse = ", ")), n = Inf, width = Inf)

# ---- 2. Extract text (cached) ------------------------------------------------------------------------------
TEXT_RDS <- file.path(dir_int, "humboldt_pdf_text.rds")
skip_files <- conceptos |> filter(excel_row %in% SKIP_ROWS) |> pull(pdf_file)
# a skipped file that another row also uses would be read through that row; flag it
stopifnot("A skipped PDF is also listed for another row" =
            !any(listed$excel_row[listed$pdf_file %in% skip_files] %in% setdiff(listed$excel_row, SKIP_ROWS)))

if (file.exists(TEXT_RDS)) {
  pdf_text_tbl <- read_rds(TEXT_RDS)
} else {
  to_read <- setdiff(folder_files, skip_files)
  pdf_text_tbl <- tibble(file = to_read) |>
    mutate(pages = map(file, \(f) tryCatch(pdf_text(file.path(PDF_DIR, f)), error = \(e) NA_character_)),
           n_pages = map_int(pages, length),
           text = map_chr(pages, \(p) paste(p, collapse = "\n\f\n")),
           n_chars = nchar(str_remove_all(text, "\\s")))
  write_rds(pdf_text_tbl, TEXT_RDS)
}

# ---- 2b. PDFs with no text layer -----------------------------------------------------------------------------
# A PDF counts as "no text layer" if it has fewer than 200 non-space characters in all its pages.
# These are listed for OCR or manual entry; we do NOT OCR them without the user's approval.
file_rows <- listed |> group_by(pdf_file) |> summarise(humboldt_rows = paste(excel_row, collapse = ", "), .groups = "drop")
needs_ocr <- pdf_text_tbl |> filter(n_chars < 200) |>
  left_join(file_rows, by = c("file" = "pdf_file")) |>
  transmute(file, n_pages, n_chars, humboldt_rows)
write_csv(needs_ocr, file.path(dir_int, "humboldt_pdf_needs_ocr.csv"))
cat("\nPDFs read:", nrow(pdf_text_tbl), "| with a text layer:", sum(pdf_text_tbl$n_chars >= 200),
    "| NO text layer (need OCR or manual entry):", nrow(needs_ocr), "\n")
cat("Skipped (rows", paste(SKIP_ROWS, collapse = ", "), "): ", paste(skip_files, collapse = "; "), "\n")

# ---- 3. Extract values from the text -----------------------------------------------------------------------------
source("scripts/helpers_humboldt_pdf.R")   # extraction functions (issue date, request date, result, oficio)

extracted <- pdf_text_tbl |> filter(n_chars >= 200) |>
  mutate(ex = map(text, extract_all)) |> select(file, ex) |> unnest(ex)
write_csv(extracted, file.path(dir_int, "humboldt_pdf_extracted.csv"))

# ---- 4. Compare with Humboldt's table --------------------------------------------------------------------------
# Humboldt's values, one row per (row, field), in the same form as the PDF values
rows_to_check <- conceptos |>
  filter(status %in% c("issued", "concepto_no_copy", "issued_no_competence")) |>
  transmute(humboldt_row = excel_row, authority, area = coalesce(area_name_runap, concepto_title),
            runap_code, pdf_file, pdf_file_in_P, status,
            issue_date = M_parsed, request_date = L_parsed, result = result, oficio = radicado)
hum_long <- rows_to_check |>
  pivot_longer(c(issue_date, request_date, result, oficio), names_to = "field", values_to = "humboldt_value")

pdf_long <- extracted |>
  mutate(read_from = if_else(str_detect(how, "stamp|OCR"), "ocr_stamp (noisy)", "text")) |>
  select(pdf_file = file, field, pdf_value = value, candidates, passage, how, read_from, text_alpha_share)

# "02/07/2023" -> "07/02/2023"
swap_dm <- function(x) str_replace(x, "^(\\d{2})/(\\d{2})/(\\d{4})$", "\\2/\\1/\\3")

# the oficio number of older letters is a stamp such as "201001346" (year prefix + zeros + number);
# Humboldt's table has just "1346". Treat as agreeing when it ends with Humboldt's number after zeros.
oficio_agrees <- function(h, p) {
  p <- str_remove_all(p, "\\D"); h <- str_remove_all(h, "\\D")
  p == h | str_detect(p, paste0("^20\\d{0,2}0*", h, "$"))
}

check <- hum_long |>
  left_join(pdf_long, by = c("pdf_file", "field")) |>
  left_join(pdf_text_tbl |> select(pdf_file = file, n_chars), by = "pdf_file") |>
  mutate(
    pdf_status = case_when(
      humboldt_row %in% SKIP_ROWS                          ~ "skipped_read_manually_by_user",
      is.na(pdf_file) | pdf_file == "No disponible"        ~ "no_pdf_named_by_humboldt",
      !pdf_file %in% folder_files                          ~ "file_name_not_in_folder_(proposal_pending)",
      is.na(n_chars) | n_chars < 200                       ~ "no_text_layer_(needs_OCR_or_manual)",
      TRUE                                                 ~ "text_extracted"),
    humboldt_value = if_else(field == "oficio", humboldt_value, humboldt_value),
    comparison = case_when(
      pdf_status != "text_extracted"                       ~ NA_character_,
      is.na(pdf_value) & is.na(humboldt_value)             ~ "both_blank",
      is.na(pdf_value)                                     ~ "not_found_in_pdf",
      is.na(humboldt_value)                                ~ "humboldt_blank_pdf_has_value",
      field == "oficio" & oficio_agrees(humboldt_value, pdf_value) ~ "agree",
      field != "oficio" & humboldt_value == pdf_value      ~ "agree",
      field == "request_date" & str_detect(coalesce(candidates, ""), fixed(humboldt_value)) ~ "agree",
      field == "request_date" & str_detect(coalesce(candidates, ""), fixed(paste0(str_sub(humboldt_value, 1, 5), "/????"))) ~ "agree",
      field == "request_date" & how == "oficio date (not receipt)" ~ "pdf_has_only_oficio_date",
      field == "request_date" & str_detect(coalesce(candidates, ""), fixed("????")) ~ "ambiguous_several_dates_in_pdf",
      field == "request_date" & str_detect(coalesce(candidates, ""), ";") ~ "ambiguous_several_dates_in_pdf",
      TRUE                                                 ~ "disagree"),
    # a date that reads the same with day and month swapped is probably a typing/format error in the table
    note = if_else(str_detect(field, "date") & !is.na(humboldt_value) & !is.na(pdf_value) & humboldt_value != pdf_value &
                     swap_dm(humboldt_value) == pdf_value, "Humboldt date = PDF date with day and month swapped", NA_character_),
    # for the receipt date: does the passage also contain Humboldt's date (e.g. the authority's own oficio date)?
    note = if_else(is.na(note) & field == "request_date" & comparison == "disagree" & !is.na(passage) &
                     map2_lgl(humboldt_value, passage, \(h, p) !is.na(h) && h %in% to_ddmmyyyy(str_match_all(p, regex(RE_SPDATE, ignore_case = TRUE))[[1]][, 2],
                                                                                               str_match_all(p, regex(RE_SPDATE, ignore_case = TRUE))[[1]][, 3],
                                                                                               str_match_all(p, regex(RE_SPDATE, ignore_case = TRUE))[[1]][, 4])),
                   "Humboldt date appears in the passage but is not the receipt date (probably the authority's own oficio date)", note),
    # Humboldt's "No disponible" for the receipt date is a statement, not a date
    humboldt_value = if_else(field == "request_date" & is.na(humboldt_value), NA_character_, humboldt_value)
  ) |>
  select(humboldt_row, authority, area, runap_code, pdf_file, pdf_file_in_P, pdf_status, field,
         humboldt_value, pdf_value, comparison, note, candidates, how, read_from, passage, text_alpha_share) |>
  arrange(humboldt_row, field)
write_csv(check, file.path(dir_int, "humboldt_pdf_check.csv"))

# ---- 5. Report -------------------------------------------------------------------------------------------------
cat("\n=== PDF status of the rows to check ===\n")
print(check |> distinct(humboldt_row, pdf_status) |> count(pdf_status))
cat("\n=== Comparison by field (rows with extracted text) ===\n")
print(check |> filter(pdf_status == "text_extracted") |> count(field, comparison) |>
        pivot_wider(names_from = comparison, values_from = n, values_fill = 0))

# extra files in the folder: which Humboldt rows share their issue date or oficio number?
cat("\n=== Files in the folder named by no row: possible Humboldt rows (same issue date or oficio) ===\n")
extra_vals <- extracted |> filter(file %in% extra_in_folder$file, field %in% c("issue_date", "oficio")) |>
  select(file, field, value) |> pivot_wider(names_from = field, values_from = value)
print(extra_vals, n = Inf, width = Inf)

# 10_ocr_humboldt_pdfs.R ----------------------------------------------------------------
# Stage 4 (revised), Stage B, last step: OCR the image-only concepto PDFs where Humboldt's table
# lacks an important value (here: the date the request was received) and a PDF exists.
# Approved by the user on 14/12/2026 for 4 rows: 9, 35, 146, 182.
# Steps: render each page to an image (pdftools, 300 dpi) -> read it with tesseract (Spanish)
# -> run the same extraction functions as script 09 -> replace those rows in humboldt_pdf_check.csv
# (marked read_from = "ocr"). OCR text can contain misread digits, so every OCR value
# keeps its passage and should be confirmed by eye before it is used.
#
# Run after script 09:  Rscript scripts/10_ocr_humboldt_pdfs.R
# Needs: tesseract (R package) and data/raw/tessdata/spa.traineddata
#        (tesseract::tesseract_download("spa", datapath = "data/raw/tessdata"))
# Outputs: data/intermediate/humboldt_pdf_ocr_text.rds, humboldt_pdf_ocr_check.csv,
#          and updated rows in humboldt_pdf_check.csv

source("scripts/helpers.R")
library(pdftools)
library(tesseract)
source("scripts/helpers_humboldt_pdf.R")

PDF_DIR  <- file.path(dir_raw, "humboldt", "Conceptos - shared by Humboldt on Dec 7 2026")
OCR_ROWS <- c(9, 35, 146, 182)

check <- read_csv(file.path(dir_int, "humboldt_pdf_check.csv"), show_col_types = FALSE,
                  col_types = cols(.default = col_character(), humboldt_row = col_integer(),
                                   text_alpha_share = col_double()))
targets <- check |> filter(humboldt_row %in% OCR_ROWS) |> distinct(humboldt_row, pdf_file)
stopifnot(nrow(targets) == length(OCR_ROWS))

engine <- tesseract("spa", datapath = "data/raw/tessdata")

# OCR one PDF: render pages to PNG in a temporary folder, read each page, join the text
ocr_pdf <- function(file) {
  tmp <- tempfile("ocr_"); dir.create(tmp)
  imgs <- pdf_convert(file.path(PDF_DIR, file), format = "png", dpi = 300,
                      filenames = file.path(tmp, sprintf("p%03d.png", seq_len(pdf_info(file.path(PDF_DIR, file))$pages))),
                      verbose = FALSE)
  txt <- map_chr(imgs, \(i) ocr(i, engine = engine))
  unlink(tmp, recursive = TRUE)
  paste(txt, collapse = "\n\f\n")
}

# OCR is slow, so the text is cached; delete the .rds to redo it
OCR_RDS <- file.path(dir_int, "humboldt_pdf_ocr_text.rds")
if (file.exists(OCR_RDS)) {
  ocr_tbl <- read_rds(OCR_RDS)
} else {
  ocr_tbl <- targets |> mutate(text = map_chr(pdf_file, \(f) { message("OCR: ", f); ocr_pdf(f) }))
  write_rds(ocr_tbl, OCR_RDS)
}

# same extraction as script 09, marked as OCR
extracted <- ocr_tbl |> mutate(ex = map(text, extract_all)) |> select(humboldt_row, pdf_file, ex) |> unnest(ex) |>
  filter(field != "request_radicado") |>
  mutate(read_from = "ocr (digits may be misread)")

# Values the user read by eye from the PDFs (data/manual/humboldt_pdf_manual_reads.csv) replace the OCR value
manual <- read_csv("data/manual/humboldt_pdf_manual_reads.csv", show_col_types = FALSE,
                   col_types = cols(.default = col_character(), humboldt_row = col_integer()))
extracted <- extracted |>
  left_join(manual |> select(humboldt_row, field, manual_value = pdf_value, manual_source = source),
            by = c("humboldt_row", "field")) |>
  mutate(passage = if_else(!is.na(manual_value), manual_source, passage),
         how = if_else(!is.na(manual_value), "read by the user from the PDF", how),
         read_from = if_else(!is.na(manual_value), "read manually by user", read_from),
         value = coalesce(manual_value, value)) |>
  select(-manual_value, -manual_source)

# Humboldt's values for the four rows, from script 08's table
hum <- read_csv(file.path(dir_int, "humboldt_conceptos.csv"), show_col_types = FALSE,
                col_types = cols(.default = col_character())) |>
  filter(as.integer(excel_row) %in% OCR_ROWS) |>
  transmute(humboldt_row = as.integer(excel_row), issue_date = M_parsed, request_date = L_parsed,
            result, oficio = radicado) |>
  pivot_longer(-humboldt_row, names_to = "field", values_to = "humboldt_value")

swap_dm <- function(x) str_replace(x, "^(\\d{2})/(\\d{2})/(\\d{4})$", "\\2/\\1/\\3")
oficio_agrees <- function(h, p) { p <- str_remove_all(p, "\\D"); h <- str_remove_all(h, "\\D")
  p == h | str_detect(p, paste0("^20\\d{0,2}0*", h, "$")) }

new_rows <- extracted |> left_join(hum, by = c("humboldt_row", "field")) |>
  rename(pdf_value = value) |>
  mutate(humboldt_value = if_else(field == "request_date" & is.na(humboldt_value), NA_character_, humboldt_value),
         comparison = case_when(
           is.na(pdf_value) & is.na(humboldt_value) ~ "both_blank",
           is.na(pdf_value)                          ~ "not_found_in_pdf",
           is.na(humboldt_value)                     ~ "humboldt_blank_pdf_has_value",
           field == "oficio" & oficio_agrees(humboldt_value, pdf_value) ~ "agree",
           field != "oficio" & humboldt_value == pdf_value ~ "agree",
           field == "request_date" & str_detect(coalesce(candidates, ""), fixed(humboldt_value)) ~ "agree",
           field == "request_date" & str_detect(coalesce(candidates, ""), ";") ~ "ambiguous_several_dates_in_pdf",
           TRUE ~ "disagree"),
         note = if_else(str_detect(field, "date") & !is.na(humboldt_value) & !is.na(pdf_value) &
                          humboldt_value != pdf_value & swap_dm(humboldt_value) == pdf_value,
                        "Humboldt date = PDF date with day and month swapped", NA_character_),
         pdf_status = "text_extracted_by_ocr")
write_csv(new_rows, file.path(dir_int, "humboldt_pdf_ocr_check.csv"))

# replace these rows in the main check table (keep the columns of that table)
meta <- check |> filter(humboldt_row %in% OCR_ROWS) |> distinct(humboldt_row, authority, area, runap_code, pdf_file, pdf_file_in_P)
replacement <- new_rows |> select(-pdf_file) |> left_join(meta, by = "humboldt_row") |>
  select(all_of(names(check)))
bind_rows(filter(check, !humboldt_row %in% OCR_ROWS), replacement) |>
  arrange(humboldt_row, field) |> write_csv(file.path(dir_int, "humboldt_pdf_check.csv"))

cat("\nOCR text length (characters) per file:\n")
print(ocr_tbl |> transmute(humboldt_row, pdf_file = str_trunc(pdf_file, 50), chars = nchar(text)))
cat("\nOCR results vs Humboldt's table:\n")
print(new_rows |> transmute(humboldt_row, field, humboldt_value, pdf_value, candidates, comparison, note), n = Inf, width = 200)
cat("\nPassages:\n")
walk(seq_len(nrow(new_rows)), \(i) if (!is.na(new_rows$passage[i]))
  cat("[", new_rows$humboldt_row[i], new_rows$field[i], "]", str_trunc(new_rows$passage[i], 300), "\n"))

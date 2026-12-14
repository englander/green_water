# 12_ocr_suspect_humboldt_pdfs.R ---------------------------------------------------------
# Stage 4 (revised), Stage C follow-up. The user allowed OCR (14/12/2026) for the six PDFs behind
# suspect values in Humboldt's table: rows 59, 114, 169 (receipt after issue / future year),
# 86, 87 (concepto after the declaration act) and 186 (no date in the text layer).
# Same method as script 10: render pages at 300 dpi, read with tesseract (Spanish), run the script-09
# extraction. OCR digits can be misread, so every value keeps its passage and the start of the letter.
# Outputs: data/intermediate/humboldt_pdf_ocr_text2.rds, humboldt_pdf_ocr_check2.csv (UTF-8 with BOM)

source("scripts/helpers.R")
library(pdftools); library(tesseract)
source("scripts/helpers_humboldt_pdf.R")

PDF_DIR  <- file.path(dir_raw, "humboldt", "Conceptos - shared by Humboldt on Dec 7 2026")
OCR_ROWS <- c(59, 114, 169, 86, 87, 186)

chk <- read_csv(file.path(dir_int, "humboldt_pdf_check.csv"), show_col_types = FALSE,
                col_types = cols(.default = col_character()))
targets <- chk |> filter(humboldt_row %in% OCR_ROWS) |> distinct(humboldt_row, pdf_file) |>
  mutate(humboldt_row = as.integer(humboldt_row))
stopifnot(nrow(targets) == length(OCR_ROWS))
engine <- tesseract("spa", datapath = "data/raw/tessdata")

ocr_pdf <- function(file) {
  tmp <- tempfile("ocr_"); dir.create(tmp)
  n <- pdf_info(file.path(PDF_DIR, file))$pages
  imgs <- pdf_convert(file.path(PDF_DIR, file), format = "png", dpi = 300,
                      filenames = file.path(tmp, sprintf("p%03d.png", seq_len(n))), verbose = FALSE)
  txt <- map_chr(imgs, \(i) ocr(i, engine = engine))
  unlink(tmp, recursive = TRUE)
  paste(txt, collapse = "\n\f\n")
}
RDS <- file.path(dir_int, "humboldt_pdf_ocr_text2.rds")
tbl <- if (file.exists(RDS)) read_rds(RDS) else {
  x <- targets |> mutate(text = map_chr(pdf_file, \(f) { message("OCR: ", f); ocr_pdf(f) }))
  write_rds(x, RDS); x }

res <- tbl |> mutate(ex = map(text, extract_all)) |> select(humboldt_row, pdf_file, ex) |> unnest(ex) |>
  filter(field != "request_radicado") |> mutate(read_from = "ocr (digits may be misread)")
write_excel_csv(res, file.path(dir_int, "humboldt_pdf_ocr_check2.csv"), na = "")

h <- read_csv(file.path(dir_int, "humboldt_conceptos.csv"), show_col_types = FALSE, col_types = cols(.default = col_character()))
cat("\nOCR chars:\n"); print(tbl |> transmute(humboldt_row, pdf_file = str_trunc(pdf_file, 45), chars = nchar(text)))
for (r in OCR_ROWS) {
  x <- h |> filter(excel_row == as.character(r))
  cat("\n=====", r, x$area_name_runap, "| H: rec", x$L_parsed, "issued", x$M_parsed, "oficio", x$radicado, "result", x$result, "\n")
  print(res |> filter(humboldt_row == r) |> transmute(field, value, how, candidates), width = 160)
  t <- str_squish(tbl$text[tbl$humboldt_row == r])
  cat("START:", str_sub(t, 1, 450), "\n")
  stamp <- str_extract_all(t, "(?i)F\\.?\\s*RE\\w{2,5}\\W{0,3}[^A-Za-z]{0,20}")[[1]]
  cat("STAMPS:", paste(stamp, collapse = " | "), "\n")
}

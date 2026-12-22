# 17v_stage4f_ocr.R -----------------------------------------------------------------------------------
# Stage 4F, extra step (22/12/2026): OCR of the PDFs listed in data/intermediate/stage4f_needs_ocr.csv (scanned PDFs without a
# text layer). Reproducible from an R script (pdftoppm renders each page, the tesseract R package reads it with the Spanish model).
# - Each page is rendered and read in a separate R process with a time limit (pdftools has hung on graphic-heavy PNN PDFs);
#   page text is cached in data/raw/stage4f/_ocr_cache/{file stem}/page_NNNN.txt, so the script can be stopped and rerun.
# - The OCR text goes to the .txt next to the PDF (same place 17b writes the text layer), pages separated by a form feed.
# - data/intermediate/stage4f_downloads.csv: n_chars and note ("OCR done (tesseract spa)") are updated; the needs_ocr list is
#   rewritten with the PDFs still unread. A page that fails (timeout) is left empty and counted in the note.
# Needs: tesseract, pdftools, callr; data/raw/tessdata/spa.traineddata.
# Run from the project root:  Rscript scripts/17v_stage4f_ocr.R   (slow: minutes per 10 pages)
source("scripts/helpers.R")
library(callr)

DPI <- 200; PAGE_LIMIT <- 90   # seconds per page
lg_all <- read_csv(file.path(dir_int, "stage4f_downloads.csv"), show_col_types = FALSE, col_types = cols(.default = col_character()), na = character())
ocr_list <- lg_all |> filter(note == "no text layer: needs OCR", nzchar(saved_file), file.exists(saved_file)) |>
  select(authority_acronym, original_url, saved_file)   # the list is rebuilt from the downloads log (the csv can be stale)
stopifnot(nrow(ocr_list) > 0)

# Files that are not PDFs (no "%PDF" header; e.g. the 28- and 33-byte error messages that cvs.gov.co /download/ links return when
# the category id is wrong) are marked as failed in the downloads log, deleted, and dropped from the OCR list.
is_pdf <- \(f) identical(readBin(f, "raw", 4L), charToRaw("%PDF"))
bad <- !map_lgl(ocr_list$saved_file, is_pdf)
if (any(bad)) {
  lg0 <- read_csv(file.path(dir_int, "stage4f_downloads.csv"), show_col_types = FALSE, col_types = cols(.default = col_character()), na = character())
  j <- which(lg0$saved_file %in% ocr_list$saved_file[bad])
  lg0$note[j] <- "failed: the file is not a PDF (an error message or the HTML page of the site, e.g. a wrong download link); file deleted; not OCR-able"
  for (f in c(lg0$saved_file[j], lg0$text_file[j])) if (nzchar(f) && file.exists(f)) unlink(f)
  lg0$saved_file[j] <- ""; lg0$text_file[j] <- ""; lg0$n_chars[j] <- ""
  write_excel_csv(lg0, file.path(dir_int, "stage4f_downloads.csv"), na = "")
  cat("Not PDFs, marked as failed:", sum(bad), "\n")
  ocr_list <- ocr_list[!bad, ]
}
stopifnot(nrow(ocr_list) > 0)

n_pages <- \(f) callr::r(\(f) pdftools::pdf_length(f), args = list(f), timeout = 300)
# Rendering: pdftools::pdf_convert / pdf_render_page hang (timeout) on the PNN PDFs, while the poppler command-line tool pdftoppm
# (installed with MiKTeX) renders the same page in about 2 s, so pdftoppm renders and the tesseract R package reads.
PDFTOPPM <- Sys.which("pdftoppm")
if (!nzchar(PDFTOPPM)) PDFTOPPM <- Sys.glob("C:/Users/*/AppData/Local/Programs/MiKTeX/miktex/bin/x64/pdftoppm.exe")[1]
stopifnot(!is.na(PDFTOPPM), nzchar(PDFTOPPM))
ocr_page <- \(f, p, dpi) callr::r(\(f, p, dpi, exe) {
  stem <- tempfile("pg_")
  on.exit(unlink(Sys.glob(paste0(stem, "*"))))
  system2(exe, c("-f", p, "-l", p, "-r", dpi, "-png", shQuote(f), shQuote(stem)), stdout = FALSE, stderr = FALSE)
  img <- Sys.glob(paste0(stem, "*.png"))
  stopifnot(length(img) == 1)
  tesseract::ocr(img, engine = tesseract::tesseract("spa", datapath = "data/raw/tessdata"))
}, args = list(f, p, dpi, PDFTOPPM), timeout = PAGE_LIMIT)

results <- list()
for (i in seq_len(nrow(ocr_list))) {
  f <- ocr_list$saved_file[i]
  stem <- tools::file_path_sans_ext(basename(f))
  cdir <- file.path(dir_raw, "stage4f", "_ocr_cache", stem); dir.create(cdir, recursive = TRUE, showWarnings = FALSE)
  np <- tryCatch(n_pages(f), error = \(e) NA_integer_)
  cat(ocr_list$authority_acronym[i], basename(f), "pages:", np, "\n")
  if (is.na(np)) { results[[i]] <- tibble(saved_file = f, pages = NA, failed = NA, chars = 0L); next }
  failed <- 0L
  for (p in seq_len(np)) {
    pf <- file.path(cdir, sprintf("page_%04d.txt", p))
    if (file.exists(pf)) next
    txt <- tryCatch(ocr_page(f, p, DPI), error = \(e) NA_character_)
    if (is.na(txt)) { failed <- failed + 1L; txt <- "" ; cat("  page", p, "failed\n") } else writeLines(txt, pf, useBytes = TRUE)
    if (p %% 10 == 0) cat("  page", p, "of", np, "\n")
  }
  pages_txt <- map_chr(seq_len(np), \(p) { pf <- file.path(cdir, sprintf("page_%04d.txt", p)); if (file.exists(pf)) paste(readLines(pf, warn = FALSE, encoding = "UTF-8"), collapse = "\n") else "" })
  writeLines(paste(pages_txt, collapse = "\n\f\n"), paste0(f, ".txt"), useBytes = TRUE)
  results[[i]] <- tibble(saved_file = f, pages = np, failed = failed, chars = sum(nchar(str_squish(pages_txt))))
}
res <- list_rbind(results)
print(res)

lg_path <- file.path(dir_int, "stage4f_downloads.csv")
lg <- read_csv(lg_path, show_col_types = FALSE, col_types = cols(.default = col_character()), na = character())
for (k in seq_len(nrow(res))) {
  j <- which(lg$saved_file == res$saved_file[k])
  if (length(j) != 1) next
  if (!is.na(res$pages[k]) && res$chars[k] > 200) {
    lg$n_chars[j] <- as.character(res$chars[k])
    lg$note[j] <- paste0("OCR done (tesseract spa, ", DPI, " dpi, ", res$pages[k], " pages", if (res$failed[k] > 0) paste0(", ", res$failed[k], " failed") else "", ")")
  }
}
write_excel_csv(lg, lg_path, na = "")
still <- lg |> filter(note == "no text layer: needs OCR") |> select(authority_acronym, original_url, saved_file)
write_excel_csv(still, file.path(dir_int, "stage4f_needs_ocr.csv"), na = "")
cat(nrow(still), "PDFs still without text\n")

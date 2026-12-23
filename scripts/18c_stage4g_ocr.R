# 18c_stage4g_ocr.R -----------------------------------------------------------------------------------------
# Stage 4G. OCR of the scanned PDFs saved by 18b (data/raw/stage4g/docs), i.e. the rows of
# data/intermediate/stage4g_downloads.csv whose note says "little or no text". Same method as 17v
# (Stage 4F): pdftoppm renders each page, the tesseract R package reads it with the Spanish model.
# - Each page is read in a separate R process with a time limit; page text is cached in
#   data/raw/stage4g/_ocr_cache/{file stem}/page_NNNN.txt, so the script can be stopped and rerun.
# - The OCR text goes to the .txt next to the PDF; pages are separated by a form feed.
# - Res. 1814 de 2015 has 2,631 pages (the resolution text followed by cartographic annexes): only the
#   first MAX_PAGES pages are read (the polygon list is in the articles).
# - The downloads log gets n_chars and the note "OCR done (tesseract spa), N pages".
# - A file that is not a PDF (no "%PDF" header) is marked as failed in the log.
# Run from the project root:  Rscript scripts/18c_stage4g_ocr.R   (slow: about 3 s per page)

source("scripts/helpers.R")
library(callr)

DPI <- 200; PAGE_LIMIT <- 90; MAX_PAGES <- 60
lg_path <- file.path(dir_int, "stage4g_downloads.csv")
lg <- read_csv(lg_path, show_col_types = FALSE, col_types = cols(.default = col_character()), na = character())
todo <- lg |> filter(str_detect(note, "little or no text"), nzchar(saved_file), file.exists(saved_file))
cat(nrow(todo), "files to OCR\n")
# Optional worker arguments (start step): `Rscript scripts/18c_stage4g_ocr.R 2 4` reads files 2, 6, 10, ... so that several
# processes can share the work (the page cache makes overlaps harmless). A worker does not touch the downloads log;
# a final run without arguments (fast: every page is cached) writes the text files and updates the log.
args <- as.integer(commandArgs(TRUE)); worker <- length(args) == 2
if (worker) todo <- todo[seq(args[1], max(nrow(todo), args[1]), by = args[2])[seq(args[1], max(nrow(todo), args[1]), by = args[2]) <= nrow(todo)], ]

is_pdf <- \(f) identical(readBin(f, "raw", 4L), charToRaw("%PDF"))
bad <- !map_lgl(todo$saved_file, is_pdf)
if (any(bad)) {
  j <- which(lg$saved_file %in% todo$saved_file[bad])
  lg$note[j] <- "failed: the file is not a PDF (HTML page); not OCR-able"
  write_excel_csv(lg, lg_path, na = "")
  todo <- todo[!bad, ]
}

PDFTOPPM <- Sys.which("pdftoppm")
if (!nzchar(PDFTOPPM)) PDFTOPPM <- Sys.glob("C:/Users/*/AppData/Local/Programs/MiKTeX/miktex/bin/x64/pdftoppm.exe")[1]
stopifnot(!is.na(PDFTOPPM), nzchar(PDFTOPPM))
n_pages <- \(f) callr::r(\(f) pdftools::pdf_length(f), args = list(f), timeout = 300)
# One pdftoppm call renders all the pages still to read (a call per page re-parses the whole PDF: ~30 s per page for the
# 2,631-page Res. 1814); the tesseract R package then reads each image in a separate R process with a time limit.
render_pages <- \(f, first, last, dpi, outdir) system2(PDFTOPPM, c("-f", first, "-l", last, "-r", dpi, "-png", shQuote(f), shQuote(file.path(outdir, "pg"))), stdout = FALSE, stderr = FALSE)
ocr_img <- \(img) callr::r(\(img) tesseract::ocr(img, engine = tesseract::tesseract("spa", datapath = "data/raw/tessdata")), args = list(img), timeout = PAGE_LIMIT)

results <- list()
for (i in seq_len(nrow(todo))) {
  f <- todo$saved_file[i]
  cdir <- file.path(dir_raw, "stage4g", "_ocr_cache", slugify(paste(todo$id[i]), 80)); dir.create(cdir, recursive = TRUE, showWarnings = FALSE)
  np_all <- tryCatch(n_pages(f), error = \(e) NA_integer_)
  np <- min(np_all, MAX_PAGES)
  cat(todo$id[i], "pages:", np_all, if (isTRUE(np < np_all)) paste("(reading the first", np, ")"), "\n")
  if (is.na(np_all)) { results[[i]] <- tibble(saved_file = f, pages = NA, failed = NA, chars = 0L); next }
  failed <- 0L
  todo_p <- Filter(\(p) !file.exists(file.path(cdir, sprintf("page_%04d.txt", p))), seq_len(np))
  if (length(todo_p)) {
    tmpd <- tempfile("render_"); dir.create(tmpd)
    render_pages(f, min(todo_p), max(todo_p), DPI, tmpd)
    imgs <- list.files(tmpd, pattern = "\\.png$", full.names = TRUE)
    for (p in todo_p) {
      img <- imgs[as.integer(str_extract(basename(imgs), "\\d+(?=\\.png$)")) == p]
      txt <- if (length(img) == 1) tryCatch(ocr_img(img), error = \(e) NA_character_) else NA_character_
      if (is.na(txt)) { failed <- failed + 1L; cat("  page", p, "failed\n") } else writeLines(txt, file.path(cdir, sprintf("page_%04d.txt", p)), useBytes = TRUE)
    }
    unlink(tmpd, recursive = TRUE)
  }
  pages_txt <- map_chr(seq_len(np), \(p) { pf <- file.path(cdir, sprintf("page_%04d.txt", p)); if (file.exists(pf)) paste(readLines(pf, warn = FALSE, encoding = "UTF-8"), collapse = "\n") else "" })
  writeLines(paste(pages_txt, collapse = "\n\f\n"), paste0(f, ".txt"), useBytes = TRUE)
  results[[i]] <- tibble(saved_file = f, pages = np, pages_total = np_all, failed = failed, chars = sum(nchar(str_squish(pages_txt))))
}
res <- list_rbind(results); print(res)
if (worker) quit(save = "no")

lg <- read_csv(lg_path, show_col_types = FALSE, col_types = cols(.default = col_character()), na = character())
for (k in seq_len(nrow(res))) {
  j <- which(lg$saved_file == res$saved_file[k]); if (length(j) != 1) next
  if (!is.na(res$pages[k]) && res$chars[k] > 200) {
    lg$n_chars[j] <- as.character(res$chars[k])
    lg$note[j] <- paste0("OCR done (tesseract spa), ", res$pages[k], if (res$pages[k] < res$pages_total[k]) paste0(" of ", res$pages_total[k]), " pages", if (res$failed[k] > 0) paste0("; ", res$failed[k], " pages failed") else "")
  }
}
write_excel_csv(lg, lg_path, na = "")

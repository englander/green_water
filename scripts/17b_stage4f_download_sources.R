# 17b_stage4f_download_sources.R -----------------------------------------------------------
# Stage 4F. Download a saved copy of every page / PDF listed in data/intermediate/stage4f_urls.csv
# (columns: authority_acronym, url, why) and extract its text, so candidates can be checked later.
#
# - httr2, descriptive User-Agent, about 1 request per second.
# - Copies go to data/raw/stage4f/{acronym}/ ; the file name is host + path slug + short URL hash,
#   so each file can be traced to its URL. A text copy (.txt) is written next to every file.
# - PDFs: text from pdftools. A PDF with no text layer is listed in data/intermediate/stage4f_needs_ocr.csv.
# - Every attempt (also failures) is logged in data/intermediate/stage4f_downloads.csv:
#   original URL, final URL after redirects, file, HTTP status, access date. Failures never stop the run,
#   and no attempt is made to get around access restrictions.
# - Already-downloaded URLs (present in the log with status 200) are skipped, so the script can be rerun.
#
# Run from the project root:  Rscript scripts/17b_stage4f_download_sources.R

source("scripts/helpers.R")
library(httr2)
library(pdftools)
library(rvest)

urls_path <- file.path(dir_int, "stage4f_urls.csv")
log_path  <- file.path(dir_int, "stage4f_downloads.csv")
ocr_path  <- file.path(dir_int, "stage4f_needs_ocr.csv")

urls <- read_csv(urls_path, show_col_types = FALSE, col_types = cols(.default = col_character())) |> distinct(url, .keep_all = TRUE)
old_log <- if (file.exists(log_path)) read_csv(log_path, show_col_types = FALSE, col_types = cols(.default = col_character())) else NULL
done <- if (is.null(old_log)) character() else old_log |> filter(http_status == "200") |> pull(original_url)
todo <- filter(urls, !url %in% done)
cat(nrow(todo), "URLs to download,", nrow(urls) - nrow(todo), "already done\n")

# File name that can be traced to the URL: host + path slug + 8-character hash of the full URL
file_stem <- function(url) {
  parts <- httr2::url_parse(url)
  paste0(slugify(paste(parts$hostname, parts$path), 70), "_", substr(rlang::hash(url), 1, 8))
}

# Plain text of an HTML file: drop scripts/styles, keep visible text
html_to_text <- function(path) {
  doc <- tryCatch(read_html(path), error = \(e) read_html(path, encoding = "latin1"))   # some Colombian sites serve latin1
  xml2::xml_remove(html_elements(doc, "script, style, noscript"))
  html_text2(doc)
}

fetch_one <- function(authority_acronym, url, why) {
  dir <- file.path(dir_raw, "stage4f", slugify(authority_acronym))
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  wait <- 1 - (as.numeric(Sys.time()) - .request_clock$last)
  if (wait > 0) Sys.sleep(wait)
  stem <- file_stem(url)
  tmp <- file.path(dir, paste0(stem, ".download"))
  out <- tibble(authority_acronym, original_url = url, final_url = NA_character_, saved_file = NA_character_,
                text_file = NA_character_, http_status = NA_character_, content_type = NA_character_,
                accessed = fmt_date(Sys.Date()), n_chars = NA_character_, note = NA_character_)
  resp <- tryCatch(
    request(url) |> req_user_agent(USER_AGENT) |> req_timeout(60) |> req_retry(max_tries = 2) |>
      req_error(is_error = \(r) FALSE) |> req_perform(path = tmp),
    error = \(e) { out$note <<- conditionMessage(e); NULL })
  .request_clock$last <- as.numeric(Sys.time())
  if (is.null(resp)) return(out)
  out$http_status  <- as.character(resp_status(resp))
  out$final_url    <- resp$url
  out$content_type <- resp_content_type(resp) %||% NA_character_
  if (resp_status(resp) != 200) { out$note <- "HTTP error; not saved"; unlink(tmp); return(out) }

  is_pdf <- grepl("pdf", out$content_type %||% "", ignore.case = TRUE) || grepl("\\.pdf($|\\?)", url, ignore.case = TRUE)
  is_docx <- grepl("wordprocessingml", out$content_type %||% "", ignore.case = TRUE) || grepl("\\.docx($|\\?)", url, ignore.case = TRUE)
  ext <- if (is_pdf) ".pdf" else if (is_docx) ".docx" else ".html"
  saved <- file.path(dir, paste0(stem, ext))
  file.rename(tmp, saved)
  # PDF text is read in a separate R process with a 150 s limit (a few graphic-heavy PDFs hang pdftools)
  pdf_txt <- \(f) callr::r(\(f) paste(pdftools::pdf_text(f), collapse = "\n\f\n"), args = list(f), timeout = 150)
  # .docx = zip file: the text is the paragraphs (w:p) of word/document.xml, read with xml2 (no extra package)
  docx_txt <- \(f) { d <- tempfile(); on.exit(unlink(d, recursive = TRUE)); utils::unzip(f, files = "word/document.xml", exdir = d)
    doc <- xml2::read_xml(file.path(d, "word", "document.xml")); ns <- xml2::xml_ns(doc)
    paste(vapply(xml2::xml_find_all(doc, "//w:p", ns), xml2::xml_text, ""), collapse = "\n") }
  text <- tryCatch(if (is_pdf) pdf_txt(saved) else if (is_docx) docx_txt(saved) else html_to_text(saved),
                   error = \(e) { out$note <<- paste("text extraction failed:", conditionMessage(e)); "" })
  txt_file <- paste0(saved, ".txt")
  writeLines(text, txt_file, useBytes = TRUE)
  out$saved_file <- saved; out$text_file <- txt_file; out$n_chars <- as.character(nchar(str_squish(text)))
  if (is_pdf && nchar(str_squish(text)) < 200) out$note <- "no text layer: needs OCR"
  out
}

new_log <- pmap(todo |> select(authority_acronym, url, why), fetch_one) |> list_rbind()
if (nrow(new_log)) {
  # Replace earlier failed attempts for the same URL; keep the rest of the log
  log_all <- bind_rows(filter(old_log %||% tibble(original_url = character()),!original_url %in% new_log$original_url), new_log)
  write_excel_csv(log_all, log_path, na = "")
  needs_ocr <- filter(log_all, note == "no text layer: needs OCR") |> select(authority_acronym, original_url, saved_file)
  write_excel_csv(needs_ocr, ocr_path, na = "")
  print(new_log |> select(authority_acronym, http_status, n_chars, note, original_url), n = Inf, width = 200)
}

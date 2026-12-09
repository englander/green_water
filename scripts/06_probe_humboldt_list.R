# 06_probe_humboldt_list.R ----------------------------------------------------------------
# Stage 3, step 1: look at the Humboldt list of conceptos previos BEFORE scraping it.
# Downloads ONE page (the list) and THREE sample PDFs, then prints how the page is built
# (is it grouped by CAR? where are the PDF links?) and whether the PDFs have a text layer,
# so that script 07 can be written against the real structure instead of a guess.
# Nothing is written to the workbook.
#
#   List page: http://biblioteca.humboldt.org.co/es/boletines-y-comunicados/item/665-conceptos-ap
#
# robots.txt of the site is downloaded and printed too, so you can see what the site asks of
# automated visitors. Requests are rate-limited and cached (helpers.R) with our User-Agent.
#
# Needs the package pdftools (install it, then renv::snapshot()):
#   Rscript -e "install.packages('pdftools')"
#
# Run from the project root:  Rscript scripts/06_probe_humboldt_list.R
# Outputs: data/raw/humboldt/robots.txt, conceptos_ap.html, pdfs/probe_*.pdf

source("scripts/helpers.R")
library(rvest)

LIST_URL <- "http://biblioteca.humboldt.org.co/es/boletines-y-comunicados/item/665-conceptos-ap"
hum_dir  <- file.path(dir_raw, "humboldt")
dir.create(file.path(hum_dir, "pdfs"), recursive = TRUE, showWarnings = FALSE)

# ---- 1. robots.txt -------------------------------------------------------------------------------
cat("=== robots.txt ===\n")
robots_url <- "http://biblioteca.humboldt.org.co/robots.txt"
tryCatch({
  cached_download(robots_url, file.path(hum_dir, "robots.txt"))
  cat(readLines(file.path(hum_dir, "robots.txt"), warn = FALSE, encoding = "UTF-8"), sep = "\n")
}, error = \(e) cat("Could not download robots.txt:", conditionMessage(e), "\n"))

# ---- 2. The list page ----------------------------------------------------------------------------
cat("\n=== List page ===\n")
page_file <- file.path(hum_dir, "conceptos_ap.html")
cached_download(LIST_URL, page_file)
doc <- read_html(page_file)
cat("HTML bytes:", file.size(page_file), "| title:", html_element(doc, "title") |> html_text2(), "\n")

cat("\nHeadings on the page (tag, text):\n")
heads <- doc |> html_elements("h1, h2, h3, h4, h5") |>
  (\(n) tibble(tag = html_name(n), text = str_squish(html_text2(n))))()
print(heads, n = 80)

links <- tibble(
  node = html_elements(doc, "a"),
  href = html_attr(node, "href"),
  text = str_squish(html_text2(node))
) |> filter(!is.na(href)) |> mutate(url = xml2::url_absolute(href, LIST_URL))
cat("\nLinks on the page:", nrow(links), "\n")
cat("  ending in .pdf:", sum(str_detect(links$href, regex("\\.pdf($|\\?)", ignore_case = TRUE))), "\n")
cat("  containing 'download' / 'attachment' / 'files':",
    sum(str_detect(links$href, regex("download|attachment|/files?/|/media/", ignore_case = TRUE))), "\n")
cat("  tables on the page:", length(html_elements(doc, "table")),
    "| list items:", length(html_elements(doc, "li")), "\n")
cat("  pagination-like links:", sum(str_detect(links$href, regex("page=|start=|limit=|/p[0-9]+", ignore_case = TRUE))), "\n")

is_doc <- str_detect(links$href, regex("\\.pdf|download|attachment|/files?/|/media/", ignore_case = TRUE))
pdf_links <- links[is_doc, ]
cat("\nDocument-like links (first 25): href | link text | enclosing heading | parent tag/class\n")
if (nrow(pdf_links)) {
  info <- pdf_links |> head(25) |> mutate(
    heading = map_chr(node, \(n) xml_find_first(n, "preceding::*[self::h1 or self::h2 or self::h3 or self::h4 or self::h5][1]") |>
                        html_text2() |> str_squish() |> (\(x) ifelse(is.na(x), "", x))()),
    parent  = map_chr(node, \(n) { p <- xml2::xml_parent(n); paste0(xml2::xml_name(p), ".", xml2::xml_attr(p, "class") %|% "") })
  )
  for (i in seq_len(nrow(info))) {
    cat(sprintf("%2d. %s\n    text: %s\n    heading: %s | parent: %s\n", i, info$url[i],
                str_sub(info$text[i], 1, 90), str_sub(info$heading[i], 1, 60), info$parent[i]))
  }
}

cat("\nAll other links whose text looks like a CAR / institution name (first 20):\n")
print(links |> filter(!is_doc, str_detect(text, regex("corpor|CAR|C\\.A\\.R|autoridad|c[oó]rdoba|valle", ignore_case = TRUE))) |>
        select(text, url) |> head(20), width = Inf)

# ---- 3. Three sample PDFs: is there a text layer? ----------------------------------------------------
cat("\n=== Sample PDFs ===\n")
if (!requireNamespace("pdftools", quietly = TRUE)) {
  cat("Package pdftools is not installed: install it and run this script again.\n")
} else if (nrow(pdf_links) == 0) {
  cat("No document-like links found: see the page structure above.\n")
} else {
  picks <- unique(round(seq(1, nrow(pdf_links), length.out = min(3, nrow(pdf_links)))))
  for (k in picks) {
    url  <- pdf_links$url[k]
    dest <- file.path(hum_dir, "pdfs", sprintf("probe_%02d.pdf", k))
    tryCatch({
      cached_download(url, dest)
      pages <- pdftools::pdf_text(dest)
      txt   <- paste(pages, collapse = "\n")
      cat(sprintf("\n--- link %d: %s\n    pages: %d | characters of text: %d | file bytes: %d\n",
                  k, url, length(pages), nchar(str_squish(txt)), file.size(dest)))
      cat(str_sub(txt, 1, 1800), "\n")
    }, error = \(e) cat("  could not read", url, ":", conditionMessage(e), "\n"))
  }
}
cat("\nDone. Files are in", hum_dir, "\n")

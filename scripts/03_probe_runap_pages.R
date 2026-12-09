# 03_probe_runap_pages.R ------------------------------------------------------------
# Stage 2, step 1: test 3 RUNAP area pages BEFORE scraping all of them.
# Question: is the timeline of administrative acts in the static HTML, or does the page
# load it with JavaScript? Three approaches are tried, cheapest first:
#   A. static HTML  (httr2 + rvest)            -> is there any act text in the raw HTML?
#   B. JS bundles   (read the scripts the page loads) -> do they name an API endpoint?
#   C. real browser (chromote) -> render the page and record every XHR/fetch request it
#      makes, so the underlying API call can be found and called directly.
# Nothing is filled in the workbook here. The output tells us which approach script 04 uses.
#
# Test pages (all in the Stage 1 output): 6 (PNN, old), 484 (regional PNR), 3478 (new, 2026).
# Requires Google Chrome (or Chromium) for step C; if chromote cannot find it, set the
# environment variable CHROMOTE_CHROME to its executable and run again.
#
# Run from the project root:  Rscript scripts/03_probe_runap_pages.R > logs/s03.log 2>&1
# Outputs: data/raw/runap_pages/{id}.html           raw static HTML (cache)
#          data/raw/runap_probe/{id}_rendered.html  page after JavaScript ran
#          data/raw/runap_probe/{id}_xhr_*.txt      body of each XHR/fetch response
#          data/intermediate/runap_probe_requests.csv  all requests the browser made

source("scripts/helpers.R")
library(rvest)

TEST_IDS  <- c(6, 484, 3478)
BASE_URL  <- "https://runap.parquesnacionales.gov.co/area-protegida/"
pages_dir <- file.path(dir_raw, "runap_pages")
probe_dir <- file.path(dir_raw, "runap_probe")
walk(c(pages_dir, probe_dir), dir.create, recursive = TRUE, showWarnings = FALSE)

# Words that appear in an act entry: if none is in the HTML, the timeline is not there
ACT_WORDS <- "Resoluci[oó]n|Acuerdo|Decreto|Ley [0-9]|Ordenanza"

# ---- A. Static HTML ------------------------------------------------------------------
cat("=== A. Static HTML ===\n")
static <- map(TEST_IDS, \(id) {
  url  <- paste0(BASE_URL, id)
  dest <- file.path(pages_dir, paste0(id, ".html"))
  cached_download(url, dest)                               # rate-limited, cached, logged
  doc  <- read_html(dest)
  txt  <- doc |> html_element("body") |> html_text2()
  tibble(
    id = id, bytes = file.size(dest),
    body_chars = nchar(txt), n_script_tags = length(html_elements(doc, "script")),
    act_words_in_html = str_count(paste(readLines(dest, warn = FALSE, encoding = "UTF-8"), collapse = " "),
                                  ACT_WORDS),
    title = html_element(doc, "title") |> html_text2()
  )
}) |> list_rbind()
print(static, width = Inf)

# ---- B. JavaScript bundles: look for API endpoints --------------------------------------
cat("\n=== B. Script files referenced by the page, and URLs found inside them ===\n")
doc1    <- read_html(file.path(pages_dir, paste0(TEST_IDS[1], ".html")))
scripts <- doc1 |> html_elements("script") |> html_attr("src") |> na.omit() |> unique()
print(scripts)

js_urls <- map(scripts, \(src) {
  full <- xml2::url_absolute(src, paste0(BASE_URL, TEST_IDS[1]))
  if (!str_detect(full, "runap\\.parquesnacionales\\.gov\\.co")) return(character())   # own scripts only
  dest <- file.path(dir_raw, "runap_js", slugify(basename(full), 80))
  tryCatch({
    cached_download(full, dest)
    js <- paste(readLines(dest, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    str_extract_all(js, "https?://[^\"'`\\s)]+|[\"'`]/api/[^\"'`\\s]+")[[1]]
  }, error = \(e) { cat("  could not read", full, ":", conditionMessage(e), "\n"); character() })
}) |> unlist() |> unique()
# keep URLs that look like data services; drop obvious libraries/CDNs
cand <- str_subset(js_urls, regex("api|rest|arcgis|runap|geoserver|services", ignore_case = TRUE))
cand <- cand[!str_detect(cand, "w3\\.org|github\\.com|reactjs|npmjs|mozilla|googleapis\\.com/(css|fonts)")]
cat("Candidate data URLs found in the scripts (", length(cand), "):\n", sep = "")
print(head(cand, 40))

# ---- C. Real browser: record the requests the page makes -----------------------------------
cat("\n=== C. Browser (chromote) ===\n")
probe_browser <- function(id) {
  b <- chromote::ChromoteSession$new()
  on.exit(b$close(), add = TRUE)
  seen <- list()
  b$Network$enable()
  b$Network$responseReceived(callback_ = function(ev) {
    seen[[length(seen) + 1]] <<- list(
      request_id = ev$requestId, type = ev$type, status = ev$response$status,
      mime = ev$response$mimeType, url = ev$response$url)
  })
  b$Page$navigate(paste0(BASE_URL, id))
  b$Page$loadEventFired()
  Sys.sleep(8)                                             # let the JavaScript finish loading data

  rendered <- b$Runtime$evaluate("document.documentElement.outerHTML")$result$value
  inner    <- b$Runtime$evaluate("document.body.innerText")$result$value
  writeLines(rendered, file.path(probe_dir, paste0(id, "_rendered.html")), useBytes = TRUE)

  reqs <- map(seen, \(s) tibble(!!!map(s, \(v) if (is.null(v)) NA else v))) |> list_rbind()
  # save the body of every XHR/fetch response: the timeline data should be in one of them
  if (nrow(reqs)) {
    for (k in which(reqs$type %in% c("XHR", "Fetch"))) {
      body <- tryCatch(b$Network$getResponseBody(requestId = reqs$request_id[k])$body, error = \(e) NA_character_)
      if (!is.na(body)) writeLines(body, file.path(probe_dir, sprintf("%s_xhr_%02d.txt", id, k)), useBytes = TRUE)
    }
  }
  list(id = id, reqs = mutate(reqs, id = id, .before = 1),
       rendered_chars = nchar(inner), act_words = str_count(inner, ACT_WORDS),
       first_text = str_sub(str_squish(inner), 1, 600))
}

browser <- tryCatch(
  map(TEST_IDS, \(id) { r <- probe_browser(id); Sys.sleep(1); r }),
  error = \(e) { cat("Browser step failed:", conditionMessage(e),
                     "\n(Is Chrome installed? Otherwise set CHROMOTE_CHROME.)\n"); NULL })

if (!is.null(browser)) {
  cat("\nRendered page text (after JavaScript):\n")
  print(map(browser, \(r) tibble(id = r$id, rendered_chars = r$rendered_chars, act_words = r$act_words)) |> list_rbind())
  walk(browser, \(r) cat("\n--- first text of page", r$id, "---\n", r$first_text, "\n"))

  all_reqs <- map(browser, "reqs") |> list_rbind()
  write_csv(all_reqs, file.path(dir_int, "runap_probe_requests.csv"))
  cat("\nXHR / fetch requests made by the page (data calls):\n")
  all_reqs |> filter(type %in% c("XHR", "Fetch")) |> distinct(id, status, mime, url) |>
    print(n = Inf, width = Inf)
}

cat("\nDone. Raw material is in", probe_dir, "\n")

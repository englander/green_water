# helpers.R ----------------------------------------------------------------
# Shared settings and helper functions, sourced by every numbered script.
# Run all scripts from the project root (the folder that contains scripts/).

suppressPackageStartupMessages(library(tidyverse))

stopifnot("Run scripts from the project root (the folder containing scripts/)" =
            dir.exists("scripts"))

# Folders ------------------------------------------------------------------
dir_raw <- "data/raw"                 # untouched downloads (cached web requests)
dir_int <- "data/intermediate"        # intermediate CSVs
dir_out <- "output"                   # deliverables
walk(c(dir_raw, dir_int, dir_out), dir.create, recursive = TRUE, showWarnings = FALSE)

# Web requests: descriptive User-Agent, about 1 request per second, disk cache
USER_AGENT <- "GreenWater-PA-research/1.0 (academic data collection on Colombian protected areas; R httr2)"
.request_clock <- new.env()
.request_clock$last <- 0

download_log_path <- file.path(dir_raw, "download_log.csv")

# Download `url` to `dest` unless `dest` already exists (the cache).
# Every real download is appended to data/raw/download_log.csv with its access date.
cached_download <- function(url, dest, min_interval = 1) {
  if (file.exists(dest)) return(invisible(dest))
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)

  wait <- min_interval - (as.numeric(Sys.time()) - .request_clock$last)
  if (wait > 0) Sys.sleep(wait)

  tmp <- paste0(dest, ".part")                 # avoid leaving a half-written cache file
  resp <- httr2::request(url) |>
    httr2::req_user_agent(USER_AGENT) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform(path = tmp)
  file.rename(tmp, dest)
  .request_clock$last <- as.numeric(Sys.time())

  entry <- tibble(url = url, file = dest, status = httr2::resp_status(resp),
                  bytes = file.size(dest), accessed = format(Sys.Date(), "%d/%m/%Y"))
  write_csv(entry, download_log_path, append = file.exists(download_log_path))
  invisible(dest)
}

# Date a URL was downloaded (DD/MM/AAAA), from the download log
access_date <- function(url) {
  read_csv(download_log_path, show_col_types = FALSE) |>
    filter(url == !!url) |>
    slice_tail(n = 1) |>
    pull(accessed)
}

# Dates are written as text, DD/MM/AAAA, as in the template
fmt_date <- function(x) format(x, "%d/%m/%Y")

# Lowercase ASCII file-name-safe version of a name ("Cueva de los Guacharos" -> "cueva_de_los_guacharos")
slugify <- function(x, max_chars = 50) {
  x |>
    stringi::stri_trans_general("Latin-ASCII") |>
    str_to_lower() |>
    str_replace_all("[^a-z0-9]+", "_") |>
    str_remove_all("^_|_$") |>
    str_sub(1, max_chars) |>
    str_remove("_$")
}

# Cols 2-7 of the workbook as it was BEFORE Stage 4G, one line per sheet row. 18e and 18f compare the zones with these
# only: matching a zone against a row or cell that Stage 4G itself added would hide it from the review.
workbook_before_4g <- function() {
  read <- \(f) read_csv(f, col_types = cols(.default = col_character()))
  cells <- read(file.path(dir_int, "stage1_fills.csv"))
  own <- file.path(dir_int, "stage4g_fills.csv")
  if (file.exists(own)) cells <- anti_join(cells, read(own), by = c("row_id", "col"))
  cells |>
    filter(!str_detect(row_id, "^(ZPD|URB)-"), col %in% as.character(2:7)) |>
    select(datos_row, col, value) |>
    pivot_wider(names_from = col, values_from = value) |>
    arrange(as.integer(datos_row))
}

# Issues log: ambiguous or missing source values we left blank (one master CSV).
# Re-running a stage replaces that stage's rows, so the log never duplicates.
issues_path <- file.path(dir_int, "issues_log.csv")

write_issues <- function(issues, stage) {
  old <- if (file.exists(issues_path)) {
    read_csv(issues_path, col_types = cols(.default = col_character()))
  } else {
    tibble(stage = character())
  }
  new <- issues |> mutate(stage = stage, .before = 1) |> mutate(across(everything(), as.character))
  bind_rows(filter(old, .data$stage != !!stage), new) |> write_csv(issues_path)
  invisible(new)
}

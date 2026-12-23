# 20_scan_encoding.R ----------------------------------------------------------------
# Stage 5. Looks for signs of corrupted accents (mojibake) in text. Two modes:
#   Rscript scripts/20_scan_encoding.R pre    # master workbook (all sheets) + every CSV in data/intermediate/ and data/manual/
#   Rscript scripts/20_scan_encoding.R post   # the split files in output/requests/ (and the master again)
# Each hit is listed with file, sheet, row and column, and saved to data/intermediate/encoding_scan_<mode>.csv.
# The script only reports. Fix a hit at the source (the script or CSV that produced the text), rerun
# from that step, and never edit the workbook by hand. Files in data/manual/ are the user's own entries:
# they are listed but never changed without asking.
#
# What counts as a hit:
#   * "Ã" or "Â" (UTF-8 bytes read as Latin-1: "Ã³" for "ó", "Â°" for "°")
#   * "â€" (UTF-8 punctuation read as Windows-1252: "â€œ", "â€™")
#   * U+FFFD, the replacement character (a byte that could not be decoded)
#   * a "?" between two letters outside a URL ("Corporaci?n": an accent lost when the file was written as ANSI)
#   * C1 control characters U+0080-U+009F (left over from a wrong decoding)
source("scripts/helpers.R")
library(openxlsx2)

mode <- commandArgs(trailingOnly = TRUE)[1]
if (is.na(mode)) mode <- "pre"
stopifnot(mode %in% c("pre", "post"))

MASTER <- file.path(dir_out, "Colombia_PA_data_request_prefilled.xlsx")

# Characters are written as \u escapes so this script itself stays ASCII-only
BAD_PATTERN <- paste0(
  "[ÃÂ]|â€|â\u0080|�|[\u0080-\u009f]"
)
QMARK_PATTERN <- "[[:alpha:]]\\?[[:alpha:]]"

# TRUE where a cell shows one of the signs above
is_suspect <- function(x) {
  x <- as.character(x)
  no_url <- str_remove_all(x, "https?://\\S+|www\\.\\S+")   # "?" is normal in a URL query
  str_detect(x, BAD_PATTERN) | str_detect(no_url, QMARK_PATTERN)
}

# One row per suspect text cell of a data frame (file, sheet and position are labels for the report)
hits_in <- function(df, file, sheet, first_row, first_col = 1L) {
  m <- map(df, is_suspect) |> map(\(v) replace(v, is.na(v), FALSE))
  pos <- which(do.call(cbind, m), arr.ind = TRUE)
  if (!nrow(pos)) return(NULL)
  tibble(file = file, sheet = sheet,
         row = pos[, 1] + first_row - 1L,
         column = pos[, 2] + first_col - 1L,
         header = names(df)[pos[, 2]],
         text = map2_chr(pos[, 1], pos[, 2], \(i, j) str_trunc(as.character(df[[j]][i]), 160)))
}

scan_xlsx <- function(path) {
  wb <- wb_load(path)
  map(wb_get_sheet_names(wb), \(s) {
    # col_names = FALSE keeps row 1 as data, so the row numbers are the sheet's own
    df <- wb_to_df(wb, s, col_names = FALSE, skip_empty_rows = FALSE, skip_empty_cols = FALSE, show_hyperlinks = FALSE)
    if (!nrow(df)) return(NULL)
    first_row <- as.integer(rownames(df)[1])
    names(df) <- int2col(seq_along(df))
    hits_in(df, basename(path), s, first_row)       # header = column letter here
  }) |> list_rbind()
}

scan_csv <- function(path) {
  df <- read_csv(path, col_types = cols(.default = col_character()), show_col_types = FALSE, progress = FALSE)
  hits_in(df, path, "(csv)", first_row = 2L)       # row 1 of the file is the header
}

targets_csv <- c(setdiff(list.files(dir_int, pattern = "\\.csv$", full.names = TRUE), list.files(dir_int, pattern = "^encoding_scan_", full.names = TRUE)),
                 list.files("data/manual", pattern = "\\.csv$", full.names = TRUE))
targets_xlsx <- if (mode == "pre") MASTER else c(MASTER, list.files(file.path(dir_out, "requests"), pattern = "\\.xlsx$", full.names = TRUE))
if (mode == "post") targets_csv <- character()

hits <- bind_rows(map(targets_xlsx[file.exists(targets_xlsx)], scan_xlsx),
                  map(targets_csv, scan_csv))
# Hits that are not encoding errors of this project and cannot be fixed at a source we control. They are still
# listed in the output file (column "explained"), but are not counted as open hits.
EXPLAINED <- tribble(
  ~file,                                          ~reason,
  "data/intermediate/humboldt_pdf_check.csv",     "noise of the text layer of a scanned Humboldt letter (OCR of the PDF), not an accent error",
  "data/intermediate/humboldt_pdf_extracted.csv", "noise of the text layer of a scanned Humboldt letter (OCR of the PDF), not an accent error",
  "data/intermediate/runap_acts.csv",             "RUNAP itself returns a literal ? for the quotation marks (see data/raw/runap_acts/752.json)"
)
if (nrow(hits)) hits <- left_join(hits, EXPLAINED, by = "file") |> rename(explained = reason)
out <- file.path(dir_int, paste0("encoding_scan_", mode, ".csv"))
write_excel_csv(hits, out, na = "")

cat("Scanned:", length(targets_xlsx), "workbook(s),", length(targets_csv), "CSV file(s)\n")
open <- if (nrow(hits)) filter(hits, is.na(explained)) else hits
cat("Open hits:", nrow(open), "| explained hits (not encoding errors of ours):", nrow(hits) - nrow(open), "\n")
if (nrow(hits)) {
  print(as_tibble(count(hits, file, sheet, explained)), n = Inf, width = 200)
  print(as_tibble(select(open, -explained)), n = 60, width = 220)
  cat("Full list:", out, "\n")
}

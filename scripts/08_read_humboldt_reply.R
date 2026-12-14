# 08_read_humboldt_reply.R ----------------------------------------------------------------
# Stage 4 (revised), Stage A: read Humboldt's reply (email of 07/12/2026) and check it.
# Nothing is written to the prefilled workbook. This script
#   1. reads the "Solicitud" sheet keeping the RAW cell values (dates arrive as Excel serials,
#      ISO text and slash text, so we do not let a package guess),
#   2. compares columns A-K (and the note in Q) with the table we sent,
#   3. exports the cell comments,
#   4. classifies every row (issued / not reviewed / outside jurisdiction / no copy),
#   5. prints the proposed mapping onto template columns 15-17,
#   6. writes data/intermediate/humboldt_conceptos.csv and humboldt_review.csv.
#
# Run from the project root:  Rscript scripts/08_read_humboldt_reply.R
# Inputs : data/raw/humboldt/Solicitud_Conceptos_U.Rosario_Resp.I.Humboldt - shared by Humboldt on Dec 7 2026.xlsx
#          output/Humboldt_conceptos_request.xlsx   (what we sent)
#          Colombia_PA_data_request_template.xlsx   (Diccionario and Listas sheets)
# Outputs: data/intermediate/humboldt_conceptos.csv, humboldt_review.csv,
#          humboldt_comments.csv, humboldt_changes_vs_sent.csv

source("scripts/helpers.R")
library(openxlsx2)
library(lubridate)

HUM_XLSX   <- file.path(dir_raw, "humboldt",
                        "Solicitud_Conceptos_U.Rosario_Resp.I.Humboldt - shared by Humboldt on Dec 7 2026.xlsx")
SENT_XLSX  <- file.path(dir_out, "Humboldt_conceptos_request.xlsx")
TEMPLATE   <- "Colombia_PA_data_request_template.xlsx"
EMAIL_DATE <- as.Date("2026-12-07")
HEADER_ROW <- 4
COLS       <- LETTERS[1:17]            # A-Q; column R is empty

# ---- 1. Read the raw cells -------------------------------------------------------------------------
# wb_to_df(convert = FALSE) gives text for text cells but formats numeric cells by their
# style (a date serial comes back as "2019-01-25"). So we take text cells from wb_to_df and
# the underlying numbers (serials, radicado numbers) from the sheet's cell table.
read_raw_sheet <- function(path, sheet = "Solicitud") {
  wb <- wb_load(path)
  txt <- wb_to_df(wb, sheet = sheet, convert = FALSE, show_hyperlinks = FALSE, col_names = FALSE,
                  skip_empty_rows = FALSE, skip_empty_cols = FALSE)
  urls <- wb_to_df(wb, sheet = sheet, convert = FALSE, show_hyperlinks = TRUE, col_names = FALSE,
                   skip_empty_rows = FALSE, skip_empty_cols = FALSE)
  cc <- wb$worksheets[[which(wb_get_sheet_names(wb) == sheet)]]$sheet_data$cc

  long <- cc |>
    filter(c_r %in% COLS, as.integer(row_r) > HEADER_ROW, v != "" | is != "") |>
    transmute(excel_row = as.integer(row_r), col = c_r, c_t, v)
  stopifnot("Unexpected cell types in the reply" = all(long$c_t %in% c("", "s")))

  # text of every data cell (by row number and column letter)
  text_of <- function(df) {
    df |> mutate(excel_row = as.integer(rownames(df))) |>
      filter(excel_row > HEADER_ROW) |>
      pivot_longer(-excel_row, names_to = "col", values_to = "text", values_transform = as.character) |>
      filter(col %in% COLS, !is.na(text))
  }
  long <- long |>
    left_join(text_of(txt), by = c("excel_row", "col")) |>
    left_join(text_of(urls) |> rename(text_h = text), by = c("excel_row", "col")) |>
    mutate(cell_type = if_else(c_t == "s", "text", "number"),
           raw = if_else(cell_type == "number", v, text),       # numbers: the stored value
           url = if_else(str_detect(coalesce(text_h, ""), "^https?://"), text_h, NA_character_))
  list(wb = wb, cells = long)
}

hum <- read_raw_sheet(HUM_XLSX)
cells <- hum$cells
cat("Rows with data:", n_distinct(cells$excel_row), "| first/last Excel row:",
    min(cells$excel_row), max(cells$excel_row), "\n")

# one wide table of raw values (character) plus the cell type of the columns we parse
wide <- cells |>
  select(excel_row, col, raw) |>
  pivot_wider(names_from = col, values_from = raw) |>
  complete(excel_row = seq(HEADER_ROW + 1, max(excel_row))) |>
  arrange(excel_row)
for (cl in setdiff(COLS, names(wide))) wide[[cl]] <- NA_character_
types <- cells |> filter(col %in% c("L", "M", "O")) |>
  select(excel_row, col, cell_type) |> pivot_wider(names_from = col, values_from = cell_type,
                                                  names_prefix = "type_")
pdf_urls <- cells |> filter(col == "P") |> select(excel_row, pdf_url = url)
wide <- wide |> left_join(types, by = "excel_row") |> left_join(pdf_urls, by = "excel_row")
stopifnot("Expected 199 data rows (197 sent + 2 added)" = nrow(wide) == 199)

# numbers that were stored as "127.0" -> "127"; trim text; empty -> NA
clean_num_str <- function(x) x |> str_squish() |> str_remove("\\.0+$") |> na_if("")

# ---- 2. Dates ------------------------------------------------------------------------------------------
# Forms found in columns L and M:
#   serial   Excel number              -> parsed
#   iso      text 2019-01-25           -> parsed
#   slash    text a/b/YYYY             -> parsed only if exactly one reading (D/M or M/D) is valid
#   statement  free text from Humboldt ("No disponible", "El Instituto no revisó ...") -> not a date
#   ambiguous / malformed              -> NOT parsed, flagged
valid_date <- function(y, m, d) !is.na(suppressWarnings(make_date(y, m, d)))

parse_hum_date <- function(raw, type) {
  out <- function(date, form) tibble(date = as.Date(date), form = form)
  if (is.na(raw)) return(out(NA, "blank"))
  raw <- str_squish(raw)
  if (type == "number") {
    return(out(as.Date(as.numeric(raw), origin = "1899-12-30"), "serial"))
  }
  if (str_detect(raw, "^\\d{4}-\\d{2}-\\d{2}$")) {
    d <- ymd(raw, quiet = TRUE)
    return(if (is.na(d)) out(NA, "malformed") else out(d, "iso"))
  }
  m <- str_match(raw, "^(\\d{1,2})/(\\d{1,2})/(\\d{4})$")
  if (!is.na(m[1, 1])) {
    a <- as.integer(m[1, 2]); b <- as.integer(m[1, 3]); y <- as.integer(m[1, 4])
    dmy_ok <- valid_date(y, b, a)          # a = day, b = month
    mdy_ok <- valid_date(y, a, b)          # a = month, b = day
    if (dmy_ok && mdy_ok) {
      return(if (a == b) out(make_date(y, b, a), "slash_same_either_way") else out(NA, "slash_ambiguous"))
    }
    if (dmy_ok) return(out(make_date(y, b, a), "slash_day_first"))
    if (mdy_ok) return(out(make_date(y, a, b), "slash_month_first"))
    return(out(NA, "malformed"))
  }
  if (str_detect(raw, regex("^No disponible$|^El Instituto", ignore_case = TRUE))) return(out(NA, "statement"))
  out(NA, "malformed")
}

parse_col <- function(raw, type) map2_dfr(raw, replace_na(type, "text"), parse_hum_date)
L <- parse_col(wide$L, wide$type_L)
M <- parse_col(wide$M, wide$type_M)

# ---- 3. Radicado -------------------------------------------------------------------------------------
# Humboldt typed oficio numbers into numeric cells, so long numbers can show as 2.02202E14.
# Write them back as plain digits. Excel keeps 15 significant digits only.
radicado_plain <- function(raw, type) {
  if_else(replace_na(type, "text") == "number" & !is.na(raw),
          format(suppressWarnings(as.numeric(raw)), scientific = FALSE, trim = TRUE, digits = 15),
          str_squish(raw)) |> na_if("")
}

# ---- 4. Build the main table -------------------------------------------------------------------------
RESULTS_OK <- c("Favorable", "Favorable con recomendaciones", "No favorable")

conceptos <- wide |>
  transmute(
    excel_row,
    n_humboldt     = as.integer(as.numeric(A)),
    row_added      = is.na(A),                      # Humboldt's added rows have a blank N°
    group          = str_sub(B, 1, 1) |> as.integer(),
    authority      = C,
    area_name_runap = D,
    concepto_title = E,
    category       = F,
    departamentos  = G,
    municipios     = H,
    runap_code     = clean_num_str(I),
    act_date       = J,
    act_number     = K,
    L_raw          = L,
    L_type         = type_L,
    M_raw          = M,
    M_type         = type_M,
    result         = str_squish(N),
    radicado_raw   = O,
    radicado       = radicado_plain(O, type_O),
    pdf_file       = str_squish(P),
    pdf_url,
    nota_Q         = Q
  )
conceptos <- conceptos |>
  mutate(L_parsed = fmt_date(L$date), L_form = L$form,
         M_parsed = fmt_date(M$date), M_form = M$form,
         L_date = L$date, M_date = M$date)

# status from columns L-N (and P for "no copy")
conceptos <- conceptos |>
  mutate(
    has_M = !is.na(M_raw),
    status = case_when(
      str_detect(coalesce(L_raw, ""), regex("no emite concepto", ignore_case = TRUE)) ~ "outside_jurisdiction",
      str_detect(coalesce(L_raw, ""), regex("no revis", ignore_case = TRUE))          ~ "not_reviewed",
      pdf_file == "No disponible" & has_M                                             ~ "concepto_no_copy",
      result == "No disponible" & has_M                                               ~ "concepto_no_copy",
      result %in% RESULTS_OK                                                          ~ "issued",
      result == "No tiene competencia" & has_M                                        ~ "issued_no_competence",
      TRUE                                                                            ~ "unclassified"
    ))

# Humboldt's comments in a column
comments_raw <- wb_get_comment(hum$wb, sheet = "Solicitud") |> as_tibble()
parse_thread <- function(ref, comment) {
  msgs <- str_split_1(comment, "\\n(?:======|------)\\n|^======\\n") |> str_trim() |> discard(\(s) s == "")
  tibble(ref = ref, msg = msgs) |>
    mutate(author = str_match(msg, "ID#\\S+\\n(.+?)\\s+\\((\\d{4}-\\d{2}-\\d{2} [\\d:]+)\\)")[, 2],
           written = str_match(msg, "ID#\\S+\\n(.+?)\\s+\\((\\d{4}-\\d{2}-\\d{2} [\\d:]+)\\)")[, 3],
           text = str_match(msg, "\\)\\n([\\s\\S]*)$")[, 2] |> str_squish())
}
comments <- map2_dfr(comments_raw$ref, comments_raw$comment, parse_thread) |>
  mutate(column = str_extract(ref, "^[A-Z]+"), excel_row = as.integer(str_extract(ref, "\\d+"))) |>
  select(excel_row, column, ref, author, written, text) |>
  arrange(excel_row, column)
write_csv(comments, file.path(dir_int, "humboldt_comments.csv"))
cat("\n=== Cell comments:", nrow(comments), "messages on", n_distinct(comments$ref), "cells ===\n")
print(comments |> mutate(text = str_trunc(text, 110)), n = Inf, width = Inf)

conceptos <- conceptos |>
  left_join(comments |> group_by(excel_row) |>
              summarise(humboldt_comments = paste0("[", ref, " ", author, "] ", text, collapse = " | "),
                        .groups = "drop"), by = "excel_row")

# ---- 5. Compare with what we sent --------------------------------------------------------------------
sent_txt <- wb_to_df(SENT_XLSX, sheet = "Solicitud", start_row = HEADER_ROW, convert = FALSE,
                     show_hyperlinks = FALSE, skip_empty_cols = FALSE)
sent_txt <- sent_txt |> mutate(sent_row = HEADER_ROW + row_number()) |>
  rename_with(\(x) x, everything())
names(sent_txt)[1:17] <- COLS
sent_n <- sent_txt |> mutate(A = as.integer(as.numeric(A)))
stopifnot(nrow(sent_n) == 197, !anyDuplicated(sent_n$A))

hum_n <- wide |> mutate(n = as.integer(as.numeric(A)))
added_rows <- hum_n |> filter(is.na(n)) |> pull(excel_row)
missing_rows <- setdiff(sent_n$A, hum_n$n)

norm_cell <- function(x) x |> as.character() |> str_squish() |> str_remove("\\.0+$") |> na_if("")
compare_cols <- c(LETTERS[2:11], "Q")                     # B-K and the note (A, the N°, is the join key)
headers <- wb_to_df(HUM_XLSX, sheet = "Solicitud", start_row = HEADER_ROW, convert = FALSE,
                    skip_empty_cols = FALSE, show_hyperlinks = FALSE) |> names() |> head(17)
changes <- hum_n |> filter(!is.na(n)) |> select(excel_row, n, all_of(compare_cols)) |>
  pivot_longer(all_of(compare_cols), names_to = "col", values_to = "humboldt_value") |>
  left_join(sent_n |> select(sent_row, n = A, all_of(compare_cols)) |>
              pivot_longer(all_of(compare_cols), names_to = "col", values_to = "sent_value"),
            by = c("n", "col")) |>
  mutate(humboldt_value = norm_cell(humboldt_value), sent_value = norm_cell(sent_value)) |>
  filter(!(is.na(humboldt_value) & is.na(sent_value)),
         is.na(humboldt_value) != is.na(sent_value) | humboldt_value != sent_value) |>
  mutate(header = headers[match(col, LETTERS)]) |>
  select(n_humboldt = n, sent_row, humboldt_row = excel_row, col, header, sent_value, humboldt_value)
# also anything we sent in L-P that Humboldt changed is expected (they fill those); report sent values there
sent_filled_LP <- sent_n |> select(A, L:P) |> pivot_longer(L:P, values_to = "v") |> filter(!is.na(norm_cell(v)))
write_csv(changes, file.path(dir_int, "humboldt_changes_vs_sent.csv"))

cat("\n=== Comparison with the table we sent ===\n")
cat("Rows we sent:", nrow(sent_n), "| rows in Humboldt's table:", nrow(hum_n), "\n")
cat("Rows added by Humboldt (blank N°) at Excel rows:", paste(added_rows, collapse = ", "), "\n")
cat("Sent N° missing from Humboldt's table:", if (length(missing_rows)) paste(missing_rows, collapse = ", ") else "none", "\n")
cat("Values we had sent in columns L-P (should be none):", nrow(sent_filled_LP), "\n")
cat("Changed cells in columns A-K and Q:", nrow(changes), "\n")
print(changes |> count(col, header), n = Inf, width = Inf)
print(changes |> filter(col != "Q") |> mutate(across(c(sent_value, humboldt_value), \(x) str_trunc(x, 60))),
      n = Inf, width = Inf)
cat("\nAdded rows:\n")
print(conceptos |> filter(row_added) |>
        select(excel_row, group, authority, area_name_runap, concepto_title, runap_code, result, humboldt_comments) |>
        mutate(across(where(is.character), \(x) str_trunc(x, 60))), width = Inf)
cat("\nNotes in column Q changed or added by Humboldt (not a note we sent):\n")
print(changes |> filter(col == "Q") |> mutate(across(c(sent_value, humboldt_value), \(x) str_trunc(x, 90))),
      n = Inf, width = Inf)

# ---- 6. Review flags -----------------------------------------------------------------------------------
# `detail` is evaluated inside the data frame, so it can use the columns
flag <- function(df, name, detail) {
  df |> transmute(excel_row, group, authority, area = coalesce(area_name_runap, concepto_title),
                  runap_code, flag = name, detail = {{ detail }})
}
dup_key <- conceptos |> mutate(.k = paste(authority, runap_code, area_name_runap, concepto_title,
                                          L_raw, M_raw, result, radicado))
abbr_of_category <- \(x) str_match(x, "\\(([A-Za-z]+)\\)\\s*$")[, 2]
abbr_in_text <- \(x) x |> str_to_upper() |>
  str_extract("(?<![A-Z])(DRMI|DMRI|DCS|RFPR|PNR)(?![A-Z])") |> (\(a) if_else(a == "DMRI", "DRMI", a))()

flags <- bind_rows(
  conceptos |> filter(!is.na(L_date), !is.na(M_date), L_date > M_date) |>
    flag("receipt_after_issue", paste0("received ", L_parsed, " > issued ", M_parsed)),
  conceptos |> filter(L_form %in% c("slash_ambiguous", "malformed")) |>
    flag("date_L_unparsed", paste0("L = '", L_raw, "' (", L_form, ")")),
  conceptos |> filter(M_form %in% c("slash_ambiguous", "malformed")) |>
    flag("date_M_unparsed", paste0("M = '", M_raw, "' (", M_form, ")")),
  conceptos |> filter(L_form %in% c("slash_day_first", "slash_month_first", "slash_same_either_way")) |>
    flag("date_L_slash_parsed", paste0("L = '", L_raw, "' read ", L_form, " -> ", L_parsed)),
  conceptos |> filter(M_form %in% c("slash_day_first", "slash_month_first", "slash_same_either_way")) |>
    flag("date_M_slash_parsed", paste0("M = '", M_raw, "' read ", M_form, " -> ", M_parsed)),
  conceptos |> filter(L_form == "statement", status %in% c("issued", "issued_no_competence", "concepto_no_copy")) |>
    flag("receipt_date_not_available", paste0("L = '", L_raw, "' but a concepto was issued ", M_parsed)),
  conceptos |> filter((!is.na(L_date) & (L_date > EMAIL_DATE | year(L_date) < 2000)) |
                        (!is.na(M_date) & (M_date > EMAIL_DATE | year(M_date) < 2000))) |>
    flag("implausible_date", paste0("received ", L_parsed, ", issued ", M_parsed)),
  conceptos |> filter(!is.na(L_date), !is.na(M_date), M_date >= L_date,
                      as.numeric(M_date - L_date) > 365 * 2) |>
    flag("long_gap_receipt_to_issue", paste0(L_parsed, " -> ", M_parsed, " (", as.numeric(M_date - L_date), " days)")),
  conceptos |> mutate(act = dmy(act_date, quiet = TRUE)) |>
    filter(!is.na(M_date), !is.na(act), M_date > act) |>
    flag("concepto_after_declaration_act", paste0("issued ", M_parsed, " > act ", act_date)),
  dup_key |> filter(!is.na(M_raw)) |> group_by(.k) |> filter(n() > 1) |> ungroup() |>
    flag("duplicate_row", "same authority, area, dates, result and radicado as another row"),
  conceptos |> filter(!is.na(radicado), !is.na(M_raw)) |>
    group_by(radicado, L_raw, M_raw) |>
    filter(n() > 1, n_distinct(paste(authority, runap_code, area_name_runap, concepto_title)) > 1 |
             n_distinct(result) > 1) |>
    mutate(detail = paste0("rows ", paste(excel_row, collapse = ", "), " share radicado ", first(radicado),
                           " and dates but differ in area or result")) |>
    ungroup() |> flag("shared_radicado_dates_diff_area_or_result", detail),
  conceptos |> filter(!is.na(pdf_file), pdf_file != "No disponible") |>
    group_by(pdf_file) |> filter(n() > 1) |>
    mutate(detail = paste0("file used in rows ", paste(excel_row, collapse = ", "))) |>
    ungroup() |> flag("same_pdf_in_several_rows", detail),
  conceptos |> filter(!is.na(runap_code)) |> group_by(runap_code) |> filter(n() > 1) |>
    mutate(detail = paste0("RUNAP ", first(runap_code), " has ", n(), " conceptos (rows ",
                           paste(excel_row, collapse = ", "), ")")) |>
    ungroup() |> flag("runap_code_several_conceptos", detail),
  conceptos |> filter(group %in% c(2, 3), is.na(runap_code)) |>
    flag("group23_no_runap_code", "row in group 2 or 3 without a RUNAP code"),
  conceptos |> filter(result == "No tiene competencia") |>
    flag("result_not_in_template_dropdown", "'No tiene competencia' is not in the template's dropdown"),
  conceptos |> filter(status %in% c("issued", "issued_no_competence"), is.na(pdf_file)) |>
    flag("concepto_data_but_no_pdf_name", "result and dates given, but column P is blank"),
  conceptos |> filter(status == "concepto_no_copy", pdf_file != "No disponible" | is.na(pdf_file)) |>
    flag("no_copy_by_result_only", "N = 'No disponible' with a date; column P is not 'No disponible'"),
  conceptos |> filter(!is.na(radicado), nchar(radicado) > 15) |>
    flag("radicado_may_have_lost_digits", paste0("numeric radicado ", radicado, " (Excel keeps 15 digits)")),
  conceptos |> filter(!result %in% c(RESULTS_OK, "No tiene competencia", "No disponible", NA)) |>
    flag("result_not_recognised", paste0("N = '", result, "'")),
  conceptos |> filter(status == "unclassified") |> flag("status_unclassified", "L-N did not fit any status"),
  # category disagreements: category cell changed from what we sent, or file name / title names another category
  changes |> filter(col == "F") |>
    left_join(conceptos, by = c("humboldt_row" = "excel_row")) |>
    transmute(excel_row = humboldt_row, group, authority, area = coalesce(area_name_runap, concepto_title),
              runap_code, flag = "category_changed_by_humboldt",
              detail = paste0("sent '", sent_value, "' -> Humboldt '", humboldt_value, "'")),
  conceptos |> mutate(cat_a = abbr_of_category(category),
                      name_a = coalesce(abbr_in_text(pdf_file), abbr_in_text(concepto_title))) |>
    filter(!is.na(cat_a), !is.na(name_a), cat_a != name_a) |>
    flag("category_vs_file_name", paste0("category ", cat_a, " but file/title says ", name_a)),
  conceptos |> filter(!is.na(humboldt_comments)) |>
    flag("humboldt_comment", str_trunc(humboldt_comments, 300))
) |> distinct() |> arrange(excel_row, flag)

write_csv(conceptos |> select(-has_M, -L_date, -M_date, -L_type, -M_type) |>
            relocate(L_parsed, L_form, .after = L_raw) |> relocate(M_parsed, M_form, .after = M_raw),
          file.path(dir_int, "humboldt_conceptos.csv"))
write_csv(flags, file.path(dir_int, "humboldt_review.csv"))

# ---- 7. Report -----------------------------------------------------------------------------------------
cat("\n=== Status counts (from L-N, plus P for 'no copy') ===\n")
status_counts <- conceptos |> count(status)
print(status_counts)
cat("\nBy group:\n"); print(conceptos |> count(group, status) |> pivot_wider(names_from = status, values_from = n, values_fill = 0))
cat("\nResult values (column N):\n"); print(count(conceptos, result))
cat("\nColumn P values that are not a file name:\n"); print(conceptos |> filter(!is.na(pdf_file), !str_detect(pdf_file, "\\.pdf$")) |> count(pdf_file))

email <- tribble(~status, ~email,
                 "issued", 141, "not_reviewed", 43, "outside_jurisdiction", 5, "concepto_no_copy", 7)
cat("\n=== Compared with Humboldt's email ===\n")
print(full_join(status_counts, email, by = "status") |> rename(table = n) |>
        add_row(status = "TOTAL", table = nrow(conceptos), email = sum(email$email)))

cat("\n=== How the dates were read ===\n")
print(bind_rows(count(conceptos, column = "L (received)", form = L_form),
                count(conceptos, column = "M (issued)", form = M_form)) |>
        pivot_wider(names_from = column, values_from = n, values_fill = 0))

cat("\n=== Review flags ===\n")
print(count(flags, flag), n = Inf)

# ---- 8. Mapping to the template ---------------------------------------------------------------------
dic <- wb_to_df(TEMPLATE, sheet = "Diccionario", convert = FALSE) |> as_tibble()
cat("\n=== Template columns 15-17 (Diccionario) ===\n")
print(dic |> filter(`#` %in% c("15", "16", "17")) |> select(1, 3, 5, 7) |> as_tibble(), width = Inf)
listas <- wb_to_df(TEMPLATE, sheet = "Listas", convert = FALSE) |> as_tibble()
dropdown <- listas[["Sentido del concepto previo"]] |> na.omit()
cat("\nTemplate dropdown for column 17:", paste(dropdown, collapse = " | "), "\n")
cat("Humboldt results missing from the dropdown:",
    paste(setdiff(na.omit(unique(conceptos$result)), dropdown), collapse = ", "), "\n")
cat("\nAll template columns (to look for a home for radicado / PDF name):\n")
print(dic |> select(1, 2, 3), n = Inf)

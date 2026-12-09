# 04_scrape_runap_acts.R ----------------------------------------------------------------
# Stage 2. Download the timeline of administrative acts of every kept RUNAP area, save all
# acts, find the declaration act of each area and prepare cols 18, 19 and 7 of "Datos".
#
# APPROACH (found with 03_probe_runap_pages.R): the RUNAP page is an empty HTML shell; its
# timeline is loaded by JavaScript from a public JSON API. This script calls that API
# directly (no browser needed):
#   https://runapbackend.parquesnacionales.gov.co/v2/areas_protegidas/{id}/documentos
# Each item has: tipo (act type), resolucion (number), fecha (Unix seconds, Colombia time),
# declaratoria (act category, e.g. "Declaratoria"), descripcion (full summary text).
#
# Inputs : data/intermediate/runap_public_areas.csv  (from 01_runap_shapefile.R)
# Outputs: data/raw/runap_acts/{id}.json              cached API responses (1 request/second)
#          data/intermediate/runap_acts.csv           EVERY act of every kept area
#          data/intermediate/runap_review_list.csv    areas where the declaration act is not
#                                                     clear: for you to decide, nothing filled
#          data/intermediate/runap_concepto_mentions.csv  act texts that mention a concepto
#                                                     previo (recorded only; cols 16-17 = Stage 3)
#          data/intermediate/stage2_fills.csv         cells for cols 7, 18, 19 (read by script 02)
#          data/intermediate/issues_log.csv           stage "stage2" rows
#
# RULES (never guess): cols 18/19 are filled ONLY when the area has exactly one act whose
# category is "Declaratoria" (or "Declaratoria y adopción de plan de manejo"), and every other
# act is a harmless one (management plan, use regime, administration, proposals; see
# HARMLESS_CATS below), and the act date agrees with any date written in its text. Anything else goes to the review list and the cells stay blank.
# Col 7 (process type) is filled only when the declaration act's own text clearly says so.
#
# Run from the project root, then re-run 02 and 02b so the workbook picks up the new cells:
#   Rscript scripts/04_scrape_runap_acts.R
#   Rscript scripts/02_write_stage1_workbook.R ; Rscript scripts/02b_check_stage1.R

source("scripts/helpers.R")

API_BASE  <- "https://runapbackend.parquesnacionales.gov.co/v2/areas_protegidas/"
PAGE_BASE <- "https://runap.parquesnacionales.gov.co/area-protegida/"
TEST_IDS  <- c("6", "484", "3478")                 # the three pages checked first
acts_dir  <- file.path(dir_raw, "runap_acts")
dir.create(acts_dir, recursive = TRUE, showWarnings = FALSE)

areas <- read_csv(file.path(dir_int, "runap_public_areas.csv"), col_types = cols(.default = col_character()))

# ---- 1. Download the acts of every area (cached; test pages first) ----------------------
fetch_acts <- function(code) {
  url  <- paste0(API_BASE, code, "/documentos")
  dest <- file.path(acts_dir, paste0(code, ".json"))
  tryCatch({ cached_download(url, dest); NA_character_ },
           error = \(e) conditionMessage(e))            # keep going; the failure is reported
}

codes <- c(intersect(TEST_IDS, areas$runap_code), setdiff(areas$runap_code, TEST_IDS))
fetch_error <- character(length(codes))
for (i in seq_along(codes)) {
  fetch_error[i] <- fetch_acts(codes[i])
  if (i %% 50 == 0) cat("  requested", i, "of", length(codes), "areas\n")
}
fetch_status <- tibble(runap_code = codes, fetch_error = fetch_error)
cat("API requests failed:", sum(!is.na(fetch_status$fetch_error)), "of", nrow(fetch_status), "\n")

# ---- 2. Parse the JSON into one table of acts ---------------------------------------------
pick <- \(x) if (is.null(x) || length(x) == 0) NA else x      # missing JSON field -> NA

parse_acts <- function(code) {
  path <- file.path(acts_dir, paste0(code, ".json"))
  if (!file.exists(path)) return(tibble())
  items <- jsonlite::read_json(path, simplifyVector = FALSE)$items
  map(items, \(it) tibble(
    runap_id     = code,
    act_type     = as.character(pick(it$tipo)),
    act_number   = as.character(pick(it$resolucion)),
    act_epoch    = as.numeric(pick(it$fecha)),
    act_summary  = str_replace_all(as.character(pick(it$descripcion)), "\r\n?", "\n"),
    act_category = as.character(pick(it$declaratoria)),
    act_id       = as.character(pick(it$id)),
    act_area_ha  = as.numeric(pick(it$area$acto$terrestre)),
    act_url      = paste0("https:", as.character(pick(it$url))),
    reported     = as.logical(pick(it$fecha_reporte))
  )) |> list_rbind()
}

parse_error <- character()
acts <- map(codes, \(code) tryCatch(parse_acts(code), error = \(e) {
  parse_error[code] <<- conditionMessage(e); tibble()
})) |> list_rbind()
cat("Unreadable JSON files:", length(parse_error), "\n")

# Dates: the API stores local midnight (Colombia) as Unix seconds
MESES <- c(enero = 1L, febrero = 2L, marzo = 3L, abril = 4L, mayo = 5L, junio = 6L, julio = 7L,
           agosto = 8L, septiembre = 9L, octubre = 10L, noviembre = 11L, diciembre = 12L)
TEXT_DATE <- paste0("(\\d{1,2})\\s+de\\s+(", paste(names(MESES), collapse = "|"), ")\\s+(?:de|del)\\s+(\\d{4})")

# Is the act date one of the dates written in its own text? NA = no date in the text.
check_text_date <- function(txt, d) {
  if (is.na(txt) || is.na(d)) return(NA)
  m <- str_match_all(str_to_lower(txt), TEXT_DATE)[[1]]
  if (nrow(m) == 0) return(NA)
  found <- as.Date(sprintf("%s-%02d-%02d", m[, 4], unname(MESES[m[, 3]]), as.integer(m[, 2])), format = "%Y-%m-%d")
  d %in% found
}

asciify <- \(x) str_to_lower(stringi::stri_trans_general(x, "Latin-ASCII"))

# How each RUNAP act category counts when looking for the declaration act (compared in lower
# case, without accents). EDIT these two lists to change the rules; "other" = every other category.
#  * declaration: the act that declares the area (also when it adopts the management plan too)
#  * harmless: acts that do not change what or where the area is (management plan, use regime,
#    administration, and mere PROPOSALS: "Propuesta ..."). They do not block an automatic fill.
#  * other (all remaining categories: Homologación, Ampliación, Recategorización, Realinderación,
#    Sustracción, Precisión de límites, Suscripción de REM...): the area goes to the review list.
DECLARATION_CATS <- c("declaratoria", "declaratoria y adopcion de plan de manejo")
HARMLESS_CATS <- c("adopcion plan de manejo", "ampliacion vigencia ordenamiento plan de manejo",
                   "modificacion: regimen de usos y/o objetivos de conservacion",
                   "delegacion de administracion",
                   "propuesta declaratoria", "propuesta ampliacion", "propuesta realinderacion")

acts <- acts |>
  mutate(
    act_date      = as_date(with_tz(as_datetime(act_epoch), "America/Bogota")),
    act_date_txt  = fmt_date(act_date),                                    # DD/MM/AAAA text
    date_in_text  = map2_lgl(act_summary, act_date, check_text_date),
    # kind of act, from its RUNAP category (lists defined just above this step)
    cat_norm = asciify(str_squish(act_category)),
    kind = case_when(
      cat_norm %in% DECLARATION_CATS ~ "declaration",
      cat_norm %in% HARMLESS_CATS    ~ "harmless",
      TRUE                           ~ "other"
    )
  )

acts |>
  transmute(runap_id, act_type, act_number, act_date = act_date_txt, act_summary,
            act_category, act_id, act_area_ha, act_url, reported, date_in_text) |>
  write_csv(file.path(dir_int, "runap_acts.csv"))

cat("\nTest pages (first checked):\n")
acts |> filter(runap_id %in% TEST_IDS) |>
  transmute(runap_id, act_date = act_date_txt, act_type, act_number, act_category, date_in_text,
            summary = str_sub(str_squish(act_summary), 1, 70)) |>
  print(n = Inf, width = Inf)

cat("\nActs saved:", nrow(acts), "for", n_distinct(acts$runap_id), "areas\n")
cat("\nActs by type:\n");      print(count(acts, act_type, sort = TRUE), n = Inf)
cat("\nActs by category (kind: declaration / harmless / other):\n")
print(count(acts, act_category, kind, sort = TRUE), n = Inf, width = Inf)

# ---- 3. One row per area: is the declaration act clear? ----------------------------------------
per_area <- acts |>
  group_by(runap_id) |>
  summarise(n_acts = n(), n_decl = sum(kind == "declaration"), n_other = sum(kind == "other"), .groups = "drop")

decl_act <- acts |>                                   # the single declaration act, where there is one
  filter(kind == "declaration") |>
  group_by(runap_id) |> filter(n() == 1) |> ungroup() |>
  transmute(runap_id, decl_date = act_date_txt, decl_number = act_number, decl_type = act_type,
            decl_text = act_summary, decl_act_id = act_id, decl_date_in_text = date_in_text)

status <- areas |>
  select(row_id, runap_code, name, authority, condition, nivel) |>
  left_join(fetch_status, by = "runap_code") |>
  left_join(per_area, by = c("runap_code" = "runap_id")) |>
  left_join(decl_act, by = c("runap_code" = "runap_id")) |>
  mutate(across(c(n_acts, n_decl, n_other), \(x) coalesce(x, 0L)),
         reason = case_when(
           !is.na(fetch_error)       ~ "RUNAP API request failed",
           runap_code %in% names(parse_error) ~ "API response could not be read",
           n_acts == 0               ~ "No acts listed in RUNAP",
           n_decl == 0               ~ "No act with category 'Declaratoria'",
           n_decl > 1                ~ "Several acts with category 'Declaratoria'",
           n_other > 0               ~ "One 'Declaratoria' plus other acts that may change the area (boundary, category, expansion...)",
           is.na(decl_date)          ~ "Declaration act has no date",
           decl_date_in_text %in% FALSE ~ "Act date differs from the dates written in the act text",
           TRUE                      ~ NA_character_
         ))

# Review list: every area we did NOT fill, with its acts, so you can choose
acts_list <- acts |>
  arrange(runap_id, act_date) |>
  group_by(runap_id) |>
  summarise(acts_chronological = paste0(coalesce(act_date_txt, "s/f"), " | ", coalesce(act_type, "?"), " ",
                                        coalesce(act_number, "?"), " | ", coalesce(act_category, "?"),
                                        collapse = "  ;;  "), .groups = "drop")
review <- status |>
  filter(!is.na(reason)) |>
  left_join(acts_list, by = c("runap_code" = "runap_id")) |>
  transmute(row_id, runap_code, name, authority, condition, n_acts, n_declaratoria = n_decl,
            reason, only_declaratoria_act = if_else(n_decl == 1, paste(decl_date, decl_type, decl_number), NA_character_),
            acts_chronological, url = paste0(PAGE_BASE, runap_code))
write_csv(review, file.path(dir_int, "runap_review_list.csv"))

cat("\nAreas with a clear declaration act (cols 18-19 filled):", sum(is.na(status$reason)), "of", nrow(status), "\n")
cat("Areas for the review list:", nrow(review), "\nReasons:\n")
print(count(review, reason, sort = TRUE), n = Inf, width = Inf)

# ---- 4. Process type (col 7): only when the act text clearly says it ---------------------------
clear_process <- function(txt) {
  t <- asciify(txt)
  is_new    <- str_detect(t, "\\b(se declara|declarase|se reserva|reservase|se delimita|se alindera)\\b")
  is_expand <- str_detect(t, "\\bampli")
  is_recat  <- str_detect(t, "recategori|re-categori")
  case_when(is_new & !is_expand & !is_recat ~ "Nueva declaratoria",
            is_expand & !is_new & !is_recat ~ "Ampliación",
            is_recat & !is_new & !is_expand ~ "Recategorización",
            TRUE ~ NA_character_)
}

# ---- 5. Cells for the workbook (script 02 reads this file) --------------------------------------
auto <- status |> filter(is.na(reason)) |>
  mutate(process = clear_process(decl_text),
         url     = paste0(API_BASE, runap_code, "/documentos"))
log_dl <- read_csv(download_log_path, show_col_types = FALSE) |> group_by(url) |> slice_tail(n = 1) |> ungroup()
auto <- auto |> mutate(accessed = log_dl$accessed[match(url, log_dl$url)],
                       source   = paste0(url, " (data behind ", PAGE_BASE, runap_code, ")"),
                       act_ref  = paste0(decl_type, " ", coalesce(decl_number, "s/n"), " (RUNAP act ", decl_act_id, ")"))

fills2 <- bind_rows(
  auto |> transmute(row_id, col = 18L, value = decl_date, source, accessed,
                    note = paste0("Date of ", act_ref, ", the only act with category 'Declaratoria' in the RUNAP timeline")),
  auto |> filter(!is.na(decl_number)) |>
    transmute(row_id, col = 19L, value = decl_number, source, accessed,
              note = paste0("Number of ", act_ref, ", the only act with category 'Declaratoria'")),
  auto |> filter(!is.na(process)) |>
    transmute(row_id, col = 7L, value = process, source, accessed,
              note = paste0("Inferred only from the text of ", act_ref, ": '", str_sub(str_squish(decl_text), 1, 160), "'"))
) |> mutate(col = as.integer(col)) |> arrange(row_id, col)
write_csv(fills2, file.path(dir_int, "stage2_fills.csv"))
cat("\nStage 2 cells prepared:", nrow(fills2), "\n"); print(count(fills2, col), n = Inf)

issues <- bind_rows(
  status |> filter(!is.na(fetch_error) | runap_code %in% names(parse_error) | n_acts == 0) |>
    transmute(row_id, column = "18, 19", issue = reason),
  auto |> filter(is.na(decl_number)) |>
    transmute(row_id, column = "19", issue = "Declaration act has no number in RUNAP"),
  auto |> filter(is.na(process)) |>
    transmute(row_id, column = "7", issue = "Act text does not clearly say new declaration / expansion / recategorization; left blank")
)
write_issues(issues, "stage2")
cat("Stage 2 issues logged:", nrow(issues), "\n")

# ---- 6. Mentions of a concepto previo (recorded only; cols 16-17 belong to Stage 3) ---------------
DATE_ANY <- paste0(TEXT_DATE, "|\\d{1,2}/\\d{1,2}/\\d{2,4}")
mentions <- acts |>
  filter(str_detect(act_summary, regex("concepto[s]?\\s+previo", ignore_case = TRUE))) |>
  mutate(passage = str_squish(str_extract(act_summary,
                    regex("(?s).{0,200}concepto[s]?\\s+previo.{0,300}", ignore_case = TRUE))),
         dates_in_passage = map_chr(passage, \(p) paste(str_extract_all(p, regex(DATE_ANY, ignore_case = TRUE))[[1]], collapse = "; ")),
         has_date = dates_in_passage != "") |>
  transmute(runap_id, act_id, act_type, act_number, act_date = act_date_txt, has_date, dates_in_passage, passage)
write_csv(mentions, file.path(dir_int, "runap_concepto_mentions.csv"))
cat("\nActs mentioning a concepto previo:", nrow(mentions), "| with a date in the passage:", sum(mentions$has_date), "\n")
cat("\nNext: re-run scripts/02_write_stage1_workbook.R and scripts/02b_check_stage1.R\n")

# 17c_stage4f_check_candidates.R ----------------------------------------------------------
# Stage 4F. Take the candidates found by web search (data/intermediate/stage4f_candidates_found.csv,
# written by hand from the saved sources), check each one against
#   (a) the FULL RUNAP shapefile (all conditions and categories, incl. RNSC and marine areas), and
#   (b) every row of output/Colombia_PA_data_request_prefilled.xlsx (incl. HUM and PNN rows),
# add the saved file and access date from the download log, and APPEND the new candidates to the
# review file data/manual/stage4f_candidates.csv. Rows already in that file (the user's review) are
# never changed: candidates whose candidate_id is already there are skipped.
#
# Fuzzy name matching: names are normalised (accents, case, prefixes such as PNR / DRMI / RFPR / DCS,
# stop words); score = max(Jaro-Winkler similarity, Jaccard overlap of words). A match in the SAME
# authority gets +0.05 so it wins ties. Score >= MATCH_MIN marks status "posible coincidencia".
#
# Evidence tiers (A/B/C), earliest/latest evidence dates and status rules: see data/manual/stage4f_instructions.txt.
#
# Run from the project root:  Rscript scripts/17c_stage4f_check_candidates.R

source("scripts/helpers.R")
library(sf)
library(openxlsx2)
library(stringdist)

MATCH_MIN <- 0.85   # similarity at or above which a candidate is listed as "posible coincidencia"

# ---- Name normalisation ---------------------------------------------------------------
drop_words <- c("parque natural regional", "parque nacional natural", "parque natural", "pnr", "pnn", "drmi", "dmi",
                "distrito regional de manejo integrado", "distrito de manejo integrado", "distrito nacional de manejo integrado",
                "reserva forestal protectora regional", "reserva forestal protectora nacional", "reserva forestal protectora",
                "reserva forestal", "rfpr", "rfpn", "rfp", "dcs", "distrito de conservacion de suelos",
                "area protegida regional", "area natural unica", "santuario de fauna y flora", "santuario de flora",
                "via parque", "reserva natural", "complejo de humedales", "area protegida", "ampliacion", "recategorizacion")
norm_name <- function(x) {
  x <- x |> stringi::stri_trans_general("Latin-ASCII") |> str_to_lower() |>
    str_remove_all("\\(.*?\\)") |> str_replace_all("[^a-z0-9 ]", " ")
  for (w in drop_words[order(-nchar(drop_words))]) x <- str_replace_all(x, paste0("\\b", w, "\\b"), " ")
  x |> str_replace_all("\\b(de|del|la|las|los|el|y|e|en|al|rio|cerro)\\b", " ") |> str_squish()
}
name_score <- function(a, b) {            # a: one normalised name, b: vector of normalised names
  if (!nzchar(a)) return(rep(0, length(b)))
  jw <- 1 - stringdist(a, b, method = "jw", p = 0.1)
  ta <- str_split(a, " ")[[1]]
  # "soft" Jaccard: two words count as the same when their Jaro-Winkler similarity is >= 0.92
  soft_jac <- map_dbl(str_split(b, " "), \(tb) {
    hits <- sum(map_lgl(ta, \(w) any(1 - stringdist(w, tb, method = "jw", p = 0.1) >= 0.92)))
    hits / (length(ta) + length(tb) - hits)
  })
  # whole-name similarity counts only when it is very high (spelling variants of the same name)
  pmax(soft_jac, if_else(jw >= 0.93, jw, 0)) * (nzchar(b))
}
best_match <- function(name, authority, ref) {   # ref: tibble(name, authority, id, label)
  s <- name_score(norm_name(name), ref$name_norm)
  adj <- s + 0.05 * (ref$authority == authority)
  i <- which.max(adj)
  tibble(id = ref$id[i], label = ref$label[i], score = round(s[i], 3), same_authority = ref$authority[i] == authority)
}

# ---- Reference lists ----------------------------------------------------------------------
runap <- st_read(file.path(dir_raw, "runap", "runap.shp"), quiet = TRUE) |> st_drop_geometry() |> as_tibble() |>
  transmute(id = as.character(ap_id), label = ap_nombre, authority = organizaci,
            name_norm = norm_name(ap_nombre), detail = paste(ap_categor, condicion, sep = " / "))

wb <- wb_load(file.path(dir_out, "Colombia_PA_data_request_prefilled.xlsx"))
datos <- wb_to_df(wb, sheet = "Datos", start_row = 4, col_names = FALSE, skip_empty_rows = FALSE)
wb_rows <- tibble(id = as.character(seq_len(nrow(datos)) + 3L), label = datos$B, authority = datos$C) |>
  filter(!is.na(label)) |> mutate(name_norm = norm_name(label))

# ---- Candidates ---------------------------------------------------------------------------------
found <- read_csv(file.path(dir_int, "stage4f_candidates_found.csv"), show_col_types = FALSE,
                  col_types = cols(.default = col_character()))
dl <- read_csv(file.path(dir_int, "stage4f_downloads.csv"), show_col_types = FALSE,
               col_types = cols(.default = col_character())) |>
  filter(http_status == "200") |> select(source_url = original_url, saved_file, access_date = accessed)
found <- left_join(found, dl, by = "source_url")
stopifnot("every candidate needs a saved copy of its source" = !anyNA(found$saved_file),
          "every candidate needs a source URL and an evidence passage" = !anyNA(found$source_url) && !anyNA(found$evidence_passage))

checked <- found |>
  mutate(m_runap = map2(area_name_in_source, authority, \(n, a) best_match(n, a, runap)),
         m_wb    = map2(area_name_in_source, authority, \(n, a) best_match(n, a, wb_rows))) |>
  mutate(runap_match_id    = map_chr(m_runap, "id"),
         runap_match_name  = map_chr(m_runap, "label"),
         runap_match_score = map_dbl(m_runap, "score"),
         runap_same_auth   = map_lgl(m_runap, "same_authority"),
         runap_detail      = runap$detail[match(runap_match_id, runap$id)],
         workbook_match_row   = map_chr(m_wb, "id"),
         workbook_match_name  = map_chr(m_wb, "label"),
         workbook_match_score = map_dbl(m_wb, "score"),
         wb_same_auth = map_lgl(m_wb, "same_authority"),
         # a match counts if the same authority holds it, or the names are (nearly) identical in another authority
         is_match = (runap_match_score >= MATCH_MIN & (runap_same_auth | runap_match_score >= 0.97)) |
                    (workbook_match_score >= MATCH_MIN & (wb_same_auth | workbook_match_score >= 0.97)))

# False positives found by hand (e.g. a one-word name that stems to the same word as an unrelated RNSC of another
# authority) are listed in data/intermediate/stage4f_match_overrides.csv (candidate_id, reason); they are not flagged.
ov_path <- file.path(dir_int, "stage4f_match_overrides.csv")
if (file.exists(ov_path)) {
  ov <- read_csv(ov_path, show_col_types = FALSE, col_types = cols(.default = col_character()))
  checked <- checked |> left_join(ov, by = "candidate_id") |>
    mutate(is_match = if_else(!is.na(reason), FALSE, is_match),
           notes = if_else(!is.na(reason), paste0(notes, " [Coincidencia descartada a mano: ", reason, "]"), notes)) |>
    select(-reason)
}

# Optional column force_match in stage4f_candidates_found.csv: text that names an existing workbook/RUNAP row the fuzzy score missed
# (e.g. the candidate name carries extra words); the candidate is then flagged "posible coincidencia" and the text is added to notes.
if ("force_match" %in% names(checked))
  checked <- checked |> mutate(notes = if_else(!is.na(force_match), paste0(notes, " [Coincidencia marcada a mano: ", force_match, "]"), notes),
                               is_match = is_match | !is.na(force_match))

# Weak matches (0.7-0.85) are not flagged but are shown in notes so the reviewer can judge
checked <- checked |>
  mutate(status_guess = if_else(is_match, "posible coincidencia", status_guess),
         example_suitable = if_else(evidence_tier == "A" & !is_match & status_guess %in% c("en proceso", "detenido o archivado", "posiblemente estancado"), "yes", "no"),
         notes = paste0(notes,
                        if_else(runap_match_score >= 0.7 & !runap_same_auth, paste0(" [Mejor coincidencia RUNAP de otra autoridad: ", runap_match_name, " (", runap_detail, ").]"), ""),
                        if_else(runap_match_score >= 0.7 & runap_same_auth, paste0(" [RUNAP: ", runap_detail, ".]"), ""),
                        if_else(workbook_match_score >= 0.7, paste0(" [Libro: fila ", workbook_match_row, " '", workbook_match_name, "'.]"), "")))
# Optional column example_override ("no") in stage4f_candidates_found.csv: set by hand when scope doubts (e.g. a mostly marine
# area) make the candidate unsuitable as the example sentence, whatever the automatic rule says.
if ("example_override" %in% names(checked))
  checked <- checked |> mutate(example_suitable = coalesce(example_override, example_suitable))

cat("\nBest matches:\n")
print(checked |> select(candidate_id, area_name_in_source, runap_match_name, runap_match_score, runap_same_auth,
                        workbook_match_name, workbook_match_score, status_guess), n = Inf, width = 250)

# ---- Append to the review file (never touch existing rows) ----------------------------------------------
cols <- c("candidate_id", "authority", "area_name_in_source", "other_names", "departments", "municipalities",
          "proposed_category", "process_type", "phase_stated", "phase_stated_date", "status_guess",
          "evidence_tier", "earliest_evidence_date", "latest_evidence_date", "evidence_passage", "source_url", "source_type", "source_date", "access_date", "saved_file",
          "runap_match_id", "runap_match_name", "runap_match_score", "workbook_match_row", "workbook_match_score",
          "example_suitable", "notes", "approve", "corrected_name")
review_path <- "data/manual/stage4f_candidates.csv"
old <- if (file.exists(review_path)) read_csv(review_path, show_col_types = FALSE, col_types = cols(.default = col_character())) else NULL
new <- checked |> mutate(approve = NA_character_, corrected_name = NA_character_,
                         across(c(runap_match_score, workbook_match_score), as.character)) |>
  select(all_of(cols)) |> filter(!candidate_id %in% old$candidate_id)
# Backfill the three evidence columns of earlier rows only where empty (the reviewer's entries are never touched)
for (col in c("evidence_tier", "earliest_evidence_date", "latest_evidence_date")) {
  if (!col %in% names(old)) old[[col]] <- NA_character_
  fill <- found[[col]][match(old$candidate_id, found$candidate_id)]
  old[[col]] <- coalesce(old[[col]], fill)
}
out <- bind_rows(old, new) |> select(all_of(cols))
# write_excel_csv adds a BOM so Excel reads the accents correctly
write_excel_csv(out, review_path, na = "")
cat("\nAppended", nrow(new), "candidates;", nrow(out), "rows in", review_path, "\n")

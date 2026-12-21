# 18_write_stage4f_to_prefilled.R -------------------------------------------------------
# Stage 4F. Turns the approved candidates (data/manual/stage4f_candidates.csv, approve = yes) into
# hand-over files that 02_write_stage1_workbook.R reads (re-run 02 and 02b afterwards):
#   data/intermediate/stage4f_new_rows.csv   row IDs (the candidate_id) of the new rows
#   data/intermediate/stage4f_fills.csv      one row per filled cell (row_id, col, value, source, accessed, note)
# Rules (data/manual/stage4f_instructions.txt): name in col 2 (corrected_name if filled, otherwise
# area_name_in_source); authority col 3; departments and municipalities cols 4-5, category col 6 and
# process type col 7 only when the source states them; col 1, col 24 and col 25 stay blank.
# Other names, the phase stated in the source and its date go to the Fuentes notes.
source("scripts/helpers.R")

CATEGORIAS <- c("Parque Natural Regional (PNR)", "Reserva Forestal Protectora Regional (RFPR)",
                "Distrito Regional de Manejo Integrado (DRMI)", "Distrito de Conservación de Suelos (DCS)",
                "Área de Recreación")
PROCESOS   <- c("Nueva declaratoria", "Ampliación", "Recategorización")

cands <- read_csv("data/manual/stage4f_candidates.csv", show_col_types = FALSE,
                  col_types = cols(.default = col_character())) |>
  filter(str_to_lower(str_trim(coalesce(approve, ""))) == "yes")
stopifnot(!anyDuplicated(cands$candidate_id))

# dropdown value for the category: exact match of the full label, or of its acronym or name
map_cat <- function(x) {
  if (is.na(x)) return(NA_character_)
  hit <- CATEGORIAS[str_to_lower(CATEGORIAS) == str_to_lower(x) |
                    str_to_lower(str_remove(CATEGORIAS, " \\(.*\\)$")) == str_to_lower(str_squish(x))]
  if (length(hit) == 1) hit else NA_character_
}
map_proc <- \(x) { h <- PROCESOS[str_to_lower(PROCESOS) == str_to_lower(coalesce(x, ""))]; if (length(h)) h else NA_character_ }

cells <- cands |>
  mutate(name = coalesce(na_if(corrected_name, ""), area_name_in_source),
         cat = map_chr(proposed_category, map_cat),
         proc = map_chr(process_type, map_proc),
         src = paste0(source_url, " | saved copy: ", saved_file),
         ev = paste0("Source (", coalesce(source_type, "n/a"), ", ", coalesce(source_date, "n/a"), "), evidence tier ", evidence_tier,
                     ". Passage: \"", evidence_passage, "\""),
         name_note = paste0(
           "Candidate area found in public sources (Stage 4F guess; ", if_else(is.na(corrected_name) | corrected_name == "", "name as written in the source", "name corrected by the user"), "). ",
           if_else(!is.na(other_names), paste0("Other names: ", other_names, ". "), ""),
           if_else(!is.na(phase_stated), paste0("Phase stated in the source: ", phase_stated,
                   if_else(!is.na(phase_stated_date), paste0(" (", phase_stated_date, ")"), ""), ". "), ""),
           "Evidence tier ", evidence_tier, ". ", if_else(!is.na(notes), paste0("Note: ", notes, " "), ""), ev)) |>
  select(row_id = candidate_id, accessed = access_date, src, ev, name_note,
         `2` = name, `3` = authority, `4` = departments, `5` = municipalities, `6` = cat, `7` = proc,
         proposed_category, process_type)

fills <- cells |>
  pivot_longer(c(`2`, `3`, `4`, `5`, `6`, `7`), names_to = "col", values_to = "value", values_drop_na = TRUE) |>
  mutate(col = as.integer(col),
         note = case_when(col == 2L ~ name_note,
                          col == 3L ~ paste0("Authority that the source says leads the declaration process. ", ev),
                          TRUE ~ paste0("Stated in the source. ", ev))) |>
  transmute(row_id, col, value, source = src, accessed, note) |>
  arrange(row_id, col)
stopifnot(!anyDuplicated(fills[c("row_id", "col")]))

# category or process type written in the source but outside the dropdown: left blank, noted
lost <- cells |> filter((!is.na(proposed_category) & is.na(`6`)) | (!is.na(process_type) & is.na(`7`)))
if (nrow(lost)) { cat("Not in a dropdown (left blank):\n"); print(lost |> select(row_id, proposed_category, process_type)) }

write_excel_csv(fills, file.path(dir_int, "stage4f_fills.csv"), na = "")
write_excel_csv(tibble(row_id = cands$candidate_id), file.path(dir_int, "stage4f_new_rows.csv"), na = "")

cat("Approved candidates written as new rows:", nrow(cands), "| cells:", nrow(fills), "\n")
print(as.data.frame(count(cands, authority)))

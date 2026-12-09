# 07_pnn_pipeline.R -----------------------------------------------------------------------------
# Stage 3 (national pipeline, formerly Stage 4): add one row to "Datos" for each new area or
# expansion that PNN reports "in process", with name, location, phase and status as the report
# states them.
#
# Source: PNN report "Anexo 4. Estado actual del avance del Portafolio de nuevas áreas y
# ampliaciones del ámbito de gestión nacional" (5 new areas, 3 expansions), downloaded to
# data/raw/pnn/. The report is prose (no tables), so the 8 entries are transcribed in the
# `pipeline` table below and every value is then CHECKED AGAINST THE PDF TEXT extracted with
# pdftools: a name, department, municipality or phase that cannot be found in the PDF text is
# NOT written (the cell stays blank) and the problem is logged. Nothing is guessed.
#
# What is written for each row (cols): 2 name, 3 authority (PNN: the report is PNN's own
# national portfolio), 4 department(s), 5 municipality(ies), 7 process type (new area =
# "Nueva declaratoria", expansion = "Ampliación"), 24 status ("En proceso"), 25 phase.
# Location is filled only with departments / municipalities the report names; where it
# describes a place in words only, cols 4-5 stay blank and the wording stays in the Fuentes note.
#
# MARINE RULE: an expansion of an area that script 01 dropped as mostly marine is NOT added
# (see data/intermediate/runap_marine_dropped.csv); it is listed in the log and the issues log.
#
# Inputs : data/intermediate/runap_marine_dropped.csv (from 01_runap_shapefile.R)
# Outputs: data/raw/pnn/*.pdf, report_text.txt     the report and its extracted text
#          data/intermediate/pnn_pipeline_checks.csv  each entry with what was / was not verified
#          data/intermediate/stage3_new_rows.csv      row IDs of the new rows (read by script 02)
#          data/intermediate/stage3_fills.csv         cells for the new rows (read by script 02)
#          data/intermediate/issues_log.csv           stage "stage3" rows
#
# Needs pdftools. Run from the project root, then re-run 02 and 02b:
#   Rscript scripts/07_pnn_pipeline.R

source("scripts/helpers.R")
library(pdftools)

PNN_URL <- "https://www.parquesnacionales.gov.co/wp-content/uploads/2023/10/Anexo-4.-Estado-actual-del-avance-del-Portafolio-de-nuevas-a%CC%81reas-y-ampliaciones-del-a%CC%81mbito-de-gestio%CC%81n-nacional.pdf"
AUTHORITY_PNN <- "Parques Nacionales Naturales de Colombia"     # as spelled in RUNAP (col 3)
pnn_dir  <- file.path(dir_raw, "pnn")
pdf_path <- file.path(pnn_dir, "portafolio_nuevas_areas_ampliaciones.pdf")
dir.create(pnn_dir, recursive = TRUE, showWarnings = FALSE)

# ---- 1. Download and extract the text -------------------------------------------------------
cached_download(PNN_URL, pdf_path)
pages <- pdf_text(pdf_path)
txt   <- paste(pages, collapse = "\n")
writeLines(txt, file.path(pnn_dir, "report_text.txt"), useBytes = TRUE)
cat("PDF pages:", length(pages), "| characters of text:", nchar(str_squish(txt)), "\n")
if (nchar(str_squish(txt)) < 1000) stop("The PDF has (almost) no text layer: it needs OCR, which is not done without your approval.")

# Normalised text: no accents or punctuation, lower case, line-break hyphens removed
norm <- \(x) x |> stringi::stri_trans_general("Latin-ASCII") |> str_to_lower() |>
  str_replace_all("[^a-z0-9]+", " ") |> str_squish()
txt_n <- txt |> str_replace_all("-\\s*\\n\\s*", "") |> norm()

# ---- 2. The entries as the report gives them ---------------------------------------------------
# key: distinctive part of the name, used to find the entry in the PDF text.
# expands_runap_id: RUNAP ID of the existing area an expansion refers to (to apply the marine rule).
pipeline <- tribble(
  ~id,     ~kind,                ~name,                                     ~key,                  ~departments,          ~municipalities,                                                                                                                  ~phase_num, ~phase_word,      ~location_note,                                                       ~expands_runap_id,
  "PNN-01", "Nueva declaratoria", "Serranía de San Lucas",                   "Serranía de San Lucas",           "Bolívar; Antioquia",  "Tiquisio; Norosí; Río Viejo; Arenal; Morales; Santa Rosa del Sur; San Pablo; Cantagallo; Montecristo; Simití; El Bagre; Segovia", "II",       "Aprestamiento",  "Region Caribe; Bolívar and Antioquia municipalities as listed",      NA,
  "PNN-02", "Nueva declaratoria", "Serranía de Manacacías",                  "Serranía de Manacacías",             "Meta",                "San Martín de los Llanos",                                                                                                       "III",      "Declaratoria",   "Región Orinoquía; vereda Puerto Castro",                              NA,
  "PNN-03", "Nueva declaratoria", "Selvas Transicionales de Cumaribo",       "Selvas Transicionales de Cumaribo", "Guainía; Vichada", "Cumaribo; Barrancominas",                                                                                              "II",       "Aprestamiento",  "Región Orinoquía; Río Guaviare",                                      NA,
  "PNN-04", "Nueva declaratoria", "Sabanas y Humedales de Arauca",           "Sabanas y Humedales de Arauca", "Arauca",              "Arauca; Arauquita; Puerto Rondón; Cravo Norte",                                                                                  "I",        "Preparación",    "Región Orinoquía",                                                    NA,
  "PNN-05", "Nueva declaratoria", "Ecosistemas Secos Patía",                 "Ecosistemas Secos Pat",       "Cauca; Nariño",       NA,                                                                                                                               "II",       "Aprestamiento",  "Región Andina; departments Cauca and Nariño; municipalities not named in the report",               NA,
  "PNN-06", "Ampliación",         "Santuario de Fauna Acandí, Playón y Playona", "Santuario de Fauna Acandí",           NA,                    NA,                                                                                                                               "II",       "Declaratoria",   "From the maritime border to the land border with Panamá (Cabo Tiburón); Región Caribe", 773,
  "PNN-07", "Ampliación",         "Parque Nacional Natural Chingaza",        "Parque Nacional Natural Chingaza",            NA,                    "Junín; Gachalá",                                                                                                                 "II",       "Aprestamiento",  "Municipios de Junín y Gachalá, north of the central zone of PNN Chingaza; Región Andina",            NA,
  "PNN-08", "Ampliación",         "PNN Tatamá",                              "PNN Tatamá",               NA,                    NA,                                                                                                                               "II",       "Aprestamiento",  "Chocó rainforests and Andean forests of the Cordillera Occidental; Región Andina", NA
)

phase_map <- tribble(
  ~phase_num, ~phase_word,       ~phase_cell,
  "I",        "Preparación",     "Fase I - Preparación",
  "II",       "Aprestamiento",   "Fase II - Aprestamiento",
  "III",      "Declaratoria",    "Fase III - Declaratoria"          # dropdown values of "Listas"
)

# ---- 3. Check every value against the PDF text ----------------------------------------------------
# Windows of text after each place where the entry's name occurs (its section of the report)
windows_for <- \(key, width = 2500) {
  pos <- str_locate_all(txt_n, fixed(norm(key)))[[1]]
  if (nrow(pos) == 0) return(character())
  map_chr(pos[, "start"], \(p) str_sub(txt_n, p, p + width))
}
in_win <- \(w, term) length(w) > 0 && any(str_detect(w, fixed(norm(term))))
split_terms <- \(x) if (is.na(x)) character() else str_split_1(x, ";\\s*")

marine_dropped <- read_csv(file.path(dir_int, "runap_marine_dropped.csv"), show_col_types = FALSE)

# One row of checks per entry (a plain function, not rowwise(), so list results are easy to handle)
check_row <- function(key, name, departments, municipalities, phase_num, phase_word, expands_runap_id) {
  w     <- windows_for(key)
  d_all <- split_terms(departments)
  m_all <- split_terms(municipalities)
  d_ok  <- keep(d_all, \(t) in_win(w, t))
  m_ok  <- keep(m_all, \(t) in_win(w, t))
  pc    <- phase_map$phase_cell[match(paste(phase_num, phase_word), paste(phase_map$phase_num, phase_map$phase_word))]
  tibble(
    name_found      = length(w) > 0,
    name_verbatim   = str_detect(txt_n, fixed(norm(name))),
    deps_ok         = list(d_ok),  deps_missing  = list(setdiff(d_all, d_ok)),
    munis_ok        = list(m_ok),  munis_missing = list(setdiff(m_all, m_ok)),
    phase_cell      = pc,
    phase_found     = !is.na(pc) && in_win(w, paste("Fase", phase_num, phase_word)),
    marine_excluded = !is.na(expands_runap_id) && expands_runap_id %in% marine_dropped$ap_id
  )
}
checks <- bind_cols(
  pipeline,
  pmap(pipeline, \(key, name, departments, municipalities, phase_num, phase_word, expands_runap_id, ...)
         check_row(key, name, departments, municipalities, phase_num, phase_word, expands_runap_id)) |> list_rbind()
)

cat("\nChecks against the PDF text:\n")
checks |> transmute(id, name, name_found, name_verbatim,
                    deps = paste0(lengths(deps_ok), "/", lengths(deps_ok) + lengths(deps_missing)),
                    munis = paste0(lengths(munis_ok), "/", lengths(munis_ok) + lengths(munis_missing)),
                    phase_found, marine_excluded) |>
  print(n = Inf, width = Inf)
checks |>
  mutate(across(c(deps_ok, deps_missing, munis_ok, munis_missing), \(x) map_chr(x, \(v) paste(v, collapse = "; ")))) |>
  write_csv(file.path(dir_int, "pnn_pipeline_checks.csv"))

# ---- 4. Cells -----------------------------------------------------------------------------------------
accessed <- access_date(PNN_URL)
usable <- checks |> filter(name_found, !marine_excluded)
src <- paste0(PNN_URL, " (PNN report on the national pipeline)")

fills3 <- pmap(usable, \(id, kind, name, location_note, deps_ok, munis_ok, phase_cell, phase_found, ...) {
  rows <- tribble(
    ~col, ~value, ~note,
    2L,  name,                                   "Name as written in the PNN report",
    3L,  AUTHORITY_PNN,                          "PNN's own report on its national pipeline; authority taken as PNN",
    4L,  if (length(deps_ok)) paste(deps_ok, collapse = "; ") else NA_character_,
         paste0("Departments named in the report for this process (report wording: ", location_note, ")"),
    5L,  if (length(munis_ok)) paste(munis_ok, collapse = "; ") else NA_character_,
         paste0("Municipalities named in the report for this process (report wording: ", location_note, ")"),
    7L,  kind,                                   if (kind == "Ampliación") "Listed in the report as an expansion (ampliación)" else "Listed in the report as a new area",
    24L, "En proceso",                           "All processes in the PNN pipeline report are in process",
    25L, if (phase_found) phase_cell else NA_character_,
         "Phase as stated in the report"
  )
  mutate(rows, row_id = id, source = src, accessed = accessed)
}) |> list_rbind() |>
  filter(!is.na(value)) |>
  mutate(col = as.integer(col)) |>
  select(row_id, col, value, source, accessed, note) |>
  arrange(row_id, col)
write_csv(fills3, file.path(dir_int, "stage3_fills.csv"))
write_csv(tibble(row_id = usable$id), file.path(dir_int, "stage3_new_rows.csv"))

cat("\nRows to add:", nrow(usable), "| cells:", nrow(fills3), "\n")
print(count(fills3, col), n = Inf)
cat("Excluded as marine:", paste(checks$name[checks$marine_excluded], collapse = "; "), "\n")

# ---- 5. Issues -------------------------------------------------------------------------------------------
issues <- bind_rows(
  checks |> filter(!name_found) |> transmute(row_id = id, column = "all", issue = paste0("'", name, "' not found in the PDF text; row not added")),
  checks |> filter(name_found, !name_verbatim) |> transmute(row_id = id, column = "2", issue = "Name not found verbatim in the PDF text (key words were found): check the wording"),
  checks |> filter(name_found, lengths(deps_missing) > 0) |>
    transmute(row_id = id, column = "4", issue = paste("Department(s) not found in the PDF text, left out:", map_chr(deps_missing, paste, collapse = "; "))),
  checks |> filter(name_found, lengths(munis_missing) > 0) |>
    transmute(row_id = id, column = "5", issue = paste("Municipality(ies) not found in the PDF text, left out:", map_chr(munis_missing, paste, collapse = "; "))),
  checks |> filter(name_found, !marine_excluded, !phase_found) |>
    transmute(row_id = id, column = "25", issue = "Phase not confirmed in the PDF text (or not one of the three dropdown phases); left blank"),
  checks |> filter(marine_excluded) |>
    transmute(row_id = id, column = "all", issue = paste0("'", name, "' expands RUNAP area ", expands_runap_id, ", excluded as mostly marine; row not added")),
  checks |> filter(name_found, !marine_excluded, is.na(departments)) |>
    transmute(row_id = id, column = "4", issue = "The report does not name the department(s): left blank"),
  checks |> filter(name_found, !marine_excluded, is.na(municipalities)) |>
    transmute(row_id = id, column = "5", issue = "The report does not name the municipality(ies): left blank")
)
write_issues(issues, "stage3")
cat("Issues logged:", nrow(issues), "\n")
cat("\nNext: re-run scripts/02_write_stage1_workbook.R and scripts/02b_check_stage1.R\n")

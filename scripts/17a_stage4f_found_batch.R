# 17a_stage4f_found_batch.R ------------------------------------------------------------------
# Stage 4F. Hand-coded list of candidates read from the saved sources (data/raw/stage4f/), appended to
# data/intermediate/stage4f_candidates_found.csv, which 17c checks against RUNAP and the workbook.
# - New columns (full run): evidence_tier, earliest_evidence_date, latest_evidence_date. They are also filled for the
#   12 pilot candidates (CORANTIOQUIA-01..12).
# - Existing rows are never changed except for these three new columns; new candidates are appended by candidate_id.
# Evidence tiers: A = the source says the ruta started / names a phase / says suspended or archived (incl. SECOP
#   contracts for the ruta); B = named as proposed, prioritized or a target, no sign the ruta started; C = mention only.
# Run from the project root:  Rscript scripts/17a_stage4f_found_batch.R

source("scripts/helpers.R")
path <- file.path(dir_int, "stage4f_candidates_found.csv")
found <- read_csv(path, show_col_types = FALSE, col_types = cols(.default = col_character()))
for (col in c("evidence_tier", "earliest_evidence_date", "latest_evidence_date"))
  if (!col %in% names(found)) found[[col]] <- NA_character_

# ---- Evidence tiers and dates for the pilot rows -----------------------------------------------------------
# 01: SECOP contract of 16/08/2013 (Corantioquia + Fundación HTM + Caucasia) "formular y desarrollar la ruta de declaratoria
#     y el plan de manejo de la Ciénaga Colombia" (data/raw/stage4f/secop/corantioquia_f789-7hwg.csv); latest = El Colombiano 17/10/2025.
# 02: recategorization announced 21/05/2026.  03-12: only listed as "priorizada" in the Plan de Acción 2024-2027 (tier B).
pilot <- bind_rows(
  tibble(candidate_id = c("WEB-CORANTIOQUIA-01", "WEB-CORANTIOQUIA-02"), evidence_tier = "A",
         earliest_evidence_date = c("16/08/2013", "21/05/2026"), latest_evidence_date = c("17/10/2025", "21/05/2026")),
  tibble(candidate_id = paste0("WEB-CORANTIOQUIA-", sprintf("%02d", 3:12)), evidence_tier = "B",
         earliest_evidence_date = "2024", latest_evidence_date = "2024"))
found <- rows_update(found, pilot |> filter(candidate_id %in% found$candidate_id), by = "candidate_id", unmatched = "ignore")

# ---- Batch 1 additions ------------------------------------------------------------------------------------------
new <- tribble(
  ~candidate_id, ~authority, ~area_name_in_source, ~other_names, ~departments, ~municipalities, ~proposed_category,
  ~process_type, ~phase_stated, ~phase_stated_date, ~status_guess, ~evidence_passage, ~source_url, ~source_type,
  ~source_date, ~notes, ~evidence_tier, ~earliest_evidence_date, ~latest_evidence_date,
  "WEB-CORANTIOQUIA-13", "Corporación Autónoma Regional del Centro de Antioquia", "corredor Yarumal-Anorí-Amalfi", NA,
    "Antioquia", "Yarumal; Anorí; Amalfi", NA, NA,
    "Sugerido como área boscosa prioritaria por un estudio; la fuente no dice que la ruta de declaratoria haya empezado", "04/06/2015",
    "posiblemente estancado",
    "Las áreas boscosas sugeridas como prioritarias son Sonsón-Alto de San Miguel, corredor Yarumal-Anorí-Amalfi, Chocó antioqueño (Murindó y Vigía del Fuerte), y bosques de Serranía de San Lucas. [...] el director de Corantioquia dice que se encuentran en el proceso de establecer cuatro áreas protegidas y redefinir una más.",
    "https://www.elcolombiano.com/antioquia/antioquia-tendra-cuatro-nuevas-areas-y-ecosistemas-protegidos-CN2078224", "noticia", "04/06/2015",
    "El estudio es departamental (no solo de Corantioquia); la nota no dice cuáles son las cuatro áreas que Corantioquia tenía en proceso. Los municipios vienen del nombre del corredor. Sonsón-Alto de San Miguel corresponde a RUNAP 1132 (ya declarada); la Serranía de San Lucas es un proceso nacional ya en el libro; el Chocó antioqueño no es de Corantioquia. Posible relación con WEB-CORANTIOQUIA-11 'Norte de Amalfi' (Plan de Acción 2024-2027): no verificado.",
    "B", "04/06/2015", "04/06/2015",
  "WEB-CORPOGUAVIO-01", "Corporación Autónoma Regional del Guavio", "DRMI Los Farallones", "Distrito Regional de Manejo Integrado Los Farallones",
    "Cundinamarca", NA, "Distrito Regional de Manejo Integrado", NA,
    "Declarado en el Consejo Directivo de Corpoguavio el 30/10/2026 (según Minambiente)", "30/10/2026", "desconocido",
    "Con la declaratoria del Distrito Regional de Manejo Integrado (DRMI) Los Farallones, el país fortalece la conservación [...]. La declaratoria se realizó en el marco del Consejo Directivo de Corpoguavio. [...] El proceso de declaratoria contó con la participación de las comunidades rurales, gracias a la articulación de Corpoguavio, autoridad ambiental que lidera la iniciativa.",
    "https://www.minambiente.gov.co/?p=87706", "noticia", "30/10/2026",
    "Área declarada recientemente (23.776 ha), posterior al RUNAP descargado: no es un área nunca declarada, pero falta en el libro. La página de la Gobernación de Cundinamarca (403, no guardada) dice que el proceso técnico empezó en 2004 y que se adoptó con el Acuerdo 013; sin verificar. Municipios no escritos en la copia guardada.",
    "A", "30/10/2026", "30/10/2026")
found <- bind_rows(found, filter(new, !candidate_id %in% found$candidate_id)) |>
  mutate(across(everything(), as.character))
write_excel_csv(found, path, na = "")
cat(nrow(found), "candidates in", path, "\n")

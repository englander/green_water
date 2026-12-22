# 17w_stage4f_batch9.R --------------------------------------------------------------------------------
# Stage 4F, extra step (22/12/2026): OCR of the scanned PDFs and retry of the CVS downloads, before the user's review of Batches 1-8.
# Order: 17u (log cleanup, URLs) -> 17b (downloads) -> 17v (OCR) -> THIS SCRIPT (search log, rejected items) -> (17c only if
# candidates were added: none were).
# Result: no new candidates. The OCR text of the two PNN reports (Informe Anual 2025, Informe I Trimestre 2026) and the five CVS informes
# de gestion (2021-2025, text layer) name no area outside the workbook / RUNAP.
# Run from the project root:  Rscript scripts/17w_stage4f_batch9.R
source("scripts/helpers.R")
d <- "22/12/2026"
read_chr <- \(p) read_csv(p, show_col_types = FALSE, col_types = cols(.default = col_character()), na = character())
append_unique <- function(path, new, key) {
  old <- read_chr(path)
  out <- bind_rows(old, new |> mutate(across(everything(), as.character)) |> filter(!do.call(paste, new[key]) %in% do.call(paste, old[key])))
  write_excel_csv(out, path, na = "")
  cat(path, ":", nrow(out), "rows (", nrow(out) - nrow(old), "new )\n")
}

urls <- read_chr(file.path(dir_int, "stage4f_urls.csv"))$url
u <- \(pat) { x <- urls[str_detect(urls, fixed(pat))]; stopifnot(length(x) == 1); x }
INF22 <- u("informe-de-gestion-2022.pdf"); INF23 <- u("informe-de-gestion-2023.pdf"); INF21 <- u("informe-de-gestion-2021.pdf")

# ---- Search log (counts approximate) -------------------------------------------------------------------
q <- tribble(
  ~authority, ~query, ~n_results_returned, ~n_results_downloaded_and_read, ~n_candidates_found,
  "CVS", "CVS Corporación Autónoma Regional de los Valles del Sinú y del San Jorge Plan de Gestión Ambiental Regional 2020-2031 pdf", 18, 0, 0,
  "CVS", "cvs.gov.co acta audiencia pública socialización Plan de Acción Cuatrienal 2024-2027 CVS", 15, 1, 0,
  "CVS", "Informes de gestión 2021-2025 (listing page cvs.gov.co/informes-de-gestion/, text layer; searched for ruta de declaratoria, aprestamiento, Resolución 1125, nuevas áreas protegidas)", 5, 5, 0,
  "PNN", "OCR (tesseract, spa) of Informe Anual 2025 (88 pages) and Informe I Trimestre 2026 (44 pages); searched for declaratoria, ampliación, aprestamiento, portafolio, nuevas áreas protegidas", 2, 2, 0) |>
  mutate(date = d, .after = query)
append_unique(file.path(dir_int, "stage4f_search_log.csv"), q, c("authority", "query"))

# ---- Rejected ----------------------------------------------------------------------------------------
r <- tribble(
  ~authority, ~name, ~reason, ~source_url,
  "CVS", "Cerro Colosiná (RFPR) y Centro de Investigación Turipaná (DCS)", "El informe de gestión 2022 dice que la CVS pidió el concepto previo del Humboldt en 2022 (ruta de la Res. 1125) para estas dos áreas; ambas fueron declaradas en 2023 (DCS Turipaná: Acuerdo 506 del 04/09/2023) y ya están en RUNAP (3154, 3155) y en el libro.", INF23,
  "CVS", "DCS Ciénaga de Corralito (San Antero / Cereté)", "En el informe de gestión 2022 aparece en fase de aprestamiento; ya está declarada (informe 2023, lista de áreas declaradas) y en RUNAP (1057) y en el libro.", INF22,
  "CVS", "Complejo de Humedales Arcial, Porro y Cintura (Pueblo Nuevo y Buenavista)", "Informe de gestión 2021: declarada por Acuerdo del Consejo Directivo siguiendo la Res. 1125; ya está en RUNAP (1781) y en el libro.", INF21,
  "CVS", "Área protegida municipal en apoyo de la CVS (informe 2021)", "Iniciativa municipal sin nombre ni autoridad CAR; fuera del alcance (el informe solo dice que se 'apoya la declaratoria de un área protegida municipal').", INF21,
  "PNN", "Informe Anual 2025 e Informe I Trimestre 2026 de PNN (OCR)", "Los procesos que describen (Serranía de San Lucas, Selvas Transicionales de Cumaribo, Bosques Secos del Patía, Sabanas y Humedales de Arauca, ampliación del SFF Acandí, Playón y Playona) ya están en el libro (PNN-01 a PNN-08, Etapa 3); sin procesos nuevos.", "data/raw/stage4f/pnn/www_parquesnacionales_gov_co_wp_content_uploads_2026_04_informe_anual_ca22c07e.pdf"
)
append_unique(file.path(dir_int, "stage4f_rejected.csv"), r, c("authority", "name"))

# ---- Downloads log: Cardique's "PDF" is the HTML page of the new site ---------------------------------------
lg_path <- file.path(dir_int, "stage4f_downloads.csv")
lg <- read_chr(lg_path)
j <- which(str_detect(lg$original_url, fixed("anterior.cardique.gov.co/files/audienciapublica/1%20Informe")))
if (length(j)) lg$note[j] <- "failed: served the HTML page of the new Cardique site (215 KB, text/html), not a PDF; file deleted; not OCR-able"
write_excel_csv(lg, lg_path, na = "")
cat(sum(lg$note == "no text layer: needs OCR"), "PDFs still flagged as needing OCR\n")

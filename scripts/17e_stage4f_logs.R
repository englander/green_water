# 17e_stage4f_logs.R ---------------------------------------------------------------------------------
# Stage 4F. Append the queries and rejected items of each batch to the logs, and rewrite the Stage 4F logs with
# write_excel_csv() (UTF-8 with BOM) so accents display correctly in Excel. Entries are keyed so reruns do not duplicate.
#   data/intermediate/stage4f_search_log.csv  : authority, query, date, n_results_returned, n_results_downloaded_and_read, n_candidates_found
#   data/intermediate/stage4f_rejected.csv    : authority, name, reason, source_url
# SECOP queries are logged separately (stage4f_secop_queries.csv, by 17d).
# Run from the project root:  Rscript scripts/17e_stage4f_logs.R

source("scripts/helpers.R")
read_chr <- \(p) read_csv(p, show_col_types = FALSE, col_types = cols(.default = col_character()), na = character())   # keep text exactly as is
append_unique <- function(path, new, key) {
  old <- read_chr(path)
  out <- bind_rows(old, new |> mutate(across(everything(), as.character)) |> filter(!do.call(paste, new[key]) %in% do.call(paste, old[key])))
  write_excel_csv(out, path, na = "")
  cat(path, ":", nrow(out), "rows (", nrow(out) - nrow(old), "new )\n")
}
d <- "21/12/2026"

# ---- Batch 1 queries (web search tool; counts are the results returned by the tool and the pages saved and read) ----
q <- tribble(
  ~authority, ~query, ~n_results_returned, ~n_results_downloaded_and_read, ~n_candidates_found,
  "CORANTIOQUIA", "Corantioquia proceso de declaratoria área protegida archivado suspendido no se declaró propuesta", 16, 0, 0,
  "CORANTIOQUIA", "Corantioquia plan de acción 2016-2019 declaratoria nuevas áreas protegidas metas Distrito de Manejo Integrado propuestas", 17, 0, 0,
  "CORANTIOQUIA", "Corantioquia Plan de Acción Institucional 2020-2023 pdf declaratoria áreas protegidas nuevas", 16, 1, 0,
  "CORANTIOQUIA", "Corantioquia 2015 seis nuevas áreas protegidas declaratoria Caicedo Anorí Anzá Santa Fe de Antioquia Alto de San Miguel Quitasol (extended)", 9, 3, 1,
  "CORPOCHIVOR", "Corpochivor área protegida propuesta declaratoria priorizada plan de acción 2016-2019 nuevas áreas protegidas", 10, 0, 0,
  "CORPOCHIVOR", "Corpochivor declaratoria nueva área protegida regional Garagoa Somondoco Almeida Chivor documento síntesis 2025 (extended)", 9, 2, 0,
  "CORPOCHIVOR", "Corpochivor plan de acción 2020-2023 áreas protegidas declaratoria nuevas áreas proceso de declaratoria Cuchilla", 17, 1, 0,
  "CORPOCHIVOR", "Corpochivor Plan de Acción Cuatrienal 2020-2023 Aliados por un Territorio Agroambiental pdf áreas protegidas declaratoria", 16, 0, 0,
  "CORPOGUAVIO", "Corpoguavio proceso de declaratoria área protegida regional ruta de declaratoria Humboldt concepto previo", 10, 0, 0,
  "CORPOGUAVIO", "Corpoguavio nuevas áreas protegidas declaratoria Gachalá Ubalá Medina Mámbita plan de acción áreas priorizadas (extended)", 10, 1, 0,
  "CORPOGUAVIO", "Corpoguavio plan de acción cuatrienal declaratoria áreas protegidas ruta de declaratoria páramo Chingaza Guasca Junín nueva área", 10, 0, 0,
  "CORPOGUAVIO", "Corpoguavio Plan de Acción 2020-2023 OR 2024-2027 pdf áreas protegidas declaratoria hectáreas meta", 17, 1, 0,
  "CORPOGUAVIO", "Corpoguavio Los Farallones DRMI declaratoria Acuerdo 013 2026 Consejo Directivo Corpoguavio", 15, 1, 1,
  "CAR Cundinamarca", "CAR Cundinamarca ruta de declaratoria nueva área protegida proceso de declaratoria fase de aprestamiento", 16, 1, 0,
  "CAR Cundinamarca", "CAR Cundinamarca plan de acción 2024-2027 nuevas áreas protegidas declaratoria Reserva Forestal Protectora Regional Humboldt concepto previo (extended)", 10, 0, 0,
  "CAR Cundinamarca", "CAR Cundinamarca informe de gestión áreas protegidas en proceso de declaratoria aprestamiento Humedal Sabana Bogotá Sumapaz Tequendama", 16, 0, 0,
  "CSB", "Corporación Autónoma Regional del Sur de Bolívar CSB área protegida declaratoria proceso", 15, 0, 0,
  "CSB", "Corporación Autónoma Regional del Sur de Bolívar CSB Serranía de San Lucas área protegida regional declaratoria Santa Rosa del Sur", 16, 0, 0,
  "CSB", "Sur de Bolívar CSB corporación autónoma regional áreas protegidas Serranía de San Lucas declaratoria regional (dominios minambiente, elespectador, parquesnacionales)", 10, 0, 0) |>
  mutate(date = d, .after = query)
# The pilot log has the same columns; the SECOP queries (105, three datasets x 7 terms x 5 authorities) are in stage4f_secop_queries.csv.
append_unique(file.path(dir_int, "stage4f_search_log.csv"), q, c("authority", "query"))

# ---- Rejected items of batch 1 ---------------------------------------------------------------------------
r <- tribble(
  ~authority, ~name, ~reason, ~source_url,
  "CORANTIOQUIA", "Seis nuevas áreas protegidas (convenios SECOP 2015 con Caicedo, Anorí, Anzá, Santa Fe de Antioquia y CIER)", "Los contratos de 2015-2016 hablan de 'declaratoria de nuevas áreas protegidas' o 'seis nuevas áreas protegidas' pero no nombran ninguna; no hay nombre que proponer. Pista para pedir a Corantioquia (el Acuerdo 459 de 2015 declaró el Corredor de las Alegrías, RUNAP 957).", "https://www.contratos.gov.co/consultas/detalleProceso.do?numConstancia=20-12-10771781",
  "CORANTIOQUIA", "Alto de San Miguel; Cerro Quitasol", "Ya declarados (RUNAP 1132; RUNAP 1657 Quitasol - La Holanda); contratos SECOP de 2013 y 2019 son del proceso que terminó en declaratoria.", "https://www.contratos.gov.co/consultas/detalleProceso.do?numConstancia=20-12-10771781",
  "CORANTIOQUIA", "Sonsón-Alto de San Miguel; bosques de Serranía de San Lucas; Chocó antioqueño (Murindó, Vigía del Fuerte)", "Alto de San Miguel: RUNAP 1132; San Lucas: proceso nacional ya en el libro (PNN-01); Chocó antioqueño: no es de Corantioquia.", "https://www.elcolombiano.com/antioquia/antioquia-tendra-cuatro-nuevas-areas-y-ecosistemas-protegidos-CN2078224",
  "CORPOCHIVOR", "Cuchilla San Cayetano", "Ya en RUNAP 1223 (DRMI, condición CONSTRUCCION) y en el libro; el contrato SECOP de 2014-2016 es 'estudios y acciones en el proceso de declaratoria'.", "https://colombialicita.com/search?entidadA=841&estadoA=5&sort=ufecha&tipoA=13",
  "CORPOCHIVOR", "Cuchilla Buenavista; Cuchilla El Varal; Páramo de Rabanal", "Ya en RUNAP (3156; 1411; 516) y en el libro; contratos SECOP de 2022 sobre Buenavista.", "https://www.contratos.gov.co/consultas/detalleProceso.do?numConstancia=22-12-12850559",
  "CAR Cundinamarca", "Reserva Forestal Protectora Regional Pionono; DRMI Cerro El Tabor; DRMI Corredor de los Felinos del Río Negro", "Ya en RUNAP (511; 1672; 3288). Las solicitudes de concepto a Humboldt del informe de gestión 2020-2023 corresponden a estas áreas (el PDF no se pudo descargar: ver descargas fallidas).", "https://www.eltiempo.com/bogota/car-declara-el-corredor-de-los-felinos-del-rio-negro-como-su-mayor-area-protegida-3429992",
  "CAR Cundinamarca", "Contratos SECOP 2021-2026 de apoyo a 'la declaratoria de nuevas áreas protegidas' (DOT/DGOAT)", "Ningún objeto contractual nombra un área; sin nombre no hay candidato. Evidencia de que la CAR tiene procesos de declaratoria activos en 2025-2026.", "https://community.secop.gov.co/Public/Tendering/OpportunityDetail/Index?noticeUID=CO1.NTC.10966503",
  "CORPOGUAVIO", "DRMI Chinchorro (Gama)", "Ya en RUNAP 1108 y con concepto de Humboldt (Stage 4).", "https://www.corpoguavio.gov.co/download/713/informes-de-gestion-de-avance-del-plan-de-accion-2012-2015/36489/informe-de-gestion-2012-2015.pdf",
  "CORPOGUAVIO", "RNSC Peña Blanca, Jikuri, El Encenillo", "Reservas naturales de la sociedad civil: fuera del alcance.", "https://www.corpoguavio.gov.co/download/713/informes-de-gestion-de-avance-del-plan-de-accion-2012-2015/36489/informe-de-gestion-2012-2015.pdf",
  "CSB", "Serranía de San Lucas", "Proceso nacional (PNN) ya en el libro (PNN-01); la CSB solo participa en una mesa técnica (informe HeCo 2026). No se encontró ningún proceso regional de la CSB.", "https://www.parquesnacionales.gov.co/wp-content/uploads/2026/09/Informe_HeCo_I_Semestre_2026_1-2.pdf")
append_unique(file.path(dir_int, "stage4f_rejected.csv"), r, c("authority", "name"))

# ---- Rewrite the other Stage 4F CSVs with a BOM (text unchanged) ------------------------------------------
for (f in c("stage4f_downloads.csv", "stage4f_urls.csv", "stage4f_needs_ocr.csv", "stage4f_candidates_found.csv")) {
  p <- file.path(dir_int, f); if (file.exists(p)) write_excel_csv(read_chr(p), p, na = "")
}

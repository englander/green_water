# 17n_stage4f_batch5.R --------------------------------------------------------------------------------
# Stage 4F, Batch 5 (CORMACARENA, CVS, CAM, CRA, CARSUCRE). Run order for the batch:
#   17d (SECOP) -> 17m (URLs) -> 17b (downloads) -> THIS SCRIPT -> 17c (checks).
# 1. Logs the SECOP records that support a candidate in stage4f_downloads.csv (the saved copy is the CSV that 17d wrote).
# 2. Appends the candidates to data/intermediate/stage4f_candidates_found.csv (existing rows untouched).
# 3. Appends the batch's web queries to stage4f_search_log.csv and the rejected items to stage4f_rejected.csv.
# Evidence tiers and status rules: data/manual/stage4f_instructions.txt.
# Run from the project root:  Rscript scripts/17n_stage4f_batch5.R

source("scripts/helpers.R")
d <- "22/12/2026"
read_chr <- \(p) read_csv(p, show_col_types = FALSE, col_types = cols(.default = col_character()), na = character())

# ---- 1. Download log (SECOP rows) ---------------------------------------------------------------------------
dl_path <- file.path(dir_int, "stage4f_downloads.csv")
dl <- read_chr(dl_path)
hits <- read_csv(file.path(dir_int, "stage4f_secop_hits.csv"), show_col_types = FALSE, col_types = cols(.default = col_character())) |>
  mutate(desc = str_squish(description), day = substr(date, 1, 10))
secop <- function(file_pat, desc_pat, day = NULL) {
  h <- hits |> filter(str_detect(source_file, file_pat), str_detect(str_to_lower(desc), desc_pat))
  if (!is.null(day)) h <- h |> filter(day == !!day)
  h <- h |> arrange(desc(str_detect(url, "isFromPublicArea")), url)
  stopifnot(nrow(h) >= 1)
  h[1, ]
}
s_marias <- secop("secop/cvs_", "humedal las mar.as y propuesta declaratoria", "2018-01-10")
s_marino <- secop("secop/carsucre_", "area marino costera protegida regional", "2019-09-20")
s_mallor <- secop("secop/cra_", "plan de manejo de la cienaga de mallorquin", "2020-12-31")
secop_rows <- bind_rows(s_marias, s_marino, s_mallor) |> distinct(url, .keep_all = TRUE)
ds <- str_extract(secop_rows$source_file, "[a-z0-9]{4}-[a-z0-9]{4}")
acr <- c(cvs = "CVS", carsucre = "CARSUCRE", cra = "CRA")[str_extract(secop_rows$source_file, "(?<=secop/)[a-z]+")]
dl_new <- tibble(original_url = secop_rows$url, authority_acronym = unname(acr),
                 final_url = paste0("https://www.datos.gov.co/resource/", ds, ".json"),
                 saved_file = secop_rows$source_file, text_file = NA_character_, http_status = "200", content_type = "text/csv",
                 accessed = d, n_chars = NA_character_,
                 note = "SECOP record from the open dataset on datos.gov.co (query by 17d_stage4f_secop.R); the saved CSV holds the row; the SECOP page itself was not downloaded")
dl <- bind_rows(dl, dl_new |> filter(!original_url %in% dl$original_url))
write_excel_csv(dl, dl_path, na = "")
cat("downloads log:", nrow(dl), "rows\n")

# ---- 2. Candidates ------------------------------------------------------------------------------------------
CVS <- "Corporación Autónoma Regional de los Valles del Sinú y San Jorge"; CARSUCRE <- "Corporación Autónoma Regional de Sucre"
CRA <- "Corporación Autónoma Regional del Atlántico"
GROUND <- "https://ground.news/article/cvs-closed-2025-with-99-of-goals-met-and-more-than-300-000-hectares-protected-in-cordoba"
HERALDO <- "https://www.elheraldo.co/atlantico/en-el-caribe-se-han-preservado-513-mil-hectareas-de-ecosistemas-estrategicos-1058675"
HERALDO20 <- "https://www.elheraldo.co/medio-ambiente/2020/07/26/las-amenazas-que-ponen-en-riesgo-nuestros-manglares-745409/"

new <- tribble(
  ~candidate_id, ~authority, ~area_name_in_source, ~other_names, ~departments, ~municipalities, ~proposed_category, ~process_type,
  ~phase_stated, ~phase_stated_date, ~status_guess, ~evidence_passage, ~source_url, ~source_type, ~source_date, ~notes,
  ~evidence_tier, ~earliest_evidence_date, ~latest_evidence_date,
  "WEB-CVS-01", CVS, "Humedal Las Marías", "humedal Las Marías (Córdoba)", "Córdoba", NA, NA, "Nueva declaratoria",
    "Propuesta de declaratoria con plan de manejo (contrato de 2018); declaratoria oficial reportada en el balance de 2025", "10/01/2018", "desconocido",
    s_marias$desc, s_marias$url, "SECOP", "10/01/2018",
    paste0("ÁREA DECLARADA QUE FALTA EN RUNAP Y EN EL LIBRO (regla de la Parte F: se añade como fila; example_suitable = no). Contrato de la CVS (SECOP I; copia en data/raw/stage4f/secop/cvs_f789-7hwg.csv). Segunda fuente: resumen de un balance de gestión de la CVS de 2025 publicado por La Razón (24/04/2026) y recogido por Ground News: 'El hecho más destacado del año fue la declaratoria oficial del Humedal Las Marías, ubicado en el municipio de Buena…' (el texto se corta; no pude leer la nota completa de larazon.co ni confirmar el municipio, que otra búsqueda sugiere que es Buenavista: sin verificar) (", GROUND, "). No hallé el acuerdo del Consejo Directivo (número, fecha, categoría). 'Las Marías' en RUNAP son 3 RNSC de PNN, no esta área."),
    "A", "10/01/2018", "24/04/2026",
  "WEB-CARSUCRE-01", CARSUCRE, "área marino costera protegida regional en la zona comprendida entre Punta San Bernardo y Chichimán-Rincón del Mar", "Punta San Bernardo - Chichimán - Rincón del Mar, San Onofre", "Sucre", "San Onofre", NA, "Nueva declaratoria",
    "Etapas de preconsulta, apertura, análisis de impactos, formulación de acuerdos y protocolización de la consulta previa (contrato de 2019)", "20/09/2019", "posiblemente estancado",
    s_marino$desc, s_marino$url, "SECOP", "20/09/2019",
    "Contrato de Carsucre (SECOP I; copia en data/raw/stage4f/secop/carsucre_f789-7hwg.csv). ALCANCE POR DECIDIR: es un área 'marino costera'; no se sabe si más del 50 % es marina (regla de exclusión) ni si el área incluye territorios étnicos (hay consulta previa). Sin evidencia posterior de declaratoria ni área en RUNAP en San Onofre (las áreas marinas cercanas son del PNN Corales del Rosario y de San Bernardo, de otra autoridad). Departamento y municipio los dice la fuente.",
    "A", "20/09/2019", "20/09/2019",
  "WEB-CARSUCRE-02", CARSUCRE, "ampliación de la Reserva Forestal Protectora de Coraza en Sucre", "Reserva Forestal Protectora Serranía de Coraza y Montes de María (RUNAP 569, Minambiente)", "Sucre", NA, "Reserva Forestal Protectora", "Ampliación",
    "En proceso de declaratoria (ampliación), según el SIRAP Caribe", "28/12/2023", "desconocido",
    "Igualmente, se suman dos nuevas áreas protegidas en Córdoba Turipaná y Cerro Colosina, mientras que se encuentra en proceso de declaratoria en el Atlántico 'El Cerro de la Vieja' y la ampliación de la Reserva Forestal Protectora de Coraza en Sucre, enfocadas en preservar los ecosistemas de bosque seco tropical.",
    HERALDO, "noticia", "29/12/2023",
    "Nota de El Heraldo (29/12/2023) sobre el balance 2023 del SIRAP Caribe. La fuente no dice qué autoridad lidera la ampliación: la reserva Serranía de Coraza y Montes de María (RUNAP 569) figura con Minambiente como autoridad, por eso el estado queda 'desconocido' y la autoridad Carsucre es una suposición por estar en Sucre (decide el revisor). Una ampliación puede ya estar hecha: el RUNAP del shapefile no permite comprobarlo. En la misma nota, 'El Cerro de la Vieja' (Atlántico) estaba 'en proceso de declaratoria' y la CRA lo declaró en octubre de 2025 (RUNAP 3411).",
    "A", "28/12/2023", "29/12/2023",
  "WEB-CRA-01", CRA, "Ciénaga de Mallorquín (manglares)", "Ciénaga de Mallorquín", "Atlántico", "Barranquilla; Puerto Colombia", NA, NA,
    "Estudios para proteger los manglares bajo una figura de conservación (2020); plan de manejo de la ciénaga y estudios de manejo integrado de los manglares (contrato de la CRA, 31/12/2020)", "26/07/2020", "desconocido",
    "Con relación a la Ciénaga de Mallorquín, Barranquilla Verde se encuentra adelantando los estudios para proteger bajo una figura de conservación sus manglares y los correspondientes a la jurisdicción de la CRA que se hayan establecido en el Plan de Manejo y Ordenamiento de una Cuenca (Pomca).",
    HERALDO20, "noticia", "26/07/2020",
    paste0("La nota dice que quien adelanta los estudios es Barranquilla Verde (autoridad urbana de Barranquilla), no la CRA: por eso 'desconocido' (ver Lote 7). La CRA contrató el 31/12/2020 'elaborar el plan de manejo de la Ciénaga de Mallorquín y la actualización de los estudios para el manejo integrado de los manglares del departamento' (", s_mallor$url, "), que no menciona declaratoria. Un diagnóstico de 2024 de una comisión del Minambiente sobre la ciénaga no dice si hay declaratoria. Municipios no dichos en la fuente (la ciénaga queda entre Barranquilla y Puerto Colombia: sin verificar). Sin área en RUNAP con este nombre."),
    "C", "26/07/2020", "31/12/2020"
)

path <- file.path(dir_int, "stage4f_candidates_found.csv")
found <- read_csv(path, show_col_types = FALSE, col_types = cols(.default = col_character()))
found <- bind_rows(found, new |> filter(!candidate_id %in% found$candidate_id) |> mutate(across(everything(), as.character)))
write_excel_csv(found, path, na = "")
cat(nrow(found), "candidates in", path, "\n")

# ---- 3. Search log and rejected -----------------------------------------------------------------------------
append_unique <- function(path, new, key) {
  old <- read_chr(path)
  out <- bind_rows(old, new |> mutate(across(everything(), as.character)) |> filter(!do.call(paste, new[key]) %in% do.call(paste, old[key])))
  write_excel_csv(out, path, na = "")
  cat(path, ":", nrow(out), "rows (", nrow(out) - nrow(old), "new )\n")
}
# counts are the results returned by the search tool (approximate, +-1) and the pages saved and read
q <- tribble(
  ~authority, ~query, ~n_results_returned, ~n_results_downloaded_and_read, ~n_candidates_found,
  "CORMACARENA", "Cormacarena ruta de declaratoria nueva área protegida proceso aprestamiento Meta", 16, 0, 0,
  "CORMACARENA", "Plan de Acción Cormacarena 2024-2027 declaratoria nuevas áreas protegidas regionales", 15, 1, 0,
  "CORMACARENA", "Cormacarena nueva área protegida declaratoria Meta 2025 consejo directivo ruta de declaratoria Resolución 1125 aprestamiento Cormacarena socializa", 17, 4, 0,
  "CORMACARENA", "Cormacarena consejo directivo acuerdo declara nuevo parque natural regional OR distrito regional de manejo integrado Meta 2025 2026", 17, 0, 0,
  "CVS", "CVS Córdoba declaratoria área protegida regional proceso ruta de declaratoria Sinú San Jorge", 18, 1, 0,
  "CVS", "Plan de Acción Institucional CVS 2024-2027 declaratoria nuevas áreas protegidas meta hectáreas", 16, 2, 0,
  "CVS", "CVS humedal Las Marías Córdoba propuesta declaratoria área protegida plan de manejo", 17, 0, 1,
  "CVS", "CVS Córdoba nueva área protegida declaratoria 2025 2026 acuerdo consejo directivo ciénaga humedal Cerro Colosiná Lorica Ayapel", 16, 0, 0,
  "CVS", "CVS cerró 2025 declaratoria Humedal Las Marías Buenavista Córdoba área protegida", 16, 1, 1,
  "CAM", "CAM Huila Tolima nueva área protegida declaratoria proceso ruta Corporación Autónoma Regional del Alto Magdalena", 17, 0, 0,
  "CAM", "Plan de Acción 2024-2027 CAM Huila declaratoria áreas protegidas nuevas meta hectáreas", 18, 2, 0,
  "CAM", "CAM Huila nueva área protegida regional propuesta declaratoria Corporación Alto Magdalena socialización Parque Natural Regional nuevo Tolima Huila", 11, 0, 0,
  "CAM", "cam.gov.co Plan de Acción Institucional 2024-2027 áreas protegidas declaratoria nuevas áreas Huila proyecto", 17, 0, 0,
  "CRA", "Corporación Autónoma Regional del Atlántico CRA declaratoria área protegida ruta proceso Atlántico", 19, 4, 1,
  "CRA", "CRA Cerro La Vieja Piojó declaratoria área protegida acuerdo 2025 Corporación Autónoma Regional del Atlántico", 16, 1, 0,
  "CRA", "CRA Atlántico 15 áreas potenciales declaradas protegidas Mallorquín Ciénaga proceso de declaratoria Corporación Autónoma Regional del Atlántico", 11, 2, 1,
  "CARSUCRE", "Carsucre Sucre declaratoria área protegida ruta de declaratoria nueva área protegida", 17, 0, 0,
  "CARSUCRE", "Carsucre plan de acción 2024-2027 áreas protegidas declaratoria Montes de María Sucre", 17, 2, 1,
  "CARSUCRE", "Carsucre declaratoria área protegida San Onofre Punta San Bernardo Chichimán Rincón del Mar área marino costera protegida regional", 17, 0, 1,
  "CARSUCRE", "Carsucre acuerdo consejo directivo declara área protegida Sucre distrito regional de manejo integrado Montes de María Serranía de Coraza ampliación", 17, 0, 0) |>
  mutate(date = d, .after = query)
append_unique(file.path(dir_int, "stage4f_search_log.csv"), q, c("authority", "query"))

r <- tribble(
  ~authority, ~name, ~reason, ~source_url,
  "CORMACARENA", "Un (1) área protegida pública en la ruta de declaratoria (SECOP 2025-2026: documentos técnicos de la ruta, plan de manejo; contratos del 15/05/2025 a 14/12/2026) y 'declaración de un ecosistema estratégico como área protegida' (SECOP 2021)", "Proceso en curso, pero ningún contrato nombra el área (solo nombra los tres planes de manejo que actualiza: PNR Laguna de San Vicente, PNR Laguna de Lomalinda, DRMI Carimagua, ya declarados). Pista abierta: la CORMACARENA sabe cuál es.", "https://community.secop.gov.co/Public/Tendering/OpportunityDetail/Index?noticeUID=CO1.NTC.11223435",
  "CORMACARENA", "Contratos SECOP de 2018 'gestión de nuevas áreas protegidas prioritarias' (grupo de ecosistemas y áreas protegidas)", "Contratos de apoyo profesional; no nombran ningún área.", "https://www.contratos.gov.co/consultas/detalleProceso.do?numConstancia=18-12-7618501",
  "CORMACARENA", "Reserva Forestal Protectora Cerro Vanguardia y Cuenca Alta del Caño Vanguardia (proyectos de resolución del Minambiente de 2024-12-30 y 2025-02-14)", "Es una integración de dos reservas forestales protectoras nacionales ya declaradas (RUNAP 594 y 595), no una declaratoria nueva.", "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2024/12/30/pr_mads_0039aj_2024.pdf",
  "CORMACARENA", "Actas de reunión preparatoria de la delimitación participativa del páramo Cruz Verde-Sumapaz (Guamal, Acacías, Castillo, Mesetas, Uribe; 2026)", "Es una delimitación de páramo por orden judicial (Minambiente), no una declaratoria de área protegida.", "https://sumapaz.minambiente.gov.co/wp-content/uploads/2026/06/Guamal_Acta_Preparatoria_08_01_2026.pdf",
  "CVS", "Cerro Colosiná, San Carlos (SECOP 2018: diagnóstico y categoría para iniciar la declaratoria)", "Ya declarado: RUNAP 3154 (Reserva Forestal Protectora Regional Cerro Colosiná, CVS).", "https://www.contratos.gov.co/consultas/detalleProceso.do?numConstancia=18-12-7663557",
  "CVS", "Sierra Chiquita y Humedales (Montería); Ciénaga de Bañó; Ciénaga Los Negros", "Ya declaradas y en RUNAP (1655, 970, 1400).", "https://www.minambiente.gov.co/se-declara-como-area-protegida-al-sistema-de-humedales-sierra-chiquita-en-monteria/",
  "CVS", "Contratos SECOP 2023-2025 de implementación de planes de manejo (DRMI Bahía de Cispatá, DCS Ciénaga de Corralito, Sierra Chiquita); Plan de Gestión Ambiental Regional 2020-2031 y acta de audiencia del plan de acción 2024-2027", "Áreas ya declaradas (RUNAP 519, 1057, 1655). El PGAR y el acta no tienen capa de texto (están en stage4f_needs_ocr.csv, sin OCR) y no los leí.", "https://cvs.gov.co/download/775/participa/16159/plan-de-gestion-ambiental-regional-2020-2031-2.pdf",
  "CVS", "Sistema hidráulico prehispánico del Bajo San Jorge y La Mojana (área arqueológica protegida, ICANH, agosto de 2026)", "Declaratoria cultural del ICANH (no es un área protegida del SINAP); excluida.", "https://www.elheraldo.co/colombia/2026/08/01/colombia-declara-como-area-arqueologica-protegida-al-sistema-hidraulico-prehispanico-de-la-mojana/",
  "CAM", "Contratos SECOP 2017-2026 de la CAM (planes de manejo de DRMI Cerro Banderas Ojo Blanco, DRMI y PNR Serranía de Minas, PNR Páramo de Miraflores, microcuencas y POMCA)", "Todas son áreas ya declaradas (RUNAP 1627, 1684, 1697, 614) o planes de cuencas; ninguna nueva declaratoria. La CAM no tiene proceso de declaratoria visible en SECOP ni en los documentos que pude leer.", "data/raw/stage4f/secop/cam_jbjy-vk9h.csv",
  "CAM", "Reserva Forestal Protectora del río Las Ceibas -> PNR Siberia Ceibas (2020); Serranía de Peñas Blancas (2018)", "Ya declaradas (RUNAP 563, 1312).", "https://www.minambiente.gov.co/reserva-forestal-protectora-del-rio-las-ceibas-de-neiva-se-convierte-en-parque-natural-regional/",
  "CRA", "Cerro La Vieja, Piojó (Acuerdo 31 de 2025, 30/10/2025)", "Ya declarado: RUNAP 3411 (DRMI Cerro la Vieja, CRA).", "https://vlex.com.co/vid/acuerdo-numero-000031-2025-1096250957",
  "CRA", "Banco Totumo Bijibana (Repelón), Luriza, Palmar del Tití, El Palomar, Los Rosales", "Ya declaradas y en RUNAP (1636, 420, 1385, 775, 654).", "https://www.elheraldo.co/barranquilla/2019/06/18/cra-declara-una-quinta-area-protegida-en-el-atlantico-642573/",
  "CRA", "'15 áreas con potencial para ser declaradas' en Tubará, Malambo, Baranoa, Juan de Acosta, Piojó, Repelón y Sabanalarga (El Heraldo 21/06/2019) y SECOP 2018: 'seis áreas prioritarias identificadas por la CRA para ser potencialmente declaradas' y 'identificación de áreas prioritarias para nuevos procesos de declaratoria'", "No se nombra ninguna de las áreas; sin nombre no hay candidato. Pista abierta: la CRA tiene una lista de 6 a 15 áreas. (La cartilla 'Atlántico Verde' y el 'Programa Áreas Protegidas' de crautonoma.gov.co, que probablemente las nombran, no se pudieron descargar: error de conexión.)", "https://www.elheraldo.co/barranquilla/2019/06/21/areas-protegidas-clave-para-la-conservacion-de-nuestro-ecosistema-cra-643539/",
  "CARSUCRE", "SECOP 2018 'fases de aprestamiento y declaratoria de áreas protegidas' (SISAP), SECOP 2021 'aprestamiento y declaratoria de un área protegida y apoyar una iniciativa de declaratoria', SECOP 2022 'aprestamiento y plan de manejo de tres áreas protegidas'", "Ningún contrato nombra el área; sin nombre no hay candidato. Pistas abiertas de Carsucre (2018, 2021, 2022).", "https://www.contratos.gov.co/consultas/detalleProceso.do?numConstancia=21-15-12564935",
  "CARSUCRE", "Montes de María / Serranía de Coraza: alianza Cardique-Carsucre de 2018 (ANDI)", "Es la reserva ya declarada (RUNAP 569); su ampliación está en WEB-CARSUCRE-02.", "https://andi.com.co/Home/Noticia/3267-se-crea-alianza-para-proteger-la-conecti"
)
append_unique(file.path(dir_int, "stage4f_rejected.csv"), r, c("authority", "name"))

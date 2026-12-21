# 17g_stage4f_batch2.R --------------------------------------------------------------------------------
# Stage 4F, Batch 2 (CORPOBOYACÁ, CORPONOR, CORPORINOQUIA, CAS, CRC). Run order for the batch:
#   17d (SECOP) -> 17f (URLs) -> 17b (downloads) -> THIS SCRIPT -> 17c (checks) -> 17e-style logs are appended here too.
# 1. Logs the SECOP records that support a candidate in stage4f_downloads.csv (the saved copy is the CSV that 17d wrote
#    from datos.gov.co; the SECOP page itself is not downloaded).
# 2. Appends the candidates to data/intermediate/stage4f_candidates_found.csv (existing rows untouched).
# 3. Appends the batch's web queries to stage4f_search_log.csv and the rejected items to stage4f_rejected.csv.
# Evidence tiers and status rules: data/manual/stage4f_instructions.txt.
# Run from the project root:  Rscript scripts/17g_stage4f_batch2.R

source("scripts/helpers.R")
d <- "21/12/2026"
read_chr <- \(p) read_csv(p, show_col_types = FALSE, col_types = cols(.default = col_character()), na = character())
squish_all <- \(x) str_squish(x)

# ---- 1. SECOP records ---------------------------------------------------------------------------------------
hits <- read_csv(file.path(dir_int, "stage4f_secop_hits.csv"), show_col_types = FALSE, col_types = cols(.default = col_character())) |>
  mutate(desc = str_squish(description), day = substr(date, 1, 10))
secop <- function(file_pat, desc_pat, day = NULL) {
  h <- hits |> filter(str_detect(source_file, file_pat), str_detect(str_to_lower(desc), desc_pat))
  if (!is.null(day)) h <- h |> filter(day == !!day)
  h <- h |> mutate(clean_url = str_remove(url, "&isFromPublicArea.*$")) |> arrange(desc(str_detect(url, "isFromPublicArea")), url)
  stopifnot(nrow(h) >= 1)
  h[1, ]
}
s_cas   <- secop("secop/cas_",     "declaratoria del .rea de bosque seco del ca.{1,3}n de chicamocha ubicada", "2023-05-25")
s_cmono <- secop("corponor_",      "cerro mono", "2020-11-12")
s_pia   <- secop("secop/crc_",     "fase de aprestamiento y declaratoria de un .rea protegida en el municipio de piamonte", "2023-02-16")
s_gol   <- secop("secop/crc_",     "consolidaci.n de la declaratoria del .rea protegida santa cruz de golondro", "2022-10-18")
s_gol0  <- secop("secop/crc_",     "declaratoria de la iniciativa de conservaci.n de golondro", "2022-01-23")
s_pia25 <- secop("secop/crc_",     "construcci.n de las bases t.cnicas para consolidar y adelantar el proceso de declaratoria de una .rea protegidas", "2025-02-19")
secop_rows <- bind_rows(s_cas, s_cmono, s_pia, s_gol, s_gol0, s_pia25) |> distinct(url, .keep_all = TRUE)
ds <- str_extract(secop_rows$source_file, "[a-z0-9]{4}-[a-z0-9]{4}")
dl_new <- tibble(original_url = secop_rows$url,
                 authority_acronym = c("CAS", "CORPONOR", "CRC", "CRC", "CRC", "CRC")[match(secop_rows$source_file |> str_extract("secop/[a-z]+"), c("secop/cas", "secop/corponor", "secop/crc"))],
                 final_url = paste0("https://www.datos.gov.co/resource/", ds, ".json"),
                 saved_file = secop_rows$source_file, text_file = NA_character_, http_status = "200", content_type = "text/csv",
                 accessed = d, n_chars = NA_character_,
                 note = "SECOP record from the open dataset on datos.gov.co (query by 17d_stage4f_secop.R); the saved CSV holds the row; the SECOP page itself was not downloaded")
dl_path <- file.path(dir_int, "stage4f_downloads.csv")
dl <- read_chr(dl_path)
dl <- bind_rows(dl, dl_new |> filter(!original_url %in% dl$original_url))
write_excel_csv(dl, dl_path, na = "")
cat("downloads log:", nrow(dl), "rows\n")

# ---- 2. Candidates ------------------------------------------------------------------------------------------
fmt <- \(x) format(as.Date(substr(x, 1, 10)), "%d/%m/%Y")
CAS <- "Corporación Autónoma Regional de Santander"; CORPONOR <- "Corporación Autónoma Regional de la Frontera Nororiental"
CORPORINOQUIA <- "Corporación Autónoma Regional de la Orinoquía"; CRC <- "Corporación Autónoma Regional del Cauca"
MADS25 <- "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2025/10/06/pr_mads_0021aj_2025.pdf"
note_mads <- "Fuente: proyecto de resolución del Minambiente (publicado en redjurista, 2025; el formato lleva fecha 17-02-2025) que prorroga las zonas de protección y desarrollo de los recursos naturales de la Resolución 1814 de 2015 y reporta la fase de la ruta de declaratoria de cada polígono; es un proyecto, no la resolución final. El mismo documento lista polígonos de CDMB, Codechocó, Cortolima, Corpoguajira, Corponariño y Corpocaldas para sus lotes. "

new <- tribble(
  ~candidate_id, ~authority, ~area_name_in_source, ~other_names, ~departments, ~municipalities, ~proposed_category, ~process_type,
  ~phase_stated, ~phase_stated_date, ~status_guess, ~evidence_passage, ~source_url, ~source_type, ~source_date, ~notes,
  ~evidence_tier, ~earliest_evidence_date, ~latest_evidence_date,
  "WEB-CAS-01", CAS, "bosque seco del cañón del río Chicamocha", "área de bosque seco del Cañón de Chicamocha; DRMI (figura descartada)", "Santander",
    "Molagavita; San José de Miranda", "Distrito Regional de Manejo Integrado", "Nueva declaratoria",
    "Ruta de declaratoria contratada en 2023-2025 (SECOP); la CAS descartó declararlo por ahora (29/11/2026)", "29/11/2026", "detenido o archivado",
    "El bosque seco del cañón del río Chicamocha, ubicado entre los municipios de Molagavita y San José de Miranda, no será declarado por ahora como área protegida bajo la figura de Distrito Regional de Manejo Integrado (DRMI). La Corporación Autónoma Regional de Santander, CAS, comunicó la decisión [...] «debido a la falta de apropiación por parte de las comunidades locales y a la percepción nada favorable sobre estas figuras de preservación».",
    "https://www.vanguardia.com/santander/2026/11/29/la-cas-descarta-declarar-area-protegida-el-bosque-seco-del-canon-del-chicamocha/", "noticia", "29/11/2026",
    paste0("Mejor ejemplo hasta ahora de un área con ruta iniciada y no declarada. SECOP (contratos de la CAS del 25/05/2023 al 27/11/2025, copia en data/raw/stage4f/secop/cas_p6dx-8zbt.csv; ", s_cas$url, "): «REALIZAR LA RUTA PARA LA DECLARATORIA DE AREAS PROTEGIDAS DEL SINAP PARA LA DECLARATORIA DEL AREA DE BOSQUE SECO DEL CAÑON DE CHICAMOCHA UBICADA EN LOS MUNICIPIOS DE MOLAGAVITA Y SAN JOSE DE MIRANDA» (más interventoría). El estudio técnico concluyó que sí es pertinente conservar el área. Solo hallé esta nota de prensa sobre la decisión; falta el documento oficial de la CAS. No es el DRMI Bosques Secos del Chicamocha de Corpoboyacá (HUM-05)."),
    "A", "25/05/2023", "29/11/2026",
  "WEB-CORPONOR-01", CORPONOR, "Reserva Forestal Protectora Jurisdicciones", "polígono 24 (zonas de protección Res. 1125 de 2021)", NA, NA, "Reserva Forestal Protectora Regional", NA,
    "Aprestamiento (polígono 24, 9.706,59 ha); Corponor sugiere excluirlo de la ruta", "2025", "detenido o archivado",
    "Corponor manifestó que, en atención a las condiciones sociales, prediales e institucionales presentes en su jurisdicción, los polígonos 24 (Reserva Forestal Protectora Jurisdicciones) y 40 (PNR Almorzadero Este) no contarían actualmente con los elementos necesarios para continuar en la ruta de declaratoria, sugiriendo su exclusión del proceso. [...] en el caso del Polígono 24, se advierte una alta resistencia social frente a las restricciones normativas asociadas a la figura de Reserva Forestal Protectora y la ausencia de un mecanismo jurídicamente viable para su migración a una categoría de manejo más flexible, como un DRMI",
    MADS25, "acuerdo/resolución", "2025",
    paste0(note_mads, "Fase de la ruta: aprestamiento (tabla de 2025; en 2023 y antes figuraba con la ruta abierta). El MADS no decidió aún la exclusión en este texto. El proyecto no dice departamento ni municipios (Corponor = Norte de Santander); la categoría sale del nombre."),
    "A", "2023", "2025",
  "WEB-CORPONOR-02", CORPONOR, "PNR Almorzadero este", "polígono 40 (zonas de protección Res. 1125 de 2021)", NA, NA, "Parque Natural Regional", NA,
    "Aprestamiento (polígono 40, 31.295,97 ha); Corponor sugiere excluirlo de la ruta", "2025", "detenido o archivado",
    "[...] los polígonos 24 (Reserva Forestal Protectora Jurisdicciones) y 40 (PNR Almorzadero Este) no contarían actualmente con los elementos necesarios para continuar en la ruta de declaratoria, sugiriendo su exclusión del proceso. [...] en el Polígono 40, la transformación del régimen predial —al pasar de predios baldíos a predios con titularidad privada—, así como los conflictos sociales relacionados con la delimitación del páramo de Almorzadero, han impedido [...]",
    MADS25, "acuerdo/resolución", "2025",
    paste0(note_mads, "No se encontró un PNR Almorzadero en RUNAP (hay que confirmarlo con Corponor). El proyecto no dice departamento ni municipios (el páramo de Almorzadero está entre Norte de Santander y Santander: sin verificar)."),
    "A", "2023", "2025",
  "WEB-CORPONOR-03", CORPONOR, "área de Cerro Mono", NA, "Norte de Santander", "Cúcuta; Tibú", NA, NA,
    "Fases I (preparación) y II (aprestamiento) conforme a la hoja de ruta de la Resolución 1125 de 2015", "12/11/2020", "posiblemente estancado",
    paste0(s_cmono$desc),
    s_cmono$url, "SECOP", "12/11/2020",
    "Contrato de prestación de servicios de Corponor (SECOP I, valor 3.750.000 COP); copia en data/raw/stage4f/secop/corponor_f789-7hwg.csv. No hallé más evidencia ni declaratoria posterior; no está en RUNAP. La categoría no se dice. Falta confirmar con Corponor si el proceso sigue.",
    "A", "12/11/2020", "12/11/2020",
  "WEB-CORPORINOQUIA-01", CORPORINOQUIA, "Cerro Zamaricote", "polígono 14 (zonas de protección Res. 1125 de 2021)", NA, NA, NA, NA,
    "Aprestamiento (polígono 14, 15.690,61 ha; requiere consulta previa)", "2025", "en proceso",
    "Fila de la tabla de avance de la ruta (no es cita textual): N.º 14, Corporinoquia, Cerro Zamaricote, fase de la ruta: Aprestamiento, área actual 15.690,61 ha, requiere consulta previa. La Resolución 1109 de 2023 aumentó su área de 14.357,95 a 15.520,97 ha.",
    MADS25, "acuerdo/resolución", "2025",
    paste0(note_mads, "Una ficha de la ANH (resultado de búsqueda, no descargada) dice que Corporinoquia adelanta el proceso y que el polígono puede cambiar; una versión habla de un Distrito de Manejo Integrado: sin verificar. Departamento y municipios no dichos (probablemente Casanare: sin verificar)."),
    "A", "2023", "2025",
  "WEB-CORPORINOQUIA-02", CORPORINOQUIA, "gran morichal de Paz de Ariporo", "morichales de Paz de Ariporo; 'baldío' de la sabana inundable de Casanare", "Casanare", "Paz de Ariporo", "Distrito Regional de Manejo Integrado", "Nueva declaratoria",
    "Se inició la ruta de declaratoria; en 2018 se actualizaba la caracterización", "16/11/2018", "posiblemente estancado",
    "Corporinoquia y el Programa Riqueza Natural de USAID iniciaron la ruta para buscar una figura que permita su declaración como área protegida. [...] Por ahora se está actualizando la ruta de declaratoria que comprende hacer una caracterización biótica, social y económica. [...] posiblemente en una categoría similar a la región de Cinaruco, en el Cravo Norte, un Distrito Regional de Manejo Integrado (DRMI).",
    "https://redprensaverde.org/?p=10070", "noticia", "16/11/2018",
    "La nota dice que un intento anterior de parque nacional fracasó por protestas de los pobladores y que también podría no declararse (acuerdos de conservación). No hallé evidencia posterior a 2018 ni declaratoria; no hay área con ese nombre en RUNAP (los dos 'Morichal' de RUNAP son RNSC). No sé si es el mismo proceso que Cerro Zamaricote.",
    "A", "16/11/2018", "16/11/2018",
  "WEB-CRC-01", CRC, "área protegida en el municipio de Piamonte (nombre no indicado)", NA, "Cauca", "Piamonte", NA, NA,
    "Fase de aprestamiento y declaratoria (contrato de febrero de 2023)", "16/02/2023", "en proceso",
    s_pia$desc,
    s_pia$url, "SECOP", "16/02/2023",
    paste0("El SECOP no da el nombre del área: 'area protegida' en Piamonte es la lectura de la fuente (la columna de nombre queda para que la CRC la corrija). Otro contrato de la CRC (14-15/02/2023, ", "https://community.secop.gov.co/Public/Tendering/OpportunityDetail/Index?noticeUID=CO1.NTC.3997313", ") habla de 'apoyar en el proceso de declaratoria del área protegida ubicada en el municipio de Piamonte'. Contratos de 2024-2026 de la CRC apoyan 'el proceso de declaratoria de una área protegida' sin nombrarla (¿la misma?). Copia en data/raw/stage4f/secop/crc_*.csv."),
    "A", "14/02/2023", "16/02/2023",
  "WEB-CRC-02", CRC, "Área Protegida Santa Cruz de Golondro", "iniciativa de conservación de Golondro", "Cauca", "López de Micay", NA, NA,
    "Declarada (según un contrato de 2022: «nueva área declarada»); la CRC apoya la consolidación de la declaratoria y el plan de manejo", "18/10/2022", "desconocido",
    s_gol$desc,
    s_gol$url, "SECOP", "18/10/2022",
    paste0("Un contrato anterior (23/01/2022, ", s_gol0$url, ") habla de 'la declaratoria de la iniciativa de conservación de Golondro'. No está en RUNAP y no hallé el acto de declaratoria: puede ser un área declarada que falta en RUNAP y en el libro, o un territorio colectivo (fuera del alcance); sin verificar. El municipio sale del texto del contrato (cortado en la copia, 'López de Micay y partic...'). Copia en data/raw/stage4f/secop/crc_jbjy-vk9h.csv."),
    "A", "23/01/2022", "19/10/2022"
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
  "CORPONOR", "Corponor Cerro Mono Cúcuta Tibú declaratoria área protegida fase de aprestamiento", 10, 0, 1,
  "CAS", "CAS Santander bosque seco Cañón del Chicamocha Molagavita San José de Miranda declaratoria área protegida", 10, 1, 1,
  "CRC", "CRC Cauca Piamonte declaratoria área protegida regional aprestamiento", 17, 1, 1,
  "CRC", "CRC Golondro López de Micay área protegida declaratoria Santa Cruz de Golondro", 15, 0, 1,
  "CORPORINOQUIA", "Corporinoquia declaratoria áreas protegidas priorizadas Yopal ruta de declaratoria nueva área protegida", 17, 3, 1,
  "CORPOBOYACÁ", "Corpoboyacá ruta de declaratoria nueva área protegida proceso de declaratoria suspendido archivado", 19, 1, 0,
  "CORPONOR", "Corponor Plan de Acción 2020-2023 declaratoria nuevas áreas protegidas Norte de Santander Cerro Mono", 18, 2, 2,
  "CORPOBOYACÁ", "Corpoboyacá Plan de Acción Cuatrienal 2020-2023 declaratoria áreas protegidas meta nuevas áreas", 18, 0, 0,
  "CORPORINOQUIA", "Corporinoquia Plan de Acción 2020-2023 declaratoria de áreas protegidas morichales Yopal Casanare", 18, 0, 1,
  "CRC", "CRC Cauca Plan de Acción 2020-2023 declaratoria áreas protegidas regionales nuevas áreas priorizadas", 18, 1, 0,
  "CAS", "Corporación Autónoma Regional de Santander CAS Plan de Acción 2020-2023 declaratoria áreas protegidas ruta nuevas áreas", 18, 0, 0,
  "CORPOBOYACÁ", "Corpoboyacá declaratoria nuevo Distrito Regional de Manejo Integrado proceso en fase de aprestamiento consulta previa páramo propuesta área protegida Boyacá", 18, 0, 0,
  "CORPORINOQUIA", "Corporinoquia Cerro Zamaricote área protegida declaratoria Casanare", 16, 0, 0,
  "CRC", "Golondro iniciativa de conservación López de Micay Cauca CRC área protegida consejo comunitario", 16, 0, 0) |>
  mutate(date = d, .after = query)
append_unique(file.path(dir_int, "stage4f_search_log.csv"), q, c("authority", "query"))

r <- tribble(
  ~authority, ~name, ~reason, ~source_url,
  "CORPONOR", "DRMI Bosque Seco Tropical Sur - Pozo Azul (Cúcuta)", "Ya declarado: RUNAP 1554 (DRMI, INSCRITA); el contrato SECOP de 2019 era de monitoreo de fauna en el 'área a declarar'.", "https://www.contratos.gov.co/consultas/detalleProceso.do?numConstancia=19-13-9493117",
  "CORPONOR", "Contratos SECOP 2018-2020 de apoyo a 'la gestión para la declaratoria de áreas naturales / áreas protegidas' y a los POMCAS", "No nombran ninguna área; sin nombre no hay candidato (solo muestran que Corponor tenía personal dedicado a declaratorias).", "data/raw/stage4f/secop/corponor_f789-7hwg.csv",
  "CORPONOR", "Páramo de Santurbán (delimitación) y RFP de la Cuenca ... (Ocaña)", "Delimitación del páramo por el Minambiente y administración de una reserva ya existente: no son procesos de declaratoria nuevos.", "data/raw/stage4f/secop/corponor_f789-7hwg.csv",
  "CORPOBOYACÁ", "Cuchilla Mesa Alta", "La declaró Corpochivor y está en RUNAP 1557 (no es de Corpoboyacá).", "https://www.elespectador.com/ambiente/la-cuchilla-mesa-alta-la-nueva-area-protegida-de-boyaca-article-898001/",
  "CORPOBOYACÁ", "Contratos SECOP de Corpoboyacá (111 registros)", "Solo hablan de 'medidas de conservación en áreas protegidas declaradas'; ninguno nombra una ruta de declaratoria ni un área en proceso.", "data/raw/stage4f/secop/corpoboyaca_jbjy-vk9h.csv",
  "CORPORINOQUIA", "Estructuración de información de ecosistemas estratégicos para la declaratoria de áreas protegidas del municipio de Yopal (SECOP 2022)", "No nombra el área (puede ser Cerro Zamaricote: sin verificar); contratos de 2026 de apoyo a 'las áreas protegidas priorizadas' tampoco las nombran.", "data/raw/stage4f/secop/corporinoquia_jbjy-vk9h.csv",
  "CRC", "Declaratoria de 'una área protegida' (contratos SECOP 2024-2026) sin nombre", "No dicen el nombre ni el municipio (el de 2023 sí nombra Piamonte: WEB-CRC-01).", "data/raw/stage4f/secop/crc_jbjy-vk9h.csv",
  "CRC", "Planes de manejo de humedales de la Bota Caucana, POMIUAC y manglar, POF y PMA de microcuencas (SECOP)", "Fases de aprestamiento de planes de manejo u ordenación, no de una declaratoria de área protegida.", "data/raw/stage4f/secop/crc_jbjy-vk9h.csv",
  "CRC", "Áreas protegidas declaradas por la CVC en septiembre de 2026 (humedales de Bugalagrande, Andalucía y Tuluá; Córdoba y San Cipriano)", "Son de la CVC, no de la CRC (la búsqueda de CRC las trajo). Pista para el lote de la CVC: declaradas, posiblemente fuera de RUNAP y del libro.", "https://www.minambiente.gov.co/?p=87390"
)
append_unique(file.path(dir_int, "stage4f_rejected.csv"), r, c("authority", "name"))

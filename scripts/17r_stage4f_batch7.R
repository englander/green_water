# 17r_stage4f_batch7.R --------------------------------------------------------------------------------
# Stage 4F, Batch 7 (CORPOMOJANA, CORALINA, CORPOURABÁ, AMVA + urban authorities DAGMA, EPA Cartagena, SDA, Barranquilla Verde).
# Run order for the batch:
#   17d (SECOP) -> 17q (URLs) -> 17b (downloads) -> THIS SCRIPT -> 17_stage4f_authorities.R (authority list) -> 17c (checks).
# 1. Adds the four urban authorities (official names) to data/manual/stage4f_authority_acronyms.csv.
# 2. Logs the SECOP records that support a candidate in stage4f_downloads.csv (the saved copy is the CSV that 17d wrote).
# 3. Appends the candidates to data/intermediate/stage4f_candidates_found.csv (existing rows untouched).
#    example_override = "no" forces example_suitable = no (scope doubts or doubts about duplicates; standing rule of Part K).
# 4. Appends the batch's web queries to stage4f_search_log.csv and the rejected items to stage4f_rejected.csv.
# Run from the project root:  Rscript scripts/17r_stage4f_batch7.R

source("scripts/helpers.R")
d <- "22/12/2026"
read_chr <- \(p) read_csv(p, show_col_types = FALSE, col_types = cols(.default = col_character()), na = character())

# ---- 1. Urban authorities -----------------------------------------------------------------------------------
# Official names as they appear in SECOP (datos.gov.co) and in the authorities' own documents; the websites of DAGMA and SDA answered
# 403 to the scripted download, so their names were not confirmed on the sites themselves.
acr_path <- "data/manual/stage4f_authority_acronyms.csv"
acr <- read_chr(acr_path)
urban <- tribble(
  ~authority, ~acronym, ~alt_names,
  "Departamento Administrativo de Gestión del Medio Ambiente de Santiago de Cali", "DAGMA", "Dagma",
  "Establecimiento Público Ambiental de Cartagena", "EPA Cartagena", "EPA",
  "Secretaría Distrital de Ambiente de Bogotá", "SDA", "Secretaría de Ambiente",
  "Establecimiento Público Ambiental Barranquilla Verde", "Barranquilla Verde", "EPA Barranquilla Verde")
acr <- bind_rows(acr, urban |> filter(!acronym %in% acr$acronym))
write_excel_csv(acr, acr_path, na = "")

# ---- 2. Download log (SECOP rows) ---------------------------------------------------------------------------
dl_path <- file.path(dir_int, "stage4f_downloads.csv")
dl <- read_chr(dl_path)
hits <- read_csv(file.path(dir_int, "stage4f_secop_hits.csv"), show_col_types = FALSE, col_types = cols(.default = col_character())) |>
  mutate(desc = str_squish(coalesce(description, object)), day = substr(date, 1, 10))
secop <- function(file_pat, desc_pat, day = NULL) {
  h <- hits |> filter(str_detect(source_file, file_pat), str_detect(str_to_lower(stringi::stri_trans_general(desc, "Latin-ASCII")), desc_pat))
  if (!is.null(day)) h <- h |> filter(day == !!day)
  h <- h |> arrange(desc(str_detect(url, "isFromPublicArea")), url)
  stopifnot(nrow(h) >= 1)
  h[1, ]
}
s_mall18 <- secop("secop/barranquilla_verde_", "culminacion y elaboracion de los documentos tecnicos necesarios de declaratoria de la cienaga de mallorquin", "2018-10-31")
s_mall23 <- secop("secop/barranquilla_verde_", "culminacion de la fase 3 de la hoja de ruta para la eventual declaratoria", "2023-02-14")
s_zapal  <- secop("secop/corpomojana_",        "area a declarar como distrito de manejo integrado zapal el aguacate")
secop_rows <- bind_rows(s_mall18, s_mall23, s_zapal) |> distinct(url, .keep_all = TRUE)
ds <- str_extract(secop_rows$source_file, "[a-z0-9]{4}-[a-z0-9]{4}")
acr_s <- c(barranquilla_verde = "BARRANQUILLA VERDE", corpomojana = "CORPOMOJANA")[str_extract(secop_rows$source_file, "(?<=secop/)[a-z_]+(?=_[a-z0-9]{4}-)")]
dl_new <- tibble(original_url = secop_rows$url, authority_acronym = unname(acr_s),
                 final_url = paste0("https://www.datos.gov.co/resource/", ds, ".json"),
                 saved_file = secop_rows$source_file, text_file = NA_character_, http_status = "200", content_type = "text/csv",
                 accessed = d, n_chars = NA_character_,
                 note = "SECOP record from the open dataset on datos.gov.co (query by 17d_stage4f_secop.R); the saved CSV holds the row; the SECOP page itself was not downloaded")
dl <- bind_rows(dl, dl_new |> filter(!original_url %in% dl$original_url))
write_excel_csv(dl, dl_path, na = "")
cat("downloads log:", nrow(dl), "rows\n")

# ---- 3. Candidates ------------------------------------------------------------------------------------------
urls <- read_chr(file.path(dir_int, "stage4f_urls.csv"))$url
u <- \(pat) { x <- urls[str_detect(urls, fixed(pat))]; stopifnot(length(x) == 1); x }   # exact URL from the URL list
BV <- "Establecimiento Público Ambiental Barranquilla Verde"; AMVA <- "Área Metropolitana del Valle de Aburrá"
MOJ <- "Corporación para el Desarrollo Sostenible de la Mojana y del San Jorge"; DAG <- "Departamento Administrativo de Gestión del Medio Ambiente de Santiago de Cali"
MADS_MALL  <- u("DIAGNOSTICO-COMISIO")
MADS_TRIAN <- u("concep_241126_047062")
COLOMB     <- u("en-envigado-212-hectareas")
ELPAIS26   <- u("zanjon-del-burro-comunidad-concejales")
OCCID26    <- u("anuncian-continuidad-a-obras-en-calle-13")

new <- tribble(
  ~candidate_id, ~authority, ~area_name_in_source, ~other_names, ~departments, ~municipalities, ~proposed_category, ~process_type,
  ~phase_stated, ~phase_stated_date, ~status_guess, ~evidence_passage, ~source_url, ~source_type, ~source_date, ~notes,
  ~evidence_tier, ~earliest_evidence_date, ~latest_evidence_date, ~example_override,
  "WEB-BARRANQUILLAVERDE-01", BV, "Ciénaga de Mallorquín", "Mallorquín; Ciénaga de Mallorquín como área protegida", "Atlántico", "Barranquilla", "Distrito de Manejo Integrado", "Nueva declaratoria",
    "Ruta de declaratoria (Res. 1125 de 2015) con documentos técnicos desde 2018; 'fase 3 de la hoja de ruta para la eventual declaratoria' (contrato de 2023); polígono propuesto de 1.002,62 ha como DMI (mesa técnica 2024)", "07/05/2024", "en proceso",
    "Se presenta la línea de tiempo de la ruta de declaratoria [...] con un área propuesta de 1002, 62 Ha. [...] La categoría de área protegida propuesta y la delimitación del polígono es el DMI con una delimitación que supera las Has sobre las cuales Barranquilla verde tiene jurisdicción [...] se ha querido que CRA se vincule a través de comisión conjunta para proceder a la declaración conjunta, ésta se ha opuesto a la declaratoria; sin embargo, en el marco de la mesa con procuraduría, la CRA manifestó su intención de hacerlo.",
    MADS_MALL, "otro", "07/05/2024",
    paste0("Fuente principal: documento de diagnóstico de la Comisión Técnica Interdisciplinaria Ciénaga de Mallorquín (Minambiente, 2024; la copia guardada trae fotos y actas de 2024; la reunión que cita es del 07/05/2024). Segunda fuente, SECOP I del 31/10/2018 (", s_mall18$url, "): '", s_mall18$desc, "' (convenio 004 de 2017 con la Universidad del Atlántico). Tercera, SECOP II del 14/02/2023 (", s_mall23$url, "): '", s_mall23$desc, "'. El contrato del 31/12/2020 de la CRA para el plan de manejo de la ciénaga ya está en WEB-CRA-01 (tier C, 'desconocido'): este candidato es del mismo lugar pero con la autoridad que lidera la ruta (Barranquilla Verde). El documento dice que el polígono propuesto supera la jurisdicción de Barranquilla Verde y que la CRA se opuso a la declaratoria conjunta, aunque en 2024 manifestó su intención de unirse; el revisor puede decidir si se deja bajo una sola autoridad. No hay área con este nombre en RUNAP. Duda de alcance: ecosistema costero (ciénaga con manglares), no verifiqué la parte marina ni traslapes con territorios étnicos. example_suitable = no por la duda de jurisdicción y de duplicado con WEB-CRA-01."),
    "A", "31/10/2018", "07/05/2024", "no",
  "WEB-AMVA-01", AMVA, "Ampliación del Área de Recreación Humedal Trianón-La Heliodora-Cerro Tutelar", "Cerro Tutelar (Envigado); AR Humedal Trianón-La Heliodora", "Antioquia", "Envigado", "Área de recreación", "Ampliación",
    "Documento síntesis enviado al Instituto Humboldt para el concepto previo (radicado 30/11/2023); el Humboldt respondió con 9 observaciones (22/02/2024); el AMVA las estaba analizando (concepto Minambiente 26/11/2024)", "26/11/2024", "en proceso",
    "Mediante el Radicado 202304400029782 del 30 de noviembre de 2023, el Área Metropolitana del Valle de Aburrá (AMVA), envió Documento Síntesis para que el Instituto de Investigaciones Biológicas Alexander Von Humboldt (IIB AvH) emitiera el concepto previo, para la ampliación del Área de Recreación AR Humedal Trianón-La Heliodora-Cerro Tutelar.",
    MADS_TRIAN, "otro", "26/11/2024",
    paste0("Fuente: concepto del Minambiente radicado el 26/11/2024 (respuesta a una consulta del AMVA sobre los objetivos de conservación de un área ampliada). Antes: El Colombiano del 23/12/2019 (", COLOMB, "): 'Área Metropolitana anunció proceso de declaratoria del Cerro Tutelar como nueva área protegida urbana' (212,18 ha en la vereda El Vallano, Envigado; el secretario de Ambiente de Envigado dice que el AMVA haría 'los estudios correspondientes para la ampliación del área protegida ya existente'). Es la ampliación de un área ya declarada (AR Humedal Trianón-La Heliodora, plan de manejo Res. 1226 de 2019): 17c puede marcarla como posible coincidencia con el área declarada, que no es nueva. Los municipios los dice la nota de prensa (Envigado), no el concepto. example_suitable = no (ampliación de un área ya declarada)."),
    "A", "23/12/2019", "26/11/2024", "no",
  "WEB-CORPOMOJANA-01", MOJ, "Distrito de Manejo Integrado Zapal El Aguacate", "Zapal El Aguacate", NA, "Guaranda", "Distrito de Manejo Integrado", "Nueva declaratoria",
    "Información predial del 'área a declarar' como DMI (contrato 066 de 2018, SECOP I)", "10/10/2018", "posiblemente estancado",
    s_zapal$desc, s_zapal$url, "SECOP", "10/10/2018",
    paste0("Contrato 066 de 2018 de Corpomojana (SECOP I, cargado el 10/10/2018; copia en data/raw/stage4f/secop/corpomojana_f789-7hwg.csv), por $531.520. La fuente solo dice el municipio (Guaranda); el departamento (Sucre) lo sé por la ubicación de la jurisdicción de Corpomojana, no por la fuente, así que lo dejé en blanco. Sin evidencia posterior a 2018 y sin área con este nombre en RUNAP (Corpomojana solo tiene RFP Bosque de Santa Inés, declarada el 04/09/2015 por Acuerdo 05). Una búsqueda web no encontró nada más sobre este zapal. Los 'zapales' son humedales de la Depresión Momposina; no verifiqué el traslape con territorios colectivos. El registro de SECOP figura 'Convocado' y 'Sin Adjudicar' (el contrato no se firmó según el dato guardado), así que no es seguro que la ruta haya avanzado: example_suitable = no."),
    "A", "10/10/2018", "10/10/2018", "no",
  "WEB-DAGMA-01", DAG, "Reserva Ecológica Distrital Cuenca Media del Río Lili", "Reserva Ecológica Distrital Cuenca Media del Río Lili; Zanjón del Burro (sector)", "Valle del Cauca", "Cali", "Reserva ecológica distrital", "Nueva declaratoria",
    "Declarada por el Concejo de Cali (Acuerdo Municipal 0527 de 2021, según El País)", "06/07/2026", "desconocido",
    "El Zanjón del Burro hace parte de la Reserva Ecológica Distrital Cuenca Media del Río Lili, un corredor ambiental protegido mediante el Acuerdo Municipal 0527 de 2021.",
    ELPAIS26, "noticia", "06/07/2026",
    paste0("ÁREA DECLARADA QUE FALTA EN RUNAP Y EN EL LIBRO (regla de la Parte F: se añade como fila; example_suitable = no). El País (06/07/2026) dice que el Acuerdo 0527 de 2021 la protege y que la CVC precisó que 'la declaratoria de la reserva corresponde al Dagma'. Las páginas del DAGMA (cali.gov.co) respondieron 403 a la descarga y no se guardaron; la superficie que dan los resultados de búsqueda (252 ha) no se confirmó en una copia guardada, por eso no la uso. Sin área con este nombre en RUNAP. Ver WEB-DAGMA-02 (polígono de casi 300 ha del Zanjón del Burro en proceso de declaratoria en diciembre de 2026): puede ser una ampliación o el mismo proceso."),
    "A", "06/07/2026", "06/07/2026", "no",
  "WEB-DAGMA-02", DAG, "Zanjón del Burro (polígono de casi 300 hectáreas)", "Zanjón del Burro; humedal Zanjón del Burro", "Valle del Cauca", "Cali", NA, "Nueva declaratoria",
    "Proceso de declaratoria como área protegida; el proyecto de acuerdo iba al comité de acuerdo de la Alcaldía para avales jurídico, financiero y técnico y luego al Concejo", "14/12/2026", "en proceso",
    "La funcionaria precisó que desde el 2018 se trabaja en la iniciativa de declarar como área protegida un polígono de casi 300 hectáreas del Zanjón. Hoy el proyecto será presentado al comité de acuerdo de la Alcaldía y se esperan los avales jurídico, financiero y técnico para que pueda concretarse y ser llevado a debate al Concejo Distrital.",
    OCCID26, "noticia", "14/12/2026",
    paste0("El Occidente (el título del resultado de búsqueda dice 14/12/2026; la copia guardada muestra la fecha de consulta). La funcionaria no se nombra en el pasaje; es del DAGMA según el contexto de la nota (no verificado). Es probable que sea la misma zona de WEB-DAGMA-01 (El País 2026 dice que el Zanjón del Burro ya hace parte de la reserva del Acuerdo 0527 de 2021); no sé si es una ampliación, una nueva declaratoria o el mismo proceso, por eso example_suitable = no. Sin área con este nombre en RUNAP."),
    "A", "14/12/2026", "14/12/2026", "no"
)

# 17c matched the AMVA ampliación to nothing (the name has extra words), but the workbook already has the Humboldt row 'Trianon - Heliodora'
# (AMVA, no RUNAP code): flag it by hand (AMVA-01 was re-appended once, before any review entry existed).
new <- new |> mutate(force_match = if_else(candidate_id == "WEB-AMVA-01", "el libro ya tiene la fila 'Trianon - Heliodora' del AMVA (Humboldt, sin código RUNAP): la ampliación es del área declarada AR Humedal Trianón-La Heliodora", NA_character_))

path <- file.path(dir_int, "stage4f_candidates_found.csv")
found <- read_csv(path, show_col_types = FALSE, col_types = cols(.default = col_character()))
found <- bind_rows(found, new |> filter(!candidate_id %in% found$candidate_id) |> mutate(across(everything(), as.character)))
write_excel_csv(found, path, na = "")
cat(nrow(found), "candidates in", path, "\n")

# ---- 4. Search log and rejected -----------------------------------------------------------------------------
append_unique <- function(path, new, key) {
  old <- read_chr(path)
  out <- bind_rows(old, new |> mutate(across(everything(), as.character)) |> filter(!do.call(paste, new[key]) %in% do.call(paste, old[key])))
  write_excel_csv(out, path, na = "")
  cat(path, ":", nrow(out), "rows (", nrow(out) - nrow(old), "new )\n")
}
# counts are the results returned by the search tool (approximate, +-1) and the pages saved and read
q <- tribble(
  ~authority, ~query, ~n_results_returned, ~n_results_downloaded_and_read, ~n_candidates_found,
  "CORPOURABÁ", "Corpourabá plan de acción 2024-2027 nuevas áreas protegidas declaratoria", 17, 0, 0,
  "CORPOURABÁ", "Corpourabá área protegida declaratoria proceso Urabá DRMI nueva área consejo directivo acuerdo", 16, 0, 0,
  "CORPOURABÁ", "Corpourabá informe de gestión plan de acción institucional áreas protegidas declaratoria ruta fase aprestamiento", 18, 1, 0,
  "CORPOURABÁ", "Corpourabá declaratoria Distrito Regional de Manejo Integrado o Parque Natural Regional Urabá nueva área protegida (extended)", 9, 1, 0,
  "CORPOMOJANA", "Corpomojana declaratoria área protegida ruta declaratoria Mojana", 16, 1, 0,
  "CORPOMOJANA", "Corpomojana plan de acción áreas protegidas declaratoria ciénagas Mojana nueva área protegida regional", 17, 1, 0,
  "CORPOMOJANA", "Distrito Manejo Integrado Zapal El Aguacate Guaranda Corpomojana declaratoria", 17, 0, 1,
  "CORALINA", "Coralina declaratoria nueva área protegida San Andrés ruta declaratoria Resolución 1125", 17, 2, 0,
  "CORALINA", "Coralina plan de acción áreas protegidas declaratoria Old Point Cayos Bolívar West View nueva área regional", 18, 0, 0,
  "AMVA", "Área Metropolitana del Valle de Aburrá declaratoria área protegida proceso nuevas áreas protegidas", 18, 3, 1,
  "AMVA", "Área Metropolitana del Valle de Aburrá Cerro Tutelar declaratoria área protegida resolución metropolitana", 19, 0, 0,
  "DAGMA", "DAGMA Cali declaratoria área protegida ruta de declaratoria humedal", 17, 2, 0,
  "DAGMA", "Concejo de Cali aprobó declaratoria Reserva Ecológica Distrital Cuenca Media del Río Lili DAGMA", 17, 1, 1,
  "DAGMA", "Zanjón del Burro declaratoria área protegida Cali DAGMA acuerdo concejo", 17, 2, 1,
  "EPA Cartagena", "EPA Cartagena declaratoria área protegida distrital ruta de declaratoria", 17, 2, 0,
  "SDA", "Secretaría Distrital de Ambiente Bogotá declaratoria área protegida ruta de declaratoria Resolución 1125 de 2015", 19, 0, 0,
  "SDA", "Secretaría Distrital de Ambiente Bogotá declaratoria nueva área protegida páramo alto andino Reserva Distrital proceso", 18, 1, 0,
  "Barranquilla Verde", "Barranquilla Verde Ciénaga de Mallorquín declaratoria área protegida manglares", 10, 2, 1,
  "Barranquilla Verde", "Establecimiento Público Ambiental Barranquilla Verde nombre oficial autoridad ambiental urbana", 18, 0, 0,
  "Barranquilla Verde", "Mallorquín hoja de ruta declaratoria área protegida Barranquilla Verde fase 3 convenio 2023", 18, 0, 0) |>
  mutate(date = d, .after = query)
append_unique(file.path(dir_int, "stage4f_search_log.csv"), q, c("authority", "query"))

r <- tribble(
  ~authority, ~name, ~reason, ~source_url,
  "CORALINA", "Área marina protegida de los Cayos del Norte (Quitasueño, Serrana, Serranilla, Roncador; propuesta de DNMI)", "Mayoritariamente marina (regla de exclusión) y de ámbito nacional: la propuesta es de Minambiente y PNN con apoyo de Coralina (1 de diciembre de 2026). No es un proceso de la autoridad regional; si procede, es tema del Lote 8 (PNN).", u("patria-milagro-anuncia"),
  "CORALINA", "Nuevas áreas regionales de Coralina (Cayo Bolívar, West View u otras)", "Ninguna fuente nombra un proceso regional nuevo; los PNR Old Point, Johnny Cay y The Peak y el AMP Seaflower ya están declarados (RUNAP). SECOP: 711 contratos, ninguno de declaratoria.", "data/raw/stage4f/secop/coralina_jbjy-vk9h.csv",
  "CORPOURABÁ", "Contratos SECOP de 'procesos de declaratoria, ampliación y manejo de áreas protegidas' (03/09/2026 y 07/09/2026)", "No nombran ningún área (pista abierta: Corpourabá sabrá qué declaratoria o ampliación adelanta en 2026).", "data/raw/stage4f/secop/corpouraba_p6dx-8zbt.csv",
  "CORPOURABÁ", "DRMI Serranía de Abibe, DRMI Ensenada de Rionegro, PNR Manglares del Atrato, DCS Peque, DRMI Alto del Insor", "Ya declaradas (resultados de búsqueda; en RUNAP).", "https://runap.parquesnacionales.gov.co/area-protegida/412",
  "CORPOURABÁ", "Informe de gestión 2022: 'exploración de nuevas áreas' (monitoreo de agua)", "No es una declaratoria: son nuevas áreas de la red de monitoreo del recurso hídrico.", u("Informe-de-Gestion-2022-rev"),
  "CORPOMOJANA", "Área Arqueológica Protegida del Sistema Hidráulico Prehispánico del Bajo San Jorge y La Mojana (ICANH, 2026; CORPOMOJANA y CVS participan)", "Figura cultural del ICANH, no una área protegida del SINAP ni un proceso de la ruta de Corpomojana.", "https://www.elheraldo.co/colombia/2026/08/01/colombia-declara-como-area-arqueologica-protegida-al-sistema-hidraulico-prehispanico-de-la-mojana/",
  "AMVA", "Copacabana: 'área protegida libre de fauna silvestre en cautiverio' (2021)", "Declaratoria de zona libre de fauna en cautiverio, no un área protegida del SINAP.", u("nueva-area-protegida-en-copacabana"),
  "AMVA", "SECOP 2021-2026: contratos de planes de manejo y gestión de las áreas protegidas 'declaradas por la Entidad' (70 registros)", "Todos son de áreas ya declaradas; ninguno de declaratoria nueva. Pista abierta: proceso en Itagüí (Minambiente 2019, resultado de búsqueda, no leído).", "data/raw/stage4f/secop/amva_jbjy-vk9h.csv",
  "BARRANQUILLA VERDE", "SECOP 14-16/09/2026: 'actividades de aprestamiento, revisión y actualización del diagnóstico y formulación del plan de manejo ambiental' (texto truncado en la copia)", "El texto guardado no dice de qué área ni si es declaratoria; probablemente la misma Ciénaga de Mallorquín (WEB-BARRANQUILLAVERDE-01).", "data/raw/stage4f/secop/barranquilla_verde_jbjy-vk9h.csv",
  "SDA", "SECOP 2018-2020: contratos de 'declaratoria de nuevas áreas protegidas de ecosistemas de páramo y alto andino en el Distrito Capital', 'corredores ecológicos de ronda' y '100 ha' para declaratoria", "No nombran el área (pista abierta: la SDA sabrá cuáles; 2019-2020, sin evidencia posterior en SECOP).", "data/raw/stage4f/secop/sda_jbjy-vk9h.csv",
  "SDA", "PEDM Arborizadora Alta (declaratoria ordenada a la SDA; suspendida por el Consejo de Estado según un resultado de búsqueda)", "No pude confirmarlo en una copia guardada (las normas de Sisjur y el anexo de la SDP no se descargaron con texto). Pista abierta para revisar a mano.", "https://www.alcaldiabogota.gov.co/sisjur/normas/Norma1.jsp?i=68662",
  "SDA", "Páramo de Sumapaz: protección de 682 ha (marzo 2026)", "Adquisición de predios con la EAAB, no una declaratoria.", u("bogota-protege-682"),
  "EPA Cartagena", "Varadero (corales)", "Es del proceso de Cardique (WEB-CARDIQUE-01, Lote 6); el POT lo trata con otra figura. El EPA Cartagena no tiene contratos de área protegida en SECOP II (2.586 contratos, ninguno con 'protegida').", u("2024/07/PLAN-DE-ACCION"),
  "DAGMA", "Humedales de Cali (plan de manejo, Res. 4123.0.21.055 de 2018), nueva área protegida de Jamundí (CVC)", "Planes de manejo de humedales existentes; la declaratoria de Jamundí es de la CVC (ver Lote 4).", u("valle-consolida-proteccion-de-humedales")
)
append_unique(file.path(dir_int, "stage4f_rejected.csv"), r, c("authority", "name"))

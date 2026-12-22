# 17t_stage4f_batch8.R --------------------------------------------------------------------------------
# Stage 4F, Batch 8 (PNN and MADS). Run order for the batch:
#   17d (SECOP: PNN, MADS) -> 17s (URLs) -> 17b (downloads) -> THIS SCRIPT -> 17_stage4f_authorities.R (authority list) -> 17c (checks).
# 1. Appends the candidates to data/intermediate/stage4f_candidates_found.csv (existing rows untouched).
#    example_override = "no" forces example_suitable = no (standing rule of Part K: doubt -> no).
# 2. Appends the batch's web queries to stage4f_search_log.csv and the rejected items to stage4f_rejected.csv.
# The SECOP hits for PNN and MADS (1,346 rows, 70 of them about declaratoria / ampliación) name no area that is not
# already in the workbook, so no SECOP record supports a candidate and the downloads log gets no SECOP rows.
# Run from the project root:  Rscript scripts/17t_stage4f_batch8.R

source("scripts/helpers.R")
d <- "22/12/2026"
read_chr <- \(p) read_csv(p, show_col_types = FALSE, col_types = cols(.default = col_character()), na = character())

urls <- read_chr(file.path(dir_int, "stage4f_urls.csv"))$url
u <- \(pat) { x <- urls[str_detect(urls, fixed(pat))]; stopifnot(length(x) == 1); x }   # exact URL from the URL list
PNN <- "Parques Nacionales Naturales de Colombia"
CDA <- "Corporación para el Desarrollo Sostenible del Norte y el Oriente Amazónico"
RENDICION <- u("Rendicion-de-Cuentas-Junio-18")
WB_CDA    <- u("P144271-5c83d4cc")
MONGABAY  <- u("colombia-tendra-nueve-areas-protegidas-nuevas-2018/")
FSD       <- u("fundacionsantodomingo.org/noticias/nuevas-areas-protegidas")

cda_name <- read_chr("data/manual/stage4f_authority_acronyms.csv") |> filter(acronym == "CDA") |> pull(authority)
stopifnot(length(cda_name) == 1); CDA <- cda_name

new <- tribble(
  ~candidate_id, ~authority, ~area_name_in_source, ~other_names, ~departments, ~municipalities, ~proposed_category, ~process_type,
  ~phase_stated, ~phase_stated_date, ~status_guess, ~evidence_passage, ~source_url, ~source_type, ~source_date, ~notes,
  ~evidence_tier, ~earliest_evidence_date, ~latest_evidence_date, ~example_override,
  "WEB-PNN-01", PNN, "Serranía de Perijá", "Serranía del Perijá; propuesta de parque nacional en el portafolio de nuevas áreas 2017-2018", "Cesar; La Guajira", NA, NA, "Nueva declaratoria",
    "Nombrada entre las nuevas áreas nacionales del portafolio (2017) y como proceso de declaratoria apoyado por PNN (2018); sin fase indicada", "06/2018", "posiblemente estancado",
    "Asimismo, presta apoyo en los procesos de declaratoria de Serranía de Perijá y Tochecito.",
    RENDICION, "otro", "06/2018",
    paste0("Fuente principal: rendición de cuentas de PNN de junio de 2018 (la copia no trae día; solo se sabe el mes). Segunda fuente: Mongabay (enero de 2017, ", MONGABAY, "), que lista la Serranía de Perijá entre las áreas nacionales por declarar: 'en Colombia aún forma parte de las tareas pendientes' (en Venezuela ya existe el Parque Nacional Sierra de Perijá). Tercera: Fundación Santo Domingo (", FSD, "): la alianza con PNN apoyó la ruta de declaratoria de diez iniciativas nuevas, entre ellas la Serranía del Perijá (Región Caribe). Departamentos: los pone la ubicación de la serranía y la Res. 630 de 2023 (polígono 4, Cesar y La Guajira), no la fuente principal. Desde 2015 hay un polígono 4 de la Serranía de Perijá en las zonas de protección temporal del Minambiente (Res. 630 de 2023, con informes de Corpocesar, no de PNN): ver WEB-CORPOCESAR-01. RUNAP ya tiene áreas regionales con este nombre (PNR Serranía del Perijá de Corpocesar, 1164; Cerro Pintao, 1156; DRMI 657; DCS 1654): no sé si el proceso nacional se fundió con los regionales; 17c lo marcará como posible coincidencia. example_suitable = no."),
    "B", "01/01/2017", "30/06/2018", "no",
  "WEB-CDA-03", CDA, "Distrito de Conservación de Suelos Bajo Guayabero", "DCS Bajo Guayabero", NA, NA, "Distrito de Conservación de Suelos", "Nueva declaratoria",
    "Ruta de declaratoria en implementación (avance lento por orden público; análisis de conectividad del SINCHI; verificación de tenencia con la ANT)", "27/09/2024", "en proceso",
    "Áreas protegidas y Declaratoria del distrito de conservación de suelos Bajo Guayabero: La CDA informó a la misión que sigue implementando la ruta declaratoria de esta área la cual es importante para garantizar la conectividad en el corredor Chiribiquete – Nukak. Sin embargo, los avances son lentos debido al orden público.",
    WB_CDA, "otro", "27/09/2024",
    paste0("Fuente: aide-mémoire de la misión de apoyo del Banco Mundial al proyecto GEF Corazón de la Amazonía (23 a 27/09/2024); la misma copia dice que el área 'aún no ha sido declarada'. Hallazgo del Lote 8: la copia estaba guardada desde el Lote 6 y no se había leído para este nombre. El documento no dice departamento ni municipios (el nombre apunta al río Guayabero, entre Guaviare y Meta: no lo escribí). En 2016 un documento de PNN ya lo mencionaba como DMI Ariari-Guayabero (Corpoamazonia), sin relación clara con este DCS. Sin área con este nombre en RUNAP. No revisé traslape con resguardos ni con PNN Serranía de La Macarena. Se trata de un área ajena al Lote 8 (PNN y MADS); la dejo para que el revisor decida."),
    "A", "27/09/2024", "27/09/2024", NA_character_
)
path <- file.path(dir_int, "stage4f_candidates_found.csv")
found <- read_csv(path, show_col_types = FALSE, col_types = cols(.default = col_character()))
found <- bind_rows(found, new |> filter(!candidate_id %in% found$candidate_id) |> mutate(across(everything(), as.character)))
write_excel_csv(found, path, na = "")
cat(nrow(found), "candidates in", path, "\n")

# ---- Search log and rejected ----------------------------------------------------------------------------
append_unique <- function(path, new, key) {
  old <- read_chr(path)
  out <- bind_rows(old, new |> mutate(across(everything(), as.character)) |> filter(!do.call(paste, new[key]) %in% do.call(paste, old[key])))
  write_excel_csv(out, path, na = "")
  cat(path, ":", nrow(out), "rows (", nrow(out) - nrow(old), "new )\n")
}
# counts are the results returned by the search tool (approximate, +-1) and the pages saved and read
q <- tribble(
  ~authority, ~query, ~n_results_returned, ~n_results_downloaded_and_read, ~n_candidates_found,
  "PNN", "Parques Nacionales Naturales proceso de declaratoria nueva área protegida suspendido archivado ruta declaratoria Resolución 1125 de 2015 portafolio", 17, 1, 0,
  "PNN", "Santuario de Flora Palmares de Tochecito declaratoria Parques Nacionales Tolima", 16, 3, 0,
  "PNN", "Parques Nacionales portafolio nuevas áreas 2026 ruta declaratoria Minambiente nuevas áreas protegidas nacionales Serranía de San Lucas Manacacías", 18, 4, 0,
  "PNN", "Selva de Matavén proceso declaratoria Parque Nacional Parques Nacionales ruta declaratoria estado", 10, 1, 0,
  "PNN", "Parques Nacionales Naturales \"nuevas áreas\" portafolio 2022 excluyó proyectos declaratoria Tochecito integridad ecológica áreas descartadas", 17, 0, 0,
  "PNN", "Parques Nacionales Naturales Colombia propuesta nuevo parque nacional proceso detenido archivado suspendido Serranía de los Churumbelos ampliación (extended)", 8, 0, 0,
  "PNN", "Parques Nacionales Naturales portafolio nuevas áreas protegidas priorizadas 2018 2022 lista Tochecito Cumaribo Manacacías Perijá Patía Arauca San Lucas (extended)", 9, 4, 1,
  "PNN", "ampliación Área Natural Única Los Estoraques Parques Nacionales proceso ampliación Ocaña La Playa Norte de Santander resolución", 17, 0, 0,
  "MADS", "Minambiente reserva forestal protectora nacional proceso declaratoria nueva 2026 Ministerio de Ambiente ruta declaratoria área protegida nacional Cordillera Beata Colinas y Lomas", 16, 2, 0) |>
  mutate(date = d, .after = query)
append_unique(file.path(dir_int, "stage4f_search_log.csv"), q, c("authority", "query"))

r <- tribble(
  ~authority, ~name, ~reason, ~source_url,
  "PNN", "Santuario de Flora Palmares de Tochecito", "Declarado por el Minambiente (Res. 0993 del 06/08/2026) y ya está en RUNAP (3478) y en el libro. Dato útil para la revisión: PNN lo había dejado fuera del portafolio en 2022 y reactivó la ruta en 2025-2026.", u("colombia-declara-el-santuario-de-flora-palmares-de-tochecito"),
  "PNN", "Ampliación del PNN Sierra Nevada de Santa Marta (consulta previa con pueblos Kogui y Arhuaco; SECOP 2018-2019 y 2022)", "Ya declarada: RUNAP 118 registra la Res. 0136 del 17/02/2023 (declara, reserva, delimita y alindera la ampliación); los informes de 2025 solo hacen seguimiento a los acuerdos de la consulta previa.", u("Informe_Primer_Semestre"),
  "PNN", "Ampliación del Área Natural Única Los Estoraques (portafolio 2021, 668 ha)", "Ya declarada: RUNAP 17 registra la Res. 0850 del 05/08/2022 y el área declarada pasó de 640 a 1.051 ha.", u("colombia-tendra-nuevas-areas-protegidas-pero-aun-hay-dudas"),
  "PNN", "Selva de Matavén (Res. 630 de 2023)", "Es parte del polígono 1 Selvas Transicionales de Cumaribo, que ya está en el libro (PNN-03); el proceso está suspendido desde noviembre de 2022 por la posición de la organización indígena regional.", "data/raw/stage4f/corpocesar/www_minambiente_gov_co_wp_content_uploads_2023_07_resolucion_0630_de_2_98950003.pdf",
  "PNN", "Ampliaciones de Chiribiquete y Malpelo, DNMI Cabo Manglares-Bajo Mira y Frontera, DNMI Yuruparí-Malpelo, DNMI Cinaruco, PNN Serranía de Manacacías", "Ya declarados y en RUNAP (portafolio 2018 de la alianza PNN-Fundación Santo Domingo).", FSD,
  "PNN", "Ampliación del PNN Gorgona (estudios técnicos, 2018)", "Área mayoritariamente marina (regla de exclusión) y sin fuente posterior sobre el estado del proceso.", RENDICION,
  "PNN", "Procesos del portafolio actual: Serranía de San Lucas, Selvas Transicionales de Cumaribo, Ecosistemas Secos del Patía, Sabanas y Humedales de Arauca, ampliaciones de Chingaza, Tatamá y Acandí", "Ya están en el libro (filas PNN-01 a PNN-08, Etapa 3); el informe de gestión 2025-2026 de PNN confirma los mismos 5 procesos y 3 ampliaciones.", u("INFORME-DE-G"),
  "PNN", "SECOP 2018-2026: 70 contratos de PNN y MADS sobre ruta de declaratoria y ampliación", "Genéricos (apoyo a la Subdirección de Gestión y Manejo, direcciones territoriales, convenios con ONG): solo nombran áreas ya en el libro, ya declaradas (Cinaruco, Manacacías, Tochecito, Acandí, SNSM) o un 'geoparque', que no es área protegida.", "data/raw/stage4f/secop/pnn_jbjy-vk9h.csv",
  "MADS", "Reserva Nacional Cordillera Beata, Colinas y Lomas y Cayos del Norte (áreas marinas nacionales)", "Marinas (regla de exclusión): Cordillera Beata declarada por la Res. 0672 de 2022; Colinas y Lomas y Cayos del Norte son propuestas marinas del Minambiente y PNN.", u("Resolucion-0672-de-2022"),
  "MADS", "Zonas de reserva de recursos naturales renovables (Sierra Nevada 'Corazón del mundo', Páramo de Almorzadero, bioma amazónico)", "Son reservas temporales o definitivas de recursos naturales, no procesos de la ruta de declaratoria de un área protegida. Los polígonos 1 a 6 de la Res. 630 de 2023 y los de los borradores de 2023 y 2025 ya están en el libro o en candidatos de Corponor, Corpocesar y otras autoridades.", u("2-Informe-FONAM"),
  "MADS", "Serranía La Lindosa - Angosturas II (RFPN, RUNAP 1386, en construcción) y Serranía El Capricho, Mirolindo y Cerritos (RFPN, RUNAP 3277)", "Ya están en RUNAP (y, por tanto, en el libro): no son candidatos nuevos.", "https://runap.parquesnacionales.gov.co/area-protegida/1386",
  "MADS", "Delimitación de 29.000 ha del complejo de páramo de Santurbán", "Delimitación de páramos, no declaratoria de un área protegida.", u("colombia-declara-el-santuario-de-flora-palmares-de-tochecito"),
  "MADS", "Geoparque de Colombia (SECOP 2019 de PNN)", "Figura de la UNESCO, no un área protegida del SINAP.", "data/raw/stage4f/secop/pnn_jbjy-vk9h.csv"
)
append_unique(file.path(dir_int, "stage4f_rejected.csv"), r, c("authority", "name"))

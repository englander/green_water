# 17p_stage4f_batch6.R --------------------------------------------------------------------------------
# Stage 4F, Batch 6 (CORPOCESAR, CDA, CARDIQUE, CORPAMAG, CORPOAMAZONIA). Run order for the batch:
#   17d (SECOP) -> 17o (URLs) -> 17b (downloads) -> THIS SCRIPT -> 17c (checks).
# 1. Logs the SECOP records that support a candidate in stage4f_downloads.csv (the saved copy is the CSV that 17d wrote).
# 2. Appends the candidates to data/intermediate/stage4f_candidates_found.csv (existing rows untouched).
#    Column example_override = "no" marks candidates with scope doubts (mostly marine, ethnic territories); 17c applies it.
# 3. Appends the batch's web queries to stage4f_search_log.csv and the rejected items to stage4f_rejected.csv.
# Evidence tiers and status rules: data/manual/stage4f_instructions.txt.
# Run from the project root:  Rscript scripts/17p_stage4f_batch6.R

source("scripts/helpers.R")
d <- "22/12/2026"
read_chr <- \(p) read_csv(p, show_col_types = FALSE, col_types = cols(.default = col_character()), na = character())

# ---- 1. Download log (SECOP rows) ---------------------------------------------------------------------------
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
s_sabana  <- secop("secop/cda_",           "acompanamiento tecnico en el proceso de declaratoria de un area protegida en ecosistemas de sabana", "2023-02-09")
s_sabana2 <- secop("secop/cda_",           "establecimiento de un area protegida en ecosistemas de sabana de flor", "2023-02-23")
s_periurb <- secop("secop/cda_",           "establecimiento de un area protegida en el casco periurbano", "2023-06-08")
s_urbano  <- secop("secop/cda_",           "establecimiento de un area protegida en el casco urbano", "2023-06-14")
s_varad   <- secop("secop/cardique_",      "declaratoria de varadero", "2026-11-27")
s_marcos  <- secop("secop/corpamag_",      "area protegida marino-costera en el distrito de santa marta", "2026-11-19")
s_sanjuan <- secop("secop/corpoamazonia_", "fase de preparacion de la ruta declaratoria establecida para la cuenca del rio san juan", "2018-12-10")
s_sanjua2 <- secop("secop/corpoamazonia_", "proyectada en la cuenca alta del rio san juan", "2019-09-09")
s_dcsac   <- secop("secop/corpoamazonia_", "declaratoria como areas protegidas en el distrito de conservacion de suelos y aguas del caqueta", "2018-11-02")
secop_rows <- bind_rows(s_sabana, s_sabana2, s_periurb, s_urbano, s_varad, s_marcos, s_sanjuan, s_sanjua2, s_dcsac) |> distinct(url, .keep_all = TRUE)
ds <- str_extract(secop_rows$source_file, "[a-z0-9]{4}-[a-z0-9]{4}")
acr <- c(cda = "CDA", cardique = "CARDIQUE", corpamag = "CORPAMAG", corpoamazonia = "CORPOAMAZONIA")[str_extract(secop_rows$source_file, "(?<=secop/)[a-z]+")]
dl_new <- tibble(original_url = secop_rows$url, authority_acronym = unname(acr),
                 final_url = paste0("https://www.datos.gov.co/resource/", ds, ".json"),
                 saved_file = secop_rows$source_file, text_file = NA_character_, http_status = "200", content_type = "text/csv",
                 accessed = d, n_chars = NA_character_,
                 note = "SECOP record from the open dataset on datos.gov.co (query by 17d_stage4f_secop.R); the saved CSV holds the row; the SECOP page itself was not downloaded")
dl <- bind_rows(dl, dl_new |> filter(!original_url %in% dl$original_url))
write_excel_csv(dl, dl_path, na = "")
cat("downloads log:", nrow(dl), "rows\n")

# ---- 2. Candidates ------------------------------------------------------------------------------------------
CESAR <- "Corporación Autónoma Regional del Cesar"; CDA <- "Corporación para el Desarrollo Sostenible del Norte y Oriente de la Amazonia"
CARDIQUE <- "Corporación Autónoma Regional del Canal del Dique"; CORPAMAG <- "Corporación Autónoma Regional del Magdalena"
AMAZ <- "Corporación para el Desarrollo Sostenible del Sur de la Amazonia"
R630  <- "https://www.minambiente.gov.co/wp-content/uploads/2023/07/RESOLUCION-0630-de-2023.pdf"
D2025 <- "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2025/06/19/pr_mads_0014aj_2025.pdf"
HERALDO16 <- "https://www.elheraldo.co/cesar/2016/12/20/declaran-25-000-hectareas-de-perija-como-parque-natural-312663/"
PNN15 <- "https://old.parquesnacionales.gov.co/portal/wp-content/uploads/2016/10/Presentaciones-temas-rendicion-cuentas-DTAM-linea-2.pdf"
UNI1026 <- "https://www.eluniversal.com.co/cartagena/2026/10/19/varadero-rumbo-a-convertirse-en-zona-de-preservacion-a-traves-del-pot/"
UNI0826 <- "https://www.eluniversal.com.co/cartagena/2026/08/02/corales-de-varadero-iniciativa-ciudadana-vigila-su-proteccion-en-cartagena/"
TIEMPO <- "https://www.eltiempo.com/vida/medio-ambiente/cartagena-avanza-en-la-proteccion-de-2-731-hectareas-del-arrecife-de-varadero-uno-de-los-mas-importantes-del-caribe-colombiano-3575909"
PNN_NOTE <- "El documento (informe de rendición de cuentas de la Dirección Territorial Amazonia de PNN, 2015, publicado en octubre de 2016; el PDF tiene dos columnas y el texto extraído las mezcla, por eso el pasaje es un fragmento) lista cinco zonas de importancia estratégica para declaratorias regionales en el piedemonte andino-amazónico. "

new <- tribble(
  ~candidate_id, ~authority, ~area_name_in_source, ~other_names, ~departments, ~municipalities, ~proposed_category, ~process_type,
  ~phase_stated, ~phase_stated_date, ~status_guess, ~evidence_passage, ~source_url, ~source_type, ~source_date, ~notes,
  ~evidence_tier, ~earliest_evidence_date, ~latest_evidence_date, ~example_override,
  "WEB-CORPOCESAR-01", CESAR, "Serranía de Perijá: polígono en la cuenca media y alta de los ríos Tucuy y Sororia", "Polígono 4 Serranía de Perijá (zona de protección, Res. 1628 de 2015); Serranía de los Motilones", "Cesar", "San Diego; Agustín Codazzi; Becerril; La Jagua de Ibirico; La Paz; Manaure", NA, "Nueva declaratoria",
    "Polígono definido para la declaratoria; Corpocesar 'no ha iniciado el proceso de desarrollo de la ruta declaratoria' (2023); en 2024-2025 busca apoyo técnico y financiero de ONG y de la Universidad Nacional", "06/07/2023", "en proceso",
    "Si bien la Corporación Autónoma Regional del Cesar – CORPOCESAR, no ha iniciado el proceso de desarrollo de la ruta declaratoria, tiene definido un polígono para la declaratoria en la cuenca media y alta de los ríos Tucuy y Sororia, y avanza en el relacionamiento con la Universidad Nacional sede La Paz, para suscribir un acuerdo específico.",
    R630, "acuerdo/resolución", "06/07/2023",
    paste0("Fuente: considerandos de la Resolución 630 de 2023 del Minambiente (prórroga de las zonas de protección de la Res. 1628 de 2015, polígono 4 Serranía de Perijá, departamentos de Cesar y La Guajira; los municipios listados son los del polígono completo, no del sector Tucuy-Sororia). Segunda fuente: proyecto de resolución del Minambiente del 19/06/2025 (", D2025, "): en 2024 Corpocesar buscó apoyo de una ONG para 'la declaratoria del área considerada por la Corporación como prioritaria' y presentó documentos técnicos el 13/02/2025 para la prórroga 2025-2027 'para terminar de correr la Ruta de declaratoria'. Tercera: El Heraldo 20/12/2016 (", HERALDO16, "): el director de Corpocesar dijo 'estamos trabajando para declaratoria de otras 30 mil [hectáreas] en lo que se conoce como la Serranía de los Motilones' (probablemente la misma zona; no lo dice). Los PNR Serranía del Perijá declarados en 2016 (Res. 021 y 030 de 2016) son otras áreas ya en RUNAP. El nombre es nuestra lectura de las fuentes; Corpocesar sabrá cómo lo llama."),
    "B", "20/12/2016", "19/06/2025", NA,
  "WEB-CDA-01", CDA, "área protegida en ecosistemas de Sabana de Flor de Inírida (Guainía)", "Sabanas de Inírida", "Guainía", NA, NA, "Nueva declaratoria",
    "Proceso de declaratoria / establecimiento de un área protegida (contratos de 2023, trabajo de campo y taller de conservación)", "09/02/2023", "en proceso",
    s_sabana$desc, s_sabana$url, "SECOP", "09/02/2023",
    paste0("Contrato de la CDA (SECOP I; copia en data/raw/stage4f/secop/cda_f789-7hwg.csv). Contratos relacionados del mismo año: 23/02/2023 '", s_sabana2$desc, "' (", s_sabana2$url, "); 25/05/2023 y 26/09/2023 técnico de campo 'en el marco de la declaratoria de un área protegida en el departamento del Guainía'; 25/10/2023 taller con una ESAL 'para la declaratoria de un área protegida' (sin nombre). Ninguna fuente dice la categoría ni los límites. Las sabanas de Inírida quedan en la Estrella Fluvial de Inírida (sitio Ramsar, Decreto 1275 de 2014, ya declarado por el Minambiente): no verifiqué si el área propuesta se traslapa con resguardos indígenas (duda de alcance para el revisor). Sin área con ese nombre en RUNAP."),
    "A", "09/02/2023", "25/10/2023", NA,
  "WEB-CDA-02", CDA, "área protegida en el casco periurbano / urbano del municipio de Inírida", NA, "Guainía", "Inírida", NA, "Nueva declaratoria",
    "Establecimiento de un área protegida (contratos de 2023)", "08/06/2023", "en proceso",
    s_periurb$desc, s_periurb$url, "SECOP", "08/06/2023",
    paste0("Contrato de la CDA (SECOP I). Otro contrato del 14/06/2023: '", s_urbano$desc, "' (", s_urbano$url, "). La fuente no da nombre. Puede ser el mismo proceso que WEB-CDA-01 (las sabanas de Flor de Inírida) o un proceso distinto; también hay en RUNAP un área de recreación 'De Cuatro Microcuencas del Municipio de Inírida' (RUNAP 539, de la CDA, registrada en 2015) que puede ser la misma zona. La CDA sabrá si son una, dos o tres áreas."),
    "A", "08/06/2023", "14/06/2023", "no",
  "WEB-CARDIQUE-01", CARDIQUE, "Varadero (nueva área marino-costera regional protegida)", "Corales de Varadero; arrecife de Varadero", "Bolívar", "Cartagena", "Área marino-costera regional protegida", "Nueva declaratoria",
    "Consulta previa con consejos comunitarios y una parcialidad indígena (desde 2025, según El Universal 02/08/2026; contrato SECOP del 27/11/2026)", "02/08/2026", "en proceso",
    "Esta iniciativa comprende alrededor de 27 kilómetros cuadrados y busca declarar a Varadero como área marino-costera regional protegida, incluyendo corales, manglares, pastos marinos y hasta elementos patrimoniales sumergidos y en superficie que están dentro del polígono.",
    UNI1026, "noticia", "19/10/2026",
    paste0("Cardique lidera el proceso (El Universal 19/10/2026 y 02/08/2026, ", UNI0826, "; El Tiempo 03/08/2026, ", TIEMPO, ": 2.731 ha). SECOP (27/11/2026 y 01/12/2026, ", s_varad$url, "): '", s_varad$desc, "'. El Universal dice que desde 2025 Cardique adelanta la consulta previa. DUDA DE ALCANCE para el revisor: es un área marino-costera (arrecife, bahía): probablemente más del 50 % marina (regla de exclusión), y la consulta previa incluye consejos comunitarios y una parcialidad indígena en el área de influencia (no está claro si hay traslape con territorios colectivos). example_suitable = no por esas dudas. El POT de Cartagena reconoce Varadero con otra figura (no es una categoría del SINAP)."),
    "A", "02/08/2026", "01/12/2026", "no",
  "WEB-CORPAMAG-01", CORPAMAG, "área protegida marino-costera en el Distrito de Santa Marta", NA, "Magdalena", "Santa Marta", NA, "Nueva declaratoria",
    "Ruta de declaratoria (Resolución 1125 de 2015): sistematización de los espacios participativos (contratos de noviembre de 2026)", "19/11/2026", "en proceso",
    s_marcos$desc, s_marcos$url, "SECOP", "19/11/2026",
    paste0("Contrato de Corpamag (SECOP II; copia en data/raw/stage4f/secop/corpamag_jbjy-vk9h.csv); segundo registro del 23/11/2026. La fuente no da nombre. DUDA DE ALCANCE: es marino-costera; no se sabe qué parte es marina (regla de exclusión: más del 50 %), ni si incluye territorios étnicos de la Sierra Nevada; example_suitable = no. Contexto: la memoria justificativa de la reserva temporal de la Sierra Nevada (Minambiente, 2026; data/raw/stage4f/corpamag/) dice que Corpamag no respondió a la convocatoria del 18/11/2025 ni a las solicitudes de información del 19/11/2025 y 16/02/2026 (sobre la Sierra Nevada, no sobre este proceso). Contratos de Corpamag de 2017-2019 de apoyo a 'la declaración, socialización, implementación y manejo de áreas protegidas' no nombran áreas."),
    "A", "19/11/2026", "23/11/2026", "no",
  "WEB-CORPOAMAZONIA-01", AMAZ, "área protegida regional de la cuenca (alta) del río San Juan", "San Juan; cuenca alta del río San Juan", "Putumayo", "Villagarzón; Orito", "Área protegida regional", "Nueva declaratoria",
    "Fase de preparación de la ruta declaratoria (contratos de 2018); aplicación de la ruta en la cuenca alta (contratos de 2019-2020)", "10/12/2018", "posiblemente estancado",
    s_sanjuan$desc, s_sanjuan$url, "SECOP", "10/12/2018",
    paste0("Contratos de Corpoamazonia (SECOP I; copia en data/raw/stage4f/secop/corpoamazonia_f789-7hwg.csv): 10/12/2018 (varios), 09/09/2019 (", s_sanjua2$url, ": 'aplicación de la ruta para la declaratoria de un área protegida proyectada en la cuenca alta del río San Juan', proyecto 1.2 del PAI 2020-2023) y 06/07/2020. Antes, ", PNN_NOTE, "San Juan es una de ellas: 'Mecaya-Sencella y San Juan (con ANDI-IAvH-SINCHI-CORPOAMAZONIA)' (", PNN15, "). Sin evidencia posterior a julio de 2020 ni área con este nombre en RUNAP (no leí el PAI 2024-2027). Verificar si el proceso se archivó."),
    "A", "01/10/2016", "06/07/2020", NA,
  "WEB-CORPOAMAZONIA-02", AMAZ, "Mecaya-Sencella", "Mecaya Sencella", NA, NA, "Área protegida regional", "Nueva declaratoria",
    "Zona de importancia estratégica para declaratoria regional (portafolio, 2015)", "01/10/2016", "posiblemente estancado",
    "Estas prioridades para declaratorias regionales se gestionan en diferentes escenarios: Mecaya-Sencella y San Juan (con ANDI-IAvH-SICHI-CORPOAMAZONIA), DCSAC (con CORPOAMAZONIA, Gobernación del Caquetá, Patrimonio Natural y ONG para el ordenamiento y plan de manejo del Distrito)",
    PNN15, "otro", "01/10/2016",
    paste0(PNN_NOTE, "Las otras: San Juan, DCSAC, Cerro Páramo Miraflores (ya declarado, RUNAP 614) y Bajo Caguán. Fecha de la fuente: el informe es de 2015 y el archivo está en una carpeta de octubre de 2016; uso 01/10/2016 como fecha aproximada. No hallé ningún otro documento sobre Mecaya-Sencella (departamento sin verificar; en la fuente solo se dice 'piedemonte andino-amazónico'). Es un área priorizada, no hay evidencia de que la ruta haya empezado."),
    "B", "01/10/2016", "01/10/2016", NA,
  "WEB-CORPOAMAZONIA-03", AMAZ, "Distrito de Conservación de Suelos y Aguas del Caquetá (DCSAC)", "DCSAC", "Caquetá", NA, "Distrito de Conservación de Suelos", "Nueva declaratoria",
    "Procesos de declaratoria como áreas protegidas (contrato de 2018)", "02/11/2018", "posiblemente estancado",
    s_dcsac$desc, s_dcsac$url, "SECOP", "02/11/2018",
    paste0("Contrato de Corpoamazonia (SECOP I). Antes (2015), el informe de PNN la lista como zona de importancia estratégica para declaratoria regional: 'DCSAC (con CORPOAMAZONIA, Gobernación del Caquetá, Patrimonio Natural y ONG para el ordenamiento y plan de manejo del Distrito)' (", PNN15, "). Puede ser que el DCSAC ya exista con otro nombre; no hay área con ese nombre en RUNAP. Sin evidencia posterior a 2018. El departamento lo dice la fuente."),
    "A", "01/10/2016", "02/11/2018", NA,
  "WEB-CORPOAMAZONIA-04", AMAZ, "Bajo Caguán", "zona del Bajo Caguán", "Caquetá", "Cartagena del Chairá", "Área protegida regional", "Nueva declaratoria",
    "Ruta de declaratoria en sus fases I y II (informe de 2015); procesos de declaratoria (contrato de 2018)", "01/10/2016", "posiblemente estancado",
    "[...] para abordar la ruta de declaratoria de áreas protegidas regionales en sus fases I y II, en el área priorizada para la conectividad regional entre los PNN Serranía de Chiribiquete y La Paya en el municipio de Cartagena del Chairá. Esta zona (Bajo Caguán) hace parte del portafolio de prioridades",
    PNN15, "otro", "01/10/2016",
    paste0("Informe de PNN (2015; fecha aproximada, ver WEB-CORPOAMAZONIA-02): ruta en fases I y II 'en el marco del Convenio 0210 de 2012 y el Acuerdo de cooperación CORPOAMAZONIA-GEF Corazón de Amazonia'. SECOP 02/11/2018 (", s_dcsac$url, "): contrato 'para apoyar los procesos de declaratoria como áreas protegidas en el Distrito de Conservación de Suelos y Aguas del Caquetá y en la zona del Bajo Caguán'. Una búsqueda web sugiere que un documento del proyecto GEF7 incluye Bajo Caguán entre áreas con plan de manejo formulado (no verificado en copia guardada). No hay área con ese nombre en RUNAP. Puede traslaparse con territorios colectivos o resguardos (no verificado)."),
    "A", "01/10/2016", "02/11/2018", NA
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
  "CORPOCESAR", "Corpocesar plan de acción 2024-2027 declaratoria nuevas áreas protegidas ruta de declaratoria Cesar", 15, 5, 1,
  "CORPOCESAR", "Corpocesar declaratoria área protegida Serranía de Perijá Motilones Tucuy Sororia ruta declaratoria", 17, 0, 0,
  "CDA", "CDA Guainía declaratoria área protegida sabana Inírida Corporación CDA ruta declaratoria", 20, 1, 2,
  "CDA", "CDA Corporación Norte y Oriente Amazónico plan de acción 2024-2027 declaratoria áreas protegidas Guainía Guaviare Vaupés nueva área protegida", 18, 1, 0,
  "CARDIQUE", "Cardique Varadero declaratoria área protegida Cartagena consulta previa Cardique nuevas áreas protegidas", 10, 3, 1,
  "CARDIQUE", "Cardique plan de acción 2024-2027 áreas protegidas declaratoria Canal del Dique nueva área protegida Bolívar Cardique consejo directivo", 19, 3, 0,
  "CORPAMAG", "Corpamag área protegida marino costera Santa Marta ruta de declaratoria Resolución 1125 de 2015 Magdalena", 17, 2, 1,
  "CORPAMAG", "Corpamag nueva área protegida declaratoria Magdalena Corpamag consejo directivo acuerdo parque natural regional proceso 2025 2026", 17, 3, 0,
  "CORPOAMAZONIA", "Corpoamazonia cuenca alta río San Juan Villagarzón Orito declaratoria área protegida regional ruta", 10, 2, 1,
  "CORPOAMAZONIA", "Corpoamazonia plan de acción institucional 2024-2027 Amazonia para el mundo nuevas áreas protegidas declaratoria Mecaya Sencella Bajo Caguán San Juan", 17, 0, 3,
  "CORPOAMAZONIA", "Corpoamazonia Mecaya Sencella área protegida declaratoria Putumayo Caquetá consejo directivo acuerdo", 10, 0, 0) |>
  mutate(date = d, .after = query)
append_unique(file.path(dir_int, "stage4f_search_log.csv"), q, c("authority", "query"))

r <- tribble(
  ~authority, ~name, ~reason, ~source_url,
  "CORPOAMAZONIA", "Distrito de Conservación de Suelos Serranía de los Churumbelos (Mocoa; SECOP 2020-2026: contratos de declaratoria, enlaces comunitarios, consulta previa del Cabildo Pastos San José del Pepino, plan de manejo en fase de aprestamiento)", "Ya declarado (Acuerdo 05 de noviembre de 2024; RUNAP 3347 DCS Serranía de los Churumbelos, Corpoamazonia, inscrita 12/06/2025).", "data/raw/stage4f/secop/corpoamazonia_jbjy-vk9h.csv",
  "CORPOAMAZONIA", "SIRAP Macizo (declaratoria del Sistema Regional de Áreas Protegidas, SECOP 2020-2026)", "Es un sistema regional de áreas protegidas, no un área.", "data/raw/stage4f/secop/corpoamazonia_jbjy-vk9h.csv",
  "CORPOAMAZONIA", "Cerro Páramo Miraflores (PNN 2015: zona de importancia estratégica)", "Ya declarado: RUNAP 614 (PNR Páramo de Miraflores, CAM).", PNN15,
  "CORPOAMAZONIA", "Zona de Manejo Especial El Engaño-Tintín; pueblo Awá (Katsa Su); pueblo Cofán y otros cabildos (SECOP 2020)", "Territorios y planes de manejo de pueblos indígenas (resguardos); fuera de alcance, y no son procesos de la ruta de declaratoria.", "data/raw/stage4f/secop/corpoamazonia_f789-7hwg.csv",
  "CDA", "Humedales de Mitú (PNN 2015: documento de declaratoria por ajustar en 2016 con el concepto del SINCHI)", "Ya está en el libro: fila HUM-15 (Humboldt, concepto previo; aprobada por el revisor como candidata en la Etapa D de Humboldt).", PNN15,
  "CDA", "Cuatro Cuencas de Inírida; Ramsar Estrella Fluvial de Inírida", "Ya declaradas / registradas: RUNAP 539 (De Cuatro Microcuencas del Municipio de Inírida) y sitio Ramsar (Decreto 1275 de 2014, no es un área protegida regional).", PNN15,
  "CDA", "RFP La Lindosa, Cerritos-Mirolindo, Aguabonita (PNN 2015: prioritarias para declarar)", "Autoridad nacional: RUNAP tiene RFP nacionales 'Serranía La Lindosa - Angosturas II' (en construcción) y 'Serranía El Capricho, Mirolindo y Cerritos' (inscrita), ambas del Minambiente; no son de la CDA. 'Aguabonita' sin área en RUNAP, pero la fuente no dice qué autoridad la lidera (texto mezclado).", PNN15,
  "CDA", "Paisaje cultural (declaratoria del Paisaje Cultural, SECOP 2020); calendarios y señalización de áreas protegidas (2022)", "Declaratoria cultural, no de área protegida; divulgación de áreas ya existentes.", "data/raw/stage4f/secop/cda_f789-7hwg.csv",
  "CDA", "Plan de manejo de la Serranía La Lindosa (CDA Guaviare, La Silla Vacía)", "Plan de manejo de un área ya declarada, no una declaratoria nueva.", "https://www.lasillavacia.com/silla-amazonia/amazonia-en-breve/en-coordinacion-con-indigenas-cda-alista-plan-de-manejo-de-la-lindosa/",
  "CORPOCESAR", "Complejo Cenagoso de Zapatosa (SECOP 2021, 2024; Acuerdo 001 de 18/12/2019)", "Ya declarado y en RUNAP (1511, DRMI, Corpamag con Corpocesar); los contratos son de implementación y socialización del plan de manejo.", "https://www.elheraldo.co/magdalena/2019/12/19/firman-declaratoria-de-la-cienaga-de-zapatosa-como-area-protegida-688456/",
  "CORPOCESAR", "PNR Los Besotes (SECOP 2025: espacios previos de consulta previa para actualizar el plan de manejo)", "Ya declarado (RUNAP 752); es la actualización de un plan de manejo.", "data/raw/stage4f/secop/corpocesar_jbjy-vk9h.csv",
  "CORPOCESAR", "Microcuenca río Tocaimo (SECOP 2019: 'Fase I (aprestamiento) y Fase II (diagnóstico) del plan de manejo ambiental de la microcuenca')", "Es un plan de manejo de microcuenca (ordenamiento de cuenca), no la ruta de declaratoria de un área protegida.", "https://www.contratos.gov.co/consultas/detalleProceso.do?numConstancia=19-15-9759565",
  "CORPOCESAR", "PNR Serranía del Perijá y Cerro Pintao/Serranía del Perijá (2016)", "Ya declarados (Res. 021 y 030 de 2016 de Corpocesar; Res. 32 de 2016 de Corpoguajira); en RUNAP.", HERALDO16,
  "CORPOCESAR", "Otras 'áreas prioritarias del SIDAP Cesar' (centro y sur del departamento, 2016; portafolio SIDAP, 2023-2025)", "Ninguna fuente las nombra; sin nombre no hay candidato. Pista abierta: Corpocesar tiene un portafolio de áreas prioritarias en el SIDAP Cesar.", R630,
  "CARDIQUE", "Contratos SECOP con 'parque natural regional' (planes de manejo de áreas ya declaradas)", "Áreas ya declaradas; el único contrato de declaratoria es Varadero (candidato).", "data/raw/stage4f/secop/cardique_jbjy-vk9h.csv",
  "CARDIQUE", "Reserva temporal / zonas de protección del Minambiente en el Golfo del Darién y Santuario Acandí (proyecto de resolución 16/02/2026 y 23/04/2026)", "Son del Minambiente y PNN (Chocó), no de Cardique.", "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2026/04/23/pr_mads_0015aj_2026.pdf",
  "CORPAMAG", "Reserva temporal de la Sierra Nevada de Santa Marta (Res. 0280 de 2026) y zonas de protección de la Sierra Nevada", "Medida del Minambiente, no un proceso de Corpamag.", "https://acmineria.com.co/wp-content/uploads/2026/03/Memoria-Justificativa-Area-de-Reserva-Temporal-Santa-Marta_V10marzo.pdf",
  "CORPAMAG", "SECOP 2017-2019: apoyo a la Oficina de Planeación en 'la declaración, socialización, implementación y manejo de áreas protegidas'", "No nombra ningún área. Pista abierta: Corpamag sabrá qué áreas proponía en 2017-2019.", "data/raw/stage4f/secop/corpamag_f789-7hwg.csv"
)
append_unique(file.path(dir_int, "stage4f_rejected.csv"), r, c("authority", "name"))

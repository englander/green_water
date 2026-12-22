# 17l_stage4f_batch4.R --------------------------------------------------------------------------------
# Stage 4F, Batch 4 (CORPOCALDAS, CVC, CARDER, CRQ, CORNARE). Run order for the batch:
#   17d (SECOP) -> 17k (URLs) -> 17b (downloads) -> THIS SCRIPT -> 17c (checks).
# 1. Logs the SECOP records that support a candidate in stage4f_downloads.csv (the saved copy is the CSV that 17d wrote).
# 2. Appends the candidates to data/intermediate/stage4f_candidates_found.csv (existing rows untouched).
# 3. Appends the batch's web queries to stage4f_search_log.csv and the rejected items to stage4f_rejected.csv.
# Evidence tiers and status rules: data/manual/stage4f_instructions.txt.
# Run from the project root:  Rscript scripts/17l_stage4f_batch4.R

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
s_chili <- secop("secop/cvc_", "complejo de p.ramo chili-barrag.n", "2020-09-23")
s_chili2 <- secop("secop/cvc_", "consulta previa para la declaratoria de un .rea protegida p.blica en el municipio de sevilla", "2021-10-08")
s_pance <- secop("secop/cvc_", "ampliaci.n del distrito regional de manejo integrado - drmi de pance", "2021-08-06")
s_bat   <- secop("secop/cvc_", "complejo de los humedales asociados al r.o cauca en los municipios de andaluc.a", "2021-07-02")
s_ven22 <- secop("secop/cvc_", "quebrada el venado", "2022-11-16")
s_ven24 <- secop("secop/cvc_", "quebrada el venado", "2024-11-29")
s_ord   <- secop("secop/cvc_", "quebrada ordo.ez", "2024-11-29")
s_amu   <- secop("secop/carder_", "alto amurrup", "2025-07-28")
s_mar   <- secop("secop/corpocaldas_", "p.ramo de las mar.as", "2018-12-18")
secop_rows <- bind_rows(s_chili, s_chili2, s_pance, s_bat, s_ven22, s_ven24, s_ord, s_amu, s_mar) |> distinct(url, .keep_all = TRUE)
ds <- str_extract(secop_rows$source_file, "[a-z0-9]{4}-[a-z0-9]{4}")
acr <- c(cvc = "CVC", carder = "CARDER", corpocaldas = "CORPOCALDAS")[str_extract(secop_rows$source_file, "(?<=secop/)[a-z]+")]
dl_new <- tibble(original_url = secop_rows$url, authority_acronym = unname(acr),
                 final_url = paste0("https://www.datos.gov.co/resource/", ds, ".json"),
                 saved_file = secop_rows$source_file, text_file = NA_character_, http_status = "200", content_type = "text/csv",
                 accessed = d, n_chars = NA_character_,
                 note = "SECOP record from the open dataset on datos.gov.co (query by 17d_stage4f_secop.R); the saved CSV holds the row; the SECOP page itself was not downloaded")
dl <- bind_rows(dl, dl_new |> filter(!original_url %in% dl$original_url))
write_excel_csv(dl, dl_path, na = "")
cat("downloads log:", nrow(dl), "rows\n")

# ---- 2. Candidates ------------------------------------------------------------------------------------------
CORPOCALDAS <- "Corporación Autónoma Regional de Caldas"; CVC <- "Corporación Autónoma Regional del Valle del Cauca"
CARDER <- "Corporación Autónoma Regional de Risaralda"
MADS25 <- "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2025/10/06/pr_mads_0021aj_2025.pdf"
MIN26 <- "https://www.minambiente.gov.co/primeras-areas-protegidas-de-la-patria-milagro-2-580-hectareas/"

new <- tribble(
  ~candidate_id, ~authority, ~area_name_in_source, ~other_names, ~departments, ~municipalities, ~proposed_category, ~process_type,
  ~phase_stated, ~phase_stated_date, ~status_guess, ~evidence_passage, ~source_url, ~source_type, ~source_date, ~notes,
  ~evidence_tier, ~earliest_evidence_date, ~latest_evidence_date,
  "WEB-CORPOCALDAS-01", CORPOCALDAS, "Área Corozal", "polígono 11 (zonas de protección Res. 1125 de 2021)", NA, NA, NA, NA,
    "Declaratoria (fase III; polígono 11, 1.938,40 ha); siguiente paso: reunión con la comunidad y presentación al Consejo Directivo", "2025", "en proceso",
    "Corpocaldas, polígono 11 Área Corozal (fase: declaratoria). Siguiente paso: 'Realizar reunión con comunidad y presentación al Consejo Directivo.' [2023, otro proyecto:] 'Frente al rediseño del polígono 11 Área Corozal a ser declarada como área protegida, la corporación informó que en mayo 17 de 2022 se recibió concepto previo favorable del Instituto Alexander von Humboldt; [...] algunos de los cuales han mostrado no estar de acuerdo con la declaratoria, en especial desde el gremio de productores de aguacate y piscícola.'",
    MADS25, "acuerdo/resolución", "2025",
    "Fuente: proyecto de resolución del Minambiente (redjurista, 2025) que prorroga las zonas de protección y desarrollo de los recursos naturales de la Resolución 1814 de 2015 y reporta la fase de la ruta de cada polígono; es un proyecto, no la resolución final. El pasaje de 2023 es del proyecto pr_mads_0011aj_2023.pdf (copia en data/raw/stage4f/corponor/); la Res. 1125 de 2021 (copia en data/raw/stage4f/corpocaldas/) ya lo listaba en fase de declaratoria (1.913,91 ha). El área pasó de 1.913,32 a 1.938,40 ha. Concepto previo favorable del Humboldt recibido el 17/05/2022 (dato de la Corporación en el proyecto de 2023; no está en la lista de Humboldt del libro). Municipio y departamento no dichos en las fuentes (Corpocaldas = Caldas). Sin área con este nombre en RUNAP.",
    "A", "2021", "2025",
  "WEB-CORPOCALDAS-02", CORPOCALDAS, "área protegida en el sector del Páramo de las Marías", "Páramo de las Marías", NA, NA, NA, NA,
    "Contrato para formular el documento técnico de soporte para la declaratoria (ruta, Res. 1125 de 2015)", "18/12/2018", "posiblemente estancado",
    s_mar$desc, s_mar$url, "SECOP", "18/12/2018",
    paste0("Contrato de Corpocaldas (SECOP I; copia en data/raw/stage4f/secop/corpocaldas_f789-7hwg.csv). No hallé evidencia posterior de declaratoria (ni en RUNAP ni en los proyectos del Minambiente de 2023 y 2025, que solo listan el Área Corozal para Corpocaldas). Un contrato de 31/12/2020 de Corpocaldas apoya 'la participación social en los procesos de la declaratoria de las áreas protegidas' en el marco de la Res. 1125 (sin nombre; ", secop("secop/corpocaldas_", "participaci.n social en los procesos la declaratoria", "2020-12-31")$url, "). Municipios y departamento no dichos en la fuente (Corpocaldas = Caldas)."),
    "A", "18/12/2018", "31/12/2020",
  "WEB-CVC-01", CVC, "complejo de páramo Chili-Barragán", "páramo Chili-Barragán, municipio de Sevilla", "Valle del Cauca", "Sevilla", NA, NA,
    "Aplicar la ruta de declaratoria de un área protegida pública y formular el plan de manejo (contrato de 2020); socialización de la consulta previa (contrato de octubre de 2021)", "23/09/2020", "posiblemente estancado",
    s_chili$desc, s_chili$url, "SECOP", "23/09/2020",
    paste0("Contrato de la CVC (SECOP II; copia en data/raw/stage4f/secop/cvc_*.csv). Segunda fuente: contrato de la CVC del 08/10/2021 'para realizar socialización de las acciones a concertar en la consulta previa para la declaratoria de un área protegida pública en el municipio de Sevilla' (", s_chili2$url, "). No hallé evidencia posterior ni área en RUNAP en Sevilla (Valle del Cauca). No confundir con el DRMI Chili Bosque Alto Andino Pijao (RUNAP 1142, CRQ, Quindío)."),
    "A", "23/09/2020", "08/10/2021",
  "WEB-CVC-02", CVC, "ampliación del DRMI de Pance", "ruta de declaratoria de áreas protegidas públicas del SIDAP Valle, ampliación del DRMI Pance (Cali)", "Valle del Cauca", "Cali", "Distrito Regional de Manejo Integrado", "Ampliación",
    "Aplicar la ruta de declaratoria para la ampliación del DRMI de Pance (contratos de agosto y octubre de 2021)", "06/08/2021", "posiblemente estancado",
    s_pance$desc, s_pance$url, "SECOP", "06/08/2021",
    paste0("Contrato de la CVC (SECOP II; el proceso se repite el 01/10/2021). Es una ampliación del DRMI Pance (RUNAP 1290, inscrita en el Registro); el RUNAP del shapefile no permite saber si la ampliación ya se declaró: comprobar contra las actas de RUNAP de Pance. Sin evidencia posterior encontrada."),
    "A", "06/08/2021", "01/10/2021",
  "WEB-CVC-03", CVC, "Distrito de Conservación de Suelos Complejo de Humedales Asociados al río Cauca en Bugalagrande, Andalucía y Tuluá (BAT)", "DCS BAT; complejo de humedales asociados al río Cauca", "Valle del Cauca", "Bugalagrande; Andalucía; Tuluá", "Distrito de Conservación de Suelos", "Nueva declaratoria",
    "Declarada por la CVC (28/09/2026; 1.882,29 ha; 20 humedales)", "28/09/2026", "desconocido",
    "La CVC declaró dos nuevas áreas protegidas [...]: el Distrito de Conservación de Suelos Complejo de Humedales Asociados al río Cauca en Bugalagrande, Andalucía y Tuluá (BAT), con una extensión de 1.882,29 hectáreas [...]. El nuevo Distrito de Conservación de Suelos BAT integra 20 cuerpos de agua.",
    MIN26, "noticia", "28/09/2026",
    paste0("ÁREA DECLARADA QUE FALTA EN RUNAP Y EN EL LIBRO (regla de la Parte F: se añade como fila; example_suitable = no). Comunicado del Minambiente; segunda fuente: El País (https://www.elpais.com.co/valle/cvc-y-gobernacion-del-valle-blindan-mas-de-2500-hectareas-de-humedales-y-bosques-en-tulua-y-buenaventura-2830.html). Sin número ni fecha del acuerdo del consejo directivo. Antecedente: contrato de la CVC del 02/07/2021 para 'la aplicación de la ruta de declaratoria de un área protegida para el complejo de los humedales asociados al río Cauca en los municipios de Andalucía, Bugalagrande y Tuluá' (", s_bat$url, ")."),
    "A", "02/07/2021", "28/09/2026",
  "WEB-CVC-04", CVC, "Distrito Regional de Manejo Integrado CCCORYSAN-Venado", "DRMI CCCORYSAN-Venado; Quebrada El Venado, vereda Santa Elena, Consejo Comunitario de Córdoba y San Cipriano", "Valle del Cauca", "Buenaventura", "Distrito Regional de Manejo Integrado", "Nueva declaratoria",
    "Declarado por la CVC (28/09/2026; 698,41 ha); antes, fase III de declaratoria y consulta previa (contrato de 29/11/2024)", "28/09/2026", "desconocido",
    "El Distrito Regional de Manejo Integrado (DRMI) CCCORYSAN-Venado, ubicado en el territorio colectivo del Consejo Comunitario de Comunidades Negras de Córdoba y San Cipriano, en Buenaventura, que comprende 698,41 hectáreas.",
    MIN26, "noticia", "28/09/2026",
    paste0("ÁREA DECLARADA QUE FALTA EN RUNAP Y EN EL LIBRO (example_suitable = no). ALCANCE POR DECIDIR: el área está dentro de un territorio colectivo de comunidades negras; la regla del proyecto excluye 'territorios colectivos' (aquí es un área protegida pública declarada por la CVC con consulta previa dentro del territorio, como el caso de Codechocó que se mantuvo; decide el revisor). Antecedentes SECOP: fase de preparación y aprestamiento, 16/11/2022 (", s_ven22$url, ") y fase III y consulta previa, 29/11/2024 (", s_ven24$url, "). Segunda fuente: El País (misma URL que WEB-CVC-03)."),
    "A", "16/11/2022", "28/09/2026",
  "WEB-CVC-05", CVC, "área protegida pública en el territorio del Consejo Comunitario de la Cuenca Baja del Río Calima, sector Quebrada Ordoñez", "Quebrada Ordoñez, Buenaventura", "Valle del Cauca", "Buenaventura", NA, NA,
    "Ruta de declaratoria, fase III (estructuración del plan de manejo y consulta previa), contratos de 2024 y 2025", "29/11/2024", "en proceso",
    s_ord$desc, s_ord$url, "SECOP", "29/11/2024",
    paste0("Contratos de la CVC (SECOP II; repetidos el 24/12/2024, 17/03/2025 y 14/05/2025). El nombre es descripción de la fuente (no hay nombre propuesto del área). ALCANCE POR DECIDIR: territorio colectivo del Consejo Comunitario de la Comunidad Negra de la Cuenca Baja del Río Calima (como WEB-CVC-04). No está en RUNAP."),
    "A", "29/11/2024", "14/05/2025",
  "WEB-CARDER-01", CARDER, "Alto Amurrupá", "ruta de declaratoria del Alto Amurrupá como área protegida regional", NA, NA, NA, NA,
    "Implementación de la ruta de declaratoria (convenio de julio de 2025 con una organización sin ánimo de lucro, WCS Colombia y el Consejo Comunitario de Santa Cecilia)", "28/07/2025", "en proceso",
    s_amu$desc, s_amu$url, "SECOP", "28/07/2025",
    "Convenio de la CARDER (SECOP II; copia en data/raw/stage4f/secop/carder_*.csv). ALCANCE POR DECIDIR: participa el Consejo Comunitario de Santa Cecilia (comunidad negra; no se sabe si el área está en su territorio colectivo). Una ficha AICOM de 2019-2020 (relcomlatinoamerica.net, no se pudo guardar: HTTP 404) describiría el 'AME Alto Amurrupá' como un área de manejo especial creada por acuerdo de la CARDER: no está en RUNAP y no la pude comprobar. Departamento y municipios no dichos en la fuente (Santa Cecilia queda en Risaralda: sin verificar).",
    "A", "28/07/2025", "28/07/2025"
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
  "CORPOCALDAS", "Corpocaldas Páramo de las Marías declaratoria área protegida Caldas", 19, 0, 1,
  "CORPOCALDAS", "Corpocaldas Corozal área protegida aguacate piscícola declaratoria consejo directivo", 18, 1, 1,
  "CORPOCALDAS", "Corpocaldas plan de acción 2024-2027 declaratoria nuevas áreas protegidas ruta", 16, 2, 0,
  "CARDER", "CARDER Alto Amurrupá área protegida regional declaratoria Risaralda", 19, 0, 1,
  "CARDER", "CARDER plan de acción 2024-2027 declaratoria nuevas áreas protegidas Risaralda ruta de declaratoria", 16, 1, 0,
  "CRQ", "CRQ Quindío plan de acción declaratoria nueva área protegida ruta de declaratoria", 18, 0, 0,
  "CORNARE", "Cornare plan de acción declaratoria nuevas áreas protegidas Páramo Maitama Sonsón DMI proceso", 18, 4, 0,
  "CORNARE", "Cornare ruta de declaratoria Cuenca del Río Claro área protegida Cornare", 10, 2, 0,
  "CVC", "CVC declaró nuevas áreas protegidas septiembre 2026 humedales Bugalagrande Andalucía Tuluá Córdoba San Cipriano", 18, 4, 2,
  "CVC", "CVC plan de acción 2024-2027 declaratoria áreas protegidas Cerbatana Chili-Barragán Sevilla Pance ampliación Serranía", 18, 0, 0) |>
  mutate(date = d, .after = query)
append_unique(file.path(dir_int, "stage4f_search_log.csv"), q, c("authority", "query"))

r <- tribble(
  ~authority, ~name, ~reason, ~source_url,
  "CVC", "Declaratoria de un área protegida en El Cairo, Versalles y El Dovio (SECOP 2018, con consulta previa a Dóxura y Taparo)", "Es el DRMI Serranía de Los Paraguas: declarado por el Acuerdo 59 del 26/12/2019 (RUNAP 1545, municipios El Cairo, El Dovio y Versalles).", "data/raw/stage4f/secop/cvc_jbjy-vk9h.csv",
  "CVC", "Isla Ají / río Naya (SECOP 2018-2020, ruta de declaratoria en el Consejo Comunitario del río Naya)", "Ya declarada: RUNAP 1780 (DRMI Isla Ají).", "data/raw/stage4f/secop/cvc_f789-7hwg.csv",
  "CVC", "Vereda Gamboa, Buenaventura (SECOP 2020, socialización de la propuesta de declaratoria)", "Ya declarada: RUNAP 3308 (DRMI de la Vereda Gamboa).", "data/raw/stage4f/secop/cvc_jbjy-vk9h.csv",
  "CVC", "Complejo de humedales y bosques secos inundables de Bocas del Palo, Jamundí (SECOP 2022)", "Ya declarado: RUNAP 3191 (DCS Bocas del Palo).", "data/raw/stage4f/secop/cvc_jbjy-vk9h.csv",
  "CVC", "Serranía de La Cerbatana, Calima El Darién (SECOP 2022 y 2023: ruta de declaratoria y plan de manejo, Res. 1125)", "Muy probablemente el DRMI Alto Calima, declarado por el Acuerdo 014 del 27/05/2024 en Calima El Darién (RUNAP 3219); un contrato de 2025 habla de la consulta previa de la declaratoria del DRMI Alto Calima. No hallé una fuente que diga que Cerbatana y Alto Calima son la misma área (sin verificar).", "data/raw/stage4f/secop/cvc_jbjy-vk9h.csv",
  "CVC", "Aplicación de la ruta de declaratoria en 'zonas de influencia de humedales en Jamundí y Yotoco' (SECOP 2021, 4.998 millones COP)", "No nombra el área; Jamundí corresponde probablemente a Bocas del Palo (ya declarado); sin nombre no hay candidato.", "data/raw/stage4f/secop/cvc_jbjy-vk9h.csv",
  "CVC", "Humedales urbanos de Cali, declaratoria como sitios Ramsar (SECOP 2025)", "Designación Ramsar, no un proceso de la ruta de declaratoria de áreas protegidas del SINAP.", "data/raw/stage4f/secop/cvc_jbjy-vk9h.csv",
  "CVC", "Contratos SECOP 2018-2026 de apoyo (abogados, SIG, comunicaciones) a 'procesos de declaratoria de áreas protegidas'", "No nombran ningún área; sin nombre no hay candidato.", "data/raw/stage4f/secop/cvc_jbjy-vk9h.csv",
  "CORNARE", "DMI Páramo de Vida Maitama, Sonsón (SECOP 2019: socialización del proceso de declaratoria)", "Ya declarado (Acuerdo 388 de 2019) y en RUNAP 1513.", "https://www.contratos.gov.co/consultas/detalleProceso.do?numConstancia=19-12-9630266",
  "CORNARE", "Ruta de declaratoria de la Cuenca Media del Río Claro (Cornare-Fundación Natura, convenio 001-2018)", "Es el DRMI Bosques, Mármoles y Pantágoras: identificado por el Acuerdo 395 del 26/09/2019, plan de manejo por el Acuerdo 417 de 2021 (RUNAP 'Bosques, Mármoles y Pantágoras').", "https://observatorioambiental.cornare.gov.co/wp-content/uploads/2025/07/2.-Acuerdo_417_2021_cornare.pdf",
  "CORNARE", "Contrato SECOP de 2019 'para el establecimiento de nuevas áreas protegidas en el componente de producción sostenible en el oriente' (Cornare)", "No nombra áreas; sigue como pista abierta. El Acuerdo 485 de 2026 (ajuste del Plan de Acción 2024-2027) dice que Cornare 'no tiene priorizada la declaratoria de nuevas áreas protegidas' y se enfoca en sus 21 áreas existentes: por eso no hay candidatos de Cornare.", "https://www.cornare.gov.co/Acuerdos/Acuerdo_485_2026.pdf",
  "CRQ", "Contratos SECOP 2018-2021 de apoyo a 'sistemas municipales de áreas protegidas (SIMAP)' y a áreas ya declaradas; contratos sobre quebradas La Florida, El Pauijil, Hojas Anchas y La Aldana (2019)", "Ninguno nombra un área en proceso de declaratoria (los de quebradas son estudios de factores ambientales sin mención de declaratoria). Las descargas de documentos de la CRQ (4 URL de crq.gov.co/download) dieron HTTP 403, por eso no se pudo leer su PAI.", "data/raw/stage4f/secop/crq_f789-7hwg.csv",
  "CARDER", "Ampliación del DCS Cuchilla del San Juan (18.265 ha, Mistrató y Pueblo Rico)", "Ampliación ya hecha: RUNAP lista la Cuchilla del San Juan (DCS) de CARDER.", "https://www.eltiempo.com/contenido-comercial/areas-protegidas-prioridad-para-las-car-719734",
  "CARDER", "Contratos SECOP de 2018-2025 de CARDER sobre 'declaratoria' (Paisaje Cultural Cafetero, fenómeno de El Niño)", "No son declaratorias de áreas protegidas.", "data/raw/stage4f/secop/carder_jbjy-vk9h.csv",
  "CORPOCALDAS", "Contratos SECOP de 2026 de apoyo a 'procesos de ampliación o declaratoria de áreas protegidas'", "No nombran áreas.", "data/raw/stage4f/secop/corpocaldas_jbjy-vk9h.csv",
  "CORPOCALDAS", "Plan de Acción 2024-2027 (cartilla y anexo S4G)", "Sin nombres de áreas por declarar en los textos guardados.", "https://corpocaldas2022.blob.core.windows.net/webadmin/file_Cartilla-_mLbUfaSZ.pdf"
)
append_unique(file.path(dir_int, "stage4f_rejected.csv"), r, c("authority", "name"))

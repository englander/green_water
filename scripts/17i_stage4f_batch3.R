# 17i_stage4f_batch3.R --------------------------------------------------------------------------------
# Stage 4F, Batch 3 (CDMB, CODECHOCÓ, CORTOLIMA, CORPOGUAJIRA, CORPONARIÑO). Run order for the batch:
#   17d (SECOP) -> 17h (URLs) -> 17b (downloads) -> THIS SCRIPT -> 17c (checks).
# 1. Marks as failed the CDMB "PDFs" that the site served as an HTML app shell (no usable copy) and logs the SECOP
#    records that support a candidate in stage4f_downloads.csv (the saved copy is the CSV that 17d wrote).
# 2. Appends the candidates to data/intermediate/stage4f_candidates_found.csv (existing rows untouched).
# 3. Appends the batch's web queries to stage4f_search_log.csv and the rejected items to stage4f_rejected.csv.
# Evidence tiers and status rules: data/manual/stage4f_instructions.txt.
# Run from the project root:  Rscript scripts/17i_stage4f_batch3.R

source("scripts/helpers.R")
d <- "21/12/2026"
read_chr <- \(p) read_csv(p, show_col_types = FALSE, col_types = cols(.default = col_character()), na = character())

# ---- 1. Download log ----------------------------------------------------------------------------------------
dl_path <- file.path(dir_int, "stage4f_downloads.csv")
dl <- read_chr(dl_path)
shell <- str_detect(dl$original_url, "cdmb\\.gov\\.co") & str_detect(dl$saved_file, "cdmb_gov_co") & dl$http_status == "200"
for (f in c(dl$saved_file[shell], dl$text_file[shell])) if (nzchar(f) && file.exists(f)) unlink(f)
dl$note[shell] <- "FAILED: the server answered 200 but sent the HTML shell of its new site, not the document (no usable copy; files deleted)"
dl$http_status[shell] <- "200 (HTML shell, not the document)"; dl$saved_file[shell] <- ""; dl$text_file[shell] <- ""; dl$n_chars[shell] <- ""
cat(sum(shell), "CDMB downloads marked as failed\n")

hits <- read_csv(file.path(dir_int, "stage4f_secop_hits.csv"), show_col_types = FALSE, col_types = cols(.default = col_character())) |>
  mutate(desc = str_squish(description), day = substr(date, 1, 10))
secop <- function(file_pat, desc_pat, day = NULL) {
  h <- hits |> filter(str_detect(source_file, file_pat), str_detect(str_to_lower(desc), desc_pat))
  if (!is.null(day)) h <- h |> filter(day == !!day)
  h <- h |> arrange(desc(str_detect(url, "isFromPublicArea")), url)
  stopifnot(nrow(h) >= 1)
  h[1, ]
}
s_leb  <- secop("secop/cdmb_",       "declaratoria de .rea protegida del ca.on del rio lebrija", "2019-05-21")
s_cd25 <- secop("secop/cdmb_",       "ruta para la declaratoria de un .rea protegida", "2025-02-19")
s_nat  <- secop("secop/cortolima_",  "fases i y ii de la ruta declaratoria", "2025-07-24")
s_comb <- secop("secop/cortolima_",  "ruta declaratoria de .reas protegidas que adelanta cortolima", "2019-08-02")
s_kag  <- secop("secop/corpoguajira_", "kagdzita", "2025-09-01")
s_cn17 <- secop("secop/corponarino_", "proceso de declaratoria de un area protegida a priorizar en la region andino-pacifico", "2017-11-24")
secop_rows <- bind_rows(s_leb, s_cd25, s_nat, s_comb, s_kag, s_cn17) |> distinct(url, .keep_all = TRUE)
ds <- str_extract(secop_rows$source_file, "[a-z0-9]{4}-[a-z0-9]{4}")
acr <- c(cdmb = "CDMB", cortolima = "CORTOLIMA", corpoguajira = "CORPOGUAJIRA", corponarino = "CORPONARIÑO")[str_extract(secop_rows$source_file, "(?<=secop/)[a-z]+")]
dl_new <- tibble(original_url = secop_rows$url, authority_acronym = unname(acr),
                 final_url = paste0("https://www.datos.gov.co/resource/", ds, ".json"),
                 saved_file = secop_rows$source_file, text_file = NA_character_, http_status = "200", content_type = "text/csv",
                 accessed = d, n_chars = NA_character_,
                 note = "SECOP record from the open dataset on datos.gov.co (query by 17d_stage4f_secop.R); the saved CSV holds the row; the SECOP page itself was not downloaded")
dl <- bind_rows(dl, dl_new |> filter(!original_url %in% dl$original_url))
write_excel_csv(dl, dl_path, na = "")
cat("downloads log:", nrow(dl), "rows\n")

# ---- 2. Candidates ------------------------------------------------------------------------------------------
CDMB <- "Corporación Autónoma Regional para la Defensa de la Meseta de Bucaramanga"; CODECHOCO <- "Corporación Autónoma Regional para el Desarrollo Sostenible del Chocó"
CORTOLIMA <- "Corporación Autónoma Regional del Tolima"; CORPOGUAJIRA <- "Corporación Autónoma Regional de la Guajira"
CORPONARINO <- "Corporación Autónoma Regional de Nariño"
MADS25 <- "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2025/10/06/pr_mads_0021aj_2025.pdf"
note_mads <- "Fuente: proyecto de resolución del Minambiente (redjurista, 2025; formato fechado 17-02-2025) que prorroga las zonas de protección y desarrollo de los recursos naturales de la Resolución 1814 de 2015 y reporta la fase de la ruta de declaratoria de cada polígono; es un proyecto, no la resolución final. La fase de 2021 y 2023 sale de la tabla del proyecto de 2023 (pr_mads_0011aj_2023.pdf, copia en data/raw/stage4f/corponor/). "

new <- tribble(
  ~candidate_id, ~authority, ~area_name_in_source, ~other_names, ~departments, ~municipalities, ~proposed_category, ~process_type,
  ~phase_stated, ~phase_stated_date, ~status_guess, ~evidence_passage, ~source_url, ~source_type, ~source_date, ~notes,
  ~evidence_tier, ~earliest_evidence_date, ~latest_evidence_date,
  "WEB-CDMB-01", CDMB, "Cañón Rio Lebrija", "polígono 47 (zonas de protección Res. 1125 de 2021); bosque seco del cañón del río Lebrija", NA, NA, NA, NA,
    "Aprestamiento (polígono 47, 1.857,53 ha); continuar la fase terminal de aprestamiento y formular el plan de manejo", "2025", "en proceso",
    "La CDMB informó que el polígono correspondiente al Cañón del Río Lebrija presentó ajustes en su extensión debido a la alta fragmentación del ecosistema de bosque seco secundario [...]. La CDMB delimitó una superficie de 1.857,53 hectáreas que conserva condiciones ecológicas relevantes [...]. Dificultades: la alta fragmentación de las coberturas de la tierra y los usos actuales como suelos urbanos y las actividades que desarrolla la comunidad en el territorio. Continuar fase terminal de aprestamiento y la actualización de la caracterización física del territorio y la fase de formulación y construcción del plan de manejo.",
    MADS25, "acuerdo/resolución", "2025",
    paste0(note_mads, "El área bajó de 3.912,80 a 1.857,53 ha entre 2021 y 2025. SECOP: contrato de la CDMB del 21/05/2019 de trabajo social 'para la declaratoria de área protegida del Cañón del río Lebrija; Cañón del río Chicamocha' (", s_leb$url, "); contratos de 2025 de la CDMB 'para implementar la ruta para la declaratoria de un área protegida' (sin nombre; p. ej. ", s_cd25$url, ") probablemente son este proceso o el de la microcuenca del río Tona (sin verificar). La fuente no dice municipios ni departamento (CDMB = Santander). No es el DCS Umpalá-Cañón del Chicamocha (RUNAP 1877, ya declarado)."),
    "A", "21/05/2019", "2025",
  "WEB-CDMB-02", CDMB, "Área protegida microcuenca Rio Tona", "polígono 49a (Núcleo El Quemado) y 49b (Núcleo Golondrinas)", NA, "Tona", NA, NA,
    "Aprestamiento (polígono 49 dividido en 49a, 1.966,63 ha, y 49b, 3.687,04 ha); continuar la fase terminal de aprestamiento y formular el plan de manejo", "2025", "en proceso",
    "La CDMB, en el marco de la ruta de declaratoria de áreas protegidas, informó que el polígono inicialmente identificado como Polígono 49 – Microcuenca Río Tona, con una superficie de 11.608,55 hectáreas, fue objeto de una revisión técnica y socioambiental detallada [...] identificó dos núcleos forestales que sí presentan viabilidad para su permanencia en la ruta de declaratoria [...]. Ambos núcleos [...] se localizan dentro del municipio de Tona.",
    MADS25, "acuerdo/resolución", "2025",
    paste0(note_mads, "El área bajó de 11.608,55 ha (2021) a 5.653,67 ha (2023) y 5.653,67 ha en dos núcleos (2025). El texto dice que los núcleos coinciden con predios del Acueducto Metropolitano de Bucaramanga. Municipio: Tona (el departamento no se dice en la fuente)."),
    "A", "2021", "2025",
  "WEB-CODECHOCO-01", CODECHOCO, "Relictos de Caoba de Juradó", "Relictos de Caoba de Juradó y Riosucio; polígono 3 (zonas de protección Res. 1125 de 2021)", "Chocó", "Juradó; Riosucio", NA, NA,
    "Aprestamiento (polígono 3, 124.751,71 ha); requiere consulta previa", "2025", "en proceso",
    "Codechocó: el polígono [...] correspondiente a los relictos de Caoba de Jurado, ubicado en los departamentos de Chocó en los municipios de Juradó y Riosucio, sustentan el aumento del polígono en la importancia ecológica de los bosques relictuales de caoba [...]. Dificultades: Problemas de orden público, el desarrollo de las consultas previas, ya que no hay antecedentes de áreas protegidas interétnicas en Colombia.",
    MADS25, "acuerdo/resolución", "2025",
    paste0(note_mads, "El área creció de 67.025,46 ha (2021 y 2023) a 124.751,71 ha (2025) y se propone el nombre 'Relictos de Caoba de Juradó y Riosucio'. Atención al alcance: el texto dice que comunidades negras e indígenas pidieron incluir sus territorios en el área protegida y que la propuesta sería interétnica; no es un territorio colectivo en sí, pero hay que decidir si entra. En 2023 la Corporación esperaba recursos del proyecto GEF Biocultural para iniciar el aprestamiento."),
    "A", "2021", "2025",
  "WEB-CORTOLIMA-01", CORTOLIMA, "Los Limones", "polígono 17 (zonas de protección Res. 1125 de 2021)", NA, NA, NA, NA,
    "Aprestamiento (polígono 17, 1.456,26 ha); sin avances y sin que se adelante el proceso (2023); 'se requiere retomar acciones' (2025)", "2025", "detenido o archivado",
    "2025: Propietarios de predios fuera del país y sin interés en contactar con la autoridad ambiental. Se requiere retomar acciones para el proceso, especialmente el contacto oficial con los propietarios ausentistas. 2023 (otro proyecto): A la fecha no se tienen avances en la misma y no se está adelantando el proceso en el marco de la resolución 1125 del 2015 del Ministerio de Ambiente y Desarrollo Sostenible.",
    MADS25, "acuerdo/resolución", "2025",
    paste0(note_mads, "El texto de 2023 es de pr_mads_0011aj_2023.pdf (tabla de dificultades). El polígono sigue en la zona de protección y en fase de aprestamiento desde 2021 sin cambio de área. No se dice municipio ni departamento; no hallé otra fuente sobre 'Los Limones' de Cortolima. Marcado 'detenido o archivado' porque la propia Corporación dijo en 2023 que no adelanta el proceso."),
    "A", "2021", "2025",
  "WEB-CORTOLIMA-02", CORTOLIMA, "nueva área protegida pública del bosque seco tropical en el municipio de Natagaima", "área de referencia de 3000 ha de bosque seco tropical", NA, "Natagaima", NA, "Nueva declaratoria",
    "Fases I y II de la ruta declaratoria (contrato de julio de 2025)", "24/07/2025", "en proceso",
    s_nat$desc, s_nat$url, "SECOP", "24/07/2025",
    paste0("Contrato de Cortolima (SECOP II, valor 407.316.532 COP; el proceso se repite el 29/08/2025); copia en data/raw/stage4f/secop/cortolima_*.csv. El objeto dice que también se apoya 'la constitución de una red de reservas de la sociedad civil' en el mismo lugar; el área protegida pública es la que cuenta aquí. El SECOP no da el nombre del área: 'nueva área protegida pública del bosque seco tropical en Natagaima' es la lectura de la fuente (la columna de nombre queda para que Cortolima la corrija). No está en RUNAP. Departamento no dicho en la fuente (Cortolima = Tolima)."),
    "A", "24/07/2025", "29/08/2025",
  "WEB-CORTOLIMA-03", CORTOLIMA, "áreas protegidas de la cuenca del río Combeima", "ruta declaratoria de áreas protegidas en la cuenca del Combeima y Cerro Machín", NA, "Ibagué", NA, NA,
    "Ruta declaratoria que adelanta Cortolima (contrato de agosto de 2019)", "02/08/2019", "posiblemente estancado",
    s_comb$desc, s_comb$url, "SECOP", "02/08/2019",
    "Contrato de Cortolima del 02/08/2019 (SECOP I, valor 15.960.000 COP); copia en data/raw/stage4f/secop/cortolima_f789-7hwg.csv. El Cerro Machín sí se declaró después (RFPR Machín, RUNAP 1844); la parte de la cuenca del Combeima no tiene área en RUNAP y no hallé evidencia posterior. El nombre es descripción de la fuente, no el nombre de un área concreta: Cortolima puede corregirlo.",
    "A", "02/08/2019", "02/08/2019",
  "WEB-CORPOGUAJIRA-01", CORPOGUAJIRA, "Bahía Honda - Hondita", "Bahías Honda y Hondita; polígono 41 (zonas de protección Res. 1125 de 2021)", NA, NA, NA, NA,
    "Declaratoria (fase III; polígono 41, 36.594,53 ha); falta terminar la consulta previa, el concepto de viabilidad de Invemar y la declaración", "2025", "en proceso",
    "Dificultad en concertar y llevar a cabo las reuniones de Consulta Previa con las comunidades que faltan del proceso; escasez de recursos económicos y logísticos en CORPOGUAJIRA para finalizar la consulta previa [...]. Remisión del Documento Síntesis al Instituto Invemar y obtención del concepto de viabilidad. Declaración del área protegida regional.",
    MADS25, "acuerdo/resolución", "2025",
    paste0(note_mads, "ALCANCE POR DECIDIR: la fuente no dice si el área es marina; el concepto de viabilidad lo da Invemar (instituto marino) y una página de Panorama Solutions que aparece en la búsqueda (https://panorama.solutions/es/node/5765, no se pudo guardar: HTTP 403) la describe como un área marina protegida regional que está en resguardo indígena Wayuu. Si es más del 50% marina o es territorio indígena, queda fuera del alcance. No hay área con este nombre en RUNAP. Departamento y municipios no dichos (La Guajira: sin verificar)."),
    "A", "2021", "2025",
  "WEB-CORPOGUAJIRA-02", CORPOGUAJIRA, "DRMI Kagdzita Bosque Seco", "área protegida regional en el sector de Dibulla", "La Guajira", "Dibulla", "Distrito Regional de Manejo Integrado", "Nueva declaratoria",
    "Documento síntesis y anexos técnicos en actualización y reformulación para la declaratoria (contrato de septiembre de 2025)", "01/09/2025", "en proceso",
    s_kag$desc, s_kag$url, "SECOP", "01/09/2025",
    paste0("Contrato de Corpoguajira (SECOP II, 35.000.000 COP; copia en data/raw/stage4f/secop/corpoguajira_*.csv). Segunda fuente (proyecto de resolución del Minambiente del 19/03/2024, copia en data/raw/stage4f/corponarino/, ", "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2024/03/19/pr_mads_0003aj_2024.pdf", "): 'CORPOGUAJIRA indicó que están adelantando la ruta declaratoria para un área protegida regional en el sector de Dibulla'. No es el DRMI Matua (declarado en 2025, otro candidato: WEB-CORPOGUAJIRA-03), aunque ambos están en Dibulla: sin verificar si se solapan. No está en RUNAP."),
    "A", "19/03/2024", "11/09/2025",
  "WEB-CORPOGUAJIRA-03", CORPOGUAJIRA, "DRMI Zona Costera de Humedales Matua", "DRMI Matua", "La Guajira", "Dibulla", "Distrito Regional de Manejo Integrado", "Nueva declaratoria",
    "Declarada: el consejo directivo aprobó la declaratoria (agosto de 2025)", "31/08/2025", "desconocido",
    "La Corporación Autónoma Regional de La Guajira (Corpoguajira) anunció una nueva área protegida en el municipio de Dibulla. El consejo directivo de esta autoridad ambiental aprobó la declaratoria del Distrito Regional de Manejo Integrado (DRMI) Zona Costera de Humedales Matua, que se ubica entre las cuencas de los ríos Tapias y Caño Lagarto, el mar Caribe y la Troncal del Caribe. El área protegida tiene 13.307,84 hectáreas de extensión.",
    "https://www.elespectador.com/ambiente/declaran-una-nueva-area-protegida-en-la-guajira/", "noticia", "31/08/2025",
    "ÁREA DECLARADA QUE FALTA EN RUNAP Y EN EL LIBRO (regla de la Parte F: se añade como fila; example_suitable = no). Sin número de acuerdo en la nota. Protege manglar, bosque seco, playas y lagunas; es costera pero la nota no da la parte marina: comprobar que no sea más del 50% marina. Aprobado por el consejo directivo según la nota; falta el acuerdo y su fecha.",
    "A", "31/08/2025", "31/08/2025",
  "WEB-CORPONARINO-01", CORPONARINO, "Andino Pacífica", "región Andino-Pacífico; polígono 51 (zonas de protección Res. 1125 de 2021)", NA, NA, NA, NA,
    "Declaratoria (fase 3 de la Resolución 1125 de 2015; polígono 51, 11.750,48 ha); sin avances por falta de recursos", "2025", "en proceso",
    "La Corporación indica que no se dieron avances en razón a la falta de recursos para financiar las subsiguientes etapas de la ruta de declaratoria. [...] Reactivación de las instancias de participación local y regional para retomar las mesas de trabajo comunitario e institucional frente al proceso de declaratoria fase 3 Resolución 1125 de 2015.",
    MADS25, "acuerdo/resolución", "2025",
    paste0(note_mads, "El área bajó de 19.469,03 ha (2021) a 11.750,48 ha (2025); allí hay páramo andino y unas 650 especies de aves. Posible solapamiento de nombre con el SECOP de Corponariño del 24/11/2017 ('convenio [...] para complementar los estudios requeridos en el proceso de declaratoria de un área protegida a priorizar en la región Andino-Pacífico en los municipios de Los Andes, La Llanada y Cumbitara', ", s_cn17$url, "): el nombre de la región coincide, pero ninguna fuente dice que sea la misma área (sin verificar). Departamento Nariño y municipios no dichos para el polígono. Aunque el proceso figura en fase 3, la Corporación dice que no avanza por falta de recursos: está marcado 'en proceso' porque la evidencia es de 2025."),
    "A", "2021", "2025"
)

path <- file.path(dir_int, "stage4f_candidates_found.csv")
found <- read_csv(path, show_col_types = FALSE, col_types = cols(.default = col_character()))
# WEB-CORPOGUAJIRA-01 (Bahía Honda - Hondita) was ruled out of scope after review: see 17j; do not re-add it
found <- bind_rows(found, new |> filter(!candidate_id %in% found$candidate_id, candidate_id != "WEB-CORPOGUAJIRA-01") |> mutate(across(everything(), as.character)))
write_excel_csv(found, path, na = "")
cat(nrow(found), "candidates in", path, "\n")

# False positive of the name matching in 17c: "Los Limones" (Cortolima) stems to the same word as "El Limón", an RNSC of
# another authority (RUNAP, not a Cortolima area). Listed so 17c does not flag it as "posible coincidencia".
ov_path <- file.path(dir_int, "stage4f_match_overrides.csv")
ov_old <- if (file.exists(ov_path)) read_chr(ov_path) else tibble(candidate_id = character(), reason = character())
ov_new <- tibble(candidate_id = "WEB-CORTOLIMA-01",
                 reason = "'Los Limones' (Cortolima) no es 'El Limón' (RNSC de otra autoridad en RUNAP); son lugares distintos")
write_excel_csv(bind_rows(ov_old, filter(ov_new, !candidate_id %in% ov_old$candidate_id)), ov_path, na = "")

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
  "CDMB", "CDMB Bucaramanga declaratoria área protegida Cañón del Río Lebrija bosque seco ruta de declaratoria", 15, 0, 0,
  "CDMB", "CDMB plan de acción 2020-2023 áreas protegidas a declarar Bucaramanga Tona Lebrija Chicamocha", 20, 4, 2,
  "CODECHOCÓ", "Codechocó Relictos de Caoba Juradó Riosucio área protegida declaratoria", 10, 1, 1,
  "CODECHOCÓ", "Codechocó plan de acción 2020-2023 declaratoria áreas protegidas nuevas Chocó ruta de declaratoria aprestamiento", 18, 1, 0,
  "CORTOLIMA", "Cortolima bosque seco tropical Natagaima nueva área protegida ruta declaratoria", 10, 0, 1,
  "CORTOLIMA", "Cortolima plan de acción cuatrienal 2020-2023 declaratoria nuevas áreas protegidas Los Limones Cerro Machín Combeima", 16, 3, 1,
  "CORPOGUAJIRA", "Corpoguajira DRMI Kagdzita bosque seco Dibulla declaratoria", 10, 2, 2,
  "CORPOGUAJIRA", "Corpoguajira plan de acción 2020-2023 declaratoria áreas protegidas Bahía Honda Hondita consulta previa Wayuu", 16, 0, 1,
  "CORPONARIÑO", "Corponariño DMI Cerro Chimayoy Enclave subxerofítico del Patía PNR Las Ovejas Tauso declaratoria", 10, 2, 0,
  "CORPONARIÑO", "Corponariño Plan de Acción 2020-2023 áreas protegidas priorizadas declaratoria Cerro Chimayoy Patía DMI", 18, 0, 1) |>
  mutate(date = d, .after = query)
append_unique(file.path(dir_int, "stage4f_search_log.csv"), q, c("authority", "query"))

r <- tribble(
  ~authority, ~name, ~reason, ~source_url,
  "CORPONARIÑO", "DMI Cerro Chimayoy (SECOP 2018: 'etapa final del proceso de declaratoria')", "Ya declarado: RUNAP 1602 (DRMI, INSCRITA, Corponariño).", "https://www.contratos.gov.co/consultas/detalleProceso.do?numConstancia=18-12-7809441",
  "CORPONARIÑO", "DMI Enclave Subxerofítico del Patía (SECOP 2018: 'área propuesta como DMI')", "Ya declarado: RUNAP 1717 (DRMI, INSCRITA, Corponariño).", "https://www.contratos.gov.co/consultas/detalleProceso.do?numConstancia=18-12-7876168",
  "CORPONARIÑO", "PNR Páramo de las Ovejas-Tauso (SECOP 2018: 'área en proceso de declaratoria')", "Ya declarado: RUNAP 1313 (PNR, INSCRITA, Corponariño).", "https://www.contratos.gov.co/consultas/detalleProceso.do?numConstancia=18-12-7871537",
  "CORPONARIÑO", "Recategorización de la RFPR Volcán Azufral (SECOP 2018)", "Ya hecha: RUNAP 615 es el PNR Volcán Azufral Chaitán (REGISTRADA, Corponariño).", "https://www.contratos.gov.co/consultas/detalleProceso.do?numConstancia=18-12-7888928",
  "CORPONARIÑO", "Reservas forestales protectoras nacionales Río Bobo y Buesaquillo, Cuenca alta del río Nembí y Laguna de La Cocha-Cerro Patascoy (SECOP 2018)", "Ya existen en RUNAP (administración y planes de manejo; no son procesos de declaratoria nuevos).", "data/raw/stage4f/secop/corponarino_f789-7hwg.csv",
  "CDMB", "DRMI El Aburrido y DRMI Honduras (polígonos 48a y 48b) y DCS Umpalá-Cañón del Chicamocha (polígono 46)", "Ya declarados y en RUNAP (1826, 1827 y 1877).", "data/raw/stage4f/corponor/www_redjurista_com_compilaciones2018_tablas_proyectosnormas_2023_10_13_1a1e708e.pdf",
  "CDMB", "Contratos SECOP 2018-2019 de apoyo a 'estudios soporte para la declaratoria de áreas protegidas' y 'áreas protegidas a declarar'", "No nombran ningún área (salvo el Cañón del Lebrija, ver WEB-CDMB-01); sin nombre no hay candidato.", "data/raw/stage4f/secop/cdmb_f789-7hwg.csv",
  "CDMB", "Contratos SECOP de 2025 para 'implementar la ruta para la declaratoria de un área protegida en la jurisdicción de la CDMB' (7 contratos: geólogo, ingeniero ambiental, ciencias sociales, economista, biólogo)", "No dicen el nombre; son el mismo proceso, que probablemente es el Cañón del Lebrija o la microcuenca del río Tona (se citan en las notas de los candidatos WEB-CDMB-01 y 02).", "https://community.secop.gov.co/Public/Tendering/OpportunityDetail/Index?noticeUID=CO1.NTC.7677713",
  "CDMB", "Informes de gestión 2020 y 2023, PGAR 2015-2031 y plan de acción 2020-2023 de la CDMB", "No se pudieron leer: el sitio de la CDMB devolvió la página de su sitio nuevo en lugar del PDF (descargas fallidas); no se intentó sortear.", "https://www.cdmb.gov.co/index.php/planes-de-accion/pa-2020-2023/362-pai-cdmb-2020-2023-2020-06-25/file",
  "CODECHOCÓ", "PNR Las Tángaras (resolución de Codechocó que cita su plan de acción 2020-2023) y DRMI Las Siete Sabias", "Ya declarados y en RUNAP (3313 PNR Las Tángaras; 3304 DRMI Selva Pluvial Central Las Siete Sabias).", "https://runapadmin.parquesnacionales.gov.co/default/general/descargardocumento?did=4110",
  "CODECHOCÓ", "Contratos SECOP de 2024 'para avanzar en la declaratoria y planificación de áreas protegidas en la jurisdicción de Codechocó' (258 millones COP) y 'declaratoria [...] en áreas protegidas declaradas por Codechocó y ecosistemas marino costeros'", "No nombran el área (probablemente es el polígono 3, Relictos de Caoba, ver WEB-CODECHOCO-01); los contratos de planes de manejo del DRMI Golfo de Tribugá-Cabo Corrientes, Playona-Loma Caleta y El Encanto de los Manglares son de áreas ya declaradas.", "data/raw/stage4f/secop/codechoco_jbjy-vk9h.csv",
  "CORTOLIMA", "Contratos SECOP 2018-2024 de apoyo a 'procesos de áreas protegidas', 'declaratoria de nuevas áreas protegidas' y 'seguimiento y declaratoria de áreas protegidas' (abogados, biólogos, ingenieros forestales)", "No nombran ningún área; sin nombre no hay candidato.", "data/raw/stage4f/secop/cortolima_p6dx-8zbt.csv",
  "CORTOLIMA", "Inventario de biodiversidad para la declaratoria de 'los predios adquiridos con fines de conservación en el municipio de Ibagué' (SECOP 26/06/2019, 195.816.487 COP)", "No nombra los predios ni un área concreta; queda como pista (¿Combeima o Cerro Machín?).", "https://www.contratos.gov.co/consultas/detalleProceso.do?numConstancia=19-12-9634389",
  "CORTOLIMA", "RFPR Cerro Machín, PNR Loros Andinos, PNR Bosque de Galilea, PNR Páramo del Meridiano, PNR Anaime-Chilí", "Ya declarados (RUNAP; planes de manejo y administración, no declaratoria).", "https://binet.cortolima.gov.co/images/pgar/documentos/seguimiento/SEGUIMIENTO_PGAR_PRIMER_SEMESTRE_2022_1.pdf",
  "CORTOLIMA", "Plan de acción 2024-2027 de Cortolima: actividad 'Declaratoria de nuevas áreas y estrategias complementarias de conservación'", "Meta general sin nombres de áreas.", "https://binet.cortolima.gov.co/images/PAC_CORTOLIMA_2024/PROYECTO%20PAC%20CORTOLIMA%202024-%202027_compressed.pdf",
  "CORPOGUAJIRA", "Estrategias de participación comunitaria en 'tres (3) áreas protegidas del departamento de La Guajira' (SECOP 2026)", "No nombra las áreas; área protegida ya existente (gestión, no declaratoria).", "data/raw/stage4f/secop/corpoguajira_jbjy-vk9h.csv",
  "CORPOGUAJIRA", "RFP Montes de Oca y RFP Cañaverales (contratos de restauración 2021-2026)", "Reservas ya declaradas; contratos de restauración.", "data/raw/stage4f/secop/corpoguajira_p6dx-8zbt.csv",
  "CORPOGUAJIRA", "Ampliación del PNN Sierra Nevada de Santa Marta y polígono reservado de la Res. 504 de 2018 (Dibulla)", "Es de PNN/Minambiente (zona de protección); la parte regional de Corpoguajira es el DRMI Kagdzita (WEB-CORPOGUAJIRA-02).", "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2024/03/19/pr_mads_0003aj_2024.pdf"
)
append_unique(file.path(dir_int, "stage4f_rejected.csv"), r, c("authority", "name"))

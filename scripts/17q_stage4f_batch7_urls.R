# 17q_stage4f_batch7_urls.R -------------------------------------------------------------
# Stage 4F, Batch 7 (CORPOMOJANA, CORALINA, CORPOURABÁ, AMVA, DAGMA, EPA Cartagena, SDA, Barranquilla Verde): adds the pages and PDFs
# found by the web searches to data/intermediate/stage4f_urls.csv. Then run scripts/17b_stage4f_download_sources.R.
source("scripts/helpers.R")
p <- file.path(dir_int, "stage4f_urls.csv")
old <- read_csv(p, show_col_types = FALSE, col_types = cols(.default = col_character()))
add <- tribble(
  ~authority_acronym, ~url, ~why,
  "AMVA", "https://www.elcolombiano.com/antioquia/en-envigado-212-hectareas-mas-de-area-ecologica-AL12197997", "El Colombiano: AMVA anuncia proceso de declaratoria del Cerro Tutelar (Envigado)",
  "AMVA", "https://www.minambiente.gov.co/wp-content/uploads/2024/09/concep_241126_047062-–-DEFINICION-OBJETIVOS-Y-OBJETOS-DE-CONSERVACION-EN-PROCESO-DE-AMPLIACION-DE-AREA-PROTEGIDA-AREA-DE-RECREACION-HUMEDAL-TRIANON-LA-HELIODORA.pdf", "Minambiente concepto 2024: ampliacion AR Humedal Trianon-La Heliodora (AMVA)",
  "AMVA", "https://panorama.solutions/sites/default/files/planes_de_manejo_apu_amva_2021.pdf", "AMVA planes de manejo de areas protegidas urbanas 2021",
  "AMVA", "https://antioquia.gov.co/noticias-secretaria-de-medio-ambiente/el-sistema-departamental-de-areas-protegidas-de-antioquia", "Gobernacion de Antioquia: SIDAP (AMVA declaro 5 areas)",
  "AMVA", "https://telemedellin.tv/nueva-area-protegida-en-copacabana/", "Telemedellin: nueva area protegida en Copacabana",
  "CORALINA", "https://www.minambiente.gov.co/patria-milagro-anuncia-area-marina-protegida-en-los-cayos-del-norte-de-san-andres-providencia-y-santa-catalina/", "Minambiente: AMP Cayos del Norte (PNN y Coralina, inicio de la ruta)",
  "CORALINA", "https://www.minambiente.gov.co/?p=88142", "Minambiente p=88142 (Cayos del Norte)",
  "BARRANQUILLA VERDE", "https://barranquilla.gov.co/documento/recuperacion-integral-de-la-cienaga-de-malllorquin", "Alcaldia de Barranquilla: recuperacion integral de la Cienaga de Mallorquin (hoja de ruta declaratoria)",
  "BARRANQUILLA VERDE", "https://www.elheraldo.co/medio-ambiente/2020/07/26/las-amenazas-que-ponen-en-riesgo-nuestros-manglares-745409/", "El Heraldo 26/07/2020: Barranquilla Verde adelanta estudios para proteger manglares",
  "BARRANQUILLA VERDE", "https://www.minambiente.gov.co/wp-content/uploads/2024/10/DIAGNOSTICO-COMISIO´N-CIENAGA-DE-MALLORQUIN.pdf", "Minambiente: diagnostico comision Cienaga de Mallorquin (2024)",
  "BARRANQUILLA VERDE", "https://www.elheraldo.co/atlantico/en-el-caribe-se-han-preservado-513-mil-hectareas-de-ecosistemas-estrategicos-1058675", "El Heraldo: ecosistemas estrategicos del Caribe",
  "DAGMA", "https://www.cali.gov.co/dagma/publicaciones/165842/gobierno-caleno-ambientalmente-comprometido-con-declaratoria-de-area-protegida-del-zanjon-del-burro/", "DAGMA: declaratoria Zanjon del Burro",
  "DAGMA", "https://occidente.co/medio-ambiente/valle-consolida-proteccion-de-humedales/", "El Occidente 11/07/2026: humedales Valle",
  "DAGMA", "https://www.cali.gov.co/documentos/494/ecosistemas-dagma/", "DAGMA: ecosistemas",
  "EPA Cartagena", "https://epacartagena.gov.co/web/wp-content/uploads/2025/12/informe-gestion-por-proyectos-enero-septiembre-2025.pdf", "EPA Cartagena informe de gestion por proyectos ene-sep 2025",
  "EPA Cartagena", "https://epacartagena.gov.co/web/wp-content/uploads/2024/07/PLAN-DE-ACCION-DOCUMENTO-TECNICO.pdf", "EPA Cartagena plan de accion documento tecnico",
  "SDA", "https://www.sdp.gov.co/sites/default/files/anexo_08_decisiones_en_sistema_de_areas_protegidas_orden_distrital_y_parques_de_borde_0.pdf", "SDP anexo 08: decisiones sobre areas protegidas distritales",
  "SDA", "https://bogota.gov.co/mi-ciudad/ambiente/bogota-protege-682-hectareas-en-paramo-de-sumapaz-para-garantizar-agua", "Bogota protege 682 ha en Sumapaz",
  "CORPOURABÁ", "https://corpouraba.gov.co/wp-content/uploads/Informe-de-Gestion-2022-rev-02-24-2023.pdf", "Corpouraba informe de gestion 2022",
  "CORPOURABÁ", "https://corpouraba.gov.co/wp-content/uploads/2024/04/Resol-1652-de-28062022.pdf", "Corpouraba Resolucion 1652 de 2022",
  "CORPOURABÁ", "https://revistas.unal.edu.co/index.php/gestion/article/view/76047", "Revista: areas protegidas del Uraba-Darien",
  "CORPOMOJANA", "https://runapadmin.parquesnacionales.gov.co/default/general/descargardocumento?did=4236", "RUNAP documento 4236",
  "CORPOMOJANA", "https://www.eluniversal.com.co/regional/sucre/2015/09/12/bosque-de-santa-ines-declarado-reserva-forestal/", "El Universal 2015: Bosque de Santa Ines declarado"
)
write_excel_csv(bind_rows(old, filter(add, !url %in% old$url)), p)
cat(nrow(filter(add, !url %in% old$url)), "URLs added\n")

# Second round (after the first searches: DAGMA pages that answered)
old <- read_csv(p, show_col_types = FALSE, col_types = cols(.default = col_character()))
add2 <- tribble(
  ~authority_acronym, ~url, ~why,
  "DAGMA", "https://www.cali.gov.co/dagma/publicaciones/166565/reserva-ecologica-distrital-cuenca-media-del-rio-lili-area-protegida-para-cali-y-su-biodiversidad/", "DAGMA: Reserva Ecologica Distrital Cuenca Media del Rio Lili (Acuerdo 527 de 2021)",
  "DAGMA", "https://www.cali.gov.co/publicaciones/100555/con-acuerdo-para-declarar-areas-protegidas-florece-una-cali-mas-verde-y-sustentable/", "Cali: acuerdo para declarar areas protegidas",
  "DAGMA", "https://www.cali.gov.co/publicaciones/100626/pot-de-cali-se-articula-con-sistema-municipal-de-areas-protegidas/", "Cali: POT y Sistema Municipal de Areas Protegidas",
  "DAGMA", "https://www.elpais.com.co/cali/zanjon-del-burro-comunidad-concejales-y-autoridades-ambientales-revisan-alcance-de-las-intervenciones-asi-avanza-el-proceso-0615.html", "El Pais 2026: Zanjon del Burro (Acuerdo 0527 de 2021)",
  "DAGMA", "https://occidente.co/cali/anuncian-continuidad-a-obras-en-calle-13-sin-afectar-el-zanjon-del-burro/", "El Occidente 14/12/2026: Zanjon del Burro"
)
write_excel_csv(bind_rows(old, filter(add2, !url %in% old$url)), p)

# Third round: SDA (Bogota) legal texts found by the search (Arborizadora Alta)
old <- read_csv(p, show_col_types = FALSE, col_types = cols(.default = col_character()))
add3 <- tribble(
  ~authority_acronym, ~url, ~why,
  "SDA", "https://www.alcaldiabogota.gov.co/sisjur/normas/Norma1.jsp?i=68662", "Alcaldia de Bogota, Sisjur: norma 68662 (declaratoria Arborizadora Alta?)",
  "SDA", "https://www.alcaldiabogota.gov.co/sisjur/normas/Norma1.jsp?i=61075", "Alcaldia de Bogota, Sisjur: norma 61075",
  "SDA", "https://www.alcaldiabogota.gov.co/sisjur/normas/Norma1.jsp?i=54862", "Alcaldia de Bogota, Sisjur: norma 54862",
  "SDA", "https://www.sdp.gov.co/sites/default/files/generales/anexo08-decisiones_sistema_areas_protegidas_ordendistrital_parquesborde.pdf", "SDP anexo 08 (copia alterna)"
)
write_excel_csv(bind_rows(old, filter(add3, !url %in% old$url)), p)

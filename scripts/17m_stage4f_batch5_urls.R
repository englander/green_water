# 17m_stage4f_batch5_urls.R -------------------------------------------------------------
# Stage 4F, Batch 5 (CORMACARENA, CVS, CAM, CRA, CARSUCRE): adds the pages and PDFs found by the web searches to
# data/intermediate/stage4f_urls.csv. Then run scripts/17b_stage4f_download_sources.R.
# (No MADS draft-resolution polygon of these five authorities: the 2023 and 2025 drafts saved in data/raw/stage4f/corponor/
#  do not mention them; checked by text search. The 2024 and early-2025 drafts found by the searches are added below.)
source("scripts/helpers.R")
p <- file.path(dir_int, "stage4f_urls.csv")
old <- read_csv(p, show_col_types = FALSE, col_types = cols(.default = col_character()))
add <- tribble(
  ~authority_acronym, ~url, ~why,
  "CRA", "https://crautonoma.gov.co/images/areasprotegidas/Programa%20Areas%20Protegidas.pdf", "CRA programa de areas protegidas (15 areas potenciales)",
  "CRA", "https://crautonoma.gov.co/documentos/areasprotegidas/cartillas,%20revistas/ATLANTICO_VERDE.pdf", "CRA cartilla Atlantico Verde (areas identificadas)",
  "CRA", "https://www.elheraldo.co/barranquilla/2019/06/18/cra-declara-una-quinta-area-protegida-en-el-atlantico-642573/", "El Heraldo 2019: CRA declara quinta area protegida",
  "CRA", "https://www.elheraldo.co/barranquilla/2019/06/21/areas-protegidas-clave-para-la-conservacion-de-nuestro-ecosistema-cra-643539/", "El Heraldo 2019: 15 areas con potencial",
  "CRA", "https://vlex.com.co/vid/acuerdo-numero-000031-2025-1096250957", "CRA Acuerdo 31 de 2025 (Cerro La Vieja, Piojo)",
  "CRA", "https://www.elheraldo.co/medio-ambiente/2020/07/26/las-amenazas-que-ponen-en-riesgo-nuestros-manglares-745409/", "El Heraldo 2020: manglares Mallorquin, estudios para figura de conservacion",
  "CORMACARENA", "https://sumapaz.minambiente.gov.co/wp-content/uploads/2026/06/Guamal_Acta_Preparatoria_08_01_2026.pdf", "Acta preparatoria Guamal (Cormacarena, Gobernacion del Meta)",
  "CORMACARENA", "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2024/12/30/pr_mads_0039aj_2024.pdf", "MADS proyecto de resolucion 2024-12-30",
  "CORMACARENA", "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2025/02/14/pr_mads_0006aj_2025.pdf", "MADS proyecto de resolucion 2025-02-14",
  "CORMACARENA", "https://es.mongabay.com/2024/05/nuevas-areas-protegidas-colombia-comunidades-conservacion/", "Mongabay 2024: nuevas areas protegidas Orinoquia",
  "CVS", "https://www.minambiente.gov.co/se-declara-como-area-protegida-al-sistema-de-humedales-sierra-chiquita-en-monteria/", "Minambiente: Sierra Chiquita declarada",
  "CVS", "https://cvs.gov.co/download/775/participa/16159/plan-de-gestion-ambiental-regional-2020-2031-2.pdf", "CVS PGAR 2020-2031",
  "CVS", "https://cvs.gov.co/download/636/boletines/24098/acta-de-audiencia-socializacion-pac-2024-2027-30042024.pdf", "CVS acta audiencia plan de accion 2024-2027",
  "CAM", "https://apicongresovisible.uniandes.edu.co/uploads/controlpolitico/103975/respuestas/13/Respuesta%20CAM_compressed.pdf", "Respuesta CAM a control politico Congreso",
  "CAM", "https://www.minambiente.gov.co/wp-content/uploads/2025/10/16-Memorias-Taller-territorial-Huila.pdf", "Minambiente memorias taller territorial Huila",
  "CAM", "https://www.eltiempo.com/contenido-comercial/areas-protegidas-prioridad-para-las-car-719734", "El Tiempo: areas protegidas prioridad para las CAR (CAM)",
  "CARSUCRE", "https://docs.google.com/document/d/1XdhY3G3MDimRutoU7u6HTAoYmzFiiFEf/export?format=pdf", "Carsucre POAI 2023 / PGAR (areas prioritarias)",
  "CARSUCRE", "https://www.elheraldo.co/atlantico/en-el-caribe-se-han-preservado-513-mil-hectareas-de-ecosistemas-estrategicos-1058675", "El Heraldo: SIRAP Caribe, ampliacion Serrania de Coraza en proceso",
  "CARSUCRE", "https://www.minambiente.gov.co/wp-content/uploads/2025/10/15-Memorias-Taller-territorial-Sucre.pdf", "Minambiente memorias taller territorial Sucre"
)
write_excel_csv(bind_rows(old, filter(add, !url %in% old$url)), p)
cat(nrow(filter(add, !url %in% old$url)), "URLs added\n")

# Second round (after reading the first downloads): CVS 2025 year-end report (Humedal Las Marias declared)
add2 <- tribble(
  ~authority_acronym, ~url, ~why,
  "CVS", "https://ground.news/article/cvs-closed-2025-with-99-of-goals-met-and-more-than-300-000-hectares-protected-in-cordoba", "CVS cerro 2025: declaratoria Humedal Las Marias (agregador de noticias)"
)
old <- read_csv(p, show_col_types = FALSE, col_types = cols(.default = col_character()))
write_excel_csv(bind_rows(old, filter(add2, !url %in% old$url)), p)

# 17k_stage4f_batch4_urls.R -------------------------------------------------------------
# Stage 4F, Batch 4 (CORPOCALDAS, CVC, CARDER, CRQ, CORNARE): adds the pages and PDFs found by the web searches to
# data/intermediate/stage4f_urls.csv. Then run scripts/17b_stage4f_download_sources.R.
# (The MADS draft resolutions of 2023 and 2025 that list the Corpocaldas polygon "Área Corozal" were already downloaded
#  in Batch 2 under data/raw/stage4f/corponor/.)
source("scripts/helpers.R")
p <- file.path(dir_int, "stage4f_urls.csv")
old <- read_csv(p, show_col_types = FALSE, col_types = cols(.default = col_character()))
add <- tribble(
  ~authority_acronym, ~url, ~why,
  "CVC", "https://www.minambiente.gov.co/?p=87390", "Minambiente: CVC declara dos nuevas areas protegidas (septiembre 2026)",
  "CVC", "https://www.minambiente.gov.co/primeras-areas-protegidas-de-la-patria-milagro-2-580-hectareas/", "Minambiente: primeras areas protegidas 2.580 ha Valle",
  "CVC", "https://www.elpais.com.co/valle/cvc-y-gobernacion-del-valle-blindan-mas-de-2500-hectareas-de-humedales-y-bosques-en-tulua-y-buenaventura-2830.html", "El Pais: CVC blinda 2500 ha humedales Tulua y Buenaventura",
  "CVC", "https://www.rtvcnoticias.com/actualidad/medio-ambiente/valle-del-cauca-suma-2580-hectareas-su-red-de-areas-protegidas", "RTVC: Valle suma 2.580 ha areas protegidas",
  "CVC", "https://www.cvc.gov.co/sites/default/files/2021-03/IN.0140.04%20V02%2020210317%20Declaratoria%20de%20areas%20protegidas.pdf", "CVC instructivo declaratoria de areas protegidas",
  "CORNARE", "https://www.cornare.gov.co/Acuerdos/Acuerdo_485_2026.pdf", "Cornare Acuerdo 485 de 2026 (ajuste plan de accion; declaratoria no priorizada)",
  "CORNARE", "https://observatorioambiental.cornare.gov.co/wp-content/uploads/2025/07/2.-Acuerdo_417_2021_cornare.pdf", "Cornare Acuerdo 417 de 2021 (menciona Rio Claro, Acuerdo 395 de 2019)",
  "CORNARE", "https://natura.org.co/wp-content/uploads/2021/04/DOC-S%C3%8DNTESIS-RIO-CLARO-VF.pdf", "Documento sintesis ruta de declaratoria Cuenca Media Rio Claro (Cornare-Natura)",
  "CORNARE", "https://antioquia.gov.co/noticias-secretaria-de-medio-ambiente/el-sistema-departamental-de-areas-protegidas-de-antioquia", "Gobernacion de Antioquia SIDAP: ruta declaratoria Rio Claro y Maitama",
  "CORNARE", "https://www.cornare.gov.co/Aviso/participacion-ciudadana/Proyecto_de_Acuerdo_No_422-Sirap-Oriente.pdf", "Cornare proyecto de acuerdo 422 SIRAP Oriente",
  "CARDER", "https://relcomlatinoamerica.net/images/AICOMS/Colombia/Alto_Amurrup%C3%A1/A-CO-002_Amurrup%C3%A1_Colombia_RMB.pdf", "AICOM Alto Amurrupa (describe AME Alto Amurrupa y acuerdo CARDER)",
  "CARDER", "https://www.eltiempo.com/contenido-comercial/areas-protegidas-prioridad-para-las-car-719734", "El Tiempo: areas protegidas prioridad para las CAR (CARDER)",
  "CRQ", "https://crq.gov.co/download/293012/", "CRQ documento (PAI 2024-2027?)",
  "CRQ", "https://crq.gov.co/download/279807/", "CRQ documento (resultado de busqueda areas protegidas)",
  "CRQ", "https://crq.gov.co/download/267083/", "CRQ documento (resultado de busqueda areas protegidas)",
  "CRQ", "https://crq.gov.co/download/175063", "CRQ documento (resultado de busqueda areas protegidas)",
  "CORPOCALDAS", "https://corpocaldas2022.blob.core.windows.net/webadmin/file_Cartilla-_mLbUfaSZ.pdf", "Corpocaldas cartilla Plan de Accion 2024-2027",
  "CORPOCALDAS", "https://corpocaldas2022.blob.core.windows.net/webadmin/file_AnexoS4G_pZwtjrnd.pdf", "Corpocaldas anexo plan de accion (areas protegidas?)",
  "CORPOCALDAS", "https://www.minambiente.gov.co/wp-content/uploads/2021/11/Resolucion-1125-de-2021.pdf", "Res. 1125 de 2021 (zonas de proteccion; poligono 11 Area Corozal)"
)
write_excel_csv(bind_rows(old, filter(add, !url %in% old$url)), p)
cat(nrow(filter(add, !url %in% old$url)), "URLs added\n")

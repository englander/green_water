# 17h_stage4f_batch3_urls.R -------------------------------------------------------------
# Stage 4F, Batch 3 (CDMB, CODECHOCÓ, CORTOLIMA, CORPOGUAJIRA, CORPONARIÑO): adds the pages and PDFs found by the
# web searches to data/intermediate/stage4f_urls.csv. Then run scripts/17b_stage4f_download_sources.R.
# (The two MADS draft resolutions of 2023 and 2025 that list the polygons of these five authorities were already
#  downloaded in Batch 2 under data/raw/stage4f/corponor/.)
source("scripts/helpers.R")
p <- file.path(dir_int, "stage4f_urls.csv")
old <- read_csv(p, show_col_types = FALSE, col_types = cols(.default = col_character()))
add <- tribble(
  ~authority_acronym, ~url, ~why,
  "CDMB", "https://www.cdmb.gov.co/index.php/planes-de-accion/pa-2020-2023/362-pai-cdmb-2020-2023-2020-06-25/file", "CDMB plan de accion 2020-2023 (areas protegidas a declarar)",
  "CDMB", "https://www.cdmb.gov.co/images/documentos/gestion/informes/informes-de-gestion/2023/Informe%20de%20Gestion%202023%20Aprobado%20Asamblea%20General.pdf", "CDMB informe de gestion 2023",
  "CDMB", "https://www.cdmb.gov.co/images/documentos/gestion/informes/informes-de-gestion/2020/informe_de_gestionfinal_2020.pdf", "CDMB informe de gestion 2020",
  "CDMB", "https://www.cdmb.gov.co/images/documentos/gestion/planes-programas/plan-gestion-ambiental-pgar/pgar_2015-2031_cdmb.pdf", "CDMB PGAR 2015-2031 (areas protegidas a declarar)",
  "CDMB", "https://www.vanguardia.com/santander/guanenta/el-ecosistema-seco-del-canon-del-chicamocha-fue-declarado-area-protegida-LN5492805", "Chicamocha seco declarado (comprobar RUNAP 1431 Umpala)",
  "CORTOLIMA", "https://binet.cortolima.gov.co/images/pgar/documentos/seguimiento/SEGUIMIENTO_PGAR_PRIMER_SEMESTRE_2022_1.pdf", "Cortolima seguimiento PGAR 2022 (declaratorias)",
  "CORTOLIMA", "https://binet.cortolima.gov.co/images/pgar/documentos/seguimiento/SEGUIMIENTO_PGAR_2021_1.pdf", "Cortolima seguimiento PGAR 2021",
  "CORTOLIMA", "https://binet.cortolima.gov.co/images/PAC_CORTOLIMA_2024/PROYECTO%20PAC%20CORTOLIMA%202024-%202027_compressed.pdf", "Cortolima proyecto PAC 2024-2027 (declaratorias previstas)",
  "CORPONARIÑO", "https://buscohechos.narino.gov.co/anexos/2018/15102/Documento%20Sintesis%20PNR%20p%C3%A0ramo%20de%20las%20Oveja-Tauso%20para%20IAvH.pdf", "Corponarino documento sintesis PNR Paramo Las Ovejas-Tauso (comprobar RUNAP)",
  "CORPONARIÑO", "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2024/10/04/pr_mads_0027aj_2024.pdf", "Proyecto de resolucion MADS 2024 (zonas de proteccion; polígonos por CAR)",
  "CORPONARIÑO", "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2024/03/19/pr_mads_0003aj_2024.pdf", "Proyecto de resolucion MADS 2024-03 (Dibulla / Corpoguajira)",
  "CODECHOCÓ", "https://runapadmin.parquesnacionales.gov.co/default/general/descargardocumento?did=4110", "Resolucion Codechoco que cita su plan de accion 2020-2023 (nuevas areas protegidas)",
  "CORPOGUAJIRA", "https://www.elespectador.com/ambiente/declaran-una-nueva-area-protegida-en-la-guajira/", "Corpoguajira nueva area protegida (DRMI Matua; comprobar RUNAP)",
  "CORPOGUAJIRA", "https://panorama.solutions/es/node/5765", "Bahias Honda y Hondita: proceso de dialogo para declarar un AMP regional (alcance: marino?)"
)
write_excel_csv(bind_rows(old, filter(add, !url %in% old$url)), p)
cat(nrow(filter(add, !url %in% old$url)), "URLs added\n")

# 17f_stage4f_batch2_urls.R -------------------------------------------------------------
# Stage 4F, Batch 2 (CORPOBOYACÁ, CORPONOR, CORPORINOQUIA, CAS, CRC): adds the pages and PDFs found by the
# web searches and SECOP to data/intermediate/stage4f_urls.csv. Then run scripts/17b_stage4f_download_sources.R.
source("scripts/helpers.R")
p <- file.path(dir_int, "stage4f_urls.csv")
old <- read_csv(p, show_col_types = FALSE, col_types = cols(.default = col_character()))
add <- tribble(
  ~authority_acronym, ~url, ~why,
  "CAS", "https://www.vanguardia.com/santander/2026/11/29/la-cas-descarta-declarar-area-protegida-el-bosque-seco-del-canon-del-chicamocha/", "CAS descarta declarar DRMI bosque seco Canon del Chicamocha (Molagavita, San Jose de Miranda)",
  "CORPORINOQUIA", "https://redprensaverde.org/?p=10070", "Morichal en ruta de declaratoria (Corporinoquia y USAID)",
  "CORPORINOQUIA", "https://www.anh.gov.co:443/documents/189/Ficha_Socioambiental_DEF_LLA_97.pdf", "ANH ficha: proceso de declaratoria Corporinoquia (Yopal)",
  "CORPORINOQUIA", "https://parquesnacionales.gov.co/wp-content/uploads/2024/05/plan-de-accion-y-estrategia-financiera-sirap-orinoquia-2022-2030.pdf", "SIRAP Orinoquia plan de accion 2022-2030 (areas en ruta)",
  "CORPOBOYACÁ", "https://www.tgi.com.co/en/content/download/32440/file/LIBRO%20SIRAP-CORPOBOYACA.pdf", "Libro SIRAP Corpoboyaca (declaratoria de nuevas areas)",
  "CORPOBOYACÁ", "https://www.elespectador.com/ambiente/la-cuchilla-mesa-alta-la-nueva-area-protegida-de-boyaca-article-898001/", "Cuchilla Mesa Alta, nueva area (comprobar RUNAP)",
  "CORPONOR", "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2025/10/06/pr_mads_0021aj_2025.pdf", "Proyecto de resolucion MADS 2025: tabla de areas por CAR",
  "CORPONOR", "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2023/10/13/pr_mads_0011aj_2023.pdf", "Proyecto de resolucion MADS 2023: avance declaratorias por CAR",
  "CRC", "https://www.minambiente.gov.co/?p=87390", "Minambiente: declaratoria/area protegida CRC (aparecio en la busqueda)"
)
write_excel_csv(bind_rows(old, filter(add, !url %in% old$url)), p)
cat(nrow(filter(add, !url %in% old$url)), "URLs added\n")

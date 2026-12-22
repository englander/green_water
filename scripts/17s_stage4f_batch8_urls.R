# 17s_stage4f_batch8_urls.R -------------------------------------------------------------
# Stage 4F, Batch 8 (PNN and MADS): adds the pages and PDFs found by the web searches to
# data/intermediate/stage4f_urls.csv. Then run scripts/17b_stage4f_download_sources.R.
source("scripts/helpers.R")
p <- file.path(dir_int, "stage4f_urls.csv")
old <- read_csv(p, show_col_types = FALSE, col_types = cols(.default = col_character()))
add <- tribble(
  ~authority_acronym, ~url, ~why,
  "PNN", "https://www.minambiente.gov.co/wp-content/uploads/2026/08/RESOLUCIÓN-0993-del-06-de-agosto-del-2026..pdf", "Minambiente Res. 0993 de 2026: declara el Santuario de Flora Palmares de Tochecito",
  "PNN", "https://cambiocolombia.com/medio-ambiente/articulo/2026/8/colombia-declara-el-santuario-de-flora-palmares-de-tochecito-el-mayor-refugio-de-palma-de-cera-del-mundo", "Cambio: declaratoria de Palmares de Tochecito (2022: excluido del portafolio)",
  "PNN", "https://www.elespectador.com/ambiente/en-tolima-crean-el-santuario-palmares-de-tochecito-para-proteger-la-palma-de-cera/", "El Espectador: Palmares de Tochecito",
  "PNN", "https://www.parquesnacionales.gov.co/wp-content/uploads/2026/04/Informe-Anual-2025_HC.pdf", "PNN informe anual 2025",
  "PNN", "https://www.parquesnacionales.gov.co/wp-content/uploads/2026/04/INFORME-DE-GESTION-_RENDICION-DE-CUENTAS-2025-2026_PARA-CONSULTA.pdf", "PNN informe de gestion rendicion de cuentas 2025-2026",
  "PNN", "https://www.parquesnacionales.gov.co/wp-content/uploads/2026/04/1_Boletín_No_8_Especial_06_03_2026.pdf", "PNN boletin 8 especial 06/03/2026",
  "PNN", "https://www.parquesnacionales.gov.co/wp-content/uploads/2025/12/Boletín_No_6_09_11_2025.pdf", "PNN boletin 6 (09/11/2025)",
  "PNN", "https://www.parquesnacionales.gov.co/wp-content/uploads/2025/07/ANEXO-2.-INFORME-RESPUESTAS-CIUDADANAS-AUDIENCIA-PUBLICA-DE-RENDICION-DE-CUENTAS.pdf", "PNN anexo 2 rendicion de cuentas 2025",
  "PNN", "https://www.parquesnacionales.gov.co/wp-content/uploads/2026/07/Informe_I_Trimestre_2026.pdf", "PNN informe I trimestre 2026",
  "PNN", "https://www.parquesnacionales.gov.co/wp-content/uploads/2025/10/Informe_Primer_SemestreHC_2025.pdf", "PNN informe primer semestre 2025",
  "PNN", "https://www.minambiente.gov.co/wp-content/uploads/2023/07/RESOLUCION-0630-de-2023.pdf", "Minambiente Res. 0630 de 2023 (Selva de Matavén: proceso en curso)",
  "MADS", "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2026/07/24/pdto_mads_0004aj_2026.pdf", "Proyecto de decreto MADS 0004AJ 2026 (julio 2026)",
  "MADS", "https://www.minambiente.gov.co/wp-content/uploads/2026/09/2-Informe-FONAM-II-TRIMESTRE_2026-Vf.pdf", "Minambiente informe FONAM II trimestre 2026",
  "MADS", "https://www.minambiente.gov.co/wp-content/uploads/2022/07/Resolucion-0672-de-2022.pdf", "Minambiente Res. 0672 de 2022",
  "MADS", "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2024/03/19/pr_mads_0003aj_2024.pdf", "Proyecto resolucion MADS 0003AJ 2024"
)
write_excel_csv(bind_rows(old, filter(add, !url %in% old$url)), p)
cat(nrow(filter(add, !url %in% old$url)), "URLs added\n")

# Second round (after the PNN reports were read): older portfolios and news about processes that were dropped or never finished
old <- read_csv(p, show_col_types = FALSE, col_types = cols(.default = col_character()))
add2 <- tribble(
  ~authority_acronym, ~url, ~why,
  "PNN", "https://es.mongabay.com/2017/01/colombia-tendra-nueve-areas-protegidas-nuevas-en-el-2018/", "Mongabay 01/2017: nueve areas nuevas para 2018 (PNN)",
  "PNN", "https://es.mongabay.com/2017/01/colombia-tendra-nueve-areas-protegidas-nuevas-2018/", "Mongabay 01/2017 (URL alterna)",
  "PNN", "https://fundacionsantodomingo.org/noticias/nuevas-areas-protegidas/", "Fundacion Santo Domingo: alianza, 10 iniciativas de nuevas areas del portafolio",
  "PNN", "https://www.parquesnacionales.gov.co/wp-content/uploads/2018/06/Rendicion-de-Cuentas-Junio-18.pdf", "PNN rendicion de cuentas junio 2018",
  "PNN", "https://www.elespectador.com/ambiente/colombia-tendra-nuevas-areas-protegidas-pero-aun-hay-dudas-por-resolver/", "El Espectador: nuevas areas protegidas, dudas (portafolio 2021)",
  "PNN", "https://www.parquesnacionales.gov.co/wp-content/uploads/2026/08/RESOLUCI%C3%93N-0993-del-06-de-agosto-del-2026..pdf", "Res. 0993 de 2026 (URL codificada)"
)
write_excel_csv(bind_rows(old, filter(add2, !url %in% old$url)), p)

# Third round: the two .docx files (17b reads .docx since 22/12/2026)
old <- read_csv(p, show_col_types = FALSE, col_types = cols(.default = col_character()))
add3 <- tribble(
  ~authority_acronym, ~url, ~why,
  "PNN", "https://www.parquesnacionales.gov.co/wp-content/uploads/2023/12/Anexo-3.-Estado-actual-del-avance-del-Portafolio-de-nuevas-áreas-y-ampliaciones-del-ámbito-de-gestión-nacional.docx", "PNN Anexo 3 (2023): estado del portafolio de nuevas areas y ampliaciones",
  "PNN", "https://www.parquesnacionales.gov.co/wp-content/uploads/2024/04/M1-PR-01_Implementacion-Ruta-Declaratoria-y-o-Ampliacion-de-Areas-Protegidas_V_1.docx", "PNN procedimiento M1-PR-01 (ruta de declaratoria)"
)
write_excel_csv(bind_rows(old, filter(add3, !url %in% old$url)), p)

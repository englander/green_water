# 17o_stage4f_batch6_urls.R -------------------------------------------------------------
# Stage 4F, Batch 6 (CORPOCESAR, CDA, CARDIQUE, CORPAMAG, CORPOAMAZONIA): adds the pages and PDFs found by the web searches to
# data/intermediate/stage4f_urls.csv. Then run scripts/17b_stage4f_download_sources.R.
source("scripts/helpers.R")
p <- file.path(dir_int, "stage4f_urls.csv")
old <- read_csv(p, show_col_types = FALSE, col_types = cols(.default = col_character()))
add <- tribble(
  ~authority_acronym, ~url, ~why,
  "CORPOCESAR", "https://www.minambiente.gov.co/wp-content/uploads/2023/07/RESOLUCION-0630-de-2023.pdf", "MADS Res. 0630 de 2023 (zonas de proteccion, ruta declaratoria; poligono 4 Corpocesar)",
  "CORPOCESAR", "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2025/06/19/pr_mads_0014aj_2025.pdf", "MADS proyecto de resolucion 2025-06-19 (prorroga zonas de proteccion)",
  "CORPOCESAR", "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2026/04/23/pr_mads_0015aj_2026.pdf", "MADS proyecto de resolucion 2026-04-23",
  "CORPOCESAR", "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2024/03/19/pr_mads_0003aj_2024.pdf", "MADS proyecto de resolucion 2024-03-19",
  "CORPOCESAR", "https://www.elheraldo.co/cesar/2016/12/20/declaran-25-000-hectareas-de-perija-como-parque-natural-312663/", "El Heraldo 2016: Perija declarado, 30.000 ha mas en Serrania de los Motilones",
  "CORPOCESAR", "https://elpilon.com.co/wp-content/uploads/2023/12/Solicitud-MinAmbiente-a-Corpocesar.pdf", "Solicitud MinAmbiente a Corpocesar (2023)",
  "CORPOCESAR", "https://vlex.com.co/vid/acuerdo-n-010-corporacion-1092667548", "Corpocesar Acuerdo 010 de 2025",
  "CORPOCESAR", "https://www.minambiente.gov.co/?p=29571", "Minambiente p=29571 (Corpocesar)",
  "CARDIQUE", "https://www.eltiempo.com/vida/medio-ambiente/cartagena-avanza-en-la-proteccion-de-2-731-hectareas-del-arrecife-de-varadero-uno-de-los-mas-importantes-del-caribe-colombiano-3575909", "El Tiempo: Varadero 2.731 ha",
  "CARDIQUE", "https://www.eluniversal.com.co/cartagena/2026/08/02/corales-de-varadero-iniciativa-ciudadana-vigila-su-proteccion-en-cartagena/", "El Universal 02/08/2026: Varadero, consulta previa Cardique",
  "CARDIQUE", "https://www.eluniversal.com.co/cartagena/2026/10/19/varadero-rumbo-a-convertirse-en-zona-de-preservacion-a-traves-del-pot/", "El Universal 19/10/2026: Varadero POT vs proceso Cardique",
  "CORPAMAG", "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2026/04/23/pr_mads_0015aj_2026.pdf", "MADS proyecto de resolucion 2026-04-23 (busqueda Corpamag)",
  "CORPAMAG", "https://www.eltiempo.com/colombia/otras-ciudades/aprueban-en-cesar-plan-de-cinco-anos-para-el-manejo-y-proteccion-ambiental-de-la-cienaga-de-zapatosa-3376728", "El Tiempo: plan de manejo Zapatosa",
  "CORPOAMAZONIA", "https://old.parquesnacionales.gov.co/portal/wp-content/uploads/2016/10/Presentaciones-temas-rendicion-cuentas-DTAM-linea-2.pdf", "PNN DTAM rendicion de cuentas 2016: San Juan, Mecaya-Sencella, Bajo Caguan",
  "CORPOAMAZONIA", "https://old.parquesnacionales.gov.co/portal/wp-content/uploads/2016/10/Presentaciones-temas-rendicion-cuentas-DTAM-linea-3.pdf", "PNN DTAM rendicion de cuentas 2016 linea 3"
)
write_excel_csv(bind_rows(old, filter(add, !url %in% old$url)), p)
cat(nrow(filter(add, !url %in% old$url)), "URLs added\n")

# Second round (after the first searches)
old <- read_csv(p, show_col_types = FALSE, col_types = cols(.default = col_character()))
add2 <- tribble(
  ~authority_acronym, ~url, ~why,
  "CORPAMAG", "https://acmineria.com.co/wp-content/uploads/2026/03/Memoria-Justificativa-Area-de-Reserva-Temporal-Santa-Marta_V10marzo.pdf", "MADS memoria justificativa reserva temporal Santa Marta 2026 (Corpamag no respondio sobre rutas)",
  "CORPAMAG", "https://www.minambiente.gov.co/?p=87354", "Minambiente p=87354",
  "CARDIQUE", "https://anterior.cardique.gov.co/files/audienciapublica/1%20Informe%20de%20Gesti%C3%B3n%20CARDIQUE%202022%20%281%29.pdf", "Cardique informe de gestion 2022",
  "CARDIQUE", "https://www.eluniversal.com.co/regional/cardique-presenta-su-plan-de-accion-2024-2027-en-el-museo-de-mampujan-JG10435396", "El Universal: Cardique PAI 2024-2027",
  "CARDIQUE", "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2026/02/16/pr_mads_0004aj_2026.pdf", "MADS proyecto de resolucion 2026-02-16",
  "CDA", "https://documents1.worldbank.org/curated/en/099111324225520425/text/P144271-5c83d4cc-2289-4b07-bef7-aaebcbf409b9.txt", "Banco Mundial P144271: CDA, declaratoria AP",
  "CORPOAMAZONIA", "https://runapadmin.parquesnacionales.gov.co/default/general/descargardocumento?did=4236", "RUNAP documento 4236 (Acuerdo Churumbelos?)"
)
write_excel_csv(bind_rows(old, filter(add2, !url %in% old$url)), p)

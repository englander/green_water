# 17u_stage4f_batch9_urls.R ---------------------------------------------------------------------------
# Stage 4F, extra step before the review of Batches 1-8 (22/12/2026): clean up the OCR list, retry CVS, queue new CVS URLs.
# 1. data/intermediate/stage4f_downloads.csv: the three CDMB "PDFs" are the HTML shell of the new CDMB site (2.9 KB) and the
#    two CVS "PDFs" are the 33-byte text "La url de descarga no es correcta" (not PDFs, no text layer to OCR).
#    Their files are deleted; the CDMB rows are marked as failed (not served); the CVS rows are dropped from the log so that
#    17b retries them.
# 2. Adds CVS documents found by a web search (planes de acción, informe de gestión, acuerdo, hearing page) to stage4f_urls.csv.
# Then run: 17b (downloads) -> 17v (OCR of the real scanned PDFs) -> 17w (candidates, logs) -> 17c.
# Run from the project root:  Rscript scripts/17u_stage4f_batch9_urls.R
source("scripts/helpers.R")
log_path <- file.path(dir_int, "stage4f_downloads.csv")
lg <- read_csv(log_path, show_col_types = FALSE, col_types = cols(.default = col_character()), na = character())

is_cdmb <- lg$authority_acronym == "CDMB" & lg$note == "no text layer: needs OCR"
is_cvs  <- lg$authority_acronym == "CVS" & lg$note == "no text layer: needs OCR" & lg$n_chars != "" & as.integer(lg$n_chars) < 100
cat("CDMB rows cleaned:", sum(is_cdmb), "| CVS rows dropped for retry:", sum(is_cvs), "(3 and 2 on the first run; the CVS count can differ on reruns)\n")
for (f in c(lg$saved_file[is_cdmb | is_cvs], lg$text_file[is_cdmb | is_cvs])) if (nzchar(f) && file.exists(f)) unlink(f)
lg$http_status[is_cdmb] <- "200 (HTML shell, not the PDF)"
lg$saved_file[is_cdmb] <- ""; lg$text_file[is_cdmb] <- ""; lg$n_chars[is_cdmb] <- ""
lg$note[is_cdmb] <- "failed: the new CDMB site serves an HTML shell instead of the PDF; file deleted; not OCR-able"
lg <- lg[!is_cvs, ]                                   # retried by 17b
write_excel_csv(lg, log_path, na = "")

p <- file.path(dir_int, "stage4f_urls.csv")
old <- read_csv(p, show_col_types = FALSE, col_types = cols(.default = col_character()))
add <- tribble(
  ~authority_acronym, ~url, ~why,
  "CVS", "https://cvs.gov.co/download/277/informes-de-gestion/10487/informe-de-gestion-2020.pdf", "CVS informe de gestion 2020",
  "CVS", "https://cvs.gov.co/web/wp-content/docs/planes/PAI_2020-2023_APROBADO.pdf", "CVS PAI 2020-2023 aprobado",
  "CVS", "https://cvs.gov.co/web/wp-content/docs/acuerdos/ACUERDO_No_443_Por_medio_del_cual_se_aprueba_PAI_2020-2023.pdf", "CVS Acuerdo 443 (aprueba PAI 2020-2023)",
  "CVS", "https://cvs.gov.co/audiencia-publica-presentacion-plan-de-accion-2024-2027/", "CVS pagina de la audiencia publica del plan de accion 2024-2027 (30/04/2024)",
  # The CVS download links found by the search (/download/NNN/...) answer "La url de descarga no es correcta" / "No es la categoria
  # correcta" (the file plugin needs the category id of the current listing), so the listing pages are fetched to read the real links.
  "CVS", "https://cvs.gov.co/planes/", "CVS pagina de planes (plan de accion, PAI, PGAR): listado de documentos",
  "CVS", "https://cvs.gov.co/informes-de-gestion/", "CVS pagina de informes de gestion: listado de documentos",
  "CVS", "https://cvs.gov.co/acuerdos/", "CVS pagina de acuerdos del consejo directivo: listado",
  # Real links read from the saved informes-de-gestion listing page (the planes page loads its file list with JavaScript: no static links)
  "CVS", "https://cvs.gov.co/download/1137/informes-de-gestion/21808/informe-de-gestion-2021.pdf", "CVS informe de gestion 2021",
  "CVS", "https://cvs.gov.co/download/1137/informes-de-gestion/21809/informe-de-gestion-2022.pdf", "CVS informe de gestion 2022",
  "CVS", "https://cvs.gov.co/download/1137/informes-de-gestion/21810/informe-de-gestion-2023.pdf", "CVS informe de gestion 2023",
  "CVS", "https://cvs.gov.co/download/1137/informes-de-gestion/21811/informe-de-gestion-2024.pdf", "CVS informe de gestion 2024",
  "CVS", "https://cvs.gov.co/download/1137/informes-de-gestion/21812/informe-de-gestion-2025.pdf", "CVS informe de gestion 2025"
)
write_excel_csv(bind_rows(old, filter(add, !url %in% old$url)), p)
cat(nrow(filter(add, !url %in% old$url)), "URLs added\n")

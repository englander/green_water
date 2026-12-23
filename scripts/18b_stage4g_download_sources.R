# 18b_stage4g_download_sources.R ---------------------------------------------------------
# Stage 4G. Download (a) the MADS layers of the zonas de proteccion y desarrollo de los recursos
# naturales renovables (ArcGIS FeatureServer of the MADS open-data portal) and (b) the resolutions
# and draft resolutions that list the zones' polygons.
#
# The zone geometries are for internal matching only (never written to a request file).
#
# - Copies go to data/raw/stage4g/ ; every attempt (also failures) is logged in
#   data/intermediate/stage4g_downloads.csv: original URL, final URL, file, HTTP status, access date.
# - Failures never stop the run; no attempt is made to get around access restrictions.
# - Already-downloaded URLs (status 200 in the log) are skipped, so the script can be rerun.
#
# Run from the project root:  Rscript scripts/18b_stage4g_download_sources.R

source("scripts/helpers.R")
library(httr2)

dir_g   <- file.path(dir_raw, "stage4g")
log_path <- file.path(dir_int, "stage4g_downloads.csv")
dir.create(file.path(dir_g, "layers"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(dir_g, "docs"), recursive = TRUE, showWarnings = FALSE)

# ---- What to download ------------------------------------------------------------------
# MADS open-data portal (found through the ArcGIS Hub / ArcGIS Online search, 23/12/2026)
layers <- tribble(
  ~name, ~item_id, ~service_url,
  "zonas_proteccion_otl", "2d56682f6be043b78d94470acf73fa20",
  "https://services6.arcgis.com/hxAwRYAu9QHliJ8T/arcgis/rest/services/OTL_Zona_Proteccion_Desarollo_Recurso_Natural/FeatureServer",
  "reservas_temporales", "15169b5844314a908db326f2493165e3",
  "https://services6.arcgis.com/hxAwRYAu9QHliJ8T/arcgis/rest/services/Reservas_Temporales/FeatureServer")

# Resolutions and drafts (the chain started by Res. 1814 and Res. 1628 de 2015). Official texts of 1814, 2157,
# 1987, 1675 and 1499 were not found online in a readable copy; the later acts and drafts repeat their lists.
docs <- tribble(
  ~doc_id, ~url, ~why,
  "res_1125_2021", "https://www.minambiente.gov.co/wp-content/uploads/2021/11/Resolucion-1125-de-2021.pdf", "Res. 1125 de 2021 (prorroga Res. 1814)",
  "res_0630_2023", "https://www.minambiente.gov.co/wp-content/uploads/2023/07/RESOLUCION-0630-de-2023.pdf", "Res. 630 de 2023 (prorroga Res. 1628: 6 poligonos nacionales)",
  "res_0708_2021", "https://www.minambiente.gov.co/wp-content/uploads/2021/08/resolucion-0708-de-2021.pdf", "Res. 708 de 2021 (prorroga Res. 1628)",
  "res_1004_2026", "https://www.minambiente.gov.co/wp-content/uploads/2026/09/RES.-1004-DE-06-AGO-2026-POLIGONO-8.pdf", "Res. 1004 de 2026 (poligono 8; cita Res. 1499 de 2025)",
  "res_1109_2023_vlex", "https://vlex.com.co/vid/resolucion-numero-1109-2023-951238718", "Res. 1109 de 2023 (vLex)",
  "res_0960_2019_vlex", "https://vlex.com.co/vid/resolucion-numero-0960-2019-811528389", "Res. 960 de 2019 (vLex)",
  "res_0630_2023_vlex", "https://vlex.com.co/vid/resolucion-numero-0630-2023-938631342", "Res. 630 de 2023 (vLex)",
  "memoria_justificativa_vlex", "https://vlex.com.co/vid/medio-prorroga-termino-duracion-1040164185", "Memoria justificativa de una prorroga (vLex)",
  "draft_2018_0025aj", "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2018/06/27/pr_mads_0025aj_2018.pdf", "Proyecto de resolucion MADS 0025AJ de 2018",
  "draft_2018_0041aj", "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2018/10/11/pr_mads_0041aj_2018.pdf", "Proyecto de resolucion MADS 0041AJ de 2018",
  "draft_2019_0003aj", "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2019/06/28/pr_mads_0003aj_2019.pdf", "Proyecto de resolucion MADS 0003AJ de 2019",
  "draft_2023_0011aj", "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2023/10/13/pr_mads_0011aj_2023.pdf", "Proyecto de resolucion MADS 0011AJ de 2023",
  "draft_2025_0014aj", "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2025/06/19/pr_mads_0014aj_2025.pdf", "Proyecto de resolucion MADS 0014AJ de 2025 (19/06/2025)",
  "draft_2025_0021aj", "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2025/10/06/pr_mads_0021aj_2025.pdf", "Proyecto de resolucion MADS 0021AJ de 2025 (06/10/2025)",
  "draft_2026_0026aj", "https://www.redjurista.com/Compilaciones2018/tablas_ProyectosNormas/2026/07/09/pr_ma_0026aj_2026.pdf", "Proyecto de resolucion MA 0026AJ de 2026 (09/07/2026)",
  # Primary texts (added 23/12/2026): ICBF normograma mirror (hosts the MADS acts), AMVA compilation, MADS and others
  "res_1814_2015_amva", "http://alphasig.metropol.gov.co/normograma/compilacion/docs/resolucion_minambienteds_1814_2015.htm", "Res. 1814 de 2015, AMVA compilation",
  "res_2157_2017_acmineria", "https://acmineria.com.co/acm/wp-content/uploads/normativas/res-_prorroga_-_areas-_reservas_-_res-_2157.pdf", "PDF copy named 2157; it is the 2018 draft extension of Res. 1814 as modified by 2157 (not Res. 2157 itself)",
  "res_2157_2017_mads", "https://www.minambiente.gov.co/documento-normativa/resolucion-2157-de-2017/", "Res. 2157 de 2017, MADS normativa page",
  "res_1987_2018_pdf", "https://justiciaambientalcolombia.org/wp-content/uploads/2021/09/RESOLUCION-1987-DE-2018.pdf", "Res. 1987 de 2018, PDF copy",
  "res_1675_2019_vlex", "https://vlex.com.co/vid/resolucion-numero-1675-2019-820984565", "Res. 1675 de 2019 (vLex)",
  "res_1125_2021_vlex", "https://vlex.com.co/vid/resolucion-numero-1125-2021-877854700", "Res. 1125 de 2021 (vLex)",
  "res_1501_2018_procuraduria", "https://apps.procuraduria.gov.co/normograma/compilacion/docs/resolucion_minambienteds_1501_2018.htm", "Res. 1501 de 2018 (Pisba / Cravo Sur), Procuraduria normograma",
  "consulta_prorroga_2018", "https://www.minambiente.gov.co/consulta/resolucion-por-medio-de-la-cual-se-prorroga-el-termino-de-duracion-de-las-zonas-de-proteccion-y-desarrollo-de-los-recursos-naturales-renovables-y-del-medio-ambiente-establecidas-mediante-la-resoluci/", "MADS consulta: draft extension of Res. 1814 modified by 2157",
  "consulta_prorroga_2019", "https://www.minambiente.gov.co/consulta/resolucion-por-medio-de-la-cual-se-prorroga-el-termino-de-duracion-de-las-zonas-de-proteccion-y-desarrollo-de-los-recursos-naturales-renovables-y-del-medio-ambiente-declaradas-mediante-la-resolucio-3/", "MADS consulta: draft extension 2021",
  "consulta_prorroga_2018b", "https://www.minambiente.gov.co/consulta/resolucion-por-medio-de-la-cual-se-prorroga-el-termino-de-duracion-de-las-zonas-de-proteccion-y-desarrollo-de-los-recursos-naturales-renovables-y-del-medio-ambiente-declaradas-mediante-la-resolucio/", "MADS consulta: draft extension 2019")

# ---- Log helpers -----------------------------------------------------------------------
old_log <- if (file.exists(log_path)) read_csv(log_path, show_col_types = FALSE, col_types = cols(.default = col_character())) else NULL
done <- if (is.null(old_log)) character() else old_log |> filter(http_status == "200", !grepl("_att|_page", id)) |> pull(original_url)
done_pages <- if (is.null(old_log)) character() else old_log |> filter(http_status == "200", grepl("_page$", id)) |> pull(original_url)
new_rows <- list()
log_row <- function(id, url, final = NA, file = NA, txt = NA, status = NA, ctype = NA, n = NA, note = NA)
  tibble(id = id, original_url = url, final_url = final, saved_file = file, text_file = txt,
         http_status = as.character(status), content_type = ctype, accessed = fmt_date(Sys.Date()),
         n_chars = as.character(n), note = note)

polite_get <- function(url, path = NULL, timeout = 90) {
  wait <- 1 - (as.numeric(Sys.time()) - .request_clock$last)
  if (wait > 0) Sys.sleep(wait)
  out <- tryCatch({
    r <- request(url) |> req_user_agent(USER_AGENT) |> req_timeout(timeout) |> req_retry(max_tries = 2) |>
      req_error(is_error = \(r) FALSE)
    if (is.null(path)) req_perform(r) else req_perform(r, path = path)
  }, error = \(e) conditionMessage(e))
  .request_clock$last <- as.numeric(Sys.time())
  out
}

# ---- (a) Layers ------------------------------------------------------------------------
for (i in seq_len(nrow(layers))) {
  nm <- layers$name[i]; svc <- layers$service_url[i]
  if (svc %in% done) { cat("skip", nm, "\n"); next }
  # item metadata (title, description, owner, modified)
  item_url <- paste0("https://www.arcgis.com/sharing/rest/content/items/", layers$item_id[i], "?f=json")
  r <- polite_get(item_url, file.path(dir_g, "layers", paste0(nm, "_item.json")))
  new_rows[[length(new_rows) + 1]] <- if (is.character(r)) log_row(nm, item_url, note = r) else
    log_row(paste0(nm, "_item"), item_url, resp_url(r), file.path(dir_g, "layers", paste0(nm, "_item.json")), status = resp_status(r))
  # layer 0 definition
  def_url <- paste0(svc, "/0?f=json")
  r <- polite_get(def_url, file.path(dir_g, "layers", paste0(nm, "_layerdef.json")))
  new_rows[[length(new_rows) + 1]] <- if (is.character(r)) log_row(paste0(nm, "_def"), def_url, note = r) else
    log_row(paste0(nm, "_def"), def_url, resp_url(r), file.path(dir_g, "layers", paste0(nm, "_layerdef.json")), status = resp_status(r))
  # features, in pages of 1000, as GeoJSON in WGS84
  feats <- list(); offset <- 0; status <- NA; final <- NA; err <- NA
  repeat {
    q <- paste0(svc, "/0/query?where=1%3D1&outFields=*&outSR=4326&f=geojson&resultRecordCount=1000&resultOffset=", offset)
    r <- polite_get(q)
    if (is.character(r)) { err <- r; break }
    status <- resp_status(r); final <- resp_url(r)
    if (status != 200) { err <- "HTTP error"; break }
    pg <- resp_body_string(r)
    js <- jsonlite::fromJSON(pg, simplifyVector = FALSE)
    if (!is.null(js$error)) { err <- paste("service error:", js$error$message); break }
    feats <- c(feats, js$features)
    if (length(js$features) == 0 || !isTRUE(js$properties$exceededTransferLimit)) break
    offset <- offset + length(js$features)
  }
  if (is.na(err)) {
    gj <- file.path(dir_g, "layers", paste0(nm, ".geojson"))
    writeLines(jsonlite::toJSON(list(type = "FeatureCollection", features = feats), auto_unbox = TRUE, null = "null", digits = 8), gj, useBytes = TRUE)
    new_rows[[length(new_rows) + 1]] <- log_row(nm, svc, final, gj, status = status, n = length(feats), note = paste(length(feats), "features"))
  } else new_rows[[length(new_rows) + 1]] <- log_row(nm, svc, final, status = status, note = err)
}

# ---- (b) Documents ---------------------------------------------------------------------
html_to_text <- function(path) {
  doc <- tryCatch(rvest::read_html(path), error = \(e) rvest::read_html(path, encoding = "latin1"))
  xml2::xml_remove(rvest::html_elements(doc, "script, style, noscript"))
  rvest::html_text2(doc)
}
pdf_txt <- \(f) callr::r(\(f) paste(pdftools::pdf_text(f), collapse = "\n\f\n"), args = list(f), timeout = 150)

for (i in seq_len(nrow(docs))) {
  url <- docs$url[i]; id <- docs$doc_id[i]
  if (url %in% done) { cat("skip", id, "\n"); next }
  tmp <- file.path(dir_g, "docs", paste0(id, ".download"))
  r <- polite_get(url, tmp)
  if (is.character(r)) { new_rows[[length(new_rows) + 1]] <- log_row(id, url, note = r); next }
  st <- resp_status(r); ct <- resp_content_type(r) %||% NA_character_
  if (st != 200) { unlink(tmp); new_rows[[length(new_rows) + 1]] <- log_row(id, url, resp_url(r), status = st, ctype = ct, note = "HTTP error; not saved"); next }
  is_pdf <- grepl("pdf", ct %||% "", ignore.case = TRUE) || grepl("\\.pdf($|\\?)", url, ignore.case = TRUE)
  saved <- file.path(dir_g, "docs", paste0(id, if (is_pdf) ".pdf" else ".html")); file.rename(tmp, saved)
  note <- NA_character_
  text <- tryCatch(if (is_pdf) pdf_txt(saved) else html_to_text(saved), error = \(e) { note <<- paste("text extraction failed:", conditionMessage(e)); "" })
  txt_file <- paste0(saved, ".txt"); writeLines(text, txt_file, useBytes = TRUE)
  if (nchar(str_squish(text)) < 200) note <- paste(na.omit(c(note, "little or no text (no text layer or JavaScript page)")), collapse = "; ")
  new_rows[[length(new_rows) + 1]] <- log_row(id, url, resp_url(r), saved, txt_file, st, ct, nchar(str_squish(text)), note)
}

# ---- (c) MADS normativa pages: page + attached text (PDF / ZIP / 7z) -------------------------
# Each act has a page on minambiente.gov.co that links the signed text. The page and the attachment are
# saved and logged. Archives (also nested ones) are opened with the `archive` package; only PDFs that look like
# the act itself are kept (annexes with maps, coordinates, shapefiles or studies are skipped: geometries are not needed).
enlaces <- c(
  res_1814_2015 = "resolucion-1814-de-2015", res_1628_2015 = "resolucion-1628-de-2015", res_1433_2017 = "resolucion-1433-de-2017",
  res_2157_2017 = "resolucion-2157-de-2017", res_1310_2018 = "resolucion-1310-de-2018", res_1987_2018 = "resolucion-1987-de-2018",
  res_0960_2019 = "resolucion-0960-de-2019", res_1675_2019 = "resolucion-1675-de-2019", res_1109_2023 = "resolucion-no-1109-de-2023",
  res_1499_2025 = "resolucion-no-1499-de-2025", res_0924_2025 = "resolucion-no-0924-de-04-de-julio-de-2025",
  res_1501_2018 = "resolucion-1501-de-2018", res_0855_2025 = "resolucion-no-0855-de-2025", res_0460_2026 = "resolucion-no-460-de-2026",
  res_0221_2025 = "resolucion-0221-de-2025", res_0220_2025 = "resolucion-0220-de-2025",
  res_0280_2026 = "resolucion-numero-0280-del-27-de-marzo-de-2026", res_0663_2026 = "resolucion-no-663-de-2026")
skip_name <- "anexo|mapa|coordenad|estudio|informe|cronograma|capa|shape|__MACOSX"

# Extract the PDFs of an archive that look like the act text; nested archives are opened too (depth <= 2)
extract_act_pdfs <- function(arch, exdir, depth = 1) {
  dir.create(exdir, recursive = TRUE, showWarnings = FALSE)
  ent <- archive::archive(arch)$path
  want <- ent[!grepl(skip_name, ent, ignore.case = TRUE) & grepl("\\.(pdf|zip|7z)$", ent, ignore.case = TRUE)]
  if (length(want)) archive::archive_extract(arch, dir = exdir, files = want)
  out <- list.files(exdir, pattern = "\\.pdf$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  if (depth < 2) for (n in list.files(exdir, pattern = "\\.(zip|7z)$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE))
    out <- c(out, extract_act_pdfs(n, sub("\\.(zip|7z)$", "_x", n, ignore.case = TRUE), depth + 1))
  unique(out)
}

for (id in names(enlaces)) {
  url <- paste0("https://www.minambiente.gov.co/documento-normativa/", enlaces[[id]], "/")
  if (url %in% done_pages) { cat("skip", id, "\n"); next }
  tmp <- file.path(dir_g, "docs", paste0(id, "_page.download")); r <- polite_get(url, tmp)
  if (is.character(r) || resp_status(r) != 200) { unlink(tmp); new_rows[[length(new_rows) + 1]] <- log_row(paste0(id, "_page"), url, status = if (is.character(r)) NA else resp_status(r), note = if (is.character(r)) r else "HTTP error; not saved"); next }
  page <- file.path(dir_g, "docs", paste0(id, "_page.html")); file.rename(tmp, page)
  new_rows[[length(new_rows) + 1]] <- log_row(paste0(id, "_page"), url, resp_url(r), page, status = 200, ctype = "text/html")
  html <- paste(readLines(page, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  att <- unique(str_extract_all(html, "https?://[^\"' <>]+\\.(?:pdf|zip|7z)")[[1]])
  att <- att[!grepl("Manual-de-Identidad", att)]
  for (k in seq_along(att)) {
    ext <- tolower(tools::file_ext(att[k])); aid <- paste0(id, "_att", k)
    tmp2 <- file.path(dir_g, "docs", paste0(aid, ".download")); r2 <- polite_get(att[k], tmp2, timeout = 300)
    if (is.character(r2) || resp_status(r2) != 200) { unlink(tmp2); new_rows[[length(new_rows) + 1]] <- log_row(aid, att[k], status = if (is.character(r2)) NA else resp_status(r2), note = if (is.character(r2)) r2 else "HTTP error; not saved"); next }
    saved <- file.path(dir_g, "docs", paste0(aid, ".", ext)); file.rename(tmp2, saved)
    pdfs <- tryCatch(if (ext == "pdf") saved else extract_act_pdfs(saved, file.path(dir_g, "docs", paste0(aid, "_x"))),
                     error = \(e) { new_rows[[length(new_rows) + 1]] <<- log_row(aid, att[k], resp_url(r2), saved, status = 200, note = paste("archive extraction failed:", conditionMessage(e))); character() })
    if (!length(pdfs)) new_rows[[length(new_rows) + 1]] <- log_row(aid, att[k], resp_url(r2), saved, status = 200, ctype = resp_content_type(r2), note = "no act PDF in archive")
    for (pf in pdfs) { note <- NA_character_
      text <- tryCatch(pdf_txt(pf), error = \(e) { note <<- paste("text extraction failed:", conditionMessage(e)); "" })
      writeLines(text, paste0(pf, ".txt"), useBytes = TRUE)
      if (nchar(str_squish(text)) < 1500) note <- paste(na.omit(c(note, "little or no text (scanned PDF: see 18c OCR)")), collapse = "; ")
      new_rows[[length(new_rows) + 1]] <- log_row(paste0(aid, ":", basename(pf)), att[k], resp_url(r2), pf, paste0(pf, ".txt"), 200, resp_content_type(r2), nchar(str_squish(text)), note) }
  }
  # the page itself is logged under the page URL so that a rerun skips it
}

# ---- Write the log (old rows of URLs retried now are replaced) --------------------------
new_log <- bind_rows(new_rows)
if (!is.null(old_log)) new_log <- bind_rows(filter(old_log, !original_url %in% new_log$original_url, !id %in% new_log$id), new_log)
# Pages tried earlier that gave no usable text (kept in the log as a record of what was tried)
new_log <- new_log |> mutate(note = case_when(
  grepl("_icbf$", id) ~ "Generic ICBF site template (identical page for every resolution); no resolution text",
  grepl("_redjurista$", id) ~ "Registration wall (Redjurista); no resolution text",
  TRUE ~ note))
write_excel_csv(new_log, log_path, na = "")
print(new_log |> select(id, http_status, n_chars, note), n = 60, width = 200)

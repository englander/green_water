# 14_search_runap_group1.R ---------------------------------------------------------------
# Stage 4 (revised), Stage D. For the Group 1 conceptos of Humboldt's table (rows 5-16, no RUNAP
# match so far) list every possible RUNAP match WITHOUT deciding. Three searches:
#  (1) fuzzy name: table title (col E), PDF file name, and the title inside the PDF vs RUNAP names
#      (all areas in runap_public_areas.csv + runap_marine_dropped.csv, any condition/authority);
#  (2) location: RUNAP areas that overlap the municipalities named in cols G-H or in the PDF;
#  (3) act summaries (runap_acts.csv) that contain the distinctive words of the name.
# Also reads the three unlisted PDFs. Rows 15 and 168 are skipped (decision 3).
# Outputs: data/intermediate/humboldt_group1_runap_candidates.csv, humboldt_group1_pdf_titles.csv (UTF-8 BOM)

source("scripts/helpers.R")
library(pdftools); library(tesseract); library(stringdist)
PDF_DIR <- file.path(dir_raw, "humboldt", "Conceptos - shared by Humboldt on Dec 7 2026")

# lower case, no accents, no punctuation, no generic words
norm <- function(x) x |> str_to_lower() |> stringi::stri_trans_general("Latin-ASCII") |>
  str_replace_all("[^a-z0-9 ]", " ") |> str_squish()
STOP <- c("de","del","la","las","el","los","y","en","concepto","previo","drmi","dmi","dcs","ar","pdf",
          "distrito","regional","manejo","integrado","conservacion","suelos","area","reserva","forestal",
          "protectora","productora","parque","natural","regional","cuchilla","ampliacion","para","declaratoria")
core <- function(x) norm(x) |> str_split(" ") |> map_chr(\(w) paste(setdiff(w, STOP), collapse = " "))

h <- read_csv(file.path(dir_int, "humboldt_conceptos.csv"), show_col_types = FALSE,
              col_types = cols(.default = col_character()))
g1 <- h |> filter(group == "1", excel_row != "15")
runap <- read_csv(file.path(dir_int, "runap_public_areas.csv"), show_col_types = FALSE,
                  col_types = cols(.default = col_character())) |>
  transmute(runap_code, name, condition, categoria, authority, in_template = "yes")
marine <- read_csv(file.path(dir_int, "runap_marine_dropped.csv"), show_col_types = FALSE,
                   col_types = cols(.default = col_character())) |>
  transmute(runap_code = ap_id, name = ap_nombre, condition = NA, categoria = ap_categor,
            authority = organizaci, in_template = "no (marine, dropped)")
runap_all <- bind_rows(runap, anti_join(marine, runap, by = "runap_code")) |> mutate(key = core(name))

# --- PDF text: text layer, earlier OCR, or new OCR (only the unmatched Santurban file) -----------
txt_layer <- read_rds(file.path(dir_int, "humboldt_pdf_text.rds")) |> select(file, text)
ocr_old <- bind_rows(read_rds(file.path(dir_int, "humboldt_pdf_ocr_text.rds")),
                     read_rds(file.path(dir_int, "humboldt_pdf_ocr_text2.rds"))) |>
  distinct(pdf_file, .keep_all = TRUE) |> select(file = pdf_file, text)
engine <- tesseract("spa", datapath = "data/raw/tessdata")
ocr_pdf <- function(file) {
  tmp <- tempfile("ocr_"); dir.create(tmp); n <- pdf_info(file.path(PDF_DIR, file))$pages
  imgs <- pdf_convert(file.path(PDF_DIR, file), format = "png", dpi = 300,
                      filenames = file.path(tmp, sprintf("p%03d.png", seq_len(n))), verbose = FALSE)
  out <- paste(map_chr(imgs, \(i) ocr(i, engine = engine)), collapse = "\n\f\n"); unlink(tmp, recursive = TRUE); out
}
RDS <- file.path(dir_int, "humboldt_pdf_ocr_text3.rds")
ocr_new_files <- c(g1$pdf_file[!is.na(g1$pdf_file) & !g1$pdf_file %in% txt_layer$file[nchar(txt_layer$text) > 300] &
                                 !g1$pdf_file %in% ocr_old$file],
                   "Concepto previo CDMB Santurbán 2.pdf")
ocr_new <- if (file.exists(RDS)) read_rds(RDS) else {
  x <- tibble(file = unique(ocr_new_files)) |> mutate(text = map_chr(file, \(f) { message("OCR: ", f); ocr_pdf(f) }))
  write_rds(x, RDS); x }
texts <- bind_rows(txt_layer |> filter(nchar(text) > 300) |> mutate(src = "text layer"),
                   ocr_old |> mutate(src = "ocr (digits may be misread)"),
                   ocr_new |> mutate(src = "ocr (digits may be misread)")) |>
  distinct(file, .keep_all = TRUE)

targets <- bind_rows(
  g1 |> transmute(humboldt_row = excel_row, authority, title = concepto_title, file = pdf_file,
                  munis = municipios, deptos = departamentos),
  tibble(humboldt_row = rep("unlisted", 3), authority = NA, title = NA,
         file = c("Concepto_RFPR_Yeguas.pdf", "Concepto_Previo_Ampliacion_DRMI_Los_Cedros.pdf",
                  "Concepto previo CDMB Santurbán 2.pdf"), munis = NA, deptos = NA)) |>
  left_join(texts, by = "file")

# title inside the PDF: the "Asunto" / "Ref" line(s), else the first 300 characters
pdf_title <- function(t) {
  if (is.na(t)) return(NA_character_)
  t <- str_squish(t)
  a <- str_match(t, "(?i)(?:asunto|referencia|ref\\.?)\\s*:?\\s*(.{20,260}?)(?=\\s(?:Cordial|Respetad|Apreciad|Estimad|Se[ñn]or|Doctor|Dra?\\.|Ingenier)|$)")[, 2]
  if (!is.na(a)) a else str_sub(t, 1, 300)
}
targets <- targets |> mutate(pdf_title = map_chr(text, pdf_title), pdf_chars = nchar(text))
write_excel_csv(targets |> select(humboldt_row, authority, title, file, src, pdf_chars, pdf_title),
                file.path(dir_int, "humboldt_group1_pdf_titles.csv"), na = "")

# (1) fuzzy name -----------------------------------------------------------------------------
name_queries <- targets |>
  mutate(q_table = title, q_file = str_remove(file, "\\.pdf$") |> str_replace_all("_", " "), q_pdf = pdf_title) |>
  pivot_longer(starts_with("q_"), names_to = "query_source", values_to = "query") |>
  filter(!is.na(query), core(query) != "") |>
  mutate(qk = core(query))
sim <- function(a, b) {
  # best of: Jaro-Winkler on the whole core string, and whole-word containment of the RUNAP core name
  jw <- 1 - stringdist(a, b, method = "jw", p = 0.1)
  contains <- nchar(b) >= 4 && str_detect(paste0(" ", a, " "), fixed(paste0(" ", b, " ")))
  max(jw, if (contains) 1 else 0)
}
name_hits <- name_queries |> rowwise() |> reframe(
  humboldt_row, file, query_source, query,
  runap_all |> mutate(score = map_dbl(key, \(k) sim(qk, k))) |> filter(score >= 0.88, key != "") |>
    arrange(desc(score)) |> slice_head(n = 4) |> select(runap_code, name, condition, authority, in_template, score)) |>
  mutate(search = "name")

# (2) location ---------------------------------------------------------------------------------
geo <- read_csv(file.path(dir_int, "runap_geography.csv"), show_col_types = FALSE,
                col_types = cols(.default = col_character())) |> filter(clase == "MUNICIPIO") |>
  mutate(muni_key = norm(name))
# municipalities named in the table (cols G-H) or in the first 2500 characters of the PDF
muni_universe <- unique(geo$muni_key)
muni_universe <- muni_universe[nchar(muni_universe) >= 5]
munis_in <- function(t, m) {
  s <- c(if (!is.na(m)) norm(m), if (!is.na(t)) norm(str_sub(t, 1, 2500)))
  s <- paste0(" ", paste(s, collapse = " "), " ")
  muni_universe[str_detect(s, fixed(paste0(" ", muni_universe, " ")))]
}
loc_hits <- targets |> mutate(munis_found = map2(text, munis, munis_in)) |>
  select(humboldt_row, file, munis_found) |> unnest(munis_found) |>
  inner_join(geo |> select(runap_id = runap_id, muni_key, ha, share), by = c("munis_found" = "muni_key"),
             relationship = "many-to-many") |>
  inner_join(runap_all, by = c("runap_id" = "runap_code")) |>
  transmute(humboldt_row, file, search = "location", query = munis_found, query_source = "municipality in PDF/table",
            runap_code = runap_id, name, condition, authority, in_template, score = NA_real_)

# (3) act summaries ------------------------------------------------------------------------------
acts <- read_csv(file.path(dir_int, "runap_acts.csv"), show_col_types = FALSE,
                 col_types = cols(.default = col_character())) |>
  mutate(a_norm = norm(paste(act_summary)))
act_hits <- name_queries |> filter(query_source != "q_pdf" | TRUE) |>
  mutate(words = str_split(qk, " ") |> map(\(w) w[nchar(w) >= 5])) |> filter(lengths(words) > 0) |>
  mutate(phrase = map_chr(words, \(w) paste(w, collapse = " "))) |> distinct(humboldt_row, file, phrase) |>
  rowwise() |> reframe(humboldt_row, file, query = phrase,
    acts |> filter(str_detect(a_norm, fixed(phrase))) |> distinct(runap_id, act_type, act_number, act_date) |>
      slice_head(n = 4)) |>
  inner_join(runap_all, by = c("runap_id" = "runap_code")) |>
  transmute(humboldt_row, file, search = "act summary", query, query_source = "name words in act text",
            runap_code = runap_id, name, condition, authority, in_template, score = NA_real_,
            evidence = paste(act_type, act_number, act_date))

cands <- bind_rows(name_hits, loc_hits, act_hits) |> arrange(humboldt_row, search, desc(score))
write_excel_csv(cands, file.path(dir_int, "humboldt_group1_runap_candidates.csv"), na = "")
cat("targets:", nrow(targets), " name hits:", nrow(name_hits), " location hits:", nrow(loc_hits),
    " act hits:", nrow(act_hits), "\n")

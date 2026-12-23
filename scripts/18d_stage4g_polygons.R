# 18d_stage4g_polygons.R ------------------------------------------------------------------------------------
# Stage 4G, step 3. One row per polygon per document: the polygons that each resolution, draft resolution or
# MADS layer lists, with number, name, authority, departments, municipalities and phase AS WRITTEN, plus a key
# that links the same polygon across documents.
#
# Input : the texts saved by 18b / 18c in data/raw/stage4g/docs (text layer or OCR) and the two MADS layers.
# Output: data/intermediate/stage4g_polygons.csv   (one row per polygon per document)
#         data/intermediate/stage4g_polygon_master.csv (one row per linked polygon: which documents list it)
#         data/intermediate/stage4g_documents.csv  (one row per document: date, basis, polygons listed)
#
# The zone geometries are NOT used here (names and locations come from the legal texts).
#
# Two series exist and their polygon numbers overlap (1-6), so every polygon carries a `series`:
#   "regional (Res. 1814 de 2015)" - 57 polygons, CAR areas;  "nacional (Res. 1628 de 2015)" - 6 polygons, PNN areas.
#
# Extractors (what each document type needs):
#   ex_list   articles of the form "Polígono N Name: Ubicado en jurisdicción de <authority>, departamento(s) ..., municipios ..."
#             (Res. 1814, 2157, 1987 and the draft that precedes it; Res. 1628 uses "Polígono N. Name. Ubicado en ...").
#   ex_table  status tables ("Análisis del avance"): phase, polygon number, authority and name on one row.
#   ex_mention  polygons named in the text ("Polígono 47. Cañón Río Lebrija – CDMB"), for the acts that give no list.
#   layers    the two MADS layers (etiqueta / nombre, authority, act).
# `text_basis` says where each row comes from:
#   "texto del acto firmado"  the act itself (text layer of the signed PDF, or OCR of the signed scan)
#   "borrador (proyecto)"     a draft resolution published for comment (not the signed text)
#   "copia secundaria"        a copy of an act on a third-party site (vLex)
#   "capa MADS"               the MADS open-data layer
#
# Run from the project root:  Rscript scripts/18d_stage4g_polygons.R

source("scripts/helpers.R")
library(stringdist)

dir_g <- file.path(dir_raw, "stage4g")
dl <- read_csv(file.path(dir_int, "stage4g_downloads.csv"), show_col_types = FALSE, col_types = cols(.default = col_character()), na = character())
txt_of <- function(id_prefix) {                      # text of a document: the .txt files of the log rows whose id starts with id_prefix
  f <- dl |> filter(str_starts(id, fixed(id_prefix)), nzchar(text_file), file.exists(text_file)) |> pull(text_file)
  if (!length(f)) return("")
  map_chr(f, \(x) stringi::stri_trans_nfc(paste(readLines(x, warn = FALSE, encoding = "UTF-8"), collapse = "\n"))) |> paste(collapse = "\n\f\n")
}

# ---- Authorities: canonical acronym from the name or acronym as written (also repairs OCR noise) ----------------
acr <- read_csv("data/manual/stage4f_authority_acronyms.csv", show_col_types = FALSE)
auth_tbl <- tibble(acronym = c(acr$acronym, "CORPOCHIVOR", "CORPOCALDAS", "CDMB", "CORANTIOQUIA", "CORPOURABA", "CORPONARINO", "CODECHOCO", "CORPOGUAVIO", "CORPOBOYACA", "CORPORINOQUIA", "CORPOMAGDALENA"),
                   name = c(acr$authority, rep(NA, 11)))
norm_ascii <- \(x) x |> stringi::stri_trans_general("Latin-ASCII") |> str_to_upper() |> str_replace_all("[^A-Z0-9 ]", "") |> str_squish()
auth_acr <- function(x) {                            # x: the authority text as written ("... - CORPOCALDAS"); returns the acronym or NA
  if (is.na(x) || !nzchar(x)) return(NA_character_)
  tok <- str_extract_all(norm_ascii(x), "\\b[A-Z]{3,}\\b")[[1]]
  cand <- unique(norm_ascii(auth_tbl$acronym))
  tok <- tok[!tok %in% c("CORPORACION", "AUTONOMA", "REGIONAL", "DESARROLLO", "SOSTENIBLE", "PARA", "DEFENSA", "MESETA", "BUCARAMANGA", "SANTANDER", "NORTE", "VALLE", "CAUCA", "CENTRO", "ANTIOQUIA", "ALTO", "MAGDALENA", "GUAJIRA", "BOYACA", "CALDAS", "TOLIMA", "NARINO", "SUR", "AREA", "ORINOQUIA", "CHOCO", "URABA", "CHIVOR", "AMAZONIA", "LA")]
  if (!length(tok)) return(NA_character_)
  d <- map_dbl(tok, \(t) min(stringdist(t, cand, method = "jw", p = 0.1)))
  k <- which.min(d); if (d[k] > 0.12) return(NA_character_)
  cand[which.min(stringdist(tok[k], cand, method = "jw", p = 0.1))]
}

# ---- Text clean-up -----------------------------------------------------------------------------------------------
clean_text <- function(t) {
  t <- str_replace_all(t, "(?s)Resoluci[oó]n No\\.?.{0,80}?Hoja No\\.? ?\\d+\\s*[“\"]?Por (?:la|medio de la|el) cual.{0,200}?determinaciones[”\"]?", " ")
  t <- str_replace_all(t, "F-A-DOC-03\\s+Versi[oó]n \\d+\\s+\\d{2}/\\d{2}/\\d{4}", " ")
  t <- str_replace_all(t, "[|¡¿]", " ")
  str_squish(str_replace_all(t, "\f", " "))
}

# ---- Location text -> authority / departments / municipalities (as written) -----------------------------------------
parse_location <- function(loc) {
  loc <- str_squish(loc)
  loc <- str_remove(loc, "(?i)[;,.]?\\s*y cuyas coordenadas.*$")
  loc <- str_remove(loc, "(?i)\\s*Tabla \\d+ del Anexo.*$")
  auth_full <- str_match(loc, regex("jurisdicci[oó]n\\s+(?:de|en)\\s+(?:la\\s+|el\\s+)?(.+?)(?:,|\\s+en\\s+(?:el\\s+|los\\s+)?departamentos?|\\s+departamentos?|\\s+municipios?|$)", ignore_case = TRUE))[, 2]
  dep <- str_match(loc, regex("departamentos?\\s+(?:de(?:l)?\\s+)?(.+?)(?=,?\\s*(?:y\\s+)?(?:en\\s+)?(?:los\\s+)?municipios?|;|$)", ignore_case = TRUE))[, 2]
  mun <- str_match(loc, regex("municipios?\\s+(?:de(?:l)?\\s+)?(.+)$", ignore_case = TRUE))[, 2]
  tibble(authority_as_written = str_squish(auth_full), authority_acronym = auth_acr(auth_full),
         departments = str_squish(dep), municipalities = str_squish(str_remove(mun, "[;,.\\s]+$")), location_text = loc)
}

# ---- ex_list ---------------------------------------------------------------------------------------------------------
ex_list <- function(text) {
  t <- clean_text(text)
  # style A: "Polígono 12 Name: Ubicado en jurisdicción de ..."  (Ubicado is sometimes missing)
  pa <- "Pol[ií]gonos?\\s+([0-9A-Za-z]{1,3})[.\\s]+(.{3,120}?):\\s*(?:Ubicad[oa]s?\\s+)?[eé]n\\s+(?:la\\s+)?jurisdicci[oó]n"
  # style B (Res. 1628): "Polígono 1. Name. Ubicado en el Departamento ..."
  pb <- "Pol[ií]gonos?\\s+(\\d{1,2})\\.\\s+(.{3,80}?)\\.\\s+(?:Es un .{0,120}?)?(?:Ubicad[oa]s?|que se encuentra ubicado)\\s+en\\s+"
  starts <- bind_rows(
    str_locate_all(t, regex(pa, ignore_case = TRUE))[[1]] |> as_tibble() |> mutate(style = "A"),
    str_locate_all(t, regex(pb, ignore_case = TRUE))[[1]] |> as_tibble() |> mutate(style = "B")) |> arrange(start)
  if (!nrow(starts)) return(tibble())
  # keep only the run of polygons that belongs to the article list (stop at the next ARTÍCULO / PARÁGRAFO)
  ends <- c(starts$start[-1] - 1, nchar(t))
  map_dfr(seq_len(nrow(starts)), \(i) {
    seg <- str_sub(t, starts$start[i], ends[i])
    seg <- str_remove(seg, "(?i)\\s*(PAR[AÁ]GRAFO|ART[IÍ]CULO)\\b.*$")
    re <- regex(if (starts$style[i] == "A") pa else pb, ignore_case = TRUE)
    m <- str_match(seg, re)
    loc <- str_sub(seg, str_locate(seg, re)[2] - 20 + 1)       # from just before "en jurisdicción" / "Ubicado en"
    loc <- if (starts$style[i] == "A") str_sub(seg, str_locate(seg, regex("jurisdicci[oó]n", ignore_case = TRUE))[1]) else str_sub(seg, str_locate(seg, regex("Ubicad[oa]s?|que se encuentra ubicado", ignore_case = TRUE))[1])
    bind_cols(tibble(number_raw = str_remove_all(m[2], "\\s"), name_as_written = str_squish(m[3]), phase_as_written = NA_character_),
              if (starts$style[i] == "A") parse_location(loc) else
                tibble(authority_as_written = NA_character_, authority_acronym = NA_character_, location_text = str_squish(str_remove(loc, "(?i)[;,.]?\\s*y cuyas coordenadas.*$")),
                       departments = str_squish(str_extract(loc, "(?i)(?<=Departamentos? (?:de(?:l)? )?)[A-ZÁÉÍÓÚÑa-záéíóúñ ]+?(?=\\s+(?:en|\\(|y|,)|\\.|;)")),
                       municipalities = NA_character_))
  })
}

# Number repair for OCR texts: the polygons of an article list come in increasing order (1, 2, 3, ...), so a number that breaks
# the sequence (an OCR slip such as 16 read as 18) is replaced by the one the sequence needs; the repair is recorded.
repair_sequence <- function(d) {
  num <- suppressWarnings(parse_number(d$number_raw)); fixed <- rep(FALSE, length(num))
  # A number is repaired only when its two neighbours leave a single possible value. A drop in the numbers is otherwise
  # kept: the extension acts have several lists (unchanged, expanded, reduced polygons), each starting again from a low number.
  for (i in seq_along(num)[-c(1, length(num))]) {
    if (isTRUE(num[i + 1] - num[i - 1] == 2) && !isTRUE(num[i] == num[i - 1] + 1)) { num[i] <- num[i - 1] + 1; fixed[i] <- TRUE }
  }
  d |> mutate(number_raw = if_else(fixed, as.character(num), number_raw), note = if_else(fixed, "number repaired from the list sequence (OCR slip)", NA_character_))
}

# ---- ex_table: status tables --------------------------------------------------------------------------------------------
corp_re <- "(?:CORPOCALDAS|CORANTIOQUIA|CORPONARI[ÑN]O|CORPOURAB[ÁA]|CORPONOR|CDMB|CVC|CAM|CORTOLIMA|CODECHOC[ÓO]|CORPORINOQUIA|CORPOGUAJIRA|CORPOCHIVOR|CORMACARENA|CORPOAMAZONIA|CORPOBOYAC[ÁA]|CORPOCESAR|CAS|CRQ|CRC|CDA|CARDER|CORNARE|CORPOGUAVIO)"
phase_re <- "(?:Aprestamiento|Declaratoria|Preparaci[oó]n)"
ex_table <- function(text, numbered = TRUE) {
  lines <- str_split(str_replace_all(text, "\f", "\n"), "\n")[[1]]
  a_re <- regex(paste0("^\\s*(?:", phase_re, "\\s+)?(?:(", phase_re, "|Ya|Declarad[ao]|Liberad[ao])\\s+)?(\\d{1,2}[ab]?)\\s+(", corp_re, ")\\b"), ignore_case = TRUE)
  a_re2 <- regex(paste0("^\\s*(", phase_re, ")(?:\\s+\\w+)?\\s+(\\d{1,2}[ab]?)\\s+(", corp_re, ")\\b"), ignore_case = TRUE)
  a_re3 <- regex(paste0("^\\s*(\\d{1,2}[ab]?)\\s+(", corp_re, ")\\s+(", phase_re, ")\\b"), ignore_case = TRUE)   # draft style: number corporation phase
  a_re4 <- regex(paste0("^\\s*(\\d{1,2}[ab]?)\\s+(", corp_re, ")\\s+[A-ZÁÉÍÓÚÑa-záéíóúñ]"), ignore_case = TRUE)   # number corporation name (tables of the articles)
  anchors <- map_dfr(seq_along(lines), \(i) {
    l <- lines[i]
    m2 <- str_match(l, a_re2); if (!is.na(m2[1])) return(tibble(i = i, phase = m2[2], number_raw = m2[3], corp = m2[4]))
    m3 <- str_match(l, a_re3); if (!is.na(m3[1])) return(tibble(i = i, phase = m3[4], number_raw = m3[2], corp = m3[3]))
    m4 <- str_match(l, a_re4); if (!is.na(m4[1])) return(tibble(i = i, phase = NA_character_, number_raw = m4[2], corp = m4[3]))
    tibble() })
  if (!nrow(anchors)) return(tibble())
  # name fragments: text lines between anchors, taken from the "name" column (the text right of the corporation / phase words)
  frag <- function(l) {
    l <- str_remove(l, regex(paste0("^\\s*(?:", phase_re, ")?\\s*(?:\\d{1,2}[ab]?)?\\s*(?:", corp_re, ")?\\s*(?:", phase_re, ")?"), ignore_case = TRUE))
    l <- str_remove(l, "\\s+[\\d.,\\-–]+(\\s+[\\d.,\\-–]+)*\\s*x?\\s*$")
    l <- str_remove_all(l, regex("\\b(Declarad[ao]|Liberad[ao]|Ya|Declara|do|Apresta|miento|Declarat|oria|Actual|mente|En|Subtotal.*|Total.*)\\b$", ignore_case = TRUE))
    str_squish(l)
  }
  names_tbl <- map_chr(seq_len(nrow(anchors)), \(k) {
    lo <- if (k == 1) max(1, anchors$i[k] - 3) else floor((anchors$i[k - 1] + anchors$i[k]) / 2) + 1
    hi <- if (k == nrow(anchors)) min(length(lines), anchors$i[k] + 3) else floor((anchors$i[k] + anchors$i[k + 1]) / 2)
    idx <- seq(lo, hi)
    idx <- idx[!idx %in% anchors$i[-k] | idx == anchors$i[k]]
    pieces <- map_chr(lines[idx], frag)
    pieces <- pieces[nzchar(pieces) & !str_detect(pieces, regex("^(Fase|N[°º]|Pol[ií]g|Corporaci|Nombre|Actual|Subtotal|Total|En 16|Ruta|ono|F-A-DOC|Resoluci|“Por|desarrollo|mediante|de 2018|Tabla)", ignore_case = TRUE))]
    str_squish(paste(pieces, collapse = " "))
  })
  anchors |> mutate(name_as_written = names_tbl, numbered = numbered)
}

# ---- ex_mention: polygons named in a text ("Polígono 47. Cañón Río Lebrija – CDMB") ----------------------------------------
ex_mention <- function(text) {
  t <- clean_text(text)
  m <- str_match_all(t, regex("Pol[ií]gonos?\\s+(?:No\\.?\\s*)?(\\d{1,2}\\s?[abAB]?)\\s*[.:\\-–]?\\s+((?:[A-ZÁÉÍÓÚÑ][\\wÁÉÍÓÚÑáéíóúñ]*(?:\\s+(?:de|del|la|las|los|el|y|en|-|–)\\s+|\\s+))+)", ignore_case = FALSE))[[1]]
  if (!nrow(m)) return(tibble())
  tibble(number_raw = str_remove_all(m[, 2], "\\s"), name_as_written = str_squish(str_remove(m[, 3], "\\s+(No presenta|El|La|Los|Las|Que|Se|Con|Para|Corresponde).*$"))) |>
    filter(nchar(name_as_written) >= 4)
}

# ---- Name normalisation (same rules as 17c, Stage 4F) -----------------------------------------------------------------
drop_words <- c("parque natural regional", "parque nacional natural", "parque natural", "pnr", "pnn", "drmi", "dmri", "dmi",
                "distrito regional de manejo integrado", "distrito de manejo integrado", "distrito nacional de manejo integrado",
                "reserva forestal protectora regional", "reserva forestal protectora nacional", "reserva forestal protectora",
                "reserva forestal", "rfpr", "rfpn", "rfp", "dcs", "distrito de conservacion de suelos", "area protegida regional",
                "area natural unica", "santuario de fauna y flora", "santuario de flora", "via parque", "reserva natural",
                "complejo de humedales", "area protegida", "ampliacion", "recategorizacion", "reserva", "zona", "area")
norm_name <- function(x) {
  x <- x |> stringi::stri_trans_general("Latin-ASCII") |> str_to_lower() |> str_remove_all("\\(.*?\\)") |> str_replace_all("[^a-z0-9 ]", " ")
  for (w in drop_words[order(-nchar(drop_words))]) x <- str_replace_all(x, paste0("\\b", w, "\\b"), " ")
  x |> str_replace_all("\\b(de|del|la|las|los|el|y|e|en|al|rio|cerro)\\b", " ") |> str_squish()
}
name_score <- function(a, b) {
  if (!nzchar(a)) return(rep(0, length(b)))
  jw <- 1 - stringdist(a, b, method = "jw", p = 0.1)
  ta <- str_split(a, " ")[[1]]
  soft_jac <- map_dbl(str_split(b, " "), \(tb) { hits <- sum(map_lgl(ta, \(w) any(1 - stringdist(w, tb, method = "jw", p = 0.1) >= 0.92))); hits / (length(ta) + length(tb) - hits) })
  pmax(soft_jac, if_else(jw >= 0.93, jw, 0)) * (nzchar(b))
}

# ======================================================================================================================
# Documents
# ======================================================================================================================
# text_basis: see the header. id: row id(s) of the downloads log that hold the text. Dates: from the act's own header or title
# (acts), from the publication date in the URL (drafts of the MADS consultation), from the layer's last-modified date (layers).
docs <- tribble(
  ~doc_id,            ~doc_label,                                  ~doc_date,    ~text_basis,               ~series,     ~ids,
  "res_1628_2015",    "Resolución 1628 de 2015",                   "13/07/2015", "texto del acto firmado",  "nacional",  "res_1628_2015_att1",
  "res_1814_2015",    "Resolución 1814 de 2015",                   "12/08/2015", "texto del acto firmado",  "regional",  "res_1814_2015_att1",
  "res_1433_2017",    "Resolución 1433 de 2017",                   "13/07/2017", "texto del acto firmado",  "nacional",  "res_1433_2017_att1",
  "res_2157_2017",    "Resolución 2157 de 2017",                   "23/10/2017", "texto del acto firmado",  "regional",  "res_2157_2017_att1",
  "draft_2018_0025aj","Proyecto de resolución MADS 0025AJ de 2018","27/06/2018", "borrador (proyecto)",     "nacional",  "draft_2018_0025aj",
  "res_1310_2018",    "Resolución 1310 de 2018",                   "13/07/2018", "texto del acto firmado",  "nacional",  "res_1310_2018_att1",
  "draft_2018_0041aj","Proyecto de resolución MADS 0041AJ de 2018","11/10/2018", "borrador (proyecto)",     "regional",  "draft_2018_0041aj",
  "res_1987_2018",    "Resolución 1987 de 2018",                   "22/10/2018", "texto del acto firmado",  "regional",  "res_1987_2018_att1:res 1987",
  "draft_2019_0003aj","Proyecto de resolución MADS 0003AJ de 2019","28/06/2019", "borrador (proyecto)",     "nacional",  "draft_2019_0003aj",
  "res_0960_2019",    "Resolución 960 de 2019",                    "12/07/2019", "texto del acto firmado",  "nacional",  "res_0960_2019_att1",
  "res_1675_2019",    "Resolución 1675 de 2019",                   "22/10/2019", "texto del acto firmado",  "regional",  "res_1675_2019_att1",
  "res_0708_2021",    "Resolución 708 de 2021",                    "08/07/2021", "texto del acto firmado",  "nacional",  "res_0708_2021",
  "res_1125_2021",    "Resolución 1125 de 2021",                   "21/10/2021", "texto del acto firmado",  "regional",  "res_1125_2021",
  "res_0630_2023",    "Resolución 630 de 2023",                    "06/07/2023", "texto del acto firmado",  "nacional",  "res_0630_2023",
  "draft_2023_0011aj","Proyecto de resolución MADS 0011AJ de 2023","13/10/2023", "borrador (proyecto)",     "regional",  "draft_2023_0011aj",
  "res_1109_2023",    "Resolución 1109 de 2023",                   "20/10/2023", "texto del acto firmado",  "regional",  "res_1109_2023_att1",
  "draft_2025_0014aj","Proyecto de resolución MADS 0014AJ de 2025","19/06/2025", "borrador (proyecto)",     "nacional",  "draft_2025_0014aj",
  "res_0924_2025",    "Resolución 924 de 2025",                    "04/07/2025", "texto del acto firmado",  "nacional",  "res_0924_2025_att1",
  "draft_2025_0021aj","Proyecto de resolución MADS 0021AJ de 2025","06/10/2025", "borrador (proyecto)",     "regional",  "draft_2025_0021aj",
  "res_1499_2025",    "Resolución 1499 de 2025",                   "20/10/2025", "texto del acto firmado",  "regional",  "res_1499_2025_att1")

# ---- Canonical lists: the two original resolutions -------------------------------------------------------------------
read_doc <- function(ids) map_chr(ids, txt_of) |> paste(collapse = "\n\f\n")
t1814 <- read_doc("res_1814_2015_att1"); t1628 <- read_doc("res_1628_2015_att1")
master_reg <- ex_list(t1814) |> repair_sequence() |> mutate(series = "regional", number = parse_number(number_raw))
master_nac <- ex_list(t1628) |> mutate(series = "nacional", number = parse_number(number_raw))
cat("Res. 1814:", nrow(master_reg), "polygons listed (", n_distinct(master_reg$number), "distinct numbers ); Res. 1628:", nrow(master_nac), "\n")

# Canonical key of every polygon: series + number (49a/49b -> 49, 48a/48b -> 48; the split is kept in `variant`)
master <- bind_rows(master_reg, master_nac) |>
  mutate(poly_key = paste0(if_else(series == "regional", "R", "N"), "-", formatC(number, width = 2, flag = "0")),
         name_norm = norm_name(name_as_written)) |>
  select(poly_key, series, number, canonical_name = name_as_written, canonical_authority = authority_acronym,
         canonical_departments = departments, canonical_municipalities = municipalities, name_norm)

# OCR slip in the primary list: the text-layer draft of 2018 writes "Piedemonte Andino Pacífico" (polygon 51)
master <- master |> mutate(canonical_name = if_else(poly_key == "R-51", "Piedemonte Andino Pacifico", canonical_name),
                           name_norm = norm_name(canonical_name))
# Short names under which the later acts (tables, OCR of scans) call the polygons; used only to detect a polygon in a document
alias_tbl <- tribble(~poly_key, ~alias,
  "R-03", "relictos caoba", "R-05", "humedal sapo 2", "R-08", "bajo cauca nechi", "R-11", "area corozal", "R-11", "corozal", "R-14", "zamaricote",
  "R-15", "bosque seco tropical", "R-17", "limones", "R-21", "humedales serrania abibe", "R-21", "abibe", "R-22", "peque", "R-23", "zona norte",
  "R-24", "jurisdicciones", "R-25", "bosque seco tropical sur", "R-37", "tasajero", "R-40", "almorzadero", "R-40", "almera", "R-41", "bahia honda hondita", "R-41", "bahia honda",
  "R-46", "chicamocha", "R-47", "lebrija", "R-48", "aburrido honduras", "R-49", "microcuenca tona", "R-49", "tona", "R-50", "chimayoy", "R-50", "chimayo",
  "R-51", "andino pacifica", "R-51", "andino pacifico", "R-52", "subxerofitico patia", "R-54", "paraguas",
  "N-01", "cumaribo", "N-02", "manacacias", "N-03", "san lucas", "N-04", "perija", "N-05", "sabanas humedales arauca", "N-06", "bosques secos patia")
alias_tbl <- alias_tbl |> mutate(alias_ns = str_remove_all(norm_name(alias), " "))

# ---- Detection of the polygons a document lists ---------------------------------------------------------------------
# (a) article lists (ex_list); (b) table rows with number + corporation (anchors); (c) the canonical name in the dispositive part.
# found_by records which of the three found the polygon. Only the dispositive part (after RESUELVE) counts as "listed";
# polygons found only before RESUELVE are kept with section = "considerandos" (analysis of the earlier act).
sum_amb <- \(nn) map_lgl(nn, \(n) sum(str_detect(master$name_norm, fixed(n))) > 1)
detect_doc <- function(d) {
  text <- read_doc(d$ids)
  if (!nzchar(text)) return(tibble())
  lines <- str_split(str_replace_all(text, "\f", "\n"), "\n")[[1]]
  r_line <- which(str_detect(lines, regex("^\\s*(?:RESUELVE|RESUELVE:)\\s*$", ignore_case = TRUE)))[1]
  split_txt <- function(from, to) paste(lines[seq(from, to)], collapse = "\n")
  disp <- if (is.na(r_line)) text else split_txt(r_line, length(lines))
  cons <- if (is.na(r_line)) "" else split_txt(1, r_line - 1)
  sers <- master |> filter(series == d$series)
  out <- list()
  # (a) lists
  l <- ex_list(text)
  if (nrow(l)) {
    l <- if (d$text_basis == "texto del acto firmado" && d$doc_id %in% c("res_1814_2015", "res_2157_2017", "res_1987_2018", "res_1628_2015")) repair_sequence(l) else mutate(l, note = NA_character_)
    out$a <- l |> mutate(number = parse_number(number_raw), found_by = "lista del articulado", section = "articulado")
  }
  # (b) anchors
  tb <- ex_table(text)
  if (nrow(tb)) {
    pos_disp <- if (is.na(r_line)) -Inf else r_line
    out$b <- tb |> transmute(number_raw, number = parse_number(number_raw), authority_as_written = corp, authority_acronym = map_chr(corp, auth_acr),
                              phase_as_written = phase, name_fragment = name_as_written, found_by = "fila de tabla",
                              section = if_else(i >= pos_disp, "articulado", "considerandos")) |>
      filter(!is.na(phase_as_written) | (section == "articulado" & number %in% sers$number))
  }
  # (c) canonical names in the dispositive part, matched line by line with approximate matching (OCR noise).
  # A name that is short or contained in another polygon's name (e.g. "Bosque seco") must also come with its number on the line.
  dl <- str_split(disp, "\n")[[1]]
  dl <- dl[nzchar(str_squish(dl))]
  dl_ns <- map_chr(dl, \(l) str_remove_all(norm_name(str_remove_all(l, "\\d[\\d.,]*[.,]\\d+|\\b\\d{3,}\\b")), " "))   # normalised, no spaces, area figures removed (single digits stay)
  dl_win <- map_chr(seq_along(dl_ns), \(j) paste(dl_ns[j:min(length(dl_ns), j + 2)], collapse = ""))   # a cell can wrap over up to three lines
  dl_num <- map(dl, \(l) as.integer(str_extract_all(l, "(?<![\\d.,])\\d{1,2}(?![\\d.,])")[[1]]))
  amb <- \(nn) sum(str_detect(sers$name_norm, fixed(nn))) > 1
  pats <- bind_rows(sers |> transmute(poly_key, number, pat = str_remove_all(name_norm, " "), strict0 = sum_amb(name_norm)),
                    alias_tbl |> inner_join(sers |> select(poly_key, number), by = "poly_key") |> transmute(poly_key, number, pat = alias_ns, strict0 = TRUE)) |>
    filter(nchar(pat) >= 4) |> distinct()
  hits <- map_dfr(seq_len(nrow(pats)), \(k) {
    nn <- pats$pat[k]
    strict <- nchar(nn) < 9 || pats$strict0[k] || str_detect(nn, "\\d")
    if (nn %in% c("limones", "almera", "almorzadero", "chimayo", "areacorozal", "corozal", "lebrija", "humedalsapo2", "andinopacifica", "andinopacifico", "chimayoy")) strict <- FALSE
    md <- if (strict) 0 else max(1, floor(0.15 * nchar(nn)))
    ok <- map_lgl(seq_along(dl_ns), \(j) {
      if (nchar(dl_ns[j]) < 3) return(FALSE)
      hit <- isTRUE(agrepl(nn, dl_win[j], max.distance = list(all = md), fixed = TRUE))
      if (!hit) return(FALSE)
      if (!strict) return(TRUE)
      pats$number[k] %in% unlist(dl_num[max(1, j - 1):min(length(dl_num), j + 1)])
    })
    if (any(ok)) tibble(number = pats$number[k], number_raw = as.character(pats$number[k]), name_as_written = NA_character_,
                        found_by = "nombre en el articulado (aproximado)", section = "articulado") else tibble() })
  if (nrow(hits)) out$c <- distinct(hits, number, .keep_all = TRUE)
  bind_rows(out) |> mutate(doc_id = d$doc_id)
}

NO_ANCHOR <- c("draft_2018_0041aj", "res_1987_2018")    # their tables number the rows 1, 2, 3, ... (not the polygon numbers)
det <- map_dfr(seq_len(nrow(docs)), \(i) {
  r <- detect_doc(docs[i, ])
  if (nrow(r) && docs$doc_id[i] %in% NO_ANCHOR) r <- filter(r, found_by != "fila de tabla")
  r })
det$inherited <- FALSE
# Acts that extend "the zones of Res. X" without naming the polygons (Res. 1433 de 2017: "las zonas ... identificadas en la cartografía anexa")
# list, by reference, the polygons of that act. Their rows are RECONSTRUCTED (flagged) from the referenced act.
inherits <- c(res_1433_2017 = "res_1628_2015")
for (d in names(inherits)) if (!any(det$doc_id == d & det$section == "articulado")) {
  det <- bind_rows(det, det |> filter(doc_id == inherits[[d]], section == "articulado") |> mutate(doc_id = d, found_by = paste0("heredado de ", inherits[[d]]), inherited = TRUE, note = "reconstruido: el acto prorroga las zonas de la Res. 1628 sin nombrarlas"))
}

# Link each detected row to the canonical polygon: by number (the name must not contradict it), else by name
link_one <- function(doc_id, number, name) {
  ser <- docs$series[docs$doc_id == doc_id]; m <- filter(master, series == ser)
  cand <- m |> filter(number == !!number)
  nn <- if (!is.na(name) && nzchar(name)) norm_name(name) else NA_character_
  if (nrow(cand) == 1) {
    sc <- if (is.na(nn)) 1 else name_score(nn, cand$name_norm)
    if (sc >= 0.34) return(tibble(poly_key = cand$poly_key, link_method = if (is.na(nn)) "número" else "número y nombre", link_score = round(sc, 2)))
  }
  if (!is.na(nn)) { s <- name_score(nn, m$name_norm); k <- which.max(s); if (s[k] >= 0.6) return(tibble(poly_key = m$poly_key[k], link_method = "nombre", link_score = round(s[k], 2))) }
  tibble(poly_key = NA_character_, link_method = "sin vínculo", link_score = NA_real_)
}
det <- det |> mutate(lk = pmap(list(doc_id, number, name_as_written), link_one)) |> unnest(lk)
cat("\nDetected rows:", nrow(det), "; without link:", sum(is.na(det$poly_key)), "\n")
if (any(is.na(det$poly_key))) print(det |> filter(is.na(poly_key)) |> select(doc_id, number_raw, name_as_written, found_by), n = 40)

# ---- One row per polygon per document -----------------------------------------------------------------------------------
first_non_na <- \(x) { x <- x[!is.na(x) & nzchar(x)]; if (length(x)) x[1] else NA_character_ }
rows_docs <- det |> filter(!is.na(poly_key)) |>
  group_by(doc_id, poly_key) |>
  summarise(number_as_written = first_non_na(number_raw), name_as_written = first_non_na(name_as_written),
            authority_as_written = first_non_na(authority_as_written), authority_acronym = first_non_na(authority_acronym),
            departments = first_non_na(departments), municipalities = first_non_na(municipalities),
            phase_as_written = first_non_na(phase_as_written),
            location_text = first_non_na(location_text),
            found_by = paste(sort(unique(found_by)), collapse = "; "),
            listed_in_articles = any(section == "articulado"),
            note = first_non_na(note), inherited = any(inherited), .groups = "drop") |>
  left_join(docs |> select(doc_id, document = doc_label, document_date = doc_date, text_basis, series_doc = series), by = "doc_id") |>
  mutate(source_type = case_when(
    inherited ~ "reconstruido a partir de un acto anterior (el acto no nombra los polígonos)",
    text_basis == "texto del acto firmado" ~ "texto primario (acto firmado)",
    text_basis == "borrador (proyecto)" ~ "borrador de resolución (no es el texto firmado)",
    TRUE ~ text_basis),
    departments = str_squish(str_remove_all(departments, "^[.\\s]+|[.,;\\s]+$")))

# ---- The MADS layers ------------------------------------------------------------------------------------------------------
layer_rows <- function() {
  otl <- sf::st_read(file.path(dir_g, "layers", "zonas_proteccion_otl.geojson"), quiet = TRUE) |> sf::st_drop_geometry() |> as_tibble()
  res <- sf::st_read(file.path(dir_g, "layers", "reservas_temporales.geojson"), quiet = TRUE) |> sf::st_drop_geometry() |> as_tibble()
  parse_lab <- \(x) { m <- str_match(x, regex("^Pol[ií]gono\\s+(\\d{1,2}[ab]?)\\.?\\s+(.+)$", ignore_case = TRUE)); tibble(number_raw = m[, 2], name_as_written = coalesce(m[, 3], x)) }
  a <- bind_cols(otl |> transmute(layer_id = "layer_otl", feature = local_id, area_ha, act = uab_resolucion_declaratoria, obs = uab_observacion, label = etiqueta), parse_lab(otl$etiqueta)) |>
    mutate(authority_as_written = NA_character_)
  b <- bind_cols(res |> transmute(layer_id = "layer_reservas", feature = as.character(OBJECTID), area_ha, act = acto_administrativo, obs = observaciones, label = nombre, authority_as_written = autoridad_ambiental), parse_lab(res$nombre))
  bind_rows(a, b)
}
lay <- layer_rows()
link_layer <- function(number_raw, name) {
  if (!is.na(number_raw)) {
    num <- parse_number(number_raw); nn <- norm_name(name)
    c1 <- master |> filter(number == num); s <- if (nrow(c1)) name_score(nn, c1$name_norm) else numeric()
    if (length(s) && max(s) >= 0.34) return(tibble(poly_key = c1$poly_key[which.max(s)], link_method = "número y nombre", link_score = round(max(s), 2)))
  }
  s <- name_score(norm_name(name), master$name_norm); k <- which.max(s)
  if (s[k] >= 0.6) tibble(poly_key = master$poly_key[k], link_method = "nombre", link_score = round(s[k], 2)) else tibble(poly_key = NA_character_, link_method = "sin vínculo", link_score = NA_real_)
}
lay <- lay |> mutate(lk = map2(number_raw, name_as_written, link_layer)) |> unnest(lk) |>
  mutate(poly_key = coalesce(poly_key, paste0("T-", if_else(layer_id == "layer_otl", "OTL", "RT"), "-", formatC(as.integer(factor(paste(layer_id, feature))), width = 2, flag = "0"))))
lay_docs <- tibble(doc_id = c("layer_otl", "layer_reservas"),
                   document = c("Capa MADS 'OTL Zonas de Protección y Desarrollo' (20 elementos)", "Capa MADS 'Reservas Temporales' (26 elementos)"),
                   document_date = c("09/04/2026", "09/11/2026"), text_basis = "capa MADS", series_doc = NA_character_)
rows_layer <- lay |> transmute(doc_id = layer_id, poly_key, number_as_written = number_raw, name_as_written = if_else(is.na(number_raw), label, name_as_written),
                               authority_as_written, authority_acronym = map_chr(authority_as_written, \(x) paste(na.omit(unique(map_chr(str_split(x, " - ")[[1]], auth_acr))), collapse = "; ")),
                               phase_as_written = NA_character_, found_by = "capa", listed_in_articles = TRUE,
                               note = paste0("acto en la capa: ", act, if_else(!is.na(obs) & nzchar(obs), paste0(" | observaciones: ", str_trunc(obs, 300)), ""), " | área en la capa: ", round(area_ha), " ha"),
                               feature_id = feature) |>
  left_join(lay_docs, by = "doc_id") |> mutate(source_type = "capa MADS (portal de datos abiertos)")

polys <- bind_rows(rows_docs, rows_layer) |>
  left_join(master |> select(poly_key, series, number, canonical_name), by = "poly_key") |>
  mutate(series = coalesce(series, "reserva temporal (2025-2026)"), date_sort = dmy(document_date)) |>
  group_by(poly_key) |> arrange(date_sort, .by_group = TRUE) |>
  mutate(documents_listing = paste(unique(document[listed_in_articles]), collapse = " | "), n_documents = n_distinct(doc_id[listed_in_articles])) |> ungroup() |>
  arrange(series, number, poly_key, date_sort) |>
  select(poly_key, series, number, document, document_date, source_type, number_as_written, name_as_written, canonical_name, authority_as_written, authority_acronym,
         departments, municipalities, phase_as_written, listed_in_articles, found_by, location_text, n_documents, documents_listing, note, doc_id)
write_excel_csv(polys, file.path(dir_int, "stage4g_polygons.csv"), na = "")

# ---- Documents table ----------------------------------------------------------------------------------------------------
dl_status <- tibble(doc_id = docs$doc_id, ids = docs$ids) |>
  mutate(obtained = map_chr(ids, \(i) { r <- dl |> filter(str_starts(id, fixed(i))); if (!nrow(r)) "no" else if (any(as.numeric(r$n_chars) > 1500, na.rm = TRUE)) "sí" else "texto vacío" }))
docs_out <- bind_rows(docs |> select(doc_id, document = doc_label, document_date = doc_date, text_basis), lay_docs |> select(doc_id, document, document_date, text_basis)) |>
  left_join(polys |> filter(listed_in_articles) |> count(doc_id, name = "polygons_found"), by = "doc_id") |>
  left_join(dl_status |> select(doc_id, text_obtained = obtained), by = "doc_id") |>
  mutate(polygons_found = replace_na(polygons_found, 0L))
write_excel_csv(docs_out, file.path(dir_int, "stage4g_documents.csv"), na = "")

# ---- Master: one row per linked polygon -----------------------------------------------------------------------------------
last_row <- polys |> filter(listed_in_articles) |> group_by(poly_key) |> arrange(dmy(document_date), .by_group = TRUE) |> slice_tail(n = 1) |> ungroup()
first_row <- polys |> filter(listed_in_articles) |> group_by(poly_key) |> arrange(dmy(document_date), .by_group = TRUE) |> slice_head(n = 1) |> ungroup()
ph <- polys |> filter(!is.na(phase_as_written)) |> group_by(poly_key) |> arrange(dmy(document_date), .by_group = TRUE) |> slice_tail(n = 1) |> ungroup() |>
  transmute(poly_key, last_phase_stated = str_to_sentence(phase_as_written), last_phase_document = document, last_phase_date = document_date)
master_out <- polys |> distinct(poly_key, series, number) |>
  left_join(master |> select(poly_key, canonical_name, canonical_authority, canonical_departments, canonical_municipalities), by = "poly_key") |>
  left_join(first_row |> select(poly_key, first_document = document, first_date = document_date), by = "poly_key") |>
  left_join(last_row |> select(poly_key, last_document = document, last_date = document_date), by = "poly_key") |>
  left_join(ph, by = "poly_key") |>
  left_join(polys |> filter(listed_in_articles) |> group_by(poly_key) |> summarise(n_documents = n_distinct(doc_id), documents_listing = paste(unique(document), collapse = " | "),
                                                                          in_layer_otl = any(doc_id == "layer_otl"), in_layer_reservas = any(doc_id == "layer_reservas"), .groups = "drop"), by = "poly_key") |>
  mutate(origin = if_else(poly_key %in% master$poly_key, "lista de la Res. 1814 / 1628 de 2015 (texto primario)", "solo capa / acto posterior")) |>
  arrange(series, number, poly_key)
write_excel_csv(master_out, file.path(dir_int, "stage4g_polygon_master.csv"), na = "")

cat("\nPolygons per document:\n"); print(docs_out, n = 40, width = 200)
cat("\nMaster:", nrow(master_out), "polygons;", sum(master_out$origin != "lista de la Res. 1814 / 1628 de 2015 (texto primario)"), "outside the original lists\n")

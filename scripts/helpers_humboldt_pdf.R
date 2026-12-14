# helpers_humboldt_pdf.R ----------------------------------------------------------------
# Functions that pull the issue date, request date, result and oficio number out of the text of a
# Humboldt concepto. Sourced by 09_check_humboldt_pdfs.R and 10_ocr_humboldt_pdfs.R.
# Needs tidyverse, lubridate and helpers.R (fmt_date) to be loaded.

MONTHS <- c(enero = 1, febrero = 2, marzo = 3, abril = 4, mayo = 5, junio = 6, julio = 7,
            agosto = 8, septiembre = 9, setiembre = 9, octubre = 10, noviembre = 11, diciembre = 12)
# "3 de enero de 2018", "23 de junio del año 2021", "10 de septiembre de 2021"
RE_SPDATE <- paste0("(\\d{1,2})[°º]?\\s*(?:de|del)?\\s*(", paste(names(MONTHS), collapse = "|"),
                    ")\\s*(?:de|del)?\\s*(?:año\\s*)?(\\d{4})")

# turn regex captures (day, month name / number, year) into DD/MM/AAAA text, or NA if not a real date
to_ddmmyyyy <- function(d, m, y) {
  m <- if_else(str_detect(m, "^\\d+$"), as.integer(m), unname(MONTHS[str_to_lower(m)]))
  y <- as.integer(y); y <- if_else(y < 100, y + 2000L, y)
  dt <- suppressWarnings(make_date(y, m, as.integer(d)))
  fmt_date(dt)
}
# first match of `re` in `txt`; returns the captures and a passage (+/- `w` characters)
find_first <- function(txt, re, w = 90) {
  loc <- str_locate(txt, regex(re, ignore_case = TRUE))
  if (is.na(loc[1, 1])) return(NULL)
  list(groups = str_match(txt, regex(re, ignore_case = TRUE))[1, -1],
       passage = str_sub(txt, max(1, loc[1, 1] - w), min(nchar(txt), loc[1, 2] + w)))
}
mk <- function(value = NA_character_, passage = NA_character_, how = NA_character_, candidates = NA_character_)
  tibble(value = value, passage = passage, how = how, candidates = candidates)

extract_issue_date <- function(t) {
  head_t <- str_sub(t, 1, 4000)
  # (a) header of recent letters: "Fecha: 17-05-2022"
  r <- find_first(head_t, "Fecha:\\s*(\\d{2})-(\\d{2})-(\\d{4})")
  if (!is.null(r)) return(mk(to_ddmmyyyy(r$groups[1], r$groups[2], r$groups[3]), r$passage, "header Fecha:"))
  # (b) "Bogotá, D.C., 10 de septiembre de 2021"
  r <- find_first(str_sub(t, 1, 1500), paste0("Bogot\\S*[^0-9]{0,12}", RE_SPDATE))
  if (!is.null(r)) return(mk(to_ddmmyyyy(r$groups[1], r$groups[2], r$groups[3]), r$passage, "Bogotá, <date>"))
  # (c) registration stamp of older letters: "F.REGISTRO: 16/07/16"
  r <- find_first(head_t, "F\\.?\\s*RE\\w{2,4}TR\\w\\W{0,3}\\s*(\\d{2})/(\\d{2})/(\\d{2,4})")
  if (!is.null(r)) return(mk(to_ddmmyyyy(r$groups[1], r$groups[2], r$groups[3]), r$passage, "stamp F.REGISTRO"))
  mk()
}

extract_oficio <- function(t) {
  # Humboldt's own number is printed at the top of the letter. A "radicado No." later in the body is
  # the AUTHORITY's incoming number, so only the first 450 characters are searched.
  top <- str_sub(t, 1, 450)
  r <- find_first(top, "Radicado\\s*No\\.?:?\\s*(\\d{10,})")                         # recent letters
  if (!is.null(r)) return(mk(r$groups[1], r$passage, "Radicado No. (header)"))
  r <- find_first(str_sub(t, 1, 4000), "(?:CONTESTAR|CITE)\\W{0,6}(?:CITE\\W{0,3})?N[oº°]?\\W{0,4}\\s*(20\\d\\s?\\d{6})") # stamp
  if (!is.null(r)) return(mk(str_remove_all(r$groups[1], "\\s"), r$passage, "stamp AL CONTESTAR CITE No. (OCR)"))
  mk()
}

# the authority's own radicado (its request as logged by Humboldt); information only, not compared
extract_request_radicado <- function(t) {
  r <- find_first(str_sub(t, 1, 6000), "radicad\\w*\\s*(?:No\\.?|n[uú]mero)?\\s*:?\\s*(\\d{3,})", w = 110)
  if (is.null(r)) mk() else mk(r$groups[1], r$passage, "radicado in body (authority's request)")
}

# date the authority's request reached Humboldt: a date right after "recibido/recibida..." in the
# first paragraph. If only the date of the authority's own oficio is given, it is returned with how = "oficio date".
extract_request_date <- function(t, issue_year = NA_character_) {
  body <- str_sub(t, 1, 6000)
  months <- paste(names(MONTHS), collapse = "|")
  # a gap of up to 140 characters; "No." (as in "radicado No.102001495") must not end the gap
  gap <- "(?:No\\.|[^.]){0,140}?"
  re_same <- paste0("recib\\w*", gap, "(\\d{1,2})[°º]?\\s*(?:de|del)?\\s*(", months, ")[°º]?\\s*del (mismo|presente) a[nñ]o")
  re_full <- paste0("recib\\w*", gap, RE_SPDATE)
  # a day and month with no year after them: kept as "dd/mm/????" and compared on day and month only
  re_noyear <- paste0("recib\\w*", gap, "(\\d{1,2})\\s*de\\s*(", months, ")(?!\\s*(?:de|del)?\\s*(?:a[nñ]o\\s*)?\\d{4}|\\s*del mismo)")
  # "recibido ... el día 16 de agosto del mismo año": the year is that of the first full date in the text
  yr <- find_first(body, RE_SPDATE)
  same <- str_match_all(body, regex(re_same, ignore_case = TRUE))[[1]]
  full <- str_match_all(body, regex(re_full, ignore_case = TRUE))[[1]]
  noyear <- str_match_all(body, regex(re_noyear, ignore_case = TRUE))[[1]]
  same_year <- if_else(str_to_lower(same[, 4]) == "presente" & !is.na(issue_year), issue_year, if (is.null(yr)) NA_character_ else yr$groups[3])
  cand <- c(if (nrow(same) > 0) to_ddmmyyyy(same[, 2], same[, 3], same_year),
            if (nrow(full) > 0) to_ddmmyyyy(full[, 2], full[, 3], full[, 4]),
            if (nrow(noyear) > 0) paste0(str_pad(noyear[, 2], 2, pad = "0"), "/",
                                         str_pad(MONTHS[str_to_lower(noyear[, 3])], 2, pad = "0"), "/????")) |>
    na.omit() |> unique()
  if (length(cand) > 0) {
    first_re <- if (nrow(same) > 0) re_same else if (nrow(full) > 0) re_full else re_noyear
    r <- find_first(body, first_re, w = 140)
    return(mk(cand[1], r$passage, "received date", paste(cand, collapse = "; ")))
  }
  r <- find_first(body, paste0("(?:oficio|solicitud|comunicaci\\w+|radicad\\w+)[^.]{0,100}?", RE_SPDATE), w = 140)
  if (!is.null(r)) return(mk(to_ddmmyyyy(r$groups[1], r$groups[2], r$groups[3]), r$passage, "oficio date (not receipt)"))
  mk()
}

extract_result <- function(t) {
  re <- "concepto\\W{0,3}previo\\W{0,3}(no\\W+)?favorable(\\W+(?:con\\W+recomendaciones|condicionad\\w+))?"
  hits <- str_match_all(t, regex(re, ignore_case = TRUE))[[1]]
  if (nrow(hits) == 0) {
    r <- find_first(t, "se abstiene de emitir concepto|no es viable emitir el concepto|no (?:emite|emitir[aá]) concepto", w = 150)
    return(if (is.null(r)) mk() else mk("No emite concepto (se abstiene)", r$passage, "letter declines to issue a concepto"))
  }
  norm <- function(m) case_when(!is.na(m[, 2]) ~ "No favorable",
                                str_detect(coalesce(m[, 3], ""), regex("recomend", ignore_case = TRUE)) ~ "Favorable con recomendaciones",
                                str_detect(coalesce(m[, 3], ""), regex("condicion", ignore_case = TRUE)) ~ "Favorable (condicionado)",
                                TRUE ~ "Favorable")
  vals <- unique(norm(hits))
  r <- find_first(t, re, w = 110)
  mk(paste(vals, collapse = " / "), r$passage, if (length(vals) > 1) "several different results in text" else "concepto previo ... favorable")
}

extract_all <- function(txt) {
  t <- str_squish(txt)
  alpha_share <- str_count(t, "[A-Za-zÁÉÍÓÚáéíóúñÑ ]") / max(1, nchar(t))
  issue <- extract_issue_date(t)
  bind_rows(issue_date = issue, request_date = extract_request_date(t, str_sub(issue$value, -4)),
            result = extract_result(t), oficio = extract_oficio(t),
            request_radicado = extract_request_radicado(t), .id = "field") |>
    mutate(text_alpha_share = round(alpha_share, 2))
}


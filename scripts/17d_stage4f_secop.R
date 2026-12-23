# 17d_stage4f_secop.R ------------------------------------------------------------------------
# Stage 4F. Query the SECOP open datasets on datos.gov.co (Socrata API) for contracts and processes of an
# authority whose text mentions declaratoria / aprestamiento / area protegida, etc.
#   usage:  Rscript scripts/17d_stage4f_secop.R CORANTIOQUIA CORPOCHIVOR ...   (acronyms from stage4f_authorities.csv)
# - Datasets: SECOP II contratos (jbjy-vk9h), SECOP II procesos (p6dx-8zbt), SECOP I (f789-7hwg).
# - Per authority, dataset and term: full-text search ($q, fast) restricted to the entity with a LIKE on the
#   upper-case entity name. Rows of all terms are stacked and de-duplicated.
# - Every query is logged in data/intermediate/stage4f_secop_queries.csv (URL, SoQL, rows returned, access date).
# - Raw rows go to data/raw/stage4f/secop/{acronym}_{dataset}.csv ; the union of hits for all authorities run so far
#   is rebuilt into data/intermediate/stage4f_secop_hits.csv (for hand review: the description may name an area).
# - ~1 request per second, descriptive User-Agent.

source("scripts/helpers.R")
library(httr2)

args <- commandArgs(trailingOnly = TRUE)

# Pattern for the entity name when the acronym is not in it (SECOP names are upper case, usually without accents)
entity_like <- c("CAR Cundinamarca" = "CORPORACION AUTONOMA REGIONAL DE CUNDINAMARCA",
                 "CSB" = "SUR DE BOLIVAR", "CORPOBOYACÁ" = "CORPOBOYACA", "CORPONARIÑO" = "CORPONARI",
                 "CODECHOCÓ" = "CODECHOCO", "CORPOURABÁ" = "CORPOURABA|DESARROLLO SOSTENIBLE DE URAB|DESARROLLO SOSTENIBLE DEL URAB",
                 "CORPORINOQUIA" = "REGIONAL DE LA ORINOQUIA", "CAS" = "CORPORACION AUTONOMA REGIONAL DE SANTANDER", "CRC" = "CORPORACION AUTONOMA REGIONAL DEL CAUCA",
                 "CDMB" = "MESETA DE BUCARAMANGA", "CORPOGUAJIRA" = "CORPORACION AUTONOMA REGIONAL DE LA GUAJIRA",
                 "CARDER" = "CARDER|REGIONAL DE RISARALDA", "CRQ" = "CRQ|REGIONAL DEL QUIND", "CORNARE" = "CORNARE|NEGRO Y NARE",
                 "CORMACARENA" = "CORMACARENA|MANEJO ESPECIAL LA MACARENA", "CVS" = "VALLES DEL SINU|CVS", "CAM" = "ALTO MAGDALENA",
                 "CRA" = "REGIONAL DEL ATL", "CARSUCRE" = "CARSUCRE|REGIONAL DE SUCRE",
                 "CORPOCESAR" = "CORPOCESAR|REGIONAL DEL CESAR", "CDA" = "NORTE Y ORIENTE|CDA", "CARDIQUE" = "CARDIQUE|CANAL DEL DIQUE",
                 "CORPAMAG" = "CORPAMAG|REGIONAL DEL MAGDALENA", "CORPOAMAZONIA" = "CORPOAMAZONIA|SUR DE LA AMAZON",
                 "CORPOMOJANA" = "CORPOMOJANA|MOJANA", "CORALINA" = "CORALINA|SAN ANDRES, PROVIDENCIA", "AMVA" = "AREA METROPOLITANA DEL VALLE DE ABURRA",
                 "DAGMA" = "DAGMA|GESTION DEL MEDIO AMBIENTE", "EPA Cartagena" = "EPA CARTAGENA|PUBLICO AMBIENTAL DE CARTAGENA|PUBLICO AMBIENTAL CARTAGENA|EPA-CARTAGENA",
                 "SDA" = "SECRETARIA DISTRITAL DE AMBIENTE", "Barranquilla Verde" = "BARRANQUILLA VERDE",
                 "PNN" = "PARQUES NACIONALES NATURALES|PNN", "MADS" = "MINISTERIO DE AMBIENTE")   # "|" = OR (SECOP I names carry the acronym, SECOP II the full name)
terms <- c("declaratoria", "aprestamiento", "area protegida", "areas protegidas", "manejo integrado",
           "parque natural regional", "reserva forestal protectora")

datasets <- tribble(
  ~id,          ~entity,
  "jbjy-vk9h", "nombre_entidad",
  "p6dx-8zbt", "entidad",
  "f789-7hwg", "nombre_entidad")

log_path <- file.path(dir_int, "stage4f_secop_queries.csv")
old_log <- if (file.exists(log_path)) read_csv(log_path, show_col_types = FALSE, col_types = cols(.default = col_character())) else NULL

run_one <- function(acronym, id, entity) {
  pat <- if (acronym %in% names(entity_like)) entity_like[[acronym]] else acronym
  one_term <- function(term) {
    where <- paste0("(", paste0(entity, " like '%", str_to_upper(str_split_1(pat, "\\|")), "%'", collapse = " OR "), ")")
    wait <- 1 - (as.numeric(Sys.time()) - .request_clock$last); if (wait > 0) Sys.sleep(wait)
    req <- request(paste0("https://www.datos.gov.co/resource/", id, ".json")) |>
      req_url_query(`$where` = where, `$q` = term, `$limit` = 5000) |> req_user_agent(USER_AGENT) |> req_timeout(90) |> req_retry(max_tries = 3, backoff = \(i) 3 * i)
    resp <- tryCatch(req_perform(req), error = \(e) NULL)
    .request_clock$last <- as.numeric(Sys.time())
    rows <- if (is.null(resp)) NULL else resp_body_json(resp, simplifyVector = TRUE)
    n <- if (is.null(rows) || length(rows) == 0) 0L else nrow(rows)
    if (n > 0) rows <- rows |>
      mutate(across(where(is.data.frame), \(d) d[[1]])) |>   # url fields come back as a one-column data frame
      mutate(across(everything(), \(x) map_chr(x, \(v) paste(unlist(v), collapse = "; "))))
    list(rows = if (n > 0) rows else NULL,
         log = tibble(authority_acronym = acronym, dataset = id, term = term,
                      query_url = if (is.null(resp)) NA_character_ else resp$url, soql_where = where,
                      status = if (is.null(resp)) "failed" else as.character(resp_status(resp)),
                      n_rows = as.character(n), accessed = fmt_date(Sys.Date())))
  }
  res <- map(terms, one_term)
  rows <- map(res, "rows") |> compact() |> list_rbind() |> distinct()
  dir.create(file.path(dir_raw, "stage4f", "secop"), recursive = TRUE, showWarnings = FALSE)
  if (nrow(rows) > 0) write_excel_csv(rows, file.path(dir_raw, "stage4f", "secop", paste0(slugify(acronym), "_", id, ".csv")))
  map(res, "log") |> list_rbind()
}

# With no acronym on the command line the queries are skipped and only the union of hits below is rebuilt
new_log <- if (length(args)) pmap(expand_grid(acronym = args, datasets), \(acronym, id, entity) run_one(acronym, id, entity)) |> list_rbind() else NULL
if (length(args)) {
key <- \(d) paste(d$authority_acronym, d$dataset, d$term)
all_log <- bind_rows(filter(old_log %||% new_log[0, ] |> mutate(across(everything(), as.character)), !key(old_log) %in% key(new_log)),
                     mutate(new_log, across(everything(), as.character)))
write_excel_csv(all_log, log_path)
print(new_log |> select(authority_acronym, dataset, term, status, n_rows), n = Inf)
}

# ---- Union of hits (harmonised columns) ---------------------------------------------------------------
# SECOP returns some Windows-1252 punctuation as raw control characters (U+0085 .. U+0097: curly quotes, dashes, bullet).
# Map them to the intended characters so no corrupted text reaches the CSV (Stage 5 encoding scan).
fix_c1 <- function(x) {
  from <- c("\u0085", "\u0091", "\u0092", "\u0093", "\u0094", "\u0095", "\u0096", "\u0097")
  to   <- c("\u2026", "\u2018", "\u2019", "\u201c", "\u201d", "\u2022", "\u2013", "\u2014")
  stringi::stri_replace_all_fixed(x, from, to, vectorize_all = FALSE)
}
read_hits <- function(f) {
  x <- read_csv(f, show_col_types = FALSE, col_types = cols(.default = col_character())) |> mutate(across(everything(), fix_c1))
  nm <- function(...) { c <- intersect(c(...), names(x)); if (length(c)) x[[c[1]]] else NA_character_ }
  tibble(source_file = f, entity = nm("nombre_entidad", "entidad"),
         description = nm("descripcion_del_proceso", "descripci_n_del_procedimiento", "detalle_del_objeto_a_contratar"),
         object = nm("objeto_del_contrato", "nombre_del_procedimiento", "objeto_del_contrato_a_la"),
         date = nm("fecha_de_firma", "fecha_de_publicacion_del", "fecha_de_firma_del_contrato"),
         value = nm("valor_del_contrato", "precio_base", "cuantia_contrato"),
         url = nm("urlproceso", "ruta_proceso_en_secop_i"))
}
hits <- list.files(file.path(dir_raw, "stage4f", "secop"), pattern = "\\.csv$", full.names = TRUE) |> map(read_hits) |> list_rbind() |>
  mutate(url = str_extract(url, "https?://[^ ;\"}]+"), date = str_sub(date, 1, 10)) |> arrange(entity, date)
write_excel_csv(hits, file.path(dir_int, "stage4f_secop_hits.csv"))
cat(nrow(hits), "SECOP hits in total\n")

# helpers_stage5.R ------------------------------------------------------------------
# Functions shared by the Stage 5 scripts: 21_build_master.R (the combined file) and 22_split_by_authority.R
# (one file per authority). Both build their workbooks with make_request_workbook(), so a split file is made
# exactly like the master, only with fewer rows.
#
# What make_request_workbook() does, in order:
#   1. builds the template without column 9 ("Fecha de socialización inicial"), with the Stage 5 text of "Instrucciones"
#   2. writes the filled cells in the given row order, using the NEW column numbers (old number minus 1 above column 9)
#   3. shades every pre-filled cell light green (empty priority columns keep their yellow)
#   4. adds "Fuentes": one row per filled cell, with the ORIGINAL column numbers, plus a note about the shift
source("scripts/00_build_template.R")      # helpers.R, build_template(), COLUMNAS, renumber_refs(), ...
library(openxlsx2)

# ---- Settings -----------------------------------------------------------------------------------
DROP_HEADER <- "Fecha de socialización inicial"          # the column to delete is found by its header text
N_BLANK     <- 10L                                      # blank rows for areas we do not know about
GREEN       <- "FFE2EFDA"                               # light green for pre-filled cells
YELLOW_NOTE <- "FFFFF2CC"                               # light yellow used for the two priority paragraphs
FILLS_FILE  <- file.path(dir_int, "stage1_fills.csv")    # every filled cell (written by 02_write_stage1_workbook.R)
AUTH_FILE   <- file.path(dir_int, "stage4f_authorities.csv")
ACRO_FILE   <- "data/manual/stage4f_authority_acronyms.csv"
CATEGORIAS  <- c(head(CATEGORIAS_TEMPLATE, -1), CATEGORIAS_NACIONALES, "Otra")   # same dropdown as Stage 1

DROP_COL <- which(COLUMNAS$es == DROP_HEADER)
stopifnot("column to delete not found by its header" = length(DROP_COL) == 1)
new_col <- \(old) old - (old > DROP_COL)                 # column number after the deletion

# ---- Row layout ---------------------------------------------------------------------------------
# One line per row of the workbook: number of filled cells, authority, and whether it is a "guess" row.
# A guess row is a candidate area without a RUNAP code (col 20) whose current status (col 24) is blank:
# the Humboldt list rows and the Stage 4F web-search rows. These carry a name that is our reading of a public source.
row_meta <- function(fills) {
  fills |>
    summarise(.by = row_id,
              n_filled   = n_distinct(col),
              authority  = value[col == 3][1],
              runap_code = value[col == 20][1],
              estado     = value[col == 24][1]) |>
    mutate(guess = is.na(runap_code) & is.na(estado))
}

# Row order of a request file: guess rows first (Stage 4G zone rows, ID "ZPD-...", below the other guess rows of the
# same authority, so just above the blank rows), then N_BLANK blank rows (NA), then the other rows with the
# fewest filled cells first. Ties: authority order of stage4f_authorities.csv, then the row ID (natural order).
# Returns a vector of row IDs, with NA for a blank row.
order_rows <- function(meta, auth_rank) {
  meta <- meta |> mutate(rank = unname(auth_rank[authority]), key = str_order(row_id, numeric = TRUE),
                         zone = str_starts(row_id, "ZPD-"))
  guess <- meta |> filter(guess)  |> arrange(rank, zone, key)
  rest  <- meta |> filter(!guess) |> arrange(n_filled, rank, key)
  c(guess$row_id, rep(NA_character_, N_BLANK), rest$row_id)
}

# ---- Examples for the "No conocemos los nombres..." paragraph ------------------------------------------
# Words for [fuente] of each example (the 12 examples picked by 19_stage4f_example_candidates.R). Each phrase says
# what the saved source is and its date, as written in data/manual/stage4f_candidates.csv.
MADS_2025 <- "un proyecto de resolución del Ministerio de Ambiente y Desarrollo Sostenible de 2025"
FUENTE <- c(
  "WEB-CAS-01"           = "una noticia del diario Vanguardia del 29/11/2026",
  "WEB-CORPONOR-02"      = MADS_2025,
  "WEB-CORTOLIMA-01"     = MADS_2025,
  "WEB-CVC-01"           = "un contrato publicado en el SECOP el 23/09/2020",
  "WEB-CORPOAMAZONIA-03" = "un contrato publicado en el SECOP el 02/11/2018",
  "WEB-CORPOCALDAS-01"   = MADS_2025,
  "WEB-CORPONARINO-01"   = MADS_2025,
  "WEB-CORPOGUAJIRA-02"  = "un contrato publicado en el SECOP el 01/09/2025",
  "WEB-CORPORINOQUIA-01" = MADS_2025,
  "WEB-CORANTIOQUIA-01"  = "una noticia del diario El Colombiano del 17/10/2025",
  "WEB-CODECHOCO-01"     = MADS_2025,
  "WEB-CDMB-01"          = MADS_2025
)
FALLBACK_EXAMPLE <- "WEB-CAS-01"     # authorities without an example of their own (first preferred choice: never declared, stopped)

# Urban environmental authorities: rows stay in the master, no request file (user decision of 23/12/2026)
URBAN_ACRONYMS <- c("AMVA", "DAGMA", "EPA Cartagena", "SDA", "Barranquilla Verde")

# PNN has its own example, worded and confirmed by the user (23/12/2026); not checked by the scripts
PNN_EXAMPLE <- tibble(
  candidate_id = "PNN-03", authority = "Parques Nacionales Naturales de Colombia",
  area_name = "Selvas Transicionales de Cumaribo",
  source_url = "https://www.parquesnacionales.gov.co/wp-content/uploads/2026/04/INFORME-DE-GESTION-_RENDICION-DE-CUENTAS-2025-2026_PARA-CONSULTA.pdf",
  saved_file = "data/raw/stage4f/pnn/www_parquesnacionales_gov_co_wp_content_uploads_2026_04_informe_de_ges_235f6472.pdf",
  access_date = "22/12/2026", evidence_passage = NA_character_,
  parrafo = paste0("No conocemos los nombres de las áreas cuyo proceso de declaratoria no terminó. Por ejemplo, según el informe de ",
                   "gestión de Parques Nacionales Naturales de Colombia publicado en abril de 2026, Parques Nacionales Naturales de ",
                   "Colombia inició un proceso para declarar las «Selvas Transicionales de Cumaribo», que no aparecen como declaradas ",
                   "en el RUNAP. Nos interesan todas las áreas de este tipo, aunque no estén en la hoja \"Datos\"."))

load_examples <- function() {
  ex <- read_csv(file.path(dir_int, "stage4f_example_candidates.csv"), col_types = cols(.default = col_character())) |>
    filter(pick == "yes")
  cands <- read_csv("data/manual/stage4f_candidates.csv", col_types = cols(.default = col_character())) |>
    filter(candidate_id %in% ex$candidate_id) |>
    transmute(candidate_id, authority, status_guess, source_url, saved_file, access_date,
              area_name = coalesce(na_if(corrected_name, ""), area_name_in_source), evidence_passage)
  stopifnot(setequal(ex$candidate_id, names(FUENTE)), nrow(cands) == nrow(ex))
  acro <- read_csv(ACRO_FILE, col_types = cols(.default = col_character()))
  cands |>
    left_join(acro, by = "authority") |>
    mutate(fuente = FUENTE[candidate_id],
           autoridad = paste0("la ", authority, " (", acronym, ")"),
           # a process that may have ended since the source (status not firm): hedge the claim about its status
           estado_txt = if_else(status_guess %in% c("posiblemente estancado", "desconocido", "posible coincidencia"),
                                "que según nuestra información no ha sido declarada",
                                "que no aparece como declarada en el RUNAP"),
           parrafo = paste0("No conocemos los nombres de las áreas cuyo proceso de declaratoria no terminó. Por ejemplo, según ",
                            fuente, ", ", autoridad, " inició un proceso para declarar el área «", area_name, "», ",
                            estado_txt, ". Nos interesan todas las áreas de este tipo, aunque no estén en la hoja \"Datos\"."))
}

# The example for an authority: PNN's own text, otherwise the authority's own if it has one, otherwise the
# fallback (a different authority)
pick_example <- function(examples, authority) {
  if (authority == PNN_EXAMPLE$authority) return(PNN_EXAMPLE)
  own <- filter(examples, authority == !!authority)
  if (nrow(own)) own[1, ] else filter(examples, candidate_id == FALLBACK_EXAMPLE)
}

# ---- Text of "Instrucciones" ----------------------------------------------------------------------------
TITLE_OLD  <- "Solicitud de información: iniciativas de declaratoria de áreas protegidas regionales"
TITLE_PNN  <- "Solicitud de información: iniciativas de declaratoria de áreas protegidas nacionales"
ITEM6_OLD  <- "6. Adjunte los shapefiles (.shp, .shx, .dbf, .prj) y escriba el nombre de cada archivo en las columnas de geometría. Para el polígono propuesto, envíe el delimitado en la Fase II, aunque difiera del declarado."
ITEM6_NEW  <- "6. Adjunte los shapefiles (.shp, .shx, .dbf, .prj) y escriba el nombre de cada archivo en las columnas de geometría. Para el polígono propuesto, envíe el delimitado en la Fase II, aunque difiera del declarado. Si la delimitación no se terminó, envíe el polígono preliminar más reciente. Si el polígono propuesto es igual al declarado, escriba 'Igual al declarado' en la columna 29; en ese caso no es necesario enviar el shapefile."
PRIORIDAD  <- "Prioridad: necesitamos información sobre todas las áreas para las cuales la autoridad inició un proceso de declaratoria y que aún no han sido declaradas o que nunca fueron declaradas, incluso si el proceso fue suspendido o archivado. Para estas áreas, lo más importante es: el polígono propuesto (o el más reciente), la fecha de inicio de la iniciativa, la última fase alcanzada y el motivo por el que el proceso se detuvo o se demoró. Para las áreas ya declaradas solo necesitamos las fechas de las fases indicadas en las columnas y el polígono propuesto si difiere del declarado. Los nombres en filas sin declaratoria son sugerencias nuestras a partir de fuentes públicas: por favor corríjalos o agregue filas para áreas que no conocemos. Las filas en blanco son para esas áreas."
ALCANCE_EXTRA <- " Incluya una fila por cada área para la cual la autoridad inició un proceso de declaratoria, en cualquier fase, aunque el acto de declaratoria nunca se haya expedido o aún no se haya expedido."
GREEN_LINE <- "9. Las celdas en verde claro ya fueron prellenadas con información de fuentes públicas (la hoja 'Fuentes' indica de dónde salió cada dato). Por favor confírmelas o corríjalas."
PNN_LINE   <- paste0("10. Para las áreas nacionales, las ", renumber_refs("columnas 15–17", DROP_COL),
                     " (solicitud, fecha y sentido del concepto previo) se refieren al concepto previo de la Academia Colombiana de Ciencias Exactas, Físicas y Naturales.")

# Builds the text of "Instrucciones" from the template text: stops if a line to change is not what we expect.
# kind: "car" (regional title) or "pnn" (national title and the extra line about the concepto previo)
make_instr <- function(kind, example_paragraph) {
  x <- INSTRUCCIONES
  i_title <- which(x == TITLE_OLD);                       stopifnot(length(i_title) == 1, i_title == 1)
  i_alc   <- which(str_starts(x, "Por favor incluya todas las iniciativas")); stopifnot(length(i_alc) == 1)
  i_6     <- which(str_starts(x, "6\\. Adjunte"));        stopifnot(length(i_6) == 1)
  stopifnot("Instrucciones item 6 is not the expected text" = identical(x[i_6], ITEM6_OLD))
  i_8     <- which(str_starts(x, "8\\. La hoja 'Diccionario'")); stopifnot(length(i_8) == 1)
  i_cont  <- which(x == "Contacto");                      stopifnot(length(i_cont) == 1)
  stopifnot(identical(which(x == "Alcance"), 3L), i_alc == 4L)

  x[i_6]   <- renumber_refs(ITEM6_NEW, DROP_COL)           # "columna 29" -> "columna 28"
  x[i_alc] <- paste0(x[i_alc], ALCANCE_EXTRA)
  if (kind == "pnn") x[i_title] <- TITLE_PNN
  extra <- c(GREEN_LINE, if (kind == "pnn") PNN_LINE)
  # layout: title, blank, Alcance, text, blank, Prioridad, example, blank, "Cómo diligenciar" ... item 8, new lines, blank, Contacto ...
  text <- c(x[1:i_alc], NA, PRIORIDAD, example_paragraph, NA, x[(i_alc + 2):i_8], extra, x[(i_8 + 1):length(x)])
  stopifnot(sum(text == "Contacto", na.rm = TRUE) == 1)
  n <- nchar(replace_na(text, ""))
  tall <- which(n > 105)
  list(text = text,
       bold = which(text %in% c("Alcance", "Cómo diligenciar", "Contacto")),
       tall = tall,
       tall_h = 14.25 * ceiling(n[tall] / 105),
       highlight = which(text %in% c(PRIORIDAD, example_paragraph)))
}

# ---- Writing ------------------------------------------------------------------------------------------
# Write non-NA values one contiguous run at a time, so empty cells stay truly empty
write_runs <- function(wb, sheet, col, rows, values) {
  keep <- !is.na(values); rows <- rows[keep]; values <- values[keep]
  if (!length(rows)) return(invisible(wb))
  run <- cumsum(c(TRUE, diff(rows) != 1))
  for (g in unique(run)) wb$add_data(sheet, values[run == g], dims = paste0(int2col(col), rows[run == g][1]), col_names = FALSE)
  invisible(wb)
}

# "A4:A6,A9" for a set of rows of one column (for the multi-range `dims` of the style functions)
runs_dims <- function(col, rows) {
  rows <- sort(unique(rows)); run <- cumsum(c(TRUE, diff(rows) != 1))
  paste0(int2col(col), tapply(rows, run, min), ":", int2col(col), tapply(rows, run, max), collapse = ",")
}

SHIFT_NOTE <- paste0(
  "Nota sobre la numeración: los números de columna de esta hoja son los de la plantilla original (34 columnas). ",
  "La columna ", DROP_COL, " (\"", DROP_HEADER, "\") se eliminó de las hojas 'Datos' y 'Diccionario'. ",
  "Por eso, para las columnas ", DROP_COL + 1L, " a 34 de esta hoja, el número en 'Datos' es uno menos (",
  DROP_COL + 1L, " pasa a ", DROP_COL, ", ", DROP_COL + 2L, " pasa a ", DROP_COL + 1L, ", ..., 34 pasa a 33). ",
  "Las columnas 1 a ", DROP_COL - 1L, " no cambian. La columna 'Fila en Datos' indica la fila de esa hoja.\n",
  "Numbering note: the column numbers on this sheet are those of the original 34-column template. Column ", DROP_COL,
  " (\"Fecha de socialización inicial\", first stakeholder engagement date) was deleted from 'Datos' and 'Diccionario', ",
  "so for columns ", DROP_COL + 1L, " to 34 on this sheet the column number in 'Datos' is one lower. ",
  "Columns 1 to ", DROP_COL - 1L, " are unchanged. The column 'Fila en Datos' gives the row of that sheet.")

# ids:      row IDs in sheet order (NA = blank row)
# fills:    all filled cells (row_id, col [original numbering], value, source, accessed, note)
# instr:    result of make_instr()
# example:  one-row tibble from pick_example(), written to Fuentes as the source of the example
# spare:    formatted rows to keep below the last row (so the authority can add rows)
make_request_workbook <- function(ids, fills, instr, example, spare = 0L) {
  n_rows <- length(ids)
  wb <- build_template(categorias = CATEGORIAS, n_data_rows = max(200L, n_rows + spare),
                       drop_col = DROP_COL, instr = instr)

  pos <- tibble(row_id = ids, datos_row = 3L + seq_along(ids)) |> filter(!is.na(row_id))
  f <- fills |> select(-any_of("datos_row")) |> inner_join(pos, by = "row_id") |>
    mutate(ncol = new_col(col)) |> arrange(datos_row, col)
  stopifnot("a filled cell is in the deleted column" = !any(f$col == DROP_COL),
            "a row of the file has no cells" = setequal(pos$row_id, f$row_id))

  # Datos: values, then green shading of every filled cell
  for (cc in sort(unique(f$ncol))) {
    g <- filter(f, ncol == cc)
    area_col <- new_col(32L)            # "Área declarada (ha)" is a number, everything else text
    write_runs(wb, "Datos", cc, g$datos_row, if (cc == area_col) as.numeric(g$value) else g$value)
    wb <- wb_add_fill(wb, "Datos", dims = runs_dims(cc, g$datos_row), color = wb_color(hex = GREEN))
  }

  # Instrucciones: the two priority paragraphs get a light yellow background
  for (r in instr$highlight) wb <- wb_add_fill(wb, "Instrucciones", dims = paste0("A", r), color = wb_color(hex = YELLOW_NOTE))

  # Fuentes: one row per filled cell (original column numbers), then the example's source
  ex_row <- tibble(row_id = example$candidate_id, col = "Instrucciones (ejemplo)", value = example$area_name,
                   source = paste0(example$source_url, " | saved copy: ", example$saved_file),
                   accessed = example$access_date,
                   note = paste0("Example used in the 'Instrucciones' paragraph that starts 'No conocemos los nombres'. ",
                                 if (is.na(example$evidence_passage)) "Wording confirmed by the user (23/12/2026)."
                                 else paste0("Passage: \"", example$evidence_passage, "\"")),
                   fila = NA_integer_)
  fu <- f |> transmute(row_id, col = as.character(col), value, source, accessed, note, fila = datos_row) |>
    bind_rows(ex_row)
  heads <- c("ID de fila (Row ID)", "Columna (Column no.)", "Valor (Value)", "Fuente: URL o archivo (Source)",
             "Fecha de acceso (Date accessed)", "Notas (Notes)", "Fila en Datos (Row in Datos)")
  wb$add_worksheet("Fuentes")
  for (j in seq_along(heads)) wb$add_data("Fuentes", heads[j], dims = paste0(int2col(j), "1"), col_names = FALSE)
  rr <- 2:(nrow(fu) + 1L)
  write_runs(wb, "Fuentes", 1, rr, fu$row_id)
  n_data <- sum(!is.na(fu$fila))            # data rows first (numeric column number), then the example row (text)
  write_runs(wb, "Fuentes", 2, rr[seq_len(n_data)], as.integer(fu$col[seq_len(n_data)]))
  write_runs(wb, "Fuentes", 2, rr[seq_along(rr) > n_data], fu$col[seq_along(rr) > n_data])
  write_runs(wb, "Fuentes", 3, rr, fu$value)
  write_runs(wb, "Fuentes", 4, rr, fu$source)
  write_runs(wb, "Fuentes", 5, rr, fu$accessed)
  write_runs(wb, "Fuentes", 6, rr, fu$note)
  write_runs(wb, "Fuentes", 7, rr, fu$fila)
  wb$add_data("Fuentes", "Nota sobre la numeración de columnas (Column numbering note)", dims = "I1", col_names = FALSE)
  wb$add_data("Fuentes", SHIFT_NOTE, dims = "I2", col_names = FALSE)
  last <- nrow(fu) + 1L
  wb <- wb |>
    wb_add_font("Fuentes", paste0("A1:G", last), name = "Arial", size = 11) |>
    wb_add_font("Fuentes", "I1:I2", name = "Arial", size = 11) |>
    wb_add_font("Fuentes", "A1:G1", name = "Arial", size = 11, bold = TRUE, color = wb_color(hex = "FFFFFFFF")) |>
    wb_add_font("Fuentes", "I1", name = "Arial", size = 11, bold = TRUE, color = wb_color(hex = "FFFFFFFF")) |>
    wb_add_fill("Fuentes", "A1:G1", color = wb_color(hex = "FF1F4E78")) |>
    wb_add_fill("Fuentes", "I1", color = wb_color(hex = "FF1F4E78")) |>
    wb_add_cell_style("Fuentes", "A1:I1", vertical = "center", wrap_text = TRUE) |>
    wb_add_cell_style("Fuentes", "I2:I24", vertical = "top", wrap_text = TRUE) |>
    wb_set_col_widths("Fuentes", cols = 1:9, widths = c(16, 12, 40, 70, 16, 70, 12, 3, 80) - 0.711) |>
    wb_merge_cells("Fuentes", "I2:I24") |>
    wb_freeze_pane("Fuentes", first_row = TRUE) |>
    wb_add_filter("Fuentes", rows = 1, cols = 1:7)
  list(wb = wb, fuentes_rows = nrow(fu), cells = nrow(f))
}

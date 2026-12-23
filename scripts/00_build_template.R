# 00_build_template.R --------------------------------------------------------
# Rebuilds Colombia_PA_data_request_template.xlsx from scratch with openxlsx2:
# same four sheets (Instrucciones, Datos, Diccionario, hidden Listas), headers,
# column widths, fills, merged cells, frozen panes and dropdown validations.
#
# The template file itself is never read or modified here. Two ways to use this file:
#   * Rscript scripts/00_build_template.R   -> writes data/intermediate/template_rebuilt.xlsx
#   * source("scripts/00_build_template.R") -> only defines build_template(), which the
#     output scripts call so they can extend the category list and the number of rows.
# scripts/00b_check_template.R compares the rebuilt file with the original template.

library(openxlsx2)
source("scripts/helpers.R")

# ---- 1. Content ---------------------------------------------------------------

INSTRUCCIONES <- c(
  "Solicitud de información: iniciativas de declaratoria de áreas protegidas regionales",
  NA,
  "Alcance",
  "Por favor incluya todas las iniciativas de declaratoria o ampliación de áreas protegidas iniciadas desde 2010, sin importar su estado actual: declaradas, en proceso, suspendidas, archivadas o desistidas.",
  NA,
  "Cómo diligenciar",
  "1. Use una fila por iniciativa en la hoja 'Datos'. Si un área tuvo una ampliación, regístrela en una fila aparte.",
  "2. Fechas: escriba DD/MM/AAAA. Si solo conoce el mes o el año, escriba MM/AAAA o AAAA.",
  "3. Si una fecha es aproximada, indíquelo en la columna 'Fechas estimadas'.",
  "4. Si la información no existe o no está disponible, escriba 'No disponible'. Si no aplica, escriba 'No aplica'. Por favor no deje celdas en blanco.",
  "5. Varias columnas tienen listas desplegables. Seleccione la opción que corresponda.",
  "6. Adjunte los shapefiles (.shp, .shx, .dbf, .prj) y escriba el nombre de cada archivo en las columnas de geometría. Para el polígono propuesto, envíe el delimitado en la Fase II, aunque difiera del declarado.",
  "7. Las columnas resaltadas en amarillo son prioritarias. Si no puede completar todo, por favor diligencie al menos esas.",
  "8. La hoja 'Diccionario' describe cada columna.",
  NA,
  "Contacto",
  "[Nombre, correo electrónico]"
)
INSTR_BOLD   <- c(3, 6, 16)                 # section titles (row 1 is the 13 pt title)
INSTR_TALL   <- c(4, 10, 12, 13)            # rows with a 28.5 pt height

# National categories that appear in RUNAP (Stage 1 adds them to the dropdown; the list may hold more than the data uses,
# e.g. "Vía Parque", whose only area is excluded as marine). 02 and 21 both build the dropdown from this vector.
CATEGORIAS_NACIONALES <- c("Parque Nacional Natural", "Santuario de Fauna y Flora", "Santuario de Flora",
                           "Reserva Forestal Protectora Nacional", "Distrito Nacional de Manejo Integrado",
                           "Vía Parque", "Área Natural Única", "Reserva Natural")

# Regional categories already in the template; Stage 1 adds the national ones
CATEGORIAS_TEMPLATE <- c(
  "Parque Natural Regional (PNR)", "Reserva Forestal Protectora Regional (RFPR)",
  "Distrito Regional de Manejo Integrado (DRMI)", "Distrito de Conservación de Suelos (DCS)",
  "Área de Recreación", "Otra"
)

# Dropdown lists, one per column of the hidden "Listas" sheet (A to H, in this order)
LISTAS <- list(
  categoria    = list(header = "Categoría propuesta", values = CATEGORIAS_TEMPLATE),
  proceso      = list(header = "Tipo de proceso",
                      values = c("Nueva declaratoria", "Ampliación", "Recategorización")),
  consulta     = list(header = "¿Requirió consulta previa?",
                      values = c("Sí", "No", "En determinación", "No disponible")),
  concepto     = list(header = "Sentido del concepto previo",
                      values = c("Favorable", "Favorable con recomendaciones", "No favorable",
                                 "Pendiente", "No solicitado", "No disponible")),
  estado       = list(header = "Estado actual",
                      values = c("En proceso", "Declarada", "Suspendida", "Archivada o desistida",
                                 "No disponible")),
  fase         = list(header = "Fase actual",
                      values = c("Fase I - Preparación", "Fase II - Aprestamiento",
                                 "Fase III - Declaratoria", "Declarada", "No disponible")),
  motivo       = list(header = "Motivo principal de demora o suspensión",
                      values = c("Presupuesto", "Cambio de personal o administración",
                                 "Trámites legales o administrativos", "Oposición comunitaria",
                                 "Conflicto con minería u otros usos del suelo",
                                 "Traslape con territorios étnicos", "Concepto previo no favorable",
                                 "No aplica", "Otro", "No disponible")),
  financiacion = list(header = "Fuente de financiación",
                      values = c("Recursos propios", "ONG", "Cooperación internacional",
                                 "Gobierno nacional", "Mixta", "Otra", "No disponible"))
)

# The 34 columns of "Datos" (also the rows of "Diccionario")
COLUMNAS <- tibble::tribble(
  ~es, ~en, ~desc_es, ~desc_en, ~lista, ~prioritaria, ~ancho,
  "Código interno", "Internal ID", "Código interno de la iniciativa en la autoridad ambiental", "Authority's internal ID for the initiative", NA, FALSE, 14,
  "Nombre del área", "Area name", "Nombre del área protegida propuesta o declarada", "Name of proposed or declared area", NA, TRUE, 30,
  "Autoridad ambiental", "Environmental authority", "CAR u otra autoridad ambiental que lidera el proceso", "CAR or other authority leading the process", NA, TRUE, 22,
  "Departamento(s)", "Department(s)", "Departamento(s) donde se ubica el área", "Department(s) where the area lies", NA, FALSE, 18,
  "Municipio(s)", "Municipality(ies)", "Municipio(s) donde se ubica el área", "Municipality(ies) where the area lies", NA, FALSE, 22,
  "Categoría propuesta", "Proposed category", "Categoría de manejo propuesta", "Proposed management category", "categoria", TRUE, 26,
  "Tipo de proceso", "Process type", "Declaratoria nueva, ampliación de un área existente o recategorización", "New area, expansion, or recategorization", "proceso", TRUE, 20,
  "Fecha de inicio de la iniciativa", "Initiative start date", "Fecha en que el área se identificó formalmente como prioridad (acta, plan de acción, convenio o contrato)", "Date the area was formally identified as a priority (board act, work plan, agreement or contract)", NA, TRUE, 18,
  "Fecha de socialización inicial", "First stakeholder engagement date", "Fecha de la primera reunión o comunicación con actores locales", "Date of first meeting or notice to local actors", NA, FALSE, 18,
  "Fecha de delimitación", "Delimitation date", "Fecha del polígono propuesto de la columna 29: fecha en que se terminó la delimitación en la Fase II o, si no se terminó, fecha del borrador enviado.", "Date of the proposed boundary in column 29: date delimitation was finished in Phase II or, if not finished, date of the draft sent.", NA, TRUE, 18,
  "¿Requirió consulta previa?", "Prior consultation required?", "¿Se requirió consulta previa con comunidades étnicas?", "Was prior consultation with ethnic communities required?", "consulta", FALSE, 16,
  "Fecha de inicio de consulta previa", "Prior consultation start date", "Fecha de inicio de la consulta previa (si aplica)", "Start date of prior consultation (if applicable)", NA, FALSE, 18,
  "Fecha de cierre de consulta previa", "Prior consultation end date", "Fecha de protocolización o cierre de la consulta previa (si aplica)", "End date of prior consultation (if applicable)", NA, FALSE, 18,
  "Fecha del documento síntesis", "Summary document date", "Fecha de finalización del documento síntesis (Fase III)", "Date the summary document was completed (Phase III)", NA, FALSE, 18,
  "Fecha de solicitud de concepto previo", "Expert opinion request date", "Fecha en que se solicitó el concepto previo al instituto de investigación", "Date the prior opinion was requested from the research institute", NA, FALSE, 18,
  "Fecha del concepto previo", "Expert opinion date", "Fecha en que se emitió el concepto previo", "Date the prior opinion was issued", NA, FALSE, 18,
  "Sentido del concepto previo", "Expert opinion result", "Resultado del concepto previo", "Result of the prior opinion", "concepto", FALSE, 20,
  "Fecha del acto de declaratoria", "Declaration date", "Fecha del acto administrativo de declaratoria o ampliación", "Date of the declaration act", NA, TRUE, 18,
  "Número del acto de declaratoria", "Declaration act number", "Número del acuerdo o resolución de declaratoria", "Number of the declaration act", NA, FALSE, 16,
  "Código RUNAP", "RUNAP code", "Código de registro en el RUNAP", "RUNAP registry code", NA, FALSE, 14,
  "Fecha de inscripción en RUNAP", "RUNAP registration date", "Fecha de inscripción en el RUNAP", "RUNAP registration date", NA, FALSE, 18,
  "Fecha de adopción del plan de manejo", "Management plan date", "Fecha de adopción del plan de manejo", "Management plan adoption date", NA, FALSE, 18,
  "Fechas estimadas", "Estimated dates", "Indique cuáles fechas de esta fila son aproximadas o estimadas", "List which dates in this row are approximate or estimated", NA, FALSE, 22,
  "Estado actual", "Current status", "Estado actual de la iniciativa", "Current status of the initiative", "estado", TRUE, 18,
  "Fase actual", "Current phase", "Última fase alcanzada según la Resolución 1125 de 2015", "Latest phase reached under Resolución 1125 de 2015", "fase", TRUE, 20,
  "Fecha de última actuación", "Date of last activity", "Fecha de la última actuación documentada", "Date of last documented step", NA, TRUE, 18,
  "Motivo principal de demora o suspensión", "Main reason for delay or suspension", "Seleccione una opción o escriba el motivo con sus palabras.", "Select an option or state the reason in your own words.", "motivo", TRUE, 28,
  "Fuente de financiación", "Funding source", "Fuente principal de financiación del proceso", "Main funding source for the process", "financiacion", FALSE, 20,
  "Nombre del shapefile del polígono propuesto", "Proposed boundary shapefile name", "Nombre del archivo shapefile adjunto con el polígono delimitado en la Fase II (no el declarado). Envíe el borrador más reciente si la delimitación no se ha completado. Si es igual al declarado, escriba 'Igual al declarado'.", "File name of attached shapefile with the Phase II proposed boundary (not the declared one). Send the most recent draft if delimitation wasn't finished. If identical to the declared boundary, write 'Identical to declared'.", NA, TRUE, 28,
  "Nombre del shapefile del polígono declarado", "Declared boundary shapefile name", "Nombre del archivo shapefile adjunto con el polígono declarado (si aplica)", "File name of attached shapefile with the declared boundary (if applicable)", NA, FALSE, 28,
  "Área propuesta (ha)", "Proposed area (ha)", "Área del polígono propuesto en hectáreas", "Proposed area in hectares", NA, FALSE, 14,
  "Área declarada (ha)", "Declared area (ha)", "Área declarada en hectáreas (si aplica)", "Declared area in hectares (if applicable)", NA, FALSE, 14,
  "Documentos soporte", "Supporting documents", "Enlaces o nombres de archivos adjuntos que respaldan las fechas", "Links or attached file names supporting the dates", NA, FALSE, 30,
  "Observaciones", "Notes", "Comentarios adicionales", "Additional comments", NA, FALSE, 36
)
stopifnot(nrow(COLUMNAS) == 34)

# Column groups in row 1 of "Datos": name, first and last column, header fill
GRUPOS <- tibble::tribble(
  ~grupo,             ~desde, ~hasta, ~color,
  "Identificación",        1,      7, "FF1F4E78",
  "Fechas del proceso",    8,     23, "FF2E75B6",
  "Estado y motivos",     24,     28, "FF548235",
  "Geometría",            29,     32, "FFBF8F00",
  "Soporte",              33,     34, "FF7F7F7F"
)

# Dropdown columns of "Datos" (column number -> entry of LISTAS)
LISTA_ORDEN <- names(LISTAS)

# Dropdown columns that keep their list but also accept typed text ("information" error
# style: the user gets a notice and may continue, instead of a block)
LISTA_LIBRE <- 27L

# Row heights (points) of "Diccionario" rows 2 to 35; NA rows keep the default height
DICC_ALTURAS <- c(
  28.5, 28.5, 28.5, NA, NA, 71.25, 28.5, 42.75, 28.5, 57, 28.5, 28.5, 28.5, 28.5, 28.5, 28.5,
  42.75, 28.5, 28.5, 28.5, 28.5, 28.5, 28.5, 28.5, 42.75, NA, 99.75, 42.75, 71.25, 28.5, NA, NA,
  28.5, NA
)

# ---- 2. Style constants ---------------------------------------------------------

GRIS_BORDE <- wb_color(hex = "FFA6A6A6")
BLANCO     <- wb_color(hex = "FFFFFFFF")

# Thin grey border on every edge of every cell in `dims`
borde_fino <- function(wb, sheet, dims) {
  wb_add_border(
    wb, sheet, dims,
    top_border = "thin", bottom_border = "thin", left_border = "thin", right_border = "thin",
    top_color = GRIS_BORDE, bottom_color = GRIS_BORDE, left_color = GRIS_BORDE, right_color = GRIS_BORDE,
    inner_hgrid = "thin", inner_hcolor = GRIS_BORDE, inner_vgrid = "thin", inner_vcolor = GRIS_BORDE
  )
}

fuente_arial <- function(wb, sheet, dims, ...) wb_add_font(wb, sheet, dims, name = "Arial", size = 11, ...)

# openxlsx2 adds 0.711 to every column width it writes; subtract it so the XML width equals the template's
ancho_xml <- function(w) w - 0.711

# ---- 3. Builder -----------------------------------------------------------------

# Column references in text ("columna 29", "columnas 15–17", "column 29") after column `drop` is deleted:
# every number above `drop` goes down by one (Stage 5 deletes column 9).
renumber_refs <- function(x, drop) {
  shift <- \(n) ifelse(as.integer(n) > drop, as.integer(n) - 1L, as.integer(n))
  str_replace_all(x, "(?i)(columnas?|columns?) (\\d+)(?:([\u2013-])(\\d+))?", \(m) {
    g <- str_match(m, "(?i)(columnas?|columns?) (\\d+)(?:([\u2013-])(\\d+))?")
    paste0(g[, 2], " ", shift(g[, 3]), if_else(is.na(g[, 5]), "", paste0(g[, 4], shift(g[, 5]))))
  })
}

# categorias:  entries for the category dropdown (Listas column A)
# n_data_rows: number of formatted data rows in "Datos" (the template has 200)
# drop_col:    NULL, or the number of one column of the 34 to leave out (Stage 5: "Fecha de socialización inicial").
#              Headers, widths, groups, dropdown columns, Diccionario rows and column references in the text are
#              renumbered. The 34-column template is the default.
# instr:       NULL, or list(text, bold, tall, tall_h) to replace the text of "Instrucciones": the rows of its bold lines,
#              the rows that are taller and their heights in points (tall_h, default 28.5)
build_template <- function(categorias = CATEGORIAS_TEMPLATE, n_data_rows = 200L, drop_col = NULL, instr = NULL) {
  # Local copies of the column definitions, so the code below is the same with or without a deleted column
  if (!is.null(drop_col)) {
    stopifnot(length(drop_col) == 1, drop_col %in% seq_len(nrow(COLUMNAS)))
    COLUMNAS     <- COLUMNAS[-drop_col, ] |> mutate(across(c(desc_es, desc_en), \(x) renumber_refs(x, drop_col)))
    GRUPOS       <- GRUPOS |> mutate(desde = desde - (desde > drop_col), hasta = hasta - (hasta >= drop_col))
    DICC_ALTURAS <- DICC_ALTURAS[-drop_col]
    LISTA_LIBRE  <- ifelse(LISTA_LIBRE > drop_col, LISTA_LIBRE - 1L, LISTA_LIBRE)
  }
  INSTR_TALL_H <- 28.5
  if (!is.null(instr)) { INSTRUCCIONES <- instr$text; INSTR_BOLD <- instr$bold; INSTR_TALL <- instr$tall; INSTR_TALL_H <- instr$tall_h %||% 28.5 }
  nc    <- nrow(COLUMNAS)                      # number of columns of "Datos"
  ultcol <- int2col(nc)                        # letter of the last column
  listas <- LISTAS
  listas$categoria$values <- categorias
  ultima <- 3L + n_data_rows                      # last formatted row of "Datos"
  prioritarias <- which(COLUMNAS$prioritaria)

  wb <- wb_workbook() |> wb_set_base_font(font_size = 11, font_name = "Calibri")
  for (hoja in c("Instrucciones", "Datos", "Diccionario")) wb$add_worksheet(hoja)
  wb$add_worksheet("Listas", visible = FALSE)

  ## Instrucciones ------------------------------------------------------------
  n_instr <- length(INSTRUCCIONES)
  for (i in which(!is.na(INSTRUCCIONES))) {
    wb$add_data("Instrucciones", INSTRUCCIONES[i], dims = paste0("A", i), col_names = FALSE)
  }
  dims_all <- paste0("A1:A", n_instr)
  wb <- wb |>
    fuente_arial("Instrucciones", dims_all) |>
    wb_add_font("Instrucciones", "A1", name = "Arial", size = 13, bold = TRUE) |>
    wb_add_font("Instrucciones", paste0("A", INSTR_BOLD, collapse = ","), name = "Arial", size = 11, bold = TRUE) |>
    wb_add_cell_style("Instrucciones", dims_all, vertical = "top", wrap_text = TRUE) |>
    wb_set_col_widths("Instrucciones", cols = 1, widths = ancho_xml(110)) |>
    wb_set_row_heights("Instrucciones", rows = 1, heights = 16.5) |>
    wb_set_row_heights("Instrucciones", rows = INSTR_TALL, heights = INSTR_TALL_H)

  ## Datos --------------------------------------------------------------------
  # Row 1: merged column-group banners
  for (g in seq_len(nrow(GRUPOS))) {
    d1 <- paste0(int2col(GRUPOS$desde[g]), "1")
    dims <- paste0(d1, ":", int2col(GRUPOS$hasta[g]), "1")
    wb$add_data("Datos", GRUPOS$grupo[g], dims = d1, col_names = FALSE)
    wb <- wb |>
      wb_merge_cells("Datos", dims) |>
      wb_add_fill("Datos", dims, color = wb_color(hex = GRUPOS$color[g])) |>
      borde_fino("Datos", dims) |>
      fuente_arial("Datos", d1, bold = TRUE, color = BLANCO) |>
      wb_add_cell_style("Datos", d1, horizontal = "center", vertical = "center")
  }

  # Rows 2 and 3: Spanish and English headers
  wb$add_data("Datos", as.data.frame(t(paste0(seq_len(nc), ". ", COLUMNAS$es))), dims = "A2", col_names = FALSE)
  wb$add_data("Datos", as.data.frame(t(COLUMNAS$en)), dims = "A3", col_names = FALSE)
  wb <- wb |>
    wb_add_fill("Datos", paste0("A2:", ultcol, "2"), color = wb_color(hex = "FFDDEBF7")) |>
    fuente_arial("Datos", paste0("A2:", ultcol, "2"), bold = TRUE) |>
    wb_add_font("Datos", paste0("A3:", ultcol, "3"), name = "Arial", size = 9, italic = TRUE, color = wb_color(hex = "FF595959")) |>
    wb_add_cell_style("Datos", paste0("A2:", ultcol, "3"), horizontal = "center", vertical = "center", wrap_text = TRUE) |>
    borde_fino("Datos", paste0("A2:", ultcol, "3")) |>
    wb_set_row_heights("Datos", rows = 2, heights = 48) |>
    wb_set_row_heights("Datos", rows = 3, heights = 30)

  # Data rows: text format, light-yellow fill on priority columns
  dims_datos <- paste0("A4:", ultcol, ultima)
  wb <- wb |>
    wb_add_numfmt("Datos", dims_datos, numfmt = 49) |>
    fuente_arial("Datos", dims_datos) |>
    borde_fino("Datos", dims_datos)
  for (j in prioritarias) {
    col <- int2col(j)
    wb <- wb |>
      wb_add_fill("Datos", paste0(col, "2"), color = wb_color(hex = "FFFFF2CC")) |>
      wb_add_fill("Datos", paste0(col, "4:", col, ultima), color = wb_color(hex = "FFFFFBEA"))
  }

  wb <- wb |>
    wb_set_col_widths("Datos", cols = seq_len(nc), widths = ancho_xml(COLUMNAS$ancho)) |>
    wb_freeze_pane("Datos", first_active_row = 4, first_active_col = 3)

  # Dropdown validations point at the hidden "Listas" sheet
  for (j in which(!is.na(COLUMNAS$lista))) {
    k <- match(COLUMNAS$lista[j], LISTA_ORDEN)
    rango <- sprintf("Listas!$%s$2:$%s$%d", int2col(k), int2col(k), length(listas[[k]]$values) + 1L)
    col <- int2col(j)
    wb <- wb_add_data_validation(
      wb, "Datos", dims = paste0(col, "4:", col, ultima),
      type = "list", value = rango, allow_blank = TRUE,
      show_input_msg = FALSE, show_error_msg = TRUE,
      error_style = if (j %in% LISTA_LIBRE) "information" else "stop",
      # free-text columns reuse their Diccionario description as the notice, so the two always match
      error_title = if (j %in% LISTA_LIBRE) "Texto libre" else "Valor no válido",
      error = if (j %in% LISTA_LIBRE) COLUMNAS$desc_es[j] else "Seleccione una opción de la lista."
    )
  }

  ## Diccionario --------------------------------------------------------------
  grupo_col <- rep(GRUPOS$grupo, times = GRUPOS$hasta - GRUPOS$desde + 1)
  opciones <- map_chr(COLUMNAS$lista, \(l) {
    if (is.na(l)) "Texto libre / fecha" else paste(listas[[l]]$values, collapse = "; ")
  })
  dicc <- tibble::tibble(
    `#` = seq_len(nc), Grupo = grupo_col, Columna = COLUMNAS$es, `Column (EN)` = COLUMNAS$en,
    `Descripción` = COLUMNAS$desc_es, `Description (EN)` = COLUMNAS$desc_en, Opciones = opciones
  )
  wb$add_data("Diccionario", dicc, dims = "A1", col_names = TRUE)
  wb$add_data("Diccionario", "Prioritaria", dims = "H1", col_names = FALSE)
  for (j in prioritarias) wb$add_data("Diccionario", "Sí", dims = paste0("H", j + 1L), col_names = FALSE)

  wb <- wb |>
    fuente_arial("Diccionario", paste0("A1:H", nc + 1L)) |>
    borde_fino("Diccionario", paste0("A1:H", nc + 1L)) |>
    wb_add_cell_style("Diccionario", paste0("A2:H", nc + 1L), vertical = "top", wrap_text = TRUE) |>
    wb_add_fill("Diccionario", "A1:H1", color = wb_color(hex = "FF1F4E78")) |>
    wb_add_font("Diccionario", "A1:H1", name = "Arial", size = 11, bold = TRUE, color = BLANCO) |>
    wb_add_cell_style("Diccionario", "A1:H1", vertical = "center", wrap_text = TRUE)
  for (j in prioritarias) {
    wb <- wb_add_fill(wb, "Diccionario", paste0("A", j + 1L, ":H", j + 1L), color = wb_color(hex = "FFFFF2CC"))
  }

  # Row heights: the template's values, except row 7 grows if the category list grows
  alturas <- DICC_ALTURAS
  if (!identical(categorias, CATEGORIAS_TEMPLATE)) {
    alturas[6] <- 14.25 * ceiling(nchar(opciones[6]) / 38)
  }
  filas <- which(!is.na(alturas))
  wb <- wb |>
    wb_set_col_widths("Diccionario", cols = 1:8, widths = ancho_xml(c(5, 18, 30, 28, 45, 45, 45, 11))) |>
    wb_set_row_heights("Diccionario", rows = filas + 1L, heights = alturas[filas]) |>
    wb_freeze_pane("Diccionario", first_row = TRUE)

  ## Listas (hidden) ----------------------------------------------------------
  for (k in seq_along(listas)) {
    col <- int2col(k)
    wb$add_data("Listas", listas[[k]]$header, dims = paste0(col, "1"), col_names = FALSE)
    wb$add_data("Listas", listas[[k]]$values, dims = paste0(col, "2"), col_names = FALSE)
  }
  for (k in seq_along(listas)) {            # style only the cells that hold a value
    wb <- fuente_arial(wb, "Listas", paste0(int2col(k), "1:", int2col(k), length(listas[[k]]$values) + 1L))
  }
  wb <- wb |>
    wb_add_font("Listas", "A1:H1", name = "Arial", size = 11, bold = TRUE) |>
    wb_set_col_widths("Listas", cols = 1:8, widths = ancho_xml(40))

  wb
}

# ---- 4. Run as a script -----------------------------------------------------------
if (sys.nframe() == 0L) {
  wb <- build_template()
  out <- file.path(dir_int, "template_rebuilt.xlsx")
  wb_save(wb, out, overwrite = TRUE)
  message("Template rebuilt: ", out)
}

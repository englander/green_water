# 23_check_final.R ---------------------------------------------------------------------
# Stage 5 checks of the master workbook and every file in output/requests/. Reads each file back and tests:
#   structure   the five sheets, hidden "Listas", 33 headers numbered 1-33, no trace of column 9 "Fecha de socialización inicial"
#   dropdowns   every validation sits on the right column and points at the right list; no value in a dropdown column
#               is outside its list (so Excel would not flag existing data)
#   fills       every filled cell is light green, every empty priority cell is light yellow, other empty cells have no fill,
#               the priority headers are yellow
#   rows        guess rows first, then 10 blank rows, then the rest with non-decreasing number of filled cells
#   Fuentes     one row per filled cell; its row in "Datos" holds the same value in the shifted column (original number - 1 above 9)
#   Instrucciones  the Stage 5 texts (item 6 with "columna 28", priority paragraph, example, green line; PNN title and line)
#   split       the rows of a split file are exactly the master rows of that authority
# Prints one line per file and stops with an error if any test fails.
source("scripts/helpers_stage5.R")

TOL <- 1e-9
master_file <- file.path(dir_out, "Colombia_PA_data_request_prefilled.xlsx")
split_files <- list.files(file.path(dir_out, "requests"), pattern = "\\.xlsx$", full.names = TRUE)
auth <- read_csv(AUTH_FILE, col_types = cols(.default = col_character()))
acro <- read_csv(ACRO_FILE, col_types = cols(.default = col_character()))

COLS <- COLUMNAS[-DROP_COL, ]                                  # the 33 columns that must remain
NC   <- nrow(COLS)
PRIO <- which(COLS$prioritaria)
LISTA_COLS <- which(!is.na(COLS$lista))
LIBRE <- which(COLS$lista == "motivo")                         # dropdown that also accepts free text

# ---- Reading helpers ---------------------------------------------------------------------------
read_datos <- function(wb) {
  d <- wb_to_df(wb, "Datos", start_row = 4, col_names = FALSE, skip_empty_rows = FALSE, skip_empty_cols = FALSE)
  d <- d[, seq_len(NC), drop = FALSE]
  d[] <- lapply(d, as.character)
  d
}
cell_fills <- function(wb, sheet_pos) {           # fill colour of every styled cell of a sheet
  cc <- wb$worksheets[[sheet_pos]]$sheet_data$cc
  xfs <- wb$styles_mgr$styles$cellXfs
  fills <- wb$styles_mgr$styles$fills
  fill_rgb <- str_match(fills, 'fgColor rgb="([0-9A-F]{8})"')[, 2]       # NA for "none" / "gray125"
  xf_fill <- fill_rgb[as.integer(str_match(xfs, 'fillId="(\\d+)"')[, 2]) + 1L]
  tibble(r = cc$r, row = as.integer(cc$row_r), col = col2int(cc$c_r), fill = xf_fill[as.integer(cc$c_s) + 1L])
}
norm_val <- \(x) ifelse(is.na(suppressWarnings(as.numeric(x))), x, format(as.numeric(x), scientific = FALSE, digits = 15))

check_file <- function(path, kind, authority = NA_character_, master = NULL) {
  fails <- character()
  ok <- \(cond, msg) if (!isTRUE(cond)) fails <<- c(fails, msg)
  wb <- wb_load(path)
  names_ <- wb_get_sheet_names(wb)
  ok(identical(unname(names_), c("Instrucciones", "Datos", "Diccionario", "Listas", "Fuentes")), "sheets")
  ok(identical(unname(wb$get_sheet_visibility()), c("visible", "visible", "visible", "hidden", "visible")), "Listas is not hidden")

  # structure -------------------------------------------------------------------------------------------
  hdr <- unlist(wb_to_df(wb, "Datos", dims = paste0("A2:", int2col(NC), "2"), col_names = FALSE))
  ok(identical(unname(hdr), paste0(seq_len(NC), ". ", COLS$es)), "Datos headers (numbering 1..33 or text)")
  ok(!any(str_detect(hdr, "socialización")), "column 9 still in Datos")
  dic <- wb_to_df(wb, "Diccionario")
  ok(nrow(dic) == NC && identical(as.integer(dic[[1]]), seq_len(NC)) && identical(dic[[3]], COLS$es), "Diccionario rows or numbering")
  ok(!any(str_detect(unlist(dic), "socialización inicial"), na.rm = TRUE), "column 9 still in Diccionario")
  ok(!any(str_detect(dic[[5]], "columna 29"), na.rm = TRUE) && any(str_detect(dic[[5]], "columna 28"), na.rm = TRUE), "Diccionario reference to the proposed-boundary column")
  prio_dic <- which(dic[[8]] == "Sí")
  ok(identical(prio_dic, PRIO), "Diccionario priority marks")
  merges <- str_match(unlist(wb$worksheets[[2]]$mergeCells), 'ref="([^"]+)"')[, 2]
  exp_merge <- paste0(int2col(c(1, 8, 23, 28, 32)), "1:", int2col(c(7, 22, 27, 31, 33)), "1")
  ok(setequal(merges, exp_merge), paste("merged group headers:", toString(merges)))

  # Datos values ----------------------------------------------------------------------------------------
  d <- read_datos(wb)
  filled <- !is.na(d)
  last_data <- max(which(rowSums(filled) > 0))
  n_formatted <- nrow(d)                                            # rows 4.. of the sheet that wb_to_df returned
  area_col <- new_col(32L)

  # dropdowns -------------------------------------------------------------------------------------------
  dv <- unlist(wb$worksheets[[2]]$dataValidations)
  dvt <- tibble(sqref = str_match(dv, 'sqref="([^"]+)"')[, 2], formula = str_match(dv, "<formula1>([^<]+)</formula1>")[, 2],
                style = str_match(dv, 'errorStyle="([^"]+)"')[, 2])
  listas <- wb_to_df(wb, "Listas", col_names = FALSE, skip_empty_rows = FALSE, skip_empty_cols = FALSE)
  lista_vals <- map(seq_along(LISTAS), \(k) na.omit(listas[[k]][-1]))
  exp_dv <- tibble(col = LISTA_COLS, k = match(COLS$lista[LISTA_COLS], names(LISTAS))) |>
    mutate(L = int2col(col), K = int2col(k),
           formula = sprintf("Listas!$%s$2:$%s$%d", K, K, 1L + map_int(k, \(i) length(lista_vals[[i]]))))
  ok(nrow(dvt) == nrow(exp_dv), paste("number of validations:", nrow(dvt)))
  dvt <- dvt |> mutate(L = str_extract(sqref, "^[A-Z]+"), first = str_extract(sqref, "(?<=[A-Z])\\d+(?=:)"),
                       lastrow = as.integer(str_extract(sqref, "(?<=:[A-Z]{1,2})\\d+$")))
  j <- inner_join(exp_dv, dvt, by = "L", suffix = c("", ".got"))
  ok(nrow(j) == nrow(exp_dv) && all(j$formula == j$formula.got) && all(j$first == "4"), "validation columns or list ranges")
  ok(all(dvt$lastrow >= 3L + n_formatted | dvt$lastrow >= last_data + 3L), "validation does not reach the last data row")
  ok(all(dvt$style[match(int2col(LIBRE), dvt$L)] == "information") && sum(dvt$style == "information") == 1, "free-text dropdown style")
  for (i in seq_len(nrow(exp_dv))) {                                # no value of the data outside its list (except the free-text column)
    cc <- exp_dv$col[i]
    if (cc %in% LIBRE) next
    bad <- setdiff(na.omit(d[[cc]]), lista_vals[[exp_dv$k[i]]])
    ok(length(bad) == 0, paste0("column ", cc, " has values outside its dropdown: ", toString(bad)))
  }

  # fills ----------------------------------------------------------------------------------------------
  cf <- cell_fills(wb, 2)
  get_fill <- \(r, c) { v <- cf$fill[cf$row == r & cf$col == c]; if (length(v)) v[1] else NA_character_ }
  fill_mat <- matrix(NA_character_, nrow = n_formatted, ncol = NC)
  sub <- cf |> filter(row >= 4, col <= NC, row - 3L <= n_formatted)
  fill_mat[cbind(sub$row - 3L, sub$col)] <- sub$fill
  exp_fill <- matrix(NA_character_, nrow = n_formatted, ncol = NC)
  exp_fill[, PRIO] <- "FFFFFBEA"
  exp_fill[filled] <- GREEN
  ok(identical(fill_mat, exp_fill), paste("cell fills differ from expected in", sum(fill_mat != exp_fill | xor(is.na(fill_mat), is.na(exp_fill)), na.rm = TRUE), "cells"))
  ok(all(map_chr(seq_len(NC), \(c) get_fill(2, c)) == if_else(seq_len(NC) %in% PRIO, "FFFFF2CC", "FFDDEBF7")), "header fills (priority columns yellow)")

  # row order -------------------------------------------------------------------------------------------
  n_f <- rowSums(filled)
  guess <- filled[, 2] & !filled[, new_col(20L)] & !filled[, new_col(24L)]       # name filled, no RUNAP code, no status
  data_rows <- which(n_f > 0)
  ng <- sum(guess)
  ok(all(guess[seq_len(ng)]) , "guess rows are not at the top")
  ok(all(n_f[ng + seq_len(N_BLANK)] == 0), "the 10 rows after the guess rows are not blank")
  rest <- if (last_data > ng + N_BLANK) n_f[(ng + N_BLANK + 1):last_data] else numeric()
  ok(!any(guess[(ng + 1):length(guess)]) && all(rest > 0) && !is.unsorted(rest), "rest of the rows not sorted by filled cells")
  ok(sum(n_f > 0) == ng + length(rest), "rows with data outside the expected blocks")

  # Fuentes --------------------------------------------------------------------------------------------
  fu <- wb_to_df(wb, "Fuentes", dims = "A1:G100000", skip_empty_rows = TRUE)
  names(fu) <- c("row_id", "col", "value", "source", "accessed", "note", "fila")
  fd <- fu |> filter(!is.na(fila)) |> mutate(col = as.integer(col), fila = as.integer(fila), nc = new_col(col))
  ok(nrow(fd) == sum(filled), paste("Fuentes rows", nrow(fd), "vs filled cells", sum(filled)))
  ok(!anyDuplicated(fd[c("fila", "col")]), "Fuentes has two rows for one cell")
  ok(!any(fd$col == DROP_COL), "Fuentes row for the deleted column")
  got <- d[cbind(fd$fila - 3L, fd$nc)]
  ok(all(norm_val(got) == norm_val(as.character(fd$value)), na.rm = FALSE), "Fuentes value differs from the Datos cell")
  ok(all(!is.na(fd$source)) && all(!is.na(fd$accessed)), "Fuentes row without source or access date")
  ok(sum(is.na(fu$fila)) == 1 && fu$col[is.na(fu$fila)] == "Instrucciones (ejemplo)", "Fuentes example row")
  fnote <- wb_to_df(wb, "Fuentes", dims = "I1:I2", col_names = FALSE)
  ok(str_detect(fnote[[1]][2], "numeración") && str_detect(fnote[[1]][2], "pasa a"), "Fuentes numbering note")

  # Instrucciones ----------------------------------------------------------------------------------------
  ins_all <- unname(na.omit(unlist(wb_to_df(wb, "Instrucciones", col_names = FALSE, skip_empty_rows = FALSE, dims = "A1:A40"))))
  i6 <- ins_all[str_starts(ins_all, "6\\. ")]
  ok(length(i6) == 1 && identical(i6, renumber_refs(ITEM6_NEW, DROP_COL)) && str_detect(i6, "columna 28") && !str_detect(i6, "columna 29"), "item 6 text")
  ip <- which(ins_all == PRIORIDAD)
  ok(length(ip) == 1 && str_starts(ins_all[ip + 1], "No conocemos los nombres de las áreas cuyo proceso de declaratoria no terminó. Por ejemplo, según "), "priority paragraph followed by the example")
  ok(any(ins_all == GREEN_LINE), "green-cells line")
  ok(any(str_detect(ins_all, fixed(ALCANCE_EXTRA))), "Alcance sentence")
  ok(!any(str_detect(ins_all, "No disponible' en columna")), "stray text")
  ok(!any(str_detect(ins_all, "control units|identification|unidades de control")), "jargon in the text")
  title <- ins_all[1]
  if (kind == "pnn") {
    ok(title == TITLE_PNN && any(ins_all == PNN_LINE) && str_detect(PNN_LINE, "columnas 14–16"), "PNN title or line")
  } else {
    ok(title == TITLE_OLD && !any(str_detect(ins_all, "Academia Colombiana")), "CAR title (or a PNN line in a non-PNN file)")
  }
  ex_ok <- str_detect(ins_all[ip + 1], "(que no aparece como declarada en el RUNAP|que según nuestra información no ha sido declarada)\\. Nos interesan todas las áreas de este tipo, aunque no estén en la hoja \"Datos\"\\.$")
  if (kind == "pnn") ex_ok <- identical(ins_all[ip + 1], PNN_EXAMPLE$parrafo)
  ok(isTRUE(ex_ok), "example sentence ending")
  ok(!str_detect(ins_all[ip + 1], "\\[|\\]"), "unfilled bracket in the example")

  # zone geometry is internal: no layer file or geometry file name anywhere in the file
  all_text <- unlist(map(seq_along(names_), \(i) unlist(lapply(wb_to_df(wb, names_[i], col_names = FALSE), as.character))))
  ok(!any(str_detect(all_text, "geojson|zonas_proteccion|reservas_temporales\\."), na.rm = TRUE), "a zone layer file is named")

  # Stage 4G (zone) rows sit below the other guess rows of the same authority
  pos <- fd |> distinct(fila, row_id) |> mutate(au = d[fila - 3L, 3], zone = str_starts(row_id, "ZPD-")) |> filter(fila <= 3L + ng)
  ok(all(map_lgl(split(pos, pos$au), \(g) !is.unsorted(g$zone[order(g$fila)]))), "a Stage 4G row is above another guess row")

  # split vs master ------------------------------------------------------------------------------------------
  keys <- apply(d[data_rows, , drop = FALSE], 1, \(r) paste(norm_val(replace_na(r, "")), collapse = "|"))
  if (!is.null(master)) {
    mk <- master$keys[master$d[master$data_rows, 3] == authority]
    ok(setequal(keys, mk) && length(keys) == length(mk), paste("rows differ from the master (file", length(keys), "master", length(mk), ")"))
    ok(all(d[data_rows, 3] == authority), "a row of another authority")
  }
  list(fails = fails, n_rows = length(data_rows), n_cells = sum(filled), d = d, data_rows = data_rows, keys = keys,
       example = ins_all[ip + 1])
}

# ---- Run ---------------------------------------------------------------------------------------------------
m <- check_file(master_file, "car")
master <- list(d = m$d, data_rows = m$data_rows, keys = m$keys)
cat(sprintf("%-34s %4d rows %5d cells  %s\n", "MASTER", m$n_rows, m$n_cells, if (length(m$fails)) paste("FAIL:", toString(m$fails)) else "OK"))
results <- list(MASTER = m)
if (identical(commandArgs(trailingOnly = TRUE), "master")) { cat(if (length(m$fails)) "FAIL\n" else "Master OK\n"); quit(status = length(m$fails) > 0) }
for (f in split_files) {
  acr <- acro$acronym[match(basename(f), paste0("Solicitud_", str_to_upper(slugify(acro$acronym)), ".xlsx"))]
  stopifnot(!is.na(acr))
  a <- acro$authority[acro$acronym == acr]
  r <- check_file(f, if (acr == "PNN") "pnn" else "car", a, master)
  results[[acr]] <- r
  cat(sprintf("%-34s %4d rows %5d cells  %s\n", basename(f), r$n_rows, r$n_cells, if (length(r$fails)) paste("FAIL:", toString(r$fails)) else "OK"))
}
# every master row of an authority that gets a request must be in exactly one split file; urban authorities get none
urban <- acro$authority[acro$acronym %in% URBAN_ACRONYMS]
urban_rows <- m$d[m$data_rows, , drop = FALSE]
urban_rows <- urban_rows[urban_rows[[3]] %in% urban, , drop = FALSE]
tot_rows  <- sum(map_int(results[-1], "n_rows")); tot_cells <- sum(map_int(results[-1], "n_cells"))
cat("\nMaster:", m$n_rows, "rows,", m$n_cells, "cells | split files:", length(split_files), "files,", tot_rows, "rows,", tot_cells,
    "cells | urban rows kept in the master only:", nrow(urban_rows), "\n")
stopifnot("split files do not add up to the master" = tot_rows == m$n_rows - nrow(urban_rows),
          tot_cells == m$n_cells - sum(!is.na(urban_rows)),
          "an authority has no file, or an urban authority has one" = length(split_files) == nrow(acro) - length(URBAN_ACRONYMS),
          "a cover text of an urban authority exists" = !any(file.exists(file.path(dir_out, "requests", "cover_text",
                                                  paste0("Texto_carta_", str_to_upper(slugify(URBAN_ACRONYMS)), ".txt")))))
nfail <- sum(map_int(results, \(r) length(r$fails)))
if (nfail) stop(nfail, " check(s) failed")
cat("All checks passed.\n")

# 21_build_master.R -----------------------------------------------------------------------
# Stage 5. Builds the final master workbook output/Colombia_PA_data_request_prefilled.xlsx from the cells
# collected by the earlier stages (data/intermediate/stage1_fills.csv, written by 02_write_stage1_workbook.R).
#
#   * Rows: "guess" rows at the top (candidate areas without RUNAP code and without current status: Humboldt
#     list and Stage 4F), then 10 blank rows, then all other rows with the fewest filled cells first.
#   * Every pre-filled cell is shaded light green; empty priority columns keep their yellow.
#   * Column 9 "Fecha de socialización inicial" is deleted (found by its header text; the script stops if any
#     data row has a value in it). Later columns, Diccionario rows, dropdowns, fills and the column numbers
#     quoted in the text are renumbered. "Fuentes" keeps the original numbering and says so in a note.
#   * "Instrucciones" gets the Stage 5 text (priority paragraph, example, green-cell line, new item 6).
#
# Run order: 02 -> 02b -> 21 -> 20 pre (encoding scan of the master) -> 22 (split) -> 20 post -> 23 (checks) -> 24 (README)
source("scripts/helpers_stage5.R")

OUT_MASTER <- file.path(dir_out, "Colombia_PA_data_request_prefilled.xlsx")
TEMPLATE_FILE <- "Colombia_PA_data_request_template.xlsx"
stopifnot(normalizePath(OUT_MASTER, mustWork = FALSE) != normalizePath(TEMPLATE_FILE, mustWork = FALSE))

fills <- read_csv(FILLS_FILE, col_types = cols(.default = col_character())) |>
  mutate(col = as.integer(col), datos_row = as.integer(datos_row)) |>
  filter(!is.na(value))

# ---- Safety check: nothing may be in the column to delete -------------------------------------------------
before <- wb_load(file.path(dir_int, "prefilled_before_stage5.xlsx"))
col_before <- wb_to_df(before, "Datos", dims = paste0(int2col(DROP_COL), "4:", int2col(DROP_COL), "1000"),
                       col_names = FALSE, skip_empty_rows = FALSE)
header_before <- wb_to_df(before, "Datos", dims = paste0(int2col(DROP_COL), "2"), col_names = FALSE)[[1]]
stopifnot("header of the column to delete is not the expected one" = str_detect(header_before, fixed(DROP_HEADER)))
if (any(!is.na(col_before[[1]])) || any(fills$col == DROP_COL)) {
  stop("STOP: column ", DROP_COL, " (", DROP_HEADER, ") has data in at least one row; it is not deleted.")
}
cat("Column", DROP_COL, "('", DROP_HEADER, "') is empty in every data row: deleting it\n")

# ---- Rows -------------------------------------------------------------------------------------------------
auth <- read_csv(AUTH_FILE, col_types = cols(.default = col_character()))
auth_rank <- set_names(seq_len(nrow(auth)), auth$authority)
meta <- row_meta(fills)
stopifnot("a row has an authority not in the authority list" = all(meta$authority %in% auth$authority))
ids <- order_rows(meta, auth_rank)
cat("Rows:", nrow(meta), "| guess rows at the top:", sum(meta$guess), "| blank rows:", N_BLANK, "\n")

# ---- Workbook ---------------------------------------------------------------------------------------------
examples <- load_examples()
ex <- filter(examples, candidate_id == FALLBACK_EXAMPLE)        # the master is not addressed to one authority
instr <- make_instr("car", ex$parrafo)
res <- make_request_workbook(ids, fills, instr, ex, spare = 20L)
wb_save(res$wb, OUT_MASTER, overwrite = TRUE)
cat("Saved", OUT_MASTER, "|", length(ids) - N_BLANK, "rows,", res$cells, "filled cells\n")

# Row order of the master, for the checks (23_check_final.R): sheet row, row ID, authority, filled cells
layout <- tibble(datos_row = 3L + seq_along(ids), row_id = ids) |>
  left_join(select(meta, row_id, authority, n_filled, guess), by = "row_id")
write_excel_csv(layout, file.path(dir_int, "stage5_master_layout.csv"), na = "")

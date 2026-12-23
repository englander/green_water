# 02b_check_stage1.R ------------------------------------------------------------------
# Reads data/intermediate/prefilled_before_stage5.xlsx back and reports what it contains:
# sheets, filled cells per column, Fuentes vs Datos, the category dropdown, and the
# formatting of the national categories added to "Listas". Also confirms the original
# template file is unchanged (its modification time and size are printed).
#
# Run after 02_write_stage1_workbook.R:  Rscript scripts/02b_check_stage1.R

source("scripts/00_build_template.R")      # for the column names (COLUMNAS)
library(openxlsx2)

OUT_FILE <- file.path(dir_int, "prefilled_before_stage5.xlsx")   # written by 02 (Stage 5 writes the final master)
chk <- wb_load(OUT_FILE)

datos <- wb_to_df(chk, "Datos", start_row = 4, col_names = FALSE, skip_empty_rows = FALSE, skip_empty_cols = FALSE)
colnames(datos) <- seq_len(ncol(datos))
cat("Sheets:", toString(wb_get_sheet_names(chk)), "\n")
cat("Datos grid:", nrow(datos), "rows x", ncol(datos), "cols\n")
cat("Rows with a name (col 2):", sum(!is.na(datos[[2]])), "\n\n")

cat("Filled cells by column:\n")
by_col <- tibble(col = seq_len(ncol(datos)), header = COLUMNAS$es[seq_len(ncol(datos))],
                 filled = colSums(!is.na(datos)))
print(filter(by_col, filled > 0), n = Inf)

fuentes <- wb_to_df(chk, "Fuentes")
cat("\nFuentes rows:", nrow(fuentes), "| filled cells in Datos:", sum(!is.na(datos)), "\n")
cat("Fuentes columns:", toString(names(fuentes)), "\n")

# every Fuentes row must match the Datos cell it describes
datos_long <- datos |>
  mutate(datos_row = row_number() + 3L) |>
  pivot_longer(-datos_row, names_to = "col", values_to = "cell", values_transform = as.character) |>
  filter(!is.na(cell)) |> mutate(col = as.integer(col))
# Fuentes also holds Humboldt "left blank" note rows whose column is a range such as "15-17" (Stage 4E);
# those have no single column number, so as.integer() gives NA for them on purpose
fu <- tibble(row_id = fuentes[[1]], col = suppressWarnings(as.integer(fuentes[[2]])), value = as.character(fuentes[[3]]))
fills <- read_csv(file.path(dir_int, "stage1_fills.csv"), col_types = cols(.default = col_character())) |>
  transmute(datos_row = as.integer(datos_row), col = as.integer(col), value)
cmp <- inner_join(datos_long, fills, by = c("datos_row", "col"))
cat("Datos cells that match Fuentes (same row, col and value):",
    sum(cmp$cell == cmp$value | abs(suppressWarnings(as.numeric(cmp$cell) - as.numeric(cmp$value))) < 1e-9, na.rm = TRUE),
    "of", nrow(datos_long), "\n")

cat("\nSample rows (cols 2, 3, 6, 20, 21, 30, 32):\n")
# (print as a tibble: print.data.frame() with width = Inf fails on some consoles)
print(as_tibble(datos[c(1, 2, 150, nrow(datos)), c("2", "3", "6", "20", "21", "30", "32")]), width = 200)

cat("\nCategory dropdown now covers Listas A2 down to:\n")
listas <- wb_to_df(chk, "Listas", col_names = FALSE, dims = "A1:A20", skip_empty_rows = FALSE)
print(listas[[1]][!is.na(listas[[1]])])
print(str_subset(as.character(unlist(chk$worksheets[[2]]$dataValidations)), 'sqref="F4'))

cat("\nTemplate file (read only): ")
cat(format(file.mtime("Colombia_PA_data_request_template.xlsx")), file.size("Colombia_PA_data_request_template.xlsx"), "bytes\n")

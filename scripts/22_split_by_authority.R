# 22_split_by_authority.R -----------------------------------------------------------------
# Stage 5. One request file per authority (PNN, MADS and each CAR of data/intermediate/stage4f_authorities.csv; the
# urban authorities are left out, see URBAN_ACRONYMS): output/requests/Solicitud_<ACRONYM>.xlsx. Each file holds only the rows of
# that authority (column 3 of the master) plus the 10 blank rows, built exactly like the master by make_request_workbook().
# An authority with no row in the master gets a file with only the blank rows.
#
# Also writes, for the cover text of each derecho de petición, output/requests/cover_text/Texto_carta_<ACRONYM>.txt
# (same wording as "Instrucciones": the request for every initiated process, the priority paragraph and the example),
# and data/intermediate/stage5_examples_used.csv (which example each file uses).
#
# Usage: Rscript scripts/22_split_by_authority.R            (all authorities)
#        Rscript scripts/22_split_by_authority.R CAS PNN    (only these acronyms; for a rerun)
source("scripts/helpers_stage5.R")

dir_req   <- file.path(dir_out, "requests")
dir_cover <- file.path(dir_req, "cover_text")
walk(c(dir_req, dir_cover), dir.create, recursive = TRUE, showWarnings = FALSE)

fills <- read_csv(FILLS_FILE, col_types = cols(.default = col_character())) |>
  mutate(col = as.integer(col), datos_row = as.integer(datos_row)) |>
  filter(!is.na(value))
auth  <- read_csv(AUTH_FILE, col_types = cols(.default = col_character()))
acro  <- read_csv(ACRO_FILE, col_types = cols(.default = col_character()))
auth_rank <- set_names(seq_len(nrow(auth)), auth$authority)
meta  <- row_meta(fills)
stopifnot(all(meta$authority %in% auth$authority), setequal(auth$authority, acro$authority))
examples <- load_examples()

todo <- auth |> left_join(acro |> select(authority, acronym), by = "authority")
only <- commandArgs(trailingOnly = TRUE)
if (length(only)) todo <- filter(todo, acronym.y %in% only | acronym.x %in% only)
todo <- mutate(todo, acronym = coalesce(acronym.y, acronym.x)) |>
  filter(!acronym %in% URBAN_ACRONYMS)      # no request to the urban authorities (inside city limits, outside the scope)

# The request sentence for the cover text (also in "Alcance" of the workbook)
PEDIDO <- "Solicitamos que incluyan una fila por cada área para la cual la autoridad inició un proceso de declaratoria, en cualquier fase, aunque el acto de declaratoria nunca se haya expedido o aún no se haya expedido."

used <- list()
for (k in seq_len(nrow(todo))) {
  a <- todo$authority[k]; acr <- todo$acronym[k]
  m <- filter(meta, authority == a)
  ids <- order_rows(m, auth_rank)
  ex  <- pick_example(examples, a)
  kind <- if (acr == "PNN") "pnn" else "car"
  res <- make_request_workbook(ids, filter(fills, row_id %in% m$row_id), make_instr(kind, ex$parrafo), ex)
  file <- file.path(dir_req, paste0("Solicitud_", str_to_upper(slugify(acr)), ".xlsx"))
  wb_save(res$wb, file, overwrite = TRUE)

  writeLines(enc2utf8(c(PEDIDO, "", PRIORIDAD, "", ex$parrafo)),
             file.path(dir_cover, paste0("Texto_carta_", str_to_upper(slugify(acr)), ".txt")), useBytes = TRUE)
  used[[k]] <- tibble(authority = a, acronym = acr, file = basename(file), rows = nrow(m), guess_rows = sum(m$guess),
                      filled_cells = res$cells, example = ex$candidate_id, example_own = ex$authority == a)
  cat(sprintf("%-20s %4d rows (%2d guess), %4d cells, example %s%s\n", acr, nrow(m), sum(m$guess), res$cells,
              ex$candidate_id, if (ex$authority == a) " (own)" else ""))
}
used <- list_rbind(used)
if (!length(only)) write_excel_csv(used, file.path(dir_int, "stage5_examples_used.csv"), na = "")
cat("Files written:", nrow(used), "| rows:", sum(used$rows), "| filled cells:", sum(used$filled_cells), "\n")

# 13_write_humboldt_corrections.R --------------------------------------------------------
# Stage 4 (revised), Stage C, last step: turn the user's decisions of 14/12/2026 on
# data/intermediate/humboldt_corrections_proposed.csv into data/manual/humboldt_corrections.csv.
# User decision: "unless otherwise noted, I approve your proposals and recommendations."
# Approved   = every entry with a proposed value (C01-C57), except where the user gave a different value.
# Changed    = C19 (row 75 issue date): the user read the F. REGISTRADO stamp as 20/10/17.
# Confirmed  = C53 (row 191), where the user read the stamp "25 jun. 2015".
# Second round (14/12/2026, later): C58-C60 (OCR receipt dates, rows 59, 114, 169) approved on my judgement
#   (user: "if I haven't weighed in, use your best judgement"). C61-C63 have no proposed value: no change
#   (row 186 has no date on page 1 per the user).
# Entries without a proposed value are not corrections. The user's stamp readings that agree with Humboldt's
#   table (rows 19, 27, 32, 35, 201 issue dates) are added to humboldt_pdf_manual_reads.csv instead.
# Output columns: humboldt_row, field, humboldt_value, corrected_value, source, reason, decision_date

source("scripts/helpers.R")
DECISION_DATE <- "14/12/2026"
prop <- read_csv(file.path(dir_int, "humboldt_corrections_proposed.csv"), show_col_types = FALSE,
                 col_types = cols(.default = col_character()))

approved <- prop |>
  mutate(proposed_value = if_else(id == "C19", "20/10/2017", proposed_value)) |>   # the user supplied this value
  filter(!is.na(proposed_value)) |>
  mutate(corrected_value = proposed_value,
         reason = str_remove(reason, "^\\[[A-Z ]+\\] "),
         decision_date = DECISION_DATE)

# the user's own readings override or confirm the proposal
approved <- approved |> mutate(
  corrected_value = if_else(id == "C19", "20/10/2017", corrected_value),
  source = case_when(
    id == "C19" ~ "Read by the user from the F. REGISTRADO stamp (20/10/17), 14/12/2026; PDF: Concepto_Previo_DCS_Ciénaga_de_Corralito_y_Humedal_Ciénaga_de_Bañó.pdf",
    id == "C53" ~ paste0(source, " | confirmed by the user's reading of the stamp ('25 jun. 2015'), 14/12/2026"),
    TRUE ~ source),
  reason = case_when(
    id == "C19" ~ "Stamp date replaces the table's 25/07/2018 (user reading). Humboldt abstained from issuing a concepto (see the row 75 result entry), so this is the date of its reply.",
    TRUE ~ reason))

corr <- approved |> select(humboldt_row, field, humboldt_value, corrected_value, source, reason, decision_date) |>
  mutate(humboldt_row = as.integer(humboldt_row)) |> arrange(humboldt_row, field)
write_excel_csv(corr, "data/manual/humboldt_corrections.csv", na = "")   # UTF-8 with BOM for Excel

# the user's stamp readings that agree with Humboldt's table go to the manual-reads file (once)
mf <- "data/manual/humboldt_pdf_manual_reads.csv"
reads <- read_csv(mf, show_col_types = FALSE, col_types = cols(.default = col_character()))
new <- tribble(
  ~humboldt_row, ~field, ~pdf_value, ~source,
  "19", "issue_date", "14/12/2022", "Stamp at the top of the first page (file name also ends 14.12.22)",
  "27", "issue_date", "28/06/2023", "Stamp at the top of the first page",
  "32", "issue_date", "06/04/2017", "Stamp at the top of the first page ('06 abr 2017')",
  "35", "issue_date", "25/11/2013", "Stamp at the top ('25 nov. 2013')",
  "201", "issue_date", "04/09/2015", "F. REGISTRADO stamp",
  "114", "issue_date", "26/01/2015", "Stamp at the top ('26 ene. 2015', blurry)",
  "198", "issue_date", "06/01/2011", "Stamp at the top of Concepto_previo_CDMB_Santurbán 2.pdf ('06 ene 2011')") |>
  mutate(read_by = "user", date_read = DECISION_DATE) |>
  anti_join(reads, by = c("humboldt_row", "field"))
write_csv(bind_rows(reads, new), mf)
cat("corrections written:", nrow(corr), "| manual reads added:", nrow(new), "\n")
print(count(corr, field))

# 24_write_readme.R -----------------------------------------------------------------------
# Stage 5. Writes output/README.md: sources, scripts and run order, access dates, known limitations and
# the counts of rows and filled cells by column and by authority. The counts are read from the final master
# workbook and from data/intermediate/stage5_examples_used.csv, so rerun this script after any change to the files.
source("scripts/helpers_stage5.R")

master <- wb_load(file.path(dir_out, "Colombia_PA_data_request_prefilled.xlsx"))
d <- wb_to_df(master, "Datos", start_row = 4, col_names = FALSE, skip_empty_rows = FALSE, skip_empty_cols = FALSE)
d <- d[, seq_len(nrow(COLUMNAS) - 1L), drop = FALSE]
has     <- rowSums(!is.na(d)) > 0
n_rows  <- sum(has)
used    <- read_csv(file.path(dir_int, "stage5_examples_used.csv"), col_types = cols(.default = col_character())) |>
  mutate(across(c(rows, guess_rows, filled_cells), as.integer))
fills <- read_csv(FILLS_FILE, col_types = cols(.default = col_character()))
row_kind <- fills |> distinct(row_id) |> mutate(kind = str_extract(row_id, "^[A-Za-z]+")) |> count(kind)
kind_n <- set_names(row_kind$n, row_kind$kind)
urban_rows <- read_csv(file.path(dir_int, "urban_authority_rows.csv"), col_types = cols(.default = col_character()))
basis <- read_csv(file.path(dir_int, "stage4g_fills_basis.csv"), col_types = cols(.default = col_character()))

# ---- Tables as markdown ----------------------------------------------------------------------------------
md_table <- function(df) {
  df <- mutate(df, across(everything(), as.character))
  c(paste0("| ", paste(names(df), collapse = " | "), " |"),
    paste0("|", paste(rep("---", ncol(df)), collapse = "|"), "|"),
    pmap_chr(df, \(...) paste0("| ", paste(c(...), collapse = " | "), " |")))
}
by_col <- tibble(`Col. (final)` = seq_len(ncol(d)), `Col. (original, as in Fuentes)` = seq_len(nrow(COLUMNAS))[-DROP_COL],
                 Columna = COLUMNAS$es[-DROP_COL], `Filled cells` = colSums(!is.na(d)))
by_auth <- used |> transmute(Authority = acronym, File = file, Rows = rows, `Guess rows` = guess_rows,
                             `Filled cells` = filled_cells, `Example in text` = example)
total <- tibble(Authority = "**Total**", File = paste(nrow(used), "files"), Rows = sum(used$rows),
                `Guess rows` = sum(used$guess_rows), `Filled cells` = sum(used$filled_cells), `Example in text` = "")

scripts_tbl <- tribble(
  ~Script, ~`What it does`,
  "00_build_template.R (00b_check_template.R)", "Rebuilds the template with openxlsx2 (sheets, headers, widths, fills, merges, frozen panes, hidden Listas, dropdowns); 00b compares it with the original. `build_template()` can also leave out one column (Stage 5).",
  "01_runap_shapefile.R", "Stage 1: downloads and reads the RUNAP shapefile, drops RNSC and mostly-marine areas, exports one declared-boundary shapefile per area, writes cols 2, 3, 6, 20, 21, 30, 32.",
  "03_probe_runap_pages.R, 04_scrape_runap_acts.R", "Stage 2: finds the RUNAP API behind the area pages and downloads every act; declaration date and number (cols 18, 19), process type (col 7), review list.",
  "05_fetch_runap_geography.R", "Stage 2: departments and municipalities (cols 4, 5) from `/v2/contextos/area/{id}`; overlap rule of 1%, slivers listed.",
  "07_pnn_pipeline.R", "Stage 3: rows for the new areas and expansions in the PNN report (Anexo 4).",
  "06, 08-16", "Stage 4: Humboldt conceptos previos (list probe, reply of 07/12/2026, PDF checks and OCR, corrections, candidate areas, cols 14-16, 32, 33 in the final numbering).",
  "17-17w, 18, 19", "Stage 4F: web search for candidate areas in the ruta de declaratoria (authorities, SECOP, documents, OCR), checks against RUNAP and the workbook, new rows, examples for the request text.",
  "18b-18f", "Stage 4G: downloads the MADS zonas de protección layers and resolutions (OCR where needed), lists the polygons per document, matches them to RUNAP and the workbook, and builds the review files.",
  "18g_stage4g_write_handover.R", "Stage 4G: new rows and cells from the reviewed files; departments and municipalities from zone geometry where the source names none (log: `data/intermediate/stage4g_fills_basis.csv`).",
  "18h_urban_to_car.R", "Lists the rows of the urban authorities and copies the ones a CAR leads or could lead to that CAR.",
  "02_write_stage1_workbook.R, 02b_check_stage1.R", "Collects every `stage*_fills.csv` and `*_new_rows.csv` and writes the 34-column workbook `data/intermediate/prefilled_before_stage5.xlsx` with Fuentes; 02b checks it.",
  "20_scan_encoding.R", "Stage 5: scans workbooks and CSVs for corrupted accents (`pre` before the split, `post` after).",
  "21_build_master.R", "Stage 5: final master (guess rows, 10 blank rows, sorted by filled cells; green cells; column 9 deleted; new Instrucciones text).",
  "22_split_by_authority.R", "Stage 5: one file per authority in `output/requests/` plus the cover texts in `output/requests/cover_text/`.",
  "23_check_final.R", "Stage 5: checks the master and every split file (structure, dropdowns, fills, order, Fuentes, text, rows vs master).",
  "24_write_readme.R", "Stage 5: this file.",
  "helpers.R, helpers_humboldt_pdf.R, helpers_stage5.R", "Shared functions (cached downloads, issues log, Humboldt PDF reading, Stage 5 workbook writer)."
)

# ---- Text --------------------------------------------------------------------------------------------------
txt <- c(
"# Colombia PA data request: prefilled workbook and request files",
"",
paste0("Written by `scripts/24_write_readme.R` on ", fmt_date(Sys.Date()), ". Never edit the workbooks by hand: every file is rebuilt from the scripts."),
"",
"## What is in `output/`",
"- `Colombia_PA_data_request_prefilled.xlsx`: the master file (all rows of all authorities).",
paste0("- `requests/Solicitud_<ACRONYM>.xlsx`: one file per authority (", nrow(used), " files: PNN, MADS and each CAR listed in `data/intermediate/stage4f_authorities.csv`; the urban authorities get none, see below). Each has only the rows of that authority plus 10 blank rows; an authority with no row in the master gets a file with blank rows only."),
"- `requests/cover_text/Texto_carta_<ACRONYM>.txt`: the request sentence, the priority paragraph and the example paragraph, with the same wording as the sheet \"Instrucciones\", for the cover text of each derecho de petición. The letters themselves are not in this project.",
"- `shapefiles/declared/`: one declared-boundary shapefile per RUNAP area (the name is in column 29 of \"Datos\").",
"- `Humboldt_conceptos_request.xlsx`: the request already sent to Humboldt (Stage 4, written outside the R pipeline).",
"",
"## Layout of every request file",
"- Sheets: Instrucciones, Datos (33 columns), Diccionario, Listas (hidden, holds the dropdown lists), Fuentes.",
"- **Row order in \"Datos\":** (1) guess rows, that is candidate areas without a RUNAP code and without a current status, whose name is our reading of a public source (Humboldt list, Stage 4F web search, then the Stage 4G zone rows of the same authority just above the blank rows); (2) 10 entirely blank rows for areas we do not know; (3) all other rows, with the fewest filled cells first.",
"- **Green cells** were pre-filled from public sources. Empty priority columns keep their light-yellow fill.",
paste0("- **Column ", DROP_COL, " (\"", DROP_HEADER, "\") was deleted** from \"Datos\" and \"Diccionario\" (it was empty in every row). Later columns moved one place to the left (old 10 is now 9, ..., old 34 is now 33), and the column numbers quoted in the text were updated (for example item 6: \"columna 29\" is now \"columna 28\"; the concepto previo columns 15-17 are now 14-16). **\"Fuentes\" keeps the original column numbers**; a note on that sheet explains the shift, and its last column gives the row in \"Datos\"."),
"- \"Fuentes\": one row per filled cell (row ID, original column number, value, source URL or file, date accessed, notes, row in \"Datos\"), plus one row with the source of the example used in \"Instrucciones\".",
"- Dropdowns: the category list has the regional categories of the template plus the national ones in RUNAP (Parque Nacional Natural, Santuario de Fauna y Flora, Santuario de Flora, Reserva Forestal Protectora Nacional, Distrito Nacional de Manejo Integrado, Vía Parque, Área Natural Única, Reserva Natural).",
"- \"Instrucciones\" (all files, in Spanish): the Alcance asks for a row for every process the authority started, in any phase, even if the declaration was never or is not yet issued; the priority paragraph asks first for areas never or not yet declared; the example paragraph (\"No conocemos los nombres...\") uses a guessed area of the same authority when it has a clear one, otherwise the CAS example (Chicamocha dry forest); the PNN file uses its own example (Selvas Transicionales de Cumaribo, wording confirmed by the user); a line explains the green cells. The PNN file has the national title and one line saying that the concepto previo columns refer to the Academia Colombiana de Ciencias Exactas, Físicas y Naturales.",
"",
"## Urban environmental authorities (decision of 23/12/2026)",
"- No request is sent to AMVA, DAGMA, EPA Cartagena, SDA or Barranquilla Verde: their areas are inside city limits, outside the scope of the study. `22_split_by_authority.R` writes no file for them; their rows stay in the master.",
paste0("- Rows of these authorities (`data/intermediate/urban_authority_rows.csv`): ",
       paste0(urban_rows$area, " (", urban_rows$row_id, if_else(is.na(urban_rows$copy_to), "", paste0(", copied to the ", urban_rows$copy_to, " file as ", urban_rows$new_row_id)), ")", collapse = "; "), "."),
"- A copied row carries a note in the last column (\"Observaciones\") and in Fuentes. The master therefore holds both the original and the copy.",
"",
"## Sources and access dates",
"| Source | What for | Accessed |",
"|---|---|---|",
"| RUNAP shapefile, https://storage.googleapis.com/pnn_geodatabase/runap/latest.zip | areas, categories, authorities, declared hectares, RUNAP code and registration date, boundaries | 10/10/2026 |",
"| RUNAP area pages and API (`runapbackend.parquesnacionales.gov.co/v2/...`, https://runap.parquesnacionales.gov.co/area-protegida/{id}) | acts (declaration date and number, process type), departments and municipalities | 29/10/2026 |",
"| PNN report, Anexo 4 (Portafolio de nuevas áreas y ampliaciones), 2023 | 5 new areas and 3 expansions in process (Stage 3 rows) | 29/10/2026 |",
"| Humboldt Institute: reply to the derecho de petición (table and 143 PDFs), received 07/12/2026 | cols 14-16, 32, 33 in the final numbering, and 8 candidate rows. The public list page (source 3) was down; see Stage 4 notes | 07/12/2026 (read 14/12/2026) |",
"| Stage 4F: authority web pages, planes de acción, informes de gestión, acuerdos and resoluciones, Minambiente draft resolution (2025), SECOP (datos.gov.co datasets jbjy-vk9h, p6dx-8zbt, f789-7hwg), news | 46 candidate areas approved by the user (guess rows). Every candidate has a source URL, passage and saved copy in `data/raw/stage4f/` (log: `data/intermediate/stage4f_downloads.csv`) | 21-22/12/2026 |",
paste0("| Stage 4G: MADS resolutions on zonas de protección y desarrollo (1814 de 2015 and later, draft resolutions), the MADS layers 'Reservas Temporales' and 'OTL Zonas de Protección y Desarrollo', and the temporary reserve Res. 221 de 2025 | ",
       kind_n[["ZPD"]], " candidate rows and cells 4-5 of ", n_distinct(basis$workbook_row), " existing rows. Log: `data/intermediate/stage4g_downloads.csv` | 23/12/2026 |"),
"| OCHA/HDX COD-AB Colombia municipal boundaries (source DANE, CC BY-IGO), https://data.humdata.org/dataset/cod-ab-col | municipalities and departments overlapped by a zone, internal check only (the DANE geoportal refuses scripted requests) | 23/12/2026 |",
"",
"## Scripts and run order",
"Run from the project root with R 4.5.1 and the renv library (`renv::restore()`), in this order:",
"",
md_table(scripts_tbl),
"",
"Final run order: `01` -> `03`, `04`, `05` -> `07` -> `08`-`16` -> `17`-`19` (4F) -> `18b`-`18f` (4G, review files) -> `18` -> `18g` -> `18h` -> `02` -> `02b` -> `19` -> `21` -> `20_scan_encoding.R pre` -> `22` -> `20_scan_encoding.R post` -> `23` -> `24`. Manual inputs (the user's decisions) are in `data/manual/`; when `18f` rebuilds its two review files it carries over the decision columns already in them.",
"",
"## Rules applied",
"- Scope: national and regional public protected areas. RNSC and mostly-marine areas (more than 50% of the declared area marine) are excluded; indigenous and collective territories are excluded from the Stage 4F candidates.",
"- A zona de protección y desarrollo is not the boundary of a protected area: its geometry is used only for internal matching and never goes into a request file.",
"- No value is guessed or invented. Ambiguous values are left blank and logged (`data/intermediate/issues_log.csv`). \"No disponible\" is never written in a data cell.",
"- Dates are text in DD/MM/AAAA. The RUNAP registration date (col 20 in the final numbering) is not the declaration date: many old areas show 2011 because RUNAP was created then.",
"- Web requests are cached on disk under `data/raw/`, rate-limited to about 1 per second, with a descriptive User-Agent. Every CSV is written with `readr::write_excel_csv()`.",
"",
"## Counts",
paste0("Master: **", n_rows, " rows** (", kind_n[["RUNAP"]], " RUNAP areas, ", kind_n[["PNN"]], " PNN pipeline rows, ", kind_n[["HUM"]],
       " Humboldt candidate rows, ", kind_n[["WEB"]], " Stage 4F candidate rows, ", kind_n[["ZPD"]], " Stage 4G zone rows, ",
       kind_n[["URB"]], " copies of urban-authority rows), **", sum(!is.na(d)), " filled cells**, ",
       sum(used$guess_rows), " guess rows in the authority files, 10 blank rows."),
"",
"### By authority (split files)",
"",
md_table(bind_rows(by_auth, total)),
"",
"### Filled cells by column (master)",
"",
md_table(by_col),
"",
"## Known limitations",
"- **Names on the guess rows are guesses.** They come from news, planes de acción, SECOP contract texts and a Minambiente draft resolution, and may be wrong, duplicated or already declared under another name. Six Stage 4F rows have a category or process type that is outside the dropdowns, left blank (Corpoamazonia 01, 02, 04, Barranquilla Verde 01, DAGMA 01, Corpomojana 01). 13 of 59 Stage 4F candidates were not approved and are not in the files. Open leads without a name (for example SECOP contracts for Cormacarena 2025-2026, CRA, Corpourabá 2026) are in the Stage 4F notes (`data/manual/stage4f_instructions.txt`); the request asks the authorities for them.",
paste0("- **Departments and municipalities** (cols 4-5) come from RUNAP's political-division overlap; entries under 1% of the overlap and \"MARINO\" are left out of the cells but kept in Fuentes. ", sum(has & is.na(d[[4]])), " rows have no department and ", sum(has & is.na(d[[5]])), " no municipality (RUNAP lists none, or the row is a candidate without a stated location)."),
"- **Humboldt (cols 14-16, 32, 33):** 45 image-only PDFs were not OCRed, so many dates are not checked against the document. Rows 86 and 87 (and possibly 186) of Humboldt's table have a concepto dated after the RUNAP declaration act. Humboldt row 25 and row 24 are one area (RUNAP 1221). HUM-16 (Trianon - Heliodora) has the result blank because Humboldt's table contradicts itself for one PDF. Humboldt's statements about cells it left blank are not in Fuentes (decision 22/12/2026); they stay in `data/intermediate/stage4_blank_notes.csv`.",
"- **Declaration act and process type** (cols 7, 17, 18 in the final numbering): when an area has several acts (designation, recategorization, expansion) no act is picked automatically; they are in `data/intermediate/runap_review_list.csv`.",
"- **Stage 3 rows** repeat what the PNN report of 2023 says (phase, status); they may be outdated.",
"- **The \"Alcance\" text keeps the template's \"iniciadas desde 2010\"**, while the priority paragraph asks for every area whose process was started and not declared. The two are not reconciled; decide before sending.",
"- **The contact line of \"Instrucciones\" is still the template placeholder** (\"[Nombre, correo electrónico]\") in every file. Fill it in before sending.",
"- **Encoding:** the scan found no corrupted accents in the workbooks. Three CSVs hold text that looks odd but is not an encoding error of ours (OCR noise in the text layer of scanned Humboldt letters, and RUNAP's own literal \"?\" for quotation marks); they are listed as \"explained\" in `data/intermediate/encoding_scan_pre.csv`. SECOP's raw text had Windows-1252 punctuation as control characters; `17d_stage4f_secop.R` now converts it.",
"- **Stage 4G:** rows from zones that were later dropped from the MADS layers rest on 2015-2021 resolutions; the process may have ended or continued since. Of the five temporary reserves of 2025-2026, only Res. 221 de 2025 gives a row (the CDMB proposal \"Bosques de Matanza - Suratá\" named in it, with no phase or date); the user did not approve the others. The file logged as `res_2157_2017_acmineria.pdf` is really the draft of Resolución 1987 de 2018; the polygon list uses the official Resolución 2157 attachment.",
"- RUNAP changes over time: the shapefile is the version of 10/10/2026 and the act pages are those of 29/10/2026."
)
writeLines(enc2utf8(txt), file.path(dir_out, "README.md"), useBytes = TRUE)
cat("Wrote output/README.md\n")

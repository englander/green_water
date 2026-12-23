# Colombia PA data request: prefilled workbook and request files

Written by `scripts/24_write_readme.R` on 23/12/2026. Never edit the workbooks by hand: every file is rebuilt from the scripts.

## What is in `output/`
- `Colombia_PA_data_request_prefilled.xlsx`: the master file (all rows of all authorities).
- `requests/Solicitud_<ACRONYM>.xlsx`: one file per authority (35 files: PNN, MADS and each CAR listed in `data/intermediate/stage4f_authorities.csv`; the urban authorities get none, see below). Each has only the rows of that authority plus 10 blank rows; an authority with no row in the master gets a file with blank rows only.
- `requests/cover_text/Texto_carta_<ACRONYM>.txt`: the request sentence, the priority paragraph and the example paragraph, with the same wording as the sheet "Instrucciones", for the cover text of each derecho de petición. The letters themselves are not in this project.
- `shapefiles/declared/`: one declared-boundary shapefile per RUNAP area (the name is in column 29 of "Datos").
- `Humboldt_conceptos_request.xlsx`: the request already sent to Humboldt (Stage 4, written outside the R pipeline).

## Layout of every request file
- Sheets: Instrucciones, Datos (33 columns), Diccionario, Listas (hidden, holds the dropdown lists), Fuentes.
- **Row order in "Datos":** (1) guess rows, that is candidate areas without a RUNAP code and without a current status, whose name is our reading of a public source (Humboldt list, Stage 4F web search, then the Stage 4G zone rows of the same authority just above the blank rows); (2) 10 entirely blank rows for areas we do not know; (3) all other rows, with the fewest filled cells first.
- **Green cells** were pre-filled from public sources. Empty priority columns keep their light-yellow fill.
- **Column 9 ("Fecha de socialización inicial") was deleted** from "Datos" and "Diccionario" (it was empty in every row). Later columns moved one place to the left (old 10 is now 9, ..., old 34 is now 33), and the column numbers quoted in the text were updated (for example item 6: "columna 29" is now "columna 28"; the concepto previo columns 15-17 are now 14-16). **"Fuentes" keeps the original column numbers**; a note on that sheet explains the shift, and its last column gives the row in "Datos".
- "Fuentes": one row per filled cell (row ID, original column number, value, source URL or file, date accessed, notes, row in "Datos"), plus one row with the source of the example used in "Instrucciones".
- Dropdowns: the category list has the regional categories of the template plus the national ones in RUNAP (Parque Nacional Natural, Santuario de Fauna y Flora, Santuario de Flora, Reserva Forestal Protectora Nacional, Distrito Nacional de Manejo Integrado, Vía Parque, Área Natural Única, Reserva Natural).
- "Instrucciones" (all files, in Spanish): the Alcance asks for a row for every process the authority started, in any phase, even if the declaration was never or is not yet issued; the priority paragraph asks first for areas never or not yet declared; the example paragraph ("No conocemos los nombres...") uses a guessed area of the same authority when it has a clear one, otherwise the CAS example (Chicamocha dry forest); the PNN file uses its own example (Selvas Transicionales de Cumaribo, wording confirmed by the user); a line explains the green cells. The PNN file has the national title and one line saying that the concepto previo columns refer to the Academia Colombiana de Ciencias Exactas, Físicas y Naturales.

## Urban environmental authorities (decision of 23/12/2026)
- No request is sent to AMVA, DAGMA, EPA Cartagena, SDA or Barranquilla Verde: their areas are inside city limits, outside the scope of the study. `22_split_by_authority.R` writes no file for them; their rows stay in the master.
- Rows of these authorities (`data/intermediate/urban_authority_rows.csv`): Parque Ecológico Cerro Nutibara (RUNAP-418); Metropolitano Cerro el Volador (RUNAP-593); Trianon - Heliodora (HUM-16); Ciénaga de Mallorquín (WEB-BARRANQUILLAVERDE-01, copied to the CRA file as URB-CRA-01); Reserva Ecológica Distrital Cuenca Media del Río Lili (WEB-DAGMA-01, copied to the CVC file as URB-CVC-01).
- A copied row carries a note in the last column ("Observaciones") and in Fuentes. The master therefore holds both the original and the copy.

## Sources and access dates
| Source | What for | Accessed |
|---|---|---|
| RUNAP shapefile, https://storage.googleapis.com/pnn_geodatabase/runap/latest.zip | areas, categories, authorities, declared hectares, RUNAP code and registration date, boundaries | 10/10/2026 |
| RUNAP area pages and API (`runapbackend.parquesnacionales.gov.co/v2/...`, https://runap.parquesnacionales.gov.co/area-protegida/{id}) | acts (declaration date and number, process type), departments and municipalities | 29/10/2026 |
| PNN report, Anexo 4 (Portafolio de nuevas áreas y ampliaciones), 2023 | 5 new areas and 3 expansions in process (Stage 3 rows) | 29/10/2026 |
| Humboldt Institute: reply to the derecho de petición (table and 143 PDFs), received 07/12/2026 | cols 14-16, 32, 33 in the final numbering, and 8 candidate rows. The public list page (source 3) was down; see Stage 4 notes | 07/12/2026 (read 14/12/2026) |
| Stage 4F: authority web pages, planes de acción, informes de gestión, acuerdos and resoluciones, Minambiente draft resolution (2025), SECOP (datos.gov.co datasets jbjy-vk9h, p6dx-8zbt, f789-7hwg), news | 46 candidate areas approved by the user (guess rows). Every candidate has a source URL, passage and saved copy in `data/raw/stage4f/` (log: `data/intermediate/stage4f_downloads.csv`) | 21-22/12/2026 |
| Stage 4G: MADS resolutions on zonas de protección y desarrollo (1814 de 2015 and later, draft resolutions), the MADS layers 'Reservas Temporales' and 'OTL Zonas de Protección y Desarrollo', and the temporary reserve Res. 221 de 2025 | 12 candidate rows and cells 4-5 of 9 existing rows. Log: `data/intermediate/stage4g_downloads.csv` | 23/12/2026 |
| OCHA/HDX COD-AB Colombia municipal boundaries (source DANE, CC BY-IGO), https://data.humdata.org/dataset/cod-ab-col | municipalities and departments overlapped by a zone, internal check only (the DANE geoportal refuses scripted requests) | 23/12/2026 |

## Scripts and run order
Run from the project root with R 4.5.1 and the renv library (`renv::restore()`), in this order:

| Script | What it does |
|---|---|
| 00_build_template.R (00b_check_template.R) | Rebuilds the template with openxlsx2 (sheets, headers, widths, fills, merges, frozen panes, hidden Listas, dropdowns); 00b compares it with the original. `build_template()` can also leave out one column (Stage 5). |
| 01_runap_shapefile.R | Stage 1: downloads and reads the RUNAP shapefile, drops RNSC and mostly-marine areas, exports one declared-boundary shapefile per area, writes cols 2, 3, 6, 20, 21, 30, 32. |
| 03_probe_runap_pages.R, 04_scrape_runap_acts.R | Stage 2: finds the RUNAP API behind the area pages and downloads every act; declaration date and number (cols 18, 19), process type (col 7), review list. |
| 05_fetch_runap_geography.R | Stage 2: departments and municipalities (cols 4, 5) from `/v2/contextos/area/{id}`; overlap rule of 1%, slivers listed. |
| 07_pnn_pipeline.R | Stage 3: rows for the new areas and expansions in the PNN report (Anexo 4). |
| 06, 08-16 | Stage 4: Humboldt conceptos previos (list probe, reply of 07/12/2026, PDF checks and OCR, corrections, candidate areas, cols 14-16, 32, 33 in the final numbering). |
| 17-17w, 18, 19 | Stage 4F: web search for candidate areas in the ruta de declaratoria (authorities, SECOP, documents, OCR), checks against RUNAP and the workbook, new rows, examples for the request text. |
| 18b-18f | Stage 4G: downloads the MADS zonas de protección layers and resolutions (OCR where needed), lists the polygons per document, matches them to RUNAP and the workbook, and builds the review files. |
| 18g_stage4g_write_handover.R | Stage 4G: new rows and cells from the reviewed files; departments and municipalities from zone geometry where the source names none (log: `data/intermediate/stage4g_fills_basis.csv`). |
| 18h_urban_to_car.R | Lists the rows of the urban authorities and copies the ones a CAR leads or could lead to that CAR. |
| 02_write_stage1_workbook.R, 02b_check_stage1.R | Collects every `stage*_fills.csv` and `*_new_rows.csv` and writes the 34-column workbook `data/intermediate/prefilled_before_stage5.xlsx` with Fuentes; 02b checks it. |
| 20_scan_encoding.R | Stage 5: scans workbooks and CSVs for corrupted accents (`pre` before the split, `post` after). |
| 21_build_master.R | Stage 5: final master (guess rows, 10 blank rows, sorted by filled cells; green cells; column 9 deleted; new Instrucciones text). |
| 22_split_by_authority.R | Stage 5: one file per authority in `output/requests/` plus the cover texts in `output/requests/cover_text/`. |
| 23_check_final.R | Stage 5: checks the master and every split file (structure, dropdowns, fills, order, Fuentes, text, rows vs master). |
| 24_write_readme.R | Stage 5: this file. |
| helpers.R, helpers_humboldt_pdf.R, helpers_stage5.R | Shared functions (cached downloads, issues log, Humboldt PDF reading, Stage 5 workbook writer). |

Final run order: `01` -> `03`, `04`, `05` -> `07` -> `08`-`16` -> `17`-`19` (4F) -> `18b`-`18f` (4G, review files) -> `18` -> `18g` -> `18h` -> `02` -> `02b` -> `19` -> `21` -> `20_scan_encoding.R pre` -> `22` -> `20_scan_encoding.R post` -> `23` -> `24`. Manual inputs (the user's decisions) are in `data/manual/`; when `18f` rebuilds its two review files it carries over the decision columns already in them.

## Rules applied
- Scope: national and regional public protected areas. RNSC and mostly-marine areas (more than 50% of the declared area marine) are excluded; indigenous and collective territories are excluded from the Stage 4F candidates.
- A zona de protección y desarrollo is not the boundary of a protected area: its geometry is used only for internal matching and never goes into a request file.
- No value is guessed or invented. Ambiguous values are left blank and logged (`data/intermediate/issues_log.csv`). "No disponible" is never written in a data cell.
- Dates are text in DD/MM/AAAA. The RUNAP registration date (col 20 in the final numbering) is not the declaration date: many old areas show 2011 because RUNAP was created then.
- Web requests are cached on disk under `data/raw/`, rate-limited to about 1 per second, with a descriptive User-Agent. Every CSV is written with `readr::write_excel_csv()`.

## Counts
Master: **515 rows** (440 RUNAP areas, 7 PNN pipeline rows, 8 Humboldt candidate rows, 46 Stage 4F candidate rows, 12 Stage 4G zone rows, 2 copies of urban-authority rows), **5554 filled cells**, 65 guess rows in the authority files, 10 blank rows.

### By authority (split files)

| Authority | File | Rows | Guess rows | Filled cells | Example in text |
|---|---|---|---|---|---|
| PNN | Solicitud_PNN.xlsx | 59 | 0 | 563 | PNN-03 |
| MADS | Solicitud_MADS.xlsx | 58 | 0 | 573 | WEB-CAS-01 |
| CAR Cundinamarca | Solicitud_CAR_CUNDINAMARCA.xlsx | 34 | 0 | 361 | WEB-CAS-01 |
| CORTOLIMA | Solicitud_CORTOLIMA.xlsx | 37 | 3 | 365 | WEB-CORTOLIMA-01 |
| CORPOGUAVIO | Solicitud_CORPOGUAVIO.xlsx | 26 | 1 | 297 | WEB-CAS-01 |
| CVC | Solicitud_CVC.xlsx | 30 | 5 | 334 | WEB-CVC-01 |
| CORANTIOQUIA | Solicitud_CORANTIOQUIA.xlsx | 30 | 9 | 301 | WEB-CORANTIOQUIA-01 |
| CORNARE | Solicitud_CORNARE.xlsx | 20 | 0 | 272 | WEB-CAS-01 |
| CORPOCALDAS | Solicitud_CORPOCALDAS.xlsx | 21 | 5 | 251 | WEB-CORPOCALDAS-01 |
| CARDER | Solicitud_CARDER.xlsx | 18 | 1 | 209 | WEB-CAS-01 |
| CORMACARENA | Solicitud_CORMACARENA.xlsx | 13 | 0 | 163 | WEB-CAS-01 |
| CVS | Solicitud_CVS.xlsx | 12 | 1 | 161 | WEB-CAS-01 |
| CAM | Solicitud_CAM.xlsx | 11 | 1 | 121 | WEB-CAS-01 |
| CORPOGUAJIRA | Solicitud_CORPOGUAJIRA.xlsx | 12 | 2 | 155 | WEB-CORPOGUAJIRA-02 |
| CDMB | Solicitud_CDMB.xlsx | 13 | 3 | 142 | WEB-CDMB-01 |
| CORPOBOYACÁ | Solicitud_CORPOBOYACA.xlsx | 9 | 1 | 115 | WEB-CAS-01 |
| CORPOCHIVOR | Solicitud_CORPOCHIVOR.xlsx | 8 | 0 | 126 | WEB-CAS-01 |
| CORPONOR | Solicitud_CORPONOR.xlsx | 20 | 13 | 161 | WEB-CORPONOR-02 |
| CORPORINOQUIA | Solicitud_CORPORINOQUIA.xlsx | 9 | 2 | 100 | WEB-CORPORINOQUIA-01 |
| CRC | Solicitud_CRC.xlsx | 8 | 1 | 103 | WEB-CAS-01 |
| CRA | Solicitud_CRA.xlsx | 7 | 1 | 96 | WEB-CAS-01 |
| CORPONARIÑO | Solicitud_CORPONARINO.xlsx | 6 | 1 | 84 | WEB-CORPONARINO-01 |
| CAS | Solicitud_CAS.xlsx | 6 | 1 | 51 | WEB-CAS-01 |
| CODECHOCÓ | Solicitud_CODECHOCO.xlsx | 6 | 1 | 64 | WEB-CODECHOCO-01 |
| CORPOURABÁ | Solicitud_CORPOURABA.xlsx | 6 | 1 | 65 | WEB-CAS-01 |
| CRQ | Solicitud_CRQ.xlsx | 4 | 0 | 44 | WEB-CAS-01 |
| CARSUCRE | Solicitud_CARSUCRE.xlsx | 4 | 1 | 38 | WEB-CAS-01 |
| CORPOCESAR | Solicitud_CORPOCESAR.xlsx | 4 | 1 | 37 | WEB-CAS-01 |
| CDA | Solicitud_CDA.xlsx | 5 | 3 | 35 | WEB-CAS-01 |
| CARDIQUE | Solicitud_CARDIQUE.xlsx | 2 | 1 | 25 | WEB-CAS-01 |
| CORPAMAG | Solicitud_CORPAMAG.xlsx | 3 | 1 | 29 | WEB-CAS-01 |
| CORPOAMAZONIA | Solicitud_CORPOAMAZONIA.xlsx | 6 | 4 | 42 | WEB-CORPOAMAZONIA-03 |
| CORPOMOJANA | Solicitud_CORPOMOJANA.xlsx | 2 | 1 | 21 | WEB-CAS-01 |
| CORALINA | Solicitud_CORALINA.xlsx | 1 | 0 | 9 | WEB-CAS-01 |
| CSB | Solicitud_CSB.xlsx | 0 | 0 | 0 | WEB-CAS-01 |
| **Total** | 35 files | 510 | 65 | 5513 |  |

### Filled cells by column (master)

| Col. (final) | Col. (original, as in Fuentes) | Columna | Filled cells |
|---|---|---|---|
| 1 | 1 | Código interno | 0 |
| 2 | 2 | Nombre del área | 515 |
| 3 | 3 | Autoridad ambiental | 515 |
| 4 | 4 | Departamento(s) | 492 |
| 5 | 5 | Municipio(s) | 494 |
| 6 | 6 | Categoría propuesta | 458 |
| 7 | 7 | Tipo de proceso | 197 |
| 8 | 8 | Fecha de inicio de la iniciativa | 0 |
| 9 | 10 | Fecha de delimitación | 0 |
| 10 | 11 | ¿Requirió consulta previa? | 0 |
| 11 | 12 | Fecha de inicio de consulta previa | 0 |
| 12 | 13 | Fecha de cierre de consulta previa | 0 |
| 13 | 14 | Fecha del documento síntesis | 0 |
| 14 | 15 | Fecha de solicitud de concepto previo | 129 |
| 15 | 16 | Fecha del concepto previo | 140 |
| 16 | 17 | Sentido del concepto previo | 136 |
| 17 | 18 | Fecha del acto de declaratoria | 216 |
| 18 | 19 | Número del acto de declaratoria | 216 |
| 19 | 20 | Código RUNAP | 440 |
| 20 | 21 | Fecha de inscripción en RUNAP | 440 |
| 21 | 22 | Fecha de adopción del plan de manejo | 0 |
| 22 | 23 | Fechas estimadas | 0 |
| 23 | 24 | Estado actual | 7 |
| 24 | 25 | Fase actual | 7 |
| 25 | 26 | Fecha de última actuación | 0 |
| 26 | 27 | Motivo principal de demora o suspensión | 0 |
| 27 | 28 | Fuente de financiación | 0 |
| 28 | 29 | Nombre del shapefile del polígono propuesto | 0 |
| 29 | 30 | Nombre del shapefile del polígono declarado | 440 |
| 30 | 31 | Área propuesta (ha) | 0 |
| 31 | 32 | Área declarada (ha) | 440 |
| 32 | 33 | Documentos soporte | 130 |
| 33 | 34 | Observaciones | 142 |

## Known limitations
- **Names on the guess rows are guesses.** They come from news, planes de acción, SECOP contract texts and a Minambiente draft resolution, and may be wrong, duplicated or already declared under another name. Six Stage 4F rows have a category or process type that is outside the dropdowns, left blank (Corpoamazonia 01, 02, 04, Barranquilla Verde 01, DAGMA 01, Corpomojana 01). 13 of 59 Stage 4F candidates were not approved and are not in the files. Open leads without a name (for example SECOP contracts for Cormacarena 2025-2026, CRA, Corpourabá 2026) are in the Stage 4F notes (`data/manual/stage4f_instructions.txt`); the request asks the authorities for them.
- **Departments and municipalities** (cols 4-5) come from RUNAP's political-division overlap; entries under 1% of the overlap and "MARINO" are left out of the cells but kept in Fuentes. 23 rows have no department and 21 no municipality (RUNAP lists none, or the row is a candidate without a stated location).
- **Humboldt (cols 14-16, 32, 33):** 45 image-only PDFs were not OCRed, so many dates are not checked against the document. Rows 86 and 87 (and possibly 186) of Humboldt's table have a concepto dated after the RUNAP declaration act. Humboldt row 25 and row 24 are one area (RUNAP 1221). HUM-16 (Trianon - Heliodora) has the result blank because Humboldt's table contradicts itself for one PDF. Humboldt's statements about cells it left blank are not in Fuentes (decision 22/12/2026); they stay in `data/intermediate/stage4_blank_notes.csv`.
- **Declaration act and process type** (cols 7, 17, 18 in the final numbering): when an area has several acts (designation, recategorization, expansion) no act is picked automatically; they are in `data/intermediate/runap_review_list.csv`.
- **Stage 3 rows** repeat what the PNN report of 2023 says (phase, status); they may be outdated.
- **The "Alcance" text keeps the template's "iniciadas desde 2010"**, while the priority paragraph asks for every area whose process was started and not declared. The two are not reconciled; decide before sending.
- **The contact line of "Instrucciones" is still the template placeholder** ("[Nombre, correo electrónico]") in every file. Fill it in before sending.
- **Encoding:** the scan found no corrupted accents in the workbooks. Three CSVs hold text that looks odd but is not an encoding error of ours (OCR noise in the text layer of scanned Humboldt letters, and RUNAP's own literal "?" for quotation marks); they are listed as "explained" in `data/intermediate/encoding_scan_pre.csv`. SECOP's raw text had Windows-1252 punctuation as control characters; `17d_stage4f_secop.R` now converts it.
- **Stage 4G:** rows from zones that were later dropped from the MADS layers rest on 2015-2021 resolutions; the process may have ended or continued since. Of the five temporary reserves of 2025-2026, only Res. 221 de 2025 gives a row (the CDMB proposal "Bosques de Matanza - Suratá" named in it, with no phase or date); the user did not approve the others. The file logged as `res_2157_2017_acmineria.pdf` is really the draft of Resolución 1987 de 2018; the polygon list uses the official Resolución 2157 attachment.
- RUNAP changes over time: the shapefile is the version of 10/10/2026 and the act pages are those of 29/10/2026.

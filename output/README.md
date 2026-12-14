# Colombia PA data request: prefilled workbook (work in progress)

`Colombia_PA_data_request_prefilled.xlsx` is rebuilt by `scripts/02_write_stage1_workbook.R` from the numbered scripts. Never edit it by hand. The full README (sources, access dates, counts by column) is written in Stage 5. This note covers Stage 4 (Humboldt conceptos previos), written 14/12/2026.

## Stage 4: Humboldt conceptos previos, Stages A-E
Humboldt replied on 07/12/2026 with a table (199 rows) and 143 PDFs (in `data/raw/humboldt/`).

- **A (08)** Read the table. Issued 141, not reviewed 43, outside jurisdiction (CODECHOCO) 5, concepto without copy 8, "no competence" 2.
- **B (09, 10)** Checked the table against the PDFs (text layer for 84, OCR for 4; 51 image-only PDFs not OCRed, 6 of them OCRed in Stage C, so 45 remain unchecked). Agreement: issue date 27 agree / 8 disagree / 52 not found; receipt date 41 / 9 / 25 not found (8 ambiguous, 1 oficio date only); result 73 / 1 / 14 not found; oficio 32 / 1 / 55 not found. "Not found" is mostly a noisy text layer.
- **C (11, 12, 13)** 63 proposals; the user's 36 decisions are in `data/manual/humboldt_corrections.csv` (stamp readings in `humboldt_pdf_manual_reads.csv`).
- **D (14, 15)** Searched all RUNAP areas for the 12 conceptos with no RUNAP code (Group 1). 8 distinct candidates were approved (`data/manual/humboldt_candidates.csv`): rows 5, 7, 8, 9, 10, 12, 15, 16 of Humboldt's table. Duplicates of existing areas: rows 6 and 11; rows 13 and 16 share one PDF; row 14 has no data.
- **E (16, then 02)** Applied the corrections, joined by RUNAP code only (no fuzzy matching), filled columns 15-17, 33, 34 and added 8 candidate rows (HUM-05 to HUM-16; RUNAP code and "Estado actual" blank).

### Rules applied
Humboldt L -> col 15, M -> col 16, N -> col 17, PDF folder name -> col 33, radicado -> col 34 ("Oficio Humboldt N° x"). "No disponible" and results outside the dropdown are never written. Areas with several conceptos use the row chosen in the corrections file. Fuentes has one row per filled cell (source: Humboldt's reply file, row and column; PDF check status; OCR values marked "ocr (digits may be misread)"; values not checked marked "not checked against PDF"), plus rows with an empty value that record Humboldt's statements for cells left blank.

### Known limitations
- 45 image-only PDFs were not OCRed, so many dates are not checked against the document.
- Rows 86 and 87 (and possibly 186) have a concepto dated after the RUNAP declaration act.
- Humboldt row 25 is the same area as row 24 (RUNAP 1221, in construction): one row in the dataset, filled with the earliest concepto (row 25, 2016-2017); row 24 is noted in Fuentes.
- HUM-16 (Trianon - Heliodora) has col 17 blank: the table says Favorable for row 16 and No favorable for row 13, with an identical PDF.

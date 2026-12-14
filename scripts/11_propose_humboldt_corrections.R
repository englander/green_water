# 11_propose_humboldt_corrections.R ------------------------------------------------------
# Stage 4 (revised), Stage C: PROPOSE corrections to Humboldt's table. Nothing is applied here.
# The user approves, rejects or changes each entry; only then is data/manual/humboldt_corrections.csv
# written (a later step), and a later script applies it.
#
# Inputs : data/intermediate/humboldt_conceptos.csv   (Humboldt's table, one row per concepto)
#          data/intermediate/humboldt_pdf_check.csv   (what each PDF says; confirmed PDF file names)
# Output : data/intermediate/humboldt_corrections_proposed.csv
#          columns: id, humboldt_row, field, humboldt_value, proposed_value, source, reason
#
# Conventions in the output
#  - `reason` starts with a tag:
#      [PROPOSE]     clear value in a clean text layer; passage quoted in `source`
#      [CHECK]       a value is proposed but it rests on a noisy or ambiguous passage: please look at the PDF
#      [CHOOSE]      a judgement call (which concepto to use, how to record something); recommendation given
#      [NO PROPOSAL] the table value is suspect but no PDF text shows the right one; `reason` says what is missing
#  - proposed_value "<blank>" means "clear the cell"; an empty proposed_value means no value is proposed.
#  - humboldt_value is read from Humboldt's table by code (not typed), so it matches the table exactly.
#  - Dates are DD/MM/AAAA text. Act dates quoted in reasons come from data/intermediate/runap_acts.csv.

source("scripts/helpers.R")

h <- read_csv(file.path(dir_int, "humboldt_conceptos.csv"), show_col_types = FALSE,
              col_types = cols(.default = col_character()))
chk <- read_csv(file.path(dir_int, "humboldt_pdf_check.csv"), show_col_types = FALSE,
                col_types = cols(.default = col_character()))
pdf_name <- chk |> distinct(humboldt_row, pdf_file) |> deframe()   # confirmed folder file name per row

# Humboldt's value for a row and field, straight from the table
h_value <- function(row, field) {
  r <- h |> filter(excel_row == as.character(row))
  switch(field,
         request_date = coalesce(r$L_parsed, r$L_raw),
         issue_date   = coalesce(r$M_parsed, r$M_raw),
         result       = r$result,
         oficio       = r$radicado,
         pdf_file     = r$pdf_file,
         NA_character_)
}
src_pdf <- function(row, quote) paste0(pdf_name[as.character(row)], ' - "', quote, '"')

# --- the proposals ------------------------------------------------------------------------------
E <- list()
add <- function(row, field, proposed, tag, reason, source = "Humboldt table; no PDF text available",
                humboldt_value = NULL) {
  E[[length(E) + 1]] <<- tibble(
    humboldt_row = row, field = field,
    humboldt_value = humboldt_value %||% h_value(row, field),
    proposed_value = proposed, source = source,
    reason = paste0("[", tag, "] ", reason))
}

# A. Receipt date: day and month swapped in Humboldt's table (PDF names the date in words) ---------
add(19, "request_date", "06/09/2022", "PROPOSE", "Day and month swapped.",
    src_pdf(19, "oficio recibido el pasado 6 de septiembre del año 2022 en el Instituto Humboldt"))
add(27, "request_date", "07/02/2023", "PROPOSE",
    "Day and month swapped; also fixes 'receipt after issue' (issue 28/06/2023).",
    src_pdf(27, "oficio recibido el pasado 7 de febrero del año 2023 en el Instituto Humboldt"))
add(94, "request_date", "10/01/2023", "PROPOSE",
    "Day and month swapped (the authority's own oficio is dated Dec 2022).",
    src_pdf(94, "oficio recibido el pasado 10 de enero del año 2023 en el Instituto Humboldt"))
add(117, "request_date", "04/08/2022", "PROPOSE", "Day and month swapped.",
    src_pdf(117, "oficio recibido el pasado 04 de agosto del año 2022 en el Instituto Humboldt"))
add(136, "request_date", "02/09/2022", "PROPOSE", "Day and month swapped.",
    src_pdf(136, "radicado ... el día 02 de septiembre del presente año (radicado de salida Cormacarena ...)"))

# B. Receipt date: Humboldt gave the authority's own oficio date; the PDF gives the later receipt date
add(33, "request_date", "16/08/2019", "PROPOSE",
    "Table has the authority's oficio date (12/08); Humboldt received it on 16/08.",
    src_pdf(33, "su oficio del pasado 12 de agosto de 2019, recibido en el Instituto ... el día 16 de agosto"))
add(34, "request_date", "28/10/2019", "PROPOSE",
    "Table has the authority's oficio date (23/10); Humboldt received it on 28/10.",
    src_pdf(34, "su oficio del pasado 23 de octubre de 2019, recibido en el Instituto ... el día 28 de octubre"))
add(72, "request_date", "09/10/2019", "PROPOSE",
    "Table has the authority's oficio date (03/10); Humboldt received it on 09/10.",
    src_pdf(72, "su oficio del pasado 3 de octubre de 2019, recibido en el Instituto ... el día 9 de octubre"))
add(103, "request_date", "29/12/2014", "PROPOSE",
    "Table has the authority's oficio date (23/12); Humboldt received it on 29/12.",
    src_pdf(103, "comunicación del pasado 23 de diciembre de 2014 ... recibida en el Instituto Humboldt el 29 de diciembre del 2014"))
add(135, "request_date", "16/12/2014", "PROPOSE",
    "Table has the authority's oficio date (10/12); Humboldt received it on 16/12.",
    src_pdf(135, "comunicación del pasado 10 de diciembre de 2014 ... recibida en el Instituto Alexander von Humboldt el 16 de diciembre"))
add(201, "request_date", "18/08/2015", "CHECK",
    "Table has 14/08/2015, the date CORMACARENA sent it; the letter gives Humboldt's own radicado 6234 as of 18/08. Text layer is noisy; please confirm. (Row 201 = Carimagua 2015 concepto.)",
    src_pdf(201, "radicado 6234 de este Instituto del 18 de agosto del presente año, enviado por CORMACARENA el día 14 de agosto"))

# C. Receipt date: other errors in the table
add(115, "request_date", "23/05/2016", "PROPOSE",
    "Year typo (2013 vs 2016); explains the 1,161-day gap to the 27/07/2016 concepto (becomes 65 days).",
    src_pdf(115, "comunicación del pasado 17 de mayo de 2016 recibida en el Instituto Humboldt con radicado No. 1020 el día 23 de mayo de 2016"))
add(132, "request_date", "26/12/2019", "PROPOSE", "Month typo (11 vs 12).",
    src_pdf(132, "radicado No.102002349, el día 26 de diciembre de 2019"))
add(170, "request_date", "30/04/2015", "PROPOSE",
    "Table has 07/04/2014; the letter gives the 2015 request (oficio 23/04/2015, received 30/04/2015). Concepto 17/06/2015 precedes the declaration act of 01/07/2015.",
    src_pdf(170, "comunicación del pasado 23 de abril de 2015 ... recibida en el Instituto Humboldt el 30 de abril del mismo año"))
add(186, "request_date", "27/12/2016", "PROPOSE",
    "Table has 07/12/2016. The letter also mentions updated documents sent by e-mail on 05/04/2017 (a follow-up, not a second request).",
    src_pdf(186, "oficio del pasado 23 de diciembre de 2016, recibida en el Instituto Humboldt con radicado No.102002677 el día 27 de diciembre"))
add(97, "request_date", "01/07/2025", "CHECK",
    "The letter answers TWO radicados: the first received 01/07/2025 (No. 202501000055872) and a second (No. 202501000059862) whose date the passage does not give (candidate 15/10/2025). Table has 03/07/2025. I propose the first request's receipt date; tell me if you prefer the second.",
    src_pdf(97, "radicados del asunto: el primero, recibido el 1° de julio del presente año"))

# D. Issue date: header "Fecha" in a clean text layer differs from the table by one day
add(94, "issue_date", "29/11/2023", "PROPOSE",
    "Header Fecha is 29-11-2023; table has 30/11/2023 (possibly the dispatch date). I follow the letter's own date.",
    src_pdf(94, "Radicado No.: 202305000017111 Fecha: 29-11-2023"))
add(136, "issue_date", "29/11/2022", "PROPOSE",
    "Header Fecha is 29-11-2022; table has 30/11/2022 (same pattern as row 94).",
    src_pdf(136, "Radicado No.: 202202000006571 Fecha: 29-11-2022"))
add(191, "issue_date", "25/06/2015", "CHECK",
    "Registration stamp reads '2 5 JUM.' (JUM = JUN, noisy); table has 25/07/2015, which is AFTER the declaration act (02/07/2015). 25/06/2015 would fit: request received 22/05/2015, act 02/07/2015. Please look at the stamp.",
    src_pdf(191, "Bogotá, D. C. 2 5 JUM. ... comunicación del pasado 21 de mayo de 2015 ... recibida en el Instituto Humboldt el 22 de mayo"))

# E. Issue date read from noisy registration stamps: NOT proposed, needs the user's check
add(6, "issue_date", NA_character_, "CHECK",
    "Stamp reads 16/07/16 (noisy). Year 16 cannot be right (request 29/05/2018), so probably a misread of 16/07/18 or 18/07/18. Table 18/07/2018 stays unless you read the stamp otherwise. Same PDF as row 17.",
    src_pdf(6, "F.REGISTRO 16/07/16 (OCR-noisy)"))
add(17, "issue_date", NA_character_, "CHECK", "Same PDF and stamp as row 6; same remark.",
    src_pdf(17, "F.REGISTRO 16/07/16 (OCR-noisy)"))
add(32, "issue_date", NA_character_, "CHECK",
    "Stamp reads 04/04/17 (noisy) vs table 06/04/2017. Two days apart; cannot tell which is the letter date.",
    src_pdf(32, "F.REGISTRO 04/04/17 (OCR-noisy)"))
add(65, "issue_date", NA_character_, "CHECK",
    "Stamp reads 18/08/18 (noisy) vs table 18/09/2018. Month differs; cannot tell which is right.",
    src_pdf(65, "F.REGISTRO 18/08/18 (OCR-noisy)"))
add(75, "issue_date", NA_character_, "CHECK",
    "Stamp reads 20/10/17 (noisy) vs table 25/07/2018. Either date is after the declaration act of 12/12/2013, so the stamp would NOT resolve the 'concepto after act' flag; the letter itself says the areas were already declared (see the row 75 result entry).",
    src_pdf(75, "F.REGISTRO 20/10/17 (OCR-noisy)"))

# F. Oficio number
add(67, "oficio", "202202000002851", "PROPOSE",
    "Table '1435-2021' is the authority's request number ('solicitud de petición No. 1435 de 2021'), not the number of Humboldt's concepto. Other rows use the concepto's own radicado from the header, so I propose that (dated 02/08/2022, matching the table's issue date).",
    src_pdf(67, "Radicado No.: 202202000002851 Fecha: 02-08-2022"))

# G. Row 164 (Cuchilla Los Cedros, RUNAP 966): the table mixes two conceptos
r164 <- "RUNAP acts for 966: declaration Acuerdo 329 of 01/07/2015; ampliación/realinderación Acuerdo 411 of 30/04/2021. The PDF in col P is the 2021 AMPLIACIÓN letter (28/04/2021) and matches the table's receipt date 16/03/2021. The table's issue date 17/06/2015 and oficio 1152 look like the 2015 original concepto (same batch as La Tebaida 1149, Viaho-Guayabal 1153, Yeguas 1157, all 17/06/2015), for which no PDF was received."
add(164, "request_date", "<blank>", "CHOOSE",
    paste("Recommend blanking: 16/03/2021 is the ampliación's request, not the 2015 original's, whose request date is unknown. Alternative: keep it and treat the row as the ampliación (then issue date 28/04/2021 and oficio blank).", r164),
    src_pdf(164, "Bogotá. D.C. 28 de abril de 2021 ... Ref.: Concepto Previo - ampliación DRMI Cuchilla Los Cedros"))
add(164, "pdf_file", "<blank>", "CHOOSE",
    "Recommend blanking col 33 for the declaration concepto: the file documents the 2021 ampliación, not the 2015 concepto. The ampliación goes on the unlisted-concepto list for Stage D (same for Yeguas, RUNAP 969, file Concepto_RFPR_Yeguas.pdf).",
    src_pdf(164, "ampliación DRMI Cuchilla Los Cedros, 28 de abril de 2021"))
add(164, "unlisted_concepto", "ampliación 2021: request 16/03/2021, issued 28/04/2021", "CHOOSE",
    "Record as a second concepto of RUNAP 966 (ampliación) outside cols 15-17, listed for you in Stage D. Oficio number not visible in the text layer.",
    src_pdf(164, "Bogotá. D.C. 28 de abril de 2021"), humboldt_value = "(not in table)")

# H. Row 75 (Ciénaga de Corralito y Humedal Ciénaga de Bañó): result
add(75, "result", "<blank>", "CHOOSE",
    "Humboldt did NOT issue a concepto: it abstained because both areas were already declared (Acuerdo 254 de 2015 Corralito; Acuerdo 236 de 2013 Bañó). 'No favorable' misstates this, and 'abstention' is not in the dropdown (Favorable, Favorable con recomendaciones, No favorable, Pendiente, No solicitado, No disponible). Recommend: leave col 17 blank, keep the dates (14/09/2017 request, 25/07/2018 reply) only if you agree they are clearly the exchange dates, and record the abstention in Fuentes (same treatment as decision 3). Declaration act per RUNAP 970: 12/12/2013.",
    src_pdf(75, "no es viable emitir el concepto requerido por cuanto las áreas documentadas ya cuentan con una declaratoria de protección"))

# I. Row 168 (Guatapé): unparsed receipt date
add(168, "request_date", "12/09/2011", "CHECK",
    "Table holds the raw text '12//9/2011' (stray slash). Most likely 12/09/2011, which precedes the 21/10/2011 reply. This is my reading of Humboldt's own text, not a PDF value (PDF not read, decision 3). Result 'No tiene competencia' stays blank in col 17.",
    "Humboldt table, cell L168 (raw text)")

# J. Suspect values with no usable PDF text: say what is missing ------------------------------------
add(44, "request_date", NA_character_, "NO PROPOSAL",
    "Receipt 03/09/2022 is after issue 28/07/2022. No PDF (col P = 'No disponible'). A day/month swap (09/03/2022) would fit but nothing confirms it. Needs Humboldt or the authority.")
add(44, "issue_date", NA_character_, "NO PROPOSAL",
    "Concepto 28/07/2022 is 11 years after the act of 17/06/2011. No PDF. The 2011 act may be an earlier declaration and the concepto may belong to a later process; unverifiable.")
add(59, "request_date", NA_character_, "NO PROPOSAL",
    "Receipt 29/10/2010 is after issue 14/10/2010 (not a swap). PDF has no text layer. OCR would settle it; the OCR rule does not cover it (no value is missing), so I need your OK to OCR this PDF.")
add(114, "request_date", NA_character_, "NO PROPOSAL",
    "Receipt 18/11/2015 is after issue 26/01/2015 (not a swap; maybe 2014). PDF has no text layer. Need your OK to OCR.")
add(169, "request_date", NA_character_, "NO PROPOSAL",
    "Receipt 07/04/2026 is after the 18/07/2014 concepto; the year is probably wrong. PDF has no text layer. Need your OK to OCR.")
add(85, "issue_date", NA_character_, "NO PROPOSAL",
    "Concepto 18/06/2014 is after the act of 22/11/2013; receipt date is 'No disponible'; no PDF. Nothing to check against.")
add(86, "issue_date", NA_character_, "NO PROPOSAL",
    "Concepto 11/06/2014 is after the act of 20/12/2011. PDF has no text layer. Need your OK to OCR.")
add(87, "issue_date", NA_character_, "NO PROPOSAL",
    "Concepto 30/06/2011 is after the act of 22/03/2011. PDF has no text layer. Need your OK to OCR.")
add(186, "issue_date", NA_character_, "NO PROPOSAL",
    "Concepto 12/05/2017 is after the act of 05/05/2017, yet the letter considered documents sent on 05/04/2017, so it may predate the act (12/04/2017?). The text layer has no date (the 'Radicado / Bogotá, D.C.' line is blank). OCR of page 1 might recover it; need your OK.",
    src_pdf(186, "Radicado: Bogotá. D.C. [no date in text]"))
# receipt date 'No disponible' although the concepto was issued
for (r in c(9, 35, 146, 182)) {
  add(r, "request_date", NA_character_, "NO PROPOSAL",
      "Humboldt wrote 'No disponible'. The PDF (read by OCR or by eye) shows only 'su comunicación', with no receipt date. Leave blank.",
      paste0(pdf_name[as.character(r)], " (no receipt date in the letter)"))
}
for (r in c(20, 23, 29, 85, 89, 102, 123)) {
  add(r, "request_date", NA_character_, "NO PROPOSAL",
      "Humboldt wrote 'No disponible' and no PDF was provided, so there is nothing to check. Leave blank.")
}

# K. Areas with two or more conceptos: which one goes in cols 15-17 ---------------------------------
rows_txt <- function(rs) {
  paste(map_chr(rs, \(r) {
    x <- h |> filter(excel_row == as.character(r))
    paste0("row ", r, " (rec. ", coalesce(x$L_parsed, "n/a"), ", issued ", coalesce(x$M_parsed, "n/a"),
           ", oficio ", coalesce(x$radicado, "n/a"), ")")
  }), collapse = "; ")
}
multi <- function(code, rs, pick, tag, reason, area) {
  E[[length(E) + 1]] <<- tibble(
    humboldt_row = if (is.na(pick)) rs[1] else pick, field = "concepto_for_cols_15_17",
    humboldt_value = paste0(area, " [RUNAP ", code, "]: ", rows_txt(rs)),
    proposed_value = if (is.na(pick)) "none" else paste0("row ", pick),
    source = "runap_acts.csv (act dates); Humboldt table",
    reason = paste0("[", tag, "] ", reason))
}
multi(1012, c(200, 201), 201, "CHOOSE",
      "Declared 02/10/2015 (Acuerdo 09). Row 201 is the last concepto before the act (04/09/2015) and answers CORMACARENA's August 2015 request for the 15,123.62 ha area; the 2014 concepto (row 200, for 21,709 ha) is cited in its text as the earlier answer.",
      "Carimagua")
multi(1037, c(146, 147), 147, "CHOOSE",
      "Declared 17/12/2015 (Acuerdo 024). Row 147 (17/04/2015) is the last concepto before the act and has both dates; row 146 (2013) lacks a receipt date (confirmed absent from the letter).",
      "Cortadera")
multi(1157, c(179, 180), 179, "CHOOSE",
      "Declared 22/12/2016 (Acuerdo 016). Row 179 (20/12/2016) is two days before the act and cites the 2014 request as an antecedent; row 180 (2014) is the earlier answer. Row 180 also matches Group 1 'DMI Oceras' (same oficio 2062 and dates; Stage D).",
      "Páramo de las Oseras")
multi(1269, c(189, 190), 190, "CHOOSE",
      "Declared 26/10/2017 (Acuerdo 508) as a DRMI. Row 190 (24/10/2017, DRMI file) is the last concepto before the act and is for the declared category; row 189 (30/11/2016) is for a DCS proposal (file name and Humboldt's comment F189).",
      "Ciénagas El Sapo y Hoyo Grande")
multi(688, c(197, 198), 198, "CHOOSE",
      "Declared 16/01/2013 (Acuerdo 1236, PNR). Row 198 (06/01/2011) is the last concepto before the act; row 197 (12/10/2010) is the earlier one. LOW CONFIDENCE: both PDFs lack a text layer, and the concepto is two years before the act. A third image-only file, 'Concepto previo CDMB Santurbán 2.pdf' (spaces, no underscores), matches no row and may be a further concepto.",
      "Páramo de Santurbán")
multi(968, c(175, 176), 175, "CHOOSE",
      "Rows 175 and 176 are identical (same dates, oficio 1153, same file): one concepto entered twice. Use one (175) and ignore 176. Concepto 17/06/2015 precedes the declaration act of 01/07/2015.",
      "Sistema Viaho Guayabal")
multi(1826, c(195, 196), NA, "CHOOSE",
      "Rows 195-196 have no data (Humboldt did not review them). Nothing to choose; cols 15-17 stay blank. Declared 17/12/2021 (Acuerdo 1421).",
      "El Aburrido")

# --- assemble, number and write -----------------------------------------------------------------
out <- bind_rows(E) |>
  mutate(humboldt_row = as.integer(humboldt_row)) |>
  arrange(humboldt_row, field) |>
  mutate(id = sprintf("C%02d", row_number()), .before = 1) |>
  select(id, humboldt_row, field, humboldt_value, proposed_value, source, reason)

# L. Follow-up after OCR of six PDFs (script 12, user OK of 14/12/2026). Appended AFTER numbering so the ids
# the user has already answered (C01-C57) do not change. OCR values stay CHECK: digits may be misread.
ocr_file <- \(r) pdf_name[as.character(r)]
ocr_add <- bind_rows(
  tibble(humboldt_row = 59L, field = "request_date", humboldt_value = h_value(59, "request_date"),
         proposed_value = "29/09/2010",
         source = paste0(ocr_file(59), ' - "su comunicacion del pasado 27 de septiembre de 2010, recibida el 29 de septiembre de 2010" (OCR)'),
         reason = "[CHECK] Month typo (10 vs 09); also fixes receipt after issue (letter dated 14/10/2010). Supersedes C15. OCR value."),
  tibble(humboldt_row = 114L, field = "request_date", humboldt_value = h_value(114, "request_date"),
         proposed_value = "18/11/2014",
         source = paste0(ocr_file(114), ' - "oficio del pasado 07 de noviembre de 2014 ... recibida en el Instituto Humboldt el 18 de noviembre con numero de radicado No. 10646" (OCR)'),
         reason = "[CHECK] Year typo (2015 vs 2014; the oficio is of Nov 2014 and further information arrived 1 and 3 Dec 2014); fixes receipt after issue (26/01/2015). Supersedes C31. OCR value."),
  tibble(humboldt_row = 169L, field = "request_date", humboldt_value = h_value(169, "request_date"),
         proposed_value = "07/04/2014",
         source = paste0(ocr_file(169), ' - "su comunicacion del pasado 2 de abril de 2014 con radicado de este Instituto del 7 de abril del mismo ano, numero 2906" (OCR; the scan is upside down, rotated 180 degrees before OCR)'),
         reason = "[CHECK] Year typo (2026 vs 2014). Supersedes C45. OCR value."),
  tibble(humboldt_row = 86L, field = "issue_date", humboldt_value = h_value(86, "issue_date"),
         proposed_value = NA_character_,
         source = paste0(ocr_file(86), ' - "el area objeto de la presente solicitud surtio el proceso de declaratoria y registro correspondiente desde el ano 2011, mediante el Acuerdo No. 15 expedido por la CRA" (OCR)'),
         reason = "[NO PROPOSAL] No change. OCR confirms the request date 07/01/2014 and a letter date consistent with 11/06/2014 (header garbled). Humboldt itself says the area was already declared in 2011 and still issued the concepto, so the concepto-after-act flag is real, not a table error. Supersedes C23."),
  tibble(humboldt_row = 87L, field = "issue_date", humboldt_value = h_value(87, "issue_date"),
         proposed_value = NA_character_,
         source = paste0(ocr_file(87), ' - "30 JUN 200?" (OCR header); "su comunicacion del pasado 23 de mayo de 2011"'),
         reason = "[NO PROPOSAL] No change. OCR header is consistent with 30/06/2011 and the 23/05/2011 oficio date. The letter does not mention a prior declaration, so the RUNAP act date (22/03/2011) or the process itself cannot be resolved from the PDF. Supersedes C24."),
  tibble(humboldt_row = 186L, field = "issue_date", humboldt_value = h_value(186, "issue_date"),
         proposed_value = NA_character_,
         source = paste0(ocr_file(186), " - OCR also finds no date after 'Bogota, D.C.'"),
         reason = "[NO PROPOSAL] OCR did not recover the letter date either. Could you read the date line and any stamp on page 1 by eye? Supersedes C50.")
) |> mutate(id = sprintf("C%02d", nrow(out) + row_number()), .before = 1)
out <- bind_rows(out, ocr_add)

write_excel_csv(out, file.path(dir_int, "humboldt_corrections_proposed.csv"), na = "")   # UTF-8 with BOM so Excel shows accents
cat("Wrote", nrow(out), "proposals\n")
out |> mutate(tag = str_extract(reason, "(?<=^\\[)[A-Z ]+")) |> count(tag) |> print()

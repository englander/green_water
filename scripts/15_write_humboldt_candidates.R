# 15_write_humboldt_candidates.R ---------------------------------------------------------
# Stage 4 (revised), Stage D. Writes data/manual/humboldt_candidates.csv: the Group 1 conceptos
# (no RUNAP match, see script 14) that become NEW rows of the prefilled file. The user (14/12/2026)
# asked me to use my judgement: the goal is to find as many control units as possible (areas in the
# declaration pipeline but never declared), and naming a candidate in the data request makes it more
# likely that the PNN / CAR confirms its start date. So every distinct Group 1 concepto is added.
# Not added: rows 6, 11 (already match RUNAP 1510, 1157), 13 (duplicate of 16), 14 (no PDF, no data).
# Authorities come from Humboldt's table; area names from the title inside the PDF.
source("scripts/helpers.R")

h <- read_csv(file.path(dir_int, "humboldt_conceptos.csv"), show_col_types = FALSE,
              col_types = cols(.default = col_character()))
cand <- tribble(
  ~humboldt_row, ~area_name, ~reason,
  "5",  "Bosques secos Chicamocha (DRMI)",
        "Group 1: no RUNAP match. Concepto favorable 30/01/2019 for a DRMI in Boavita, Soata and Tipacoque (Corpoboyaca). RUNAP 1877 (UMPALA, CDMB, Piedecuesta) is a different area.",
  "7",  "Cuchilla de Corozal (DRMI, concepto 2022)",
        "Group 1: no RUNAP match. DRMI in Villamaria and Santa Rosa de Cabal; concepto issued 17/05/2022 (Corpocaldas). Separate process from row 8.",
  "8",  "Cuchilla de Corozal (Reserva Forestal Protectora, concepto 2010)",
        "Group 1: no RUNAP match. Reserva Forestal Protectora in Villamaria; concepto issued 04/11/2010 (Corpocaldas). Separate process from row 7.",
  "9",  "Microcuenca Alta de la Quebrada El Perro (DCS)",
        "Group 1: no RUNAP match. Distrito de Conservacion de Suelos in Manizales (about 187 ha); concepto 2012 (Corpocaldas).",
  "10", "Acevedo (DRMI)",
        "Group 1: no RUNAP match by name. DRMI in the municipio de Acevedo, Huila (CAM); concepto 07/10/2014. May relate to RUNAP 1312 Serrania de Penas Blancas (its acts name Acevedo); the CAR should confirm.",
  "12", "Perico y Laguna (Parque Natural Regional)",
        "Group 1: no RUNAP match. Parque Natural Regional in San Juan Nepomuceno (Cardique); concepto 11/06/2014. Humboldt's file name says PNN.",
  "15", "Humedales Mit\u00fa",
        "Group 1: no RUNAP match. Humboldt declined (no competence); no result in column 17. Row 14 (CDMB, 'humdales Mitu', no PDF or data) is treated as a duplicate and not added. The CDA should confirm.",
  "16", "Trianon - Heliodora",
        "Group 1: no RUNAP match. Concepto on Heliodora (Envigado, about 20 ha), 23/11/2018, AMVA. Row 13 (CDMB, 'Trianon') has the identical PDF and radicado 2109 and is not added; the table gives 'Favorable' for row 16 but 'No favorable' for row 13, so the result needs review in Stage E."
) |>
  left_join(h |> select(humboldt_row = excel_row, authority), by = "humboldt_row") |>
  mutate(decision_date = "14/12/2026") |>
  select(humboldt_row, authority, area_name, reason, decision_date)
stopifnot(!anyNA(cand$authority))
write_excel_csv(cand, "data/manual/humboldt_candidates.csv")
print(cand |> select(humboldt_row, authority, area_name), width = 200)

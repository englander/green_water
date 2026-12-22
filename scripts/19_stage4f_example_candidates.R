# 19_stage4f_example_candidates.R ----------------------------------------------------------
# Stage 4F, last step of Part C. For each authority with an approved candidate whose example_suitable is
# "yes", pick the one with the clearest evidence, for the Stage 5 sentence
# "Por ejemplo, según [fuente], [la autoridad] inició un proceso para declarar [área] ...".
# The sentence itself is NOT written here (Stage 5 does it).
#
# Selection is a judgment, so the picks are written down in PICKS below with the reason; the script checks that
# every pick is approved, example_suitable = yes and tier A, and reads all other fields from
# data/manual/stage4f_candidates.csv (never edited here). Order of preference used: no scope or name doubt >
# tier A > an official document or contract that names the area and its phase > never declared / stalled.
# Output: data/intermediate/stage4f_example_candidates.csv
source("scripts/helpers.R")

cands <- read_csv("data/manual/stage4f_candidates.csv", show_col_types = FALSE,
                  col_types = cols(.default = col_character())) |>
  mutate(area_name = coalesce(na_if(corrected_name, ""), area_name_in_source))

# (candidate_id, why it is the clearest, caveat to keep in mind in Stage 5)
PICKS <- tribble(
  ~candidate_id, ~why, ~caveat,
  "WEB-CAS-01", "CAS contracted the ruta (SECOP 2023-2025) and in 11/2026 decided not to declare the area for now; the clearest stopped process.", "Source is a 29/11/2026 news article; the SECOP contracts do not give the area's name.",
  "WEB-CORTOLIMA-01", "Minambiente draft resolution: aprestamiento phase, 'no se está adelantando el proceso' (2023), 'se requiere retomar acciones' (2025). Stalled, named, official source.", "Name 'Los Limones' once matched an unrelated RNSC by name (override in stage4f_match_overrides.csv).",
  "WEB-CORPONOR-02", "Corponor itself asks to exclude the polygon from the ruta (aprestamiento phase): stopped, named, official source.", "Source is a Minambiente draft resolution (2025), not the final text. Polygon 24 (WEB-CORPONOR-01) is equally clear.",
  "WEB-CORPONARINO-01", "Fase III (declaratoria) reached; Corponariño reports no progress for lack of funds. Named, official source.", "Name 'Andino Pacífica' is a polygon name; source is a Minambiente draft resolution.",
  "WEB-CORPOCALDAS-01", "Fase III (declaratoria); Humboldt concepto previo favorable received 17/05/2022 per the CAR; no declaration since. Named, official source.", "Status 'en proceso' (evidence of 2025), not stalled.",
  "WEB-CDMB-01", "Aprestamiento phase for the Cañón del Río Lebrija polygon, with the CAR's own account of difficulties. Named, official source.", "Status 'en proceso'; Minambiente draft resolution (2025).",
  "WEB-CODECHOCO-01", "Aprestamiento phase of the Relictos de Caoba de Juradó polygon, with the difficulties named (public order, consulta previa).", "Needs consulta previa; reviewer confirmed it is not a collective territory (Part H).",
  "WEB-CORPORINOQUIA-01", "Aprestamiento phase of Cerro Zamaricote (15.690 ha); area enlarged by Resolución 1109 de 2023. Named, official source.", "The Corporinoquia 'gran morichal de Paz de Ariporo' (WEB-CORPORINOQUIA-02) is older and stalled, but its name is a description and rests on a 2018 news note.",
  "WEB-CVC-01", "Two CVC contracts (2020, 2021) to apply the ruta for the Chili-Barragán páramo complex; nothing after 2021 and no RUNAP area.", "The 2021 contract mentions a consulta previa (ethnic groups not stated); source is SECOP, which gives no phase.",
  "WEB-CORPOGUAJIRA-02", "SECOP contract (09/2025) to update the documento síntesis for the declaration of DRMI Kagdzita Bosque Seco (Dibulla); second source: Minambiente draft of 19/03/2024.", "Status 'en proceso'. Overlap with indigenous territories not checked.",
  "WEB-CORANTIOQUIA-01", "Press article: almost 20 years of procedures, documento síntesis in preparation for the Humboldt concepto. The only suitable Corantioquia candidate.", "The name in the source is a description of the wetland complex, and the category and department are not stated; the 'ha' figures differ between sources.",
  "WEB-CORPOAMAZONIA-03", "2018 SECOP contract to support the declaratoria processes of the Distrito de Conservación de Suelos y Aguas del Caquetá (DCSAC); also listed by a 2015 PNN report. No later evidence.", "The same contract also names Bajo Caguán; Part K flagged possible overlap with collective territories only for Bajo Caguán (WEB-CORPOAMAZONIA-04). Older evidence (2018)."
)
stopifnot(!anyDuplicated(PICKS$candidate_id))

picked <- PICKS |>
  left_join(cands, by = "candidate_id")
stopifnot(!anyNA(picked$authority),
          all(picked$approve == "yes"), all(picked$example_suitable == "yes"), all(picked$evidence_tier == "A"))
stopifnot(!anyDuplicated(picked$authority))   # one example per authority

# alternatives per authority (other approved, suitable candidates), for reference
alts <- cands |>
  filter(approve == "yes", example_suitable == "yes", !candidate_id %in% PICKS$candidate_id) |>
  group_by(authority) |> summarise(other_suitable = paste(candidate_id, collapse = "; "), .groups = "drop")

# authorities with suitable candidates but none clean enough to pick: say why (scope or name doubts)
NO_PICK <- tribble(
  ~candidate_id, ~reason_not_picked,
  "WEB-CRC-01", "name not in the source (the name column holds the source wording 'area protegida en el municipio de Piamonte')",
  "WEB-CARDER-01", "Consejo Comunitario de Santa Cecilia takes part: possible collective territory (Part I)",
  "WEB-CDA-01", "overlap with resguardos not checked (Part K)",
  "WEB-CDA-03", "overlap with resguardos or PNN La Macarena not checked (Part M)"
)
nop <- NO_PICK |> left_join(cands, by = "candidate_id")
stopifnot(all(nop$approve == "yes"), all(nop$example_suitable == "yes"))
nop <- nop |> group_by(authority) |>
  summarise(candidate_id = paste(candidate_id, collapse = "; "), area_name = paste(area_name, collapse = " | "),
            reason_not_picked = paste(reason_not_picked, collapse = " | "), .groups = "drop") |>
  filter(!authority %in% picked$authority)

out <- bind_rows(
  picked |> transmute(authority, pick = "yes", candidate_id, area_name, status_guess, evidence_tier, phase_stated,
                      earliest_evidence_date, latest_evidence_date, evidence_passage, source_url, source_type, source_date,
                      saved_file, why_chosen = why, caveat),
  nop |> transmute(authority, pick = "no clean example", candidate_id, area_name, caveat = reason_not_picked)
) |>
  left_join(alts, by = "authority") |>
  # never-declared / stalled first, then by authority
  arrange(pick == "no clean example",
          match(status_guess, c("detenido o archivado", "posiblemente estancado", "en proceso", "desconocido")), authority)

write_excel_csv(out, "data/intermediate/stage4f_example_candidates.csv", na = "")

cat("Authorities with an example:", sum(out$pick == "yes"), "| with suitable candidates but none clean:", sum(out$pick != "yes"), "\n")
print(as_tibble(out |> select(authority, pick, candidate_id, area_name, status_guess)), n = Inf, width = 220)

# 18e_stage4g_match.R ----------------------------------------------------------------------
# Stage 4G, step 4. Check every zona de protección polygon (data/intermediate/stage4g_polygons.csv /
# stage4g_polygon_master.csv) against
#   (a) the FULL RUNAP shapefile (all conditions and categories), and
#   (b) every row of data/intermediate/prefilled_before_stage5.xlsx (incl. HUM, WEB and PNN rows).
#
# * Polygons that are in a current MADS layer: SPATIAL overlap with RUNAP (share of the zone's area that lies inside each
#   RUNAP area, and share of the RUNAP area covered by the zone). The zone geometry is used ONLY for this internal check;
#   it is never written to a request file and never described as a boundary.
# * Every polygon (also those of the layers): authority + fuzzy name matching, as in 17c (same normalisation, same score,
#   MATCH_MIN 0.85, +0.05 for the same authority), against RUNAP and against the workbook rows.
# * A spatial overlap with a RUNAP area is also carried over to the workbook row that holds that RUNAP area by name.
#
# Output: data/intermediate/stage4g_matches.csv (one row per polygon x target).
# Run from the project root:  Rscript scripts/18e_stage4g_match.R

source("scripts/helpers.R")
library(sf)
library(openxlsx2)
library(stringdist)
sf_use_s2(FALSE)

MATCH_MIN <- 0.85
SHARE_KEEP <- 0.01          # spatial overlaps below 1 % of the zone are not listed
CRS_M <- 9377               # MAGNA-SIRGAS / Origen-Nacional (metres)
dir_g <- file.path(dir_raw, "stage4g")

# ---- Name normalisation and score: copied from 17c ------------------------------------------------------------
src17 <- readLines("scripts/17c_stage4f_check_candidates.R", encoding = "UTF-8")
i0 <- grep("^drop_words <- ", src17); i1 <- grep("^best_match <- ", src17) - 1
eval(parse(text = src17[i0:i1], encoding = "UTF-8"))

# ---- Authorities ----------------------------------------------------------------------------------------------
acr <- read_csv("data/manual/stage4f_authority_acronyms.csv", show_col_types = FALSE, col_types = cols(.default = col_character()))
akey <- \(x) x |> stringi::stri_trans_general("Latin-ASCII") |> str_to_lower() |> str_replace_all("[^a-z0-9]", "")
acr_full <- \(a) { out <- rep(NA_character_, length(a)); for (i in seq_along(a)) if (!is.na(a[i]) && nzchar(a[i])) {
  k <- akey(a[i]); j <- which(akey(acr$acronym) == k | map_lgl(acr$alt_names, \(z) k %in% akey(str_split(z, "[;|]")[[1]])) | akey(acr$authority) == k)
  if (length(j)) out[i] <- acr$authority[j[1]] }; out }

# ---- Polygons ---------------------------------------------------------------------------------------------------
pol <- read_csv(file.path(dir_int, "stage4g_polygons.csv"), show_col_types = FALSE, col_types = cols(.default = col_character()))
mas <- read_csv(file.path(dir_int, "stage4g_polygon_master.csv"), show_col_types = FALSE, col_types = cols(.default = col_character())) |>
  mutate(authority_full = if_else(str_starts(poly_key, "N-"), "Parques Nacionales Naturales de Colombia", acr_full(canonical_authority)))
# reserves of the layer 'Reservas Temporales' carry their authority in the layer (as written)
lay_auth <- pol |> filter(doc_id %in% c("layer_reservas")) |> group_by(poly_key) |> summarise(a = first(na.omit(authority_as_written)), .groups = "drop")
mas <- mas |> left_join(lay_auth, by = "poly_key") |> mutate(authority_full = coalesce(authority_full, acr_full(a), a))
# Polygon 43 (Laguna Carimagua): the act's list is cut after "... Manejo Especial de La Macarena -", so the acronym was not read
mas <- mas |> mutate(authority_full = if_else(is.na(authority_full) & poly_key == "R-43", acr_full("CORMACARENA"), authority_full))
names_by_poly <- pol |> filter(!is.na(name_as_written), nzchar(name_as_written), !str_detect(name_as_written, "^\\d$")) |>
  group_by(poly_key) |> summarise(all_names = list(unique(c(first(canonical_name), name_as_written))), .groups = "drop")
mas <- mas |> left_join(names_by_poly, by = "poly_key") |> mutate(all_names = map2(all_names, canonical_name, \(n, c) unique(na.omit(c(c, n)))))

# ---- Targets ---------------------------------------------------------------------------------------------------
runap_sf <- st_read(file.path(dir_raw, "runap", "runap.shp"), quiet = TRUE) |>
  transmute(id = as.character(ap_id), label = ap_nombre, authority = organizaci, name_norm = norm_name(ap_nombre),
            detail = paste(ap_categor, condicion, sep = " / "), condicion)
runap <- runap_sf |> st_drop_geometry() |> as_tibble()
wb <- wb_load(file.path(dir_int, "prefilled_before_stage5.xlsx"))
datos <- wb_to_df(wb, sheet = "Datos", start_row = 4, col_names = FALSE, skip_empty_rows = FALSE)
wb_rows <- tibble(id = as.character(seq_len(nrow(datos)) + 3L), label = datos$B, authority = datos$C,
                  departments = datos$D, municipalities = datos$E, category = datos$F, process_type = datos$G) |>
  filter(!is.na(label)) |> mutate(name_norm = norm_name(label), detail = "fila del libro")
cat("RUNAP areas:", nrow(runap), "| workbook rows:", nrow(wb_rows), "\n")

# ---- (1) name + authority ---------------------------------------------------------------------------------------
name_matches <- function(ref, ref_type, top_n = 3) {
  map_dfr(seq_len(nrow(mas)), \(i) {
    nn <- unique(norm_name(mas$all_names[[i]])); nn <- nn[nzchar(nn)]
    if (!length(nn)) return(tibble())
    S <- sapply(nn, \(n) name_score(n, ref$name_norm)); S <- matrix(S, nrow = nrow(ref))
    s <- apply(S, 1, max)
    same <- !is.na(ref$authority) & !is.na(mas$authority_full[i]) & ref$authority == mas$authority_full[i]
    adj <- s + 0.05 * same
    k <- order(-adj)[seq_len(top_n)]; k <- k[s[k] >= 0.5]
    if (!length(k)) return(tibble())
    tibble(poly_key = mas$poly_key[i], target_type = ref_type, target_id = ref$id[k], target_name = ref$label[k], target_authority = ref$authority[k],
           target_detail = ref$detail[k], method = "autoridad + nombre aproximado", name_score = round(s[k], 3), same_authority = same[k])
  })
}
m_name <- bind_rows(name_matches(runap, "RUNAP"), name_matches(wb_rows, "libro")) |>
  mutate(is_match = name_score >= MATCH_MIN & (same_authority | name_score >= 0.97))

# ---- (2) spatial overlap with RUNAP, for the polygons in a current MADS layer ----------------------------------------
read_layer <- \(f, id) st_read(file.path(dir_g, "layers", f), quiet = TRUE) |> st_transform(CRS_M) |> st_make_valid() |> mutate(layer_id = id, area_ha_layer = area_ha)
lay_sf <- bind_rows(read_layer("zonas_proteccion_otl.geojson", "layer_otl") |> transmute(layer_id, area_ha_layer, feature_label = etiqueta),
                    read_layer("reservas_temporales.geojson", "layer_reservas") |> transmute(layer_id, area_ha_layer, feature_label = nombre))
# link features to poly_key through the layer rows of stage4g_polygons.csv (same layer, same area in the layer note)
lrows <- pol |> filter(doc_id %in% c("layer_otl", "layer_reservas")) |>
  mutate(area_ha_layer = as.numeric(str_match(note, "área en la capa: (\\d+) ha")[, 2]), key = paste(doc_id, area_ha_layer, name_as_written))
lay_sf <- lay_sf |> mutate(lab_name = str_replace(feature_label, regex("^Pol[ií]gono\\s+\\d{1,2}[ab]?\\.?\\s+", ignore_case = TRUE), ""),
                           key = paste(layer_id, round(area_ha_layer), lab_name))
lay_sf$poly_key <- lrows$poly_key[match(lay_sf$key, lrows$key)]
if (anyNA(lay_sf$poly_key)) { cat("Layer features without link (by label):\n"); print(st_drop_geometry(lay_sf)[is.na(lay_sf$poly_key), c("layer_id", "feature_label", "area_ha_layer")]) }

runap_m <- st_transform(runap_sf, CRS_M) |> st_make_valid()
lay_simpl <- lay_sf |> st_simplify(dTolerance = 25, preserveTopology = TRUE)
runap_simpl <- runap_m |> st_simplify(dTolerance = 25, preserveTopology = TRUE)
runap_area <- as.numeric(st_area(runap_simpl))
cat("Spatial overlay of", nrow(lay_simpl), "layer features with RUNAP ...\n")
cache_f <- file.path(dir_int, "_stage4g_spatial_cache.rds")     # the overlay takes minutes; reused while layers and RUNAP are unchanged
cache_ok <- file.exists(cache_f) && file.mtime(cache_f) > max(file.mtime(file.path(dir_g, "layers", c("zonas_proteccion_otl.geojson", "reservas_temporales.geojson"))),
                                                               file.mtime(file.path(dir_raw, "runap", "runap.shp")))
m_sp <- if (cache_ok) readRDS(cache_f) else map_dfr(seq_len(nrow(lay_simpl)), \(i) {
  z <- lay_simpl[i, ]; za <- as.numeric(st_area(z))
  cand <- which(lengths(st_intersects(runap_simpl, z)) > 0)
  if (!length(cand)) return(tibble(poly_key = z$poly_key, layer_id = z$layer_id, feature_label = z$feature_label, target_type = "RUNAP", target_id = NA_character_,
                                   target_name = "(sin traslape con RUNAP)", share_of_zone = 0, share_of_target = NA_real_))
  inter <- suppressWarnings(st_intersection(st_geometry(z), st_geometry(runap_simpl[cand, ])))
  ia <- as.numeric(st_area(inter))
  tibble(poly_key = z$poly_key, layer_id = z$layer_id, feature_label = z$feature_label, target_type = "RUNAP", target_id = runap_simpl$id[cand],
         target_name = runap_simpl$label[cand], target_detail = runap_simpl$detail[cand], share_of_zone = round(ia / za, 4), share_of_target = round(ia / runap_area[cand], 4)) |>
    filter(share_of_zone >= SHARE_KEEP) |> arrange(desc(share_of_zone))
})
if (!cache_ok) saveRDS(m_sp, cache_f)
m_sp <- m_sp |> mutate(target_authority = runap$authority[match(target_id, runap$id)], method = "traslape espacial (capa MADS)")
if (!"target_detail" %in% names(m_sp)) m_sp$target_detail <- NA_character_
m_sp <- m_sp |> mutate(target_detail = coalesce(target_detail, ""))
# a spatial overlap of at least 20 % of the zone with a RUNAP area counts as "overlaps a RUNAP area";
# the workbook row that holds that RUNAP area (by name) is listed as well
m_sp_wb <- m_sp |> filter(!is.na(target_id), share_of_zone >= 0.2) |>
  mutate(wb = map(target_name, \(n) { s <- name_score(norm_name(n), wb_rows$name_norm); k <- which.max(s); tibble(wb_id = wb_rows$id[k], wb_name = wb_rows$label[k], wb_auth = wb_rows$authority[k], s = round(s[k], 3)) })) |>
  unnest(wb) |> filter(s >= MATCH_MIN) |>
  transmute(poly_key, layer_id, feature_label, target_type = "libro", target_id = wb_id, target_name = wb_name, target_authority = wb_auth, target_detail = paste0("fila del libro con el área RUNAP ", target_name),
            method = "traslape espacial con un área RUNAP que está en el libro", share_of_zone, share_of_target = NA_real_, name_score = s)

# ---- Assemble -------------------------------------------------------------------------------------------------------
info <- mas |> transmute(poly_key, series, number = as.integer(number), canonical_name, authority_acronym = canonical_authority, authority_full,
                         first_date, last_document, last_date, last_phase_stated, n_documents, in_layer_otl, in_layer_reservas)
# False positives found by hand: data/intermediate/stage4g_match_overrides.csv (poly_key, target_type, target_id, reason)
ov_path <- file.path(dir_int, "stage4g_match_overrides.csv")
ov <- if (file.exists(ov_path)) read_csv(ov_path, show_col_types = FALSE, col_types = cols(.default = col_character())) else
  tibble(poly_key = character(), target_type = character(), target_id = character(), reason = character())
m_name <- m_name |> left_join(ov, by = c("poly_key", "target_type", "target_id")) |> mutate(is_match = if_else(!is.na(reason), FALSE, is_match))
# Matches indicated by hand (data/intermediate/stage4g_match_forced.csv): names that differ but the review (or the text) ties together
fo_path <- file.path(dir_int, "stage4g_match_forced.csv")
m_forced <- if (file.exists(fo_path)) read_csv(fo_path, show_col_types = FALSE, col_types = cols(.default = col_character())) |>
  mutate(ref_tab = map(target_type, \(t) if (t == "RUNAP") runap else wb_rows),
         hit = map2(target_id, ref_tab, \(i, r) r[match(i, r$id), c("label", "authority")])) |>
  mutate(target_name = map_chr(hit, "label"), target_authority = map_chr(hit, "authority")) |>
  transmute(poly_key, target_type, target_id, target_name, target_authority, target_detail = reason, method = "marcada a mano", is_match = TRUE) else tibble()
matches <- bind_rows(m_sp, m_sp_wb, m_name, m_forced) |>
  left_join(info, by = "poly_key") |>
  mutate(is_match = coalesce(is_match, FALSE),
         # spatial overlap >= 20 % with a RUNAP area (any condition) is reported; the review decides
         spatial_overlap = (method == "traslape espacial (capa MADS)" & !is.na(target_id) & share_of_zone >= 0.2) | (target_type == "libro" & str_starts(method, "traslape espacial")),
         flag = case_when(spatial_overlap ~ "traslape >= 20 % con un área RUNAP",
                          method == "marcada a mano" ~ "coincidencia marcada a mano",
                          !is.na(reason) ~ "coincidencia descartada a mano",
                          is_match & !coalesce(same_authority, FALSE) ~ "coincidencia de nombre en OTRA autoridad",
                          is_match ~ "coincidencia de nombre/autoridad", TRUE ~ "débil o sin coincidencia")) |>
  select(poly_key, series, number, canonical_name, authority_acronym, authority_full, in_layer_otl, in_layer_reservas, first_date, last_document, last_date, last_phase_stated,
         layer_id, feature_label, target_type, target_id, target_name, target_authority, target_detail, method, share_of_zone, share_of_target, name_score, same_authority, is_match, flag, override_reason = reason) |>
  arrange(series, number, poly_key, target_type, desc(coalesce(share_of_zone, 0)), desc(coalesce(name_score, 0)))
write_excel_csv(matches, file.path(dir_int, "stage4g_matches.csv"), na = "")

cat("\nRows in stage4g_matches.csv:", nrow(matches), "\n")
summ <- matches |> group_by(poly_key) |> summarise(sp = any(flag == "traslape >= 20 % con un área RUNAP"), nm_runap = any(is_match & target_type == "RUNAP"), nm_wb = any(target_type == "libro" & (is_match | method != "autoridad + nombre aproximado")), .groups = "drop")
cat("Polygons:", nrow(mas), "| with RUNAP spatial overlap >= 20 %:", sum(summ$sp), "| RUNAP name match:", sum(summ$nm_runap), "| workbook match:", sum(summ$nm_wb), "\n")

# Stage 4F, after Batch 3 review. Candidates the reviewer judged out of scope are moved from the candidate files to
# stage4f_rejected.csv, with the reason. Only rows whose approve and corrected_name are empty (rows we added) are removed.
#
# WEB-CORPOGUAJIRA-01 Bahía Honda - Hondita: decided out of scope by the reviewer (2026-12-22). The evidence is a
# Panorama Solutions page (HTTP 403, not saved) that calls it a regional marine protected area inside a Wayuu resguardo;
# the MADS 2025 draft itself does not say, but the viability concept is Invemar's and the consulta previa is pending.
# Marine > 50% and/or indigenous territory is outside the project scope.

library(tidyverse)
library(readr)

dir_int <- "data/intermediate"
review_path <- "data/manual/stage4f_candidates.csv"
drop_ids <- "WEB-CORPOGUAJIRA-01"

rd <- function(p) read_csv(p, show_col_types = FALSE, col_types = cols(.default = col_character()))

review <- rd(review_path)
chk <- review |> filter(candidate_id %in% drop_ids)
stopifnot("reviewer entries present: do not remove" = all(is.na(chk$approve) & is.na(chk$corrected_name)))
write_excel_csv(filter(review, !candidate_id %in% drop_ids), review_path, na = "")

found_path <- file.path(dir_int, "stage4f_candidates_found.csv")
write_excel_csv(filter(rd(found_path), !candidate_id %in% drop_ids), found_path, na = "")

rej_path <- file.path(dir_int, "stage4f_rejected.csv")
rej <- rd(rej_path)
new <- tibble(
  authority = "CORPOGUAJIRA",
  name = "Bahía Honda - Hondita (polígono 41, 36.594,53 ha; MADS 2025)",
  reason = paste("Fuera del alcance (decisión de la revisión, 22/12/2026): probable área marina regional dentro de resguardo indígena Wayuu",
                 "(según Panorama Solutions, página no guardada por HTTP 403; la fuente del MADS no lo dice). El concepto de viabilidad lo da Invemar",
                 "y falta la consulta previa. Si el polígono se comprueba terrestre y fuera de resguardo, se puede reabrir."),
  source_url = chk$source_url[1])
write_excel_csv(bind_rows(rej, filter(new, !name %in% rej$name)), rej_path, na = "")
cat("Removed", nrow(chk), "from the review file; rejected now", nrow(rd(rej_path)), "rows\n")

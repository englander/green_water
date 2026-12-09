# 00b_check_template.R ----------------------------------------------------------
# Compares the rebuilt template (data/intermediate/template_rebuilt.xlsx) with the
# original Colombia_PA_data_request_template.xlsx, which is only read, never written.
# Compared: sheet names/order/visibility, every cell value, column widths, row heights,
# merged cells, frozen panes, dropdown validations, and the resolved formatting of every
# cell (font, fill, border, number format, alignment).
#
# Run after 00_build_template.R:  Rscript scripts/00b_check_template.R

source("scripts/helpers.R")
library(openxlsx2)
library(xml2)

TEMPLATE <- "Colombia_PA_data_request_template.xlsx"
REBUILT  <- file.path(dir_int, "template_rebuilt.xlsx")

# Unzip an xlsx and return the parsed XML of its parts, with namespaces stripped
read_xlsx_xml <- function(path) {
  dir <- tempfile("xlsx_"); unzip(path, exdir = dir)
  rd <- function(rel) read_xml(file.path(dir, rel)) |> xml_ns_strip()

  wbx  <- rd("xl/workbook.xml")
  rels <- rd("xl/_rels/workbook.xml.rels")
  rel_map <- set_names(xml_attr(xml_find_all(rels, "//Relationship"), "Target"),
                       xml_attr(xml_find_all(rels, "//Relationship"), "Id"))
  sheets <- xml_find_all(wbx, "//sheets/sheet")
  list(
    sheets = tibble(
      name  = xml_attr(sheets, "name"),
      state = coalesce(xml_attr(sheets, "state"), "visible"),
      path  = unname(rel_map[xml_attr(sheets, "id")])   # r:id attribute, namespace stripped
    ),
    dir = dir,
    styles = rd("xl/styles.xml"),
    rd = rd
  )
}

# Canonical text for the formatting of every cell xf (index in cellXfs)
resolve_xfs <- function(styles) {
  fonts   <- xml_find_all(styles, "//fonts/font")
  fills   <- xml_find_all(styles, "//fills/fill")
  borders <- xml_find_all(styles, "//borders/border")
  xfs     <- xml_find_all(styles, "//cellXfs/xf")
  numfmts <- xml_find_all(styles, "//numFmts/numFmt")
  fmt_code <- set_names(xml_attr(numfmts, "formatCode"), xml_attr(numfmts, "numFmtId"))

  color_of <- function(node) {                       # rgb or theme; black/absent = "auto"
    if (length(node) == 0 || inherits(node, "xml_missing")) return("auto")
    rgb <- xml_attr(node, "rgb"); theme <- xml_attr(node, "theme")
    if (!is.na(rgb)) return(if (rgb %in% c("FF000000", "00000000")) "auto" else rgb)
    if (!is.na(theme)) return(if (theme == "1") "auto" else paste0("theme", theme))
    "auto"
  }
  flag <- function(f, tag) as.character(length(xml_find_all(f, tag)) > 0)

  font_txt <- map_chr(fonts, \(f) paste(
    xml_attr(xml_find_first(f, "name"), "val"), xml_attr(xml_find_first(f, "sz"), "val"),
    "b", flag(f, "b"), "i", flag(f, "i"), color_of(xml_find_first(f, "color"))))
  fill_txt <- map_chr(fills, \(f) {
    pf <- xml_find_first(f, "patternFill")
    type <- xml_attr(pf, "patternType")
    if (type %in% c("none", "gray125")) "none" else paste(type, color_of(xml_find_first(pf, "fgColor")))
  })
  border_txt <- map_chr(borders, \(b) paste(map_chr(c("left", "right", "top", "bottom"), \(side) {
    s <- xml_find_first(b, side); st <- xml_attr(s, "style")
    if (is.na(st)) "-" else paste(st, color_of(xml_find_first(s, "color")))
  }), collapse = "|"))

  map_chr(seq_along(xfs), \(i) {
    x <- xfs[[i]]
    id <- xml_attr(x, "numFmtId")
    fmt <- if (id %in% names(fmt_code)) fmt_code[[id]] else id
    al <- xml_find_first(x, "alignment")
    wrap <- xml_attr(al, "wrapText")
    paste(
      "fmt:", fmt,
      "| font:", font_txt[as.integer(xml_attr(x, "fontId")) + 1],
      "| fill:", fill_txt[as.integer(xml_attr(x, "fillId")) + 1],
      "| border:", border_txt[as.integer(xml_attr(x, "borderId")) + 1],
      "| align:", coalesce(xml_attr(al, "horizontal"), "-"), coalesce(xml_attr(al, "vertical"), "-"),
      as.character(!is.na(wrap) && wrap %in% c("1", "true"))
    )
  })
}

# Everything we compare for one sheet
inspect_sheet <- function(x, i, xf_txt) {
  sh <- x$rd(file.path("xl", x$sheets$path[i]))

  cols <- xml_find_all(sh, "//cols/col")
  widths <- if (length(cols)) {
    pmap(list(xml_attr(cols, "min"), xml_attr(cols, "max"), xml_attr(cols, "width")),
         \(a, b, w) tibble(col = seq(as.integer(a), as.integer(b)), width = as.numeric(w))) |> list_rbind()
  } else tibble(col = integer(), width = numeric())

  rows <- xml_find_all(sh, "//sheetData/row")
  heights <- tibble(row = as.integer(xml_attr(rows, "r")), ht = as.numeric(xml_attr(rows, "ht"))) |>
    filter(!is.na(ht))

  cells <- xml_find_all(sh, "//sheetData/row/c")
  styles <- tibble(ref = xml_attr(cells, "r"), s = as.integer(coalesce(xml_attr(cells, "s"), "0"))) |>
    mutate(style = xf_txt[s + 1])

  pane <- xml_find_first(sh, "//sheetView/pane")
  pane_txt <- if (inherits(pane, "xml_missing")) "none" else
    paste(xml_attr(pane, "xSplit"), xml_attr(pane, "ySplit"), xml_attr(pane, "topLeftCell"), xml_attr(pane, "state"))

  # Dropdowns: standard <dataValidation> and the x14 variant Excel writes for cross-sheet lists
  dv <- xml_find_all(sh, "//*[local-name()='dataValidation']")
  validations <- tibble(
    sqref = map_chr(dv, \(d) coalesce(xml_attr(d, "sqref"),
                                      xml_text(xml_find_first(d, "*[local-name()='sqref']")))),
    type = xml_attr(dv, "type"),
    formula = map_chr(dv, \(d) xml_text(xml_find_first(d, "*[local-name()='formula1']"))) |> str_remove("^="),
    title = xml_attr(dv, "errorTitle"), error = xml_attr(dv, "error"),
    allow_blank = xml_attr(dv, "allowBlank"), show_error = xml_attr(dv, "showErrorMessage")
  ) |> arrange(sqref)

  list(widths = widths, heights = heights, styles = styles, pane = pane_txt,
       merges = sort(xml_attr(xml_find_all(sh, "//mergeCells/mergeCell"), "ref")),
       validations = validations)
}

# ---- Compare --------------------------------------------------------------------
a <- read_xlsx_xml(TEMPLATE)
b <- read_xlsx_xml(REBUILT)
xa <- resolve_xfs(a$styles); xb <- resolve_xfs(b$styles)

problems <- character()
note <- function(...) problems <<- c(problems, paste0(...))

if (!identical(a$sheets$name, b$sheets$name)) note("Sheet names/order differ: ", toString(b$sheets$name))
if (!identical(a$sheets$state, b$sheets$state)) note("Sheet visibility differs: ", toString(b$sheets$state))

wa <- wb_load(TEMPLATE); wbb <- wb_load(REBUILT)
for (i in seq_len(nrow(a$sheets))) {
  nm <- a$sheets$name[i]
  ia <- inspect_sheet(a, i, xa); ib <- inspect_sheet(b, match(nm, b$sheets$name), xb)

  # Values
  va <- wb_to_df(wa, nm, col_names = FALSE, skip_empty_rows = FALSE, skip_empty_cols = FALSE)
  vb <- wb_to_df(wbb, nm, col_names = FALSE, skip_empty_rows = FALSE, skip_empty_cols = FALSE)
  if (!identical(dim(va), dim(vb))) note(nm, ": value grid size ", toString(dim(va)), " vs ", toString(dim(vb)))
  else {
    diff <- which(map2_lgl(as.list(va) |> unlist(use.names = FALSE), as.list(vb) |> unlist(use.names = FALSE),
                           \(p, q) !identical(as.character(p), as.character(q))))
    if (length(diff)) note(nm, ": ", length(diff), " cell value(s) differ, e.g. grid position ", diff[1])
    if (!identical(unname(map_chr(va, \(z) class(z)[1])), unname(map_chr(vb, \(z) class(z)[1]))))
      note(nm, ": column value types differ")
  }

  # Layout
  wd <- full_join(ia$widths, ib$widths, by = "col", suffix = c("_a", "_b")) |>
    filter(is.na(width_a) != is.na(width_b) | abs(width_a - width_b) > 0.01)
  if (nrow(wd)) note(nm, ": column widths differ in cols ", toString(wd$col))
  ht <- full_join(ia$heights, ib$heights, by = "row", suffix = c("_a", "_b")) |>
    filter(is.na(ht_a) != is.na(ht_b) | abs(ht_a - ht_b) > 0.01)
  if (nrow(ht)) note(nm, ": row heights differ in rows ", toString(ht$row))
  if (!identical(ia$merges, ib$merges)) note(nm, ": merged cells differ: ", toString(ib$merges))
  if (!identical(ia$pane, ib$pane)) note(nm, ": frozen pane differs: '", ia$pane, "' vs '", ib$pane, "'")

  # Formatting of each cell (a cell missing from one file counts as the default format)
  default <- xa[1]
  st <- full_join(ia$styles, ib$styles, by = "ref", suffix = c("_a", "_b")) |>
    mutate(style_a = coalesce(style_a, default), style_b = coalesce(style_b, default)) |>
    filter(style_a != style_b)
  if (nrow(st)) note(nm, ": ", nrow(st), " cell(s) with different formatting, e.g. ", st$ref[1],
                     "\n    template: ", st$style_a[1], "\n    rebuilt:  ", st$style_b[1])

  # Dropdowns
  if (!isTRUE(all.equal(ia$validations, ib$validations, check.attributes = FALSE))) {
    note(nm, ": data validations differ")
    print(ia$validations); print(ib$validations)
  }
}

if (length(problems)) {
  cat("DIFFERENCES FOUND:\n"); walk(problems, \(p) cat(" -", p, "\n"))
} else {
  cat("OK: rebuilt template matches the original in sheets, values, widths, heights, merges,\n",
      "    frozen panes, dropdown validations and cell formatting.\n")
}

# ---- Dropdowns: resolve each validation to the cells it points at ---------------------
# (Excel itself could not be driven from here, so we read the workbook back and check that
# every dropdown range in "Datos" resolves to a non-empty list on the hidden "Listas" sheet.)
dv <- inspect_sheet(b, match("Datos", b$sheets$name), xb)$validations
dropdowns <- dv |>
  mutate(
    range = str_remove(formula, "^Listas!") |> str_remove_all("\\$"),
    items = map(range, \(r) wb_to_df(wbb, "Listas", dims = r, col_names = FALSE, skip_empty_rows = FALSE)[[1]] |>
                  as.character()),
    n_items = lengths(items),
    complete = map_lgl(items, \(x) length(x) > 0 && !anyNA(x) && all(x != "")),
    list_cells = paste0(str_extract(sqref, "^[A-Z]+"), " (", sqref, ")")
  )
cat("\nDropdowns in Datos (column -> Listas range -> items):\n")
dropdowns |>
  transmute(column = list_cells, type, range, n_items, first_items = map_chr(items, \(x) toString(head(x, 3)))) |>
  print(width = Inf)
if (all(dropdowns$complete) && all(dropdowns$type == "list") && nrow(dropdowns) == 8) {
  cat("OK: all 8 dropdowns are list validations that resolve to complete lists.\n")
} else {
  cat("PROBLEM: a dropdown is missing or points at an incomplete list.\n")
}

# Write a data frame, or a named list of data frames (one sheet each), to a
# minimal .xlsx file with a header row, so tests can upload Excel files
# without an Excel writer package
write_test_xlsx <- function(df, path) {
  esc <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    gsub(">", "&gt;", x, fixed = TRUE)
  }
  col_ref <- function(j) {
    out <- ""
    while (j > 0) {
      r <- (j - 1) %% 26
      out <- paste0(LETTERS[r + 1], out)
      j <- (j - 1) %/% 26
    }
    out
  }
  cell <- function(value, i, j) {
    ref <- paste0(col_ref(j), i)
    if (is.na(value)) return("")
    if (is.numeric(value)) return(sprintf('<c r="%s"><v>%s</v></c>', ref, format(value, digits = 15)))
    sprintf('<c r="%s" t="inlineStr"><is><t>%s</t></is></c>', ref, esc(as.character(value)))
  }
  sheet_xml <- function(df) {
    rows <- c(
      paste0('<row r="1">', paste(vapply(seq_along(df), function(j) cell(names(df)[j], 1, j), ""), collapse = ""), "</row>"),
      vapply(seq_len(nrow(df)), function(i) {
        paste0('<row r="', i + 1, '">', paste(vapply(seq_along(df), function(j) cell(df[[j]][i], i + 1, j), ""), collapse = ""), "</row>")
      }, "")
    )
    sprintf('<?xml version="1.0" encoding="UTF-8"?><worksheet xmlns="%s/spreadsheetml/2006/main"><sheetData>%s</sheetData></worksheet>', ns, paste(rows, collapse = ""))
  }
  sheets <- if (is.data.frame(df)) list(Sheet1 = df) else df
  n <- length(sheets)
  dir <- tempfile("xlsx")
  dir.create(file.path(dir, "_rels"), recursive = TRUE)
  dir.create(file.path(dir, "xl", "_rels"), recursive = TRUE)
  dir.create(file.path(dir, "xl", "worksheets"))
  ns <- "http://schemas.openxmlformats.org"
  overrides <- paste(sprintf('<Override PartName="/xl/worksheets/sheet%d.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/>', seq_len(n)), collapse = "")
  writeLines(sprintf('<?xml version="1.0" encoding="UTF-8"?><Types xmlns="%s/package/2006/content-types"><Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/><Default Extension="xml" ContentType="application/xml"/><Override PartName="/xl/workbook.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml"/>%s</Types>', ns, overrides), file.path(dir, "[Content_Types].xml"))
  writeLines(sprintf('<?xml version="1.0" encoding="UTF-8"?><Relationships xmlns="%s/package/2006/relationships"><Relationship Id="rId1" Type="%s/officeDocument/2006/relationships/officeDocument" Target="xl/workbook.xml"/></Relationships>', ns, ns), file.path(dir, "_rels", ".rels"))
  sheet_tags <- paste(sprintf('<sheet name="%s" sheetId="%d" r:id="rId%d"/>', esc(names(sheets)), seq_len(n), seq_len(n)), collapse = "")
  writeLines(sprintf('<?xml version="1.0" encoding="UTF-8"?><workbook xmlns="%s/spreadsheetml/2006/main" xmlns:r="%s/officeDocument/2006/relationships"><sheets>%s</sheets></workbook>', ns, ns, sheet_tags), file.path(dir, "xl", "workbook.xml"))
  rels <- paste(sprintf('<Relationship Id="rId%d" Type="%s/officeDocument/2006/relationships/worksheet" Target="worksheets/sheet%d.xml"/>', seq_len(n), ns, seq_len(n)), collapse = "")
  writeLines(sprintf('<?xml version="1.0" encoding="UTF-8"?><Relationships xmlns="%s/package/2006/relationships">%s</Relationships>', ns, rels), file.path(dir, "xl", "_rels", "workbook.xml.rels"))
  for (k in seq_len(n)) {
    writeLines(sheet_xml(sheets[[k]]), file.path(dir, "xl", "worksheets", sprintf("sheet%d.xml", k)), useBytes = TRUE)
  }
  path <- normalizePath(path, mustWork = FALSE)
  zip::zip(path, files = c("[Content_Types].xml", "_rels", "xl"), root = dir, include_directories = FALSE)
  unlink(dir, recursive = TRUE)
  invisible(path)
}

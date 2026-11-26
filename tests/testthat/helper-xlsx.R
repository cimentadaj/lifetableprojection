# Write a data frame to a minimal .xlsx file (first sheet, header row), so
# tests can upload Excel files without an Excel writer package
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
  rows <- c(
    paste0('<row r="1">', paste(vapply(seq_along(df), function(j) cell(names(df)[j], 1, j), ""), collapse = ""), "</row>"),
    vapply(seq_len(nrow(df)), function(i) {
      paste0('<row r="', i + 1, '">', paste(vapply(seq_along(df), function(j) cell(df[[j]][i], i + 1, j), ""), collapse = ""), "</row>")
    }, "")
  )
  dir <- tempfile("xlsx")
  dir.create(file.path(dir, "_rels"), recursive = TRUE)
  dir.create(file.path(dir, "xl", "_rels"), recursive = TRUE)
  dir.create(file.path(dir, "xl", "worksheets"))
  ns <- "http://schemas.openxmlformats.org"
  writeLines(sprintf('<?xml version="1.0" encoding="UTF-8"?><Types xmlns="%s/package/2006/content-types"><Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/><Default Extension="xml" ContentType="application/xml"/><Override PartName="/xl/workbook.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml"/><Override PartName="/xl/worksheets/sheet1.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/></Types>', ns), file.path(dir, "[Content_Types].xml"))
  writeLines(sprintf('<?xml version="1.0" encoding="UTF-8"?><Relationships xmlns="%s/package/2006/relationships"><Relationship Id="rId1" Type="%s/officeDocument/2006/relationships/officeDocument" Target="xl/workbook.xml"/></Relationships>', ns, ns), file.path(dir, "_rels", ".rels"))
  writeLines(sprintf('<?xml version="1.0" encoding="UTF-8"?><workbook xmlns="%s/spreadsheetml/2006/main" xmlns:r="%s/officeDocument/2006/relationships"><sheets><sheet name="Sheet1" sheetId="1" r:id="rId1"/></sheets></workbook>', ns, ns), file.path(dir, "xl", "workbook.xml"))
  writeLines(sprintf('<?xml version="1.0" encoding="UTF-8"?><Relationships xmlns="%s/package/2006/relationships"><Relationship Id="rId1" Type="%s/officeDocument/2006/relationships/worksheet" Target="worksheets/sheet1.xml"/></Relationships>', ns, ns), file.path(dir, "xl", "_rels", "workbook.xml.rels"))
  writeLines(sprintf('<?xml version="1.0" encoding="UTF-8"?><worksheet xmlns="%s/spreadsheetml/2006/main"><sheetData>%s</sheetData></worksheet>', ns, paste(rows, collapse = "")), file.path(dir, "xl", "worksheets", "sheet1.xml"), useBytes = TRUE)
  path <- normalizePath(path, mustWork = FALSE)
  zip::zip(path, files = c("[Content_Types].xml", "_rels", "xl"), root = dir, include_directories = FALSE)
  unlink(dir, recursive = TRUE)
  invisible(path)
}

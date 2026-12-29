# Lightweight, presentation-ready HTML exhibits. No additional R packages.
html_escape <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- "—"
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x
}
fmt_num <- function(x, digits = 0L) {
  if (!length(x)) return(character())
  out <- formatC(x, format = "f", digits = digits, big.mark = ",")
  out[is.na(x)] <- "—"
  out
}
fmt_pct <- function(x, digits = 2L) {
  if (!length(x)) return(character())
  out <- paste0(fmt_num(100 * x, digits), "%")
  out[is.na(x)] <- "—"
  out
}
fmt_dollars <- function(x, digits = 0L) {
  if (!length(x)) return(character())
  out <- paste0("$", fmt_num(x, digits))
  out[is.na(x)] <- "—"
  out
}
html_table <- function(tab, empty = "No competitors in this category.") {
  if (nrow(tab) == 0L) return(paste0("<p class='empty'>", html_escape(empty), "</p>"))
  headings <- paste0("<th>", html_escape(names(tab)), "</th>", collapse = "")
  rows <- vapply(seq_len(nrow(tab)), function(i) {
    cells <- html_escape(unlist(tab[i, , drop = FALSE], use.names = FALSE))
    paste0("<tr>", paste0("<td>", cells, "</td>", collapse = ""), "</tr>")
  }, character(1))
  paste0("<div class='wrap'><table><thead><tr>", headings,
         "</tr></thead><tbody>", paste(rows, collapse = "\n"), "</tbody></table></div>")
}
section <- function(title, content) paste0("<section><h2>", html_escape(title), "</h2>", content, "</section>")
write_report <- function(path, title, subtitle, sections) {
  css <- "
    :root{font-family:Arial,Helvetica,sans-serif;color:#193449;background:#f7f9fa}
    body{max-width:1250px;margin:0 auto;padding:30px;background:#fff}
    h1{font-size:29px;margin:0 0 8px;letter-spacing:-.5px}
    h2{font-size:19px;border-bottom:2px solid #2a6d76;padding-bottom:6px;margin:0 0 10px}
    .sub{color:#506879;margin:0 0 24px;font-size:14px;line-height:1.55}
    section{margin:0 0 24px} p{line-height:1.5;font-size:13px;margin:8px 0 12px}
    .wrap{overflow-x:auto} table{border-collapse:collapse;width:100%;font-size:12px;font-variant-numeric:tabular-nums}
    th{background:#e3edf0;text-align:right;color:#254658;padding:8px 6px;font-weight:700;border-bottom:1px solid #b9ced5;overflow-wrap:anywhere}
    td{text-align:right;padding:7px 6px;border-bottom:1px solid #dde5e8;white-space:nowrap}
    th:first-child,td:first-child{text-align:left} tbody tr:nth-child(even){background:#f7fafb}
    .empty{padding:12px;background:#f3f6f7;color:#506879}
    @media print{@page{size:landscape;margin:13mm}body{padding:0;max-width:none;background:#fff}
    h1{font-size:24pt}h2{font-size:14pt}table{font-size:9pt}
    th,td{padding:4px 3px}thead{display:table-header-group}tr{break-inside:avoid}
    h2{break-after:avoid}.wrap{overflow:visible}section{break-inside:auto}}
  "
  html <- c("<!DOCTYPE html><html lang='en'><head><meta charset='utf-8'>",
            paste0("<title>", html_escape(title), "</title><style>", css, "</style></head><body>"),
            paste0("<h1>", html_escape(title), "</h1><p class='sub'>", html_escape(subtitle), "</p>"),
            sections, "</body></html>")
  writeLines(enc2utf8(html), path, useBytes = TRUE)
}

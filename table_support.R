table_style <- paste(
  ":root{color-scheme:light;font-family:system-ui,sans-serif;color:#172531}",
  "body{margin:2rem auto;padding:0 1rem;max-width:96rem}",
  "h1{line-height:1.15}a{color:#075078}.table-scroll{overflow:auto}",
  "table{border-collapse:collapse;width:100%;font-size:.85rem;margin-bottom:2rem}",
  "th,td{border-bottom:1px solid #d9e2e9;padding:.45rem .55rem;text-align:left;",
  "font-variant-numeric:tabular-nums;vertical-align:top;white-space:pre-wrap}",
  "thead th{background:#eaf2f7}tbody tr:nth-child(even){background:#f6f9fa}",
  ".wide{max-width:70rem}.withheld{color:#636c73;font-style:italic}"
)

escape_html <- function(text) {
  text <- gsub("&", "&amp;", text, fixed = TRUE)
  text <- gsub("<", "&lt;", text, fixed = TRUE)
  text <- gsub(">", "&gt;", text, fixed = TRUE)
  text <- gsub('"', "&quot;", text, fixed = TRUE)
  gsub("'", "&#x27;", text, fixed = TRUE)
}

write_html <- function(file, title, body) {
  lines <- c(
    '<!doctype html>',
    '<html lang="en"><head><meta charset="utf-8">',
    '<meta name="viewport" content="width=device-width,initial-scale=1">',
    paste0("<title>", escape_html(title), "</title><style>", table_style, "</style></head>"),
    "<body>", body, "</body></html>"
  )
  writeLines(enc2utf8(lines), file, useBytes = TRUE)
}

cell_coordinate <- function(address) {
  stopifnot(grepl("^[A-Z]+[1-9][0-9]*$", address))
  letters <- strsplit(sub("[0-9]+$", "", address), "", fixed = TRUE)[[1L]]
  column <- sum(match(letters, LETTERS) * 26 ^ rev(seq_along(letters) - 1L))
  c(as.integer(sub("^[A-Z]+", "", address)), as.integer(column))
}

read_publication_table <- function(file) {
  as.matrix(utils::read.csv(file, header = FALSE, colClasses = "character",
                           na.strings = NULL, blank.lines.skip = FALSE,
                           check.names = FALSE, fill = FALSE, fileEncoding = "UTF-8"))
}

table_markup <- function(cells, heading_rows, merges) {
  height <- nrow(cells)
  width <- ncol(cells)
  stopifnot(height > 0L, width > 0L, heading_rows > 0L, heading_rows < height)
  row_span <- col_span <- matrix(1L, height, width)
  covered <- matrix(FALSE, height, width)

  for (range in strsplit(merges, ";", fixed = TRUE)[[1L]]) {
    if (!nzchar(range)) next
    endpoints <- strsplit(range, ":", fixed = TRUE)[[1L]]
    first <- cell_coordinate(endpoints[1L])
    last <- cell_coordinate(endpoints[2L])
    stopifnot(all(first <= last), all(last <= c(height, width)))
    rows <- seq.int(first[1L], last[1L])
    columns <- seq.int(first[2L], last[2L])
    stopifnot(!any(as.vector(cells[rows, columns, drop = FALSE])[-1L] != ""))
    row_span[first[1L], first[2L]] <- length(rows)
    col_span[first[1L], first[2L]] <- length(columns)
    covered[rows, columns] <- TRUE
    covered[first[1L], first[2L]] <- FALSE
  }

  rows <- vapply(seq_len(height), function(i) {
    columns <- which(!covered[i, ])
    if (!length(columns)) return("<tr></tr>")
    values <- cells[i, columns]
    row_sizes <- row_span[i, columns]
    col_sizes <- col_span[i, columns]
    tag <- if (i <= heading_rows) "th" else "td"
    attributes <- paste0(
      ifelse(row_sizes > 1L, paste0(' rowspan="', row_sizes, '"'), ""),
      ifelse(col_sizes > 1L, paste0(' colspan="', col_sizes, '"'), ""),
      ifelse(i == heading_rows & col_sizes == 1L, ' scope="col"', ""),
      ifelse(values == "[withheld]", ' class="withheld"',
             ifelse(col_sizes > 1L, ' class="wide"', ""))
    )
    contents <- paste0("<", tag, attributes, ">", escape_html(values), "</", tag, ">", collapse = "")
    paste0("<tr>", contents, "</tr>")
  }, character(1L))

  c('<div class="table-scroll"><table><thead>',
    rows[seq_len(heading_rows)], "</thead><tbody>",
    rows[seq.int(heading_rows + 1L, height)], "</tbody></table></div>")
}

render_tables <- function(output, sections) {
  number <- ifelse(sections$group == "Table 1", "0", sub("^.* S", "", sections$group))
  sections <- sections[order(as.integer(number), sections$order), , drop = FALSE]
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  groups <- unique(sections$group)
  files <- paste0(gsub(" ", "_", tolower(groups), fixed = TRUE), ".html")

  for (i in seq_along(groups)) {
    name <- groups[i]
    sheets <- sections[sections$group == name, , drop = FALSE]
    matrices <- lapply(sheets$file, read_publication_table)
    body <- c('<p><a href="index.html">All tables</a></p>', paste0("<h1>", escape_html(name), "</h1>"))
    if (any(vapply(matrices, function(x) any(x == "[withheld]"), logical(1L)))) {
      body <- c(body, "<p><em>[withheld]</em> denotes disclosure-controlled cells.</p>")
    }
    for (j in seq_len(nrow(sheets))) {
      if (sheets$title[j] != name) {
        body <- c(body, paste0("<h2>", escape_html(sheets$title[j]), "</h2>"))
      }
      body <- c(body, table_markup(matrices[[j]], sheets$header_rows[j], sheets$merge_ranges[j]))
    }
    write_html(file.path(output, files[i]), name, body)
  }
  links <- paste0('<li><a href="', files, '">', escape_html(groups), "</a></li>")
  write_html(file.path(output, "index.html"), "Publication tables",
             c("<h1>Publication tables</h1><ul>", links, "</ul>"))
}

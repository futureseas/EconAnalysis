# Convert a Google Docs API JSON dump (documents.get, with comments) into a
# markdown mirror that can be versioned in git.
#
# Usage: Rscript gdoc_to_md.R <doc.json> <out.md>
#
# The Google Doc stays the master copy. This mirror is read-only: it records
# what the doc looked like at each sync so the history lives in git.
# Pending suggestions are shown inline as {++inserted++} / {--deleted--}
# (CriticMarkup); comments are listed at the end with their quoted text.

library(jsonlite)

args <- commandArgs(TRUE)
d <- fromJSON(args[1], simplifyVector = FALSE)
doc <- if (!is.null(d$content)) d$content else d
out <- args[2]

`%||%` <- function(a, b) if (is.null(a)) b else a

run_text <- function(el) {
  tr <- el$textRun
  if (!is.null(tr)) {
    txt <- gsub("\n$", "", tr$content)
    txt <- gsub("\v", "  \n", txt, fixed = TRUE)  # soft line break
    if (!nzchar(txt)) return("")
    st <- tr$textStyle %||% list()
    core <- trimws(txt)
    if (nzchar(core)) {
      lead <- sub("^(\\s*).*$", "\\1", txt); trail <- sub("^.*?(\\s*)$", "\\1", txt)
      if (isTRUE(st$bold)) core <- paste0("**", core, "**")
      if (isTRUE(st$italic)) core <- paste0("*", core, "*")
      if (identical(st$baselineOffset, "SUPERSCRIPT")) core <- paste0("^", core, "^")
      if (identical(st$baselineOffset, "SUBSCRIPT")) core <- paste0("~", core, "~")
      if (!is.null(st$link$url)) core <- paste0("[", core, "](", st$link$url, ")")
      txt <- paste0(lead, core, trail)
    }
    if (length(tr$suggestedInsertionIds)) txt <- paste0("{++", txt, "++}")
    if (length(tr$suggestedDeletionIds)) txt <- paste0("{--", txt, "--}")
    return(txt)
  }
  if (!is.null(el$inlineObjectElement)) return("![figure](inline-object)")
  if (!is.null(el$footnoteReference)) return(paste0("[^", el$footnoteReference$footnoteNumber, "]"))
  if (!is.null(el$equation)) return("$[equation]$")
  if (!is.null(el$pageBreak)) return("\n\n---\n")
  ""
}

para_md <- function(p, lists) {
  txt <- paste(vapply(p$elements, run_text, ""), collapse = "")
  sty <- p$paragraphStyle$namedStyleType %||% "NORMAL_TEXT"
  pre <- switch(sty,
    TITLE = "# ", SUBTITLE = "## ",
    HEADING_1 = "# ", HEADING_2 = "## ", HEADING_3 = "### ",
    HEADING_4 = "#### ", HEADING_5 = "##### ", HEADING_6 = "###### ", "")
  if (!is.null(p$bullet)) {
    lvl <- p$bullet$nestingLevel %||% 0
    lp <- lists[[p$bullet$listId]]$listProperties$nestingLevels[[lvl + 1]]
    num <- !is.null(lp$glyphType) && lp$glyphType != "GLYPH_TYPE_UNSPECIFIED"
    pre <- paste0(strrep("  ", lvl), if (num) "1. " else "- ")
  }
  if (!nzchar(trimws(txt))) return("")
  paste0(pre, txt)
}

cell_text <- function(cell, lists) {
  x <- vapply(cell$content, function(e) if (!is.null(e$paragraph)) para_md(e$paragraph, lists) else "", "")
  gsub("\\|", "\\\\|", paste(x[nzchar(x)], collapse = " <br> "))
}

table_md <- function(t, lists) {
  rows <- lapply(t$tableRows, function(r) vapply(r$tableCells, cell_text, "", lists = lists))
  nc <- max(lengths(rows))
  rows <- lapply(rows, function(r) c(r, rep("", nc - length(r))))
  lines <- vapply(rows, function(r) paste0("| ", paste(r, collapse = " | "), " |"), "")
  c(lines[1], paste0("|", strrep(" --- |", nc)), lines[-1])
}

body_md <- function(content, lists) {
  outl <- character()
  prev_list <- FALSE
  for (e in content) {
    if (!is.null(e$paragraph)) {
      s <- para_md(e$paragraph, lists)
      if (!nzchar(s)) next
      is_list <- !is.null(e$paragraph$bullet)
      if (is_list && prev_list) outl[length(outl)] <- paste0(outl[length(outl)], "\n", s)
      else outl <- c(outl, s)
      prev_list <- is_list
    } else if (!is.null(e$table)) {
      outl <- c(outl, paste(table_md(e$table, lists), collapse = "\n")); prev_list <- FALSE
    }
  }
  outl
}

res <- c(paste0("<!-- Mirror of Google Doc \"", doc$title, "\" (", doc$documentId, ")."),
         paste0("     Revision: ", doc$revisionId),
         "     Do not edit here: edit the Google Doc and re-sync. -->", "")

for (tab in doc$tabs) {
  dt <- tab$documentTab
  if (length(doc$tabs) > 1) res <- c(res, paste0("<!-- tab: ", tab$tabProperties$title, " -->"), "")
  res <- c(res, paste(body_md(dt$body$content, dt$lists), collapse = "\n\n"))
  fns <- dt$footnotes
  if (length(fns)) {
    res <- c(res, "")
    i <- 0
    for (fn in fns) {
      i <- i + 1
      res <- c(res, paste0("[^", i, "]: ", paste(body_md(fn$content, dt$lists), collapse = " ")))
    }
  }
}

cm <- doc$comments
if (length(cm)) {
  res <- c(res, "", "---", "", "## Comments in the Google Doc", "")
  for (k in cm) {
    hp <- k$headPost
    who <- hp$author$displayName %||% "?"
    res <- c(res, paste0("- **", who, "** [", k$status %||% "", "] on \"",
                         gsub("\n", " ", k$plainTextQuote %||% ""), "\": ", gsub("\n", " ", hp$content %||% "")))
    for (r in k$replies) {
      res <- c(res, paste0("  - **", r$author$displayName %||% "?", "**: ", gsub("\n", " ", r$content %||% "")))
    }
  }
}

writeLines(enc2utf8(res), con <- file(out, encoding = "UTF-8")); close(con)
cat("Wrote", out, "\n")

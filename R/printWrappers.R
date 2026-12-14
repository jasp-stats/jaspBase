# Printing the results of an analysis run by its R wrapper (jaspResults$toRObject(), see runWrappedAnalysis): the titles
# and contents as JASP shows them, without the attributes the objects carry for jaspBase (title, footnotes, the
# environment of the jaspObject, the results json). A title is a heading, one level deeper per container.

#' @export
print.jaspContainerWrapper <- function(x, ...) {
  .printJaspWrapper(x)
  invisible(x)
}

#' @export
print.jaspTableWrapper <- function(x, ...) {
  .printJaspWrapper(x)
  invisible(x)
}

#' @export
print.jaspHtmlWrapper <- function(x, ...) {
  .printJaspWrapper(x)
  invisible(x)
}

#' @export
print.jaspPlotWrapper <- function(x, ...) {
  .printJaspWrapper(x)
  invisible(x)
}

.printJaspWrapper <- function(x, depth = 1L, path = character()) {
  title <- attr(x, "title", exact = TRUE)
  if (is.null(title) || !nzchar(title))
    title <- if (length(path)) path[[length(path)]] # an untitled object is known by its name in its container

  if (!is.null(title) && nzchar(title))
    cat(strrep("#", depth), " ", .plainText(title), "\n", sep = "")

  if (inherits(x, "jaspContainerWrapper")) {
    .printWrappedAnalysisError(x)

    for (i in seq_along(x)) {
      cat("\n")
      .printJaspWrapper(x[[i]], depth + 1L, c(path, names(x)[i]))
    }

  } else if (inherits(x, "jaspTableWrapper"))
    .printJaspTable(x)
  else if (inherits(x, "jaspHtmlWrapper"))
    cat(.plainText(x$rawtext), "\n", sep = "")
  else if (inherits(x, "jaspPlotWrapper"))
    .printJaspPlot(x, path)
  else
    print(unclass(x))
}

# The error of the analysis, from the results json that only the results of runWrappedAnalysis have.
.printWrappedAnalysisError <- function(x) {
  json <- attr(x, "json", exact = TRUE)
  if (is.null(json))
    return(invisible())

  results <- tryCatch(jsonlite::fromJSON(json, simplifyVector = FALSE)$results, error = function(e) NULL)

  if (isTRUE(results$error))
    cat("Error: ", .plainText(results$errorMessage), "\n", sep = "")
}

.printJaspTable <- function(x) {
  # A mixed column (cells with their own type and format) is shown with its values
  columns <- lapply(x, function(column) if (inherits(column, "mixed")) .mixedColumnValues(column) else column)
  table   <- as.data.frame(columns, check.names = FALSE, stringsAsFactors = FALSE)

  if (nrow(table) == 0L)
    cat("(no rows)\n")
  else
    print(table, row.names = FALSE) # the row names are keys of the analysis, JASP does not show them

  for (footnote in attr(x, "footnotes", exact = TRUE)) {
    symbol <- .plainText(footnote$symbol)
    cat(if (nzchar(symbol)) symbol else "Note.", " ", .plainText(footnote$text), "\n", sep = "")
  }
}

.mixedColumnValues <- function(column) {
  values <- lapply(unclass(column), function(cell) if (is.null(cell$value)) NA else cell$value)

  if (all(vapply(values, function(value) length(value) == 1L && (is.numeric(value) || is.na(value)), logical(1L))))
    return(unlist(values))

  vapply(values, function(value) paste(format(value), collapse = " "), character(1L))
}

.printJaspPlot <- function(x, path) {
  if (is.null(x$plotObject)) {
    cat("(no plot)\n")
    return(invisible())
  }

  where <- if (length(path)) paste0("[[\"", path, "\"]]", collapse = "") else ""
  cat("<", class(x$plotObject)[1L], " plot: print(<results>", where, "$plotObject) draws it>\n", sep = "")
}

# Titles, notes and error messages are html
.plainText <- function(text) {
  if (is.null(text) || length(text) == 0L)
    return("")

  text <- gsub("<br\\s*/?>|</p>|</li>", "\n", text, ignore.case = TRUE)
  text <- gsub("<[^>]+>", "", text)
  text <- gsub("&nbsp;", " ", text, fixed = TRUE)
  text <- gsub("&lt;",   "<", text, fixed = TRUE)
  text <- gsub("&gt;",   ">", text, fixed = TRUE)
  text <- gsub("&amp;",  "&", text, fixed = TRUE)
  trimws(gsub("\n{3,}", "\n\n", text))
}

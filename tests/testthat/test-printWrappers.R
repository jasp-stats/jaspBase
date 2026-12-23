# What the R wrapper of an analysis gives prints its titles and contents as JASP shows them, not the attributes the
# objects carry for jaspBase.
wrappedResults <- function(name) {
  jaspResults <- jaspResultsR$new(loadJaspResults(name))

  table <- createJaspTable(title = "Descriptive <em>Statistics</em>")
  table$addColumnInfo(name = "Variable", title = "",        type = "string")
  table$addColumnInfo(name = "Valid",    title = "Valid",   type = "integer")
  table$addColumnInfo(name = "Minimum",  title = "Minimum", type = "mixed")
  table$addRows(list(Variable = "contNormal", Valid = 20L, Minimum = createMixedRow(value = -1.5, type = "number")))
  table$addFootnote("A general note.")
  jaspResults[["stats"]] <- table

  plots <- createJaspContainer(title = "Plots")
  jaspResults[["plots"]] <- plots
  plot <- createJaspPlot(title = "contNormal")
  plots[["contNormal"]] <- plot
  suppressWarnings(plot$plotObject <- ggplot2::ggplot(data.frame(x = 1:3, y = 1:3), ggplot2::aes(x, y)) + ggplot2::geom_point())

  jaspResults[["note"]] <- createJaspHtml(text = "First line<br>second line", title = "A note")

  .wrappedAnalysisResults(jaspResults)
}

test_that("the results of an R wrapper print their titles and contents, not their attributes", {
  local_mocked_bindings(jaspResultsCalledFromJasp = function() FALSE, .hasJaspSyntax = function() FALSE)

  results <- wrappedResults("printWrappedResults")
  attr(results, "title") <- "Descriptives"

  printed <- capture.output(returned <- withVisible(print(results)))

  expect_false(returned$visible)
  expect_identical(returned$value, results)

  expect_identical(printed[1], "# Descriptives")
  expect_true("## Descriptive Statistics" %in% printed)
  expect_true(any(grepl("^\\s*Variable\\s+Valid\\s+Minimum$", printed)))
  expect_true(any(grepl("^\\s*contNormal\\s+20\\s+-1.5$", printed)))
  expect_true("Note. A general note." %in% printed)
  expect_true("## Plots" %in% printed)
  expect_true("### contNormal" %in% printed)
  expect_true(any(grepl("plot: print(<results>[[\"plots\"]][[\"contNormal\"]]$plotObject) draws it>", printed, fixed = TRUE)))
  expect_true("## A note" %in% printed)
  expect_true(all(c("First line", "second line") %in% printed))

  expect_false(any(grepl("attr\\(|jaspObjectEnvironment|\\{\"", printed)))
})

test_that("an object of the results prints on its own", {
  local_mocked_bindings(jaspResultsCalledFromJasp = function() FALSE, .hasJaspSyntax = function() FALSE)

  results <- wrappedResults("printWrappedObject")

  printed <- capture.output(print(results$stats))
  expect_identical(printed[1], "# Descriptive Statistics")
  expect_true(any(grepl("contNormal", printed)))
  expect_false(any(grepl("attr\\(", printed)))

  expect_identical(capture.output(print(results$note)), c("# A note", "First line", "second line"))
})

test_that("the results of an R wrapper print the error of the analysis", {
  results <- structure(list(), class = c("jaspContainerWrapper", "jaspWrapper"), title = "T-Test",
                       json = '{"status":"validationError","results":{"error":true,"errorMessage":"Variance of <em>x</em> is zero."}}')

  expect_identical(capture.output(print(results)), c("# T-Test", "Error: Variance of x is zero."))
})

test_that("a table without rows says so", {
  table <- structure(data.frame(Variable = character(0)), class = c("jaspTableWrapper", "jaspWrapper", "data.frame"),
                     title = "Empty")

  expect_identical(capture.output(print(table)), c("# Empty", "(no rows)"))
})

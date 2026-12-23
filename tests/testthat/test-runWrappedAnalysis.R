testthat::test_that("runWrappedAnalysis runs <analysis>Internal of a module with wrappers", {
  testthat::local_mocked_bindings(.moduleExports = function(moduleName) c("Descriptives", "DescriptivesInternal"))

  testthat::expect_identical(.wrappedAnalysisFunction("jaspDescriptives", "Descriptives"), "jaspDescriptives::DescriptivesInternal")
})

testthat::test_that("runWrappedAnalysis runs the analysis itself in a module without wrappers", {
  testthat::local_mocked_bindings(.moduleExports = function(moduleName) c("PetPeese", "SelectionModels"))

  testthat::expect_identical(.wrappedAnalysisFunction("jaspMetaAnalysis", "PetPeese"), "jaspMetaAnalysis::PetPeese")
})

testthat::test_that("runWrappedAnalysis says which functions a module lacks", {
  testthat::local_mocked_bindings(.moduleExports = function(moduleName) "SelectionModels")

  testthat::expect_error(
    .wrappedAnalysisFunction("jaspMetaAnalysis", "PetPeese"),
    "Module jaspMetaAnalysis exports neither PetPeeseInternal nor PetPeese"
  )
})

testthat::test_that(".moduleExports gives the exports of a module", {
  testthat::expect_true("runWrappedAnalysis" %in% .moduleExports("jaspBase"))
})

testthat::test_that("runWrappedAnalysis gives the results as R objects, with the results json", {
  testthat::local_mocked_bindings(jaspResultsCalledFromJasp = function() FALSE, .hasJaspSyntax = function() FALSE)

  jaspResults <- jaspResultsR$new(loadJaspResults("wrappedAnalysisResults"))
  table <- createJaspTable(title = "A table")
  table$addColumnInfo(name = "x", title = "x", type = "integer")
  table$addRows(list(x = 1L))
  jaspResults[["table"]] <- table
  jaspResults[["note"]]  <- createJaspHtml(text = "A note")

  results <- .wrappedAnalysisResults(jaspResults)

  testthat::expect_s3_class(results, "jaspContainerWrapper")
  testthat::expect_identical(names(results), c("table", "note"))
  testthat::expect_s3_class(results$table, "data.frame")
  testthat::expect_identical(results$note$rawtext, "A note")

  json <- resultsJson(results)
  testthat::expect_identical(json, jaspResults$.__enclos_env__$private$getResults())
  testthat::expect_identical(jsonlite::fromJSON(json)$results$table$title, "A table")
})

testthat::test_that("resultsJson says when it gets no results of an R wrapper", {
  testthat::expect_error(resultsJson(list()), "`results` is not what the R wrapper of an analysis gives")
})

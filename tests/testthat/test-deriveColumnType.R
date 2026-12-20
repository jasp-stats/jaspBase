# deriveColumnType must classify a column whose formatted ({value, type, format}) cell is
# its first (and possibly only) one the same as the 2+-row case: "mixed". Before the fix the
# objectValue shape check only ran for cells that arrived *after* a first cell had set
# workingType, so a one-row mixed column ended on workingType == objectValue -> "unknown" ->
# toRObject() called asString() on the object and threw "Type is not convertible to string"
# (a fatalError for the whole analysis: Descriptives with exactly one variable, e.g.).
#
# The observable here is toRObject(): "unknown" routes the cells through asString() (the
# crash), "mixed" routes them through createMixedColumn, and the other classifications keep
# their well-known R types. That pins both the fix and the behaviour of every pre-existing
# classification.

mixedTable <- function(cells, colName = "Mixed") {
  table <- createJaspTable(title = "deriveColumnType test", data = data.frame(X = cells), colNames = list(colName))
  table
}

test_that("a one-row mixed column derives type mixed, not unknown", {
  local_mocked_bindings(jaspResultsCalledFromJasp = function() FALSE)

  single <- mixedTable(createMixedColumn(values = 0.5, types = "number"))

  # Threw "Type is not convertible to string" before the fix.
  result <- single$toRObject()

  expect_s3_class(result$Mixed, "mixed")
  expect_identical(as.numeric(result$Mixed[[1]]$value), 0.5)
})

test_that("a mixed column with several rows is still mixed (first-cell rule does not change it)", {
  local_mocked_bindings(jaspResultsCalledFromJasp = function() FALSE)

  twoRows <- mixedTable(createMixedColumn(values = c(0.5, 0.25), types = c("number", "number")))
  result  <- twoRows$toRObject()

  expect_s3_class(result$Mixed, "mixed")
  expect_length(result$Mixed, 2)
})

test_that("single-cell scalar columns keep their pre-existing classification", {
  local_mocked_bindings(jaspResultsCalledFromJasp = function() FALSE)

  expect_identical(mixedTable("a string")$toRObject()$Mixed, "a string")
  expect_identical(mixedTable(3)$toRObject()$Mixed, 3)
  expect_identical(mixedTable(TRUE)$toRObject()$Mixed, TRUE)
})

test_that("empty and placeholder-only columns still derive null", {
  local_mocked_bindings(jaspResultsCalledFromJasp = function() FALSE)

  expect_null(mixedTable(character(0))$toRObject()$Mixed)
  expect_null(mixedTable(c("", ".", "NaN", "null"))$toRObject()$Mixed)
})

test_that("an all-NA column still derives null", {
  local_mocked_bindings(jaspResultsCalledFromJasp = function() FALSE)

  expect_null(mixedTable(c(NA, NA))$toRObject()$Mixed)
})

test_that("an isolated formatted cell takes the same path as the multi-row shape", {
  local_mocked_bindings(jaspResultsCalledFromJasp = function() FALSE)

  formatted <- function(v) list(value = v, type = "number", format = "sf:4;dp:3")

  # A column that mixes a placeholder with formatted cells cannot be *rendered* by toRObject:
  # its mixed branch reads ["type"] on every cell, so the placeholder cell throws
  # "requires objectValue". That is pre-existing behaviour for the multi-row shape. The point
  # here is that the isolated shape must take exactly the same (mixed) path now, instead of
  # being classified unknown and dying in the string branch with "Type is not convertible to
  # string".
  multiRow  <- createJaspTable(title = "t", data = data.frame(M = I(list(".", formatted(0.5), formatted(0.25)))), colNames = list("M"))
  singleRow <- createJaspTable(title = "t", data = data.frame(M = I(list(".", formatted(0.5)))),                  colNames = list("M"))

  expect_error(multiRow$toRObject(),  "requires objectValue")
  expect_error(singleRow$toRObject(), "requires objectValue")
})

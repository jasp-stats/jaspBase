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

  # #240 renders a null-derived column as all-NA logical (a R NULL column would make the
  # data.frame invalid), so the pre-#240 expect_null() pins became all-NA checks.
  emptyColumn <- mixedTable(character(0))$toRObject()$Mixed
  expect_true(is.logical(emptyColumn)); expect_length(emptyColumn, 0)
  placeholderColumn <- mixedTable(c("", ".", "NaN", "null"))$toRObject()$Mixed
  expect_true(is.logical(placeholderColumn)); expect_true(all(is.na(placeholderColumn)))
})

test_that("an all-NA column still derives null", {
  local_mocked_bindings(jaspResultsCalledFromJasp = function() FALSE)

  naColumn <- mixedTable(c(NA, NA))$toRObject()$Mixed
  expect_true(is.logical(naColumn)); expect_true(all(is.na(naColumn)))
})

test_that("an isolated formatted cell takes the same path as the multi-row shape", {
  local_mocked_bindings(jaspResultsCalledFromJasp = function() FALSE)

  formatted <- function(v) list(value = v, type = "number", format = "sf:4;dp:3")

  # A column that mixes a placeholder with formatted cells derives "mixed" (the placeholder
  # is skipped during type inference), and toRObject() must render the placeholder too:
  # indexing ["type"] on it used to throw "requires objectValue" - a fatalError for the
  # whole analysis (the jaspRegression/GeneralizedLinearModel gate failure). The isolated
  # shape must take exactly the same (mixed, rendered) path as the multi-row shape, instead
  # of being classified unknown and dying in the string branch with "Type is not convertible
  # to string".
  multiRow  <- createJaspTable(title = "t", data = data.frame(M = I(list(".", formatted(0.5), formatted(0.25)))), colNames = list("M"))
  singleRow <- createJaspTable(title = "t", data = data.frame(M = I(list(".", formatted(0.5)))),                  colNames = list("M"))

  expect_s3_class(multiRow$toRObject()$M,  "mixed")
  expect_s3_class(singleRow$toRObject()$M, "mixed")
  expect_identical(singleRow$toRObject()$M[[1]]$value, ".")
  expect_identical(as.numeric(singleRow$toRObject()$M[[2]]$value), 0.5)
})

# --- mixed columns with non-object cells ------------------------------------
#
# deriveColumnType() skips placeholder strings ("", ".", "NaN", "null") and treats
# null cells as "no evidence", so a column that mixes such cells with formatted
# ({value, type, format}) cells derives "mixed". toRObject() then has to render
# *every* cell of the column, and the mixed branch used to index ["type"] on the
# non-object cells: a placeholder threw "requires objectValue", a null cell ended
# up with an invalid "" type in createMixedColumn, and a null *value* inside a
# formatted cell silently became 0.0 instead of NA. All fatal or wrong for the
# whole analysis (the jaspRegression/GeneralizedLinearModel gate failure), while
# the SPA renders those columns fine because it receives the raw cells.

formattedCell <- function(v, type = "number", format = "sf:4;dp:3")
  list(value = v, type = type, format = format)

mixedColumnOf <- function(cells) {
  createJaspTable(title = "mixed cells", data = data.frame(M = I(cells)), colNames = list("M"))
}

test_that("a placeholder cell in a mixed column becomes a string cell, at any position", {
  local_mocked_bindings(jaspResultsCalledFromJasp = function() FALSE)

  placeholdersAt <- list(
    first  = list(".",                formattedCell(0.5),   formattedCell(0.25)),
    middle = list(formattedCell(0.5), ".",                  formattedCell(0.25)),
    last   = list(formattedCell(0.5), formattedCell(0.25),  "."))

  for (position in names(placeholdersAt)) {
    # "requires objectValue" before the fix.
    column <- mixedColumnOf(placeholdersAt[[position]])$toRObject()$M

    expect_true(inherits(column, "mixed"), info = position)
    placeholder <- column[[switch(position, first = 1L, middle = 2L, last = 3L)]]
    expect_identical(placeholder$type,  "string", info = position)
    expect_identical(placeholder$value, ".",      info = position)
    expect_null(placeholder$format, info = position)

    firstNumber <- which(vapply(column, function(cell) identical(cell$type, "number"), logical(1)))[1]
    expect_identical(as.numeric(column[[firstNumber]]$value), 0.5, info = position)
  }
})

test_that("a null cell in a mixed column becomes an empty string cell", {
  local_mocked_bindings(jaspResultsCalledFromJasp = function() FALSE)

  # "Valid types are ..." stop from createMixedColumn before the fix: the null cell
  # produced an empty type (["type"] on a null cell reads back as "").
  column <- mixedColumnOf(list(formattedCell(0.5), NULL, formattedCell(0.25)))$toRObject()$M

  expect_s3_class(column, "mixed")
  expect_identical(column[[2]]$type,  "string")
  expect_identical(column[[2]]$value, "")
  expect_null(column[[2]]$format)
  expect_identical(as.numeric(column[[1]]$value), 0.5)
  expect_identical(as.numeric(column[[3]]$value), 0.25)
})

test_that("a formatted cell with a null value becomes NA, not zero", {
  local_mocked_bindings(jaspResultsCalledFromJasp = function() FALSE)

  # Before the fix the null value was read with asDouble(), which jsoncpp defines
  # as 0.0 for null: a missing p-value was silently saved as 0 in the results RDS.
  column <- mixedColumnOf(list(formattedCell(0.5), list(value = NULL, type = "number", format = "sf:4;dp:3")))$toRObject()$M

  expect_s3_class(column, "mixed")
  expect_true(is.na(column[[2]]$value))
  expect_identical(column[[2]]$type, "number")
})

test_that("a column of only placeholders and nulls still derives null", {
  local_mocked_bindings(jaspResultsCalledFromJasp = function() FALSE)

  # No evidence at all -> derived null; #240 renders such a column as all-NA logical
  # (a R NULL column would make the data.frame invalid), not as a vanished column.
  nullColumn <- mixedColumnOf(list(".", NULL, "", "NaN", "null"))$toRObject()$M
  expect_true(is.logical(nullColumn))
  expect_true(all(is.na(nullColumn)))
  naColumn <- mixedColumnOf(list(NA, NA))$toRObject()$M
  expect_true(is.logical(naColumn))
  expect_true(all(is.na(naColumn)))
})

test_that("pure formatted and string columns keep their previous R representation", {
  local_mocked_bindings(jaspResultsCalledFromJasp = function() FALSE)

  pure <- mixedColumnOf(list(
    formattedCell(0.5),
    formattedCell(0.25),
    formattedCell(3, "integer", "dp:0"),
    formattedCell("text", "string", NULL)))$toRObject()$M

  expect_s3_class(pure, "mixed")
  expect_identical(as.numeric(pure[[1]]$value),  0.5)
  expect_identical(pure[[1]]$type,   "number")
  expect_identical(pure[[1]]$format, "sf:4;dp:3")
  expect_identical(as.numeric(pure[[2]]$value), 0.25)
  expect_identical(as.integer(pure[[3]]$value), 3L)
  expect_identical(pure[[3]]$type,   "integer")
  expect_identical(pure[[4]]$value,  "text")
  expect_identical(pure[[4]]$type,   "string")
  expect_null(pure[[4]]$format)

  expect_identical(mixedColumnOf(list("a", "b"))$toRObject()$M, c("a", "b"))
})

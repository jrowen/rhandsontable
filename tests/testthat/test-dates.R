table_data = function(df, useTypes) {
  as.character(rhandsontable(df, useTypes = useTypes)$x$data)
}

test_that("Date columns are shown as month/day/year", {
  df = data.frame(d = as.Date(c("2026-01-31", NA)))

  for (useTypes in c(TRUE, FALSE)) {
    expect_silent(res <- table_data(df, useTypes))
    expect_match(res, "01/31/2026", fixed = TRUE)
  }
})

test_that("POSIXct columns can be shown with and without column types", {
  df = data.frame(t = as.POSIXct("2026-01-31 13:45:00", tz = "UTC"))

  for (useTypes in c(TRUE, FALSE)) {
    expect_silent(res <- table_data(df, useTypes))
    expect_match(res, "2026-01-31 13:45:00", fixed = TRUE)
  }
})

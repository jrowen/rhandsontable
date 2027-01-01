# the list that the browser sends back after an edit
edited = function(m) {
  params = rhandsontable(m)$x
  rows = lapply(seq_len(nrow(m)), function(i) as.list(unname(m[i, ])))
  hot_to_r(list(data = rows, changes = list(event = "afterChange"),
                params = params))
}

test_that("a matrix without column names is converted back", {
  m = matrix(1:6, nrow = 2)

  expect_equal(edited(m), m)
})

test_that("a matrix keeps its column names", {
  m = matrix(1:6, nrow = 2, dimnames = list(NULL, c("a", "b", "c")))

  expect_equal(edited(m), m)
})

test_that("a matrix may have no rows or no columns", {
  m = matrix(numeric(), nrow = 0, ncol = 2, dimnames = list(NULL, c("a", "b")))

  expect_equal(rhandsontable(m)$x$rColClasses, "numeric")
  expect_equal(rhandsontable(matrix(numeric(), nrow = 3, ncol = 0))$x$rDataDim,
               c(3, 0))
})

test_that("a character column with more than one class is converted back", {
  df = data.frame(a = 1:2)
  df$b = structure(c("x", "y"), class = c("glue", "character"))
  params = rhandsontable(df)$x
  out = hot_to_r(list(data = list(list(1, "x"), list(2, "y")),
                      changes = list(event = "afterChange"), params = params))

  expect_equal(out$b, c("x", "y"))
})

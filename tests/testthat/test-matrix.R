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

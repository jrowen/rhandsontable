DF = data.frame(a = 1:3, b = letters[1:3])
items = function(hot) names(hot$x$contextMenu$items)

test_that("a cell comment keeps the other table settings", {
  hot = rhandsontable(DF, stretchH = "all") %>%
    hot_context_menu(allowRowEdit = FALSE, allowColEdit = FALSE) %>%
    hot_cell(1, 1, comment = "one") %>%
    hot_cell(2, 1, comment = "two")

  expect_false("row_above" %in% items(hot))
  expect_equal(sum(items(hot) == "commentsAddEdit"), 1)
  expect_true(hot$x$comments)
  expect_equal(hot$x$stretchH, "all")
})

test_that("a cell comment does not bring back a disabled menu", {
  hot = rhandsontable(DF, contextMenu = FALSE) %>%
    hot_cell(1, 1, comment = "one")

  expect_false(hot$x$contextMenu)
})

test_that("a disabled menu can be enabled again", {
  hot = rhandsontable(DF, contextMenu = FALSE)

  expect_warning(hot <- hot_context_menu(hot, allowColEdit = FALSE),
                 "re-enabled")
  expect_true("row_above" %in% items(hot))
})

nodes <- list(
  "/" = list(child_groups = list("a", list(path = "b"))),
  "a" = list(child_groups = list("deep"), nbytes = 2e12,
             dimensions = list(x = 2L, y = 3L), coordinates = list(x = list()),
             data_variables = list(v = list(shard_shape = list(1L))),
             is_xarray_compatible = TRUE),
  "a/deep" = list(data_variables = list(v = list(), w = list())),
  "b" = list())

test_that("al_walk() descends with full paths, one row per group", {
  local_mocked_bindings(al_node = function(org, repo, group = NULL, branch)
    nodes[[group %||% "/"]])
  w <- al_walk("o", "r")
  expect_identical(w$group, c("/", "a", "a/deep", "b"))
  expect_equal(w$vars, c(0, 1, 2, 0))
  expect_equal(w$tb, c(0, 2, 0, 0))
  expect_identical(w$sharded, c(FALSE, TRUE, FALSE, FALSE))
  expect_identical(w$xr, c(FALSE, TRUE, FALSE, FALSE))
  expect_identical(w$dims, c("", "x=2 y=3", "", ""))
})

test_that("al_walk() respects max_depth and skips groups that fail", {
  local_mocked_bindings(al_node = function(org, repo, group = NULL, branch)
    if (!identical(group, "b")) nodes[[group %||% "/"]])
  expect_identical(al_walk("o", "r", max_depth = 0)$group, "/")
  expect_identical(al_walk("o", "r", max_depth = 1)$group, c("/", "a"))
})

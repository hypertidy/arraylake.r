test_that("al_repos() follows every page", {
  local_no_login()
  withr::local_envvar(ARRAYLAKE_TOKEN = "ema_x")
  seen <- character()
  httr2::local_mocked_responses(function(req) {
    page <- httr2::url_parse(req$url)$query$page
    seen <<- c(seen, page)
    items <- list("1" = c("a", "b"), "2" = "c", "3" = "d")[[page]]
    httr2::response_json(body = list(
      items = lapply(items, function(n) list(name = n)), pages = 3))
  })
  expect_named(al_repos("org"), c("a", "b", "c", "d"))
  expect_identical(seen, c("1", "2", "3"))
})

test_that("al_repos() stops when no page count is given", {
  local_no_login()
  withr::local_envvar(ARRAYLAKE_TOKEN = "ema_x")
  httr2::local_mocked_responses(list(
    httr2::response_json(body = list(items = list(list(name = "a"))))))
  expect_named(al_repos("org"), "a")
})

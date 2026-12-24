now <- function() as.numeric(Sys.time())
no_requests <- function(req) stop("unexpected request to ", req$url)

test_that("expiry is read from a JWT and is NA for anything else", {
  expect_equal(.jwt_exp(fake_jwt(1900000000)), 1900000000)
  expect_identical(.jwt_exp("ema_not_a_jwt"), NA_real_)
})

test_that("ARRAYLAKE_TOKEN wins over the cached login", {
  local_no_login()
  withr::local_envvar(ARRAYLAKE_TOKEN = "ema_x")
  expect_identical(al_token(local_login(now() - 10)), "ema_x")
})

test_that("a missing login is an error", {
  local_no_login()
  expect_error(al_token(tempfile()), "arraylake auth login")
})

test_that("a valid login is used without a refresh", {
  local_no_login()
  httr2::local_mocked_responses(no_requests)
  exp <- now() + 3600
  expect_identical(al_token(local_login(exp)), fake_jwt(exp))
})

test_that("a login within a minute of expiry is refreshed", {
  local_no_login()
  fresh <- fake_jwt(now() + 3600)
  httr2::local_mocked_responses(mock_refresh(list(id_token = fresh)))
  expect_identical(al_token(local_login(now() + 30)), fresh)
})

test_that("refresh keeps stored values, nulls and privacy", {
  local_no_login()
  path <- local_login(now())
  httr2::local_mocked_responses(mock_refresh(list(id_token = "new")))
  al_refresh(path)
  expect_match(readLines(path), '"scope":null', fixed = TRUE)
  tok <- jsonlite::read_json(path)
  expect_identical(tok$id_token, "new")
  expect_identical(tok$refresh_token, "r1")
  expect_identical(tok$expires_in, 86400L)
  expect_identical(list.files(dirname(path), all.files = TRUE, no.. = TRUE),
                   "token.json")
  skip_on_os("windows")
  expect_identical(format(file.mode(path)), "600")
})

test_that("a null in the refresh response does not drop the refresh token", {
  local_no_login()
  path <- local_login(now())
  httr2::local_mocked_responses(function(req) {
    if (grepl("/auth/config", req$url)) return(mock_refresh(NULL)(req))
    httr2::response(200, headers = "Content-Type: application/json",
                    body = charToRaw('{"id_token":"new","refresh_token":null}'))
  })
  al_refresh(path)
  expect_identical(jsonlite::read_json(path)$refresh_token, "r1")
})

test_that("refresh writes through a symlink", {
  skip_on_os("windows")
  local_no_login()
  path <- local_login(now())
  link <- file.path(withr::local_tempdir(), "link.json")
  file.symlink(path, link)
  httr2::local_mocked_responses(mock_refresh(list(id_token = "new")))
  al_refresh(link)
  expect_true(nzchar(Sys.readlink(link)))
  expect_identical(jsonlite::read_json(path)$id_token, "new")
})

test_that("a failed refresh leaves the login alone", {
  local_no_login()
  path <- local_login(now())
  before <- readLines(path)
  httr2::local_mocked_responses(mock_refresh(list(error = "x"), status = 403))
  expect_error(al_refresh(path), "HTTP 403")
  expect_identical(readLines(path), before)
})

test_that("each endpoint has its own login file", {
  local_no_login()
  expect_identical(.al_token_path(), "~/.arraylake/token.json")
  expect_identical(.al_token_path("https://api.earthmover.io/"),
                   "~/.arraylake/token.json")
  withr::local_options(arraylake.api = "http://localhost:8000/v1")
  expect_identical(.al_token_path(), "~/.arraylake/tokens/localhost_8000.json")
})

test_that("service.token_path overrides the endpoint's file", {
  local_no_login()
  cfg <- file.path(Sys.getenv("ARRAYLAKE_CONFIG"), "config.yaml")
  writeLines(c("# service:", "#   token_path: /no"), cfg)
  expect_identical(.al_token_path(), "~/.arraylake/token.json")
  skip_if_not_installed("yaml")
  writeLines(c("service:", "  token_path: /from/config"), cfg)
  expect_identical(.al_token_path(), "/from/config")
  withr::local_envvar(ARRAYLAKE_SERVICE__TOKEN_PATH = "/from/env")
  expect_identical(.al_token_path(), "/from/env")
})

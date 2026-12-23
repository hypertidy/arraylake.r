opened <- function(key = NULL, ...) {
  list(repo_bucket = list(name = "b", extra_config = list(...)),
       repo_credentials = if (!is.null(key))
         list(aws_access_key_id = key, aws_secret_access_key = "s"))
}
local_aws <- function(env = parent.frame()) {
  withr::local_envvar(AWS_ACCESS_KEY_ID = "mine", AWS_SECRET_ACCESS_KEY = "mine",
                      AWS_SESSION_TOKEN = NA, AWS_ENDPOINT_URL = NA,
                      .local_envir = env)
  # runs before the variables are reset, so no state leaks between tests
  withr::defer(al_unsetenv(), envir = env)
}
aws <- function() Sys.getenv(.al_env, unset = NA, names = FALSE)

test_that("credentials are set, then the user's own restored", {
  local_aws()
  expect_identical(al_setenv(opened("k", endpoint_url = "https://e")),
                   c("AWS_ACCESS_KEY_ID", "AWS_SECRET_ACCESS_KEY",
                     "AWS_ENDPOINT_URL"))
  expect_identical(aws(), c("k", "s", NA, "https://e"))
  al_unsetenv()
  expect_identical(aws(), c("mine", "mine", NA, NA))
})

test_that("anonymous repositories hide the user's keys, then restore them", {
  local_aws()
  al_setenv(opened())
  expect_identical(aws(), rep(NA_character_, 4))
  al_unsetenv()
  expect_identical(aws(), c("mine", "mine", NA, NA))
})

test_that("repeated al_setenv() still restores the original values", {
  local_aws()
  al_setenv(opened("k1", endpoint_url = "https://e"))
  al_setenv(opened("k2"))
  expect_identical(aws(), c("k2", "s", NA, NA))
  al_unsetenv()
  expect_identical(aws(), c("mine", "mine", NA, NA))
})

test_that("al_unsetenv() alone leaves the user's keys", {
  local_aws()
  al_unsetenv()
  expect_identical(aws(), c("mine", "mine", NA, NA))
})

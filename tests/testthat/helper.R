# All tests are offline: requests are mocked and logins are fake files.

fake_jwt <- function(exp) {
  enc <- function(x) jsonlite::base64url_enc(charToRaw(x))
  paste(enc('{"alg":"none"}'), enc(sprintf('{"exp":%.0f}', exp)), "sig", sep = ".")
}

# isolate a test from the real login, config and endpoint
local_no_login <- function(env = parent.frame()) {
  withr::local_envvar(ARRAYLAKE_TOKEN = NA, ARRAYLAKE_SERVICE__TOKEN_PATH = NA,
                      ARRAYLAKE_CONFIG = withr::local_tempdir(.local_envir = env),
                      .local_envir = env)
  withr::local_options(arraylake.api = NULL, .local_envir = env)
}

local_login <- function(exp, env = parent.frame()) {
  path <- file.path(withr::local_tempdir(.local_envir = env), "token.json")
  writeLines(sprintf(
    '{"id_token":"%s","refresh_token":"r1","scope":null,"expires_in":86400}',
    fake_jwt(exp)), path)
  path
}

# answers the two requests a refresh makes
mock_refresh <- function(tokens, status = 200) {
  function(req) {
    if (grepl("/auth/config", req$url)) {
      return(httr2::response_json(body = list(domain = "auth.test", client_id = "c")))
    }
    stopifnot(req$url == "https://auth.test/oauth/token")
    httr2::response_json(status, body = tokens)
  }
}

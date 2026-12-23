.al_api <- function() getOption("arraylake.api", "https://api.earthmover.io")

#' Arraylake token
#'
#' Returns the token used for requests: the `ARRAYLAKE_TOKEN` environment
#' variable if set (an API key starting `ema_`), otherwise the cached browser
#' login written by `arraylake auth login`.
#'
#' The cached login is a short-lived token that the Python client refreshes
#' for itself. This package does not refresh it: when requests start failing
#' with HTTP 401, run any authenticated command of the Python CLI, such as
#' `arraylake repo list <org>`, and try again.
#'
#' @param path path to the cached login file
#' @return a string
#' @export
al_token <- function(path = "~/.arraylake/token.json") {
  tok <- Sys.getenv("ARRAYLAKE_TOKEN")
  if (nzchar(tok)) return(tok)
  path <- path.expand(path)
  if (!file.exists(path)) {
    stop("no ARRAYLAKE_TOKEN and no cached login; run `arraylake auth login`",
         call. = FALSE)
  }
  jsonlite::read_json(path)$id_token
}

#' Call the Arraylake web API
#'
#' A thin GET wrapper. The routes used by this package were read from the
#' Python client and are not a documented public API, so they may change.
#'
#' @param .route URL path below the API root
#' @param ... query parameters, as name = value
#' @param token bearer token; use `""` to send no credentials
#' @return the parsed JSON response, as a list
#' @export
al <- function(.route, ..., token = al_token()) {
  req <- httr2::request(.al_api())
  req <- httr2::req_url_path_append(req, .route)
  req <- httr2::req_url_query(req, ...)
  if (nzchar(token)) req <- httr2::req_auth_bearer_token(req, token)
  httr2::resp_body_json(httr2::req_perform(req))
}

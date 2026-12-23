.al_api <- function() getOption("arraylake.api", "https://api.earthmover.io")

#' Arraylake token
#'
#' Returns the token used for requests: the `ARRAYLAKE_TOKEN` environment
#' variable if set (an API key starting `ema_`), otherwise the cached browser
#' login written by `arraylake auth login`.
#'
#' The cached login is a short-lived token, valid for about an hour. When it
#' is within a minute of expiry it is refreshed with the stored refresh token
#' and the file is rewritten, in the same way the Python client does, so the
#' two clients keep sharing one login. `al_refresh()` forces that refresh.
#'
#' @param path path to the cached login file
#' @return a string; `al_refresh()` returns the file path, invisibly
#' @export
al_token <- function(path = "~/.arraylake/token.json") {
  tok <- Sys.getenv("ARRAYLAKE_TOKEN")
  if (nzchar(tok)) return(tok)
  path <- path.expand(path)
  if (!file.exists(path)) {
    stop("no ARRAYLAKE_TOKEN and no cached login; run `arraylake auth login`",
         call. = FALSE)
  }
  tok <- jsonlite::read_json(path)$id_token
  exp <- .jwt_exp(tok)
  if (!is.na(exp) && exp <= as.numeric(Sys.time()) + 60) {
    al_refresh(path)
    tok <- jsonlite::read_json(path)$id_token
  }
  tok
}

#' @rdname al_token
#' @export
al_refresh <- function(path = "~/.arraylake/token.json") {
  path <- path.expand(path)
  tokens <- jsonlite::read_json(path)
  if (is.null(tokens$refresh_token)) {
    stop("cached login has no refresh token; run `arraylake auth login`",
         call. = FALSE)
  }
  cfg <- httr2::request(.al_api())
  cfg <- httr2::req_url_path_append(cfg, "auth/config")
  cfg <- httr2::req_url_query(cfg, target = "client")
  cfg <- httr2::resp_body_json(httr2::req_perform(cfg))

  req <- httr2::request(sprintf("https://%s/oauth/token", cfg$domain))
  req <- httr2::req_body_form(req,
    grant_type    = "refresh_token",
    client_id     = cfg$client_id,
    refresh_token = tokens$refresh_token)
  req <- httr2::req_error(req, is_error = function(resp) FALSE)
  resp <- httr2::req_perform(req)
  if (httr2::resp_status(resp) >= 400) {
    stop("could not refresh the cached login (HTTP ", httr2::resp_status(resp),
         "); run `arraylake auth login`", call. = FALSE)
  }
  new <- httr2::resp_body_json(resp)
  # keep the stored refresh token unless a new one is issued
  for (k in names(new)) tokens[[k]] <- new[[k]]
  jsonlite::write_json(tokens, path, auto_unbox = TRUE)
  Sys.chmod(path, "600")
  invisible(path)
}

# expiry (seconds since epoch) of a JWT, decoded locally and not verified;
# NA for anything that is not a JWT with an exp claim
.jwt_exp <- function(token) {
  tryCatch({
    payload <- strsplit(token, ".", fixed = TRUE)[[1]][2]
    claims <- jsonlite::fromJSON(rawToChar(jsonlite::base64url_dec(payload)))
    as.numeric(claims$exp)
  }, error = function(e) NA_real_)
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

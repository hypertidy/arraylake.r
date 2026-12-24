.al_api <- function() getOption("arraylake.api", .al_default_api)
.al_default_api <- "https://api.earthmover.io"

# Where the Python client caches the login for the current endpoint: the
# configured service.token_path, else one file per endpoint. A login must
# never be sent to, or refreshed against, a different endpoint.
.al_token_path <- function(api = .al_api()) {
  configured <- .al_config_token_path()
  if (!is.null(configured)) return(configured)
  if (sub("/+$", "", api) == .al_default_api) return("~/.arraylake/token.json")
  host <- sub("/.*$", "", sub("^[A-Za-z][A-Za-z0-9+.-]*://", "", api))
  file.path("~/.arraylake/tokens",
            paste0(gsub("[^A-Za-z0-9._-]", "_", host), ".json"))
}

# service.token_path from the environment or the client's config.yaml, or NULL
.al_config_token_path <- function() {
  env <- Sys.getenv("ARRAYLAKE_SERVICE__TOKEN_PATH")
  if (nzchar(env)) return(env)
  cfg <- file.path(Sys.getenv("ARRAYLAKE_CONFIG", "~/.config/arraylake"),
                   "config.yaml")
  if (!file.exists(cfg)) return(NULL)
  # the client writes a fully commented file, so yaml is rarely needed
  if (!any(grepl("^[^#]*token_path", readLines(cfg, warn = FALSE)))) return(NULL)
  .need("yaml")
  path <- yaml::read_yaml(cfg)$service$token_path
  if (is.null(path) || !nzchar(path)) NULL else path
}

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
#' Logins are kept per endpoint, as in the Python client. The default endpoint
#' uses `~/.arraylake/token.json`; any other, set with
#' `options(arraylake.api = )`, uses `~/.arraylake/tokens/<host>.json`. The
#' client's `service.token_path` setting overrides both, from
#' `ARRAYLAKE_SERVICE__TOKEN_PATH` or its `config.yaml`.
#'
#' @param path path to the cached login file; by default the Python client's
#'   file for the current endpoint
#' @return a string; `al_refresh()` returns the file path, invisibly
#' @export
al_token <- function(path = .al_token_path()) {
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
al_refresh <- function(path = .al_token_path()) {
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
  # keep stored values, such as the refresh token, unless new ones are issued
  new <- .drop_null(new)
  for (k in names(new)) tokens[[k]] <- new[[k]]
  .write_private_json(tokens, path)
  invisible(path)
}

# Replace a JSON file in one step, readable by the owner only. The temporary
# file is in the same directory so that the rename is atomic.
.write_private_json <- function(x, path) {
  path <- normalizePath(path, mustWork = FALSE)  # write through symlinks
  tmp <- tempfile(".token-", dirname(path))
  old <- Sys.umask("077")
  on.exit({
    Sys.umask(old)
    unlink(tmp)
  })
  jsonlite::write_json(x, tmp, auto_unbox = TRUE, null = "null", digits = NA)
  if (!file.rename(tmp, path)) {
    stop("could not replace ", path, call. = FALSE)
  }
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

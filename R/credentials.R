.al_env <- c("AWS_ACCESS_KEY_ID", "AWS_SECRET_ACCESS_KEY",
             "AWS_SESSION_TOKEN", "AWS_ENDPOINT_URL")

# the user's own values of .al_env, while al_setenv() is in effect
.al_state <- new.env(parent = emptyenv())

#' Put a repository's credentials in the environment
#'
#' `al_setenv()` replaces the standard `AWS_*` variables with those of an
#' opened repository: access key, secret key, session token where there is
#' one, and the endpoint for buckets that are not on AWS. Anonymous buckets
#' set nothing, so the variables are left unset.
#'
#' Values that were there before the first `al_setenv()` are remembered, and
#' `al_unsetenv()` puts them back. Without a preceding `al_setenv()` it does
#' nothing.
#'
#' @param o result of [al_open()]
#' @return `al_setenv()`, the names of the variables set; `al_unsetenv()`, the
#'   names of the variables it manages; both invisibly
#' @export
al_setenv <- function(o) {
  # only the first call sees the user's own values
  if (is.null(.al_state$saved)) {
    .al_state$saved <- Sys.getenv(.al_env, unset = NA, names = TRUE)
  }
  Sys.unsetenv(.al_env)
  k <- o$repo_credentials
  ev <- .drop_null(list(
    AWS_ACCESS_KEY_ID     = k$aws_access_key_id,
    AWS_SECRET_ACCESS_KEY = k$aws_secret_access_key,
    AWS_SESSION_TOKEN     = k$aws_session_token,
    AWS_ENDPOINT_URL      = o$repo_bucket$extra_config$endpoint_url
  ))
  if (length(ev)) do.call(Sys.setenv, ev)
  invisible(names(ev))
}

#' @rdname al_setenv
#' @export
al_unsetenv <- function() {
  saved <- .al_state$saved
  if (!is.null(saved)) {
    Sys.unsetenv(.al_env)
    saved <- saved[!is.na(saved)]
    if (length(saved)) do.call(Sys.setenv, as.list(saved))
    .al_state$saved <- NULL
  }
  invisible(.al_env)
}

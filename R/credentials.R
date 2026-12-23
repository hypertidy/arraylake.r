.al_env <- c("AWS_ACCESS_KEY_ID", "AWS_SECRET_ACCESS_KEY",
             "AWS_SESSION_TOKEN", "AWS_ENDPOINT_URL")

#' Put a repository's credentials in the environment
#'
#' `al_setenv()` clears, then sets, the standard `AWS_*` variables from an
#' opened repository: access key, secret key, session token where there is
#' one, and the endpoint for buckets that are not on AWS. Anonymous buckets
#' set nothing. `al_unsetenv()` clears them.
#'
#' @param o result of [al_open()]
#' @return the names of the variables set, invisibly
#' @export
al_setenv <- function(o) {
  al_unsetenv()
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
  Sys.unsetenv(.al_env)
  invisible(.al_env)
}

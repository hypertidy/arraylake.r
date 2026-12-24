#' Open a repository with pizzarr
#'
#' `al_pizzarr_store()` builds a pizzarr `IcechunkStore` for an opened
#' repository, setting credentials in the environment on the way (see [al_setenv()]);
#' call `al_unsetenv()` when finished with it to restore your own.
#' `al_pizzarr_probe()` reports whether the root group opens.
#' `al_pizzarr_read()` reads one whole array, so use it on small ones. Both
#' restore the environment when they finish.
#'
#' These need a pizzarr with `IcechunkStore`, which is not yet in a published
#' build; see the README for how to install one. Values are returned as stored:
#' packed integers are not scaled.
#'
#' @param o result of [al_open()]
#' @param org organisation name
#' @param repo repository name
#' @param path array path within the repository
#' @return a store; a one-row data frame; or a list of `shape` and `range`
#' @export
al_pizzarr_store <- function(o) {
  .need("pizzarr")
  x <- o$repo_bucket$extra_config
  al_setenv(o)
  opts <- .drop_null(list(
    region       = x$region_name,
    anonymous    = is.null(o$repo_credentials),
    endpoint_url = x$endpoint_url
  ))
  pizzarr::IcechunkStore$new(al_uri(o), storage_options = opts)
}

#' @rdname al_pizzarr_store
#' @export
al_pizzarr_probe <- function(org, repo) {
  .need("pizzarr")
  o <- al_open(org, repo)
  if (is.null(o)) {
    return(data.frame(name = repo, pizzarr = "no open", members = NA))
  }
  on.exit(al_unsetenv())
  tryCatch({
    g <- pizzarr::zarr_open_group(al_pizzarr_store(o))
    data.frame(name = repo, pizzarr = "ok",
               members = length(g$get_store()$listdir("")))
  }, error = function(e)
    data.frame(name = repo, pizzarr = conditionMessage(e), members = NA))
}

#' @rdname al_pizzarr_store
#' @export
al_pizzarr_read <- function(org, repo, path) {
  .need("pizzarr")
  on.exit(al_unsetenv())
  a <- pizzarr::zarr_open_array(al_pizzarr_store(al_open(org, repo)), path = path)
  list(shape = a$get_shape(), range = range(a$as.array(), na.rm = TRUE))
}

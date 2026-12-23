#' Organisations visible to the current login
#'
#' @return a character vector of organisation names
#' @export
al_orgs <- function() {
  vapply(al("user/orgs"), function(o) o$name, "")
}

#' Repositories in an organisation
#'
#' Lists every repository in an organisation the current login belongs to,
#' including Marketplace subscriptions, which appear as repositories with a
#' `subscription` record. Organisations you are not a member of cannot be
#' listed.
#'
#' Pages are followed with a `page` query parameter. Only single-page
#' responses have been tested.
#'
#' @param org organisation name
#' @return a named list of repository records
#' @export
al_repos <- function(org) {
  items <- list()
  page <- 1
  repeat {
    r <- al(file.path("orgs", org, "repos/paginated"), page = page)
    items <- c(items, r$items)
    if (page >= (r$pages %||% 1)) break
    page <- page + 1
  }
  names(items) <- vapply(items, function(r) r$name, "")
  items
}

#' Resolve a repository to its storage
#'
#' Asks the service for everything needed to open the Icechunk repository:
#' bucket, prefix, temporary credentials and virtual chunk containers.
#'
#' The result **contains secrets** in `repo_credentials` and
#' `virtual_chunk_credentials`. Do not print or save it whole. Credentials for
#' role-based buckets expire after about an hour; call `al_open()` again for
#' fresh ones.
#'
#' @param org organisation name
#' @param repo repository name
#' @return a list, or `NULL` (with a message) if the repository cannot be opened
#' @export
al_open <- function(org, repo) {
  .al_try(al(file.path("repos", org, repo, "open")), paste0(org, "/", repo))
}

#' Object-store URI of an opened repository
#'
#' @param o result of [al_open()]
#' @return a string of the form `s3://bucket/prefix`
#' @export
al_uri <- function(o) sprintf("s3://%s/%s", o$repo_bucket$name, o$repo_prefix)

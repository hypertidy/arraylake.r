#' Catalogue of an organisation's repositories
#'
#' One row per repository: where it lives, how its bucket is authorised, and
#' the Marketplace listing it came from, if any. The result holds no secrets.
#'
#' @param org organisation name
#' @param repos repository records, from [al_repos()]
#' @return a data frame with columns `org`, `name`, `kind`, `opened`, `uri`,
#'   `method`, `region`, `endpoint`, `has_key`, `virtual`, `subscribed`,
#'   `source`, `listing`, `provider`, `pricing`, `exchange`
#' @export
al_catalogue <- function(org, repos = al_repos(org)) {
  rows <- lapply(repos, function(r) {
    o <- al_open(org, r$name)
    s <- r$subscription
    l <- s$exchange_listing
    x <- o$repo_bucket$extra_config
    data.frame(
      org        = org,
      name       = r$name,
      kind       = .chr(r$kind),
      opened     = !is.null(o),
      uri        = if (is.null(o)) NA_character_ else al_uri(o),
      method     = .chr(o$repo_bucket$auth_config$method),
      region     = .chr(x$region_name),
      endpoint   = .chr(x$endpoint_url),
      has_key    = !is.null(o$repo_credentials),
      virtual    = paste(names(o$virtual_chunk_credentials), collapse = " "),
      subscribed = !is.null(s),
      source     = if (is.null(s)) NA_character_ else
                     paste(s$parent_repo$org, s$parent_repo$name, sep = "/"),
      listing    = .chr(l$listing_name),
      provider   = .chr(l$org_display_name),
      pricing    = .chr(l$pricing_model),
      exchange   = .chr(l$exchange_slug)
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

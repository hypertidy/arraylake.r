#' Server-side description of a group
#'
#' Returns the service's own description of one group at a ref: dimensions,
#' coordinates and data variables, each with shape, dimension names, chunk and
#' shard shape, codecs and byte size. No array data is read.
#'
#' @param org organisation name
#' @param repo repository name
#' @param group group path, or `NULL` for the root
#' @param branch branch name
#' @return a list, or `NULL` (with a message) on failure
#' @export
al_node <- function(org, repo, group = NULL, branch = "main") {
  q <- list(branch = branch)
  if (!is.null(group)) q$path <- group
  route <- file.path("repos/icechunk", org, repo, "dataset-node")
  .al_try(do.call(al, c(list(route), q)), paste0(repo, ":", group %||% "/"))
}

#' Walk the groups of a repository
#'
#' Recursively describes a repository, one row per group. This makes one
#' request per group, so deep hierarchies take a while.
#'
#' @inheritParams al_node
#' @param max_depth how many levels below `group` to descend
#' @return a data frame with columns `name`, `group`, `vars`, `coords`, `tb`
#'   (logical size in terabytes), `sharded`, `xr` (flagged xarray-compatible)
#'   and `dims`
#' @export
al_walk <- function(org, repo, group = NULL, branch = "main", max_depth = 4) {
  t <- al_node(org, repo, group, branch)
  if (is.null(t)) return(NULL)
  row <- data.frame(
    name    = repo,
    group   = group %||% "/",
    vars    = length(t$data_variables),
    coords  = length(t$coordinates),
    tb      = round((t$nbytes %||% 0) / 1e12, 2),
    sharded = any(vapply(t$data_variables,
                         function(v) !is.null(v$shard_shape), logical(1))),
    xr      = isTRUE(t$is_xarray_compatible),
    dims    = paste(names(t$dimensions), unlist(t$dimensions),
                    sep = "=", collapse = " ")
  )
  if (max_depth <= 0) return(row)
  # child groups are bare names relative to their parent
  kids <- lapply(t$child_groups, function(k) {
    k <- if (is.list(k)) k$path else k
    if (is.null(group)) k else paste(group, k, sep = "/")
  })
  do.call(rbind, c(list(row), lapply(kids, function(k)
    al_walk(org, repo, k, branch, max_depth - 1))))
}

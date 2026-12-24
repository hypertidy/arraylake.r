# Knit articles/*.Rmd.orig to articles/*.Rmd, so that CI and pkgdown need no
# login. Run from the package root, with this version of
# arraylake installed, an Arraylake login, tabularberg, pizzarr, and
# gdalraster with GDAL >= 3.14:
#
#   Rscript vignettes/precompute.R            # all articles
#   Rscript vignettes/precompute.R sea-ice    # one
#
# The output is public. It is knitted to a temporary directory, searched for
# secrets, and copied into place only if there are none.

library(arraylake)

root <- normalizePath("vignettes/articles")
work <- tempfile("precompute-")
dir.create(work)
articles <- commandArgs(trailingOnly = TRUE)
if (!length(articles)) articles <- c("engines", "sea-ice")
file.copy(file.path(root, paste0(articles, ".Rmd.orig")), work)

# every string al_open() returns inside a credentials element, the login, and
# the organisation's name
org <- al_orgs()[1]
secrets_seen <- new.env()
secrets_seen$x <- c(al_token(), org)
note_secrets <- function(o) {
  s <- c(unlist(o$repo_credentials),
         unlist(lapply(o$virtual_chunk_credentials, `[[`, "credentials")))
  s <- s[grepl("key|token|secret", names(s), ignore.case = TRUE)]
  secrets_seen$x <- c(secrets_seen$x, unname(s))
}

old <- setwd(work)
open_repo <- function(name) {
  o <- al_open(org, name)
  note_secrets(o)
  o
}
for (a in articles) {
  env <- new.env(parent = globalenv())
  env$open_repo <- open_repo
  knitr::knit(paste0(a, ".Rmd.orig"), paste0(a, ".Rmd"), envir = env)
}
setwd(old)

out <- file.path(work, paste0(articles, ".Rmd"))
text <- paste(unlist(lapply(out, readLines)), collapse = "\n")
found <- vapply(unique(secrets_seen$x), grepl, logical(1), x = text, fixed = TRUE)
shapes <- "eyJ[A-Za-z0-9_-]{10}|ema_[A-Za-z0-9]{8}|(AKIA|ASIA)[A-Z0-9]{12}"
if (any(found) || grepl(shapes, text)) {
  unlink(work, recursive = TRUE)
  stop("the knitted text contains a secret; nothing was written")
}

file.copy(out, root, overwrite = TRUE)
dir.create(file.path(root, "figures"), showWarnings = FALSE)
file.copy(list.files(file.path(work, "figures"), full.names = TRUE),
          file.path(root, "figures"), overwrite = TRUE)
message("wrote ", toString(basename(out)), "; checked for ", length(found), " secrets")

# Open an Arraylake repository with three engines: pizzarr, tabularberg and
# GDAL (gdalraster). Needs a login, and GDAL >= 3.14 for its Icechunk driver.
#
# al_open() returns the bucket, prefix, keys and virtual chunk containers; each
# engine wants the same facts spelled its own way. The objects `o` hold
# secrets: do not print or save them.

library(arraylake)

## ---- tabularberg: storage and credentials are explicit, no environment ----
al_tabularberg <- function(o) {
  k <- o$repo_credentials
  x <- o$repo_bucket$extra_config
  cred <- if (is.null(k)) {
    tabularberg::ic_cred_s3("anonymous")
  } else {
    tabularberg::ic_cred_s3("static", k$aws_access_key_id,
                            k$aws_secret_access_key, k$aws_session_token)
  }
  storage <- tabularberg::ic_storage_s3(
    o$repo_bucket$name, o$repo_prefix, region = x$region_name,
    endpoint_url = x$endpoint_url, anonymous = is.null(k), credentials = cred)
  # virtual chunks live in other buckets, each of which must be authorised;
  # the ones seen so far are public
  prefixes <- names(o$virtual_chunk_credentials)
  authorize <- if (length(prefixes)) {
    stats::setNames(rep(list(tabularberg::ic_cred_s3("anonymous")),
                        length(prefixes)), prefixes)
  }
  tabularberg::ic_repo_open(storage, authorize = authorize)
}

## ---- GDAL: options are set per bucket, so two repositories can coexist ----
al_gdal <- function(o) {
  k <- o$repo_credentials
  x <- o$repo_bucket$extra_config
  bucket <- paste0("/vsis3/", o$repo_bucket$name)
  opt <- function(path, key, value) {
    if (!is.null(value)) gdalraster::vsi_set_path_option(path, key, value)
  }
  if (is.null(k)) opt(bucket, "AWS_NO_SIGN_REQUEST", "YES")
  opt(bucket, "AWS_ACCESS_KEY_ID", k$aws_access_key_id)
  opt(bucket, "AWS_SECRET_ACCESS_KEY", k$aws_secret_access_key)
  opt(bucket, "AWS_SESSION_TOKEN", k$aws_session_token)
  opt(bucket, "AWS_REGION", x$region_name)
  if (!is.null(x$endpoint_url)) {
    # GDAL wants a bare host name, and path-style URLs off AWS
    opt(bucket, "AWS_S3_ENDPOINT", sub("^https://", "", x$endpoint_url))
    opt(bucket, "AWS_VIRTUAL_HOSTING", "FALSE")
  }
  for (p in names(o$virtual_chunk_credentials)) {
    v <- sub("/+$", "", sub("^s3://", "/vsis3/", p))
    opt(v, "AWS_NO_SIGN_REQUEST", "YES")
    opt(v, "AWS_REGION", o$virtual_chunk_credentials[[p]]$region)
  }
  paste0("ICECHUNK:", bucket, "/", o$repo_prefix)
}

# forget the options, and with them the keys, that al_gdal() set
al_gdal_clear <- function(o) {
  used <- c(paste0("s3://", o$repo_bucket$name),
            names(o$virtual_chunk_credentials))
  for (p in sub("/+$", "", sub("^s3://", "/vsis3/", used))) {
    gdalraster::vsi_clear_path_options(p)
  }
}

if (sys.nframe() == 0L) {
  org <- al_orgs()[1]
  o <- al_open(org, "eorca12-era5v1-5d-subscription")

  ## 1. pizzarr: tree() gives the array names; the 2D lon/lat are glamt, gphit
  g <- pizzarr::zarr_open_group(al_pizzarr_store(o), path = "gridT")
  invisible(g$tree())
  a <- pizzarr::zarr_open_array(al_pizzarr_store(o), path = "gridT/glamt")
  lon1 <- a$as.array()
  al_unsetenv()

  ## 2. tabularberg: a session, read through pizzarr
  s <- tabularberg::ic_session_readonly(al_tabularberg(o), branch = "main")
  a <- pizzarr::zarr_open_array(tabularberg::ic_pizzarr_store(s),
                                path = "gridT/glamt")
  lon2 <- a$as.array()

  ## 3. gdalraster: values arrive in GDAL order, i (x) fastest
  dsn <- al_gdal(o)
  r <- gdalraster::mdim_read(dsn, "/gridT/glamt")
  lon3 <- matrix(r, nrow = 3605, ncol = 4320, byrow = TRUE)
  al_gdal_clear(o)

  cat("tabularberg agrees with pizzarr:", isTRUE(all.equal(lon1, lon2)), "\n")
  cat("gdalraster agrees with pizzarr: ", isTRUE(all.equal(lon1, lon3)), "\n")

  ## Virtual chunks: one 226 x 226 chunk of GOES-16, held in NOAA's bucket.
  ## tabularberg and GDAL read it. pizzarr 0.2.2's own IcechunkStore does not,
  ## even with the bucket authorised ("error fetching virtual reference").
  ## GDAL may warn about a 403 when it first looks at the prefix; the open
  ## still succeeds.
  o <- al_open(org, "goes-16-subscription")
  name <- "ABI-L2-MCMIPF/post-2023-04-19/CMI_C01"
  s <- tabularberg::ic_session_readonly(al_tabularberg(o), branch = "main")
  a <- pizzarr::zarr_open_array(tabularberg::ic_pizzarr_store(s), path = name)
  one <- pizzarr::slice
  v1 <- drop(a$get_item(list(one(50074, 50074), one(2713, 2938),
                             one(2713, 2938)))$data)
  r <- gdalraster::mdim_read(al_gdal(o), paste0("/", name),
                             start = c(50073, 2712, 2712),
                             count = c(1, 226, 226))
  al_gdal_clear(o)
  v2 <- matrix(r, 226, 226, byrow = TRUE)
  cat("GOES-16 chunk, range", range(v1), "- gdalraster agrees with tabularberg:",
      isTRUE(all.equal(v1, v2)), "\n")
}

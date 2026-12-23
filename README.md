# arraylake

Enumerate the Arraylake repositories an account can see, from R, and hand
them to Icechunk-capable readers.

This is an unofficial client. It uses web API routes read from the Python
client, which are not documented as a public API and may change.

## Installation

```r
# install.packages("pak")
pak::pak("hypertidy/arraylake.r")
```

Reading data needs an Icechunk-capable reader. The pizzarr helpers need the
r-universe build:

```r
install.packages("pizzarr",
  repos = c("https://zarr-developers.r-universe.dev", "https://cloud.r-project.org"))
```

## Authentication

Either set `ARRAYLAKE_TOKEN` to an API key, or log in once with the Python
client and let this package read the cached login:

```bash
pip install arraylake
arraylake auth login
```

The cached login is short-lived and is not refreshed from R. If requests
start failing with HTTP 401, run `arraylake repo list <org>` and try again.

## What you can list

Only organisations you belong to can be listed. A repository in another
organisation can be opened by name if its visibility allows, but there is no
route here for searching Marketplace listings. In practice the catalogue is
your own organisation: every Marketplace subscription appears in it as a
repository.

## Example

```r
library(arraylake)

org <- al_orgs()[1]

## where each repo lives and how it is authorised (no secrets)
cat_tab <- al_catalogue(org)
cat_tab[, c("name", "uri", "method", "region", "listing", "provider")]

## server-side schema, one row per group, without reading any data
walk <- do.call(rbind, lapply(cat_tab$name[cat_tab$opened],
                              function(n) al_walk(org, n)))
walk[walk$vars > 0, ]
sum(walk$tb)

## open with pizzarr
o <- al_open(org, cat_tab$name[1])
g <- pizzarr::zarr_open_group(al_pizzarr_store(o))
g$tree()
```

## Access patterns

`al_catalogue()` reports the bucket's authorisation method. Four have been
seen:

| method | credentials returned | notes |
|---|---|---|
| `anonymous` | none | readable directly |
| `aws_customer_managed_role` | temporary keys, about an hour | AWS S3 |
| `r2_customer_managed_role` | temporary keys | needs the endpoint in `endpoint` |
| `hmac` | static keys, no session token | |

`al_setenv()` maps all four onto the standard `AWS_*` environment variables.
The object returned by `al_open()` contains those credentials, so do not
print or save it.

## Status

Experimental. Checked by hand against one account in December 2026.

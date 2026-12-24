# arraylake

[![check](https://github.com/hypertidy/arraylake.r/actions/workflows/check.yaml/badge.svg)](https://github.com/hypertidy/arraylake.r/actions/workflows/check.yaml)

Enumerate the Arraylake repositories an account can see, from R, and hand
them to Icechunk-capable readers.

This is an unofficial client. It uses web API routes read from the Python
client, which are not documented as a public API and may change.

## Installation

```r
# install.packages("pak")
pak::pak("hypertidy/arraylake.r")
```

Reading data needs an Icechunk-capable reader. The pizzarr helpers need its
`IcechunkStore`, which is not yet in a published build: neither CRAN nor
r-universe has it as of December 2026. Until the next pizzarr release, install
the branch used here, which needs a Rust toolchain:

```r
pak::pak("mdsumner/pizzarr@codecs-shuffle-zlib")
```

New to Icechunk? Start with
[Read a public Icechunk store from R, three ways](https://hypertidy.github.io/tabularberg/articles/three-readers.html),
which needs no login.

## Authentication

Either set `ARRAYLAKE_TOKEN` to an API key, or log in once with the Python
client and let this package read the cached login:

```bash
pip install arraylake
arraylake auth login
```

The cached login lasts about an hour. It is refreshed automatically with
the stored refresh token, and `al_refresh()` forces a refresh. Logins are kept
per endpoint, in the same files the Python client uses.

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
al_unsetenv()  # restore your own AWS_* variables
```

## Longer examples

Scripts that read live repositories are installed with the package, in
`system.file("examples", package = "arraylake")`. They assume your first
organisation is subscribed to the listing used.
The article
[One repository, three engines](https://hypertidy.github.io/arraylake.r/articles/engines.html)
shows their output.

| script | shows |
|---|---|
| `engines.R` | the same array opened with pizzarr, tabularberg and gdalraster (GDAL >= 3.14), including S3 keys, custom endpoints and virtual chunks |
| `eorca12-casey.R` | sea ice around Casey station, from the eORCA12 grid with its 2D coordinates `glamt` and `gphit` |
| `casey-amsr2.R` | the same area against AMSR2 satellite sea ice from a public Icechunk store; see the [article](https://hypertidy.github.io/arraylake.r/articles/sea-ice.html) |
| `goes16.R` | a full disc of GOES-16 band 1, from virtual chunks in NOAA's bucket |

pizzarr 0.2.2 cannot read the GOES-16 virtual chunks through its own
`IcechunkStore`, so `al_pizzarr_store()` opens that repository but does not
read its imagery. Use tabularberg or GDAL for it.

## Access patterns

`al_catalogue()` reports the bucket's authorisation method. Four have been
seen:

| method | credentials returned | notes |
|---|---|---|
| `anonymous` | none | readable directly |
| `aws_customer_managed_role` | temporary keys, about an hour | AWS S3 |
| `r2_customer_managed_role` | temporary keys | needs the endpoint in `endpoint` |
| `hmac` | static keys, no session token | |

`al_setenv()` maps all four onto the standard `AWS_*` environment variables,
replacing any you have set; `al_unsetenv()` puts yours back.
The object returned by `al_open()` contains those credentials, so do not
print or save it.

## Status

Experimental. Checked by hand against one account in December 2026.

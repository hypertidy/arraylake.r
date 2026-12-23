# One time step of GOES-16 band 1 (blue, 0.47 um), read with tabularberg. The
# repository holds only references: the pixels are virtual chunks in NOAA's
# netCDF files in s3://noaa-goes16/.
#
# Casey station is not in this image and cannot be. GOES-16 sits over 75.2W
# and Casey is at 110.5E, on the far side of the planet. The script works that
# out, then marks Palmer Station, on the Antarctic Peninsula, which is in view.
# For Casey, see eorca12-casey.R.

library(arraylake)
source(system.file("examples", "engines.R", package = "arraylake"))

## elevation of a geostationary satellite above the horizon, in degrees
elevation <- function(lon, lat, sat_lon) {
  g <- acos(cos(lat * pi / 180) * cos((lon - sat_lon) * pi / 180))
  atan2(cos(g) - 6378.137 / 42164.16, sin(g)) * 180 / pi
}
cat(sprintf("Casey seen from GOES-16:   %6.1f degrees\n",
            elevation(110.528, -66.282, -75.2)))
cat(sprintf("Casey seen from Himawari-9:%6.1f degrees\n",
            elevation(110.528, -66.282, 140.7)))
cat(sprintf("Palmer seen from GOES-16:  %6.1f degrees\n",
            elevation(-64.053, -64.774, -75.2)))

o <- al_open(al_orgs()[1], "goes-16-subscription")
session <- tabularberg::ic_session_readonly(al_tabularberg(o), branch = "main")
group <- "ABI-L2-MCMIPF/post-2023-04-19/"

## zero-based step; 50073 is near midday under the satellite
step <- 50073

## A full disc is 24 x 24 chunks. ic_get_many() fetches them concurrently, in
## seconds; GDAL reads them one after another, in minutes.
tile <- expand.grid(x = 0:23, y = 0:23)
raws <- tabularberg::ic_get_many(
  session, sprintf("%sCMI_C01/c/%d/%d/%d", group, step, tile$y, tile$x))

## zlib, then byte shuffle (all low bytes, then all high bytes), then int16
decode <- function(z) {
  b <- memDecompress(z, "gzip")
  readBin(c(matrix(b, 2, byrow = TRUE)), "integer", length(b) / 2, size = 2,
          endian = "little")
}
v <- matrix(NA_real_, 5424, 5424)  # [x, y]
for (n in seq_along(raws)) {
  if (is.null(raws[[n]])) next     # a missing chunk is all fill
  v[tile$x[n] * 226 + 1:226, tile$y[n] * 226 + 1:226] <- decode(raws[[n]])
}

## the packing attributes, and the time of this scan
meta <- jsonlite::fromJSON(rawToChar(
  tabularberg::ic_get(session, paste0(group, "CMI_C01/zarr.json"))))
t <- pizzarr::zarr_open_array(tabularberg::ic_pizzarr_store(session),
                              path = paste0(group, "t"))
t <- t$get_item(list(pizzarr::slice(step + 1, step + 1)))$data
time <- as.POSIXct("2000-01-01 12:00", tz = "UTC") + as.vector(t)

## packed integers; -1 is fill (off the disc)
v[v < 0] <- NA
v <- v * meta$attributes$scale_factor + meta$attributes$add_offset
cat(sprintf("%s UTC: reflectance factor %.3f to %.3f, %.0f%% of pixels on disc\n",
            format(time, "%Y-%m-%d %H:%M"), min(v, na.rm = TRUE),
            max(v, na.rm = TRUE), 100 * mean(!is.na(v))))

## lon/lat to column and row on the GOES-R fixed grid (56 microradian pixels)
to_pixel <- function(lon, lat, lon0 = -75) {
  a <- 6378137
  b <- 6356752.31414
  H <- 35786023 + a
  l <- (lon - lon0) * pi / 180
  p <- atan((b / a)^2 * tan(lat * pi / 180))
  rc <- b / sqrt(1 - (1 - (b / a)^2) * cos(p)^2)
  sx <- H - rc * cos(p) * cos(l)
  sy <- -rc * cos(p) * sin(l)
  sz <- rc * sin(p)
  x <- asin(-sy / sqrt(sx^2 + sy^2 + sz^2))
  y <- atan(sz / sx)
  c(col = 2712.5 + x / 56e-6, row = 2712.5 - y / 56e-6)
}
palmer <- to_pixel(-64.053, -64.774)

## every fourth pixel is plenty for a plot; square root brightens the ocean
k <- seq(2, 5424, by = 4)
old <- par(mar = c(1, 1, 3, 1))
image(k, k, sqrt(pmin(v[k, rev(k)], 1)), col = grDevices::gray(0:255 / 255),
      zlim = c(0, 1), asp = 1, axes = FALSE, xlab = "", ylab = "", useRaster = TRUE,
      main = paste("GOES-16 band 1,", format(time, "%Y-%m-%d %H:%M UTC")))
px <- palmer[["col"]]
py <- 5425 - palmer[["row"]]
points(px, py, pch = 21, bg = "#eb6834", col = "white", cex = 1.4, lwd = 2)
segments(px + 60, py - 40, 4150, 330, col = "#52514e")
text(4150, 330, "Palmer Station", pos = 4)
par(old)

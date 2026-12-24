# Sea ice around Casey station, Antarctica, from the 1/12 degree eORCA12
# ocean model. The grid is curvilinear, so positions come from the 2D arrays
# gridT/glamt (longitude) and gridT/gphit (latitude), named in tree().

library(arraylake)

casey <- c(lon = 110.528, lat = -66.282)
o <- al_open(al_orgs()[1], "eorca12-era5v1-5d-subscription")
store <- al_pizzarr_store(o)
array <- function(name) {
  pizzarr::zarr_open_array(store, path = paste0("gridT/", name))
}
s <- pizzarr::slice

## a window of the grid, about 73S to 52S; i = 1 is near 73E
j <- s(700, 1300)
i <- s(1, 1000)
lon <- array("glamt")$get_item(list(j, i))$data
lat <- array("gphit")$get_item(list(j, i))$data
sea <- array("tmaskutil")$get_item(list(j, i))$data == 1

time <- array("time_counter")$as.array()
n <- length(time)
date <- as.Date(as.POSIXct(time[n], origin = "1900-01-01", tz = "UTC"))
ice <- drop(array("siconc")$get_item(list(s(n, n), j, i))$data)
sst <- drop(array("tos_con")$get_item(list(s(n, n), j, i))$data)
al_unsetenv()

## nearest ocean cell to the station
rad <- pi / 180
km <- 6371 * acos(pmin(1, sin(lat * rad) * sin(casey[["lat"]] * rad) +
  cos(lat * rad) * cos(casey[["lat"]] * rad) * cos((lon - casey[["lon"]]) * rad)))
km[!sea] <- NA
at <- which.min(km)
cat(sprintf(
  "%s: nearest ocean cell %.4f, %.4f (%.1f km), ice fraction %.2f, SST %.2f C\n",
  date, lon[at], lat[at], km[at], ice[at], sst[at]))

## azimuthal equal area centred on the station, in km
laea <- function(lon, lat) {
  l <- (lon - casey[["lon"]]) * rad
  p <- lat * rad
  p0 <- casey[["lat"]] * rad
  k <- 6371 * sqrt(2 / (1 + sin(p0) * sin(p) + cos(p0) * cos(p) * cos(l)))
  list(x = k * cos(p) * sin(l),
       y = k * (cos(p0) * sin(p) - sin(p0) * cos(p) * cos(l)))
}

## draw each cell as a polygon, with corners midway between cell centres
xy <- laea(lon, lat)
corner <- function(m) {
  a <- nrow(m)
  b <- ncol(m)
  (m[-a, -b] + m[-1, -b] + m[-a, -1] + m[-1, -1]) / 4
}
cx <- corner(xy$x)
cy <- corner(xy$y)
quad <- function(m) {
  a <- nrow(m)
  b <- ncol(m)
  rbind(c(m[-a, -b]), c(m[-1, -b]), c(m[-1, -1]), c(m[-a, -1]), NA)
}
inner <- function(m) c(m[2:(nrow(m) - 1), 2:(ncol(m) - 1)])
half <- 400
keep <- inner(abs(xy$x) < half * 1.1 & abs(xy$y) < half * 1.1)

pal <- grDevices::colorRampPalette(c("#0d366b", "#2a78d6", "#cde2fb"))(100)
col <- pal[pmin(100, floor(inner(ice) * 100) + 1)]
col[!inner(sea)] <- "#c3c2b7"

old <- par(mar = c(4, 4, 3, 1))
layout(matrix(1:2, 1), widths = c(6, 1.3))
plot(NA, xlim = c(-half, half), ylim = c(-half, half), asp = 1,
     xaxs = "i", yaxs = "i", las = 1,
     xlab = "km east of Casey", ylab = "km north of Casey",
     main = paste("Sea ice around Casey station,", date))
polygon(quad(cx)[, keep], quad(cy)[, keep], col = col[keep], border = col[keep])
points(0, 0, pch = 21, bg = "#eb6834", col = "white", cex = 1.6, lwd = 2)
text(0, 0, "Casey", pos = 1, offset = 0.8, font = 2)
par(mar = c(4, 1, 3, 3.5))
image(1, seq(0, 1, length.out = 100), matrix(1:100, 1), col = pal,
      axes = FALSE, xlab = "", ylab = "")
axis(4, las = 1)
mtext("Ice fraction", side = 3, line = 0.5, cex = 0.8)
layout(1)
par(old)

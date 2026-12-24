# Sea ice around Casey station, Antarctica: the eORCA12 model against AMSR2
# satellite observations, over the same five days.
#
# Model:     NOC eORCA12 (ERA5 forced), an Arraylake repository. Needs a login.
# Satellite: University of Bremen ASI AMSR2 v5.4, 3.125 km daily, a public
#            Icechunk store of references into Bremen's netCDF files.
#
# Needs pizzarr with IcechunkStore, tabularberg, and gdalraster (for PROJ).

## ---- model ----
library(arraylake)
casey <- c(lon = 110.528, lat = -66.282)

o <- al_open(al_orgs()[1], "eorca12-era5v1-5d-subscription")
store <- al_pizzarr_store(o)
s <- pizzarr::slice
j <- s(700, 1300)   # a window of the grid that includes Casey
i <- s(200, 800)
read <- function(name, ...) {
  a <- pizzarr::zarr_open_array(store, path = paste0("gridT/", name))
  drop(a$get_item(list(...))$data)
}
lon <- read("glamt", j, i)
lat <- read("gphit", j, i)
sea <- read("tmaskutil", j, i) == 1

# each time step is a mean over 5 days, labelled with the middle
time <- pizzarr::zarr_open_array(store, path = "gridT/time_counter")$as.array()
middle <- as.Date(as.POSIXct(time, origin = "1900-01-01", tz = "UTC"))
n <- which(middle == as.Date("2026-10-15"))
model <- read("siconc", s(n, n), j, i)
model[!sea] <- NA
al_unsetenv()
days <- middle[n] + -2:2
days

## ---- satellite ----
library(tabularberg)
amsr2 <- "https://data.source.coop/ausantarctic/ausantarctic-scratch/seaice/asi-amsr2-v5.4-daily-south/icechunk"
repo <- ic_repo_open(amsr2, authorize = "https://data.seaice.uni-bremen.de/")
session <- ic_session_readonly(repo, branch = "main")
coord <- function(name) {
  pizzarr::zarr_open_array(ic_pizzarr_store(session), path = name)$as.array()
}
x <- coord("x")
y <- coord("y")
step <- match(days, as.Date("1970-01-01") + coord("time"))

# where the model cells and the station are, on the satellite's grid
to_xy <- function(lon, lat) {
  gdalraster::transform_xy(cbind(c(lon), c(lat)), "EPSG:4326", "EPSG:3976")
}
xy <- to_xy(lon, lat)
at <- to_xy(casey[["lon"]], casey[["lat"]])
half <- 400e3
near <- abs(y - at[2]) < half * 1.5
rows <- which(near)

## ---- fetch ----
# The source files are compressed one row at a time, so every row is a separate
# request. Ask for a few at once: the server refuses hundreds together.
decode <- function(raw) {
  b <- as.vector(matrix(memDecompress(raw, "gzip"), 4, byrow = TRUE))
  readBin(b, "double", length(x), size = 4, endian = "little")
}
read_day <- function(step) {
  keys <- sprintf("z/c/%d/%d/0", step - 1L, rows - 1L)
  batches <- split(keys, (seq_along(keys) - 1) %/% 20)
  raws <- do.call(c, lapply(unname(batches), function(k) ic_get_many(session, k)))
  t(vapply(raws, decode, numeric(length(x)), USE.NAMES = FALSE)) / 100
}
took <- system.time(ice <- lapply(step, read_day))[["elapsed"]]
cat(length(step) * length(rows), "requests in", round(took), "seconds\n")
ice <- Reduce(`+`, ice) / length(ice)   # missing on any day is missing

## ---- compare ----
# the satellite pixel that contains each model cell's centre
row <- findInterval(xy[, 2], y - 3125 / 2) - rows[1] + 1
col <- findInterval(xy[, 1], x - 3125 / 2)
ok <- row >= 1 & row <= length(rows) & col >= 1 & col <= length(x)
satellite <- model * NA
satellite[ok] <- ice[cbind(row, col)[ok, ]]

# distances from the station in km, with north up
turn <- atan2(at[1], at[2])
dx <- (xy[, 1] * cos(turn) - xy[, 2] * sin(turn)) / 1000
dy <- (xy[, 1] * sin(turn) + xy[, 2] * cos(turn) - sqrt(sum(at^2))) / 1000
inside <- abs(dx) < half / 1000 & abs(dy) < half / 1000
both <- inside & !is.na(model) & !is.na(satellite)
d <- (model - satellite)[both]
c(cells = sum(both), model = mean(model[both]), satellite = mean(satellite[both]),
  difference = mean(d), rmse = sqrt(mean(d^2)),
  correlation = cor(model[both], satellite[both])) |> round(2)

## ---- map ----
corner <- function(v) {
  m <- matrix(v, nrow(lon))
  a <- nrow(m)
  b <- ncol(m)
  (m[-a, -b] + m[-1, -b] + m[-a, -1] + m[-1, -1]) / 4
}
quad <- function(m) {
  a <- nrow(m)
  b <- ncol(m)
  rbind(c(m[-a, -b]), c(m[-1, -b]), c(m[-1, -1]), c(m[-a, -1]), NA)
}
inner <- function(v) {
  m <- matrix(v, nrow(lon))
  c(m[2:(nrow(m) - 1), 2:(ncol(m) - 1)])
}
px <- quad(corner(dx))
py <- quad(corner(dy))
keep <- inner(abs(dx) < 450 & abs(dy) < 450)

panel <- function(v, pal, lim, title) {
  v <- inner(v)
  k <- pmin(pmax(floor((v - lim[1]) / diff(lim) * length(pal)) + 1, 1), length(pal))
  col <- ifelse(is.na(v), "#e4e3dc", pal[k])      # no value
  col[!inner(sea)] <- "#a9a89f"                   # model land
  plot(NA, xlim = c(-400, 400), ylim = c(-400, 400), asp = 1, xaxs = "i",
       yaxs = "i", las = 1, xlab = "km east of Casey", ylab = "", main = title)
  polygon(px[, keep], py[, keep], col = col[keep], border = col[keep])
  points(0, 0, pch = 21, bg = "#eb6834", col = "white", cex = 1.5, lwd = 2)
  text(0, 0, "Casey", pos = 1, offset = 0.8, font = 2)
  box()
}
key <- function(pal, lim, label) {
  image(seq(lim[1], lim[2], length.out = length(pal)), 1, matrix(seq_along(pal)),
        col = pal, axes = FALSE, xlab = "", ylab = "")
  axis(1)
  mtext(label, side = 3, line = 0.3, cex = 0.8)
}
blues <- colorRampPalette(c("#0d366b", "#2a78d6", "#cde2fb"))(100)
diverging <- colorRampPalette(
  c("#7a1f1e", "#e34948", "#f0efec", "#2a78d6", "#0d366b"))(101)

old <- par(no.readonly = TRUE)
layout(matrix(c(1, 2, 3, 4, 4, 5), 2, byrow = TRUE), heights = c(5, 1.1))
par(mar = c(4, 3.5, 2.5, 1))
panel(model, blues, c(0, 1), "Model (eORCA12)")
panel(satellite, blues, c(0, 1), "Satellite (AMSR2)")
panel(model - satellite, diverging, c(-1, 1), "Model minus satellite")
par(mar = c(2.5, 12, 1.8, 12))
key(blues, c(0, 1), "Ice fraction")
par(mar = c(2.5, 5, 1.8, 3))
key(diverging, c(-1, 1), "Less ice in model  |  more ice in model")
par(old)

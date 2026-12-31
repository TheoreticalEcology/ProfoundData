# Creates the package logo (man/figures/logo.svg) and the favicons of the website (pkgdown/favicon).
# Run from the package folder, with the path of the PROFOUND database (version 0.3) in the
# environment variable PROFOUND_DB:
#   Rscript data-raw/logo.R
# Needs DBI, RSQLite, rmarkdown (only for the font), rsvg, systemfonts and textshaping. Last run with
# R 4.6.2, rsvg 2.7.0, systemfonts 1.3.2 and textshaping 1.0.5 on Windows.
#
# Motif: a forest site with the devices that measure the data in the database: flux tower, weather station
#   with rain gauge, girth tapes on the trees, soil probe and satellite (all schematic). The heights of
#   the trees are from randomly drawn beeches and spruces of the stand at Kroof in 1997 (relative scale);
#   positions and species mix are chosen by eye. The soil layers are bounded by smoothed time series
#   from Soro, 2000 to 2003: gross primary production, temperature and precipitation, each scaled to
#   its range.
# Font: Lato Bold (Lukasz Dziedzic, SIL Open Font License 1.1), taken from the installed package
#   rmarkdown and converted to paths, so that the logo does not need the font.

logoFile <- "man/figures/logo.svg"
faviconDir <- "pkgdown/favicon"

sky <- "#E9E6D3"; border <- "#4B5A3C"; ink <- "#3B342C"; pale <- "#F3ECDA"; contour <- "#EFE8D6"
grass <- "#A9A45F"; layers <- c("#C79F56", "#AD7148", "#5D4030")
beech <- "#8C9A55"; spruce <- "#55683F"; stem <- "#6B5540"; farCrown <- "#B9C2A0"; farStem <- "#B5AE92"
panel <- "#6F8078"

## Data ----------------------------------------------------------------------

stopifnot(file.exists(Sys.getenv("PROFOUND_DB")))
con <- DBI::dbConnect(RSQLite::SQLite(), Sys.getenv("PROFOUND_DB"), flags = RSQLite::SQLITE_RO)
trees <- DBI::dbGetQuery(con, "select species_id, height1_m from TREE_13 where year = 1997 and
  species_id in ('fasy', 'piab') order by record_id")
flux <- DBI::dbGetQuery(con, "select avg(gppDtVutRef_umolCO2m2s1) gpp from FLUX_21
  where year between 2000 and 2003 group by year, mo, day order by year, mo, day")
climate <- DBI::dbGetQuery(con, "select tmean_degC, p_mm from CLIMATE_LOCAL_21
  where year between 2000 and 2003 order by date")
DBI::dbDisconnect(con)

set.seed(8)                                    # chosen by eye
pick <- function(species, n) {
  z <- trees[trees$species_id == species, ]
  z[sample(nrow(z), n), ]
}
front <- rbind(pick("fasy", 7), pick("piab", 4))[c(1, 2, 8, 3, 9, 4, 5, 10, 6, 11, 7), ]
back <- trees[sample(nrow(trees), 12), ]

# daily values smoothed with a Gaussian window of 45 days and scaled to 0 to 1
window <- dnorm(seq(-2.5, 2.5, length.out = 45))
smoothed <- function(v) {
  v <- as.numeric(stats::filter(v, window / sum(window), circular = TRUE))
  v <- approx(seq_along(v), v, n = 200)$y
  (v - min(v)) / diff(range(v))
}

## SVG elements --------------------------------------------------------------

n1 <- function(x) formatC(x, format = "f", digits = 1, drop0trailing = TRUE)
line <- function(x, y) paste0("M", paste(n1(x), n1(y), collapse = "L"))
element <- function(tag, ...) {
  a <- list(...)
  paste0("<", tag, paste0(" ", gsub("_", "-", names(a)), '="', a, '"', collapse = ""), "/>")
}
polygon <- function(x, y, fill, ...) element("path", d = paste0(line(x, y), "Z"), fill = fill, ...)
stroke <- function(x, y, col, width) element("path", d = line(x, y), fill = "none", stroke = col,
  stroke_width = width, stroke_linecap = "round", stroke_linejoin = "round")
# one rectangle for each element of x and y
rect <- function(x, y, width, height, fill = pale, stroke_width = 5, rx = 0) mapply(function(x, y)
  element("rect", x = x, y = y, width = width, height = height, rx = rx, fill = fill, stroke = ink, stroke_width = stroke_width), n1(x), n1(y))
hexagon <- function(scale) {
  a <- pi / 2 + 0:5 * pi / 3
  paste0(line(433 + scale * 500 * cos(a), 500 - scale * 500 * sin(a)), "Z")
}

# motif clipped to the hexagon (866 x 1000) with the border on top; square = TRUE adds margins for favicons
writeSVG <- function(file, motif, borderWidth = 0.05, square = FALSE) writeLines(c(
  sprintf('<svg xmlns="http://www.w3.org/2000/svg" viewBox="%s">', if (square) "-67 0 1000 1000" else "0 0 866 1000"),
  sprintf('<clipPath id="hex"><path d="%s"/></clipPath>', hexagon(0.97)),
  element("path", d = hexagon(1), fill = border), '<g clip-path="url(#hex)">',
  element("path", d = hexagon(1), fill = sky), motif, "</g>",
  element("path", d = paste0(hexagon(1), hexagon(1 - borderWidth)), fill = border, fill_rule = "evenodd"), "</svg>"), file)

# text as one path, centred at x and scaled to the given width
textPath <- function(text, x, y, width, fill) {
  font <- system.file("rmd/h/bootstrap/css/fonts/LatoBold.ttf", package = "rmarkdown", mustWork = TRUE)
  s <- textshaping::shape_text(text, path = font, size = 200, res = 72)$shape
  g <- do.call(rbind, lapply(seq_len(nrow(s)), function(i) {
    o <- systemfonts::glyph_outline(s$index[i], path = font, size = 200, tolerance = 0.3)
    data.frame(x = o$x + s$x_offset[i], y = o$y, id = paste(i, o$contour))
  }))
  k <- width / diff(range(g$x))
  g$x <- (g$x - mean(range(g$x))) * k + x
  element("path", d = paste0(vapply(split(g, g$id), function(p) line(p$x, y - p$y * k), ""), "Z", collapse = ""), fill = fill)
}

## Forest and soil -------------------------------------------------------------

# tree of height h (px) at x on the ground y
tree <- function(x, y, h, species, crown, stem, seed) {
  w <- max(5, h / 38)
  trunk <- polygon(x + c(-w, w, w / 2, -w / 2), y - c(0, 0, 0.8, 0.8) * h, stem)
  if (species == "piab") {
    s <- 0:6 / 6
    cx <- 0.155 * h * c(rbind(0.72 * s[-7], s[-1]))
    cy <- y - h + 0.82 * h * c(rbind(s[-7], s[-1] + 0.015))
    return(c(trunk, polygon(x + c(cx, -rev(cx)), c(cy, rev(cy)), crown, stroke = crown, stroke_width = 5, stroke_linejoin = "round")))
  }
  set.seed(seed)
  a <- seq(0, 2 * pi, length.out = 49)[-49]
  r <- 1 + 0.06 * (sin(5 * a + runif(1, 0, 6)) + 0.6 * sin(8 * a + runif(1, 0, 6)))
  c(trunk, polygon(x + 0.19 * h * r * cos(a), y - 0.66 * h + 0.34 * h * r * sin(a), crown))
}
frontX <- seq(75, 791, length.out = 11)       # places 3, 4, 8 and 10 are free for the devices
forest <- c(
  unlist(Map(function(x, i) tree(x, 500, 10.5 * back$height1_m[i], back$species_id[i], farCrown, farStem, i),
             seq(40, 826, length.out = 12), 1:12)),
  unlist(lapply(c(1, 2, 5, 6, 7, 9, 11), function(i) tree(frontX[i], 505, 9.408 * front$height1_m[i],
    front$species_id[i], if (front$species_id[i] == "piab") spruce else beech, stem, 20 + i))))

# layer from the time series v (0 to 1) down to the lower corner
soilX <- seq(0, 866, length.out = 200)
layer <- function(v, y, amplitude, fill, width = 5) c(
  polygon(c(0, soilX, 866), c(1000, y - amplitude * v, 1000), fill), stroke(soilX, y - amplitude * v, contour, width))
grassLayer <- polygon(c(0, 866, 866, 0), c(500, 500, 1000, 1000), grass)

## Devices -------------------------------------------------------------------

# lattice tower with boom, sonic anemometer (left) and gas analyser (right)
tower <- function(x, top, w = 15) {
  y <- seq(502, top, length.out = 12)
  c(stroke(x - c(w, w), c(502, top), ink, 7), stroke(x + c(w, w), c(502, top), ink, 7),
    unlist(lapply(1:11, function(i) stroke(x + w * (-1)^i * c(1, -1, 1), y[c(i, i + 1, i + 1)], ink, 4))),
    stroke(x + c(-24, 24), c(top, top), ink, 8), stroke(c(x, x), top - c(0, 52), ink, 6),
    stroke(x + c(-62, 32), top - c(30, 30), ink, 6), stroke(x + c(-62, -62), top - c(30, 46), ink, 5),
    stroke(x + c(-76, -76, -48, -48), top - c(66, 48, 48, 66), ink, 5), stroke(x + c(32, 32), top - c(24, 44), ink, 15))
}
# mast with cup anemometer and radiation shield, next to a rain gauge
weatherStation <- function(x, top) c(
  stroke(c(x, x), c(502, top), ink, 7), stroke(x + c(-26, 26), c(top, top), ink, 5),
  element("circle", cx = x - 28, cy = top, r = 9, fill = ink), element("circle", cx = x + 28, cy = top, r = 9, fill = ink),
  rect(x + 4, top + c(30, 42, 54), 28, 8, stroke_width = 3, rx = 3),
  polygon(x + c(-52, -24, -29, -47), 502 - c(48, 48, 0, 0), pale, stroke = ink, stroke_width = 5))
soilProbe <- function(x, y) c(stroke(c(x, x), c(492, max(y)), ink, 7), rect(x - 15, 472, 30, 26, rx = 4), rect(x - 17, y - 8, 34, 16, rx = 7))
satellite <- function(x, y) c(sprintf('<g transform="translate(%s %s) rotate(-18)">', x, y),
  rect(c(-66, 24), -13, 42, 26, fill = panel), stroke(c(-24, 24), c(0, 0), ink, 6), rect(-16, -20, 32, 40, rx = 4), "</g>")

## Logo ----------------------------------------------------------------------

gpp <- smoothed(flux$gpp)
dir.create(dirname(logoFile), recursive = TRUE, showWarnings = FALSE)
writeSVG(logoFile, c(
  satellite(330, 175), forest, tower(562, 185),
  rect(frontX[c(5, 6, 9)] - 10, 462, 20, 10, stroke_width = 3, rx = 2),          # girth tapes
  grassLayer, layer(gpp, 612, 92, layers[1]), layer(smoothed(climate$tmean_degC), 675, 55, layers[2]),
  layer(smoothed(climate$p_mm), 726, 34, layers[3]),
  weatherStation(262, 382), soilProbe(720, c(560, 625, 690)), textPath("ProfoundData", 433, 815, 500, pale)))

## Favicons: only trees and gross primary production; file names as expected by pkgdown -----

dir.create(faviconDir, recursive = TRUE, showWarnings = FALSE)
favicon <- function(name) file.path(faviconDir, name)
writeSVG(favicon("favicon.svg"), borderWidth = 0.09, square = TRUE, motif = c(
  tree(215, 565, 440, "fasy", beech, stem, 24), tree(650, 565, 440, "fasy", beech, stem, 26), tree(433, 565, 490, "piab", spruce, stem),
  polygon(c(0, 866, 866, 0), c(555, 555, 1000, 1000), grass), layer(gpp, 760, 150, layers[1], 22),
  polygon(c(0, 866, 866, 0), c(800, 800, 1000, 1000), layers[3])))
rsvg::rsvg_png(favicon("favicon.svg"), favicon("favicon-96x96.png"), height = 96)
rsvg::rsvg_png(favicon("favicon.svg"), favicon("apple-touch-icon.png"), height = 180)

# an ICO file is a 22 byte header followed by a PNG
png <- rsvg::rsvg_png(favicon("favicon.svg"), height = 48)
con <- file(favicon("favicon.ico"), "wb")
writeBin(c(0L, 1L, 1L), con, size = 2, endian = "little")
writeBin(as.raw(c(48, 48, 0, 0)), con)                         # width and height
writeBin(c(1L, 32L), con, size = 2, endian = "little")
writeBin(c(length(png), 22L), con, size = 4, endian = "little")
writeBin(png, con)
close(con)

writeLines('{"name": "ProfoundData", "icons": [{"src": "favicon-96x96.png", "sizes": "96x96", "type": "image/png"}]}',
           favicon("site.webmanifest"))

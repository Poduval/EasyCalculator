# Draws the hex sticker and the website favicons.
# Run from the package root: Rscript dev/make_logo.R
# Needs ragg, magick and jsonlite (not package dependencies).

library(grid)

navy <- "#0B1F3A"
teal <- "#0F6E78"
saffron <- "#FF9F1C"
green <- "#2FBF71"
white <- "#FFFFFF"
font <- "Avenir Next"

# All positions are in pixels of a 518 x 600 canvas, y measured from the top.
box <- function(x, y, w, h, r, fill) {
  # the corner radius has to be a length, not a position, so convert it
  px <- convertWidth(unit(1, "native"), "bigpts", valueOnly = TRUE)
  grid.roundrect(
    x + w / 2,
    600 - y - h / 2,
    w,
    h,
    r = unit(r * px, "bigpts"),
    default.units = "native",
    gp = gpar(fill = fill, col = NA)
  )
}

label <- function(
  text,
  x,
  y,
  size,
  col,
  scale,
  face = "bold",
  just = "centre"
) {
  grid.text(
    text,
    x,
    600 - y,
    just = just,
    default.units = "native",
    # size is in canvas pixels; scale turns it into points on this device
    gp = gpar(
      fontsize = size * scale,
      col = col,
      fontface = face,
      fontfamily = font
    )
  )
}

hexagon <- function(inset, ...) {
  angle <- seq(-90, 270, by = 60) * pi / 180
  radius <- 300 - inset
  grid.path(
    259 + radius * cos(angle[-7]),
    300 - radius * sin(angle[-7]),
    default.units = "native",
    gp = gpar(...)
  )
}

calculator <- function(scale) {
  # soft shadow, then the body
  box(169, 98, 196, 266, 28, "#00000040")
  box(161, 88, 196, 266, 28, white)

  # screen
  box(179, 106, 160, 68, 14, navy)
  label("₹", 319, 141, 52, saffron, scale, just = "right")
  box(196, 130, 44, 7, 3.5, green)
  box(196, 146, 66, 7, 3.5, "#FFFFFF55")

  # keys: 4 columns x 3 rows, the last column holds + and a tall = key
  x <- 179 + 0:3 * 42
  y <- 190 + 0:2 * 50
  for (i in x[1:3]) {
    for (j in y) {
      box(i, j, 34, 40, 9, "#D8E3EC")
    }
  }
  box(x[4], y[1], 34, 40, 9, green)
  box(x[4], y[2], 34, 90, 9, saffron)

  # + on the green key, = on the saffron key
  box(x[4] + 8, y[1] + 18, 18, 4, 2, white)
  box(x[4] + 15, y[1] + 11, 4, 18, 2, white)
  box(x[4] + 8, y[2] + 37, 18, 5, 2, white)
  box(x[4] + 8, y[2] + 49, 18, 5, 2, white)
}

# `name = FALSE` gives the favicon version: the text is unreadable when tiny,
# so only the calculator is kept, and drawn larger.
draw <- function(scale, name = TRUE) {
  pushViewport(viewport(xscale = c(0, 518), yscale = c(0, 600)))

  # background: navy edge fading to a teal glow, built from nested hexagons
  shades <- colorRampPalette(c(navy, teal))(80)
  for (i in seq_along(shades)) {
    inset <- (i - 1) * 3
    hexagon(inset, col = NA, fill = shades[i])
  }
  hexagon(11, col = saffron, fill = NA, lwd = 14 * scale * 96 / 72)

  if (name) {
    calculator(scale)
    # two colours on one line: measure both words, then centre the pair
    width <- function(word) {
      grob <- textGrob(
        word,
        gp = gpar(fontsize = 60 * scale, fontface = "bold", fontfamily = font)
      )
      convertWidth(grobWidth(grob), "native", valueOnly = TRUE)
    }
    left <- 259 - (width("Easy") + width("Calculator")) / 2
    label("Easy", left, 420, 60, white, scale, just = "left")
    label(
      "Calculator",
      left + width("Easy"),
      420,
      60,
      saffron,
      scale,
      just = "left"
    )
    label("INCOME TAX  \u2022  GST", 259, 474, 23, "#BFE3E0", scale)
  } else {
    # enlarge the calculator (centre 259, 221) about the middle of the hexagon
    zoom <- 1.45
    pushViewport(viewport(
      x = unit(259 + zoom * (259 - 259), "native"),
      y = unit(300 - zoom * (300 - 221), "native"),
      width = zoom,
      height = zoom,
      xscale = c(0, 518),
      yscale = c(0, 600)
    ))
    calculator(scale * zoom)
    popViewport()
  }
  popViewport()
}

# PNG of the sticker, `width` pixels wide
png_logo <- function(file, width, name = TRUE) {
  ragg::agg_png(
    file,
    width = width,
    height = round(width * 600 / 518),
    res = 72,
    background = "transparent"
  )
  draw(width / 518, name)
  invisible(dev.off())
}

png_logo("man/figures/logo.png", 480)
png_logo("dev/logo.png", 1036)

# Favicons: square, with transparent (or white, for phones) padding
png_logo(master <- tempfile(fileext = ".png"), 1036, name = FALSE)
square <- function(size, background = "none", pad = 1) {
  magick::image_read(master) |>
    magick::image_resize(paste0("x", round(size * pad))) |>
    magick::image_background("none") |>
    magick::image_extent(paste0(size, "x", size), color = background) |>
    magick::image_background(background)
}
save <- function(image, file) {
  magick::image_write(image, file.path("pkgdown/favicon", file))
}

save(square(96), "favicon-96x96.png")
save(square(180, "white", 0.9), "apple-touch-icon.png")
# "maskable" icons are cropped to a circle, so keep a wide margin
save(square(192, "white", 0.78), "web-app-manifest-192x192.png")
save(square(512, "white", 0.78), "web-app-manifest-512x512.png")
magick::image_write(
  magick::image_join(square(48), square(32), square(16)),
  "pkgdown/favicon/favicon.ico",
  format = "ico"
)

# the SVG favicon wraps a PNG, so no cairo/svglite is needed
png_logo(small <- tempfile(fileext = ".png"), 259, name = FALSE)
data <- jsonlite::base64_enc(readBin(small, "raw", file.size(small)))
writeLines(
  sprintf(
    paste0(
      '<svg xmlns="http://www.w3.org/2000/svg" width="518" height="600" ',
      'viewBox="0 0 518 600"><image width="518" height="600" ',
      'href="data:image/png;base64,%s"/></svg>'
    ),
    gsub("\n", "", data)
  ),
  "pkgdown/favicon/favicon.svg"
)

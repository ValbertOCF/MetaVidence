## Background of the macOS .dmg window: the app on the left, Applications on
## the right, an arrow between them and the instruction above. Run once on
## Windows (magick + Segoe UI) from the repository root; the PNGs are committed
## and build_mac.R joins them into one Retina .tiff with tiffutil.
##   Rscript desktop/dmg_background.R
## The icon positions in build_mac.R (pj$build$dmg$contents) must match the
## ones here: window 540x380 points, icons of 100 points centred at
## (140, 185) and (400, 185).
library(magick)
s <- 2                                # drawn at 2x, then halved for the 1x copy
w <- 540 * s; h <- 380 * s

bg <- image_blank(w, h, "#f7f8fa") |>
  image_composite(image_resize(image_read("gradient:#e6eef9-#f7f8fa"), paste0(w, "x", h, "!")))

centred <- function(img, text, size, y, color, weight = 400) {
  t <- image_trim(image_annotate(image_blank(size * 40, size * 2, "none"), text, size = size,
                                 font = "Segoe UI", weight = weight, color = color,
                                 location = paste0("+0+", round(size * 0.3))))
  image_composite(img, t, offset = sprintf("+%d+%d", round((w - image_info(t)$width) / 2), y))
}
bg <- centred(bg, "Drag MetaVidence to Applications", 19 * s, 42 * s, "#0d1726", 700)
bg <- centred(bg, "Arraste o MetaVidence para a pasta Aplicativos", 13 * s, 72 * s, "#5b6a83")

## Arrow from the app to Applications, in the brand blue.
bg <- image_draw(bg, antialias = TRUE)
y <- 185 * s; x0 <- 212 * s; x1 <- 322 * s; head <- 16 * s
segments(x0, y, x1 - head * 0.6, y, col = "#1769e0", lwd = 5 * s, lend = "round")
polygon(c(x1 - head, x1, x1 - head), c(y - head * 0.75, y, y + head * 0.75),
        col = "#1769e0", border = NA)
invisible(dev.off())

dir.create("desktop/dmg", showWarnings = FALSE)
image_write(bg, "desktop/dmg/background@2x.png", format = "png")
image_write(image_resize(bg, "540x380!"), "desktop/dmg/background.png", format = "png")
print(image_info(c(image_read("desktop/dmg/background.png"), image_read("desktop/dmg/background@2x.png"))))

# Render at 3x for smooth contours and type. Run from the repository root.
library(grid)
library(ragg)
face <- function(name) {
  fonts <- systemfonts::system_fonts()
  font <- fonts[fonts$name == name, ]
  list(font$path[1], font$index[1])
}
systemfonts::register_font("Tide", plain = face("Baskerville-SemiBold"),
                           italic = face("Baskerville-SemiBoldItalic"))
agg_png(commandArgs(TRUE)[1], 3600, 4170, res = 216, background = "transparent")
pushViewport(viewport(xscale = c(0, 1200), yscale = c(1390, 0)))
hex <- function(inset, fill, edge = NA, width = 1) {
  s <- 1 - inset / 580
  polygonGrob(600 + s * c(0, 580, 580, 0, -580, -580),
              695 + s * c(-670, -335, 335, 670, 335, -335),
              default.units = "native", gp = gpar(fill = fill, col = edge, lwd = width))
}
sea <- "#96d4c8"
ink <- "#e0e9e3"
grid.draw(hex(0, "#0c222e"))
grid.draw(hex(7, linearGradient(c("#5996a6", sea, ink), x2 = .35, y2 = 1)))
field <- hex(34, linearGradient(c("#071c2a", "#0c222e", "#143943"), x2 = 0, y2 = 1))
grid.draw(field)
pushViewport(viewport(xscale = c(0, 1200), yscale = c(1390, 0), clip = field))
x <- seq(0, 1200, 2)
wave <- function(y, colour, width) {
  grid.lines(x, y, default.units = "native", gp = gpar(col = colour, lwd = width))
}
bell <- function(center, scale) exp(-((x - center) / scale)^2)
crest <- function(t) {
  497 + 207*t + 80*bell(299 - 110*t, 229) - (206 - 92*t)*bell(772 + 150*t, 207 + 45*t)
}
for (i in -10:11) {
  t <- i/12
  colour <- if (i == 0) ink else adjustcolor(sea, alpha.f = .9*exp(-abs(t)*2.2))
  wave(crest(t), colour, if (i == 0) 8 else 5)
}
for (t in seq(0, 1, length.out = 17)) {
  wave(1055 + 353*t + 68*bell(345 + 210*t, 210) - 124*bell(967 - 170*t, 247),
       adjustcolor("#78becd", alpha.f = .22 + .42*t), 4)
}
# A point on the brightest strand, with a warm reflection on the lines below.
px <- 696
py <- crest(0)[x == px]
disc <- function(r, fill) grid.circle(px, py, r, default.units = "native",
                                      gp = gpar(fill = fill, col = NA))
disc(201, radialGradient(c("#ffb143eb", "#ffa74380", "#ffac481f", "#ffac4800"),
                         stops = c(0, .24, .62, 1)))
disc(43, "#e8a652")
disc(34, radialGradient(c("#fffbe2", "#ffdf97")))
popViewport()
grid.draw(hex(52, NA, sea, 3))
word <- function(label, face, colour) {
  textGrob(label, just = c("left", "bottom"),
           gp = gpar(fontfamily = "Tide", fontface = face, fontsize = 148, col = colour))
}
main <- word("MANTRA", 1, ink)
lite <- word("lite", 3, sea)
left <- unit(.5, "npc") - (grobWidth(main) + grobWidth(lite) + unit(10, "pt"))/2
baseline <- unit(875, "native")
grid.draw(editGrob(main, x = left, y = baseline))
grid.draw(editGrob(lite, x = left + grobWidth(main) + unit(10, "pt"), y = baseline))
invisible(dev.off())

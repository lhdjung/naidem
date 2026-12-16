# This script draws man/figures/logo.png; run from the package root. The
# letters are Linux Libertine Display, an open font, turned into outlines, so
# the logo renders the same anywhere; only drawing it needs the font installed.
#
# The logo is the printout of median_print() for a vector of five equal values
# and two NAs: the sorted vector twice, once with the NAs lowest and once with
# them highest, a box around the central column, and the known values that the
# NAs could shift into the centre shaded in median_print()'s yellow. Two NAs
# shade three cells in each row, six in all, and they spell the name: "nai"
# above, "dem" below, so it reads like two lines of text. The NAs are red, as
# tibbles print them, and the two plain cells at the ends of each row are known
# values that can't reach the centre. The rows are worked out as
# median_print() does it, and median2() confirms the median is known.
pkgload::load_all(quiet = TRUE)

family <- "Linux Libertine Display O"
stopifnot(family %in% systemfonts::system_fonts()$family)
font <- systemfonts::match_fonts(family)

night <- "#1b2233"
border <- "#5b7fb5"
cream <- "#f3ead8"
shade <- "#ffe08a" # median_print()'s shading
red <- "#f0605d"

pts <- function(x, y) paste(sprintf("%.1f,%.1f", x, y), collapse = " ")
hexs <- pts(
  c(260, 511.1, 511.1, 260, 8.9, 8.9),
  c(10, 155, 445, 590, 445, 155)
)

# Text as glyph outlines, horizontally centred on x by its ink. The baseline
# is at y, or with centre = TRUE the ink is centred on y instead.
glyphs <- function(text, x, y, size, fill, centre = FALSE) {
  shape <- systemfonts::shape_string(
    text,
    path = font$path,
    index = font$index,
    size = size
  )$shape
  o <- systemfonts::glyph_outline(shape$index, font$path, font$index, size)
  o$x <- o$x + shape$x_offset[o$glyph]
  o$x <- o$x - mean(range(o$x)) + x
  o$y <- y - o$y + if (centre) mean(range(o$y)) else 0
  d <- vapply(
    split(o, list(o$glyph, o$contour), drop = TRUE),
    function(c) paste0("M", gsub(" ", " L", pts(c$x, c$y)), "Z"),
    ""
  )
  sprintf('<path d="%s" fill="%s"/>', paste(d, collapse = " "), fill)
}

ink_top <- function(ch) {
  index <- systemfonts::shape_string(
    ch,
    path = font$path,
    index = font$index
  )$shape$index
  max(systemfonts::glyph_outline(index, font$path, font$index, 100)$y) / 100
}

# The two rows of median_print()
x <- c(7, 7, 7, 7, 7, NA, NA)
n <- length(x)
known <- sort(x)
nna <- n - length(known)
central <- (n + 1) %/% 2
region <- seq(max(1, central - nna), min(length(known), central))
rows <- list(c(rep(NA, nna), known), c(known, rep(NA, nna)))
shaded <- list(seq_len(n) %in% (region + nna), seq_len(n) %in% region)
stopifnot(median2(x) == 7, sum(unlist(shaded)) == 6)
letters <- split(strsplit("naidem", "")[[1]], rep(1:2, each = 3))

# Seven columns span the hex's full width, the outer cells just clear of the
# border. The cells are taller than wide, and the rows stand a little further
# apart than the columns.
pitch <- 69
cell <- 57
height <- 100
pitch_y <- height + pitch - cell + 5
cx <- 260 + (seq_len(n) - central) * pitch
cy <- 300 + c(-1, 1) * pitch_y / 2

# All letters share one baseline. Centring the x-height in the cell leaves the
# ascenders of i and d riding high, centring the ascenders sinks the short
# letters, so the baseline sits halfway between the two.
letter_size <- 62
drop <- (ink_top("x") / 2 + ink_top("d") / 2) / 2 * letter_size

tile <- function(i, y, style) {
  sprintf(
    '<rect x="%.1f" y="%.1f" width="%g" height="%g" rx="%.1f" %s/>',
    cx[i] - cell / 2,
    y - height / 2,
    cell,
    height,
    cell / 9,
    style
  )
}

row <- function(r) {
  s <- shaded[[r]]
  miss <- is.na(rows[[r]])
  c(
    tile(which(s), cy[r], sprintf('fill="%s"', shade)),
    tile(
      which(!miss & !s),
      cy[r],
      sprintf('fill="none" stroke="%s" stroke-width="3.5"', cream)
    ),
    tile(
      which(miss),
      cy[r],
      sprintf(
        'fill="none" stroke="%s" stroke-width="3.5" stroke-dasharray="8 6"',
        red
      )
    ),
    unlist(Map(glyphs, letters[[r]], cx[s], cy[r] + drop, letter_size, night)),
    unlist(Map(
      glyphs,
      "NA",
      cx[miss],
      cy[r],
      letter_size * 0.46,
      red,
      centre = TRUE
    ))
  )
}

# The box around the central column, as median_print() draws it. It runs midway
# between the shaded cells inside it and the outlined ones beside it.
box <- sprintf(
  paste(
    '<rect x="%.1f" y="%.1f" width="%g" height="%g" rx="4" fill="none"',
    'stroke="%s" stroke-width="5"/>'
  ),
  260 - pitch / 2 + 1,
  300 - pitch_y - 8,
  pitch - 2,
  2 * pitch_y + 16,
  cream
)

svg <- c(
  paste(
    '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 520 600"',
    'width="520" height="600">'
  ),
  "<defs>",
  sprintf('<clipPath id="hex"><polygon points="%s"/></clipPath>', hexs),
  "</defs>",
  '<g clip-path="url(#hex)">',
  sprintf('<rect width="520" height="600" fill="%s"/>', night),
  row(1),
  row(2),
  box,
  "</g>",
  sprintf(
    paste(
      '<polygon points="%s" fill="none" stroke="%s" stroke-width="16"',
      'stroke-linejoin="round"/>'
    ),
    hexs,
    border
  ),
  "</svg>"
)

# Write logo to disk: logo.png at the size of usethis::use_logo(), which ships
# with the package, and logo-large.png for print, which .Rbuildignore keeps out
svg_path <- tempfile(fileext = ".svg")
writeLines(svg, svg_path)
rsvg::rsvg_png(svg_path, "man/figures/logo.png", width = 240)
rsvg::rsvg_png(svg_path, "man/figures/logo-large.png", width = 1040)

################################################################################
# merge_example_figures.R — Assemble the worked-example figures
#
# The journal asks for one file per figure with all panels merged. The worked
# examples are drawn as slides (figs/slide_0XX.png); this script tiles them into
# figs/example_absolute.png (2 x 2) and figs/example_relative.png (1 x 2) and
# labels the panels a, b, c, d.
################################################################################

library(magick)

tile <- function(slides, ncol, out) {
  imgs <- image_read(file.path("figs", sprintf("slide_%03d.png", slides)))
  # Stray marks in the last rows of the slides are cut off and replaced by white
  size <- image_info(imgs)[1, ]
  imgs <- image_crop(imgs, sprintf("%dx%d+0+0", size$width, size$height - 40L), repage = TRUE)
  imgs <- image_extent(imgs, sprintf("%dx%d", size$width, size$height),
                       gravity = "north", color = "white")
  for (i in seq_along(slides)) {
    imgs[i] <- image_annotate(imgs[i], letters[i], font = "Arial", weight = 700,
                              size = 130, gravity = "northwest", location = "+25+0")
  }
  rows <- split(seq_along(slides), ceiling(seq_along(slides) / ncol))
  strips <- lapply(rows, function(i) image_append(imgs[i]))
  merged <- image_append(do.call(c, strips), stack = TRUE)
  image_write(merged, file.path("figs", out), format = "png")
  message("Wrote figs/", out)
}

tile(5:8,   ncol = 2, out = "example_absolute.png")
tile(10:11, ncol = 2, out = "example_relative.png")

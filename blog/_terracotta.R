## Terracotta style for the figures of the blog posts.
##
## Sourced by a hidden setup chunk of each post with figures:
##
##   ```{r}
##   #| include: false
##   source("../_terracotta.R")
##   ```
##
## Every ggplot printed by a chunk is then drawn twice, with the light and the dark variants of
## the terracotta theme (R package terracotta, from ~/projects/work/graphical-style/terracotta).
## A figure chunk must have the option `renderings: [light, dark]`, so that the page shows the
## rendering that matches its colour mode. The code of the posts thus stays plain ggplot2 code:
## - the terracotta theme is added below the theme elements set by the plot, which are kept, but
##   a complete theme in the plot (theme_void(), etc.) would be replaced: set its elements
##   instead (and the specific ones, e.g. panel.grid.major rather than panel.grid);
## - colours that must follow the mode are taken from the theme in the aesthetics:
##   aes(colour = from_theme(paper)), from_theme(ink) or from_theme(accent); the default palettes
##   of the colour and fill scales come from the theme too (no scale needed);
## - patchwork compositions get the theme with `&`, which replaces their own theme elements.
##
## Thumbnails of the listings: save_thumbnail() writes the light and dark versions of a plot in
## blog/posts/thumbnails/<slug>-light.png and <slug>-dark.png (from a hidden chunk); the post
## gives the light one as its `image`, and _thumbnails.html (included in every page) shows the
## dark one in dark mode.
library(ggplot2)
library(terracotta)

#' Prints a ggplot in the light and dark modes of the terracotta theme
#'
#' @param x a ggplot or a patchwork.
#' @param options the chunk options (unused).
#' @param ... unused.
#' @returns an empty output, invisibly: the figures are recorded by the graphics device.
#' @noRd
knit_print_terracotta <- function(x, options, ...) {
  for (mode in c("light", "dark")) {
    if (inherits(x, "patchwork")) {
      print(x & theme_terracotta(mode))
    } else {
      print(x + theme_terracotta(mode) + x$theme)
    }
  }
  invisible(knitr::asis_output(""))
}
registerS3method("knit_print", "ggplot", knit_print_terracotta,
  envir = asNamespace("knitr")
)

#' Saves the thumbnail of a post in the light and dark modes of the terracotta theme
#'
#' @param plot a ggplot.
#' @param slug the name of the post, used for the file names.
#' @param width,height the size of the thumbnail, in inches.
#' @param dpi its resolution.
#' @returns the paths of the two files, invisibly.
#' @noRd
save_thumbnail <- function(plot, slug, width = 2.8, height = 2.1, dpi = 200) {
  files <- file.path("thumbnails", sprintf("%s-%s.png", slug, c("light", "dark")))
  for (k in 1:2) {
    mode <- c("light", "dark")[k]
    ggsave(files[k], plot + theme_terracotta(mode, grid = "none") + plot$theme,
      width = width, height = height, dpi = dpi, device = ragg::agg_png
    )
  }
  invisible(files)
}

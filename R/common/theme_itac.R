# theme_itac.R -- shared publication figure style for the ITAC papers
#
# Matches the look the manuscripts were typeset against: recessive grid, no top
# or right spine, CVD-safe blue/orange accents, 300 dpi PNG plus a vector PDF
# of identical geometry for the journal.

suppressPackageStartupMessages({
  library(ggplot2)
  library(systemfonts)
  library(grid)
  library(patchwork)
})

# Figures are set in the manuscript's typeface so they read as part of the
# document rather than as output pasted into it. Liberation Serif is metrically
# identical to Times New Roman and is the standard substitute on Linux; opened
# on a machine that has the real font, the text is indistinguishable.
ITAC_FONT <- if ("Liberation Serif" %in% systemfonts::system_fonts()$family)
  "Liberation Serif" else "serif"

ITAC_BLUE   <- "#3B6FB6"
ITAC_ORANGE <- "#E1701A"
ITAC_GRAY   <- "#8A8F98"
ITAC_DARK   <- "#2A2E35"
ITAC_GRID   <- "#E3E5E8"

# Make every geom that draws text (geom_text, geom_label, annotate) default to
# the same family, otherwise the panel text is serif and the labels are not.
set_itac_geom_fonts <- function() {
  for (g in c("text", "label")) {
    try(ggplot2::update_geom_defaults(g, list(family = ITAC_FONT)), silent = TRUE)
  }
}

theme_itac <- function(base_size = 9, base_family = ITAC_FONT) {
  theme_minimal(base_size = base_size, base_family = base_family) +
    theme(
      panel.grid.major = element_line(colour = ITAC_GRID, linewidth = 0.22),
      panel.grid.minor = element_blank(),
      panel.background = element_rect(fill = "white", colour = NA),
      plot.background  = element_rect(fill = "white", colour = NA),
      axis.line        = element_line(colour = ITAC_DARK, linewidth = 0.3),
      axis.ticks       = element_line(colour = ITAC_DARK, linewidth = 0.3),
      axis.text        = element_text(colour = ITAC_DARK),
      # Figures carry no title. The caption states what the figure shows, and a
      # title on the panel repeats it in a second place that the typesetter does
      # not control. Blanking it here means a stray ggtitle() cannot reintroduce
      # one; save_fig() checks as well, so it fails rather than shipping quietly.
      plot.title       = element_blank(),
      legend.key.size  = unit(9, "pt"),
      legend.text      = element_text(size = base_size - 1.5),
      legend.background = element_blank(),
      legend.margin    = margin(0, 0, 0, 0)
    )
}

# Write both raster and vector versions of a figure at the same geometry.
save_fig <- function(plot, stem, width, height, dir = "outputs/figures", dpi = 300) {
  # Figures carry no title: the caption states what the figure shows, and a
  # title on the panel duplicates it somewhere the typesetter does not control.
  # Refuse to write one rather than leave it to be removed later.
  titled <- tryCatch({
    lb <- plot$labels
    pt <- if (!is.null(plot$patches)) plot$patches$annotation$title else NULL
    !is.null(lb$title) || !is.null(pt)
  }, error = function(e) FALSE)
  if (isTRUE(titled)) {
    stop("figure '", stem, "' has a plot title. Figures carry no title here; ",
         "the caption in the manuscript says what the figure shows.")
  }
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  ggsave(file.path(dir, paste0(stem, ".png")), plot,
         width = width, height = height, dpi = dpi, bg = "white")
  ggsave(file.path(dir, paste0(stem, ".pdf")), plot,
         width = width, height = height, device = cairo_pdf, bg = "white")
  invisible(file.path(dir, stem))
}

set_itac_geom_fonts()

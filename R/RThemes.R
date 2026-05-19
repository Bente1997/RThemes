#' @importFrom extrafont loadfonts
NULL

# This makes ggplot() available to the user when they load your package
#' @import ggplot2
#' @export
ggplot2::ggplot

# Internal Palettes (Available to your functions, but don't clutter the user's workspace)
palette_blue <- c("#090982", "#D12E60", "#A3BE8C", "#EBCB8B", "#88C0D0", "#B48EAD")
palette_red <- c("#BE1622", "#304367", "#A3BE8C", "#EBCB8B", "#88C0D0", "#B48EAD")

#' Neat theme for ggplot2 plots.
#' @param transparent Logical. If TRUE, removes background fills.
#' @return An R theme to be used with ggplot2 plots.
#' @export
theme_neat <- function(
    transparent = TRUE,
    main_font = NULL
) {

  if (is.null(main_font)) {

    is_html <- knitr::is_html_output()

    is_latex <- knitr::is_latex_output()

    main_font <- if (interactive() || is_html || is_latex) {
      "Roboto"
    } else {
      "sans"
    }
  }

  if (.Platform$OS.type == "windows" && main_font == "Roboto") {
    extrafont::loadfonts(device = "win", quiet = TRUE)
  }

  bg_color <- if (transparent) "transparent" else "white"

  ggplot2::theme_minimal(base_size = 12, base_family = main_font) %+replace%
    ggplot2::theme(
      plot.title = ggtext::element_markdown(
        face = "bold", size = 16, hjust = 0,
        color = "#111111", margin = ggplot2::margin(b = 8),
        family = main_font
      ),
      plot.subtitle = ggtext::element_markdown(
        size = 11, hjust = 0, color = "#666666",
        margin = ggplot2::margin(b = 15), family = main_font
      ),
      axis.title.x = ggtext::element_markdown(
        size = 10, color = "#666666",
        margin = ggplot2::margin(t = 12), family = main_font
      ),
      axis.title.y = ggtext::element_markdown(
        size = 10, color = "#555555",
        angle = 90, margin = ggplot2::margin(r = 12), family = main_font
      ),
      axis.text = ggtext::element_markdown(
        color = "#555555", size = 9, family = main_font
      ),
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.box = "vertical",
      legend.title.align = 0.5,
      legend.title = ggtext::element_markdown(
        size = 9, color = "#444444",
        family = main_font, margin = ggplot2::margin(b = 5, r = 12)
      ),
      legend.text = ggtext::element_markdown(
        size = 9, color = "#555555", family = main_font
      ),
      legend.key = ggplot2::element_blank(),
      axis.line = ggplot2::element_line(color = "#222222", linewidth = 0.4),
      axis.ticks = ggplot2::element_line(color = "#222222", linewidth = 0.4),
      plot.background = ggplot2::element_rect(fill = bg_color, color = NA),
      panel.background = ggplot2::element_rect(fill = bg_color, color = NA),
      legend.background = ggplot2::element_rect(fill = bg_color, color = NA),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(color = "#ebebeb", linewidth = 0.3),
      plot.margin = ggplot2::margin(t = 1, r = 1, b = 1, l = 1, unit = "cm"),
      plot.caption = ggtext::element_markdown(
        size = 8, color = "#999999", hjust = 1,
        margin = ggplot2::margin(t = 15), family = main_font
      )
    )
}

#' Blue scale fill for neat theme
#' @param ... Arguments passed to scale_fill_manual
#' @export
scale_fill_blue <- function(...) {
  ggplot2::scale_fill_manual(values = palette_blue, ...)
}

#' Blue scale color for neat theme
#' @param ... Arguments passed to scale_color_manual
#' @export
scale_color_blue <- function(...) {
  ggplot2::scale_color_manual(values = palette_blue, ...)
}


#' Red scale fill for neat theme
#' @param ... Arguments passed to scale_fill_manual
#' @export
scale_fill_red <- function(...) {
  ggplot2::scale_fill_manual(values = palette_red, ...)
}

#' Red scale color for neat theme
#' @param ... Arguments passed to scale_color_manual
#' @export
scale_color_red <- function(...) {
  ggplot2::scale_color_manual(values = palette_red, ...)
}




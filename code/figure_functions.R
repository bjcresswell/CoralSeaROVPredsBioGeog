# Panels for the combined effect size + trend figures (abundance and richness)

# Density of the posterior slope for one predictor (left-hand column)
effect_density_panel <- function(mod, term, pal, ylab, label, bottom = FALSE) {
  draws <- mod |>
    tidybayes::gather_draws(`^b_.*`, regex = TRUE) |>
    dplyr::filter(.variable == paste0("b_scale", term))

  p <- ggplot(draws, aes(x = .value, y = ylab)) +
    geom_vline(xintercept = 0, lty = 11) +
    tidybayes::stat_halfeye(
      aes(fill = after_stat(ggdist::cut_cdf_qi(cdf,
                                               .width = c(0.8, 0.95, 1),
                                               labels = scales::percent_format()))),
      .width = c(0.8, 0.95), point_interval = "median_qi",
      slab_colour = "black", slab_linewidth = 0.5, point_size = 2) +
    theme_bjc() +
    scale_fill_manual(values = pal) +
    scale_y_discrete(name = ylab, position = "left", expand = c(0.08, 0)) +
    annotate(geom = "text", label = label, x = 0.31, y = 1.8,
             colour = "black", size = 2, family = "sans", hjust = 0) +
    scale_x_continuous(breaks = c(-0.5, 0, 0.5), limits = c(-0.85, 0.55),
                       minor_breaks = NULL, expand = c(0, 0)) +
    theme(axis.title.y = element_text(colour = "black", size = 7, angle = 90, vjust = 0),
          # set once: restoring a blanked element would lose the theme's margins
          axis.title.x = if (bottom) element_text(colour = "black", size = 7) else element_blank(),
          axis.text.x = if (bottom) element_text(colour = "black", size = 7) else element_blank(),
          axis.text.y = element_blank()) +
    guides(fill = "none")

  if (bottom) {
    p <- p + labs(x = "Scaled effect distribution")
  }
  p
}


# Expected value across the observed range of one predictor (right-hand column)
trend_panel <- function(mod, data, var, colour, ylim, ybreaks, bottom = FALSE) {
  grid <- stats::setNames(list(modelr::seq_range(data[[var]], n = 100)), var)

  p <- mod |>
    emmeans::emmeans(stats::reformulate(var), type = "link", epred = TRUE, at = grid) |>
    emmeans::regrid() |>
    tidybayes::gather_emmeans_draws() |>
    dplyr::as_tibble() |>
    ggplot(aes(x = .data[[var]], y = .value)) +
    geom_line(aes(group = .draw), colour = colour, alpha = 0.1) +
    tidybayes::stat_lineribbon(colour = "black", linewidth = 0.4,
                               point_interval = "median_hdci", .width = 0.0001, alpha = 1) +
    theme_bjc() +
    scale_y_continuous(expand = c(0, 0.1), limits = ylim, breaks = ybreaks,
                       position = "right", minor_breaks = NULL) +
    theme(axis.title.y = element_blank(),
          axis.text.y = element_text(colour = "black", size = 7),
          axis.title.x = if (bottom) element_text(colour = "black", size = 7) else element_blank(),
          axis.text.x = element_text(colour = "black", size = 7),
          plot.background = element_rect(fill = "white", colour = "white"),
          legend.position = "none")

  if (bottom) {
    p <- p + labs(x = "Predictor variable units")
  }
  p
}


# Densities on the left, trends on the right, rotated y label on the far right
combine_effect_figure <- function(densities, trends, ylabel) {
  # Stack with `/` (not wrap_plots) so rows stay aligned across the two columns
  left <- Reduce(`/`, densities)
  right <- Reduce(`/`, trends) +
    patchwork::plot_annotation(
      theme = theme(plot.margin = margin(5.5, 40, 5.5, 5.5))) &  # extra room on right
    theme(plot.margin = margin(5.5, 5.5, 5.5, 5.5))

  right_ylabel <- grid::textGrob(ylabel, rot = -90,
                                 gp = grid::gpar(fontsize = 7), just = "centre")

  full <- (left | right) | patchwork::wrap_elements(panel = right_ylabel)
  full + patchwork::plot_layout(widths = c(1, 1.8, 0.15))
}

########################################
# Contrast data
########################################
prepare_model_implied_contrasts = function(model_output, model_key) {
  imap_dfr(OUTCOME_LABELS, function(outcome_label, outcome_key) {
    model_output$binom[[outcome_key]]$default[[model_key]]$expected_contrasts %>%
      mutate(Outcome = outcome_label)
  }) %>%
    mutate(
      Outcome = factor(Outcome, levels = unname(OUTCOME_LABELS)),
      facet = factor(facet, levels = PAPER_FIGURE_FACET_ORDER),
      site = factor(site, levels = PAPER_FIGURE_SITE_ORDER)
    )
}

########################################
# Facet labels
########################################
build_contrast_facet_labels = function() {
  tibble(
    Outcome = rep(unname(OUTCOME_LABELS), each = length(PAPER_FIGURE_FACET_ORDER)),
    facet = rep(PAPER_FIGURE_FACET_ORDER, times = length(OUTCOME_LABELS)),
    label = PAPER_FIGURE_FACET_LABELS
  ) %>%
    mutate(
      Outcome = factor(Outcome, levels = unname(OUTCOME_LABELS)),
      facet = factor(facet, levels = PAPER_FIGURE_FACET_ORDER)
    )
}

########################################
# Model-implied contrast figure
########################################
plot_model_implied_contrast = function(contrast_draws) {
  contrast_summary = contrast_draws %>%
    group_by(Outcome, facet, site) %>%
    median_hdi(diff, .width = PAPER_FIGURE_INTERVAL) %>%
    ungroup()

  ggplot(
    contrast_draws,
    aes(x = site, y = diff, fill = site)
  ) +
    # Draw the reference underneath the densities and summary intervals.
    geom_hline(
      yintercept = 0,
      linetype = "dashed",
      color = "grey30",
      linewidth = 0.4
    ) +
    stat_slab(
      aes(
        slab_fill = site,
        slab_color = site
      ),
      slab_alpha = 0.45,
      slab_linewidth = 0.45,
      scale = PAPER_FIGURE_SLAB_SCALE
    ) +
    geom_linerange(
      data = contrast_summary,
      aes(
        x = site,
        ymin = .lower,
        ymax = .upper
      ),
      inherit.aes = FALSE,
      color = "black",
      linewidth = 0.45,
      lineend = "round"
    ) +
    geom_point(
      data = contrast_summary,
      aes(x = site, y = diff, fill = site),
      inherit.aes = FALSE,
      shape = 22,
      color = "black",
      stroke = 0.5,
      size = 1.8
    ) +
    ggh4x::facet_nested(
      . ~ Outcome + facet,
      scales = "free_x",
      space = "free_x",
      axes = "x",
      nest_line = element_line(color = "grey55", linewidth = 0.35)
    ) +
    geom_text(
      data = build_contrast_facet_labels(),
      aes(x = -Inf, y = -Inf, label = label),
      inherit.aes = FALSE,
      hjust = -0.25,
      vjust = -0.6,
      size = 3.2,
      family = PAPER_FIGURE_FONT_FAMILY,
      fontface = "bold"
    ) +
    scale_y_continuous(
      # A probability difference of 0.01 is one percentage point.
      labels = scales::label_number(scale = 100, accuracy = 1),
      breaks = scales::breaks_pretty(n = 5)
    ) +
    scale_x_discrete(labels = PAPER_FIGURE_SITE_LABELS) +
    scale_color_manual(
      values = PAPER_FIGURE_SITE_COLORS,
      aesthetics = c("slab_color")
    ) +
    scale_fill_manual(
      values = PAPER_FIGURE_SITE_COLORS,
      aesthetics = c("point_fill", "slab_fill", "fill")
    ) +
    labs(
      x = NULL,
      y = "Post - pre difference (percentage points)"
    ) +
    theme_classic(base_size = 10, base_family = PAPER_FIGURE_FONT_FAMILY) +
    theme(
      legend.position = "none",
      # Avoid faint, subpixel strokes at the required 1200-pixel export width.
      axis.text = element_text(size = 9.5, color = "black"),
      axis.text.x = element_text(margin = margin(t = 5)),
      axis.title = element_text(size = 10, margin = margin(r = 7)),
      axis.line = element_line(color = "grey25", linewidth = 0.35),
      axis.ticks = element_line(color = "grey25", linewidth = 0.35),
      axis.ticks.length = grid::unit(2.5, "pt"),
      panel.grid.major.y = element_line(color = "grey87", linewidth = 0.3),
      panel.spacing.x = grid::unit(8, "pt"),
      plot.background = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA),
      panel.border = element_blank(),
      plot.margin = margin(5, 6, 5, 5),
      strip.placement = "outside",
      strip.text = element_text(
        size = 10,
        face = "bold",
        margin = margin(4, 2, 4, 2),
        lineheight = 1
      ),
      strip.background.x = element_rect(
        color = "grey55",
        fill = "white",
        linewidth = 0.35,
        linetype = "solid"
      ),
      strip.switch.pad.grid = grid::unit(1, "pt"),
      strip.switch.pad.wrap = grid::unit(1, "pt")
    )
}

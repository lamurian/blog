# Look of the lecture figures: the site's colours, from assets/css/tokens.css.
# It loads by itself when a chapter attaches ggplot2 (see .Rprofile), so the
# chapters show only code that readers need. Without it the plots are the same,
# in ggplot2's own style.
setHook(packageEvent("ggplot2", "attach"), function(...) {
  ink <- "#161c26"
  line <- "#dadbdb"
  accent <- "#0f7981"
  ggplot2::theme_set(
    ggplot2::theme_minimal(base_size = 14, base_family = "sans") +
      ggplot2::theme(
        text = ggplot2::element_text(colour = ink),
        axis.text = ggplot2::element_text(colour = "#484d54"),
        panel.grid.major = ggplot2::element_line(colour = line, linewidth = 0.3),
        panel.grid.minor = ggplot2::element_blank(),
        strip.text = ggplot2::element_text(colour = ink, face = "bold", hjust = 0),
        legend.position = "top",
        plot.background = ggplot2::element_blank(),
        # Room for the last label of the axis.
        plot.margin = ggplot2::margin(6, 18, 6, 6)
      )
  )
  ggplot2::update_geom_defaults("bar", list(fill = accent, colour = "white"))
  ggplot2::update_geom_defaults("point", list(colour = accent))
  ggplot2::update_geom_defaults("boxplot", list(colour = accent))
})

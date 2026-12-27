# Look of the lecture figures: the site's colours, from assets/css/tokens.css.
# It loads by itself when a chapter attaches ggplot2 (see .Rprofile), so the
# chapters show only code that readers need. Without it the plots are the same,
# in ggplot2's own style.
#
# Text is 13 or 14pt: at the figure width of _quarto.yml that is about 10px on a
# 390px phone and 21px on a wide screen. So axis, legend and panel labels and
# text drawn with geom_text() are one size, and a chapter sets none.
setHook(packageEvent("ggplot2", "attach"), function(...) {
  ink <- "#161c26"
  line <- "#dadbdb"
  accent <- "#0f7981"
  ggplot2::theme_set(
    ggplot2::theme_minimal(base_size = 14, base_family = "sans") +
      ggplot2::theme(
        text = ggplot2::element_text(colour = ink),
        axis.text = ggplot2::element_text(colour = "#484d54", size = 13),
        panel.grid.major = ggplot2::element_line(colour = line, linewidth = 0.3),
        panel.grid.minor = ggplot2::element_blank(),
        strip.text = ggplot2::element_text(
          colour = ink, face = "bold", hjust = 0, size = 13
        ),
        legend.text = ggplot2::element_text(size = 13),
        plot.title = ggplot2::element_text(size = 14, face = "bold"),
        plot.subtitle = ggplot2::element_text(size = 13),
        plot.caption = ggplot2::element_text(size = 13),
        legend.position = "top",
        plot.background = ggplot2::element_blank(),
        # Room for the last label of the axis.
        plot.margin = ggplot2::margin(6, 18, 6, 6)
      )
  )
  for (geom in c("text", "label")) {
    ggplot2::update_geom_defaults(geom, list(size = 13 / ggplot2::.pt))
  }
  ggplot2::update_geom_defaults("bar", list(fill = accent, colour = "white"))
  ggplot2::update_geom_defaults("point", list(colour = accent))
  ggplot2::update_geom_defaults("boxplot", list(colour = accent))
})

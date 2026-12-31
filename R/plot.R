# Společný vzhled grafů (ggplot2). Barvy: pevné pořadí kategorií, nikdy necyklovat.
PAL <- c(modra = "#257de0", oranzova = "#f47230", aqua = "#00b894", zluta = "#f2a600",
         magenta = "#ee7fac", zelena = "#008a17", fialova = "#6a4ce2", cervena = "#ec4647")
PAL_ROK <- c(`2024` = "#84b9f3", `2025` = "#338ced", `2026` = "#0e3d7e")       # sekvenční: starší světlejší
PAL_TYP <- c(GY8 = "#257de0", GY4 = "#f47230", GY6 = "#00b894", LYC = "#f2a600", ST1 = "#6a4ce2", ST2 = "#ee7fac", SEK = "#008a17")
INK <- "#191919"; INK2 <- "#666666"

theme_pz <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
                   panel.grid.major = ggplot2::element_line(colour = "#e7e7e7", linewidth = 0.3),
                   axis.line.x = ggplot2::element_line(colour = "#c2c2c2"), axis.ticks = ggplot2::element_blank(),
                   text = ggplot2::element_text(colour = INK), axis.text = ggplot2::element_text(colour = INK2),
                   axis.title = ggplot2::element_text(colour = INK2), plot.title = ggplot2::element_text(face = "bold", size = base_size + 1),
                   plot.subtitle = ggplot2::element_text(colour = INK2), plot.caption = ggplot2::element_text(colour = INK2, hjust = 0),
                   legend.position = "top", legend.justification = "left", legend.title = ggplot2::element_text(colour = INK2),
                   strip.text = ggplot2::element_text(face = "bold", hjust = 0), plot.title.position = "plot")
}

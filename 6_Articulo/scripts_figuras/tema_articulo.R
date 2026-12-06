# Tema común de las figuras del artículo (R, Python y Vensim usan los mismos valores)
# Letra: Palatino (TeX Gyre Pagella), la misma familia del texto del artículo.
library(ggplot2)
library(systemfonts)
# Con TeX Gyre Pagella instalada (TeX Live, Linux) se usa esa; si no, Palatino
# Linotype, que trae Windows. Las dos tienen las mismas medidas.
ruta_f <- "/usr/share/texmf/fonts/opentype/public/tex-gyre/"
if (file.exists(paste0(ruta_f, "texgyrepagella-regular.otf"))) {
  register_font("Pagella",
                plain = paste0(ruta_f, "texgyrepagella-regular.otf"),
                bold = paste0(ruta_f, "texgyrepagella-bold.otf"),
                italic = paste0(ruta_f, "texgyrepagella-italic.otf"),
                bolditalic = paste0(ruta_f, "texgyrepagella-bolditalic.otf"))
  FUENTE <- "Pagella"
} else {
  FUENTE <- "Palatino Linotype"
}
TINTA   <- "#1A1A1A"   # texto y datos observados
TINTA2  <- "#4D4D4D"   # números de los ejes
GRILLA  <- "#E3E3E3"
SOMBRA  <- "#EBEBEB"   # fases o tramos sombreados
PAL <- c(azul = "#1F5F9E", naranja = "#C8590B", verde = "#178F74",
         morado = "#8E3B8A", gris = "#8C8C8C", negro = TINTA)
ANCHO_COL <- 13.8      # cm, ancho de la columna de texto en el Word
DPI <- 600
LW  <- 0.55            # grosor de las líneas principales
tema <- theme_minimal(base_size = 8, base_family = FUENTE) +
  theme(text = element_text(colour = TINTA),
        axis.text = element_text(size = 7, colour = TINTA2),
        axis.title = element_text(size = 7.5, colour = TINTA),
        axis.title.y = element_text(margin = margin(r = 3)),
        axis.line = element_line(colour = TINTA2, linewidth = 0.3),
        axis.ticks = element_line(colour = TINTA2, linewidth = 0.3),
        axis.ticks.length = unit(2, "pt"),
        panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = GRILLA, linewidth = 0.25),
        panel.grid.minor = element_blank(),
        legend.position = "top", legend.justification = "left",
        legend.title = element_blank(),
        legend.text = element_text(size = 7, margin = margin(l = 2, r = 8)),
        legend.key.width = unit(16, "pt"), legend.key.height = unit(7, "pt"),
        legend.margin = margin(0, 0, 0, 0), legend.box.spacing = unit(1, "pt"),
        legend.spacing.x = unit(2, "pt"),
        plot.tag = element_text(size = 8, face = "bold"),
        plot.tag.position = c(0, 1),
        plot.margin = margin(4, 6, 2, 2))
num <- function(...) scales::label_number(big.mark = ".", decimal.mark = ",", style_negative = "minus", ...)
guardar <- function(p, nombre, alto_cm, ancho_cm = ANCHO_COL) {
  ggsave(file.path(CARPETA, nombre), p, width = ancho_cm, height = alto_cm,
         units = "cm", dpi = DPI, bg = "white", device = ragg::agg_png)
  cat("  guardado:", nombre, "\n")
}

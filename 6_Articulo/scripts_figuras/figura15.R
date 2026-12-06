# Se corre desde la carpeta raíz del repositorio (abrir Articulo-Simulacion.Rproj); guarda en 6_Articulo/figuras.
# Figura 15: respuesta al escalón de demanda con cambios de estructura (datos de la figura original, PySD)
invisible(lapply(c("dplyr", "ggplot2", "patchwork", "scales", "ragg", "systemfonts"), library, character.only = TRUE))
CARPETA <- "6_Articulo/figuras"
source("6_Articulo/scripts_figuras/tema_articulo.R")
tema_p <- tema + theme(plot.title = element_text(size = 7.5, face = "plain", hjust = 0, margin = margin(b = 2)))
d <- read.csv("6_Articulo/scripts_figuras/f15.csv", check.names = FALSE, encoding = "UTF-8")
NIV <- c("Estructura completa", "Sin B3 (φ = 0)", "B3 completo (φ = 1)",
         "Sin presión por ocupar galpones", "Percepción del precio de 26 semanas")
d$serie <- factor(d$serie, levels = NIV)
COLS <- setNames(c(TINTA, PAL[["naranja"]], PAL[["azul"]], PAL[["morado"]], PAL[["verde"]]), NIV)
LTS  <- setNames(c("solid", "solid", "solid", "1242", "42"), NIV)
LWS  <- setNames(c(0.7, LW, LW, LW, LW), NIV)
g <- function(df, t, ylab) {
  ggplot(df, aes(x, y, colour = serie, linetype = serie, linewidth = serie)) +
    geom_hline(yintercept = 0, colour = TINTA2, linewidth = 0.3) +
    geom_line(data = filter(df, serie != "Estructura completa")) +
    geom_line(data = filter(df, serie == "Estructura completa")) +
    scale_colour_manual(values = COLS, drop = FALSE) + scale_linetype_manual(values = LTS, drop = FALSE) +
    scale_linewidth_manual(values = LWS, drop = FALSE) +
    scale_x_continuous(breaks = seq(0, 10, 2), expand = c(0.01, 0)) +
    scale_y_continuous(labels = num()) +
    coord_cartesian(xlim = c(-0.3, 11)) +
    labs(x = "Años desde el escalón", y = ylab) + titulo(t) + tema_p
}
titulo <- function(t) labs(title = t)
p <- g(filter(d, panel == "a"), "(a) Precio de mercado", "Precio frente al inicial (%)") +
     g(filter(d, panel == "b"), "(b) Encasetamiento", "miles de pollitas/semana") +
     plot_layout(guides = "collect") &
     theme(legend.position = "bottom", legend.justification = "center", legend.box.spacing = unit(4, "pt"), legend.key.height = unit(6, "pt")) &
     guides(colour = guide_legend(nrow = 2), linetype = guide_legend(nrow = 2), linewidth = guide_legend(nrow = 2))
guardar(p, "fig15_estructura.png", 6.04)

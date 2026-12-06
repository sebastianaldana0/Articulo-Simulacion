# Se corre desde la carpeta raíz del repositorio (abrir Articulo-Simulacion.Rproj); guarda en 6_Articulo/figuras.
# Figura 12: calibración con PySD (valores tomados de la figura original) con el formato común
invisible(lapply(c("dplyr", "ggplot2", "patchwork", "scales", "ragg", "systemfonts"), library, character.only = TRUE))
CARPETA <- "6_Articulo/figuras"
source("6_Articulo/scripts_figuras/tema_articulo.R")
d <- read.csv("6_Articulo/scripts_figuras/f12.csv", encoding = "UTF-8", stringsAsFactors = FALSE, na.strings = "")
tema_p <- tema + theme(axis.title = element_text(size = 7), axis.text = element_text(size = 6.5),
                       plot.margin = margin(4, 5, 2, 2))
ylab_J <- expression("Error " * italic(J))

# (a) correlación de Spearman de cada parámetro con J; en el archivo: tipo = letra, base = subíndice, sub = clase
a <- d |> filter(panel == "a") |>
  transmute(letra = tipo, subi = ifelse(is.na(base), "", base), clase = sub, r = x, ypos = as.numeric(y)) |>
  arrange(ypos) |>
  mutate(etq = ifelse(subi == "", sprintf('"%s"', letra), sprintf('"%s"[%s]', letra, subi)),
         id = factor(seq_len(n()), levels = rev(seq_len(n()))),
         clase = factor(ifelse(clase == "K", "Clase K", "Clase S"), levels = c("Clase K", "Clase S")))
pa <- ggplot(a, aes(r, id, fill = clase)) +
  geom_col(width = 0.7) +
  geom_vline(xintercept = 0, colour = TINTA2, linewidth = 0.3) +
  scale_fill_manual(values = c(`Clase K` = PAL[["azul"]], `Clase S` = PAL[["gris"]])) +
  scale_y_discrete(labels = setNames(parse(text = a$etq), a$id)) +
  scale_x_continuous(breaks = c(-0.5, 0, 0.5), labels = num(), limits = c(-0.62, 0.95)) +
  labs(x = expression("Correlación con " * italic(J)), y = NULL) +
  tema_p + theme(legend.position = c(1, 0.02), legend.justification = c(1, 0),
                 legend.key.width = unit(7, "pt"), legend.key.height = unit(6, "pt"),
                 legend.text = element_text(size = 6.5, margin = margin(l = 2, r = 0)), legend.background = element_blank(),
                 panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = GRILLA, linewidth = 0.25),
                 axis.text.y = element_text(size = 7, colour = TINTA))

perfil <- function(k, xlab, ylab = NULL, logy = FALSE, xbreaks = waiver(), ybreaks = waiver()) {
  p <- d |> filter(panel == k, tipo == "perfil") |> mutate(y = as.numeric(y))
  cal <- d |> filter(panel == k, tipo == "calibrado") |> pull(x)
  g <- ggplot(p, aes(x, y)) +
    geom_vline(xintercept = cal, linetype = "42", colour = TINTA2, linewidth = 0.3) +
    geom_line(colour = PAL[["azul"]], linewidth = LW) +
    geom_point(colour = PAL[["azul"]], size = 0.7) +
    scale_x_continuous(breaks = xbreaks, labels = num()) +
    labs(x = xlab, y = ylab) + tema_p
  if (logy) g + scale_y_log10(breaks = c(10, 20, 40, 70), labels = num()) else g + scale_y_continuous(breaks = ybreaks, labels = num())
}
pb <- perfil("b", expression(lambda), ylab_J, xbreaks = c(0.5, 1, 1.5, 2))
pc <- perfil("c", expression("τ"[G] * " (semanas)"), logy = TRUE, xbreaks = c(10, 20))
pd <- perfil("d", expression("τ"[P] * " (semanas)"), xbreaks = c(25, 50))
pe <- perfil("e", expression("N"[max] * " (miles)"), ylab_J, xbreaks = c(5, 10), ybreaks = seq(9.8, 10.6, 0.2))
pf <- perfil("f", "γ (1/semana)", xbreaks = c(0, 0.1, 0.2, 0.3))
g <- d |> filter(panel == "g") |> mutate(y = as.numeric(y))
pg <- ggplot(g, aes(x, y)) +
  geom_point(colour = PAL[["azul"]], size = 0.35, alpha = 0.45, stroke = 0) +
  annotate("segment", x = 11.5, xend = 5.9, y = 9.75, yend = 9.78, colour = TINTA2, linewidth = 0.3) +
  annotate("text", x = 12, y = 9.75, label = "9,76", hjust = 0, size = 2.2, family = FUENTE) +
  annotate("segment", x = 31, xend = 24.3, y = 11.25, yend = 10.85, colour = TINTA2, linewidth = 0.3) +
  annotate("text", x = 31.5, y = 11.3, label = "10,9", hjust = 0, size = 2.2, family = FUENTE) +
  scale_x_continuous(breaks = c(25, 50), labels = num()) +
  scale_y_continuous(breaks = c(10, 12, 14, 16), labels = num(), limits = c(9.6, 16.1)) +
  labs(x = expression("τ"[P] * " (semanas)"), y = NULL) + tema_p
fig12 <- pa + pb + pc + pd + pe + pf + pg +
  plot_layout(design = "ABCD\nAEFG", widths = c(1.15, 1, 1, 1)) +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")") &
  theme(plot.tag.position = "topleft", plot.tag = element_text(size = 8, face = "bold", margin = margin(b = 1)))
guardar(fig12, "fig12_calibracion.png", 9.67)

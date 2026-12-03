# =====================================================================
# Figuras 1, 3, 4, 5 y 6 del artículo con el formato común
# Mismos cálculos de figuras_articulo.R; cambian el tema, los colores y el tamaño.
# Las notas y fuentes van en la leyenda del Word, no dentro de la imagen.
# =====================================================================
paquetes <- c("readxl", "dplyr", "tidyr", "ggplot2", "lubridate", "patchwork", "scales", "ragg", "systemfonts")
invisible(lapply(paquetes, library, character.only = TRUE))

ARCHIVO <- "1_Datos/Base final- Borrador.xlsx"
CARPETA <- "salida"
FIN_OBS <- as.Date("2025-12-31")
INICIO  <- as.Date("2019-01-01")
dir.create(CARPETA, showWarnings = FALSE)
source("tema_articulo.R")

COL_FASE <- c(`Encasetamiento en expansión` = "white",
              `Encasetamiento en contracción` = SOMBRA)
source("calculos.R")
# Signo menos tipográfico y espacio antes de %, como en el texto del artículo
fmt_pct <- function(x, d = 1) paste0(ifelse(x > 0, "+", ifelse(x < 0, "\u2212", "")), fmt(abs(x), d), " %")

eje_fecha <- function(desde = INICIO, hasta = max(men$fecha))
  list(scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = c(0.01, 0)),
       coord_cartesian(xlim = c(desde, hasta)))
# Solo se sombrea la contracción; la expansión queda en blanco
capa_fases <- function()
  geom_rect(data = filter(fases, fase == "Encasetamiento en contracción"),
            aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf, fill = fase),
            inherit.aes = FALSE, colour = NA)
escala_fases <- scale_fill_manual(values = COL_FASE,
                                  labels = c(`Encasetamiento en contracción` = "Fase de contracción del encasetamiento"))
etiquetas <- function() plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")")
cero <- function() geom_hline(yintercept = 0, colour = TINTA2, linewidth = 0.3)
TXT <- 2.5   # tamaño de las anotaciones (mm) ~ 7 pt

# ---- Figura 1. Series temporales -------------------------------------
d1 <- d |> filter(fecha >= INICIO)
p1a <- ggplot(d1, aes(fecha)) + capa_fases() + escala_fases +
  geom_line(aes(y = enc_m, colour = "Mensual"), linewidth = 0.3) +
  geom_line(aes(y = enc_prom12, colour = "Promedio de 12 meses"), linewidth = LW) +
  scale_colour_manual(values = c(Mensual = "#9DB7D3", `Promedio de 12 meses` = PAL[["azul"]])) +
  scale_y_continuous(labels = num(accuracy = 0.1)) +
  guides(colour = guide_legend(order = 1), fill = guide_legend(order = 2)) +
  labs(x = NULL, y = "Encasetamiento\n(millones de pollitas/mes)") +
  tema + eje_fecha()
p1b <- ggplot(d1, aes(fecha, prod)) + capa_fases() + escala_fases +
  geom_line(data = filter(d1, !estimada), colour = PAL[["naranja"]], linewidth = LW) +
  geom_line(data = filter(d1, fecha >= FIN_OBS - 31), colour = PAL[["naranja"]],
            linewidth = LW, linetype = "22") +
  annotate("text", x = as.Date("2026-05-01"), y = max(d1$prod) * 1.012, vjust = 0,
           size = TXT, family = FUENTE, colour = TINTA2, label = "estimada") +
  scale_y_continuous(labels = num()) +
  labs(x = NULL, y = "Producción\n(millones de huevos/mes)") +
  tema + theme(legend.position = "none") + eje_fecha()
d1c <- d1 |>
  select(fecha, `Precio real` = precio_real, `Costo real` = costo_real) |>
  pivot_longer(-fecha, names_to = "serie", values_to = "v") |>
  mutate(serie = factor(serie, levels = c("Precio real", "Costo real")))
p1c <- ggplot(d1c, aes(fecha, v)) + capa_fases() + escala_fases +
  geom_line(aes(colour = serie, linetype = serie), linewidth = LW, na.rm = TRUE) +
  scale_colour_manual(values = c(`Precio real` = PAL[["verde"]], `Costo real` = TINTA)) +
  scale_linetype_manual(values = c(`Precio real` = "solid", `Costo real` = "42")) +
  scale_y_continuous(labels = num()) +
  guides(fill = "none") +
  labs(x = NULL, y = "Pesos de 2019\npor huevo") + tema + eje_fecha()
fig1 <- p1a / p1b / p1c + etiquetas()
guardar(fig1, "fig01_series_temporales.png", 14.65)

# ---- Figura 3. Rezago encasetamiento -> producción --------------------
d2 <- d |> filter(fecha >= INICIO, !is.na(v_enc)) |>
  select(fecha, estimada, Encasetamiento = v_enc, Producción = v_prod) |>
  pivot_longer(c(Encasetamiento, Producción), names_to = "serie", values_to = "v")
fig3 <- ggplot(d2, aes(fecha, v, colour = serie)) +
  cero() +
  geom_line(data = filter(d2, !(serie == "Producción" & estimada)), linewidth = LW) +
  geom_line(data = filter(d2, serie == "Producción", fecha >= FIN_OBS - 31),
            linewidth = LW, linetype = "22", show.legend = FALSE) +
  geom_segment(data = eventos, aes(x = f_enc, y = v_enc, xend = f_prod, yend = v_prod),
               inherit.aes = FALSE, colour = TINTA2, linewidth = 0.3,
               arrow = arrow(length = unit(0.12, "cm"), type = "closed", angle = 22)) +
  geom_point(data = eventos, aes(f_enc, v_enc), inherit.aes = FALSE, colour = PAL[["azul"]], size = 1.1) +
  geom_point(data = eventos, aes(f_prod, v_prod), inherit.aes = FALSE, colour = PAL[["naranja"]], size = 1.1) +
  geom_label(data = eventos, aes(x = f_enc + (f_prod - f_enc) / 2, y = (v_enc + v_prod) / 2,
                                 label = paste0("+", meses, " meses")),
             inherit.aes = FALSE, size = TXT, family = FUENTE, colour = TINTA,
             fill = "white", label.size = 0, label.padding = unit(0.08, "lines")) +
  scale_colour_manual(values = c(Encasetamiento = PAL[["azul"]], Producción = PAL[["naranja"]])) +
  scale_y_continuous(labels = num()) +
  labs(x = NULL, y = "Variación anual (%)") +
  tema + eje_fecha()
guardar(fig3, "fig03_rezago_encasetamiento_produccion.png", 6.574)

# ---- Figura 4. Sobreoferta y precio -------------------------------------
d3f <- d3 |> filter(fecha >= INICIO) |>
  mutate(tipo = factor(tipo, levels = c("Sobreoferta (sobre la tendencia)", "Faltante (bajo la tendencia)")))
p3a <- ggplot(d3f, aes(fecha, brecha, fill = tipo)) +
  geom_col(aes(alpha = estimada), width = 24) +
  cero() +
  scale_alpha_manual(values = c(`FALSE` = 1, `TRUE` = 0.4), guide = "none") +
  scale_fill_manual(values = c(`Sobreoferta (sobre la tendencia)` = PAL[["naranja"]],
                               `Faltante (bajo la tendencia)` = PAL[["azul"]])) +
  scale_y_continuous(labels = num()) +
  labs(x = NULL, y = "Producción por habitante\nfrente a su tendencia (%)") + tema + eje_fecha()
p3b <- ggplot(d3f, aes(fecha, dev_p)) +
  cero() +
  geom_line(colour = PAL[["verde"]], linewidth = LW) +
  scale_y_continuous(labels = num()) +
  labs(x = NULL, y = "Precio real frente\na su tendencia (%)") + tema + eje_fecha()
fig4 <- p3a / p3b + etiquetas()
guardar(fig4, "fig04_sobreoferta_precio.png", 8.784)

# ---- Figura 5. Margen y decisión de encasetar ---------------------------
d4 <- d |> filter(fecha >= INICIO)
m_min <- mg |> filter(year(fecha) %in% 2020:2021) |> slice_min(razon, n = 1)
m_max <- mg |> slice_max(razon, n = 1)
e_min <- d4 |> filter(year(fecha) %in% 2021:2022) |> slice_min(v_enc, n = 1)
e_max <- d4 |> filter(year(fecha) %in% 2024:2025) |> slice_max(v_enc, n = 1)
e_ult <- d4 |> filter(!is.na(v_enc)) |> slice_tail(n = 1)
p4a <- ggplot(mg, aes(fecha, razon)) +
  geom_hline(yintercept = mean(mg$razon), linetype = "42", colour = PAL[["gris"]], linewidth = 0.3) +
  geom_line(colour = PAL[["verde"]], linewidth = LW) +
  annotate("point", x = c(m_min$fecha, m_max$fecha), y = c(m_min$razon, m_max$razon),
           size = 1.1, colour = TINTA) +
  annotate("text", x = m_min$fecha, y = m_min$razon, hjust = -0.1, size = TXT, family = FUENTE,
           label = sprintf("margen estrecho (%s)", mes_anio(m_min$fecha))) +
  annotate("text", x = m_max$fecha, y = m_max$razon, hjust = 1.08, size = TXT, family = FUENTE,
           label = sprintf("margen máximo (%s)", mes_anio(m_max$fecha))) +
  scale_y_continuous(labels = num(accuracy = 0.1)) +
  labs(x = NULL, y = "Razón precio/costo") + tema + eje_fecha()
p4b <- ggplot(d4, aes(fecha, v_enc)) +
  cero() +
  geom_line(colour = PAL[["azul"]], linewidth = LW, na.rm = TRUE) +
  annotate("point", x = c(e_min$fecha, e_max$fecha, e_ult$fecha),
           y = c(e_min$v_enc, e_max$v_enc, e_ult$v_enc), size = 1.1, colour = TINTA) +
  annotate("text", x = e_min$fecha, y = e_min$v_enc, vjust = 1.7, size = TXT, family = FUENTE,
           label = fmt_pct(e_min$v_enc)) +
  annotate("text", x = e_max$fecha, y = e_max$v_enc, vjust = -1, size = TXT, family = FUENTE,
           label = fmt_pct(e_max$v_enc)) +
  annotate("text", x = e_ult$fecha, y = e_ult$v_enc, hjust = 1.2, size = TXT, family = FUENTE,
           label = fmt_pct(e_ult$v_enc)) +
  scale_y_continuous(labels = num()) +
  labs(x = NULL, y = "Encasetamiento:\nvariación anual (%)") + tema + eje_fecha()
fig5 <- p4a / p4b + etiquetas()
guardar(fig5, "fig05_margen_encasetamiento.png", 8.784)

# ---- Figura 6. Correlación cruzada de los dos retardos -------------------
COL_CCF <- c(`Diferencia anual` = PAL[["azul"]], `Sin tendencia` = PAL[["naranja"]])
graf_ccf <- function(df, banda, breaks, x_lab, extra = NULL) {
  dl <- pivot_longer(df, -k, names_to = "serie", values_to = "r") |>
    mutate(serie = factor(serie, levels = names(COL_CCF)))
  ggplot(dl, aes(k, r, colour = serie)) + extra +
    cero() +
    geom_hline(yintercept = c(-banda, banda), linetype = "42", colour = PAL[["gris"]], linewidth = 0.3) +
    geom_line(linewidth = LW) +
    scale_x_continuous(breaks = breaks, expand = c(0.01, 0)) +
    scale_y_continuous(labels = num(accuracy = 0.1)) +
    scale_colour_manual(values = COL_CCF) +
    labs(x = x_lab, y = "Correlación") + tema +
    theme(axis.title.x = element_text(margin = margin(t = 2)))
}
p5a <- graf_ccf(ccf_s, banda_s, seq(0, LAG_S, 8), "Rezago k (semanas)",
                list(annotate("rect", xmin = 20, xmax = 80, ymin = -Inf, ymax = Inf, fill = SOMBRA),
                     annotate("text", x = 66, y = -0.1, size = TXT, family = FUENTE, colour = TINTA2,
                              label = "postura (semanas 20 a 80)"),
                     geom_vline(xintercept = lag_s, linetype = "11", colour = TINTA, linewidth = 0.35),
                     annotate("text", x = lag_s, y = -0.1, hjust = 1.06, size = TXT, family = FUENTE,
                              label = paste0("máx.: ", lag_s, " semanas"))))
p5b <- graf_ccf(ccf_m, banda_m, seq(0, LAG_M, 2), "Rezago k (meses)",
                list(geom_vline(xintercept = lag_dec, linetype = "11", colour = TINTA, linewidth = 0.35),
                     annotate("text", x = lag_dec, y = -0.1, hjust = 1.06, size = TXT, family = FUENTE,
                              label = paste0("máx.: ", lag_dec, " meses")))) +
  theme(legend.position = "none")
fig6 <- p5a / p5b + etiquetas()
guardar(fig6, "fig06_correlacion_retardos.png", 9.648)
cat(sprintf("Control: lag12=%d r12=%.3f lag_s=%d r_s=%.3f lag_dec=%d r_dec=%.3f r_bp=%.3f crec_pc=%.2f media_razon=%.3f\n",
            lag12, r12, lag_s, r_s, lag_dec, r_dec, r_bp, crec_pc, mean(mg$razon)))

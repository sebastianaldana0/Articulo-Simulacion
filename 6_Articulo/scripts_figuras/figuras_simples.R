# Se corre desde la carpeta raíz del repositorio (abrir Articulo-Simulacion.Rproj); guarda en 6_Articulo/figuras.
# =====================================================================
# Figuras 1, 3, 4, 5 y 6 en estilo sencillo (marco completo, sin cuadrícula,
# leyenda dentro del panel, negro con un solo color de apoyo).
# Mismos cálculos de figuras_articulo.R (calculos.R) y misma letra (Palatino).
# =====================================================================
paquetes <- c("readxl", "dplyr", "tidyr", "ggplot2", "lubridate", "patchwork", "scales", "ragg", "systemfonts")
invisible(lapply(paquetes, library, character.only = TRUE))

ARCHIVO <- "1_Datos/Base final- Borrador.xlsx"
CARPETA <- "6_Articulo/figuras"
FIN_OBS <- as.Date("2025-12-31")
INICIO  <- as.Date("2019-01-01")
dir.create(CARPETA, showWarnings = FALSE)
source("6_Articulo/scripts_figuras/tema_articulo.R")          # letra, paleta y función guardar()
NEGRO <- "#000000"; GRIS <- "#8C8C8C"; GRIS_CLARO <- "#BDBDBD"; SOMBRA <- "#E6E6E6"
COL_FASE <- c(`Encasetamiento en expansión` = "white", `Encasetamiento en contracción` = SOMBRA)
source("6_Articulo/scripts_figuras/calculos.R")
fmt_pct <- function(x, d = 1) paste0(ifelse(x > 0, "+", ifelse(x < 0, "−", "")), fmt(abs(x), d), " %")

# Estilo sencillo: marco negro, marcas hacia afuera, sin cuadrícula, leyenda dentro
tema_s <- theme_classic(base_size = 8, base_family = FUENTE) +
  theme(text = element_text(colour = NEGRO),
        axis.text = element_text(size = 7, colour = NEGRO),
        axis.title = element_text(size = 7.5, colour = NEGRO),
        axis.title.y = element_text(margin = margin(r = 3)),
        axis.line = element_blank(),
        panel.border = element_rect(colour = NEGRO, fill = NA, linewidth = 0.4),
        axis.ticks = element_line(colour = NEGRO, linewidth = 0.35),
        axis.ticks.length = unit(2.2, "pt"),
        legend.title = element_blank(),
        legend.text = element_text(size = 6.5, margin = margin(l = 2, r = 2)),
        legend.key.width = unit(14, "pt"), legend.key.height = unit(6.5, "pt"),
        legend.background = element_blank(),
        legend.box.background = element_rect(fill = "white", colour = NEGRO, linewidth = 0.25),
        legend.box.margin = margin(1.5, 3, 1.5, 2), legend.margin = margin(0, 0, 0, 0),
        legend.spacing.y = unit(0, "pt"), legend.box.spacing = unit(0, "pt"),
        plot.tag = element_text(size = 8, face = "bold"),
        plot.tag.position = "topleft",
        plot.margin = margin(3, 6, 2, 2))
dentro <- function(x, y, hj = 0, vj = 1)
  theme(legend.position = c(x, y), legend.justification = c(hj, vj))
eje_fecha <- function(desde = INICIO, hasta = max(men$fecha))
  list(scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = c(0, 0)),
       coord_cartesian(xlim = c(desde, hasta + 15)))
capa_fases <- function()
  geom_rect(data = filter(fases, fase == "Encasetamiento en contracción"),
            aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf, fill = fase),
            inherit.aes = FALSE, colour = NA)
escala_fases <- scale_fill_manual(values = COL_FASE,
                                  labels = c(`Encasetamiento en contracción` = "Contracción del encasetamiento"))
etiquetas <- function() plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")")
cero <- function() geom_hline(yintercept = 0, colour = NEGRO, linewidth = 0.25)
TXT <- 2.4
LWs <- 0.5

# ---- Figura 1 ---------------------------------------------------------
d1 <- d |> filter(fecha >= INICIO)
p1a <- ggplot(d1, aes(fecha)) + capa_fases() + escala_fases +
  geom_line(aes(y = enc_m, colour = "Mensual"), linewidth = 0.3) +
  geom_line(aes(y = enc_prom12, colour = "Promedio de 12 meses"), linewidth = LWs) +
  scale_colour_manual(values = c(Mensual = GRIS, `Promedio de 12 meses` = NEGRO)) +
  scale_y_continuous(labels = num(accuracy = 0.1)) +
  guides(colour = guide_legend(order = 1), fill = guide_legend(order = 2)) +
  labs(x = NULL, y = "Encasetamiento\n(millones de pollitas/mes)") +
  tema_s + dentro(0.01, 0.97) + eje_fecha()
p1b <- ggplot(d1, aes(fecha, prod)) + capa_fases() + escala_fases +
  geom_line(data = filter(d1, !estimada), colour = NEGRO, linewidth = LWs) +
  geom_line(data = filter(d1, fecha >= FIN_OBS - 31), colour = NEGRO, linewidth = LWs, linetype = "22") +
  annotate("text", x = as.Date("2026-05-01"), y = max(d1$prod) * 1.012, vjust = 0,
           size = TXT, family = FUENTE, label = "estimada") +
  scale_y_continuous(labels = num()) +
  labs(x = NULL, y = "Producción\n(millones de huevos/mes)") +
  tema_s + theme(legend.position = "none") + eje_fecha()
d1c <- d1 |> select(fecha, `Precio real` = precio_real, `Costo real` = costo_real) |>
  pivot_longer(-fecha, names_to = "serie", values_to = "v") |>
  mutate(serie = factor(serie, levels = c("Precio real", "Costo real")))
p1c <- ggplot(d1c, aes(fecha, v)) + capa_fases() + escala_fases +
  geom_line(aes(colour = serie, linetype = serie), linewidth = LWs, na.rm = TRUE) +
  scale_colour_manual(values = c(`Precio real` = NEGRO, `Costo real` = PAL[["azul"]])) +
  scale_linetype_manual(values = c(`Precio real` = "solid", `Costo real` = "solid")) +
  scale_y_continuous(labels = num()) + guides(fill = "none") +
  labs(x = NULL, y = "Pesos de 2019\npor huevo") +
  tema_s + dentro(0.99, 0.97, 1, 1) + eje_fecha()
fig1 <- p1a / p1b / p1c + etiquetas()
guardar(fig1, "fig01_series_temporales.png", 14.65)

# ---- Figura 3 ---------------------------------------------------------
d2 <- d |> filter(fecha >= INICIO, !is.na(v_enc)) |>
  select(fecha, estimada, Encasetamiento = v_enc, Producción = v_prod) |>
  pivot_longer(c(Encasetamiento, Producción), names_to = "serie", values_to = "v")
fig3 <- ggplot(d2, aes(fecha, v, colour = serie)) +
  cero() +
  geom_line(data = filter(d2, !(serie == "Producción" & estimada)), linewidth = LWs) +
  geom_line(data = filter(d2, serie == "Producción", fecha >= FIN_OBS - 31),
            linewidth = LWs, linetype = "22", show.legend = FALSE) +
  geom_segment(data = eventos, aes(x = f_enc, y = v_enc, xend = f_prod, yend = v_prod),
               inherit.aes = FALSE, colour = GRIS, linewidth = 0.3,
               arrow = arrow(length = unit(0.1, "cm"), type = "closed", angle = 22)) +
  geom_point(data = eventos, aes(f_enc, v_enc), inherit.aes = FALSE, colour = NEGRO, size = 1) +
  geom_point(data = eventos, aes(f_prod, v_prod), inherit.aes = FALSE, colour = PAL[["azul"]], size = 1) +
  geom_text(data = eventos, aes(x = f_enc + (f_prod - f_enc) / 2 + ifelse(tipo == "max", 0, 90),
                                y = (v_enc + v_prod) / 2 + ifelse(tipo == "max", 1.6, -2.1),
                                label = paste0(meses, " meses")),
            inherit.aes = FALSE, size = 2.2, family = FUENTE, colour = NEGRO) +
  scale_colour_manual(values = c(Encasetamiento = NEGRO, Producción = PAL[["azul"]])) +
  scale_y_continuous(labels = num()) +
  labs(x = NULL, y = "Variación anual (%)") +
  tema_s + dentro(0.99, 0.97, 1, 1) + eje_fecha()
guardar(fig3, "fig03_rezago_encasetamiento_produccion.png", 6.574)

# ---- Figura 4 ---------------------------------------------------------
d3f <- d3 |> filter(fecha >= INICIO) |>
  mutate(tipo = factor(ifelse(brecha >= 0, "Sobreoferta", "Faltante"), levels = c("Sobreoferta", "Faltante")))
p3a <- ggplot(d3f, aes(fecha, brecha, fill = tipo)) +
  geom_col(aes(alpha = estimada), width = 24, colour = NA) +
  cero() +
  scale_alpha_manual(values = c(`FALSE` = 1, `TRUE` = 0.4), guide = "none") +
  scale_fill_manual(values = c(Sobreoferta = "#3A3A3A", Faltante = PAL[["azul"]]),
                    labels = c(Sobreoferta = "Sobre la tendencia", Faltante = "Bajo la tendencia")) +
  scale_y_continuous(labels = num()) +
  labs(x = NULL, y = "Producción por habitante\nfrente a su tendencia (%)") +
  tema_s + dentro(0.99, 0.03, 1, 0) + eje_fecha()
p3b <- ggplot(d3f, aes(fecha, dev_p)) +
  cero() +
  geom_line(colour = NEGRO, linewidth = LWs) +
  scale_y_continuous(labels = num()) +
  labs(x = NULL, y = "Precio real frente\na su tendencia (%)") + tema_s + eje_fecha()
fig4 <- p3a / p3b + etiquetas()
guardar(fig4, "fig04_sobreoferta_precio.png", 8.784)

# ---- Figura 5 ---------------------------------------------------------
d4 <- d |> filter(fecha >= INICIO)
m_min <- mg |> filter(year(fecha) %in% 2020:2021) |> slice_min(razon, n = 1)
m_max <- mg |> slice_max(razon, n = 1)
e_min <- d4 |> filter(year(fecha) %in% 2021:2022) |> slice_min(v_enc, n = 1)
e_max <- d4 |> filter(year(fecha) %in% 2024:2025) |> slice_max(v_enc, n = 1)
e_ult <- d4 |> filter(!is.na(v_enc)) |> slice_tail(n = 1)
p4a <- ggplot(mg, aes(fecha, razon)) +
  geom_hline(yintercept = mean(mg$razon), linetype = "42", colour = GRIS, linewidth = 0.3) +
  geom_line(colour = NEGRO, linewidth = LWs) +
  annotate("point", x = c(m_min$fecha, m_max$fecha), y = c(m_min$razon, m_max$razon), size = 1, colour = NEGRO) +
  annotate("text", x = m_min$fecha, y = m_min$razon, hjust = -0.15, size = TXT, family = FUENTE,
           label = mes_anio(m_min$fecha)) +
  annotate("text", x = m_max$fecha, y = m_max$razon, hjust = 1.25, size = TXT, family = FUENTE,
           label = mes_anio(m_max$fecha)) +
  scale_y_continuous(labels = num(accuracy = 0.1)) +
  labs(x = NULL, y = "Razón precio/costo") + tema_s + eje_fecha()
p4b <- ggplot(d4, aes(fecha, v_enc)) +
  cero() +
  geom_line(colour = NEGRO, linewidth = LWs, na.rm = TRUE) +
  annotate("point", x = c(e_min$fecha, e_max$fecha, e_ult$fecha),
           y = c(e_min$v_enc, e_max$v_enc, e_ult$v_enc), size = 1, colour = NEGRO) +
  annotate("text", x = e_min$fecha, y = e_min$v_enc, vjust = 1.8, size = TXT, family = FUENTE, label = fmt_pct(e_min$v_enc)) +
  annotate("text", x = e_max$fecha, y = e_max$v_enc, vjust = -1.1, size = TXT, family = FUENTE, label = fmt_pct(e_max$v_enc)) +
  annotate("text", x = e_ult$fecha, y = e_ult$v_enc, hjust = 1.2, size = TXT, family = FUENTE, label = fmt_pct(e_ult$v_enc)) +
  scale_y_continuous(labels = num(), expand = expansion(mult = 0.12)) +
  labs(x = NULL, y = "Encasetamiento:\nvariación anual (%)") + tema_s + eje_fecha()
fig5 <- p4a / p4b + etiquetas()
guardar(fig5, "fig05_margen_encasetamiento.png", 8.784)

# ---- Figura 6 ---------------------------------------------------------
COL_CCF <- c(`Diferencia anual` = NEGRO, `Sin tendencia` = PAL[["azul"]])
LT_CCF  <- c(`Diferencia anual` = "solid", `Sin tendencia` = "solid")
graf_ccf <- function(df, banda, breaks, x_lab, extra = NULL) {
  dl <- pivot_longer(df, -k, names_to = "serie", values_to = "r") |>
    mutate(serie = factor(serie, levels = names(COL_CCF)))
  ggplot(dl, aes(k, r, colour = serie, linetype = serie)) + extra +
    cero() +
    geom_hline(yintercept = c(-banda, banda), linetype = "42", colour = GRIS, linewidth = 0.3) +
    geom_line(linewidth = LWs) +
    scale_x_continuous(breaks = breaks, expand = c(0, 0)) +
    scale_y_continuous(breaks = seq(-0.4, 0.8, 0.2), labels = num(accuracy = 0.1)) +
    scale_colour_manual(values = COL_CCF) + scale_linetype_manual(values = LT_CCF) +
    labs(x = x_lab, y = "Correlación") + tema_s
}
p5a <- graf_ccf(ccf_s, banda_s, seq(0, LAG_S, 8), "Rezago k (semanas)",
                list(annotate("rect", xmin = 20, xmax = 80, ymin = -Inf, ymax = Inf, fill = SOMBRA),
                     annotate("text", x = 34, y = -0.12, size = TXT, family = FUENTE, label = "postura (semanas 20 a 80)"),
                     geom_vline(xintercept = lag_s, linetype = "11", colour = NEGRO, linewidth = 0.3),
                     annotate("text", x = lag_s + 1.5, y = 0.62, hjust = 0, size = TXT, family = FUENTE,
                              label = paste0(lag_s, " semanas")))) +
  dentro(0.99, 0.97, 1, 1)
p5b <- graf_ccf(ccf_m, banda_m, seq(0, LAG_M, 2), "Rezago k (meses)",
                list(geom_vline(xintercept = lag_dec, linetype = "11", colour = NEGRO, linewidth = 0.3),
                     annotate("text", x = lag_dec + 0.3, y = -0.13, hjust = 0, size = TXT, family = FUENTE,
                              label = paste0(lag_dec, " meses")))) +
  theme(legend.position = "none")
fig6 <- p5a / p5b + etiquetas()
guardar(fig6, "fig06_correlacion_retardos.png", 9.648)

# Se corre desde la carpeta raíz del repositorio (abrir Articulo-Simulacion.Rproj); guarda en 6_Articulo/figuras.
# =====================================================================
# Figuras 11, 13, 14 y 16 con las corridas de Vensim (tablas exportadas
# desde Vensim PLE con Table Time Down > Guardar) y el formato común.
# =====================================================================
paquetes <- c("dplyr", "tidyr", "ggplot2", "patchwork", "scales", "ragg", "systemfonts")
invisible(lapply(paquetes, library, character.only = TRUE))
CARPETA <- "6_Articulo/figuras"
DATOS <- "7_Resultados/datos_vensim_figuras"
source("6_Articulo/scripts_figuras/tema_articulo.R")

# Semana k -> fecha (inicio 1-ene-2019, punto medio de la semana), igual que en el artículo
fecha_sem <- function(k) as.Date("2019-01-01") + 7 * k + 3
leer <- function(archivo) {
  x <- read.delim(file.path(DATOS, archivo), check.names = FALSE, fileEncoding = "UTF-8")
  x <- x[, colSums(!is.na(x)) > 0]
  names(x)[1] <- "semana"
  x |> pivot_longer(-semana, names_to = "col", values_to = "v") |>
    mutate(corrida = sub(".* : ", "", col), fecha = fecha_sem(semana)) |>
    select(semana, fecha, corrida, v)
}
mensual <- function(df, hasta = Inf) df |>
  filter(semana <= hasta) |>
  mutate(mes = as.Date(format(fecha, "%Y-%m-15"))) |>
  group_by(corrida, mes) |> summarise(v = mean(v), .groups = "drop") |> rename(fecha = mes)
ULTIMO <- as.Date("2026-09-28")       # último dato observado (semana 403)
eje_x <- function(desde, hasta, paso = "1 year", fmt = "%Y", cortes = NULL)
  list(if (is.null(cortes)) scale_x_date(date_breaks = paso, date_labels = fmt, expand = c(0.01, 0))
       else scale_x_date(breaks = cortes, date_labels = fmt, expand = c(0.01, 0)),
       coord_cartesian(xlim = as.Date(c(desde, hasta))))
titulo <- function(t) labs(title = t)
tema_p <- tema + theme(plot.title = element_text(size = 7.5, face = "plain", hjust = 0, margin = margin(b = 2)),
                       plot.title.position = "panel")
ESC <- c(Base = PAL[["azul"]], `Entradas bajas` = PAL[["naranja"]], `Entradas altas` = PAL[["verde"]])
ESC_LT <- c(Base = "solid", `Entradas bajas` = "42", `Entradas altas` = "1242")

# ---- Figura 11. Entradas exógenas por escenario -----------------------------
ent <- list(c("maiz.txt", "(a) Maíz", "USD/t", 0),
            c("soya.txt", "(b) Torta de soya", "USD/t", 0),
            c("trm.txt", "(c) TRM", "COP/USD", 0),
            c("ipc.txt", "(d) IPC", "ene-2019 = 1", 0.1),
            c("salario_minimo.txt", "(e) Salario mínimo", "ene-2019 = 1", 0.1),
            c("consumo_referencia.txt", "(f) Consumo de referencia", "huevos/persona/año", 0))
p11 <- lapply(ent, function(e) {
  d <- mensual(leer(e[1])) |> mutate(corrida = factor(corrida, levels = names(ESC)))
  acc <- as.numeric(e[4]); acc <- if (acc == 0) NULL else acc
  ggplot(d, aes(fecha, v, colour = corrida, linetype = corrida)) +
    geom_vline(xintercept = ULTIMO, linetype = "11", colour = TINTA2, linewidth = 0.3) +
    geom_line(data = filter(d, corrida != "Base"), linewidth = LW) +
    geom_line(data = filter(d, corrida == "Base"), linewidth = LW) +
    scale_colour_manual(values = ESC, drop = FALSE) + scale_linetype_manual(values = ESC_LT, drop = FALSE) +
    scale_y_continuous(labels = num(accuracy = acc)) +
    labs(x = NULL, y = e[3]) + titulo(e[2]) +
    eje_x("2019-01-01", "2030-12-31", cortes = as.Date(c("2019-01-01", "2022-01-01", "2025-01-01", "2028-01-01"))) + tema_p
})
fig11 <- wrap_plots(p11, ncol = 3) + plot_layout(guides = "collect") &
  theme(legend.position = "bottom", legend.justification = "center")
guardar(fig11, "fig11_entradas_exogenas.png", 8.92)

# ---- Figura 13. Corrida base frente a los datos -----------------------------
pan13 <- list(c("encasetamiento.txt", "enc_obs.txt", "(a) Encasetamiento", "miles de pollitas/semana", 1e-3),
              c("precio_de_mercado.txt", "precio_obs.txt", "(b) Precio de mercado", "COP/huevo", 1),
              c("produccion_de_huevos.txt", "prod_obs.txt", "(c) Producción", "millones de huevos/semana", 1e-6),
              c("costo_unitario.txt", "costo_obs.txt", "(d) Costo unitario", "COP/huevo", 1))
p13 <- lapply(pan13, function(e) {
  f <- as.numeric(e[5])
  s <- mensual(filter(leer(e[1]), corrida == "Base"), 403) |> mutate(serie = "Simulado (corrida base)", v = v * f)
  o <- mensual(filter(leer(e[2]), corrida == "Base"), 403) |> mutate(serie = "Observado", v = v * f)
  d <- bind_rows(o, s) |> mutate(serie = factor(serie, levels = c("Observado", "Simulado (corrida base)")))
  ggplot(d, aes(fecha, v, colour = serie, linewidth = serie)) +
    annotate("rect", xmin = as.Date("2025-12-30"), xmax = ULTIMO, ymin = -Inf, ymax = Inf, fill = SOMBRA) +
    geom_line() +
    scale_colour_manual(values = c(Observado = TINTA, `Simulado (corrida base)` = PAL[["azul"]])) +
    scale_linewidth_manual(values = c(Observado = 0.4, `Simulado (corrida base)` = LW)) +
    scale_y_continuous(labels = num()) +
    labs(x = NULL, y = e[4]) + titulo(e[3]) +
    eje_x("2019-01-01", "2026-10-31") + tema_p
})
p13[[2]] <- p13[[2]] + annotate("text", x = as.Date("2026-05-10"), y = -Inf, vjust = -0.6, label = "prueba\n2026",
                                size = 2.3, family = FUENTE, colour = TINTA2, lineheight = 0.9)
fig13 <- wrap_plots(p13, ncol = 2) + plot_layout(guides = "collect") &
  theme(legend.position = "bottom", legend.justification = "center")
guardar(fig13, "fig13_validacion.png", 9.77)

# ---- Figura 14. Corridas base, bajas y altas --------------------------------
pan14 <- list(c("precio_de_mercado.txt", "precio_obs.txt", "(a) Precio de mercado", "COP/huevo", 1),
              c("costo_unitario.txt", "costo_obs.txt", "(b) Costo unitario", "COP/huevo", 1),
              c("encasetamiento.txt", "enc_obs.txt", "(c) Encasetamiento", "miles de pollitas/semana", 1e-3),
              c("produccion_de_huevos.txt", "prod_obs.txt", "(d) Producción", "millones de huevos/semana", 1e-6),
              c("gallinas_en_postura.txt", "", "(e) Gallinas en postura", "millones", 1e-6),
              c("productores_activos.txt", "", "(f) Productores activos", "productores", 1))
NIV14 <- c(names(ESC), "Observado")
p14 <- lapply(pan14, function(e) {
  f <- as.numeric(e[5])
  d <- mensual(leer(e[1])) |> mutate(v = v * f)
  if (nchar(e[2])) d <- bind_rows(d, mensual(filter(leer(e[2]), corrida == "Base"), 403) |>
                                    mutate(corrida = "Observado", v = v * f))
  d <- d |> filter(fecha >= as.Date("2023-12-01")) |> mutate(corrida = factor(corrida, levels = NIV14))
  ggplot(d, aes(fecha, v, colour = corrida, linetype = corrida, linewidth = corrida)) +
    geom_vline(xintercept = ULTIMO, linetype = "11", colour = TINTA2, linewidth = 0.3) +
    geom_line(data = filter(d, corrida %in% c("Entradas bajas", "Entradas altas"))) +
    geom_line(data = filter(d, corrida == "Base")) +
    geom_line(data = filter(d, corrida == "Observado")) +
    scale_colour_manual(values = c(ESC, Observado = TINTA), drop = FALSE) +
    scale_linetype_manual(values = c(ESC_LT, Observado = "solid"), drop = FALSE) +
    scale_linewidth_manual(values = c(Base = LW, `Entradas bajas` = LW, `Entradas altas` = LW, Observado = 0.4),
                           drop = FALSE) +
    scale_y_continuous(labels = num()) +
    labs(x = NULL, y = e[4]) + titulo(e[3]) +
    eje_x("2024-01-01", "2030-12-31") + tema_p
})
fig14 <- wrap_plots(p14, ncol = 2) + plot_layout(guides = "collect") &
  theme(legend.position = "bottom", legend.justification = "center")
guardar(fig14, "fig14_escenarios.png", 15.71)

# ---- Figura 16. Precio real con cada política -------------------------------
POL <- c(sin = "Sin política", P1 = "P1 Información completa", P2 = "P2 Cuota", P3 = "P3 Fondo", P4 = "P4 Vida extendida")
COL_POL <- c(`Sin política` = TINTA, `P1 Información completa` = PAL[["azul"]], `P2 Cuota` = PAL[["naranja"]],
             `P3 Fondo` = PAL[["verde"]], `P4 Vida extendida` = PAL[["morado"]])
LT_POL <- c(`Sin política` = "solid", `P1 Información completa` = "solid", `P2 Cuota` = "solid",
            `P3 Fondo` = "42", `P4 Vida extendida` = "1242")
pm  <- leer("f16_precio_de_mercado.txt")
ipc <- leer("f16_ipc.txt") |> rename(ipc = v)
pa  <- leer("f16_productores_activos.txt")
partir <- function(df) df |> mutate(contexto = sub("F16_([a-z]+)_.*", "\\1", corrida),
                                    politica = factor(POL[sub("F16_[a-z]+_", "", corrida)], levels = POL))
real <- pm |> left_join(ipc, by = c("semana", "fecha", "corrida")) |> mutate(v = v / ipc) |> partir()
pa <- partir(pa)
INICIO_POL <- fecha_sem(418)
g16 <- function(d, t, ylab) {
  ggplot(d, aes(fecha, v, colour = politica, linetype = politica)) +
    geom_vline(xintercept = INICIO_POL, linetype = "11", colour = TINTA2, linewidth = 0.3) +
    geom_line(linewidth = LW) +
    scale_colour_manual(values = COL_POL, drop = FALSE) + scale_linetype_manual(values = LT_POL, drop = FALSE) +
    scale_y_continuous(labels = num()) +
    labs(x = NULL, y = ylab) + titulo(t) +
    eje_x("2026-01-01", "2030-12-31") + tema_p
}
desde26 <- function(d) filter(d, fecha >= as.Date("2026-01-01"))
p16 <- list(
  g16(desde26(filter(real, contexto == "base")), "(a) Entradas base", "Precio real (pesos de 2019)"),
  g16(desde26(filter(real, contexto == "brote")), "(b) Brote sanitario (C3)", "Precio real (pesos de 2019)"),
  g16(desde26(filter(real, contexto == "altas")), "(c) Entradas altas", "Precio real (pesos de 2019)"),
  g16(desde26(filter(pa, contexto == "altas")), "(d) Entradas altas", "Productores activos"))
fig16 <- wrap_plots(p16, ncol = 2) + plot_layout(guides = "collect") &
  theme(legend.position = "bottom", legend.justification = "center")
guardar(fig16, "fig16_politicas.png", 10.08)

# Control: indicadores de 2027 a 2030 (semanas 418 a 626) frente a la Tabla 24
ctl <- real |> filter(semana >= 418, semana <= 626) |> group_by(corrida) |>
  summarise(cv = sd(v) * sqrt((n() - 1) / n()) / mean(v) * 100, media = mean(v), .groups = "drop")
print(as.data.frame(ctl), digits = 4)

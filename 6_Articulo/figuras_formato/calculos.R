# Números con coma decimal y punto de miles
fmt <- function(x, d = 1) ifelse(is.na(x), "—",
  formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ","))
fmt_pct <- function(x, d = 1) ifelse(is.na(x), "—", paste0(ifelse(x > 0, "+", ""), fmt(x, d), "%"))
MESES <- c("ene", "feb", "mar", "abr", "may", "jun", "jul", "ago", "sep", "oct", "nov", "dic")
mes_anio <- function(f) sprintf("%s-%d", MESES[month(f)], year(f))
# Suma móvil de 12 meses (quita la estacionalidad y el ruido mensual)
s12 <- function(x) {
  cs <- cumsum(x)
  out <- cs - dplyr::lag(cs, 12, default = 0)
  out[seq_len(min(11, length(x)))] <- NA
  out
}
# Correlación cruzada: x ADELANTA a y k pasos  ->  cor(x[t], y[t+k])
ccf_cruzada <- function(x, y, lag_max) {
  n <- length(x)
  sapply(0:lag_max, function(k) cor(x[1:(n - k)], y[(1 + k):n]))
}
quitar_tendencia <- function(x) as.numeric(resid(lm(x ~ seq_along(x))))

# ---- Datos ------------------------------------------------------------
men <- read_excel(ARCHIVO, sheet = "mensual") |>
  mutate(fecha = as.Date(fecha)) |> arrange(fecha)
sem <- read_excel(ARCHIVO, sheet = "semanal") |>
  mutate(fecha_inicio = as.Date(fecha_inicio), fecha_fin = as.Date(fecha_fin))
anu <- read_excel(ARCHIVO, sheet = "anual") |> mutate(anio = as.numeric(anio))
ipc19 <- mean(men$ipc_total[year(men$fecha) == 2019])   # base del precio real (pesos de 2019)

d <- men |>
  mutate(estimada    = fecha > FIN_OBS,
         enc_m       = encasetamiento_pollitas / 1e6,
         enc_12      = s12(encasetamiento_pollitas),
         enc_prom12  = enc_12 / 12 / 1e6,
         prod        = produccion_huevos_millones,
         prod_12     = s12(prod),
         precio_real = precio_huevo_real_2019,
         costo_real  = costo_produccion_fenavi * ipc19 / ipc_total,
         razon       = precio_huevo_rojo_aa_promedio / costo_produccion_fenavi,
         v_enc       = 100 * (enc_12 / lag(enc_12, 12) - 1),    # últimos 12 meses vs 12 anteriores
         v_prod      = 100 * (prod_12 / lag(prod_12, 12) - 1),
         pc          = prod * 1e6 * 12 / poblacion)              # huevos por habitante al año

# ---- Cálculos que usan varias figuras y tablas -------------------------
# Fases de expansión / contracción del encasetamiento (signo de su variación anual)
fases0 <- d |>
  filter(!is.na(v_enc)) |>
  mutate(fase = ifelse(v_enc >= 0, "expansión", "contracción"),
         grupo = cumsum(fase != lag(fase, default = first(fase)))) |>
  group_by(grupo, fase) |>
  summarise(xmin = min(fecha), xmax = max(fecha) %m+% months(1), meses = n(), .groups = "drop")
fases <- fases0 |>
  filter(xmax > INICIO) |>
  mutate(xmin = pmax(xmin, INICIO),
         fase = ifelse(fase == "expansión", names(COL_FASE)[1], names(COL_FASE)[2]))
capa_fases <- function()
  geom_rect(data = fases, aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf, fill = fase),
            inherit.aes = FALSE, alpha = 0.18)
escala_fases <- scale_fill_manual(values = COL_FASE)

# Rezago entre las variaciones anuales de encasetamiento y producción (meses, observado)
obs_m  <- d |> filter(!estimada, !is.na(v_enc), !is.na(v_prod))
cc12   <- ccf_cruzada(obs_m$v_enc, obs_m$v_prod, 24)
lag12  <- which.max(cc12) - 1
r12    <- max(cc12)
# Picos y valles: máximos o mínimos locales (en una ventana de ±12 meses) de cada
# variación anual. Cada extremo del encasetamiento se une con el primer extremo del
# mismo tipo de la producción entre 6 y 18 meses después (ventana t-18 a t-5 de Fenavi).
extremos <- function(x, tipo, ventana = 12) {
  n <- length(x)
  which(vapply(seq_len(n), function(i) {
    if (is.na(x[i]) || i == n) return(FALSE)          # el último dato no es extremo confirmado
    w <- max(1, i - ventana):min(n, i + ventana)
    if (tipo == "max") x[i] == max(x[w], na.rm = TRUE) else x[i] == min(x[w], na.rm = TRUE)
  }, logical(1)))
}
mes_num <- function(f) year(f) * 12 + month(f)
eventos <- bind_rows(lapply(c("max", "min"), function(tipo) {
  ie <- extremos(d$v_enc, tipo)
  ip <- extremos(d$v_prod, tipo)
  bind_rows(lapply(ie, function(i) {
    dif <- mes_num(d$fecha[ip]) - mes_num(d$fecha[i])
    j <- ip[dif >= 6 & dif <= 18]
    if (!length(j)) return(NULL)
    j <- j[1]
    tibble(tipo = tipo, f_enc = d$fecha[i], v_enc = d$v_enc[i],
           f_prod = d$fecha[j], v_prod = d$v_prod[j],
           meses = mes_num(d$fecha[j]) - mes_num(d$fecha[i]))
  }))
})) |> filter(f_enc >= INICIO) |> arrange(f_enc)

# Encasetamiento -> producción, semanal (rezagos 0 a 104 semanas, solo producción observada)
obs_s  <- sem |> filter(fecha_fin <= FIN_OBS)
LAG_S  <- 104
ccf_s  <- tibble(
  k = 0:LAG_S,
  `Sin tendencia` = ccf_cruzada(quitar_tendencia(obs_s$encasetamiento_pollitas),
                                quitar_tendencia(obs_s$produccion_huevos_millones), LAG_S),
  `Diferencia anual` = ccf_cruzada(diff(obs_s$encasetamiento_pollitas, lag = 52),
                                   diff(obs_s$produccion_huevos_millones, lag = 52), LAG_S))
lag_s   <- ccf_s$k[which.max(ccf_s$`Sin tendencia`)]
r_s     <- max(ccf_s$`Sin tendencia`)
n_ef    <- n_distinct(format(obs_s$fecha_inicio, "%Y-%m"))   # n efectivo: meses
banda_s <- 1.96 / sqrt(n_ef)
r_pp    <- cor(quitar_tendencia(obs_s$produccion_huevos_millones),
               quitar_tendencia(obs_s$precio_huevo_real_2019))

# Margen -> encasetamiento, mensual (rezagos 0 a 24 meses; todo observado)
mg <- d |> filter(!is.na(razon)) |>
  mutate(enc_dia = encasetamiento_pollitas / dias_mes)   # quita el efecto del número de días
LAG_M <- 24
ccf_m <- tibble(
  k = 0:LAG_M,
  `Sin tendencia` = ccf_cruzada(quitar_tendencia(log(mg$razon)),
                                quitar_tendencia(log(mg$enc_dia)), LAG_M),
  `Diferencia anual` = ccf_cruzada(diff(log(mg$razon), lag = 12),
                                   diff(log(mg$enc_dia), lag = 12), LAG_M))
n_m     <- nrow(mg) - 12
banda_m <- 1.96 / sqrt(n_m)
lag_dec <- ccf_m$k[which.max(ccf_m$`Diferencia anual`)]
r_dec   <- max(ccf_m$`Diferencia anual`)
sobre   <- ccf_m$`Diferencia anual` > banda_m
i_ini <- i_fin <- which(ccf_m$k == lag_dec)
while (i_ini > 1 && sobre[i_ini - 1]) i_ini <- i_ini - 1
while (i_fin < nrow(ccf_m) && sobre[i_fin + 1]) i_fin <- i_fin + 1
tramo_dec <- ccf_m$k[c(i_ini, i_fin)]

# Brecha de oferta: producción por habitante frente a su tendencia log-lineal
d3 <- d |> filter(!is.na(poblacion)) |> mutate(t = row_number())
obs3 <- !d3$estimada
fq <- lm(log(pc) ~ t, data = d3[obs3, ])
fp <- lm(log(precio_real) ~ t, data = d3[obs3, ])
d3 <- d3 |>
  mutate(brecha = 100 * (pc / exp(predict(fq, newdata = d3)) - 1),
         dev_p  = 100 * (precio_real / exp(predict(fp, newdata = d3)) - 1),
         tipo   = ifelse(brecha >= 0, "Sobreoferta (sobre la tendencia)",
                         "Faltante (bajo la tendencia)"))
r_bp    <- with(d3[obs3, ], cor(brecha, dev_p))
crec_pc <- 100 * (exp(coef(fq)[["t"]] * 12) - 1)   # crecimiento anual de la tendencia
ini_pc  <- mes_anio(min(d3$fecha))

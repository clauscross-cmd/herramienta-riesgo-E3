#!/usr/bin/env Rscript
# ==============================================================================
# Examen Final (E3) - Parte B: Herramienta Integrada de Riesgo
# UAI - Magíster en Finanzas 2026 | Programación en Finanzas (FIN443)
# Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
# ==============================================================================

suppressPackageStartupMessages({
  if (!requireNamespace("data.table", quietly = TRUE)) {
    stop("El paquete 'data.table' es obligatorio. Instálelo con install.packages('data.table').")
  }
  library(data.table)
})

# ------------------------------------------------------------------------------
# 0. Lectura y validación de argumentos CLI
# ------------------------------------------------------------------------------
args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 3) {
  stop("Uso correcto: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>")
}

carpeta_datos  <- args[1]
rut_objetivo   <- toupper(trimws(as.character(args[2])))
carpeta_salida <- args[3]

if (!dir.exists(carpeta_datos)) {
  stop(paste("La carpeta de datos no existe:", carpeta_datos))
}
if (!dir.exists(carpeta_salida)) {
  dir.create(carpeta_salida, recursive = TRUE, showWarnings = FALSE)
}

# Función auxiliar para leer parámetros con coma o punto decimal
leer_parametros <- function(ruta) {
  dt <- fread(ruta, dec = ".", encoding = "UTF-8")
  for (col in names(dt)) {
    if (is.character(dt[[col]])) {
      val_num <- suppressWarnings(as.numeric(gsub(",", ".", trimws(dt[[col]]))))
      if (!all(is.na(val_num))) {
        dt[[col]] <- val_num
      } else {
        dt[[col]] <- trimws(dt[[col]])
      }
    }
  }
  return(dt)
}

# ------------------------------------------------------------------------------
# 1. Carga y limpieza de datos crudos (Reglas D4)
# ------------------------------------------------------------------------------
carteras <- fread(file.path(carpeta_datos, "carteras_E3.csv"), encoding = "UTF-8")
carteras[, rut := toupper(trimws(as.character(rut)))]
carteras[, id  := trimws(as.character(id))]
carteras[, peso := as.numeric(gsub(",", ".", as.character(peso)))]

cartera_rut <- carteras[rut == rut_objetivo]
if (nrow(cartera_rut) == 0) {
  stop(paste("El RUT", rut_objetivo, "no se encuentra en carteras_E3.csv"))
}

maestro <- fread(file.path(carpeta_datos, "maestro_emisores.csv"), encoding = "UTF-8")
maestro[, `:=`(
  id     = trimws(as.character(id)),
  ticker = trimws(as.character(ticker)),
  bolsa  = trimws(as.character(bolsa)),
  moneda = trimws(as.character(moneda)),
  desde  = as.IDate(desde, format = "%Y-%m-%d"),
  hasta  = as.IDate(hasta, format = "%Y-%m-%d")
)]

# Precios SCL (formato chileno: ; y coma decimal, dd/mm/aaaa)
scl <- fread(file.path(carpeta_datos, "precios_SCL.csv"), sep = ";", dec = ",", encoding = "UTF-8")
scl[, `:=`(
  fecha   = as.IDate(fecha, format = "%d/%m/%Y"),
  ticker  = trimws(as.character(ticker)),
  cierre  = as.numeric(cierre),
  volumen = as.numeric(volumen),
  version = as.integer(version),
  bolsa   = "SCL"
)]

# Precios NYC (formato internacional: , y punto decimal, aaaa-mm-dd)
nyc <- fread(file.path(carpeta_datos, "precios_NYC.csv"), sep = ",", dec = ".", encoding = "UTF-8")
setnames(nyc, c("date", "close", "volume"), c("fecha", "cierre", "volumen"))
nyc[, `:=`(
  fecha   = as.IDate(fecha, format = "%Y-%m-%d"),
  ticker  = trimws(as.character(ticker)),
  cierre  = as.numeric(cierre),
  volumen = as.numeric(volumen),
  version = as.integer(version),
  bolsa   = "NYC"
)]

# Regla 1 D4: Días hábiles del fondo (unión ordenada de fechas SCL y NYC)
dias_fondo <- sort(unique(c(scl$fecha, nyc$fecha)))
dt_dias <- data.table(fecha = dias_fondo)

# Regla 2 D4: Filas corregidas (vale la versión más alta por fecha-ticker-bolsa)
precios <- rbindlist(list(
  scl[, .(fecha, ticker, cierre, version, bolsa)],
  nyc[, .(fecha, ticker, cierre, version, bolsa)]
))
setorder(precios, bolsa, ticker, fecha, -version)
precios <- precios[, .SD[1L], by = .(bolsa, ticker, fecha)]

# Regla 3 D4: Asignar id vigente según [desde, hasta]
precios <- maestro[precios, on = .(bolsa, ticker, desde <= fecha, hasta >= fecha), nomatch = NULL]
setnames(precios, "desde", "fecha")
precios[, `:=`(hasta = NULL, version = NULL)]

# Tipo de cambio (Regla 5 D4: último valor disponible anterior si falta)
tc <- fread(file.path(carpeta_datos, "tipo_cambio.csv"), sep = ";", dec = ",", encoding = "UTF-8")
tc[, `:=`(
  fecha       = as.IDate(fecha, format = "%d-%m-%Y"),
  clp_por_usd = as.numeric(clp_por_usd)
)]
setorder(tc, fecha)
tc <- tc[, .SD[.N], by = fecha]

dt_tc <- tc[dt_dias, on = .(fecha), roll = Inf]
# Si hubiese días iniciales antes del primer TC, rellenar hacia atrás por seguridad
if (any(is.na(dt_tc$clp_por_usd))) {
  dt_tc[, clp_por_usd := nafill(clp_por_usd, type = "nocb")]
}

# Eventos corporativos (splits y dividendos)
eventos <- fread(file.path(carpeta_datos, "eventos_corporativos.csv"), encoding = "UTF-8")
eventos[, `:=`(
  ticker = trimws(as.character(ticker)),
  fecha  = as.IDate(fecha, format = "%Y-%m-%d"),
  tipo   = toupper(trimws(as.character(tipo))),
  valor  = as.numeric(gsub(",", ".", as.character(valor)))
)]
eventos <- maestro[eventos, on = .(ticker, desde <= fecha, hasta >= fecha), nomatch = NULL]
setnames(eventos, "desde", "fecha")

splits <- eventos[tipo == "SPLIT", .(k_t = prod(valor)), by = .(id, fecha)]
divs   <- eventos[tipo == "DIVIDENDO", .(D_t = sum(valor)), by = .(id, fecha)]

# Salidas de bolsa (Regla 4 D4)
salidas <- fread(file.path(carpeta_datos, "salidas_de_bolsa.csv"), sep = ";", dec = ",", encoding = "UTF-8")
salidas[, `:=`(
  id            = trimws(as.character(id)),
  ultimo_dia    = as.IDate(ultimo_dia, format = "%Y-%m-%d"),
  retorno_final = as.numeric(retorno_final)
)]

# Eliminar filas de precios posteriores a ultimo_dia
precios <- salidas[, .(id, ultimo_dia)][precios, on = .(id)]
precios <- precios[is.na(ultimo_dia) | fecha <= ultimo_dia]
precios[, ultimo_dia := NULL]

# Cruzar con TC, splits y dividendos
precios <- dt_tc[precios, on = .(fecha)]
precios[, X_t := fifelse(moneda == "CLP", clp_por_usd, 1.0)]
precios <- splits[precios, on = .(id, fecha)]
precios[is.na(k_t), k_t := 1.0]
precios <- divs[precios, on = .(id, fecha)]
precios[is.na(D_t), D_t := 0.0]

# Regla 6 D4: Cálculo de retornos totales y retornos de precio (sin dividendo) en USD
setorder(precios, id, fecha)
precios[, `:=`(
  P_usd_prev = shift(cierre / X_t, 1L, type = "lag")
), by = id]

precios[!is.na(P_usd_prev), `:=`(
  r_total  = ((cierre * k_t + D_t) / X_t) / P_usd_prev - 1.0,
  r_precio = ((cierre * k_t) / X_t) / P_usd_prev - 1.0
)]

retornos_activos <- precios[!is.na(r_total), .(id, fecha, r_total, r_precio)]

# Incorporar retorno_final el primer día hábil del fondo posterior a ultimo_dia
if (nrow(salidas) > 0) {
  salidas_validas <- copy(salidas)
  salidas_validas[, fecha_salida := sapply(ultimo_dia, function(ud) {
    idx <- which(dias_fondo > ud)
    if (length(idx) > 0) dias_fondo[idx[1L]] else NA_integer_
  })]
  salidas_validas[, fecha_salida := as.IDate(fecha_salida, origin = "1970-01-01")]
  salidas_validas <- salidas_validas[!is.na(fecha_salida), .(
    id,
    fecha    = fecha_salida,
    r_total  = retorno_final,
    r_precio = retorno_final
  )]
  # Evitar duplicados si existiera algún cruce
  retornos_activos <- rbindlist(list(retornos_activos, salidas_validas))
  retornos_activos <- retornos_activos[, .(
    r_total  = sum(r_total),
    r_precio = sum(r_precio)
  ), by = .(id, fecha)]
}

# Regla 8 D4: Índice de mercado (promedio simple de emisores con retorno cada día hábil)
mercado_diario <- retornos_activos[, .(r_m = mean(r_total)), by = fecha]
panel <- mercado_diario[dt_dias, on = .(fecha)]
panel[is.na(r_m), r_m := 0.0]

# Regla 7 D4: Retornos de la cartera del RUT (pesos fijos, 0 en días sin retorno)
ret_cartera <- retornos_activos[cartera_rut, on = .(id), nomatch = NULL]
ret_cartera_diario <- ret_cartera[, .(
  r_p       = sum(peso * r_total),
  r_p_price = sum(peso * r_precio)
), by = fecha]

panel <- ret_cartera_diario[panel, on = .(fecha)]
panel[is.na(r_p), r_p := 0.0]
panel[is.na(r_p_price), r_p_price := 0.0]
setorder(panel, fecha)

# ==============================================================================
# 2. PIEZA D4: Riesgo de cartera, Backtesting y Beta de Mercado (10 métricas)
# ==============================================================================
param_d4 <- leer_parametros(file.path(carpeta_datos, "parametros_riesgo.csv"))
alfa_d4   <- param_d4$alfa[1]
v_d4      <- as.integer(param_d4$ventana[1])
inicio_d4 <- as.IDate(param_d4$inicio[1], format = "%Y-%m-%d")

panel_d4 <- panel[fecha >= inicio_d4]
n_d4     <- nrow(panel_d4)
r_d4     <- panel_d4$r_p
rm_d4    <- panel_d4$r_m
L_d4     <- -r_d4

N_DIAS   <- n_d4
RET_ACUM <- prod(1.0 + r_d4) - 1.0

# Muestra completa: VaR y ES Histórico y Normal
VAR_HIST   <- as.numeric(quantile(L_d4, probs = alfa_d4, type = 7))
ES_HIST    <- mean(L_d4[L_d4 >= VAR_HIST])
z_d4       <- qnorm(alfa_d4)
VAR_NORMAL <- -mean(r_d4) + sd(r_d4) * z_d4
ES_NORMAL  <- -mean(r_d4) + sd(r_d4) * (dnorm(z_d4) / (1.0 - alfa_d4))

# Backtest histórico (t = v + 1 ... n)
n_bt <- n_d4 - v_d4
incumpl_hist <- integer(n_bt)
for (idx in seq_len(n_bt)) {
  t_idx <- v_d4 + idx
  ventana_L <- L_d4[(t_idx - v_d4):(t_idx - 1L)]
  var_t <- as.numeric(quantile(ventana_L, probs = alfa_d4, type = 7))
  incumpl_hist[idx] <- as.integer(L_d4[t_idx] > var_t)
}

BT_INCUMPL_HIST <- sum(incumpl_hist)

# Test de Kupiec (POF)
p_esp <- 1.0 - alfa_d4
x_bt  <- BT_INCUMPL_HIST
T_bt  <- n_bt
p_obs <- x_bt / T_bt

logL_null <- (T_bt - x_bt) * log(1.0 - p_esp) + x_bt * log(p_esp)
logL_alt  <- (if (T_bt - x_bt > 0) (T_bt - x_bt) * log(1.0 - p_obs) else 0.0) +
  (if (x_bt > 0) x_bt * log(p_obs) else 0.0)
LR_kupiec <- -2.0 * (logL_null - logL_alt)
KUPIEC_PVALOR <- pchisq(LR_kupiec, df = 1, lower.tail = FALSE)

# Test de Independencia y Cobertura Condicional de Christoffersen (CC)
i_prev <- incumpl_hist[-T_bt]
i_curr <- incumpl_hist[-1L]
n00 <- sum(i_prev == 0L & i_curr == 0L)
n01 <- sum(i_prev == 0L & i_curr == 1L)
n10 <- sum(i_prev == 1L & i_curr == 0L)
n11 <- sum(i_prev == 1L & i_curr == 1L)

pi0 <- if ((n00 + n01) > 0) n01 / (n00 + n01) else 0.0
pi1 <- if ((n10 + n11) > 0) n11 / (n10 + n11) else 0.0
pi_all <- (n01 + n11) / (n00 + n01 + n10 + n11)

ll_ind_null <- (if ((n00 + n10) > 0 && (1 - pi_all) > 0) (n00 + n10) * log(1 - pi_all) else 0.0) +
  (if ((n01 + n11) > 0 && pi_all > 0) (n01 + n11) * log(pi_all) else 0.0)

ll_ind_alt  <- (if (n00 > 0 && (1 - pi0) > 0) n00 * log(1 - pi0) else 0.0) +
  (if (n01 > 0 && pi0 > 0) n01 * log(pi0) else 0.0) +
  (if (n10 > 0 && (1 - pi1) > 0) n10 * log(1 - pi1) else 0.0) +
  (if (n11 > 0 && pi1 > 0) n11 * log(pi1) else 0.0)

LR_ind <- -2.0 * (ll_ind_null - ll_ind_alt)
LR_cc  <- LR_kupiec + LR_ind
CHRIST_PVALOR_CC <- pchisq(LR_cc, df = 2, lower.tail = FALSE)

# Beta contra el mercado
BETA_MERCADO <- cov(r_d4, rm_d4) / var(rm_d4)

# ==============================================================================
# 3. PIEZA D5: Curva NSS, Opciones y Riesgo de Bonos (10 métricas)
# ==============================================================================
param_d5 <- leer_parametros(file.path(carpeta_datos, "parametros_D5.csv"))
fecha_val <- as.IDate(param_d5$fecha_valoracion[1], format = "%Y-%m-%d")
inicio_d5 <- as.IDate(param_d5$inicio[1], format = "%Y-%m-%d")
v_d5      <- as.integer(param_d5$ventana[1])
S0        <- param_d5$S0[1]
k_put     <- param_d5$k_put[1]
T_opt     <- param_d5$T[1]
shock_pb  <- param_d5$shock_pb[1]

# A. Limpieza y ajuste de curva Nelson-Siegel-Svensson (NSS)
tasas_raw <- fread(file.path(carpeta_datos, "tasas_mercado.csv"), comment.char = "#", encoding = "UTF-8")
tasas_raw[, `:=`(
  instrumento = trimws(as.character(instrumento)),
  plazo       = as.numeric(gsub(",", ".", as.character(plazo))),
  unidad      = tolower(trimws(as.character(unidad))),
  tasa        = as.numeric(gsub(",", ".", as.character(tasa))),
  convencion  = tolower(trimws(as.character(convencion))),
  estado      = tolower(trimws(as.character(estado))),
  version     = as.integer(version)
)]

# Solo estado ok y última versión por instrumento
tasas_ok <- tasas_raw[estado == "ok"]
setorder(tasas_ok, instrumento, -version)
tasas_ok <- tasas_ok[, .SD[1L], by = instrumento]

# Plazo m en años
tasas_ok[, m := fcase(
  unidad == "dias",  plazo / 365.0,
  unidad == "meses", plazo / 12.0,
  unidad == "anos",  plazo,
  default = plazo
)]

# Escala a fracción (si viene en %, ej. 4.51 -> 0.0451)
tasas_ok[, tasa_frac := fifelse(tasa > 0.5, tasa / 100.0, tasa)]

# Conversión a tasa cero continua z
tasas_ok[, z := fcase(
  convencion == "continua",          tasa_frac,
  convencion == "efectiva_anual",    log(1.0 + tasa_frac),
  convencion == "nominal_semestral", 2.0 * log(1.0 + tasa_frac / 2.0),
  default = tasa_frac
)]

# Grilla NSS: tau1 en {0.25, 0.50, ..., 5.0}, tau2 en {5.5, 6.0, ..., 20.0}
tau1_grid <- seq(0.25, 5.0, by = 0.25)
tau2_grid <- seq(5.5, 20.0, by = 0.5)

nss_loadings <- function(m, t1, t2) {
  x1 <- m / t1
  x2 <- m / t2
  f1 <- (1.0 - exp(-x1)) / x1
  f2 <- f1 - exp(-x1)
  f3 <- ((1.0 - exp(-x2)) / x2) - exp(-x2)
  cbind(1.0, f1, f2, f3)
}

mejor_sse <- Inf
mejor_beta <- NULL
mejor_t1 <- NA_real_
mejor_t2 <- NA_real_

m_vec <- tasas_ok$m
z_vec <- tasas_ok$z

for (t1 in tau1_grid) {
  for (t2 in tau2_grid) {
    X_mat <- nss_loadings(m_vec, t1, t2)
    fit <- lm.fit(X_mat, z_vec)
    sse <- sum(fit$residuals^2)
    if (sse < mejor_sse) {
      mejor_sse  <- sse
      mejor_beta <- fit$coefficients
      mejor_t1   <- t1
      mejor_t2   <- t2
    }
  }
}

eval_nss <- function(m_query) {
  X_q <- nss_loadings(m_query, mejor_t1, mejor_t2)
  as.numeric(X_q %*% mejor_beta)
}

R_T <- eval_nss(T_opt)

# B. Subyacente a fecha_valoracion (retornos de precio para sigma, dividendos para q)
panel_d5 <- panel[fecha >= inicio_d5 & fecha <= fecha_val]
n_d5     <- nrow(panel_d5)
rp_precio_d5 <- panel_d5$r_p_price
div_diario_d5 <- panel_d5$r_p - panel_d5$r_p_price

Q_DIVIDENDOS <- log(1.0 + sum(tail(div_diario_d5, 252L)))
SIGMA_HIST   <- sd(tail(rp_precio_d5, v_d5)) * sqrt(252.0)

# C. Opciones Black-Scholes con dividendo continuo (Merton) usando SIGMA_HIST
# Nota: Verificar si la herramienta usa SIGMA_HIST o SIGMA_GARCH_T; en E3 D5 se reportan
# R_T, Q_DIVIDENDOS, SIGMA_HIST, BS_PUT, PUT_DELTA, COLLAR_K_CALL.
# En D5, la valoración principal usa SIGMA_GARCH_T (Regla B/C D5). Calculamos SIGMA_GARCH_T:
a_d5 <- param_d5$garch_alfa[1]
b_d5 <- param_d5$garch_beta[1]
h_dias <- as.integer(param_d5$horizonte_dias[1])

s2_init_d5 <- var(rp_precio_d5[1:v_d5])
w_d5       <- (1.0 - a_d5 - b_d5) * s2_init_d5
s2_t       <- s2_init_d5
if (n_d5 > v_d5) {
  for (t_idx in (v_d5 + 1L):n_d5) {
    s2_t <- w_d5 + a_d5 * (rp_precio_d5[t_idx - 1L]^2) + b_d5 * s2_t
  }
}
# Pronóstico día n+1 y siguientes h_dias - 1 días
s2_next <- w_d5 + a_d5 * (rp_precio_d5[n_d5]^2) + b_d5 * s2_t
ab_d5   <- a_d5 + b_d5
s2_pron <- numeric(h_dias)
s2_pron[1L] <- s2_next
if (h_dias > 1L) {
  for (k in 2L:h_dias) {
    s2_pron[k] <- w_d5 + ab_d5 * s2_pron[k - 1L]
  }
}
SIGMA_GARCH_T <- sqrt(252.0 * mean(s2_pron))

bs_merton <- function(S, K, r, q, sigma, T_mat, tipo = "put") {
  d1 <- (log(S / K) + (r - q + 0.5 * sigma^2) * T_mat) / (sigma * sqrt(T_mat))
  d2 <- d1 - sigma * sqrt(T_mat)
  if (tipo == "call") {
    return(S * exp(-q * T_mat) * pnorm(d1) - K * exp(-r * T_mat) * pnorm(d2))
  } else {
    return(K * exp(-r * T_mat) * pnorm(-d2) - S * exp(-q * T_mat) * pnorm(-d1))
  }
}

K_put_abs <- k_put * S0
d1_put    <- (log(S0 / K_put_abs) + (R_T - Q_DIVIDENDOS + 0.5 * SIGMA_GARCH_T^2) * T_opt) / (SIGMA_GARCH_T * sqrt(T_opt))
BS_PUT    <- bs_merton(S0, K_put_abs, R_T, Q_DIVIDENDOS, SIGMA_GARCH_T, T_opt, "put")
PUT_DELTA <- exp(-Q_DIVIDENDOS * T_opt) * (pnorm(d1_put) - 1.0)

# Collar de costo cero: encontrar K_c > S0 tal que Call(K_c) = BS_PUT
COLLAR_K_CALL <- uniroot(
  f = function(kc) bs_merton(S0, kc, R_T, Q_DIVIDENDOS, SIGMA_GARCH_T, T_opt, "call") - BS_PUT,
  interval = c(S0, S0 * 5.0),
  tol = 1e-12
)$root

# D. Cartera de Bonos (vigentes: vencimiento > fecha_valoracion)
bonos <- fread(file.path(carpeta_datos, "bonos_fondo.csv"), encoding = "UTF-8")
bonos[, `:=`(
  bono            = trimws(as.character(bono)),
  nominal_usd_mm  = as.numeric(gsub(",", ".", as.character(nominal_usd_mm))),
  cupon_anual_pct = as.numeric(gsub(",", ".", as.character(cupon_anual_pct))),
  frecuencia      = as.integer(frecuencia),
  vencimiento     = as.IDate(vencimiento, format = "%Y-%m-%d")
)]

bonos_vig <- bonos[vencimiento > fecha_val]

# Construir cronograma completo de flujos de caja de la cartera de bonos
flujos_lista <- lapply(seq_len(nrow(bonos_vig)), function(i) {
  b <- bonos_vig[i]
  meses_paso <- 12L / b$frecuencia
  # Generar fechas hacia atrás desde el vencimiento
  fechas_cup <- seq(from = as.Date(b$vencimiento), to = as.Date(fecha_val), by = paste0("-", meses_paso, " months"))
  fechas_cup <- as.IDate(fechas_cup[fechas_cup > as.Date(fecha_val)])
  fechas_cup <- sort(fechas_cup)
  
  cupon_pago <- b$nominal_usd_mm * (b$cupon_anual_pct / 100.0) / b$frecuencia
  flujos <- rep(cupon_pago, length(fechas_cup))
  flujos[length(flujos)] <- flujos[length(flujos)] + b$nominal_usd_mm
  
  data.table(
    t_anios = as.numeric(fechas_cup - fecha_val) / 365.0,
    cf      = flujos
  )
})
flujos_totales <- rbindlist(flujos_lista)

valorar_bonos <- function(shift_y = 0.0) {
  z_t <- eval_nss(flujos_totales$t_anios) + shift_y
  sum(flujos_totales$cf * exp(-z_t * flujos_totales$t_anios))
}

h_bp <- 0.0001 # 1 pb = 0.0001
V_0       <- valorar_bonos(0.0)
V_menos_h <- valorar_bonos(-h_bp)
V_mas_h   <- valorar_bonos(+h_bp)

VALOR_BONOS       <- V_0
DURACION_MOD      <- (V_menos_h - V_mas_h) / (2.0 * V_0 * h_bp)
CONVEXIDAD        <- (V_mas_h + V_menos_h - 2.0 * V_0) / (V_0 * (h_bp^2))
dy_shock          <- shock_pb / 10000.0
V_shock           <- valorar_bonos(dy_shock)
CAMBIO_SHOCK_REAL <- (V_shock - V_0) / V_0

# ==============================================================================
# 4. PIEZA D6: Habilidad vs. Suerte (Newey-West) y Pronóstico GARCH/QLIKE (10 métricas)
# ==============================================================================
param_d6  <- leer_parametros(file.path(carpeta_datos, "parametros_D6.csv"))
inicio_d6 <- as.IDate(param_d6$inicio[1], format = "%Y-%m-%d")
fin_est   <- as.IDate(param_d6$fin_estimacion[1], format = "%Y-%m-%d")
v_d6      <- as.integer(param_d6$ventana[1])
lambda_d6 <- param_d6$lambda[1]

# Tasa libre de riesgo tbill_3m.csv (DATE en MM/DD/YYYY, DTB3 en % anual, "." = NA)
tbill <- fread(file.path(carpeta_datos, "tbill_3m.csv"), na.strings = c(".", "NA", ""), encoding = "UTF-8")
tbill[, `:=`(
  fecha = as.IDate(DATE, format = "%m/%d/%Y"),
  dtb3  = as.numeric(gsub(",", ".", as.character(DTB3)))
)]
tbill <- tbill[!is.na(dtb3), .(fecha, dtb3)]
setorder(tbill, fecha)
tbill <- tbill[, .SD[.N], by = fecha]

panel_d6 <- copy(panel[fecha >= inicio_d6])
panel_d6 <- tbill[panel_d6, on = .(fecha), roll = Inf]
if (any(is.na(panel_d6$dtb3))) {
  panel_d6[, dtb3 := nafill(dtb3, type = "nocb")]
}
panel_d6[, `:=`(
  rf   = (dtb3 / 100.0) / 252.0,
  ex_p = r_p - (dtb3 / 100.0) / 252.0,
  ex_m = r_m - (dtb3 / 100.0) / 252.0
)]
setorder(panel_d6, fecha)

is_dt  <- panel_d6[fecha <= fin_est]
oos_dt <- panel_d6[fecha > fin_est]
n_is   <- nrow(is_dt)

# C. Habilidad o Suerte dentro de muestra (IS)
e_vec  <- is_dt$ex_p
em_vec <- is_dt$ex_m
e_bar  <- mean(e_vec)

T_CLASICO <- e_bar / (sd(e_vec) / sqrt(n_is))

L_nw <- floor(4.0 * ((n_is / 100.0)^(2.0 / 9.0)))
e_cent <- e_vec - e_bar
gamma0 <- sum(e_cent^2) / n_is
V_nw   <- gamma0
if (L_nw >= 1L) {
  for (j in seq_len(L_nw)) {
    w_j <- 1.0 - (j / (L_nw + 1.0))
    gamma_j <- sum(e_cent[(j + 1L):n_is] * e_cent[1L:(n_is - j)]) / n_is
    V_nw <- V_nw + 2.0 * w_j * gamma_j
  }
}
T_NW <- e_bar / sqrt(V_nw / n_is)

# Regresión CAPM MCO + Errores Estándar Newey-West (sin corrección por g.l.)
X_capm   <- cbind(1.0, em_vec)
XtX_inv  <- solve(crossprod(X_capm))
beta_ols <- as.numeric(XtX_inv %*% crossprod(X_capm, e_vec))
u_vec    <- as.numeric(e_vec - X_capm %*% beta_ols)

S_nw <- crossprod(X_capm * u_vec) # sum_t u_t^2 x_t x_t'
if (L_nw >= 1L) {
  for (j in seq_len(L_nw)) {
    w_j <- 1.0 - (j / (L_nw + 1.0))
    X_curr <- X_capm[(j + 1L):n_is, , drop = FALSE] * u_vec[(j + 1L):n_is]
    X_lag  <- X_capm[1L:(n_is - j), , drop = FALSE] * u_vec[1L:(n_is - j)]
    cross_j <- crossprod(X_curr, X_lag)
    S_nw <- S_nw + w_j * (cross_j + t(cross_j))
  }
}
V_beta_nw <- XtX_inv %*% S_nw %*% XtX_inv
se_alfa_nw <- sqrt(V_beta_nw[1L, 1L])

ALFA_ANUAL <- 252.0 * beta_ols[1L]
T_ALFA_NW  <- beta_ols[1L] / se_alfa_nw

# D. Estimación GARCH(1,1) por grilla dentro de muestra sobre r_p (media cero)
r_is   <- is_dt$r_p
r2_is  <- r_is^2
s0_is  <- var(r_is)

alpha_grid <- seq(0.01, 0.30, by = 0.01)
beta_grid  <- seq(0.50, 0.98, by = 0.01)

mejor_ll     <- -Inf
GARCH_ALFA   <- NA_real_
GARCH_BETA   <- NA_real_

# Bucle optimizado en R para la grilla (~1.300 pares válidos)
for (a_cand in alpha_grid) {
  for (b_cand in beta_grid) {
    if ((a_cand + b_cand) >= 0.995) next
    w_cand <- (1.0 - a_cand - b_cand) * s0_is
    sig2 <- numeric(n_is)
    sig2[1L] <- s0_is
    for (t_idx in 2L:n_is) {
      sig2[t_idx] <- w_cand + a_cand * r2_is[t_idx - 1L] + b_cand * sig2[t_idx - 1L]
    }
    ll <- -0.5 * sum(log(2.0 * pi) + log(sig2) + r2_is / sig2)
    if (ll > mejor_ll) {
      mejor_ll   <- ll
      GARCH_ALFA <- a_cand
      GARCH_BETA <- b_cand
    }
  }
}

# E. Validación fuera de muestra (OOS) y QLIKE
r_full  <- panel_d6$r_p
r2_full <- r_full^2
n_full  <- nrow(panel_d6)

# Recursiones completas desde t = 1 (con arranque s0_is) hasta n_full
h_ewma  <- numeric(n_full)
h_garch <- numeric(n_full)
h_ewma[1L]  <- s0_is
h_garch[1L] <- s0_is
w_opt <- (1.0 - GARCH_ALFA - GARCH_BETA) * s0_is

for (t_idx in 2L:n_full) {
  h_ewma[t_idx]  <- lambda_d6 * h_ewma[t_idx - 1L] + (1.0 - lambda_d6) * r2_full[t_idx - 1L]
  h_garch[t_idx] <- w_opt + GARCH_ALFA * r2_full[t_idx - 1L] + GARCH_BETA * h_garch[t_idx - 1L]
}

idx_oos <- which(panel_d6$fecha > fin_est)
n_oos   <- length(idx_oos)

h_hist_oos  <- numeric(n_oos)
h_ewma_oos  <- h_ewma[idx_oos]
h_garch_oos <- h_garch[idx_oos]
r2_oos      <- r2_full[idx_oos]

for (k in seq_len(n_oos)) {
  t_pos <- idx_oos[k]
  h_hist_oos[k] <- var(r_full[(t_pos - v_d6):(t_pos - 1L)])
}

QLIKE_HIST  <- mean(log(h_hist_oos)  + r2_oos / h_hist_oos)
QLIKE_EWMA  <- mean(log(h_ewma_oos)  + r2_oos / h_ewma_oos)
QLIKE_GARCH <- mean(log(h_garch_oos) + r2_oos / h_garch_oos)

qlikes <- c(QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH)
MEJOR_MODELO <- as.character(which.min(qlikes)) # 1: Histórica, 2: RiskMetrics, 3: GARCH

# ==============================================================================
# 5. Exportación estricta de <carpeta_salida>/resultados_E3.csv (30 métricas)
# ==============================================================================
fmt_val <- function(x) {
  if (is.character(x)) return(x)
  formatC(x, digits = 12, format = "fg", decimal.mark = ".")
}

resultados <- data.table(
  metrica = c(
    "N_DIAS", "RET_ACUM", "VAR_HIST", "ES_HIST", "VAR_NORMAL",
    "ES_NORMAL", "BT_INCUMPL_HIST", "KUPIEC_PVALOR", "CHRIST_PVALOR_CC", "BETA_MERCADO",
    "R_T", "Q_DIVIDENDOS", "SIGMA_HIST", "BS_PUT", "PUT_DELTA",
    "COLLAR_K_CALL", "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "CAMBIO_SHOCK_REAL",
    "T_CLASICO", "T_NW", "ALFA_ANUAL", "T_ALFA_NW", "GARCH_ALFA",
    "GARCH_BETA", "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO"
  ),
  valor = c(
    as.character(N_DIAS),
    fmt_val(RET_ACUM),
    fmt_val(VAR_HIST),
    fmt_val(ES_HIST),
    fmt_val(VAR_NORMAL),
    fmt_val(ES_NORMAL),
    as.character(BT_INCUMPL_HIST),
    fmt_val(KUPIEC_PVALOR),
    fmt_val(CHRIST_PVALOR_CC),
    fmt_val(BETA_MERCADO),
    fmt_val(R_T),
    fmt_val(Q_DIVIDENDOS),
    fmt_val(SIGMA_HIST),
    fmt_val(BS_PUT),
    fmt_val(PUT_DELTA),
    fmt_val(COLLAR_K_CALL),
    fmt_val(VALOR_BONOS),
    fmt_val(DURACION_MOD),
    fmt_val(CONVEXIDAD),
    fmt_val(CAMBIO_SHOCK_REAL),
    fmt_val(T_CLASICO),
    fmt_val(T_NW),
    fmt_val(ALFA_ANUAL),
    fmt_val(T_ALFA_NW),
    fmt_val(GARCH_ALFA),
    fmt_val(GARCH_BETA),
    fmt_val(QLIKE_HIST),
    fmt_val(QLIKE_EWMA),
    fmt_val(QLIKE_GARCH),
    MEJOR_MODELO
  )
)

ruta_salida <- file.path(carpeta_salida, "resultados_E3.csv")
fwrite(resultados, ruta_salida, sep = ",", dec = ".", quote = FALSE)

cat("Ejecución completada con éxito para el RUT:", rut_objetivo, "\n")
cat("Archivo generado en:", ruta_salida, "\n")
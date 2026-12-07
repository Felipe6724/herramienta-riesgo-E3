# =============================================================================
# Herramienta de riesgo de cartera (FIN443, Examen E3, Parte B)
# Autor: Felipe Urrutia Acevedo
#
# Uso:  Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
#
# Une en un solo comando las piezas de los desafíos:
#   D4  datos crudos -> retornos en USD -> VaR, ES y backtest
#   D5  curva NSS -> put protectora y collar -> riesgo de tasas de los bonos
#   D6  ¿habilidad o suerte? (Newey-West) y ¿qué modelo de volatilidad pronostica mejor?
#
# Escribe en <carpeta_salida>:
#   resultados_E3.csv   las 30 métricas del contrato (metrica,valor), en fracciones
#   riesgo_D4.csv, resultados_D5.csv, resultados_D6.csv   salidas completas de cada pieza
#   calidad_datos_E3.csv   problemas de los datos crudos que la herramienta corrigió
#   cifras_memo_E3.csv     cifras extra que usa el memo (trazabilidad)
# No modifica la carpeta de datos y no usa rutas fijas.
#
#   0. Argumentos y utilidades de lectura
#   1. Lectura de las bases (una sola vez) y cartera del RUT
#   2. Limpieza de precios y retornos en USD (reglas del D4)
#   3. D4: riesgo y backtest
#   4. D5: curva, opciones y bonos
#   5. D6: habilidad o suerte, GARCH y validación fuera de muestra
#   6. Escritura del contrato
#   7. Salidas complementarias (no son parte del contrato)
# =============================================================================

t_inicio <- Sys.time()
suppressPackageStartupMessages(library(data.table))
options(datatable.showProgress = FALSE, scipen = 100)

# -----------------------------------------------------------------------------
# 0. Argumentos y utilidades
# -----------------------------------------------------------------------------
args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 3) stop("Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>")
DATOS  <- normalizePath(args[1], mustWork = TRUE)
SALIDA <- args[3]
dir.create(SALIDA, showWarnings = FALSE, recursive = TRUE)
ruta <- function(a) file.path(DATOS, a)

# RUT sin puntos ni espacios, con guion y dígito verificador en mayúscula (21.609.086-1 -> 21609086-1)
normalizar_rut <- function(x) {
  x <- toupper(gsub("[^0-9kK-]", "", as.character(x)))
  sin_guion <- !grepl("-", x)
  x[sin_guion] <- paste0(substr(x[sin_guion], 1, nchar(x[sin_guion]) - 1), "-",
                         substr(x[sin_guion], nchar(x[sin_guion]), nchar(x[sin_guion])))
  x
}
RUT <- normalizar_rut(args[2])

# Líneas iniciales que son comentario (#) o vacías: se saltan al leer
lineas_a_saltar <- function(archivo) {
  x <- readLines(archivo, n = 50, warn = FALSE, encoding = "UTF-8")
  k <- 0L
  while (k < length(x) && (grepl("^\\s*#", x[k + 1]) || !nzchar(trimws(x[k + 1])))) k <- k + 1L
  k
}
# Lee un archivo detectando el formato: con ";" es chileno (; y coma decimal), si no internacional
leer <- function(archivo, como_texto = NULL) {
  archivo <- ruta(archivo)
  k <- lineas_a_saltar(archivo)
  cab <- readLines(archivo, n = k + 1, warn = FALSE, encoding = "UTF-8")[k + 1]
  sep <- if (grepl(";", cab)) ";" else ","
  dec <- if (sep == ";") "," else "."
  dt <- fread(archivo, sep = sep, dec = dec, skip = k, encoding = "UTF-8", na.strings = NULL,
              colClasses = if (is.null(como_texto)) "character" else list(character = como_texto))
  setnames(dt, tolower(trimws(names(dt))))
  dt
}
# Número con coma o punto decimal; lo que no es número ("." , "", "NA") queda NA
a_numero <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  x <- trimws(gsub('"', "", as.character(x)))
  coma <- grepl(",", x, fixed = TRUE)
  x[coma] <- gsub(".", "", x[coma], fixed = TRUE)
  x[coma] <- sub(",", ".", x[coma], fixed = TRUE)
  suppressWarnings(as.numeric(x))
}
# Fechas de las bases: aaaa-mm-dd, dd/mm/aaaa, dd-mm-aaaa, aaaa/mm/dd (se convierten los valores únicos)
a_fecha <- function(x) {
  x <- trimws(as.character(x)); u <- unique(x)
  d <- as.IDate(rep(NA_integer_, length(u)))
  for (fm in list(c("^\\d{4}-\\d{1,2}-\\d{1,2}$", "%Y-%m-%d"), c("^\\d{1,2}/\\d{1,2}/\\d{4}$", "%d/%m/%Y"),
                  c("^\\d{1,2}-\\d{1,2}-\\d{4}$", "%d-%m-%Y"), c("^\\d{4}/\\d{1,2}/\\d{1,2}$", "%Y/%m/%d"))) {
    i <- grepl(fm[1], u); if (any(i)) d[i] <- as.IDate(u[i], format = fm[2])
  }
  d[match(x, u)]
}
# Fechas del proveedor de la T-bill (D6): de EE.UU. (mm/dd/aaaa), pero se decide mirando los datos:
# si algún primer número es > 12 y ningún segundo lo es, el archivo viene día primero.
a_fecha_proveedor <- function(x) {
  x <- trimws(gsub('"', "", as.character(x)))
  d <- as.IDate(rep(NA_integer_, length(x)))
  iso <- grepl("^\\d{4}[-/]\\d{1,2}[-/]\\d{1,2}$", x)
  d[iso] <- as.IDate(gsub("/", "-", x[iso]), format = "%Y-%m-%d")
  num <- grepl("^\\d{1,2}[-/.]\\d{1,2}[-/.]\\d{2,4}$", x)
  if (any(num)) {
    p <- tstrsplit(x[num], "[-/.]")
    a <- as.integer(p[[1]]); b <- as.integer(p[[2]]); y <- as.integer(p[[3]])
    y <- ifelse(y < 100, 2000L + y, y)
    dia_primero <- any(a > 12) && !any(b > 12)
    d[num] <- as.IDate(sprintf("%04d-%02d-%02d", y, if (dia_primero) b else a, if (dia_primero) a else b))
  }
  d
}
col <- function(dt, nombres) {
  n <- intersect(nombres, names(dt))
  if (length(n) == 0) stop("No encuentro la columna: ", paste(nombres, collapse = "/"))
  n[1]
}
xlogy <- function(x, y) ifelse(x == 0, 0, x * log(y))
sin_tildes <- function(x) tolower(trimws(iconv(x, "UTF-8", "ASCII//TRANSLIT")))

# -----------------------------------------------------------------------------
# 1. Lectura de las bases y cartera del RUT
# -----------------------------------------------------------------------------
carteras <- leer("carteras_E3.csv")
carteras[, rut := normalizar_rut(rut)]
cartera <- carteras[rut == RUT, .(id = trimws(id), peso = a_numero(peso))]
if (nrow(cartera) == 0) stop("El RUT ", RUT, " no está en carteras_E3.csv")
cartera <- cartera[, .(peso = sum(peso)), by = id]          # por si un emisor viniera repetido
SUMA_PESOS <- sum(cartera$peso)

maestro <- leer("maestro_emisores.csv")
maestro[, `:=`(id = trimws(id), ticker = trimws(ticker), moneda = toupper(trimws(moneda)),
               desde = a_fecha(desde), hasta = a_fecha(hasta))]

leer_precios <- function(archivo) {
  p <- leer(archivo)
  data.table(fecha   = a_fecha(p[[col(p, c("fecha", "date"))]]),
             ticker  = trimws(p[[col(p, "ticker")]]),
             precio  = a_numero(p[[col(p, c("cierre", "close", "precio", "price"))]]),
             version = a_numero(p[[col(p, "version")]]))
}
precios <- rbindlist(list(leer_precios("precios_SCL.csv"), leer_precios("precios_NYC.csv")))
FILAS_PRECIOS <- nrow(precios)

tc <- leer("tipo_cambio.csv")
tc <- data.table(fecha = a_fecha(tc[[1]]), x = a_numero(tc[[2]]))
tc <- unique(tc[!is.na(fecha) & !is.na(x)], by = "fecha", fromLast = TRUE)
setkey(tc, fecha)

ev <- leer("eventos_corporativos.csv")
ev <- data.table(ticker = trimws(ev$ticker), fecha = a_fecha(ev$fecha),
                 tipo = toupper(trimws(ev$tipo)), valor = a_numero(ev$valor))

sal <- leer("salidas_de_bolsa.csv")
sal <- data.table(id = trimws(sal$id), ultimo_dia = a_fecha(sal$ultimo_dia),
                  retorno_final = a_numero(sal$retorno_final))

# -----------------------------------------------------------------------------
# 2. Limpieza y retornos en USD (reglas del D4)
# -----------------------------------------------------------------------------
precios <- precios[!is.na(fecha)]
dias <- sort(unique(precios$fecha))                                  # regla 1: días hábiles del fondo (ambas bolsas)

setorder(precios, ticker, fecha, -version)                           # regla 2: vale la versión más alta
n_antes <- nrow(precios)
precios <- unique(precios, by = c("ticker", "fecha"))
PARES_DUPLICADOS <- n_antes - nrow(precios)

precios <- maestro[precios, on = .(ticker, desde <= fecha, hasta >= fecha),       # regla 3: ticker -> id vigente
                   .(id = x.id, moneda = x.moneda, fecha = i.fecha, precio = i.precio)]
precios <- precios[!is.na(id)]

precios[sal, ultimo_dia := i.ultimo_dia, on = "id"]                   # regla 4: nada después de la salida
FILAS_POST_SALIDA <- precios[!is.na(ultimo_dia) & fecha > ultimo_dia, .N]
precios <- precios[is.na(ultimo_dia) | fecha <= ultimo_dia][, ultimo_dia := NULL]
idx <- findInterval(sal$ultimo_dia, dias) + 1L                        # retorno_final: primer día del fondo después
sal[, dia_salida := dias[ifelse(!is.na(idx) & idx <= length(dias), idx, NA_integer_)]]

tc_dias <- tc[J(dias), roll = Inf]                                    # regla 5: último tipo de cambio disponible
if (anyNA(tc_dias$x)) tc_dias[is.na(x), x := tc[J(tc_dias[is.na(x)]$fecha), roll = -Inf]$x]
DIAS_SIN_TC <- sum(!dias %in% tc$fecha)

ev <- maestro[ev, on = .(ticker, desde <= fecha, hasta >= fecha),     # regla 6: splits y dividendos por id
              .(id = x.id, fecha = i.fecha, tipo = i.tipo, valor = i.valor)][!is.na(id)]
ev_dia <- ev[, .(k = prod(valor[tipo == "SPLIT"]), D = sum(valor[tipo == "DIVIDENDO"])), by = .(id, fecha)]
precios[ev_dia, `:=`(k = i.k, D = i.D), on = .(id, fecha)]
precios[is.na(k), k := 1]; precios[is.na(D), D := 0]
precios[, X := 1]
precios[moneda == "CLP", X := tc_dias$x[match(fecha, tc_dias$fecha)]]
setorder(precios, id, fecha)
precios[, `:=`(P_ant = shift(precio), X_ant = shift(X)), by = id]
precios[, r       := ((precio * k + D) / X) / (P_ant / X_ant) - 1]   # retorno total en USD
precios[, r_prec  := ((precio * k) / X) / (P_ant / X_ant) - 1]       # retorno de precio (sin dividendo), para el D5

ret <- rbindlist(list(
  precios[!is.na(r), .(id, fecha, r, r_prec)],
  sal[!is.na(dia_salida), .(id, fecha = dia_salida, r = retorno_final, r_prec = retorno_final)]))
rm(precios); invisible(gc())

# Series diarias sobre TODOS los días del fondo (día sin fila del emisor = retorno 0)
cart_dt <- ret[cartera, on = "id", nomatch = 0][, .(rt = sum(peso * r), rpr = sum(peso * r_prec)), by = fecha]
RT  <- cart_dt$rt[match(dias, cart_dt$fecha)];  RT[is.na(RT)]   <- 0   # cartera, retorno total
RPR <- cart_dt$rpr[match(dias, cart_dt$fecha)]; RPR[is.na(RPR)] <- 0   # cartera, retorno de precio
mk  <- ret[, .(rm = mean(r)), by = fecha]
RM  <- mk$rm[match(dias, mk$fecha)];            RM[is.na(RM)]   <- 0   # mercado equiponderado
EMISORES_CARTERA_CON_DATOS <- ret[id %in% cartera$id, uniqueN(id)]

# -----------------------------------------------------------------------------
# 3. D4: riesgo y backtest (parametros_riesgo.csv)
# -----------------------------------------------------------------------------
p4 <- leer("parametros_riesgo.csv")
ALFA4 <- a_numero(p4$alfa[1]); V4 <- as.integer(a_numero(p4$ventana[1])); INICIO4 <- a_fecha(p4$inicio[1])
LAM4 <- a_numero(p4$lambda[1]); GA4 <- a_numero(p4$garch_alfa[1]); GB4 <- a_numero(p4$garch_beta[1])
Z4 <- qnorm(ALFA4)

u4  <- dias >= INICIO4
rp  <- RT[u4]; rmk <- RM[u4]; n4 <- length(rp); L <- -rp
q4  <- function(x) unname(quantile(x, ALFA4, type = 7))

VAR_HIST   <- q4(L)
ES_HIST    <- mean(L[L >= VAR_HIST])
VAR_NORMAL <- -mean(rp) + sd(rp) * Z4
ES_NORMAL  <- -mean(rp) + sd(rp) * dnorm(Z4) / (1 - ALFA4)
RET_ACUM   <- prod(1 + rp) - 1

bt <- (V4 + 1):n4                                   # día t usa las V4 pérdidas anteriores (t-V4 .. t-1)
var_hist <- es_hist <- var_norm <- rep(NA_real_, n4)
for (t in bt) {
  w <- L[(t - V4):(t - 1)]; q <- q4(w)
  var_hist[t] <- q; es_hist[t] <- mean(w[w >= q]); var_norm[t] <- mean(w) + sd(w) * Z4
}
s2_ini <- var(rp[1:V4]); OM4 <- (1 - GA4 - GB4) * s2_ini
s2_rm <- s2_g <- rep(NA_real_, n4); s2_rm[V4 + 1] <- s2_g[V4 + 1] <- s2_ini
for (t in (V4 + 2):n4) {
  s2_rm[t] <- LAM4 * s2_rm[t - 1] + (1 - LAM4) * rp[t - 1]^2
  s2_g[t]  <- OM4 + GA4 * rp[t - 1]^2 + GB4 * s2_g[t - 1]
}
var_rm <- Z4 * sqrt(s2_rm); var_g <- Z4 * sqrt(s2_g)
e_fhs <- L / sqrt(s2_rm); var_fhs <- rep(NA_real_, n4)
bt_fhs <- if (n4 >= 2 * V4 + 1) (2 * V4 + 1):n4 else integer(0)
for (t in bt_fhs) var_fhs[t] <- sqrt(s2_rm[t]) * q4(e_fhs[(t - V4):(t - 1)])
s2_rm_sig <- LAM4 * s2_rm[n4] + (1 - LAM4) * rp[n4]^2
VAR_RM_SIG    <- Z4 * sqrt(s2_rm_sig)
VAR_GARCH_SIG <- Z4 * sqrt(OM4 + GA4 * rp[n4]^2 + GB4 * s2_g[n4])
VAR_FHS_SIG   <- sqrt(s2_rm_sig) * q4(e_fhs[(n4 - V4 + 1):n4])

kupiec <- function(I, p) {
  T <- length(I); N <- sum(I); ph <- N / T
  lr <- -2 * (xlogy(T - N, 1 - p) + xlogy(N, p) - xlogy(T - N, 1 - ph) - xlogy(N, ph))
  c(lr = lr, pv = pchisq(lr, 1, lower.tail = FALSE))
}
christoffersen <- function(I, p) {
  a <- I[-length(I)]; b <- I[-1]
  n00 <- sum(a == 0 & b == 0); n01 <- sum(a == 0 & b == 1); n10 <- sum(a == 1 & b == 0); n11 <- sum(a == 1 & b == 1)
  p01 <- if (n00 + n01 > 0) n01 / (n00 + n01) else 0
  p11 <- if (n10 + n11 > 0) n11 / (n10 + n11) else 0
  pi1 <- (n01 + n11) / (n00 + n01 + n10 + n11)
  lr_ind <- -2 * ((xlogy(n00 + n10, 1 - pi1) + xlogy(n01 + n11, pi1)) -
                  (xlogy(n00, 1 - p01) + xlogy(n01, p01) + xlogy(n10, 1 - p11) + xlogy(n11, p11)))
  lr_cc <- kupiec(I, p)[["lr"]] + lr_ind
  c(lr_ind = lr_ind, pv_ind = pchisq(lr_ind, 1, lower.tail = FALSE), lr_cc = lr_cc, pv_cc = pchisq(lr_cc, 2, lower.tail = FALSE))
}
p_inc <- 1 - ALFA4
I_h <- as.integer(L[bt] > var_hist[bt]); I_n <- as.integer(L[bt] > var_norm[bt])
I_r <- as.integer(L[bt] > var_rm[bt]);   I_g <- as.integer(L[bt] > var_g[bt])
I_f <- as.integer(L[bt_fhs] > var_fhs[bt_fhs])
k_h <- kupiec(I_h, p_inc); c_h <- christoffersen(I_h, p_inc)
BETA_MERCADO <- cov(rp, rmk) / var(rmk)
ES_BT_Z2 <- sum(L[bt] * I_h / es_hist[bt]) / (length(bt) * (1 - ALFA4)) - 1

# Backtest de los cinco modelos (lo usa el memo para recomendar)
bt_modelo <- function(nombre, I) {
  k <- kupiec(I, p_inc); cc <- christoffersen(I, p_inc)
  data.table(modelo = nombre, dias = length(I), incumplimientos = sum(I), esperados = length(I) * p_inc,
             tasa = mean(I), p_kupiec = k[["pv"]], p_ind = cc[["pv_ind"]], p_cc = cc[["pv_cc"]])
}
BACKTEST_MODELOS <- rbind(bt_modelo("historico", I_h), bt_modelo("normal", I_n), bt_modelo("riskmetrics", I_r),
                          bt_modelo("garch", I_g), bt_modelo("fhs", I_f))

riesgo_D4 <- data.table(
  metrica = c("VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "VAR_RM_SIGUIENTE", "VAR_GARCH_SIGUIENTE",
              "VAR_FHS_SIGUIENTE", "N_DIAS", "RET_ACUM", "BT_N_OBS", "BT_INCUMPL_HIST", "BT_INCUMPL_NORMAL",
              "BT_INCUMPL_RM", "BT_INCUMPL_GARCH", "KUPIEC_LR", "KUPIEC_PVALOR", "CHRIST_LR_IND", "CHRIST_PVALOR_IND",
              "CHRIST_LR_CC", "CHRIST_PVALOR_CC", "KUPIEC_PVALOR_RM", "CHRIST_PVALOR_CC_RM", "KUPIEC_PVALOR_GARCH",
              "CHRIST_PVALOR_CC_GARCH", "BT_N_OBS_FHS", "BT_INCUMPL_FHS", "KUPIEC_PVALOR_FHS", "ES_BT_Z2",
              "RET_ACUM_MERCADO", "BETA_MERCADO", "VAR_HIST_ACTIVO"),
  valor = c(VAR_HIST, ES_HIST, VAR_NORMAL, ES_NORMAL, VAR_RM_SIG, VAR_GARCH_SIG, VAR_FHS_SIG,
            n4, RET_ACUM, length(bt), sum(I_h), sum(I_n), sum(I_r), sum(I_g),
            k_h[["lr"]], k_h[["pv"]], c_h[["lr_ind"]], c_h[["pv_ind"]], c_h[["lr_cc"]], c_h[["pv_cc"]],
            kupiec(I_r, p_inc)[["pv"]], christoffersen(I_r, p_inc)[["pv_cc"]],
            kupiec(I_g, p_inc)[["pv"]], christoffersen(I_g, p_inc)[["pv_cc"]],
            length(bt_fhs), sum(I_f), kupiec(I_f, p_inc)[["pv"]], ES_BT_Z2,
            prod(1 + rmk) - 1, BETA_MERCADO, q4(rmk - rp)))

# -----------------------------------------------------------------------------
# 4. D5: curva NSS, put protectora, collar y bonos (parametros_D5.csv)
# -----------------------------------------------------------------------------
p5 <- leer("parametros_D5.csv")
VALORACION <- a_fecha(p5$fecha_valoracion[1]); INICIO5 <- a_fecha(p5$inicio[1])
V5 <- as.integer(a_numero(p5$ventana[1])); LAM5 <- a_numero(p5$lambda[1])
GA5 <- a_numero(p5$garch_alfa[1]); GB5 <- a_numero(p5$garch_beta[1])
S0 <- a_numero(p5$s0[1]); K <- a_numero(p5$k_put[1]) * S0; T_OP <- a_numero(p5$t[1])
H5 <- as.integer(a_numero(p5$horizonte_dias[1])); N_BIN <- as.integer(a_numero(p5$n_binomial[1]))
N_MC <- as.integer(a_numero(p5$n_mc[1])); SEMILLA <- as.integer(a_numero(p5$semilla_mc[1]))
SHOCK <- a_numero(p5$shock_pb[1]) / 1e4

# 4.1 Curva: versión más alta, solo "ok", % -> fracción, plazos a años, todo a tasa continua
tasas_raw <- leer("tasas_mercado.csv")
tasas_raw[, `:=`(instrumento = trimws(instrumento), plazo = a_numero(plazo), unidad = sin_tildes(unidad),
                 tasa = a_numero(tasa), convencion = sin_tildes(convencion), estado = sin_tildes(estado),
                 version = a_numero(version))]
tasas <- copy(tasas_raw)
setorder(tasas, instrumento, -version); tasas <- unique(tasas, by = "instrumento")
FILAS_STALE <- tasas[estado != "ok", .N]
tasas <- tasas[estado == "ok"]
tasas[, en_pct := tasa > 0.3]                         # ninguna tasa del Tesoro supera 30%: si viene > 0,3 está en %
tasas[en_pct == TRUE, tasa := tasa / 100]
tasas[, m := fifelse(grepl("^dia", unidad), plazo / 365, fifelse(grepl("^mes", unidad), plazo / 12, plazo))]
tasas[, z := fifelse(grepl("efectiva", convencion), log(1 + tasa),
             fifelse(grepl("semestral", convencion), 2 * log(1 + tasa / 2), tasa))]
f1 <- function(m, tau) (1 - exp(-m / tau)) / (m / tau)
base_nss <- function(m, t1, t2) cbind(1, f1(m, t1), f1(m, t1) - exp(-m / t1), f1(m, t2) - exp(-m / t2))
mejor <- list(sse = Inf)
for (t1 in seq(0.25, 5, by = 0.25)) for (t2 in seq(5.5, 20, by = 0.5)) {
  X <- base_nss(tasas$m, t1, t2); b <- qr.coef(qr(X), tasas$z); b[is.na(b)] <- 0
  sse <- sum((tasas$z - X %*% b)^2)
  if (sse < mejor$sse - 1e-18) mejor <- list(sse = sse, b = b, t1 = t1, t2 = t2)   # empate: queda el primero
}
zfun <- function(mm) as.vector(base_nss(mm, mejor$t1, mejor$t2) %*% mejor$b)
NSS_RMSE_PB <- sqrt(mejor$sse / nrow(tasas)) * 1e4
R_T <- zfun(T_OP)

# 4.2 Subyacente: retornos de PRECIO de la cartera entre inicio y la fecha de valoración
u5  <- dias >= INICIO5 & dias <= VALORACION
rp5 <- RPR[u5]; dv5 <- (RT - RPR)[u5]; n5 <- length(rp5)
Q_DIVIDENDOS <- log(1 + sum(dv5[(n5 - 251):n5]))                    # dividendos de los últimos 252 días, continuo
SIGMA_HIST   <- sd(rp5[(n5 - V5 + 1):n5]) * sqrt(252)
s0_5 <- var(rp5[1:V5]); om5 <- (1 - GA5 - GB5) * s0_5
s2e <- s2g <- numeric(n5); s2e[V5 + 1] <- s2g[V5 + 1] <- s0_5
for (t in (V5 + 2):n5) {
  s2e[t] <- LAM5 * s2e[t - 1] + (1 - LAM5) * rp5[t - 1]^2
  s2g[t] <- om5 + GA5 * rp5[t - 1]^2 + GB5 * s2g[t - 1]
}
s2e_sig <- LAM5 * s2e[n5] + (1 - LAM5) * rp5[n5]^2
s2g_sig <- om5 + GA5 * rp5[n5]^2 + GB5 * s2g[n5]
phi <- GA5 + GB5
SIGMA_EWMA    <- sqrt(252 * s2e_sig)
SIGMA_GARCH_T <- sqrt(252 * (s0_5 + (s2g_sig - s0_5) * (1 - phi^H5) / (H5 * (1 - phi))))   # promedio de los H días
SIGMA <- SIGMA_GARCH_T

# 4.3 Opciones europeas (Black-Scholes con dividendo continuo q)
bs <- function(S, K, r, q, s, T) {
  d1 <- (log(S / K) + (r - q + s^2 / 2) * T) / (s * sqrt(T)); d2 <- d1 - s * sqrt(T)
  list(put = K * exp(-r * T) * pnorm(-d2) - S * exp(-q * T) * pnorm(-d1),
       call = S * exp(-q * T) * pnorm(d1) - K * exp(-r * T) * pnorm(d2), d1 = d1, d2 = d2)
}
o <- bs(S0, K, R_T, Q_DIVIDENDOS, SIGMA, T_OP)
BS_PUT <- o$put; BS_CALL <- o$call
PUT_DELTA <- -exp(-Q_DIVIDENDOS * T_OP) * pnorm(-o$d1)
PUT_VEGA  <- S0 * exp(-Q_DIVIDENDOS * T_OP) * dnorm(o$d1) * sqrt(T_OP) / 100
dt5 <- T_OP / N_BIN; uu <- exp(SIGMA * sqrt(dt5)); dd <- 1 / uu
pp <- (exp((R_T - Q_DIVIDENDOS) * dt5) - dd) / (uu - dd); j <- 0:N_BIN
BIN_PUT <- exp(-R_T * T_OP) * sum(dbinom(j, N_BIN, pp) * pmax(K - S0 * uu^j * dd^(N_BIN - j), 0))
set.seed(SEMILLA); Zmc <- rnorm(N_MC / 2)
mu <- (R_T - Q_DIVIDENDOS - SIGMA^2 / 2) * T_OP; sT <- SIGMA * sqrt(T_OP)
pay <- 0.5 * (pmax(K - S0 * exp(mu + sT * Zmc), 0) + pmax(K - S0 * exp(mu - sT * Zmc), 0))
MC_PUT <- exp(-R_T * T_OP) * mean(pay); MC_SE <- exp(-R_T * T_OP) * sd(pay) / sqrt(length(pay))
COLLAR_K_CALL <- uniroot(function(k) bs(S0, k, R_T, Q_DIVIDENDOS, SIGMA, T_OP)$call - BS_PUT,
                         c(S0, 10 * S0), tol = 1e-12)$root
PERDIDA_MAX_CUBIERTA <- (S0 - K + BS_PUT * exp(R_T * T_OP)) / S0

# 4.4 Bonos vigentes: flujos hacia atrás desde el vencimiento, valor con la curva, duración y convexidad
bonos <- leer("bonos_fondo.csv")
bonos[, `:=`(bono = trimws(bono), nominal = a_numero(nominal_usd_mm), cupon = a_numero(cupon_anual_pct) / 100,
             frec = as.integer(a_numero(frecuencia)), venc = as.Date(a_fecha(vencimiento)))]
vigentes <- bonos[venc > VALORACION]
BONOS_VENCIDOS <- nrow(bonos) - nrow(vigentes)
flujos <- rbindlist(lapply(seq_len(nrow(vigentes)), function(i) {
  b <- vigentes[i]
  fe <- seq(b$venc, by = paste0("-", 12 / b$frec, " months"), length.out = 400)
  fe <- fe[fe > as.Date(VALORACION)]
  data.table(bono = b$bono, t = as.numeric(fe - as.Date(VALORACION)) / 365,
             cf = b$nominal * b$cupon / b$frec + ifelse(fe == b$venc, b$nominal, 0))
}))
zt <- zfun(flujos$t)
valor_bonos <- function(s) sum(flujos$cf * exp(-(zt + s) * flujos$t))
hh <- 1e-4; P0 <- valor_bonos(0); Pu <- valor_bonos(hh); Pd <- valor_bonos(-hh)
VALOR_BONOS  <- P0
DURACION_MOD <- (Pd - Pu) / (2 * P0 * hh)
CONVEXIDAD   <- (Pu + Pd - 2 * P0) / (P0 * hh^2)
DV01         <- (Pd - Pu) / 2
CAMBIO_SHOCK_REAL <- valor_bonos(SHOCK) / P0 - 1

resultados_D5 <- data.table(
  metrica = c("NSS_B0", "NSS_B1", "NSS_B2", "NSS_B3", "NSS_TAU1", "NSS_TAU2", "NSS_RMSE_PB", "R_T", "N_DIAS_HIST",
              "Q_DIVIDENDOS", "SIGMA_HIST", "SIGMA_EWMA", "SIGMA_GARCH_T", "BS_PUT", "BS_CALL", "PARIDAD", "BIN_PUT",
              "MC_PUT", "MC_SE", "PUT_DELTA", "PUT_VEGA", "PROB_EJERCICIO", "BS_PUT_SIGMA_HIST", "BS_PUT_SIGMA_EWMA",
              "PERDIDA_MAX_CUBIERTA", "COLLAR_K_CALL", "N_BONOS_VIGENTES", "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD",
              "DV01", "CAMBIO_SHOCK_REAL", "CAMBIO_SHOCK_DURACION", "CAMBIO_SHOCK_DUR_CONV"),
  valor = c(mejor$b, mejor$t1, mejor$t2, NSS_RMSE_PB, R_T, n5, Q_DIVIDENDOS, SIGMA_HIST, SIGMA_EWMA, SIGMA_GARCH_T,
            BS_PUT, BS_CALL, BS_CALL - BS_PUT - (S0 * exp(-Q_DIVIDENDOS * T_OP) - K * exp(-R_T * T_OP)), BIN_PUT,
            MC_PUT, MC_SE, PUT_DELTA, PUT_VEGA, pnorm(-o$d2),
            bs(S0, K, R_T, Q_DIVIDENDOS, SIGMA_HIST, T_OP)$put, bs(S0, K, R_T, Q_DIVIDENDOS, SIGMA_EWMA, T_OP)$put,
            PERDIDA_MAX_CUBIERTA, COLLAR_K_CALL, nrow(vigentes), VALOR_BONOS, DURACION_MOD, CONVEXIDAD, DV01,
            CAMBIO_SHOCK_REAL, -DURACION_MOD * SHOCK, -DURACION_MOD * SHOCK + 0.5 * CONVEXIDAD * SHOCK^2))

# -----------------------------------------------------------------------------
# 5. D6: habilidad o suerte, GARCH por grilla y validación fuera de muestra (parametros_D6.csv)
# -----------------------------------------------------------------------------
p6 <- leer("parametros_D6.csv")
INICIO6 <- a_fecha(p6$inicio[1]); FIN_EST <- a_fecha(p6$fin_estimacion[1]); ALFA6 <- a_numero(p6$alfa[1])
V6 <- as.integer(a_numero(p6$ventana[1])); LAM6 <- a_numero(p6$lambda[1])
GA_D4 <- a_numero(p6$garch_alfa_d4[1]); GB_D4 <- a_numero(p6$garch_beta_d4[1]); Z6 <- qnorm(ALFA6)

m6  <- dias[dias >= INICIO6]; N6 <- length(m6)
r6  <- RT[dias >= INICIO6]; rm6 <- RM[dias >= INICIO6]
DM  <- which(m6 <= FIN_EST); FM <- which(m6 > FIN_EST); n6 <- length(DM)

# 5.1 Tasa libre de riesgo: T-bill en % anual -> fracción diaria; "." = sin dato; última cotización en o antes
tb <- leer("tbill_3m.csv")
tb <- data.table(fecha = a_fecha_proveedor(tb[[1]]), dtb3 = a_numero(tb[[2]]))
TBILL_FALTANTES <- sum(is.na(tb$dtb3))
tb <- unique(tb[!is.na(fecha) & !is.na(dtb3)], by = "fecha", fromLast = TRUE); setkey(tb, fecha)
dtb3_dia <- tb[J(m6), roll = Inf]$dtb3
if (anyNA(dtb3_dia)) dtb3_dia[is.na(dtb3_dia)] <- tb[J(m6[is.na(dtb3_dia)]), roll = -Inf]$dtb3
rf6 <- dtb3_dia / 100 / 252

# 5.2 Media del exceso (t clásico y Newey-West) y regresión contra el mercado (alfa, beta)
habilidad <- function(r, rmk, rf) {
  e <- r - rf; em <- rmk - rf; n <- length(e); eb <- mean(e)
  t_cl <- eb / (sd(e) / sqrt(n))
  L <- floor(4 * (n / 100)^(2 / 9)); w <- 1 - seq_len(L) / (L + 1)          # Bartlett, sin preblanqueo
  g <- function(j) sum((e[(j + 1):n] - eb) * (e[1:(n - j)] - eb)) / n
  t_nw <- eb / sqrt((g(0) + 2 * sum(w * vapply(seq_len(L), g, 0))) / n)
  X <- cbind(1, em); XX <- crossprod(X); bh <- solve(XX, crossprod(X, e))
  u <- as.vector(e - X %*% bh); Xu <- X * u; S <- crossprod(Xu)
  for (j in seq_len(L)) { G <- crossprod(Xu[(j + 1):n, , drop = FALSE], Xu[1:(n - j), , drop = FALSE]); S <- S + w[j] * (G + t(G)) }
  V_nw <- solve(XX) %*% S %*% solve(XX); V_cl <- sum(u^2) / (n - 2) * solve(XX)
  c(N_IS = n, MEDIA_EXCESO = eb, T_CLASICO = t_cl, NW_LAGS = L, T_NW = t_nw, ALFA_ANUAL = 252 * bh[1], BETA = bh[2],
    T_ALFA_CLASICO = bh[1] / sqrt(V_cl[1, 1]), T_ALFA_NW = bh[1] / sqrt(V_nw[1, 1]), T_BETA_NW = bh[2] / sqrt(V_nw[2, 2]))
}
HAB <- habilidad(r6[DM], rm6[DM], rf6[DM])

# 5.3 GARCH(1,1) por grilla (media cero, variance targeting con la varianza dentro de muestra)
r_dm <- r6[DM]; s0_6 <- var(r_dm)
var_garch <- function(r, a, b, s0) { om <- (1 - a - b) * s0; s2 <- numeric(length(r) + 1); s2[1] <- s0
  for (t in seq_along(r)) s2[t + 1] <- om + a * r[t]^2 + b * s2[t]; s2 }
var_ewma  <- function(r, lam, s0) { s2 <- numeric(length(r) + 1); s2[1] <- s0
  for (t in seq_along(r)) s2[t + 1] <- lam * s2[t] + (1 - lam) * r[t]^2; s2 }
logver <- function(r, s2) -0.5 * sum(log(2 * pi) + log(s2) + r^2 / s2)
best <- c(a = NA, b = NA, ll = -Inf)
for (a in (1:30) / 100) for (b in (50:98) / 100) {
  if (round(a + b, 10) >= 0.995) next
  ll <- logver(r_dm, var_garch(r_dm, a, b, s0_6)[1:n6])
  if (ll > best["ll"]) best <- c(a = a, b = b, ll = ll)       # ">" estricto: en empate queda el primero
}
GARCH_ALFA <- unname(best["a"]); GARCH_BETA <- unname(best["b"])

# 5.4 Fuera de muestra: QLIKE de histórica (ventana sin el día t), RiskMetrics y GARCH estimado
h_g  <- var_garch(r6, GARCH_ALFA, GARCH_BETA, s0_6)
h_rm <- var_ewma(r6, LAM6, s0_6)
h_hi <- rep(NA_real_, N6)
for (t in FM) h_hi[t] <- var(r6[max(1, t - V6):(t - 1)])
qlike <- function(h, r) mean(log(h) + r^2 / h)
QL <- c(qlike(h_hi[FM], r6[FM]), qlike(h_rm[FM], r6[FM]), qlike(h_g[FM], r6[FM]))
MEJOR_MODELO <- which.min(QL)                                    # 1 histórica, 2 RiskMetrics, 3 GARCH
I_oos <- as.integer(-r6[FM] > Z6 * sqrt(h_g[FM]))

resultados_D6 <- data.table(
  metrica = c(names(HAB), "GARCH_ALFA", "GARCH_BETA", "GARCH_PERSISTENCIA", "GARCH_VIDA_MEDIA", "GARCH_LOGVER",
              "LOGVER_D4", "LOGVER_RM", "N_OOS", "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO",
              "INCUMPL_GARCH_OOS", "KUPIEC_PVALOR_GARCH_OOS", "VOL_GARCH_SIGUIENTE"),
  valor = c(unname(HAB), GARCH_ALFA, GARCH_BETA, GARCH_ALFA + GARCH_BETA, log(0.5) / log(GARCH_ALFA + GARCH_BETA),
            unname(best["ll"]), logver(r_dm, var_garch(r_dm, GA_D4, GB_D4, s0_6)[1:n6]),
            logver(r_dm, var_ewma(r_dm, LAM6, s0_6)[1:n6]), length(FM), QL, MEJOR_MODELO,
            sum(I_oos), kupiec(I_oos, 1 - ALFA6)[["pv"]], sqrt(252 * h_g[N6 + 1])))

# -----------------------------------------------------------------------------
# 6. Contrato: resultados_E3.csv (30 métricas, en este orden)
# -----------------------------------------------------------------------------
v4 <- setNames(riesgo_D4$valor, riesgo_D4$metrica)
v5 <- setNames(resultados_D5$valor, resultados_D5$metrica)
v6 <- setNames(resultados_D6$valor, resultados_D6$metrica)
contrato <- data.table(
  metrica = c("N_DIAS", "RET_ACUM", "VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "BT_INCUMPL_HIST",
              "KUPIEC_PVALOR", "CHRIST_PVALOR_CC", "BETA_MERCADO",
              "R_T", "Q_DIVIDENDOS", "SIGMA_HIST", "BS_PUT", "PUT_DELTA", "COLLAR_K_CALL",
              "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "CAMBIO_SHOCK_REAL",
              "T_CLASICO", "T_NW", "ALFA_ANUAL", "T_ALFA_NW", "GARCH_ALFA", "GARCH_BETA",
              "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO"))
contrato[, valor := c(v4, v5, v6)[metrica]]
if (anyNA(contrato$valor)) warning("Métricas sin valor: ", paste(contrato[is.na(valor), metrica], collapse = ", "))
write.csv(contrato, file.path(SALIDA, "resultados_E3.csv"), row.names = FALSE, quote = FALSE)

# -----------------------------------------------------------------------------
# 7. Salidas complementarias (protegidas: si fallan, el contrato ya quedó escrito)
# -----------------------------------------------------------------------------
invisible(tryCatch({
  esc <- function(dt, nombre) write.csv(dt, file.path(SALIDA, nombre), row.names = FALSE, quote = FALSE)
  esc(riesgo_D4, "riesgo_D4.csv"); esc(resultados_D5, "resultados_D5.csv"); esc(resultados_D6, "resultados_D6.csv")
  esc(BACKTEST_MODELOS, "backtest_modelos_D4.csv")
  esc(data.table(indicador = c("RUT", "EMISORES_CARTERA", "EMISORES_CARTERA_CON_DATOS", "SUMA_PESOS", "FILAS_PRECIOS",
                               "DIAS_FONDO", "PARES_DUPLICADOS", "FILAS_POST_SALIDA", "DIAS_FONDO_SIN_TC",
                               "TASAS_STALE", "TASAS_EN_PORCENTAJE", "BONOS_VENCIDOS", "TBILL_FALTANTES"),
                 valor = c(RUT, nrow(cartera), EMISORES_CARTERA_CON_DATOS, SUMA_PESOS, FILAS_PRECIOS, length(dias),
                           PARES_DUPLICADOS, FILAS_POST_SALIDA, DIAS_SIN_TC, FILAS_STALE, sum(tasas$en_pct),
                           BONOS_VENCIDOS, TBILL_FALTANTES)), "calidad_datos_E3.csv")
  # Cifras extra del memo (cada una calculada aquí)
  PERDIDA_SIN_CUBRIR_1PCT <- 1 - exp((R_T - Q_DIVIDENDOS - SIGMA^2 / 2) * T_OP + qnorm(0.01) * SIGMA * sqrt(T_OP))
  esc(data.table(cifra = c("ALFA_VAR", "INICIO_D4", "FIN_PANEL", "VAR_FHS_SIGUIENTE", "VAR_RM_SIGUIENTE",
                           "VAR_GARCH_SIGUIENTE", "PUT_PCT_S0", "PERDIDA_MAX_CUBIERTA", "PERDIDA_SIN_CUBRIR_1PCT",
                           "COLLAR_ALZA_MAX", "PERDIDA_SHOCK_MM", "DV01_USD", "SIGMA_GARCH_T", "SIGMA_EWMA",
                           "BIN_PUT", "MC_PUT", "MC_SE", "BETA_D6", "EXCESO_ANUAL", "N_OOS", "VALORACION",
                           "FIN_ESTIMACION", "INICIO_D6", "ESPERADOS_GARCH_OOS", "COLA_VAR", "K_PUT", "T_MESES", "TIEMPO_SEGUNDOS"),
                 valor = c(ALFA4, format(INICIO4), format(max(dias)), VAR_FHS_SIG, VAR_RM_SIG, VAR_GARCH_SIG,
                           BS_PUT / S0, PERDIDA_MAX_CUBIERTA, PERDIDA_SIN_CUBRIR_1PCT, COLLAR_K_CALL / S0 - 1,
                           CAMBIO_SHOCK_REAL * VALOR_BONOS, DV01 * 1e6, SIGMA_GARCH_T, SIGMA_EWMA, BIN_PUT, MC_PUT,
                           MC_SE, HAB[["BETA"]], 252 * HAB[["MEDIA_EXCESO"]], length(FM), format(VALORACION),
                           format(FIN_EST), format(INICIO6), length(FM) * (1 - ALFA6), 1 - ALFA4, K / S0, T_OP * 12, round(as.numeric(difftime(Sys.time(), t_inicio, units = "secs"))))),
      "cifras_memo_E3.csv")
}, error = function(e) message("Aviso: salidas complementarias no generadas: ", conditionMessage(e))))

cat(sprintf("Listo (%s, %d emisores, %.0f s): %s\n", RUT, nrow(cartera),
            as.numeric(difftime(Sys.time(), t_inicio, units = "secs")), file.path(SALIDA, "resultados_E3.csv")))

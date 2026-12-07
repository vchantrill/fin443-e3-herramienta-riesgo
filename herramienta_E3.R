# =============================================================================
# FIN443 - Examen E3, Parte B: herramienta de riesgo (un solo comando)
# Autora: Victoria Chantrill
#
# Uso:   Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
# Ej.:   Rscript herramienta_E3.R ../base_E3 21364991-4 salida
#
# Recorrido: datos crudos -> retornos (lector del D4) -> riesgo y backtest (D4)
#            -> cobertura con opciones y riesgo de tasas (D5) -> habilidad o suerte y GARCH (D6)
# Escribe en <carpeta_salida>:
#   resultados_E3.csv  (metrica,valor: las 30 métricas del examen, en orden)
#   detalle_D4_riesgo.csv (31), detalle_D5.csv (35), detalle_D6.csv (25),
#   calidad_datos.csv, backtest_D4.csv, series_cartera.csv
# Solo R base (sin paquetes). No modifica la carpeta de datos ni usa rutas fijas.
# Cada métrica se define igual que en los enunciados de los desafíos 4, 5 y 6.
# =============================================================================
t_inicio <- Sys.time()
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3) stop("Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>")
DATOS <- args[1]; RUT <- args[2]; SALIDA <- args[3]
if (!dir.exists(DATOS)) stop("No existe la carpeta de datos: ", DATOS)
dir.create(SALIDA, recursive = TRUE, showWarnings = FALSE)
ruta <- function(archivo) {
  f <- file.path(DATOS, archivo)
  if (!file.exists(f)) stop("Falta el archivo ", archivo, " en ", DATOS)
  f
}
log_msg <- function(...) cat(format(Sys.time(), "%H:%M:%S"), "|", ..., "\n")

# -----------------------------------------------------------------------------
# 0. CARTERA DEL RUT (carteras_E3.csv: rut,id,peso)
#    El RUT se compara sin puntos, sin espacios y con K mayúscula: "21.364.991-4" = "21364991-4".
# -----------------------------------------------------------------------------
limpia_rut <- function(x) toupper(gsub("[.[:space:]]", "", x))
carteras <- read.csv(ruta("carteras_E3.csv"), colClasses = "character", strip.white = TRUE)
names(carteras) <- tolower(trimws(names(carteras)))
cart <- carteras[limpia_rut(carteras$rut) == limpia_rut(RUT), c("id", "peso")]
if (nrow(cart) == 0) stop("El RUT ", RUT, " no está en carteras_E3.csv")
cart$id <- trimws(cart$id)
cart$peso <- as.numeric(gsub(",", ".", cart$peso))
if (anyNA(cart$peso)) stop("Hay pesos no numéricos para el RUT ", RUT)
if (any(duplicated(cart$id))) {                    # un emisor repetido: se suman sus pesos
  cart <- aggregate(peso ~ id, data = cart, FUN = sum)
}
if (abs(sum(cart$peso) - 1) > 1e-6) warning("Los pesos del RUT suman ", sum(cart$peso), " (no 1); se usan tal cual")
log_msg("Cartera de", RUT, ":", nrow(cart), "emisores, pesos suman", round(sum(cart$peso), 6))

# =============================================================================
# 1. LECTOR DEL D4 (reglas 1 a 6): se lee la base cruda UNA vez y se guarda,
#    por cada fila emisor-día, el retorno de precio y la parte de dividendos.
#    Retorno total del D4 = r_px + r_div  (lo mismo que [(P k + D)/X]/[P'/X'] - 1).
# =============================================================================
a_fecha <- function(x, formato) { u <- unique(x); as.Date(u, formato)[match(x, u)] }
HASTA_MAX <- as.Date("2100-01-01")       # reemplaza 9999-12-31 ("vigente")

maestro <- read.csv(ruta("maestro_emisores.csv"), colClasses = "character")
maestro$desde <- as.Date(maestro$desde)
maestro$hasta <- pmin(as.Date(maestro$hasta), HASTA_MAX)

scl <- read.table(ruta("precios_SCL.csv"), sep = ";", dec = ",", header = TRUE, quote = "",
                  colClasses = c("character", "character", "numeric", "NULL", "integer"))
names(scl) <- c("fecha", "ticker", "precio", "version")
scl$fecha <- a_fecha(scl$fecha, "%d/%m/%Y"); scl$bolsa <- "SCL"
nyc <- read.csv(ruta("precios_NYC.csv"), colClasses = c("character", "character", "numeric", "NULL", "integer"))
names(nyc) <- c("fecha", "ticker", "precio", "version")
nyc$fecha <- a_fecha(nyc$fecha, "%Y-%m-%d"); nyc$bolsa <- "NYC"
FILAS_SCL <- nrow(scl); FILAS_NYC <- nrow(nyc)

tc <- read.table(ruta("tipo_cambio.csv"), sep = ";", dec = ",", header = TRUE, colClasses = c("character", "numeric"))
names(tc) <- c("fecha", "clp_por_usd")
tc$fecha <- as.Date(tc$fecha, "%d-%m-%Y"); tc <- tc[order(tc$fecha), ]
eventos <- read.csv(ruta("eventos_corporativos.csv"), colClasses = c("character", "character", "character", "numeric"))
eventos$fecha <- as.Date(eventos$fecha)
salidas <- read.table(ruta("salidas_de_bolsa.csv"), sep = ";", dec = ",", header = TRUE,
                      colClasses = c("character", "character", "character", "numeric"))
salidas$ultimo_dia <- as.Date(salidas$ultimo_dia)

precios <- rbind(scl, nyc); rm(scl, nyc); invisible(gc())
if (anyNA(precios$fecha)) stop("Hay fechas de precios ilegibles")

# Regla 1: días hábiles del fondo = toda fecha de cualquiera de los dos archivos
dias <- sort(unique(precios$fecha)); DIAS_FONDO <- length(dias)

# Regla 2: si un par fecha-ticker se repite, vale la versión más alta (el archivo viene desordenado)
precios <- precios[order(precios$bolsa, precios$ticker, precios$fecha, -precios$version, method = "radix"), ]
n0 <- nrow(precios)
repite <- c(FALSE, precios$bolsa[-1] == precios$bolsa[-n0] & precios$ticker[-1] == precios$ticker[-n0] &
                   precios$fecha[-1] == precios$fecha[-n0])
PARES_DUPLICADOS <- sum(repite)
precios <- precios[!repite, c("fecha", "ticker", "precio", "bolsa")]; rm(repite); invisible(gc())

# Regla 3: ticker -> id según la vigencia (desde <= fecha <= hasta)
asignar_id <- function(ticker, fecha, maestro) {
  niveles <- unique(c(maestro$ticker, ticker))
  m <- maestro[order(match(maestro$ticker, niveles), maestro$desde), ]
  llave_m <- match(m$ticker, niveles) * 1e5 + as.numeric(m$desde)
  llave   <- match(ticker, niveles) * 1e5 + as.numeric(fecha)
  j <- findInterval(llave, llave_m); j[j == 0] <- NA
  ok <- !is.na(j) & m$ticker[pmax(j, 1)] == ticker & fecha <= m$hasta[pmax(j, 1)]
  ifelse(ok, m$id[pmax(j, 1)], NA_character_)
}
precios$id <- asignar_id(precios$ticker, precios$fecha, maestro)
SIN_ID <- sum(is.na(precios$id))
precios <- precios[!is.na(precios$id), c("fecha", "id", "precio", "bolsa")]; invisible(gc())
EMISORES_CON_CAMBIO_TICKER <- sum(tapply(maestro$ticker, maestro$id, function(x) length(unique(x))) > 1)

# Regla 4: las filas posteriores a ultimo_dia no cuentan
ult  <- salidas$ultimo_dia[match(precios$id, salidas$id)]
post <- !is.na(ult) & precios$fecha > ult
FILAS_POST_SALIDA <- sum(post)
precios <- precios[!post, ]; rm(ult, post); invisible(gc())

# Regla 5: tipo de cambio = último valor disponible en o antes de cada día
DIAS_FONDO_SIN_TC <- sum(!(dias %in% tc$fecha))
kk <- findInterval(as.numeric(dias), as.numeric(tc$fecha))
tc_dia <- ifelse(kk > 0, tc$clp_por_usd[pmax(kk, 1)], NA)
precios$X <- 1
es_scl <- precios$bolsa == "SCL"
precios$X[es_scl] <- tc_dia[match(precios$fecha[es_scl], dias)]
precios$bolsa <- NULL; rm(es_scl); invisible(gc())
if (anyNA(precios$X)) stop("Hay precios de Santiago sin tipo de cambio previo")

# Regla 6: retorno contra la fila anterior del MISMO emisor (t'), separado en precio y dividendo
precios <- precios[order(precios$id, precios$fecha, method = "radix"), ]
eventos$id <- asignar_id(eventos$ticker, eventos$fecha, maestro)
EVENTOS_SIN_ID <- sum(is.na(eventos$id))
eventos <- eventos[!is.na(eventos$id), ]
ids <- sort(unique(maestro$id))
llave <- function(id, fecha) match(id, ids) * 1e5 + as.numeric(fecha)
sp <- eventos[eventos$tipo == "SPLIT", ]; dv <- eventos[eventos$tipo == "DIVIDENDO", ]
k_dia <- tapply(sp$valor, llave(sp$id, sp$fecha), prod)     # 2 splits el mismo día: se multiplican
d_dia <- tapply(dv$valor, llave(dv$id, dv$fecha), sum)      # 2 dividendos el mismo día: se suman
lp <- llave(precios$id, precios$fecha)
k <- as.numeric(k_dia[match(lp, as.numeric(names(k_dia)))]); k[is.na(k)] <- 1
D <- as.numeric(d_dia[match(lp, as.numeric(names(d_dia)))]); D[is.na(D)] <- 0
n0 <- nrow(precios)
mismo   <- c(FALSE, precios$id[-1] == precios$id[-n0])
usd_ant <- c(NA, precios$precio[-n0] / precios$X[-n0])                 # valor en USD de t'
precios$r_px  <- ((precios$precio * k) / precios$X) / usd_ant - 1       # retorno de precio (la "cuota")
precios$r_div <- (D / precios$X) / usd_ant                              # parte que viene de dividendos
precios$r_px[!mismo] <- NA; precios$r_div[!mismo] <- NA                 # primera fila del emisor: sin t'
precios$di <- match(precios$fecha, dias)
rm(mismo, usd_ant, k, D, lp); invisible(gc())

# Regla 4 (bis): retorno_final el primer día del fondo DESPUÉS de ultimo_dia; luego caja (0)
pos <- findInterval(as.numeric(salidas$ultimo_dia), as.numeric(dias)) + 1
salidas$di <- ifelse(pos <= length(dias), pos, NA)
sal <- salidas[!is.na(salidas$di), ]

SPLITS_CARTERA     <- sum(eventos$tipo == "SPLIT"     & eventos$id %in% cart$id)
DIVIDENDOS_CARTERA <- sum(eventos$tipo == "DIVIDENDO" & eventos$id %in% cart$id)
log_msg("Lector D4: filas SCL", FILAS_SCL, "NYC", FILAS_NYC, "| días", DIAS_FONDO, "| duplicados", PARES_DUPLICADOS,
        "| sin id", SIN_ID, "| post salida", FILAS_POST_SALIDA, "| días sin TC", DIAS_FONDO_SIN_TC)

# Regla 7: cartera con pesos fijos (0 el día en que un emisor no tiene retorno)
R_px <- R_dv <- matrix(0, length(dias), nrow(cart))
for (j in seq_len(nrow(cart))) {
  f <- precios$id == cart$id[j] & !is.na(precios$r_px)
  R_px[precios$di[f], j] <- precios$r_px[f]
  R_dv[precios$di[f], j] <- precios$r_div[f]
  s <- sal$id == cart$id[j]
  if (any(s)) R_px[sal$di[s], j] <- sal$retorno_final[s]      # el retorno final es de precio
}
rp_px_todo <- as.numeric(R_px %*% cart$peso)          # retorno de la cuota (sin dividendos): D5
rp_dv_todo <- as.numeric(R_dv %*% cart$peso)          # parte de dividendos: q del D5
rp_todo    <- rp_px_todo + rp_dv_todo                 # retorno total en USD: D4 y D6

# Regla 8: índice de mercado = promedio simple de todos los emisores con retorno ese día (+ salidas)
ok <- !is.na(precios$r_px)
r_tot <- precios$r_px[ok] + precios$r_div[ok]
suma <- tapply(r_tot, factor(precios$di[ok], levels = seq_along(dias)), sum); suma[is.na(suma)] <- 0
cuen <- tabulate(precios$di[ok], nbins = length(dias))
suma <- as.numeric(suma) + as.numeric(tapply(sal$retorno_final, factor(sal$di, levels = seq_along(dias)), sum, default = 0))
cuen <- cuen + tabulate(sal$di, nbins = length(dias))
rm_todo <- ifelse(cuen > 0, suma / cuen, 0)
rm(precios, R_px, R_dv, r_tot, ok); invisible(gc())
if (anyNA(rp_todo) || anyNA(rm_todo)) stop("Hay NA en los retornos de la cartera o del mercado")

# Funciones comunes de backtest (clase 4): 0 ln 0 = 0
xlogy <- function(x, y) ifelse(x == 0, 0, x * log(y))
kupiec <- function(I, p) {
  I <- I[!is.na(I)]; T <- length(I); N <- sum(I); ph <- N / T
  lr <- -2 * (xlogy(T - N, 1 - p) + xlogy(N, p) - xlogy(T - N, 1 - ph) - xlogy(N, ph))
  c(lr = lr, pv = pchisq(lr, 1, lower.tail = FALSE))
}
christ <- function(I, p) {
  I <- I[!is.na(I)]; hoy <- I[-1]; ayer <- I[-length(I)]
  n00 <- sum(ayer == 0 & hoy == 0); n01 <- sum(ayer == 0 & hoy == 1)
  n10 <- sum(ayer == 1 & hoy == 0); n11 <- sum(ayer == 1 & hoy == 1)
  p01 <- n01 / (n00 + n01); p11 <- if (n10 + n11 > 0) n11 / (n10 + n11) else 0
  pi  <- (n01 + n11) / (n00 + n01 + n10 + n11)
  l_una <- xlogy(n00 + n10, 1 - pi) + xlogy(n01 + n11, pi)
  l_dos <- xlogy(n00, 1 - p01) + xlogy(n01, p01) + xlogy(n10, 1 - p11) + xlogy(n11, p11)
  lr_ind <- -2 * (l_una - l_dos)
  lr_cc  <- kupiec(I, p)[["lr"]] + lr_ind
  c(lr_ind = lr_ind, pv_ind = pchisq(lr_ind, 1, lower.tail = FALSE),
    lr_cc = lr_cc, pv_cc = pchisq(lr_cc, 2, lower.tail = FALSE))
}

# =============================================================================
# 2. D4 - RIESGO Y BACKTEST (parametros_riesgo.csv)
# =============================================================================
p4 <- read.csv(ruta("parametros_riesgo.csv"), colClasses = c(inicio = "character"))
sel4 <- dias >= as.Date(p4$inicio)
fechas4 <- dias[sel4]; rp <- rp_todo[sel4]; rmk <- rm_todo[sel4]
L <- -rp; n <- length(L); r <- rp
alfa <- p4$alfa; v <- p4$ventana; lam <- p4$lambda; a <- p4$garch_alfa; b <- p4$garch_beta
z <- qnorm(alfa)
if (n < 2 * v + 2) stop("Muy pocos días para el backtest del D4")
N_DIAS <- n
RET_ACUM <- prod(1 + rp) - 1
RET_ACUM_MERCADO <- prod(1 + rmk) - 1

# Toda la muestra
VAR_HIST   <- as.numeric(quantile(L, alfa, type = 7))
ES_HIST    <- mean(L[L >= VAR_HIST])
VAR_NORMAL <- -mean(r) + sd(r) * z
ES_NORMAL  <- -mean(r) + sd(r) * dnorm(z) / (1 - alfa)

# Backtest: cada día t usa solo las v pérdidas ANTERIORES
bt <- (v + 1):n
var_hist <- es_hist <- var_normal <- rep(NA_real_, n)
for (t in bt) {
  w <- L[(t - v):(t - 1)]
  var_hist[t]   <- as.numeric(quantile(w, alfa, type = 7))
  es_hist[t]    <- mean(w[w >= var_hist[t]])
  var_normal[t] <- -mean(-w) + sd(w) * z
}
s2_rm <- s2_g <- rep(NA_real_, n)
s2_rm[v + 1] <- var(r[1:v]); s2_g[v + 1] <- s2_rm[v + 1]
omega4 <- (1 - a - b) * s2_rm[v + 1]
for (t in (v + 2):n) {
  s2_rm[t] <- lam * s2_rm[t - 1] + (1 - lam) * r[t - 1]^2
  s2_g[t]  <- omega4 + a * r[t - 1]^2 + b * s2_g[t - 1]
}
var_rm <- z * sqrt(s2_rm); var_garch <- z * sqrt(s2_g)
e_fhs <- L / sqrt(s2_rm)
var_fhs <- rep(NA_real_, n)
for (t in (2 * v + 1):n) var_fhs[t] <- sqrt(s2_rm[t]) * as.numeric(quantile(e_fhs[(t - v):(t - 1)], alfa, type = 7))
s2_rm_sig <- lam * s2_rm[n] + (1 - lam) * r[n]^2
VAR_RM_SIGUIENTE    <- z * sqrt(s2_rm_sig)
VAR_GARCH_SIGUIENTE <- z * sqrt(omega4 + a * r[n]^2 + b * s2_g[n])
VAR_FHS_SIGUIENTE   <- sqrt(s2_rm_sig) * as.numeric(quantile(e_fhs[(n - v + 1):n], alfa, type = 7))

inc <- function(vv) as.integer(L[bt] > vv[bt])
I_hist <- inc(var_hist); I_norm <- inc(var_normal); I_rm <- inc(var_rm); I_g <- inc(var_garch)
I_fhs  <- as.integer(L > var_fhs)[bt]
p_inc <- 1 - alfa
kh <- kupiec(I_hist, p_inc); ch <- christ(I_hist, p_inc)
krm <- kupiec(I_rm, p_inc); crm <- christ(I_rm, p_inc)
kg <- kupiec(I_g, p_inc); cg <- christ(I_g, p_inc)
kf <- kupiec(I_fhs, p_inc)
ES_BT_Z2 <- sum(L[bt] * I_hist / es_hist[bt]) / (length(bt) * (1 - alfa)) - 1
BETA_MERCADO    <- cov(rp, rmk) / var(rmk)
VAR_HIST_ACTIVO <- as.numeric(quantile(rmk - rp, alfa, type = 7))

d4 <- data.frame(metrica = c("VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "VAR_RM_SIGUIENTE",
  "VAR_GARCH_SIGUIENTE", "VAR_FHS_SIGUIENTE", "N_DIAS", "RET_ACUM", "BT_N_OBS", "BT_INCUMPL_HIST",
  "BT_INCUMPL_NORMAL", "BT_INCUMPL_RM", "BT_INCUMPL_GARCH", "KUPIEC_LR", "KUPIEC_PVALOR", "CHRIST_LR_IND",
  "CHRIST_PVALOR_IND", "CHRIST_LR_CC", "CHRIST_PVALOR_CC", "KUPIEC_PVALOR_RM", "CHRIST_PVALOR_CC_RM",
  "KUPIEC_PVALOR_GARCH", "CHRIST_PVALOR_CC_GARCH", "BT_N_OBS_FHS", "BT_INCUMPL_FHS", "KUPIEC_PVALOR_FHS",
  "ES_BT_Z2", "RET_ACUM_MERCADO", "BETA_MERCADO", "VAR_HIST_ACTIVO"),
  valor = c(VAR_HIST, ES_HIST, VAR_NORMAL, ES_NORMAL, VAR_RM_SIGUIENTE, VAR_GARCH_SIGUIENTE, VAR_FHS_SIGUIENTE,
  N_DIAS, RET_ACUM, length(bt), sum(I_hist), sum(I_norm), sum(I_rm), sum(I_g), kh[["lr"]], kh[["pv"]],
  ch[["lr_ind"]], ch[["pv_ind"]], ch[["lr_cc"]], ch[["pv_cc"]], krm[["pv"]], crm[["pv_cc"]], kg[["pv"]],
  cg[["pv_cc"]], sum(!is.na(I_fhs)), sum(I_fhs, na.rm = TRUE), kf[["pv"]], ES_BT_Z2, RET_ACUM_MERCADO,
  BETA_MERCADO, VAR_HIST_ACTIVO))
backtest <- data.frame(fecha = format(fechas4[bt]), perdida = L[bt], var_hist = var_hist[bt], es_hist = es_hist[bt],
  var_normal = var_normal[bt], var_rm = var_rm[bt], var_garch = var_garch[bt], var_fhs = var_fhs[bt],
  incumpl_hist = I_hist, incumpl_normal = I_norm, incumpl_rm = I_rm, incumpl_garch = I_g, incumpl_fhs = I_fhs)
log_msg("D4: N_DIAS", N_DIAS, "| VaR hist", signif(VAR_HIST, 6), "| incumpl hist", sum(I_hist), "de", length(bt))

# =============================================================================
# 3. D5 - OPCIONES Y TASAS (parametros_D5.csv, tasas_mercado.csv, bonos_fondo.csv)
# =============================================================================
p5 <- read.csv(ruta("parametros_D5.csv"), colClasses = c(fecha_valoracion = "character", inicio = "character"))
FECHA_VAL <- as.Date(p5$fecha_valoracion); INICIO5 <- as.Date(p5$inicio)
V5 <- p5$ventana; LAMBDA5 <- p5$lambda; A_G <- p5$garch_alfa; B_G <- p5$garch_beta
S0 <- p5$S0; K <- p5$k_put * p5$S0; T5 <- p5$T; H <- p5$horizonte_dias
DIAS_ANIO <- 252; BASE_PLAZO <- 365

normaliza <- function(x) {               # "Años " -> "aos": sin tildes (funciona con locale C)
  x <- iconv(as.character(x), from = "UTF-8", to = "ASCII", sub = "")
  gsub("[ -]+", "_", tolower(trimws(x)))
}
lee_proveedor <- function(archivo) {     # ignora comentarios (#) y detecta ";" con coma decimal
  lin <- readLines(archivo, warn = FALSE, encoding = "UTF-8")
  lin <- lin[!grepl("^\\s*#", lin) & nzchar(trimws(lin))]
  if (grepl(";", lin[1])) read.table(text = lin, sep = ";", dec = ",", header = TRUE, quote = "\"",
                                     colClasses = "character", strip.white = TRUE)
  else read.csv(text = lin, colClasses = "character", strip.white = TRUE)
}
num <- function(x) as.numeric(gsub(",", ".", gsub("[%[:space:]]", "", x)))

# 3a. Curva: versión más alta por instrumento; solo estado ok
tasas <- lee_proveedor(ruta("tasas_mercado.csv"))
FILAS_TASAS <- nrow(tasas)
tasas$instrumento <- toupper(trimws(tasas$instrumento))
tasas$version <- num(tasas$version); tasas$fila <- seq_len(FILAS_TASAS)
o <- order(tasas$instrumento, -tasas$version, -tasas$fila)
vieja <- rep(FALSE, FILAS_TASAS); vieja[o] <- duplicated(tasas$instrumento[o])
FILAS_VERSION_ANTIGUA <- sum(vieja)
stale <- !vieja & normaliza(tasas$estado) != "ok"
FILAS_STALE <- sum(stale)
cur <- tasas[!vieja & !stale, ]; TASAS_USADAS <- nrow(cur)
u <- normaliza(cur$unidad)
fac <- ifelse(grepl("^(a|y)", u), 1, ifelse(grepl("^m", u), 1 / 12,
       ifelse(grepl("^d", u), 1 / BASE_PLAZO, ifelse(grepl("^(s|w)", u), 7 / BASE_PLAZO, NA))))
if (anyNA(fac)) stop("Unidad de plazo desconocida: ", paste(unique(cur$unidad[is.na(fac)]), collapse = ", "))
cur$m <- num(cur$plazo) * fac
PLAZOS_EN_DIAS <- sum(grepl("^d", u)); PLAZOS_EN_MESES <- sum(grepl("^m", u))
# Escala: una tasa del Tesoro > 25 % es imposible -> venía en %. Resguardo para curvas muy bajas:
# un valor > 10 veces la mediana de sus 4 vecinos de plazo, que /100 sí se les parece, también venía en %.
x <- num(cur$tasa)
pct <- abs(x) > 0.25 | grepl("%", cur$tasa)
repeat {
  y <- ifelse(pct, x / 100, x); cambio <- FALSE
  for (i in which(!pct)) {
    otros <- setdiff(seq_along(y), i)
    if (length(otros) == 0) next
    vec <- otros[order(abs(cur$m[otros] - cur$m[i]))][1:min(4, length(otros))]
    ref <- median(abs(y[vec]))
    if (ref > 0 && abs(x[i]) > 10 * ref && abs(x[i] / 100) < 3 * ref) { pct[i] <- TRUE; cambio <- TRUE }
  }
  if (!cambio) break
}
TASAS_EN_PORCENTAJE <- sum(pct)
y <- ifelse(pct, x / 100, x)
# Convención de CADA fila (la nota del proveedor dice "todas continuas", la columna dice otra cosa)
cv <- normaliza(cur$convencion)
es_cont <- grepl("^cont", cv)
es_efec <- grepl("efectiv|effective|anual$|annual", cv) & !es_cont
es_sem  <- grepl("semest|semian|semi_an", cv) & !es_cont & !es_efec
if (any(!(es_cont | es_efec | es_sem))) stop("Convención desconocida: ", paste(unique(cur$convencion[!(es_cont | es_efec | es_sem)]), collapse = ", "))
cur$z <- ifelse(es_cont, y, ifelse(es_efec, log1p(y), 2 * log1p(y / 2)))
TASAS_CONTINUAS <- sum(es_cont); TASAS_EFECTIVAS <- sum(es_efec); TASAS_NOMINAL_SEMESTRAL <- sum(es_sem)
if (anyNA(cur$m) || anyNA(cur$z) || any(cur$m <= 0)) stop("Hay plazos o tasas inválidos en tasas_mercado.csv")

# Nelson-Siegel-Svensson: grilla de tau, betas por MCO, gana el menor SSE (empate: el primero)
f1 <- function(m, tau) { xx <- m / tau; ifelse(xx == 0, 1, -expm1(-xx) / xx) }
f2 <- function(m, tau) f1(m, tau) - exp(-m / tau)
X_nss <- function(m, t1, t2) cbind(1, f1(m, t1), f2(m, t1), f2(m, t2))
grilla <- expand.grid(t2 = seq(5.5, 20, by = 0.5), t1 = seq(0.25, 5, by = 0.25))[, c("t1", "t2")]
sse <- numeric(nrow(grilla)); betas <- matrix(NA, nrow(grilla), 4)
for (g in seq_len(nrow(grilla))) {
  aj <- lm.fit(X_nss(cur$m, grilla$t1[g], grilla$t2[g]), cur$z)
  betas[g, ] <- aj$coefficients; sse[g] <- sum(aj$residuals^2)
}
g <- which.min(sse)
NSS_B <- betas[g, ]; NSS_TAU1 <- grilla$t1[g]; NSS_TAU2 <- grilla$t2[g]
NSS_RMSE_PB <- sqrt(sse[g] / nrow(cur)) * 1e4
z_curva <- function(m) as.numeric(X_nss(m, NSS_TAU1, NSS_TAU2) %*% NSS_B)
R_T <- z_curva(T5)

# 3b. Subyacente: solo información hasta la fecha de valoración (retornos de precio de la cartera)
sel5 <- dias >= INICIO5 & dias <= FECHA_VAL
r5 <- rp_px_todo[sel5]; dvd5 <- rp_dv_todo[sel5]; nn <- length(r5)
if (nn <= V5 + 1) stop("Muy pocos días antes de la fecha de valoración para la ventana")
N_DIAS_HIST <- nn
Q_DIVIDENDOS <- log1p(sum(dvd5[max(1, nn - 251):nn]))
SIGMA_HIST <- sd(r5[(nn - V5 + 1):nn]) * sqrt(DIAS_ANIO)
s2r <- s2gg <- rep(NA_real_, nn)
s2r[V5 + 1] <- var(r5[1:V5]); s2gg[V5 + 1] <- s2r[V5 + 1]
omega5 <- (1 - A_G - B_G) * s2r[V5 + 1]
for (t in (V5 + 2):nn) {
  s2r[t]  <- LAMBDA5 * s2r[t - 1] + (1 - LAMBDA5) * r5[t - 1]^2
  s2gg[t] <- omega5 + A_G * r5[t - 1]^2 + B_G * s2gg[t - 1]
}
SIGMA_EWMA <- sqrt((LAMBDA5 * s2r[nn] + (1 - LAMBDA5) * r5[nn]^2) * DIAS_ANIO)
s2_h <- numeric(H)                      # varianza pronosticada para los próximos H días (1 = mañana)
s2_h[1] <- omega5 + A_G * r5[nn]^2 + B_G * s2gg[nn]
if (H > 1) for (h in 2:H) s2_h[h] <- omega5 + (A_G + B_G) * s2_h[h - 1]
SIGMA_GARCH_T <- sqrt(mean(s2_h) * DIAS_ANIO)

# 3c. Opciones europeas: K = k_put S0, plazo T, r = z(T), q, sigma = GARCH del horizonte
r_ <- R_T; q_ <- Q_DIVIDENDOS; sig <- SIGMA_GARCH_T
bs <- function(S, K, r, q, s, T) {
  d1 <- (log(S / K) + (r - q + s^2 / 2) * T) / (s * sqrt(T)); d2 <- d1 - s * sqrt(T)
  list(put  = K * exp(-r * T) * pnorm(-d2) - S * exp(-q * T) * pnorm(-d1),
       call = S * exp(-q * T) * pnorm(d1) - K * exp(-r * T) * pnorm(d2), d1 = d1, d2 = d2)
}
bb <- bs(S0, K, r_, q_, sig, T5)
BS_PUT <- bb$put; BS_CALL <- bb$call
PARIDAD <- BS_CALL - BS_PUT - (S0 * exp(-q_ * T5) - K * exp(-r_ * T5))
Nb <- p5$N_binomial; dt <- T5 / Nb
u_ <- exp(sig * sqrt(dt)); d_ <- 1 / u_; p_ <- (exp((r_ - q_) * dt) - d_) / (u_ - d_)
if (p_ <= 0 || p_ >= 1) stop("Probabilidad binomial fuera de (0,1)")
jj <- 0:Nb
BIN_PUT <- exp(-r_ * T5) * sum(dbinom(jj, Nb, p_) * pmax(K - S0 * u_^jj * d_^(Nb - jj), 0))
set.seed(p5$semilla_mc)
Z <- rnorm(p5$n_mc / 2)
mu <- (r_ - q_ - sig^2 / 2) * T5; vol <- sig * sqrt(T5)
pago_par <- (pmax(K - S0 * exp(mu + vol * Z), 0) + pmax(K - S0 * exp(mu - vol * Z), 0)) / 2
MC_PUT <- exp(-r_ * T5) * mean(pago_par)
MC_SE  <- exp(-r_ * T5) * sd(pago_par) / sqrt(p5$n_mc / 2)
PUT_DELTA <- -exp(-q_ * T5) * pnorm(-bb$d1)
PUT_GAMMA <- exp(-q_ * T5) * dnorm(bb$d1) / (S0 * sig * sqrt(T5))
PUT_VEGA  <- S0 * exp(-q_ * T5) * dnorm(bb$d1) * sqrt(T5) / 100
PROB_EJERCICIO <- pnorm(-bb$d2)
BS_PUT_SIGMA_HIST <- bs(S0, K, r_, q_, SIGMA_HIST, T5)$put
BS_PUT_SIGMA_EWMA <- bs(S0, K, r_, q_, SIGMA_EWMA, T5)$put
PERDIDA_MAX_CUBIERTA <- (S0 - K + BS_PUT * exp(r_ * T5)) / S0
dif <- function(Kc) bs(S0, Kc, r_, q_, sig, T5)$call - BS_PUT     # collar de costo cero: call(Kc) = put
COLLAR_K_CALL <- if (dif(S0) > 0) uniroot(dif, c(S0, S0 * exp(10 * sig * sqrt(T5) + 1)), tol = 1e-12)$root else NA
if (is.na(COLLAR_K_CALL)) warning("No existe un collar de costo cero con Kc > S0")

# 3d. Bonos vigentes: flujos hacia atrás desde el vencimiento, valor con la curva NSS
bonos <- lee_proveedor(ruta("bonos_fondo.csv"))
lee_fecha_bono <- function(x) {
  f <- as.Date(x, "%Y-%m-%d")
  for (fmt in c("%d-%m-%Y", "%d/%m/%Y", "%Y/%m/%d")) f[is.na(f)] <- as.Date(x[is.na(f)], fmt)
  if (anyNA(f)) stop("Fecha de vencimiento ilegible: ", paste(x[is.na(f)], collapse = ", "))
  f
}
bonos$venc <- lee_fecha_bono(trimws(bonos$vencimiento))
bonos$nominal <- num(bonos$nominal_usd_mm); bonos$cupon <- num(bonos$cupon_anual_pct) / 100
bonos$freq <- num(bonos$frecuencia)
vig <- bonos$venc > FECHA_VAL
BONOS_VENCIDOS <- sum(!vig); N_BONOS_VIGENTES <- sum(vig)
suma_meses <- function(f, meses) {     # si el día no existe (31-feb), último día del mes
  lt <- as.POSIXlt(f); aa <- lt$year + 1900; mm <- lt$mon + meses
  aa <- aa + mm %/% 12; mm <- mm %% 12
  ultimo <- as.POSIXlt(as.Date(sprintf("%04d-%02d-01", aa + (mm == 11), (mm + 1) %% 12 + 1)) - 1)$mday
  as.Date(sprintf("%04d-%02d-%02d", aa, mm + 1, pmin(lt$mday, ultimo)))
}
flujos <- do.call(rbind, lapply(which(vig), function(i) {
  B <- bonos[i, ]
  if (is.na(B$freq) || B$freq <= 0) return(data.frame(bono = B$bono, fecha = B$venc, cf = B$nominal))
  paso <- 12 / B$freq; kq <- 0; f <- B$venc; fs <- as.Date(character())
  while (f > FECHA_VAL) { fs <- c(fs, f); kq <- kq + 1; f <- suma_meses(B$venc, -kq * paso) }
  cf <- rep(B$nominal * B$cupon / B$freq, length(fs)); cf[1] <- cf[1] + B$nominal
  data.frame(bono = B$bono, fecha = fs, cf = cf)
}))
flujos$t <- as.numeric(flujos$fecha - FECHA_VAL) / BASE_PLAZO
z_flujo <- z_curva(flujos$t)
valor <- function(h) sum(flujos$cf * exp(-(z_flujo + h) * flujos$t))
hh <- 1e-4
V0 <- valor(0); Vmas <- valor(hh); Vmen <- valor(-hh)
VALOR_BONOS  <- V0
DURACION_MOD <- (Vmen - Vmas) / (2 * V0 * hh)
CONVEXIDAD   <- (Vmas + Vmen - 2 * V0) / (V0 * hh^2)
DV01         <- (Vmen - Vmas) / 2
dy <- p5$shock_pb / 1e4
CAMBIO_SHOCK_REAL     <- valor(dy) / V0 - 1
CAMBIO_SHOCK_DURACION <- -DURACION_MOD * dy
CAMBIO_SHOCK_DUR_CONV <- -DURACION_MOD * dy + 0.5 * CONVEXIDAD * dy^2

d5 <- data.frame(metrica = c("NSS_B0", "NSS_B1", "NSS_B2", "NSS_B3", "NSS_TAU1", "NSS_TAU2", "NSS_RMSE_PB",
  "R_T", "N_DIAS_HIST", "Q_DIVIDENDOS", "SIGMA_HIST", "SIGMA_EWMA", "SIGMA_GARCH_T", "BS_PUT", "BS_CALL",
  "PARIDAD", "BIN_PUT", "MC_PUT", "MC_SE", "PUT_DELTA", "PUT_GAMMA", "PUT_VEGA", "PROB_EJERCICIO",
  "BS_PUT_SIGMA_HIST", "BS_PUT_SIGMA_EWMA", "PERDIDA_MAX_CUBIERTA", "COLLAR_K_CALL", "N_BONOS_VIGENTES",
  "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "DV01", "CAMBIO_SHOCK_REAL", "CAMBIO_SHOCK_DURACION",
  "CAMBIO_SHOCK_DUR_CONV"),
  valor = c(NSS_B, NSS_TAU1, NSS_TAU2, NSS_RMSE_PB, R_T, N_DIAS_HIST, Q_DIVIDENDOS, SIGMA_HIST, SIGMA_EWMA,
  SIGMA_GARCH_T, BS_PUT, BS_CALL, PARIDAD, BIN_PUT, MC_PUT, MC_SE, PUT_DELTA, PUT_GAMMA, PUT_VEGA,
  PROB_EJERCICIO, BS_PUT_SIGMA_HIST, BS_PUT_SIGMA_EWMA, PERDIDA_MAX_CUBIERTA, COLLAR_K_CALL,
  N_BONOS_VIGENTES, VALOR_BONOS, DURACION_MOD, CONVEXIDAD, DV01, CAMBIO_SHOCK_REAL, CAMBIO_SHOCK_DURACION,
  CAMBIO_SHOCK_DUR_CONV))
log_msg("D5: r =", signif(R_T, 6), "| put BS", signif(BS_PUT, 6), "bin", signif(BIN_PUT, 6), "MC", signif(MC_PUT, 6),
        "| bonos vigentes", N_BONOS_VIGENTES, "| D", signif(DURACION_MOD, 5))

# =============================================================================
# 4. D6 - HABILIDAD O SUERTE Y GARCH ESTIMADO (parametros_D6.csv, tbill_3m.csv)
# =============================================================================
p6 <- read.csv(ruta("parametros_D6.csv"), colClasses = c(inicio = "character", fin_estimacion = "character"))
INICIO6 <- as.Date(p6$inicio); FIN_EST <- as.Date(p6$fin_estimacion)
sel6 <- dias >= INICIO6
fechas6 <- dias[sel6]; r6 <- rp_todo[sel6]; rm6 <- rm_todo[sel6]
N6 <- length(r6); is_dm <- fechas6 <= FIN_EST; n6 <- sum(is_dm)
if (n6 < 10 || N6 <= n6) stop("Las muestras del D6 están vacías: revise inicio y fin_estimacion")

# T-bill tal como lo publica el proveedor: "." = sin dato, % anual, fechas MM/DD/AAAA (o variantes)
lin <- readLines(ruta("tbill_3m.csv"), warn = FALSE)
lin <- sub("^\xef\xbb\xbf", "", lin, useBytes = TRUE)          # BOM
datos_tb <- lin[-1][nzchar(trimws(lin[-1]))]
FILAS_TBILL <- length(datos_tb)
sep <- if (grepl(";", lin[1])) ";" else if (grepl("\t", lin[1])) "\t" else ","
partes <- strsplit(datos_tb, sep, fixed = TRUE)
f_txt <- gsub('"', "", trimws(vapply(partes, function(p) if (length(p) >= 1) p[1] else "", "")))
v_txt <- gsub('"', "", trimws(vapply(partes, function(p) if (length(p) >= 2) p[2] else "", "")))
if (sep != ",") v_txt <- sub(",", ".", v_txt, fixed = TRUE)
v_tb <- suppressWarnings(as.numeric(v_txt))
v_tb[!is.na(v_tb) & (v_tb < -5 | v_tb > 30)] <- NA            # imposible para una tasa en %
lee_fecha_tb <- function(x) {
  if (all(grepl("^\\d{4}-\\d{1,2}-\\d{1,2}$", x[nzchar(x)]))) return(as.Date(x, "%Y-%m-%d"))
  if (all(grepl("^\\d{1,2}/\\d{1,2}/\\d{4}$", x[nzchar(x)]))) {
    p1 <- as.integer(sub("/.*", "", x)); p2 <- as.integer(sub("^\\d+/(\\d+)/.*", "\\1", x))
    fmt <- if (any(p1 > 12, na.rm = TRUE) && all(p2 <= 12, na.rm = TRUE)) "%d/%m/%Y" else "%m/%d/%Y"
    return(as.Date(x, fmt))
  }
  out <- as.Date(x, "%Y-%m-%d")
  for (fm in c("%m/%d/%Y", "%Y/%m/%d", "%d-%m-%Y")) { i <- is.na(out); out[i] <- as.Date(x[i], fm) }
  out
}
f_tb <- lee_fecha_tb(f_txt)
TBILL_FALTANTES <- sum(is.na(v_tb))
val <- !is.na(f_tb) & !is.na(v_tb)
tb <- data.frame(fecha = f_tb[val], tasa = v_tb[val], fila = which(val))
tb <- tb[order(tb$fecha, tb$fila), ]
tb <- tb[!duplicated(tb$fecha, fromLast = TRUE), ]
if (nrow(tb) == 0) stop("tbill_3m.csv no tiene cotizaciones válidas")
DIAS_FONDO_SIN_TBILL <- sum(!(fechas6 %in% tb$fecha))
kq <- findInterval(as.numeric(fechas6), as.numeric(tb$fecha)); kq[kq == 0] <- 1
dtb3 <- tb$tasa[kq]; rf <- dtb3 / 100 / 252
RF_PROMEDIO_PCT <- mean(dtb3[is_dm])

# t clásico y Newey-West (Bartlett, L = floor(4 (n/100)^(2/9)))
e  <- (r6 - rf)[is_dm]; em <- (rm6 - rf)[is_dm]
Lnw <- floor(4 * (n6 / 100)^(2 / 9))
wnw <- if (Lnw > 0) 1 - (1:Lnw) / (Lnw + 1) else numeric(0)
MEDIA_EXCESO <- mean(e)
T_CLASICO <- MEDIA_EXCESO / (sd(e) / sqrt(n6))
nw_var_media <- function(x, L) {
  d <- x - mean(x); m <- length(x)
  gg <- function(j) sum(d[(j + 1):m] * d[1:(m - j)]) / m
  Vv <- gg(0); if (L > 0) for (j in 1:L) Vv <- Vv + 2 * (1 - j / (L + 1)) * gg(j)
  Vv
}
T_NW <- MEDIA_EXCESO / sqrt(nw_var_media(e, Lnw) / n6)
Xr <- cbind(1, em); XtX <- crossprod(Xr)
coef <- solve(XtX, crossprod(Xr, e))
ures <- as.numeric(e - Xr %*% coef)
V_clas <- sum(ures^2) / (n6 - 2) * solve(XtX)
S <- crossprod(Xr * ures)
if (Lnw > 0) for (j in 1:Lnw) {
  G <- crossprod(Xr[(j + 1):n6, , drop = FALSE] * ures[(j + 1):n6], Xr[1:(n6 - j), , drop = FALSE] * ures[1:(n6 - j)])
  S <- S + wnw[j] * (G + t(G))
}
V_nw <- solve(XtX) %*% S %*% solve(XtX)                 # sin corrección por grados de libertad
ALFA_ANUAL <- 252 * coef[1]; BETA6 <- coef[2]
T_ALFA_CLASICO <- coef[1] / sqrt(V_clas[1, 1])
T_ALFA_NW <- coef[1] / sqrt(V_nw[1, 1]); T_BETA_NW <- coef[2] / sqrt(V_nw[2, 2])

# GARCH(1,1) con varianza objetivo por grilla (sobre r, media cero, dentro de muestra)
r_dm <- r6[is_dm]; s0 <- var(r_dm)
garch_s2 <- function(x, a, b, s0) {
  om <- (1 - a - b) * s0
  if (length(x) < 2) return(s0)
  c(s0, as.numeric(stats::filter(om + a * x[-length(x)]^2, b, method = "recursive", init = s0)))
}
rm_s2 <- function(x, lam, s0) {
  if (length(x) < 2) return(s0)
  c(s0, as.numeric(stats::filter((1 - lam) * x[-length(x)]^2, lam, method = "recursive", init = s0)))
}
logver <- function(x, s2) -0.5 * sum(log(2 * pi) + log(s2) + x^2 / s2)
mejor <- -Inf; GARCH_ALFA <- NA; GARCH_BETA <- NA
for (ia in 1:30) for (ib in 50:98) {                   # centésimas enteras: sin errores de punto flotante
  if (ia + ib >= 99.5) next                            # sin pares con alfa + beta >= 0,995
  l <- logver(r_dm, garch_s2(r_dm, ia / 100, ib / 100, s0))
  if (l > mejor) { mejor <- l; GARCH_ALFA <- ia / 100; GARCH_BETA <- ib / 100 }   # empate: gana el primero
}
GARCH_LOGVER <- mejor; GARCH_PERSISTENCIA <- GARCH_ALFA + GARCH_BETA
GARCH_VIDA_MEDIA <- log(0.5) / log(GARCH_PERSISTENCIA)
LOGVER_D4 <- logver(r_dm, garch_s2(r_dm, p6$garch_alfa_d4, p6$garch_beta_d4, s0))
LOGVER_RM <- logver(r_dm, rm_s2(r_dm, p6$lambda, s0))

# Validación fuera de muestra: el pronóstico del día t solo usa información hasta t-1
h_g  <- garch_s2(r6, GARCH_ALFA, GARCH_BETA, s0)
h_rm <- rm_s2(r6, p6$lambda, s0)
oos  <- (n6 + 1):N6; v6 <- p6$ventana
h_h  <- vapply(oos, function(t) var(r6[max(1, t - v6):(t - 1)]), 0)
qlike <- function(h, x) mean(log(h) + x^2 / h)
N_OOS <- length(oos)
QLIKE_HIST <- qlike(h_h, r6[oos]); QLIKE_EWMA <- qlike(h_rm[oos], r6[oos]); QLIKE_GARCH <- qlike(h_g[oos], r6[oos])
MEJOR_MODELO <- which.min(c(QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH))     # 1 histórica, 2 RiskMetrics, 3 GARCH
I_g6 <- as.integer(-r6[oos] > qnorm(p6$alfa) * sqrt(h_g[oos]))
INCUMPL_GARCH_OOS <- sum(I_g6)
KUPIEC_PVALOR_GARCH_OOS <- kupiec(I_g6, 1 - p6$alfa)[["pv"]]
om6 <- (1 - GARCH_ALFA - GARCH_BETA) * s0
VOL_GARCH_SIGUIENTE <- sqrt(252 * (om6 + GARCH_ALFA * r6[N6]^2 + GARCH_BETA * h_g[N6]))

d6 <- data.frame(metrica = c("N_IS", "MEDIA_EXCESO", "T_CLASICO", "NW_LAGS", "T_NW", "ALFA_ANUAL", "BETA",
  "T_ALFA_CLASICO", "T_ALFA_NW", "T_BETA_NW", "GARCH_ALFA", "GARCH_BETA", "GARCH_PERSISTENCIA", "GARCH_VIDA_MEDIA",
  "GARCH_LOGVER", "LOGVER_D4", "LOGVER_RM", "N_OOS", "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO",
  "INCUMPL_GARCH_OOS", "KUPIEC_PVALOR_GARCH_OOS", "VOL_GARCH_SIGUIENTE"),
  valor = as.numeric(c(n6, MEDIA_EXCESO, T_CLASICO, Lnw, T_NW, ALFA_ANUAL, BETA6, T_ALFA_CLASICO, T_ALFA_NW,
  T_BETA_NW, GARCH_ALFA, GARCH_BETA, GARCH_PERSISTENCIA, GARCH_VIDA_MEDIA, GARCH_LOGVER, LOGVER_D4, LOGVER_RM,
  N_OOS, QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH, MEJOR_MODELO, INCUMPL_GARCH_OOS, KUPIEC_PVALOR_GARCH_OOS,
  VOL_GARCH_SIGUIENTE)))
log_msg("D6: t clásico", signif(T_CLASICO, 5), "| t NW", signif(T_NW, 5), "| GARCH", GARCH_ALFA, GARCH_BETA,
        "| mejor modelo", MEJOR_MODELO)

# =============================================================================
# 5. ESCRIBIR (punto decimal, fracciones, 15 cifras significativas)
# =============================================================================
todo <- rbind(d4, d5, d6)
metricas_E3 <- c("N_DIAS", "RET_ACUM", "VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "BT_INCUMPL_HIST",
  "KUPIEC_PVALOR", "CHRIST_PVALOR_CC", "BETA_MERCADO", "R_T", "Q_DIVIDENDOS", "SIGMA_HIST", "BS_PUT",
  "PUT_DELTA", "COLLAR_K_CALL", "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "CAMBIO_SHOCK_REAL", "T_CLASICO",
  "T_NW", "ALFA_ANUAL", "T_ALFA_NW", "GARCH_ALFA", "GARCH_BETA", "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH",
  "MEJOR_MODELO")
res <- data.frame(metrica = metricas_E3, valor = todo$valor[match(metricas_E3, todo$metrica)])
if (anyNA(res$valor)) warning("Métricas sin valor: ", paste(res$metrica[is.na(res$valor)], collapse = ", "))
escribe <- function(df, archivo, ...) write.csv(df, file.path(SALIDA, archivo), row.names = FALSE, ...)
escribe(res, "resultados_E3.csv")
escribe(d4, "detalle_D4_riesgo.csv"); escribe(d5, "detalle_D5.csv"); escribe(d6, "detalle_D6.csv")
escribe(backtest, "backtest_D4.csv", na = "")
escribe(data.frame(indicador = c("RUT", "FILAS_SCL", "FILAS_NYC", "DIAS_FONDO", "PARES_DUPLICADOS",
  "EMISORES_CON_CAMBIO_TICKER", "DIAS_FONDO_SIN_TC", "FILAS_POST_SALIDA", "FILAS_SIN_ID", "EVENTOS_SIN_ID",
  "SPLITS_CARTERA", "DIVIDENDOS_CARTERA", "FILAS_TASAS", "FILAS_VERSION_ANTIGUA", "FILAS_STALE", "TASAS_USADAS",
  "TASAS_EN_PORCENTAJE", "PLAZOS_EN_DIAS", "PLAZOS_EN_MESES", "TASAS_CONTINUAS", "TASAS_EFECTIVAS",
  "TASAS_NOMINAL_SEMESTRAL", "BONOS_VENCIDOS", "FILAS_TBILL", "TBILL_FALTANTES", "DIAS_FONDO_SIN_TBILL",
  "RF_PROMEDIO_PCT"),
  valor = c(RUT, FILAS_SCL, FILAS_NYC, DIAS_FONDO, PARES_DUPLICADOS, EMISORES_CON_CAMBIO_TICKER, DIAS_FONDO_SIN_TC,
  FILAS_POST_SALIDA, SIN_ID, EVENTOS_SIN_ID, SPLITS_CARTERA, DIVIDENDOS_CARTERA, FILAS_TASAS, FILAS_VERSION_ANTIGUA,
  FILAS_STALE, TASAS_USADAS, TASAS_EN_PORCENTAJE, PLAZOS_EN_DIAS, PLAZOS_EN_MESES, TASAS_CONTINUAS, TASAS_EFECTIVAS,
  TASAS_NOMINAL_SEMESTRAL, BONOS_VENCIDOS, FILAS_TBILL, TBILL_FALTANTES, DIAS_FONDO_SIN_TBILL,
  format(RF_PROMEDIO_PCT, digits = 15))), "calidad_datos.csv")
escribe(data.frame(fecha = format(dias), r_cartera_total = rp_todo, r_cartera_precio = rp_px_todo,
  r_cartera_dividendo = rp_dv_todo, r_mercado = rm_todo), "series_cartera.csv")
log_msg("LISTO en", round(as.numeric(difftime(Sys.time(), t_inicio, units = "secs")), 1), "s ->",
        file.path(SALIDA, "resultados_E3.csv"))

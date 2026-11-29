###############################################################################
#  Sendas_Multifondos_COLCAP_TES.R
#  Qué compra una senda de desacumulación por edad (tipo multifondos) y qué
#  añaden dos complementos: desacumular por saldo y convertir por tramos.
#
#  Qué hace:
#   1. Lee la serie diaria del COLCAP y la curva cero cupón de TES (1, 5 y
#      10 años) en formato de exportación del Banco de la República.
#   2. Construye retornos mensuales: COLCAP + dividendo supuesto; TES a 5 años
#      a madurez constante (retorno total); tasa a 10 años para valorar rentas.
#   3. Simula N carreras de 40 años con bootstrap por bloques de 12 meses
#      (conjunto para las tres series, para conservar sus correlaciones).
#   4. Compara reglas de inversión: 70% renta variable constante; senda por
#      edad 70/45/20; senda por saldo (calibrada a la misma mediana que la
#      senda por edad); y cada senda con conversión a renta por tramos en los
#      últimos 5 años (anualidad diferida valorada a la tasa TES 10 años).
#   5. Exporta tablas (CSV) y el gráfico (PNG) a la carpeta de salida.
#
#  Esto NO es una recomendación: es una prueba de distintos encuadres con
#  datos históricos de Colombia. Los resultados dependen del dividendo supuesto
#  y del periodo muestral (2008–2026, con tasas nominales de TES altas).
#
#  Cómo correrlo: ajustar la sección CONFIGURACIÓN y presionar Run en VS Code.
#  Tiempo estimado: 2–4 minutos con 10 000 carreras.
#  Solo usa base R; no requiere instalar paquetes.
###############################################################################

## ========================== CONFIGURACIÓN ================================ ##

## Si VS Code corre el script desde la carpeta scripts/, subir a la raíz del repositorio
if (!dir.exists("data") && dir.exists("../data")) setwd("..")

ARCHIVO_COLCAP <- "data/colcap_diario.csv"            # "fecha","indice"
ARCHIVO_TES    <- "data/tes_cero_cupon_diario.csv"    # fecha, 1a, 5a, 10a (pesos), ...
FORMATO_FECHA  <- "%Y/%m/%d"
CARPETA_SALIDA <- "output"

DIVIDENDO_ANUAL <- 0.03     # se suma al COLCAP (índice de precios) para aproximar retorno total
MESES_CARRERA   <- 480      # 40 años de aportes mensuales de 1 unidad
N_CARRERAS      <- 10000
BLOQUE          <- 12       # meses por bloque en el bootstrap
SEMILLA         <- 1848
ANIOS_RENTA     <- 20       # renta cierta nominal para valorar la pensión

# Senda por edad (tipo multifondos): participación en renta variable según años que faltan
W_EDAD <- function(anios_faltan) ifelse(anios_faltan > 10, 0.70, ifelse(anios_faltan > 5, 0.45, 0.20))
W_MIN  <- 0.20              # piso de renta variable en la senda por saldo

## ================= 1. LECTURA Y RETORNOS MENSUALES ======================= ##

dir.create(CARPETA_SALIDA, showWarnings = FALSE, recursive = TRUE)
set.seed(SEMILLA)

leer_banrep <- function(ruta) {
  d <- read.csv(ruta, encoding = "UTF-8", check.names = FALSE)
  d[[1]] <- as.Date(as.character(d[[1]]), format = FORMATO_FECHA)
  for (j in 2:ncol(d)) d[[j]] <- as.numeric(gsub(",", "", as.character(d[[j]])))
  d <- d[!is.na(d[[1]]), ]
  d[order(d[[1]]), ]
}
ultimo_del_mes <- function(d) {
  mes <- format(d[[1]], "%Y-%m")
  d[!duplicated(mes, fromLast = TRUE), ]
}

colcap <- leer_banrep(ARCHIVO_COLCAP); names(colcap) <- c("fecha", "colcap")
colcap <- ultimo_del_mes(colcap[!is.na(colcap$colcap), ])
colcap$mes <- format(colcap$fecha, "%Y-%m")

tes <- leer_banrep(ARCHIVO_TES)[, 1:4]; names(tes) <- c("fecha", "y1", "y5", "y10")
tes <- ultimo_del_mes(tes[complete.cases(tes), ])
tes[, c("y1", "y5", "y10")] <- tes[, c("y1", "y5", "y10")] / 100
tes$mes <- format(tes$fecha, "%Y-%m")

# Retorno mensual de un cero cupón a madurez constante n años:
# compra a y_t con plazo n, vende un mes después a y_{t+1} con plazo n - 1/12
ret_madurez_constante <- function(y, n) {
  y0 <- head(y, -1); y1 <- tail(y, -1)
  (1 + y0)^n / (1 + y1)^(n - 1 / 12) - 1
}
tes_r <- data.frame(mes = tes$mes[-1], tes5 = ret_madurez_constante(tes$y5, 5), y10 = tes$y10[-1])
col_r <- data.frame(mes = colcap$mes[-1], colcap = diff(colcap$colcap) / head(colcap$colcap, -1))
hist <- merge(col_r, tes_r, by = "mes")
hist <- hist[hist$mes >= "2008-02", ]
re_h <- hist$colcap + DIVIDENDO_ANUAL / 12   # renta variable (retorno total aproximado)
rb_h <- hist$tes5                            # renta fija
y10_h <- hist$y10                            # tasa para valorar la renta
T_h <- nrow(hist)
geom <- function(r) prod(1 + r)^(12 / length(r)) - 1
cat("Meses históricos:", T_h, "(", hist$mes[1], "a", hist$mes[T_h], ")\n")
cat("COLCAP + dividendo:", round(100 * geom(re_h), 2), "% anual | TES 5 años:", round(100 * geom(rb_h), 2), "% anual\n\n")

## ============ 2. BOOTSTRAP POR BLOQUES DE CARRERAS DE 40 AÑOS ============ ##

n_bloques <- MESES_CARRERA / BLOQUE
inicio <- matrix(sample.int(T_h - BLOQUE + 1, N_CARRERAS * n_bloques, replace = TRUE), N_CARRERAS, n_bloques)
idx <- matrix(0L, N_CARRERAS, MESES_CARRERA)
for (b in seq_len(n_bloques)) idx[, ((b - 1) * BLOQUE + 1):(b * BLOQUE)] <- inicio[, b] + rep(0:(BLOQUE - 1), each = N_CARRERAS)
RE  <- matrix(re_h[idx],  N_CARRERAS, MESES_CARRERA)
RB  <- matrix(rb_h[idx],  N_CARRERAS, MESES_CARRERA)
Y10 <- matrix(y10_h[idx], N_CARRERAS, MESES_CARRERA)
anios_faltan <- (MESES_CARRERA - (seq_len(MESES_CARRERA) - 1)) / 12   # al inicio de cada mes

## ====================== 3. SIMULADOR DE CARRERAS ========================= ##

factor_renta <- function(y) (1 - (1 + y)^(-ANIOS_RENTA)) / y

# w_fn(t, B, HC) devuelve la participación en renta variable (escalar o vector de N)
simular <- function(w_fn, tramos = FALSE) {
  B <- numeric(N_CARRERAS); renta <- numeric(N_CARRERAS)
  for (t in seq_len(MESES_CARRERA)) {
    HC <- MESES_CARRERA - t + 1                       # aportes que faltan, incluido el de hoy
    w <- w_fn(t, B, HC)
    B <- (B + 1) * (1 + w * RE[, t] + (1 - w) * RB[, t])
    # Conversión por tramos: al cierre de cada uno de los últimos 5 años, 1/k del
    # saldo compra una anualidad diferida a la tasa TES 10 años del momento
    if (tramos && t %% 12 == 0 && (MESES_CARRERA - t) < 60) {
      k <- (MESES_CARRERA - t) %/% 12 + 1
      anios_dif <- (MESES_CARRERA - t) / 12
      renta <- renta + (B / k) * (1 + Y10[, t])^anios_dif / factor_renta(Y10[, t])
      B <- B * (1 - 1 / k)
    }
  }
  if (!tramos) renta <- B / factor_renta(Y10[, MESES_CARRERA])
  list(saldo = B / MESES_CARRERA, renta = renta / MESES_CARRERA)
}

w_constante <- function(t, B, HC) 0.70
w_edad      <- function(t, B, HC) W_EDAD(anios_faltan[t])
w_saldo_gen <- function(a) function(t, B, HC) pmin(W_MIN + a * HC / (HC + B), 1)

# Calibrar la senda por saldo a la misma mediana de saldo que la senda por edad
cat("Simulando senda por edad...\n")
res_edad <- simular(w_edad)
med_obj <- median(res_edad$saldo)
cat("Calibrando la senda por saldo a la mediana", round(med_obj, 3), "...\n")
lo <- 0.5; hi <- 1.2
for (i in 1:10) {
  a <- (lo + hi) / 2
  if (median(simular(w_saldo_gen(a))$saldo) < med_obj) lo <- a else hi <- a
}
A_SALDO <- (lo + hi) / 2
cat("Parámetro calibrado a =", round(A_SALDO, 3), "\n\n")
w_saldo <- w_saldo_gen(A_SALDO)

## ======================= 4. COMPARAR REGLAS ============================== ##

reglas <- list(
  "A. 70% RV constante"            = list(fn = w_constante, tramos = FALSE),
  "B. Senda por edad 70/45/20"     = list(fn = w_edad,      tramos = FALSE),
  "C. Senda por saldo"             = list(fn = w_saldo,     tramos = FALSE),
  "B + conversion por tramos"      = list(fn = w_edad,      tramos = TRUE),
  "C + conversion por tramos"      = list(fn = w_saldo,     tramos = TRUE),
  "100% RV"                        = list(fn = function(t, B, HC) 1, tramos = FALSE),
  "100% TES"                       = list(fn = function(t, B, HC) 0, tramos = FALSE))

resultados <- list(); tabla <- NULL
for (nombre in names(reglas)) {
  cat("Simulando:", nombre, "\n")
  r <- simular(reglas[[nombre]]$fn, reglas[[nombre]]$tramos)
  resultados[[nombre]] <- r
  qs <- quantile(r$saldo, c(.1, .5, .9)); qr <- quantile(r$renta, c(.1, .5, .9))
  tabla <- rbind(tabla, data.frame(regla = nombre,
    saldo_p10 = qs[1], saldo_med = qs[2], saldo_p90 = qs[3],
    renta_p10 = qr[1], renta_med = qr[2], renta_p90 = qr[3], row.names = NULL))
}
base <- tabla$renta_med[tabla$regla == "B. Senda por edad 70/45/20"]
tabla$renta_p10_idx <- round(100 * tabla$renta_p10 / base, 1)
tabla$renta_med_idx <- round(100 * tabla$renta_med / base, 1)
tabla$renta_p90_idx <- round(100 * tabla$renta_p90 / base, 1)
cat("\n==== Resultados (renta indexada: mediana de la senda por edad = 100) ====\n")
print(tabla[, c("regla", "saldo_p10", "saldo_med", "saldo_p90", "renta_p10_idx", "renta_med_idx", "renta_p90_idx")],
      row.names = FALSE, digits = 3)
write.csv(tabla, file.path(CARPETA_SALIDA, "resultados_reglas.csv"), row.names = FALSE)

# Forma de las dos sendas (mediana de w por mes en la senda por saldo)
B <- numeric(N_CARRERAS); w_saldo_med <- numeric(MESES_CARRERA)
for (t in seq_len(MESES_CARRERA)) {
  HC <- MESES_CARRERA - t + 1; w <- w_saldo(t, B, HC); w_saldo_med[t] <- median(w)
  B <- (B + 1) * (1 + w * RE[, t] + (1 - w) * RB[, t])
}
sendas <- data.frame(mes = seq_len(MESES_CARRERA), w_edad = W_EDAD(anios_faltan), w_saldo_mediana = w_saldo_med)
write.csv(sendas, file.path(CARPETA_SALIDA, "sendas_w.csv"), row.names = FALSE)

## ============================ 5. GRÁFICO ================================= ##

COL_TEXTO <- "#898781"; COL_GRILLA <- "#e1e0d9"; C1 <- "#2a78d6"; C2 <- "#eb6834"
png(file.path(CARPETA_SALIDA, "sendas_multifondos.png"), width = 1800, height = 850, res = 150, bg = "#fcfcfb")
layout(matrix(1:2, 1), widths = c(1.4, 1))
par(mar = c(4.5, 13, 3, 1), oma = c(2, 0, 0, 0))

filas <- c("A. 70% RV constante", "B. Senda por edad 70/45/20", "C. Senda por saldo",
           "B + conversion por tramos", "C + conversion por tramos")
cols  <- c(COL_TEXTO, C1, C2, C1, C2)
plot(NA, xlim = c(20, 270), ylim = c(0.5, 5.5), axes = FALSE, xlab = "Renta al retiro (mediana senda por edad = 100)",
     ylab = "", main = "Renta por regla: p10 — mediana — p90", adj = 0, col.lab = COL_TEXTO)
abline(v = seq(50, 250, 50), col = COL_GRILLA); abline(v = 100, col = COL_TEXTO, lty = 3)
for (i in seq_along(filas)) {
  y <- 6 - i; v <- 100 * resultados[[filas[i]]]$renta / base
  q <- quantile(v, c(.1, .5, .9))
  segments(q[1], y, q[3], y, col = cols[i], lwd = 5, lend = 1)
  points(q[2], y, pch = 21, bg = cols[i], col = "#fcfcfb", cex = 2)
  text(q[1] - 4, y, sprintf("%.0f", q[1]), adj = 1, font = 2, cex = 0.85)
  text(q[3] + 4, y, sprintf("%.0f", q[3]), adj = 0, cex = 0.85)
  text(q[2], y + 0.25, sprintf("%.0f", q[2]), cex = 0.8)
}
axis(1, col = COL_GRILLA, col.axis = COL_TEXTO)
axis(2, at = 5:1, labels = c("70% RV constante", "Senda por edad 70/45/20", "Senda por saldo\n(misma mediana)",
                              "Edad + conversion\npor tramos", "Saldo + conversion\npor tramos"),
     las = 1, tick = FALSE, col.axis = "#0b0b0b", cex.axis = 0.85)

par(mar = c(4.5, 4.5, 3, 1))
plot(sendas$mes / 12, 100 * sendas$w_edad, type = "l", col = C1, lwd = 2.5, ylim = c(0, 100), axes = FALSE,
     xlab = "Anos de carrera", ylab = "Participacion en renta variable (%)", main = "Forma de las dos sendas",
     adj = 0, col.lab = COL_TEXTO)
abline(h = seq(0, 100, 20), col = COL_GRILLA)
lines(sendas$mes / 12, 100 * sendas$w_saldo_mediana, col = C2, lwd = 2.5)
axis(1, col = COL_GRILLA, col.axis = COL_TEXTO); axis(2, col = NA, col.axis = COL_TEXTO, las = 1)
legend("bottomleft", legend = c("Por edad (saltos a 10 y 5 anos del retiro)", "Por saldo (saldo / aportes que faltan)"),
       col = c(C1, C2), lwd = 2.5, bty = "n", cex = 0.8)
mtext(paste0("Fuente: Banco de la Republica (COLCAP + ", 100 * DIVIDENDO_ANUAL, "% dividendo supuesto; curva cero cupon TES). ",
             "Bootstrap por bloques, ", N_CARRERAS, " carreras de 40 anos. No es una recomendacion."),
      side = 1, outer = TRUE, adj = 0, col = COL_TEXTO, cex = 0.7)
dev.off()

cat("\nListo. Salidas en:", CARPETA_SALIDA, "\n")

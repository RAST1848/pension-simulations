###############################################################################
#  Riesgo_Secuencia_COLCAP.R
#  Riesgo de secuencia de retornos con el índice COLCAP (2008–2026)
#
#  Qué hace:
#   1. Lee la serie diaria del COLCAP (formato de exportación del Banco de la
#      República: "Periodo(MMM DD, AAAA)", "Índice COLCAP") y la pasa a
#      retornos mensuales (último dato de cada mes).
#   2. Simula un ahorrador que aporta 1 unidad al inicio de cada mes.
#   3. Compara el saldo final con los retornos en orden real, en orden
#      invertido, y con N barajadas aleatorias de los mismos retornos.
#   4. Calcula el resultado de una inversión única al inicio (lump sum), que
#      es idéntico bajo cualquier orden: sirve de control.
#   5. Exporta tablas (CSV) y el gráfico (PNG) a la carpeta de salida.
#
#  Cómo correrlo: ajustar la sección CONFIGURACIÓN y presionar Run en VS Code.
#  Tiempo estimado: menos de 1 minuto con 20 000 barajadas.
#  Solo usa base R; no requiere instalar paquetes.
###############################################################################

## ========================== CONFIGURACIÓN ================================ ##

## Si VS Code corre el script desde la carpeta scripts/, subir a la raíz del repositorio
if (!dir.exists("data") && dir.exists("../data")) setwd("..")

# Archivo CSV con la serie diaria del COLCAP (dos columnas: fecha, índice).
# Se descarga del Banco de la República > Estadísticas > Índices del mercado
# bursátil colombiano (COLCAP). Fechas en formato AAAA/MM/DD.
ARCHIVO_COLCAP <- "data/colcap_diario.csv"
FORMATO_FECHA  <- "%Y/%m/%d"

# Carpeta donde se guardan tablas y gráficos
CARPETA_SALIDA <- "output"

# Número de barajadas aleatorias y semilla
N_BARAJADAS <- 20000
SEMILLA     <- 1848

## ================= 1. LECTURA Y RETORNOS MENSUALES ======================= ##

dir.create(CARPETA_SALIDA, showWarnings = FALSE, recursive = TRUE)
set.seed(SEMILLA)

serie <- read.csv(ARCHIVO_COLCAP, encoding = "UTF-8", check.names = FALSE)
names(serie) <- c("fecha", "colcap")
serie$fecha  <- as.Date(as.character(serie$fecha), format = FORMATO_FECHA)
serie$colcap <- as.numeric(gsub(",", "", as.character(serie$colcap)))
serie <- serie[!is.na(serie$fecha) & !is.na(serie$colcap), ]
serie <- serie[order(serie$fecha), ]

# Último valor de cada mes
serie$mes <- format(serie$fecha, "%Y-%m")
ultimo_mes <- serie[!duplicated(serie$mes, fromLast = TRUE), c("mes", "fecha", "colcap")]
retornos <- data.frame(mes = ultimo_mes$mes[-1],
                       retorno = diff(ultimo_mes$colcap) / head(ultimo_mes$colcap, -1))
r <- retornos$retorno
T_meses <- length(r)

cat("Meses con retorno:", T_meses, "(", retornos$mes[1], "a", retornos$mes[T_meses], ")\n")
cat("Media aritmética mensual:", round(100 * mean(r), 3), "% | Retorno geométrico anualizado:",
    round(100 * (prod(1 + r)^(12 / T_meses) - 1), 2), "%\n\n")

## ================= 2. SALDO FINAL DE UN AHORRADOR MENSUAL ================ ##

# Aporta 1 unidad al inicio de cada mes; el saldo crece con el retorno del mes
trayectoria <- function(ret, aporte = 1) {
  saldo <- numeric(length(ret))
  s <- 0
  for (i in seq_along(ret)) {
    s <- (s + aporte) * (1 + ret[i])
    saldo[i] <- s
  }
  saldo
}
saldo_final <- function(ret, aporte = 1) {
  s <- 0
  for (x in ret) s <- (s + aporte) * (1 + x)
  s
}

aportado_total <- T_meses                     # 1 unidad por mes
tray_real <- trayectoria(r)
tray_inv  <- trayectoria(rev(r))
lump_sum  <- prod(1 + r)                      # 1 unidad al inicio, sin flujos

cat("Saldo final / aportes, orden real:      ", round(tray_real[T_meses] / aportado_total, 3), "\n")
cat("Saldo final / aportes, orden invertido: ", round(tray_inv[T_meses] / aportado_total, 3), "\n")
cat("Inversión única al inicio (cualquier orden):", round(lump_sum, 3), "x\n\n")

## ================= 3. BARAJAR EL ORDEN DE LOS RETORNOS =================== ##

cat("Barajando", N_BARAJADAS, "veces...\n")
sim <- numeric(N_BARAJADAS)
for (k in seq_len(N_BARAJADAS)) sim[k] <- saldo_final(sample(r)) / aportado_total

pcts <- c(1, 5, 10, 25, 50, 75, 90, 95, 99)
q <- quantile(sim, pcts / 100)
tabla_q <- data.frame(percentil = pcts, saldo_sobre_aportes = round(q, 3))
print(tabla_q, row.names = FALSE)
cat("p90 / p10 =", round(q["90%"] / q["10%"], 2), "\n")
cat("Prob. de terminar con menos de lo aportado:", round(100 * mean(sim < 1), 1), "%\n")
cat("Extremos ilustrativos — peores retornos primero:", round(saldo_final(sort(r)) / aportado_total, 2),
    "x | mejores primero:", round(saldo_final(sort(r, decreasing = TRUE)) / aportado_total, 3), "x\n\n")

write.csv(retornos, file.path(CARPETA_SALIDA, "retornos_colcap_mensual.csv"), row.names = FALSE)
write.csv(tabla_q, file.path(CARPETA_SALIDA, "percentiles_barajadas.csv"), row.names = FALSE)
write.csv(data.frame(saldo_sobre_aportes = sim), file.path(CARPETA_SALIDA, "simulaciones.csv"), row.names = FALSE)

## ============================ 4. GRÁFICO ================================= ##

COL_TEXTO <- "#898781"; COL_GRILLA <- "#e1e0d9"
C1 <- "#2a78d6"; C2 <- "#eb6834"; C3 <- "#6250d6"
anios <- (seq_len(T_meses)) / 12

png(file.path(CARPETA_SALIDA, "riesgo_secuencia_colcap.png"), width = 1800, height = 850, res = 150, bg = "#fcfcfb")
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1), oma = c(2, 0, 0, 0))

# Panel 1: dos trayectorias con los mismos retornos
plot(NA, xlim = c(0, max(anios) * 1.18), ylim = c(0, max(tray_real, tray_inv) * 1.08), axes = FALSE,
     xlab = "Años de aportes mensuales", ylab = "Saldo (en aportes mensuales)",
     main = "Mismos retornos, distinto orden", adj = 0, col.lab = COL_TEXTO)
abline(h = pretty(c(0, max(tray_real))), col = COL_GRILLA)
lines(anios, seq_len(T_meses), col = COL_TEXTO, lty = 3, lwd = 1.5)
lines(anios, tray_real, col = C1, lwd = 2.5)
lines(anios, tray_inv, col = C2, lwd = 2.5)
text(max(anios), tray_real[T_meses], sprintf(" %.2fx", tray_real[T_meses] / aportado_total), adj = 0, col = C1, font = 2)
text(max(anios), tray_inv[T_meses], sprintf(" %.2fx", tray_inv[T_meses] / aportado_total), adj = 0, col = C2, font = 2)
axis(1, col = COL_GRILLA, col.axis = COL_TEXTO); axis(2, col = NA, col.axis = COL_TEXTO, las = 1)
legend("topleft", legend = c("Total aportado", "Orden real", "Orden invertido"),
       col = c(COL_TEXTO, C1, C2), lty = c(3, 1, 1), lwd = c(1.5, 2.5, 2.5), bty = "n", cex = 0.85)

# Panel 2: distribución del saldo final al barajar
h <- hist(sim, breaks = 70, plot = FALSE)
plot(h, col = C3, border = "#fcfcfb", main = paste(format(N_BARAJADAS, big.mark = " "), "barajadas de los mismos meses"),
     adj = 0, xlab = "Saldo final / total aportado", ylab = "Número de barajadas", axes = FALSE, col.lab = COL_TEXTO)
axis(1, col = COL_GRILLA, col.axis = COL_TEXTO); axis(2, col = NA, col.axis = COL_TEXTO, las = 1)
abline(v = q[c("10%", "50%", "90%")], lty = 2)
abline(v = lump_sum, col = C1, lwd = 2)
text(q["10%"], max(h$counts) * 0.95, sprintf("p10: %.2fx", q["10%"]), adj = 1.05, cex = 0.8)
text(q["50%"], max(h$counts) * 1.00, sprintf("mediana: %.2fx", q["50%"]), adj = -0.05, cex = 0.8)
text(q["90%"], max(h$counts) * 0.95, sprintf("p90: %.2fx", q["90%"]), adj = -0.05, cex = 0.8)
text(lump_sum, max(h$counts) * 0.6, sprintf("Inversión única\nal inicio: %.2fx\nbajo cualquier orden", lump_sum),
     adj = -0.05, col = C1, cex = 0.8, font = 2)
mtext("Fuente: Banco de la República, índice COLCAP (precio, sin dividendos). Cálculos propios.",
      side = 1, outer = TRUE, adj = 0, col = COL_TEXTO, cex = 0.75)
dev.off()

cat("Listo. Salidas en:", CARPETA_SALIDA, "\n")

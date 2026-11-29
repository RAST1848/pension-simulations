###############################################################################
#  Equidad_Reglas_Densidad.R
#  ¿A quién ayuda cada regla de inversión? Probabilidad de alcanzar la pensión
#  mínima y caso malo, por densidad de cotización.
#
#  Qué hace:
#   1. Lee COLCAP y curva cero cupón de TES (formato Banco de la República) y
#      construye retornos mensuales REALES (inflación supuesta).
#   2. Simula N carreras de 40 años por grupo (bootstrap por bloques), con
#      trabajadores que cotizan solo una fracción de los meses (densidad).
#   3. Compara tres reglas: senda por edad (70/45/20), senda por saldo y una
#      regla por meta (más renta variable cuando el cociente de financiación
#      es bajo, menos cuando es alto).
#   4. Para cada densidad y regla reporta: % de carreras que alcanzan una
#      pensión >= salario (piso de pensión mínima), mediana, p10, p90, brecha
#      media si falla y brecha esperada que cubriría una garantía.
#   5. Exporta tabla (CSV) y gráfico (PNG).
#
#  Esto NO es una recomendación: es una prueba de encuadres con datos
#  históricos. Supuestos clave editables abajo (dividendo, inflación, tasa
#  de cotización, piso). No modela el requisito de semanas de la pensión
#  mínima ni crecimiento salarial.
#
#  Cómo correrlo: ajustar CONFIGURACIÓN y presionar Run en VS Code.
#  Tiempo estimado: 1–2 minutos. Solo base R.
###############################################################################

## ========================== CONFIGURACIÓN ================================ ##

## Si VS Code corre el script desde la carpeta scripts/, subir a la raíz del repositorio
if (!dir.exists("data") && dir.exists("../data")) setwd("..")

ARCHIVO_COLCAP <- "data/colcap_diario.csv"
ARCHIVO_TES    <- "data/tes_cero_cupon_diario.csv"
FORMATO_FECHA  <- "%Y/%m/%d"
CARPETA_SALIDA <- "output"

DIVIDENDO_ANUAL <- 0.03     # se suma al COLCAP (índice de precios)
INFLACION_ANUAL <- 0.045    # para pasar a términos reales
TASA_COTIZACION <- 0.16     # fracción del salario (salario mensual = 1)
PISO_REEMPLAZO  <- 1.00     # pensión mínima como fracción del salario
ANIOS_RENTA     <- 20       # renta cierta real para valorar la pensión
DENSIDADES      <- c(0.5, 0.7, 0.9, 1.0)
MESES_CARRERA   <- 480
N_CARRERAS      <- 10000
BLOQUE          <- 12
SEMILLA         <- 1848

W_EDAD  <- function(anios_faltan) ifelse(anios_faltan > 10, 0.70, ifelse(anios_faltan > 5, 0.45, 0.20))
A_SALDO <- 0.72             # senda por saldo: w = 0.20 + A_SALDO * HC / (HC + B), tope 1
# Regla por meta: F = (saldo + aportes esperados que faltan) / capital necesario
# F <= F_BAJO -> 100% RV; F >= F_ALTO -> 20% RV; lineal entre ambos
F_BAJO <- 0.6; F_ALTO <- 1.2

## ================= 1. LECTURA Y RETORNOS REALES ========================== ##

dir.create(CARPETA_SALIDA, showWarnings = FALSE, recursive = TRUE)
set.seed(SEMILLA)

leer_banrep <- function(ruta) {
  d <- read.csv(ruta, encoding = "UTF-8", check.names = FALSE)
  d[[1]] <- as.Date(as.character(d[[1]]), format = FORMATO_FECHA)
  for (j in 2:ncol(d)) d[[j]] <- as.numeric(gsub(",", "", as.character(d[[j]])))
  d <- d[!is.na(d[[1]]), ]; d[order(d[[1]]), ]
}
ultimo_del_mes <- function(d) d[!duplicated(format(d[[1]], "%Y-%m"), fromLast = TRUE), ]

colcap <- leer_banrep(ARCHIVO_COLCAP); names(colcap) <- c("fecha", "colcap")
colcap <- ultimo_del_mes(colcap[!is.na(colcap$colcap), ]); colcap$mes <- format(colcap$fecha, "%Y-%m")
tes <- leer_banrep(ARCHIVO_TES)[, 1:4]; names(tes) <- c("fecha", "y1", "y5", "y10")
tes <- ultimo_del_mes(tes[complete.cases(tes), ]); tes[, 2:4] <- tes[, 2:4] / 100; tes$mes <- format(tes$fecha, "%Y-%m")

ret_madurez_constante <- function(y, n) (1 + head(y, -1))^n / (1 + tail(y, -1))^(n - 1 / 12) - 1
hist <- merge(data.frame(mes = colcap$mes[-1], colcap = diff(colcap$colcap) / head(colcap$colcap, -1)),
              data.frame(mes = tes$mes[-1], tes5 = ret_madurez_constante(tes$y5, 5), y10 = tes$y10[-1]), by = "mes")
hist <- hist[hist$mes >= "2008-02", ]
defl <- (1 + INFLACION_ANUAL)^(1 / 12)
re_h  <- (1 + hist$colcap + DIVIDENDO_ANUAL / 12) / defl - 1     # renta variable real
rb_h  <- (1 + hist$tes5) / defl - 1                              # renta fija real
y10_h <- (1 + hist$y10) / (1 + INFLACION_ANUAL) - 1              # tasa real para la renta
T_h <- nrow(hist)
geom <- function(r) prod(1 + r)^(12 / length(r)) - 1
cat("Meses:", T_h, "| COLCAP real:", round(100 * geom(re_h), 2), "% | TES5 real:", round(100 * geom(rb_h), 2), "%\n\n")

## ============ 2. BOOTSTRAP POR BLOQUES (una vez, común a todos) ========== ##

n_bloques <- MESES_CARRERA / BLOQUE
inicio <- matrix(sample.int(T_h - BLOQUE + 1, N_CARRERAS * n_bloques, replace = TRUE), N_CARRERAS, n_bloques)
idx <- matrix(0L, N_CARRERAS, MESES_CARRERA)
for (b in seq_len(n_bloques)) idx[, ((b - 1) * BLOQUE + 1):(b * BLOQUE)] <- inicio[, b] + rep(0:(BLOQUE - 1), each = N_CARRERAS)
RE <- matrix(re_h[idx], N_CARRERAS); RB <- matrix(rb_h[idx], N_CARRERAS); Y10 <- matrix(y10_h[idx], N_CARRERAS)
anios_faltan <- (MESES_CARRERA - (seq_len(MESES_CARRERA) - 1)) / 12
factor_renta <- function(y) (1 - (1 + pmax(y, 1e-4))^(-ANIOS_RENTA)) / pmax(y, 1e-4)
OBJETIVO_ANUAL <- 12 * PISO_REEMPLAZO              # renta anual real que define el piso

## ====================== 3. REGLAS Y SIMULADOR ============================ ##

w_edad  <- function(t, B, HC, K) W_EDAD(anios_faltan[t])
w_saldo <- function(t, B, HC, K) pmin(0.20 + A_SALDO * HC / (HC + B), 1)
w_meta  <- function(t, B, HC, K) {
  F <- (B + HC) / K
  pmin(pmax(0.20 + 0.80 * (F_ALTO - F) / (F_ALTO - F_BAJO), 0.20), 1)
}

simular <- function(w_fn, densidad) {
  cotiza <- matrix(runif(N_CARRERAS * MESES_CARRERA) < densidad, N_CARRERAS)
  B <- numeric(N_CARRERAS)
  for (t in seq_len(MESES_CARRERA)) {
    HC <- TASA_COTIZACION * densidad * (MESES_CARRERA - t + 1)   # aportes esperados que faltan
    K  <- OBJETIVO_ANUAL * factor_renta(Y10[, t])                # capital necesario hoy
    w  <- w_fn(t, B, HC, K)
    B  <- (B + TASA_COTIZACION * cotiza[, t]) * (1 + w * RE[, t] + (1 - w) * RB[, t])
  }
  (B / factor_renta(Y10[, MESES_CARRERA])) / 12                  # tasa de reemplazo (pensión / salario)
}

reglas <- list(Edad = w_edad, Saldo = w_saldo, Meta = w_meta)
tabla <- NULL
for (dens in DENSIDADES) for (nombre in names(reglas)) {
  cat("Densidad", dens, "- regla", nombre, "\n")
  r <- simular(reglas[[nombre]], dens); falla <- r < PISO_REEMPLAZO
  tabla <- rbind(tabla, data.frame(
    densidad = dens, regla = nombre,
    p_alcanza = 100 * mean(!falla), mediana = 100 * median(r),
    p10 = 100 * quantile(r, .1), p90 = 100 * quantile(r, .9),
    brecha_si_falla = if (any(falla)) 100 * mean(PISO_REEMPLAZO - r[falla]) else 0,
    costo_garantia = 100 * mean(pmax(0, PISO_REEMPLAZO - r)), row.names = NULL))
}
cat("\nTasa de reemplazo (% del salario); p_alcanza = % de carreras con pensión >= piso\n")
print(tabla, digits = 3, row.names = FALSE)
write.csv(tabla, file.path(CARPETA_SALIDA, "equidad_resultados.csv"), row.names = FALSE)

## ============================ 4. GRÁFICO ================================= ##

COL <- c(Edad = "#2a78d6", Saldo = "#eb6834", Meta = "#1baf7a")
ETQ <- c(Edad = "Senda por edad", Saldo = "Senda por saldo", Meta = "Regla por meta (mas riesgo si va atras)")
COL_TEXTO <- "#898781"; COL_GRILLA <- "#e1e0d9"
png(file.path(CARPETA_SALIDA, "equidad_por_densidad.png"), width = 1800, height = 850, res = 150, bg = "#fcfcfb")
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1), oma = c(3, 0, 0, 0))
for (var in c("p_alcanza", "p10")) {
  m <- sapply(names(reglas), function(k) sapply(DENSIDADES, function(d) tabla[tabla$densidad == d & tabla$regla == k, var]))
  bp <- barplot(t(m), beside = TRUE, col = COL[names(reglas)], border = "#fcfcfb",
                names.arg = paste0(100 * DENSIDADES, "%"), ylim = c(0, max(m) * 1.15), axes = FALSE,
                xlab = "Densidad de cotizacion (fraccion de meses que cotiza)",
                ylab = if (var == "p_alcanza") "% de carreras con pension >= salario" else "Pension p10, % del salario",
                main = if (var == "p_alcanza") "Probabilidad de alcanzar el piso" else "Caso malo: pension en el percentil 10",
                adj = 0, col.lab = COL_TEXTO)
  abline(h = pretty(c(0, max(m))), col = COL_GRILLA); barplot(t(m), beside = TRUE, col = COL[names(reglas)], border = "#fcfcfb", add = TRUE, axes = FALSE)
  text(bp, t(m) + max(m) * 0.02, sprintf("%.0f", t(m)), cex = 0.7)
  axis(2, col = NA, col.axis = COL_TEXTO, las = 1)
}
legend("topleft", legend = ETQ[names(reglas)], fill = COL[names(reglas)], border = NA, bty = "n", cex = 0.8)
mtext(paste0("Fuente: Banco de la Republica (COLCAP + ", 100 * DIVIDENDO_ANUAL, "% dividendo; TES cero cupon), deflactado al ",
             100 * INFLACION_ANUAL, "%. ", N_CARRERAS, " carreras por celda. No es una recomendacion."),
      side = 1, outer = TRUE, adj = 0, col = COL_TEXTO, cex = 0.7)
dev.off()
cat("\nListo. Salidas en:", CARPETA_SALIDA, "\n")

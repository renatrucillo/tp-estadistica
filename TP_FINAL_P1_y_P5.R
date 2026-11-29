# ==================================================================
# Práctica 1 (Ej. 1 y 9) y Práctica 5 (Ej. 23) | Cáncer de páncreas
# ==================================================================

salida_p5 <- "../figuras"
dir.create(salida_p5, recursive = TRUE, showWarnings = FALSE)

ruta_csv <- if (file.exists("../datos/Debernardi.csv")) "../datos/Debernardi.csv" else "datos/Debernardi.csv"
datos    <- read.csv(ruta_csv)

etiquetas_diag <- c("1: Control", "2: Benigno", "3: Cáncer (PDAC)")
colores_diag   <- c("#2166AC", "#5AAE61", "#B35806")

# ------------------------------------------------------------------
# Práctica 1 - Ejercicio 1: Tabla de frecuencias y gráfico de barras
# ------------------------------------------------------------------
frec_abs <- table(datos$diagnosis)
frec_rel <- prop.table(frec_abs)
tabla_p1_ej1 <- data.frame(
  diagnosis     = etiquetas_diag,
  frec_absoluta = as.integer(frec_abs),
  frec_relativa = round(as.numeric(frec_rel), 4)
)
print(tabla_p1_ej1, row.names = FALSE)

pdf(file.path(salida_p5, "p1_ej01_barras.pdf"), width = 6.5, height = 4.5)
barplot(frec_rel, names.arg = etiquetas_diag, col = "#B8D6E5", border = "white",
        ylim = c(0, 0.45),
        main = "Frecuencia relativa de la variable diagnosis",
        xlab = "Diagnóstico", ylab = "Frecuencia relativa")
dev.off()

# ------------------------------------------------------------------
# Práctica 1 - Ejercicio 9: Exploración de LYVE1 y log(LYVE1)
# ------------------------------------------------------------------
datos$log_LYVE1 <- log(datos$LYVE1)

# 9a y 9e: Histogramas de LYVE1 y de log(LYVE1) por nivel de diagnosis
pdf(file.path(salida_p5, "p1_ej09_hist_lyve1.pdf"), width = 8.5, height = 3.3)
par(mfrow = c(1, 3), mar = c(4.2, 4, 2.8, 1))
for (g in 1:3) {
  hist(datos$LYVE1[datos$diagnosis == g], freq = FALSE, breaks = 15,
       col = "#B8D6E5", border = "white",
       main = etiquetas_diag[g], xlab = "LYVE1", ylab = "Densidad")
}
dev.off()

pdf(file.path(salida_p5, "p1_ej09_hist_log.pdf"), width = 8.5, height = 3.3)
par(mfrow = c(1, 3), mar = c(4.2, 4, 2.8, 1))
for (g in 1:3) {
  hist(datos$log_LYVE1[datos$diagnosis == g], freq = FALSE, breaks = 15,
       col = "#B8D6E5", border = "white",
       main = etiquetas_diag[g], xlab = "log(LYVE1)", ylab = "Densidad")
}
dev.off()

# 9b: Funciones de distribución empíricas superpuestas de LYVE1
pdf(file.path(salida_p5, "p1_ej09_ecdf.pdf"), width = 7, height = 4.8)
plot(ecdf(datos$LYVE1[datos$diagnosis == 1]), do.points = FALSE, verticals = TRUE,
     col = colores_diag[1], lwd = 2, xlim = range(datos$LYVE1),
     main = "Funciones de distribución empírica de LYVE1 según diagnosis",
     xlab = "LYVE1", ylab = "Probabilidad acumulada")
plot(ecdf(datos$LYVE1[datos$diagnosis == 2]), do.points = FALSE, verticals = TRUE,
     add = TRUE, col = colores_diag[2], lwd = 2)
plot(ecdf(datos$LYVE1[datos$diagnosis == 3]), do.points = FALSE, verticals = TRUE,
     add = TRUE, col = colores_diag[3], lwd = 2)
legend("bottomright", legend = etiquetas_diag, col = colores_diag, lwd = 2, bty = "n")
dev.off()

# 9c: Boxplots paralelos según diagnosis y sexo
pdf(file.path(salida_p5, "p1_ej09_boxplot_sexo.pdf"), width = 7.5, height = 4.8)
par(mar = c(5.5, 4.2, 3, 1))
boxplot(LYVE1 ~ sex + diagnosis, data = datos,
        col = rep(c("#B8D6E5", "#F4CAE4"), 3),
        names = c("1-F", "1-M", "2-F", "2-M", "3-F", "3-M"),
        main = "LYVE1 según diagnóstico y sexo del paciente",
        xlab = "Grupo (Diagnóstico - Sexo)", ylab = "LYVE1")
legend("topleft", legend = c("Mujer (F)", "Varón (M)"),
       fill = c("#B8D6E5", "#F4CAE4"), bty = "n")
dev.off()

# 9d y 9e: Densidades estimadas superpuestas para LYVE1 y log(LYVE1)
pdf(file.path(salida_p5, "p1_ej09_densidades.pdf"), width = 8.5, height = 4.2)
par(mfrow = c(1, 2), mar = c(4.2, 4, 3, 1))

d1 <- density(datos$LYVE1[datos$diagnosis == 1])
d2 <- density(datos$LYVE1[datos$diagnosis == 2])
d3 <- density(datos$LYVE1[datos$diagnosis == 3])
plot(d1, col = colores_diag[1], lwd = 2,
     xlim = range(c(d1$x, d2$x, d3$x)), ylim = c(0, max(d1$y, d2$y, d3$y)),
     main = "Densidades estimadas: LYVE1", xlab = "LYVE1", ylab = "Densidad")
lines(d2, col = colores_diag[2], lwd = 2, lty = 2)
lines(d3, col = colores_diag[3], lwd = 2, lty = 4)
legend("topright", legend = etiquetas_diag, col = colores_diag,
       lwd = 2, lty = c(1, 2, 4), bty = "n", cex = 0.8)

ld1 <- density(datos$log_LYVE1[datos$diagnosis == 1])
ld2 <- density(datos$log_LYVE1[datos$diagnosis == 2])
ld3 <- density(datos$log_LYVE1[datos$diagnosis == 3])
plot(ld1, col = colores_diag[1], lwd = 2,
     xlim = range(c(ld1$x, ld2$x, ld3$x)), ylim = c(0, max(ld1$y, ld2$y, ld3$y)),
     main = "Densidades estimadas: log(LYVE1)", xlab = "log(LYVE1)", ylab = "Densidad")
lines(ld2, col = colores_diag[2], lwd = 2, lty = 2)
lines(ld3, col = colores_diag[3], lwd = 2, lty = 4)
legend("topleft", legend = etiquetas_diag, col = colores_diag,
       lwd = 2, lty = c(1, 2, 4), bty = "n", cex = 0.8)
dev.off()

# ------------------------------------------------------------------
# Práctica 5 - Ejercicio 23: Normalidad y comparación de medias
# ------------------------------------------------------------------

# 23a: QQ-plots y boxplots de LYVE1 vs. log(LYVE1)
pdf(file.path(salida_p5, "p5_ej23_qqplots.pdf"), width = 8.5, height = 5.6)
par(mfrow = c(2, 3), mar = c(4, 4, 2.6, 1))
for (g in 1:3) {
  x <- datos$LYVE1[datos$diagnosis == g]
  qqnorm(x, main = paste("LYVE1 -", etiquetas_diag[g]), cex.main = 0.95,
         pch = 19, cex = 0.6, col = "#2166AC",
         xlab = "Cuantiles teóricos", ylab = "Cuantiles muestrales")
  qqline(x, col = "#B35806", lwd = 2)
}
for (g in 1:3) {
  lx <- datos$log_LYVE1[datos$diagnosis == g]
  qqnorm(lx, main = paste("log(LYVE1) -", etiquetas_diag[g]), cex.main = 0.95,
         pch = 19, cex = 0.6, col = "#2166AC",
         xlab = "Cuantiles teóricos", ylab = "Cuantiles muestrales")
  qqline(lx, col = "#B35806", lwd = 2)
}
dev.off()

pdf(file.path(salida_p5, "p5_ej23_boxplots.pdf"), width = 8, height = 4.2)
par(mfrow = c(1, 2), mar = c(4.2, 4, 3, 1))
boxplot(LYVE1 ~ diagnosis, data = datos, names = c("Diag 1", "Diag 2", "Diag 3"),
        col = "#B8D6E5", main = "Boxplots de LYVE1", xlab = "Diagnosis", ylab = "LYVE1")
boxplot(log_LYVE1 ~ diagnosis, data = datos, names = c("Diag 1", "Diag 2", "Diag 3"),
        col = "#B8D6E5", main = "Boxplots de log(LYVE1)", xlab = "Diagnosis", ylab = "log(LYVE1)")
dev.off()

# Resumen numérico por grupo
resumen_grupos <- do.call(rbind, lapply(1:3, function(g) {
  x  <- datos$LYVE1[datos$diagnosis == g]
  lx <- datos$log_LYVE1[datos$diagnosis == g]
  data.frame(
    grupo        = etiquetas_diag[g],
    n            = length(x),
    media_LYVE1  = round(mean(x), 3),
    mediana_LYVE1 = round(median(x), 3),
    media_log    = round(mean(lx), 4),
    mediana_log  = round(median(lx), 4),
    sd_log       = round(sd(lx), 4)
  )
}))
print(resumen_grupos, row.names = FALSE)

# 23b y 23c: Comparación de medias de log(LYVE1)
# Usamos el test asintótico Z para diferencia de medias (y verificamos con Welch t.test)
comparar_dos_grupos <- function(g1, g2) {
  x <- datos$log_LYVE1[datos$diagnosis == g1]
  y <- datos$log_LYVE1[datos$diagnosis == g2]
  z_est <- (mean(x) - mean(y)) / sqrt(var(x) / length(x) + var(y) / length(y))
  p_z   <- 2 * (1 - pnorm(abs(z_est)))
  tt    <- t.test(x, y, var.equal = FALSE)  # Test de Welch
  data.frame(
    comparacion = sprintf("Diag %d vs. Diag %d", g1, g2),
    dif_medias  = round(mean(x) - mean(y), 4),
    estad_t_Z   = round(z_est, 4),
    gl_welch    = round(tt$parameter, 2),
    p_valor_Z   = signif(p_z, 4),
    p_valor_t   = signif(tt$p.value, 4)
  )
}

tabla_tests_23 <- rbind(
  comparar_dos_grupos(1, 2),
  comparar_dos_grupos(1, 3),
  comparar_dos_grupos(2, 3)
)
print(tabla_tests_23, row.names = FALSE)


# ==================================================================
# Práctica 5 | Ejercicio 9 | Tests asintóticos para una proporción Bi(1, p)
# ==================================================================

salida_p5 <- "../figuras"
dir.create(salida_p5, recursive = TRUE, showWarnings = FALSE)

set.seed(509)
n     <- 50
p0    <- 0.3
alpha <- 0.05
z     <- qnorm(1 - alpha / 2)  # Cuantil 0.975 de la N(0,1) (~ 1.96)

# ------------------------------------------------------------------
# Ítem (e): Funciones de potencia aproximada usando aproximación normal
# ------------------------------------------------------------------

# 1) Región de no rechazo en términos de X_raya para el estadístico W:
#    |W| < z  <=>  p0 - z*sqrt(p0*(1-p0)/n) < X_raya < p0 + z*sqrt(p0*(1-p0)/n)
cW_inf <- p0 - z * sqrt(p0 * (1 - p0) / n)
cW_sup <- p0 + z * sqrt(p0 * (1 - p0) / n)

# 2) Región de no rechazo en términos de X_raya para el estadístico T:
#    |T| < z  <=>  n*(X_raya - p0)^2 < z^2 * X_raya * (1 - X_raya)
#    Resolviendo la cuadrática (n + z^2)*X_raya^2 - (2*n*p0 + z^2)*X_raya + n*p0^2 < 0:
denom  <- 1 + z^2 / n
centro <- (p0 + z^2 / (2 * n)) / denom
margen <- (z / denom) * sqrt(p0 * (1 - p0) / n + z^2 / (4 * n^2))
cT_inf <- centro - margen
cT_sup <- centro + margen

# Bajo el verdadero valor p, por TCL: X_raya ~ aprox N(p, p*(1-p)/n).
# La potencia es P_p(X_raya <= c_inf) + P_p(X_raya >= c_sup).
potencia_aprox <- function(p, c_inf, c_sup) {
  desvio_xraya <- sqrt(p * (1 - p) / n)
  pnorm((c_inf - p) / desvio_xraya) + (1 - pnorm((c_sup - p) / desvio_xraya))
}

grilla_p  <- seq(0.01, 0.99, by = 0.005)
pot_W_teo <- potencia_aprox(grilla_p, cW_inf, cW_sup)
pot_T_teo <- potencia_aprox(grilla_p, cT_inf, cT_sup)

pdf(file.path(salida_p5, "p5_ej09_e.pdf"), width = 7, height = 4.8)
plot(grilla_p, pot_W_teo,
     type = "l", lwd = 2, col = "#2166AC",
     ylim = c(0, 1),
     xlab = "Valor verdadero de p",
     ylab = "Potencia aproximada",
     main = "Potencia aproximada por TCL (n = 50, p0 = 0.3)")
lines(grilla_p, pot_T_teo, lwd = 2, lty = 2, col = "#B35806")
abline(h = alpha, col = "gray50", lty = 3)
abline(v = p0,    col = "gray50", lty = 3)
legend("bottomright",
       legend = c("Test W (varianza bajo H0)",
                  "Test T (varianza estimada)",
                  "Nivel 0.05"),
       col = c("#2166AC", "#B35806", "gray50"),
       lwd = c(2, 2, 1), lty = c(1, 2, 3), bty = "n")
dev.off()

# ------------------------------------------------------------------
# Ítem (f): Estimación de la potencia mediante simulación Monte Carlo
# ------------------------------------------------------------------

valores_p <- c(0.03, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.97)
Nrep      <- 10000

pot_W_sim <- numeric(length(valores_p))
pot_T_sim <- numeric(length(valores_p))

for (j in seq_along(valores_p)) {
  p_actual   <- valores_p[j]
  rechazos_W <- logical(Nrep)
  rechazos_T <- logical(Nrep)
  
  for (rep in 1:Nrep) {
    muestra <- rbinom(n, size = 1, prob = p_actual)
    x_raya  <- mean(muestra)
    
    # Si x_raya es 0 o 1, el denominador de T se anula y |T| = Inf >= z (rechaza)
    W_obs <- sqrt(n) * (x_raya - p0) / sqrt(p0 * (1 - p0))
    T_obs <- sqrt(n) * (x_raya - p0) / sqrt(x_raya * (1 - x_raya))
    
    rechazos_W[rep] <- abs(W_obs) >= z
    rechazos_T[rep] <- abs(T_obs) >= z
  }
  
  pot_W_sim[j] <- mean(rechazos_W)
  pot_T_sim[j] <- mean(rechazos_T)
}

tabla_ej09 <- data.frame(
  p          = valores_p,
  W_aprox    = round(potencia_aprox(valores_p, cW_inf, cW_sup), 4),
  W_simulada = round(pot_W_sim, 4),
  T_aprox    = round(potencia_aprox(valores_p, cT_inf, cT_sup), 4),
  T_simulada = round(pot_T_sim, 4)
)
print(tabla_ej09, row.names = FALSE)
cat(sprintf("\nCortes no rechazo W: [%.4f, %.4f]\n", cW_inf, cW_sup))
cat(sprintf("Cortes no rechazo T: [%.4f, %.4f]\n", cT_inf, cT_sup))

pdf(file.path(salida_p5, "p5_ej09_f.pdf"), width = 7, height = 4.8)
plot(valores_p, pot_W_sim,
     type = "b", pch = 19, lwd = 2, col = "#2166AC",
     ylim = c(0, 1),
     xlab = "Valor verdadero de p",
     ylab = "Potencia simulada (proporción de rechazos)",
     main = "Potencia empírica interpolada (Nrep = 10000, n = 50, p0 = 0.3)")
lines(valores_p, pot_T_sim, type = "b", pch = 17, lwd = 2, lty = 2, col = "#B35806")
abline(h = alpha, col = "gray50", lty = 3)
abline(v = p0,    col = "gray50", lty = 3)
legend("bottomright",
       legend = c("Test W (simulado)",
                  "Test T (simulado)",
                  "Nivel 0.05"),
       col = c("#2166AC", "#B35806", "gray50"),
       lwd = c(2, 2, 1), lty = c(1, 2, 3), pch = c(19, 17, NA), bty = "n")
dev.off()


# ==================================================================
# Práctica 5 | Ejercicio 12 | Muestreo secuencial ("espiar" datos)
# ==================================================================

salida_p5 <- "../figuras"
dir.create(salida_p5, recursive = TRUE, showWarnings = FALSE)

set.seed(512)
alpha <- 0.05
z_005 <- qnorm(1 - alpha)  # Percentil 0.95 de la N(0,1) (~ 1.6449)
Nrep  <- 100000

# Función que simula el procedimiento del científico para un mu verdadero dado
simular_procedimiento <- function(mu, Nrep) {
  rechazos <- logical(Nrep)
  
  for (rep in 1:Nrep) {
    # Generamos las 30 observaciones potenciales N(mu, 1)
    x <- rnorm(30, mean = mu, sd = 1)
    
    # Paso 1: el científico espía con las primeras 20 observaciones
    T_20 <- sqrt(20) * mean(x[1:20])
    
    if (T_20 > z_005) {
      rechazos[rep] <- TRUE
    } else {
      # Paso 2: si no rechazó con 20, toma las 10 restantes y evalúa con 30
      T_30 <- sqrt(30) * mean(x[1:30])
      rechazos[rep] <- (T_30 > z_005)
    }
  }
  
  mean(rechazos)
}

# (a) Nivel empírico bajo H0 (mu = 0)
nivel_empirico <- simular_procedimiento(mu = 0, Nrep = Nrep)
cat(sprintf("Nivel empírico bajo H0 (mu = 0): %.4f\n", nivel_empirico))

# (b) Función de potencia estimada en mu = 0.5, 1, 2, 5, 10
valores_mu   <- c(0.5, 1, 2, 5, 10)
potencia_sim <- sapply(valores_mu, simular_procedimiento, Nrep = 10000)

tabla_ej12 <- data.frame(
  mu = c(0, valores_mu),
  prob_rechazo = round(c(nivel_empirico, potencia_sim), 4)
)
print(tabla_ej12, row.names = FALSE)


# ==================================================================
# Práctica 5 | Ejercicio 18 | Distribución del p-valor bajo H0
# ==================================================================

salida_p5 <- "../figuras"
dir.create(salida_p5, recursive = TRUE, showWarnings = FALSE)

set.seed(518)
n    <- 25
mu0  <- 10
desv <- sqrt(3)  # En la guía N(10, 3) indica media 10 y varianza 3

# (a) y (b) Una realización de muestra aleatoria de tamaño 25 y t.test
muestra_1 <- rnorm(n, mean = mu0, sd = desv)
test_1    <- t.test(muestra_1, mu = mu0)
p_valor_1 <- test_1$p.value
cat(sprintf("Primera muestra: media = %.4f, estadístico t = %.4f, p-valor = %.4f\n",
            mean(muestra_1), test_1$statistic, p_valor_1))

# (c) Repetimos Nrep = 1000 veces guardando los p-valores
Nrep      <- 1000
p_valores <- numeric(Nrep)

for (i in 1:Nrep) {
  datos        <- rnorm(n, mean = mu0, sd = desv)
  p_valores[i] <- t.test(datos, mu = mu0)$p.value
}

# (d) Histograma de los p-valores obtenidos (escala de densidad)
pdf(file.path(salida_p5, "p5_ej18_d.pdf"), width = 7, height = 4.8)
hist(p_valores, breaks = seq(0, 1, by = 0.1), freq = FALSE,
     col = "#B8D6E5", border = "white",
     main = "Distribución empírica del p-valor bajo H0 (Nrep = 1000)",
     xlab = "p-valor", ylab = "Densidad")
abline(h = 1, col = "#B35806", lwd = 2, lty = 2)
legend("topright", legend = "Densidad Uniforme(0, 1)",
       col = "#B35806", lwd = 2, lty = 2, bty = "n")
dev.off()

# (e) Estimación empírica de la probabilidad de rechazar H0 para alpha = 0.05 y 0.10
rechazo_005 <- mean(p_valores <= 0.05)
rechazo_010 <- mean(p_valores <= 0.10)
cat(sprintf("Proporción de rechazos a nivel 0.05: %.4f\n", rechazo_005))
cat(sprintf("Proporción de rechazos a nivel 0.10: %.4f\n", rechazo_010))


# ==================================================================
# Práctica 5 | Ejercicio 20 | Nacimientos por día de la semana
# ==================================================================

salida_p5 <- "../figuras"
dir.create(salida_p5, recursive = TRUE, showWarnings = FALSE)

dias   <- c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado", "Domingo")
w_obs  <- c(747, 766, 749, 741, 714, 659, 624)
n      <- sum(w_obs)  # 5000
theta0 <- 1 / 7
alpha  <- 0.05
z      <- qnorm(1 - alpha / 2)

# (a) y (b) Tests individuales de nivel asintótico 0.05 para cada día
p_gorro <- w_obs / n
z_obs   <- sqrt(n) * (p_gorro - theta0) / sqrt(theta0 * (1 - theta0))
p_val   <- 2 * (1 - pnorm(abs(z_obs)))

tabla_dias <- data.frame(
  dia       = dias,
  conteo    = w_obs,
  prop_obs  = round(p_gorro, 4),
  Z_obs     = round(z_obs, 4),
  p_valor   = round(p_val, 5),
  rechaza_5 = abs(z_obs) >= z,
  rechaza_bonf = p_val <= (alpha / 7)
)
print(tabla_dias, row.names = FALSE)

# (d) Test asintótico del Cociente de Máxima Verosimilitud (Multinomial)
esperados <- rep(n * theta0, 7)
G2_obs    <- 2 * sum(w_obs * log(w_obs / esperados))
corte_chi <- qchisq(1 - alpha, df = 6)
pval_cmv  <- 1 - pchisq(G2_obs, df = 6)

cat(sprintf("\nEstadístico CMV G2_obs = %.4f | Valor crítico chi2(6, 0.05) = %.4f | p-valor = %.6e\n",
            G2_obs, corte_chi, pval_cmv))

# Comparación con chisq.test de R (estadístico de Pearson asintóticamente equivalente)
print(chisq.test(w_obs, p = rep(1/7, 7)))

# (e) Simulación Monte Carlo de la distribución de G2 bajo H0 (Nrep = 10000)
set.seed(520)
Nrep <- 10000

# rmultinom genera una matriz de 7 x Nrep donde cada columna es W ~ Mult(5000, (1/7,...,1/7))
muestras_mult <- rmultinom(Nrep, size = n, prob = rep(1/7, 7))

# Calculamos el estadístico CMV en cada columna simulada
estadsimu <- apply(muestras_mult, 2, function(w) {
  pos <- w > 0
  2 * sum(w[pos] * log(w[pos] / esperados[pos]))
})

cuantil_sim <- quantile(estadsimu, probs = 0.95, names = FALSE)
pval_sim    <- mean(estadsimu >= G2_obs)
cat(sprintf("Cuantil 0.95 simulado = %.4f vs. teórico chi2_6 = %.4f\n", cuantil_sim, corte_chi))
cat(sprintf("p-valor estimado por simulación = %.4f\n", pval_sim))

pdf(file.path(salida_p5, "p5_ej20_e.pdf"), width = 7, height = 4.8)
dens_sim <- density(estadsimu, from = 0)
ymax     <- max(dens_sim$y, dchisq(seq(0.1, 25, by = 0.1), df = 6)) * 1.08

plot(dens_sim, lwd = 2, col = "#2166AC", ylim = c(0, ymax), xlim = c(0, 25),
     main = "Distribución bajo H0 del estadístico CMV (Nrep = 10000)",
     xlab = "Estadístico G2 = -2 ln(lambda*)", ylab = "Densidad")
curve(dchisq(x, df = 6), from = 0.01, to = 25, add = TRUE,
      col = "#B35806", lwd = 2, lty = 2)
abline(v = cuantil_sim, col = "#2166AC", lty = 3, lwd = 1.5)
abline(v = corte_chi,   col = "#B35806", lty = 3, lwd = 1.5)
legend("topright",
       legend = c("Densidad estimada (estadsimu)",
                  "Densidad asintótica Chi-cuadrado (gl = 6)",
                  sprintf("Cuantil 0.95 sim. (%.2f) / teór. (%.2f)", cuantil_sim, corte_chi)),
       col = c("#2166AC", "#B35806", "gray40"),
       lwd = c(2, 2, 1.5), lty = c(1, 2, 3), bty = "n", cex = 0.88)
dev.off()


# ==================================================================
# Práctica 5 | Ejercicio 21 | Solapamiento de IC vs. Test t de 2 muestras
# ==================================================================

salida_p5 <- "../figuras"
dir.create(salida_p5, recursive = TRUE, showWarnings = FALSE)

set.seed(521)
n          <- 15
m          <- 15
mu1        <- 1
sigma      <- 5  # Xi ~ N(mu1, 25) => desvío estándar = 5
alpha      <- 0.05
Nrep       <- 10000
valores_mu2 <- c(1, 1.1, 1.5, 2, 3, 4, 5, 6)

# Cuantiles t de Student para IC individuales (gl = 14) y test t agrupado (gl = 28)
t_ind  <- qt(1 - alpha / 2, df = n - 1)
t_pool <- qt(1 - alpha / 2, df = n + m - 2)

pot_phi <- numeric(length(valores_mu2))
pot_psi <- numeric(length(valores_mu2))

for (j in seq_along(valores_mu2)) {
  mu2      <- valores_mu2[j]
  rech_phi <- logical(Nrep)
  rech_psi <- logical(Nrep)
  
  for (rep in 1:Nrep) {
    x <- rnorm(n, mean = mu1, sd = sigma)
    y <- rnorm(m, mean = mu2, sd = sigma)
    
    x_raya <- mean(x); sx <- sd(x)
    y_raya <- mean(y); sy <- sd(y)
    
    # IC1 = [a1, a2] e IC2 = [b1, b2] de nivel 0.95 para mu1 y mu2
    a1 <- x_raya - t_ind * sx / sqrt(n)
    a2 <- x_raya + t_ind * sx / sqrt(n)
    b1 <- y_raya - t_ind * sy / sqrt(m)
    b2 <- y_raya + t_ind * sy / sqrt(m)
    
    # Test phi: rechaza H0 si 0 no pertenece a IC3 = [b1 - a2, b2 - a1]
    # (equivalente a IC1 interseccion IC2 = vacio)
    rech_phi[rep] <- (b1 - a2 > 0) || (b2 - a1 < 0)
    
    # Test psi: test t de dos muestras independientes con varianzas iguales
    sp2   <- ((n - 1) * sx^2 + (m - 1) * sy^2) / (n + m - 2)
    t_est <- abs(x_raya - y_raya) / sqrt(sp2 * (1 / n + 1 / m))
    rech_psi[rep] <- (t_est > t_pool)
  }
  
  pot_phi[j] <- mean(rech_phi)
  pot_psi[j] <- mean(rech_psi)
}

cuadro_21 <- data.frame(
  mu2 = valores_mu2,
  phi = round(pot_phi, 4),
  psi = round(pot_psi, 4)
)
print(cuadro_21, row.names = FALSE)

pdf(file.path(salida_p5, "p5_ej21_d.pdf"), width = 7, height = 4.8)
plot(valores_mu2, pot_psi, type = "b", pch = 19, lwd = 2, col = "#2166AC",
     ylim = c(0, 1),
     xlab = "Valor verdadero de mu2 (con mu1 = 1)",
     ylab = "Frecuencia relativa de rechazo",
     main = "Potencia empírica: Test t (psi) vs. Solapamiento de IC (phi)")
lines(valores_mu2, pot_phi, type = "b", pch = 17, lwd = 2, lty = 2, col = "#B35806")
abline(h = alpha, col = "gray50", lty = 3)
legend("topleft",
       legend = c("Test psi (t de 2 muestras con igual varianza)",
                  "Test phi (no solapamiento de IC1 e IC2)",
                  "Nivel 0.05"),
       col = c("#2166AC", "#B35806", "gray50"),
       lwd = c(2, 2, 1), lty = c(1, 2, 3), pch = c(19, 17, NA), bty = "n")
dev.off()


# ==================================================================
# Práctica 5 | Ejercicio 22 | Test del Signo vs. Test Normal
# ==================================================================

salida_p5 <- "../figuras"
dir.create(salida_p5, recursive = TRUE, showWarnings = FALSE)

n      <- 100
a0     <- 20
sigma0 <- 4
alpha  <- 0.05
z      <- qnorm(1 - alpha / 2)

# Potencia exacta del test normal con varianza conocida
potencia_normal <- function(mu1) {
  desplaz <- sqrt(n) * (a0 - mu1) / sigma0
  (1 - pnorm(z + desplaz)) + pnorm(-z + desplaz)
}

# Potencia aproximada por TCL del test del signo bajo X_i ~ N(mu1, sigma0^2)
potencia_signo <- function(mu1) {
  theta1 <- 1 - pnorm((a0 - mu1) / sigma0)
  desv   <- sqrt(theta1 * (1 - theta1))
  corte_sup <- (z / 2 + sqrt(n) * (0.5 - theta1)) / desv
  corte_inf <- (-z / 2 + sqrt(n) * (0.5 - theta1)) / desv
  (1 - pnorm(corte_sup)) + pnorm(corte_inf)
}

grilla_mu <- seq(10, 30, by = 0.05)

pdf(file.path(salida_p5, "p5_ej22_c.pdf"), width = 7, height = 4.8)
plot(grilla_mu, potencia_normal(grilla_mu),
     type = "l", lwd = 2, col = "#2166AC", ylim = c(0, 1),
     xlab = "Valor verdadero de mu1",
     ylab = "Potencia",
     main = "Comparación de potencia: Test Normal vs. Test del Signo (n = 100)")
lines(grilla_mu, potencia_signo(grilla_mu), lwd = 2, lty = 2, col = "#B35806")
abline(h = alpha, col = "gray50", lty = 3)
abline(v = a0,    col = "gray50", lty = 3)
legend("bottomright",
       legend = c("Media Normal (sigma0 = 4)",
                  "Test del Signo",
                  "Nivel 0.05"),
       col = c("#2166AC", "#B35806", "gray50"),
       lwd = c(2, 2, 1), lty = c(1, 2, 3), cex = 0.85, bty = "n")
dev.off()

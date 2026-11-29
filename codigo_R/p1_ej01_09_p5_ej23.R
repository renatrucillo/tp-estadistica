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

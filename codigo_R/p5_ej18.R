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

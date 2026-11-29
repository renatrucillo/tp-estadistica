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

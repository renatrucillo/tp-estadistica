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

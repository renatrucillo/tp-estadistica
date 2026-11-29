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

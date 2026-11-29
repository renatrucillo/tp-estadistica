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

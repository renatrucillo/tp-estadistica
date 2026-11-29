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

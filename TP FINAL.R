# ============================================================================
# Introducción a la Estadística y Ciencia de Datos | Trabajo práctico final
# ============================================================================

# Ejecutar con la carpeta que contiene este script como directorio de trabajo.
# Allí debe estar la carpeta "Conjuntos de datos"; los resultados se guardan
# en la subcarpeta "Resultados".
carpeta_datos <- "Conjuntos de datos"

# ============================================================================
# Práctica 1 | Estadística descriptiva (cáncer de páncreas)
# ============================================================================

salida_p1 <- file.path("Resultados", "Practica_1")
dir.create(salida_p1, recursive = TRUE, showWarnings = FALSE)

# Datos del estudio de cáncer de páncreas (Práctica 1 y Ejercicio 23 de la 5).
pancreas <- read.csv(file.path(carpeta_datos, "Debernardi.csv"))

etiquetas_diag <- c("1: Control", "2: Benigno", "3: Cáncer (PDAC)")
colores_diag   <- c("#2166AC", "#5AAE61", "#B35806")

# ============================================================================
# Práctica 1 | Ejercicio 1 | Frecuencias de diagnosis
# ============================================================================
frec_abs <- table(pancreas$diagnosis)
frec_rel <- prop.table(frec_abs)
tabla_p1_ej1 <- data.frame(
  diagnosis     = etiquetas_diag,
  frec_absoluta = as.integer(frec_abs),
  frec_relativa = round(as.numeric(frec_rel), 4)
)
print(tabla_p1_ej1, row.names = FALSE)

pdf(file.path(salida_p1, "p1_ej01_barras.pdf"), width = 6.5, height = 4.5)
barplot(frec_rel, names.arg = etiquetas_diag, col = "#B8D6E5", border = "white",
        ylim = c(0, 0.45),
        main = "Frecuencia relativa de la variable diagnosis",
        xlab = "Diagnóstico", ylab = "Frecuencia relativa")
dev.off()

# ============================================================================
# Práctica 1 | Ejercicio 9 | Distribución de LYVE1 según diagnosis
# ============================================================================
pancreas$log_LYVE1 <- log(pancreas$LYVE1)

# 9a y 9e: Histogramas de LYVE1 y de log(LYVE1) por nivel de diagnosis
pdf(file.path(salida_p1, "p1_ej09_hist_lyve1.pdf"), width = 8.5, height = 3.3)
par(mfrow = c(1, 3), mar = c(4.2, 4, 2.8, 1))
for (g in 1:3) {
  hist(pancreas$LYVE1[pancreas$diagnosis == g], freq = FALSE, breaks = 15,
       col = "#B8D6E5", border = "white",
       main = etiquetas_diag[g], xlab = "LYVE1", ylab = "Densidad")
}
dev.off()

pdf(file.path(salida_p1, "p1_ej09_hist_log.pdf"), width = 8.5, height = 3.3)
par(mfrow = c(1, 3), mar = c(4.2, 4, 2.8, 1))
for (g in 1:3) {
  hist(pancreas$log_LYVE1[pancreas$diagnosis == g], freq = FALSE, breaks = 15,
       col = "#B8D6E5", border = "white",
       main = etiquetas_diag[g], xlab = "log(LYVE1)", ylab = "Densidad")
}
dev.off()

# 9b: Funciones de distribución empíricas superpuestas de LYVE1
pdf(file.path(salida_p1, "p1_ej09_ecdf.pdf"), width = 7, height = 4.8)
plot(ecdf(pancreas$LYVE1[pancreas$diagnosis == 1]), do.points = FALSE, verticals = TRUE,
     col = colores_diag[1], lwd = 2, xlim = range(pancreas$LYVE1),
     main = "Funciones de distribución empírica de LYVE1 según diagnosis",
     xlab = "LYVE1", ylab = "Probabilidad acumulada")
plot(ecdf(pancreas$LYVE1[pancreas$diagnosis == 2]), do.points = FALSE, verticals = TRUE,
     add = TRUE, col = colores_diag[2], lwd = 2)
plot(ecdf(pancreas$LYVE1[pancreas$diagnosis == 3]), do.points = FALSE, verticals = TRUE,
     add = TRUE, col = colores_diag[3], lwd = 2)
legend("bottomright", legend = etiquetas_diag, col = colores_diag, lwd = 2, bty = "n")
dev.off()

# 9c: Boxplots paralelos según diagnosis y sexo
pdf(file.path(salida_p1, "p1_ej09_boxplot_sexo.pdf"), width = 7.5, height = 4.8)
par(mar = c(5.5, 4.2, 3, 1))
boxplot(LYVE1 ~ sex + diagnosis, data = pancreas,
        col = rep(c("#B8D6E5", "#F4CAE4"), 3),
        names = c("1-F", "1-M", "2-F", "2-M", "3-F", "3-M"),
        main = "LYVE1 según diagnóstico y sexo del paciente",
        xlab = "Grupo (Diagnóstico - Sexo)", ylab = "LYVE1")
legend("topleft", legend = c("Mujer (F)", "Varón (M)"),
       fill = c("#B8D6E5", "#F4CAE4"), bty = "n")
dev.off()

# 9d y 9e: Densidades estimadas superpuestas para LYVE1 y log(LYVE1)
pdf(file.path(salida_p1, "p1_ej09_densidades.pdf"), width = 8.5, height = 4.2)
par(mfrow = c(1, 2), mar = c(4.2, 4, 3, 1))

d1 <- density(pancreas$LYVE1[pancreas$diagnosis == 1])
d2 <- density(pancreas$LYVE1[pancreas$diagnosis == 2])
d3 <- density(pancreas$LYVE1[pancreas$diagnosis == 3])
plot(d1, col = colores_diag[1], lwd = 2,
     xlim = range(c(d1$x, d2$x, d3$x)), ylim = c(0, max(d1$y, d2$y, d3$y)),
     main = "Densidades estimadas: LYVE1", xlab = "LYVE1", ylab = "Densidad")
lines(d2, col = colores_diag[2], lwd = 2, lty = 2)
lines(d3, col = colores_diag[3], lwd = 2, lty = 4)
legend("topright", legend = etiquetas_diag, col = colores_diag,
       lwd = 2, lty = c(1, 2, 4), bty = "n", cex = 0.8)

ld1 <- density(pancreas$log_LYVE1[pancreas$diagnosis == 1])
ld2 <- density(pancreas$log_LYVE1[pancreas$diagnosis == 2])
ld3 <- density(pancreas$log_LYVE1[pancreas$diagnosis == 3])
plot(ld1, col = colores_diag[1], lwd = 2,
     xlim = range(c(ld1$x, ld2$x, ld3$x)), ylim = c(0, max(ld1$y, ld2$y, ld3$y)),
     main = "Densidades estimadas: log(LYVE1)", xlab = "log(LYVE1)", ylab = "Densidad")
lines(ld2, col = colores_diag[2], lwd = 2, lty = 2)
lines(ld3, col = colores_diag[3], lwd = 2, lty = 4)
legend("topleft", legend = etiquetas_diag, col = colores_diag,
       lwd = 2, lty = c(1, 2, 4), bty = "n", cex = 0.8)
dev.off()


# ============================================================================
# Práctica 2 | Estimación puntual
# ============================================================================

salida_p2 <- file.path("Resultados", "Practica_2")
dir.create(salida_p2, recursive = TRUE, showWarnings = FALSE)

# ============================================================================
# Práctica 2 | Ejercicio 14 | Distribución exponencial
# ============================================================================

set.seed(214)
lambda <- 1

analizar_exponencial <- function(n, lambda, carpeta) {
  
  # (a) Generar la muestra y calcular su función de distribución empírica.
  x <- rexp(n, rate = lambda)
  F_empirica <- ecdf(x)
  
  # (b) Estimar la tasa por momentos y por máxima verosimilitud.
  lambda_mom <- 1 / mean(x)
  lambda_emv <- n / sum(x)
  
  # (c) Estimar la acumulada reemplazando lambda por su EMV.
  # Se usa la misma escala en los dos gráficos de esta muestra.
  limite_x <- max(max(x), qexp(0.99, rate = lambda))
  
  for (inciso in c("a", "c")) {
    nombre <- sprintf("ej14_n%d_%s.pdf", n, inciso)
    pdf(file.path(carpeta, nombre), width = 7, height = 4.8)
    
    plot(F_empirica,
         xlim = c(0, limite_x), ylim = c(0, 1),
         verticals = TRUE, do.points = FALSE,
         col = "gray35", lwd = 1.5,
         main = sprintf("Distribución exponencial (n = %d)", n),
         xlab = "x", ylab = "Probabilidad acumulada")
    
    curve(pexp(x, rate = lambda), from = 0, to = limite_x,
          add = TRUE, col = "#2166AC", lwd = 2)
    
    etiquetas <- c("Empírica", "Exponencial verdadera")
    colores <- c("gray35", "#2166AC")
    tipos <- c(1, 1)
    
    if (inciso == "c") {
      curve(pexp(x, rate = lambda_emv), from = 0, to = limite_x,
            add = TRUE, col = "#B35806", lwd = 2, lty = 2)
      
      etiquetas <- c(etiquetas, "Exponencial estimada")
      colores <- c(colores, "#B35806")
      tipos <- c(tipos, 2)
    }
    
    legend("bottomright", legend = etiquetas, col = colores,
           lty = tipos, lwd = 2, bty = "n")
    
    dev.off()
  }
  
  data.frame(n = n, media = mean(x),
             lambda_mom = lambda_mom, lambda_emv = lambda_emv)
}

# (a)-(c) Muestra original. (d) Repetición con n = 10 y n = 1000.
resultados_14 <- rbind(
  analizar_exponencial(100,  lambda, salida_p2),
  analizar_exponencial(10,   lambda, salida_p2),
  analizar_exponencial(1000, lambda, salida_p2)
)

print(resultados_14, row.names = FALSE)
write.csv(resultados_14, file.path(salida_p2, "ej14_estimaciones.csv"),
          row.names = FALSE)

# ============================================================================
# Práctica 2 | Ejercicio 19 | Estimadores del extremo de una uniforme
# ============================================================================

set.seed(219)
theta0 <- 1
epsilon <- 0.01
K <- 1000
tamanios <- c(10, 100, 500, 1000, 2000, 5000, 10000, 100000)

simular_uniforme <- function(n, theta0, epsilon, K) {
  
  # (i.A-C) Cada columna contiene los dos estimadores de una misma muestra.
  estimaciones <- replicate(K, {
    x <- runif(n, min = 0, max = theta0)
    c(mom = 2 * mean(x), emv = max(x))
  })
  
  pmom <- abs(estimaciones["mom", ] - theta0) < epsilon
  pemv <- abs(estimaciones["emv", ] - theta0) < epsilon
  
  # (i.D) Proporciones de aciertos en las K repeticiones.
  resumen <- data.frame(n = n, p_mom_sim = mean(pmom), p_emv_sim = mean(pemv))
  
  list(estimaciones = estimaciones, pmom = pmom, pemv = pemv,
       resumen = resumen)
}

# (i) Realizar el experimento para n = 10.
sim_10 <- simular_uniforme(10, theta0, epsilon, K)

# Mostrar la primera muestra de la simulación resumida como piden A y B.
primera_repeticion <- data.frame(
  estimador = c("Momentos", "EMV"),
  estimacion = unname(sim_10$estimaciones[, 1]),
  cumple = c(sim_10$pmom[1], sim_10$pemv[1])
)
print(primera_repeticion, row.names = FALSE)

# Vectores de longitud K pedidos en (i.C).
pmom <- sim_10$pmom
pemv <- sim_10$pemv

# (ii) Repetir para los demás tamaños y reunir las probabilidades estimadas.
otros_resultados <- lapply(tamanios[-1], function(n) {
  simular_uniforme(n, theta0, epsilon, K)$resumen
})

resultados_19 <- do.call(rbind, c(list(sim_10$resumen), otros_resultados))

# (iii) Aproximaciones a partir de las distribuciones límite.
n <- resultados_19$n
resultados_19$p_mom_asint <- 2 * pnorm(epsilon * sqrt(3 * n) / theta0) - 1
resultados_19$p_emv_asint <- pexp(n * epsilon, rate = 1 / theta0)

print(resultados_19, digits = 4, row.names = FALSE)

write.csv(primera_repeticion,
          file.path(salida_p2, "ej19_primera_repeticion.csv"),
          row.names = FALSE)
write.csv(resultados_19,
          file.path(salida_p2, "ej19_probabilidades.csv"),
          row.names = FALSE)

# ============================================================================
# Práctica 3 | Ejercicio 11 | Intervalos de confianza para una proporción
# ============================================================================

salida_p3 <- file.path("Resultados", "Practica_3")
dir.create(salida_p3, recursive = TRUE, showWarnings = FALSE)

set.seed(311)
k <- 2000
nivel <- 0.95
z <- qnorm((1 + nivel) / 2)  # Cuantil acumulado 0.975

simular_intervalos <- function(n, p, k, z) {
  
  # Cada columna contiene una muestra de n observaciones Bernoulli(p).
  muestras <- matrix(rbinom(n * k, size = 1, prob = p),
                     nrow = n, ncol = k)
  p_hat <- colMeans(muestras)
  
  # Método 1: sustituir p por la proporción muestral en la varianza.
  margen_wald <- z * sqrt(p_hat * (1 - p_hat) / n)
  inf_wald <- p_hat - margen_wald
  sup_wald <- p_hat + margen_wald
  
  # Método 2: resolver n * (p_hat - p)^2 <= z^2 * p * (1 - p).
  denominador <- 1 + z^2 / n
  centro_wilson <- (p_hat + z^2 / (2 * n)) / denominador
  margen_wilson <- (z / denominador) *
    sqrt(p_hat * (1 - p_hat) / n + z^2 / (4 * n^2))
  
  inf_wilson <- centro_wilson - margen_wilson
  sup_wilson <- centro_wilson + margen_wilson
  
  # Una fila por muestra. El indicador vale 1 si el intervalo contiene a p.
  data.frame(
    n = n,
    p = p,
    repeticion = seq_len(k),
    p_hat = p_hat,
    inf_wald = inf_wald,
    sup_wald = sup_wald,
    longitud_wald = sup_wald - inf_wald,
    cubre_wald = as.integer(inf_wald <= p & p <= sup_wald),
    inf_wilson = inf_wilson,
    sup_wilson = sup_wilson,
    longitud_wilson = sup_wilson - inf_wilson,
    cubre_wilson = as.integer(inf_wilson <= p & p <= sup_wilson)
  )
}

# Generar las 2000 muestras para cada una de las seis combinaciones.
combinaciones <- expand.grid(n = c(20, 50, 100), p = c(0.10, 0.50))

simulaciones <- lapply(seq_len(nrow(combinaciones)), function(i) {
  simular_intervalos(n = combinaciones$n[i], p = combinaciones$p[i],
                     k = k, z = z)
})

detalle_11 <- do.call(rbind, simulaciones)

# (a) La media de las longitudes estima la longitud esperada.
# (b) La media de los indicadores 0/1 es el cubrimiento empírico.
resumen_11 <- aggregate(
  cbind(longitud_wald, longitud_wilson, cubre_wald, cubre_wilson) ~ n + p,
  data = detalle_11,
  FUN = mean
)

names(resumen_11) <- c("n", "p",
                       "longitud_media_wald", "longitud_media_wilson",
                       "cubrimiento_wald", "cubrimiento_wilson")

print(resumen_11, digits = 5, row.names = FALSE)

write.csv(detalle_11, file.path(salida_p3, "ej11_detalle.csv"),
          row.names = FALSE)
write.csv(resumen_11, file.path(salida_p3, "ej11_resumen.csv"),
          row.names = FALSE)

# ============================================================================
# Práctica 4 | Ejercicio 2 | Bootstrap paramétrico para una muestra Poisson
# ============================================================================

salida_p4 <- file.path("Resultados", "Practica_4")
dir.create(salida_p4, recursive = TRUE, showWarnings = FALSE)


set.seed(402)
B <- 1000

emisiones <- c(500, 488, 426, 510, 450, 368, 508, 514, 426,
               476, 512, 526, 444, 524, 236)
n <- length(emisiones)

# (a) Estimar lambda a partir del primer y del segundo momento.
estimar_T2 <- function(x) {
  (sqrt(1 + 4 * mean(x^2)) - 1) / 2
}

t1_obs <- mean(emisiones)
t2_obs <- estimar_T2(emisiones)

# (b) Generar B muestras Poisson de tamaño 15 usando T1 observado como tasa.
t1_boot <- replicate(B, {
  x_boot <- rpois(n, lambda = t1_obs)
  mean(x_boot)
})

# (c) Repetir el procedimiento ajustando la tasa con T2.
t2_boot <- replicate(B, {
  x_boot <- rpois(n, lambda = t2_obs)
  estimar_T2(x_boot)
})

# Usaremos el mismo formato para los histogramas de toda la práctica.
graficar_boot <- function(replicas, observado, archivo, titulo, eje_x,
                          cortes = "FD") {
  pdf(file.path(salida_p4, archivo), width = 7, height = 4.8)
  on.exit(dev.off())
  
  hist(replicas, breaks = cortes, col = "#B8D6E5", border = "white",
       main = titulo, xlab = eje_x, ylab = "Frecuencia")
  abline(v = observado, col = "#B35806", lwd = 2)
  legend("topright", legend = "Estimación original",
         col = "#B35806", lwd = 2, bty = "n")
}

graficar_boot(t1_boot, t1_obs, "ej02_T1.pdf",
              "Bootstrap del estimador de primer momento", "Estimación de lambda")
graficar_boot(t2_boot, t2_obs, "ej02_T2.pdf",
              "Bootstrap del estimador de segundo momento", "Estimación de lambda")

resultados_2 <- data.frame(
  estimador = c("T1", "T2"),
  estimacion = c(t1_obs, t2_obs),
  primera_replica = c(t1_boot[1], t2_boot[1]),
  media_boot = c(mean(t1_boot), mean(t2_boot)),
  varianza_boot = c(var(t1_boot), var(t2_boot))
)

# Bajo el modelo Poisson, Var(T1) = lambda / n.
print(resultados_2, row.names = FALSE)
print(c(varianza_T1_por_modelo = t1_obs / n))

write.csv(resultados_2, file.path(salida_p4, "ej02_resumen.csv"),
          row.names = FALSE)


# ============================================================================
# Práctica 4 | Ejercicio 3 | Error estándar de la media y de la mediana
# ============================================================================

set.seed(403)
B <- 1000

datos_3 <- read.table(file.path(carpeta_datos, "datos1.txt"), header = TRUE)
x <- datos_3$x
n <- length(x)

# (a)-(c) En cada remuestra calcular la media y la mediana.
boot_3 <- replicate(B, {
  x_boot <- sample(x, size = n, replace = TRUE)
  c(media = mean(x_boot), mediana = median(x_boot))
})

# (d) Estimar el error estándar mediante el desvío de las B réplicas.
resultados_3 <- data.frame(
  medida = c("Media", "Mediana"),
  estimacion = c(mean(x), median(x)),
  primera_replica = unname(boot_3[, 1]),
  error_estandar = c(sd(boot_3["media", ]), sd(boot_3["mediana", ]))
)

print(resultados_3, row.names = FALSE)
write.csv(resultados_3, file.path(salida_p4, "ej03_resumen.csv"),
          row.names = FALSE)


# ============================================================================
# Práctica 4 | Ejercicio 4 | Probabilidades de un dado
# ============================================================================

set.seed(404)
B <- 5000
nivel <- 0.95

dado <- c(
  2,2,4,6,1,3,1,3,2,4,4,4,4,4,6,3,3,4,1,2,1,6,3,2,3,4,1,1,5,4,1,4,6,
  4,1,2,1,5,4,3,3,1,3,1,6,5,1,3,2,3,6,2,4,2,6,6,5,2,4,4,1,4,3,1,2,1,
  6,1,1,3,1,6,6,1,2,6,1,1,4,5,4,1,5,2,2,1,6,6,1,2,1,3,1,3,3,4,3,3,3,5
)
stopifnot(length(dado) == 100)

# Funciones para los intervalos bootstrap normal y percentil.
ic_normal <- function(estimacion, replicas, nivel = 0.95) {
  z <- qnorm((1 + nivel) / 2)
  margen <- z * sd(replicas)
  c(inferior = estimacion - margen, superior = estimacion + margen)
}

ic_percentil <- function(replicas, nivel = 0.95) {
  alfa <- 1 - nivel
  extremos <- quantile(replicas, probs = c(alfa / 2, 1 - alfa / 2),
                       names = FALSE)
  c(inferior = extremos[1], superior = extremos[2])
}

# (a)-(b) Estimar la probabilidad de obtener un par y la de obtener un cinco.
p_par <- mean(dado %% 2 == 0)
p_cinco <- mean(dado == 5)

boot_4 <- replicate(B, {
  dado_boot <- sample(dado, size = length(dado), replace = TRUE)
  c(par = mean(dado_boot %% 2 == 0), cinco = mean(dado_boot == 5))
})

titas.boot <- boot_4["par", ]
cinco_boot <- boot_4["cinco", ]

# Como n = 100, las proporciones posibles están separadas por 0.01.
# Centramos cada barra en uno de esos valores.
cortes_dado <- function(replicas) {
  conteos <- round(100 * replicas)
  (seq(min(conteos), max(conteos) + 1) - 0.5) / 100
}

graficar_boot(titas.boot, p_par, "ej04_pares.pdf",
              "Probabilidad de obtener un número par", "Proporción de pares",
              cortes = cortes_dado(titas.boot))
graficar_boot(cinco_boot, p_cinco, "ej04_cincos.pdf",
              "Probabilidad de obtener un cinco", "Proporción de cincos",
              cortes = cortes_dado(cinco_boot))

# Calcular ambos intervalos y comprobar si incluyen el valor de un dado equilibrado.
resumir_dado <- function(evento, estimacion, replicas, valor_teorico) {
  limites <- rbind(ic_normal(estimacion, replicas, nivel),
                   ic_percentil(replicas, nivel))
  
  data.frame(
    evento = evento,
    metodo = c("Normal", "Percentil"),
    estimacion = estimacion,
    primera_replica = replicas[1],
    error_estandar = sd(replicas),
    inferior = limites[, "inferior"],
    superior = limites[, "superior"],
    valor_teorico = valor_teorico,
    contiene_valor_teorico = limites[, "inferior"] <= valor_teorico &
      valor_teorico <= limites[, "superior"]
  )
}

resultados_4 <- rbind(
  resumir_dado("Par", p_par, titas.boot, 1/2),
  resumir_dado("Cinco", p_cinco, cinco_boot, 1/6)
)

print(resultados_4, row.names = FALSE)
write.csv(resultados_4, file.path(salida_p4, "ej04_resumen.csv"),
          row.names = FALSE)


# ============================================================================
# Práctica 4 | Ejercicio 5 | Correlación entre precio y millaje de los Mustang
# ============================================================================

set.seed(405)
B <- 5000

if (!requireNamespace("Lock5Data", quietly = TRUE)) {
  install.packages("Lock5Data", repos = "https://cloud.r-project.org")
}

# La guía utiliza la muestra original de 25 autos. En la edición más nueva
# del paquete se llama MustangPrice1e y en las anteriores, MustangPrice.
disponibles <- data(package = "Lock5Data")$results[, "Item"]
nombre <- if ("MustangPrice1e" %in% disponibles) "MustangPrice1e" else "MustangPrice"
data(list = nombre, package = "Lock5Data")
mustang <- get(nombre)
stopifnot(nrow(mustang) == 25)

# (a) Graficar Price contra Miles y calcular la correlación observada.
rho_obs <- cor(mustang$Price, mustang$Miles)

pdf(file.path(salida_p4, "ej05_dispersion.pdf"), width = 7, height = 4.8)
plot(mustang$Miles, mustang$Price, pch = 19, col = "#2166AC",
     main = "Precio y millaje de los Mustang",
     xlab = "Millaje (miles de millas)", ylab = "Precio (miles de dólares)")
dev.off()

# (b)-(c) Remuestrear filas completas para conservar el precio y el millaje
# correspondientes a un mismo auto.
rho_boot <- replicate(B, {
  filas <- sample.int(nrow(mustang), size = nrow(mustang), replace = TRUE)
  cor(mustang$Price[filas], mustang$Miles[filas])
})

graficar_boot(rho_boot, rho_obs, "ej05_correlacion.pdf",
              "Correlación entre precio y millaje", "Correlación en la remuestra")

# (d) Construir el intervalo bootstrap percentil de nivel 0.95.
ic_5 <- ic_percentil(rho_boot, nivel = 0.95)

resultados_5 <- data.frame(
  n = nrow(mustang), correlacion = rho_obs,
  inferior = unname(ic_5[1]), superior = unname(ic_5[2])
)

print(resultados_5, row.names = FALSE)
write.csv(resultados_5, file.path(salida_p4, "ej05_resumen.csv"),
          row.names = FALSE)


# ============================================================================
# Práctica 4 | Ejercicio 6 | Diferencia de medianas de ingresos
# ============================================================================

set.seed(406)
B <- 5000

archivo_eph <- file.path(carpeta_datos, "eph21_3T.csv")

if (!file.exists(archivo_eph)) {
  message("Ejercicio 6 pendiente: falta el CSV de la EPH en ", carpeta_datos)
} else {
  
  encabezado <- readLines(archivo_eph, n = 1, warn = FALSE)
  separador <- if (grepl(";", encabezado, fixed = TRUE)) ";" else ","
  eph <- read.table(archivo_eph, header = TRUE, sep = separador,
                    colClasses = "character", fileEncoding = "UTF-8-BOM")
  stopifnot(all(c("ingresototal", "mujer") %in% names(eph)))

  a_numero <- function(x) as.numeric(sub(",", ".", x, fixed = TRUE))
  ingreso <- a_numero(eph$ingresototal)
  mujer <- a_numero(eph$mujer)

  # El CSV distribuido trae solo ingresototal y mujer. La guía describe
  # ingresototal.conruido como el ingreso más un ruido pequeño que deshace el
  # redondeo y vuelve continua la variable. Si falta, la generamos sumando
  # un ruido U(-0.5, 0.5), es decir, menos de un peso.
  if ("ingresototal.conruido" %in% names(eph)) {
    ingreso_ruido <- a_numero(eph$ingresototal.conruido)
  } else {
    ingreso_ruido <- ingreso + runif(length(ingreso), min = -0.5, max = 0.5)
  }
  
  # (a) Seleccionar a quienes declararon ingresos positivos.
  # Para calcular las medianas usamos la variable con ruido, como pide la guía.
  incluir <- is.finite(ingreso) & ingreso > 0 & is.finite(ingreso_ruido)
  mujeres <- ingreso_ruido[incluir & mujer %in% 1]
  varones <- ingreso_ruido[incluir & mujer %in% 0]
  
  mediana_m <- median(mujeres)
  mediana_v <- median(varones)
  diferencia_obs <- mediana_m - mediana_v
  
  # (b)-(c) Remuestrear dentro de cada grupo, conservando su tamaño.
  diferencias_boot <- replicate(B, {
    m_boot <- sample(mujeres, size = length(mujeres), replace = TRUE)
    v_boot <- sample(varones, size = length(varones), replace = TRUE)
    median(m_boot) - median(v_boot)
  })
  
  graficar_boot(diferencias_boot, diferencia_obs, "ej06_diferencias.pdf",
                "Diferencia de medianas de ingresos",
                "Mediana de mujeres menos mediana de varones (pesos)")
  
  # (d) Obtener los dos intervalos y comprobar si contienen al cero.
  limites_6 <- rbind(ic_normal(diferencia_obs, diferencias_boot),
                     ic_percentil(diferencias_boot))
  
  resultados_6 <- data.frame(
    metodo = c("Normal", "Percentil"),
    n_mujeres = length(mujeres), n_varones = length(varones),
    mediana_mujeres = mediana_m, mediana_varones = mediana_v,
    diferencia = diferencia_obs, primera_replica = diferencias_boot[1], #por que tomamos una muestra sola 
    error_estandar = sd(diferencias_boot),
    inferior = limites_6[, "inferior"], superior = limites_6[, "superior"],
    contiene_cero = limites_6[, "inferior"] <= 0 & 0 <= limites_6[, "superior"]
  )
  
  print(resultados_6, row.names = FALSE)
  write.csv(resultados_6, file.path(salida_p4, "ej06_resumen.csv"),
            row.names = FALSE)
}


# ============================================================================
# Práctica 4 | Ejercicio 7 | Mediana y media del precio de los Mustang
# ============================================================================

set.seed(407)
B <- 5000
precios <- mustang$Price

# (a) Tomar B remuestras de Price y guardar la mediana de cada una.
# (c) Calcular también la media sobre las mismas remuestras para compararlas.
boot_7 <- replicate(B, {
  precios_boot <- sample(precios, size = length(precios), replace = TRUE)
  c(mediana = median(precios_boot), media = mean(precios_boot))
})

medianas_boot <- boot_7["mediana", ]
medias_boot <- boot_7["media", ]

# (b)-(c) Graficar ambas distribuciones bootstrap.
graficar_boot(medianas_boot, median(precios), "ej07_mediana.pdf",
              "Mediana del precio de los Mustang", "Mediana (miles de dólares)")
graficar_boot(medias_boot, mean(precios), "ej07_media.pdf",
              "Media del precio de los Mustang", "Media (miles de dólares)")

# Guardar la frecuencia de cada mediana para interpretar el histograma.
frecuencias_7 <- as.data.frame(table(medianas_boot))
names(frecuencias_7) <- c("mediana", "frecuencia")
frecuencias_7$proporcion <- frecuencias_7$frecuencia / B

resultados_7 <- data.frame(
  medida = c("Mediana", "Media"),
  estimacion = c(median(precios), mean(precios)),
  error_estandar = c(sd(medianas_boot), sd(medias_boot))
)

print(resultados_7, row.names = FALSE)
write.csv(resultados_7, file.path(salida_p4, "ej07_resumen.csv"),
          row.names = FALSE)
write.csv(frecuencias_7, file.path(salida_p4, "ej07_frecuencias_mediana.csv"),
          row.names = FALSE)


# ============================================================================
# Práctica 4 | Ejercicio 8 | Intervalos bootstrap para la mediana
# ============================================================================

# Cada columna representa una remuestra. colMedians permite calcular sus
# medianas de forma eficiente para las 1000 repeticiones del inciso (d).
if (!requireNamespace("matrixStats", quietly = TRUE)) {
  install.packages("matrixStats", repos = "https://cloud.r-project.org")
}

remuestrear_medianas <- function(datos, B) {
  n <- length(datos)
  remuestras <- matrix(sample(datos, size = n * B, replace = TRUE),
                       nrow = n, ncol = B)
  matrixStats::colMedians(remuestras)
}

# (a) Implementar los dos métodos pedidos para la mediana.
boot.metodo.1 <- function(nivel, B, datos) {
  replicas <- remuestrear_medianas(datos, B)
  ic_normal(median(datos), replicas, nivel)
}

boot.metodo.2 <- function(nivel, B, datos) {
  replicas <- remuestrear_medianas(datos, B)
  ic_percentil(replicas, nivel)
}

# (b) Generar una muestra de tamaño 30 y calcular el intervalo normal.
# (e) Aplicar también el método percentil a la misma muestra observada.
set.seed(408)
B <- 2000
nivel <- 0.95
x30 <- rnorm(30, mean = 0, sd = 1)

ejemplo_8 <- rbind(
  Normal = boot.metodo.1(nivel, B, x30),
  Percentil = boot.metodo.2(nivel, B, x30)
)

print(ejemplo_8)
write.csv(data.frame(metodo = rownames(ejemplo_8), mediana = median(x30), ejemplo_8),
          file.path(salida_p4, "ej08_ejemplo_n30.csv"), row.names = FALSE)

# (c)-(e) Para cada n, estimar la longitud media y el cubrimiento empírico.
simular_cubrimiento <- function(n, Nrep, B, nivel) {
  resultados <- replicate(Nrep, {
    x <- rnorm(n, mean = 0, sd = 1)
    replicas <- remuestrear_medianas(x, B)
    
    # Los dos métodos usan la misma muestra y las mismas réplicas bootstrap.
    normal <- ic_normal(median(x), replicas, nivel)
    percentil <- ic_percentil(replicas, nivel)
    
    # La mediana poblacional de una N(0,1) es cero.
    c(longitud_normal = unname(normal[2] - normal[1]),
      cubre_normal = unname(normal[1] <= 0 & 0 <= normal[2]),
      longitud_percentil = unname(percentil[2] - percentil[1]),
      cubre_percentil = unname(percentil[1] <= 0 & 0 <= percentil[2]))
  })
  
  promedios <- rowMeans(resultados)
  
  data.frame(
    n = n,
    longitud_normal = promedios[["longitud_normal"]],
    cubrimiento_normal = promedios[["cubre_normal"]],
    longitud_percentil = promedios[["longitud_percentil"]],
    cubrimiento_percentil = promedios[["cubre_percentil"]]
  )
}

set.seed(409)
Nrep <- 1000
tamanios <- c(30, 50, 100, 1000)

resultados_8 <- do.call(rbind, lapply(tamanios, function(n) {
  message("Ejercicio 8: simulando n = ", n)
  simular_cubrimiento(n, Nrep, B, nivel)
}))

print(resultados_8, digits = 5, row.names = FALSE)
write.csv(resultados_8, file.path(salida_p4, "ej08_resumen.csv"),
          row.names = FALSE)






# ============================================================================
# Práctica 5 | Tests de hipótesis
# ============================================================================

salida_p5 <- file.path("Resultados", "Practica_5")
dir.create(salida_p5, recursive = TRUE, showWarnings = FALSE)

# ============================================================================
# Práctica 5 | Ejercicio 9 | Tests asintóticos para una proporción Bi(1, p)
# ============================================================================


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


# ============================================================================
# Práctica 5 | Ejercicio 12 | Muestreo secuencial ("espiar" datos)
# ============================================================================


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


# ============================================================================
# Práctica 5 | Ejercicio 18 | Distribución del p-valor bajo H0
# ============================================================================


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
  muestra_i    <- rnorm(n, mean = mu0, sd = desv)
  p_valores[i] <- t.test(muestra_i, mu = mu0)$p.value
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


# ============================================================================
# Práctica 5 | Ejercicio 20 | Nacimientos por día de la semana
# ============================================================================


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

# (c) Nivel de psi: rechaza si alguno de los 7 tests individuales rechaza.
# Se estima con las mismas muestras multinomiales simuladas bajo H0.
z_sim <- sqrt(n) * (muestras_mult / n - theta0) / sqrt(theta0 * (1 - theta0))
nivel_psi     <- mean(apply(abs(z_sim) >= z, 2, any))
nivel_psi_bon <- mean(apply(abs(z_sim) >= qnorm(1 - alpha / 14), 2, any))
cat(sprintf("Nivel simulado de psi: %.4f | con nivel individual 0.05/7: %.4f\n",
            nivel_psi, nivel_psi_bon))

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


# ============================================================================
# Práctica 5 | Ejercicio 21 | Solapamiento de IC vs. Test t de 2 muestras
# ============================================================================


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


# ============================================================================
# Práctica 5 | Ejercicio 22 | Test del Signo vs. Test Normal
# ============================================================================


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


# ============================================================================
# Práctica 5 | Ejercicio 23 | Comparación de log(LYVE1) entre diagnósticos
# ============================================================================

# 23a: QQ-plots y boxplots de LYVE1 vs. log(LYVE1)
pdf(file.path(salida_p5, "p5_ej23_qqplots.pdf"), width = 8.5, height = 5.6)
par(mfrow = c(2, 3), mar = c(4, 4, 2.6, 1))
for (g in 1:3) {
  x <- pancreas$LYVE1[pancreas$diagnosis == g]
  qqnorm(x, main = paste("LYVE1 -", etiquetas_diag[g]), cex.main = 0.95,
         pch = 19, cex = 0.6, col = "#2166AC",
         xlab = "Cuantiles teóricos", ylab = "Cuantiles muestrales")
  qqline(x, col = "#B35806", lwd = 2)
}
for (g in 1:3) {
  lx <- pancreas$log_LYVE1[pancreas$diagnosis == g]
  qqnorm(lx, main = paste("log(LYVE1) -", etiquetas_diag[g]), cex.main = 0.95,
         pch = 19, cex = 0.6, col = "#2166AC",
         xlab = "Cuantiles teóricos", ylab = "Cuantiles muestrales")
  qqline(lx, col = "#B35806", lwd = 2)
}
dev.off()

pdf(file.path(salida_p5, "p5_ej23_boxplots.pdf"), width = 8, height = 4.2)
par(mfrow = c(1, 2), mar = c(4.2, 4, 3, 1))
boxplot(LYVE1 ~ diagnosis, data = pancreas, names = c("Diag 1", "Diag 2", "Diag 3"),
        col = "#B8D6E5", main = "Boxplots de LYVE1", xlab = "Diagnosis", ylab = "LYVE1")
boxplot(log_LYVE1 ~ diagnosis, data = pancreas, names = c("Diag 1", "Diag 2", "Diag 3"),
        col = "#B8D6E5", main = "Boxplots de log(LYVE1)", xlab = "Diagnosis", ylab = "log(LYVE1)")
dev.off()

# Resumen numérico por grupo
resumen_grupos <- do.call(rbind, lapply(1:3, function(g) {
  x  <- pancreas$LYVE1[pancreas$diagnosis == g]
  lx <- pancreas$log_LYVE1[pancreas$diagnosis == g]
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
  x <- pancreas$log_LYVE1[pancreas$diagnosis == g1]
  y <- pancreas$log_LYVE1[pancreas$diagnosis == g2]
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


# ============================================================================
# Práctica 6 | Regresión lineal
# ============================================================================

salida_p6 <- file.path("Resultados", "Practica_6")
dir.create(salida_p6, recursive = TRUE, showWarnings = FALSE)

guardar_pdf <- function(archivo, ancho = 7, alto = 4.8) {
  pdf(file.path(salida_p6, archivo), width = ancho, height = alto)
}


# ============================================================================
# Práctica 6 | Ejercicio 7 | Selección de modelos con entrenamiento y testeo
# ============================================================================

credit <- read.csv(file.path(carpeta_datos, "credit.txt"))

# Separar al azar aproximadamente 2/3 de las 400 observaciones para entrenar.
set.seed(607)
n_credit <- nrow(credit)
indices_entrenamiento <- sample(n_credit, size = round(2 * n_credit / 3))
entrenamiento <- credit[indices_entrenamiento, ]
testeo <- credit[-indices_entrenamiento, ]

# Los 8 subconjuntos de {Income, Cards, Age}, incluido el vacío.
candidatas <- c("Income", "Cards", "Age")
subconjuntos <- unlist(lapply(0:3, function(k) combn(candidatas, k, simplify = FALSE)),
                       recursive = FALSE)

# Ajustar con entrenamiento y sumar los errores cuadráticos en testeo.
calcular_W_testeo <- function(variables) {
  derecha <- if (length(variables) == 0) "1" else paste(variables, collapse = " + ")
  formula <- as.formula(paste("Balance ~", derecha))
  ajuste <- lm(formula, data = entrenamiento)
  predicciones <- predict(ajuste, newdata = testeo)
  data.frame(modelo = paste("Balance ~", derecha),
             variables = length(variables),
             W = sum((testeo$Balance - predicciones)^2))
}

resultados_p6_7 <- do.call(rbind, lapply(subconjuntos, calcular_W_testeo))
resultados_p6_7 <- resultados_p6_7[order(resultados_p6_7$W), ]

cat("\nPráctica 6, ejercicio 7: n entrenamiento =", nrow(entrenamiento),
    "| n testeo =", nrow(testeo), "\n")
print(resultados_p6_7, row.names = FALSE)
write.csv(resultados_p6_7, file.path(salida_p6, "ej07_W_testeo.csv"),
          row.names = FALSE)


# ============================================================================
# Práctica 6 | Ejercicio 8 | Validación cruzada "dejando uno afuera"
# ============================================================================

glakes <- read.csv(file.path(carpeta_datos, "glakes.csv"))
glakes <- data.frame(Peso = glakes$Tonnage, Tiempo = glakes$Time)

# Cada modelo se describe con su fórmula y con la transformación que lleva
# la predicción a la escala original del tiempo.
modelos_glakes <- list(
  a = list(formula = Tiempo ~ 0 + Peso, volver = identity),
  b = list(formula = Tiempo ~ Peso, volver = identity),
  c = list(formula = log(Tiempo) ~ I(Peso^0.25), volver = exp),
  d = list(formula = log(Tiempo) ~ I(Peso^0.25) + I(Peso^0.5), volver = exp)
)

# Para cada i se ajusta sin la observación i y se predice su tiempo.
# W suma los cuadrados de esos residuos en la escala original de Tiempo.
validacion_cruzada <- function(formula, datos, respuesta, volver = identity) {
  residuos <- vapply(seq_len(nrow(datos)), function(i) {
    ajuste <- lm(formula, data = datos[-i, ])
    prediccion <- volver(predict(ajuste, newdata = datos[i, , drop = FALSE]))
    datos[[respuesta]][i] - prediccion
  }, numeric(1))
  sum(residuos^2)
}

resultados_p6_8 <- data.frame(
  modelo = c("(a) Tiempo = beta Peso",
             "(b) Tiempo = alfa + beta Peso",
             "(c) log(Tiempo) = alfa + beta Peso^0.25",
             "(d) log(Tiempo) = alfa + beta Peso^0.25 + gamma Peso^0.5"),
  W = vapply(modelos_glakes, function(m)
    validacion_cruzada(m$formula, glakes, "Tiempo", m$volver), numeric(1))
)

cat("\nPráctica 6, ejercicio 8: n =", nrow(glakes), "\n")
print(resultados_p6_8, row.names = FALSE)
write.csv(resultados_p6_8, file.path(salida_p6, "ej08_W_validacion.csv"),
          row.names = FALSE)

guardar_pdf("ej08_glakes.pdf")
plot(glakes$Peso, glakes$Tiempo, pch = 19, col = "#2C6E91",
     xlab = "Peso (toneladas)", ylab = "Tiempo de descarga",
     main = "Ajustes de los cuatro modelos sobre todos los datos")
grilla <- data.frame(Peso = seq(min(glakes$Peso), max(glakes$Peso), length.out = 300))
colores_glakes <- c(a = "#B35806", b = "#7B3294", c = "#1A9850", d = "#D01C8B")
for (m in names(modelos_glakes)) {
  ajuste <- lm(modelos_glakes[[m]]$formula, data = glakes)
  lines(grilla$Peso, modelos_glakes[[m]]$volver(predict(ajuste, newdata = grilla)),
        col = colores_glakes[m], lwd = 2, lty = match(m, names(modelos_glakes)))
}
legend("topleft", legend = paste("Modelo", names(modelos_glakes)),
       col = colores_glakes, lwd = 2, lty = 1:4, bty = "n")
dev.off()


# ============================================================================
# Práctica 6 | Ejercicio 9 | Calor de fraguado del cemento
# ============================================================================

cemento <- read.table(file.path(carpeta_datos, "cemento.txt"), header = TRUE)

# (a) Matriz de correlación de las covariables y de la respuesta.
correlaciones_9 <- cor(cemento)
cat("\nPráctica 6, ejercicio 9 (a): matriz de correlación\n")
print(round(correlaciones_9, 3))
write.csv(round(correlaciones_9, 4), file.path(salida_p6, "ej09_correlaciones.csv"))

# (b) Modelo completo con intercept: tests t individuales y test F global.
ajuste_9_completo <- lm(y ~ x1 + x2 + x3 + x4 + x5, data = cemento)
cat("\nPráctica 6, ejercicio 9 (b): modelo con intercept\n")
print(summary(ajuste_9_completo))

# (c) Las cinco componentes son porcentajes del peso de cada muestra.
suma_componentes <- rowSums(cemento[, paste0("x", 1:5)])
cat("\nPráctica 6, ejercicio 9 (c): suma de las covariables\n")
print(suma_componentes)
print(summary(suma_componentes))

# (d) Modelo sin intercept con las cinco covariables.
ajuste_9_sin_intercept <- lm(y ~ 0 + x1 + x2 + x3 + x4 + x5, data = cemento)
cat("\nPráctica 6, ejercicio 9 (d): modelo sin intercept\n")
print(summary(ajuste_9_sin_intercept))

# (e) Modelo reducido con las covariables significativas del ajuste (d).
p_valores_d <- summary(ajuste_9_sin_intercept)$coefficients[, "Pr(>|t|)"]
significativas_9 <- names(p_valores_d)[p_valores_d < 0.05]
formula_9_reducida <- as.formula(paste("y ~ 0 +", paste(significativas_9, collapse = " + ")))
ajuste_9_reducido <- lm(formula_9_reducida, data = cemento)
cat("\nPráctica 6, ejercicio 9 (e):", deparse(formula_9_reducida), "\n")
print(summary(ajuste_9_reducido))

# (f) Comparar los tres modelos con la validación cruzada del ejercicio 8.
resultados_p6_9 <- data.frame(
  modelo = c("Completo con intercept", "Completo sin intercept",
             paste("Reducido:", deparse(formula_9_reducida))),
  W = c(validacion_cruzada(formula(ajuste_9_completo), cemento, "y"),
        validacion_cruzada(formula(ajuste_9_sin_intercept), cemento, "y"),
        validacion_cruzada(formula_9_reducida, cemento, "y"))
)
cat("\nPráctica 6, ejercicio 9 (f)\n")
print(resultados_p6_9, row.names = FALSE)
write.csv(resultados_p6_9, file.path(salida_p6, "ej09_W_validacion.csv"),
          row.names = FALSE)

# Tabla de coeficientes de los tres ajustes para el informe.
tabla_coeficientes <- function(ajuste, nombre) {
  coeficientes <- summary(ajuste)$coefficients
  data.frame(modelo = nombre, termino = rownames(coeficientes),
             estimacion = coeficientes[, 1], error_estandar = coeficientes[, 2],
             t = coeficientes[, 3], p_valor = coeficientes[, 4], row.names = NULL)
}
write.csv(rbind(tabla_coeficientes(ajuste_9_completo, "completo"),
                tabla_coeficientes(ajuste_9_sin_intercept, "sin_intercept"),
                tabla_coeficientes(ajuste_9_reducido, "reducido")),
          file.path(salida_p6, "ej09_coeficientes.csv"), row.names = FALSE)


# ============================================================================
# Práctica 6 | Ejercicio 10 | Regresión lineal simple con datos simulados
# ============================================================================

experimento_10 <- function(sigma2, etiqueta) {
  n <- 100

  # (a)-(c) Generar x, el error y la respuesta del modelo verdadero.
  x <- rnorm(n, mean = 0, sd = 1)
  epsilon <- rnorm(n, mean = 0, sd = sqrt(sigma2))
  y <- -1 + 0.5 * x + epsilon

  # (e) Ajuste lineal por cuadrados mínimos.
  ajuste_lineal <- lm(y ~ x)
  # (g) Ajuste con término cuadrático.
  ajuste_cuadratico <- lm(y ~ x + I(x^2))

  # (d), (f) y (g) Diagrama de dispersión con las tres curvas.
  guardar_pdf(sprintf("ej10_%s.pdf", etiqueta))
  plot(x, y, pch = 19, col = "#9EBCDA",
       main = bquote(sigma^2 == .(sigma2)), xlab = "x", ylab = "y")
  abline(ajuste_lineal, col = "#B35806", lwd = 2)
  abline(a = -1, b = 0.5, col = "#2C6E91", lwd = 2, lty = 2)
  grilla_x <- seq(min(x), max(x), length.out = 200)
  lines(grilla_x, predict(ajuste_cuadratico, newdata = data.frame(x = grilla_x)),
        col = "#1A9850", lwd = 2, lty = 3)
  legend("topleft", bty = "n", lwd = 2, lty = 1:3,
         col = c("#B35806", "#2C6E91", "#1A9850"),
         legend = c("Recta de cuadrados mínimos", "Recta verdadera",
                    "Ajuste cuadrático"))
  dev.off()

  coef_lineal <- summary(ajuste_lineal)$coefficients
  coef_cuadratico <- summary(ajuste_cuadratico)$coefficients

  data.frame(
    sigma2 = sigma2,
    longitud_y = length(y),
    beta0_hat = coef_lineal[1, 1], p_beta0 = coef_lineal[1, 4],
    beta1_hat = coef_lineal[2, 1], p_beta1 = coef_lineal[2, 4],
    sigma2_hat = summary(ajuste_lineal)$sigma^2,
    R2_lineal = summary(ajuste_lineal)$r.squared,
    beta2_cuadratico = coef_cuadratico[3, 1],
    p_cuadratico = coef_cuadratico[3, 4],
    R2_cuadratico = summary(ajuste_cuadratico)$r.squared
  )
}

# (a)-(g) con sigma^2 = 0.025 y (h) multiplicando la varianza por 10 y por 100.
set.seed(610)
resultados_p6_10 <- rbind(
  experimento_10(0.025, "original"),
  experimento_10(0.25,  "varianza_x10"),
  experimento_10(2.5,   "varianza_x100")
)

cat("\nPráctica 6, ejercicio 10\n")
print(resultados_p6_10, digits = 4, row.names = FALSE)
write.csv(resultados_p6_10, file.path(salida_p6, "ej10_resumen.csv"),
          row.names = FALSE)


# ============================================================================
# Práctica 6 | Ejercicio 11 | Regresión múltiple con dos covariables uniformes
# ============================================================================

experimento_11 <- function(sigma, etiqueta) {
  n <- 100

  # (a) Generar las covariables y la respuesta.
  x1 <- runif(n, 0, 1)
  x2 <- runif(n, 0, 1)
  y <- 2 + 2 * x1 + 0.3 * x2 + rnorm(n, mean = 0, sd = sigma)
  datos <- data.frame(y, x1, x2)

  # (b) Diagramas de dispersión de a pares.
  guardar_pdf(sprintf("ej11_pairs_%s.pdf", etiqueta), ancho = 6, alto = 6)
  pairs(datos, pch = 19, col = "#2C6E91", cex = 0.6,
        main = bquote(sigma == .(sigma)))
  dev.off()

  # (c) Ajuste lineal, significatividad, R^2 y test F global.
  resumen <- summary(lm(y ~ x1 + x2, data = datos))
  coeficientes <- resumen$coefficients
  F_obs <- resumen$fstatistic

  data.frame(
    sigma = sigma,
    beta0_hat = coeficientes[1, 1], p_beta0 = coeficientes[1, 4],
    beta1_hat = coeficientes[2, 1], p_beta1 = coeficientes[2, 4],
    beta2_hat = coeficientes[3, 1], p_beta2 = coeficientes[3, 4],
    R2 = resumen$r.squared,
    F = unname(F_obs["value"]),
    p_F = unname(pf(F_obs["value"], F_obs["numdf"], F_obs["dendf"],
                    lower.tail = FALSE))
  )
}

# (a)-(c) con sigma = 1 y (d) con sigma = 0.5 y sigma = 0.25.
set.seed(611)
resultados_p6_11 <- rbind(
  experimento_11(1,    "sigma1"),
  experimento_11(0.5,  "sigma05"),
  experimento_11(0.25, "sigma025")
)

cat("\nPráctica 6, ejercicio 11\n")
print(resultados_p6_11, digits = 4, row.names = FALSE)
write.csv(resultados_p6_11, file.path(salida_p6, "ej11_resumen.csv"),
          row.names = FALSE)


# ============================================================================
# Práctica 6 | Ejercicio 12 | Correlación entre los estimadores de beta
# ============================================================================

# MASS viene con la instalación estándar de R.
generar_12 <- function(n, mu, Sigma) {
  # (a) Covariables normales bivariadas.
  X <- MASS::mvrnorm(n, mu = mu, Sigma = Sigma)
  x1 <- X[, 1]
  x2 <- X[, 2]
  # (b) Respuesta del modelo verdadero.
  y <- 1 + 2 * x1 + 4 * x2 + rnorm(n, mean = 0, sd = 1)
  data.frame(y, x1, x2)
}

# (d) Corr(beta_hat) sale de Var(beta_hat) = sigma^2 (X'X)^{-1}. Como sigma^2
# multiplica a toda la matriz, la correlación depende solo de X.
correlacion_teorica <- function(datos) {
  X <- cbind(1, datos$x1, datos$x2)
  matriz <- solve(crossprod(X))
  correlacion <- cov2cor(matriz)
  c(b0_b1 = correlacion[1, 2], b0_b2 = correlacion[1, 3],
    b1_b2 = correlacion[2, 3])
}

escenario_12 <- function(mu, Sigma, etiqueta, n = 50, Nrep = 1000) {

  # (a)-(c) Una muestra y su ajuste.
  datos <- generar_12(n, mu, Sigma)
  beta_hat <- coef(lm(y ~ x1 + x2, data = datos))

  # (d) Correlaciones estimadas a partir de la matriz de diseño.
  corr_diseno <- correlacion_teorica(datos)

  # (e) Repetir Nrep veces, generando cada vez nuevas covariables y errores.
  coeficientes <- t(replicate(Nrep, coef(lm(y ~ x1 + x2, data = generar_12(n, mu, Sigma)))))
  colnames(coeficientes) <- c("beta0", "beta1", "beta2")

  # (f) Gráfico de a pares y correlaciones muestrales entre las réplicas.
  guardar_pdf(sprintf("ej12_pairs_%s.pdf", etiqueta), ancho = 6, alto = 6)
  pairs(coeficientes, pch = 19, cex = 0.35, col = adjustcolor("#2C6E91", 0.4),
        labels = c(expression(hat(beta)[0]), expression(hat(beta)[1]),
                   expression(hat(beta)[2])),
        main = sprintf("mu = (%g, %g), Cov(X1, X2) = %g", mu[1], mu[2], Sigma[1, 2]))
  dev.off()

  corr_muestral <- cor(coeficientes)

  data.frame(
    escenario = etiqueta, mu1 = mu[1], mu2 = mu[2], cov12 = Sigma[1, 2],
    beta0_hat = beta_hat[[1]], beta1_hat = beta_hat[[2]], beta2_hat = beta_hat[[3]],
    diseno_b0_b1 = corr_diseno[["b0_b1"]], diseno_b0_b2 = corr_diseno[["b0_b2"]],
    diseno_b1_b2 = corr_diseno[["b1_b2"]],
    sim_b0_b1 = corr_muestral[1, 2], sim_b0_b2 = corr_muestral[1, 3],
    sim_b1_b2 = corr_muestral[2, 3]
  )
}

set.seed(612)
Sigma_correlacionada <- matrix(c(1, 0.5, 0.5, 1), nrow = 2)
resultados_p6_12 <- rbind(
  escenario_12(c(1, 2), Sigma_correlacionada, "f"),   # (a)-(f)
  escenario_12(c(5, 2), diag(2), "g"),                # (g)
  escenario_12(c(0, 2), diag(2), "h")                 # (h) opcional
)

cat("\nPráctica 6, ejercicio 12\n")
print(resultados_p6_12, digits = 3, row.names = FALSE)
write.csv(resultados_p6_12, file.path(salida_p6, "ej12_resumen.csv"),
          row.names = FALSE)

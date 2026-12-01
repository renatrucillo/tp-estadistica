# ============================================================================
# Introducción a la Estadística y Ciencia de Datos | Trabajo práctico final
# ============================================================================

# Cómo correrlo: abrimos R con la carpeta que contiene este script como
# directorio de trabajo. Ahí tiene que estar la carpeta "Conjuntos de datos".
# Todo lo que calculamos (tablas y gráficos) se guarda en "Resultados".
# Cada ejercicio fija su propia semilla con set.seed(), así cualquiera que
# corra el script obtiene exactamente los mismos números que el informe.

# Guardamos en una variable el nombre de la carpeta donde están los datos.
carpeta_datos <- "Conjuntos de datos"

# ============================================================================
# Práctica 1 | Estadística descriptiva (cáncer de páncreas)
# ============================================================================

# Armamos la ruta "Resultados/Practica_1" y creamos esa carpeta si no existe.
# (recursive = TRUE crea también "Resultados"; showWarnings = FALSE evita el
# aviso si la carpeta ya estaba creada).
salida_p1 <- file.path("Resultados", "Practica_1")
dir.create(salida_p1, recursive = TRUE, showWarnings = FALSE)

# Leemos los datos del estudio de cáncer de páncreas. Los usamos en la
# Práctica 1 y de nuevo en el Ejercicio 23 de la Práctica 5.
pancreas <- read.csv(file.path(carpeta_datos, "Debernardi.csv"))

# Definimos los nombres y los colores de los tres diagnósticos para usarlos
# en todos los gráficos: 1 = control, 2 = benigno, 3 = cáncer.
etiquetas_diag <- c("1: Control", "2: Benigno", "3: Cáncer (PDAC)")
colores_diag   <- c("#2166AC", "#5AAE61", "#B35806")

# ============================================================================
# Práctica 1 | Ejercicio 1 | Frecuencias de diagnosis
# ============================================================================
# (a) Contamos cuántos pacientes hay en cada diagnóstico (frecuencia absoluta).
frec_abs <- table(pancreas$diagnosis)
# Pasamos los conteos a proporciones: cada conteo dividido por el total (590).
frec_rel <- prop.table(frec_abs)
# Juntamos todo en una tabla con una fila por diagnóstico.
tabla_p1_ej1 <- data.frame(
  diagnosis     = etiquetas_diag,
  frec_absoluta = as.integer(frec_abs),
  frec_relativa = round(as.numeric(frec_rel), 4)
)
# Mostramos la tabla en la consola.
print(tabla_p1_ej1, row.names = FALSE)

# (b) Gráfico de barras de las frecuencias relativas.
# pdf() abre un archivo PDF: todo lo que graficamos a continuación va a ese
# archivo hasta que lo cerramos con dev.off().
pdf(file.path(salida_p1, "p1_ej01_barras.pdf"), width = 6.5, height = 4.5)
# Dibujamos una barra por diagnóstico, con su altura igual a la proporción.
barplot(frec_rel, names.arg = etiquetas_diag, col = "#B8D6E5", border = "white",
        ylim = c(0, 0.45),
        main = "Frecuencia relativa de la variable diagnosis",
        xlab = "Diagnóstico", ylab = "Frecuencia relativa")
# Cerramos el PDF: recién ahí queda guardado.
dev.off()

# ============================================================================
# Práctica 1 | Ejercicio 9 | Distribución de LYVE1 según diagnosis
# ============================================================================
# Agregamos a la tabla una columna nueva con el logaritmo de LYVE1 (inciso e).
pancreas$log_LYVE1 <- log(pancreas$LYVE1)

# 9a: un histograma de LYVE1 para cada diagnóstico.
pdf(file.path(salida_p1, "p1_ej09_hist_lyve1.pdf"), width = 8.5, height = 3.3)
# Dividimos la hoja en 1 fila y 3 columnas, para poner los tres histogramas
# uno al lado del otro (mar ajusta los márgenes de cada gráfico).
par(mfrow = c(1, 3), mar = c(4.2, 4, 2.8, 1))
# Recorremos los diagnósticos g = 1, 2 y 3.
for (g in 1:3) {
  # Nos quedamos con los valores de LYVE1 de los pacientes del grupo g y
  # hacemos su histograma. freq = FALSE dibuja densidad en vez de conteos,
  # así los tres grupos son comparables aunque tengan distinto tamaño.
  hist(pancreas$LYVE1[pancreas$diagnosis == g], freq = FALSE, breaks = 15,
       col = "#B8D6E5", border = "white",
       main = etiquetas_diag[g], xlab = "LYVE1", ylab = "Densidad")
}
dev.off()

# 9e (para el inciso a): lo mismo, pero con el logaritmo de LYVE1.
pdf(file.path(salida_p1, "p1_ej09_hist_log.pdf"), width = 8.5, height = 3.3)
par(mfrow = c(1, 3), mar = c(4.2, 4, 2.8, 1))
for (g in 1:3) {
  hist(pancreas$log_LYVE1[pancreas$diagnosis == g], freq = FALSE, breaks = 15,
       col = "#B8D6E5", border = "white",
       main = etiquetas_diag[g], xlab = "log(LYVE1)", ylab = "Densidad")
}
dev.off()

# 9b: las tres funciones de distribución empíricas (ECDF) en un mismo gráfico.
pdf(file.path(salida_p1, "p1_ej09_ecdf.pdf"), width = 7, height = 4.8)
# ecdf() calcula la distribución empírica del grupo 1 y plot() la dibuja como
# escalera (do.points = FALSE saca los puntos, verticals = TRUE une los saltos).
plot(ecdf(pancreas$LYVE1[pancreas$diagnosis == 1]), do.points = FALSE, verticals = TRUE,
     col = colores_diag[1], lwd = 2, xlim = range(pancreas$LYVE1),
     main = "Funciones de distribución empírica de LYVE1 según diagnosis",
     xlab = "LYVE1", ylab = "Probabilidad acumulada")
# Superponemos las de los grupos 2 y 3 (add = TRUE dibuja sobre el gráfico anterior).
plot(ecdf(pancreas$LYVE1[pancreas$diagnosis == 2]), do.points = FALSE, verticals = TRUE,
     add = TRUE, col = colores_diag[2], lwd = 2)
plot(ecdf(pancreas$LYVE1[pancreas$diagnosis == 3]), do.points = FALSE, verticals = TRUE,
     add = TRUE, col = colores_diag[3], lwd = 2)
# Agregamos la leyenda con el color de cada diagnóstico.
legend("bottomright", legend = etiquetas_diag, col = colores_diag, lwd = 2, bty = "n")
dev.off()

# 9c: boxplots de LYVE1 separados por diagnóstico y por sexo.
pdf(file.path(salida_p1, "p1_ej09_boxplot_sexo.pdf"), width = 7.5, height = 4.8)
par(mar = c(5.5, 4.2, 3, 1))
# La fórmula LYVE1 ~ sex + diagnosis arma una caja por cada combinación de
# sexo y diagnóstico (6 cajas). Pintamos mujeres de celeste y varones de rosa.
boxplot(LYVE1 ~ sex + diagnosis, data = pancreas,
        col = rep(c("#B8D6E5", "#F4CAE4"), 3),
        names = c("1-F", "1-M", "2-F", "2-M", "3-F", "3-M"),
        main = "LYVE1 según diagnóstico y sexo del paciente",
        xlab = "Grupo (Diagnóstico - Sexo)", ylab = "LYVE1")
legend("topleft", legend = c("Mujer (F)", "Varón (M)"),
       fill = c("#B8D6E5", "#F4CAE4"), bty = "n")
dev.off()

# 9d y 9e: densidades estimadas, en escala original (izquierda) y en log (derecha).
pdf(file.path(salida_p1, "p1_ej09_densidades.pdf"), width = 8.5, height = 4.2)
# Dividimos la hoja en dos gráficos, uno al lado del otro.
par(mfrow = c(1, 2), mar = c(4.2, 4, 3, 1))

# density() estima una curva de densidad suave a partir de los datos de cada grupo.
d1 <- density(pancreas$LYVE1[pancreas$diagnosis == 1])
d2 <- density(pancreas$LYVE1[pancreas$diagnosis == 2])
d3 <- density(pancreas$LYVE1[pancreas$diagnosis == 3])
# Dibujamos la del grupo 1, con ejes que alcancen para las tres curvas.
plot(d1, col = colores_diag[1], lwd = 2,
     xlim = range(c(d1$x, d2$x, d3$x)), ylim = c(0, max(d1$y, d2$y, d3$y)),
     main = "Densidades estimadas: LYVE1", xlab = "LYVE1", ylab = "Densidad")
# Agregamos las de los grupos 2 y 3 con otro tipo de línea (lty).
lines(d2, col = colores_diag[2], lwd = 2, lty = 2)
lines(d3, col = colores_diag[3], lwd = 2, lty = 4)
legend("topright", legend = etiquetas_diag, col = colores_diag,
       lwd = 2, lty = c(1, 2, 4), bty = "n", cex = 0.8)

# Repetimos lo mismo con log(LYVE1) para el gráfico de la derecha.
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

# Creamos la carpeta donde guardamos los resultados de la Práctica 2.
salida_p2 <- file.path("Resultados", "Practica_2")
dir.create(salida_p2, recursive = TRUE, showWarnings = FALSE)

# ============================================================================
# Práctica 2 | Ejercicio 14 | Distribución exponencial
# ============================================================================

# Fijamos la semilla para que los números al azar sean siempre los mismos.
set.seed(214)
# Valor verdadero de la tasa con el que generamos los datos.
lambda <- 1

# Armamos una función que hace todo el ejercicio para un tamaño de muestra n.
# La llamamos tres veces más abajo (n = 100, 10 y 1000) en vez de copiar el
# código tres veces.
analizar_exponencial <- function(n, lambda, carpeta) {

  # (a) Generamos n datos de una exponencial con tasa lambda.
  x <- rexp(n, rate = lambda)
  # Calculamos su función de distribución empírica (la "escalera").
  F_empirica <- ecdf(x)

  # (b) Estimamos la tasa por momentos (1 / media) y por máxima verosimilitud
  # (n / suma). Son la misma cuenta escrita de dos formas, así que dan igual.
  lambda_mom <- 1 / mean(x)
  lambda_emv <- n / sum(x)

  # (c) Elegimos hasta dónde llega el eje x: el dato más grande o el punto
  # que acumula el 99 % de la exponencial, lo que sea mayor. Usamos la misma
  # escala en los dos gráficos de esta muestra para poder compararlos.
  limite_x <- max(max(x), qexp(0.99, rate = lambda))

  # Hacemos dos gráficos: "a" (empírica y verdadera) y "c" (las dos anteriores
  # más la exponencial estimada). El bucle repite el código para cada uno.
  for (inciso in c("a", "c")) {
    # Armamos el nombre del archivo, por ejemplo "ej14_n100_a.pdf".
    nombre <- sprintf("ej14_n%d_%s.pdf", n, inciso)
    pdf(file.path(carpeta, nombre), width = 7, height = 4.8)

    # Dibujamos la distribución empírica en gris.
    plot(F_empirica,
         xlim = c(0, limite_x), ylim = c(0, 1),
         verticals = TRUE, do.points = FALSE,
         col = "gray35", lwd = 1.5,
         main = sprintf("Distribución exponencial (n = %d)", n),
         xlab = "x", ylab = "Probabilidad acumulada")

    # Superponemos la acumulada verdadera: pexp() calcula 1 - e^(-lambda x).
    curve(pexp(x, rate = lambda), from = 0, to = limite_x,
          add = TRUE, col = "#2166AC", lwd = 2)

    # Preparamos los textos, colores y tipos de línea de la leyenda.
    etiquetas <- c("Empírica", "Exponencial verdadera")
    colores <- c("gray35", "#2166AC")
    tipos <- c(1, 1)

    # Solo en el gráfico del inciso (c) agregamos la acumulada estimada:
    # la misma fórmula pero con lambda reemplazado por su estimación.
    if (inciso == "c") {
      curve(pexp(x, rate = lambda_emv), from = 0, to = limite_x,
            add = TRUE, col = "#B35806", lwd = 2, lty = 2)

      # Sumamos esta curva a la leyenda.
      etiquetas <- c(etiquetas, "Exponencial estimada")
      colores <- c(colores, "#B35806")
      tipos <- c(tipos, 2)
    }

    legend("bottomright", legend = etiquetas, col = colores,
           lty = tipos, lwd = 2, bty = "n")

    dev.off()
  }

  # Para decir con un número qué estimación está más cerca de la verdadera,
  # calculamos la mayor separación vertical D entre cada curva y la
  # acumulada verdadera (estas cuentas no generan números al azar, así que no
  # cambian ningún otro resultado).

  # Empírica: el error más grande está en algún salto de la escalera. En cada
  # dato ordenado comparamos la verdadera con la altura de la escalera justo
  # antes del salto ((i - 1) / n) y justo después (i / n), y nos quedamos con
  # la mayor diferencia.
  x_ordenado <- sort(x)
  i <- seq_len(n)
  F_verdadera <- pexp(x_ordenado, rate = lambda)
  D_empirica <- max(abs(F_verdadera - (i - 1) / n), abs(F_verdadera - i / n))

  # Paramétrica: la diferencia entre las dos curvas es máxima donde su
  # derivada vale cero, en x* = log(lambda_emv) / (lambda_emv - 1). Evaluamos
  # la distancia en ese punto (si lambda_emv diera exactamente 1, las curvas
  # coincidirían y D sería 0).
  x_estrella <- log(lambda_emv) / (lambda_emv - lambda)
  D_parametrica <- if (lambda_emv == lambda) 0 else
    abs(pexp(x_estrella, rate = lambda_emv) - pexp(x_estrella, rate = lambda))

  # La función devuelve una fila con n, la media, las dos estimaciones y las
  # dos distancias.
  data.frame(n = n, media = mean(x),
             lambda_mom = lambda_mom, lambda_emv = lambda_emv,
             D_empirica = D_empirica, D_parametrica = D_parametrica)
}

# (a) a (c) con la muestra de 100 y (d) repitiendo con n = 10 y n = 1000.
# rbind() junta las tres filas que devuelve la función en una sola tabla.
resultados_14 <- rbind(
  analizar_exponencial(100,  lambda, salida_p2),
  analizar_exponencial(10,   lambda, salida_p2),
  analizar_exponencial(1000, lambda, salida_p2)
)

# Mostramos la tabla y la guardamos como CSV.
print(resultados_14, row.names = FALSE)
write.csv(resultados_14, file.path(salida_p2, "ej14_estimaciones.csv"),
          row.names = FALSE)

# ============================================================================
# Práctica 2 | Ejercicio 19 | Estimadores del extremo de una uniforme
# ============================================================================

set.seed(219)
# Valor verdadero de theta, tolerancia epsilon y cantidad de repeticiones K.
theta0 <- 1
epsilon <- 0.01
K <- 1000
# Tamaños de muestra que pide el inciso (ii).
tamanios <- c(10, 100, 500, 1000, 2000, 5000, 10000, 100000)

# Función que hace la simulación del inciso (i) para un tamaño n dado.
simular_uniforme <- function(n, theta0, epsilon, K) {

  # (A) y (C): repetimos K veces "generar una muestra U(0, theta0) y calcular
  # los dos estimadores". replicate() devuelve una matriz de 2 filas (mom y
  # emv) y K columnas: cada columna es una repetición.
  estimaciones <- replicate(K, {
    x <- runif(n, min = 0, max = theta0)
    c(mom = 2 * mean(x), emv = max(x))
  })

  # (B): para cada repetición vemos si el error fue menor que epsilon.
  # Obtenemos vectores de TRUE/FALSE de largo K.
  pmom <- abs(estimaciones["mom", ] - theta0) < epsilon
  pemv <- abs(estimaciones["emv", ] - theta0) < epsilon

  # (D): el promedio de un vector TRUE/FALSE es la proporción de TRUE.
  # Así estimamos la probabilidad de acertar con error menor que epsilon.
  resumen <- data.frame(n = n, p_mom_sim = mean(pmom), p_emv_sim = mean(pemv))

  # Devolvemos todo junto en una lista para poder usar cada parte después.
  list(estimaciones = estimaciones, pmom = pmom, pemv = pemv,
       resumen = resumen)
}

# (i) Hacemos la simulación con n = 10.
sim_10 <- simular_uniforme(10, theta0, epsilon, K)

# Armamos una tablita con la primera repetición, como piden A y B: el valor
# de cada estimador y si cumplió la condición (TRUE o FALSE).
primera_repeticion <- data.frame(
  estimador = c("Momentos", "EMV"),
  estimacion = unname(sim_10$estimaciones[, 1]),
  cumple = c(sim_10$pmom[1], sim_10$pemv[1])
)
print(primera_repeticion, row.names = FALSE)

# Guardamos los vectores pmom y pemv de largo K que pide (C).
pmom <- sim_10$pmom
pemv <- sim_10$pemv

# (ii) Repetimos la simulación para el resto de los tamaños (tamanios[-1]
# saca el primero, que ya hicimos) y nos quedamos con el resumen de cada uno.
otros_resultados <- lapply(tamanios[-1], function(n) {
  simular_uniforme(n, theta0, epsilon, K)$resumen
})

# Juntamos todas las filas (n = 10 y los demás) en una sola tabla.
resultados_19 <- do.call(rbind, c(list(sim_10$resumen), otros_resultados))

# (iii) Calculamos las mismas probabilidades con las distribuciones límite:
# para momentos usamos la normal, 2 * Phi(epsilon * raíz(3n) / theta) - 1;
# para el EMV la exponencial, 1 - e^(-n * epsilon / theta), que es pexp().
n <- resultados_19$n
resultados_19$p_mom_asint <- 2 * pnorm(epsilon * sqrt(3 * n) / theta0) - 1
resultados_19$p_emv_asint <- pexp(n * epsilon, rate = 1 / theta0)

# Mostramos la tabla final: simuladas y asintóticas, lado a lado.
print(resultados_19, digits = 4, row.names = FALSE)

# Guardamos las dos tablas como CSV.
write.csv(primera_repeticion,
          file.path(salida_p2, "ej19_primera_repeticion.csv"),
          row.names = FALSE)
write.csv(resultados_19,
          file.path(salida_p2, "ej19_probabilidades.csv"),
          row.names = FALSE)

# ============================================================================
# Práctica 3 | Ejercicio 11 | Intervalos de confianza para una proporción
# ============================================================================

# Creamos la carpeta de resultados de la Práctica 3.
salida_p3 <- file.path("Resultados", "Practica_3")
dir.create(salida_p3, recursive = TRUE, showWarnings = FALSE)

set.seed(311)
# Cantidad de muestras por combinación y nivel de confianza.
k <- 2000
nivel <- 0.95
# Calculamos el cuantil de la normal para el 95 %: qnorm(0.975) = 1,96.
# Con la convención de la cátedra (área a la derecha) es z_{0,025}.
z <- qnorm((1 + nivel) / 2)  # Cuantil acumulado 0.975

# Función que genera k muestras de tamaño n y calcula los dos intervalos.
simular_intervalos <- function(n, p, k, z) {

  # Generamos n * k datos Bernoulli(p) (ceros y unos) y los acomodamos en una
  # matriz con n filas y k columnas: cada columna es una muestra.
  muestras <- matrix(rbinom(n * k, size = 1, prob = p),
                     nrow = n, ncol = k)
  # El promedio de cada columna es la proporción muestral p_hat de esa muestra.
  p_hat <- colMeans(muestras)

  # Método 1: reemplazamos p por p_hat en la varianza y armamos
  # p_hat +- z * raíz(p_hat (1 - p_hat) / n).
  # (En las variables lo llamamos "wald", que es el nombre usual de este
  # intervalo, y al Método 2 "wilson". En el informe usamos Método 1 y 2.)
  margen_wald <- z * sqrt(p_hat * (1 - p_hat) / n)
  inf_wald <- p_hat - margen_wald
  sup_wald <- p_hat + margen_wald

  # Método 2: no reemplazamos p. Resolvemos la cuadrática
  # n * (p_hat - p)^2 <= z^2 * p * (1 - p); el intervalo queda entre sus dos
  # raíces, que escribimos como centro +- margen.
  denominador <- 1 + z^2 / n
  centro_wilson <- (p_hat + z^2 / (2 * n)) / denominador
  margen_wilson <- (z / denominador) *
    sqrt(p_hat * (1 - p_hat) / n + z^2 / (4 * n^2))

  inf_wilson <- centro_wilson - margen_wilson
  sup_wilson <- centro_wilson + margen_wilson

  # Devolvemos una tabla con una fila por muestra: los extremos de cada
  # intervalo, su longitud y un indicador que vale 1 si el intervalo contiene
  # al verdadero p y 0 si no (as.integer pasa TRUE/FALSE a 1/0).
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

# Armamos las seis combinaciones de n (20, 50, 100) y p (0,10 y 0,50).
combinaciones <- expand.grid(n = c(20, 50, 100), p = c(0.10, 0.50))

# Para cada combinación (cada fila) corremos la simulación de 2000 muestras.
simulaciones <- lapply(seq_len(nrow(combinaciones)), function(i) {
  simular_intervalos(n = combinaciones$n[i], p = combinaciones$p[i],
                     k = k, z = z)
})

# Juntamos los resultados de las seis combinaciones en una sola tabla.
detalle_11 <- do.call(rbind, simulaciones)

# Para cada combinación de n y p promediamos sobre las 2000 muestras:
# (a) el promedio de las longitudes estima la longitud esperada;
# (b) el promedio de los indicadores 0/1 es el cubrimiento empírico, o sea la
# proporción de intervalos que contuvieron al verdadero p.
resumen_11 <- aggregate(
  cbind(longitud_wald, longitud_wilson, cubre_wald, cubre_wilson) ~ n + p,
  data = detalle_11,
  FUN = mean
)

# Les ponemos nombres más claros a las columnas del resumen.
names(resumen_11) <- c("n", "p",
                       "longitud_media_wald", "longitud_media_wilson",
                       "cubrimiento_wald", "cubrimiento_wilson")

print(resumen_11, digits = 5, row.names = FALSE)

# Guardamos el detalle (una fila por muestra) y el resumen.
write.csv(detalle_11, file.path(salida_p3, "ej11_detalle.csv"),
          row.names = FALSE)
write.csv(resumen_11, file.path(salida_p3, "ej11_resumen.csv"),
          row.names = FALSE)

# ============================================================================
# Práctica 4 | Ejercicio 2 | Bootstrap paramétrico para una muestra Poisson
# ============================================================================
# (El Ejercicio 1 de esta práctica es teórico y no lleva código.)

# Creamos la carpeta de resultados de la Práctica 4.
salida_p4 <- file.path("Resultados", "Practica_4")
dir.create(salida_p4, recursive = TRUE, showWarnings = FALSE)


set.seed(402)
# Cantidad de muestras bootstrap que vamos a generar.
B <- 1000

# Cargamos los 15 conteos de emisiones por minuto que da el enunciado.
emisiones <- c(500, 488, 426, 510, 450, 368, 508, 514, 426,
               476, 512, 526, 444, 524, 236)
n <- length(emisiones)

# (a) Estimador por el segundo momento. Para una Poisson E(X^2) = lambda +
# lambda^2; igualamos eso al promedio de los cuadrados y despejamos lambda
# con la fórmula de la cuadrática (nos quedamos con la raíz positiva).
estimar_T2 <- function(x) {
  (sqrt(1 + 4 * mean(x^2)) - 1) / 2
}

# Calculamos los dos estimadores con los datos observados:
# T1 = la media (primer momento) y T2 = el de segundo momento.
t1_obs <- mean(emisiones)
t2_obs <- estimar_T2(emisiones)

# (b) Bootstrap paramétrico de T1: B veces generamos 15 datos de una Poisson
# con tasa igual a T1 observado (simulamos del modelo ajustado, no
# remuestreamos los datos) y guardamos la media de cada muestra simulada.
t1_boot <- replicate(B, {
  x_boot <- rpois(n, lambda = t1_obs)
  mean(x_boot)
})

# (c) Lo mismo para T2: simulamos con tasa T2 observado y en cada muestra
# volvemos a calcular T2.
t2_boot <- replicate(B, {
  x_boot <- rpois(n, lambda = t2_obs)
  estimar_T2(x_boot)
})

# Armamos una función para hacer todos los histogramas bootstrap de la
# práctica con el mismo formato: histograma de las réplicas y una línea
# vertical en el valor estimado con los datos originales.
graficar_boot <- function(replicas, observado, archivo, titulo, eje_x,
                          cortes = "FD") {
  pdf(file.path(salida_p4, archivo), width = 7, height = 4.8)
  # on.exit() se asegura de cerrar el PDF al terminar la función.
  on.exit(dev.off())

  # Histograma de las réplicas ("FD" elige automáticamente el ancho de las barras).
  hist(replicas, breaks = cortes, col = "#B8D6E5", border = "white",
       main = titulo, xlab = eje_x, ylab = "Frecuencia")
  # Línea vertical en la estimación original.
  abline(v = observado, col = "#B35806", lwd = 2)
  legend("topright", legend = "Estimación original",
         col = "#B35806", lwd = 2, bty = "n")
}

# Graficamos la distribución bootstrap de T1 y la de T2.
graficar_boot(t1_boot, t1_obs, "ej02_T1.pdf",
              "Bootstrap del estimador de primer momento", "Estimación de lambda")
graficar_boot(t2_boot, t2_obs, "ej02_T2.pdf",
              "Bootstrap del estimador de segundo momento", "Estimación de lambda")

# Resumimos: valor observado, primera réplica (la del inciso b), media de las
# réplicas y su varianza, que es la estimación bootstrap de la varianza.
resultados_2 <- data.frame(
  estimador = c("T1", "T2"),
  estimacion = c(t1_obs, t2_obs),
  primera_replica = c(t1_boot[1], t2_boot[1]),
  media_boot = c(mean(t1_boot), mean(t2_boot)),
  varianza_boot = c(var(t1_boot), var(t2_boot))
)

print(resultados_2, row.names = FALSE)
# Para comparar, calculamos la varianza teórica de T1: bajo el modelo Poisson
# Var(media) = lambda / n, y reemplazamos lambda por T1 observado.
print(c(varianza_T1_por_modelo = t1_obs / n))

write.csv(resultados_2, file.path(salida_p4, "ej02_resumen.csv"),
          row.names = FALSE)


# ============================================================================
# Práctica 4 | Ejercicio 3 | Error estándar de la media y de la mediana
# ============================================================================

set.seed(403)
B <- 1000

# Leemos los datos del archivo datos1.txt y nos quedamos con la columna x.
datos_3 <- read.table(file.path(carpeta_datos, "datos1.txt"), header = TRUE)
x <- datos_3$x
n <- length(x)

# (a) a (c) Bootstrap no paramétrico: B veces sacamos n datos al azar CON
# reposición de la muestra original (algunos se repiten y otros no salen) y
# calculamos la media y la mediana de esa remuestra. Queda una matriz de
# 2 filas (media y mediana) y B columnas.
boot_3 <- replicate(B, {
  x_boot <- sample(x, size = n, replace = TRUE)
  c(media = mean(x_boot), mediana = median(x_boot))
})

# (d) El error estándar bootstrap es el desvío de las B réplicas: mide cuánto
# varía cada estimador de una remuestra a otra.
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

# Cargamos las 100 tiradas del dado que da el enunciado.
dado <- c(
  2,2,4,6,1,3,1,3,2,4,4,4,4,4,6,3,3,4,1,2,1,6,3,2,3,4,1,1,5,4,1,4,6,
  4,1,2,1,5,4,3,3,1,3,1,6,5,1,3,2,3,6,2,4,2,6,6,5,2,4,4,1,4,3,1,2,1,
  6,1,1,3,1,6,6,1,2,6,1,1,4,5,4,1,5,2,2,1,6,6,1,2,1,3,1,3,3,4,3,3,3,5
)
# Chequeamos que estén las 100 tiradas; si no, el script se frena con un error.
stopifnot(length(dado) == 100)

# Definimos las dos funciones de intervalos bootstrap que usamos en el resto
# de la práctica.
# IC normal: estimación +- z * desvío de las réplicas (z = qnorm(0.975) = 1,96).
ic_normal <- function(estimacion, replicas, nivel = 0.95) {
  z <- qnorm((1 + nivel) / 2)
  margen <- z * sd(replicas)
  c(inferior = estimacion - margen, superior = estimacion + margen)
}

# IC percentil: los cuantiles 0,025 y 0,975 de las réplicas, o sea el 95 %
# central de los valores bootstrap.
ic_percentil <- function(replicas, nivel = 0.95) {
  alfa <- 1 - nivel
  extremos <- quantile(replicas, probs = c(alfa / 2, 1 - alfa / 2),
                       names = FALSE)
  c(inferior = extremos[1], superior = extremos[2])
}

# (a) y (b) Estimamos las probabilidades con los datos originales:
# dado %% 2 == 0 marca TRUE en las tiradas pares, y la media de esos TRUE es
# la proporción de pares. Lo mismo para la proporción de cincos.
p_par <- mean(dado %% 2 == 0)
p_cinco <- mean(dado == 5)

# Remuestreamos las 100 tiradas con reposición B veces y en cada remuestra
# calculamos la proporción de pares y la de cincos.
boot_4 <- replicate(B, {
  dado_boot <- sample(dado, size = length(dado), replace = TRUE)
  c(par = mean(dado_boot %% 2 == 0), cinco = mean(dado_boot == 5))
})

# Separamos las réplicas de cada evento (titas.boot es el nombre que pide la guía).
titas.boot <- boot_4["par", ]
cinco_boot <- boot_4["cinco", ]

# Como hay 100 tiradas, las proporciones solo pueden valer 0, 0,01, 0,02...
# Armamos los cortes del histograma para que cada barra quede centrada en
# uno de esos valores y no se mezclen dos en la misma barra.
cortes_dado <- function(replicas) {
  conteos <- round(100 * replicas)
  (seq(min(conteos), max(conteos) + 1) - 0.5) / 100
}

# Graficamos las distribuciones bootstrap de las dos proporciones.
graficar_boot(titas.boot, p_par, "ej04_pares.pdf",
              "Probabilidad de obtener un número par", "Proporción de pares",
              cortes = cortes_dado(titas.boot))
graficar_boot(cinco_boot, p_cinco, "ej04_cincos.pdf",
              "Probabilidad de obtener un cinco", "Proporción de cincos",
              cortes = cortes_dado(cinco_boot))

# Función que calcula los dos intervalos para un evento y se fija si
# contienen el valor de un dado equilibrado (1/2 para par, 1/6 para el cinco).
resumir_dado <- function(evento, estimacion, replicas, valor_teorico) {
  # Calculamos los dos intervalos y los apilamos (una fila cada uno).
  limites <- rbind(ic_normal(estimacion, replicas, nivel),
                   ic_percentil(replicas, nivel))

  # Armamos la tabla: una fila por método, con el error estándar, los
  # extremos y si el intervalo contiene al valor teórico (TRUE/FALSE).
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

# Aplicamos la función a los dos eventos y juntamos las tablas.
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

# Los datos de los Mustang vienen en el paquete Lock5Data. Si no está
# instalado, lo instalamos.
if (!requireNamespace("Lock5Data", quietly = TRUE)) {
  install.packages("Lock5Data", repos = "https://cloud.r-project.org")
}

# La guía usa la muestra original de 25 autos. En la versión más nueva del
# paquete esos datos se llaman MustangPrice1e y en las anteriores
# MustangPrice, así que nos fijamos cuál existe y cargamos ese.
disponibles <- data(package = "Lock5Data")$results[, "Item"]
nombre <- if ("MustangPrice1e" %in% disponibles) "MustangPrice1e" else "MustangPrice"
data(list = nombre, package = "Lock5Data")
mustang <- get(nombre)
# Chequeamos que sean los 25 autos.
stopifnot(nrow(mustang) == 25)

# (a) Calculamos la correlación entre precio y millaje con los datos originales.
rho_obs <- cor(mustang$Price, mustang$Miles)

# Gráfico de dispersión: un punto por auto (millaje en x, precio en y).
pdf(file.path(salida_p4, "ej05_dispersion.pdf"), width = 7, height = 4.8)
plot(mustang$Miles, mustang$Price, pch = 19, col = "#2166AC",
     main = "Precio y millaje de los Mustang",
     xlab = "Millaje (miles de millas)", ylab = "Precio (miles de dólares)")
dev.off()

# (b) y (c) Remuestreamos AUTOS completos: elegimos 25 números de fila al azar
# con reposición y tomamos el precio y el millaje de esas mismas filas. Así
# cada auto conserva su par (precio, millaje); si remuestreáramos cada
# variable por separado, romperíamos la relación entre ellas.
rho_boot <- replicate(B, {
  filas <- sample.int(nrow(mustang), size = nrow(mustang), replace = TRUE)
  cor(mustang$Price[filas], mustang$Miles[filas])
})

# Histograma de las 5000 correlaciones bootstrap.
graficar_boot(rho_boot, rho_obs, "ej05_correlacion.pdf",
              "Correlación entre precio y millaje", "Correlación en la remuestra")

# (d) Intervalo percentil de nivel 0,95 para la correlación.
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

# Ruta del archivo de la EPH.
archivo_eph <- file.path(carpeta_datos, "eph21_3T.csv")

# Si el archivo no está, avisamos y salteamos el ejercicio; si está, lo hacemos.
if (!file.exists(archivo_eph)) {
  message("Ejercicio 6 pendiente: falta el CSV de la EPH en ", carpeta_datos)
} else {

  # Leemos la primera línea para ver si las columnas están separadas por ";"
  # o por "," y después leemos el archivo con ese separador. Leemos todo como
  # texto para controlar nosotros la conversión a números.
  encabezado <- readLines(archivo_eph, n = 1, warn = FALSE)
  separador <- if (grepl(";", encabezado, fixed = TRUE)) ";" else ","
  eph <- read.table(archivo_eph, header = TRUE, sep = separador,
                    colClasses = "character", fileEncoding = "UTF-8-BOM")
  # Chequeamos que estén las dos columnas que necesitamos.
  stopifnot(all(c("ingresototal", "mujer") %in% names(eph)))

  # Función para pasar texto a número, aceptando coma decimal (por ejemplo "1,5").
  a_numero <- function(x) as.numeric(sub(",", ".", x, fixed = TRUE))
  ingreso <- a_numero(eph$ingresototal)
  mujer <- a_numero(eph$mujer)

  # El CSV que nos pasaron trae solo ingresototal y mujer. La guía describe
  # ingresototal.conruido como el ingreso más un ruido chico que deshace el
  # redondeo y vuelve continua la variable. Si la columna está, la usamos; si
  # falta, la generamos sumándole a cada ingreso un ruido U(-0,5; 0,5), es
  # decir, menos de un peso.
  if ("ingresototal.conruido" %in% names(eph)) {
    ingreso_ruido <- a_numero(eph$ingresototal.conruido)
  } else {
    ingreso_ruido <- ingreso + runif(length(ingreso), min = -0.5, max = 0.5)
  }

  # (a) Nos quedamos con quienes declararon un ingreso positivo y separamos
  # los ingresos con ruido de mujeres (mujer = 1) y de varones (mujer = 0).
  incluir <- is.finite(ingreso) & ingreso > 0 & is.finite(ingreso_ruido)
  mujeres <- ingreso_ruido[incluir & mujer %in% 1]
  varones <- ingreso_ruido[incluir & mujer %in% 0]

  # Calculamos la mediana de cada grupo y su diferencia (mujeres - varones).
  mediana_m <- median(mujeres)
  mediana_v <- median(varones)
  diferencia_obs <- mediana_m - mediana_v

  # (b) y (c) B veces: remuestreamos con reposición dentro de cada grupo, cada
  # uno con su propio tamaño (21 962 mujeres y 20 386 varones), y guardamos la
  # diferencia de las dos medianas. Queda un vector de 5000 diferencias.
  diferencias_boot <- replicate(B, {
    m_boot <- sample(mujeres, size = length(mujeres), replace = TRUE)
    v_boot <- sample(varones, size = length(varones), replace = TRUE)
    median(m_boot) - median(v_boot)
  })

  # Histograma de las 5000 diferencias bootstrap (inciso c).
  graficar_boot(diferencias_boot, diferencia_obs, "ej06_diferencias.pdf",
                "Diferencia de medianas de ingresos",
                "Mediana de mujeres menos mediana de varones (pesos)")

  # (d) Calculamos los dos intervalos de nivel 0,95.
  limites_6 <- rbind(ic_normal(diferencia_obs, diferencias_boot),
                     ic_percentil(diferencias_boot))

  # Armamos la tabla final. Guardamos la primera réplica porque el inciso (b)
  # pide hacer una sola remuestra y guardar su diferencia; las 5000 juntas son
  # el inciso (c). El error estándar es el desvío de las 5000 diferencias, y
  # contiene_cero nos dice si cada intervalo incluye al 0.
  resultados_6 <- data.frame(
    metodo = c("Normal", "Percentil"),
    n_mujeres = length(mujeres), n_varones = length(varones),
    mediana_mujeres = mediana_m, mediana_varones = mediana_v,
    diferencia = diferencia_obs, primera_replica = diferencias_boot[1],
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
# Usamos los 25 precios de los Mustang que cargamos en el Ejercicio 5.
precios <- mustang$Price

# (a) B veces remuestreamos los precios con reposición y guardamos la mediana.
# (c) En las mismas remuestras calculamos también la media, para comparar.
boot_7 <- replicate(B, {
  precios_boot <- sample(precios, size = length(precios), replace = TRUE)
  c(mediana = median(precios_boot), media = mean(precios_boot))
})

# Separamos las 5000 medianas y las 5000 medias.
medianas_boot <- boot_7["mediana", ]
medias_boot <- boot_7["media", ]

# (b) y (c) Graficamos las dos distribuciones bootstrap.
graficar_boot(medianas_boot, median(precios), "ej07_mediana.pdf",
              "Mediana del precio de los Mustang", "Mediana (miles de dólares)")
graficar_boot(medias_boot, mean(precios), "ej07_media.pdf",
              "Media del precio de los Mustang", "Media (miles de dólares)")

# Contamos cuántas veces salió cada valor de la mediana. Así vemos que toma
# muy pocos valores distintos (siempre es uno de los 25 precios), que es lo
# que explica la forma rara del histograma.
frecuencias_7 <- as.data.frame(table(medianas_boot))
names(frecuencias_7) <- c("mediana", "frecuencia")
frecuencias_7$proporcion <- frecuencias_7$frecuencia / B

# Tabla con la estimación y el error estándar bootstrap de cada medida.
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

# Este ejercicio hace muchísimas remuestras (1000 muestras x 2000 remuestras),
# así que usamos el paquete matrixStats, que calcula las medianas de muchas
# columnas a la vez mucho más rápido. Si no está instalado, lo instalamos.
if (!requireNamespace("matrixStats", quietly = TRUE)) {
  install.packages("matrixStats", repos = "https://cloud.r-project.org")
}

# Función auxiliar: genera B remuestras de los datos y devuelve sus B medianas.
remuestrear_medianas <- function(datos, B) {
  n <- length(datos)
  # Sacamos n * B datos con reposición de una sola vez y los acomodamos en una
  # matriz de n filas y B columnas: cada columna es una remuestra.
  remuestras <- matrix(sample(datos, size = n * B, replace = TRUE),
                       nrow = n, ncol = B)
  # Calculamos la mediana de cada columna.
  matrixStats::colMedians(remuestras)
}

# (a) Las dos funciones que pide el enunciado, con entradas nivel, B y datos.
# Método 1: intervalo bootstrap normal, centrado en la mediana de los datos.
boot.metodo.1 <- function(nivel, B, datos) {
  replicas <- remuestrear_medianas(datos, B)
  ic_normal(median(datos), replicas, nivel)
}

# Método 2: intervalo bootstrap percentil.
boot.metodo.2 <- function(nivel, B, datos) {
  replicas <- remuestrear_medianas(datos, B)
  ic_percentil(replicas, nivel)
}

# (b) Generamos una muestra de tamaño 30 de una N(0, 1) y calculamos el
# intervalo con el método 1. (e) A la misma muestra le aplicamos el método 2.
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

# (c) a (e) Función que, para un tamaño n, repite Nrep veces el experimento y
# estima la longitud promedio y el cubrimiento de los dos intervalos.
simular_cubrimiento <- function(n, Nrep, B, nivel) {
  resultados <- replicate(Nrep, {
    # Generamos una muestra nueva de una N(0, 1) y sus B medianas bootstrap.
    x <- rnorm(n, mean = 0, sd = 1)
    replicas <- remuestrear_medianas(x, B)

    # Calculamos los dos intervalos con la misma muestra y las mismas réplicas,
    # para que la comparación entre métodos sea justa.
    normal <- ic_normal(median(x), replicas, nivel)
    percentil <- ic_percentil(replicas, nivel)

    # Guardamos la longitud de cada intervalo y si contiene a la mediana
    # verdadera, que en una N(0, 1) es 0 (TRUE cuenta como 1 y FALSE como 0).
    c(longitud_normal = unname(normal[2] - normal[1]),
      cubre_normal = unname(normal[1] <= 0 & 0 <= normal[2]),
      longitud_percentil = unname(percentil[2] - percentil[1]),
      cubre_percentil = unname(percentil[1] <= 0 & 0 <= percentil[2]))
  })

  # Promediamos cada fila sobre las Nrep repeticiones: el promedio de las
  # longitudes es la longitud promedio y el de los 0/1 es el cubrimiento empírico.
  promedios <- rowMeans(resultados)

  # Devolvemos una fila de la tabla que pide el enunciado.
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
# (d) Los tamaños de muestra que pide el enunciado.
tamanios <- c(30, 50, 100, 1000)

# Corremos la simulación para cada n (avisamos por consola en cuál va, porque
# tarda varios minutos) y juntamos las filas en la tabla final.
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

# Creamos la carpeta de resultados de la Práctica 5.
salida_p5 <- file.path("Resultados", "Practica_5")
dir.create(salida_p5, recursive = TRUE, showWarnings = FALSE)

# ============================================================================
# Práctica 5 | Ejercicio 9 | Tests asintóticos para una proporción Bi(1, p)
# ============================================================================
# (Los incisos a) a d) son teóricos; acá hacemos e) y f).)

set.seed(509)
# Datos del problema: tamaño de muestra, valor de p bajo H0 y nivel del test.
n     <- 50
p0    <- 0.3
alpha <- 0.05
# Calculamos el valor de corte: qnorm(0.975) = 1,96, que con la convención de
# la cátedra (área a la derecha) es z_{0,025}.
z     <- qnorm(1 - alpha / 2)

# ------------------------------------------------------------------
# Inciso (e): potencia aproximada de los dos tests usando la normal
# ------------------------------------------------------------------

# 1) Test W. No rechazamos cuando |W| < z. Despejando, eso pasa cuando el
#    promedio X_raya queda entre estos dos valores:
#    p0 - z*sqrt(p0*(1-p0)/n) < X_raya < p0 + z*sqrt(p0*(1-p0)/n)
cW_inf <- p0 - z * sqrt(p0 * (1 - p0) / n)
cW_sup <- p0 + z * sqrt(p0 * (1 - p0) / n)

# 2) Test T. No rechazamos cuando |T| < z, que es lo mismo que
#    n*(X_raya - p0)^2 < z^2 * X_raya * (1 - X_raya).
#    Es una cuadrática en X_raya; los dos cortes son sus raíces, que
#    escribimos como centro +- margen.
denom  <- 1 + z^2 / n
centro <- (p0 + z^2 / (2 * n)) / denom
margen <- (z / denom) * sqrt(p0 * (1 - p0) / n + z^2 / (4 * n^2))
cT_inf <- centro - margen
cT_sup <- centro + margen

# Función de potencia aproximada. Si el verdadero valor es p, por el TCL
# X_raya es aproximadamente N(p, p(1-p)/n). La potencia es la probabilidad de
# caer fuera de la zona de no rechazo: P(X_raya <= c_inf) + P(X_raya >= c_sup).
potencia_aprox <- function(p, c_inf, c_sup) {
  desvio_xraya <- sqrt(p * (1 - p) / n)
  pnorm((c_inf - p) / desvio_xraya) + (1 - pnorm((c_sup - p) / desvio_xraya))
}

# Calculamos la potencia de los dos tests en una grilla fina de valores de p.
grilla_p  <- seq(0.01, 0.99, by = 0.005)
pot_W_teo <- potencia_aprox(grilla_p, cW_inf, cW_sup)
pot_T_teo <- potencia_aprox(grilla_p, cT_inf, cT_sup)

# Graficamos las dos curvas de potencia juntas, con líneas de referencia en
# el nivel 0,05 (horizontal) y en p0 = 0,3 (vertical).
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
# Inciso (f): potencia estimada por simulación
# ------------------------------------------------------------------

# Valores de p que pide el enunciado y cantidad de repeticiones para cada uno.
valores_p <- c(0.03, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.97)
Nrep      <- 10000

# Creamos vectores vacíos para ir guardando la potencia simulada de cada test.
pot_W_sim <- numeric(length(valores_p))
pot_T_sim <- numeric(length(valores_p))

# Recorremos cada valor de p.
for (j in seq_along(valores_p)) {
  p_actual   <- valores_p[j]
  # Vectores para anotar, en cada repetición, si cada test rechazó o no.
  rechazos_W <- logical(Nrep)
  rechazos_T <- logical(Nrep)

  # Repetimos Nrep veces: generamos una muestra y aplicamos los dos tests.
  for (rep in 1:Nrep) {
    # Generamos 50 datos Bernoulli(p_actual) y calculamos su promedio.
    muestra <- rbinom(n, size = 1, prob = p_actual)
    x_raya  <- mean(muestra)

    # Calculamos los dos estadísticos. W usa la varianza bajo H0 y T la estima
    # con x_raya. Si x_raya es 0 o 1, el denominador de T da 0, T da infinito
    # y el test rechaza.
    W_obs <- sqrt(n) * (x_raya - p0) / sqrt(p0 * (1 - p0))
    T_obs <- sqrt(n) * (x_raya - p0) / sqrt(x_raya * (1 - x_raya))

    # Anotamos TRUE si el test rechaza (|estadístico| >= z).
    rechazos_W[rep] <- abs(W_obs) >= z
    rechazos_T[rep] <- abs(T_obs) >= z
  }

  # La proporción de rechazos es la potencia simulada en ese valor de p.
  pot_W_sim[j] <- mean(rechazos_W)
  pot_T_sim[j] <- mean(rechazos_T)
}

# Juntamos en una tabla la potencia aproximada y la simulada de los dos tests.
tabla_ej09 <- data.frame(
  p          = valores_p,
  W_aprox    = round(potencia_aprox(valores_p, cW_inf, cW_sup), 4),
  W_simulada = round(pot_W_sim, 4),
  T_aprox    = round(potencia_aprox(valores_p, cT_inf, cT_sup), 4),
  T_simulada = round(pot_T_sim, 4)
)
print(tabla_ej09, row.names = FALSE)
# Mostramos también los cortes de no rechazo de cada test.
cat(sprintf("\nCortes no rechazo W: [%.4f, %.4f]\n", cW_inf, cW_sup))
cat(sprintf("Cortes no rechazo T: [%.4f, %.4f]\n", cT_inf, cT_sup))

# Graficamos la potencia simulada, uniendo con líneas los puntos de la grilla.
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
# Test unilateral: el corte es qnorm(0.95) = 1,645, o sea z_{0,05} con la
# convención de la cátedra.
z_005 <- qnorm(1 - alpha)
Nrep  <- 100000

# Función que simula Nrep veces el procedimiento del científico cuando la
# media verdadera es mu, y devuelve la proporción de veces que rechaza H0.
simular_procedimiento <- function(mu, Nrep) {
  # Vector para anotar si rechazó o no en cada repetición.
  rechazos <- logical(Nrep)

  for (rep in 1:Nrep) {
    # Generamos de entrada las 30 observaciones N(mu, 1) que podría llegar a usar.
    x <- rnorm(30, mean = mu, sd = 1)

    # Paso 1: el científico mira el estadístico con las primeras 20.
    T_20 <- sqrt(20) * mean(x[1:20])

    if (T_20 > z_005) {
      # Si ya supera el corte, rechaza ahí y no sigue juntando datos.
      rechazos[rep] <- TRUE
    } else {
      # Paso 2: si no, junta las 10 restantes y vuelve a testear con las 30.
      T_30 <- sqrt(30) * mean(x[1:30])
      rechazos[rep] <- (T_30 > z_005)
    }
  }

  # La proporción de rechazos estima la probabilidad de rechazar con ese mu.
  mean(rechazos)
}

# (a) Con mu = 0 (H0 verdadera), la proporción de rechazos es el nivel real
# del procedimiento. Si fuera cierto lo que dice el científico, daría 0,05.
nivel_empirico <- simular_procedimiento(mu = 0, Nrep = Nrep)
cat(sprintf("Nivel empírico bajo H0 (mu = 0): %.4f\n", nivel_empirico))

# (b) Repetimos para los mu que pide el enunciado (con 10 000 repeticiones
# cada uno). sapply aplica la función a cada valor de mu. Eso da la potencia.
valores_mu   <- c(0.5, 1, 2, 5, 10)
potencia_sim <- sapply(valores_mu, simular_procedimiento, Nrep = 10000)

# Juntamos el nivel y las potencias en una tabla.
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
# En la guía, N(10, 3) quiere decir media 10 y varianza 3, así que el desvío
# es la raíz de 3 (rnorm pide el desvío, no la varianza).
desv <- sqrt(3)

# (a) Generamos una muestra de 25 datos N(10, 3).
# (b) Le aplicamos t.test para H0: mu = 10 y nos quedamos con el p-valor.
muestra_1 <- rnorm(n, mean = mu0, sd = desv)
test_1    <- t.test(muestra_1, mu = mu0)
p_valor_1 <- test_1$p.value
cat(sprintf("Primera muestra: media = %.4f, estadístico t = %.4f, p-valor = %.4f\n",
            mean(muestra_1), test_1$statistic, p_valor_1))

# (c) Repetimos lo mismo 1000 veces y guardamos los 1000 p-valores.
Nrep      <- 1000
p_valores <- numeric(Nrep)

for (i in 1:Nrep) {
  muestra_i    <- rnorm(n, mean = mu0, sd = desv)
  p_valores[i] <- t.test(muestra_i, mu = mu0)$p.value
}

# (d) Histograma de los p-valores en escala de densidad, con una línea
# horizontal en 1, que es la densidad de una Uniforme(0, 1), para comparar.
pdf(file.path(salida_p5, "p5_ej18_d.pdf"), width = 7, height = 4.8)
hist(p_valores, breaks = seq(0, 1, by = 0.1), freq = FALSE,
     col = "#B8D6E5", border = "white",
     main = "Distribución empírica del p-valor bajo H0 (Nrep = 1000)",
     xlab = "p-valor", ylab = "Densidad")
abline(h = 1, col = "#B35806", lwd = 2, lty = 2)
legend("topright", legend = "Densidad Uniforme(0, 1)",
       col = "#B35806", lwd = 2, lty = 2, bty = "n")
dev.off()

# (e) Estimamos la probabilidad de rechazar H0 como la proporción de
# p-valores menores o iguales que el nivel (0,05 y 0,10).
rechazo_005 <- mean(p_valores <= 0.05)
rechazo_010 <- mean(p_valores <= 0.10)
cat(sprintf("Proporción de rechazos a nivel 0.05: %.4f\n", rechazo_005))
cat(sprintf("Proporción de rechazos a nivel 0.10: %.4f\n", rechazo_010))


# ============================================================================
# Práctica 5 | Ejercicio 20 | Nacimientos por día de la semana
# ============================================================================


# Cargamos los conteos de nacimientos de cada día que da el enunciado.
dias   <- c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado", "Domingo")
w_obs  <- c(747, 766, 749, 741, 714, 659, 624)
# El total de nacimientos (5000).
n      <- sum(w_obs)
# Si no hay preferencia por ningún día, cada día tiene probabilidad 1/7.
theta0 <- 1 / 7
alpha  <- 0.05
z      <- qnorm(1 - alpha / 2)

# (a) y (b) Test asintótico para cada día, H0: theta = 1/7.
# Calculamos la proporción observada de cada día y su estadístico Z.
p_gorro <- w_obs / n
z_obs   <- sqrt(n) * (p_gorro - theta0) / sqrt(theta0 * (1 - theta0))
# p-valor bilateral: el doble del área de la normal más allá de |Z|.
p_val   <- 2 * (1 - pnorm(abs(z_obs)))

# Armamos la tabla por día. rechaza_5 indica si rechaza a nivel 0,05 y
# rechaza_bonf si rechaza con la corrección de Bonferroni (nivel 0,05 / 7).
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

# (d) Test del cociente de máxima verosimilitud para la multinomial.
# Bajo H0 esperamos 5000 / 7 nacimientos cada día.
esperados <- rep(n * theta0, 7)
# Estadístico G2 = -2 log(lambda) = 2 * suma de W * log(W / esperado).
G2_obs    <- 2 * sum(w_obs * log(w_obs / esperados))
# Bajo H0, G2 es aproximadamente chi-cuadrado con 6 grados de libertad
# (7 probabilidades que suman 1). Calculamos el corte y el p-valor.
corte_chi <- qchisq(1 - alpha, df = 6)
pval_cmv  <- 1 - pchisq(G2_obs, df = 6)

cat(sprintf("\nEstadístico CMV G2_obs = %.4f | Valor crítico chi2(6, 0.05) = %.4f | p-valor = %.6e\n",
            G2_obs, corte_chi, pval_cmv))

# Para comparar, corremos también el test chi-cuadrado de Pearson que trae R,
# que es asintóticamente equivalente al anterior.
print(chisq.test(w_obs, p = rep(1/7, 7)))

# (e) Simulamos la distribución de G2 bajo H0 (10 000 repeticiones).
set.seed(520)
Nrep <- 10000

# rmultinom genera 10 000 repartos de 5000 nacimientos en 7 días con
# probabilidad 1/7 cada uno. Queda una matriz de 7 filas (días) y 10 000
# columnas: cada columna es un W simulado bajo H0.
muestras_mult <- rmultinom(Nrep, size = n, prob = rep(1/7, 7))

# Calculamos G2 en cada columna (apply con 2 recorre columnas). Usamos solo
# los días con conteo positivo, porque 0 * log(0) se toma como 0.
estadsimu <- apply(muestras_mult, 2, function(w) {
  pos <- w > 0
  2 * sum(w[pos] * log(w[pos] / esperados[pos]))
})

# (c) Nivel del test psi, que rechaza si alguno de los 7 tests individuales
# rechaza. Lo estimamos con las mismas muestras simuladas bajo H0:
# calculamos los 7 Z de cada muestra y vemos en qué proporción de muestras
# alguno (any) supera el corte. Lo hacemos con nivel 0,05 por test y con la
# corrección de Bonferroni (0,05 / 7 por test, que da el corte qnorm(1 - 0,05/14)).
z_sim <- sqrt(n) * (muestras_mult / n - theta0) / sqrt(theta0 * (1 - theta0))
nivel_psi     <- mean(apply(abs(z_sim) >= z, 2, any))
nivel_psi_bon <- mean(apply(abs(z_sim) >= qnorm(1 - alpha / 14), 2, any))
cat(sprintf("Nivel simulado de psi: %.4f | con nivel individual 0.05/7: %.4f\n",
            nivel_psi, nivel_psi_bon))

# (e) El cuantil 0,95 de los G2 simulados es el corte "simulado", que
# comparamos con el de la chi-cuadrado. También estimamos el p-valor como la
# proporción de G2 simulados mayores o iguales que el observado.
cuantil_sim <- quantile(estadsimu, probs = 0.95, names = FALSE)
pval_sim    <- mean(estadsimu >= G2_obs)
cat(sprintf("Cuantil 0.95 simulado = %.4f vs. teórico chi2_6 = %.4f\n", cuantil_sim, corte_chi))
cat(sprintf("p-valor estimado por simulación = %.4f\n", pval_sim))

# Graficamos la densidad estimada de los G2 simulados y encima la densidad
# de la chi-cuadrado con 6 grados de libertad, con los dos cuantiles 0,95.
pdf(file.path(salida_p5, "p5_ej20_e.pdf"), width = 7, height = 4.8)
dens_sim <- density(estadsimu, from = 0)
# Elegimos la altura del eje y para que entren las dos curvas.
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
# (Los incisos a) a c) son teóricos; acá hacemos el experimento numérico d).)


set.seed(521)
# Datos del experimento: tamaños de las dos muestras, media de X, desvío común
# (X ~ N(mu1, 25), o sea desvío 5), nivel, repeticiones y valores de mu2.
n          <- 15
m          <- 15
mu1        <- 1
sigma      <- 5
alpha      <- 0.05
Nrep       <- 10000
valores_mu2 <- c(1, 1.1, 1.5, 2, 3, 4, 5, 6)

# Cuantiles t de Student: con 14 grados de libertad para los intervalos de
# cada muestra y con 28 (15 + 15 - 2) para el test t de dos muestras.
t_ind  <- qt(1 - alpha / 2, df = n - 1)
t_pool <- qt(1 - alpha / 2, df = n + m - 2)

# Vectores para guardar la frecuencia de rechazo de cada test.
pot_phi <- numeric(length(valores_mu2))
pot_psi <- numeric(length(valores_mu2))

# Recorremos los valores de mu2.
for (j in seq_along(valores_mu2)) {
  mu2      <- valores_mu2[j]
  rech_phi <- logical(Nrep)
  rech_psi <- logical(Nrep)

  # Repetimos Nrep veces el experimento.
  for (rep in 1:Nrep) {
    # Generamos las dos muestras independientes.
    x <- rnorm(n, mean = mu1, sd = sigma)
    y <- rnorm(m, mean = mu2, sd = sigma)

    # Calculamos media y desvío de cada muestra.
    x_raya <- mean(x); sx <- sd(x)
    y_raya <- mean(y); sy <- sd(y)

    # Armamos los intervalos de nivel 0,95: IC1 = [a1, a2] para mu1 e
    # IC2 = [b1, b2] para mu2 (media +- t * desvío / raíz de n).
    a1 <- x_raya - t_ind * sx / sqrt(n)
    a2 <- x_raya + t_ind * sx / sqrt(n)
    b1 <- y_raya - t_ind * sy / sqrt(m)
    b2 <- y_raya + t_ind * sy / sqrt(m)

    # Test phi: rechaza si el 0 no está en IC3 = [b1 - a2, b2 - a1], que es
    # lo mismo que decir que IC1 e IC2 no se cruzan.
    rech_phi[rep] <- (b1 - a2 > 0) || (b2 - a1 < 0)

    # Test psi: test t de dos muestras con varianzas iguales. Calculamos la
    # varianza combinada (pooled), el estadístico t y lo comparamos con el corte.
    sp2   <- ((n - 1) * sx^2 + (m - 1) * sy^2) / (n + m - 2)
    t_est <- abs(x_raya - y_raya) / sqrt(sp2 * (1 / n + 1 / m))
    rech_psi[rep] <- (t_est > t_pool)
  }

  # Proporción de rechazos de cada test para este mu2 (con mu2 = 1 es el nivel).
  pot_phi[j] <- mean(rech_phi)
  pot_psi[j] <- mean(rech_psi)
}

# La tabla que pide el enunciado: frecuencia de rechazo de cada test.
cuadro_21 <- data.frame(
  mu2 = valores_mu2,
  phi = round(pot_phi, 4),
  psi = round(pot_psi, 4)
)
print(cuadro_21, row.names = FALSE)

# Graficamos las dos potencias empíricas en función de mu2.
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
# (Acá no simulamos: calculamos las dos potencias con fórmulas y las graficamos.)


# Datos del inciso (c).
n      <- 100
a0     <- 20
sigma0 <- 4
alpha  <- 0.05
z      <- qnorm(1 - alpha / 2)

# Potencia del test normal para la media con varianza conocida, cuando la
# media verdadera es mu1. Es la fórmula exacta P(|Z| >= z) con Z corrida.
potencia_normal <- function(mu1) {
  desplaz <- sqrt(n) * (a0 - mu1) / sigma0
  (1 - pnorm(z + desplaz)) + pnorm(-z + desplaz)
}

# Potencia aproximada (por TCL) del test del signo cuando X ~ N(mu1, sigma0^2).
potencia_signo <- function(mu1) {
  # theta1 = P(X >= a0) cuando la media es mu1 (la fórmula que da la guía).
  theta1 <- 1 - pnorm((a0 - mu1) / sigma0)
  # Desvío de cada indicador T_i, que es Bernoulli(theta1).
  desv   <- sqrt(theta1 * (1 - theta1))
  # Pasamos los cortes del test a la escala estandarizada bajo theta1 y
  # sumamos la probabilidad de rechazar por arriba y por abajo.
  corte_sup <- (z / 2 + sqrt(n) * (0.5 - theta1)) / desv
  corte_inf <- (-z / 2 + sqrt(n) * (0.5 - theta1)) / desv
  (1 - pnorm(corte_sup)) + pnorm(corte_inf)
}

# Valores de mu1 entre 10 y 30 donde evaluamos las dos potencias.
grilla_mu <- seq(10, 30, by = 0.05)

# Graficamos las dos curvas de potencia juntas.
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
# (Usamos la tabla pancreas que cargamos en la Práctica 1, que ya tiene la
# columna log_LYVE1.)

# 23a: QQ-plots normales. Si los puntos siguen la recta, los datos se parecen
# a una normal. Hacemos 6 gráficos: arriba LYVE1 y abajo log(LYVE1), uno por
# diagnóstico.
pdf(file.path(salida_p5, "p5_ej23_qqplots.pdf"), width = 8.5, height = 5.6)
# Dividimos la hoja en 2 filas y 3 columnas.
par(mfrow = c(2, 3), mar = c(4, 4, 2.6, 1))
for (g in 1:3) {
  # Tomamos LYVE1 del grupo g, dibujamos su QQ-plot y la recta de referencia.
  x <- pancreas$LYVE1[pancreas$diagnosis == g]
  qqnorm(x, main = paste("LYVE1 -", etiquetas_diag[g]), cex.main = 0.95,
         pch = 19, cex = 0.6, col = "#2166AC",
         xlab = "Cuantiles teóricos", ylab = "Cuantiles muestrales")
  qqline(x, col = "#B35806", lwd = 2)
}
for (g in 1:3) {
  # Lo mismo con log(LYVE1).
  lx <- pancreas$log_LYVE1[pancreas$diagnosis == g]
  qqnorm(lx, main = paste("log(LYVE1) -", etiquetas_diag[g]), cex.main = 0.95,
         pch = 19, cex = 0.6, col = "#2166AC",
         xlab = "Cuantiles teóricos", ylab = "Cuantiles muestrales")
  qqline(lx, col = "#B35806", lwd = 2)
}
dev.off()

# 23a: boxplots por diagnóstico, de LYVE1 (izquierda) y de log(LYVE1) (derecha).
pdf(file.path(salida_p5, "p5_ej23_boxplots.pdf"), width = 8, height = 4.2)
par(mfrow = c(1, 2), mar = c(4.2, 4, 3, 1))
boxplot(LYVE1 ~ diagnosis, data = pancreas, names = c("Diag 1", "Diag 2", "Diag 3"),
        col = "#B8D6E5", main = "Boxplots de LYVE1", xlab = "Diagnosis", ylab = "LYVE1")
boxplot(log_LYVE1 ~ diagnosis, data = pancreas, names = c("Diag 1", "Diag 2", "Diag 3"),
        col = "#B8D6E5", main = "Boxplots de log(LYVE1)", xlab = "Diagnosis", ylab = "log(LYVE1)")
dev.off()

# Resumen numérico de cada grupo: tamaño, media y mediana de LYVE1 y de su
# logaritmo, y el desvío del logaritmo (para ver que las varianzas difieren).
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

# 23b y 23c: comparamos las medias de log(LYVE1) de a pares. Usamos el test
# asintótico Z para diferencia de medias, que no supone normalidad ni
# varianzas iguales (las n son grandes), y lo verificamos con el test de Welch.
comparar_dos_grupos <- function(g1, g2) {
  # Los log(LYVE1) de cada uno de los dos grupos.
  x <- pancreas$log_LYVE1[pancreas$diagnosis == g1]
  y <- pancreas$log_LYVE1[pancreas$diagnosis == g2]
  # Estadístico Z = diferencia de medias / raíz(s1^2/n1 + s2^2/n2).
  z_est <- (mean(x) - mean(y)) / sqrt(var(x) / length(x) + var(y) / length(y))
  # p-valor bilateral con la normal.
  p_z   <- 2 * (1 - pnorm(abs(z_est)))
  # Test de Welch (t.test con varianzas distintas) para comparar.
  tt    <- t.test(x, y, var.equal = FALSE)
  # Devolvemos una fila con la comparación y sus resultados.
  data.frame(
    comparacion = sprintf("Diag %d vs. Diag %d", g1, g2),
    dif_medias  = round(mean(x) - mean(y), 4),
    estad_t_Z   = round(z_est, 4),
    gl_welch    = round(tt$parameter, 2),
    p_valor_Z   = signif(p_z, 4),
    p_valor_t   = signif(tt$p.value, 4)
  )
}

# Hacemos las tres comparaciones. Para un nivel global de 0,01 comparamos
# cada p-valor con 0,01 / 3 (corrección de Bonferroni).
tabla_tests_23 <- rbind(
  comparar_dos_grupos(1, 2),
  comparar_dos_grupos(1, 3),
  comparar_dos_grupos(2, 3)
)
print(tabla_tests_23, row.names = FALSE)


# ============================================================================
# Práctica 6 | Regresión lineal
# ============================================================================

# Creamos la carpeta de resultados de la Práctica 6.
salida_p6 <- file.path("Resultados", "Practica_6")
dir.create(salida_p6, recursive = TRUE, showWarnings = FALSE)

# Pequeña función para abrir un PDF dentro de esa carpeta sin repetir la ruta.
guardar_pdf <- function(archivo, ancho = 7, alto = 4.8) {
  pdf(file.path(salida_p6, archivo), width = ancho, height = alto)
}


# ============================================================================
# Práctica 6 | Ejercicio 7 | Selección de modelos con entrenamiento y testeo
# ============================================================================

# Leemos los datos de los 400 clientes.
credit <- read.csv(file.path(carpeta_datos, "credit.txt"))

# Separamos al azar unos 2/3 de los clientes para entrenar y el resto para testear.
set.seed(607)
n_credit <- nrow(credit)
# Elegimos al azar 267 números de fila (2/3 de 400) para el entrenamiento.
indices_entrenamiento <- sample(n_credit, size = round(2 * n_credit / 3))
# Esas filas forman el grupo de entrenamiento...
entrenamiento <- credit[indices_entrenamiento, ]
# ... y todas las demás (el signo menos las excluye) el grupo de testeo.
testeo <- credit[-indices_entrenamiento, ]

# Armamos los 8 subconjuntos posibles de {Income, Cards, Age}: el vacío, los
# de una variable, los de dos y el de las tres. combn() da las combinaciones
# de k variables, y unlist() las junta en una sola lista.
candidatas <- c("Income", "Cards", "Age")
subconjuntos <- unlist(lapply(0:3, function(k) combn(candidatas, k, simplify = FALSE)),
                       recursive = FALSE)

# Función que, para un subconjunto de variables, ajusta el modelo con el
# entrenamiento y calcula W en el testeo.
calcular_W_testeo <- function(variables) {
  # Armamos la fórmula como texto, por ejemplo "Balance ~ Income + Age".
  # Si no hay variables, usamos "Balance ~ 1" (solo intercept).
  derecha <- if (length(variables) == 0) "1" else paste(variables, collapse = " + ")
  formula <- as.formula(paste("Balance ~", derecha))
  # Ajustamos por cuadrados mínimos usando SOLO el grupo de entrenamiento.
  ajuste <- lm(formula, data = entrenamiento)
  # Con esos coeficientes predecimos la deuda de los clientes de testeo.
  predicciones <- predict(ajuste, newdata = testeo)
  # W = suma de los errores al cuadrado en el testeo.
  data.frame(modelo = paste("Balance ~", derecha),
             variables = length(variables),
             W = sum((testeo$Balance - predicciones)^2))
}

# Calculamos W para los 8 modelos, los juntamos en una tabla y la ordenamos
# de menor a mayor W: el primero es el modelo que elegimos.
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

# Leemos los datos y renombramos las columnas: Peso (toneladas) y Tiempo.
glakes <- read.csv(file.path(carpeta_datos, "glakes.csv"))
glakes <- data.frame(Peso = glakes$Tonnage, Tiempo = glakes$Time)

# Definimos los cuatro modelos. Para cada uno guardamos su fórmula y la
# función que lleva la predicción a la escala del tiempo: en (a) y (b) no hay
# que transformar nada (identity), y en (c) y (d), como el modelo predice
# log(Tiempo), aplicamos exp() para volver a Tiempo.
# "0 +" saca el intercept, e I(Peso^0.25) le dice a lm que eleve Peso a 0,25.
modelos_glakes <- list(
  a = list(formula = Tiempo ~ 0 + Peso, volver = identity),
  b = list(formula = Tiempo ~ Peso, volver = identity),
  c = list(formula = log(Tiempo) ~ I(Peso^0.25), volver = exp),
  d = list(formula = log(Tiempo) ~ I(Peso^0.25) + I(Peso^0.5), volver = exp)
)

# Validación cruzada dejando uno afuera (también la usamos en el Ejercicio 9).
# Para cada observación i: ajustamos el modelo con todos los datos menos la i,
# predecimos la i, y guardamos el error (valor real - predicción).
# Al final W es la suma de esos errores al cuadrado.
validacion_cruzada <- function(formula, datos, respuesta, volver = identity) {
  # vapply recorre i = 1, ..., n y junta los n errores en un vector.
  residuos <- vapply(seq_len(nrow(datos)), function(i) {
    # Ajustamos sin la fila i (datos[-i, ]).
    ajuste <- lm(formula, data = datos[-i, ])
    # Predecimos la fila i y la pasamos a la escala original.
    prediccion <- volver(predict(ajuste, newdata = datos[i, , drop = FALSE]))
    # Error de predicción de la observación i.
    datos[[respuesta]][i] - prediccion
  }, numeric(1))
  sum(residuos^2)
}

# Calculamos W para cada uno de los cuatro modelos.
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

# Gráfico: los datos y las cuatro curvas ajustadas con todos los datos.
guardar_pdf("ej08_glakes.pdf")
plot(glakes$Peso, glakes$Tiempo, pch = 19, col = "#2C6E91",
     xlab = "Peso (toneladas)", ylab = "Tiempo de descarga",
     main = "Ajustes de los cuatro modelos sobre todos los datos")
# Armamos 300 pesos entre el mínimo y el máximo para dibujar curvas suaves.
grilla <- data.frame(Peso = seq(min(glakes$Peso), max(glakes$Peso), length.out = 300))
colores_glakes <- c(a = "#B35806", b = "#7B3294", c = "#1A9850", d = "#D01C8B")
# Para cada modelo: lo ajustamos con todos los datos, predecimos en la grilla
# (volviendo a la escala del tiempo) y dibujamos la curva.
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

# Leemos los datos: x1 a x5 (porcentajes de cada componente) e y (calor).
cemento <- read.table(file.path(carpeta_datos, "cemento.txt"), header = TRUE)

# (a) Calculamos la correlación entre todas las variables, incluida y.
correlaciones_9 <- cor(cemento)
cat("\nPráctica 6, ejercicio 9 (a): matriz de correlación\n")
print(round(correlaciones_9, 3))
write.csv(round(correlaciones_9, 4), file.path(salida_p6, "ej09_correlaciones.csv"))

# (b) Ajustamos el modelo con las cinco covariables y con intercept.
# summary() muestra los coeficientes con sus tests t, el R^2 y el test F.
ajuste_9_completo <- lm(y ~ x1 + x2 + x3 + x4 + x5, data = cemento)
cat("\nPráctica 6, ejercicio 9 (b): modelo con intercept\n")
print(summary(ajuste_9_completo))

# (c) Sumamos las cinco covariables en cada fila (rowSums). Como son
# porcentajes del peso de cada muestra, vemos que suman casi 100.
suma_componentes <- rowSums(cemento[, paste0("x", 1:5)])
cat("\nPráctica 6, ejercicio 9 (c): suma de las covariables\n")
print(suma_componentes)
print(summary(suma_componentes))

# (d) Ajustamos el modelo con las cinco covariables pero sin intercept ("0 +").
ajuste_9_sin_intercept <- lm(y ~ 0 + x1 + x2 + x3 + x4 + x5, data = cemento)
cat("\nPráctica 6, ejercicio 9 (d): modelo sin intercept\n")
print(summary(ajuste_9_sin_intercept))

# (e) Nos quedamos con las covariables que dieron significativas en (d)
# (p-valor menor que 0,05) y ajustamos un modelo solo con ellas.
p_valores_d <- summary(ajuste_9_sin_intercept)$coefficients[, "Pr(>|t|)"]
significativas_9 <- names(p_valores_d)[p_valores_d < 0.05]
# Armamos la fórmula con esas variables, por ejemplo "y ~ 0 + x2 + x3 + x4".
formula_9_reducida <- as.formula(paste("y ~ 0 +", paste(significativas_9, collapse = " + ")))
ajuste_9_reducido <- lm(formula_9_reducida, data = cemento)
cat("\nPráctica 6, ejercicio 9 (e):", deparse(formula_9_reducida), "\n")
print(summary(ajuste_9_reducido))

# (f) Comparamos los tres modelos con la validación cruzada del Ejercicio 8
# (la misma función). Elegimos el de menor W.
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

# Función que arma una tabla con los coeficientes de un ajuste: estimación,
# error estándar, estadístico t y p-valor. La usamos para guardar los tres
# modelos en un solo CSV (de ahí salen las tablas del informe).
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

# Función que hace los incisos (a) a (g) para una varianza del error sigma2.
# La llamamos tres veces más abajo: con la varianza original, x10 y x100.
experimento_10 <- function(sigma2, etiqueta) {
  n <- 100

  # (a) Generamos 100 valores de x de una N(0, 1).
  x <- rnorm(n, mean = 0, sd = 1)
  # (b) Generamos los errores de una N(0, sigma2). rnorm pide el desvío, así
  # que le pasamos la raíz de la varianza.
  epsilon <- rnorm(n, mean = 0, sd = sqrt(sigma2))
  # (c) Armamos y con el modelo verdadero: beta0 = -1 y beta1 = 0,5.
  y <- -1 + 0.5 * x + epsilon

  # (e) Ajustamos la recta por cuadrados mínimos.
  ajuste_lineal <- lm(y ~ x)
  # (g) Ajustamos también un modelo con término cuadrático. I(x^2) hace que lm
  # use x al cuadrado como una variable más.
  ajuste_cuadratico <- lm(y ~ x + I(x^2))

  # (d), (f) y (g) Diagrama de dispersión con las tres curvas.
  guardar_pdf(sprintf("ej10_%s.pdf", etiqueta))
  plot(x, y, pch = 19, col = "#9EBCDA",
       main = bquote(sigma^2 == .(sigma2)), xlab = "x", ylab = "y")
  # (f) Recta de cuadrados mínimos (naranja) y recta verdadera (azul punteada).
  abline(ajuste_lineal, col = "#B35806", lwd = 2)
  abline(a = -1, b = 0.5, col = "#2C6E91", lwd = 2, lty = 2)
  # (g) Para dibujar la curva cuadrática, predecimos en 200 puntos entre el
  # mínimo y el máximo de x y los unimos con una línea.
  grilla_x <- seq(min(x), max(x), length.out = 200)
  lines(grilla_x, predict(ajuste_cuadratico, newdata = data.frame(x = grilla_x)),
        col = "#1A9850", lwd = 2, lty = 3)
  legend("topleft", bty = "n", lwd = 2, lty = 1:3,
         col = c("#B35806", "#2C6E91", "#1A9850"),
         legend = c("Recta de cuadrados mínimos", "Recta verdadera",
                    "Ajuste cuadrático"))
  dev.off()

  # Sacamos de summary() la tabla de coeficientes de cada ajuste
  # (columna 1 = estimación, columna 4 = p-valor).
  coef_lineal <- summary(ajuste_lineal)$coefficients
  coef_cuadratico <- summary(ajuste_cuadratico)$coefficients

  # Devolvemos una fila con todo lo que pide el enunciado: las estimaciones y
  # sus p-valores, la estimación de sigma^2 (sigma^2 de summary al cuadrado),
  # el R^2, y el coeficiente cuadrático con su p-valor.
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

# (a) a (g) con sigma^2 = 0,025, y (h) con la varianza multiplicada por 10 y por 100.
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

# Función que hace todo el ejercicio para un desvío del error sigma dado.
experimento_11 <- function(sigma, etiqueta) {
  n <- 100

  # (a) Generamos x1 y x2 uniformes en (0, 1) y la respuesta con los
  # coeficientes verdaderos 2, 2 y 0,3 más un error N(0, sigma^2).
  x1 <- runif(n, 0, 1)
  x2 <- runif(n, 0, 1)
  y <- 2 + 2 * x1 + 0.3 * x2 + rnorm(n, mean = 0, sd = sigma)
  datos <- data.frame(y, x1, x2)

  # (b) pairs() hace todos los diagramas de dispersión de a pares (y con x1,
  # y con x2, x1 con x2) en una sola figura.
  guardar_pdf(sprintf("ej11_pairs_%s.pdf", etiqueta), ancho = 6, alto = 6)
  pairs(datos, pch = 19, col = "#2C6E91", cex = 0.6,
        main = bquote(sigma == .(sigma)))
  dev.off()

  # (c) Ajustamos el modelo y sacamos de summary() los coeficientes con sus
  # p-valores, el R^2 y el estadístico F con sus grados de libertad.
  resumen <- summary(lm(y ~ x1 + x2, data = datos))
  coeficientes <- resumen$coefficients
  F_obs <- resumen$fstatistic

  # Devolvemos una fila con los resultados. El p-valor del test F es el área
  # de la distribución F a la derecha del valor observado (lower.tail = FALSE).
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

# (a) a (c) con sigma = 1, y (d) con sigma = 0,5 y sigma = 0,25.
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

# Función que genera un conjunto de datos del ejercicio. Usamos mvrnorm del
# paquete MASS, que viene instalado con R.
generar_12 <- function(n, mu, Sigma) {
  # (a) Generamos n pares (x1, x2) de una normal bivariada con media mu y
  # matriz de covarianza Sigma. Cada fila de X es un par.
  X <- MASS::mvrnorm(n, mu = mu, Sigma = Sigma)
  x1 <- X[, 1]
  x2 <- X[, 2]
  # (b) Armamos la respuesta con el modelo verdadero y errores N(0, 1).
  y <- 1 + 2 * x1 + 4 * x2 + rnorm(n, mean = 0, sd = 1)
  data.frame(y, x1, x2)
}

# (d) Correlaciones entre los beta_hat a partir de la matriz de diseño X.
# Sabemos que Var(beta_hat) = sigma^2 (X'X)^(-1). Como sigma^2 multiplica a
# toda la matriz, al pasar a correlaciones se cancela: alcanza con (X'X)^(-1).
correlacion_teorica <- function(datos) {
  # La matriz de diseño: una columna de unos (intercept), x1 y x2.
  X <- cbind(1, datos$x1, datos$x2)
  # crossprod(X) calcula X'X y solve() la invierte.
  matriz <- solve(crossprod(X))
  # cov2cor() pasa de una matriz de covarianzas a una de correlaciones.
  correlacion <- cov2cor(matriz)
  # Devolvemos las tres correlaciones que nos interesan.
  c(b0_b1 = correlacion[1, 2], b0_b2 = correlacion[1, 3],
    b1_b2 = correlacion[2, 3])
}

# Función que hace todo el ejercicio para un escenario (una media mu y una
# matriz Sigma). La usamos para los incisos (f), (g) y (h).
escenario_12 <- function(mu, Sigma, etiqueta, n = 50, Nrep = 1000) {

  # (a) a (c) Generamos una muestra, ajustamos el modelo y guardamos los tres
  # coeficientes estimados en un vector.
  datos <- generar_12(n, mu, Sigma)
  beta_hat <- coef(lm(y ~ x1 + x2, data = datos))

  # (d) Correlaciones a partir de la matriz de diseño de esa muestra.
  corr_diseno <- correlacion_teorica(datos)

  # (e) Repetimos (a) a (c) Nrep veces, generando cada vez covariables y
  # errores nuevos. replicate da una matriz de 3 x Nrep; con t() la
  # trasponemos para tener una fila por repetición y una columna por coeficiente.
  coeficientes <- t(replicate(Nrep, coef(lm(y ~ x1 + x2, data = generar_12(n, mu, Sigma)))))
  colnames(coeficientes) <- c("beta0", "beta1", "beta2")

  # (f) Graficamos los coeficientes de a pares con pairs() (cada punto es una
  # repetición; adjustcolor los hace semitransparentes porque son 1000).
  guardar_pdf(sprintf("ej12_pairs_%s.pdf", etiqueta), ancho = 6, alto = 6)
  pairs(coeficientes, pch = 19, cex = 0.35, col = adjustcolor("#2C6E91", 0.4),
        labels = c(expression(hat(beta)[0]), expression(hat(beta)[1]),
                   expression(hat(beta)[2])),
        main = sprintf("mu = (%g, %g), Cov(X1, X2) = %g", mu[1], mu[2], Sigma[1, 2]))
  dev.off()

  # (f) Correlación muestral entre los coeficientes de las Nrep repeticiones.
  corr_muestral <- cor(coeficientes)

  # Devolvemos una fila con el escenario, los coeficientes de la primera
  # muestra, las correlaciones por la matriz de diseño y las simuladas.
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
# La matriz de covarianza del inciso (a): unos en la diagonal y 0,5 fuera.
Sigma_correlacionada <- matrix(c(1, 0.5, 0.5, 1), nrow = 2)
# Corremos los tres escenarios: (f) mu = (1, 2) con covariables
# correlacionadas; (g) mu = (5, 2) con Sigma = identidad (diag(2)); y
# (h), opcional, mu = (0, 2) con Sigma = identidad.
resultados_p6_12 <- rbind(
  escenario_12(c(1, 2), Sigma_correlacionada, "f"),
  escenario_12(c(5, 2), diag(2), "g"),
  escenario_12(c(0, 2), diag(2), "h")
)

cat("\nPráctica 6, ejercicio 12\n")
print(resultados_p6_12, digits = 3, row.names = FALSE)
write.csv(resultados_p6_12, file.path(salida_p6, "ej12_resumen.csv"),
          row.names = FALSE)

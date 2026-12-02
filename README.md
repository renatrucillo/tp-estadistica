# TP Final — Introducción a la Estadística y Ciencia de Datos (UBA, 2C 2026)

**Grupo H0:** Santino Corn · Martín Sánchez · Renato Trucillo Biglieri

Versión unificada del trabajo práctico: un solo informe y un solo script de R con todas las prácticas.

**Para la entrega:** [`TP_final_IECD_Grupo_H0.zip`](TP_final_IECD_Grupo_H0.zip) tiene todo junto, listo para mandar: el informe en PDF, el código comentado, los datos que usa y un `LEEME.txt`.

## Ejercicios resueltos

| Práctica | Ejercicios |
|---|---|
| 1. Estadística descriptiva | 1 y 9 (datos de cáncer de páncreas, relacionados con P5 ej. 23) |
| 2. Estimación puntual | 14 y 19 |
| 3. Intervalos de confianza | 11 |
| 4. Bootstrap | 1 a 8 |
| 5. Tests de hipótesis | 9 (con ítem f), 12, 18, 19, 20, 21, 22 y 23 |
| 6. Regresión lineal | 7 a 12 |

## Estructura

```
TP_final.pdf          Informe compilado (para leerlo sin compilar nada)
TP FINAL.R            Script único con todas las prácticas, en orden (P1 → P6)
Conjuntos de datos/   Datos que usa el script
informe/              Fuente LaTeX del informe (para Overleaf)
  main.tex            Archivo principal: P2 y P3, e incluye los demás
  practica1.tex  practica4.tex  practica5.tex  practica6.tex
  graficos/           Todos los gráficos que usa el informe
```

## Cómo correr el código

1. Abrir R (o RStudio) con **la carpeta del repo como directorio de trabajo**.
2. Ejecutar `source("TP FINAL.R", encoding = "UTF-8")`.
3. Los resultados (tablas `.csv` y gráficos `.pdf`) se guardan en `Resultados/Practica_N/`.

Paquetes necesarios: `Lock5Data` (P4 ej. 5 y 7), `matrixStats` (P4 ej. 8) y `MASS` (P6 ej. 12, viene con R). El script instala los dos primeros si faltan. Si R no puede instalarlos en la carpeta del sistema, conviene instalarlos a mano con `install.packages(c("Lock5Data", "matrixStats"))`.

El script está comentado paso a paso, en palabras simples, para poder explicar el código en la defensa. Todo usa semillas fijas, así que se obtienen los mismos números que en el informe. La corrida completa tarda unos 10 minutos; la parte más lenta es P4 ej. 8.

## Cómo compilar el informe

Subir la carpeta `informe/` comprimida en un `.zip` a Overleaf (*New Project → Upload Project*) y compilar `main.tex`.

## Notas

- **P4 ej. 6:** el CSV de la EPH que se distribuyó trae solo `ingresototal` y `mujer`. Como falta `ingresototal.conruido`, el script la genera como el ingreso más un ruido U(−0,5; 0,5), que es lo que describe la guía.
- **P6 ej. 8:** `glakes.csv` tiene 31 cargamentos, aunque la guía menciona 30. Se usaron los 31.
- Los cuantiles se escriben con la convención de la cátedra, con el área a la derecha: z<sub>α</sub>, t<sub>k;α</sub>, χ²<sub>k;α</sub>.

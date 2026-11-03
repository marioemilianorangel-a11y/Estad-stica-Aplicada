---
title: "Tarea: Variables Aleatorias Discretas"
subtitle: "Licenciatura en Economía Industrial"
author: "Mario Emiliano Rangel Alferez"
---

# Distribución Uniforme Discreta

### Ejercicio 1.1

Simular 600 observaciones de $X \sim \text{Uniforme}(\{0, 1, 2, 3, 4\})$ y comparar frecuencias observadas vs. teóricas.

```{r}
set.seed(2026)
n_obs <- 600
valores <- 0:4

# Simulación
muestra_unif <- sample(valores, size = n_obs, replace = TRUE)

# Frecuencias observadas vs teóricas (0.2 * 600 = 120)
tabla_frec <- table(muestra_unif)
tabla_comparativa <- data.frame(
  Valor = valores,
  Frec_Observada = as.numeric(tabla_frec),
  Frec_Teorica = n_obs / length(valores),
  Prob_Observada = as.numeric(tabla_frec) / n_obs,
  Prob_Teorica = 1 / length(valores)
)
print(tabla_comparativa)
```

Para esta prueba generé 600 observaciones distribuidas equitativamente entre los valores del 0 al 4. Teóricamente, a cada resultado le corresponde un total de 120 apariciones. Al observar los datos generados por el algoritmo pseudoaleatorio, los conteos reales oscilan entre `r min(tabla_comparativa$Frec_Observada)` y `r max(tabla_comparativa$Frec_Observada)`. Las discrepancias resultan menores y la proporción observada en cada categoría se mantiene en torno a 0.20, demostrando una aproximación empírica consistente con la teoría de equiprobabilidad.

### Ejercicio 1.2

Verificar el Teorema Central del Límite (TCL) con $k = 1000$ muestras de tamaño $n = 60$ de $X \sim \text{Uniforme}(\{1, 2, \dots, 10\})$.

```{r}
set.seed(2026)
k <- 1000
n <- 60
valores_10 <- 1:10

# Medias teóricas
mu_teorica <- mean(valores_10) # 5.5
var_teorica <- sum((valores_10 - mu_teorica)^2) / length(valores_10) # 8.25
se_teorica <- sqrt(var_teorica / n)

# Generación de medias muestrales
medias_unif <- replicate(k, mean(sample(valores_10, size = n, replace = TRUE)))

# Histograma para verificar normalidad
hist(medias_unif, probability = TRUE, main = "TCL - Uniforme Discreta",
     xlab = "Medias Muestrales", col = "#B5C2B7", border = "white")
curve(dnorm(x, mean = mu_teorica, sd = se_teorica), add = TRUE, col = "#2C3E50", lwd = 2)
```

A pesar de que la variable de origen presenta una distribución uniforme discreta plana (donde cualquier entero del 1 al 10 posee un 10% de probabilidad), la distribución de los promedios muestrales tomados sobre 60 observaciones se transforma cuantitativamente. Al graficar 1,000 estimaciones de la media, el histograma adquiere una clara morfología acampanada que concuerda con la densidad gaussiana calculada teóricamente. La media promedio de los experimentos (`r round(mean(medias_unif), 2)`) coincide con el valor esperado poblacional (5.5).

# Distribuciones Bernoulli y Binomial

### Ejercicio 2.1

$X \sim \text{Binomial}(n=20, p=0.80)$ (Efectividad de medicamento en 20 pacientes).

```{r}
n <- 20
p <- 0.80

# a. Gráfica de la función de probabilidad
x_vals <- 0:20
prob_x <- dbinom(x_vals, size = n, prob = p)
barplot(prob_x, names.arg = x_vals, col = "#7A9A95",
        main = "Función de Probabilidad Binomial(20, 0.80)", xlab = "Éxitos", ylab = "Probabilidad")

# b. Esperanza, Varianza y Desviación Estándar
esp_bin <- n * p
var_bin <- n * p * (1 - p)
sd_bin  <- sqrt(var_bin)
cat("Esperanza:", esp_bin, "\nVarianza:", var_bin, "\nDesv. Estándar:", sd_bin, "\n")

# c. Simulación con 1000 experimentos
set.seed(2026)
sim_bin <- rbinom(1000, size = n, prob = p)
cat("Media simulada:", mean(sim_bin), "\nVarianza simulada:", var(sim_bin), "\n")
```

En un tratamiento aplicado a 20 individuos con una efectividad individual del 80%, el promedio esperado de respuestas favorables es de `r esp_bin` pacientes, con una dispersión estándar teórica de `r round(sd_bin, 2)`. El gráfico de masa de probabilidad muestra un sesgo negativo pronunciado debido a la alta probabilidad de éxito, concentrando la masa entre 14 y 18 éxitos. En la simulación estocástica de 1,000 repeticiones, la media observada fue de `r round(mean(sim_bin), 2)` con una varianza de `r round(var(sim_bin), 2)`, corroborando empíricamente los parámetros analíticos.

### Ejercicio 2.2

Verificar que si $X \sim \text{Bin}(n, p)$ y $Y \sim \text{Bin}(m, p)$, entonces $X + Y \sim \text{Bin}(n + m, p)$.

```{r}
set.seed(2026)
n <- 12; m <- 18; p <- 0.45
N <- 10000

X <- rbinom(N, size = n, prob = p)
Y <- rbinom(N, size = m, prob = p)
Suma_XY <- X + Y

Z_directa <- rbinom(N, size = n + m, prob = p)

# Comparación de medias y varianzas
mean(Suma_XY); mean(Z_directa)
var(Suma_XY); var(Z_directa)
```

Al sumar dos variables binomiales independientes con idéntico parámetro de éxito ($p = 0.45$) pero distintos tamaños muestrales ($n=12, m=18$), se evalúa si su combinación distribuye como un proceso binomial con $n+m=30$ ensayos. Los momentos de la variable construida por suma (`r round(mean(Suma_XY), 2)` en media y `r round(var(Suma_XY), 2)` en varianza) coinciden con los de la simulación directa de 30 ensayos (`r round(mean(Z_directa), 2)` y `r round(var(Z_directa), 2)`). Esta propiedad reproductiva requiere indispensablemente la constancia de $p$ en ambos procesos.

### Ejercicio 2.3

Aproximación Normal a la Binomial ($n = 120, p = 0.35$).

```{r}
n <- 120; p <- 0.35
mu <- n * p
sigma <- sqrt(n * p * (1 - p))

# Verificación de condiciones: np >= 5 y n(1-p) >= 5
cat("np =", n*p, ">= 5 | n(1-p) =", n*(1-p), ">= 5\n")

# Comparación gráfica
x <- 0:120
plot(x, dbinom(x, n, p), type = "h", col = "#4A6572", lwd = 2, main = "Binomial vs Aproximación Normal")
curve(dnorm(x, mean = mu, sd = sigma), add = TRUE, col = "#E07A5F", lwd = 2)
```

La condición de aplicación para la aproximación gaussiana exige que $np \ge 5$ y $n(1-p) \ge 5$. Al evaluar $n=120$ y $p=0.35$, obtenemos valores de 42 y 78 respectivamente, superando ampliamente el umbral. Gráficamente, la función de densidad continua de la normal se ajusta adecuadamente a la estructura discreta de las frecuencias binomiales, facilitando el cálculo de probabilidades acumuladas en muestras grandes.

### Ejercicio 2.4

TCL para medias de una Binomial($10, 0.7$) con $k=1000, n=40$.

```{r}
set.seed(2026)
k <- 1000; n_muestra <- 40
size_b <- 10; prob_b <- 0.7

medias_binom <- replicate(k, mean(rbinom(n_muestra, size = size_b, prob = prob_b)))

hist(medias_binom, probability = TRUE, col = "#D8C3A5", main = "TCL - Binomial")
curve(dnorm(x, mean = size_b * prob_b, sd = sqrt(size_b * prob_b * (1 - prob_b) / n_muestra)),
      add = TRUE, col = "#2B2D42", lwd = 2)
```

Al extraer 1,000 estimaciones muestrales de tamaño $n=40$ sobre una distribución de origen Binomial(10, 0.7), la distribución muestral del promedio exhibe una simetría ajustada a la densidad normal. El centro de masa muestral se ubicó en `r round(mean(medias_binom), 2)`, alineándose con la esperanza matemática teórica ($\mu = 7$).

# Distribución Geométrica

### Ejercicio 3.1

Pieza defectuosa con $p = 0.025$.

```{r}
p <- 0.025

# a. Gráficas de PMF y CDF
x <- 0:150 # Número de fracasos antes del primer éxito
plot(x, dgeom(x, prob = p), type = "h", col = "#6C7A89", main = "PMF Geométrica(0.025)")
plot(x, pgeom(x, prob = p), type = "s", col = "#2C3E50", main = "CDF Geométrica(0.025)")

# b. Esperanza, Varianza y Desviación Estándar
esp_geom <- (1 - p) / p
var_geom <- (1 - p) / (p^2)
sd_geom  <- sqrt(var_geom)

# c. Simulación de 10,000 ensayos
set.seed(2026)
sim_geom <- rgeom(10000, prob = p)
cat("Media Teor:", esp_geom, "| Media Sim:", mean(sim_geom), "\n")

# d. Falta de memoria: P(X >= s + t | X >= s) = P(X >= t)
s <- 12; t <- 6
p_condicional <- mean(sim_geom[sim_geom >= s] >= s + t)
p_teorica     <- mean(sim_geom >= t)
cat("P(X >= 18 | X >= 12):", p_condicional, "| P(X >= 6):", p_teorica, "\n")
```

Para una tasa de fallo por pieza de 2.5%, el número esperado de unidades conformes antes de presenciar la primera tara es de `r esp_geom` unidades (con un promedio simulado de `r round(mean(sim_geom), 2)`). La alta desviación estándar (`r round(sd_geom, 2)`) refleja una fuerte dispersión temporal del primer fallo.

En cuanto a la **propiedad de falta de memoria**, el resultado condicional de observar 6 piezas adicionales sin defecto sabiendo que ya han pasado 12 (`r round(p_condicional, 4)`) equivale al cálculo incondicional desde el origen (`r round(p_teorica, 4)`). La probabilidad puntual de fallo en cada ensayo se mantiene independiente del historial acumulado.

### Ejercicio 3.2

TCL para $k=1000, n=60$ en una Geométrica

```{r}
set.seed(2026)
p <- 0.1
medias_geom <- replicate(1000, mean(rgeom(60, prob = p)))

hist(medias_geom, probability = TRUE, col = "#EAE7DC", main = "TCL - Geométrica")
curve(dnorm(x, mean = (1-p)/p, sd = sqrt((1-p)/(p^2 * 60))), add = TRUE, col = "#E07A5F", lwd = 2)
```

Aunque la distribución geométrica presenta un sesgo a la derecha debido a su naturaleza decreciente, el promedio de 60 observaciones distribuye normalmente en torno al valor teóricos de esperanza ($\mu = 9$). El tamaño de muestra $n=60$ resulta adecuado para contrarrestar el asimetrismo inicial y aplicar la aproximación normal.

# Distribución Binomial Negativa

### Ejercicio 4.1

Función que compara la suma de geométricas con la binomial negativa.

```{r}
compara_geom_nbinom <- function(r, p, n_sim = 10000) {
  # Suma de r geométricas independientes
  mat_geom <- matrix(rgeom(r * n_sim, prob = p), nrow = n_sim, ncol = r)
  suma_geom <- rowSums(mat_geom)

  # Binomial Negativa directa
  directo_nbinom <- rnbinom(n_sim, size = r, prob = p)

  # Gráfico comparativo
  par(mfrow = c(1, 2))
  hist(suma_geom, main = "Suma de Geométricas", col = "#7A9A95", probability = TRUE)
  hist(directo_nbinom, main = "Binomial Negativa Directa", col = "#D8C3A5", probability = TRUE)
  par(mfrow = c(1, 1))
}

# Prueba de la función
compara_geom_nbinom(r = 6, p = 0.35)
```

Se verificó analíticamente y por simulación que la suma de $r$ variables geométricas independientes con tasa de éxito común $p$ es conceptualmente idéntica a una distribución Binomial Negativa de parámetros $r$ y $p$. Al fijar $r = 6$ y $p = 0.35$, las formas funcionales de las densidades muestrales resultantes son concordantes.

### Ejercicio 4.2

TCL para medias muestrales ($k=1000, n=60, r=4, p=0.4$).

```{r}
set.seed(2026)
r <- 4; p <- 0.4
mu_bn <- r * (1 - p) / p
var_bn <- r * (1 - p) / (p^2)

medias_bn <- replicate(1000, mean(rnbinom(60, size = r, prob = p)))

hist(medias_bn, probability = TRUE, col = "#B5C2B7", main = "TCL - Binomial Negativa")
curve(dnorm(x, mean = mu_bn, sd = sqrt(var_bn / 60)), add = TRUE, col = "#2C3E50", lwd = 2)
```

La estimación del promedio en muestras de tamaño $n=60$ para un proceso Binomial Negativo ($r=4, p=0.4$) se ajusta al modelo normal, con una media observada de `r round(mean(medias_bn), 2)` frente a la expectativa analítica de `r mu_bn`.

# Distribución Poisson

### Ejercicio 6.1

TCL para Poisson con $\lambda = 7$.

```{r}
set.seed(2026)
lambda <- 7
medias_poisson <- replicate(1000, mean(rpois(60, lambda = lambda)))

hist(medias_poisson, probability = TRUE, col = "#D8C3A5", main = "TCL - Poisson(7)")
curve(dnorm(x, mean = lambda, sd = sqrt(lambda / 60)), add = TRUE, col = "#4A6572", lwd = 2)
```

La distribución del promedio de 60 realizaciones de una variable Poisson de intensidad $\lambda = 7$ genera un perfil gaussiano simétrico alrededor del parámetro original. La variabilidad del estimador disminuye en función del factor $\frac{\lambda}{n}$.

### Ejercicio 6.2

Verificación de aditividad: $X_1 \sim \text{Poisson}(3.2)$, $X_2 \sim \text{Poisson}(2.5) \implies X_1 + X_2 \sim \text{Poisson}(5.7)$

```{r}
set.seed(2026)
N <- 10000

# a. Generar muestras y sumar
X1 <- rpois(N, lambda = 3.2)
X2 <- rpois(N, lambda = 2.5)
Suma_P <- X1 + X2

# b. Comparar estadísticas con Poisson(5.7)
P_directa <- rpois(N, lambda = 5.7)
cat("Suma X1+X2 -> Media:", mean(Suma_P), "| Var:", var(Suma_P), "\n")
cat("Directa 5.7 -> Media:", mean(P_directa), "| Var:", var(P_directa), "\n")

# c. Extensión a 4 variables Poisson independientes
X3 <- rpois(N, lambda = 1.5)
X4 <- rpois(N, lambda = 2.3)
Suma_4 <- X1 + X2 + X3 + X4 # Lambda total = 3.2 + 2.5 + 1.5 + 2.3 = 9.5
cat("Suma 4 variables -> Media:", mean(Suma_4), "| Var:", var(Suma_4), "\n")
```

Se comprueba la propiedad de aditividad en procesos de Poisson independientes. La combinación de $X_1$ y $X_2$ arroja una media de `r round(mean(Suma_P), 2)` y varianza de `r round(var(Suma_P), 2)`, valores equivalentes a la generación directa con $\lambda_{\text{total}} = 5.7$. De igual modo, la adición de cuatro fuentes de tasa fija genera un proceso con parámetro agregado de $9.5$.

### Ejercicio 6.3 (Problemas de Optimización e Inventario)

Demanda diaria $X \sim \text{Poisson}(\lambda = 9)$.

```{r}
lambda <- 9

# a. Inventario = 14 unidades. Probabilidad de quedarse sin existencias (P(X > 14))
p_agotado_14 <- ppois(14, lambda = lambda, lower.tail = FALSE)
cat("a. P(Quedarse sin stock con 14 unidades):", round(p_agotado_14, 4), "\n")

# b. Unidades para que P(X > k) < 0.05  <=>  P(X <= k) >= 0.95
k_opt_5pct <- qpois(0.95, lambda = lambda)
cat("b. Unidades necesarias para < 5% prob de agotarse:", k_opt_5pct, "\n")

# c. Función de costo esperado diario para un nivel de inventario S
costo_esperado <- function(S, lambda = 9, c_mant = 2.5, c_falt = 18, c_adq = 12) {
  x <- 0:50 # Rango amplio de demanda
  p_x <- dpois(x, lambda = lambda)

  unid_no_vendidas <- pmax(0, S - x)
  ventas_perdidas  <- pmax(0, x - S)

  costo_diario <- (c_adq * S) + (c_mant * unid_no_vendidas) + (c_falt * ventas_perdidas)
  return(sum(costo_diario * p_x))
}

cat("c. Costo esperado con inventario S = 14:", costo_esperado(14), "\n")

# d. Nivel óptimo de inventario que minimiza el costo total
inventarios <- 1:25
costos <- sapply(inventarios, costo_esperado)
s_optimo <- inventarios[which.min(costos)]

cat("d. Nivel óptimo de inventario:", s_optimo, "con un costo esperado de:", min(costos), "\n")

# Gráfica de optimización de costo
plot(inventarios, costos, type = "b", pch = 19, col = "#2C3E50",
     main = "Optimización de Inventario", xlab = "Nivel de Inventario (S)", ylab = "Costo Esperado ($)")
abline(v = s_optimo, col = "#E07A5F", lty = 2)
```

- **a.** Disponiendo de $S = 14$ unidades frente a una demanda esperada de $\lambda = 9$, la probabilidad de rotura de stock ($P(X > 14)$) es del `r round(p_agotado_14 * 100, 2)`%.
- **b.** Garantizar un nivel de servicio del 95% ($P(X > k) < 0.05$) requiere almacenar $k = `r k_opt_5pct`$ unidades.
- **c.** Con un stock fijado en 14 unidades, el costo total esperado por jornada asciende a \$`r round(costo_esperado(14), 2)`.
- **d.** La minimización del costo total esperado sitúa el nivel óptimo de inventario en $S^* = `r s_optimo`$ unidades, generando un costo operativo diario de \$`r round(min(costos), 2)`.

El resultado óptimo del inventario equilibra económicamente la adquisición y el mantenimiento contra la penalización por demanda no atendida, ofreciendo un soporte estocástico directo para la toma de decisiones cuantitativas.

# Conclusión

A lo largo de la práctica se analizaron experimental y analíticamente los comportamientos de las principales distribuciones discretas. Los resultados confirman que:

1. **Robustez del Teorema Central del Límite:** La convergencia gaussiana de las medias muestrales se sostiene de manera consistente independientemente de las características asimétricas o discretas de la distribución original.
2. **Propiedades Estructurales:** Las propiedades de agregación en distribuciones con parámetros compatibles (Poisson y Binomial) simplifican la modelación de sistemas complejos al poder sumar procesos estocásticos elementales.
3. **Aplicación Económica:** La formulación de funciones de costo esperado bajo incertidumbre demuestra que las herramientas de probabilidad son fundamentales para optimizar inventarios y administrar riesgos operativos.
---
title: "Tarea: Estimación por el Método de Momentos"
author: "Mario Emiliano Rangel Alferez"
lang: es
format:
  html:
    toc: false
    theme: cosmo
    code-fold: true
    fig-width: 6
    fig-height: 4
    fontsize: 1.1rem
    grid:
      sidebar-width: 250px
      body-width: 950px
      margin-width: 250px
      gutter-width: 1.5rem
---

```{=html}
<style>
main.content {
text-align: justify}
</style>
```

```{r}
#| include: false

library(tidyverse)
library(knitr)
library(kableExtra)
library(readxl)
library(RColorBrewer)
```

Suponiendo dada una muestra aleatoria de tamaño $n$ para cada una de las siguientes distribuciones realiza lo siguiente:

a) Encuentra el estimador para $\theta$ por el método de momentos.
b) Verifica si es insesgado y/o asintóticamente insesgado.
   
   En este inciso será de utilidad recordar la esperanza de la media muestral:
   
$$E(\overline{X}) = E\left(\frac{1}{n}\sum_{i=1}^n X_i\right) = \frac{1}{n}\sum_{i=1}^n E(X_i) = \frac{1}{n} n E(X) = E(X).$$

c) Calcula la varianza del estimador.

   Es conveniente recordar algunas propiedades de la varianza que se enuncian en la siguiente proposición:

::: {#prp-varianza}

Sean $X$ y $Y$ dos variables aleatorias con varianza finita y sea $c$ una constante, entonces:

1. $Var(c)=0$.
2. $Var(cX) = c^2 Var(X)$.
3. $Var(X+c) = Var(X)$.
4. $Var(X) = E(X^2) - [E(X)]^2$.
5. $Var(X+Y) = Var(X) + Var(Y) + 2Cov(X,Y)$, donde 
$$Cov(X,Y) = E[(X - E(X))(Y - E(Y))]$$ 
es la covarianza entre $X$ y $Y$. Si $X$ y $Y$ son independientes, entonces $Cov(X,Y) = 0$ y por lo tanto $Var(X+Y) = Var(X) + Var(Y)$.

:::

Además, dado que en una muestra aleatoria consideramos variables aleatorias independientes:

$$Var{\overline{X}} = Var\left(\frac{1}{n}\sum_{i=1}^n X_i\right) = \frac{1}{n^2}Var\left(\sum_{i=1}^n X_i\right) = \frac{1}{n^2}\sum_{i=1}^n Var(X_i) = \frac{1}{n^2} n Var(X) = \frac{Var(X)}{n}.$$

d) Calcula el error cuadrático medio (ECM).

e) Elige un valor para $\theta$ y simula una muestra aleatoria de tamaño $n=1000$. Calcula el estimador y para los ejercicios 1 al 4 (distribuciones discretas): genera una muestra aleatoria de tamaño $n=1000$ utilizando el valor estimado del parámetro y compara ambos histogramas. Para los ejercicios 5 al 8 (distribuciones continuas): compara el histograma de los valores simulados con el valor real del parámetro y la función de densidad obtenida con el valor estimado del parámetro.

f) Verifica la convergencia del estimador al aumentar el tamaño cada muestra. Grafica los valores del estimador en función del tamaño de la muestra (puede ser por medio de un boxplot).

::: {#exr-discreta_1}

Para $0 < \theta < 4$, consideramos la función de probabilidad:

\begin{equation}
f(x;\theta) = \begin{cases}
\theta/4 & \text{si } x = 1, \\
1 - \theta/4 & \text{si } x = 2, \\
0 & \text{en otro caso.}
\end{cases}
\end{equation}

::: {.panel-tabset}

## a) Estimador

Calculamos el primer momento poblacional $E(X)$:

\begin{equation}
E(X) = \sum_x x f(x;\theta) = (1)\left(\frac{\theta}{4}\right) + (2)\left(1-\frac{\theta}{4}\right) = 2 - \frac{\theta}{4}
\end{equation}

Al desacoplar e igualar el primer momento muestral $\overline{X}$ a la esperanza teórica:

\begin{equation}
\overline{X} = 2 - \frac{\hat\theta}{4} \implies \hat\theta = 8 - 4\overline{X}
\end{equation}

## b) Insesgamiento

Calculamos la esperanza del estimador lineal:

\begin{equation}
E(\hat\theta) = E(8 - 4\overline{X}) = 8 - 4E(\overline{X}) = 8 - 4\left(2 - \frac{\theta}{4}\right) = \theta
\end{equation}

Debido a que $E(\hat\theta) = \theta$, el estimador es insesgado para cualquier tamaño de muestra $n$ y, en consecuencia, asintóticamente insesgado.

## c) Varianza

Por propiedades operativas de la varianza:

\begin{equation}
Var(\hat\theta) = Var(8 - 4\overline{X}) = (-4)^2 Var(\overline{X}) = 16\frac{Var(X)}{n}
\end{equation}

Calculando previamente el segundo momento $E(X^2)$:

\begin{equation}
E(X^2) = (1)^2\left(\frac{\theta}{4}\right) + (2)^2\left(1-\frac{\theta}{4}\right) = 4 - \frac{3\theta}{4}
\end{equation}

Determinamos $Var(X)$:

\begin{equation}
Var(X) = E(X^2) - [E(X)]^2 = \left(4 - \frac{3\theta}{4}\right) - \left(2 - \frac{\theta}{4}\right)^2 = \frac{\theta(4-\theta)}{16}
\end{equation}

Sustituyendo resulta:

\begin{equation}
Var(\hat\theta) = \frac{16}{n}\left(\frac{\theta(4-\theta)}{16}\right) = \frac{\theta(4-\theta)}{n}
\end{equation}

## d) ECM

Al tratarse de un estimador no sesgado ($Sesgo(\hat\theta) = 0$), el Error Cuadrático Medio coincide cuantitativamente con la varianza del estimador:

\begin{equation}
ECM(\hat\theta) = Var(\hat\theta) = \frac{\theta(4-\theta)}{n}
\end{equation}

## e) Simulación

Seleccionamos $\theta = 2.4$, generamos $n = 1000$ observaciones, estimamos $\hat\theta$ y comparamos la distribución muestral original con una segunda muestra construida a partir de $\hat\theta$.

```{r}
set.seed(2026)

theta_fijo <- 2.4

dexr <- function(x, theta){
  ifelse(x == 1, theta/4, ifelse(x == 2, 1 - theta/4, 0))
}

rexr <- function(n, theta){
  sample(c(1, 2), size = n, replace = TRUE, prob = c(theta/4, 1 - theta/4))
}

estimar_theta <- function(X){
  8 - 4 * mean(X)
}

df_exr <- data.frame(X = rexr(1000, theta_fijo), Tipo = "Muestra Teórica")

theta_hat <- estimar_theta(df_exr$X)
cat("Parámetro estimado theta_hat =", round(theta_hat, 4), "\n")

df_temp <- data.frame(X = rexr(1000, theta_hat), Tipo = "Muestra Estimada")
df_exr <- rbind(df_exr, df_temp)

ggplot(df_exr) +
  geom_histogram(aes(x = X, y = after_stat(density), fill = Tipo), bins = 2, center = 1, color = "#1E293B", alpha = 0.75, position = "dodge") +
  scale_fill_manual(values = c("Muestra Teórica" = "#2563EB", "Muestra Estimada" = "#F59E0B")) +
  scale_x_continuous(breaks = c(1, 2)) +
  labs(title = "Comparación de proporciones (Teórico vs Estimado)", y = "Densidad") +
  theme_bw()
```

La estimación puntual dio un valor sumamente próximo a $\theta = 2.4$, por lo que ambas distribuciones empíricas presentan proporciones prácticamente indistinguibles.

## f) Convergencia

Evaluamos la estabilidad del estimador en tamaños de muestra $n \in \{10, 50, 100, 500, 1000\}$ con $N = 500$ réplicas.

```{r}
#| fig-align: "center"

tamano <- c(10, 50, 100, 500, 1000)
N <- 500
df_convergencia <- data.frame()

for (n in tamano){
  estimacion_n <- replicate(N, estimar_theta(rexr(n, theta_fijo)))
  df_temp <- data.frame(n = factor(n), Estimacion = estimacion_n)
  df_convergencia <- rbind(df_convergencia, df_temp)
}

ggplot(df_convergencia) +
  geom_boxplot(aes(x = n, y = Estimacion, fill = n), alpha = 0.8) +
  geom_hline(yintercept = theta_fijo, color = "#DC2626", linetype = "dashed", linewidth = 1) +
  scale_fill_manual(values = c("#DBEAFE", "#93C5FD", "#60A5FA", "#2563EB", "#1D4ED8")) +
  labs(title = "Convergencia del estimador al incrementar n", x = "Tamaño muestral (n)", y = "Estimación de θ") +
  theme_bw() +
  theme(legend.position = "none")
```

Al aumentar $n$, el rango intercuartílico de los diagramas de caja decrece notablemente alrededor de $\theta = 2.4$, demostrando consistencia empírica.

:::

:::

::: {#exr-discreta_2}

Para $0 < \theta < 6/5$, consideramos la función de probabilidad:

\begin{equation}
f(x;\theta) = \begin{cases}
\theta/2 & \text{si } x = -1, \\
\theta/3 & \text{si } x = 0, \\
1-5\theta/6 & \text{si } x = 1, \\
0 & \text{en otro caso.}
\end{cases}
\end{equation}

::: {.panel-tabset}

## a) Estimador

Calculamos el primer momento teórica $E(X)$:

\begin{equation}
E(X) = (-1)\left(\frac{\theta}{2}\right) + (0)\left(\frac{\theta}{3}\right) + (1)\left(1-\frac{5\theta}{6}\right) = 1 - \frac{4\theta}{3}
\end{equation}

Igualamos con la media muestral $\overline{X}$:

\begin{equation}
\overline{X} = 1 - \frac{4\hat\theta}{3} \implies \hat\theta = \frac{3(1 - \overline{X})}{4}
\end{equation}

## b) Insesgamiento 

Evaluamos el valor esperado del estimador:

\begin{equation}
E(\hat\theta) = E\left(\frac{3(1 - \overline{X})}{4}\right) = \frac{3}{4}\left(1 - E(X)\right) = \frac{3}{4}\left(1 - \left(1 - \frac{4\theta}{3}\right)\right) = \theta
\end{equation}

El estimador es insesgado y asintóticamente insesgado.

## c) Varianza 

La varianza del estimador viene dada por:

\begin{equation}
Var(\hat\theta) = \left(\frac{3}{4}\right)^2 \frac{Var(X)}{n}
\end{equation}

Obtenemos el segundo momento poblacional $E(X^2)$:

\begin{equation}
E(X^2) = (-1)^2\left(\frac{\theta}{2}\right) + (0)^2\left(\frac{\theta}{3}\right) + (1)^2\left(1-\frac{5\theta}{6}\right) = 1 - \frac{\theta}{3}
\end{equation}

Por consiguiente, la varianza de $X$ es:

\begin{equation}
Var(X) = \left(1 - \frac{\theta}{3}\right) - \left(1 - \frac{4\theta}{3}\right)^2 = \frac{6\theta - \theta^2}{9}
\end{equation}

Sustituyendo en la expresión inicial:

\begin{equation}
Var(\hat\theta) = \left(\frac{9}{16}\right) \frac{1}{n} \left(\frac{6\theta - \theta^2}{9}\right) = \frac{6\theta - \theta^2}{16n}
\end{equation}

## d) ECM

Dado el insesgamiento demostrado:

\begin{equation}
ECM(\hat\theta) = Var(\hat\theta) = \frac{6\theta - \theta^2}{16n}
\end{equation}

## e) Simulación

Fijamos $\theta = 0.8$, realizamos un experimento muestral con $n=1000$ observaciones y comparamos frecuencias.

```{r}
set.seed(2026)
theta_fijo <- 0.8

rexr <- function(n, theta){
  sample(c(-1, 0, 1), size = n, replace = TRUE, prob = c(theta/2, theta/3, 1 - 5*theta/6))
}

estimar_theta <- function(X){
  (3 * (1 - mean(X))) / 4
}

df_exr <- data.frame(X = rexr(1000, theta_fijo), Tipo = "Muestra Teórica")
theta_hat <- estimar_theta(df_exr$X)
cat("Parámetro estimado theta_hat =", round(theta_hat, 4), "\n")

df_temp <- data.frame(X = rexr(1000, theta_hat), Tipo = "Muestra Estimada")
df_exr <- rbind(df_exr, df_temp)

ggplot(df_exr) +
  geom_histogram(aes(x = X, y = after_stat(density), fill = Tipo), bins = 3, center = -1, color = "#1E293B", alpha = 0.75, position = "dodge") +
  scale_fill_manual(values = c("Muestra Teórica" = "#0D9488", "Muestra Estimada" = "#F97316")) +
  theme_bw()
```

## f) Convergencia

```{r}
#| fig-align: "center"

tamano <- c(10, 50, 100, 500, 1000)
N <- 500
df_convergencia <- data.frame()

for (n in tamano){
  estimacion_n <- replicate(N, estimar_theta(rexr(n, theta_fijo)))
  df_temp <- data.frame(n = factor(n), Estimacion = estimacion_n)
  df_convergencia <- rbind(df_convergencia, df_temp)
}

ggplot(df_convergencia) +
  geom_boxplot(aes(x = n, y = Estimacion, fill = n), alpha = 0.8) +
  geom_hline(yintercept = theta_fijo, color = "#DC2626", linetype = "dashed", linewidth = 1) +
  scale_fill_manual(values = c("#CCFBF1", "#99F6E4", "#5EEAD4", "#14B8A6", "#0F766E")) +
  labs(title = "Convergencia muestral del estimador", x = "n", y = "Estimación de θ") +
  theme_bw() +
  theme(legend.position = "none")
```

:::

:::

::: {#exr-discreta_3}

Para $0 < \theta < 3/2$, consideramos la función de probabilidad:

\begin{equation}
f(x;\theta) = \begin{cases}
\theta/3 & \text{si } x = 0, \\
1-2\theta/3 & \text{si } x = 1, \\
\theta/3 & \text{si } x = 2, \\
0 & \text{en otro caso.}
\end{cases}
\end{equation}

::: {.panel-tabset}

## a) Estimador

Puesto que $E(X) = (0)(\theta/3) + (1)(1-2\theta/3) + (2)(\theta/3) = 1$ no depende de $\theta$, recurrimos al segundo momento poblacional $E(X^2)$:

\begin{equation}
E(X^2) = (0)^2\left(\frac{\theta}{3}\right) + (1)^2\left(1-\frac{2\theta}{3}\right) + (2)^2\left(\frac{\theta}{3}\right) = 1 + \frac{2\theta}{3}
\end{equation}

Igualando el segundo momento muestral $\overline{X^2} = \frac{1}{n}\sum X_i^2$ a la expectativa teórica:

\begin{equation}
\overline{X^2} = 1 + \frac{2\hat\theta}{3} \implies \hat\theta = \frac{3}{2}\left(\overline{X^2} - 1\right)
\end{equation}

## b) Insesgamiento

Dado que $E(\overline{X^2}) = E(X^2)$:

\begin{equation}
E(\hat\theta) = \frac{3}{2}\left(E(X^2) - 1\right) = \frac{3}{2}\left(1 + \frac{2\theta}{3} - 1\right) = \theta
\end{equation}

El estimador es insesgado.

## c) Varianza

\begin{equation}
Var(\hat\theta) = \left(\frac{3}{2}\right)^2 \frac{Var(X^2)}{n} = \frac{9}{4n} Var(X^2)
\end{equation}

Calculando $E(X^4)$:

\begin{equation}
E(X^4) = (0)^4(\theta/3) + (1)^4(1-2\theta/3) + (2)^4(\theta/3) = 1 + \frac{14\theta}{3}
\end{equation}

Así, $Var(X^2) = E(X^4) - [E(X^2)]^2 = \left(1 + \frac{14\theta}{3}\right) - \left(1 + \frac{2\theta}{3}\right)^2 = \frac{10\theta}{3} - \frac{4\theta^2}{9}$. Sustituyendo:

\begin{equation}
Var(\hat\theta) = \frac{9}{4n}\left(\frac{30\theta - 4\theta^2}{9}\right) = \frac{15\theta - 2\theta^2}{2n}
\end{equation}

## d) ECM

\begin{equation}
ECM(\hat\theta) = Var(\hat\theta) = \frac{15\theta - 2\theta^2}{2n}
\end{equation}

## e) Simulación

Elegimos $\theta = 0.75$, realizamos el experimento con $n = 1000$.

```{r}
set.seed(2026)
theta_fijo <- 0.75

rexr <- function(n, theta){
  sample(c(0, 1, 2), size = n, replace = TRUE, prob = c(theta/3, 1 - 2*theta/3, theta/3))
}

estimar_theta <- function(X){
  1.5 * (mean(X^2) - 1)
}

df_exr <- data.frame(X = rexr(1000, theta_fijo), Tipo = "Muestra Teórica")
theta_hat <- estimar_theta(df_exr$X)
cat("Parámetro estimado theta_hat =", round(theta_hat, 4), "\n")

df_temp <- data.frame(X = rexr(1000, theta_hat), Tipo = "Muestra Estimada")
df_exr <- rbind(df_exr, df_temp)

ggplot(df_exr) +
  geom_histogram(aes(x = X, y = after_stat(density), fill = Tipo), bins = 3, center = 0, color = "#1E293B", alpha = 0.75, position = "dodge") +
  scale_fill_manual(values = c("Muestra Teórica" = "#7C3AED", "Muestra Estimada" = "#EC4899")) +
  scale_x_continuous(breaks = c(0, 1, 2)) +
  theme_bw()
```

## f) Convergencia

```{r}
#| fig-align: "center"

tamano <- c(10, 50, 100, 500, 1000)
N <- 500
df_convergencia <- data.frame()

for (n in tamano){
  estimacion_n <- replicate(N, estimar_theta(rexr(n, theta_fijo)))
  df_temp <- data.frame(n = factor(n), Estimacion = estimacion_n)
  df_convergencia <- rbind(df_convergencia, df_temp)
}

ggplot(df_convergencia) +
  geom_boxplot(aes(x = n, y = Estimacion, fill = n), alpha = 0.8) +
  geom_hline(yintercept = theta_fijo, color = "#DC2626", linetype = "dashed", linewidth = 1) +
  scale_fill_manual(values = c("#EDE9FE", "#DDD6FE", "#C4B5FD", "#8B5CF6", "#6D28D9")) +
  labs(title = "Convergencia del segundo momento", x = "n", y = "Estimación de θ") +
  theme_bw() +
  theme(legend.position = "none")
```

:::

:::

::: {#exr-discreta_4}

Para $\theta \in \mathbb{N}$, consideramos la función de probabilidad:

\begin{equation}
f(x;\theta) = \begin{cases}
\frac{2x}{\theta(\theta+1)} & \text{si } x = 1, 2, \ldots, \theta, \\
0 & \text{en otro caso.}
\end{cases}
\end{equation}

::: {.panel-tabset}

## a) Estimador

Utilizando la identidad $\sum_{x=1}^{\theta} x^2 = \frac{\theta(\theta+1)(2\theta+1)}{6}$:

\begin{equation}
E(X) = \sum_{x=1}^{\theta} x \cdot \frac{2x}{\theta(\theta+1)} = \frac{2}{\theta(\theta+1)} \left[\frac{\theta(\theta+1)(2\theta+1)}{6}\right] = \frac{2\theta+1}{3}
\end{equation}

Igualando a la media muestral $\overline{X}$:

\begin{equation}
\overline{X} = \frac{2\hat\theta+1}{3} \implies \hat\theta = \frac{3\overline{X} - 1}{2}
\end{equation}

## b) Insesgamiento

\begin{equation}
E(\hat\theta) = \frac{3E(X) - 1}{2} = \frac{3\left(\frac{2\theta+1}{3}\right) - 1}{2} = \theta
\end{equation}

El estimador es insesgado.

## c) Varianza

Haciendo uso de $\sum_{x=1}^{\theta} x^3 = \frac{\theta^2(\theta+1)^2}{4}$, derivamos $E(X^2)$:

\begin{equation}
E(X^2) = \frac{2}{\theta(\theta+1)} \left[\frac{\theta^2(\theta+1)^2}{4}\right] = \frac{\theta(\theta+1)}{2}
\end{equation}

Así, $Var(X) = \frac{\theta(\theta+1)}{2} - \left(\frac{2\theta+1}{3}\right)^2 = \frac{\theta^2 + \theta - 2}{18} = \frac{(\theta+2)(\theta-1)}{18}$. 

Finalmente:

\begin{equation}
Var(\hat\theta) = \left(\frac{3}{2}\right)^2 \frac{Var(X)}{n} = \frac{9}{4n}\left[\frac{(\theta+2)(\theta-1)}{18}\right] = \frac{(\theta+2)(\theta-1)}{8n}
\end{equation}

## d) ECM

\begin{equation}
ECM(\hat\theta) = Var(\hat\theta) = \frac{(\theta+2)(\theta-1)}{8n}
\end{equation}

## e) Simulación

Elegimos $\theta = 10$, $n = 1000$.

```{r}
set.seed(2026)
theta_fijo <- 10

dexr <- function(x, theta){
  ifelse(x %in% 1:theta, 2*x/(theta*(theta + 1)), 0)
}

rexr <- function(n, theta){
  sample(1:theta, size = n, replace = TRUE, prob = dexr(1:theta, theta))
}

estimar_theta <- function(X){
  (3 * mean(X) - 1) / 2
}

df_exr <- data.frame(X = rexr(1000, theta_fijo), Tipo = "Muestra Teórica")
theta_hat <- estimar_theta(df_exr$X)
theta_redondeado <- round(theta_hat)
cat("Parámetro estimado en continuo =", round(theta_hat, 4), "| Entero =", theta_redondeado, "\n")

df_temp <- data.frame(X = rexr(1000, theta_redondeado), Tipo = "Muestra Estimada")
df_exr <- rbind(df_exr, df_temp)

ggplot(df_exr) +
  geom_histogram(aes(x = X, y = after_stat(density), fill = Tipo), binwidth = 1, center = 1, color = "#1E293B", alpha = 0.75, position = "dodge") +
  scale_fill_manual(values = c("Muestra Teórica" = "#0284C7", "Muestra Estimada" = "#F43F5E")) +
  scale_x_continuous(breaks = 1:10) +
  theme_bw()
```

## f) Convergencia

```{r}
#| fig-align: "center"

tamano <- c(10, 50, 100, 500, 1000)
N <- 500
df_convergencia <- data.frame()

for (n in tamano){
  estimacion_n <- replicate(N, estimar_theta(rexr(n, theta_fijo)))
  df_temp <- data.frame(n = factor(n), Estimacion = estimacion_n)
  df_convergencia <- rbind(df_convergencia, df_temp)
}

ggplot(df_convergencia) +
  geom_boxplot(aes(x = n, y = Estimacion, fill = n), alpha = 0.8) +
  geom_hline(yintercept = theta_fijo, color = "#DC2626", linetype = "dashed", linewidth = 1) +
  scale_fill_manual(values = c("#E0F2FE", "#BAE6FD", "#7DD3FC", "#38BDF8", "#0284C7")) +
  labs(title = "Convergencia del estimador discreto lineal", x = "n", y = "Estimación de θ") +
  theme_bw() +
  theme(legend.position = "none")
```

:::

:::

Para poder generar las muestras aleatorias de las distribuciones continuas de los siguientes ejercicios, es necesario enunciar el siguiente teorema:

::: {#thm-inversion}

Si $X$ es una variable aleatoria continua con función de distribución acumulada $F_X(x)$, entonces la variable aleatoria $U = F_X(X)$ tiene una distribución uniforme en el intervalo $(0,1)$. Además, si $U \sim unif(0,1)$, entonces la variable aleatoria $X = F_X^{-1}(U)$ tiene la misma distribución que $X$. 

:::

::: {#exr-continua_1}

Para $\theta >0$, consideramos la función de densidad:

\begin{equation}
f(x;\theta) = \begin{cases}
\frac{2x}{\theta^2} & \text{si } 0\leq x \leq \theta \\
0 & \text{en otro caso.}
\end{cases}
\end{equation}

::: {.panel-tabset}

## a) Estimador

Calculamos la esperanza de la variable continua $X$:

\begin{equation}
E(X) = \int_0^{\theta} x \left(\frac{2x}{\theta^2}\right) dx = \frac{2}{\theta^2} \left[\frac{x^3}{3}\right]_0^{\theta} = \frac{2\theta}{3}
\end{equation}

Igualando a la media muestral $\overline{X}$:

\begin{equation}
\overline{X} = \frac{2\hat\theta}{3} \implies \hat\theta = \frac{3\overline{X}}{2}
\end{equation}

## b) Insesgamiento

\begin{equation}
E(\hat\theta) = \frac{3}{2}E(\overline{X}) = \frac{3}{2}\left(\frac{2\theta}{3}\right) = \theta
\end{equation}

El estimador es insesgado.

## c) Varianza

Calculamos $E(X^2)$:

\begin{equation}
E(X^2) = \int_0^{\theta} x^2 \left(\frac{2x}{\theta^2}\right) dx = \frac{2}{\theta^2} \left[\frac{x^4}{4}\right]_0^{\theta} = \frac{\theta^2}{2}
\end{equation}

Por lo que $Var(X) = \frac{\theta^2}{2} - \left(\frac{2\theta}{3}\right)^2 = \frac{\theta^2}{18}$. Luego:

\begin{equation}
Var(\hat\theta) = \left(\frac{3}{2}\right)^2 \frac{Var(X)}{n} = \frac{9}{4n}\left(\frac{\theta^2}{18}\right) = \frac{\theta^2}{8n}
\end{equation}

## d) ECM

\begin{equation}
ECM(\hat\theta) = Var(\hat\theta) = \frac{\theta^2}{8n}
\end{equation}

## e) Simulación

Dado $F_X(x) = \frac{x^2}{\theta^2}$, se aplica la transformación inversa $X = \theta\sqrt{U}$. Simulamos con $\theta = 6$ y $n=1000$.

```{r}
#| fig-align: center
set.seed(2026)
theta_fijo <- 6

dexr <- function(x, theta){
  ifelse(x >= 0 & x <= theta, (2*x)/(theta^2), 0)
}

rexr <- function(n, theta){
  theta * sqrt(runif(n))
}

estimar_theta <- function(X){
  1.5 * mean(X)
}

df_exr <- data.frame(X = rexr(1000, theta_fijo))
theta_hat <- estimar_theta(df_exr$X)

ggplot(df_exr) +
  geom_histogram(aes(x = X, y = after_stat(density)), binwidth = 0.3, color = "#1D4ED8", fill = "#93C5FD", alpha = 0.7, boundary = 0) +
  stat_function(fun = dexr, args = list(theta = theta_hat), color = "#DC2626", linewidth = 1.2, xlim = c(0, theta_hat)) +
  annotate("text", x = 4.5, y = 0.12, label = paste("θ estim =", round(theta_hat, 3)), color = "#DC2626", size = 5) +
  labs(title = "Densidad estimada sobre datos simulados", x = "Valores", y = "Densidad") +
  theme_minimal()
```

## f) Convergencia

```{r}
#| fig-align: "center"

tamano <- c(10, 50, 100, 500, 1000)
N <- 500
df_convergencia <- data.frame()

for (n in tamano){
  estimacion_n <- replicate(N, estimar_theta(rexr(n, theta_fijo)))
  df_temp <- data.frame(n = factor(n), Estimacion = estimacion_n)
  df_convergencia <- rbind(df_convergencia, df_temp)
}

ggplot(df_convergencia) +
  geom_boxplot(aes(x = n, y = Estimacion, fill = n), alpha = 0.8) +
  geom_hline(yintercept = theta_fijo, color = "#DC2626", linetype = "dashed", linewidth = 1) +
  scale_fill_manual(values = c("#DBEAFE", "#93C5FD", "#60A5FA", "#2563EB", "#1D4ED8")) +
  labs(title = "Convergencia del estimador continuo 1", x = "n", y = "Estimación de θ") +
  theme_bw() +
  theme(legend.position = "none")
```

:::

:::

::: {#exr-continua_2}

Para $\theta \in \mathbb{R}$, consideramos la función de densidad:

\begin{equation}
f(x;\theta) = \begin{cases}
e^{-(x-\theta)} & \text{si } \theta \leq x < \infty \\
0 & \text{en otro caso.}
\end{cases}
\end{equation}

::: {.panel-tabset}

## a) Estimador

Sustituyendo $y = x - \theta$:

\begin{equation}
E(X) = \int_{\theta}^{\infty} x\, e^{-(x-\theta)} dx = \int_0^{\infty} (y + \theta) e^{-y} dy = 1 + \theta
\end{equation}

Igualando a $\overline{X}$:

\begin{equation}
\overline{X} = 1 + \hat\theta \implies \hat\theta = \overline{X} - 1
\end{equation}

## b) Insesgamiento

\begin{equation}
E(\hat\theta) = E(\overline{X}) - 1 = (1 + \theta) - 1 = \theta
\end{equation}

El estimador es insesgado.

## c) Varianza

Con el mismo cambio de variable, $E(X^2) = \int_0^{\infty} (y+\theta)^2 e^{-y} dy = 2 + 2\theta + \theta^2$.

Por tanto, $Var(X) = (2 + 2\theta + \theta^2) - (1+\theta)^2 = 1$. Luego:

\begin{equation}
Var(\hat\theta) = \frac{Var(X)}{n} = \frac{1}{n}
\end{equation}

## d) ECM

\begin{equation}
ECM(\hat\theta) = Var(\hat\theta) = \frac{1}{n}
\end{equation}

## e) Simulación

Usando la función de distribución $F_X(x) = 1 - e^{-(x-\theta)}$, su inversa es $X = \theta - \ln(1-U)$. Fijamos $\theta = 3$ y $n=1000$.

```{r}
#| fig-align: center
set.seed(2026)
theta_fijo <- 3

dexr <- function(x, theta){
  ifelse(x >= theta, exp(-(x - theta)), 0)
}

rexr <- function(n, theta){
  theta - log(1 - runif(n))
}

estimar_theta <- function(X){
  mean(X) - 1
}

df_exr <- data.frame(X = rexr(1000, theta_fijo))
theta_hat <- estimar_theta(df_exr$X)

ggplot(df_exr) +
  geom_histogram(aes(x = X, y = after_stat(density)), binwidth = 0.25, color = "#0D9488", fill = "#99F6E4", alpha = 0.7, boundary = theta_fijo) +
  stat_function(fun = dexr, args = list(theta = theta_hat), color = "#DC2626", linewidth = 1.2, xlim = c(theta_hat, theta_hat + 6)) +
  annotate("text", x = theta_fijo + 3.5, y = 0.5, label = paste("θ estim =", round(theta_hat, 3)), color = "#DC2626", size = 5) +
  labs(title = "Densidad exponencial desplazada", x = "Valores", y = "Densidad") +
  theme_minimal()
```

## f) Convergencia

```{r}
#| fig-align: "center"

tamano <- c(10, 50, 100, 500, 1000)
N <- 500
df_convergencia <- data.frame()

for (n in tamano){
  estimacion_n <- replicate(N, estimar_theta(rexr(n, theta_fijo)))
  df_temp <- data.frame(n = factor(n), Estimacion = estimacion_n)
  df_convergencia <- rbind(df_convergencia, df_temp)
}

ggplot(df_convergencia) +
  geom_boxplot(aes(x = n, y = Estimacion, fill = n), alpha = 0.8) +
  geom_hline(yintercept = theta_fijo, color = "#DC2626", linetype = "dashed", linewidth = 1) +
  scale_fill_manual(values = c("#CCFBF1", "#99F6E4", "#5EEAD4", "#14B8A6", "#0F766E")) +
  labs(title = "Convergencia del estimador continuo 2", x = "n", y = "Estimación de θ") +
  theme_bw() +
  theme(legend.position = "none")
```

:::

:::

::: {#exr-continua_3}

Para $\theta >0$, consideramos la función de densidad:

\begin{equation}
f(x;\theta) = \begin{cases}
\theta x^{\theta-1} & \text{si } 0< x < 1 \\
0 & \text{en otro caso.}
\end{cases}
\end{equation}

::: {.panel-tabset}

## a) Estimador

Calculamos la esperanza:

\begin{equation}
E(X) = \int_0^1 x (\theta x^{\theta-1}) dx = \theta \left[\frac{x^{\theta+1}}{\theta+1}\right]_0^1 = \frac{\theta}{\theta+1}
\end{equation}

Igualando a $\overline{X}$ y despejando:

\begin{equation}
\overline{X} = \frac{\hat\theta}{\hat\theta+1} \implies \hat\theta = \frac{\overline{X}}{1 - \overline{X}}
\end{equation}

## b) Insesgamiento

Dado que $\hat\theta = g(\overline{X})$ es una transformación no lineal convexa ($g''(x) = \frac{2}{(1-x)^3} > 0$), por la Desigualdad de Jensen:

\begin{equation}
E(\hat\theta) = E\left[g(\overline{X})\right] > g(E(\overline{X})) = g\left(\frac{\theta}{\theta+1}\right) = \theta
\end{equation}

El estimador presenta un sesgo positivo en muestras finitas. No obstante, aplicando una expansión de Taylor alrededor del valor esperado:

\begin{equation}
Sesgo(\hat\theta) \approx \frac{\theta(\theta+1)}{(\theta+2)n} \longrightarrow 0 \quad \text{cuando } n \to \infty
\end{equation}

Por consiguiente, el estimador es **asintóticamente insesgado**.

## c) Varianza

Calculando $E(X^2) = \frac{\theta}{\theta+2}$, derivamos $Var(X) = \frac{\theta}{(\theta+2)(\theta+1)^2}$. Utilizando la aproximación del método Delta $Var(\hat\theta) \approx [g'(E(X))]^2 Var(\overline{X})$ con $g'(x) = \frac{1}{(1-x)^2}$:

\begin{equation}
Var(\hat\theta) \approx (\theta+1)^4 \frac{1}{n} \left[\frac{\theta}{(\theta+2)(\theta+1)^2}\right] = \frac{\theta(\theta+1)^2}{(\theta+2)n}
\end{equation}

## d) ECM

\begin{equation}
ECM(\hat\theta) \approx \frac{\theta(\theta+1)^2}{(\theta+2)n} + \left[\frac{\theta(\theta+1)}{(\theta+2)n}\right]^2
\end{equation}

## e) Simulación

Inversa $X = U^{1/\theta}$. Fijamos $\theta = 2.5$ y $n=1000$.

```{r}
#| fig-align: center
set.seed(2026)
theta_fijo <- 2.5

dexr <- function(x, theta){
  ifelse(x > 0 & x < 1, theta * x^(theta - 1), 0)
}

rexr <- function(n, theta){
  runif(n)^(1/theta)
}

estimar_theta <- function(X){
  mean(X) / (1 - mean(X))
}

df_exr <- data.frame(X = rexr(1000, theta_fijo))
theta_hat <- estimar_theta(df_exr$X)

ggplot(df_exr) +
  geom_histogram(aes(x = X, y = after_stat(density)), binwidth = 0.05, color = "#6D28D9", fill = "#DDD6FE", alpha = 0.7, boundary = 0) +
  stat_function(fun = dexr, args = list(theta = theta_hat), color = "#DC2626", linewidth = 1.2, xlim = c(0, 1)) +
  annotate("text", x = 0.3, y = 1.8, label = paste("θ estim =", round(theta_hat, 3)), color = "#DC2626", size = 5) +
  labs(title = "Densidad Beta restringida / Potencial", x = "Valores", y = "Densidad") +
  theme_minimal()
```

## f) Convergencia

```{r}
#| fig-align: "center"

tamano <- c(10, 50, 100, 500, 1000)
N <- 500
df_convergencia <- data.frame()

for (n in tamano){
  estimacion_n <- replicate(N, estimar_theta(rexr(n, theta_fijo)))
  df_temp <- data.frame(n = factor(n), Estimacion = estimacion_n)
  df_convergencia <- rbind(df_convergencia, df_temp)
}

ggplot(df_convergencia) +
  geom_boxplot(aes(x = n, y = Estimacion, fill = n), alpha = 0.8) +
  geom_hline(yintercept = theta_fijo, color = "#DC2626", linetype = "dashed", linewidth = 1) +
  scale_fill_manual(values = c("#EDE9FE", "#DDD6FE", "#C4B5FD", "#8B5CF6", "#6D28D9")) +
  labs(title = "Convergencia con sesgo decreciente", x = "n", y = "Estimación de θ") +
  theme_bw() +
  theme(legend.position = "none")
```

:::

:::

::: {#exr-continua_4}

Para $\theta >0$, consideramos la función de densidad:

\begin{equation}
f(x;\theta) = \begin{cases}
\frac{2(\theta-x)}{\theta^2} & \text{si } 0 < x < \theta \\
0 & \text{en otro caso.}
\end{cases}
\end{equation}

::: {.panel-tabset}

## a) Estimador

\begin{equation}
E(X) = \int_0^{\theta} x \left[\frac{2(\theta - x)}{\theta^2}\right] dx = \frac{2}{\theta^2} \left[\frac{\theta x^2}{2} - \frac{x^3}{3}\right]_0^{\theta} = \frac{\theta}{3}
\end{equation}

Igualando a la media muestral $\overline{X}$:

\begin{equation}
\overline{X} = \frac{\hat\theta}{3} \implies \hat\theta = 3\overline{X}
\end{equation}

## b) Insesgamiento

\begin{equation}
E(\hat\theta) = 3E(\overline{X}) = 3\left(\frac{\theta}{3}\right) = \theta
\end{equation}

El estimador es insesgado.

## c) Varianza

Calculando $E(X^2) = \frac{\theta^2}{6}$, se deduce $Var(X) = \frac{\theta^2}{6} - \frac{\theta^2}{9} = \frac{\theta^2}{18}$. Luego:

\begin{equation}
Var(\hat\theta) = 3^2 \frac{Var(X)}{n} = \frac{9}{n}\left(\frac{\theta^2}{18}\right) = \frac{\theta^2}{2n}
\end{equation}

## d) ECM

\begin{equation}
ECM(\hat\theta) = Var(\hat\theta) = \frac{\theta^2}{2n}
\end{equation}

## e) Simulación

Utilizando la transformación por método de inversión $X = \theta(1 - \sqrt{1-U})$. Fijamos $\theta = 4.5$ y $n=1000$.

```{r}
#| fig-align: center
set.seed(2026)
theta_fijo <- 4.5

dexr <- function(x, theta){
  ifelse(x > 0 & x < theta, 2*(theta - x)/(theta^2), 0)
}

rexr <- function(n, theta){
  theta * (1 - sqrt(1 - runif(n)))
}

estimar_theta <- function(X){
  3 * mean(X)
}

df_exr <- data.frame(X = rexr(1000, theta_fijo))
theta_hat <- estimar_theta(df_exr$X)

ggplot(df_exr) +
  geom_histogram(aes(x = X, y = after_stat(density)), binwidth = 0.2, color = "#0284C7", fill = "#BAE6FD", alpha = 0.7, boundary = 0) +
  stat_function(fun = dexr, args = list(theta = theta_hat), color = "#DC2626", linewidth = 1.2, xlim = c(0, theta_hat)) +
  annotate("text", x = 3.2, y = 0.35, label = paste("θ estim =", round(theta_hat, 3)), color = "#DC2626", size = 5) +
  labs(title = "Densidad triangular decreciente", x = "Valores", y = "Densidad") +
  theme_minimal()
```

## f) Convergencia

```{r}
#| fig-align: "center"

tamano <- c(10, 50, 100, 500, 1000)
N <- 500
df_convergencia <- data.frame()

for (n in tamano){
  estimacion_n <- replicate(N, estimar_theta(rexr(n, theta_fijo)))
  df_temp <- data.frame(n = factor(n), Estimacion = estimacion_n)
  df_convergencia <- rbind(df_convergencia, df_temp)
}

ggplot(df_convergencia) +
  geom_boxplot(aes(x = n, y = Estimacion, fill = n), alpha = 0.8) +
  geom_hline(yintercept = theta_fijo, color = "#DC2626", linetype = "dashed", linewidth = 1) +
  scale_fill_manual(values = c("#E0F2FE", "#BAE6FD", "#7DD3FC", "#38BDF8", "#0284C7")) +
  labs(title = "Convergencia del estimador continuo 4", x = "n", y = "Estimación de θ") +
  theme_bw() +
  theme(legend.position = "none")
```

:::

:::

Los siguientes ejercicios requieren el uso de datos contenidos en el archivo `Tarea_momentos.xlsx`. 

```{r}
datos <- read_xlsx("./Tarea_momentos.xlsx")
```

::: {#exr-valores_1}

Las observaciones de la columna `Geometrica` provienen de una distribución geométrica con parámetro $\theta$. Calcula la estimación de $\theta$ por el método de momentos, compara la distribución obtenida con el histograma de los datos y brinda tus conclusiones.

Modelamos la geométrica como el conteo de fracasos antes del primer éxito:

\begin{equation}
f(x;\theta) = \theta(1-\theta)^x, \quad x = 0, 1, 2, \dots \qquad E(X) = \frac{1-\theta}{\theta}
\end{equation}

Igualando a la media muestral $\overline{X}$:

\begin{equation}
\overline{X} = \frac{1-\hat\theta}{\hat\theta} \implies \hat\theta = \frac{1}{1 + \overline{X}}
\end{equation}

```{r}
theta_hat <- 1 / (1 + mean(datos$Geometrica))
cat("Estimación por Método de Momentos theta_hat =", round(theta_hat, 4), "\n")

df_teorico <- data.frame(x = 0:max(datos$Geometrica))
df_teorico$prob <- dgeom(df_teorico$x, prob = theta_hat)

ggplot(datos) +
  geom_histogram(aes(Geometrica, y = after_stat(density)), binwidth = 1, center = 0, color = "#1D4ED8", fill = "#BFDBFE", alpha = 0.8) +
  geom_point(data = df_teorico, aes(x = x, y = prob), color = "#DC2626", size = 2.5) +
  annotate("text", x = 14, y = 0.15, label = paste("θ =", round(theta_hat, 4)), color = "#DC2626", size = 5) +
  labs(title = "Ajuste Geométrico por Método de Momentos", x = "Fracasos", y = "Densidad / Probabilidad") +
  theme_minimal()
```

**Conclusiones.** La estimación puntual obtenida es $\hat\theta \approx 0.2541$, lo que refleja que la probabilidad estimada de éxito en cada ensayo individual es cercana al 25.4%, implicando un promedio de aproximadamente 2.93 fracasos previos al primer éxito. El modelo probabilístico se ajusta rigurosamente a las frecuencias relativas del conjunto empírico de datos.

:::

::: {#exr-valores_2}

Las observaciones de la columna `Exp` provienen de una distribución exponencial con parámetro $\theta$. Calcula la estimación de $\theta$ por el método de momentos, compara la distribución obtenida con el histograma de los datos y brinda tus conclusiones.

Para $X \sim Exp(\lambda)$, con $E(X) = \frac{1}{\lambda}$, el estimador por método de momentos es:

\begin{equation}
\hat{\lambda} = \frac{1}{\overline{X}}
\end{equation}

```{r}
lambda_hat <- 1 / mean(datos$Exp)
cat("Estimación por Método de Momentos lambda_hat =", round(lambda_hat, 4), "\n")

ggplot(datos) +
  geom_histogram(aes(Exp, y = after_stat(density)), bins = 45, color = "#0F766E", fill = "#99F6E4", alpha = 0.75, boundary = 0) +
  stat_function(fun = dexp, args = list(rate = lambda_hat), color = "#DC2626", linewidth = 1.2) +
  annotate("text", x = 0.8, y = 1.8, label = paste("λ =", round(lambda_hat, 4)), color = "#DC2626", size = 5) +
  labs(title = "Ajuste Exponencial por Método de Momentos", x = "Valores de Exp", y = "Densidad") +
  theme_minimal()
```

**Conclusiones.** El parámetro de tasa estimado fue $\hat{\lambda} \approx 1.9542$. La curva de densidad teórica superpuesta captura adecuadamente el decaimiento exponencial decreciente continuo presente en el histograma de observaciones.

:::

::: {#exr-valores_3}

Las observaciones de la columna `Normal` provienen de una distribución normal con parámetros $\mu$ y $\sigma^2$. Calcula la estimación de $\mu$ y $\sigma^2$ por el método de momentos, compara la distribución obtenida con el histograma de los datos y brinda tus conclusiones.

Para $X \sim N(\mu, \sigma^2)$, con $E(X) = \mu$ y $E(X^2) = \sigma^2 + \mu^2$:

\begin{equation}
\hat\mu = \overline{X}, \qquad \hat\sigma^2 = \frac{1}{n}\sum_{i=1}^n X_i^2 - \overline{X}^2
\end{equation}

```{r}
mu_hat <- mean(datos$Normal)
sigma2_hat <- mean(datos$Normal^2) - mu_hat^2
cat("Estimaciones: mu_hat =", round(mu_hat, 4), "| sigma2_hat =", round(sigma2_hat, 4), "\n")

ggplot(datos) +
  geom_histogram(aes(Normal, y = after_stat(density)), bins = 30, color = "#4C1D95", fill = "#DDD6FE", alpha = 0.8) +
  stat_function(fun = dnorm, args = list(mean = mu_hat, sd = sqrt(sigma2_hat)), color = "#DC2626", linewidth = 1.2) +
  annotate("text", x = 13, y = 0.16, label = paste("μ =", round(mu_hat, 3), "\nσ² =", round(sigma2_hat, 3)), color = "#DC2626", size = 5) +
  labs(title = "Ajuste Normal por Método de Momentos", x = "Valores de Normal", y = "Densidad") +
  theme_minimal()
```

**Conclusiones.** Se estimó un promedio muestral $\hat\mu \approx 8.0242$ y una varianza poblacional de $\hat\sigma^2 \approx 4.0112$. La distribución Gaussiana estimada se superpone simétricamente con el centro de masa del histograma, confirmando que la normalidad es un supuesto congruente con la muestra analizada.

:::

::: {#exr-valores_4}

Las observaciones de la columna `Gamma` provienen de una distribución gamma con parámetros $\gamma$ y $\lambda$. Calcula la estimación de $\gamma$ y $\lambda$ por el método de momentos, compara la distribución obtenida con el histograma de los datos y brinda tus conclusiones.

Para $X \sim Gamma(\gamma, \lambda)$, sabiendo que $E(X) = \frac{\gamma}{\lambda}$ y $Var(X) = \frac{\gamma}{\lambda^2}$:

\begin{equation}
\hat\lambda = \frac{\overline{X}}{S_m^2}, \qquad \hat\gamma = \frac{\overline{X}^2}{S_m^2} \quad \text{donde } S_m^2 = \frac{1}{n}\sum X_i^2 - \overline{X}^2
\end{equation}

```{r}
m1 <- mean(datos$Gamma)
var_m <- mean(datos$Gamma^2) - m1^2

lambda_hat <- m1 / var_m
gamma_hat <- (m1^2) / var_m
cat("Estimaciones: gamma_hat =", round(gamma_hat, 4), "| lambda_hat =", round(lambda_hat, 4), "\n")

ggplot(datos) +
  geom_histogram(aes(Gamma, y = after_stat(density)), bins = 40, color = "#0284C7", fill = "#BAE6FD", alpha = 0.8, boundary = 0) +
  stat_function(fun = dgamma, args = list(shape = gamma_hat, rate = lambda_hat), color = "#DC2626", linewidth = 1.2) +
  annotate("text", x = 4, y = 0.38, label = paste("γ =", round(gamma_hat, 3), "\nλ =", round(lambda_hat, 3)), color = "#DC2626", size = 5) +
  labs(title = "Ajuste Gamma por Método de Momentos", x = "Valores de Gamma", y = "Densidad") +
  theme_minimal()
```

**Conclusiones.** Se obtuvieron parámetros estimados de forma $\hat\gamma \approx 1.9954$ y tasa $\hat\lambda \approx 1.5498$. La función de densidad continua se amolda correctamente a la asimetría positiva característica de las observaciones contenidas en la columna.

:::
---
title: "Análisis Exploratorio de Datos (EDA), TAREA 2"
subtitle: "Datos del CPV 2020 - San Luis Potosí"
author: "Mario Emiliano Rangel Alférez"
format: 
  html:
    grid: 
      body-width: 950px
lang: es
---

```{r}
#| code-fold: true
#| warning: false
#| message: false

library(tidyverse)
library(sf)          # Para datos espaciales
library(viridis)     # Para paletas de colores
library(janitor)    # Para limpiar nombres de columnas
library(scales)     # Para mejorar ejes en gráficos
```

# Objetivo

El objetivo de este documento es realizar un análisis exploratorio de datos (EDA) utilizando técnicas de estadística descriptiva y visualización gráfica. Nos enfocaremos en variables cuantitativas, una a la vez, aplicando diversas representaciones gráficas para comprender mejor la distribución y características de los datos.

Uno de los primeros temas que exploraremos en la estadística inferencial será la estimación de parámetros, por lo que es fundamental entender cómo se comportan las variables en una muestra.

# Datos espaciales de San Luis Potosí

```{r municipios}
#| code-fold: true
#| fig-width: 7
#| fig-align: center

municipios_slp <- st_read("data/24mun.shp", options = "ENCODING=LATIN1", quiet = TRUE)

# Crear mapa de municipios de San Luis Potosí
mapa_municipios <- ggplot(municipios_slp) +
  geom_sf(fill = "#2C3E50", color = "white", size = 0.3) +
  labs(
    title = "Municipios de San Luis Potosí",
    subtitle = paste("Total de municipios:", nrow(municipios_slp)),
    caption = "Fuente: INEGI - Marco Geoestadístico"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(size = 16, face = "bold"),
    plot.subtitle = element_text(size = 12),
    plot.caption = element_text(size = 10)
  )

print(mapa_municipios)
```

# Fuente de datos: INEGI

Para este ejemplo, utilizaremos los datos del **Instituto Nacional de Estadística y Geografía (INEGI)** de México. Específicamente, los Censos y Conteos de Población y Vivienda disponible en:

**Enlace de descarga**: https://inegi.org.mx/app/descarga/

Buscar: Estado. Seleccionar: Programas \> Censos y Conteos de Población y Vivienda \> 2020 \> Indicadores 1900-2020 y descargar el archivo CSV.

Extraer el archivo `cpv_valor_24.csv` y guardarlo en la carpeta `data/`.

# Lectura de datos

Carguemos los datos de población y vivienda para el año 2020, filtrando por algunos indicadores relevantes:

- Porcentaje de población de 5 años y más hablante de lengua indígena
- Grado promedio de escolaridad de la población de 15 y más años
- Porcentaje de la población de 12 años y más económicamente activa
- Porcentaje de viviendas con agua entubada dentro de la vivienda
- Porcentaje de viviendas con piso de tierra

```{r}
#| code-fold: true
#| warning: false
#| message: false

datos_total <- read_csv("data/cpv_valor_24.csv", na = c("ND"))

datos_total <- datos_total |> filter(año == 2020)

datos_seleccion <- datos_total |> 
  filter(indicador %in% c(
    "Porcentaje de la población de 5 años y más hablante de lengua indígena",
    "Grado promedio de escolaridad de la población de 15 y más años",
    "Porcentaje de población de 12 años y más económicamente activa",
    "Porcentaje de viviendas con agua entubada dentro de la vivienda",
    "Porcentaje de viviendas con piso de tierra"
  ), desc_municipio != "Estatal") |> 
  select(desc_municipio, indicador, valor)
```

Cambiamos el formato de los datos para que cada indicador sea una columna separada, facilitando el análisis posterior. Además, limpiamos los nombres de las columnas para que sean más manejables y creamos una columna `NOMGEO` para poder unir los datos espaciales con los datos de población y vivienda.

```{r}
#| code-fold: true
#| warning: false
#| message: false

datos <- datos_seleccion |>
  pivot_wider(names_from = indicador, values_from = valor) 

datos <- datos |> 
  clean_names() 

datos <- datos |> 
  mutate(NOMGEO = desc_municipio)
```

Los nombres de algunas variables (columnas) aún son muy extensos, por lo que es conveniente renombrarlas.

```{r}
#| code-fold: true

datos <- datos |> 
  rename(
    escolaridad = grado_promedio_de_escolaridad_de_la_poblacion_de_15_y_mas_anos,
    piso_tierra = porcentaje_de_viviendas_con_piso_de_tierra,
    lengua_indigena = porcentaje_de_la_poblacion_de_5_anos_y_mas_hablante_de_lengua_indigena,
    pea = porcentaje_de_poblacion_de_12_anos_y_mas_economicamente_activa,
    agua_entubada = porcentaje_de_viviendas_con_agua_entubada_dentro_de_la_vivienda
  )

names(datos)
```

# Estadísticas descriptivas

Ahora que tenemos nuestros datos preparados, podemos realizar un resumen numérico de las variables cuantitativas. Para ello, utilizaremos la función `summary()` de R, que nos proporcionará un resumen estadístico de cada variable, incluyendo la media, mediana, mínimo, máximo y cuartiles. Asimismo, añadimos las medidas de dispersión analizadas en clase (desviación media, varianza, desviación estándar y rango).

```{r}
#| code-fold: true

summary(datos)
```

# Medidas de dispersión: Lengua indígena

```{r}
cat("Media:", mean(datos$lengua_indigena, na.rm = TRUE), "\n")
cat("Desviación Media:", mean(abs(datos$lengua_indigena - mean(datos$lengua_indigena, na.rm = TRUE)), na.rm = TRUE), "\n")
cat("Varianza:", var(datos$lengua_indigena, na.rm = TRUE), "\n")
cat("Desviación Estándar:", sd(datos$lengua_indigena, na.rm = TRUE), "\n")
cat("Rango:", max(datos$lengua_indigena, na.rm = TRUE) - min(datos$lengua_indigena, na.rm = TRUE), "\n")
```

# Medidas de dispersión: Escolaridad

```{r}
cat("Media:", mean(datos$escolaridad, na.rm = TRUE), "\n")
cat("Desviación Media:", mean(abs(datos$escolaridad - mean(datos$escolaridad, na.rm = TRUE)), na.rm = TRUE), "\n")
cat("Varianza:", var(datos$escolaridad, na.rm = TRUE), "\n")
cat("Desviación Estándar:", sd(datos$escolaridad, na.rm = TRUE), "\n")
cat("Rango:", max(datos$escolaridad, na.rm = TRUE) - min(datos$escolaridad, na.rm = TRUE), "\n")
```

# Medidas de dispersión: PEA

```{r}
cat("Media:", mean(datos$pea, na.rm = TRUE), "\n")
cat("Desviación Media:", mean(abs(datos$pea - mean(datos$pea, na.rm = TRUE)), na.rm = TRUE), "\n")
cat("Varianza:", var(datos$pea, na.rm = TRUE), "\n")
cat("Desviación Estándar:", sd(datos$pea, na.rm = TRUE), "\n")
cat("Rango:", max(datos$pea, na.rm = TRUE) - min(datos$pea, na.rm = TRUE), "\n")
```

# Medidas de dispersión: Agua entubada en viviendas

```{r}
cat("Media:", mean(datos$agua_entubada, na.rm = TRUE), "\n")
cat("Desviación Media:", mean(abs(datos$agua_entubada - mean(datos$agua_entubada, na.rm = TRUE)), na.rm = TRUE), "\n")
cat("Varianza:", var(datos$agua_entubada, na.rm = TRUE), "\n")
cat("Desviación Estándar:", sd(datos$agua_entubada, na.rm = TRUE), "\n")
cat("Rango:", max(datos$agua_entubada, na.rm = TRUE) - min(datos$agua_entubada, na.rm = TRUE), "\n")
```

# Medidas de dispersión: Viviendas con piso de tierra

```{r}
cat("Media:", mean(datos$piso_tierra, na.rm = TRUE), "\n")
cat("Desviación Media:", mean(abs(datos$piso_tierra - mean(datos$piso_tierra, na.rm = TRUE)), na.rm = TRUE), "\n")
cat("Varianza:", var(datos$piso_tierra, na.rm = TRUE), "\n")
cat("Desviación Estándar:", sd(datos$piso_tierra, na.rm = TRUE), "\n")
cat("Rango:", max(datos$piso_tierra, na.rm = TRUE) - min(datos$piso_tierra, na.rm = TRUE), "\n")
```

Se unen los datos geográficos de los municipios de San Luis Potosí con los datos de población y vivienda mediante `left_join()`.

```{r}
#| code-fold: true

datos <- left_join(municipios_slp, datos, by = "NOMGEO")
```

# Población de 5 años y más hablantes de lengua indígena (%)

```{r}
#| code-fold: true
#| fig-width: 8
#| fig-align: center

ggplot(datos) +
  geom_sf(aes(fill = lengua_indigena), color = "white", size = 0.1) +
  scale_fill_viridis_c(name = "Lengua indígena (%)", option = "C") +
  labs(
    title = "Población de 5 años y más hablante de lengua indígena (%)",
    subtitle = "Municipios de San Luis Potosí",
    caption = "Fuente: INEGI - CPV 2020"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(size = 16, face = "bold"),
    plot.subtitle = element_text(size = 12),
    plot.caption = element_text(size = 10),
    legend.position = "right"
  )
```

## Histograma

```{r}
#| code-fold: true
#| warning: false 
#| fig-width: 7
#| fig-align: center

ggplot(datos) +
  geom_histogram(aes(lengua_indigena), color = "black", fill = "#3498DB", boundary = min(datos$lengua_indigena, na.rm = TRUE), binwidth = 1) +
  labs(
    title = "Población hablante de lengua indígena (%)",
    x = "Población hablante de lengua indígena (%)", y = "Frecuencia"
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(size = 15, face = "bold"),
    axis.title = element_text(face = "bold", size = 13)
  )
```

## Gráfica de densidad

```{r}
#| code-fold: true
#| fig-width: 7
#| warning: false
#| fig-align: center

ggplot(datos) +
  geom_density(aes(lengua_indigena), color = "black", fill = "#2980B9", alpha = 0.6) +
  labs(
    title = "Densidad: Población hablante de lengua indígena (%)",
    x = "Población hablante de lengua indígena (%)", y = "Densidad"
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(size = 15, face = "bold"),
    axis.title = element_text(face = "bold", size = 13)
  )
```

## Boxplot

```{r}
#| code-fold: true
#| fig-width: 7
#| warning: false
#| fig-align: center

ggplot(data = datos, aes(x = "", y = lengua_indigena)) +
  geom_boxplot(
    fill = "#1ABC9C", color = "#16A085", alpha = 0.8,
    outlier.color = "#C0392B", outlier.size = 2.5, width = 0.5, notch = TRUE
  ) +
  geom_jitter(alpha = 0.3, color = "#2C3E50", size = 1.5, width = 0.1) +
  scale_y_continuous(breaks = pretty_breaks(n = 8), labels = function(x) paste(x, "%")) +
  labs(title = "Boxplot: Población hablante de lengua indígena (%)", 
       subtitle = "Estado de San Luis Potosí", y = "Porcentaje", x = "") +
  theme_bw()
```

## Gráfico de violín

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-align: center
#| warning: false

ggplot(data = datos, aes(x = "", y = lengua_indigena)) +
  geom_violin(fill = "#16A085", color = "#117A65", alpha = 0.8, trim = FALSE) +
  geom_boxplot(width = 0.15, fill = "white", color = "#117A65", outlier.color = "#C0392B") +
  scale_y_continuous(breaks = pretty_breaks(n = 8), labels = function(x) paste(x, "%")) +
  labs(title = "Gráfico de Violín: Población hablante de lengua indígena (%)", y = "Porcentaje", x = "") +
  theme_bw()
```

## Q-Q Plot (comparación de cuantiles)

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-align: center
#| warning: false

ggplot(data = datos, aes(sample = lengua_indigena)) +
  stat_qq(color = "#16A085", size = 2, alpha = 0.7) +
  stat_qq_line(color = "#C0392B", linewidth = 1, linetype = "dashed") +
  labs(title = "Gráfico Q-Q para Normalidad", subtitle = "Lengua Indígena (%)") +
  theme_bw()
```

## Dot Plot (Gráfico de puntos)

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-height: 16
#| fig-align: center

ggplot(data = datos, aes(x = lengua_indigena, y = reorder(NOMGEO, lengua_indigena))) +
  geom_point(color = "#16A085", size = 3, alpha = 0.8, na.rm = TRUE) +
  geom_segment(aes(x = 0, xend = lengua_indigena, y = NOMGEO, yend = NOMGEO), color = "#BDC3C7", size = 0.5) +
  labs(title = "Dot Plot - Lengua indígena por Municipio", y = "Municipios", x = "Porcentaje") +
  theme_bw()
```

# Grado promedio de escolaridad

```{r}
#| code-fold: true
#| fig-width: 8
#| fig-align: center

ggplot(datos) +
  geom_sf(aes(fill = escolaridad), color = "white", size = 0.1) +
  scale_fill_viridis_c(name = "Escolaridad", option = "D") +
  labs(
    title = "Grado promedio de escolaridad en los Municipios de San Luis Potosí",
    caption = "Fuente: INEGI - CPV 2020"
  ) +
  theme_void()
```

## Histograma

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-align: center

ggplot(datos) +
  geom_histogram(aes(escolaridad), color = "black", fill = "#E67E22", binwidth = 1, na.rm = TRUE) +
  labs(title = "Distribución del Grado Promedio de Escolaridad", x = "Escolaridad (años)", y = "Frecuencia") +
  theme_bw()
```

## Gráfica de densidad

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-align: center
#| warning: false

ggplot(datos) +
  geom_density(aes(escolaridad), color = "black", fill = "#D35400", alpha = 0.6) +
  labs(title = "Densidad de Escolaridad", x = "Escolaridad (años)", y = "Densidad") +
  theme_bw()
```

## Boxplot

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-align: center
#| warning: false

ggplot(data = datos, aes(x = "", y = escolaridad)) +
  geom_boxplot(fill = "#F39C12", color = "#B9770E", alpha = 0.8, outlier.color = "#C0392B", width = 0.5, notch = TRUE) +
  scale_y_continuous(breaks = pretty_breaks(n = 8), labels = function(x) paste(x, "años")) +
  labs(title = "Boxplot: Grado Promedio de Escolaridad", y = "Escolaridad (años)", x = "") +
  theme_bw()
```

## Gráfico de violín

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-align: center
#| warning: false

ggplot(data = datos, aes(x = "", y = escolaridad)) +
  geom_violin(fill = "#F39C12", color = "#B9770E", alpha = 0.8, trim = FALSE) +
  geom_boxplot(width = 0.15, fill = "white", color = "#B9770E") +
  scale_y_continuous(breaks = pretty_breaks(n = 8), labels = function(x) paste(x, "años")) +
  labs(title = "Violín: Grado Promedio de Escolaridad", y = "Escolaridad (años)", x = "") +
  theme_bw()
```

## Q-Q Plot (comparación de cuantiles)

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-align: center
#| warning: false

ggplot(data = datos, aes(sample = escolaridad)) +
  stat_qq(color = "#F39C12", size = 2, alpha = 0.7) +
  stat_qq_line(color = "#C0392B", linewidth = 1, linetype = "dashed") +
  labs(title = "Gráfico Q-Q para Normalidad", subtitle = "Grado Promedio de Escolaridad") +
  theme_bw()
```

## Dot Plot (Gráfico de puntos)

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-height: 16
#| fig-align: center
#| warning: false

ggplot(data = datos, aes(x = escolaridad, y = reorder(NOMGEO, escolaridad))) +
  geom_point(color = "#F39C12", size = 3, alpha = 0.8) +
  geom_segment(aes(x = 0, xend = escolaridad, y = NOMGEO, yend = NOMGEO), color = "#BDC3C7", size = 0.5) +
  labs(title = "Dot Plot - Escolaridad por Municipio", y = "Municipios", x = "Escolaridad (años)") +
  theme_bw()
```

# Viviendas con agua entubada dentro de la vivienda (%)

```{r}
#| code-fold: true
#| fig-width: 8
#| fig-align: center

ggplot(datos) +
  geom_sf(aes(fill = agua_entubada), color = "white", size = 0.1) +
  scale_fill_viridis_c(name = "Agua entubada", option = "E") +
  labs(title = "Viviendas con agua entubada dentro de la vivienda (%)", caption = "Fuente: INEGI - CPV 2020") +
  theme_void()
```

## Histograma

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-align: center

ggplot(datos) +
  geom_histogram(aes(agua_entubada), color = "black", fill = "#27AE60", binwidth = 5, na.rm = TRUE) +
  labs(title = "Viviendas con agua entubada (%)", x = "Porcentaje", y = "Frecuencia") +
  theme_bw()
```

## Gráfica de densidad

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-align: center

ggplot(datos) +
  geom_density(aes(agua_entubada), color = "black", fill = "#2ECC71", alpha = 0.6, na.rm = TRUE) +
  labs(title = "Densidad: Viviendas con agua entubada (%)", x = "Porcentaje", y = "Densidad") +
  theme_bw()
```

## Boxplot

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-align: center

ggplot(data = datos, aes(x = "", y = agua_entubada)) +
  geom_boxplot(fill = "#2ECC71", color = "#1E8449", alpha = 0.8, outlier.color = "#C0392B", width = 0.5, notch = TRUE, na.rm = TRUE) +
  scale_y_continuous(breaks = pretty_breaks(n = 8), labels = function(x) paste(x, "%")) +
  labs(title = "Boxplot: Viviendas con agua entubada (%)", y = "Porcentaje", x = "") +
  theme_bw()
```

## Gráfico de violín

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-align: center

ggplot(data = datos, aes(x = "", y = agua_entubada)) +
  geom_violin(fill = "#2ECC71", color = "#1E8449", alpha = 0.8, trim = FALSE, na.rm = TRUE) +
  geom_boxplot(width = 0.15, fill = "white", color = "#1E8449", na.rm = TRUE) +
  scale_y_continuous(breaks = pretty_breaks(n = 8), labels = function(x) paste(x, "%")) +
  labs(title = "Violín: Viviendas con agua entubada (%)", y = "Porcentaje", x = "") +
  theme_bw()
```

## Q-Q Plot (comparación de cuantiles)

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-align: center

ggplot(data = datos, aes(sample = agua_entubada)) +
  stat_qq(color = "#2ECC71", size = 2, alpha = 0.7, na.rm = TRUE) +
  stat_qq_line(color = "#C0392B", linewidth = 1, linetype = "dashed", na.rm = TRUE) +
  labs(title = "Gráfico Q-Q para Normalidad", subtitle = "Agua entubada (%)") +
  theme_bw()
```

## Dot Plot (Gráfico de puntos)

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-height: 16
#| fig-align: center

ggplot(data = datos, aes(x = agua_entubada, y = reorder(NOMGEO, agua_entubada))) +
  geom_point(color = "#2ECC71", size = 3, alpha = 0.8, na.rm = TRUE) +
  geom_segment(aes(x = 0, xend = agua_entubada, y = NOMGEO, yend = NOMGEO), color = "#BDC3C7", size = 0.5, na.rm = TRUE) +
  labs(title = "Dot Plot - Agua entubada por Municipio", y = "Municipios", x = "Porcentaje") +
  theme_bw()
```

# Población de 12 años y más económicamente activa (%)

```{r}
#| code-fold: true
#| fig-width: 8
#| fig-align: center

ggplot(datos) +
  geom_sf(aes(fill = pea), color = "white", size = 0.1) +
  scale_fill_viridis_c(name = "PEA", option = "A") +
  labs(title = "PEA (%) de los Municipios de San Luis Potosí", caption = "Fuente: INEGI - CPV 2020") +
  theme_void()
```

## Histograma

```{r}
#| code-fold: true
#| fig-width: 7
#| warning: false
#| fig-align: center

ggplot(datos) +
  geom_histogram(aes(pea), color = "black", fill = "#9B59B6", binwidth = 2, na.rm = TRUE) +
  labs(title = "PEA (%)", x = "PEA (%)", y = "Frecuencia") +
  theme_bw()
```

## Gráfica de densidad

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-align: center

ggplot(datos) +
  geom_density(aes(pea), color = "black", fill = "#8E44AD", alpha = 0.6, na.rm = TRUE) +
  labs(title = "Densidad: PEA (%)", x = "PEA (%)", y = "Densidad") +
  theme_bw()
```

## Boxplot

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-align: center
#| warning: false

ggplot(data = datos, aes(x = "", y = pea)) +
  geom_boxplot(fill = "#AF7AC5", color = "#7D3C98", alpha = 0.8, outlier.color = "#C0392B", width = 0.5, notch = TRUE, na.rm = TRUE) +
  scale_y_continuous(breaks = pretty_breaks(n = 8), labels = function(x) paste(x, "%")) +
  labs(title = "Boxplot: PEA (%)", y = "PEA (%)", x = "") +
  theme_bw()
```

## Gráfico de violín

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-align: center

ggplot(data = datos, aes(x = "", y = pea)) +
  geom_violin(fill = "#AF7AC5", color = "#7D3C98", alpha = 0.8, trim = FALSE, na.rm = TRUE) +
  geom_boxplot(width = 0.15, fill = "white", color = "#7D3C98", na.rm = TRUE) +
  scale_y_continuous(breaks = pretty_breaks(n = 8), labels = function(x) paste(x, "%")) +
  labs(title = "Violín: PEA (%)", y = "PEA (%)", x = "") +
  theme_bw()
```

## Q-Q Plot (comparación de cuantiles)

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-align: center
#| warning: false

ggplot(data = datos, aes(sample = pea)) +
  stat_qq(color = "#AF7AC5", size = 2, alpha = 0.7, na.rm = TRUE) +
  stat_qq_line(color = "#C0392B", linewidth = 1, linetype = "dashed", na.rm = TRUE) +
  labs(title = "Gráfico Q-Q para Normalidad", subtitle = "PEA (%)") +
  theme_bw()
```

## Dot Plot (Gráfico de puntos)

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-height: 16
#| fig-align: center

ggplot(data = datos, aes(x = pea, y = reorder(NOMGEO, pea))) +
  geom_point(color = "#8E44AD", size = 3, alpha = 0.8, na.rm = TRUE) +
  geom_segment(aes(x = 0, xend = pea, y = NOMGEO, yend = NOMGEO), color = "#BDC3C7", size = 0.5, na.rm = TRUE) +
  labs(title = "Dot Plot - PEA por Municipio", y = "Municipios", x = "PEA (%)") +
  theme_bw()
```

# Viviendas con piso de tierra (%)

```{r}
#| code-fold: true
#| fig-width: 8
#| fig-align: center

ggplot(datos) +
  geom_sf(aes(fill = piso_tierra), color = "white", size = 0.1) +
  scale_fill_viridis_c(name = "Piso de tierra", option = "B") +
  labs(title = "Viviendas con piso de tierra (%) de los Municipios de San Luis Potosí", caption = "Fuente: INEGI - CPV 2020") +
  theme_void()
```

## Histograma

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-align: center
#| warning: false

ggplot(datos) +
  geom_histogram(aes(piso_tierra), color = "black", fill = "#E74C3C", binwidth = 2, na.rm = TRUE) +
  labs(title = "Viviendas con piso de tierra (%)", x = "Porcentaje", y = "Frecuencia") +
  theme_bw()
```

## Gráfica de densidad

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-align: center

ggplot(datos) +
  geom_density(aes(piso_tierra), color = "black", fill = "#C0392B", alpha = 0.6, na.rm = TRUE) +
  labs(title = "Densidad: Viviendas con piso de tierra (%)", x = "Porcentaje", y = "Densidad") +
  theme_bw()
```

## Boxplot

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-align: center
#| warning: false

ggplot(data = datos, aes(x = "", y = piso_tierra)) +
  geom_boxplot(fill = "#EC7063", color = "#943126", alpha = 0.8, outlier.color = "#2C3E50", width = 0.5, notch = TRUE, na.rm = TRUE) +
  scale_y_continuous(breaks = pretty_breaks(n = 8), labels = function(x) paste(x, "%")) +
  labs(title = "Boxplot: Viviendas con piso de tierra (%)", y = "Porcentaje", x = "") +
  theme_bw()
```

## Gráfico de violín

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-align: center

ggplot(data = datos, aes(x = "", y = piso_tierra)) +
  geom_violin(fill = "#EC7063", color = "#943126", alpha = 0.8, trim = FALSE, na.rm = TRUE) +
  geom_boxplot(width = 0.15, fill = "white", color = "#943126", na.rm = TRUE) +
  scale_y_continuous(breaks = pretty_breaks(n = 8), labels = function(x) paste(x, "%")) +
  labs(title = "Violín: Viviendas con piso de tierra (%)", y = "Porcentaje", x = "") +
  theme_bw()
```

## Q-Q Plot (comparación de cuantiles)

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-align: center
#| warning: false

ggplot(data = datos, aes(sample = piso_tierra)) +
  stat_qq(color = "#EC7063", size = 2, alpha = 0.7, na.rm = TRUE) +
  stat_qq_line(color = "#2C3E50", linewidth = 1, linetype = "dashed", na.rm = TRUE) +
  labs(title = "Gráfico Q-Q para Normalidad", subtitle = "Piso de tierra (%)") +
  theme_bw()
```

## Dot Plot (Gráfico de puntos)

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-height: 16
#| fig-align: center

ggplot(data = datos, aes(x = piso_tierra, y = reorder(NOMGEO, piso_tierra))) +
  geom_point(color = "#C0392B", size = 3, alpha = 0.8, na.rm = TRUE) +
  geom_segment(aes(x = 0, xend = piso_tierra, y = NOMGEO, yend = NOMGEO), color = "#BDC3C7", size = 0.5, na.rm = TRUE) +
  labs(title = "Dot Plot - Piso de tierra por Municipio", y = "Municipios", x = "Porcentaje") +
  theme_bw()
```

# Relación entre viviendas con agua entubada y piso de tierra

```{r}
#| code-fold: true
#| fig-width: 7
#| fig-align: center
#| warning: false

ggplot(datos) +
  geom_point(aes(x = agua_entubada, y = piso_tierra), color = "#2980B9", size = 3, alpha = 0.8) +
  geom_smooth(aes(x = agua_entubada, y = piso_tierra), method = "lm", color = "#E74C3C", se = TRUE) +
  labs(
    title = "Relación entre Agua Entubada y Piso de Tierra",
    subtitle = "Estado de San Luis Potosí",
    x = "Viviendas con agua entubada (%)", 
    y = "Viviendas con piso de tierra (%)"
  ) +
  scale_x_continuous(breaks = pretty_breaks(n = 8), labels = function(x) paste(x, "%")) +
  scale_y_continuous(breaks = pretty_breaks(n = 6), labels = function(x) paste(x, "%")) +
  theme_bw()
```

# COMENTARIO FINAL / CONCLUSIÓN

A partir del análisis exploratorio realizado, se comprueba la existencia de contrastes marcados entre los distintos municipios del estado de San Luis Potosí en los indicadores sociodemográficos estudiados. Mientras que variables como la escolaridad y la población económicamente activa (PEA) muestran comportamientos más centrados, el porcentaje de población hablante de lengua indígena refleja una dispersión considerable, evidenciando concentración alta en determinadas regiones del estado.

Por otro lado, las condiciones de infraestructura en las viviendas revelan asimetrías importantes. El gráfico de dispersión confirma una relación inversa clara entre el acceso al agua entubada y la presencia de pisos de tierra: aquellos municipios que registran mayores coberturas de servicios básicos muestran menores índices de vulnerabilidad habitacional. En conjunto, este EDA subraya la utilidad de la estadística descriptiva y espacial para identificar las brechas de desarrollo regional en San Luis Potosí.
# =====================================================
# TFM_Greenhouses
# 01. Exploración y depuración de variables edáficas
# =====================================================


library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)

# Importar metadatos
metadata <- read_excel(
  "data/raw/20261008_MetadataINV.xlsx",
  sheet = "Ready"
)

# Seleccionar únicamente muestras de suelo
soil <- metadata %>%
  filter(Sampling == "Soil")

# Comprobaciones iniciales
dim(metadata)
dim(soil)
names(soil)

# =====================================================
# 02. Comprobación de tipos de variables edáficas
# =====================================================

# Variables fisicoquímicas de interés
soil_vars <- c(
  "pH", "EC", "TOC", "TN", "WRA",
  "CIC_Ca", "CIC_Mg", "CIC_Na", "CIC_K",
  "NOx", "PO4", "SO4", "Cl",
  "Mn", "Fe", "Cu", "Mo"
)

# Comprobar el tipo de dato de cada variable
sapply(soil[soil_vars], class)

# =====================================================
# 03. Exploración de valores ausentes
# =====================================================

# Número de valores ausentes por variable edáfica
na_count <- sapply(soil[soil_vars], function(x) sum(is.na(x)))

# Porcentaje de valores ausentes respecto a las 74 muestras
na_percent <- round(100 * na_count / nrow(soil), 2)

# Tabla resumen
missing_summary <- data.frame(
  Variable = soil_vars,
  NA_count = as.integer(na_count),
  NA_percent = as.numeric(na_percent)
)

# Mostrar las variables con más valores ausentes primero
missing_summary <- missing_summary %>%
  arrange(desc(NA_count))

print(missing_summary)

# =====================================================
# 04. Estadística descriptiva de variables edáficas
# =====================================================

soil_descriptives <- soil %>%
  summarise(
    across(
      all_of(soil_vars),
      list(
        n = ~sum(!is.na(.x)),
        mean = ~mean(.x),
        sd = ~sd(.x),
        median = ~median(.x),
        min = ~min(.x),
        max = ~max(.x)
      ),
      .names = "{.col}_{.fn}"
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = c("Variable", ".value"),
    names_pattern = "^(.*)_(n|mean|sd|median|min|max)$"
  ) %>%
  mutate(
    across(c(mean, sd, median, min, max), ~round(.x, 3))
  )

print(soil_descriptives, n = Inf)

# =====================================================
# 05. Exploración gráfica de distribuciones
# =====================================================

# Pasar las variables edáficas a formato largo
soil_long <- soil %>%
  select(all_of(soil_vars)) %>%
  pivot_longer(
    cols = everything(),
    names_to = "Variable",
    values_to = "Value"
  )

# Histogramas individuales por variable
ggplot(soil_long, aes(x = Value)) +
  geom_histogram(
    bins = 20,
    fill = "steelblue",
    color = "white"
  ) +
  facet_wrap(
    ~ Variable,
    scales = "free",
    ncol = 4
  ) +
  labs(
    title = "Distribución de las variables edáficas",
    subtitle = "Muestras de suelo (n = 74)",
    x = "Valor",
    y = "Frecuencia"
  ) +
  theme_bw()
# =====================================================
# 06. Cuantificación de la asimetría
# =====================================================

# Función para calcular el coeficiente de asimetría
skewness_fun <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  
  if (n < 3 || sd(x) == 0) return(NA_real_)
  
  m <- mean(x)
  m2 <- mean((x - m)^2)
  m3 <- mean((x - m)^3)
  
  m3 / (m2^(3/2))
}

# Calcular la asimetría para cada variable
soil_skewness <- data.frame(
  Variable = soil_vars,
  Skewness = sapply(soil[soil_vars], skewness_fun)
) %>%
  arrange(desc(Skewness))

print(soil_skewness, row.names = FALSE)
### Existe asimetría positiva en todas las variables, pH no tendría asimetría, 
### Por ello, transformamos

# =====================================================
# 07. Evaluación exploratoria de transformación log1p
# =====================================================

# Aplicar log(1 + x) a las variables edáficas
soil_log <- soil %>%
  mutate(
    across(
      all_of(soil_vars),
      log1p
    )
  )

# Comparar la asimetría antes y después
skewness_comparison <- data.frame(
  Variable = soil_vars,
  Original = sapply(soil[soil_vars], skewness_fun),
  Log1p = sapply(soil_log[soil_vars], skewness_fun)
) %>%
  mutate(
    Reduction = round(
      abs(Original) - abs(Log1p),
      3
    )
  ) %>%
  arrange(desc(abs(Original)))

print(skewness_comparison, row.names = FALSE)

# =====================================================
# 08. Identificación de muestras con valores extremos
# =====================================================

# Cinco muestras con los valores más altos de NOx
soil %>%
  select(Code, Greenhouse_id, NOx, EC, Cl) %>%
  arrange(desc(NOx)) %>%
  slice_head(n = 5)
# =====================================================
# 09. Sensibilidad de las correlaciones a F21-16S
# =====================================================

# Variables seleccionadas
vars_sales <- c("NOx", "EC", "Cl")

# Correlaciones de Pearson con todas las muestras
cor_todas <- cor(
  soil[vars_sales],
  method = "pearson"
)

# Correlaciones de Pearson excluyendo temporalmente F21-16S
cor_sin_extremo <- soil %>%
  filter(Code != "F21-16S") %>%
  select(all_of(vars_sales)) %>%
  cor(method = "pearson")

# Mostrar resultados
round(cor_todas, 3)
round(cor_sin_extremo, 3)

# =====================================================
# 10. Correlaciones de Spearman: NOx, EC y Cl
# =====================================================

# Spearman con las 74 muestras
cor_spearman_todas <- cor(
  soil[vars_sales],
  method = "spearman"
)

# Spearman sin F21-16S (análisis de sensibilidad)
cor_spearman_sin_extremo <- soil %>%
  filter(Code != "F21-16S") %>%
  select(all_of(vars_sales)) %>%
  cor(method = "spearman")

# Comparación
round(cor_spearman_todas, 3)
round(cor_spearman_sin_extremo, 3)

# =====================================================
# 11. Matriz de correlaciones edáficas TODAS VARIABLES (Spearman)
# =====================================================

# Seleccionar las 17 variables fisicoquímicas
soil_numeric <- soil %>%
  select(all_of(soil_vars))

# Calcular matriz de correlaciones
cor_soil_spearman <- cor(
  soil_numeric,
  method = "spearman"
)

# Mostrar matriz redondeada
round(cor_soil_spearman, 2)

# =====================================================
# 12. Mapa de calor de correlaciones de Spearman
# =====================================================

# Convertir la matriz de correlaciones a formato largo
cor_long <- as.data.frame(as.table(cor_soil_spearman))

names(cor_long) <- c("Variable1", "Variable2", "Correlation")

# Mantener el orden original de las variables
cor_long$Variable1 <- factor(
  cor_long$Variable1,
  levels = soil_vars
)

cor_long$Variable2 <- factor(
  cor_long$Variable2,
  levels = rev(soil_vars)
)

# Representar el mapa de calor
ggplot(cor_long, aes(x = Variable1, y = Variable2, fill = Correlation)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(
    low = "#B2182B",
    mid = "white",
    high = "#2166AC",
    midpoint = 0,
    limits = c(-1, 1),
    name = "Spearman\nrho"
  ) +
  coord_equal() +
  labs(
    title = "Correlaciones entre variables edáficas",
    subtitle = "Spearman | Muestras Soil (n = 74)",
    x = NULL,
    y = NULL
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank()
  )
# =====================================================
# 13. Preparación exploratoria de datos para PCA
# =====================================================

# Variables que conservamos sin transformar
vars_originales <- c("pH", "Cu")

# Variables candidatas a transformación log1p
vars_log <- setdiff(soil_vars, vars_originales)

# Crear una copia transformada
soil_pca_data <- soil %>%
  select(all_of(soil_vars)) %>%
  mutate(
    across(all_of(vars_log), log1p)
  )

# Comprobar que no se han generado valores no finitos
colSums(!is.finite(as.matrix(soil_pca_data)))

# Comprobar que todas las variables tienen variación
sapply(soil_pca_data, sd)

# =====================================================
# 14. Análisis de componentes principales (PCA)
# =====================================================

# PCA con variables centradas y estandarizadas
pca_soil <- prcomp(
  soil_pca_data,
  center = TRUE,
  scale. = TRUE
)

# Porcentaje de varianza explicada por cada componente
var_explicada <- 100 * pca_soil$sdev^2 /
  sum(pca_soil$sdev^2)

# Tabla resumen
pca_varianza <- data.frame(
  Componente = paste0("PC", seq_along(var_explicada)),
  Varianza_pct = round(var_explicada, 2),
  Acumulada_pct = round(cumsum(var_explicada), 2)
)

print(pca_varianza)
# =====================================================
# 15. Cargas de las variables en los componentes
# =====================================================

# Extraer las cargas de los tres primeros componentes
pca_loadings <- as.data.frame(
  pca_soil$rotation[, 1:3]
)

# Incorporar los nombres de las variables
pca_loadings$Variable <- rownames(pca_loadings)

# Ordenar por la contribución absoluta a PC1
pca_loadings <- pca_loadings %>%
  select(Variable, PC1, PC2, PC3) %>%
  arrange(desc(abs(PC1)))

# Mostrar las cargas redondeadas
print(
  pca_loadings %>%
    mutate(across(c(PC1, PC2, PC3), ~round(.x, 3))),
  row.names = FALSE
)
# =====================================================
# 16. Representación de las muestras en PC1 y PC2
# =====================================================

# Extraer puntuaciones de las muestras
pca_scores <- as.data.frame(pca_soil$x[, 1:2])

# Incorporar identificadores
pca_scores$Code <- soil$Code
pca_scores$Greenhouse_id <- soil$Greenhouse_id

# Representar las muestras
ggplot(pca_scores, aes(x = PC1, y = PC2)) +
  geom_hline(yintercept = 0, linetype = "dashed",
             color = "grey70") +
  geom_vline(xintercept = 0, linetype = "dashed",
             color = "grey70") +
  geom_point(color = "steelblue", size = 2.5, alpha = 0.8) +
  geom_text(
    data = subset(pca_scores, Code == "F21-16S"),
    aes(label = Code),
    vjust = -1,
    color = "red",
    size = 4
  ) +
  labs(
    title = "PCA de las propiedades edáficas",
    subtitle = "74 muestras de suelo",
    x = paste0("PC1 (", round(var_explicada[1], 1), " %)"),
    y = paste0("PC2 (", round(var_explicada[2], 1), " %)")
  ) +
  coord_equal() +
  theme_bw()
# =====================================================
# 17. Análisis de sensibilidad del PCA
# =====================================================

# Identificar la muestra extrema
indice_extremo <- soil$Code == "F21-16S"

# Comprobar que se identifica exactamente una muestra
stopifnot(sum(indice_extremo) == 1)

# Crear conjunto de sensibilidad (73 muestras)
soil_pca_sensibilidad <- soil_pca_data[
  !indice_extremo, ,
  drop = FALSE
]

# Repetir PCA con las mismas transformaciones
pca_sin_extremo <- prcomp(
  soil_pca_sensibilidad,
  center = TRUE,
  scale. = TRUE
)

# Calcular varianza explicada
var_sin_extremo <- 100 * pca_sin_extremo$sdev^2 /
  sum(pca_sin_extremo$sdev^2)

# Comparar los tres primeros componentes
comparacion_pca <- data.frame(
  Componente = paste0("PC", 1:3),
  PCA_74 = round(var_explicada[1:3], 2),
  PCA_73 = round(var_sin_extremo[1:3], 2)
)

print(comparacion_pca)
# =====================================================
# 18. Comparación de las cargas de PC1
# =====================================================

# Extraer las cargas del primer componente
cargas_pc1_74 <- pca_soil$rotation[, "PC1"]
cargas_pc1_73 <- pca_sin_extremo$rotation[, "PC1"]

# Alinear los signos de ambos componentes
# (el signo de un componente principal es arbitrario)
if (sum(cargas_pc1_74 * cargas_pc1_73) < 0) {
  cargas_pc1_73 <- -cargas_pc1_73
}

# Crear tabla comparativa
comparacion_cargas_pc1 <- data.frame(
  Variable = names(cargas_pc1_74),
  PC1_74 = round(as.numeric(cargas_pc1_74), 3),
  PC1_73 = round(as.numeric(cargas_pc1_73), 3)
) %>%
  arrange(desc(abs(PC1_74)))

print(comparacion_cargas_pc1, row.names = FALSE)

# Similitud entre los vectores de cargas
similitud_pc1 <- sum(cargas_pc1_74 * cargas_pc1_73)

round(similitud_pc1, 3)

# =====================================================
# 19. Estabilidad de los tres primeros componentes
# =====================================================

# Comparar los vectores de cargas de PC1, PC2 y PC3
similitud_componentes <- sapply(1:3, function(i) {
  
  cargas_74 <- pca_soil$rotation[, i]
  cargas_73 <- pca_sin_extremo$rotation[, i]
  
  # Valor absoluto porque el signo de cada componente es arbitrario
  abs(sum(cargas_74 * cargas_73))
  
})

# Crear tabla resumen
estabilidad_pca <- data.frame(
  Componente = paste0("PC", 1:3),
  Similitud = round(similitud_componentes, 3)
)

print(estabilidad_pca, row.names = FALSE)

# =====================================================
# 20. Biplot exploratorio del PCA (PC1 y PC2)
# =====================================================

# Cargas de las variables en los dos primeros componentes
pca_vectors <- as.data.frame(pca_soil$rotation[, 1:2])
pca_vectors$Variable <- rownames(pca_vectors)

# Escalar las flechas para representarlas junto a las muestras
factor_flechas <- 0.8 * min(
  max(abs(pca_scores$PC1)) / max(abs(pca_vectors$PC1)),
  max(abs(pca_scores$PC2)) / max(abs(pca_vectors$PC2))
)

pca_vectors$PC1 <- pca_vectors$PC1 * factor_flechas
pca_vectors$PC2 <- pca_vectors$PC2 * factor_flechas

# Construir biplot
ggplot(pca_scores, aes(x = PC1, y = PC2)) +
  geom_hline(yintercept = 0, linetype = "dashed",
             color = "grey70") +
  geom_vline(xintercept = 0, linetype = "dashed",
             color = "grey70") +
  geom_point(color = "steelblue", size = 2, alpha = 0.7) +
  geom_segment(
    data = pca_vectors,
    aes(x = 0, y = 0, xend = PC1, yend = PC2),
    inherit.aes = FALSE,
    arrow = arrow(length = grid::unit(0.2, "cm")),
    color = "firebrick",
    linewidth = 0.6
  ) +
  geom_text(
    data = pca_vectors,
    aes(x = PC1, y = PC2, label = Variable),
    inherit.aes = FALSE,
    color = "firebrick",
    size = 3,
    hjust = -0.1
  ) +
  labs(
    title = "Biplot del PCA de propiedades edáficas",
    subtitle = "74 muestras de suelo | Variables transformadas y estandarizadas",
    x = paste0("PC1 (", round(var_explicada[1], 1), " %)"),
    y = paste0("PC2 (", round(var_explicada[2], 1), " %)")
  ) +
  theme_bw()

# =====================================================
# 21. Contribución de las variables al PCA
# =====================================================

# Contribución porcentual de cada variable
contribuciones_pca <- data.frame(
  Variable = rownames(pca_soil$rotation),
  PC1 = 100 * pca_soil$rotation[, 1]^2,
  PC2 = 100 * pca_soil$rotation[, 2]^2
)

# Ordenar por contribución a PC1
contribuciones_pca <- contribuciones_pca %>%
  arrange(desc(PC1))

# Mostrar resultados
print(
  contribuciones_pca %>%
    mutate(across(c(PC1, PC2), ~round(.x, 2))),
  row.names = FALSE
)

# Comprobar que cada columna suma el 100 %
colSums(contribuciones_pca[, c("PC1", "PC2")])

# =====================================================
# 22. Biplot simplificado según contribuciones
# =====================================================

# Umbral de contribución media
umbral_contribucion <- 100 / length(soil_vars)

# Variables con contribución superior a la media
vars_destacadas <- contribuciones_pca %>%
  filter(
    PC1 > umbral_contribucion |
      PC2 > umbral_contribucion
  ) %>%
  pull(Variable)

# Preparar las flechas destacadas
vectores_destacados <- pca_vectors %>%
  filter(Variable %in% vars_destacadas)

# Biplot simplificado
ggplot(pca_scores, aes(x = PC1, y = PC2)) +
  geom_hline(yintercept = 0, linetype = "dashed",
             color = "grey70") +
  geom_vline(xintercept = 0, linetype = "dashed",
             color = "grey70") +
  geom_point(
    color = "steelblue",
    size = 2,
    alpha = 0.7
  ) +
  geom_segment(
    data = pca_vectors,
    aes(x = 0, y = 0, xend = PC1, yend = PC2),
    inherit.aes = FALSE,
    arrow = arrow(length = grid::unit(0.15, "cm")),
    color = "grey65",
    linewidth = 0.4
  ) +
  geom_text(
    data = vectores_destacados,
    aes(x = PC1, y = PC2, label = Variable),
    inherit.aes = FALSE,
    color = "firebrick",
    size = 3.5,
    check_overlap = TRUE
  ) +
  labs(
    title = "PCA de las propiedades edáficas",
    subtitle = "74 muestras de suelo | Variables destacadas por contribución",
    x = paste0("PC1 (", round(var_explicada[1], 1), " %)"),
    y = paste0("PC2 (", round(var_explicada[2], 1), " %)")
  ) +
  theme_bw()

# =====================================================
# 23. Sensibilidad del PCA a las transformaciones
# =====================================================

# PCA con variables originales, sin log1p
# pero centradas y estandarizadas
pca_original <- prcomp(
  soil_numeric,
  center = TRUE,
  scale. = TRUE
)

# Varianza explicada del PCA sin transformar
var_original <- 100 * pca_original$sdev^2 /
  sum(pca_original$sdev^2)

# Comparación de varianza explicada
comparacion_transformacion <- data.frame(
  Componente = paste0("PC", 1:3),
  PCA_transformado = round(var_explicada[1:3], 2),
  PCA_original = round(var_original[1:3], 2)
)

print(comparacion_transformacion, row.names = FALSE)

# Similitud de cargas entre ambos PCA
similitud_transformacion <- sapply(1:3, function(i) {
  abs(sum(
    pca_soil$rotation[, i] *
      pca_original$rotation[, i]
  ))
})

print(round(similitud_transformacion, 3))
# =====================================================
# 24. Comparación cruzada de componentes del PCA
# =====================================================

# Comparar las orientaciones de los tres primeros componentes
comparacion_cruzada <- abs(
  t(pca_soil$rotation[, 1:3]) %*%
    pca_original$rotation[, 1:3]
)

# Mostrar matriz de similitudes
round(comparacion_cruzada, 3)
# =====================================================
# 25. Comparación ampliada de componentes
# =====================================================

# Comparar PC1-PC3 transformados con PC1-PC6 originales
comparacion_ampliada <- abs(
  t(pca_soil$rotation[, 1:3]) %*%
    pca_original$rotation[, 1:6]
)

round(comparacion_ampliada, 3)
print(comparacion_transformacion, row.names = FALSE)
# =====================================================
# 27. Distribución de muestras por invernadero
# =====================================================

muestras_invernadero <- soil %>%
  count(Greenhouse_id, name = "n_muestras") %>%
  arrange(desc(n_muestras))

# Número de muestras por invernadero
print(muestras_invernadero, n = Inf)

# Resumen de la distribución
summary(muestras_invernadero$n_muestras)

# Número de invernaderos representados
n_distinct(soil$Greenhouse_id)
# =====================================================
# 28. Estructura de propietarios e invernaderos
# =====================================================

estructura_muestreo <- soil %>%
  distinct(Owner_id, Greenhouse_id) %>%
  arrange(Owner_id, Greenhouse_id)

print(estructura_muestreo, n = Inf)

# Número de propietarios
n_distinct(soil$Owner_id)

# Número de identificadores de invernadero
n_distinct(soil$Greenhouse_id)

print(estructura_muestreo, n = Inf)

# =====================================================
# 30. Variabilidad dentro de cada invernadero
# =====================================================

variabilidad_invernadero <- soil %>%
  group_by(Greenhouse_id) %>%
  summarise(
    n = n(),
    sd_pH = sd(pH),
    sd_EC = sd(EC),
    sd_TOC = sd(TOC),
    .groups = "drop"
  ) %>%
  arrange(desc(n))

print(variabilidad_invernadero, n = Inf)

# =====================================================
# 31. Variabilidad entre y dentro de invernaderos
# =====================================================

descomponer_variabilidad <- function(variable) {
  
  datos <- soil %>%
    select(Greenhouse_id, all_of(variable)) %>%
    rename(valor = all_of(variable))
  
  media_global <- mean(datos$valor)
  
  resumen <- datos %>%
    group_by(Greenhouse_id) %>%
    summarise(
      n = n(),
      media = mean(valor),
      SC_dentro = sum((valor - mean(valor))^2),
      .groups = "drop"
    )
  
  SC_entre <- sum(
    resumen$n * (resumen$media - media_global)^2
  )
  
  SC_dentro <- sum(resumen$SC_dentro)
  
  data.frame(
    Variable = variable,
    Porcentaje_entre = round(
      100 * SC_entre / (SC_entre + SC_dentro), 2
    ),
    Porcentaje_dentro = round(
      100 * SC_dentro / (SC_entre + SC_dentro), 2
    )
  )
}

comparacion_variabilidad <- bind_rows(
  lapply(c("pH", "EC", "TOC"), descomponer_variabilidad)
)

print(comparacion_variabilidad, row.names = FALSE)
# =====================================================
# 32. Preparación del PCA por invernadero
# =====================================================

# Media de las variables edáficas por invernadero
soil_invernadero <- soil %>%
  group_by(Greenhouse_id) %>%
  summarise(
    across(all_of(soil_vars), mean),
    .groups = "drop"
  )

# Aplicar las mismas transformaciones que en el PCA principal
soil_invernadero_pca <- soil_invernadero %>%
  select(all_of(soil_vars)) %>%
  mutate(
    across(
      all_of(setdiff(soil_vars, c("pH", "Cu"))),
      log1p
    )
  )

# Comprobar dimensiones
dim(soil_invernadero_pca)

# Comprobar que todas las variables tienen variabilidad
sapply(soil_invernadero_pca, sd)

# =====================================================
# 33. PCA a nivel de invernadero
# =====================================================

# PCA con las 26 observaciones (una por invernadero)
pca_invernadero <- prcomp(
  soil_invernadero_pca,
  center = TRUE,
  scale. = TRUE
)

# Porcentaje de varianza explicada
var_invernadero <- 100 *
  pca_invernadero$sdev^2 /
  sum(pca_invernadero$sdev^2)

# Comparación con el PCA de las 74 muestras
comparacion_pca_niveles <- data.frame(
  Componente = paste0("PC", 1:3),
  PCA_74_muestras = round(var_explicada[1:3], 2),
  PCA_26_invernaderos = round(var_invernadero[1:3], 2)
)

print(comparacion_pca_niveles, row.names = FALSE)

# Similitud de orientación de los componentes
similitud_niveles <- abs(
  t(pca_soil$rotation[, 1:3]) %*%
    pca_invernadero$rotation[, 1:3]
)

round(similitud_niveles, 3)
# =====================================================
# 35. Gráfico del PCA a nivel de invernadero
# =====================================================

scores_invernadero <- as.data.frame(
  pca_invernadero$x[, 1:2]
)

scores_invernadero$Greenhouse_id <-
  soil_invernadero$Greenhouse_id

ggplot(
  scores_invernadero,
  aes(x = PC1, y = PC2)
) +
  geom_hline(yintercept = 0, color = "grey80") +
  geom_vline(xintercept = 0, color = "grey80") +
  geom_point(color = "steelblue", size = 3) +
  geom_text(
    aes(label = Greenhouse_id),
    vjust = -0.7,
    size = 3,
    check_overlap = TRUE
  ) +
  labs(
    title = "PCA de propiedades edáficas por invernadero",
    subtitle = "26 invernaderos; medias de 17 variables",
    x = paste0("PC1 (", round(var_invernadero[1], 1), " %)"),
    y = paste0("PC2 (", round(var_invernadero[2], 1), " %)")
  ) +
  theme_minimal()

# =====================================================
# 36. Cargas del PCA por invernadero
# =====================================================

cargas_invernadero <- data.frame(
  Variable = rownames(pca_invernadero$rotation),
  PC1 = pca_invernadero$rotation[, 1],
  PC2 = pca_invernadero$rotation[, 2]
)

# Ordenar por importancia absoluta en PC1
cargas_invernadero <- cargas_invernadero %>%
  arrange(desc(abs(PC1)))

print(cargas_invernadero, row.names = FALSE)

# =====================================================
# 37. Sensibilidad del PCA por invernadero a FUN3
# =====================================================

# Excluir temporalmente FUN3
datos_sin_FUN3 <- soil_invernadero_pca[
  soil_invernadero$Greenhouse_id != "FUN3",
  ,
  drop = FALSE
]

# Recalcular el PCA
pca_sin_FUN3 <- prcomp(
  datos_sin_FUN3,
  center = TRUE,
  scale. = TRUE
)

# Varianza explicada
var_sin_FUN3 <- 100 *
  pca_sin_FUN3$sdev^2 /
  sum(pca_sin_FUN3$sdev^2)

comparacion_FUN3 <- data.frame(
  Componente = paste0("PC", 1:3),
  Con_FUN3 = round(var_invernadero[1:3], 2),
  Sin_FUN3 = round(var_sin_FUN3[1:3], 2)
)

print(comparacion_FUN3, row.names = FALSE)

# Comparar orientaciones de los componentes
similitud_FUN3 <- abs(
  t(pca_invernadero$rotation[, 1:3]) %*%
    pca_sin_FUN3$rotation[, 1:3]
)

round(similitud_FUN3, 3)

# =====================================================
# 39. Tabla de puntuaciones del PCA por invernadero
# =====================================================

resultados_pca_invernadero <- data.frame(
  Greenhouse_id = soil_invernadero$Greenhouse_id,
  PC1 = pca_invernadero$x[, 1],
  PC2 = pca_invernadero$x[, 2],
  PC3 = pca_invernadero$x[, 3]
)

# Ordenar por puntuación en PC1, de mayor a menor
resultados_pca_invernadero <- resultados_pca_invernadero %>%
  arrange(desc(PC1))

print(resultados_pca_invernadero, row.names = FALSE)
# =====================================================
# 40. Exportar puntuaciones del PCA por invernadero
# =====================================================

# Crear carpeta de resultados si no existe
dir.create(
  "results",
  showWarnings = FALSE
)

# Exportar tabla
write.csv(
  resultados_pca_invernadero,
  file = "results/pca_invernaderos_scores.csv",
  row.names = FALSE
)

# Comprobar que el archivo existe
file.exists("results/pca_invernaderos_scores.csv")

# =====================================================
# 41. Exportar cargas del PCA por invernadero
# =====================================================

write.csv(
  cargas_invernadero,
  file = "results/pca_invernaderos_cargas.csv",
  row.names = FALSE
)

# Comprobar que el archivo existe
file.exists("results/pca_invernaderos_cargas.csv")
# =====================================================
# 42. Exportar varianza explicada del PCA por invernadero
# =====================================================

tabla_varianza_invernadero <- data.frame(
  Componente = paste0("PC", seq_along(var_invernadero)),
  Varianza_porcentaje = round(var_invernadero, 2),
  Varianza_acumulada = round(cumsum(var_invernadero), 2)
)

write.csv(
  tabla_varianza_invernadero,
  file = "results/pca_invernaderos_varianza.csv",
  row.names = FALSE
)

# Comprobar que se ha guardado
file.exists("results/pca_invernaderos_varianza.csv")

# =====================================================
# 65. Exploración de las prácticas de manejo
# =====================================================

# Solarización
table(soil$Solarization_time, useNA = "ifany")

# Incorporación de restos de cultivo
table(soil$Crop_residues, useNA = "ifany")

# Aplicación de estiércol o compost
table(soil$Manure_or_compost, useNA = "ifany")

# =====================================================
# 66. Consistencia de las prácticas por invernadero
# =====================================================

consistencia_manejo <- soil %>%
  group_by(Greenhouse_id) %>%
  summarise(
    n_solarizacion = n_distinct(Solarization_time),
    n_restos = n_distinct(Crop_residues),
    n_estiercol = n_distinct(Manure_or_compost),
    .groups = "drop"
  )

# Mostrar solo invernaderos con más de una categoría
consistencia_manejo %>%
  filter(
    n_solarizacion > 1 |
      n_restos > 1 |
      n_estiercol > 1
  )

# =====================================================
# 67. Distribución de prácticas por invernadero
# =====================================================

manejo_invernadero <- soil %>%
  group_by(Greenhouse_id) %>%
  summarise(
    Solarization_time = first(Solarization_time),
    Crop_residues = first(Crop_residues),
    Manure_or_compost = first(Manure_or_compost),
    .groups = "drop"
  )

# Número de invernaderos por categoría
table(manejo_invernadero$Solarization_time)

table(manejo_invernadero$Crop_residues)

table(manejo_invernadero$Manure_or_compost)

# =====================================================
# 68. Asociación entre prácticas de manejo
# =====================================================

# Restos de cultivo y estiércol/compost
table(
  manejo_invernadero$Crop_residues,
  manejo_invernadero$Manure_or_compost
)

# Solarización y estiércol/compost
table(
  manejo_invernadero$Solarization_time,
  manejo_invernadero$Manure_or_compost
)

# Solarización y restos de cultivo
table(
  manejo_invernadero$Solarization_time,
  manejo_invernadero$Crop_residues
)

# =====================================================
# 69. Consistencia del manejo entre propietarios
# =====================================================

manejo_propietarios <- soil %>%
  distinct(
    Owner_id,
    Greenhouse_id,
    Solarization_time,
    Crop_residues,
    Manure_or_compost
  ) %>%
  group_by(Owner_id) %>%
  summarise(
    n_invernaderos = n_distinct(Greenhouse_id),
    n_solarizacion = n_distinct(Solarization_time),
    n_restos = n_distinct(Crop_residues),
    n_estiercol = n_distinct(Manure_or_compost),
    .groups = "drop"
  )

# Mostrar propietarios con varios invernaderos
manejo_propietarios %>%
  filter(n_invernaderos > 1)

# =====================================================
# 70. Tabla de prácticas de manejo por invernadero
# =====================================================

tabla_manejo <- soil %>%
  distinct(
    Owner_id,
    Greenhouse_id,
    Solarization_time,
    Crop_residues,
    Manure_or_compost
  ) %>%
  arrange(Owner_id, Greenhouse_id)

print(tabla_manejo, n = Inf)

# =====================================================
# 72. Integración del PCA edáfico y las prácticas de manejo
# =====================================================

# Cargar las coordenadas del PCA por invernadero
pca_scores <- read.csv(
  "results/pca_invernaderos_scores.csv"
)

# Unir las coordenadas con las prácticas de manejo
pca_manejo <- pca_scores %>%
  left_join(
    tabla_manejo,
    by = "Greenhouse_id"
  )

# Comprobar las dimensiones
dim(pca_manejo)

# Comprobar si hay invernaderos sin información de manejo
colSums(is.na(pca_manejo))

# Visualizar las primeras filas
head(pca_manejo)

# =====================================================
# 73. PCA edáfico según aplicación de estiércol/compost
# =====================================================

library(ggplot2)

grafico_pca_estiercol <- ggplot(
  pca_manejo_invernaderos,
  aes(
    x = PC1,
    y = PC2,
    color = Manure_or_compost
  )
) +
  geom_point(size = 3, alpha = 0.85) +
  geom_text(
    aes(label = Greenhouse_id),
    vjust = -0.8,
    size = 3,
    show.legend = FALSE
  ) +
  labs(
    title = "PCA edáfico por invernadero",
    subtitle = "Aplicación de estiércol o compost",
    x = "PC1 (46,88 %)",
    y = "PC2 (14,89 %)",
    color = "Estiércol/compost"
  ) +
  theme_bw()

print(grafico_pca_estiercol)

# =====================================================
# 74. Resumen del PCA según estiércol o compost
# =====================================================

resumen_pca_estiercol <- pca_manejo_invernaderos %>%
  group_by(Manure_or_compost) %>%
  summarise(
    n_invernaderos = n(),
    media_PC1 = mean(PC1),
    mediana_PC1 = median(PC1),
    sd_PC1 = sd(PC1),
    media_PC2 = mean(PC2),
    mediana_PC2 = median(PC2),
    sd_PC2 = sd(PC2),
    .groups = "drop"
  )

print(resumen_pca_estiercol, width = Inf)

# =====================================================
# 75. Sensibilidad de PC1 a FUN3 y FUN2
# =====================================================

resumen_sensibilidad <- pca_manejo_invernaderos %>%
  filter(!Greenhouse_id %in% c("FUN3", "FUN2")) %>%
  group_by(Manure_or_compost) %>%
  summarise(
    n_invernaderos = n(),
    media_PC1 = mean(PC1),
    mediana_PC1 = median(PC1),
    sd_PC1 = sd(PC1),
    .groups = "drop"
  )

print(resumen_sensibilidad, width = Inf)
# =====================================================
# 76. PCA edáfico según incorporación de restos de cultivo
# =====================================================

grafico_pca_restos <- ggplot(
  pca_manejo_invernaderos,
  aes(
    x = PC1,
    y = PC2,
    color = Crop_residues
  )
) +
  geom_point(size = 3, alpha = 0.85) +
  geom_text(
    aes(label = Greenhouse_id),
    vjust = -0.8,
    size = 3,
    show.legend = FALSE
  ) +
  labs(
    title = "PCA edáfico por invernadero",
    subtitle = "Incorporación de restos de cultivo",
    x = "PC1 (46,88 %)",
    y = "PC2 (14,89 %)",
    color = "Restos de cultivo"
  ) +
  theme_bw()

print(grafico_pca_restos)

# =====================================================
# 77. Resumen del PCA según restos de cultivo
# =====================================================

resumen_pca_restos <- pca_manejo_invernaderos %>%
  group_by(Crop_residues) %>%
  summarise(
    n_invernaderos = n(),
    media_PC1 = mean(PC1),
    mediana_PC1 = median(PC1),
    sd_PC1 = sd(PC1),
    media_PC2 = mean(PC2),
    mediana_PC2 = median(PC2),
    sd_PC2 = sd(PC2),
    .groups = "drop"
  )

print(resumen_pca_restos, width = Inf)

# =====================================================
# 78. PCA edáfico según solarización
# =====================================================

grafico_pca_solarizacion <- ggplot(
  pca_manejo_invernaderos,
  aes(
    x = PC1,
    y = PC2,
    color = Solarization_time
  )
) +
  geom_point(size = 3, alpha = 0.85) +
  geom_text(
    aes(label = Greenhouse_id),
    vjust = -0.8,
    size = 3,
    show.legend = FALSE
  ) +
  labs(
    title = "PCA edáfico por invernadero",
    subtitle = "Categoría de solarización",
    x = "PC1 (46,88 %)",
    y = "PC2 (14,89 %)",
    color = "Solarización"
  ) +
  theme_bw()

print(grafico_pca_solarizacion)

# =====================================================
# 79. Resumen del PCA según solarización
# =====================================================

resumen_pca_solarizacion <- pca_manejo_invernaderos %>%
  group_by(Solarization_time) %>%
  summarise(
    n_invernaderos = n(),
    media_PC1 = mean(PC1),
    mediana_PC1 = median(PC1),
    sd_PC1 = sd(PC1),
    media_PC2 = mean(PC2),
    mediana_PC2 = median(PC2),
    sd_PC2 = sd(PC2),
    .groups = "drop"
  )

print(resumen_pca_solarizacion, width = Inf)

# =====================================================
# 80. Sensibilidad del PCA según solarización
# =====================================================

resumen_solarizacion_sin_FUN <- pca_manejo_invernaderos %>%
  filter(!Greenhouse_id %in% c("FUN2", "FUN3")) %>%
  group_by(Solarization_time) %>%
  summarise(
    n_invernaderos = n(),
    media_PC1 = mean(PC1),
    mediana_PC1 = median(PC1),
    sd_PC1 = sd(PC1),
    .groups = "drop"
  )

print(resumen_solarizacion_sin_FUN, width = Inf)
# =====================================================
# 89. Cultivo, enarenado y nanoburbujas por invernadero
# =====================================================

# Comprobar variación dentro de cada invernadero
consistencia_manejo_2 <- soil %>%
  group_by(Greenhouse_id) %>%
  summarise(
    n_cultivos = n_distinct(Crop),
    n_enarenado = n_distinct(Sand_mulching),
    n_nanoburbujas = n_distinct(Nanobubbles),
    .groups = "drop"
  )

# Mostrar posibles discrepancias
consistencia_manejo_2 %>%
  filter(
    n_cultivos > 1 |
      n_enarenado > 1 |
      n_nanoburbujas > 1
  )

# =====================================================
# 90. Distribución de nuevas prácticas por invernadero
# =====================================================

manejo_invernadero_2 <- soil %>%
  group_by(Greenhouse_id) %>%
  summarise(
    Crop = first(Crop),
    Sand_mulching = first(Sand_mulching),
    Nanobubbles = first(Nanobubbles),
    .groups = "drop"
  )

# Frecuencias por invernadero
table(manejo_invernadero_2$Crop)

table(manejo_invernadero_2$Sand_mulching)

table(manejo_invernadero_2$Nanobubbles)

# =====================================================
# 92. Relación entre variables de fertilización orgánica
# =====================================================

# Lugar y forma de aplicación
table(
  soil$Where_Organic_fertilizers,
  soil$How_organic_fertilizers
)

# Aplicación de estiércol/compost y lugar
table(
  soil$Manure_or_compost,
  soil$Where_Organic_fertilizers
)

# Aplicación de estiércol/compost y forma
table(
  soil$Manure_or_compost,
  soil$How_organic_fertilizers
)

soil %>%
  filter(
    Manure_or_compost == "No",
    How_organic_fertilizers != "No"
  ) %>%
  select(
    Code,
    Owner_id,
    Greenhouse_id,
    Manure_or_compost,
    Where_Organic_fertilizers,
    How_organic_fertilizers
  )

soil %>%
  group_by(Greenhouse_id) %>%
  summarise(
    n_where = n_distinct(Where_Organic_fertilizers),
    n_how = n_distinct(How_organic_fertilizers),
    .groups = "drop"
  ) %>%
  filter(n_where > 1 | n_how > 1)
# 95. Frecuencia de las modalidades de fertilization by greenhouse##
soil %>%
  distinct(
    Greenhouse_id,
    Where_Organic_fertilizers,
    How_organic_fertilizers
  ) %>%
  {
    list(
      lugar = table(.$Where_Organic_fertilizers),
      forma = table(.$How_organic_fertilizers)
    )
  }

# Preparar tabla de manejo adicional por invernadero

manejo_adicional <- soil %>%
  distinct(
    Greenhouse_id,
    Crop,
    Where_Organic_fertilizers,
    How_organic_fertilizers
  )

# Incorporar las variables a las coordenadas del PCA
# Partimos de la tabla de puntuaciones y del manejo ya analizado
# para evitar duplicar columnas si ejecutamos el script varias veces.

pca_manejo_invernaderos <- scores_invernaderos %>%
  left_join(tabla_manejo, by = "Greenhouse_id") %>%
  left_join(manejo_adicional, by = "Greenhouse_id")

# Verificar dimensiones y valores ausentes

dim(pca_manejo_invernaderos)
colSums(is.na(pca_manejo_invernaderos))



# ============================================================
# MANEJO AGRÍCOLA: CULTIVO E INCORPORACIÓN DE MATERIA ORGÁNICA
# ============================================================

# Comprobar que las variables son constantes por invernadero

consistencia_manejo_adicional <- soil %>%
  group_by(Greenhouse_id) %>%
  summarise(
    n_crop = n_distinct(Crop),
    n_where = n_distinct(Where_Organic_fertilizers),
    n_how = n_distinct(How_organic_fertilizers),
    .groups = "drop"
  )

consistencia_manejo_adicional %>%
  filter(n_crop > 1 | n_where > 1 | n_how > 1)




# ============================================================
# PCA EDÁFICO SEGÚN CULTIVO Y MANEJO DE MATERIA ORGÁNICA
# ============================================================

# Función para representar las variables de manejo en el PCA

grafico_pca_manejo <- function(variable, titulo, leyenda) {
  
  ggplot(
    pca_manejo_invernaderos,
    aes(x = PC1, y = PC2, color = .data[[variable]])
  ) +
    geom_hline(
      yintercept = 0,
      linetype = "dashed",
      color = "grey70"
    ) +
    geom_vline(
      xintercept = 0,
      linetype = "dashed",
      color = "grey70"
    ) +
    geom_point(size = 3, alpha = 0.85) +
    labs(
      title = titulo,
      x = "PC1 (46.88%)",
      y = "PC2 (14.89%)",
      color = leyenda
    ) +
    theme_bw()
}


p_crop <- grafico_pca_manejo(
  "Crop",
  "PCA edáfico según el tipo de cultivo",
  "Cultivo"
)

p_where <- grafico_pca_manejo(
  "Where_Organic_fertilizers",
  "PCA edáfico según el lugar de incorporación de materia orgánica",
  "Lugar de incorporación"
)

p_how <- grafico_pca_manejo(
  "How_organic_fertilizers",
  "PCA edáfico según la forma de incorporación de materia orgánica",
  "Forma de incorporación"
)

# Comprobar que se han creado correctamente
sapply(
  c("p_crop", "p_where", "p_how"),
  exists
)

# ============================================================
# RESÚMENES DESCRIPTIVOS DEL PCA SEGÚN MANEJO AGRÍCOLA
# ============================================================

# Función para resumir PC1 y PC2 por categoría de manejo

resumen_pca_manejo <- function(variable) {
  
  pca_manejo_invernaderos %>%
    group_by(.data[[variable]]) %>%
    summarise(
      n = n(),
      PC1_media = round(mean(PC1), 2),
      PC1_mediana = round(median(PC1), 2),
      PC2_media = round(mean(PC2), 2),
      PC2_mediana = round(median(PC2), 2),
      .groups = "drop"
    )
}

# Resumen según cultivo
resumen_crop <- resumen_pca_manejo("Crop")

# Resumen según lugar de incorporación
resumen_where <- resumen_pca_manejo("Where_Organic_fertilizers")

# Resumen según forma de incorporación
resumen_how <- resumen_pca_manejo("How_organic_fertilizers")

# Mostrar resultados
resumen_crop
resumen_where
resumen_how

# Guardar los tres gráficos en alta resolución

ggsave(
  "results/figures/Crop_PCA.png",
  plot = p_crop,
  width = 9,
  height = 6,
  dpi = 300
)

ggsave(
  "results/figures/Where_Organic_PCA.png",
  plot = p_where,
  width = 9,
  height = 6,
  dpi = 300
)

ggsave(
  "results/figures/How_Organic_PCA.png",
  plot = p_how,
  width = 9,
  height = 6,
  dpi = 300
)

# Comprobar que los archivos existen
file.exists(c(
  "results/figures/Crop_PCA.png",
  "results/figures/Where_Organic_PCA.png",
  "results/figures/How_Organic_PCA.png"
))

# ============================================================
# ANÁLISIS DE SENSIBILIDAD: FUN2 Y FUN3
# ============================================================

# Excluir temporalmente FUN2 y FUN3 de los resúmenes.
# Se conservan las coordenadas del PCA original.

pca_sin_FUN2_FUN3 <- pca_manejo_invernaderos %>%
  filter(!Greenhouse_id %in% c("FUN2", "FUN3"))

# Resumir la forma de incorporación de materia orgánica

sensibilidad_forma <- pca_sin_FUN2_FUN3 %>%
  group_by(How_organic_fertilizers) %>%
  summarise(
    n = n(),
    PC1_media = round(mean(PC1), 2),
    PC1_mediana = round(median(PC1), 2),
    PC2_media = round(mean(PC2), 2),
    PC2_mediana = round(median(PC2), 2),
    .groups = "drop"
  )

# Mostrar resultados

sensibilidad_forma

# ============================================================
# EXPORTACIÓN DE TABLAS: CULTIVO Y MANEJO ORGÁNICO
# ============================================================

# Resumen del PCA según cultivo
write.csv(
  resumen_crop,
  "results/PCA_resumen_crop.csv",
  row.names = FALSE
)

# Resumen según lugar de incorporación
write.csv(
  resumen_where,
  "results/PCA_resumen_where_organic.csv",
  row.names = FALSE
)

# Resumen según forma de incorporación
write.csv(
  resumen_how,
  "results/PCA_resumen_how_organic.csv",
  row.names = FALSE
)

# Sensibilidad excluyendo FUN2 y FUN3
write.csv(
  sensibilidad_forma,
  "results/PCA_sensibilidad_how_sin_FUN2_FUN3.csv",
  row.names = FALSE
)

# Comprobar que se han guardado los cuatro archivos
file.exists(c(
  "results/PCA_resumen_crop.csv",
  "results/PCA_resumen_where_organic.csv",
  "results/PCA_resumen_how_organic.csv",
  "results/PCA_sensibilidad_how_sin_FUN2_FUN3.csv"
))
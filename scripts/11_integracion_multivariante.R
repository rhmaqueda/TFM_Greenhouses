# ============================================================
# 11. INTEGRACIÓN MULTIVARIANTE DEL MICROBIOMA DEL SUELO
# ============================================================
#
# TFM - Comunidades microbianas de suelos agrícolas
# de invernaderos del sureste de la península ibérica.
#
# Objetivos:
#   1. Integrar la información edáfica, agronómica,
#      taxonómica y funcional del microbioma.
#   2. Identificar patrones multidimensionales entre
#      invernaderos.
#   3. Caracterizar los grupos de invernaderos obtenidos.
#   4. Evaluar la robustez de la integración mediante
#      análisis de sensibilidad.
#
# Bloques de información:
#   1. Manejo agrícola.
#   2. Propiedades fisicoquímicas del suelo.
#   3. Familias taxonómicas 16S.
#   4. Familias taxonómicas ITS.
#   5. Rutas metabólicas MetaCyc (PICRUSt2).
#   6. Gremios ecológicos fúngicos (FUNGuild).
#
# Consideraciones metodológicas:
#   - Unidad de integración: invernadero.
#   - Conservación inicial de los 26 invernaderos.
#   - Integración mediante matrices de distancias.
#   - Evaluación de la contribución de cada bloque.
#   - Análisis de sensibilidad por exclusión de bloques.
#   - Interpretación exploratoria y no causal.
#   - Las funciones microbianas son inferidas, no medidas.
#
# Salidas:
#   Tablas CSV: results/
#   Figuras PDF y PNG (600 dpi): results/figures/
#
# ============================================================


# ============================================================
# 1. PREPARACIÓN DEL ENTORNO
# ============================================================

# 1.1. Carga de paquetes
# ------------------------------------------------------------

library(readxl)
library(vegan)
library(cluster)
library(ggplot2)


# 1.2. Reproducibilidad
# ------------------------------------------------------------

set.seed(123)


# 1.3. Directorios de resultados
# ------------------------------------------------------------

dir.create(
  "results",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "results/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

# ============================================================
# 2. IMPORTACIÓN Y VALIDACIÓN DE LOS BLOQUES
# ============================================================

# 2.1. Archivos de entrada
# ------------------------------------------------------------

ruta_integracion <- "data/processed/integracion"

nombres_bloques <- c(
  "Manejo",
  "Suelo",
  "Familias_16S",
  "Familias_ITS",
  "MetaCyc",
  "Gremios"
)

archivos_integracion <- setNames(
  file.path(
    ruta_integracion,
    paste0(nombres_bloques, ".csv")
  ),
  nombres_bloques
)

stopifnot(all(file.exists(archivos_integracion)))


# 2.2. Importación de las matrices
# ------------------------------------------------------------

bloques_integracion <- lapply(
  archivos_integracion,
  function(archivo) {
    read.csv(
      archivo,
      row.names = 1,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  }
)

ids_integracion <- rownames(bloques_integracion$Suelo)


# 2.3. Validación de identificadores
# ------------------------------------------------------------

stopifnot(
  length(ids_integracion) == 26,
  !anyDuplicated(ids_integracion)
)

for (b in names(bloques_integracion)) {
  
  stopifnot(
    !anyDuplicated(rownames(bloques_integracion[[b]])),
    setequal(
      rownames(bloques_integracion[[b]]),
      ids_integracion
    )
  )
  
  bloques_integracion[[b]] <-
    bloques_integracion[[b]][
      ids_integracion, , drop = FALSE
    ]
}


# 2.4. Validación de los perfiles biológicos
# ------------------------------------------------------------

bloques_biologicos_integracion <- c(
  "Familias_16S",
  "Familias_ITS",
  "MetaCyc",
  "Gremios"
)

for (b in bloques_biologicos_integracion) {
  
  x <- as.matrix(bloques_integracion[[b]])
  
  stopifnot(
    is.numeric(x),
    all(is.finite(x)),
    all(x >= 0),
    all(abs(rowSums(x) - 1) < 1e-8)
  )
  
  bloques_integracion[[b]] <- x
}

stopifnot(
  all(is.finite(as.matrix(bloques_integracion$Suelo))),
  all(sapply(bloques_integracion$Suelo, sd) > 0)
)


# 2.5. Resumen de validación
# ------------------------------------------------------------

validacion_bloques_integracion <- data.frame(
  Bloque = names(bloques_integracion),
  Invernaderos = sapply(bloques_integracion, nrow),
  Variables = sapply(bloques_integracion, ncol),
  Ausentes = sapply(
    bloques_integracion,
    function(x) sum(is.na(x))
  ),
  Orden_correcto = sapply(
    bloques_integracion,
    function(x) identical(rownames(x), ids_integracion)
  ),
  row.names = NULL
)

stopifnot(
  all(validacion_bloques_integracion$Ausentes == 0),
  all(validacion_bloques_integracion$Orden_correcto),
  identical(
    as.integer(validacion_bloques_integracion$Variables),
    c(7L, 17L, 691L, 160L, 572L, 72L)
  )
)

print(
  validacion_bloques_integracion,
  row.names = FALSE
)

# ============================================================
# 3. CONSTRUCCIÓN DE LAS MATRICES DE DISTANCIAS
# ============================================================

# 3.1. Distancias específicas por bloque
# ------------------------------------------------------------

distancias_integracion <- list(
  
  Manejo = cluster::daisy(
    data.frame(
      lapply(bloques_integracion$Manejo, factor),
      row.names = ids_integracion
    ),
    metric = "gower"
  ),
  
  Suelo = dist(
    scale(bloques_integracion$Suelo),
    method = "euclidean"
  ),
  
  Familias_16S = vegan::vegdist(
    bloques_integracion$Familias_16S,
    method = "bray"
  ),
  
  Familias_ITS = vegan::vegdist(
    bloques_integracion$Familias_ITS,
    method = "bray"
  ),
  
  MetaCyc = vegan::vegdist(
    bloques_integracion$MetaCyc,
    method = "bray"
  ),
  
  Gremios = vegan::vegdist(
    bloques_integracion$Gremios,
    method = "bray"
  )
)


# 3.2. Validación de las matrices de distancias
# ------------------------------------------------------------

for (b in names(distancias_integracion)) {
  
  d <- distancias_integracion[[b]]
  
  stopifnot(
    length(d) == choose(length(ids_integracion), 2),
    all(is.finite(d)),
    all(d >= 0),
    mean(d) > 0,
    identical(attr(d, "Labels"), ids_integracion)
  )
}


# 3.3. Resumen descriptivo de las distancias
# ------------------------------------------------------------

resumen_distancias_integracion <- data.frame(
  Bloque = names(distancias_integracion),
  Pares = sapply(distancias_integracion, length),
  Minimo = sapply(distancias_integracion, min),
  Media = sapply(distancias_integracion, mean),
  Mediana = sapply(distancias_integracion, median),
  Maximo = sapply(distancias_integracion, max),
  No_finitos = sapply(
    distancias_integracion,
    function(x) sum(!is.finite(x))
  ),
  row.names = NULL
)

print(
  resumen_distancias_integracion,
  row.names = FALSE
)

# ============================================================
# 4. NORMALIZACIÓN Y PONDERACIÓN DE LOS BLOQUES
# ============================================================

# 4.1. Normalización por la distancia media
# ------------------------------------------------------------

distancias_normalizadas_integracion <- lapply(
  distancias_integracion,
  function(x) x / mean(x)
)


# 4.2. Asignación de pesos equivalentes
# ------------------------------------------------------------

n_bloques_integracion <- length(
  distancias_normalizadas_integracion
)

pesos_integracion <- setNames(
  rep(1 / n_bloques_integracion, n_bloques_integracion),
  names(distancias_normalizadas_integracion)
)


# 4.3. Validación de la normalización y ponderación
# ------------------------------------------------------------

stopifnot(
  all(abs(sapply(
    distancias_normalizadas_integracion,
    mean
  ) - 1) < 1e-10),
  abs(sum(pesos_integracion) - 1) < 1e-10
)


# 4.4. Resumen de las distancias normalizadas
# ------------------------------------------------------------

resumen_normalizacion_integracion <- data.frame(
  Bloque = names(distancias_normalizadas_integracion),
  Minimo = sapply(distancias_normalizadas_integracion, min),
  Media = sapply(distancias_normalizadas_integracion, mean),
  Mediana = sapply(distancias_normalizadas_integracion, median),
  Maximo = sapply(distancias_normalizadas_integracion, max),
  Peso = as.numeric(pesos_integracion),
  Peso_pct = as.numeric(pesos_integracion) * 100,
  row.names = NULL
)

print(
  resumen_normalizacion_integracion,
  row.names = FALSE
)

# ============================================================
# 5. INTEGRACIÓN DE LAS MATRICES DE DISTANCIAS
# ============================================================

distancia_global_integracion <- as.dist(
  as.matrix(
    Reduce(
      "+",
      Map(
        "*",
        distancias_normalizadas_integracion,
        pesos_integracion
      )
    )
  )
)

attr(distancia_global_integracion, "method") <-
  "Integracion multibloque"

stopifnot(
  length(distancia_global_integracion) == 325,
  all(is.finite(distancia_global_integracion)),
  all(distancia_global_integracion >= 0),
  abs(mean(distancia_global_integracion) - 1) < 1e-10,
  identical(
    attr(distancia_global_integracion, "Labels"),
    ids_integracion
  )
)

summary(distancia_global_integracion)

# ============================================================
# 6. ORDENACIÓN MULTIVARIANTE
# ============================================================

pcoa_integracion <- vegan::wcmdscale(
  distancia_global_integracion,
  k = 2,
  eig = TRUE,
  add = "lingoes"
)

varianza_pcoa_integracion <- 100 *
  pcoa_integracion$eig[1:2] /
  sum(pcoa_integracion$eig[pcoa_integracion$eig > 0])

coordenadas_pcoa_integracion <- data.frame(
  ID_invernadero = rownames(pcoa_integracion$points),
  PCoA1 = pcoa_integracion$points[, 1],
  PCoA2 = pcoa_integracion$points[, 2],
  row.names = NULL
)

resumen_pcoa_integracion <- data.frame(
  PCoA1_pct = varianza_pcoa_integracion[1],
  PCoA2_pct = varianza_pcoa_integracion[2],
  Acumulado_pct = sum(varianza_pcoa_integracion),
  Correccion_Lingoes = pcoa_integracion$ac
)

print(resumen_pcoa_integracion, row.names = FALSE)

# ============================================================
# 7. AGRUPAMIENTO JERÁRQUICO
# ============================================================

# 7.1. Agrupamiento mediante enlace promedio
# ------------------------------------------------------------

cluster_integracion <- hclust(
  distancia_global_integracion,
  method = "average"
)

correlacion_cofenetica_integracion <- cor(
  distancia_global_integracion,
  cophenetic(cluster_integracion)
)

cat(
  "Correlacion cofenetica:",
  correlacion_cofenetica_integracion,
  "\n"
)


# 7.2. Evaluación del número de grupos
# ------------------------------------------------------------

siluetas_integracion <- data.frame(
  Grupos = 2:6,
  Silueta_media = sapply(2:6, function(k) {
    
    grupos <- cutree(cluster_integracion, k = k)
    
    mean(
      cluster::silhouette(
        grupos,
        distancia_global_integracion
      )[, 3]
    )
  })
)

print(siluetas_integracion, row.names = FALSE)


# 7.3. Selección de la partición exploratoria
# ------------------------------------------------------------

k_integracion <- siluetas_integracion$Grupos[
  which.max(siluetas_integracion$Silueta_media)
]

grupos_integracion <- cutree(
  cluster_integracion,
  k = k_integracion
)

silueta_individual_integracion <- cluster::silhouette(
  grupos_integracion,
  distancia_global_integracion
)


# 7.4. Caracterización de los grupos
# ------------------------------------------------------------

asignacion_grupos_integracion <- data.frame(
  ID_invernadero = names(grupos_integracion),
  Grupo = as.integer(grupos_integracion),
  Silueta = silueta_individual_integracion[, 3],
  row.names = NULL
)

resumen_grupos_integracion <- data.frame(
  Grupo = sort(unique(grupos_integracion)),
  Invernaderos = as.integer(table(grupos_integracion)),
  Silueta_media = as.numeric(
    tapply(
      silueta_individual_integracion[, 3],
      grupos_integracion,
      mean
    )
  )
)

print(resumen_grupos_integracion, row.names = FALSE)

print(
  split(
    names(grupos_integracion),
    grupos_integracion
  )
)

cat(
  "Invernaderos con silueta negativa:",
  sum(silueta_individual_integracion[, 3] < 0),
  "\n"
)

summary(distancia_global_integracion)

print(resumen_pcoa_integracion)

print(correlacion_cofenetica_integracion)

print(siluetas_integracion)

print(resumen_grupos_integracion)

print(split(
  names(grupos_integracion),
  grupos_integracion
))

sum(silueta_individual_integracion[, 3] < 0)

# ============================================================
# 8. ANÁLISIS DE SENSIBILIDAD
# ============================================================

# 8.1. Exclusión sucesiva de bloques
# ------------------------------------------------------------

sensibilidad_bloques_integracion <- do.call(
  rbind,
  lapply(
    nombres_bloques,
    function(bloque_excluido) {
      
      # Selección de los cinco bloques restantes
      
      bloques_restantes <- setdiff(
        nombres_bloques,
        bloque_excluido
      )
      
      distancias_restantes <-
        distancias_normalizadas_integracion[
          bloques_restantes
        ]
      
      # Integración con ponderación equivalente
      
      distancia_sensibilidad <- as.dist(
        as.matrix(
          Reduce("+", distancias_restantes) /
            length(bloques_restantes)
        )
      )
      
      # Validación de la distancia integrada
      
      stopifnot(
        length(distancia_sensibilidad) == 325,
        all(is.finite(distancia_sensibilidad)),
        all(distancia_sensibilidad >= 0),
        abs(mean(distancia_sensibilidad) - 1) < 1e-10,
        identical(
          attr(distancia_sensibilidad, "Labels"),
          ids_integracion
        )
      )
      
      # Agrupamiento jerárquico
      
      cluster_sensibilidad <- hclust(
        distancia_sensibilidad,
        method = "average"
      )
      
      grupos_sensibilidad <- cutree(
        cluster_sensibilidad,
        k = k_integracion
      )
      
      # Evaluación del aislamiento de AM
      
      grupo_AM <- grupos_sensibilidad["AM__AM1"]
      
      AM_aislado <- sum(
        grupos_sensibilidad == grupo_AM
      ) == 1
      
      # Comparación con el escenario completo
      
      data.frame(
        Bloque_excluido = bloque_excluido,
        
        Correlacion_distancias = cor(
          distancia_global_integracion,
          distancia_sensibilidad,
          method = "pearson"
        ),
        
        Correlacion_dendrogramas = cor(
          cophenetic(cluster_integracion),
          cophenetic(cluster_sensibilidad),
          method = "pearson"
        ),
        
        AM_aislado = AM_aislado
      )
    }
  )
)

rownames(sensibilidad_bloques_integracion) <- NULL

print(
  sensibilidad_bloques_integracion,
  row.names = FALSE
)

# Comprobación de la equivalencia algebraica
# de las distancias integradas por exclusión

validacion_exclusion_integracion <- sapply(
  nombres_bloques,
  function(b) {
    
    d1 <- Reduce(
      "+",
      distancias_normalizadas_integracion[
        setdiff(nombres_bloques, b)
      ]
    ) / 5
    
    d2 <- (
      6 * distancia_global_integracion -
        distancias_normalizadas_integracion[[b]]
    ) / 5
    
    max(abs(as.numeric(d1) - as.numeric(d2)))
  }
)

print(validacion_exclusion_integracion)

stopifnot(
  all(validacion_exclusion_integracion < 1e-10)
)

# ------------------------------------------------------------
# 8.2. Sensibilidad mediante la exclusión de AM__AM1
# ------------------------------------------------------------

# 8.2.1. Selección de los invernaderos restantes

ids_sin_AM <- setdiff(
  ids_integracion,
  "AM__AM1"
)

stopifnot(length(ids_sin_AM) == 25)


# 8.2.2. Subconjunto de la distancia integrada original

distancia_global_sin_AM <- as.dist(
  as.matrix(distancia_global_integracion)[
    ids_sin_AM,
    ids_sin_AM
  ]
)

stopifnot(
  length(distancia_global_sin_AM) == 300,
  all(is.finite(distancia_global_sin_AM)),
  all(distancia_global_sin_AM >= 0)
)


# 8.2.3. Nuevo agrupamiento jerárquico

cluster_integracion_sin_AM <- hclust(
  distancia_global_sin_AM,
  method = "average"
)

correlacion_cofenetica_sin_AM <- cor(
  distancia_global_sin_AM,
  cophenetic(cluster_integracion_sin_AM)
)


# 8.2.4. Evaluación del número de grupos

siluetas_integracion_sin_AM <- data.frame(
  Grupos = 2:6,
  Silueta_media = sapply(2:6, function(k) {
    
    grupos <- cutree(
      cluster_integracion_sin_AM,
      k = k
    )
    
    mean(
      cluster::silhouette(
        grupos,
        distancia_global_sin_AM
      )[, 3]
    )
  })
)

k_integracion_sin_AM <-
  siluetas_integracion_sin_AM$Grupos[
    which.max(
      siluetas_integracion_sin_AM$Silueta_media
    )
  ]

grupos_integracion_sin_AM <- cutree(
  cluster_integracion_sin_AM,
  k = k_integracion_sin_AM
)


# 8.2.5. Comparación de las estructuras cofenéticas

cofenetica_original_sin_AM <- as.dist(
  as.matrix(cophenetic(cluster_integracion))[
    ids_sin_AM,
    ids_sin_AM
  ]
)

correlacion_dendrogramas_sin_AM <- cor(
  cofenetica_original_sin_AM,
  cophenetic(cluster_integracion_sin_AM)
)


# 8.2.6. Comparación de los escenarios

resumen_sensibilidad_AM <- data.frame(
  Escenario = c("Completo", "Sin_AM"),
  
  Invernaderos = c(26, 25),
  
  Correlacion_cofenetica = c(
    correlacion_cofenetica_integracion,
    correlacion_cofenetica_sin_AM
  ),
  
  Numero_grupos = c(
    k_integracion,
    k_integracion_sin_AM
  ),
  
  Silueta_media = c(
    max(siluetas_integracion$Silueta_media),
    max(siluetas_integracion_sin_AM$Silueta_media)
  ),
  
  Correlacion_dendrogramas = c(
    1,
    correlacion_dendrogramas_sin_AM
  )
)


# 8.2.7. Comparación de la asignación de grupos

comparacion_grupos_sin_AM <- table(
  Grupo_original = grupos_integracion[ids_sin_AM],
  Grupo_sin_AM = grupos_integracion_sin_AM[ids_sin_AM]
)


# 8.2.8. Presentación de resultados

print(
  resumen_sensibilidad_AM,
  row.names = FALSE
)

print(
  siluetas_integracion_sin_AM,
  row.names = FALSE
)

print(comparacion_grupos_sin_AM)

print(
  split(
    names(grupos_integracion_sin_AM),
    grupos_integracion_sin_AM
  )
)

# ------------------------------------------------------------
# 8.3. Reconstrucción de la integración sin AM__AM1
# ------------------------------------------------------------

# 8.3.1. Exclusión de AM de los bloques originales

bloques_recalculados_sin_AM <- lapply(
  bloques_integracion,
  function(x) {
    x[ids_sin_AM, , drop = FALSE]
  }
)

stopifnot(
  all(sapply(
    bloques_recalculados_sin_AM,
    nrow
  ) == 25)
)


# 8.3.2. Comprobación de variables edáficas constantes

sd_suelo_sin_AM <- apply(
  bloques_recalculados_sin_AM$Suelo,
  2,
  sd
)

variables_constantes_sin_AM <- names(
  sd_suelo_sin_AM
)[sd_suelo_sin_AM == 0]

print(variables_constantes_sin_AM)

stopifnot(
  all(is.finite(sd_suelo_sin_AM)),
  all(sd_suelo_sin_AM > 0)
)


# 8.3.3. Recálculo de las distancias específicas

distancias_recalculadas_sin_AM <- list(
  
  Manejo = cluster::daisy(
    data.frame(
      lapply(
        bloques_recalculados_sin_AM$Manejo,
        factor
      ),
      row.names = ids_sin_AM
    ),
    metric = "gower"
  ),
  
  Suelo = dist(
    scale(bloques_recalculados_sin_AM$Suelo),
    method = "euclidean"
  ),
  
  Familias_16S = vegan::vegdist(
    bloques_recalculados_sin_AM$Familias_16S,
    method = "bray"
  ),
  
  Familias_ITS = vegan::vegdist(
    bloques_recalculados_sin_AM$Familias_ITS,
    method = "bray"
  ),
  
  MetaCyc = vegan::vegdist(
    bloques_recalculados_sin_AM$MetaCyc,
    method = "bray"
  ),
  
  Gremios = vegan::vegdist(
    bloques_recalculados_sin_AM$Gremios,
    method = "bray"
  )
)


# 8.3.4. Validación de las distancias

for (b in nombres_bloques) {
  
  d <- distancias_recalculadas_sin_AM[[b]]
  
  stopifnot(
    length(d) == 300,
    all(is.finite(d)),
    all(d >= 0),
    mean(d) > 0,
    identical(attr(d, "Labels"), ids_sin_AM)
  )
}


# 8.3.5. Nueva normalización

distancias_normalizadas_recalculadas_sin_AM <-
  lapply(
    distancias_recalculadas_sin_AM,
    function(x) x / mean(x)
  )


# 8.3.6. Nueva integración multibloque

distancia_global_recalculada_sin_AM <- as.dist(
  as.matrix(
    Reduce(
      "+",
      distancias_normalizadas_recalculadas_sin_AM
    ) / 6
  )
)

stopifnot(
  length(distancia_global_recalculada_sin_AM) == 300,
  all(is.finite(distancia_global_recalculada_sin_AM)),
  all(distancia_global_recalculada_sin_AM >= 0),
  abs(mean(distancia_global_recalculada_sin_AM) - 1) <
    1e-10,
  identical(
    attr(distancia_global_recalculada_sin_AM, "Labels"),
    ids_sin_AM
  )
)


# 8.3.7. Nuevo agrupamiento jerárquico

cluster_recalculado_sin_AM <- hclust(
  distancia_global_recalculada_sin_AM,
  method = "average"
)

correlacion_cofenetica_recalculada_sin_AM <- cor(
  distancia_global_recalculada_sin_AM,
  cophenetic(cluster_recalculado_sin_AM)
)


# 8.3.8. Evaluación del número de grupos

siluetas_recalculadas_sin_AM <- data.frame(
  Grupos = 2:6,
  
  Silueta_media = sapply(2:6, function(k) {
    
    grupos <- cutree(
      cluster_recalculado_sin_AM,
      k = k
    )
    
    mean(
      cluster::silhouette(
        grupos,
        distancia_global_recalculada_sin_AM
      )[, 3]
    )
  })
)

k_recalculado_sin_AM <-
  siluetas_recalculadas_sin_AM$Grupos[
    which.max(
      siluetas_recalculadas_sin_AM$Silueta_media
    )
  ]

grupos_recalculados_sin_AM <- cutree(
  cluster_recalculado_sin_AM,
  k = k_recalculado_sin_AM
)


# 8.3.9. Comparación de los tres escenarios

resumen_sensibilidad_AM_final <- data.frame(
  
  Escenario = c(
    "Completo",
    "Sin_AM_subconjunto",
    "Sin_AM_recalculado"
  ),
  
  Invernaderos = c(26, 25, 25),
  
  Correlacion_cofenetica = c(
    correlacion_cofenetica_integracion,
    correlacion_cofenetica_sin_AM,
    correlacion_cofenetica_recalculada_sin_AM
  ),
  
  Numero_grupos = c(
    k_integracion,
    k_integracion_sin_AM,
    k_recalculado_sin_AM
  ),
  
  Silueta_media = c(
    max(siluetas_integracion$Silueta_media),
    max(siluetas_integracion_sin_AM$Silueta_media),
    max(siluetas_recalculadas_sin_AM$Silueta_media)
  ),
  
  Correlacion_distancias = c(
    1,
    1,
    cor(
      distancia_global_sin_AM,
      distancia_global_recalculada_sin_AM
    )
  ),
  
  Correlacion_dendrogramas = c(
    1,
    correlacion_dendrogramas_sin_AM,
    cor(
      cofenetica_original_sin_AM,
      cophenetic(cluster_recalculado_sin_AM)
    )
  )
)


# 8.3.10. Comparación de las asignaciones

comparacion_grupos_recalculados_sin_AM <- table(
  Grupo_subconjunto =
    grupos_integracion_sin_AM[ids_sin_AM],
  
  Grupo_recalculado =
    grupos_recalculados_sin_AM[ids_sin_AM]
)


# 8.3.11. Presentación de resultados

print(
  resumen_sensibilidad_AM_final,
  row.names = FALSE
)

print(
  siluetas_recalculadas_sin_AM,
  row.names = FALSE
)

print(comparacion_grupos_recalculados_sin_AM)

print(
  split(
    names(grupos_recalculados_sin_AM),
    grupos_recalculados_sin_AM
  )
)

# ============================================================
# 9. CARACTERIZACIÓN ECOLÓGICA DE LOS GRUPOS
# ============================================================

# 9.1. Composición y representatividad de los grupos
# ------------------------------------------------------------

# 9.1.1. Identificación de invernaderos y propietarios
# ------------------------------------------------------------

# Recuperación de los valores individuales de silueta
# conservando el orden original de los invernaderos

stopifnot(
  nrow(silueta_individual_integracion) ==
    length(ids_integracion),
  
  identical(
    names(grupos_integracion),
    ids_integracion
  ),
  
  all(
    silueta_individual_integracion[, 1] ==
      as.integer(grupos_integracion)
  )
)

siluetas_individuales_integracion <- setNames(
  silueta_individual_integracion[, 3],
  names(grupos_integracion)
)

caracterizacion_grupos_integracion <- data.frame(
  ID_invernadero = ids_integracion,
  
  Owner_id = sub(
    "__.*$",
    "",
    ids_integracion
  ),
  
  Greenhouse_id = sub(
    "^.*__",
    "",
    ids_integracion
  ),
  
  Grupo = as.integer(
    grupos_integracion[ids_integracion]
  ),
  
  Silueta = as.numeric(
    siluetas_individuales_integracion[ids_integracion]
  ),
  
  row.names = NULL
)

# Validación de la tabla

stopifnot(
  nrow(caracterizacion_grupos_integracion) == 26,
  
  !anyNA(caracterizacion_grupos_integracion),
  
  !anyDuplicated(
    caracterizacion_grupos_integracion$ID_invernadero
  ),
  
  abs(
    mean(caracterizacion_grupos_integracion$Silueta) -
      max(siluetas_integracion$Silueta_media)
  ) < 1e-10
)

print(colSums(is.na(
  caracterizacion_grupos_integracion
)))
# 9.1.2. Representatividad de los grupos

representatividad_grupos_integracion <- do.call(
  rbind,
  lapply(
    sort(unique(
      caracterizacion_grupos_integracion$Grupo
    )),
    function(g) {
      
      x <- caracterizacion_grupos_integracion[
        caracterizacion_grupos_integracion$Grupo == g,
        ,
        drop = FALSE
      ]
      
      data.frame(
        Grupo = g,
        
        Invernaderos = nrow(x),
        
        Propietarios = length(unique(x$Owner_id)),
        
        Porcentaje_invernaderos =
          100 * nrow(x) /
          nrow(caracterizacion_grupos_integracion),
        
        Silueta_media = mean(x$Silueta),
        
        Silueta_minima = min(x$Silueta),
        
        Silueta_maxima = max(x$Silueta),
        
        Siluetas_negativas = sum(x$Silueta < 0)
      )
    }
  )
)


# 9.1.3. Distribución de propietarios entre grupos

distribucion_propietarios_integracion <- table(
  caracterizacion_grupos_integracion$Owner_id,
  caracterizacion_grupos_integracion$Grupo
)

grupos_por_propietario_integracion <- rowSums(
  distribucion_propietarios_integracion > 0
)


# 9.1.4. Presentación de resultados

print(
  representatividad_grupos_integracion,
  row.names = FALSE
)

print(distribucion_propietarios_integracion)

print(table(grupos_por_propietario_integracion))


# 9.1.5. Identificación de invernaderos
# con silueta negativa

invernaderos_silueta_negativa <-
  caracterizacion_grupos_integracion[
    caracterizacion_grupos_integracion$Silueta < 0,
    ,
    drop = FALSE
  ]

print(
  invernaderos_silueta_negativa,
  row.names = FALSE
)

# ------------------------------------------------------------
# 9.2. Caracterización del manejo agrícola
# ------------------------------------------------------------

# 9.2.1. Preparación del bloque de manejo

manejo_caracterizacion_integracion <- as.data.frame(
  bloques_integracion$Manejo
)

stopifnot(
  identical(
    rownames(manejo_caracterizacion_integracion),
    ids_integracion
  ),
  ncol(manejo_caracterizacion_integracion) == 7,
  !anyNA(manejo_caracterizacion_integracion)
)

variables_manejo_integracion <- names(
  manejo_caracterizacion_integracion
)

print(variables_manejo_integracion)


# 9.2.2. Frecuencias absolutas y relativas

frecuencias_manejo_integracion <- do.call(
  rbind,
  lapply(
    variables_manejo_integracion,
    function(v) {
      
      tabla <- table(
        Grupo = grupos_integracion[ids_integracion],
        Categoria = manejo_caracterizacion_integracion[[v]]
      )
      
      resultado <- as.data.frame(
        tabla,
        stringsAsFactors = FALSE
      )
      
      resultado$Variable <- v
      
      resultado$Porcentaje <- as.vector(
        prop.table(tabla, margin = 1) * 100
      )
      
      resultado[, c(
        "Variable",
        "Grupo",
        "Categoria",
        "Freq",
        "Porcentaje"
      )]
    }
  )
)

names(frecuencias_manejo_integracion)[
  names(frecuencias_manejo_integracion) == "Freq"
] <- "Invernaderos"

rownames(frecuencias_manejo_integracion) <- NULL


# 9.2.3. Validación de los porcentajes

validacion_manejo_integracion <- aggregate(
  Porcentaje ~ Variable + Grupo,
  data = frecuencias_manejo_integracion,
  FUN = sum
)

stopifnot(
  nrow(validacion_manejo_integracion) == 28,
  
  all(
    abs(
      validacion_manejo_integracion$Porcentaje - 100
    ) < 1e-10
  )
)


# 9.2.4. Identificación de categorías predominantes

manejo_predominante_integracion <- do.call(
  rbind,
  lapply(
    split(
      frecuencias_manejo_integracion,
      list(
        frecuencias_manejo_integracion$Variable,
        frecuencias_manejo_integracion$Grupo
      ),
      drop = TRUE
    ),
    function(x) {
      
      x[
        x$Porcentaje == max(x$Porcentaje),
        ,
        drop = FALSE
      ]
    }
  )
)

rownames(manejo_predominante_integracion) <- NULL


# 9.2.5. Presentación de resultados

print(
  frecuencias_manejo_integracion,
  row.names = FALSE
)

print(
  manejo_predominante_integracion,
  row.names = FALSE
)

# 9.2.6. Coherencia entre variables de fertilización orgánica

control_fertilizacion_integracion <- data.frame(
  ID_invernadero = ids_integracion,
  
  Grupo = as.integer(
    grupos_integracion[ids_integracion]
  ),
  
  Estiercol_compost =
    manejo_caracterizacion_integracion$Manure_or_compost,
  
  Localizacion =
    manejo_caracterizacion_integracion$Where_Organic_fertilizers,
  
  Metodo =
    manejo_caracterizacion_integracion$How_organic_fertilizers
)

print(
  with(
    control_fertilizacion_integracion,
    table(Estiercol_compost, Localizacion)
  )
)

print(
  with(
    control_fertilizacion_integracion,
    table(Estiercol_compost, Metodo)
  )
)

registros_revision_fertilizacion <- subset(
  control_fertilizacion_integracion,
  
  (Estiercol_compost == "No" &
     (Localizacion != "No" | Metodo != "No")) |
    
    (Estiercol_compost == "Yes" &
       (Localizacion == "No" | Metodo == "No"))
)

print(
  registros_revision_fertilizacion,
  row.names = FALSE
)
# ------------------------------------------------------------
# 9.3. Caracterización de las propiedades del suelo
# ------------------------------------------------------------

# 9.3.1. Preparación del bloque edáfico

suelo_caracterizacion_integracion <- as.data.frame(
  bloques_integracion$Suelo
)

stopifnot(
  identical(
    rownames(suelo_caracterizacion_integracion),
    ids_integracion
  ),
  ncol(suelo_caracterizacion_integracion) == 17,
  !anyNA(suelo_caracterizacion_integracion)
)

variables_suelo_integracion <- names(
  suelo_caracterizacion_integracion
)

print(variables_suelo_integracion)


# 9.3.2. Estadísticos descriptivos por grupo

resumen_suelo_grupos_integracion <- do.call(
  rbind,
  lapply(
    sort(unique(grupos_integracion)),
    function(g) {
      
      ids_g <- names(grupos_integracion)[
        grupos_integracion == g
      ]
      
      do.call(
        rbind,
        lapply(
          variables_suelo_integracion,
          function(v) {
            
            x <- suelo_caracterizacion_integracion[
              ids_g, v
            ]
            
            data.frame(
              Grupo = g,
              Variable = v,
              Invernaderos = length(x),
              Media = mean(x),
              Mediana = median(x),
              
              SD = if (length(x) > 1) {
                sd(x)
              } else {
                NA_real_
              },
              
              Q1 = unname(quantile(x, 0.25)),
              Q3 = unname(quantile(x, 0.75)),
              Minimo = min(x),
              Maximo = max(x)
            )
          }
        )
      )
    }
  )
)

rownames(resumen_suelo_grupos_integracion) <- NULL


# 9.3.3. Estandarización de las variables edáficas

suelo_estandarizado_integracion <- scale(
  suelo_caracterizacion_integracion
)


# 9.3.4. Perfil edáfico estandarizado por grupo

perfil_suelo_grupos_integracion <- do.call(
  rbind,
  lapply(
    sort(unique(grupos_integracion)),
    function(g) {
      
      ids_g <- names(grupos_integracion)[
        grupos_integracion == g
      ]
      
      colMeans(
        suelo_estandarizado_integracion[
          ids_g,
          ,
          drop = FALSE
        ]
      )
    }
  )
)

rownames(perfil_suelo_grupos_integracion) <- paste0(
  "Grupo_",
  sort(unique(grupos_integracion))
)


# 9.3.5. Validación

stopifnot(
  nrow(resumen_suelo_grupos_integracion) == 68,
  
  all(
    is.na(
      resumen_suelo_grupos_integracion$SD
    ) ==
      (resumen_suelo_grupos_integracion$Invernaderos == 1)
  ),
  
  identical(
    dim(perfil_suelo_grupos_integracion),
    c(4L, 17L)
  ),
  
  all(is.finite(perfil_suelo_grupos_integracion))
)


# 9.3.6. Presentación de resultados

print(
  resumen_suelo_grupos_integracion,
  row.names = FALSE
)

print(
  round(
    perfil_suelo_grupos_integracion,
    3
  )
)

# 9.3.7. Diagnóstico de valores extremos edáficos
# ------------------------------------------------------------

diagnostico_extremos_suelo_integracion <- do.call(
  rbind,
  lapply(
    variables_suelo_integracion,
    function(v) {
      
      x <- suelo_caracterizacion_integracion[[v]]
      
      z <- suelo_estandarizado_integracion[, v]
      
      data.frame(
        ID_invernadero = ids_integracion,
        
        Grupo = as.integer(
          grupos_integracion[ids_integracion]
        ),
        
        Variable = v,
        Valor = x,
        Z_score = as.numeric(z)
      )
    }
  )
)

rownames(diagnostico_extremos_suelo_integracion) <- NULL

stopifnot(
  nrow(diagnostico_extremos_suelo_integracion) == 442,
  
  !anyNA(diagnostico_extremos_suelo_integracion)
)


# Identificación de desviaciones superiores a 3 SD

extremos_suelo_integracion <- subset(
  diagnostico_extremos_suelo_integracion,
  abs(Z_score) > 3
)

extremos_suelo_integracion <-
  extremos_suelo_integracion[
    order(
      abs(extremos_suelo_integracion$Z_score),
      decreasing = TRUE
    ),
    ,
    drop = FALSE
  ]

print(
  extremos_suelo_integracion,
  row.names = FALSE
)


# Número de valores extremos por invernadero

print(
  sort(
    table(extremos_suelo_integracion$ID_invernadero),
    decreasing = TRUE
  )
)

# ------------------------------------------------------------
# 9.4. Caracterización taxonómica de las comunidades 16S
# ------------------------------------------------------------

# 9.4.1. Función de caracterización taxonómica por grupos

caracterizar_taxonomia_integracion <- function(
    matriz,
    grupos
) {
  
  matriz <- as.matrix(matriz)
  
  stopifnot(
    is.numeric(matriz),
    !anyNA(matriz),
    all(is.finite(matriz)),
    all(matriz >= 0),
    !anyDuplicated(rownames(matriz)),
    !anyDuplicated(colnames(matriz)),
    identical(rownames(matriz), names(grupos)),
    all(abs(rowSums(matriz) - 1) < 1e-6)
  )
  
  abundancia_global <- colMeans(matriz) * 100
  
  resultado <- do.call(
    rbind,
    lapply(
      sort(unique(grupos)),
      function(g) {
        
        ids_g <- names(grupos)[grupos == g]
        
        x <- matriz[
          ids_g,
          ,
          drop = FALSE
        ] * 100
        
        data.frame(
          Grupo = g,
          
          Familia = colnames(x),
          
          Invernaderos = nrow(x),
          
          Abundancia_media = colMeans(x),
          
          Abundancia_mediana = apply(
            x, 2, median
          ),
          
          SD = if (nrow(x) > 1) {
            apply(x, 2, sd)
          } else {
            rep(NA_real_, ncol(x))
          },
          
          Invernaderos_presencia = colSums(x > 0),
          
          Prevalencia = colMeans(x > 0) * 100,
          
          Abundancia_global = as.numeric(
            abundancia_global[colnames(x)]
          ),
          
          Diferencia_pp = colMeans(x) -
            as.numeric(
              abundancia_global[colnames(x)]
            ),
          
          row.names = NULL
        )
      }
    )
  )
  
  rownames(resultado) <- NULL
  
  return(resultado)
}

# 9.4.2. Caracterización de familias 16S

resumen_familias_16S_integracion <-
  caracterizar_taxonomia_integracion(
    bloques_integracion$Familias_16S,
    grupos_integracion[ids_integracion]
  )


# 9.4.3. Validación

stopifnot(
  nrow(resumen_familias_16S_integracion) ==
    4 * 691,
  
  all(
    resumen_familias_16S_integracion$Prevalencia >= 0
  ),
  
  all(
    resumen_familias_16S_integracion$Prevalencia <= 100
  ),
  
  all(
    is.na(resumen_familias_16S_integracion$SD) ==
      (resumen_familias_16S_integracion$Invernaderos == 1)
  )
)

validacion_abundancia_16S_integracion <- aggregate(
  Abundancia_media ~ Grupo,
  data = resumen_familias_16S_integracion,
  FUN = sum
)

stopifnot(
  all(
    abs(
      validacion_abundancia_16S_integracion$
        Abundancia_media - 100
    ) < 1e-6
  )
)

print(validacion_abundancia_16S_integracion)

# 9.4.4. Función para seleccionar familias destacadas

seleccionar_familias_integracion <- function(
    tabla,
    variable_orden,
    n = 10
) {
  
  resultado <- do.call(
    rbind,
    lapply(
      split(tabla, tabla$Grupo),
      function(x) {
        
        x <- x[
          order(
            -x[[variable_orden]],
            x$Familia
          ),
          ,
          drop = FALSE
        ]
        
        head(x, n)
      }
    )
  )
  
  rownames(resultado) <- NULL
  
  return(resultado)
}


# 9.4.5. Familias 16S dominantes

familias_dominantes_16S_integracion <-
  seleccionar_familias_integracion(
    resumen_familias_16S_integracion,
    variable_orden = "Abundancia_media",
    n = 10
  )


# 9.4.6. Familias con mayores desviaciones positivas

familias_caracteristicas_16S_integracion <-
  seleccionar_familias_integracion(
    subset(
      resumen_familias_16S_integracion,
      Diferencia_pp > 0
    ),
    variable_orden = "Diferencia_pp",
    n = 10
  )


# 9.4.7. Presentación de resultados

columnas_resumen_taxonomico <- c(
  "Grupo",
  "Familia",
  "Abundancia_media",
  "Prevalencia",
  "Abundancia_global",
  "Diferencia_pp"
)

print(
  familias_dominantes_16S_integracion[
    , columnas_resumen_taxonomico
  ],
  row.names = FALSE
)

print(
  familias_caracteristicas_16S_integracion[
    , columnas_resumen_taxonomico
  ],
  row.names = FALSE
)

# 9.4.8. Diagnóstico de resolución taxonómica 16S

matriz_16S_integracion <- as.matrix(
  bloques_integracion$Familias_16S
)

categorias_NC_16S_integracion <- grepl(
  "^NC_",
  colnames(matriz_16S_integracion)
)

# Abundancia relativa por invernadero

resolucion_taxonomica_16S_integracion <- data.frame(
  ID_invernadero = ids_integracion,
  
  Grupo = as.integer(
    grupos_integracion[ids_integracion]
  ),
  
  Abundancia_NC = rowSums(
    matriz_16S_integracion[
      , categorias_NC_16S_integracion,
      drop = FALSE
    ]
  ) * 100,
  
  Abundancia_resto = rowSums(
    matriz_16S_integracion[
      , !categorias_NC_16S_integracion,
      drop = FALSE
    ]
  ) * 100,
  
  row.names = NULL
)

# Validación

stopifnot(
  nrow(resolucion_taxonomica_16S_integracion) == 26,
  
  !anyNA(resolucion_taxonomica_16S_integracion),
  
  all(
    abs(
      resolucion_taxonomica_16S_integracion$Abundancia_NC +
        resolucion_taxonomica_16S_integracion$Abundancia_resto -
        100
    ) < 1e-6
  )
)

# Resumen por grupo

resumen_resolucion_16S_integracion <- aggregate(
  cbind(
    Abundancia_NC,
    Abundancia_resto
  ) ~ Grupo,
  
  data = resolucion_taxonomica_16S_integracion,
  
  FUN = mean
)

# Presentación de resultados

print(
  resumen_resolucion_16S_integracion,
  row.names = FALSE
)

# ------------------------------------------------------------
# 9.5. Caracterización taxonómica de las comunidades ITS
# ------------------------------------------------------------

# 9.5.1. Caracterización de familias ITS

resumen_familias_ITS_integracion <-
  caracterizar_taxonomia_integracion(
    bloques_integracion$Familias_ITS,
    grupos_integracion[ids_integracion]
  )


# 9.5.2. Validación

stopifnot(
  nrow(resumen_familias_ITS_integracion) ==
    4 * 160,
  
  all(
    resumen_familias_ITS_integracion$Prevalencia >= 0
  ),
  
  all(
    resumen_familias_ITS_integracion$Prevalencia <= 100
  ),
  
  all(
    is.na(resumen_familias_ITS_integracion$SD) ==
      (resumen_familias_ITS_integracion$Invernaderos == 1)
  )
)

validacion_abundancia_ITS_integracion <- aggregate(
  Abundancia_media ~ Grupo,
  data = resumen_familias_ITS_integracion,
  FUN = sum
)

stopifnot(
  all(
    abs(
      validacion_abundancia_ITS_integracion$
        Abundancia_media - 100
    ) < 1e-6
  )
)

print(validacion_abundancia_ITS_integracion)


# 9.5.3. Familias ITS dominantes

familias_dominantes_ITS_integracion <-
  seleccionar_familias_integracion(
    resumen_familias_ITS_integracion,
    variable_orden = "Abundancia_media",
    n = 10
  )


# 9.5.4. Familias con mayores desviaciones positivas

familias_caracteristicas_ITS_integracion <-
  seleccionar_familias_integracion(
    subset(
      resumen_familias_ITS_integracion,
      Diferencia_pp > 0
    ),
    variable_orden = "Diferencia_pp",
    n = 10
  )


# 9.5.5. Presentación de resultados

print(
  familias_dominantes_ITS_integracion[
    , columnas_resumen_taxonomico
  ],
  row.names = FALSE
)

print(
  familias_caracteristicas_ITS_integracion[
    , columnas_resumen_taxonomico
  ],
  row.names = FALSE
)

# 9.5.6. Diagnóstico de resolución taxonómica ITS

matriz_ITS_integracion <- as.matrix(
  bloques_integracion$Familias_ITS
)

categorias_NC_ITS_integracion <- grepl(
  "^NC_",
  colnames(matriz_ITS_integracion)
)

# Abundancia relativa por invernadero

resolucion_taxonomica_ITS_integracion <- data.frame(
  ID_invernadero = ids_integracion,
  
  Grupo = as.integer(
    grupos_integracion[ids_integracion]
  ),
  
  Abundancia_NC = rowSums(
    matriz_ITS_integracion[
      , categorias_NC_ITS_integracion,
      drop = FALSE
    ]
  ) * 100,
  
  Abundancia_resto = rowSums(
    matriz_ITS_integracion[
      , !categorias_NC_ITS_integracion,
      drop = FALSE
    ]
  ) * 100,
  
  row.names = NULL
)

# Validación

stopifnot(
  identical(
    rownames(matriz_ITS_integracion),
    ids_integracion
  ),
  
  nrow(resolucion_taxonomica_ITS_integracion) == 26,
  
  !anyNA(resolucion_taxonomica_ITS_integracion),
  
  all(
    abs(
      resolucion_taxonomica_ITS_integracion$Abundancia_NC +
        resolucion_taxonomica_ITS_integracion$Abundancia_resto -
        100
    ) < 1e-6
  )
)

# Resumen por grupo

resumen_resolucion_ITS_integracion <- aggregate(
  cbind(
    Abundancia_NC,
    Abundancia_resto
  ) ~ Grupo,
  
  data = resolucion_taxonomica_ITS_integracion,
  
  FUN = mean
)

# Presentación de resultados

print(
  resumen_resolucion_ITS_integracion,
  row.names = FALSE
)

# ------------------------------------------------------------
# 9.6. Caracterización funcional PICRUSt2
# ------------------------------------------------------------

# 9.6.1. Comprobación de la matriz MetaCyc

matriz_MetaCyc_integracion <- as.matrix(
  bloques_integracion$MetaCyc
)

# Validación de la matriz

stopifnot(
  is.numeric(matriz_MetaCyc_integracion),
  
  identical(
    dim(matriz_MetaCyc_integracion),
    c(26L, 572L)
  ),
  
  identical(
    rownames(matriz_MetaCyc_integracion),
    ids_integracion
  ),
  
  !anyDuplicated(
    colnames(matriz_MetaCyc_integracion)
  ),
  
  !anyNA(matriz_MetaCyc_integracion),
  
  all(is.finite(matriz_MetaCyc_integracion)),
  
  all(matriz_MetaCyc_integracion >= 0),
  
  all(
    abs(rowSums(matriz_MetaCyc_integracion) - 1) < 1e-6
  )
)

# Dimensiones de la matriz

print(dim(matriz_MetaCyc_integracion))

# Identificadores de las primeras diez rutas

print(head(colnames(matriz_MetaCyc_integracion), 10))

# Distribución de las sumas por invernadero

print(summary(rowSums(matriz_MetaCyc_integracion)))

# 9.6.2. Caracterización de rutas MetaCyc por grupos

resumen_MetaCyc_integracion <-
  caracterizar_taxonomia_integracion(
    matriz_MetaCyc_integracion,
    grupos_integracion[ids_integracion]
  )

# Adaptación del nombre de la columna

names(resumen_MetaCyc_integracion)[
  names(resumen_MetaCyc_integracion) == "Familia"
] <- "Ruta_MetaCyc"


# Validación de los resultados

stopifnot(
  nrow(resumen_MetaCyc_integracion) == 4 * 572,
  
  length(
    unique(resumen_MetaCyc_integracion$Ruta_MetaCyc)
  ) == 572,
  
  all(
    resumen_MetaCyc_integracion$Prevalencia >= 0
  ),
  
  all(
    resumen_MetaCyc_integracion$Prevalencia <= 100
  ),
  
  all(
    is.na(resumen_MetaCyc_integracion$SD) ==
      (resumen_MetaCyc_integracion$Invernaderos == 1)
  )
)


# Validación de las abundancias relativas por grupo

validacion_abundancia_MetaCyc_integracion <- aggregate(
  Abundancia_media ~ Grupo,
  data = resumen_MetaCyc_integracion,
  FUN = sum
)

stopifnot(
  nrow(validacion_abundancia_MetaCyc_integracion) == 4,
  
  all(
    abs(
      validacion_abundancia_MetaCyc_integracion$
        Abundancia_media - 100
    ) < 1e-6
  )
)


# Presentación de las comprobaciones

print(dim(resumen_MetaCyc_integracion))

print(
  validacion_abundancia_MetaCyc_integracion,
  row.names = FALSE
)

print(
  head(resumen_MetaCyc_integracion),
  row.names = FALSE
)

# 9.6.3. Selección de rutas MetaCyc dominantes

rutas_dominantes_MetaCyc_integracion <- do.call(
  rbind,
  lapply(
    split(
      resumen_MetaCyc_integracion,
      resumen_MetaCyc_integracion$Grupo
    ),
    function(x) {
      
      x <- x[
        order(
          -x$Abundancia_media,
          x$Ruta_MetaCyc
        ),
        ,
        drop = FALSE
      ]
      
      head(x, 10)
    }
  )
)

rownames(rutas_dominantes_MetaCyc_integracion) <- NULL


# Validación

stopifnot(
  nrow(rutas_dominantes_MetaCyc_integracion) == 40,
  
  length(
    unique(rutas_dominantes_MetaCyc_integracion$Grupo)
  ) == 4,
  
  all(
    table(rutas_dominantes_MetaCyc_integracion$Grupo) == 10
  ),
  
  !anyDuplicated(
    rutas_dominantes_MetaCyc_integracion[
      , c("Grupo", "Ruta_MetaCyc")
    ]
  )
)


# Columnas para la presentación de resultados

columnas_resumen_MetaCyc <- c(
  "Grupo",
  "Ruta_MetaCyc",
  "Abundancia_media",
  "Prevalencia",
  "Abundancia_global",
  "Diferencia_pp"
)


# Presentación de resultados

print(
  rutas_dominantes_MetaCyc_integracion[
    , columnas_resumen_MetaCyc
  ],
  row.names = FALSE
)

# 9.6.4. Rutas MetaCyc con mayores desviaciones positivas

rutas_caracteristicas_MetaCyc_integracion <- do.call(
  rbind,
  lapply(
    split(
      resumen_MetaCyc_integracion,
      resumen_MetaCyc_integracion$Grupo
    ),
    function(x) {
      
      # Seleccionar únicamente diferencias positivas
      
      x <- x[
        x$Diferencia_pp > 0,
        ,
        drop = FALSE
      ]
      
      # Ordenar de mayor a menor diferencia
      
      x <- x[
        order(
          -x$Diferencia_pp,
          x$Ruta_MetaCyc
        ),
        ,
        drop = FALSE
      ]
      
      head(x, 10)
    }
  )
)

rownames(rutas_caracteristicas_MetaCyc_integracion) <- NULL


# Validación

stopifnot(
  nrow(rutas_caracteristicas_MetaCyc_integracion) <= 40,
  
  length(
    unique(rutas_caracteristicas_MetaCyc_integracion$Grupo)
  ) == 4,
  
  all(
    table(
      rutas_caracteristicas_MetaCyc_integracion$Grupo
    ) <= 10
  ),
  
  all(
    rutas_caracteristicas_MetaCyc_integracion$
      Diferencia_pp > 0
  ),
  
  !anyDuplicated(
    rutas_caracteristicas_MetaCyc_integracion[
      , c("Grupo", "Ruta_MetaCyc")
    ]
  )
)


# Número de rutas seleccionadas por grupo

print(
  table(rutas_caracteristicas_MetaCyc_integracion$Grupo)
)


# Presentación de resultados

print(
  rutas_caracteristicas_MetaCyc_integracion[
    , columnas_resumen_MetaCyc
  ],
  row.names = FALSE
)

# 9.6.5. Diagnóstico de rutas con perfiles idénticos

# Comparación de los perfiles de abundancia
# de todas las parejas de rutas MetaCyc

pares_rutas_MetaCyc_integracion <- combn(
  colnames(matriz_MetaCyc_integracion),
  2
)

diferencias_rutas_MetaCyc_integracion <- apply(
  pares_rutas_MetaCyc_integracion,
  2,
  function(par) {
    
    max(
      abs(
        matriz_MetaCyc_integracion[, par[1]] -
          matriz_MetaCyc_integracion[, par[2]]
      )
    )
  }
)

# Identificación de perfiles numéricamente idénticos

indices_rutas_identicas_integracion <- which(
  diferencias_rutas_MetaCyc_integracion < 1e-12
)

rutas_identicas_MetaCyc_integracion <- data.frame(
  Ruta_1 = pares_rutas_MetaCyc_integracion[
    1, indices_rutas_identicas_integracion
  ],
  
  Ruta_2 = pares_rutas_MetaCyc_integracion[
    2, indices_rutas_identicas_integracion
  ],
  
  Diferencia_maxima =
    diferencias_rutas_MetaCyc_integracion[
      indices_rutas_identicas_integracion
    ],
  
  row.names = NULL
)

# Validación

stopifnot(
  ncol(pares_rutas_MetaCyc_integracion) ==
    choose(572, 2),
  
  all(
    rutas_identicas_MetaCyc_integracion$
      Diferencia_maxima < 1e-12
  )
)

# Número de parejas comparadas

print(ncol(pares_rutas_MetaCyc_integracion))

# Número de parejas con perfiles idénticos

print(nrow(rutas_identicas_MetaCyc_integracion))

# Identificación de las rutas

print(
  rutas_identicas_MetaCyc_integracion,
  row.names = FALSE
)

# ------------------------------------------------------------
# 9.7. Caracterización de gremios ecológicos FUNGuild
# ------------------------------------------------------------

# 9.7.1. Comprobación de la matriz de gremios

matriz_gremios_integracion <- as.matrix(
  bloques_integracion$Gremios
)

# Validación de la matriz

stopifnot(
  is.numeric(matriz_gremios_integracion),
  
  identical(
    dim(matriz_gremios_integracion),
    c(26L, 72L)
  ),
  
  identical(
    rownames(matriz_gremios_integracion),
    ids_integracion
  ),
  
  !anyDuplicated(
    colnames(matriz_gremios_integracion)
  ),
  
  !anyNA(matriz_gremios_integracion),
  
  all(is.finite(matriz_gremios_integracion)),
  
  all(matriz_gremios_integracion >= 0),
  
  all(
    abs(rowSums(matriz_gremios_integracion) - 1) < 1e-6
  )
)


# Dimensiones de la matriz

print(dim(matriz_gremios_integracion))


# Identificadores de los gremios ecológicos

print(colnames(matriz_gremios_integracion))


# Distribución de las sumas por invernadero

print(summary(rowSums(matriz_gremios_integracion)))

# 9.7.2. Caracterización de gremios ecológicos por grupos

resumen_gremios_integracion <-
  caracterizar_taxonomia_integracion(
    matriz_gremios_integracion,
    grupos_integracion[ids_integracion]
  )


# Adaptación del nombre de la columna

names(resumen_gremios_integracion)[
  names(resumen_gremios_integracion) == "Familia"
] <- "Gremio"


# Validación de los resultados

stopifnot(
  nrow(resumen_gremios_integracion) == 4 * 72,
  
  length(
    unique(resumen_gremios_integracion$Gremio)
  ) == 72,
  
  all(
    resumen_gremios_integracion$Prevalencia >= 0
  ),
  
  all(
    resumen_gremios_integracion$Prevalencia <= 100
  ),
  
  all(
    is.na(resumen_gremios_integracion$SD) ==
      (resumen_gremios_integracion$Invernaderos == 1)
  )
)


# Validación de las abundancias relativas por grupo

validacion_abundancia_gremios_integracion <- aggregate(
  Abundancia_media ~ Grupo,
  data = resumen_gremios_integracion,
  FUN = sum
)

stopifnot(
  nrow(validacion_abundancia_gremios_integracion) == 4,
  
  all(
    abs(
      validacion_abundancia_gremios_integracion$
        Abundancia_media - 100
    ) < 1e-6
  )
)


# Presentación de las comprobaciones

print(dim(resumen_gremios_integracion))

print(
  validacion_abundancia_gremios_integracion,
  row.names = FALSE
)

print(
  head(resumen_gremios_integracion),
  row.names = FALSE
)

# 9.7.3. Selección de gremios ecológicos dominantes

gremios_dominantes_integracion <- do.call(
  rbind,
  lapply(
    split(
      resumen_gremios_integracion,
      resumen_gremios_integracion$Grupo
    ),
    function(x) {
      
      # Excluir categorías con abundancia cero
      
      x <- x[
        x$Abundancia_media > 0,
        ,
        drop = FALSE
      ]
      
      # Ordenar por abundancia relativa media
      
      x <- x[
        order(
          -x$Abundancia_media,
          x$Gremio
        ),
        ,
        drop = FALSE
      ]
      
      head(x, 10)
    }
  )
)

rownames(gremios_dominantes_integracion) <- NULL


# Validación

stopifnot(
  nrow(gremios_dominantes_integracion) <= 40,
  
  length(
    unique(gremios_dominantes_integracion$Grupo)
  ) == 4,
  
  all(
    table(gremios_dominantes_integracion$Grupo) <= 10
  ),
  
  all(
    gremios_dominantes_integracion$Abundancia_media > 0
  ),
  
  !anyDuplicated(
    gremios_dominantes_integracion[
      , c("Grupo", "Gremio")
    ]
  )
)


# Columnas para la presentación de resultados

columnas_resumen_gremios <- c(
  "Grupo",
  "Gremio",
  "Abundancia_media",
  "Prevalencia",
  "Abundancia_global",
  "Diferencia_pp"
)


# Número de gremios seleccionados por grupo

print(
  table(gremios_dominantes_integracion$Grupo)
)


# Número total de registros

print(nrow(gremios_dominantes_integracion))


# Presentación de resultados

print(
  gremios_dominantes_integracion[
    , columnas_resumen_gremios
  ],
  row.names = FALSE
)

# 9.7.4. Gremios con mayores desviaciones positivas

gremios_caracteristicos_integracion <- do.call(
  rbind,
  lapply(
    split(
      resumen_gremios_integracion,
      resumen_gremios_integracion$Grupo
    ),
    function(x) {
      
      # Seleccionar únicamente diferencias positivas
      
      x <- x[
        x$Diferencia_pp > 0,
        ,
        drop = FALSE
      ]
      
      # Ordenar de mayor a menor diferencia
      
      x <- x[
        order(
          -x$Diferencia_pp,
          x$Gremio
        ),
        ,
        drop = FALSE
      ]
      
      head(x, 10)
    }
  )
)

rownames(gremios_caracteristicos_integracion) <- NULL


# Validación

stopifnot(
  nrow(gremios_caracteristicos_integracion) <= 40,
  
  length(
    unique(gremios_caracteristicos_integracion$Grupo)
  ) == 4,
  
  all(
    table(
      gremios_caracteristicos_integracion$Grupo
    ) <= 10
  ),
  
  all(
    gremios_caracteristicos_integracion$
      Diferencia_pp > 0
  ),
  
  all(
    gremios_caracteristicos_integracion$
      Abundancia_media > 0
  ),
  
  !anyDuplicated(
    gremios_caracteristicos_integracion[
      , c("Grupo", "Gremio")
    ]
  )
)


# Número de gremios seleccionados por grupo

print(
  table(gremios_caracteristicos_integracion$Grupo)
)


# Número total de registros

print(nrow(gremios_caracteristicos_integracion))


# Presentación de resultados

print(
  gremios_caracteristicos_integracion[
    , columnas_resumen_gremios
  ],
  row.names = FALSE
)

# 9.7.5. Diagnóstico de categorías simples y compuestas

# Identificación de categorías compuestas

categorias_compuestas_gremios_integracion <- grepl(
  "-",
  colnames(matriz_gremios_integracion),
  fixed = TRUE
)


# Número de categorías de cada tipo

numero_categorias_gremios_integracion <- data.frame(
  Tipo = c("Simple", "Compuesta"),
  
  Categorias = c(
    sum(!categorias_compuestas_gremios_integracion),
    sum(categorias_compuestas_gremios_integracion)
  )
)


# Abundancias relativas por invernadero

complejidad_gremios_integracion <- data.frame(
  ID_invernadero = ids_integracion,
  
  Grupo = as.integer(
    grupos_integracion[ids_integracion]
  ),
  
  Abundancia_simple = rowSums(
    matriz_gremios_integracion[
      , !categorias_compuestas_gremios_integracion,
      drop = FALSE
    ]
  ) * 100,
  
  Abundancia_compuesta = rowSums(
    matriz_gremios_integracion[
      , categorias_compuestas_gremios_integracion,
      drop = FALSE
    ]
  ) * 100,
  
  row.names = NULL
)


# Validación

stopifnot(
  sum(numero_categorias_gremios_integracion$Categorias) == 72,
  
  identical(
    rownames(matriz_gremios_integracion),
    ids_integracion
  ),
  
  nrow(complejidad_gremios_integracion) == 26,
  
  !anyNA(complejidad_gremios_integracion),
  
  all(
    abs(
      complejidad_gremios_integracion$Abundancia_simple +
        complejidad_gremios_integracion$Abundancia_compuesta -
        100
    ) < 1e-6
  )
)


# Resumen de abundancias por grupo

resumen_complejidad_gremios_integracion <- aggregate(
  cbind(
    Abundancia_simple,
    Abundancia_compuesta
  ) ~ Grupo,
  
  data = complejidad_gremios_integracion,
  
  FUN = mean
)


# Presentación de resultados

print(
  numero_categorias_gremios_integracion,
  row.names = FALSE
)

print(
  resumen_complejidad_gremios_integracion,
  row.names = FALSE
)

# 9.7.6. Validación final del bloque FUNGuild

validacion_final_gremios_integracion <- data.frame(
  
  Comprobacion = c(
    "Invernaderos analizados",
    "Categorias originales",
    "Registros de caracterizacion",
    "Gremios dominantes",
    "Gremios con diferencias positivas",
    "Categorias simples",
    "Categorias compuestas",
    "Grupos caracterizados"
  ),
  
  Observado = c(
    nrow(matriz_gremios_integracion),
    ncol(matriz_gremios_integracion),
    nrow(resumen_gremios_integracion),
    nrow(gremios_dominantes_integracion),
    nrow(gremios_caracteristicos_integracion),
    sum(!categorias_compuestas_gremios_integracion),
    sum(categorias_compuestas_gremios_integracion),
    nrow(resumen_complejidad_gremios_integracion)
  ),
  
  Esperado = c(
    26,
    72,
    288,
    38,
    36,
    10,
    62,
    4
  )
)


# Comprobación de concordancia

validacion_final_gremios_integracion$Validado <-
  with(
    validacion_final_gremios_integracion,
    Observado == Esperado
  )


# Validación final

stopifnot(
  all(validacion_final_gremios_integracion$Validado),
  
  all(
    abs(
      validacion_abundancia_gremios_integracion$
        Abundancia_media - 100
    ) < 1e-6
  )
)


# Presentación de resultados

print(
  validacion_final_gremios_integracion,
  row.names = FALSE
)

# ------------------------------------------------------------
# 9.8. Síntesis integrada de los grupos
# ------------------------------------------------------------

# 9.8.1. Tabla resumen de caracterización integrada

sintesis_grupos_integracion <-
  representatividad_grupos_integracion

# Incorporación de la resolución taxonómica 16S

sintesis_grupos_integracion$NC_16S <-
  resumen_resolucion_16S_integracion$Abundancia_NC[
    match(
      sintesis_grupos_integracion$Grupo,
      resumen_resolucion_16S_integracion$Grupo
    )
  ]


# Incorporación de la resolución taxonómica ITS

sintesis_grupos_integracion$NC_ITS <-
  resumen_resolucion_ITS_integracion$Abundancia_NC[
    match(
      sintesis_grupos_integracion$Grupo,
      resumen_resolucion_ITS_integracion$Grupo
    )
  ]


# Incorporación de las asignaciones simples FUNGuild

sintesis_grupos_integracion$Gremios_simples <-
  resumen_complejidad_gremios_integracion$Abundancia_simple[
    match(
      sintesis_grupos_integracion$Grupo,
      resumen_complejidad_gremios_integracion$Grupo
    )
  ]


# Incorporación de las asignaciones compuestas FUNGuild

sintesis_grupos_integracion$Gremios_compuestos <-
  resumen_complejidad_gremios_integracion$Abundancia_compuesta[
    match(
      sintesis_grupos_integracion$Grupo,
      resumen_complejidad_gremios_integracion$Grupo
    )
  ]


# Validación de la tabla integrada

stopifnot(
  nrow(sintesis_grupos_integracion) == 4,
  
  !anyDuplicated(sintesis_grupos_integracion$Grupo),
  
  !anyNA(sintesis_grupos_integracion),
  
  sum(sintesis_grupos_integracion$Invernaderos) == 26,
  
  sum(sintesis_grupos_integracion$Propietarios) == 18,
  
  abs(
    sum(
      sintesis_grupos_integracion$Porcentaje_invernaderos
    ) - 100
  ) < 1e-6,
  
  all(
    abs(
      sintesis_grupos_integracion$Gremios_simples +
        sintesis_grupos_integracion$Gremios_compuestos -
        100
    ) < 1e-6
  ),
  
  abs(
    weighted.mean(
      sintesis_grupos_integracion$Silueta_media,
      sintesis_grupos_integracion$Invernaderos
    ) - max(siluetas_integracion$Silueta_media)
  ) < 1e-10
)


# Presentación de resultados

print(dim(sintesis_grupos_integracion))

print(
  sintesis_grupos_integracion,
  row.names = FALSE
)

# 9.8.2. Síntesis de las propiedades edáficas

# Tabla comparativa de medianas por grupo

sintesis_medianas_suelo_integracion <- reshape(
  resumen_suelo_grupos_integracion[
    , c("Variable", "Grupo", "Mediana")
  ],
  
  idvar = "Variable",
  
  timevar = "Grupo",
  
  direction = "wide"
)

# Renombrar las columnas

names(sintesis_medianas_suelo_integracion) <- c(
  "Variable",
  "Grupo_1",
  "Grupo_2",
  "Grupo_3",
  "Grupo_4"
)

rownames(sintesis_medianas_suelo_integracion) <- NULL


# Tabla comparativa de perfiles estandarizados

sintesis_zscore_suelo_integracion <- data.frame(
  Variable = colnames(perfil_suelo_grupos_integracion),
  
  t(perfil_suelo_grupos_integracion),
  
  row.names = NULL
)


# Validación de ambas tablas

stopifnot(
  identical(
    dim(sintesis_medianas_suelo_integracion),
    c(17L, 5L)
  ),
  
  identical(
    dim(sintesis_zscore_suelo_integracion),
    c(17L, 5L)
  ),
  
  identical(
    sintesis_medianas_suelo_integracion$Variable,
    sintesis_zscore_suelo_integracion$Variable
  ),
  
  !anyNA(sintesis_medianas_suelo_integracion),
  
  !anyNA(sintesis_zscore_suelo_integracion)
)


# Comprobación adicional de los perfiles estandarizados

pesos_grupos_suelo_integracion <- as.numeric(
  table(grupos_integracion)
)

media_ponderada_zscore_integracion <- as.numeric(
  crossprod(
    pesos_grupos_suelo_integracion / 26,
    perfil_suelo_grupos_integracion
  )
)

stopifnot(
  all(abs(media_ponderada_zscore_integracion) < 1e-10)
)


# Presentación de las medianas

print(
  sintesis_medianas_suelo_integracion,
  row.names = FALSE
)


# Presentación de los perfiles estandarizados

print(
  sintesis_zscore_suelo_integracion,
  row.names = FALSE
)

# 9.8.3. Síntesis del manejo agrícola

# Selección de las variables necesarias

sintesis_manejo_integracion <- reshape(
  frecuencias_manejo_integracion[
    , c("Variable", "Categoria", "Grupo", "Porcentaje")
  ],
  
  idvar = c("Variable", "Categoria"),
  
  timevar = "Grupo",
  
  direction = "wide"
)


# Renombrar las columnas correspondientes a los grupos

names(sintesis_manejo_integracion) <- sub(
  "^Porcentaje\\.",
  "Grupo_",
  names(sintesis_manejo_integracion)
)


# Ordenar las columnas

sintesis_manejo_integracion <-
  sintesis_manejo_integracion[
    , c(
      "Variable",
      "Categoria",
      "Grupo_1",
      "Grupo_2",
      "Grupo_3",
      "Grupo_4"
    )
  ]

rownames(sintesis_manejo_integracion) <- NULL


# Validación de la estructura

stopifnot(
  ncol(sintesis_manejo_integracion) == 6,
  
  length(
    unique(sintesis_manejo_integracion$Variable)
  ) == 7,
  
  !anyNA(sintesis_manejo_integracion),
  
  !anyDuplicated(
    sintesis_manejo_integracion[
      , c("Variable", "Categoria")
    ]
  ),
  
  all(
    as.matrix(
      sintesis_manejo_integracion[, 3:6]
    ) >= 0
  ),
  
  all(
    as.matrix(
      sintesis_manejo_integracion[, 3:6]
    ) <= 100
  )
)


# Validación de los porcentajes por variable y grupo

validacion_sintesis_manejo_integracion <- aggregate(
  cbind(
    Grupo_1,
    Grupo_2,
    Grupo_3,
    Grupo_4
  ) ~ Variable,
  
  data = sintesis_manejo_integracion,
  
  FUN = sum
)

stopifnot(
  nrow(validacion_sintesis_manejo_integracion) == 7,
  
  all(
    abs(
      as.matrix(
        validacion_sintesis_manejo_integracion[, 2:5]
      ) - 100
    ) < 1e-6
  )
)


# Presentación de resultados

print(dim(sintesis_manejo_integracion))

print(
  sintesis_manejo_integracion,
  row.names = FALSE
)

print(
  validacion_sintesis_manejo_integracion,
  row.names = FALSE
)

# 9.8.4. Síntesis microbiológica y funcional

# 9.8.4.1. Unificación de las tablas de caracterización

unificar_resumen_integracion <- function(
    tabla,
    bloque,
    columna_elemento,
    criterio
) {
  
  data.frame(
    Bloque = bloque,
    
    Criterio = criterio,
    
    Grupo = tabla$Grupo,
    
    Elemento = tabla[[columna_elemento]],
    
    Invernaderos = tabla$Invernaderos,
    
    Abundancia_media = tabla$Abundancia_media,
    
    Abundancia_mediana = tabla$Abundancia_mediana,
    
    SD = tabla$SD,
    
    Prevalencia = tabla$Prevalencia,
    
    Abundancia_global = tabla$Abundancia_global,
    
    Diferencia_pp = tabla$Diferencia_pp,
    
    row.names = NULL
  )
}


# Construcción de la tabla conjunta

sintesis_microbiologica_integracion <- rbind(
  
  # Familias 16S
  
  unificar_resumen_integracion(
    familias_dominantes_16S_integracion,
    "Familias_16S",
    "Familia",
    "Dominantes"
  ),
  
  unificar_resumen_integracion(
    familias_caracteristicas_16S_integracion,
    "Familias_16S",
    "Familia",
    "Desviacion_positiva"
  ),
  
  # Familias ITS
  
  unificar_resumen_integracion(
    familias_dominantes_ITS_integracion,
    "Familias_ITS",
    "Familia",
    "Dominantes"
  ),
  
  unificar_resumen_integracion(
    familias_caracteristicas_ITS_integracion,
    "Familias_ITS",
    "Familia",
    "Desviacion_positiva"
  ),
  
  # Rutas metabólicas MetaCyc
  
  unificar_resumen_integracion(
    rutas_dominantes_MetaCyc_integracion,
    "MetaCyc",
    "Ruta_MetaCyc",
    "Dominantes"
  ),
  
  unificar_resumen_integracion(
    rutas_caracteristicas_MetaCyc_integracion,
    "MetaCyc",
    "Ruta_MetaCyc",
    "Desviacion_positiva"
  ),
  
  # Gremios ecológicos FUNGuild
  
  unificar_resumen_integracion(
    gremios_dominantes_integracion,
    "Gremios",
    "Gremio",
    "Dominantes"
  ),
  
  unificar_resumen_integracion(
    gremios_caracteristicos_integracion,
    "Gremios",
    "Gremio",
    "Desviacion_positiva"
  )
)

rownames(sintesis_microbiologica_integracion) <- NULL


# Número esperado de registros

n_registros_sintesis_microbiologica <- sum(
  nrow(familias_dominantes_16S_integracion),
  nrow(familias_caracteristicas_16S_integracion),
  nrow(familias_dominantes_ITS_integracion),
  nrow(familias_caracteristicas_ITS_integracion),
  nrow(rutas_dominantes_MetaCyc_integracion),
  nrow(rutas_caracteristicas_MetaCyc_integracion),
  nrow(gremios_dominantes_integracion),
  nrow(gremios_caracteristicos_integracion)
)


# Validación de la tabla conjunta

stopifnot(
  nrow(sintesis_microbiologica_integracion) ==
    n_registros_sintesis_microbiologica,
  
  ncol(sintesis_microbiologica_integracion) == 11,
  
  length(
    unique(sintesis_microbiologica_integracion$Bloque)
  ) == 4,
  
  length(
    unique(sintesis_microbiologica_integracion$Grupo)
  ) == 4,
  
  length(
    unique(sintesis_microbiologica_integracion$Criterio)
  ) == 2,
  
  !anyNA(
    sintesis_microbiologica_integracion[
      , names(sintesis_microbiologica_integracion) != "SD"
    ]
  ),
  
  all(
    is.na(sintesis_microbiologica_integracion$SD) ==
      (sintesis_microbiologica_integracion$Invernaderos == 1)
  ),
  
  !anyDuplicated(
    sintesis_microbiologica_integracion[
      , c("Bloque", "Criterio", "Grupo", "Elemento")
    ]
  ),
  
  all(
    sintesis_microbiologica_integracion$Diferencia_pp[
      sintesis_microbiologica_integracion$Criterio ==
        "Desviacion_positiva"
    ] > 0
  )
)


# Presentación de las comprobaciones

print(dim(sintesis_microbiologica_integracion))

print(
  with(
    sintesis_microbiologica_integracion,
    table(Bloque, Criterio)
  )
)

print(
  with(
    sintesis_microbiologica_integracion,
    table(Bloque, Grupo, Criterio)
  )
)

# ============================================================
# 10. FIGURAS Y EXPORTACIÓN DE RESULTADOS
# ============================================================

# ------------------------------------------------------------
# 10.1. Dendrograma de la integración multivariante
# ------------------------------------------------------------

# 10.1.1. Preparación gráfica


# Paleta común para los cuatro grupos

colores_grupos_integracion <- c(
  "1" = "#0072B2",
  "2" = "#D55E00",
  "3" = "#009E73",
  "4" = "#CC79A7"
)


# Altura de corte correspondiente a cuatro grupos

n_invernaderos_integracion <- length(ids_integracion)

altura_inferior_integracion <-
  cluster_integracion$height[
    n_invernaderos_integracion - k_integracion
  ]

altura_superior_integracion <-
  cluster_integracion$height[
    n_invernaderos_integracion - k_integracion + 1
  ]

altura_corte_integracion <- mean(
  c(
    altura_inferior_integracion,
    altura_superior_integracion
  )
)


# Validación de la altura de corte

grupos_corte_altura_integracion <- cutree(
  cluster_integracion,
  h = altura_corte_integracion
)

stopifnot(
  altura_inferior_integracion <
    altura_superior_integracion,
  
  identical(
    grupos_corte_altura_integracion,
    grupos_integracion
  ),
  
  length(
    unique(grupos_corte_altura_integracion)
  ) == 4,
  
  all(
    as.character(unique(grupos_integracion)) %in%
      names(colores_grupos_integracion)
  )
)


# Presentación de las alturas

print(
  data.frame(
    Altura_inferior = altura_inferior_integracion,
    Altura_corte = altura_corte_integracion,
    Altura_superior = altura_superior_integracion
  )
)


# Dendrograma preliminar

plot(
  cluster_integracion,
  
  main = "Integración multivariante de los invernaderos",
  
  xlab = "Invernaderos",
  
  ylab = "Disimilitud integrada",
  
  sub = "",
  
  hang = -1,
  
  cex = 0.7
)


# Línea horizontal de corte

abline(
  h = altura_corte_integracion,
  col = "grey40",
  lty = 2,
  lwd = 1.5
)


# Delimitación de los cuatro grupos

rect.hclust(
  cluster_integracion,
  
  k = k_integracion,
  
  border = unname(
    colores_grupos_integracion[
      as.character(
        unique(
          grupos_integracion[
            cluster_integracion$order
          ]
        )
      )
    ]
  )
)

# ------------------------------------------------------------
# 10.1.2. Exportación definitiva del dendrograma
# ------------------------------------------------------------

# Directorio de figuras

dir.create(
  "results/figures",
  recursive = TRUE,
  showWarnings = FALSE
)


# Función gráfica del dendrograma integrado

dibujar_dendrograma_integracion <- function() {
  
  parametros_originales <- par(no.readonly = TRUE)
  
  on.exit({
    layout(matrix(1))
    par(parametros_originales)
  })
  
  
  # Distribución en dos paneles independientes
  
  layout(
    matrix(c(1, 2), ncol = 1),
    heights = c(1, 6)
  )
  
  
  # ----------------------------------------------------------
  # Panel 1. Leyenda
  # ----------------------------------------------------------
  
  par(
    mar = c(0, 4.5, 0.5, 1),
    family = "sans"
  )
  
  plot.new()
  
  tamanos_grupos <- table(grupos_integracion)
  
  legend(
    "center",
    
    legend = paste0(
      "Grupo ",
      names(tamanos_grupos),
      " (n = ",
      as.integer(tamanos_grupos),
      ")"
    ),
    
    col = unname(
      colores_grupos_integracion[
        names(tamanos_grupos)
      ]
    ),
    
    lwd = 2.5,
    seg.len = 1.5,
    ncol = 2,
    bty = "n",
    cex = 0.85,
    x.intersp = 0.7,
    y.intersp = 1.1
  )
  
  
  # ----------------------------------------------------------
  # Panel 2. Dendrograma
  # ----------------------------------------------------------
  
  par(
    mar = c(4, 4.5, 2, 1),
    mgp = c(2.7, 0.8, 0),
    las = 1,
    lwd = 1.2,
    family = "sans"
  )
  
  
  # Representación del agrupamiento jerárquico
  
  plot(
    cluster_integracion,
    
    main = "",
    sub = "",
    xlab = "",
    ylab = "Disimilitud integrada",
    
    hang = -1,
    cex = 0.75
  )
  
  
  # Línea horizontal de corte
  
  abline(
    h = altura_corte_integracion,
    col = "grey40",
    lty = 2,
    lwd = 1.5
  )
  
  
  # Delimitación cromática de los grupos
  
  rect.hclust(
    cluster_integracion,
    
    k = k_integracion,
    
    border = unname(
      colores_grupos_integracion[
        as.character(
          unique(
            grupos_integracion[
              cluster_integracion$order
            ]
          )
        )
      ]
    )
  )
  
  
  # Indicación de la altura de corte
  
  mtext(
    paste0(
      "Altura de corte = ",
      formatC(
        altura_corte_integracion,
        digits = 3,
        format = "f",
        decimal.mark = ","
      )
    ),
    
    side = 3,
    line = 0.5,
    adj = 1,
    cex = 0.8
  )
  
  
  # Etiqueta del eje horizontal
  
  mtext(
    "Invernaderos",
    side = 1,
    line = 2.5,
    cex = 0.9
  )
}


# ------------------------------------------------------------
# Visualización previa en RStudio
# ------------------------------------------------------------

dibujar_dendrograma_integracion()


# ------------------------------------------------------------
# Exportación en PDF vectorial
# ------------------------------------------------------------

pdf(
  file = paste0(
    "results/figures/",
    "dendrograma_integracion_multivariante.pdf"
  ),
  
  width = 12,
  height = 8,
  family = "Helvetica",
  bg = "white"
)

dibujar_dendrograma_integracion()

dev.off()


# ------------------------------------------------------------
# Exportación en PNG a 600 ppp
# ------------------------------------------------------------

png(
  filename = paste0(
    "results/figures/",
    "dendrograma_integracion_multivariante.png"
  ),
  
  width = 12,
  height = 8,
  units = "in",
  res = 600,
  bg = "white"
)

dibujar_dendrograma_integracion()

dev.off()


# ------------------------------------------------------------
# Validación de los archivos exportados
# ------------------------------------------------------------

archivos_dendrograma_integracion <- c(
  paste0(
    "results/figures/",
    "dendrograma_integracion_multivariante.pdf"
  ),
  
  paste0(
    "results/figures/",
    "dendrograma_integracion_multivariante.png"
  )
)


validacion_archivos_dendrograma <- data.frame(
  
  Archivo = basename(
    archivos_dendrograma_integracion
  ),
  
  Existe = file.exists(
    archivos_dendrograma_integracion
  ),
  
  Tamano_KB = round(
    file.info(
      archivos_dendrograma_integracion
    )$size / 1024,
    2
  )
)


# Comprobación de la exportación

stopifnot(
  all(validacion_archivos_dendrograma$Existe),
  
  all(validacion_archivos_dendrograma$Tamano_KB > 0)
)


# Presentación de resultados

print(
  validacion_archivos_dendrograma,
  row.names = FALSE
)

# ------------------------------------------------------------
# 10.2. Representación gráfica de la PCoA integrada
# ------------------------------------------------------------

# 10.2.1. Preparación de los datos gráficos


# Recuperación de las coordenadas de la PCoA

datos_grafico_pcoa_integracion <-
  coordenadas_pcoa_integracion


# Incorporación de los grupos del análisis jerárquico

datos_grafico_pcoa_integracion$Grupo <- factor(
  
  grupos_integracion[
    datos_grafico_pcoa_integracion$ID_invernadero
  ],
  
  levels = 1:4,
  
  labels = paste("Grupo", 1:4)
)


# Incorporación de los identificadores de propietarios

datos_grafico_pcoa_integracion$Owner_id <- sub(
  "__.*$",
  "",
  datos_grafico_pcoa_integracion$ID_invernadero
)


# Incorporación de los identificadores de invernaderos

datos_grafico_pcoa_integracion$Greenhouse_id <- sub(
  "^.*__",
  "",
  datos_grafico_pcoa_integracion$ID_invernadero
)


# Adaptación de la paleta cromática del dendrograma

colores_pcoa_integracion <- setNames(
  unname(colores_grupos_integracion[as.character(1:4)]),
  paste("Grupo", 1:4)
)


# Etiquetas de los ejes

etiqueta_eje1_pcoa_integracion <- paste0(
  "PCoA 1 (",
  formatC(
    varianza_pcoa_integracion[1],
    digits = 2,
    format = "f",
    decimal.mark = ","
  ),
  " %)"
)

etiqueta_eje2_pcoa_integracion <- paste0(
  "PCoA 2 (",
  formatC(
    varianza_pcoa_integracion[2],
    digits = 2,
    format = "f",
    decimal.mark = ","
  ),
  " %)"
)


# Validación de los datos gráficos

stopifnot(
  nrow(datos_grafico_pcoa_integracion) == 26,
  
  !anyNA(datos_grafico_pcoa_integracion),
  
  !anyDuplicated(
    datos_grafico_pcoa_integracion$ID_invernadero
  ),
  
  identical(
    datos_grafico_pcoa_integracion$ID_invernadero,
    ids_integracion
  ),
  
  all(
    is.finite(datos_grafico_pcoa_integracion$PCoA1)
  ),
  
  all(
    is.finite(datos_grafico_pcoa_integracion$PCoA2)
  ),
  
  identical(
    as.integer(
      table(datos_grafico_pcoa_integracion$Grupo)
    ),
    as.integer(table(grupos_integracion))
  )
)


# Presentación de resultados

print(dim(datos_grafico_pcoa_integracion))

print(
  table(datos_grafico_pcoa_integracion$Grupo)
)

print(
  c(
    etiqueta_eje1_pcoa_integracion,
    etiqueta_eje2_pcoa_integracion
  )
)

print(
  head(datos_grafico_pcoa_integracion)
)

# ------------------------------------------------------------
# 10.2.2. Representación gráfica de la PCoA integrada
# ------------------------------------------------------------

# Etiquetas de la leyenda con el tamaño de los grupos

tamanos_grupos_pcoa_integracion <- table(
  datos_grafico_pcoa_integracion$Grupo
)

etiquetas_grupos_pcoa_integracion <- setNames(
  paste0(
    names(tamanos_grupos_pcoa_integracion),
    " (n = ",
    as.integer(tamanos_grupos_pcoa_integracion),
    ")"
  ),
  names(tamanos_grupos_pcoa_integracion)
)


# Construcción de la figura

grafico_pcoa_integracion <- ggplot(
  datos_grafico_pcoa_integracion,
  
  aes(
    x = PCoA1,
    y = PCoA2,
    colour = Grupo
  )
) +
  
  # Líneas de referencia
  
  geom_hline(
    yintercept = 0,
    colour = "grey75",
    linetype = "dashed",
    linewidth = 0.4
  ) +
  
  geom_vline(
    xintercept = 0,
    colour = "grey75",
    linetype = "dashed",
    linewidth = 0.4
  ) +
  
  # Representación de los invernaderos
  
  geom_point(
    size = 3.5,
    alpha = 0.95
  ) +
  
  # Identificación de los invernaderos sin solapamientos
  
  ggrepel::geom_text_repel(
    aes(label = Greenhouse_id),
    
    size = 3,
    seed = 123,
    
    box.padding = 0.35,
    point.padding = 0.25,
    
    force = 1,
    max.overlaps = Inf,
    max.iter = 20000,
    
    min.segment.length = 0,
    segment.colour = "grey65",
    segment.size = 0.25,
    
    show.legend = FALSE
  ) +
  
  # Paleta cromática común
  
  scale_colour_manual(
    values = colores_pcoa_integracion,
    
    breaks = names(
      etiquetas_grupos_pcoa_integracion
    ),
    
    labels = unname(
      etiquetas_grupos_pcoa_integracion
    ),
    
    drop = FALSE
  ) +
  
  # Márgenes adicionales para las etiquetas
  
  scale_x_continuous(
    expand = expansion(mult = 0.15)
  ) +
  
  scale_y_continuous(
    expand = expansion(mult = 0.15)
  ) +
  
  # Etiquetas de los ejes
  
  labs(
    x = etiqueta_eje1_pcoa_integracion,
    y = etiqueta_eje2_pcoa_integracion,
    colour = NULL
  ) +
  
  # Misma escala espacial en ambos ejes
  
  coord_equal() +
  
  # Configuración gráfica
  
  theme_bw(base_size = 12) +
  
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    
    panel.border = element_rect(
      colour = "black",
      linewidth = 0.6
    ),
    
    axis.title = element_text(
      size = 12,
      colour = "black"
    ),
    
    axis.text = element_text(
      size = 10,
      colour = "black"
    ),
    
    legend.position = "top",
    
    legend.text = element_text(
      size = 10
    ),
    
    plot.margin = margin(
      10, 15, 10, 10
    )
  ) +
  
  # Distribución de la leyenda
  
  guides(
    colour = guide_legend(
      nrow = 2,
      byrow = TRUE,
      override.aes = list(
        size = 4,
        alpha = 1
      )
    )
  )


# Validación del objeto gráfico

stopifnot(
  inherits(grafico_pcoa_integracion, "ggplot"),
  
  nrow(grafico_pcoa_integracion$data) == 26,
  
  !anyNA(
    grafico_pcoa_integracion$data$Grupo
  )
)


# Visualización preliminar

print(grafico_pcoa_integracion)

# ------------------------------------------------------------
# 10.2.3. Exportación definitiva de la PCoA integrada
# ------------------------------------------------------------

# Directorio de figuras

dir.create(
  "results/figures",
  recursive = TRUE,
  showWarnings = FALSE
)


# Exportación en PDF vectorial

ggsave(
  filename = "pcoa_integracion_multivariante.pdf",
  
  plot = grafico_pcoa_integracion,
  
  path = "results/figures",
  
  device = "pdf",
  
  width = 8,
  height = 10,
  units = "in",
  
  bg = "white"
)


# Exportación en PNG a 600 ppp

ggsave(
  filename = "pcoa_integracion_multivariante.png",
  
  plot = grafico_pcoa_integracion,
  
  path = "results/figures",
  
  device = "png",
  
  width = 8,
  height = 10,
  units = "in",
  
  dpi = 600,
  
  bg = "white"
)


# ------------------------------------------------------------
# Validación de los archivos exportados
# ------------------------------------------------------------

archivos_pcoa_integracion <- c(
  "results/figures/pcoa_integracion_multivariante.pdf",
  "results/figures/pcoa_integracion_multivariante.png"
)


validacion_archivos_pcoa <- data.frame(
  
  Archivo = basename(
    archivos_pcoa_integracion
  ),
  
  Existe = file.exists(
    archivos_pcoa_integracion
  ),
  
  Tamano_KB = round(
    file.info(
      archivos_pcoa_integracion
    )$size / 1024,
    2
  )
)


# Comprobación de la exportación

stopifnot(
  all(validacion_archivos_pcoa$Existe),
  
  all(validacion_archivos_pcoa$Tamano_KB > 0)
)


# Presentación de los resultados de validación

print(
  validacion_archivos_pcoa,
  row.names = FALSE
)

# ------------------------------------------------------------
# 10.3. Representación gráfica del análisis de silueta
# ------------------------------------------------------------

# 10.3.1. Preparación y validación de los datos gráficos


# Silueta media según el número de grupos

datos_silueta_media_integracion <-
  siluetas_integracion


# Identificación de la solución seleccionada

datos_silueta_media_integracion$Seleccionado <-
  datos_silueta_media_integracion$Grupos ==
  k_integracion


# Recuperación de las siluetas individuales

datos_silueta_individual_integracion <-
  caracterizacion_grupos_integracion[
    , c(
      "ID_invernadero",
      "Greenhouse_id",
      "Grupo",
      "Silueta"
    )
  ]


# Ordenación por grupo y valor decreciente de silueta

datos_silueta_individual_integracion <-
  datos_silueta_individual_integracion[
    order(
      datos_silueta_individual_integracion$Grupo,
      -datos_silueta_individual_integracion$Silueta
    ),
    ,
    drop = FALSE
  ]

rownames(datos_silueta_individual_integracion) <- NULL


# Preparación de los identificadores para la figura

datos_silueta_individual_integracion$Etiqueta <-
  factor(
    datos_silueta_individual_integracion$ID_invernadero,
    
    levels = rev(
      datos_silueta_individual_integracion$ID_invernadero
    )
  )


# Preparación de los grupos

datos_silueta_individual_integracion$Grupo <-
  factor(
    datos_silueta_individual_integracion$Grupo,
    
    levels = 1:4,
    
    labels = paste("Grupo", 1:4)
  )


# Silueta media de la solución seleccionada

silueta_media_global_integracion <- mean(
  datos_silueta_individual_integracion$Silueta
)


# Validación de los datos gráficos

stopifnot(
  
  nrow(datos_silueta_media_integracion) == 5,
  
  sum(
    datos_silueta_media_integracion$Seleccionado
  ) == 1,
  
  nrow(datos_silueta_individual_integracion) == 26,
  
  !anyNA(datos_silueta_individual_integracion),
  
  !anyDuplicated(
    datos_silueta_individual_integracion$ID_invernadero
  ),
  
  all(
    abs(datos_silueta_individual_integracion$Silueta) <= 1
  ),
  
  identical(
    as.integer(
      table(datos_silueta_individual_integracion$Grupo)
    ),
    as.integer(table(grupos_integracion))
  ),
  
  abs(
    silueta_media_global_integracion -
      max(siluetas_integracion$Silueta_media)
  ) < 1e-10
)


# Presentación de los resultados

print(
  datos_silueta_media_integracion,
  row.names = FALSE
)

print(
  datos_silueta_individual_integracion,
  row.names = FALSE
)

print(silueta_media_global_integracion)

# ------------------------------------------------------------
# 10.3.2. Representación gráfica de la silueta media
# ------------------------------------------------------------

# Construcción de la figura

grafico_silueta_media_integracion <- ggplot(
  
  datos_silueta_media_integracion,
  
  aes(
    x = Grupos,
    y = Silueta_media
  )
  
) +
  
  # Línea vertical de la solución seleccionada
  
  geom_vline(
    xintercept = k_integracion,
    colour = "#0072B2",
    linetype = "dashed",
    linewidth = 0.5,
    alpha = 0.6
  ) +
  
  # Evolución de la silueta media
  
  geom_line(
    colour = "grey50",
    linewidth = 0.8
  ) +
  
  # Representación de las soluciones evaluadas
  
  geom_point(
    aes(colour = Seleccionado),
    size = 3.5
  ) +
  
  # Etiquetas de los valores de silueta
  
  geom_text(
    aes(
      label = formatC(
        Silueta_media,
        digits = 3,
        format = "f",
        decimal.mark = ","
      ),
      
      colour = Seleccionado
    ),
    
    vjust = -1.2,
    size = 3.8,
    show.legend = FALSE
  ) +
  
  # Identificación cromática de la solución seleccionada
  
  scale_colour_manual(
    values = c(
      "FALSE" = "grey50",
      "TRUE" = "#0072B2"
    ),
    
    guide = "none"
  ) +
  
  # Número de grupos evaluados
  
  scale_x_continuous(
    breaks = 2:6,
    expand = expansion(mult = 0.10)
  ) +
  
  # Escala de silueta media
  
  scale_y_continuous(
    limits = c(0, 0.25),
    
    breaks = seq(
      0, 0.25, by = 0.05
    ),
    
    labels = function(x) {
      formatC(
        x,
        digits = 2,
        format = "f",
        decimal.mark = ","
      )
    },
    
    expand = expansion(mult = c(0, 0.05))
  ) +
  
  # Etiquetas de los ejes
  
  labs(
    x = "Número de grupos (k)",
    y = "Silueta media"
  ) +
  
  # Configuración gráfica
  
  theme_bw(base_size = 12) +
  
  theme(
    panel.grid.major.x = element_blank(),
    
    panel.grid.major.y = element_line(
      colour = "grey90",
      linewidth = 0.3
    ),
    
    panel.grid.minor = element_blank(),
    
    panel.border = element_rect(
      colour = "black",
      linewidth = 0.6
    ),
    
    axis.title = element_text(
      size = 12,
      colour = "black"
    ),
    
    axis.text = element_text(
      size = 10,
      colour = "black"
    ),
    
    plot.margin = margin(
      10, 15, 10, 10
    )
  )


# Validación del objeto gráfico

stopifnot(
  
  inherits(
    grafico_silueta_media_integracion,
    "ggplot"
  ),
  
  nrow(
    grafico_silueta_media_integracion$data
  ) == 5,
  
  sum(
    grafico_silueta_media_integracion$data$Seleccionado
  ) == 1
)


# Visualización preliminar

print(grafico_silueta_media_integracion)

# ------------------------------------------------------------
# 10.3.3. Representación gráfica de las siluetas individuales
# ------------------------------------------------------------

# Construcción de la figura

grafico_silueta_individual_integracion <- ggplot(
  
  datos_silueta_individual_integracion,
  
  aes(
    x = Silueta,
    y = Etiqueta,
    fill = Grupo
  )
  
) +
  
  # Línea de referencia en cero
  
  geom_vline(
    xintercept = 0,
    colour = "grey50",
    linewidth = 0.4
  ) +
  
  # Representación de las siluetas individuales
  
  geom_col(
    width = 0.8
  ) +
  
  # Identificación de la silueta igual a cero
  
  geom_point(
    data = subset(
      datos_silueta_individual_integracion,
      Silueta == 0
    ),
    
    shape = 21,
    size = 2.5,
    colour = "grey30",
    stroke = 0.3,
    show.legend = FALSE
  ) +
  
  # Línea de la silueta media global
  
  geom_vline(
    xintercept = silueta_media_global_integracion,
    colour = "black",
    linetype = "dashed",
    linewidth = 0.6
  ) +
  
  # Paleta cromática común
  
  scale_fill_manual(
    values = colores_pcoa_integracion,
    
    breaks = names(
      etiquetas_grupos_pcoa_integracion
    ),
    
    labels = unname(
      etiquetas_grupos_pcoa_integracion
    ),
    
    drop = FALSE
  ) +
  
  # Identificadores abreviados de los invernaderos
  
  scale_y_discrete(
    labels = function(x) {
      sub("^.*__", "", x)
    }
  ) +
  
  # Escala del coeficiente de silueta
  
  scale_x_continuous(
    limits = c(-0.05, 0.40),
    
    breaks = seq(
      -0.05, 0.40, by = 0.05
    ),
    
    labels = function(x) {
      formatC(
        x,
        digits = 2,
        format = "f",
        decimal.mark = ","
      )
    },
    
    expand = expansion(mult = 0.02)
  ) +
  
  # Etiquetas de los ejes
  
  labs(
    x = "Coeficiente de silueta individual",
    y = "Invernaderos",
    fill = NULL,
    
    subtitle = paste0(
      "Silueta media global = ",
      formatC(
        silueta_media_global_integracion,
        digits = 3,
        format = "f",
        decimal.mark = ","
      )
    )
  ) +
  
  # Configuración gráfica
  
  theme_bw(base_size = 12) +
  
  theme(
    panel.grid.major.y = element_blank(),
    
    panel.grid.major.x = element_line(
      colour = "grey90",
      linewidth = 0.3
    ),
    
    panel.grid.minor = element_blank(),
    
    panel.border = element_rect(
      colour = "black",
      linewidth = 0.6
    ),
    
    axis.title = element_text(
      size = 12,
      colour = "black"
    ),
    
    axis.text.x = element_text(
      size = 9,
      colour = "black"
    ),
    
    axis.text.y = element_text(
      size = 10,
      colour = "black"
    ),
    
    legend.position = "top",
    
    legend.text = element_text(
      size = 10
    ),
    
    plot.subtitle = element_text(
      size = 10,
      hjust = 1
    ),
    
    plot.margin = margin(
      10, 15, 10, 10
    )
  ) +
  
  # Distribución de la leyenda
  
  guides(
    fill = guide_legend(
      nrow = 2,
      byrow = TRUE
    )
  )


# Validación del objeto gráfico

stopifnot(
  
  inherits(
    grafico_silueta_individual_integracion,
    "ggplot"
  ),
  
  nrow(
    grafico_silueta_individual_integracion$data
  ) == 26,
  
  sum(
    grafico_silueta_individual_integracion$data$Silueta < 0
  ) == 1,
  
  sum(
    grafico_silueta_individual_integracion$data$Silueta == 0
  ) == 1,
  
  all(
    grafico_silueta_individual_integracion$data$Silueta >= -0.05
  ),
  
  all(
    grafico_silueta_individual_integracion$data$Silueta <= 0.40
  )
)


# Visualización preliminar

print(grafico_silueta_individual_integracion)

# ------------------------------------------------------------
# 10.3.4. Exportación de las figuras del análisis de silueta
# ------------------------------------------------------------

# Directorio de figuras

dir.create(
  "results/figures",
  recursive = TRUE,
  showWarnings = FALSE
)


# ------------------------------------------------------------
# Exportación de la figura de silueta media
# ------------------------------------------------------------

# PDF vectorial

ggsave(
  filename = "silueta_media_integracion_multivariante.pdf",
  plot = grafico_silueta_media_integracion,
  path = "results/figures",
  device = "pdf",
  width = 8,
  height = 5,
  units = "in",
  bg = "white"
)


# PNG a 600 ppp

ggsave(
  filename = "silueta_media_integracion_multivariante.png",
  plot = grafico_silueta_media_integracion,
  path = "results/figures",
  device = "png",
  width = 8,
  height = 5,
  units = "in",
  dpi = 600,
  bg = "white"
)


# ------------------------------------------------------------
# Exportación de la figura de siluetas individuales
# ------------------------------------------------------------

# PDF vectorial

ggsave(
  filename = "siluetas_individuales_integracion_multivariante.pdf",
  plot = grafico_silueta_individual_integracion,
  path = "results/figures",
  device = "pdf",
  width = 9,
  height = 10,
  units = "in",
  bg = "white"
)


# PNG a 600 ppp

ggsave(
  filename = "siluetas_individuales_integracion_multivariante.png",
  plot = grafico_silueta_individual_integracion,
  path = "results/figures",
  device = "png",
  width = 9,
  height = 10,
  units = "in",
  dpi = 600,
  bg = "white"
)


# ------------------------------------------------------------
# Validación de los archivos exportados
# ------------------------------------------------------------

archivos_silueta_integracion <- file.path(
  "results/figures",
  c(
    "silueta_media_integracion_multivariante.pdf",
    "silueta_media_integracion_multivariante.png",
    "siluetas_individuales_integracion_multivariante.pdf",
    "siluetas_individuales_integracion_multivariante.png"
  )
)


validacion_archivos_silueta <- data.frame(
  
  Archivo = basename(
    archivos_silueta_integracion
  ),
  
  Existe = file.exists(
    archivos_silueta_integracion
  ),
  
  Tamano_KB = round(
    file.info(
      archivos_silueta_integracion
    )$size / 1024,
    2
  )
)


# Comprobación de la exportación

stopifnot(
  
  nrow(validacion_archivos_silueta) == 4,
  
  all(validacion_archivos_silueta$Existe),
  
  all(validacion_archivos_silueta$Tamano_KB > 0)
)


# Presentación de los resultados

print(
  validacion_archivos_silueta,
  row.names = FALSE
)

# ------------------------------------------------------------
# 10.4. Representación gráfica del análisis de sensibilidad
#      por bloques
# ------------------------------------------------------------

# 10.4.1. Preparación y validación de los datos gráficos


# Recuperación de los resultados del apartado 8.1

datos_sensibilidad_bloques_integracion <-
  sensibilidad_bloques_integracion


# Etiquetas de los bloques para la representación gráfica

etiquetas_bloques_sensibilidad_integracion <- c(
  "Manejo" = "Manejo agrícola",
  "Suelo" = "Propiedades edáficas",
  "Familias_16S" = "Familias 16S",
  "Familias_ITS" = "Familias ITS",
  "MetaCyc" = "Rutas MetaCyc",
  "Gremios" = "Gremios fúngicos"
)


# Transformación de los datos a formato largo

datos_grafico_sensibilidad_integracion <- rbind(
  
  data.frame(
    Bloque = datos_sensibilidad_bloques_integracion$Bloque_excluido,
    
    Indicador = "Distancias integradas",
    
    Correlacion =
      datos_sensibilidad_bloques_integracion$Correlacion_distancias,
    
    AM_aislado =
      datos_sensibilidad_bloques_integracion$AM_aislado
  ),
  
  data.frame(
    Bloque = datos_sensibilidad_bloques_integracion$Bloque_excluido,
    
    Indicador = "Distancias cofenéticas",
    
    Correlacion =
      datos_sensibilidad_bloques_integracion$Correlacion_dendrogramas,
    
    AM_aislado =
      datos_sensibilidad_bloques_integracion$AM_aislado
  )
)


# Ordenación de los bloques

datos_grafico_sensibilidad_integracion$Bloque <-
  factor(
    datos_grafico_sensibilidad_integracion$Bloque,
    
    levels = rev(nombres_bloques)
  )


# Ordenación de los indicadores

datos_grafico_sensibilidad_integracion$Indicador <-
  factor(
    datos_grafico_sensibilidad_integracion$Indicador,
    
    levels = c(
      "Distancias integradas",
      "Distancias cofenéticas"
    )
  )


# Etiquetas para la permanencia de AM como grupo unipersonal

datos_grafico_sensibilidad_integracion$Estado_AM <-
  ifelse(
    datos_grafico_sensibilidad_integracion$AM_aislado,
    
    "AM1 permanece aislado",
    
    "AM1 deja de estar aislado"
  )


# ------------------------------------------------------------
# Validación de los datos gráficos
# ------------------------------------------------------------

stopifnot(
  
  nrow(datos_sensibilidad_bloques_integracion) == 6,
  
  nrow(datos_grafico_sensibilidad_integracion) == 12,
  
  !anyNA(datos_grafico_sensibilidad_integracion),
  
  all(
    is.finite(
      datos_grafico_sensibilidad_integracion$Correlacion
    )
  ),
  
  all(
    abs(
      datos_grafico_sensibilidad_integracion$Correlacion
    ) <= 1
  ),
  
  all(
    table(
      datos_grafico_sensibilidad_integracion$Bloque
    ) == 2
  ),
  
  all(
    table(
      datos_grafico_sensibilidad_integracion$Indicador
    ) == 6
  ),
  
  !anyDuplicated(
    datos_grafico_sensibilidad_integracion[
      , c("Bloque", "Indicador")
    ]
  ),
  
  sum(
    !datos_sensibilidad_bloques_integracion$AM_aislado
  ) == 1
)


# Presentación de los resultados

print(
  datos_sensibilidad_bloques_integracion,
  row.names = FALSE
)

print(
  datos_grafico_sensibilidad_integracion,
  row.names = FALSE
)

print(
  dim(datos_grafico_sensibilidad_integracion)
)

# ------------------------------------------------------------
# 10.4.2. Representación gráfica de la sensibilidad por bloques
# ------------------------------------------------------------

# Preparación de las etiquetas de los bloques

etiquetas_grafico_sensibilidad_integracion <-
  etiquetas_bloques_sensibilidad_integracion


# Identificación del bloque cuya exclusión modifica
# el aislamiento de AM1

bloques_modificacion_AM_integracion <-
  datos_sensibilidad_bloques_integracion$Bloque_excluido[
    !datos_sensibilidad_bloques_integracion$AM_aislado
  ]


etiquetas_grafico_sensibilidad_integracion[
  bloques_modificacion_AM_integracion
] <- paste0(
  etiquetas_grafico_sensibilidad_integracion[
    bloques_modificacion_AM_integracion
  ],
  " *"
)


# Paleta cromática de los indicadores

colores_sensibilidad_integracion <- c(
  "Distancias integradas" = "#0072B2",
  "Distancias cofenéticas" = "#E69F00"
)


# Posición de las barras y sus etiquetas

posicion_sensibilidad_integracion <-
  position_dodge(width = 0.8)


# Construcción de la figura

grafico_sensibilidad_bloques_integracion <- ggplot(
  
  datos_grafico_sensibilidad_integracion,
  
  aes(
    x = Correlacion,
    y = Bloque,
    fill = Indicador
  )
  
) +
  
  # Representación de las correlaciones
  
  geom_col(
    position = posicion_sensibilidad_integracion,
    width = 0.7,
    orientation = "y"
  ) +
  
  # Etiquetas de los valores de correlación
  
  geom_text(
    aes(
      label = formatC(
        Correlacion,
        digits = 3,
        format = "f",
        decimal.mark = ","
      ),
      group = Indicador
    ),
    
    position = posicion_sensibilidad_integracion,
    
    hjust = -0.15,
    size = 3.5,
    colour = "black",
    show.legend = FALSE
  ) +
  
  # Paleta cromática
  
  scale_fill_manual(
    values = colores_sensibilidad_integracion
  ) +
  
  # Etiquetas de los bloques
  
  scale_y_discrete(
    labels = etiquetas_grafico_sensibilidad_integracion
  ) +
  
  # Escala de correlación
  
  scale_x_continuous(
    breaks = seq(
      0, 1, by = 0.2
    ),
    
    labels = function(x) {
      formatC(
        x,
        digits = 1,
        format = "f",
        decimal.mark = ","
      )
    },
    
    expand = expansion(mult = c(0, 0.10))
  ) +
  
  # Etiquetas y nota aclaratoria
  
  labs(
    x = "Coeficiente de correlación de Pearson (r)",
    y = "Bloque excluido",
    fill = NULL,
    
    caption = paste(
      "* AM1 deja de constituir un grupo unipersonal",
      "al excluir este bloque."
    )
  ) +
  
  # Configuración gráfica
  
  theme_bw(base_size = 12) +
  
  theme(
    panel.grid.major.y = element_blank(),
    
    panel.grid.major.x = element_line(
      colour = "grey90",
      linewidth = 0.3
    ),
    
    panel.grid.minor = element_blank(),
    
    panel.border = element_rect(
      colour = "black",
      linewidth = 0.6
    ),
    
    axis.title = element_text(
      size = 12,
      colour = "black"
    ),
    
    axis.text = element_text(
      size = 10,
      colour = "black"
    ),
    
    legend.position = "top",
    
    legend.text = element_text(
      size = 10
    ),
    
    plot.caption = element_text(
      size = 9,
      hjust = 0,
      colour = "grey30"
    ),
    
    plot.margin = margin(
      10, 15, 10, 10
    )
  ) +
  
  guides(
    fill = guide_legend(
      nrow = 1
    )
  )


# ------------------------------------------------------------
# Validación del objeto gráfico
# ------------------------------------------------------------

stopifnot(
  
  inherits(
    grafico_sensibilidad_bloques_integracion,
    "ggplot"
  ),
  
  nrow(
    grafico_sensibilidad_bloques_integracion$data
  ) == 12,
  
  length(
    bloques_modificacion_AM_integracion
  ) == 1,
  
  identical(
    as.character(bloques_modificacion_AM_integracion),
    "Familias_ITS"
  ),
  
  all(
    datos_grafico_sensibilidad_integracion$Correlacion >= 0
  ),
  
  all(
    datos_grafico_sensibilidad_integracion$Correlacion <= 1
  )
)


# Visualización preliminar

print(grafico_sensibilidad_bloques_integracion)

# ------------------------------------------------------------
# 10.4.3. Exportación de la figura de sensibilidad por bloques
# ------------------------------------------------------------

# Directorio de figuras

dir.create(
  "results/figures",
  recursive = TRUE,
  showWarnings = FALSE
)


# Exportación en PDF vectorial

ggsave(
  filename = "sensibilidad_bloques_integracion_multivariante.pdf",
  
  plot = grafico_sensibilidad_bloques_integracion,
  
  path = "results/figures",
  
  device = "pdf",
  
  width = 10,
  height = 6.5,
  units = "in",
  
  bg = "white"
)


# Exportación en PNG a 600 ppp

ggsave(
  filename = "sensibilidad_bloques_integracion_multivariante.png",
  
  plot = grafico_sensibilidad_bloques_integracion,
  
  path = "results/figures",
  
  device = "png",
  
  width = 10,
  height = 6.5,
  units = "in",
  
  dpi = 600,
  
  bg = "white"
)


# ------------------------------------------------------------
# Validación de los archivos exportados
# ------------------------------------------------------------

archivos_sensibilidad_integracion <- file.path(
  "results/figures",
  c(
    "sensibilidad_bloques_integracion_multivariante.pdf",
    "sensibilidad_bloques_integracion_multivariante.png"
  )
)


validacion_archivos_sensibilidad <- data.frame(
  
  Archivo = basename(
    archivos_sensibilidad_integracion
  ),
  
  Existe = file.exists(
    archivos_sensibilidad_integracion
  ),
  
  Tamano_KB = round(
    file.info(
      archivos_sensibilidad_integracion
    )$size / 1024,
    2
  )
)


# Comprobación de la exportación

stopifnot(
  
  nrow(validacion_archivos_sensibilidad) == 2,
  
  all(validacion_archivos_sensibilidad$Existe),
  
  all(validacion_archivos_sensibilidad$Tamano_KB > 0)
)


# Presentación de los resultados

print(
  validacion_archivos_sensibilidad,
  row.names = FALSE
)

# ------------------------------------------------------------
# 10.5. Mapa de calor de las propiedades edáficas
# ------------------------------------------------------------

# 10.5.1. Preparación y validación de los datos gráficos


# Recuperación de los perfiles edáficos estandarizados

datos_zscore_suelo_integracion <-
  sintesis_zscore_suelo_integracion


# Identificación de las columnas correspondientes a los grupos

columnas_grupos_suelo_integracion <- paste0(
  "Grupo_",
  seq_len(k_integracion)
)


# Transformación de los datos a formato largo

datos_heatmap_suelo_integracion <- do.call(
  
  rbind,
  
  lapply(
    columnas_grupos_suelo_integracion,
    
    function(g) {
      
      data.frame(
        
        Variable =
          datos_zscore_suelo_integracion$Variable,
        
        Grupo = sub("_", " ", g),
        
        Z_score =
          datos_zscore_suelo_integracion[[g]],
        
        row.names = NULL
      )
    }
  )
)

rownames(datos_heatmap_suelo_integracion) <- NULL


# Ordenación de las variables edáficas

datos_heatmap_suelo_integracion$Variable <-
  factor(
    
    datos_heatmap_suelo_integracion$Variable,
    
    levels = rev(variables_suelo_integracion)
  )


# Ordenación de los grupos

datos_heatmap_suelo_integracion$Grupo <-
  factor(
    
    datos_heatmap_suelo_integracion$Grupo,
    
    levels = paste(
      "Grupo",
      seq_len(k_integracion)
    )
  )


# Determinación del límite simétrico de la escala cromática

limite_heatmap_suelo_integracion <- ceiling(
  
  max(
    abs(datos_heatmap_suelo_integracion$Z_score)
  )
)


# ------------------------------------------------------------
# Validación de los datos gráficos
# ------------------------------------------------------------

stopifnot(
  
  nrow(datos_zscore_suelo_integracion) == 17,
  
  nrow(datos_heatmap_suelo_integracion) == 68,
  
  ncol(datos_heatmap_suelo_integracion) == 3,
  
  !anyNA(datos_heatmap_suelo_integracion),
  
  all(
    is.finite(
      datos_heatmap_suelo_integracion$Z_score
    )
  ),
  
  length(
    unique(datos_heatmap_suelo_integracion$Variable)
  ) == 17,
  
  length(
    unique(datos_heatmap_suelo_integracion$Grupo)
  ) == 4,
  
  all(
    table(datos_heatmap_suelo_integracion$Grupo) == 17
  ),
  
  all(
    table(datos_heatmap_suelo_integracion$Variable) == 4
  ),
  
  !anyDuplicated(
    datos_heatmap_suelo_integracion[
      , c("Variable", "Grupo")
    ]
  ),
  
  all(
    abs(datos_heatmap_suelo_integracion$Z_score) <=
      limite_heatmap_suelo_integracion
  )
)


# ------------------------------------------------------------
# Presentación de los resultados de validación
# ------------------------------------------------------------

# Dimensiones de la tabla

print(
  dim(datos_heatmap_suelo_integracion)
)


# Número de variables por grupo

print(
  table(datos_heatmap_suelo_integracion$Grupo)
)


# Rango de los valores estandarizados

print(
  range(datos_heatmap_suelo_integracion$Z_score)
)


# Límite simétrico de la escala cromática

print(
  limite_heatmap_suelo_integracion
)


# Primeros registros de la tabla

print(
  head(datos_heatmap_suelo_integracion),
  row.names = FALSE
)

# ------------------------------------------------------------
# 10.5.2. Construcción del mapa de calor edáfico
# ------------------------------------------------------------

# Número de invernaderos por grupo

numero_invernaderos_heatmap_integracion <- table(
  grupos_integracion
)


# Etiquetas de los grupos

etiquetas_grupos_heatmap_integracion <- setNames(
  
  paste0(
    "Grupo ",
    names(numero_invernaderos_heatmap_integracion),
    "\n(n = ",
    as.integer(numero_invernaderos_heatmap_integracion),
    ")"
  ),
  
  paste(
    "Grupo",
    names(numero_invernaderos_heatmap_integracion)
  )
)


# Construcción del mapa de calor

grafico_heatmap_suelo_integracion <- ggplot(
  
  datos_heatmap_suelo_integracion,
  
  aes(
    x = Grupo,
    y = Variable,
    fill = Z_score
  )
  
) +
  
  # Representación de las celdas
  
  geom_tile(
    colour = "white",
    linewidth = 0.6
  ) +
  
  # Valores numéricos dentro de las celdas
  
  geom_text(
    
    aes(
      
      label = formatC(
        Z_score,
        digits = 2,
        format = "f",
        decimal.mark = ","
      ),
      
      colour = abs(Z_score) >= 1.2
      
    ),
    
    size = 3.5,
    show.legend = FALSE
  ) +
  
  # Color del texto según la intensidad de la celda
  
  scale_colour_manual(
    values = c(
      "FALSE" = "black",
      "TRUE" = "white"
    ),
    guide = "none"
  ) +
  
  # Escala cromática divergente centrada en cero
  
  scale_fill_gradient2(
    
    low = "#2166AC",
    mid = "#F7F7F7",
    high = "#B2182B",
    
    midpoint = 0,
    
    limits = c(
      -limite_heatmap_suelo_integracion,
      limite_heatmap_suelo_integracion
    ),
    
    breaks = seq(-2, 2, by = 1),
    
    name = "Z-score medio"
  ) +
  
  # Etiquetas superiores de los grupos
  
  scale_x_discrete(
    labels = etiquetas_grupos_heatmap_integracion,
    position = "top",
    expand = expansion(mult = 0)
  ) +
  
  scale_y_discrete(
    expand = expansion(mult = 0)
  ) +
  
  # Etiquetas de la figura
  
  labs(
    x = NULL,
    y = "Propiedades edáficas"
  ) +
  
  # Configuración gráfica
  
  theme_bw(base_size = 12) +
  
  theme(
    
    panel.grid = element_blank(),
    
    panel.border = element_rect(
      colour = "grey40",
      linewidth = 0.5
    ),
    
    axis.ticks = element_blank(),
    
    axis.text.x = element_text(
      size = 11,
      colour = "black",
      lineheight = 1.1
    ),
    
    axis.text.y = element_text(
      size = 10,
      colour = "black"
    ),
    
    axis.title.y = element_text(
      size = 12,
      margin = margin(r = 12)
    ),
    
    legend.position = "right",
    
    legend.title = element_text(
      size = 10
    ),
    
    legend.text = element_text(
      size = 9
    ),
    
    plot.margin = margin(
      15, 15, 15, 15
    )
  ) +
  
  # Configuración de la leyenda cromática
  
  guides(
    
    fill = guide_colourbar(
      barheight = grid::unit(65, "mm"),
      barwidth = grid::unit(5, "mm"),
      title.position = "top"
    )
  )


# ------------------------------------------------------------
# Validación del objeto gráfico
# ------------------------------------------------------------

stopifnot(
  
  inherits(
    grafico_heatmap_suelo_integracion,
    "ggplot"
  ),
  
  nrow(
    grafico_heatmap_suelo_integracion$data
  ) == 68,
  
  length(
    etiquetas_grupos_heatmap_integracion
  ) == 4,
  
  sum(
    numero_invernaderos_heatmap_integracion
  ) == 26,
  
  identical(
    as.integer(numero_invernaderos_heatmap_integracion),
    c(18L, 1L, 5L, 2L)
  )
)


# Visualización preliminar

print(grafico_heatmap_suelo_integracion)

# ------------------------------------------------------------
# 10.5.3. Exportación del mapa de calor edáfico
# ------------------------------------------------------------

# Directorio de figuras

dir.create(
  "results/figures",
  recursive = TRUE,
  showWarnings = FALSE
)


# Exportación en PDF vectorial

ggsave(
  filename = "heatmap_suelo_integracion_multivariante.pdf",
  
  plot = grafico_heatmap_suelo_integracion,
  
  path = "results/figures",
  
  device = "pdf",
  
  width = 7,
  height = 9,
  units = "in",
  
  bg = "white"
)


# Exportación en PNG a 600 ppp

ggsave(
  filename = "heatmap_suelo_integracion_multivariante.png",
  
  plot = grafico_heatmap_suelo_integracion,
  
  path = "results/figures",
  
  device = "png",
  
  width = 7,
  height = 9,
  units = "in",
  
  dpi = 600,
  
  bg = "white"
)


# ------------------------------------------------------------
# Validación de los archivos exportados
# ------------------------------------------------------------

archivos_heatmap_suelo_integracion <- file.path(
  "results/figures",
  c(
    "heatmap_suelo_integracion_multivariante.pdf",
    "heatmap_suelo_integracion_multivariante.png"
  )
)


validacion_archivos_heatmap_suelo <- data.frame(
  
  Archivo = basename(
    archivos_heatmap_suelo_integracion
  ),
  
  Existe = file.exists(
    archivos_heatmap_suelo_integracion
  ),
  
  Tamano_KB = round(
    file.info(
      archivos_heatmap_suelo_integracion
    )$size / 1024,
    2
  )
)


# Comprobación de la exportación

stopifnot(
  
  nrow(validacion_archivos_heatmap_suelo) == 2,
  
  all(validacion_archivos_heatmap_suelo$Existe),
  
  all(validacion_archivos_heatmap_suelo$Tamano_KB > 0)
)


# Presentación de los resultados

print(
  validacion_archivos_heatmap_suelo,
  row.names = FALSE
)

# ------------------------------------------------------------
# 10.6. Representación gráfica del perfil de manejo agrícola
# ------------------------------------------------------------

# 10.6.1. Preparación y validación de los datos gráficos


# Recuperación de los resultados del apartado 9.2

datos_grafico_manejo_integracion <-
  frecuencias_manejo_integracion


# Ordenación de las variables de manejo

datos_grafico_manejo_integracion$Variable <- factor(
  
  datos_grafico_manejo_integracion$Variable,
  
  levels = variables_manejo_integracion
)


# Ordenación de los grupos

datos_grafico_manejo_integracion$Grupo <- factor(
  
  as.character(
    datos_grafico_manejo_integracion$Grupo
  ),
  
  levels = as.character(
    seq_len(k_integracion)
  ),
  
  labels = paste(
    "Grupo",
    seq_len(k_integracion)
  )
)


# Comprobación de los porcentajes acumulados

validacion_grafico_manejo_integracion <- aggregate(
  
  Porcentaje ~ Variable + Grupo,
  
  data = datos_grafico_manejo_integracion,
  
  FUN = sum
)


# Número de categorías por variable

categorias_grafico_manejo_integracion <- aggregate(
  
  Categoria ~ Variable,
  
  data = datos_grafico_manejo_integracion,
  
  FUN = function(x) {
    length(unique(x))
  }
)

names(categorias_grafico_manejo_integracion)[2] <-
  "Numero_categorias"


# ------------------------------------------------------------
# Validación de los datos gráficos
# ------------------------------------------------------------

stopifnot(
  
  nrow(datos_grafico_manejo_integracion) == 96,
  
  ncol(datos_grafico_manejo_integracion) == 5,
  
  !anyNA(datos_grafico_manejo_integracion),
  
  length(
    unique(datos_grafico_manejo_integracion$Variable)
  ) == 7,
  
  length(
    unique(datos_grafico_manejo_integracion$Grupo)
  ) == 4,
  
  all(
    datos_grafico_manejo_integracion$Porcentaje >= 0
  ),
  
  all(
    datos_grafico_manejo_integracion$Porcentaje <= 100
  ),
  
  nrow(validacion_grafico_manejo_integracion) == 28,
  
  all(
    abs(
      validacion_grafico_manejo_integracion$Porcentaje -
        100
    ) < 1e-8
  ),
  
  sum(
    categorias_grafico_manejo_integracion$Numero_categorias
  ) == 24,
  
  !anyDuplicated(
    datos_grafico_manejo_integracion[
      , c("Variable", "Grupo", "Categoria")
    ]
  )
)


# ------------------------------------------------------------
# Presentación de los resultados de validación
# ------------------------------------------------------------

# Dimensiones de la tabla

print(
  dim(datos_grafico_manejo_integracion)
)


# Número de categorías por variable

print(
  categorias_grafico_manejo_integracion,
  row.names = FALSE
)


# Validación de los porcentajes

print(
  validacion_grafico_manejo_integracion,
  row.names = FALSE
)


# Primeros registros

print(
  head(datos_grafico_manejo_integracion),
  row.names = FALSE
)

# ------------------------------------------------------------
# 10.6.2. Construcción de la figura del perfil de manejo
# ------------------------------------------------------------

# Comprobación de la dependencia gráfica

if (!requireNamespace("patchwork", quietly = TRUE)) {
  stop("Es necesario instalar el paquete patchwork.")
}


# ------------------------------------------------------------
# Etiquetas de las variables de manejo
# ------------------------------------------------------------

etiquetas_variables_manejo_integracion <- c(
  
  Solarization_time = "Solarización",
  
  Crop_residues = "Restos de cultivo",
  
  Crop = "Cultivo",
  
  Sand_mulching = "Enarenado",
  
  Manure_or_compost = "Estiércol o compost",
  
  Where_Organic_fertilizers =
    "Localización del fertilizante orgánico",
  
  How_organic_fertilizers =
    "Método de aplicación del fertilizante orgánico"
)


# ------------------------------------------------------------
# Etiquetas de las categorías
# ------------------------------------------------------------

etiquetas_categorias_manejo_integracion <- c(
  
  No_sol = "Sin solarización",
  Previous = "Anterior",
  Recent = "Reciente",
  
  No = "No",
  Yes = "Sí",
  
  Cherry = "Tomate cherry",
  Eggplant = "Berenjena",
  No_crop = "Sin cultivo",
  Pepper = "Pimiento",
  Tomato = "Tomate",
  Zucchini = "Calabacín",
  Zucchiolo = "Zucchiolo",
  
  Sand = "Arena",
  Soil = "Suelo",
  
  Covered_furrow = "Surco cubierto",
  Open_furrow = "Surco abierto",
  Sand_Mixed = "Mezclado con arena",
  Soil_Mixed = "Mezclado con suelo"
)


# ------------------------------------------------------------
# Paleta cromática de las categorías
# ------------------------------------------------------------

colores_categorias_manejo_integracion <- c(
  
  No_sol = "#999999",
  Previous = "#0072B2",
  Recent = "#E69F00",
  
  No = "#999999",
  Yes = "#009E73",
  
  Cherry = "#CC79A7",
  Eggplant = "#6A3D9A",
  No_crop = "#999999",
  Pepper = "#009E73",
  Tomato = "#D55E00",
  Zucchini = "#56B4E9",
  Zucchiolo = "#E69F00",
  
  Sand = "#E69F00",
  Soil = "#0072B2",
  
  Covered_furrow = "#56B4E9",
  Open_furrow = "#0072B2",
  Sand_Mixed = "#E69F00",
  Soil_Mixed = "#009E73"
)


# ------------------------------------------------------------
# Etiquetas de los grupos
# ------------------------------------------------------------

numero_invernaderos_manejo_integracion <- table(
  grupos_integracion
)

etiquetas_grupos_manejo_integracion <- setNames(
  
  paste0(
    "G",
    names(numero_invernaderos_manejo_integracion),
    " (n = ",
    as.integer(numero_invernaderos_manejo_integracion),
    ")"
  ),
  
  paste(
    "Grupo",
    names(numero_invernaderos_manejo_integracion)
  )
)


# ------------------------------------------------------------
# Validación de las etiquetas y colores
# ------------------------------------------------------------

stopifnot(
  
  all(
    variables_manejo_integracion %in%
      names(etiquetas_variables_manejo_integracion)
  ),
  
  all(
    datos_grafico_manejo_integracion$Categoria %in%
      names(etiquetas_categorias_manejo_integracion)
  ),
  
  all(
    datos_grafico_manejo_integracion$Categoria %in%
      names(colores_categorias_manejo_integracion)
  )
)


# ------------------------------------------------------------
# Función para construir cada panel
# ------------------------------------------------------------

crear_panel_manejo_integracion <- function(variable) {
  
  datos <- datos_grafico_manejo_integracion[
    datos_grafico_manejo_integracion$Variable == variable,
    ,
    drop = FALSE
  ]
  
  datos$Categoria <- factor(
    datos$Categoria,
    levels = unique(as.character(datos$Categoria))
  )
  
  categorias <- levels(datos$Categoria)
  
  ggplot(
    
    datos,
    
    aes(
      x = Porcentaje,
      y = Grupo,
      fill = Categoria
    )
    
  ) +
    
    geom_col(
      width = 0.72,
      colour = "white",
      linewidth = 0.3,
      orientation = "y"
    ) +
    
    scale_fill_manual(
      values = colores_categorias_manejo_integracion[
        categorias
      ],
      breaks = categorias,
      labels = etiquetas_categorias_manejo_integracion[
        categorias
      ],
      drop = FALSE
    ) +
    
    scale_y_discrete(
      limits = rev(
        levels(datos_grafico_manejo_integracion$Grupo)
      ),
      labels = etiquetas_grupos_manejo_integracion
    ) +
    
    scale_x_continuous(
      breaks = seq(0, 100, by = 25),
      labels = function(x) paste0(x, "%"),
      expand = expansion(mult = c(0, 0.01))
    ) +
    
    labs(title = etiquetas_variables_manejo_integracion[[variable]],
      x = NULL,
      y = NULL,
      fill = NULL
    ) +
    
    theme_bw(base_size = 11) +
    
    theme(
      
      panel.grid.major.y = element_blank(),
      
      panel.grid.major.x = element_line(
        colour = "grey90",
        linewidth = 0.3
      ),
      
      panel.grid.minor = element_blank(),
      
      panel.border = element_rect(
        colour = "grey40",
        linewidth = 0.5
      ),
      
      plot.title = element_text(
        size = 11,
        face = "bold",
        hjust = 0
      ),
      
      axis.text = element_text(
        size = 9,
        colour = "black"
      ),
      
      axis.ticks.y = element_blank(),
      
      legend.position = "bottom",
      
      legend.text = element_text(
        size = 8
      ),
      
      legend.key.size = grid::unit(3.5, "mm"),
      
      legend.margin = margin(0, 0, 0, 0),
      
      plot.margin = margin(8, 8, 8, 8)
    ) +
    
    guides(
      fill = guide_legend(
        nrow = ceiling(length(categorias) / 3),
        byrow = TRUE
      )
    )
}


# ------------------------------------------------------------
# Construcción de los siete paneles
# ------------------------------------------------------------

paneles_manejo_integracion <- setNames(
  
  lapply(
    variables_manejo_integracion,
    crear_panel_manejo_integracion
  ),
  
  variables_manejo_integracion
)


# ------------------------------------------------------------
# Combinación de los paneles
# ------------------------------------------------------------

grafico_manejo_integracion <- patchwork::wrap_plots(
  
  paneles_manejo_integracion,
  
  ncol = 2,
  
  guides = "keep"
  
) +
  
  patchwork::plot_annotation(
    tag_levels = "A"
  )


# ------------------------------------------------------------
# Validación del objeto gráfico
# ------------------------------------------------------------

stopifnot(
  
  length(paneles_manejo_integracion) == 7,
  
  all(
    vapply(
      paneles_manejo_integracion,
      function(x) inherits(x, "ggplot"),
      logical(1)
    )
  ),
  
  sum(
    vapply(
      paneles_manejo_integracion,
      function(x) nrow(x$data),
      integer(1)
    )
  ) == 96,
  
  inherits(
    grafico_manejo_integracion,
    "patchwork"
  )
)


# Visualización preliminar

print(grafico_manejo_integracion)

# ------------------------------------------------------------
# 10.6.3. Exportación de la figura de manejo agrícola
# ------------------------------------------------------------

# Definición de las rutas de salida

archivos_grafico_manejo_integracion <- c(
  
  PDF = file.path(
    "results",
    "figures",
    "manejo_agricola_integracion_multivariante.pdf"
  ),
  
  PNG = file.path(
    "results",
    "figures",
    "manejo_agricola_integracion_multivariante.png"
  )
)


# ------------------------------------------------------------
# Exportación en formato PDF
# ------------------------------------------------------------

ggsave(
  
  filename = archivos_grafico_manejo_integracion["PDF"],
  
  plot = grafico_manejo_integracion,
  
  device = "pdf",
  
  width = 14,
  
  height = 10,
  
  units = "in",
  
  bg = "white"
)


# ------------------------------------------------------------
# Exportación en formato PNG
# ------------------------------------------------------------

ggsave(
  
  filename = archivos_grafico_manejo_integracion["PNG"],
  
  plot = grafico_manejo_integracion,
  
  device = "png",
  
  width = 14,
  
  height = 10,
  
  units = "in",
  
  dpi = 600,
  
  bg = "white"
)


# ------------------------------------------------------------
# Validación de los archivos exportados
# ------------------------------------------------------------

validacion_archivos_manejo_integracion <- data.frame(
  
  Archivo = basename(
    archivos_grafico_manejo_integracion
  ),
  
  Existe = file.exists(
    archivos_grafico_manejo_integracion
  ),
  
  Tamano_KB = round(
    file.info(
      archivos_grafico_manejo_integracion
    )$size / 1024,
    2
  ),
  
  row.names = NULL
)


stopifnot(
  
  nrow(validacion_archivos_manejo_integracion) == 2,
  
  all(validacion_archivos_manejo_integracion$Existe),
  
  all(validacion_archivos_manejo_integracion$Tamano_KB > 0)
)


# Presentación de la validación

print(
  validacion_archivos_manejo_integracion,
  row.names = FALSE
)

# ------------------------------------------------------------
# 10.7. Representación gráfica de los perfiles microbiológicos
#       y funcionales
# ------------------------------------------------------------

# ------------------------------------------------------------
# 10.7.1. Preparación de los datos de composición
# ------------------------------------------------------------

bloques_composicion_integracion <- c(
  "Familias_16S",
  "Familias_ITS",
  "MetaCyc",
  "Gremios"
)


# Número de categorías principales por bloque

n_categorias_grafico_integracion <- 10


# ------------------------------------------------------------
# Función para preparar los perfiles de composición
# ------------------------------------------------------------

preparar_composicion_integracion <- function(
    matriz,
    grupos,
    bloque,
    n = 10
) {
  
  matriz <- as.matrix(matriz)
  
  # Validación de los datos originales
  
  stopifnot(
    identical(rownames(matriz), names(grupos)),
    is.numeric(matriz),
    all(is.finite(matriz)),
    all(matriz >= 0),
    all(abs(rowSums(matriz) - 1) < 1e-6),
    !"Otros" %in% colnames(matriz)
  )
  
  
  # Abundancia relativa media global
  
  abundancia_global <- colMeans(matriz)
  
  
  # Selección de las categorías principales
  
  orden <- order(
    -abundancia_global,
    names(abundancia_global)
  )
  
  categorias_principales <- head(
    names(abundancia_global)[orden],
    n
  )
  
  categorias_restantes <- setdiff(
    colnames(matriz),
    categorias_principales
  )
  
  
  # Agrupación de las categorías restantes
  
  matriz_reducida <- cbind(
    
    matriz[
      ,
      categorias_principales,
      drop = FALSE
    ],
    
    Otros = rowSums(
      matriz[
        ,
        categorias_restantes,
        drop = FALSE
      ]
    )
  )
  
  
  # Validación de la composición reducida
  
  stopifnot(
    all(abs(rowSums(matriz_reducida) - 1) < 1e-6),
    all(matriz_reducida >= 0)
  )
  
  
  # Cálculo de la abundancia media por grupo
  
  resultado <- do.call(
    
    rbind,
    
    lapply(
      sort(unique(grupos)),
      
      function(g) {
        
        ids_g <- names(grupos)[grupos == g]
        
        x <- matriz_reducida[
          ids_g,
          ,
          drop = FALSE
        ]
        
        data.frame(
          
          Bloque = bloque,
          
          Grupo = paste("Grupo", g),
          
          Categoria = colnames(x),
          
          Invernaderos = nrow(x),
          
          Abundancia_media = colMeans(x) * 100,
          
          row.names = NULL
        )
      }
    )
  )
  
  rownames(resultado) <- NULL
  
  return(resultado)
}


# ------------------------------------------------------------
# Aplicación a los cuatro bloques
# ------------------------------------------------------------

datos_composicion_microbiologica_integracion <- do.call(
  
  rbind,
  
  lapply(
    
    bloques_composicion_integracion,
    
    function(b) {
      
      preparar_composicion_integracion(
        
        matriz = bloques_integracion[[b]],
        
        grupos = grupos_integracion[ids_integracion],
        
        bloque = b,
        
        n = n_categorias_grafico_integracion
      )
    }
  )
)

rownames(
  datos_composicion_microbiologica_integracion
) <- NULL


# ------------------------------------------------------------
# Validación de las abundancias relativas
# ------------------------------------------------------------

validacion_composicion_microbiologica_integracion <-
  aggregate(
    
    Abundancia_media ~ Bloque + Grupo,
    
    data = datos_composicion_microbiologica_integracion,
    
    FUN = sum
  )


stopifnot(
  
  nrow(
    datos_composicion_microbiologica_integracion
  ) == 176,
  
  nrow(
    validacion_composicion_microbiologica_integracion
  ) == 16,
  
  !anyNA(
    datos_composicion_microbiologica_integracion
  ),
  
  all(
    abs(
      validacion_composicion_microbiologica_integracion$
        Abundancia_media - 100
    ) < 1e-6
  ),
  
  !anyDuplicated(
    datos_composicion_microbiologica_integracion[
      ,
      c("Bloque", "Grupo", "Categoria")
    ]
  )
)


# ------------------------------------------------------------
# Presentación de las comprobaciones
# ------------------------------------------------------------

# Dimensiones de la tabla

print(
  dim(datos_composicion_microbiologica_integracion)
)


# Número de categorías representadas por bloque y grupo

print(
  with(
    datos_composicion_microbiologica_integracion,
    table(Bloque, Grupo)
  )
)


# Validación de los porcentajes

print(
  validacion_composicion_microbiologica_integracion,
  row.names = FALSE
)


# Abundancia relativa de la categoría "Otros"

print(
  
  subset(
    datos_composicion_microbiologica_integracion,
    Categoria == "Otros"
  ),
  
  row.names = FALSE
)

# ------------------------------------------------------------
# 10.7.2. Preparación del mapa de calor de familias 16S
# ------------------------------------------------------------

# Selección de la unión de las familias dominantes
# de los cuatro grupos

familias_heatmap_16S_integracion <- unique(
  familias_dominantes_16S_integracion$Familia
)


# Número de categorías seleccionadas

n_familias_heatmap_16S_integracion <- length(
  familias_heatmap_16S_integracion
)


# ------------------------------------------------------------
# Recuperación de las abundancias relativas medias
# ------------------------------------------------------------

datos_heatmap_16S_integracion <- subset(
  
  resumen_familias_16S_integracion,
  
  Familia %in% familias_heatmap_16S_integracion,
  
  select = c(
    Grupo,
    Familia,
    Invernaderos,
    Abundancia_media,
    Prevalencia,
    Abundancia_global,
    Diferencia_pp
  )
)


# ------------------------------------------------------------
# Ordenación de las familias según su abundancia global
# ------------------------------------------------------------

abundancias_orden_heatmap_16S_integracion <- colMeans(
  
  matriz_16S_integracion[
    ,
    familias_heatmap_16S_integracion,
    drop = FALSE
  ]
  
) * 100


orden_familias_heatmap_16S_integracion <- names(
  
  sort(
    abundancias_orden_heatmap_16S_integracion,
    decreasing = TRUE
  )
)


# Ordenación de los factores

datos_heatmap_16S_integracion$Familia <- factor(
  
  datos_heatmap_16S_integracion$Familia,
  
  levels = rev(
    orden_familias_heatmap_16S_integracion
  )
)


datos_heatmap_16S_integracion$Grupo <- factor(
  
  paste(
    "Grupo",
    datos_heatmap_16S_integracion$Grupo
  ),
  
  levels = paste("Grupo", 1:4)
)


# ------------------------------------------------------------
# Validación de los datos
# ------------------------------------------------------------

stopifnot(
  
  n_familias_heatmap_16S_integracion >= 10,
  
  n_familias_heatmap_16S_integracion <= 40,
  
  nrow(datos_heatmap_16S_integracion) ==
    4 * n_familias_heatmap_16S_integracion,
  
  !anyNA(datos_heatmap_16S_integracion),
  
  all(
    datos_heatmap_16S_integracion$Abundancia_media >= 0
  ),
  
  all(
    datos_heatmap_16S_integracion$Abundancia_media <= 100
  ),
  
  all(
    table(datos_heatmap_16S_integracion$Grupo) ==
      n_familias_heatmap_16S_integracion
  ),
  
  !anyDuplicated(
    datos_heatmap_16S_integracion[
      ,
      c("Grupo", "Familia")
    ]
  )
)


# ------------------------------------------------------------
# Cobertura de las categorías seleccionadas por grupo
# ------------------------------------------------------------

cobertura_heatmap_16S_integracion <- aggregate(
  
  Abundancia_media ~ Grupo,
  
  data = datos_heatmap_16S_integracion,
  
  FUN = sum
)


names(cobertura_heatmap_16S_integracion)[2] <-
  "Abundancia_representada"


cobertura_heatmap_16S_integracion$Abundancia_no_representada <-
  100 -
  cobertura_heatmap_16S_integracion$Abundancia_representada


stopifnot(
  
  all(
    cobertura_heatmap_16S_integracion$
      Abundancia_representada <= 100 + 1e-6
  )
)


# ------------------------------------------------------------
# Presentación de las comprobaciones
# ------------------------------------------------------------

# Número de categorías seleccionadas

print(n_familias_heatmap_16S_integracion)


# Dimensiones de la tabla

print(dim(datos_heatmap_16S_integracion))


# Categorías seleccionadas y ordenadas

print(orden_familias_heatmap_16S_integracion)


# Cobertura de las categorías seleccionadas

print(
  cobertura_heatmap_16S_integracion,
  row.names = FALSE
)


# Rango de abundancias relativas

print(
  range(
    datos_heatmap_16S_integracion$Abundancia_media
  )
)

# ------------------------------------------------------------
# 10.7.3. Construcción del mapa de calor de familias 16S
# ------------------------------------------------------------

# Etiquetas de los grupos y número de invernaderos

numero_invernaderos_heatmap_16S_integracion <- table(
  grupos_integracion
)

etiquetas_grupos_heatmap_16S_integracion <- setNames(
  
  paste0(
    "Grupo ",
    names(numero_invernaderos_heatmap_16S_integracion),
    "\n(n = ",
    as.integer(
      numero_invernaderos_heatmap_16S_integracion
    ),
    ")"
  ),
  
  paste(
    "Grupo",
    names(numero_invernaderos_heatmap_16S_integracion)
  )
)


# ------------------------------------------------------------
# Preparación de las etiquetas numéricas
# ------------------------------------------------------------

datos_heatmap_16S_integracion$Etiqueta <- formatC(
  
  datos_heatmap_16S_integracion$Abundancia_media,
  
  format = "f",
  
  digits = 2,
  
  decimal.mark = ","
)


# ------------------------------------------------------------
# Límite superior de la escala cromática
# ------------------------------------------------------------

limite_heatmap_16S_integracion <- ceiling(
  
  max(
    datos_heatmap_16S_integracion$Abundancia_media
  ) / 5
  
) * 5


# ------------------------------------------------------------
# Color de las etiquetas numéricas
# ------------------------------------------------------------

datos_heatmap_16S_integracion$Color_texto <- ifelse(
  
  sqrt(
    datos_heatmap_16S_integracion$Abundancia_media /
      limite_heatmap_16S_integracion
  ) >= 0.60,
  
  "white",
  
  "black"
)


# ------------------------------------------------------------
# Construcción del mapa de calor
# ------------------------------------------------------------

grafico_heatmap_16S_integracion <- ggplot(
  
  datos_heatmap_16S_integracion,
  
  aes(
    x = Grupo,
    y = Familia,
    fill = Abundancia_media
  )
  
) +
  
  geom_tile(
    colour = "white",
    linewidth = 0.5
  ) +
  
  geom_text(
    
    aes(
      label = Etiqueta,
      colour = Color_texto
    ),
    
    size = 3.2
  ) +
  
  scale_colour_identity() +
  
  scale_fill_gradient(
    
    low = "#F7FBFF",
    
    high = "#08306B",
    
    trans = "sqrt",
    
    limits = c(
      0,
      limite_heatmap_16S_integracion
    ),
    
    breaks = c(0, 1, 5, 10, 20, 30),
    
    name = "Abundancia\nrelativa media (%)"
  ) +
  
  scale_x_discrete(
    
    position = "top",
    
    labels = etiquetas_grupos_heatmap_16S_integracion,
    
    expand = expansion(mult = 0)
  ) +
  
  scale_y_discrete(
    
    expand = expansion(mult = 0)
  ) +
  
  labs(
    
    x = NULL,
    
    y = "Categorías taxonómicas (16S)"
  ) +
  
  theme_bw(base_size = 12) +
  
  theme(
    
    panel.grid = element_blank(),
    
    panel.border = element_rect(
      colour = "grey50",
      linewidth = 0.5
    ),
    
    axis.ticks = element_blank(),
    
    axis.text.x = element_text(
      size = 11,
      colour = "black",
      lineheight = 1.1
    ),
    
    axis.text.y = element_text(
      size = 10,
      colour = "black"
    ),
    
    axis.title.y = element_text(
      size = 12,
      margin = margin(r = 10)
    ),
    
    legend.title = element_text(
      size = 10
    ),
    
    legend.text = element_text(
      size = 9
    ),
    
    legend.key.height = grid::unit(
      12,
      "mm"
    ),
    
    legend.key.width = grid::unit(
      5,
      "mm"
    ),
    
    plot.margin = margin(
      12, 12, 12, 12
    )
  )


# ------------------------------------------------------------
# Validación del objeto gráfico
# ------------------------------------------------------------

stopifnot(
  
  inherits(
    grafico_heatmap_16S_integracion,
    "ggplot"
  ),
  
  nrow(
    grafico_heatmap_16S_integracion$data
  ) == 96,
  
  length(
    levels(datos_heatmap_16S_integracion$Familia)
  ) == 24,
  
  length(
    levels(datos_heatmap_16S_integracion$Grupo)
  ) == 4,
  
  limite_heatmap_16S_integracion >= max(
    datos_heatmap_16S_integracion$Abundancia_media
  ),
  
  !anyNA(
    datos_heatmap_16S_integracion$Etiqueta
  )
)


# ------------------------------------------------------------
# Visualización preliminar
# ------------------------------------------------------------

print(grafico_heatmap_16S_integracion)

# ------------------------------------------------------------
# 10.7.4. Exportación del mapa de calor de familias 16S
# ------------------------------------------------------------

# Definición de las rutas de salida

archivos_heatmap_16S_integracion <- c(
  
  PDF = file.path(
    "results",
    "figures",
    "heatmap_16S_integracion_multivariante.pdf"
  ),
  
  PNG = file.path(
    "results",
    "figures",
    "heatmap_16S_integracion_multivariante.png"
  )
)


# ------------------------------------------------------------
# Exportación en formato PDF
# ------------------------------------------------------------

ggsave(
  
  filename = archivos_heatmap_16S_integracion["PDF"],
  
  plot = grafico_heatmap_16S_integracion,
  
  device = "pdf",
  
  width = 11,
  
  height = 10,
  
  units = "in",
  
  bg = "white"
)


# ------------------------------------------------------------
# Exportación en formato PNG
# ------------------------------------------------------------

ggsave(
  
  filename = archivos_heatmap_16S_integracion["PNG"],
  
  plot = grafico_heatmap_16S_integracion,
  
  device = "png",
  
  width = 11,
  
  height = 10,
  
  units = "in",
  
  dpi = 600,
  
  bg = "white"
)


# ------------------------------------------------------------
# Validación de los archivos exportados
# ------------------------------------------------------------

validacion_archivos_heatmap_16S_integracion <- data.frame(
  
  Archivo = basename(
    archivos_heatmap_16S_integracion
  ),
  
  Existe = file.exists(
    archivos_heatmap_16S_integracion
  ),
  
  Tamano_KB = round(
    file.info(
      archivos_heatmap_16S_integracion
    )$size / 1024,
    2
  ),
  
  row.names = NULL
)


stopifnot(
  
  nrow(
    validacion_archivos_heatmap_16S_integracion
  ) == 2,
  
  all(
    validacion_archivos_heatmap_16S_integracion$Existe
  ),
  
  all(
    validacion_archivos_heatmap_16S_integracion$Tamano_KB > 0
  )
)


# Presentación de la validación

print(
  validacion_archivos_heatmap_16S_integracion,
  row.names = FALSE
)

# ------------------------------------------------------------
# 10.7.5. Preparación de la representación taxonómica ITS
# ------------------------------------------------------------

# Recuperación de los datos preparados en el apartado 10.7.1

datos_grafico_ITS_integracion <- subset(
  
  datos_composicion_microbiologica_integracion,
  
  Bloque == "Familias_ITS"
)

rownames(datos_grafico_ITS_integracion) <- NULL


# ------------------------------------------------------------
# Identificación de las categorías representadas
# ------------------------------------------------------------

categorias_grafico_ITS_integracion <- setdiff(
  
  unique(datos_grafico_ITS_integracion$Categoria),
  
  "Otros"
)


# ------------------------------------------------------------
# Ordenación según la abundancia relativa global
# ------------------------------------------------------------

abundancias_orden_ITS_integracion <- colMeans(
  
  matriz_ITS_integracion[
    ,
    categorias_grafico_ITS_integracion,
    drop = FALSE
  ]
  
) * 100


orden_categorias_ITS_integracion <- c(
  
  names(
    sort(
      abundancias_orden_ITS_integracion,
      decreasing = TRUE
    )
  ),
  
  "Otros"
)


# ------------------------------------------------------------
# Ordenación de los factores
# ------------------------------------------------------------

datos_grafico_ITS_integracion$Categoria <- factor(
  
  datos_grafico_ITS_integracion$Categoria,
  
  levels = orden_categorias_ITS_integracion
)


datos_grafico_ITS_integracion$Grupo <- factor(
  
  datos_grafico_ITS_integracion$Grupo,
  
  levels = paste("Grupo", 1:4)
)


# ------------------------------------------------------------
# Etiquetas de los grupos
# ------------------------------------------------------------

numero_invernaderos_grafico_ITS_integracion <- table(
  grupos_integracion
)


etiquetas_grupos_grafico_ITS_integracion <- setNames(
  
  paste0(
    "Grupo ",
    names(numero_invernaderos_grafico_ITS_integracion),
    "\n(n = ",
    as.integer(
      numero_invernaderos_grafico_ITS_integracion
    ),
    ")"
  ),
  
  paste(
    "Grupo",
    names(numero_invernaderos_grafico_ITS_integracion)
  )
)


# ------------------------------------------------------------
# Validación de los porcentajes
# ------------------------------------------------------------

validacion_grafico_ITS_integracion <- aggregate(
  
  Abundancia_media ~ Grupo,
  
  data = datos_grafico_ITS_integracion,
  
  FUN = sum
)


# ------------------------------------------------------------
# Validación de los datos preparados
# ------------------------------------------------------------

stopifnot(
  
  nrow(datos_grafico_ITS_integracion) == 44,
  
  ncol(datos_grafico_ITS_integracion) == 5,
  
  length(categorias_grafico_ITS_integracion) == 10,
  
  length(orden_categorias_ITS_integracion) == 11,
  
  !anyNA(datos_grafico_ITS_integracion),
  
  all(
    datos_grafico_ITS_integracion$Abundancia_media >= 0
  ),
  
  all(
    datos_grafico_ITS_integracion$Abundancia_media <= 100
  ),
  
  all(
    table(datos_grafico_ITS_integracion$Grupo) == 11
  ),
  
  nrow(validacion_grafico_ITS_integracion) == 4,
  
  all(
    abs(
      validacion_grafico_ITS_integracion$
        Abundancia_media - 100
    ) < 1e-6
  ),
  
  !anyDuplicated(
    datos_grafico_ITS_integracion[
      ,
      c("Grupo", "Categoria")
    ]
  )
)


# ------------------------------------------------------------
# Presentación de las comprobaciones
# ------------------------------------------------------------

# Dimensiones de la tabla

print(
  dim(datos_grafico_ITS_integracion)
)


# Categorías seleccionadas y ordenadas

print(
  orden_categorias_ITS_integracion
)


# Abundancia global de las categorías principales

print(
  sort(
    abundancias_orden_ITS_integracion,
    decreasing = TRUE
  )
)


# Validación de los porcentajes por grupo

print(
  validacion_grafico_ITS_integracion,
  row.names = FALSE
)


# Tabla de abundancias relativas por categoría y grupo

print(
  
  with(
    
    datos_grafico_ITS_integracion,
    
    tapply(
      Abundancia_media,
      list(Categoria, Grupo),
      sum
    )
  )
)

# ------------------------------------------------------------
# 10.7.6. Construcción de la representación taxonómica ITS
# ------------------------------------------------------------


# ------------------------------------------------------------
# Definición de la paleta cromática
# ------------------------------------------------------------

colores_ITS_integracion <- c(
  
  "Orbiliaceae"          = "#0072B2",
  "NC_Filo: Ascomycota"  = "#737373",
  "Malasseziaceae"       = "#E69F00",
  "Cladosporiaceae"      = "#009E73",
  "Filobasidiaceae"      = "#CC79A7",
  "Psathyrellaceae"      = "#56B4E9",
  "NC_Reino: Fungi"      = "#A6A6A6",
  "Sporidiobolaceae"     = "#D55E00",
  "Ceratobasidiaceae"    = "#882255",
  "Wallemiaceae"         = "#332288",
  "Otros"               = "#E6E6E6"
)


# ------------------------------------------------------------
# Validación de la correspondencia entre categorías y colores
# ------------------------------------------------------------

stopifnot(
  
  length(colores_ITS_integracion) == 11,
  
  setequal(
    names(colores_ITS_integracion),
    orden_categorias_ITS_integracion
  ),
  
  !anyDuplicated(
    unname(colores_ITS_integracion)
  )
)


# ------------------------------------------------------------
# Construcción de la figura
# ------------------------------------------------------------

grafico_ITS_integracion <- ggplot(
  
  datos_grafico_ITS_integracion,
  
  aes(
    x = Grupo,
    y = Abundancia_media,
    fill = Categoria
  )
  
) +
  
  geom_col(
    
    width = 0.72,
    
    colour = "white",
    
    linewidth = 0.2,
    
    position = position_stack(reverse = TRUE)
    
  ) +
  
  coord_flip() +
  
  scale_x_discrete(
    
    limits = rev(paste("Grupo", 1:4)),
    
    labels = etiquetas_grupos_grafico_ITS_integracion
    
  ) +
  
  scale_y_continuous(
    
    breaks = seq(0, 100, by = 25),
    
    labels = function(x) paste0(x, "%"),
    
    expand = expansion(mult = c(0, 0))
    
  ) +
  
  scale_fill_manual(
    
    values = colores_ITS_integracion,
    
    breaks = orden_categorias_ITS_integracion,
    
    drop = FALSE
    
  ) +
  
  labs(
    
    x = NULL,
    
    y = "Abundancia relativa media (%)",
    
    fill = NULL,
    
    caption = paste(
      "Diez categorías taxonómicas globalmente",
      "más abundantes.",
      "Las restantes se agrupan en «Otros»."
    )
    
  ) +
  
  guides(
    
    fill = guide_legend(
      
      nrow = 3,
      
      byrow = TRUE
      
    )
    
  ) +
  
  theme_bw(base_size = 12) +
  
  theme(
    
    panel.grid.major.y = element_blank(),
    
    panel.grid.minor = element_blank(),
    
    panel.grid.major.x = element_line(
      
      colour = "grey90",
      
      linewidth = 0.3
      
    ),
    
    axis.text = element_text(
      
      colour = "black"
      
    ),
    
    axis.text.y = element_text(
      
      size = 11
      
    ),
    
    legend.position = "bottom",
    
    legend.text = element_text(size = 10),
    
    legend.key.size = grid::unit(0.45, "cm"),
    
    plot.caption = element_text(
      
      size = 9,
      
      colour = "grey35",
      
      hjust = 0
      
    ),
    
    plot.margin = margin(10, 15, 10, 10)
    
  )


# ------------------------------------------------------------
# Visualización de la figura
# ------------------------------------------------------------

print(grafico_ITS_integracion)

# ------------------------------------------------------------
# 10.7.7. Exportación de la representación taxonómica ITS
# ------------------------------------------------------------


# Exportación en formato PDF

ggsave(
  
  filename = file.path(
    "results",
    "figures",
    "composicion_ITS_integracion_multivariante.pdf"
  ),
  
  plot = grafico_ITS_integracion,
  
  width = 12,
  
  height = 6,
  
  units = "in",
  
  device = "pdf",
  
  bg = "white"
  
)


# Exportación en formato PNG

ggsave(
  
  filename = file.path(
    "results",
    "figures",
    "composicion_ITS_integracion_multivariante.png"
  ),
  
  plot = grafico_ITS_integracion,
  
  width = 12,
  
  height = 6,
  
  units = "in",
  
  dpi = 600,
  
  bg = "white"
  
)


# ------------------------------------------------------------
# Validación de los archivos exportados
# ------------------------------------------------------------

archivos_ITS_integracion <- file.path(
  
  "results",
  
  "figures",
  
  c(
    "composicion_ITS_integracion_multivariante.pdf",
    "composicion_ITS_integracion_multivariante.png"
  )
  
)


validacion_exportacion_ITS_integracion <- data.frame(
  
  Archivo = basename(archivos_ITS_integracion),
  
  Existe = file.exists(archivos_ITS_integracion),
  
  Tamano_KB = round(
    file.info(archivos_ITS_integracion)$size / 1024,
    2
  )
  
)


# Comprobación automática

stopifnot(
  
  all(validacion_exportacion_ITS_integracion$Existe),
  
  all(validacion_exportacion_ITS_integracion$Tamano_KB > 0)
  
)


# Presentación de los resultados

print(
  
  validacion_exportacion_ITS_integracion,
  
  row.names = FALSE
  
)

# ============================================================
# 10.8. Representación funcional de las rutas MetaCyc
# ============================================================


# ------------------------------------------------------------
# 10.8.1. Selección de rutas para el heatmap funcional
# ------------------------------------------------------------

# Selección de las rutas con mayores desviaciones positivas
# respecto a la abundancia global

rutas_seleccionadas_heatmap_MetaCyc_integracion <- unique(
  rutas_caracteristicas_MetaCyc_integracion$Ruta_MetaCyc
)

n_rutas_heatmap_MetaCyc_integracion <- length(
  rutas_seleccionadas_heatmap_MetaCyc_integracion
)

# Validación de la selección

stopifnot(
  n_rutas_heatmap_MetaCyc_integracion > 0,
  n_rutas_heatmap_MetaCyc_integracion <= 40,
  all(
    rutas_seleccionadas_heatmap_MetaCyc_integracion %in%
      colnames(matriz_MetaCyc_integracion)
  ),
  !anyDuplicated(
    rutas_seleccionadas_heatmap_MetaCyc_integracion
  )
)

print(n_rutas_heatmap_MetaCyc_integracion)

# ------------------------------------------------------------
# 10.8.2. Importación de las anotaciones originales de MetaCyc
# ------------------------------------------------------------

archivo_anotaciones_MetaCyc_integracion <- file.path(
  "data",
  "raw",
  "PICRUST2",
  "annotations",
  "metacyc-pwy_name.txt.gz"
)

stopifnot(
  file.exists(archivo_anotaciones_MetaCyc_integracion)
)

# Importación del archivo de anotaciones

anotaciones_MetaCyc_integracion <- read.delim(
  archivo_anotaciones_MetaCyc_integracion,
  header = FALSE,
  sep = "\t",
  quote = "",
  comment.char = "",
  stringsAsFactors = FALSE,
  check.names = FALSE,
  colClasses = "character"
)

# Validación de la estructura del archivo

stopifnot(
  ncol(anotaciones_MetaCyc_integracion) == 2
)

# Asignación de nombres a las columnas

colnames(anotaciones_MetaCyc_integracion) <- c(
  "Ruta_MetaCyc",
  "Descripcion"
)

# Eliminación de espacios innecesarios

anotaciones_MetaCyc_integracion$Ruta_MetaCyc <- trimws(
  anotaciones_MetaCyc_integracion$Ruta_MetaCyc
)

anotaciones_MetaCyc_integracion$Descripcion <- trimws(
  anotaciones_MetaCyc_integracion$Descripcion
)

# Selección de las anotaciones de interés

anotaciones_heatmap_MetaCyc_integracion <- unique(
  subset(
    anotaciones_MetaCyc_integracion,
    Ruta_MetaCyc %in%
      rutas_seleccionadas_heatmap_MetaCyc_integracion
  )
)

# Identificación de rutas sin anotación

rutas_sin_anotacion_MetaCyc_integracion <- setdiff(
  rutas_seleccionadas_heatmap_MetaCyc_integracion,
  anotaciones_heatmap_MetaCyc_integracion$Ruta_MetaCyc
)

print(rutas_sin_anotacion_MetaCyc_integracion)

# Validación de las anotaciones seleccionadas

stopifnot(
  length(rutas_sin_anotacion_MetaCyc_integracion) == 0,
  nrow(anotaciones_heatmap_MetaCyc_integracion) ==
    n_rutas_heatmap_MetaCyc_integracion,
  !anyDuplicated(
    anotaciones_heatmap_MetaCyc_integracion$Ruta_MetaCyc
  ),
  !anyNA(anotaciones_heatmap_MetaCyc_integracion),
  all(
    nzchar(anotaciones_heatmap_MetaCyc_integracion$Descripcion)
  )
)

# Visualización de las anotaciones recuperadas

print(
  anotaciones_heatmap_MetaCyc_integracion,
  row.names = FALSE
)

# ------------------------------------------------------------
# 10.8.3. Preparación de los datos anotados para el heatmap
# ------------------------------------------------------------

# Selección de las rutas de interés

datos_heatmap_MetaCyc_integracion <- subset(
  resumen_MetaCyc_integracion,
  Ruta_MetaCyc %in%
    rutas_seleccionadas_heatmap_MetaCyc_integracion
)

# Incorporación de las denominaciones originales

datos_heatmap_MetaCyc_integracion$Descripcion <-
  anotaciones_heatmap_MetaCyc_integracion$Descripcion[
    match(
      datos_heatmap_MetaCyc_integracion$Ruta_MetaCyc,
      anotaciones_heatmap_MetaCyc_integracion$Ruta_MetaCyc
    )
  ]

# Ordenación por abundancia relativa global decreciente

abundancia_global_rutas_heatmap_MetaCyc_integracion <- colMeans(
  matriz_MetaCyc_integracion[
    , rutas_seleccionadas_heatmap_MetaCyc_integracion,
    drop = FALSE
  ]
) * 100

orden_rutas_heatmap_MetaCyc_integracion <- names(
  sort(
    abundancia_global_rutas_heatmap_MetaCyc_integracion,
    decreasing = TRUE
  )
)

# Preparación de los factores

datos_heatmap_MetaCyc_integracion$Ruta_MetaCyc <- factor(
  datos_heatmap_MetaCyc_integracion$Ruta_MetaCyc,
  levels = rev(orden_rutas_heatmap_MetaCyc_integracion)
)

datos_heatmap_MetaCyc_integracion$Grupo <- factor(
  paste("Grupo", datos_heatmap_MetaCyc_integracion$Grupo),
  levels = paste("Grupo", 1:4)
)

# Selección y ordenación de las columnas

datos_heatmap_MetaCyc_integracion <-
  datos_heatmap_MetaCyc_integracion[
    , c(
      "Ruta_MetaCyc",
      "Descripcion",
      "Grupo",
      "Invernaderos",
      "Abundancia_media",
      "Abundancia_global",
      "Diferencia_pp",
      "Prevalencia"
    )
  ]

rownames(datos_heatmap_MetaCyc_integracion) <- NULL

# Validación de los datos

stopifnot(
  nrow(datos_heatmap_MetaCyc_integracion) ==
    4 * n_rutas_heatmap_MetaCyc_integracion,

  !anyNA(datos_heatmap_MetaCyc_integracion),

  all(
    is.finite(datos_heatmap_MetaCyc_integracion$Diferencia_pp)
  ),

  all(
    table(datos_heatmap_MetaCyc_integracion$Grupo) ==
      n_rutas_heatmap_MetaCyc_integracion
  ),

  all(
    table(datos_heatmap_MetaCyc_integracion$Ruta_MetaCyc) == 4
  ),

  !anyDuplicated(
    datos_heatmap_MetaCyc_integracion[
      , c("Ruta_MetaCyc", "Grupo")
    ]
  ),

  all(
    abs(
      datos_heatmap_MetaCyc_integracion$Diferencia_pp -
        (
          datos_heatmap_MetaCyc_integracion$Abundancia_media -
            datos_heatmap_MetaCyc_integracion$Abundancia_global
        )
    ) < 1e-10
  )
)

# Validación adicional de las desviaciones ponderadas
# por el número de invernaderos de cada grupo

validacion_desviaciones_MetaCyc_integracion <- tapply(
  datos_heatmap_MetaCyc_integracion$Diferencia_pp *
    datos_heatmap_MetaCyc_integracion$Invernaderos,
  datos_heatmap_MetaCyc_integracion$Ruta_MetaCyc,
  sum
)

stopifnot(
  all(abs(validacion_desviaciones_MetaCyc_integracion) < 1e-8)
)

# Determinación del límite simétrico de la escala cromática

limite_heatmap_MetaCyc_integracion <- ceiling(
  max(
    abs(datos_heatmap_MetaCyc_integracion$Diferencia_pp)
  ) * 100
) / 100

# Presentación de los resultados

print(dim(datos_heatmap_MetaCyc_integracion))

print(table(datos_heatmap_MetaCyc_integracion$Grupo))

print(range(datos_heatmap_MetaCyc_integracion$Diferencia_pp))

print(limite_heatmap_MetaCyc_integracion)

print(
  head(datos_heatmap_MetaCyc_integracion),
  row.names = FALSE
)

# ------------------------------------------------------------
# 10.8.4. Preparación de las etiquetas biológicas
# ------------------------------------------------------------

# Correspondencia entre identificadores y denominaciones

etiquetas_rutas_MetaCyc_integracion <- setNames(
  anotaciones_heatmap_MetaCyc_integracion$Descripcion,
  anotaciones_heatmap_MetaCyc_integracion$Ruta_MetaCyc
)

# Corrección de entidades HTML presentes en las anotaciones

entidades_MetaCyc_integracion <- c(
  "&alpha;" = "\u03B1",
  "&beta;"  = "\u03B2",
  "&gamma;" = "\u03B3",
  "&delta;" = "\u03B4",
  "&epsilon;" = "\u03B5",
  "&prime;" = "\u2032",
  "&ndash;" = "\u2013",
  "&mdash;" = "\u2014",
  "&lt;" = "<",
  "&gt;" = ">",
  "&amp;" = "&"
)

for (entidad in names(entidades_MetaCyc_integracion)) {
  
  etiquetas_rutas_MetaCyc_integracion <- gsub(
    entidad,
    entidades_MetaCyc_integracion[[entidad]],
    etiquetas_rutas_MetaCyc_integracion,
    fixed = TRUE
  )
  
}

# Comprobación de posibles entidades HTML sin corregir

etiquetas_pendientes_MetaCyc_integracion <-
  etiquetas_rutas_MetaCyc_integracion[
    grepl(
      "&[[:alnum:]#]+;",
      etiquetas_rutas_MetaCyc_integracion
    )
  ]

print(etiquetas_pendientes_MetaCyc_integracion)

stopifnot(
  length(etiquetas_pendientes_MetaCyc_integracion) == 0
)

# Identificación de denominaciones duplicadas

descripciones_duplicadas_MetaCyc_integracion <-
  duplicated(etiquetas_rutas_MetaCyc_integracion) |
  duplicated(
    etiquetas_rutas_MetaCyc_integracion,
    fromLast = TRUE
  )

# Incorporación del identificador únicamente cuando
# dos rutas presentan la misma denominación

etiquetas_rutas_MetaCyc_integracion[
  descripciones_duplicadas_MetaCyc_integracion
] <- paste0(
  etiquetas_rutas_MetaCyc_integracion[
    descripciones_duplicadas_MetaCyc_integracion
  ],
  " (",
  names(etiquetas_rutas_MetaCyc_integracion)[
    descripciones_duplicadas_MetaCyc_integracion
  ],
  ")"
)

# División de las denominaciones excesivamente largas

etiquetas_rutas_MetaCyc_integracion <- vapply(
  etiquetas_rutas_MetaCyc_integracion,
  function(x) {
    paste(strwrap(x, width = 65), collapse = "\n")
  },
  FUN.VALUE = character(1),
  USE.NAMES = TRUE
)

# Etiquetas de los grupos con sus tamaños muestrales

etiquetas_grupos_heatmap_MetaCyc_integracion <- c(
  "Grupo 1" = "Grupo 1\n(n = 18)",
  "Grupo 2" = "Grupo 2\n(n = 1)",
  "Grupo 3" = "Grupo 3\n(n = 5)",
  "Grupo 4" = "Grupo 4\n(n = 2)"
)

# Validación de las etiquetas

stopifnot(
  length(etiquetas_rutas_MetaCyc_integracion) ==
    n_rutas_heatmap_MetaCyc_integracion,
  !anyNA(etiquetas_rutas_MetaCyc_integracion),
  !anyDuplicated(etiquetas_rutas_MetaCyc_integracion),
  all(
    levels(datos_heatmap_MetaCyc_integracion$Ruta_MetaCyc) %in%
      names(etiquetas_rutas_MetaCyc_integracion)
  )
)

print(etiquetas_rutas_MetaCyc_integracion)

# ------------------------------------------------------------
# 10.8.5. Construcción del heatmap funcional MetaCyc
# ------------------------------------------------------------

grafico_heatmap_MetaCyc_integracion <- ggplot(
  datos_heatmap_MetaCyc_integracion,
  aes(
    x = Grupo,
    y = Ruta_MetaCyc,
    fill = Diferencia_pp
  )
) +
  
  geom_tile(
    colour = "white",
    linewidth = 0.4
  ) +
  
  geom_text(
    aes(
      label = formatC(
        Diferencia_pp,
        format = "f",
        digits = 3,
        decimal.mark = ","
      ),
      colour = abs(Diferencia_pp) >=
        0.65 * limite_heatmap_MetaCyc_integracion
    ),
    size = 3
  ) +
  
  scale_colour_manual(
    values = c(
      "FALSE" = "black",
      "TRUE" = "white"
    ),
    guide = "none"
  ) +
  
  scale_fill_gradient2(
    low = "#2166AC",
    mid = "#F7F7F7",
    high = "#B2182B",
    midpoint = 0,
    limits = c(
      -limite_heatmap_MetaCyc_integracion,
      limite_heatmap_MetaCyc_integracion
    ),
    breaks = seq(
      -limite_heatmap_MetaCyc_integracion,
      limite_heatmap_MetaCyc_integracion,
      length.out = 5
    ),
    labels = function(x) {
      formatC(
        x,
        format = "f",
        digits = 3,
        decimal.mark = ","
      )
    },
    name = "Diferencia respecto\na la media global (pp)"
  ) +
  
  scale_x_discrete(
    position = "top",
    labels = etiquetas_grupos_heatmap_MetaCyc_integracion,
    expand = expansion(mult = 0)
  ) +
  
  scale_y_discrete(
    labels = etiquetas_rutas_MetaCyc_integracion,
    expand = expansion(mult = 0)
  ) +
  
  labs(
    x = NULL,
    y = NULL,
    caption = paste(
      "Rutas seleccionadas por sus mayores desviaciones",
      "positivas respecto a la media global.",
      "\nPerfiles funcionales predichos mediante PICRUSt2."
    )
  ) +
  
  guides(
    fill = guide_colourbar(
      barheight = grid::unit(6, "cm"),
      barwidth = grid::unit(0.5, "cm")
    )
  ) +
  
  theme_bw(base_size = 12) +
  
  theme(
    panel.grid = element_blank(),
    
    axis.ticks = element_blank(),
    
    axis.text.x = element_text(
      colour = "black",
      size = 11,
      lineheight = 1
    ),
    
    axis.text.y = element_text(
      colour = "black",
      size = 9,
      lineheight = 0.95
    ),
    
    legend.title = element_text(
      size = 10
    ),
    
    legend.text = element_text(
      size = 9
    ),
    
    legend.position = "right",
    
    plot.caption = element_text(
      size = 9,
      colour = "grey35",
      hjust = 0
    ),
    
    plot.margin = margin(15, 20, 15, 15)
  )


# ------------------------------------------------------------
# Visualización del heatmap
# ------------------------------------------------------------

print(grafico_heatmap_MetaCyc_integracion)

# ------------------------------------------------------------
# 10.8.6. Exportación del heatmap funcional MetaCyc
# ------------------------------------------------------------


# Comprobación de la disponibilidad de Cairo

stopifnot(
  capabilities("cairo")
)


# Exportación en formato PDF vectorial

ggsave(
  
  filename = file.path(
    "results",
    "figures",
    "heatmap_MetaCyc_integracion_multivariante.pdf"
  ),
  
  plot = grafico_heatmap_MetaCyc_integracion,
  
  width = 14,
  
  height = 12,
  
  units = "in",
  
  device = grDevices::cairo_pdf,
  
  bg = "white"
  
)


# Exportación en formato PNG de alta resolución

ggsave(
  
  filename = file.path(
    "results",
    "figures",
    "heatmap_MetaCyc_integracion_multivariante.png"
  ),
  
  plot = grafico_heatmap_MetaCyc_integracion,
  
  width = 14,
  
  height = 12,
  
  units = "in",
  
  dpi = 600,
  
  bg = "white"
  
)


# ------------------------------------------------------------
# Validación de los archivos exportados
# ------------------------------------------------------------

archivos_MetaCyc_integracion <- file.path(
  
  "results",
  
  "figures",
  
  c(
    
    "heatmap_MetaCyc_integracion_multivariante.pdf",
    
    "heatmap_MetaCyc_integracion_multivariante.png"
    
  )
  
)


validacion_exportacion_MetaCyc_integracion <- data.frame(
  
  Archivo = basename(archivos_MetaCyc_integracion),
  
  Existe = file.exists(archivos_MetaCyc_integracion),
  
  Tamano_KB = round(
    
    file.info(archivos_MetaCyc_integracion)$size / 1024,
    
    2
    
  )
  
)


# Validación de la existencia y tamaño de los archivos

stopifnot(
  
  all(validacion_exportacion_MetaCyc_integracion$Existe),
  
  all(validacion_exportacion_MetaCyc_integracion$Tamano_KB > 0)
  
)


print(
  
  validacion_exportacion_MetaCyc_integracion,
  
  row.names = FALSE
  
)

# ============================================================
# 10.9. Representación de los gremios funcionales fúngicos
# ============================================================


# ------------------------------------------------------------
# 10.9.1. Preparación de los datos
# ------------------------------------------------------------

datos_grafico_gremios_integracion <- subset(
  datos_composicion_microbiologica_integracion,
  Bloque == "Gremios"
)


# Ordenación de las categorías por abundancia global

abundancia_global_gremios_integracion <- colMeans(
  matriz_gremios_integracion
) * 100


orden_categorias_gremios_integracion <- names(
  sort(
    abundancia_global_gremios_integracion,
    decreasing = TRUE
  )
)


# Selección de las categorías representadas

orden_categorias_gremios_integracion <-
  orden_categorias_gremios_integracion[
    orden_categorias_gremios_integracion %in%
      datos_grafico_gremios_integracion$Categoria
  ]


# Incorporación de la categoría Otros al final

orden_categorias_gremios_integracion <- c(
  orden_categorias_gremios_integracion,
  "Otros"
)


# ------------------------------------------------------------
# Preparación de los factores
# ------------------------------------------------------------

datos_grafico_gremios_integracion$Categoria <- factor(
  datos_grafico_gremios_integracion$Categoria,
  levels = orden_categorias_gremios_integracion
)


datos_grafico_gremios_integracion$Grupo <- factor(
  datos_grafico_gremios_integracion$Grupo,
  levels = paste("Grupo", 1:4)
)


# Etiquetas de los grupos

etiquetas_grupos_grafico_gremios_integracion <- c(
  "Grupo 1" = "Grupo 1 (n = 18)",
  "Grupo 2" = "Grupo 2 (n = 1)",
  "Grupo 3" = "Grupo 3 (n = 5)",
  "Grupo 4" = "Grupo 4 (n = 2)"
)


# ------------------------------------------------------------
# Validación de los datos
# ------------------------------------------------------------

validacion_grafico_gremios_integracion <- aggregate(
  Abundancia_media ~ Grupo,
  data = datos_grafico_gremios_integracion,
  FUN = sum
)


stopifnot(
  
  nrow(datos_grafico_gremios_integracion) == 44,
  
  length(orden_categorias_gremios_integracion) == 11,
  
  !anyNA(datos_grafico_gremios_integracion),
  
  all(
    is.finite(
      datos_grafico_gremios_integracion$Abundancia_media
    )
  ),
  
  all(
    datos_grafico_gremios_integracion$Abundancia_media >= 0
  ),
  
  all(
    table(datos_grafico_gremios_integracion$Grupo) == 11
  ),
  
  !anyDuplicated(
    datos_grafico_gremios_integracion[
      , c("Grupo", "Categoria")
    ]
  ),
  
  all(
    abs(
      validacion_grafico_gremios_integracion$Abundancia_media -
        100
    ) < 1e-6
  )
  
)


# ------------------------------------------------------------
# Presentación de los resultados
# ------------------------------------------------------------

# Dimensiones de la tabla

print(
  dim(datos_grafico_gremios_integracion)
)


# Categorías seleccionadas y orden de representación

print(
  orden_categorias_gremios_integracion
)


# Abundancias globales de los diez gremios seleccionados

print(
  abundancia_global_gremios_integracion[
    head(orden_categorias_gremios_integracion, 10)
  ]
)


# Validación de la suma de abundancias por grupo

print(
  validacion_grafico_gremios_integracion,
  row.names = FALSE
)


# Abundancia de la categoría Otros

print(
  subset(
    datos_grafico_gremios_integracion,
    Categoria == "Otros"
  ),
  row.names = FALSE
)

# ------------------------------------------------------------
# 10.9.2. Construcción del gráfico de gremios fúngicos
# ------------------------------------------------------------


# Definición de la paleta cromática

colores_gremios_integracion <- c(
  "Wood Saprotroph" = "#0072B2",
  
  "Undefined Saprotroph" = "#56B4E9",
  
  "Animal Pathogen-Undefined Saprotroph" = "#CC79A7",
  
  "Animal Pathogen" = "#D55E00",
  
  "Animal Pathogen-Animal Symbiotroph-Endophyte-Plant Pathogen-Undefined Saprotroph" =
    "#882255",
  
  "Plant Pathogen" = "#E69F00",
  
  "Animal Parasite-Undefined Saprotroph" = "#332288",
  
  "Algal Parasite-Plant Pathogen" = "#009E73",
  
  "Endophyte-Plant Saprotroph-Undefined Saprotroph" =
    "#88CCEE",
  
  "Dung Saprotroph-Undefined Saprotroph" = "#999933",
  
  "Otros" = "#E6E6E6"
)


# Validación de la correspondencia entre categorías y colores

stopifnot(
  length(colores_gremios_integracion) == 11,
  
  setequal(
    names(colores_gremios_integracion),
    orden_categorias_gremios_integracion
  ),
  
  !anyDuplicated(
    names(colores_gremios_integracion)
  )
)


# ------------------------------------------------------------
# Preparación de las etiquetas de la leyenda
# ------------------------------------------------------------

etiquetas_categorias_gremios_integracion <- setNames(
  
  vapply(
    
    orden_categorias_gremios_integracion,
    
    function(x) {
      
      paste(
        strwrap(
          gsub("-", "- ", x, fixed = TRUE),
          width = 45
        ),
        collapse = "\n"
      )
      
    },
    
    FUN.VALUE = character(1)
    
  ),
  
  orden_categorias_gremios_integracion
  
)


# ------------------------------------------------------------
# Construcción del gráfico
# ------------------------------------------------------------

grafico_gremios_integracion <- ggplot(
  
  datos_grafico_gremios_integracion,
  
  aes(
    x = Grupo,
    y = Abundancia_media,
    fill = Categoria
  )
  
) +
  
  geom_col(
    
    width = 0.72,
    
    colour = "white",
    
    linewidth = 0.2,
    
    position = position_stack(reverse = TRUE)
    
  ) +
  
  coord_flip() +
  
  scale_x_discrete(
    
    limits = rev(paste("Grupo", 1:4)),
    
    labels = etiquetas_grupos_grafico_gremios_integracion
    
  ) +
  
  scale_y_continuous(
    
    breaks = seq(0, 100, 25),
    
    labels = function(x) paste0(x, "%"),
    
    expand = expansion(mult = c(0, 0))
    
  ) +
  
  scale_fill_manual(
    
    values = colores_gremios_integracion,
    
    breaks = orden_categorias_gremios_integracion,
    
    labels = etiquetas_categorias_gremios_integracion,
    
    drop = FALSE
    
  ) +
  
  labs(
    
    x = NULL,
    
    y = "Abundancia relativa media (%)",
    
    fill = NULL,
    
    caption = paste0(
      
      "Diez categorías de gremios globalmente más abundantes. ",
      
      "Las restantes se agrupan en «Otros».\n",
      
      "Composición relativa de las categorías incluidas ",
      
      "en la matriz normalizada de FUNGuild."
      
    )
    
  ) +
  
  guides(
    
    fill = guide_legend(
      
      ncol = 2,
      
      byrow = TRUE
      
    )
    
  ) +
  
  theme_bw(base_size = 12) +
  
  theme(
    
    panel.grid.major.y = element_blank(),
    
    panel.grid.minor = element_blank(),
    
    panel.grid.major.x = element_line(
      
      colour = "grey90",
      
      linewidth = 0.3
      
    ),
    
    axis.text = element_text(
      
      colour = "black",
      
      size = 11
      
    ),
    
    axis.title.x = element_text(
      
      size = 12
      
    ),
    
    legend.position = "bottom",
    
    legend.text = element_text(
      
      size = 9,
      
      lineheight = 1
      
    ),
    
    legend.key.height = grid::unit(0.55, "cm"),
    
    legend.key.width = grid::unit(0.55, "cm"),
    
    legend.spacing.x = grid::unit(0.3, "cm"),
    
    legend.spacing.y = grid::unit(0.2, "cm"),
    
    plot.caption = element_text(
      
      size = 9,
      
      colour = "grey35",
      
      hjust = 0
      
    ),
    
    plot.margin = margin(15, 15, 10, 15)
    
  )


# ------------------------------------------------------------
# Visualización del gráfico
# ------------------------------------------------------------

print(grafico_gremios_integracion)

# ------------------------------------------------------------
# 10.9.3. Exportación del gráfico de gremios fúngicos
# ------------------------------------------------------------


# Exportación en formato PDF vectorial

ggsave(
  
  filename = file.path(
    "results",
    "figures",
    "composicion_gremios_integracion_multivariante.pdf"
  ),
  
  plot = grafico_gremios_integracion,
  
  width = 12,
  
  height = 7,
  
  units = "in",
  
  device = grDevices::cairo_pdf,
  
  bg = "white"
  
)


# Exportación en formato PNG de alta resolución

ggsave(
  
  filename = file.path(
    "results",
    "figures",
    "composicion_gremios_integracion_multivariante.png"
  ),
  
  plot = grafico_gremios_integracion,
  
  width = 12,
  
  height = 7,
  
  units = "in",
  
  dpi = 600,
  
  bg = "white"
  
)


# ------------------------------------------------------------
# Validación de los archivos exportados
# ------------------------------------------------------------

archivos_gremios_integracion <- file.path(
  
  "results",
  
  "figures",
  
  c(
    
    "composicion_gremios_integracion_multivariante.pdf",
    
    "composicion_gremios_integracion_multivariante.png"
    
  )
  
)


validacion_exportacion_gremios_integracion <- data.frame(
  
  Archivo = basename(archivos_gremios_integracion),
  
  Existe = file.exists(archivos_gremios_integracion),
  
  Tamano_KB = round(
    
    file.info(archivos_gremios_integracion)$size / 1024,
    
    2
    
  )
  
)


# Validación de la existencia y tamaño de los archivos

stopifnot(
  
  all(validacion_exportacion_gremios_integracion$Existe),
  
  all(validacion_exportacion_gremios_integracion$Tamano_KB > 0)
  
)


print(
  
  validacion_exportacion_gremios_integracion,
  
  row.names = FALSE
  
)

# ============================================================
# 11. Exportación de resultados de la integración multivariante
# ============================================================


# ------------------------------------------------------------
# 11.1. Preparación del directorio de resultados
# ------------------------------------------------------------

directorio_resultados_integracion <- file.path(
  "results",
  "integracion_multivariante"
)


# Creación del directorio

dir.create(
  directorio_resultados_integracion,
  recursive = TRUE,
  showWarnings = FALSE
)


# Validación de la existencia del directorio

stopifnot(
  dir.exists(directorio_resultados_integracion)
)


# Comprobación de los permisos de escritura

stopifnot(
  file.access(
    directorio_resultados_integracion,
    mode = 2
  ) == 0
)


# ------------------------------------------------------------
# Presentación de los resultados
# ------------------------------------------------------------

validacion_directorio_integracion <- data.frame(
  
  Directorio = directorio_resultados_integracion,
  
  Existe = dir.exists(
    directorio_resultados_integracion
  ),
  
  Permiso_escritura = file.access(
    directorio_resultados_integracion,
    mode = 2
  ) == 0
  
)


print(
  validacion_directorio_integracion,
  row.names = FALSE
)

# ------------------------------------------------------------
# 11.2. Exportación de los resultados principales
# ------------------------------------------------------------


# ------------------------------------------------------------
# 11.2.1. Preparación de las tablas principales
# ------------------------------------------------------------


# Tabla de ponderación de los bloques

tabla_pesos_integracion <- data.frame(
  Bloque = names(pesos_integracion),
  Peso = as.numeric(pesos_integracion),
  Porcentaje = as.numeric(pesos_integracion) * 100
)


# Preparación de la matriz global de distancias

matriz_distancia_global_integracion <- as.matrix(
  distancia_global_integracion
)


tabla_distancia_global_integracion <- data.frame(
  ID_invernadero = rownames(
    matriz_distancia_global_integracion
  ),
  matriz_distancia_global_integracion,
  row.names = NULL,
  check.names = FALSE
)


# Resumen general del agrupamiento jerárquico

tabla_resumen_agrupamiento_integracion <- data.frame(
  Invernaderos = length(ids_integracion),
  Propietarios = length(
    unique(caracterizacion_grupos_integracion$Owner_id)
  ),
  Bloques = length(nombres_bloques),
  Metodo_agrupamiento = cluster_integracion$method,
  Correlacion_cofenetica = correlacion_cofenetica_integracion,
  Numero_grupos = k_integracion,
  Silueta_media = mean(
    caracterizacion_grupos_integracion$Silueta
  ),
  Siluetas_negativas = sum(
    caracterizacion_grupos_integracion$Silueta < 0
  )
)


# ------------------------------------------------------------
# Validación de las tablas preparadas
# ------------------------------------------------------------

stopifnot(
  
  nrow(tabla_pesos_integracion) == 6,
  
  abs(sum(tabla_pesos_integracion$Peso) - 1) < 1e-10,
  
  nrow(tabla_distancia_global_integracion) == 26,
  
  ncol(tabla_distancia_global_integracion) == 27,
  
  identical(
    tabla_distancia_global_integracion$ID_invernadero,
    ids_integracion
  ),
  
  identical(
    colnames(matriz_distancia_global_integracion),
    ids_integracion
  ),
  
  isSymmetric(matriz_distancia_global_integracion),
  
  all(diag(matriz_distancia_global_integracion) == 0),
  
  all(is.finite(matriz_distancia_global_integracion)),
  
  all(matriz_distancia_global_integracion >= 0),
  
  !anyNA(tabla_resumen_agrupamiento_integracion)
  
)


# ------------------------------------------------------------
# Presentación de los resultados
# ------------------------------------------------------------


# Ponderación de los bloques

print(
  tabla_pesos_integracion,
  row.names = FALSE
)


# Dimensiones de la tabla de distancias globales

print(
  dim(tabla_distancia_global_integracion)
)


# Resumen general del agrupamiento

print(
  tabla_resumen_agrupamiento_integracion,
  row.names = FALSE
)

# ------------------------------------------------------------
# 11.2.2. Exportación de las tablas principales
# ------------------------------------------------------------


# ------------------------------------------------------------
# Definición de una función general de exportación
# ------------------------------------------------------------

exportar_tablas_integracion <- function(tablas, directorio) {
  
  stopifnot(
    is.list(tablas),
    length(tablas) > 0,
    !is.null(names(tablas)),
    all(nzchar(names(tablas))),
    !anyDuplicated(names(tablas)),
    dir.exists(directorio)
  )
  
  archivos <- file.path(
    directorio,
    paste0(names(tablas), ".csv")
  )
  
  for (i in seq_along(tablas)) {
    
    stopifnot(
      is.data.frame(tablas[[i]])
    )
    
    write.csv(
      tablas[[i]],
      file = archivos[i],
      row.names = FALSE,
      fileEncoding = "UTF-8",
      na = ""
    )
    
  }
  
  # Validación de los archivos exportados
  
  validacion <- data.frame(
    Archivo = basename(archivos),
    
    Filas = vapply(
      tablas,
      nrow,
      integer(1)
    ),
    
    Columnas = vapply(
      tablas,
      ncol,
      integer(1)
    ),
    
    Existe = file.exists(archivos),
    
    Tamano_KB = round(
      file.info(archivos)$size / 1024,
      2
    ),
    
    row.names = NULL
  )
  
  stopifnot(
    all(validacion$Existe),
    all(file.info(archivos)$size > 0)
  )
  
  # Comprobación mediante reimportación de los CSV
  
  validacion$Dimensiones_correctas <- vapply(
    
    seq_along(archivos),
    
    function(i) {
      
      tabla_reimportada <- read.csv(
        archivos[i],
        fileEncoding = "UTF-8",
        check.names = FALSE
      )
      
      identical(
        dim(tabla_reimportada),
        dim(tablas[[i]])
      ) &&
        
        identical(
          names(tabla_reimportada),
          names(tablas[[i]])
        )
      
    },
    
    logical(1)
    
  )
  
  stopifnot(
    all(validacion$Dimensiones_correctas)
  )
  
  return(validacion)
  
}


# ------------------------------------------------------------
# Organización de las tablas principales
# ------------------------------------------------------------

tablas_principales_integracion <- list(
  
  resumen_distancias =
    resumen_distancias_integracion,
  
  normalizacion_distancias =
    resumen_normalizacion_integracion,
  
  pesos_bloques =
    tabla_pesos_integracion,
  
  distancia_global =
    tabla_distancia_global_integracion,
  
  coordenadas_pcoa =
    coordenadas_pcoa_integracion,
  
  resumen_pcoa =
    resumen_pcoa_integracion,
  
  siluetas_medias =
    siluetas_integracion,
  
  asignacion_grupos =
    caracterizacion_grupos_integracion,
  
  resumen_grupos =
    resumen_grupos_integracion,
  
  resumen_agrupamiento =
    tabla_resumen_agrupamiento_integracion
  
)


# Validación del número de tablas

stopifnot(
  length(tablas_principales_integracion) == 10
)


# ------------------------------------------------------------
# Exportación de las tablas principales
# ------------------------------------------------------------

validacion_exportacion_principal_integracion <-
  exportar_tablas_integracion(
    
    tablas = tablas_principales_integracion,
    
    directorio = directorio_resultados_integracion
    
  )


# ------------------------------------------------------------
# Presentación de los resultados
# ------------------------------------------------------------

print(
  
  validacion_exportacion_principal_integracion,
  
  row.names = FALSE
  
)

# ============================================================
# 11.3. Exportación de los análisis de sensibilidad
# ============================================================


# ------------------------------------------------------------
# 11.3.1. Preparación de las asignaciones individuales
# ------------------------------------------------------------

# Identificadores de los invernaderos sin AM

ids_sensibilidad_AM_integracion <- setdiff(
  ids_integracion,
  "AM__AM1"
)


# Validación de los identificadores

stopifnot(
  length(ids_sensibilidad_AM_integracion) == 25,
  
  !anyDuplicated(ids_sensibilidad_AM_integracion),
  
  setequal(
    names(grupos_integracion_sin_AM),
    ids_sensibilidad_AM_integracion
  ),
  
  setequal(
    names(grupos_recalculados_sin_AM),
    ids_sensibilidad_AM_integracion
  )
)


# Escenario A: exclusión de AM manteniendo las distancias

tabla_grupos_sin_AM_integracion <- data.frame(
  
  ID_invernadero = ids_sensibilidad_AM_integracion,
  
  Grupo_original = as.integer(
    grupos_integracion[ids_sensibilidad_AM_integracion]
  ),
  
  Grupo_sin_AM = as.integer(
    grupos_integracion_sin_AM[ids_sensibilidad_AM_integracion]
  ),
  
  row.names = NULL
  
)


# Escenario B: exclusión de AM recalculando las distancias

tabla_grupos_recalculados_sin_AM_integracion <- data.frame(
  
  ID_invernadero = ids_sensibilidad_AM_integracion,
  
  Grupo_original = as.integer(
    grupos_integracion[ids_sensibilidad_AM_integracion]
  ),
  
  Grupo_sin_AM_recalculado = as.integer(
    grupos_recalculados_sin_AM[
      ids_sensibilidad_AM_integracion
    ]
  ),
  
  row.names = NULL
  
)


# ------------------------------------------------------------
# Validación de las asignaciones individuales
# ------------------------------------------------------------

stopifnot(
  
  nrow(tabla_grupos_sin_AM_integracion) == 25,
  
  nrow(tabla_grupos_recalculados_sin_AM_integracion) == 25,
  
  !anyNA(tabla_grupos_sin_AM_integracion),
  
  !anyNA(tabla_grupos_recalculados_sin_AM_integracion),
  
  identical(
    tabla_grupos_sin_AM_integracion$ID_invernadero,
    tabla_grupos_recalculados_sin_AM_integracion$ID_invernadero
  ),
  
  identical(
    tabla_grupos_sin_AM_integracion$Grupo_original,
    tabla_grupos_recalculados_sin_AM_integracion$Grupo_original
  )
  
)


# ------------------------------------------------------------
# 11.3.2. Preparación de las tablas de contingencia
# ------------------------------------------------------------

# Comparación entre agrupamiento original y escenario A

tabla_contingencia_sin_AM_integracion <- as.data.frame(
  
  table(
    
    Grupo_original =
      tabla_grupos_sin_AM_integracion$Grupo_original,
    
    Grupo_sin_AM =
      tabla_grupos_sin_AM_integracion$Grupo_sin_AM
    
  )
  
)


# Comparación entre agrupamiento original y escenario B

tabla_contingencia_recalculada_sin_AM_integracion <-
  as.data.frame(
    
    table(
      
      Grupo_original =
        tabla_grupos_recalculados_sin_AM_integracion$Grupo_original,
      
      Grupo_sin_AM_recalculado =
        tabla_grupos_recalculados_sin_AM_integracion$
        Grupo_sin_AM_recalculado
      
    )
    
  )


# Renombrado de las columnas de frecuencias

names(tabla_contingencia_sin_AM_integracion)[3] <-
  "Invernaderos"

names(tabla_contingencia_recalculada_sin_AM_integracion)[3] <-
  "Invernaderos"


# Validación de las frecuencias

stopifnot(
  
  sum(
    tabla_contingencia_sin_AM_integracion$Invernaderos
  ) == 25,
  
  sum(
    tabla_contingencia_recalculada_sin_AM_integracion$Invernaderos
  ) == 25
  
)


# ------------------------------------------------------------
# 11.3.3. Organización de las tablas de sensibilidad
# ------------------------------------------------------------

tablas_sensibilidad_integracion <- list(
  
  sensibilidad_exclusion_bloques =
    sensibilidad_bloques_integracion,
  
  sensibilidad_AM_resumen =
    resumen_sensibilidad_AM_final,
  
  sensibilidad_AM_subconjunto_siluetas =
    siluetas_integracion_sin_AM,
  
  sensibilidad_AM_recalculado_siluetas =
    siluetas_recalculadas_sin_AM,
  
  sensibilidad_AM_subconjunto_grupos =
    tabla_grupos_sin_AM_integracion,
  
  sensibilidad_AM_recalculado_grupos =
    tabla_grupos_recalculados_sin_AM_integracion,
  
  sensibilidad_AM_subconjunto_contingencia =
    tabla_contingencia_sin_AM_integracion,
  
  sensibilidad_AM_recalculado_contingencia =
    tabla_contingencia_recalculada_sin_AM_integracion
  
)


# ------------------------------------------------------------
# Validación previa a la exportación
# ------------------------------------------------------------

stopifnot(
  
  length(tablas_sensibilidad_integracion) == 8,
  
  nrow(sensibilidad_bloques_integracion) == 6,
  
  nrow(resumen_sensibilidad_AM_final) == 3,
  
  nrow(siluetas_integracion_sin_AM) == 5,
  
  nrow(siluetas_recalculadas_sin_AM) == 5,
  
  nrow(tabla_grupos_sin_AM_integracion) == 25,
  
  nrow(tabla_grupos_recalculados_sin_AM_integracion) == 25,
  
  all(
    vapply(
      tablas_sensibilidad_integracion,
      is.data.frame,
      logical(1)
    )
  )
  
)


# ------------------------------------------------------------
# 11.3.4. Exportación de las tablas de sensibilidad
# ------------------------------------------------------------

validacion_exportacion_sensibilidad_integracion <-
  exportar_tablas_integracion(
    
    tablas = tablas_sensibilidad_integracion,
    
    directorio = directorio_resultados_integracion
    
  )


# ------------------------------------------------------------
# Presentación de los resultados
# ------------------------------------------------------------

print(
  
  validacion_exportacion_sensibilidad_integracion,
  
  row.names = FALSE
  
)

# ============================================================
# 11.4. Exportación de la caracterización de los grupos
# ============================================================


# ------------------------------------------------------------
# 11.4.1. Representatividad y manejo agrícola
# ------------------------------------------------------------


# Conversión de la tabla de distribución de propietarios
# a un data.frame con identificadores explícitos

tabla_propietarios_grupos_integracion <- as.data.frame(
  distribucion_propietarios_integracion,
  stringsAsFactors = FALSE
)


names(tabla_propietarios_grupos_integracion) <- c(
  "Owner_id",
  "Grupo",
  "Invernaderos"
)


# Número de grupos en los que aparece cada propietario

tabla_grupos_por_propietario_integracion <- data.frame(
  Owner_id = names(grupos_por_propietario_integracion),
  
  Numero_grupos = as.integer(
    grupos_por_propietario_integracion
  ),
  
  row.names = NULL
)


# ------------------------------------------------------------
# Organización de las tablas
# ------------------------------------------------------------

tablas_caracterizacion_manejo_integracion <- list(
  
  representatividad_grupos =
    representatividad_grupos_integracion,
  
  distribucion_propietarios_grupos =
    tabla_propietarios_grupos_integracion,
  
  grupos_por_propietario =
    tabla_grupos_por_propietario_integracion,
  
  manejo_frecuencias_grupos =
    frecuencias_manejo_integracion,
  
  manejo_categorias_predominantes =
    manejo_predominante_integracion,
  
  manejo_registros_revision_fertilizacion =
    registros_revision_fertilizacion
  
)


# ------------------------------------------------------------
# Validación previa a la exportación
# ------------------------------------------------------------

stopifnot(
  
  length(tablas_caracterizacion_manejo_integracion) == 6,
  
  nrow(representatividad_grupos_integracion) == 4,
  
  sum(
    representatividad_grupos_integracion$Invernaderos
  ) == 26,
  
  nrow(tabla_propietarios_grupos_integracion) == 72,
  
  sum(
    tabla_propietarios_grupos_integracion$Invernaderos
  ) == 26,
  
  nrow(tabla_grupos_por_propietario_integracion) == 18,
  
  all(
    tabla_grupos_por_propietario_integracion$Numero_grupos == 1
  ),
  
  nrow(frecuencias_manejo_integracion) == 96,
  
  nrow(registros_revision_fertilizacion) == 1,
  
  all(
    abs(
      validacion_manejo_integracion$Porcentaje - 100
    ) < 1e-6
  ),
  
  all(
    vapply(
      tablas_caracterizacion_manejo_integracion,
      is.data.frame,
      logical(1)
    )
  )
  
)


# ------------------------------------------------------------
# Exportación de las tablas
# ------------------------------------------------------------

validacion_exportacion_manejo_integracion <-
  exportar_tablas_integracion(
    
    tablas = tablas_caracterizacion_manejo_integracion,
    
    directorio = directorio_resultados_integracion
    
  )


# ------------------------------------------------------------
# Presentación de los resultados
# ------------------------------------------------------------

print(
  
  validacion_exportacion_manejo_integracion,
  
  row.names = FALSE
  
)

# ------------------------------------------------------------
# 11.4.2. Caracterización fisicoquímica del suelo
# ------------------------------------------------------------


# ------------------------------------------------------------
# Preparación de los perfiles edáficos estandarizados
# ------------------------------------------------------------

tabla_perfil_suelo_grupos_integracion <- data.frame(
  
  Grupo = rownames(
    perfil_suelo_grupos_integracion
  ),
  
  as.data.frame(
    perfil_suelo_grupos_integracion
  ),
  
  row.names = NULL,
  
  check.names = FALSE
  
)


# ------------------------------------------------------------
# Organización de las tablas edáficas
# ------------------------------------------------------------

tablas_caracterizacion_suelo_integracion <- list(
  
  suelo_estadisticos_grupos =
    resumen_suelo_grupos_integracion,
  
  suelo_perfiles_estandarizados =
    tabla_perfil_suelo_grupos_integracion,
  
  suelo_diagnostico_valores_extremos =
    diagnostico_extremos_suelo_integracion,
  
  suelo_valores_extremos =
    extremos_suelo_integracion
  
)


# ------------------------------------------------------------
# Validación previa a la exportación
# ------------------------------------------------------------

stopifnot(
  
  length(tablas_caracterizacion_suelo_integracion) == 4,
  
  # Estadísticos descriptivos: 17 variables x 4 grupos
  
  nrow(resumen_suelo_grupos_integracion) == 68,
  
  length(
    unique(resumen_suelo_grupos_integracion$Variable)
  ) == 17,
  
  # Perfiles estandarizados
  
  nrow(tabla_perfil_suelo_grupos_integracion) == 4,
  
  ncol(tabla_perfil_suelo_grupos_integracion) == 18,
  
  identical(
    tabla_perfil_suelo_grupos_integracion$Grupo,
    rownames(perfil_suelo_grupos_integracion)
  ),
  
  identical(
    names(tabla_perfil_suelo_grupos_integracion)[-1],
    colnames(perfil_suelo_grupos_integracion)
  ),
  
  all(
    is.finite(
      as.matrix(perfil_suelo_grupos_integracion)
    )
  ),
  
  # Diagnóstico de valores extremos
  
  nrow(diagnostico_extremos_suelo_integracion) == 442,
  
  nrow(extremos_suelo_integracion) == 11,
  
  # Comprobación del formato de las tablas
  
  all(
    vapply(
      tablas_caracterizacion_suelo_integracion,
      is.data.frame,
      logical(1)
    )
  )
  
)


# ------------------------------------------------------------
# Exportación de las tablas edáficas
# ------------------------------------------------------------

validacion_exportacion_suelo_integracion <-
  exportar_tablas_integracion(
    
    tablas = tablas_caracterizacion_suelo_integracion,
    
    directorio = directorio_resultados_integracion
    
  )


# ------------------------------------------------------------
# Presentación de los resultados
# ------------------------------------------------------------

print(
  
  validacion_exportacion_suelo_integracion,
  
  row.names = FALSE
  
)

# ------------------------------------------------------------
# 11.4.3. Caracterización taxonómica 16S e ITS
# ------------------------------------------------------------


# ------------------------------------------------------------
# Organización de las tablas taxonómicas
# ------------------------------------------------------------

tablas_caracterizacion_taxonomica_integracion <- list(
  
  taxonomia_16S_resumen_completo =
    resumen_familias_16S_integracion,
  
  taxonomia_16S_familias_dominantes =
    familias_dominantes_16S_integracion,
  
  taxonomia_16S_familias_desviacion_positiva =
    familias_caracteristicas_16S_integracion,
  
  taxonomia_16S_resolucion_invernaderos =
    resolucion_taxonomica_16S_integracion,
  
  taxonomia_16S_resolucion_grupos =
    resumen_resolucion_16S_integracion,
  
  taxonomia_ITS_resumen_completo =
    resumen_familias_ITS_integracion,
  
  taxonomia_ITS_familias_dominantes =
    familias_dominantes_ITS_integracion,
  
  taxonomia_ITS_familias_desviacion_positiva =
    familias_caracteristicas_ITS_integracion,
  
  taxonomia_ITS_resolucion_invernaderos =
    resolucion_taxonomica_ITS_integracion,
  
  taxonomia_ITS_resolucion_grupos =
    resumen_resolucion_ITS_integracion
  
)


# ------------------------------------------------------------
# Validación previa a la exportación
# ------------------------------------------------------------

stopifnot(
  
  length(tablas_caracterizacion_taxonomica_integracion) == 10,
  
  # Caracterización completa 16S
  
  nrow(resumen_familias_16S_integracion) == 691 * 4,
  
  length(
    unique(resumen_familias_16S_integracion$Familia)
  ) == 691,
  
  # Caracterización completa ITS
  
  nrow(resumen_familias_ITS_integracion) == 160 * 4,
  
  length(
    unique(resumen_familias_ITS_integracion$Familia)
  ) == 160,
  
  # Familias dominantes
  
  nrow(familias_dominantes_16S_integracion) == 40,
  
  nrow(familias_dominantes_ITS_integracion) == 40,
  
  # Familias con desviación positiva
  
  nrow(familias_caracteristicas_16S_integracion) == 40,
  
  nrow(familias_caracteristicas_ITS_integracion) == 33,
  
  all(
    familias_caracteristicas_16S_integracion$Diferencia_pp > 0
  ),
  
  all(
    familias_caracteristicas_ITS_integracion$Diferencia_pp > 0
  ),
  
  # Resolución taxonómica por invernadero
  
  nrow(resolucion_taxonomica_16S_integracion) == 26,
  
  nrow(resolucion_taxonomica_ITS_integracion) == 26,
  
  # Resolución taxonómica por grupo
  
  nrow(resumen_resolucion_16S_integracion) == 4,
  
  nrow(resumen_resolucion_ITS_integracion) == 4,
  
  # Comprobación del formato de las tablas
  
  all(
    vapply(
      tablas_caracterizacion_taxonomica_integracion,
      is.data.frame,
      logical(1)
    )
  )
  
)


# ------------------------------------------------------------
# Exportación de las tablas taxonómicas
# ------------------------------------------------------------

validacion_exportacion_taxonomica_integracion <-
  exportar_tablas_integracion(
    
    tablas = tablas_caracterizacion_taxonomica_integracion,
    
    directorio = directorio_resultados_integracion
    
  )


# ------------------------------------------------------------
# Presentación de los resultados
# ------------------------------------------------------------

print(
  
  validacion_exportacion_taxonomica_integracion,
  
  row.names = FALSE
  
)

# ------------------------------------------------------------
# 11.4.4. Caracterización funcional MetaCyc y FUNGuild
# ------------------------------------------------------------


# ------------------------------------------------------------
# 11.4.4.1. Caracterización funcional MetaCyc
# ------------------------------------------------------------


# Selección de las anotaciones de las 572 rutas analizadas

ids_rutas_MetaCyc_integracion <- colnames(
  matriz_MetaCyc_integracion
)


tabla_anotaciones_MetaCyc_integracion <- unique(
  
  anotaciones_MetaCyc_integracion[
    anotaciones_MetaCyc_integracion$Ruta_MetaCyc %in%
      ids_rutas_MetaCyc_integracion,
    
    c("Ruta_MetaCyc", "Descripcion"),
    
    drop = FALSE
  ]
  
)


# Validación de la correspondencia de las anotaciones

stopifnot(
  
  length(ids_rutas_MetaCyc_integracion) == 572,
  
  !anyDuplicated(
    tabla_anotaciones_MetaCyc_integracion$Ruta_MetaCyc
  )
  
)


# Ordenación de las anotaciones según la matriz original

tabla_anotaciones_MetaCyc_integracion <-
  tabla_anotaciones_MetaCyc_integracion[
    
    match(
      ids_rutas_MetaCyc_integracion,
      tabla_anotaciones_MetaCyc_integracion$Ruta_MetaCyc
    ),
    
    ,
    
    drop = FALSE
    
  ]


# Conservación del identificador si falta alguna descripción

tabla_anotaciones_MetaCyc_integracion$Ruta_MetaCyc <-
  ids_rutas_MetaCyc_integracion


rownames(tabla_anotaciones_MetaCyc_integracion) <- NULL


# Diagnóstico de la cobertura de las anotaciones

anotacion_disponible_MetaCyc_integracion <-
  !is.na(tabla_anotaciones_MetaCyc_integracion$Descripcion) &
  nzchar(
    trimws(tabla_anotaciones_MetaCyc_integracion$Descripcion)
  )


cobertura_anotaciones_MetaCyc_integracion <- data.frame(
  
  Rutas_totales = length(ids_rutas_MetaCyc_integracion),
  
  Rutas_anotadas = sum(
    anotacion_disponible_MetaCyc_integracion
  ),
  
  Rutas_sin_anotacion = sum(
    !anotacion_disponible_MetaCyc_integracion
  ),
  
  Cobertura_porcentaje = 100 * mean(
    anotacion_disponible_MetaCyc_integracion
  )
  
)


# ------------------------------------------------------------
# Función para incorporar las descripciones biológicas
# ------------------------------------------------------------

anotar_tabla_MetaCyc_integracion <- function(tabla) {
  
  stopifnot(
    is.data.frame(tabla),
    "Ruta_MetaCyc" %in% names(tabla)
  )
  
  tabla$Descripcion <-
    tabla_anotaciones_MetaCyc_integracion$Descripcion[
      
      match(
        tabla$Ruta_MetaCyc,
        tabla_anotaciones_MetaCyc_integracion$Ruta_MetaCyc
      )
      
    ]
  
  # Situar la descripción junto al identificador de la ruta
  
  columnas_restantes <- setdiff(
    names(tabla),
    c("Grupo", "Ruta_MetaCyc", "Descripcion")
  )
  
  tabla <- tabla[, c(
    "Grupo",
    "Ruta_MetaCyc",
    "Descripcion",
    columnas_restantes
  ), drop = FALSE]
  
  return(tabla)
  
}


# ------------------------------------------------------------
# Preparación de las tablas anotadas
# ------------------------------------------------------------

resumen_MetaCyc_anotado_integracion <-
  anotar_tabla_MetaCyc_integracion(
    resumen_MetaCyc_integracion
  )


rutas_dominantes_MetaCyc_anotadas_integracion <-
  anotar_tabla_MetaCyc_integracion(
    rutas_dominantes_MetaCyc_integracion
  )


rutas_caracteristicas_MetaCyc_anotadas_integracion <-
  anotar_tabla_MetaCyc_integracion(
    rutas_caracteristicas_MetaCyc_integracion
  )


# ------------------------------------------------------------
# Organización de las tablas de exportación
# ------------------------------------------------------------

tablas_caracterizacion_MetaCyc_integracion <- list(
  
  metacyc_resumen_completo =
    resumen_MetaCyc_anotado_integracion,
  
  metacyc_rutas_dominantes =
    rutas_dominantes_MetaCyc_anotadas_integracion,
  
  metacyc_rutas_desviacion_positiva =
    rutas_caracteristicas_MetaCyc_anotadas_integracion,
  
  metacyc_rutas_perfiles_identicos =
    rutas_identicas_MetaCyc_integracion,
  
  metacyc_anotaciones =
    tabla_anotaciones_MetaCyc_integracion
  
)


# ------------------------------------------------------------
# Validación previa a la exportación
# ------------------------------------------------------------

stopifnot(
  
  length(tablas_caracterizacion_MetaCyc_integracion) == 5,
  
  nrow(resumen_MetaCyc_anotado_integracion) == 2288,
  
  ncol(resumen_MetaCyc_anotado_integracion) == 11,
  
  nrow(rutas_dominantes_MetaCyc_anotadas_integracion) == 40,
  
  nrow(rutas_caracteristicas_MetaCyc_anotadas_integracion) == 40,
  
  nrow(rutas_identicas_MetaCyc_integracion) == 25,
  
  nrow(tabla_anotaciones_MetaCyc_integracion) == 572,
  
  identical(
    tabla_anotaciones_MetaCyc_integracion$Ruta_MetaCyc,
    ids_rutas_MetaCyc_integracion
  ),
  
  all(
    rutas_caracteristicas_MetaCyc_anotadas_integracion$
      Diferencia_pp > 0
  ),
  
  all(
    vapply(
      tablas_caracterizacion_MetaCyc_integracion,
      is.data.frame,
      logical(1)
    )
  )
  
)


# ------------------------------------------------------------
# Exportación de las tablas MetaCyc
# ------------------------------------------------------------

validacion_exportacion_MetaCyc_integracion <-
  exportar_tablas_integracion(
    
    tablas = tablas_caracterizacion_MetaCyc_integracion,
    
    directorio = directorio_resultados_integracion
    
  )


# ------------------------------------------------------------
# Presentación de los resultados
# ------------------------------------------------------------

print(
  cobertura_anotaciones_MetaCyc_integracion,
  row.names = FALSE
)


print(
  validacion_exportacion_MetaCyc_integracion,
  row.names = FALSE
)

# ------------------------------------------------------------
# 11.4.4.2. Caracterización funcional FUNGuild
# ------------------------------------------------------------


# ------------------------------------------------------------
# Preparación de la tabla de categorías simples y compuestas
# ------------------------------------------------------------

# Validación de la estructura del objeto original

stopifnot(
  
  is.data.frame(numero_categorias_gremios_integracion),
  
  identical(
    names(numero_categorias_gremios_integracion),
    c("Tipo", "Categorias")
  ),
  
  nrow(numero_categorias_gremios_integracion) == 2
  
)


# Copia de la tabla original

tabla_numero_categorias_gremios_integracion <-
  numero_categorias_gremios_integracion


# Renombrado de las columnas para la exportación

names(tabla_numero_categorias_gremios_integracion) <- c(
  "Tipo_categoria",
  "Numero_categorias"
)


# Validación de la conservación de los valores

stopifnot(
  
  identical(
    tabla_numero_categorias_gremios_integracion$Tipo_categoria,
    numero_categorias_gremios_integracion$Tipo
  ),
  
  identical(
    tabla_numero_categorias_gremios_integracion$Numero_categorias,
    numero_categorias_gremios_integracion$Categorias
  ),
  
  sum(
    tabla_numero_categorias_gremios_integracion$Numero_categorias
  ) == 72
  
)


# ------------------------------------------------------------
# Organización de las tablas de FUNGuild
# ------------------------------------------------------------

tablas_caracterizacion_gremios_integracion <- list(
  
  funguild_resumen_completo =
    resumen_gremios_integracion,
  
  funguild_gremios_dominantes =
    gremios_dominantes_integracion,
  
  funguild_gremios_desviacion_positiva =
    gremios_caracteristicos_integracion,
  
  funguild_numero_categorias =
    tabla_numero_categorias_gremios_integracion,
  
  funguild_complejidad_grupos =
    resumen_complejidad_gremios_integracion
  
)


# ------------------------------------------------------------
# Validación previa a la exportación
# ------------------------------------------------------------

stopifnot(
  
  length(tablas_caracterizacion_gremios_integracion) == 5,
  
  # Caracterización completa
  
  nrow(resumen_gremios_integracion) == 72 * 4,
  
  length(
    unique(resumen_gremios_integracion$Gremio)
  ) == 72,
  
  # Gremios dominantes
  
  nrow(gremios_dominantes_integracion) == 38,
  
  all(
    gremios_dominantes_integracion$Abundancia_media > 0
  ),
  
  # Gremios con desviación positiva
  
  nrow(gremios_caracteristicos_integracion) == 36,
  
  all(
    gremios_caracteristicos_integracion$Diferencia_pp > 0
  ),
  
  # Número de categorías simples y compuestas
  
  nrow(tabla_numero_categorias_gremios_integracion) == 2,
  
  sum(
    tabla_numero_categorias_gremios_integracion$
      Numero_categorias
  ) == 72,
  
  # Complejidad funcional por grupo
  
  nrow(resumen_complejidad_gremios_integracion) == 4,
  
  all(
    abs(
      resumen_complejidad_gremios_integracion$
        Abundancia_simple +
        resumen_complejidad_gremios_integracion$
        Abundancia_compuesta - 100
    ) < 1e-6
  ),
  
  # Comprobación del formato de las tablas
  
  all(
    vapply(
      tablas_caracterizacion_gremios_integracion,
      is.data.frame,
      logical(1)
    )
  )
  
)


# ------------------------------------------------------------
# Exportación de las tablas FUNGuild
# ------------------------------------------------------------

validacion_exportacion_gremios_integracion <-
  exportar_tablas_integracion(
    
    tablas = tablas_caracterizacion_gremios_integracion,
    
    directorio = directorio_resultados_integracion
    
  )


# ------------------------------------------------------------
# Presentación de los resultados
# ------------------------------------------------------------


# Número de categorías simples y compuestas

print(
  
  tabla_numero_categorias_gremios_integracion,
  
  row.names = FALSE
  
)


# Validación de los archivos exportados

print(
  
  validacion_exportacion_gremios_integracion,
  
  row.names = FALSE
  
)


# Recuperación de la comprobación pendiente de MetaCyc

print(
  
  cobertura_anotaciones_MetaCyc_integracion,
  
  row.names = FALSE
  
)
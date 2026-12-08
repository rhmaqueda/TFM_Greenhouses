# ============================================================
# 07. ANÁLISIS DE DIVERSIDAD BETA
# ============================================================

# TFM - Comunidades microbianas de suelos agrícolas
# de invernaderos del sureste de la península ibérica.

# Marcadores:
#   16S: comunidades procariotas.
#   ITS: comunidades fúngicas.

# Diseño de muestreo:
#   74 muestras de suelo.
#   26 invernaderos como unidad principal de análisis.
#   18 propietarios como posible factor de dependencia.

# ============================================================
# 1. PREPARACIÓN DEL ENTORNO Y CARGA DE DATOS
# ============================================================

# 1.1. Carga de paquetes e importación de datos
# ------------------------------------------------------------

library(vegan)
library(ggplot2)

# Comunidades procariotas (16S)
asv_16s <- read.delim(
  "data/raw/feature_table.tsv",
  skip = 1,
  row.names = 1,
  check.names = FALSE,
  comment.char = "",
  quote = ""
)

# Comunidades fúngicas (ITS)
asv_its <- read.delim(
  "data/raw/feature-table_ITS.tsv",
  skip = 1,
  row.names = 1,
  check.names = FALSE,
  comment.char = "",
  quote = ""
)

# Metadatos
metadata <- readxl::read_excel(
  "data/raw/20261008_MetadataINV.xlsx",
  sheet = "Ready"
)

# Comprobación inicial de dimensiones
print(dim(asv_16s))
print(dim(asv_its))
print(dim(metadata))

# 1.2. Selección de suelo y normalización de identificadores
# ------------------------------------------------------------

# Seleccionar exclusivamente las muestras de suelo
soil <- as.data.frame(
  metadata[metadata$Sampling == "Soil", ]
)

# Normalizar los identificadores de las muestras
soil$Code <- sub(
  "-(16S|ITS2)$", "", as.character(soil$Code)
)

colnames(asv_16s) <- sub(
  "-(16S|ITS2)$", "", colnames(asv_16s)
)

colnames(asv_its) <- sub(
  "-(16S|ITS2)$", "", colnames(asv_its)
)

# Comprobar la integridad de los identificadores
stopifnot(
  nrow(soil) == 74,
  !anyNA(soil$Code),
  !anyDuplicated(soil$Code),
  !anyDuplicated(colnames(asv_16s)),
  !anyDuplicated(colnames(asv_its)),
  all(soil$Code %in% colnames(asv_16s)),
  all(soil$Code %in% colnames(asv_its))
)

# Comprobar las dimensiones y la correspondencia
print(dim(soil))

print(all(soil$Code %in% colnames(asv_16s)))
print(all(soil$Code %in% colnames(asv_its)))

# 1.3. Selección y alineación de las matrices de abundancia
# ------------------------------------------------------------

# Seleccionar y ordenar las muestras de suelo
asv_16s_soil <- asv_16s[, soil$Code, drop = FALSE]
asv_its_soil <- asv_its[, soil$Code, drop = FALSE]

# Eliminar ASV sin lecturas en las muestras de suelo
asv_16s_soil <- asv_16s_soil[
  rowSums(asv_16s_soil) > 0, , drop = FALSE
]

asv_its_soil <- asv_its_soil[
  rowSums(asv_its_soil) > 0, , drop = FALSE
]

# Comprobaciones de integridad
stopifnot(
  identical(colnames(asv_16s_soil), soil$Code),
  identical(colnames(asv_its_soil), soil$Code),
  !anyNA(asv_16s_soil),
  !anyNA(asv_its_soil),
  all(asv_16s_soil >= 0),
  all(asv_its_soil >= 0),
  all(colSums(asv_16s_soil) > 0),
  all(colSums(asv_its_soil) > 0),
  identical(
    colSums(asv_16s_soil),
    colSums(asv_16s[, soil$Code, drop = FALSE])
  ),
  identical(
    colSums(asv_its_soil),
    colSums(asv_its[, soil$Code, drop = FALSE])
  )
)

# Comprobar dimensiones y número total de lecturas
print(dim(asv_16s_soil))
print(dim(asv_its_soil))

print(sum(asv_16s_soil))
print(sum(asv_its_soil))

# 1.4. Identificación de los invernaderos
# ------------------------------------------------------------

# Comprobar los identificadores originales
stopifnot(
  !anyNA(soil$Owner_id),
  !anyNA(soil$Greenhouse_id)
)

# Crear un identificador único por invernadero
soil$ID_invernadero <- paste(
  soil$Owner_id,
  soil$Greenhouse_id,
  sep = "__"
)

# Número de muestras por invernadero
muestras_por_invernadero <- table(soil$ID_invernadero)

# Validar la estructura del muestreo
stopifnot(
  length(muestras_por_invernadero) == 26,
  length(unique(soil$Owner_id)) == 18,
  sum(muestras_por_invernadero) == 74
)

# Comprobar la estructura
print(muestras_por_invernadero)

print(summary(as.numeric(muestras_por_invernadero)))

print(table(as.numeric(muestras_por_invernadero)))

# 1.5. Importación de las tablas taxonómicas
# ------------------------------------------------------------

taxonomia_16s <- read.delim(
  "data/raw/taxonomy.tsv",
  header = TRUE,
  sep = "\t",
  check.names = FALSE,
  comment.char = "",
  quote = "",
  stringsAsFactors = FALSE
)

taxonomia_its <- read.delim(
  "data/raw/taxonomy_ITS.tsv",
  header = TRUE,
  sep = "\t",
  check.names = FALSE,
  comment.char = "",
  quote = "",
  stringsAsFactors = FALSE
)

# Comprobar dimensiones
print(dim(taxonomia_16s))
print(dim(taxonomia_its))

# Comprobar nombres de las columnas
print(colnames(taxonomia_16s))
print(colnames(taxonomia_its))

# 1.6. Alineación de las asignaciones taxonómicas
# ------------------------------------------------------------

# Comprobar la integridad de los identificadores taxonómicos
stopifnot(
  !anyNA(taxonomia_16s[["Feature ID"]]),
  !anyNA(taxonomia_its[["Feature ID"]]),
  !anyDuplicated(taxonomia_16s[["Feature ID"]]),
  !anyDuplicated(taxonomia_its[["Feature ID"]])
)

# Identificar las ASV presentes en las muestras de suelo
indices_16s <- match(
  rownames(asv_16s_soil),
  taxonomia_16s[["Feature ID"]]
)

indices_its <- match(
  rownames(asv_its_soil),
  taxonomia_its[["Feature ID"]]
)

# Comprobar que todas las ASV tienen registro taxonómico
stopifnot(
  !anyNA(indices_16s),
  !anyNA(indices_its)
)

# Seleccionar y ordenar las asignaciones taxonómicas
taxonomia_16s_soil <- taxonomia_16s[
  indices_16s, , drop = FALSE
]

taxonomia_its_soil <- taxonomia_its[
  indices_its, , drop = FALSE
]

# Validar la correspondencia exacta
stopifnot(
  identical(
    taxonomia_16s_soil[["Feature ID"]],
    rownames(asv_16s_soil)
  ),
  identical(
    taxonomia_its_soil[["Feature ID"]],
    rownames(asv_its_soil)
  )
)

# Comprobar dimensiones
print(dim(taxonomia_16s_soil))
print(dim(taxonomia_its_soil))

# Examinar las primeras asignaciones taxonómicas
print(head(taxonomia_16s_soil$Taxon))
print(head(taxonomia_its_soil$Taxon))

# 1.7. Identificación del dominio y reino taxonómico
# ------------------------------------------------------------

# Extraer el primer nivel de la asignación taxonómica
extraer_nivel_superior <- function(taxon, prefijo) {
  
  nivel <- trimws(sub(";.*$", "", taxon))
  
  valido <- !is.na(nivel) & startsWith(nivel, prefijo)
  
  resultado <- rep(NA_character_, length(nivel))
  
  resultado[valido] <- trimws(
    substring(nivel[valido], nchar(prefijo) + 1)
  )
  
  resultado[!is.na(resultado) & resultado == ""] <- NA_character_
  
  return(resultado)
}

# Identificar dominio en 16S
taxonomia_16s_soil$Dominio <- extraer_nivel_superior(
  taxonomia_16s_soil$Taxon,
  "d__"
)

# Identificar reino en ITS
taxonomia_its_soil$Reino <- extraer_nivel_superior(
  taxonomia_its_soil$Taxon,
  "k__"
)

# Examinar las asignaciones obtenidas
print(table(taxonomia_16s_soil$Dominio, useNA = "ifany"))

print(table(taxonomia_its_soil$Reino, useNA = "ifany"))

# 1.8. Identificación de secuencias de orgánulos
# ------------------------------------------------------------

taxonomia_16s_organelos <- grepl(
  "mitochondri|chloroplast",
  taxonomia_16s_soil$Taxon,
  ignore.case = TRUE
)

# Comprobar el número de ASV correspondientes a orgánulos
print(table(taxonomia_16s_organelos, useNA = "ifany"))

# Comprobar el número de lecturas asociadas
print(sum(
  asv_16s_soil[taxonomia_16s_organelos, , drop = FALSE]
))

# 1.9. Filtrado taxonómico definitivo
# ------------------------------------------------------------

# Seleccionar las ASV de interés
seleccion_taxonomica_16s <- (
  taxonomia_16s_soil$Dominio %in% c("Bacteria", "Archaea") &
    !taxonomia_16s_organelos
)

seleccion_taxonomica_its <- (
  taxonomia_its_soil$Reino %in% "Fungi"
)

# Filtrar las matrices de abundancia
asv_16s_beta <- asv_16s_soil[
  seleccion_taxonomica_16s, , drop = FALSE
]

asv_its_beta <- asv_its_soil[
  seleccion_taxonomica_its, , drop = FALSE
]

# Filtrar las tablas taxonómicas
taxonomia_16s_beta <- taxonomia_16s_soil[
  seleccion_taxonomica_16s, , drop = FALSE
]

taxonomia_its_beta <- taxonomia_its_soil[
  seleccion_taxonomica_its, , drop = FALSE
]

# Validar la integridad de los datos filtrados
stopifnot(
  identical(
    rownames(asv_16s_beta),
    taxonomia_16s_beta[["Feature ID"]]
  ),
  identical(
    rownames(asv_its_beta),
    taxonomia_its_beta[["Feature ID"]]
  ),
  identical(colnames(asv_16s_beta), soil$Code),
  identical(colnames(asv_its_beta), soil$Code),
  all(colSums(asv_16s_beta) > 0),
  all(colSums(asv_its_beta) > 0),
  all(rowSums(asv_16s_beta) > 0),
  all(rowSums(asv_its_beta) > 0)
)

# Comprobar dimensiones y lecturas conservadas
print(dim(asv_16s_beta))
print(dim(asv_its_beta))

print(sum(asv_16s_beta))
print(sum(asv_its_beta))

# ============================================================
# 2. PREPARACIÓN DE LAS MATRICES DE DIVERSIDAD BETA
# ============================================================

# 2.1. Evaluación de la profundidad de secuenciación
# ------------------------------------------------------------

profundidad_beta <- data.frame(
  Code = soil$Code,
  Owner_id = soil$Owner_id,
  Greenhouse_id = soil$Greenhouse_id,
  ID_invernadero = soil$ID_invernadero,
  lecturas_16s = colSums(asv_16s_beta),
  lecturas_its = colSums(asv_its_beta),
  row.names = NULL
)

# Validar la estructura
stopifnot(
  nrow(profundidad_beta) == 74,
  identical(profundidad_beta$Code, soil$Code),
  !anyNA(profundidad_beta),
  all(profundidad_beta$lecturas_16s > 0),
  all(profundidad_beta$lecturas_its > 0)
)

# Resumen de la profundidad de secuenciación
print(summary(profundidad_beta[, c(
  "lecturas_16s", "lecturas_its"
)]))

# Coeficiente de variación de la profundidad (%)
print(sapply(
  profundidad_beta[, c("lecturas_16s", "lecturas_its")],
  function(x) 100 * sd(x) / mean(x)
))

# Cociente entre profundidad máxima y mínima
print(sapply(
  profundidad_beta[, c("lecturas_16s", "lecturas_its")],
  function(x) max(x) / min(x)
))

# 2.2. Normalización de abundancias por muestra
# ------------------------------------------------------------

# Función para calcular abundancias relativas
normalizar_abundancias_beta <- function(abundancias) {
  
  abundancias <- as.matrix(abundancias)
  
  profundidad <- colSums(abundancias)
  
  stopifnot(
    !anyNA(abundancias),
    all(abundancias >= 0),
    all(profundidad > 0)
  )
  
  abundancias_relativas <- sweep(
    abundancias,
    MARGIN = 2,
    STATS = profundidad,
    FUN = "/"
  )
  
  # Validar la normalización
  stopifnot(
    identical(dim(abundancias_relativas), dim(abundancias)),
    identical(dimnames(abundancias_relativas), dimnames(abundancias)),
    all(abundancias_relativas >= 0),
    all(abundancias_relativas <= 1),
    all(abs(colSums(abundancias_relativas) - 1) < 1e-8)
  )
  
  return(abundancias_relativas)
}

# Normalizar ambos marcadores
asv_relativa_16s_beta <- normalizar_abundancias_beta(
  asv_16s_beta
)

asv_relativa_its_beta <- normalizar_abundancias_beta(
  asv_its_beta
)

# Comprobar dimensiones
print(dim(asv_relativa_16s_beta))
print(dim(asv_relativa_its_beta))

# Comprobar la suma de las abundancias por muestra
print(range(colSums(asv_relativa_16s_beta)))
print(range(colSums(asv_relativa_its_beta)))

# 2.3. Agregación de abundancias relativas por invernadero
# ------------------------------------------------------------

agregar_asv_invernadero <- function(abundancias, metadatos) {
  
  # Comprobar la correspondencia entre muestras y metadatos
  stopifnot(
    identical(colnames(abundancias), metadatos$Code),
    !anyNA(metadatos$ID_invernadero)
  )
  
  # Identificar los invernaderos
  invernaderos <- sort(unique(metadatos$ID_invernadero))
  
  # Calcular la composición media de cada invernadero
  abundancias_invernadero <- vapply(
    invernaderos,
    function(id) {
      
      seleccion <- metadatos$ID_invernadero == id
      
      rowMeans(
        abundancias[, seleccion, drop = FALSE]
      )
    },
    FUN.VALUE = numeric(nrow(abundancias))
  )
  
  rownames(abundancias_invernadero) <- rownames(abundancias)
  colnames(abundancias_invernadero) <- invernaderos
  
  # Validar las matrices agregadas
  stopifnot(
    nrow(abundancias_invernadero) == nrow(abundancias),
    ncol(abundancias_invernadero) == length(invernaderos),
    !anyNA(abundancias_invernadero),
    all(abundancias_invernadero >= 0),
    all(abundancias_invernadero <= 1),
    all(rowSums(abundancias_invernadero) > 0),
    all(abs(colSums(abundancias_invernadero) - 1) < 1e-8)
  )
  
  return(abundancias_invernadero)
}

# Agregar las comunidades procariotas
asv_relativa_invernadero_16s_beta <- agregar_asv_invernadero(
  asv_relativa_16s_beta,
  soil
)

# Agregar las comunidades fúngicas
asv_relativa_invernadero_its_beta <- agregar_asv_invernadero(
  asv_relativa_its_beta,
  soil
)

# Comprobar dimensiones
print(dim(asv_relativa_invernadero_16s_beta))
print(dim(asv_relativa_invernadero_its_beta))

# Comprobar la suma de abundancias relativas
print(range(colSums(asv_relativa_invernadero_16s_beta)))
print(range(colSums(asv_relativa_invernadero_its_beta)))

# Comprobar la correspondencia entre ambos marcadores
print(identical(
  colnames(asv_relativa_invernadero_16s_beta),
  colnames(asv_relativa_invernadero_its_beta)
))

# 2.4. Preparación de metadatos por invernadero
# ------------------------------------------------------------

# Identificar los invernaderos en el orden de las matrices
ids_invernaderos_beta <- colnames(
  asv_relativa_invernadero_16s_beta
)

# Seleccionar los identificadores de los invernaderos
metadatos_invernaderos_beta <- unique(
  soil[, c(
    "ID_invernadero",
    "Owner_id",
    "Greenhouse_id"
  ), drop = FALSE]
)

# Ordenar los metadatos según las matrices de abundancia
metadatos_invernaderos_beta <- metadatos_invernaderos_beta[
  match(
    ids_invernaderos_beta,
    metadatos_invernaderos_beta$ID_invernadero
  ), , drop = FALSE
]

# Incorporar el número de muestras por invernadero
metadatos_invernaderos_beta$n_muestras <- as.integer(
  muestras_por_invernadero[ids_invernaderos_beta]
)

rownames(metadatos_invernaderos_beta) <- NULL

# Validar la correspondencia y estructura
stopifnot(
  nrow(metadatos_invernaderos_beta) == 26,
  !anyNA(metadatos_invernaderos_beta),
  !anyDuplicated(metadatos_invernaderos_beta$ID_invernadero),
  sum(metadatos_invernaderos_beta$n_muestras) == 74,
  identical(
    metadatos_invernaderos_beta$ID_invernadero,
    colnames(asv_relativa_invernadero_16s_beta)
  ),
  identical(
    metadatos_invernaderos_beta$ID_invernadero,
    colnames(asv_relativa_invernadero_its_beta)
  )
)

# Examinar los metadatos obtenidos
print(metadatos_invernaderos_beta)

# 2.5. Profundidad de secuenciación por invernadero
# ------------------------------------------------------------

# Calcular la profundidad media de secuenciación en 16S
metadatos_invernaderos_beta$profundidad_media_16s <- vapply(
  metadatos_invernaderos_beta$ID_invernadero,
  function(id) {
    mean(
      profundidad_beta$lecturas_16s[
        profundidad_beta$ID_invernadero == id
      ]
    )
  },
  FUN.VALUE = numeric(1)
)

# Calcular la profundidad media de secuenciación en ITS
metadatos_invernaderos_beta$profundidad_media_its <- vapply(
  metadatos_invernaderos_beta$ID_invernadero,
  function(id) {
    mean(
      profundidad_beta$lecturas_its[
        profundidad_beta$ID_invernadero == id
      ]
    )
  },
  FUN.VALUE = numeric(1)
)

# Validar los metadatos actualizados
stopifnot(
  nrow(metadatos_invernaderos_beta) == 26,
  !anyNA(metadatos_invernaderos_beta),
  all(metadatos_invernaderos_beta$profundidad_media_16s > 0),
  all(metadatos_invernaderos_beta$profundidad_media_its > 0)
)

# Resumen de la profundidad media por invernadero
print(summary(metadatos_invernaderos_beta[, c(
  "profundidad_media_16s",
  "profundidad_media_its"
)]))

# Coeficiente de variación entre invernaderos (%)
print(sapply(
  metadatos_invernaderos_beta[, c(
    "profundidad_media_16s",
    "profundidad_media_its"
  )],
  function(x) 100 * sd(x) / mean(x)
))

# 2.6. Disimilitud de Bray-Curtis por invernadero
# ------------------------------------------------------------

# Comunidades procariotas
bray_invernaderos_16s <- vegan::vegdist(
  t(asv_relativa_invernadero_16s_beta),
  method = "bray"
)

# Comunidades fúngicas
bray_invernaderos_its <- vegan::vegdist(
  t(asv_relativa_invernadero_its_beta),
  method = "bray"
)

# Validar las matrices de disimilitud
stopifnot(
  attr(bray_invernaderos_16s, "Size") == 26,
  attr(bray_invernaderos_its, "Size") == 26,
  length(bray_invernaderos_16s) == 325,
  length(bray_invernaderos_its) == 325,
  !anyNA(bray_invernaderos_16s),
  !anyNA(bray_invernaderos_its),
  all(bray_invernaderos_16s >= 0),
  all(bray_invernaderos_16s <= 1 + 1e-8),
  all(bray_invernaderos_its >= 0),
  all(bray_invernaderos_its <= 1 + 1e-8),
  identical(
    attr(bray_invernaderos_16s, "Labels"),
    metadatos_invernaderos_beta$ID_invernadero
  ),
  identical(
    attr(bray_invernaderos_its, "Labels"),
    metadatos_invernaderos_beta$ID_invernadero
  )
)

# Resumen de las disimilitudes entre invernaderos
print(summary(bray_invernaderos_16s))
print(summary(bray_invernaderos_its))

# 2.7. Distancia de Hellinger por invernadero
# ------------------------------------------------------------

# Transformación de Hellinger
hellinger_invernaderos_16s <- sqrt(
  asv_relativa_invernadero_16s_beta
)

hellinger_invernaderos_its <- sqrt(
  asv_relativa_invernadero_its_beta
)

# Calcular las distancias euclídeas
dist_hellinger_invernaderos_16s <- dist(
  t(hellinger_invernaderos_16s),
  method = "euclidean"
)

dist_hellinger_invernaderos_its <- dist(
  t(hellinger_invernaderos_its),
  method = "euclidean"
)

# Validar las matrices de distancia
stopifnot(
  attr(dist_hellinger_invernaderos_16s, "Size") == 26,
  attr(dist_hellinger_invernaderos_its, "Size") == 26,
  length(dist_hellinger_invernaderos_16s) == 325,
  length(dist_hellinger_invernaderos_its) == 325,
  !anyNA(dist_hellinger_invernaderos_16s),
  !anyNA(dist_hellinger_invernaderos_its),
  all(dist_hellinger_invernaderos_16s >= 0),
  all(dist_hellinger_invernaderos_its >= 0),
  all(dist_hellinger_invernaderos_16s <= sqrt(2) + 1e-8),
  all(dist_hellinger_invernaderos_its <= sqrt(2) + 1e-8),
  identical(
    attr(dist_hellinger_invernaderos_16s, "Labels"),
    metadatos_invernaderos_beta$ID_invernadero
  ),
  identical(
    attr(dist_hellinger_invernaderos_its, "Labels"),
    metadatos_invernaderos_beta$ID_invernadero
  )
)

# Resumen de las distancias de Hellinger
print(summary(dist_hellinger_invernaderos_16s))
print(summary(dist_hellinger_invernaderos_its))

# 2.8. Concordancia entre Bray-Curtis y Hellinger
# ------------------------------------------------------------

# Comprobar la correspondencia entre las distancias
stopifnot(
  identical(
    attr(bray_invernaderos_16s, "Labels"),
    attr(dist_hellinger_invernaderos_16s, "Labels")
  ),
  identical(
    attr(bray_invernaderos_its, "Labels"),
    attr(dist_hellinger_invernaderos_its, "Labels")
  )
)

# Evaluar la concordancia descriptiva entre métricas
concordancia_metricas_beta <- data.frame(
  marcador = c("16S", "ITS"),
  n_invernaderos = c(26, 26),
  n_distancias = c(325, 325),
  rho_Spearman = c(
    cor(
      as.numeric(bray_invernaderos_16s),
      as.numeric(dist_hellinger_invernaderos_16s),
      method = "spearman"
    ),
    cor(
      as.numeric(bray_invernaderos_its),
      as.numeric(dist_hellinger_invernaderos_its),
      method = "spearman"
    )
  )
)

print(concordancia_metricas_beta)

# ============================================================
# 3. ORDENACIÓN MULTIVARIANTE POR INVERNADERO
# ============================================================

# 3.1. Evaluación inicial de la PCoA de Bray-Curtis
# ------------------------------------------------------------

# PCoA inicial sin corrección
pcoa_bray_16s <- vegan::wcmdscale(
  bray_invernaderos_16s,
  eig = TRUE,
  add = FALSE
)

pcoa_bray_its <- vegan::wcmdscale(
  bray_invernaderos_its,
  eig = TRUE,
  add = FALSE
)

# Función para evaluar los valores propios
evaluar_valores_propios <- function(pcoa, marcador) {
  
  valores <- pcoa$eig
  
  positivos <- valores[valores > 1e-10]
  negativos <- valores[valores < -1e-10]
  
  data.frame(
    marcador = marcador,
    n_positivos = length(positivos),
    n_negativos = length(negativos),
    suma_positivos = sum(positivos),
    suma_negativos = sum(negativos),
    porcentaje_inercia_negativa =
      100 * sum(abs(negativos)) / sum(abs(valores)),
    porcentaje_eje1 =
      100 * positivos[1] / sum(positivos),
    porcentaje_eje2 =
      100 * positivos[2] / sum(positivos),
    porcentaje_ejes12 =
      100 * sum(positivos[1:2]) / sum(positivos)
  )
}

# Resumir ambos marcadores
evaluacion_pcoa_bray <- rbind(
  evaluar_valores_propios(pcoa_bray_16s, "16S"),
  evaluar_valores_propios(pcoa_bray_its, "ITS")
)

print(evaluacion_pcoa_bray)

# 3.2. Extracción de coordenadas de la PCoA
# ------------------------------------------------------------

preparar_coordenadas_pcoa <- function(pcoa, metadatos, marcador) {
  
  coordenadas <- pcoa$points[, 1:2, drop = FALSE]
  
  # Comprobar la correspondencia con los metadatos
  stopifnot(
    nrow(coordenadas) == nrow(metadatos),
    identical(
      rownames(coordenadas),
      metadatos$ID_invernadero
    ),
    all(is.finite(coordenadas))
  )
  
  datos <- data.frame(
    metadatos,
    PCoA1 = coordenadas[, 1],
    PCoA2 = coordenadas[, 2],
    marcador = marcador,
    row.names = NULL
  )
  
  return(datos)
}

# Coordenadas de las comunidades procariotas
datos_pcoa_bray_16s <- preparar_coordenadas_pcoa(
  pcoa_bray_16s,
  metadatos_invernaderos_beta,
  "16S"
)

# Coordenadas de las comunidades fúngicas
datos_pcoa_bray_its <- preparar_coordenadas_pcoa(
  pcoa_bray_its,
  metadatos_invernaderos_beta,
  "ITS"
)

# Comprobar dimensiones
print(dim(datos_pcoa_bray_16s))
print(dim(datos_pcoa_bray_its))

# Examinar las primeras coordenadas
print(head(datos_pcoa_bray_16s))
print(head(datos_pcoa_bray_its))

# 3.3. Representación gráfica de la PCoA de Bray-Curtis
# ------------------------------------------------------------

crear_figura_pcoa <- function(datos, evaluacion, titulo, color) {
  
  ggplot(datos, aes(x = PCoA1, y = PCoA2)) +
    
    geom_hline(
      yintercept = 0,
      linetype = "dashed",
      colour = "grey75"
    ) +
    
    geom_vline(
      xintercept = 0,
      linetype = "dashed",
      colour = "grey75"
    ) +
    
    geom_point(
      colour = color,
      size = 3
    ) +
    
    ggrepel::geom_text_repel(
      aes(label = Greenhouse_id),
      size = 3.5,
      seed = 123,
      max.overlaps = Inf,
      box.padding = 0.4,
      point.padding = 0.3,
      min.segment.length = 0,
      segment.colour = "grey60"
    ) +
    
    labs(
      title = titulo,
      x = sprintf(
        "PCoA1 (%.2f %%)",
        evaluacion$porcentaje_eje1
      ),
      y = sprintf(
        "PCoA2 (%.2f %%)",
        evaluacion$porcentaje_eje2
      )
    ) +
    
    coord_equal() +
    
    theme_bw(base_size = 12) +
    
    theme(
      panel.grid = element_blank(),
      plot.title = element_text(face = "bold"),
      axis.title = element_text(face = "bold"),
      plot.margin = margin(10, 15, 10, 10)
    )
}

# Panel A: comunidades procariotas
figura_pcoa_bray_16s <- crear_figura_pcoa(
  datos_pcoa_bray_16s,
  evaluacion_pcoa_bray[
    evaluacion_pcoa_bray$marcador == "16S", ],
  "A. Comunidades procariotas (16S)",
  "#0072B2"
)

# Panel B: comunidades fúngicas
figura_pcoa_bray_its <- crear_figura_pcoa(
  datos_pcoa_bray_its,
  evaluacion_pcoa_bray[
    evaluacion_pcoa_bray$marcador == "ITS", ],
  "B. Comunidades fúngicas (ITS)",
  "#E69F00"
)

# Combinar ambos paneles
figura_pcoa_bray <- patchwork::wrap_plots(
  figura_pcoa_bray_16s,
  figura_pcoa_bray_its,
  ncol = 2
)

# Visualizar la figura conjunta
print(figura_pcoa_bray)

# 3.4. Exportación de la PCoA de Bray-Curtis
# ------------------------------------------------------------

ggsave(
  filename = "results/figures/pcoa_bray_invernaderos.pdf",
  plot = figura_pcoa_bray,
  device = grDevices::cairo_pdf,
  width = 32,
  height = 18,
  units = "cm",
  bg = "white"
)

ggsave(
  filename = "results/figures/pcoa_bray_invernaderos.png",
  plot = figura_pcoa_bray,
  width = 32,
  height = 18,
  units = "cm",
  dpi = 600,
  bg = "white"
)

# Comprobar la exportación
print(file.info(c(
  "results/figures/pcoa_bray_invernaderos.pdf",
  "results/figures/pcoa_bray_invernaderos.png"
))[, "size", drop = FALSE])

# ============================================================
# 4. EVALUACIÓN DE FACTORES METODOLÓGICOS
# ============================================================

# 4.1. Relación entre profundidad y número de muestras
# ------------------------------------------------------------

resumen_factores_metodologicos_beta <- data.frame(
  marcador = c("16S", "ITS"),
  rho_profundidad_n_muestras = c(
    cor(
      metadatos_invernaderos_beta$profundidad_media_16s,
      metadatos_invernaderos_beta$n_muestras,
      method = "spearman"
    ),
    cor(
      metadatos_invernaderos_beta$profundidad_media_its,
      metadatos_invernaderos_beta$n_muestras,
      method = "spearman"
    )
  )
)

print(resumen_factores_metodologicos_beta)

# 4.2. Asociación multivariante con factores metodológicos
# ------------------------------------------------------------

# Comunidades procariotas
factores_metodologicos_16s <- vegan::adonis2(
  bray_invernaderos_16s ~
    log10(profundidad_media_16s) + n_muestras,
  data = metadatos_invernaderos_beta,
  permutations = 0,
  by = "margin"
)

# Comunidades fúngicas
factores_metodologicos_its <- vegan::adonis2(
  bray_invernaderos_its ~
    log10(profundidad_media_its) + n_muestras,
  data = metadatos_invernaderos_beta,
  permutations = 0,
  by = "margin"
)

# Examinar los resultados
print(factores_metodologicos_16s)
print(factores_metodologicos_its)

# 4.3. R2 ajustado de los factores metodológicos
# ------------------------------------------------------------

modelo_metodologico_16s <- vegan::dbrda(
  bray_invernaderos_16s ~
    log10(profundidad_media_16s) + n_muestras,
  data = metadatos_invernaderos_beta
)

modelo_metodologico_its <- vegan::dbrda(
  bray_invernaderos_its ~
    log10(profundidad_media_its) + n_muestras,
  data = metadatos_invernaderos_beta
)

# Obtener R2 bruto y ajustado
r2_metodologico_16s <- vegan::RsquareAdj(
  modelo_metodologico_16s
)

r2_metodologico_its <- vegan::RsquareAdj(
  modelo_metodologico_its
)

# Tabla comparativa
resumen_r2_metodologico_beta <- data.frame(
  marcador = c("16S", "ITS"),
  R2 = c(
    r2_metodologico_16s$r.squared,
    r2_metodologico_its$r.squared
  ),
  R2_ajustado = c(
    r2_metodologico_16s$adj.r.squared,
    r2_metodologico_its$adj.r.squared
  )
)

print(resumen_r2_metodologico_beta)

# ============================================================
# 5. ESTRUCTURA DE DEPENDENCIA ENTRE INVERNADEROS
# ============================================================

# 5.1. Distribución de invernaderos por propietario
# ------------------------------------------------------------

invernaderos_por_propietario_beta <- table(
  metadatos_invernaderos_beta$Owner_id
)

print(invernaderos_por_propietario_beta)

# Frecuencia del número de invernaderos por propietario
print(table(invernaderos_por_propietario_beta))

# Número de propietarios con más de un invernadero
print(sum(invernaderos_por_propietario_beta > 1))

# 5.2. Variabilidad de las prácticas agrícolas
#      dentro de cada propietario
# ------------------------------------------------------------

variables_manejo_beta <- c(
  "Solarization_time",
  "Crop_residues",
  "Crop",
  "Sand_mulching",
  "Manure_or_compost",
  "Where_Organic_fertilizers",
  "How_organic_fertilizers",
  "Nanobubbles"
)

variabilidad_manejo_propietario_beta <- do.call(
  rbind,
  lapply(variables_manejo_beta, function(variable) {
    
    niveles_por_propietario <- tapply(
      soil[[variable]],
      soil$Owner_id,
      function(x) length(unique(x[!is.na(x)]))
    )
    
    data.frame(
      variable = variable,
      propietarios_con_variabilidad =
        sum(niveles_por_propietario > 1),
      propietarios_sin_variabilidad =
        sum(niveles_por_propietario == 1),
      propietarios_sin_datos =
        sum(niveles_por_propietario == 0),
      row.names = NULL
    )
  })
)

print(variabilidad_manejo_propietario_beta)

# 5.3. Variabilidad edáfica dentro de cada propietario
# ------------------------------------------------------------

variables_edaficas_beta <- c(
  "pH", "EC", "TOC", "TN", "WRA",
  "CIC_Ca", "CIC_Mg", "CIC_Na", "CIC_K",
  "NOx", "PO4", "SO4", "Cl",
  "Mn", "Fe", "Cu", "Mo"
)

variabilidad_edafica_propietario_beta <- do.call(
  rbind,
  lapply(variables_edaficas_beta, function(variable) {
    
    # Calcular la media de cada invernadero
    medias_invernadero <- tapply(
      soil[[variable]],
      soil$ID_invernadero,
      mean,
      na.rm = TRUE
    )
    
    # Alinear con los metadatos de diversidad beta
    valores <- as.numeric(
      medias_invernadero[
        metadatos_invernaderos_beta$ID_invernadero
      ]
    )
    
    propietarios <- metadatos_invernaderos_beta$Owner_id
    
    stopifnot(
      length(valores) == 26,
      all(is.finite(valores))
    )
    
    # Suma de cuadrados total
    sc_total <- sum((valores - mean(valores))^2)
    
    # Suma de cuadrados dentro de propietarios
    medias_propietario <- ave(
      valores,
      propietarios,
      FUN = mean
    )
    
    sc_intra <- sum(
      (valores - medias_propietario)^2
    )
    
    data.frame(
      variable = variable,
      porcentaje_intrapropietario =
        100 * sc_intra / sc_total,
      porcentaje_entre_propietarios =
        100 * (sc_total - sc_intra) / sc_total
    )
  })
)

print(variabilidad_edafica_propietario_beta)

# 5.4. Variabilidad composicional asociada al propietario
# ------------------------------------------------------------

modelo_propietario_beta_16s <- vegan::dbrda(
  bray_invernaderos_16s ~ factor(Owner_id),
  data = metadatos_invernaderos_beta
)

modelo_propietario_beta_its <- vegan::dbrda(
  bray_invernaderos_its ~ factor(Owner_id),
  data = metadatos_invernaderos_beta
)

# Obtener R2 bruto y ajustado
r2_propietario_beta_16s <- vegan::RsquareAdj(
  modelo_propietario_beta_16s
)

r2_propietario_beta_its <- vegan::RsquareAdj(
  modelo_propietario_beta_its
)

# Resumen descriptivo
resumen_propietario_beta <- data.frame(
  marcador = c("16S", "ITS"),
  R2 = c(
    r2_propietario_beta_16s$r.squared,
    r2_propietario_beta_its$r.squared
  ),
  R2_ajustado = c(
    r2_propietario_beta_16s$adj.r.squared,
    r2_propietario_beta_its$adj.r.squared
  )
)

print(resumen_propietario_beta)

# ============================================================
# 6. RELACIONES ENTRE PROPIEDADES EDÁFICAS Y DIVERSIDAD BETA
# ============================================================

# 6.1. Incorporación de las propiedades edáficas
# ------------------------------------------------------------

for (variable in variables_edaficas_beta) {
  
  medias_invernadero <- tapply(
    soil[[variable]],
    soil$ID_invernadero,
    mean,
    na.rm = TRUE
  )
  
  metadatos_invernaderos_beta[[variable]] <- as.numeric(
    medias_invernadero[
      metadatos_invernaderos_beta$ID_invernadero
    ]
  )
}

# Validar los metadatos ampliados
stopifnot(
  nrow(metadatos_invernaderos_beta) == 26,
  ncol(metadatos_invernaderos_beta) == 23,
  all(is.finite(as.matrix(
    metadatos_invernaderos_beta[, variables_edaficas_beta]
  ))),
  identical(
    metadatos_invernaderos_beta$ID_invernadero,
    attr(bray_invernaderos_16s, "Labels")
  ),
  identical(
    metadatos_invernaderos_beta$ID_invernadero,
    attr(bray_invernaderos_its, "Labels")
  )
)

# Comprobar dimensiones y nombres
print(dim(metadatos_invernaderos_beta))
print(names(metadatos_invernaderos_beta))

# 6.2. Asociaciones globales individuales con propiedades edáficas
# ------------------------------------------------------------

evaluar_asociaciones_edaficas_beta <- function(
    distancias, metadatos, variables, marcador) {
  
  resultados <- lapply(variables, function(variable) {
    
    formula_modelo <- reformulate(
      variable,
      response = "distancias"
    )
    
    # Modelo descriptivo basado en distancias
    modelo <- vegan::adonis2(
      formula_modelo,
      data = metadatos,
      permutations = 0
    )
    
    r2 <- modelo$R2[1]
    
    # R2 ajustado para un predictor cuantitativo
    n <- nrow(metadatos)
    p <- 1
    
    r2_ajustado <- 1 - (1 - r2) * (n - 1) / (n - p - 1)
    
    data.frame(
      marcador = marcador,
      variable = variable,
      n_invernaderos = n,
      R2 = r2,
      R2_ajustado = r2_ajustado,
      pseudo_F = modelo$F[1],
      row.names = NULL
    )
  })
  
  do.call(rbind, resultados)
}

# Comunidades procariotas
asociaciones_edaficas_bray_16s <-
  evaluar_asociaciones_edaficas_beta(
    bray_invernaderos_16s,
    metadatos_invernaderos_beta,
    variables_edaficas_beta,
    "16S"
  )

# Comunidades fúngicas
asociaciones_edaficas_bray_its <-
  evaluar_asociaciones_edaficas_beta(
    bray_invernaderos_its,
    metadatos_invernaderos_beta,
    variables_edaficas_beta,
    "ITS"
  )

# Validar los resultados
stopifnot(
  nrow(asociaciones_edaficas_bray_16s) == 17,
  nrow(asociaciones_edaficas_bray_its) == 17,
  all(is.finite(asociaciones_edaficas_bray_16s$R2)),
  all(is.finite(asociaciones_edaficas_bray_its$R2))
)

# Mostrar resultados ordenados por R2 decreciente
print(
  asociaciones_edaficas_bray_16s[
    order(-asociaciones_edaficas_bray_16s$R2), ],
  row.names = FALSE
)

print(
  asociaciones_edaficas_bray_its[
    order(-asociaciones_edaficas_bray_its$R2), ],
  row.names = FALSE
)

# 6.3. Asociaciones edáficas condicionadas por propietario
# ------------------------------------------------------------

evaluar_asociaciones_edaficas_condicionadas <- function(
    distancias, metadatos, variables, marcador) {
  
  resultados <- lapply(variables, function(variable) {
    
    formula_modelo <- reformulate(
      c(variable, "Condition(factor(Owner_id))"),
      response = "distancias"
    )
    
    modelo <- vegan::dbrda(
      formula_modelo,
      data = metadatos
    )
    
    # Inercia total, condicionada y explicada
    inercia_total <- modelo$tot.chi
    inercia_propietario <- modelo$pCCA$tot.chi
    inercia_variable <- modelo$CCA$tot.chi
    inercia_residual <- modelo$CA$tot.chi
    
    # Grados de libertad
    gl_variable <- modelo$CCA$qrank
    gl_residual <- df.residual(modelo)
    
    data.frame(
      marcador = marcador,
      variable = variable,
      n_invernaderos = nrow(metadatos),
      R2_total = inercia_variable / inercia_total,
      R2_parcial = inercia_variable /
        (inercia_total - inercia_propietario),
      pseudo_F = (inercia_variable / gl_variable) /
        (inercia_residual / gl_residual),
      gl_residual = gl_residual,
      row.names = NULL
    )
  })
  
  do.call(rbind, resultados)
}

# Comunidades procariotas
asociaciones_edaficas_condicionadas_16s <-
  evaluar_asociaciones_edaficas_condicionadas(
    bray_invernaderos_16s,
    metadatos_invernaderos_beta,
    variables_edaficas_beta,
    "16S"
  )

# Comunidades fúngicas
asociaciones_edaficas_condicionadas_its <-
  evaluar_asociaciones_edaficas_condicionadas(
    bray_invernaderos_its,
    metadatos_invernaderos_beta,
    variables_edaficas_beta,
    "ITS"
  )

# Validar resultados
stopifnot(
  nrow(asociaciones_edaficas_condicionadas_16s) == 17,
  nrow(asociaciones_edaficas_condicionadas_its) == 17,
  all(is.finite(
    asociaciones_edaficas_condicionadas_16s$R2_parcial
  )),
  all(is.finite(
    asociaciones_edaficas_condicionadas_its$R2_parcial
  )),
  all(asociaciones_edaficas_condicionadas_16s$gl_residual == 7),
  all(asociaciones_edaficas_condicionadas_its$gl_residual == 7)
)

# Mostrar resultados ordenados
print(
  asociaciones_edaficas_condicionadas_16s[
    order(-asociaciones_edaficas_condicionadas_16s$R2_parcial), ],
  row.names = FALSE
)

print(
  asociaciones_edaficas_condicionadas_its[
    order(-asociaciones_edaficas_condicionadas_its$R2_parcial), ],
  row.names = FALSE
)

# 6.4. Preparación de las permutaciones intrapropietario
# ------------------------------------------------------------

control_permutaciones_beta <- permute::how(
  within = permute::Within(type = "free"),
  blocks = factor(metadatos_invernaderos_beta$Owner_id),
  complete = TRUE,
  observed = FALSE,
  maxperm = 1000
)

# Generar todas las permutaciones posibles
permutaciones_propietario_beta <- permute::allPerms(
  nrow(metadatos_invernaderos_beta),
  control = control_permutaciones_beta
)

# Comprobar dimensiones
print(dim(permutaciones_propietario_beta))

# Validar que se respeta la estructura de propietarios
propietarios_beta <- metadatos_invernaderos_beta$Owner_id

stopifnot(
  nrow(permutaciones_propietario_beta) == 383,
  ncol(permutaciones_propietario_beta) == 26,
  anyDuplicated(permutaciones_propietario_beta) == 0,
  all(apply(
    permutaciones_propietario_beta,
    1,
    function(indices) {
      identical(
        propietarios_beta[indices],
        propietarios_beta
      )
    }
  )),
  !any(apply(
    permutaciones_propietario_beta,
    1,
    function(indices) {
      all(indices == seq_len(26))
    }
  ))
)

# Resolución mínima del valor p
print(1 / (nrow(permutaciones_propietario_beta) + 1))

# 6.5. Contrastes edáficos con permutaciones intrapropietario
# ------------------------------------------------------------

contrastar_asociaciones_edaficas_beta <- function(
    distancias, metadatos, resultados, permutaciones) {
  
  resultados$p_valor <- vapply(
    resultados$variable,
    function(variable) {
      
      formula_modelo <- reformulate(
        c(variable, "Condition(factor(Owner_id))"),
        response = "distancias"
      )
      
      modelo <- vegan::dbrda(
        formula_modelo,
        data = metadatos
      )
      
      contraste <- anova(
        modelo,
        permutations = permutaciones,
        model = "reduced"
      )
      
      as.numeric(contraste[1, "Pr(>F)"])
    },
    FUN.VALUE = numeric(1)
  )
  
  # Corrección por comparaciones múltiples
  resultados$p_BH <- p.adjust(
    resultados$p_valor,
    method = "BH"
  )
  
  return(resultados)
}

# Comunidades procariotas
contrastes_edaficos_bray_16s <-
  contrastar_asociaciones_edaficas_beta(
    bray_invernaderos_16s,
    metadatos_invernaderos_beta,
    asociaciones_edaficas_condicionadas_16s,
    permutaciones_propietario_beta
  )

# Comunidades fúngicas
contrastes_edaficos_bray_its <-
  contrastar_asociaciones_edaficas_beta(
    bray_invernaderos_its,
    metadatos_invernaderos_beta,
    asociaciones_edaficas_condicionadas_its,
    permutaciones_propietario_beta
  )

# Validar los valores p
stopifnot(
  nrow(contrastes_edaficos_bray_16s) == 17,
  nrow(contrastes_edaficos_bray_its) == 17,
  all(is.finite(contrastes_edaficos_bray_16s$p_valor)),
  all(is.finite(contrastes_edaficos_bray_its$p_valor)),
  all(contrastes_edaficos_bray_16s$p_valor >= 1 / 384),
  all(contrastes_edaficos_bray_its$p_valor >= 1 / 384),
  all(contrastes_edaficos_bray_16s$p_valor <= 1),
  all(contrastes_edaficos_bray_its$p_valor <= 1)
)

# Mostrar resultados ordenados por valor p
print(
  contrastes_edaficos_bray_16s[
    order(contrastes_edaficos_bray_16s$p_valor), ],
  row.names = FALSE
)

print(
  contrastes_edaficos_bray_its[
    order(contrastes_edaficos_bray_its$p_valor), ],
  row.names = FALSE
)

# 6.6. Sensibilidad de las asociaciones edáficas mediante Hellinger
# ------------------------------------------------------------

# Estimar las asociaciones condicionadas
asociaciones_edaficas_hellinger_16s <-
  evaluar_asociaciones_edaficas_condicionadas(
    dist_hellinger_invernaderos_16s,
    metadatos_invernaderos_beta,
    variables_edaficas_beta,
    "16S"
  )

asociaciones_edaficas_hellinger_its <-
  evaluar_asociaciones_edaficas_condicionadas(
    dist_hellinger_invernaderos_its,
    metadatos_invernaderos_beta,
    variables_edaficas_beta,
    "ITS"
  )

# Contrastes mediante permutaciones intrapropietario
contrastes_edaficos_hellinger_16s <-
  contrastar_asociaciones_edaficas_beta(
    dist_hellinger_invernaderos_16s,
    metadatos_invernaderos_beta,
    asociaciones_edaficas_hellinger_16s,
    permutaciones_propietario_beta
  )

contrastes_edaficos_hellinger_its <-
  contrastar_asociaciones_edaficas_beta(
    dist_hellinger_invernaderos_its,
    metadatos_invernaderos_beta,
    asociaciones_edaficas_hellinger_its,
    permutaciones_propietario_beta
  )

# Mostrar resultados ordenados por valor p
print(
  contrastes_edaficos_hellinger_16s[
    order(contrastes_edaficos_hellinger_16s$p_valor), ],
  row.names = FALSE
)

print(
  contrastes_edaficos_hellinger_its[
    order(contrastes_edaficos_hellinger_its$p_valor), ],
  row.names = FALSE
)

# 6.7. Concordancia de las asociaciones edáficas entre métricas
# ------------------------------------------------------------

comparar_metricas_edaficas_beta <- function(
    bray, hellinger, marcador) {
  
  # Alinear los resultados por variable
  hellinger <- hellinger[
    match(bray$variable, hellinger$variable), ]
  
  stopifnot(
    identical(bray$variable, hellinger$variable),
    nrow(bray) == 17,
    nrow(hellinger) == 17
  )
  
  diferencias_r2 <- abs(
    bray$R2_parcial - hellinger$R2_parcial
  )
  
  data.frame(
    marcador = marcador,
    n_variables = nrow(bray),
    rho_R2_parcial = cor(
      bray$R2_parcial,
      hellinger$R2_parcial,
      method = "spearman"
    ),
    rho_p_valor = cor(
      bray$p_valor,
      hellinger$p_valor,
      method = "spearman"
    ),
    diferencia_media_R2_pp =
      100 * mean(diferencias_r2),
    diferencia_maxima_R2_pp =
      100 * max(diferencias_r2),
    variable_maxima_diferencia =
      bray$variable[which.max(diferencias_r2)],
    nominales_ambas = sum(
      bray$p_valor < 0.05 &
        hellinger$p_valor < 0.05
    ),
    significativas_BH_ambas = sum(
      bray$p_BH < 0.05 &
        hellinger$p_BH < 0.05
    )
  )
}

concordancia_edafica_metricas_beta <- rbind(
  comparar_metricas_edaficas_beta(
    contrastes_edaficos_bray_16s,
    contrastes_edaficos_hellinger_16s,
    "16S"
  ),
  comparar_metricas_edaficas_beta(
    contrastes_edaficos_bray_its,
    contrastes_edaficos_hellinger_its,
    "ITS"
  )
)

print(concordancia_edafica_metricas_beta)

# 6.8. Sensibilidad frente a la profundidad de secuenciación
# ------------------------------------------------------------

evaluar_sensibilidad_metodologica_edafica <- function(
    distancias, metadatos, variables, marcador,
    variable_profundidad, permutaciones) {
  
  resultados <- lapply(variables, function(variable) {
    
    formula_modelo <- reformulate(
      c(
        variable,
        paste0(
          "Condition(factor(Owner_id) + log10(",
          variable_profundidad,
          "))"
        )
      ),
      response = "distancias"
    )
    
    modelo <- vegan::dbrda(
      formula_modelo,
      data = metadatos
    )
    
    stopifnot(
      modelo$CCA$qrank == 1,
      df.residual(modelo) == 6
    )
    
    contraste <- anova(
      modelo,
      permutations = permutaciones,
      model = "reduced"
    )
    
    data.frame(
      marcador = marcador,
      variable = variable,
      n_invernaderos = nrow(metadatos),
      R2_total = modelo$CCA$tot.chi /
        modelo$tot.chi,
      R2_parcial = modelo$CCA$tot.chi /
        (modelo$tot.chi - modelo$pCCA$tot.chi),
      pseudo_F = as.numeric(contraste[1, "F"]),
      gl_residual = df.residual(modelo),
      p_valor = as.numeric(contraste[1, "Pr(>F)"]),
      row.names = NULL
    )
  })
  
  resultados <- do.call(rbind, resultados)
  
  resultados$p_BH <- p.adjust(
    resultados$p_valor,
    method = "BH"
  )
  
  return(resultados)
}

# Comunidades procariotas
sensibilidad_edafica_bray_16s <-
  evaluar_sensibilidad_metodologica_edafica(
    bray_invernaderos_16s,
    metadatos_invernaderos_beta,
    variables_edaficas_beta,
    "16S",
    "profundidad_media_16s",
    permutaciones_propietario_beta
  )

# Comunidades fúngicas
sensibilidad_edafica_bray_its <-
  evaluar_sensibilidad_metodologica_edafica(
    bray_invernaderos_its,
    metadatos_invernaderos_beta,
    variables_edaficas_beta,
    "ITS",
    "profundidad_media_its",
    permutaciones_propietario_beta
  )

# Validar los resultados
stopifnot(
  nrow(sensibilidad_edafica_bray_16s) == 17,
  nrow(sensibilidad_edafica_bray_its) == 17,
  all(is.finite(sensibilidad_edafica_bray_16s$p_valor)),
  all(is.finite(sensibilidad_edafica_bray_its$p_valor))
)

# Mostrar resultados ordenados por valor p
print(
  sensibilidad_edafica_bray_16s[
    order(sensibilidad_edafica_bray_16s$p_valor), ],
  row.names = FALSE
)

print(
  sensibilidad_edafica_bray_its[
    order(sensibilidad_edafica_bray_its$p_valor), ],
  row.names = FALSE
)

# 6.9. Estabilidad frente al ajuste por profundidad
# ------------------------------------------------------------

comparar_sensibilidad_edafica_beta <- function(
    principal, sensibilidad, marcador) {
  
  sensibilidad <- sensibilidad[
    match(principal$variable, sensibilidad$variable), ]
  
  stopifnot(
    identical(principal$variable, sensibilidad$variable),
    nrow(principal) == 17,
    nrow(sensibilidad) == 17
  )
  
  diferencias_r2 <- abs(
    principal$R2_total - sensibilidad$R2_total
  )
  
  data.frame(
    marcador = marcador,
    n_variables = nrow(principal),
    rho_R2_total = cor(
      principal$R2_total,
      sensibilidad$R2_total,
      method = "spearman"
    ),
    rho_p_valor = cor(
      principal$p_valor,
      sensibilidad$p_valor,
      method = "spearman"
    ),
    diferencia_media_R2_pp =
      100 * mean(diferencias_r2),
    diferencia_maxima_R2_pp =
      100 * max(diferencias_r2),
    variable_maxima_diferencia =
      principal$variable[which.max(diferencias_r2)],
    nominales_ambos = sum(
      principal$p_valor < 0.05 &
        sensibilidad$p_valor < 0.05
    ),
    significativas_BH_ambos = sum(
      principal$p_BH < 0.05 &
        sensibilidad$p_BH < 0.05
    )
  )
}

concordancia_sensibilidad_edafica_beta <- rbind(
  comparar_sensibilidad_edafica_beta(
    contrastes_edaficos_bray_16s,
    sensibilidad_edafica_bray_16s,
    "16S"
  ),
  comparar_sensibilidad_edafica_beta(
    contrastes_edaficos_bray_its,
    sensibilidad_edafica_bray_its,
    "ITS"
  )
)

print(concordancia_sensibilidad_edafica_beta)

# 6.10. Perfiles microbianos agregados por propietario
# ------------------------------------------------------------

agregar_asv_propietario_beta <- function(
    abundancias, metadatos) {
  
  stopifnot(
    identical(
      colnames(abundancias),
      metadatos$ID_invernadero
    )
  )
  
  propietarios <- sort(unique(metadatos$Owner_id))
  
  matriz_propietarios <- vapply(
    propietarios,
    function(propietario) {
      
      rowMeans(
        abundancias[
          ,
          metadatos$Owner_id == propietario,
          drop = FALSE
        ]
      )
    },
    FUN.VALUE = numeric(nrow(abundancias))
  )
  
  rownames(matriz_propietarios) <- rownames(abundancias)
  colnames(matriz_propietarios) <- propietarios
  
  stopifnot(
    ncol(matriz_propietarios) == 18,
    all(is.finite(matriz_propietarios)),
    all(matriz_propietarios >= 0),
    all(abs(colSums(matriz_propietarios) - 1) < 1e-8)
  )
  
  return(matriz_propietarios)
}

asv_relativa_propietario_16s_beta <-
  agregar_asv_propietario_beta(
    asv_relativa_invernadero_16s_beta,
    metadatos_invernaderos_beta
  )

asv_relativa_propietario_its_beta <-
  agregar_asv_propietario_beta(
    asv_relativa_invernadero_its_beta,
    metadatos_invernaderos_beta
  )

print(dim(asv_relativa_propietario_16s_beta))
print(dim(asv_relativa_propietario_its_beta))

print(
  identical(
    colnames(asv_relativa_propietario_16s_beta),
    colnames(asv_relativa_propietario_its_beta)
  )
)

# 6.11. Metadatos edáficos agregados por propietario
# ------------------------------------------------------------

ids_propietarios_beta <-
  colnames(asv_relativa_propietario_16s_beta)

metadatos_propietarios_beta <- data.frame(
  Owner_id = ids_propietarios_beta,
  stringsAsFactors = FALSE
)

# Número de invernaderos por propietario
metadatos_propietarios_beta$n_invernaderos <- vapply(
  ids_propietarios_beta,
  function(id) {
    sum(metadatos_invernaderos_beta$Owner_id == id)
  },
  FUN.VALUE = integer(1)
)

# Agregar las propiedades edáficas
for (variable in variables_edaficas_beta) {
  
  metadatos_propietarios_beta[[variable]] <- vapply(
    ids_propietarios_beta,
    function(id) {
      
      mean(
        metadatos_invernaderos_beta[[variable]][
          metadatos_invernaderos_beta$Owner_id == id
        ]
      )
    },
    FUN.VALUE = numeric(1)
  )
}

# Validar los metadatos agregados
stopifnot(
  nrow(metadatos_propietarios_beta) == 18,
  ncol(metadatos_propietarios_beta) == 19,
  sum(metadatos_propietarios_beta$n_invernaderos) == 26,
  !anyDuplicated(metadatos_propietarios_beta$Owner_id),
  all(is.finite(
    as.matrix(
      metadatos_propietarios_beta[, variables_edaficas_beta]
    )
  )),
  identical(
    metadatos_propietarios_beta$Owner_id,
    colnames(asv_relativa_propietario_16s_beta)
  ),
  identical(
    metadatos_propietarios_beta$Owner_id,
    colnames(asv_relativa_propietario_its_beta)
  )
)

print(dim(metadatos_propietarios_beta))

print(
  metadatos_propietarios_beta[
    , c("Owner_id", "n_invernaderos")
  ],
  row.names = FALSE
)

# 6.12. Distancias de Bray-Curtis entre propietarios
# ------------------------------------------------------------

bray_propietarios_16s <- vegan::vegdist(
  t(asv_relativa_propietario_16s_beta),
  method = "bray"
)

bray_propietarios_its <- vegan::vegdist(
  t(asv_relativa_propietario_its_beta),
  method = "bray"
)

# Validar las matrices de distancias
stopifnot(
  attr(bray_propietarios_16s, "Size") == 18,
  attr(bray_propietarios_its, "Size") == 18,
  length(bray_propietarios_16s) == 153,
  length(bray_propietarios_its) == 153,
  all(is.finite(bray_propietarios_16s)),
  all(is.finite(bray_propietarios_its)),
  all(bray_propietarios_16s >= 0 &
        bray_propietarios_16s <= 1),
  all(bray_propietarios_its >= 0 &
        bray_propietarios_its <= 1),
  identical(
    attr(bray_propietarios_16s, "Labels"),
    metadatos_propietarios_beta$Owner_id
  ),
  identical(
    attr(bray_propietarios_its, "Labels"),
    metadatos_propietarios_beta$Owner_id
  )
)

# Resumen de las distancias
summary(bray_propietarios_16s)
summary(bray_propietarios_its)

# 6.13. Asociaciones edáficas descriptivas entre propietarios
# ------------------------------------------------------------

asociaciones_edaficas_propietarios_16s <-
  evaluar_asociaciones_edaficas_beta(
    bray_propietarios_16s,
    metadatos_propietarios_beta,
    variables_edaficas_beta,
    "16S"
  )

asociaciones_edaficas_propietarios_its <-
  evaluar_asociaciones_edaficas_beta(
    bray_propietarios_its,
    metadatos_propietarios_beta,
    variables_edaficas_beta,
    "ITS"
  )

# Validar los resultados
stopifnot(
  nrow(asociaciones_edaficas_propietarios_16s) == 17,
  nrow(asociaciones_edaficas_propietarios_its) == 17,
  all(is.finite(
    asociaciones_edaficas_propietarios_16s$R2
  )),
  all(is.finite(
    asociaciones_edaficas_propietarios_its$R2
  ))
)

# Mostrar resultados ordenados por R2
print(
  asociaciones_edaficas_propietarios_16s[
    order(-asociaciones_edaficas_propietarios_16s$R2), ],
  row.names = FALSE
)

print(
  asociaciones_edaficas_propietarios_its[
    order(-asociaciones_edaficas_propietarios_its$R2), ],
  row.names = FALSE
)

# 6.14. Contrastes edáficos entre propietarios
# ------------------------------------------------------------

# Preparar una matriz común de permutaciones
set.seed(123)

permutaciones_entre_propietarios_beta <- permute::shuffleSet(
  n = nrow(metadatos_propietarios_beta),
  nset = 9999,
  control = permute::how(
    within = permute::Within(type = "free")
  )
)

stopifnot(
  nrow(permutaciones_entre_propietarios_beta) == 9999,
  ncol(permutaciones_entre_propietarios_beta) == 18
)

contrastar_edaficas_entre_propietarios <- function(
    distancias, metadatos, resultados, permutaciones) {
  
  resultados$p_valor <- vapply(
    resultados$variable,
    function(variable) {
      
      formula_modelo <- reformulate(
        variable,
        response = "distancias"
      )
      
      modelo <- vegan::adonis2(
        formula_modelo,
        data = metadatos,
        permutations = permutaciones
      )
      
      as.numeric(modelo[1, "Pr(>F)"])
    },
    FUN.VALUE = numeric(1)
  )
  
  resultados$p_BH <- p.adjust(
    resultados$p_valor,
    method = "BH"
  )
  
  # Corregir la denominación de la unidad analítica
  names(resultados)[
    names(resultados) == "n_invernaderos"
  ] <- "n_propietarios"
  
  return(resultados)
}

# Comunidades procariotas
contrastes_edaficos_propietarios_16s <-
  contrastar_edaficas_entre_propietarios(
    bray_propietarios_16s,
    metadatos_propietarios_beta,
    asociaciones_edaficas_propietarios_16s,
    permutaciones_entre_propietarios_beta
  )

# Comunidades fúngicas
contrastes_edaficos_propietarios_its <-
  contrastar_edaficas_entre_propietarios(
    bray_propietarios_its,
    metadatos_propietarios_beta,
    asociaciones_edaficas_propietarios_its,
    permutaciones_entre_propietarios_beta
  )

# Validar los resultados
stopifnot(
  nrow(contrastes_edaficos_propietarios_16s) == 17,
  nrow(contrastes_edaficos_propietarios_its) == 17,
  all(is.finite(
    contrastes_edaficos_propietarios_16s$p_valor
  )),
  all(is.finite(
    contrastes_edaficos_propietarios_its$p_valor
  ))
)

# Mostrar resultados ordenados por valor p
print(
  contrastes_edaficos_propietarios_16s[
    order(contrastes_edaficos_propietarios_16s$p_valor), ],
  row.names = FALSE
)

print(
  contrastes_edaficos_propietarios_its[
    order(contrastes_edaficos_propietarios_its$p_valor), ],
  row.names = FALSE
)

# 6.15. Integración de los resultados edáficos de diversidad beta
# ------------------------------------------------------------

integrar_resultados_edaficos_beta <- function(
    global, bray, hellinger, sensibilidad, propietarios) {
  
  # Alinear todas las tablas por propiedad edáfica
  variables <- global$variable
  
  bray <- bray[match(variables, bray$variable), ]
  hellinger <- hellinger[
    match(variables, hellinger$variable), ]
  sensibilidad <- sensibilidad[
    match(variables, sensibilidad$variable), ]
  propietarios <- propietarios[
    match(variables, propietarios$variable), ]
  
  stopifnot(
    identical(variables, bray$variable),
    identical(variables, hellinger$variable),
    identical(variables, sensibilidad$variable),
    identical(variables, propietarios$variable)
  )
  
  data.frame(
    marcador = global$marcador,
    variable = variables,
    
    # Asociaciones globales descriptivas
    R2_global = global$R2,
    R2_ajustado_global = global$R2_ajustado,
    
    # Bray-Curtis intrapropietario
    R2_total_bray = bray$R2_total,
    R2_parcial_bray = bray$R2_parcial,
    p_bray = bray$p_valor,
    p_BH_bray = bray$p_BH,
    
    # Hellinger intrapropietario
    R2_total_hellinger = hellinger$R2_total,
    R2_parcial_hellinger = hellinger$R2_parcial,
    p_hellinger = hellinger$p_valor,
    p_BH_hellinger = hellinger$p_BH,
    
    # Sensibilidad frente a la profundidad
    R2_total_ajustado_profundidad =
      sensibilidad$R2_total,
    R2_parcial_ajustado_profundidad =
      sensibilidad$R2_parcial,
    p_ajustado_profundidad =
      sensibilidad$p_valor,
    p_BH_ajustado_profundidad =
      sensibilidad$p_BH,
    
    # Asociaciones entre propietarios
    R2_propietarios = propietarios$R2,
    R2_ajustado_propietarios =
      propietarios$R2_ajustado,
    p_propietarios = propietarios$p_valor,
    p_BH_propietarios = propietarios$p_BH,
    
    # Concordancia descriptiva entre estrategias
    n_estrategias_nominales =
      (bray$p_valor < 0.05) +
      (hellinger$p_valor < 0.05) +
      (sensibilidad$p_valor < 0.05) +
      (propietarios$p_valor < 0.05),
    
    n_estrategias_significativas_BH =
      (bray$p_BH < 0.05) +
      (hellinger$p_BH < 0.05) +
      (sensibilidad$p_BH < 0.05) +
      (propietarios$p_BH < 0.05),
    
    row.names = NULL
  )
}

resultados_integrados_edaficos_beta <- rbind(
  integrar_resultados_edaficos_beta(
    asociaciones_edaficas_bray_16s,
    contrastes_edaficos_bray_16s,
    contrastes_edaficos_hellinger_16s,
    sensibilidad_edafica_bray_16s,
    contrastes_edaficos_propietarios_16s
  ),
  integrar_resultados_edaficos_beta(
    asociaciones_edaficas_bray_its,
    contrastes_edaficos_bray_its,
    contrastes_edaficos_hellinger_its,
    sensibilidad_edafica_bray_its,
    contrastes_edaficos_propietarios_its
  )
)

# Validar la tabla integrada
stopifnot(
  nrow(resultados_integrados_edaficos_beta) == 34,
  !anyNA(resultados_integrados_edaficos_beta),
  sum(
    resultados_integrados_edaficos_beta$
      n_estrategias_nominales
  ) == 20,
  sum(
    resultados_integrados_edaficos_beta$
      n_estrategias_significativas_BH
  ) == 0
)

print(dim(resultados_integrados_edaficos_beta))

print(
  resultados_integrados_edaficos_beta[
    ,
    c(
      "marcador",
      "variable",
      "n_estrategias_nominales",
      "n_estrategias_significativas_BH"
    )
  ],
  row.names = FALSE
)

# 6.16. Exportación de los resultados edáficos
# ------------------------------------------------------------

archivos_edaficos_beta <- c(
  "results/beta_resultados_integrados_edaficos.csv",
  "results/beta_concordancia_metricas_edaficas.csv",
  "results/beta_sensibilidad_profundidad_edafica.csv"
)

write.csv(
  resultados_integrados_edaficos_beta,
  archivos_edaficos_beta[1],
  row.names = FALSE
)

write.csv(
  concordancia_edafica_metricas_beta,
  archivos_edaficos_beta[2],
  row.names = FALSE
)

write.csv(
  concordancia_sensibilidad_edafica_beta,
  archivos_edaficos_beta[3],
  row.names = FALSE
)

# Validar los archivos exportados
stopifnot(
  all(file.exists(archivos_edaficos_beta)),
  all(file.info(archivos_edaficos_beta)$size > 0)
)

print(
  data.frame(
    archivo = archivos_edaficos_beta,
    existe = file.exists(archivos_edaficos_beta),
    bytes = file.info(archivos_edaficos_beta)$size
  ),
  row.names = FALSE
)

# ============================================================
# 7. ASOCIACIONES ENTRE DIVERSIDAD BETA Y MANEJO AGRÍCOLA
# ============================================================

# 7.1. Incorporación de las variables de manejo
# ------------------------------------------------------------

for (variable in variables_manejo_beta) {
  
  valores_invernadero <- vapply(
    metadatos_invernaderos_beta$ID_invernadero,
    function(id) {
      
      valores <- unique(
        as.character(
          soil[[variable]][soil$ID_invernadero == id]
        )
      )
      
      stopifnot(
        length(valores) == 1,
        !anyNA(valores)
      )
      
      valores
    },
    FUN.VALUE = character(1)
  )
  
  metadatos_invernaderos_beta[[variable]] <-
    factor(valores_invernadero)
}

# Validar los metadatos
stopifnot(
  nrow(metadatos_invernaderos_beta) == 26,
  ncol(metadatos_invernaderos_beta) == 31,
  !anyNA(
    metadatos_invernaderos_beta[, variables_manejo_beta]
  ),
  identical(
    metadatos_invernaderos_beta$ID_invernadero,
    attr(bray_invernaderos_16s, "Labels")
  ),
  identical(
    metadatos_invernaderos_beta$ID_invernadero,
    attr(bray_invernaderos_its, "Labels")
  )
)

print(dim(metadatos_invernaderos_beta))

# Distribución de las categorías de manejo
for (variable in variables_manejo_beta) {
  
  cat("\n", variable, "\n")
  
  print(
    table(metadatos_invernaderos_beta[[variable]])
  )
}

# 7.2. Representatividad de las categorías de manejo
# ------------------------------------------------------------

representatividad_manejo_beta <- do.call(
  rbind,
  lapply(variables_manejo_beta, function(variable) {
    
    categorias <- levels(
      metadatos_invernaderos_beta[[variable]]
    )
    
    do.call(
      rbind,
      lapply(categorias, function(categoria) {
        
        seleccion <-
          metadatos_invernaderos_beta[[variable]] ==
          categoria
        
        data.frame(
          variable = variable,
          categoria = categoria,
          
          n_muestras = sum(
            metadatos_invernaderos_beta$n_muestras[
              seleccion
            ]
          ),
          
          n_invernaderos = sum(seleccion),
          
          n_propietarios = length(unique(
            metadatos_invernaderos_beta$Owner_id[
              seleccion
            ]
          )),
          
          row.names = NULL
        )
      })
    )
  })
)

# Validar los resultados
stopifnot(
  nrow(representatividad_manejo_beta) == 26,
  !anyNA(representatividad_manejo_beta),
  
  all(tapply(
    representatividad_manejo_beta$n_invernaderos,
    representatividad_manejo_beta$variable,
    sum
  ) == 26),
  
  all(tapply(
    representatividad_manejo_beta$n_muestras,
    representatividad_manejo_beta$variable,
    sum
  ) == 74),
  
  all(
    representatividad_manejo_beta$n_propietarios <=
      representatividad_manejo_beta$n_invernaderos
  )
)

print(
  representatividad_manejo_beta,
  row.names = FALSE
)

# 7.3. Estimabilidad del manejo condicionada al propietario
# ------------------------------------------------------------

matriz_propietario_beta <- model.matrix(
  ~ factor(Owner_id),
  data = metadatos_invernaderos_beta
)

rango_propietario_beta <- qr(
  matriz_propietario_beta
)$rank

estimabilidad_manejo_beta <- do.call(
  rbind,
  lapply(variables_manejo_beta, function(variable) {
    
    matriz_completa <- model.matrix(
      reformulate(
        c("factor(Owner_id)", variable)
      ),
      data = metadatos_invernaderos_beta
    )
    
    gl_teoricos <- nlevels(
      metadatos_invernaderos_beta[[variable]]
    ) - 1
    
    rango_completo <- qr(matriz_completa)$rank
    
    gl_estimables <-
      rango_completo - rango_propietario_beta
    
    data.frame(
      variable = variable,
      gl_teoricos = gl_teoricos,
      gl_estimables = gl_estimables,
      gl_no_estimables = gl_teoricos - gl_estimables,
      gl_residuales = 26 - rango_completo,
      estimabilidad = if (
        gl_estimables == 0
      ) {
        "Nula"
      } else if (
        gl_estimables < gl_teoricos
      ) {
        "Parcial"
      } else {
        "Completa"
      },
      row.names = NULL
    )
  })
)

# Validar los resultados
stopifnot(
  rango_propietario_beta == 18,
  nrow(estimabilidad_manejo_beta) == 8,
  all(estimabilidad_manejo_beta$gl_estimables >= 0),
  all(estimabilidad_manejo_beta$gl_no_estimables >= 0),
  all(estimabilidad_manejo_beta$gl_residuales > 0)
)

print(
  estimabilidad_manejo_beta,
  row.names = FALSE
)

# 7.4. Comparaciones de manejo dentro de propietarios
# ------------------------------------------------------------

comparaciones_manejo_intrapropietario_beta <- do.call(
  rbind,
  lapply(variables_manejo_beta, function(variable) {
    
    do.call(
      rbind,
      lapply(
        unique(metadatos_invernaderos_beta$Owner_id),
        function(id) {
          
          seleccion <-
            metadatos_invernaderos_beta$Owner_id == id
          
          categorias <- as.character(
            metadatos_invernaderos_beta[[variable]][
              seleccion
            ]
          )
          
          if (length(unique(categorias)) < 2) {
            return(NULL)
          }
          
          data.frame(
            variable = variable,
            Owner_id = id,
            n_invernaderos = sum(seleccion),
            n_categorias = length(unique(categorias)),
            invernaderos = paste(
              metadatos_invernaderos_beta$Greenhouse_id[
                seleccion
              ],
              collapse = " | "
            ),
            categorias = paste(
              categorias,
              collapse = " | "
            ),
            row.names = NULL
          )
        }
      )
    )
  })
)

# Validar los resultados
stopifnot(
  nrow(comparaciones_manejo_intrapropietario_beta) == 7,
  !anyNA(comparaciones_manejo_intrapropietario_beta),
  all(
    comparaciones_manejo_intrapropietario_beta$
      n_categorias >= 2
  )
)

print(
  comparaciones_manejo_intrapropietario_beta,
  row.names = FALSE
)

# 7.5. Asociaciones descriptivas globales con el manejo
# ------------------------------------------------------------

evaluar_asociaciones_manejo_beta <- function(
    distancias, metadatos, variables, marcador) {
  
  n <- nrow(metadatos)
  
  do.call(
    rbind,
    lapply(variables, function(variable) {
      
      formula_modelo <- reformulate(
        variable,
        response = "distancias"
      )
      
      modelo <- vegan::adonis2(
        formula_modelo,
        data = metadatos,
        permutations = 0
      )
      
      gl_modelo <- modelo$Df[1]
      gl_residual <- modelo$Df[2]
      
      r2 <- modelo$R2[1]
      
      r2_ajustado <- 1 -
        (1 - r2) * (n - 1) / gl_residual
      
      data.frame(
        marcador = marcador,
        variable = variable,
        n_invernaderos = n,
        n_categorias = nlevels(metadatos[[variable]]),
        gl_modelo = gl_modelo,
        gl_residual = gl_residual,
        R2 = r2,
        R2_ajustado = r2_ajustado,
        pseudo_F = modelo$F[1],
        row.names = NULL
      )
    })
  )
}

asociaciones_manejo_bray_16s <-
  evaluar_asociaciones_manejo_beta(
    bray_invernaderos_16s,
    metadatos_invernaderos_beta,
    variables_manejo_beta,
    "16S"
  )

asociaciones_manejo_bray_its <-
  evaluar_asociaciones_manejo_beta(
    bray_invernaderos_its,
    metadatos_invernaderos_beta,
    variables_manejo_beta,
    "ITS"
  )

# Validar los resultados
for (resultados in list(
  asociaciones_manejo_bray_16s,
  asociaciones_manejo_bray_its
)) {
  
  stopifnot(
    nrow(resultados) == 8,
    !anyNA(resultados),
    all(resultados$gl_modelo ==
          resultados$n_categorias - 1),
    all(resultados$gl_modelo +
          resultados$gl_residual == 25),
    all(resultados$R2 >= 0 & resultados$R2 <= 1),
    all(is.finite(resultados$R2_ajustado)),
    all(is.finite(resultados$pseudo_F))
  )
}

# Mostrar resultados ordenados por R2 ajustado
print(
  asociaciones_manejo_bray_16s[
    order(-asociaciones_manejo_bray_16s$R2_ajustado), ],
  row.names = FALSE
)

print(
  asociaciones_manejo_bray_its[
    order(-asociaciones_manejo_bray_its$R2_ajustado), ],
  row.names = FALSE
)

# 7.6. Homogeneidad del manejo por propietario
# ------------------------------------------------------------

homogeneidad_manejo_propietarios_beta <- do.call(
  rbind,
  lapply(variables_manejo_beta, function(variable) {
    
    do.call(
      rbind,
      lapply(ids_propietarios_beta, function(id) {
        
        seleccion <-
          metadatos_invernaderos_beta$Owner_id == id
        
        categorias <- unique(
          as.character(
            metadatos_invernaderos_beta[[variable]][
              seleccion
            ]
          )
        )
        
        data.frame(
          variable = variable,
          Owner_id = id,
          n_invernaderos = sum(seleccion),
          n_categorias = length(categorias),
          homogeneo = length(categorias) == 1,
          categoria = if (length(categorias) == 1) {
            categorias
          } else {
            NA_character_
          },
          row.names = NULL
        )
      })
    )
  })
)

# Resumir la homogeneidad por variable
resumen_homogeneidad_manejo_beta <- do.call(
  rbind,
  lapply(variables_manejo_beta, function(variable) {
    
    datos <- homogeneidad_manejo_propietarios_beta[
      homogeneidad_manejo_propietarios_beta$variable ==
        variable, ]
    
    data.frame(
      variable = variable,
      propietarios_totales = nrow(datos),
      propietarios_homogeneos = sum(datos$homogeneo),
      propietarios_heterogeneos = sum(!datos$homogeneo),
      invernaderos_representados = sum(
        datos$n_invernaderos[datos$homogeneo]
      ),
      row.names = NULL
    )
  })
)

# Validar los resultados
stopifnot(
  nrow(homogeneidad_manejo_propietarios_beta) == 144,
  nrow(resumen_homogeneidad_manejo_beta) == 8,
  all(
    resumen_homogeneidad_manejo_beta$
      propietarios_totales == 18
  ),
  sum(!homogeneidad_manejo_propietarios_beta$homogeneo)
  == 7,
  identical(
    is.na(homogeneidad_manejo_propietarios_beta$categoria),
    !homogeneidad_manejo_propietarios_beta$homogeneo
  )
)

print(
  resumen_homogeneidad_manejo_beta,
  row.names = FALSE
)

# 7.7. Representatividad del manejo entre propietarios
# ------------------------------------------------------------

representatividad_manejo_propietarios_beta <- do.call(
  rbind,
  lapply(variables_manejo_beta, function(variable) {
    
    datos <- homogeneidad_manejo_propietarios_beta[
      homogeneidad_manejo_propietarios_beta$variable ==
        variable &
        homogeneidad_manejo_propietarios_beta$homogeneo, ]
    
    categorias <- levels(
      metadatos_invernaderos_beta[[variable]]
    )
    
    do.call(
      rbind,
      lapply(categorias, function(categoria) {
        
        seleccion <- datos$categoria == categoria
        
        data.frame(
          variable = variable,
          categoria = categoria,
          n_propietarios = sum(seleccion),
          n_invernaderos = sum(
            datos$n_invernaderos[seleccion]
          ),
          row.names = NULL
        )
      })
    )
  })
)

# Validar los resultados
stopifnot(
  nrow(representatividad_manejo_propietarios_beta) == 26,
  !anyNA(representatividad_manejo_propietarios_beta),
  
  all(vapply(
    variables_manejo_beta,
    function(variable) {
      
      datos <- representatividad_manejo_propietarios_beta[
        representatividad_manejo_propietarios_beta$variable ==
          variable, ]
      
      referencia <- resumen_homogeneidad_manejo_beta[
        resumen_homogeneidad_manejo_beta$variable ==
          variable, ]
      
      sum(datos$n_propietarios) ==
        referencia$propietarios_homogeneos &&
        sum(datos$n_invernaderos) ==
        referencia$invernaderos_representados
    },
    FUN.VALUE = logical(1)
  ))
)

print(
  representatividad_manejo_propietarios_beta,
  row.names = FALSE
)

# 7.8. Definición de los subconjuntos inferenciales de manejo
# ------------------------------------------------------------

variables_manejo_inferencial_beta <- setdiff(
  variables_manejo_beta,
  "Nanobubbles"
)

subconjuntos_manejo_propietarios_beta <- setNames(
  lapply(
    variables_manejo_inferencial_beta,
    function(variable) {
      
      # Categorías con al menos dos propietarios
      categorias_validas <-
        representatividad_manejo_propietarios_beta$categoria[
          representatividad_manejo_propietarios_beta$variable ==
            variable &
            representatividad_manejo_propietarios_beta$n_propietarios >=
            2
        ]
      
      # Seleccionar propietarios homogéneos
      datos <- homogeneidad_manejo_propietarios_beta[
        homogeneidad_manejo_propietarios_beta$variable ==
          variable &
          homogeneidad_manejo_propietarios_beta$homogeneo &
          homogeneidad_manejo_propietarios_beta$categoria %in%
          categorias_validas, ]
      
      # Mantener el orden de los perfiles microbianos
      datos <- datos[
        order(match(
          datos$Owner_id,
          ids_propietarios_beta
        )), ]
      
      datos$categoria <- factor(datos$categoria)
      
      rownames(datos) <- NULL
      
      stopifnot(
        !anyNA(datos),
        !anyDuplicated(datos$Owner_id),
        all(datos$homogeneo),
        nlevels(datos$categoria) >= 2,
        all(table(datos$categoria) >= 2),
        all(datos$Owner_id %in% ids_propietarios_beta)
      )
      
      datos
    }
  ),
  variables_manejo_inferencial_beta
)

# Resumir los subconjuntos seleccionados
resumen_subconjuntos_manejo_beta <- do.call(
  rbind,
  lapply(
    variables_manejo_inferencial_beta,
    function(variable) {
      
      datos <-
        subconjuntos_manejo_propietarios_beta[[variable]]
      
      data.frame(
        variable = variable,
        n_propietarios = nrow(datos),
        n_invernaderos = sum(datos$n_invernaderos),
        n_categorias = nlevels(datos$categoria),
        min_propietarios_categoria =
          min(table(datos$categoria)),
        gl_modelo = nlevels(datos$categoria) - 1,
        gl_residual =
          nrow(datos) - nlevels(datos$categoria),
        row.names = NULL
      )
    }
  )
)

# Validar los subconjuntos
stopifnot(
  length(subconjuntos_manejo_propietarios_beta) == 7,
  nrow(resumen_subconjuntos_manejo_beta) == 7,
  all(
    resumen_subconjuntos_manejo_beta$
      min_propietarios_categoria >= 2
  ),
  all(resumen_subconjuntos_manejo_beta$gl_residual > 0)
)

print(
  resumen_subconjuntos_manejo_beta,
  row.names = FALSE
)

# 7.9. PERMANOVA del manejo entre propietarios
# ------------------------------------------------------------

evaluar_manejo_entre_propietarios_beta <- function(
    distancias_16s, distancias_its, subconjuntos) {
  
  set.seed(123)
  
  do.call(
    rbind,
    lapply(names(subconjuntos), function(variable) {
      
      datos <- subconjuntos[[variable]]
      ids <- datos$Owner_id
      n <- nrow(datos)
      
      # Permutaciones comunes para ambos marcadores
      permutaciones <- permute::shuffleSet(
        n = n,
        nset = 9999,
        control = permute::how(
          within = permute::Within(type = "free")
        )
      )
      
      distancias_marcadores <- list(
        "16S" = distancias_16s,
        "ITS" = distancias_its
      )
      
      do.call(
        rbind,
        lapply(names(distancias_marcadores), function(marcador) {
          
          # Seleccionar las distancias del subconjunto
          matriz_distancias <- as.matrix(
            distancias_marcadores[[marcador]]
          )
          
          distancias <- as.dist(
            matriz_distancias[ids, ids, drop = FALSE]
          )
          
          stopifnot(
            attr(distancias, "Size") == n,
            identical(attr(distancias, "Labels"), ids)
          )
          
          # PERMANOVA individual
          modelo <- vegan::adonis2(
            distancias ~ categoria,
            data = datos,
            permutations = permutaciones
          )
          
          r2 <- modelo$R2[1]
          gl_residual <- modelo$Df[2]
          
          data.frame(
            marcador = marcador,
            variable = variable,
            n_propietarios = n,
            n_invernaderos = sum(datos$n_invernaderos),
            n_categorias = nlevels(datos$categoria),
            gl_modelo = modelo$Df[1],
            gl_residual = gl_residual,
            R2 = r2,
            R2_ajustado =
              1 - (1 - r2) * (n - 1) / gl_residual,
            pseudo_F = modelo$F[1],
            p_valor = modelo[1, "Pr(>F)"],
            row.names = NULL
          )
        })
      )
    })
  )
}

contrastes_manejo_propietarios_beta <-
  evaluar_manejo_entre_propietarios_beta(
    bray_propietarios_16s,
    bray_propietarios_its,
    subconjuntos_manejo_propietarios_beta
  )

# Corrección BH independiente para cada marcador
contrastes_manejo_propietarios_beta$p_BH <- ave(
  contrastes_manejo_propietarios_beta$p_valor,
  contrastes_manejo_propietarios_beta$marcador,
  FUN = function(p) p.adjust(p, method = "BH")
)

# Validar los resultados
stopifnot(
  nrow(contrastes_manejo_propietarios_beta) == 14,
  !anyNA(contrastes_manejo_propietarios_beta),
  all(table(
    contrastes_manejo_propietarios_beta$marcador
  ) == 7),
  all(
    contrastes_manejo_propietarios_beta$gl_modelo +
      contrastes_manejo_propietarios_beta$gl_residual ==
      contrastes_manejo_propietarios_beta$n_propietarios - 1
  ),
  all(
    contrastes_manejo_propietarios_beta$p_valor > 0 &
      contrastes_manejo_propietarios_beta$p_valor <= 1
  )
)

# Mostrar resultados ordenados por marcador y valor p
print(
  contrastes_manejo_propietarios_beta[
    order(
      contrastes_manejo_propietarios_beta$marcador,
      contrastes_manejo_propietarios_beta$p_valor
    ), ],
  row.names = FALSE
)

# 7.10. Evaluación de la dispersión multivariante
# ------------------------------------------------------------

evaluar_dispersion_manejo_beta <- function(
    distancias_16s, distancias_its, subconjuntos) {
  
  set.seed(123)
  
  do.call(
    rbind,
    lapply(names(subconjuntos), function(variable) {
      
      datos <- subconjuntos[[variable]]
      ids <- datos$Owner_id
      n <- nrow(datos)
      
      permutaciones <- permute::shuffleSet(
        n = n,
        nset = 9999,
        control = permute::how(
          within = permute::Within(type = "free")
        )
      )
      
      distancias_marcadores <- list(
        "16S" = distancias_16s,
        "ITS" = distancias_its
      )
      
      do.call(
        rbind,
        lapply(names(distancias_marcadores), function(marcador) {
          
          matriz_distancias <- as.matrix(
            distancias_marcadores[[marcador]]
          )
          
          distancias <- as.dist(
            matriz_distancias[ids, ids, drop = FALSE]
          )
          
          stopifnot(
            identical(attr(distancias, "Labels"), ids)
          )
          
          # Distancias a la mediana espacial del grupo
          modelo_dispersion <- vegan::betadisper(
            distancias,
            group = datos$categoria,
            type = "median",
            bias.adjust = TRUE
          )
          
          # Contraste por permutaciones
          contraste <- vegan::permutest(
            modelo_dispersion,
            permutations = permutaciones,
            pairwise = FALSE
          )
          
          data.frame(
            marcador = marcador,
            variable = variable,
            n_propietarios = n,
            n_categorias = nlevels(datos$categoria),
            F_dispersion = as.numeric(
              contraste$tab[1, "F"]
            ),
            p_valor = as.numeric(
              contraste$tab[1, "Pr(>F)"]
            ),
            row.names = NULL
          )
        })
      )
    })
  )
}

dispersion_manejo_propietarios_beta <-
  evaluar_dispersion_manejo_beta(
    bray_propietarios_16s,
    bray_propietarios_its,
    subconjuntos_manejo_propietarios_beta
  )

# Corrección BH por marcador
dispersion_manejo_propietarios_beta$p_BH <- ave(
  dispersion_manejo_propietarios_beta$p_valor,
  dispersion_manejo_propietarios_beta$marcador,
  FUN = function(p) p.adjust(p, method = "BH")
)

# Validar los resultados
stopifnot(
  nrow(dispersion_manejo_propietarios_beta) == 14,
  !anyNA(dispersion_manejo_propietarios_beta),
  all(is.finite(
    dispersion_manejo_propietarios_beta$F_dispersion
  )),
  all(
    dispersion_manejo_propietarios_beta$p_valor > 0 &
      dispersion_manejo_propietarios_beta$p_valor <= 1
  )
)

print(
  dispersion_manejo_propietarios_beta[
    order(
      dispersion_manejo_propietarios_beta$marcador,
      dispersion_manejo_propietarios_beta$p_valor
    ), ],
  row.names = FALSE
)

# 7.11. Integración de PERMANOVA y PERMDISP del manejo
# ------------------------------------------------------------

resultados_integrados_manejo_propietarios_beta <- merge(
  contrastes_manejo_propietarios_beta,
  dispersion_manejo_propietarios_beta,
  by = c(
    "marcador",
    "variable",
    "n_propietarios",
    "n_categorias"
  ),
  suffixes = c("_PERMANOVA", "_PERMDISP"),
  sort = FALSE
)

# Clasificación conjunta de los contrastes
resultados_integrados_manejo_propietarios_beta$
  significativa_PERMANOVA <-
  resultados_integrados_manejo_propietarios_beta$
  p_BH_PERMANOVA < 0.05

resultados_integrados_manejo_propietarios_beta$
  significativa_PERMDISP <-
  resultados_integrados_manejo_propietarios_beta$
  p_BH_PERMDISP < 0.05

# Validar los resultados integrados
stopifnot(
  nrow(resultados_integrados_manejo_propietarios_beta) == 14,
  !anyNA(resultados_integrados_manejo_propietarios_beta),
  
  !anyDuplicated(
    resultados_integrados_manejo_propietarios_beta[
      , c("marcador", "variable")
    ]
  ),
  
  sum(
    resultados_integrados_manejo_propietarios_beta$
      significativa_PERMANOVA
  ) == 5,
  
  sum(
    resultados_integrados_manejo_propietarios_beta$
      significativa_PERMDISP
  ) == 0
)

# Ordenar los resultados
resultados_integrados_manejo_propietarios_beta <-
  resultados_integrados_manejo_propietarios_beta[
    order(
      resultados_integrados_manejo_propietarios_beta$marcador,
      resultados_integrados_manejo_propietarios_beta$p_BH_PERMANOVA,
      resultados_integrados_manejo_propietarios_beta$p_valor_PERMANOVA
    ), ]

rownames(resultados_integrados_manejo_propietarios_beta) <- NULL

# Mostrar dimensiones y resultados principales
print(dim(resultados_integrados_manejo_propietarios_beta))

print(
  resultados_integrados_manejo_propietarios_beta[
    ,
    c(
      "marcador",
      "variable",
      "R2_ajustado",
      "p_BH_PERMANOVA",
      "p_BH_PERMDISP",
      "significativa_PERMANOVA",
      "significativa_PERMDISP"
    )
  ],
  row.names = FALSE
)

# 7.12. Sensibilidad del manejo frente a la métrica
# ------------------------------------------------------------

# Distancias de Hellinger entre propietarios
dist_hellinger_propietarios_16s <- dist(
  t(sqrt(asv_relativa_propietario_16s_beta)),
  method = "euclidean"
)

dist_hellinger_propietarios_its <- dist(
  t(sqrt(asv_relativa_propietario_its_beta)),
  method = "euclidean"
)

# Validar las distancias
stopifnot(
  length(dist_hellinger_propietarios_16s) == 153,
  length(dist_hellinger_propietarios_its) == 153,
  
  all(is.finite(dist_hellinger_propietarios_16s)),
  all(is.finite(dist_hellinger_propietarios_its)),
  
  identical(
    attr(dist_hellinger_propietarios_16s, "Labels"),
    ids_propietarios_beta
  ),
  
  identical(
    attr(dist_hellinger_propietarios_its, "Labels"),
    ids_propietarios_beta
  )
)

# Reutilizar la función del bloque 7.9
contrastes_manejo_hellinger_propietarios_beta <-
  evaluar_manejo_entre_propietarios_beta(
    dist_hellinger_propietarios_16s,
    dist_hellinger_propietarios_its,
    subconjuntos_manejo_propietarios_beta
  )

# Corrección BH por marcador
contrastes_manejo_hellinger_propietarios_beta$p_BH <- ave(
  contrastes_manejo_hellinger_propietarios_beta$p_valor,
  contrastes_manejo_hellinger_propietarios_beta$marcador,
  FUN = function(p) p.adjust(p, method = "BH")
)

# Validar los resultados
stopifnot(
  nrow(contrastes_manejo_hellinger_propietarios_beta) == 14,
  !anyNA(contrastes_manejo_hellinger_propietarios_beta),
  all(is.finite(
    contrastes_manejo_hellinger_propietarios_beta$R2_ajustado
  )),
  all(
    contrastes_manejo_hellinger_propietarios_beta$p_valor > 0 &
      contrastes_manejo_hellinger_propietarios_beta$p_valor <= 1
  )
)

# Mostrar los resultados
print(
  contrastes_manejo_hellinger_propietarios_beta[
    order(
      contrastes_manejo_hellinger_propietarios_beta$marcador,
      contrastes_manejo_hellinger_propietarios_beta$p_valor
    ),
    c(
      "marcador",
      "variable",
      "R2",
      "R2_ajustado",
      "pseudo_F",
      "p_valor",
      "p_BH"
    )
  ],
  row.names = FALSE
)

# 7.13. Integración de la sensibilidad frente a la métrica
# ------------------------------------------------------------

sensibilidad_manejo_beta <-
  contrastes_manejo_hellinger_propietarios_beta[
    ,
    c(
      "marcador",
      "variable",
      "R2",
      "R2_ajustado",
      "pseudo_F",
      "p_valor",
      "p_BH"
    )
  ]

names(sensibilidad_manejo_beta)[3:7] <- c(
  "R2_hellinger",
  "R2_ajustado_hellinger",
  "pseudo_F_hellinger",
  "p_hellinger",
  "p_BH_hellinger"
)

resultados_finales_manejo_propietarios_beta <- merge(
  resultados_integrados_manejo_propietarios_beta,
  sensibilidad_manejo_beta,
  by = c("marcador", "variable"),
  sort = FALSE
)

# Diferencia absoluta de R2 ajustado en puntos porcentuales
resultados_finales_manejo_propietarios_beta$
  diferencia_R2_ajustado_pp <- 100 * abs(
    resultados_finales_manejo_propietarios_beta$R2_ajustado -
      resultados_finales_manejo_propietarios_beta$R2_ajustado_hellinger
  )

# Significación con ambas métricas
resultados_finales_manejo_propietarios_beta$
  significativa_ambas_metricas <-
  resultados_finales_manejo_propietarios_beta$
  p_BH_PERMANOVA < 0.05 &
  resultados_finales_manejo_propietarios_beta$
  p_BH_hellinger < 0.05

# Validar los resultados
stopifnot(
  nrow(resultados_finales_manejo_propietarios_beta) == 14,
  !anyNA(resultados_finales_manejo_propietarios_beta),
  
  !anyDuplicated(
    resultados_finales_manejo_propietarios_beta[
      , c("marcador", "variable")
    ]
  ),
  
  sum(
    resultados_finales_manejo_propietarios_beta$
      significativa_ambas_metricas
  ) == 5,
  
  all(
    resultados_finales_manejo_propietarios_beta$
      significativa_PERMANOVA ==
      (
        resultados_finales_manejo_propietarios_beta$
          p_BH_hellinger < 0.05
      )
  )
)

print(dim(resultados_finales_manejo_propietarios_beta))

print(
  resultados_finales_manejo_propietarios_beta[
    ,
    c(
      "marcador",
      "variable",
      "diferencia_R2_ajustado_pp",
      "p_BH_PERMANOVA",
      "p_BH_hellinger",
      "significativa_ambas_metricas"
    )
  ],
  row.names = FALSE
)

# 7.14. Exportación de los resultados de manejo agrícola
# ------------------------------------------------------------

tablas_manejo_beta <- list(
  
  "beta_representatividad_manejo" =
    representatividad_manejo_beta,
  
  "beta_estimabilidad_manejo" =
    estimabilidad_manejo_beta,
  
  "beta_comparaciones_manejo_intrapropietario" =
    comparaciones_manejo_intrapropietario_beta,
  
  "beta_asociaciones_descriptivas_manejo" =
    rbind(
      asociaciones_manejo_bray_16s,
      asociaciones_manejo_bray_its
    ),
  
  "beta_representatividad_manejo_propietarios" =
    representatividad_manejo_propietarios_beta,
  
  "beta_subconjuntos_inferenciales_manejo" =
    resumen_subconjuntos_manejo_beta,
  
  "beta_resultados_finales_manejo_propietarios" =
    resultados_finales_manejo_propietarios_beta
)

archivos_manejo_beta <- file.path(
  "results",
  paste0(names(tablas_manejo_beta), ".csv")
)

# Exportar las tablas
for (i in seq_along(tablas_manejo_beta)) {
  
  write.csv(
    tablas_manejo_beta[[i]],
    archivos_manejo_beta[i],
    row.names = FALSE
  )
}

# Validar los archivos exportados
stopifnot(
  length(archivos_manejo_beta) == 7,
  all(file.exists(archivos_manejo_beta)),
  all(file.info(archivos_manejo_beta)$size > 0)
)

print(
  data.frame(
    archivo = archivos_manejo_beta,
    filas = vapply(
      tablas_manejo_beta,
      nrow,
      FUN.VALUE = integer(1)
    ),
    existe = file.exists(archivos_manejo_beta),
    bytes = file.info(archivos_manejo_beta)$size,
    row.names = NULL
  ),
  row.names = FALSE
)

# 7.15. PCoA de las asociaciones significativas de manejo
# ------------------------------------------------------------

# Seleccionar las asociaciones significativas con ambas métricas
seleccion_pcoa_manejo_beta <-
  resultados_finales_manejo_propietarios_beta[
    resultados_finales_manejo_propietarios_beta$
      significativa_ambas_metricas, ]

# Calcular las ordenaciones específicas
pcoa_manejo_beta <- setNames(
  lapply(
    seq_len(nrow(seleccion_pcoa_manejo_beta)),
    function(i) {
      
      marcador <- seleccion_pcoa_manejo_beta$marcador[i]
      variable <- seleccion_pcoa_manejo_beta$variable[i]
      
      datos <-
        subconjuntos_manejo_propietarios_beta[[variable]]
      
      ids <- datos$Owner_id
      
      distancias <- if (marcador == "16S") {
        bray_propietarios_16s
      } else {
        bray_propietarios_its
      }
      
      distancias_subconjunto <- as.dist(
        as.matrix(distancias)[ids, ids, drop = FALSE]
      )
      
      stopifnot(
        identical(
          attr(distancias_subconjunto, "Labels"),
          ids
        )
      )
      
      vegan::wcmdscale(
        distancias_subconjunto,
        k = 2,
        eig = TRUE,
        add = FALSE
      )
    }
  ),
  paste(
    seleccion_pcoa_manejo_beta$marcador,
    seleccion_pcoa_manejo_beta$variable,
    sep = "__"
  )
)

# Evaluar los valores propios de cada ordenación
resumen_pcoa_manejo_beta <- do.call(
  rbind,
  lapply(names(pcoa_manejo_beta), function(id) {
    
    modelo <- pcoa_manejo_beta[[id]]
    valores <- modelo$eig
    
    positivos <- valores[valores > 1e-10]
    
    data.frame(
      ordenacion = id,
      n_propietarios = nrow(modelo$points),
      valores_positivos = sum(valores > 1e-10),
      valores_negativos = sum(valores < -1e-10),
      PCoA1_pct = 100 * positivos[1] / sum(positivos),
      PCoA2_pct = 100 * positivos[2] / sum(positivos),
      acumulado_pct =
        100 * sum(positivos[1:2]) / sum(positivos),
      row.names = NULL
    )
  })
)

# Validar las ordenaciones
stopifnot(
  length(pcoa_manejo_beta) == 5,
  nrow(resumen_pcoa_manejo_beta) == 5,
  !anyNA(resumen_pcoa_manejo_beta),
  all(resumen_pcoa_manejo_beta$valores_positivos >= 2),
  all(resumen_pcoa_manejo_beta$acumulado_pct <= 100)
)

print(
  resumen_pcoa_manejo_beta,
  row.names = FALSE
)

# 7.16. Preparación de coordenadas y metadatos gráficos
# ------------------------------------------------------------

datos_pcoa_manejo_beta <- do.call(
  rbind,
  lapply(
    seq_len(nrow(seleccion_pcoa_manejo_beta)),
    function(i) {
      
      resultado <- seleccion_pcoa_manejo_beta[i, ]
      
      marcador <- resultado$marcador
      variable <- resultado$variable
      
      id <- paste(marcador, variable, sep = "__")
      
      coordenadas <- pcoa_manejo_beta[[id]]$points
      
      datos <-
        subconjuntos_manejo_propietarios_beta[[variable]]
      
      resumen <- resumen_pcoa_manejo_beta[
        resumen_pcoa_manejo_beta$ordenacion == id, ]
      
      # Comprobar la correspondencia de propietarios
      stopifnot(
        identical(
          rownames(coordenadas),
          datos$Owner_id
        )
      )
      
      data.frame(
        ordenacion = id,
        marcador = marcador,
        variable = variable,
        Owner_id = datos$Owner_id,
        categoria = as.character(datos$categoria),
        n_invernaderos = datos$n_invernaderos,
        PCoA1 = coordenadas[, 1],
        PCoA2 = coordenadas[, 2],
        PCoA1_pct = resumen$PCoA1_pct,
        PCoA2_pct = resumen$PCoA2_pct,
        R2 = resultado$R2,
        R2_ajustado = resultado$R2_ajustado,
        p_BH = resultado$p_BH_PERMANOVA,
        row.names = NULL
      )
    }
  )
)

# Validar los datos gráficos
stopifnot(
  nrow(datos_pcoa_manejo_beta) == 83,
  ncol(datos_pcoa_manejo_beta) == 13,
  !anyNA(datos_pcoa_manejo_beta),
  
  !anyDuplicated(
    datos_pcoa_manejo_beta[
      , c("ordenacion", "Owner_id")
    ]
  ),
  
  all(is.finite(datos_pcoa_manejo_beta$PCoA1)),
  all(is.finite(datos_pcoa_manejo_beta$PCoA2)),
  all(datos_pcoa_manejo_beta$p_BH < 0.05)
)

# Comprobar dimensiones y distribución de los puntos
print(dim(datos_pcoa_manejo_beta))

print(
  table(datos_pcoa_manejo_beta$ordenacion)
)

# 7.17. Figura PCoA del manejo agrícola en 16S
# ------------------------------------------------------------

# Paleta de colores accesible
paleta_manejo_beta <- c(
  "#0072B2",
  "#E69F00",
  "#009E73",
  "#CC79A7",
  "#D55E00"
)

# Función común para representar las ordenaciones
crear_figura_pcoa_manejo_beta <- function(
    marcador, variable, titulo) {
  
  datos <- datos_pcoa_manejo_beta[
    datos_pcoa_manejo_beta$marcador == marcador &
      datos_pcoa_manejo_beta$variable == variable, ]
  
  datos$categoria <- factor(datos$categoria)
  
  colores <- setNames(
    paleta_manejo_beta[
      seq_len(nlevels(datos$categoria))
    ],
    levels(datos$categoria)
  )
  
  subtitulo <- sprintf(
    "R² = %.2f %% | R² ajustado = %.2f %%\np BH = %.4f | n = %d",
    100 * datos$R2[1],
    100 * datos$R2_ajustado[1],
    datos$p_BH[1],
    nrow(datos)
  )
  
  ggplot(
    datos,
    aes(x = PCoA1, y = PCoA2, color = categoria)
  ) +
    
    geom_hline(
      yintercept = 0,
      linetype = "dashed",
      color = "grey75",
      linewidth = 0.4
    ) +
    
    geom_vline(
      xintercept = 0,
      linetype = "dashed",
      color = "grey75",
      linewidth = 0.4
    ) +
    
    geom_point(size = 3.5) +
    
    ggrepel::geom_text_repel(
      aes(label = Owner_id),
      size = 3,
      seed = 123,
      max.overlaps = Inf,
      show.legend = FALSE
    ) +
    
    scale_color_manual(values = colores) +
    
    coord_equal() +
    
    labs(
      title = titulo,
      subtitle = subtitulo,
      x = sprintf(
        "PCoA 1 (%.2f %%)",
        datos$PCoA1_pct[1]
      ),
      y = sprintf(
        "PCoA 2 (%.2f %%)",
        datos$PCoA2_pct[1]
      ),
      color = NULL
    ) +
    
    guides(
      color = guide_legend(nrow = 2, byrow = TRUE)
    ) +
    
    theme_bw(base_size = 12) +
    
    theme(
      panel.grid = element_blank(),
      plot.title = element_text(
        face = "bold",
        size = 13
      ),
      plot.subtitle = element_text(size = 10),
      legend.position = "bottom",
      legend.text = element_text(size = 9),
      plot.tag = element_text(
        face = "bold",
        size = 15
      )
    )
}

# Panel A: cultivo
figura_pcoa_crop_16s <-
  crear_figura_pcoa_manejo_beta(
    "16S",
    "Crop",
    "Cultivo"
  )

# Panel B: forma de fertilización orgánica
figura_pcoa_fertilizacion_16s <-
  crear_figura_pcoa_manejo_beta(
    "16S",
    "How_organic_fertilizers",
    "Forma de fertilización orgánica"
  )

# Combinar los dos paneles
figura_pcoa_manejo_16s <- patchwork::wrap_plots(
  figura_pcoa_crop_16s,
  figura_pcoa_fertilizacion_16s,
  ncol = 2
) +
  
  patchwork::plot_annotation(
    title = "Comunidades procariotas (16S)",
    tag_levels = "A",
    theme = theme(
      plot.title = element_text(
        face = "bold",
        size = 16,
        hjust = 0.5
      )
    )
  )

# Visualizar la figura
print(figura_pcoa_manejo_16s)

# 7.18. Figura PCoA del manejo agrícola en ITS
# ------------------------------------------------------------

# Panel A: restos de cultivo
figura_pcoa_residuos_its <-
  crear_figura_pcoa_manejo_beta(
    "ITS",
    "Crop_residues",
    "Restos de cultivo"
  )

# Panel B: forma de fertilización orgánica
figura_pcoa_fertilizacion_its <-
  crear_figura_pcoa_manejo_beta(
    "ITS",
    "How_organic_fertilizers",
    "Forma de fertilización orgánica"
  )

# Panel C: localización de fertilización orgánica
figura_pcoa_localizacion_its <-
  crear_figura_pcoa_manejo_beta(
    "ITS",
    "Where_Organic_fertilizers",
    "Localización de fertilización orgánica"
  )

# Combinar los tres paneles
figura_pcoa_manejo_its <- patchwork::wrap_plots(
  figura_pcoa_residuos_its,
  figura_pcoa_fertilizacion_its,
  figura_pcoa_localizacion_its,
  ncol = 3
) +
  
  patchwork::plot_annotation(
    title = "Comunidades fúngicas (ITS)",
    tag_levels = "A",
    theme = theme(
      plot.title = element_text(
        face = "bold",
        size = 16,
        hjust = 0.5
      )
    )
  )

# Visualizar la figura
print(figura_pcoa_manejo_its)

# 7.18.1. Ajuste gráfico de la figura ITS
# ------------------------------------------------------------

figura_pcoa_residuos_its <-
  figura_pcoa_residuos_its +
  labs(title = "Restos de cultivo\n") +
  guides(color = guide_legend(nrow = 2))

figura_pcoa_fertilizacion_its <-
  figura_pcoa_fertilizacion_its +
  labs(title = "Forma de\nfertilización orgánica") +
  guides(color = guide_legend(nrow = 3))

figura_pcoa_localizacion_its <-
  figura_pcoa_localizacion_its +
  labs(title = "Localización de\nfertilización orgánica") +
  guides(color = guide_legend(nrow = 2))

figura_pcoa_manejo_its <- (
  patchwork::wrap_plots(
    figura_pcoa_residuos_its,
    figura_pcoa_fertilizacion_its,
    figura_pcoa_localizacion_its,
    ncol = 3
  ) +
    
    patchwork::plot_annotation(
      title = "Comunidades fúngicas (ITS)",
      tag_levels = "A",
      theme = theme(
        plot.title = element_text(
          face = "bold",
          size = 16,
          hjust = 0.5
        )
      )
    )
) &
  
  theme(
    plot.title = element_text(size = 11),
    plot.subtitle = element_text(size = 8),
    legend.text = element_text(size = 8),
    axis.title = element_text(size = 10),
    axis.text = element_text(size = 9)
  )

print(figura_pcoa_manejo_its)

# 7.19. Exportación de las figuras PCoA de manejo
# ------------------------------------------------------------

# Comunidades procariotas (16S)

ggsave(
  filename = "results/figures/pcoa_manejo_16s.pdf",
  plot = figura_pcoa_manejo_16s,
  device = grDevices::cairo_pdf,
  width = 32,
  height = 18,
  units = "cm",
  bg = "white"
)

ggsave(
  filename = "results/figures/pcoa_manejo_16s.png",
  plot = figura_pcoa_manejo_16s,
  width = 32,
  height = 18,
  units = "cm",
  dpi = 600,
  bg = "white"
)

# Comunidades fúngicas (ITS)

ggsave(
  filename = "results/figures/pcoa_manejo_its.pdf",
  plot = figura_pcoa_manejo_its,
  device = grDevices::cairo_pdf,
  width = 42,
  height = 18,
  units = "cm",
  bg = "white"
)

ggsave(
  filename = "results/figures/pcoa_manejo_its.png",
  plot = figura_pcoa_manejo_its,
  width = 42,
  height = 18,
  units = "cm",
  dpi = 600,
  bg = "white"
)

# Comprobar los archivos exportados

archivos_figuras_manejo_beta <- c(
  "results/figures/pcoa_manejo_16s.pdf",
  "results/figures/pcoa_manejo_16s.png",
  "results/figures/pcoa_manejo_its.pdf",
  "results/figures/pcoa_manejo_its.png"
)

stopifnot(
  all(file.exists(archivos_figuras_manejo_beta)),
  all(file.info(archivos_figuras_manejo_beta)$size > 0)
)

print(
  data.frame(
    archivo = archivos_figuras_manejo_beta,
    existe = file.exists(archivos_figuras_manejo_beta),
    bytes = file.info(archivos_figuras_manejo_beta)$size
  ),
  row.names = FALSE
)

# ============================================================
# 8. INTEGRACIÓN GENERAL DE LOS RESULTADOS DE DIVERSIDAD BETA
# ============================================================

# 8.1. Balance general de los contrastes inferenciales
# ------------------------------------------------------------

resumir_contrastes_beta <- function(
    resultados, apartado, estrategia) {
  
  do.call(
    rbind,
    lapply(c("16S", "ITS"), function(marcador) {
      
      datos <- resultados[
        resultados$marcador == marcador, ]
      
      data.frame(
        apartado = apartado,
        estrategia = estrategia,
        marcador = marcador,
        n_contrastes = nrow(datos),
        n_significativos_nominales =
          sum(datos$p_valor < 0.05),
        n_significativos_BH =
          sum(datos$p_BH < 0.05),
        p_minimo = min(datos$p_valor),
        p_BH_minimo = min(datos$p_BH),
        row.names = NULL
      )
    })
  )
}

balance_general_contrastes_beta <- rbind(
  
  resumir_contrastes_beta(
    rbind(
      contrastes_edaficos_bray_16s,
      contrastes_edaficos_bray_its
    ),
    "Edafico",
    "Bray_intrapropietario"
  ),
  
  resumir_contrastes_beta(
    rbind(
      contrastes_edaficos_hellinger_16s,
      contrastes_edaficos_hellinger_its
    ),
    "Edafico",
    "Hellinger_intrapropietario"
  ),
  
  resumir_contrastes_beta(
    rbind(
      sensibilidad_edafica_bray_16s,
      sensibilidad_edafica_bray_its
    ),
    "Edafico",
    "Bray_ajustado_profundidad"
  ),
  
  resumir_contrastes_beta(
    rbind(
      contrastes_edaficos_propietarios_16s,
      contrastes_edaficos_propietarios_its
    ),
    "Edafico",
    "Bray_entre_propietarios"
  ),
  
  resumir_contrastes_beta(
    contrastes_manejo_propietarios_beta,
    "Manejo",
    "Bray_PERMANOVA"
  ),
  
  resumir_contrastes_beta(
    contrastes_manejo_hellinger_propietarios_beta,
    "Manejo",
    "Hellinger_PERMANOVA"
  ),
  
  resumir_contrastes_beta(
    dispersion_manejo_propietarios_beta,
    "Manejo",
    "Bray_PERMDISP"
  )
)

# Validar el balance general

stopifnot(
  nrow(balance_general_contrastes_beta) == 14,
  !anyNA(balance_general_contrastes_beta),
  
  sum(
    balance_general_contrastes_beta$n_contrastes
  ) == 178,
  
  sum(
    balance_general_contrastes_beta$n_significativos_BH
  ) == 10
)

print(
  balance_general_contrastes_beta,
  row.names = FALSE
)

# 8.2. Resumen general de diversidad beta por marcador
# ------------------------------------------------------------

resumen_general_beta <- data.frame(
  
  marcador = c("16S", "ITS"),
  
  n_muestras = nrow(soil),
  
  n_invernaderos = nrow(metadatos_invernaderos_beta),
  
  n_propietarios = length(ids_propietarios_beta),
  
  n_ASV = c(
    nrow(asv_16s_beta),
    nrow(asv_its_beta)
  ),
  
  n_distancias_invernaderos = c(
    length(bray_invernaderos_16s),
    length(bray_invernaderos_its)
  ),
  
  bray_media = c(
    mean(bray_invernaderos_16s),
    mean(bray_invernaderos_its)
  ),
  
  bray_mediana = c(
    median(bray_invernaderos_16s),
    median(bray_invernaderos_its)
  ),
  
  concordancia_bray_hellinger = c(
    cor(
      as.vector(bray_invernaderos_16s),
      as.vector(dist_hellinger_invernaderos_16s),
      method = "spearman"
    ),
    cor(
      as.vector(bray_invernaderos_its),
      as.vector(dist_hellinger_invernaderos_its),
      method = "spearman"
    )
  ),
  
  PCoA_acumulado_pct = c(
    100 * sum(pcoa_bray_16s$eig[1:2]) /
      sum(pcoa_bray_16s$eig),
    100 * sum(pcoa_bray_its$eig[1:2]) /
      sum(pcoa_bray_its$eig)
  ),
  
  R2_ajustado_metodologico = c(
    r2_metodologico_16s$adj.r.squared,
    r2_metodologico_its$adj.r.squared
  ),
  
  n_variables_edaficas = length(variables_edaficas_beta),
  
  n_variables_edaficas_significativas = c(
    sum(
      resultados_integrados_edaficos_beta$marcador == "16S" &
        resultados_integrados_edaficos_beta$
        n_estrategias_significativas_BH > 0
    ),
    sum(
      resultados_integrados_edaficos_beta$marcador == "ITS" &
        resultados_integrados_edaficos_beta$
        n_estrategias_significativas_BH > 0
    )
  ),
  
  n_variables_manejo = length(variables_manejo_beta),
  
  n_variables_manejo_contrastadas =
    length(variables_manejo_inferencial_beta),
  
  n_asociaciones_manejo_consistentes = c(
    sum(
      resultados_finales_manejo_propietarios_beta$
        marcador == "16S" &
        resultados_finales_manejo_propietarios_beta$
        significativa_ambas_metricas
    ),
    sum(
      resultados_finales_manejo_propietarios_beta$
        marcador == "ITS" &
        resultados_finales_manejo_propietarios_beta$
        significativa_ambas_metricas
    )
  )
)

# Validar el resumen general

stopifnot(
  nrow(resumen_general_beta) == 2,
  ncol(resumen_general_beta) == 16,
  !anyNA(resumen_general_beta),
  all(resumen_general_beta$n_muestras == 74),
  all(resumen_general_beta$n_invernaderos == 26),
  all(resumen_general_beta$n_propietarios == 18),
  all(resumen_general_beta$n_distancias_invernaderos == 325),
  all(resumen_general_beta$n_variables_edaficas_significativas == 0),
  sum(resumen_general_beta$n_asociaciones_manejo_consistentes) == 5
)

print(t(resumen_general_beta), quote = FALSE)

# 8.3. Exportación de las tablas finales de diversidad beta
# ------------------------------------------------------------

tablas_finales_beta <- list(
  
  beta_balance_general_contrastes =
    balance_general_contrastes_beta,
  
  beta_resumen_general =
    resumen_general_beta,
  
  beta_concordancia_metricas =
    concordancia_metricas_beta,
  
  beta_evaluacion_pcoa_bray =
    evaluacion_pcoa_bray,
  
  beta_coordenadas_pcoa_invernaderos =
    rbind(
      datos_pcoa_bray_16s,
      datos_pcoa_bray_its
    ),
  
  beta_factores_metodologicos =
    resumen_r2_metodologico_beta,
  
  beta_estructura_propietario =
    resumen_propietario_beta,
  
  beta_variabilidad_edafica_intrapropietario =
    variabilidad_edafica_propietario_beta,
  
  beta_resumen_pcoa_manejo =
    resumen_pcoa_manejo_beta,
  
  beta_coordenadas_pcoa_manejo =
    datos_pcoa_manejo_beta
)

archivos_finales_beta <- file.path(
  "results",
  paste0(names(tablas_finales_beta), ".csv")
)

for (i in seq_along(tablas_finales_beta)) {
  
  write.csv(
    tablas_finales_beta[[i]],
    archivos_finales_beta[i],
    row.names = FALSE
  )
}

# Validar los archivos exportados

stopifnot(
  length(archivos_finales_beta) == 10,
  all(file.exists(archivos_finales_beta)),
  all(file.info(archivos_finales_beta)$size > 0)
)

print(
  data.frame(
    archivo = archivos_finales_beta,
    filas = vapply(
      tablas_finales_beta,
      nrow,
      FUN.VALUE = integer(1)
    ),
    existe = file.exists(archivos_finales_beta),
    bytes = file.info(archivos_finales_beta)$size,
    row.names = NULL
  ),
  row.names = FALSE
)
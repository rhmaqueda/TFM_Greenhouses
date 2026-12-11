# ============================================================
# 08. ANALISIS DE ABUNDANCIA DIFERENCIAL
# ============================================================
# Proyecto: TFM_Greenhouses
#
# Objetivo:
# Identificar familias y filos microbianos asociados a las
# practicas de manejo significativas en diversidad beta.
#
# Decisiones metodologicas:
# - Marcadores: 16S e ITS.
# - Nivel principal: familia.
# - Nivel complementario: filo.
# - Unidad de analisis: invernadero.
# - Unidad de permutacion: propietario.
# - Subconjuntos: los definidos en diversidad beta.
# - Prevalencia minima: 20 %.
# - Abundancia relativa media minima: 0.1 %.
# - Presencia en al menos tres propietarios.
# - Exclusión del contraste de taxones no clasificados.
# - Reemplazo multiplicativo de ceros.
# - Transformacion composicional CLR.
# - Hasta 9999 permutaciones agrupadas por propietario.
# - Correccion Benjamini-Hochberg por bloque y nivel.
# - Analisis de sensibilidad metodologica.
#
# Asociaciones seleccionadas:
# 16S: Crop
# 16S: How_organic_fertilizers
# ITS: Crop_residues
# ITS: How_organic_fertilizers
# ITS: Where_Organic_fertilizers
#
# Caracter exploratorio y dirigido.
# Metodo estadistico pendiente de validacion.
# Sin interpretacion causal ni comparaciones post hoc.
# ============================================================

# ============================================================
# 1. CARGA DE PAQUETES E IMPORTACION DE DATOS
# ============================================================

# 1.1. Carga de paquetes

library(readxl)
library(vegan)
library(permute)
library(ggplot2)
library(clubSandwich)

# 1.2. Importacion de datos originales

asv_16s_ad <- read.delim(
  "data/raw/feature_table.tsv",
  skip = 1,
  row.names = 1,
  check.names = FALSE,
  comment.char = "",
  quote = ""
)

asv_its_ad <- read.delim(
  "data/raw/feature-table_ITS.tsv",
  skip = 1,
  row.names = 1,
  check.names = FALSE,
  comment.char = "",
  quote = ""
)

metadata_ad <- readxl::read_excel(
  "data/raw/20261008_MetadataINV.xlsx",
  sheet = "Ready"
)

# Comprobacion de dimensiones

dim(asv_16s_ad)
dim(asv_its_ad)
dim(metadata_ad)

# 1.3. Identificacion de las muestras de suelo

table(metadata_ad$Sampling, useNA = "ifany")

# 1.4. Seleccion de suelo y normalizacion de identificadores

soil_ad <- metadata_ad[metadata_ad$Sampling == "Soil", ]

soil_ad$Code <- sub("-(16S|ITS2)$", "", soil_ad$Code)

colnames(asv_16s_ad) <- sub(
  "-(16S|ITS2)$", "", colnames(asv_16s_ad)
)

colnames(asv_its_ad) <- sub(
  "-(16S|ITS2)$", "", colnames(asv_its_ad)
)

# Comprobaciones

dim(soil_ad)

anyDuplicated(soil_ad$Code)
anyDuplicated(colnames(asv_16s_ad))
anyDuplicated(colnames(asv_its_ad))

all(soil_ad$Code %in% colnames(asv_16s_ad))
all(soil_ad$Code %in% colnames(asv_its_ad))

# 1.5. Seleccion de las tablas de abundancia de suelo

asv_16s_soil_ad <- asv_16s_ad[, soil_ad$Code, drop = FALSE]
asv_its_soil_ad <- asv_its_ad[, soil_ad$Code, drop = FALSE]

# Eliminacion de ASV sin presencia en suelo

asv_16s_soil_ad <- asv_16s_soil_ad[
  rowSums(asv_16s_soil_ad) > 0, , drop = FALSE
]

asv_its_soil_ad <- asv_its_soil_ad[
  rowSums(asv_its_soil_ad) > 0, , drop = FALSE
]

# Comprobaciones

dim(asv_16s_soil_ad)
dim(asv_its_soil_ad)

sum(asv_16s_soil_ad)
sum(asv_its_soil_ad)

identical(colnames(asv_16s_soil_ad), soil_ad$Code)
identical(colnames(asv_its_soil_ad), soil_ad$Code)

# 1.6. Identificacion de la estructura jerarquica

soil_ad$ID_invernadero <- paste(
  soil_ad$Owner_id,
  soil_ad$Greenhouse_id,
  sep = "__"
)

# Comprobaciones

sum(is.na(soil_ad$Owner_id))
sum(is.na(soil_ad$Greenhouse_id))

length(unique(soil_ad$ID_invernadero))
length(unique(soil_ad$Owner_id))

table(table(soil_ad$ID_invernadero))

# ============================================================
# 2. FILTRADO Y AGREGACION TAXONOMICA
# ============================================================

# 2.1. Importacion de las tablas taxonomicas

taxonomia_16s_ad <- read.delim(
  "data/raw/taxonomy.tsv",
  check.names = FALSE,
  comment.char = "",
  quote = ""
)

taxonomia_its_ad <- read.delim(
  "data/raw/taxonomy_ITS.tsv",
  check.names = FALSE,
  comment.char = "",
  quote = ""
)

# Comprobaciones

dim(taxonomia_16s_ad)
dim(taxonomia_its_ad)

colnames(taxonomia_16s_ad)
colnames(taxonomia_its_ad)

# 2.2. Correspondencia entre ASV y taxonomia

stopifnot(
  anyDuplicated(taxonomia_16s_ad$`Feature ID`) == 0,
  anyDuplicated(taxonomia_its_ad$`Feature ID`) == 0
)

indices_tax_16s_ad <- match(
  rownames(asv_16s_soil_ad),
  taxonomia_16s_ad$`Feature ID`
)

indices_tax_its_ad <- match(
  rownames(asv_its_soil_ad),
  taxonomia_its_ad$`Feature ID`
)

stopifnot(
  !anyNA(indices_tax_16s_ad),
  !anyNA(indices_tax_its_ad)
)

taxonomia_16s_soil_ad <- taxonomia_16s_ad[
  indices_tax_16s_ad, , drop = FALSE
]

taxonomia_its_soil_ad <- taxonomia_its_ad[
  indices_tax_its_ad, , drop = FALSE
]

# Comprobaciones

dim(taxonomia_16s_soil_ad)
dim(taxonomia_its_soil_ad)

identical(
  rownames(asv_16s_soil_ad),
  taxonomia_16s_soil_ad$`Feature ID`
)

identical(
  rownames(asv_its_soil_ad),
  taxonomia_its_soil_ad$`Feature ID`
)

# 2.3. Identificacion de dominios y reinos taxonomicos

extraer_nivel_taxonomico_ad <- function(taxonomia, prefijo) {
  
  vapply(
    strsplit(as.character(taxonomia), ";", fixed = TRUE),
    function(x) {
      
      x <- trimws(x)
      nivel <- x[startsWith(x, prefijo)]
      
      if (length(nivel) != 1L) {
        return(NA_character_)
      }
      
      valor <- trimws(substring(nivel, nchar(prefijo) + 1L))
      
      if (is.na(valor) || !nzchar(valor)) {
        return(NA_character_)
      }
      
      valor
    },
    FUN.VALUE = character(1)
  )
}

dominio_16s_ad <- extraer_nivel_taxonomico_ad(
  taxonomia_16s_soil_ad$Taxon,
  "d__"
)

reino_its_ad <- extraer_nivel_taxonomico_ad(
  taxonomia_its_soil_ad$Taxon,
  "k__"
)

# Comprobaciones

table(dominio_16s_ad, useNA = "ifany")
table(reino_its_ad, useNA = "ifany")

# 2.4. Identificacion de cloroplastos y mitocondrias

cloroplastos_16s_ad <- grepl(
  "chloroplast",
  taxonomia_16s_soil_ad$Taxon,
  ignore.case = TRUE
)

mitocondrias_16s_ad <- grepl(
  "mitochondri",
  taxonomia_16s_soil_ad$Taxon,
  ignore.case = TRUE
)

# Comprobaciones

sum(cloroplastos_16s_ad)
sum(mitocondrias_16s_ad)

sum(asv_16s_soil_ad[
  cloroplastos_16s_ad | mitocondrias_16s_ad,
  , drop = FALSE
])

# 2.5. Aplicacion del filtrado taxonomico definitivo

conservar_16s_ad <- (
  dominio_16s_ad %in% c("Bacteria", "Archaea") &
    !cloroplastos_16s_ad &
    !mitocondrias_16s_ad
)

conservar_its_ad <- reino_its_ad %in% "Fungi"

asv_16s_filtrada_ad <- asv_16s_soil_ad[
  conservar_16s_ad, , drop = FALSE
]

asv_its_filtrada_ad <- asv_its_soil_ad[
  conservar_its_ad, , drop = FALSE
]

taxonomia_16s_filtrada_ad <- taxonomia_16s_soil_ad[
  conservar_16s_ad, , drop = FALSE
]

taxonomia_its_filtrada_ad <- taxonomia_its_soil_ad[
  conservar_its_ad, , drop = FALSE
]

# Comprobaciones

dim(asv_16s_filtrada_ad)
dim(asv_its_filtrada_ad)

sum(asv_16s_filtrada_ad)
sum(asv_its_filtrada_ad)

identical(
  rownames(asv_16s_filtrada_ad),
  taxonomia_16s_filtrada_ad$`Feature ID`
)

identical(
  rownames(asv_its_filtrada_ad),
  taxonomia_its_filtrada_ad$`Feature ID`
)

# 2.6. Extraccion de las asignaciones de filo y familia

filo_16s_ad <- extraer_nivel_taxonomico_ad(
  taxonomia_16s_filtrada_ad$Taxon,
  "p__"
)

familia_16s_ad <- extraer_nivel_taxonomico_ad(
  taxonomia_16s_filtrada_ad$Taxon,
  "f__"
)

filo_its_ad <- extraer_nivel_taxonomico_ad(
  taxonomia_its_filtrada_ad$Taxon,
  "p__"
)

familia_its_ad <- extraer_nivel_taxonomico_ad(
  taxonomia_its_filtrada_ad$Taxon,
  "f__"
)

# Comprobaciones

resumen_extraccion_taxonomica_ad <- data.frame(
  marcador = c("16S", "16S", "ITS", "ITS"),
  nivel = c("Filo", "Familia", "Filo", "Familia"),
  n_ASV = c(
    length(filo_16s_ad),
    length(familia_16s_ad),
    length(filo_its_ad),
    length(familia_its_ad)
  ),
  n_asignaciones_no_NA = c(
    sum(!is.na(filo_16s_ad)),
    sum(!is.na(familia_16s_ad)),
    sum(!is.na(filo_its_ad)),
    sum(!is.na(familia_its_ad))
  ),
  n_asignaciones_NA = c(
    sum(is.na(filo_16s_ad)),
    sum(is.na(familia_16s_ad)),
    sum(is.na(filo_its_ad)),
    sum(is.na(familia_its_ad))
  )
)

print(resumen_extraccion_taxonomica_ad)

# 2.7. Identificacion de asignaciones no informativas

identificar_etiquetas_genericas_ad <- function(x) {
  
  etiquetas <- x[
    !is.na(x) &
      grepl(
        "uncultur|unclassif|unidentif|unknown|unassign|incertae|metagenom|norank|no_rank|ambiguous",
        x,
        ignore.case = TRUE
      )
  ]
  
  sort(table(etiquetas), decreasing = TRUE)
}

# Comprobaciones

identificar_etiquetas_genericas_ad(filo_16s_ad)
identificar_etiquetas_genericas_ad(familia_16s_ad)

identificar_etiquetas_genericas_ad(filo_its_ad)
identificar_etiquetas_genericas_ad(familia_its_ad)

# 2.8. Definicion de asignaciones taxonomicas informativas

es_informativa_ad <- function(x) {
  
  !is.na(x) &
    nzchar(trimws(x)) &
    !grepl(
      "uncultur|unclassif|unidentif|unknown|unassign|incertae|metagenom|environmental|uncharacter",
      x,
      ignore.case = TRUE
    )
}

filo_informativo_16s_ad <- es_informativa_ad(filo_16s_ad)
familia_informativa_16s_ad <- es_informativa_ad(familia_16s_ad)

filo_informativo_its_ad <- es_informativa_ad(filo_its_ad)
familia_informativa_its_ad <- es_informativa_ad(familia_its_ad)

# Comprobaciones

resumen_taxonomia_informativa_ad <- data.frame(
  marcador = c("16S", "16S", "ITS", "ITS"),
  nivel = c("Filo", "Familia", "Filo", "Familia"),
  n_ASV = c(22886, 22886, 5575, 5575),
  n_informativas = c(
    sum(filo_informativo_16s_ad),
    sum(familia_informativa_16s_ad),
    sum(filo_informativo_its_ad),
    sum(familia_informativa_its_ad)
  )
)

resumen_taxonomia_informativa_ad$n_no_informativas <-
  resumen_taxonomia_informativa_ad$n_ASV -
  resumen_taxonomia_informativa_ad$n_informativas

resumen_taxonomia_informativa_ad$pct_informativas <-
  round(
    100 * resumen_taxonomia_informativa_ad$n_informativas /
      resumen_taxonomia_informativa_ad$n_ASV,
    2
  )

print(resumen_taxonomia_informativa_ad)

# 2.9. Extraccion de niveles superiores para identificar linajes

clase_16s_ad <- extraer_nivel_taxonomico_ad(
  taxonomia_16s_filtrada_ad$Taxon,
  "c__"
)

orden_16s_ad <- extraer_nivel_taxonomico_ad(
  taxonomia_16s_filtrada_ad$Taxon,
  "o__"
)

clase_its_ad <- extraer_nivel_taxonomico_ad(
  taxonomia_its_filtrada_ad$Taxon,
  "c__"
)

orden_its_ad <- extraer_nivel_taxonomico_ad(
  taxonomia_its_filtrada_ad$Taxon,
  "o__"
)

# Comprobaciones

print(data.frame(
  marcador = c("16S", "16S", "ITS", "ITS"),
  nivel = c("Clase", "Orden", "Clase", "Orden"),
  n_ASV = c(
    length(clase_16s_ad),
    length(orden_16s_ad),
    length(clase_its_ad),
    length(orden_its_ad)
  ),
  n_informativas = c(
    sum(es_informativa_ad(clase_16s_ad)),
    sum(es_informativa_ad(orden_16s_ad)),
    sum(es_informativa_ad(clase_its_ad)),
    sum(es_informativa_ad(orden_its_ad))
  )
))

# 2.10. Construccion de las tablas de linajes taxonomicos

linajes_16s_ad <- data.frame(
  ASV = rownames(asv_16s_filtrada_ad),
  Dominio = dominio_16s_ad[conservar_16s_ad],
  Filo = filo_16s_ad,
  Clase = clase_16s_ad,
  Orden = orden_16s_ad,
  Familia = familia_16s_ad,
  stringsAsFactors = FALSE
)

linajes_its_ad <- data.frame(
  ASV = rownames(asv_its_filtrada_ad),
  Reino = reino_its_ad[conservar_its_ad],
  Filo = filo_its_ad,
  Clase = clase_its_ad,
  Orden = orden_its_ad,
  Familia = familia_its_ad,
  stringsAsFactors = FALSE
)

# Comprobaciones

dim(linajes_16s_ad)
dim(linajes_its_ad)

identical(
  linajes_16s_ad$ASV,
  rownames(asv_16s_filtrada_ad)
)

identical(
  linajes_its_ad$ASV,
  rownames(asv_its_filtrada_ad)
)

# 2.11. Normalizacion de los linajes informativos

normalizar_linajes_ad <- function(tabla) {
  
  resultado <- tabla
  
  niveles <- setdiff(names(resultado), "ASV")
  
  for (nivel in niveles) {
    
    valores <- resultado[[nivel]]
    
    valores[!es_informativa_ad(valores)] <- NA_character_
    
    resultado[[nivel]] <- valores
  }
  
  resultado
}

linajes_informativos_16s_ad <- normalizar_linajes_ad(
  linajes_16s_ad
)

linajes_informativos_its_ad <- normalizar_linajes_ad(
  linajes_its_ad
)

# Comprobaciones

colSums(!is.na(linajes_informativos_16s_ad))
colSums(!is.na(linajes_informativos_its_ad))

identical(
  linajes_informativos_16s_ad$ASV,
  rownames(asv_16s_filtrada_ad)
)

identical(
  linajes_informativos_its_ad$ASV,
  rownames(asv_its_filtrada_ad)
)

# 2.12. Evaluacion de coincidencias entre linajes

evaluar_coincidencias_familia_ad <- function(tabla) {
  
  niveles_superiores <- setdiff(
    names(tabla),
    c("ASV", "Familia")
  )
  
  tabla <- tabla[!is.na(tabla$Familia), , drop = FALSE]
  
  grupos <- split(tabla, tabla$Familia)
  
  resultado <- do.call(
    rbind,
    lapply(names(grupos), function(familia) {
      
      datos <- grupos[[familia]]
      
      n_linajes <- vapply(
        niveles_superiores,
        function(nivel) {
          length(unique(na.omit(datos[[nivel]])))
        },
        FUN.VALUE = integer(1)
      )
      
      data.frame(
        Familia = familia,
        n_ASV = nrow(datos),
        as.list(n_linajes),
        discrepancia = any(n_linajes > 1L),
        stringsAsFactors = FALSE
      )
    })
  )
  
  rownames(resultado) <- NULL
  
  resultado
}

coincidencias_familia_16s_ad <-
  evaluar_coincidencias_familia_ad(
    linajes_informativos_16s_ad
  )

coincidencias_familia_its_ad <-
  evaluar_coincidencias_familia_ad(
    linajes_informativos_its_ad
  )

# Comprobaciones

nrow(coincidencias_familia_16s_ad)
nrow(coincidencias_familia_its_ad)

subset(coincidencias_familia_16s_ad, discrepancia)
subset(coincidencias_familia_its_ad, discrepancia)

# 2.13. Evaluacion de coincidencias a nivel de filo

evaluar_coincidencias_filo_ad <- function(tabla, nivel_superior) {
  
  tabla <- tabla[!is.na(tabla$Filo), , drop = FALSE]
  
  grupos <- split(tabla, tabla$Filo)
  
  resultado <- do.call(
    rbind,
    lapply(names(grupos), function(filo) {
      
      datos <- grupos[[filo]]
      
      n_linajes <- length(
        unique(na.omit(datos[[nivel_superior]]))
      )
      
      data.frame(
        Filo = filo,
        n_ASV = nrow(datos),
        n_linajes_superiores = n_linajes,
        discrepancia = n_linajes > 1L,
        stringsAsFactors = FALSE
      )
    })
  )
  
  rownames(resultado) <- NULL
  
  resultado
}

coincidencias_filo_16s_ad <- evaluar_coincidencias_filo_ad(
  linajes_informativos_16s_ad,
  "Dominio"
)

coincidencias_filo_its_ad <- evaluar_coincidencias_filo_ad(
  linajes_informativos_its_ad,
  "Reino"
)

# Comprobaciones

nrow(coincidencias_filo_16s_ad)
nrow(coincidencias_filo_its_ad)

subset(coincidencias_filo_16s_ad, discrepancia)
subset(coincidencias_filo_its_ad, discrepancia)

# 2.14. Construccion de las categorias taxonomicas

construir_categorias_ad <- function(tabla, nivel) {
  
  niveles <- setdiff(names(tabla), "ASV")
  
  posicion <- match(nivel, niveles)
  
  stopifnot(!is.na(posicion), posicion > 1L)
  
  superiores <- rev(niveles[seq_len(posicion - 1L)])
  
  categorias <- tabla[[nivel]]
  
  for (superior in superiores) {
    
    indices <- is.na(categorias) &
      !is.na(tabla[[superior]])
    
    categorias[indices] <- paste0(
      "NC_",
      superior,
      ": ",
      tabla[[superior]][indices]
    )
  }
  
  stopifnot(!anyNA(categorias))
  
  categorias
}

categorias_filo_16s_ad <- construir_categorias_ad(
  linajes_informativos_16s_ad, "Filo"
)

categorias_familia_16s_ad <- construir_categorias_ad(
  linajes_informativos_16s_ad, "Familia"
)

categorias_filo_its_ad <- construir_categorias_ad(
  linajes_informativos_its_ad, "Filo"
)

categorias_familia_its_ad <- construir_categorias_ad(
  linajes_informativos_its_ad, "Familia"
)

# Comprobaciones

resumir_categorias_ad <- function(x) {
  
  categorias <- unique(x)
  no_clasificadas <- startsWith(categorias, "NC_")
  
  c(
    n_ASV = length(x),
    n_categorias = length(categorias),
    n_informativas = sum(!no_clasificadas),
    n_no_clasificadas = sum(no_clasificadas),
    n_ASV_sin_categoria = sum(is.na(x))
  )
}

print(rbind(
  Filo_16S = resumir_categorias_ad(categorias_filo_16s_ad),
  Familia_16S = resumir_categorias_ad(categorias_familia_16s_ad),
  Filo_ITS = resumir_categorias_ad(categorias_filo_its_ad),
  Familia_ITS = resumir_categorias_ad(categorias_familia_its_ad)
))

# 2.15. Agregacion de recuentos por filo y familia

agregar_recuentos_ad <- function(abundancias, categorias) {
  
  stopifnot(
    nrow(abundancias) == length(categorias),
    !anyNA(categorias)
  )
  
  resultado <- rowsum(
    as.matrix(abundancias),
    group = categorias,
    reorder = TRUE
  )
  
  resultado
}

recuentos_filo_16s_ad <- agregar_recuentos_ad(
  asv_16s_filtrada_ad,
  categorias_filo_16s_ad
)

recuentos_familia_16s_ad <- agregar_recuentos_ad(
  asv_16s_filtrada_ad,
  categorias_familia_16s_ad
)

recuentos_filo_its_ad <- agregar_recuentos_ad(
  asv_its_filtrada_ad,
  categorias_filo_its_ad
)

recuentos_familia_its_ad <- agregar_recuentos_ad(
  asv_its_filtrada_ad,
  categorias_familia_its_ad
)

# Comprobaciones

print(rbind(
  Filo_16S = dim(recuentos_filo_16s_ad),
  Familia_16S = dim(recuentos_familia_16s_ad),
  Filo_ITS = dim(recuentos_filo_its_ad),
  Familia_ITS = dim(recuentos_familia_its_ad)
))

# 2.16. Comprobacion de la conservacion de recuentos

validar_agregacion_ad <- function(original, agregada) {
  
  mismo_orden <- identical(
    colnames(original),
    colnames(agregada)
  )
  
  mismos_recuentos <- all(
    colSums(original) == colSums(agregada)
  )
  
  mismo_total <- sum(original) == sum(agregada)
  
  stopifnot(
    mismo_orden,
    mismos_recuentos,
    mismo_total,
    !anyNA(agregada),
    all(agregada >= 0)
  )
  
  data.frame(
    lecturas_originales = sum(original),
    lecturas_agregadas = sum(agregada),
    diferencia = sum(agregada) - sum(original),
    mismo_orden_muestras = mismo_orden,
    mismos_recuentos_por_muestra = mismos_recuentos
  )
}

resumen_validacion_agregacion_ad <- rbind(
  Filo_16S = validar_agregacion_ad(
    asv_16s_filtrada_ad,
    recuentos_filo_16s_ad
  ),
  Familia_16S = validar_agregacion_ad(
    asv_16s_filtrada_ad,
    recuentos_familia_16s_ad
  ),
  Filo_ITS = validar_agregacion_ad(
    asv_its_filtrada_ad,
    recuentos_filo_its_ad
  ),
  Familia_ITS = validar_agregacion_ad(
    asv_its_filtrada_ad,
    recuentos_familia_its_ad
  )
)

print(resumen_validacion_agregacion_ad)

# ============================================================
# 3. NORMALIZACION Y PERFILES POR INVERNADERO
# ============================================================

# 3.1. Comprobacion de la profundidad de secuenciacion

profundidad_16s_ad <- colSums(asv_16s_filtrada_ad)

profundidad_its_ad <- colSums(asv_its_filtrada_ad)

stopifnot(
  length(profundidad_16s_ad) == 74L,
  length(profundidad_its_ad) == 74L,
  all(is.finite(profundidad_16s_ad)),
  all(is.finite(profundidad_its_ad)),
  all(profundidad_16s_ad > 0),
  all(profundidad_its_ad > 0),
  identical(names(profundidad_16s_ad), soil_ad$Code),
  identical(names(profundidad_its_ad), soil_ad$Code)
)

# Comprobaciones

summary(profundidad_16s_ad)
summary(profundidad_its_ad)

sum(profundidad_16s_ad == 0)
sum(profundidad_its_ad == 0)

# 3.2. Calculo de abundancias relativas por muestra

calcular_abundancias_relativas_ad <- function(recuentos) {
  
  totales <- colSums(recuentos)
  
  stopifnot(
    all(is.finite(totales)),
    all(totales > 0)
  )
  
  resultado <- sweep(
    recuentos,
    MARGIN = 2,
    STATS = totales,
    FUN = "/"
  )
  
  stopifnot(
    all(is.finite(resultado)),
    all(resultado >= 0),
    all(resultado <= 1),
    all(abs(colSums(resultado) - 1) < 1e-10),
    identical(dimnames(resultado), dimnames(recuentos))
  )
  
  resultado
}

rel_filo_16s_ad <- calcular_abundancias_relativas_ad(
  recuentos_filo_16s_ad
)

rel_familia_16s_ad <- calcular_abundancias_relativas_ad(
  recuentos_familia_16s_ad
)

rel_filo_its_ad <- calcular_abundancias_relativas_ad(
  recuentos_filo_its_ad
)

rel_familia_its_ad <- calcular_abundancias_relativas_ad(
  recuentos_familia_its_ad
)

# Comprobaciones

print(rbind(
  Filo_16S = dim(rel_filo_16s_ad),
  Familia_16S = dim(rel_familia_16s_ad),
  Filo_ITS = dim(rel_filo_its_ad),
  Familia_ITS = dim(rel_familia_its_ad)
))

print(rbind(
  Filo_16S = range(colSums(rel_filo_16s_ad)),
  Familia_16S = range(colSums(rel_familia_16s_ad)),
  Filo_ITS = range(colSums(rel_filo_its_ad)),
  Familia_ITS = range(colSums(rel_familia_its_ad))
))

# 3.3. Construccion de perfiles medios por invernadero

ids_invernaderos_ad <- sort(unique(soil_ad$ID_invernadero))

calcular_perfiles_invernadero_ad <- function(abundancias, metadatos) {
  
  stopifnot(
    identical(colnames(abundancias), metadatos$Code),
    !anyNA(metadatos$ID_invernadero)
  )
  
  resultado <- vapply(
    ids_invernaderos_ad,
    function(id) {
      
      indices <- metadatos$ID_invernadero == id
      
      rowMeans(abundancias[, indices, drop = FALSE])
    },
    FUN.VALUE = numeric(nrow(abundancias))
  )
  
  rownames(resultado) <- rownames(abundancias)
  colnames(resultado) <- ids_invernaderos_ad
  
  resultado
}

perfil_filo_16s_ad <- calcular_perfiles_invernadero_ad(
  rel_filo_16s_ad, soil_ad
)

perfil_familia_16s_ad <- calcular_perfiles_invernadero_ad(
  rel_familia_16s_ad, soil_ad
)

perfil_filo_its_ad <- calcular_perfiles_invernadero_ad(
  rel_filo_its_ad, soil_ad
)

perfil_familia_its_ad <- calcular_perfiles_invernadero_ad(
  rel_familia_its_ad, soil_ad
)

# Comprobaciones

length(ids_invernaderos_ad)

print(rbind(
  Filo_16S = dim(perfil_filo_16s_ad),
  Familia_16S = dim(perfil_familia_16s_ad),
  Filo_ITS = dim(perfil_filo_its_ad),
  Familia_ITS = dim(perfil_familia_its_ad)
))

# 3.4. Validacion de los perfiles medios por invernadero

validar_perfiles_ad <- function(perfiles, abundancias) {
  
  sumas <- colSums(perfiles)
  
  stopifnot(
    ncol(perfiles) == 26L,
    identical(colnames(perfiles), ids_invernaderos_ad),
    identical(rownames(perfiles), rownames(abundancias)),
    all(is.finite(perfiles)),
    all(perfiles >= 0),
    all(perfiles <= 1),
    all(abs(sumas - 1) < 1e-10)
  )
  
  data.frame(
    n_categorias = nrow(perfiles),
    n_invernaderos = ncol(perfiles),
    suma_minima = min(sumas),
    suma_maxima = max(sumas),
    n_valores_NA = sum(is.na(perfiles)),
    n_valores_negativos = sum(perfiles < 0),
    orden_correcto = identical(
      colnames(perfiles),
      ids_invernaderos_ad
    )
  )
}

resumen_validacion_perfiles_ad <- rbind(
  Filo_16S = validar_perfiles_ad(
    perfil_filo_16s_ad, rel_filo_16s_ad
  ),
  Familia_16S = validar_perfiles_ad(
    perfil_familia_16s_ad, rel_familia_16s_ad
  ),
  Filo_ITS = validar_perfiles_ad(
    perfil_filo_its_ad, rel_filo_its_ad
  ),
  Familia_ITS = validar_perfiles_ad(
    perfil_familia_its_ad, rel_familia_its_ad
  )
)

print(resumen_validacion_perfiles_ad)

# 3.5. Comprobacion de la agregacion por invernadero

n_muestras_invernadero_ad <- table(
  factor(
    soil_ad$ID_invernadero,
    levels = ids_invernaderos_ad
  )
)

stopifnot(
  length(n_muestras_invernadero_ad) == 26L,
  sum(n_muestras_invernadero_ad) == 74L,
  all(n_muestras_invernadero_ad > 0)
)

comprobar_media_invernadero_ad <- function(abundancias, perfiles) {
  
  sumas <- rowsum(
    t(abundancias),
    group = soil_ad$ID_invernadero,
    reorder = TRUE
  )
  
  sumas <- sumas[ids_invernaderos_ad, , drop = FALSE]
  
  medias <- t(sweep(
    sumas,
    MARGIN = 1,
    STATS = as.numeric(n_muestras_invernadero_ad),
    FUN = "/"
  ))
  
  stopifnot(
    identical(dimnames(medias), dimnames(perfiles))
  )
  
  diferencia_maxima <- max(abs(medias - perfiles))
  
  stopifnot(diferencia_maxima < 1e-10)
  
  diferencia_maxima
}

# Comprobaciones

table(n_muestras_invernadero_ad)

sum(n_muestras_invernadero_ad)

print(c(
  Filo_16S = comprobar_media_invernadero_ad(
    rel_filo_16s_ad, perfil_filo_16s_ad
  ),
  Familia_16S = comprobar_media_invernadero_ad(
    rel_familia_16s_ad, perfil_familia_16s_ad
  ),
  Filo_ITS = comprobar_media_invernadero_ad(
    rel_filo_its_ad, perfil_filo_its_ad
  ),
  Familia_ITS = comprobar_media_invernadero_ad(
    rel_familia_its_ad, perfil_familia_its_ad
  )
))

# 3.6. Construccion de metadatos por invernadero

variables_manejo_ad <- c(
  "Crop",
  "Crop_residues",
  "How_organic_fertilizers",
  "Where_Organic_fertilizers"
)

extraer_valor_constante_ad <- function(x) {
  
  valores <- unique(as.character(x))
  
  stopifnot(
    length(valores) == 1L,
    !anyNA(valores)
  )
  
  valores
}

metadatos_invernaderos_ad <- do.call(
  rbind,
  lapply(ids_invernaderos_ad, function(id) {
    
    datos <- soil_ad[
      soil_ad$ID_invernadero == id, , drop = FALSE
    ]
    
    resultado <- data.frame(
      ID_invernadero = id,
      Owner_id = extraer_valor_constante_ad(datos$Owner_id),
      Greenhouse_id = extraer_valor_constante_ad(datos$Greenhouse_id),
      n_muestras = nrow(datos),
      stringsAsFactors = FALSE
    )
    
    for (variable in variables_manejo_ad) {
      
      resultado[[variable]] <-
        extraer_valor_constante_ad(datos[[variable]])
    }
    
    resultado
  })
)

rownames(metadatos_invernaderos_ad) <- NULL

# Comprobaciones

dim(metadatos_invernaderos_ad)

length(unique(metadatos_invernaderos_ad$Owner_id))

sum(metadatos_invernaderos_ad$n_muestras)

identical(
  metadatos_invernaderos_ad$ID_invernadero,
  ids_invernaderos_ad
)

table(metadatos_invernaderos_ad$n_muestras)

# 3.7. Correspondencia entre metadatos y perfiles taxonomicos

correspondencia_perfiles_ad <- c(
  Filo_16S = identical(
    colnames(perfil_filo_16s_ad),
    metadatos_invernaderos_ad$ID_invernadero
  ),
  Familia_16S = identical(
    colnames(perfil_familia_16s_ad),
    metadatos_invernaderos_ad$ID_invernadero
  ),
  Filo_ITS = identical(
    colnames(perfil_filo_its_ad),
    metadatos_invernaderos_ad$ID_invernadero
  ),
  Familia_ITS = identical(
    colnames(perfil_familia_its_ad),
    metadatos_invernaderos_ad$ID_invernadero
  )
)

correspondencia_n_muestras_ad <- identical(
  as.integer(metadatos_invernaderos_ad$n_muestras),
  as.integer(n_muestras_invernadero_ad)
)

stopifnot(
  all(correspondencia_perfiles_ad),
  correspondencia_n_muestras_ad,
  anyDuplicated(
    metadatos_invernaderos_ad$ID_invernadero
  ) == 0L,
  !anyNA(metadatos_invernaderos_ad)
)

# Comprobaciones

print(correspondencia_perfiles_ad)

print(correspondencia_n_muestras_ad)

table(table(metadatos_invernaderos_ad$Owner_id))

# ============================================================
# 4. RECONSTRUCCION DE SUBCONJUNTOS INFERENCIALES DE MANEJO
# ============================================================

# 4.1. Evaluacion de la homogeneidad de manejo por propietario

ids_propietarios_ad <- sort(
  unique(metadatos_invernaderos_ad$Owner_id)
)

homogeneidad_manejo_propietarios_ad <- do.call(
  rbind,
  lapply(variables_manejo_ad, function(variable) {
    
    do.call(
      rbind,
      lapply(ids_propietarios_ad, function(propietario) {
        
        datos <- metadatos_invernaderos_ad[
          metadatos_invernaderos_ad$Owner_id == propietario,
          , drop = FALSE
        ]
        
        categorias <- unique(datos[[variable]])
        
        data.frame(
          variable = variable,
          Owner_id = propietario,
          n_invernaderos = nrow(datos),
          n_categorias = length(categorias),
          homogeneo = length(categorias) == 1L,
          categoria = if (length(categorias) == 1L) {
            categorias[1]
          } else {
            NA_character_
          },
          stringsAsFactors = FALSE
        )
      })
    )
  })
)

rownames(homogeneidad_manejo_propietarios_ad) <- NULL

# Comprobaciones

dim(homogeneidad_manejo_propietarios_ad)

with(
  homogeneidad_manejo_propietarios_ad,
  table(variable, homogeneo)
)

subset(
  homogeneidad_manejo_propietarios_ad,
  !homogeneo
)

# 4.2. Representacion de categorias entre propietarios homogeneos

representatividad_manejo_ad <- do.call(
  rbind,
  lapply(variables_manejo_ad, function(variable) {
    
    datos <- homogeneidad_manejo_propietarios_ad[
      homogeneidad_manejo_propietarios_ad$variable == variable &
        homogeneidad_manejo_propietarios_ad$homogeneo,
      , drop = FALSE
    ]
    
    categorias <- sort(unique(
      metadatos_invernaderos_ad[[variable]]
    ))
    
    do.call(
      rbind,
      lapply(categorias, function(categoria) {
        
        seleccion <- datos[
          datos$categoria == categoria, , drop = FALSE
        ]
        
        data.frame(
          variable = variable,
          categoria = categoria,
          n_propietarios = nrow(seleccion),
          n_invernaderos = sum(seleccion$n_invernaderos),
          elegible = nrow(seleccion) >= 2L,
          stringsAsFactors = FALSE
        )
      })
    )
  })
)

rownames(representatividad_manejo_ad) <- NULL

# Comprobaciones

print(representatividad_manejo_ad)

subset(representatividad_manejo_ad, !elegible)

# 4.3. Construccion de subconjuntos inferenciales de manejo

subconjuntos_manejo_ad <- setNames(
  lapply(variables_manejo_ad, function(variable) {
    
    categorias_elegibles <- representatividad_manejo_ad$categoria[
      representatividad_manejo_ad$variable == variable &
        representatividad_manejo_ad$elegible
    ]
    
    propietarios_elegibles <- homogeneidad_manejo_propietarios_ad$Owner_id[
      homogeneidad_manejo_propietarios_ad$variable == variable &
        homogeneidad_manejo_propietarios_ad$homogeneo &
        homogeneidad_manejo_propietarios_ad$categoria %in%
        categorias_elegibles
    ]
    
    datos <- metadatos_invernaderos_ad[
      metadatos_invernaderos_ad$Owner_id %in%
        propietarios_elegibles,
      , drop = FALSE
    ]
    
    datos$categoria <- factor(datos[[variable]])
    
    rownames(datos) <- NULL
    
    datos
  }),
  variables_manejo_ad
)

# Resumen de los subconjuntos

resumen_subconjuntos_manejo_ad <- do.call(
  rbind,
  lapply(names(subconjuntos_manejo_ad), function(variable) {
    
    datos <- subconjuntos_manejo_ad[[variable]]
    
    propietarios <- unique(
      datos[, c("Owner_id", "categoria")]
    )
    
    data.frame(
      variable = variable,
      n_propietarios = nrow(propietarios),
      n_invernaderos = nrow(datos),
      n_muestras = sum(datos$n_muestras),
      n_categorias = nlevels(datos$categoria),
      min_propietarios_categoria = min(
        table(propietarios$categoria)
      )
    )
  })
)

rownames(resumen_subconjuntos_manejo_ad) <- NULL

# Comprobaciones

print(resumen_subconjuntos_manejo_ad)

lapply(
  subconjuntos_manejo_ad,
  function(datos) {
    table(datos$categoria)
  }
)

# 4.4. Validacion interna de los subconjuntos inferenciales

validar_subconjunto_manejo_ad <- function(datos, variable) {
  
  categorias_propietario <- tapply(
    as.character(datos$categoria),
    datos$Owner_id,
    function(x) length(unique(x))
  )
  
  propietarios <- unique(
    datos[, c("Owner_id", "categoria")]
  )
  
  homogeneidad <- all(categorias_propietario == 1L)
  
  representacion <- all(
    table(propietarios$categoria) >= 2L
  )
  
  sin_duplicados <- anyDuplicated(
    datos$ID_invernadero
  ) == 0L
  
  ids_validos <- all(
    datos$ID_invernadero %in% ids_invernaderos_ad
  )
  
  categorias_correctas <- identical(
    as.character(datos$categoria),
    as.character(datos[[variable]])
  )
  
  invernaderos_completos <- setequal(
    datos$ID_invernadero,
    metadatos_invernaderos_ad$ID_invernadero[
      metadatos_invernaderos_ad$Owner_id %in% datos$Owner_id
    ]
  )
  
  stopifnot(
    homogeneidad,
    representacion,
    sin_duplicados,
    ids_validos,
    categorias_correctas,
    invernaderos_completos,
    !anyNA(datos),
    nlevels(datos$categoria) >= 2L
  )
  
  data.frame(
    variable = variable,
    homogeneidad = homogeneidad,
    representacion = representacion,
    sin_duplicados = sin_duplicados,
    ids_validos = ids_validos,
    categorias_correctas = categorias_correctas,
    invernaderos_completos = invernaderos_completos
  )
}

resumen_validacion_subconjuntos_ad <- do.call(
  rbind,
  lapply(names(subconjuntos_manejo_ad), function(variable) {
    
    validar_subconjunto_manejo_ad(
      subconjuntos_manejo_ad[[variable]],
      variable
    )
  })
)

rownames(resumen_validacion_subconjuntos_ad) <- NULL

# Comprobacion

print(resumen_validacion_subconjuntos_ad)

# 4.5. Correspondencia con los subconjuntos de diversidad beta

referencia_beta_ad <- read.csv(
  "results/beta_coordenadas_pcoa_manejo.csv",
  stringsAsFactors = FALSE
)

asociaciones_manejo_ad <- data.frame(
  marcador = c("16S", "16S", "ITS", "ITS", "ITS"),
  variable = c(
    "Crop",
    "How_organic_fertilizers",
    "Crop_residues",
    "How_organic_fertilizers",
    "Where_Organic_fertilizers"
  ),
  stringsAsFactors = FALSE
)

comprobar_subconjunto_beta_ad <- function(marcador, variable) {
  
  referencia <- referencia_beta_ad[
    referencia_beta_ad$marcador == marcador &
      referencia_beta_ad$variable == variable,
    c("Owner_id", "categoria", "n_invernaderos"),
    drop = FALSE
  ]
  
  datos <- subconjuntos_manejo_ad[[variable]]
  
  actual <- aggregate(
    ID_invernadero ~ Owner_id + categoria,
    data = datos,
    FUN = length
  )
  
  names(actual)[3] <- "n_invernaderos"
  
  stopifnot(
    nrow(referencia) > 0L,
    anyDuplicated(referencia$Owner_id) == 0L,
    anyDuplicated(actual$Owner_id) == 0L
  )
  
  mismos_propietarios <- setequal(
    actual$Owner_id,
    referencia$Owner_id
  )
  
  stopifnot(mismos_propietarios)
  
  referencia <- referencia[
    match(actual$Owner_id, referencia$Owner_id),
    , drop = FALSE
  ]
  
  mismas_categorias <- identical(
    as.character(actual$categoria),
    as.character(referencia$categoria)
  )
  
  mismos_n_invernaderos <- all(
    actual$n_invernaderos == referencia$n_invernaderos
  )
  
  stopifnot(
    mismas_categorias,
    mismos_n_invernaderos
  )
  
  data.frame(
    marcador = marcador,
    variable = variable,
    n_propietarios = nrow(actual),
    n_invernaderos = sum(actual$n_invernaderos),
    mismos_propietarios = mismos_propietarios,
    mismas_categorias = mismas_categorias,
    mismos_n_invernaderos = mismos_n_invernaderos
  )
}

resumen_correspondencia_beta_ad <- do.call(
  rbind,
  lapply(seq_len(nrow(asociaciones_manejo_ad)), function(i) {
    
    comprobar_subconjunto_beta_ad(
      asociaciones_manejo_ad$marcador[i],
      asociaciones_manejo_ad$variable[i]
    )
  })
)

# Comprobacion

print(resumen_correspondencia_beta_ad)

# 4.6. Construccion de los bloques de abundancia diferencial

matrices_perfiles_ad <- list(
  "16S_Filo" = perfil_filo_16s_ad,
  "16S_Familia" = perfil_familia_16s_ad,
  "ITS_Filo" = perfil_filo_its_ad,
  "ITS_Familia" = perfil_familia_its_ad
)

bloques_ad <- list()

for (i in seq_len(nrow(asociaciones_manejo_ad))) {
  
  marcador <- asociaciones_manejo_ad$marcador[i]
  variable <- asociaciones_manejo_ad$variable[i]
  
  datos <- subconjuntos_manejo_ad[[variable]]
  
  for (nivel in c("Filo", "Familia")) {
    
    clave_matriz <- paste(marcador, nivel, sep = "_")
    
    id_bloque <- paste(
      marcador, variable, nivel, sep = "__"
    )
    
    perfiles <- matrices_perfiles_ad[[clave_matriz]][
      , datos$ID_invernadero, drop = FALSE
    ]
    
    stopifnot(
      identical(
        colnames(perfiles),
        datos$ID_invernadero
      ),
      all(abs(colSums(perfiles) - 1) < 1e-10)
    )
    
    bloques_ad[[id_bloque]] <- list(
      marcador = marcador,
      variable = variable,
      nivel = nivel,
      metadatos = datos,
      abundancias = perfiles
    )
  }
}

# Resumen de los bloques

resumen_bloques_ad <- do.call(
  rbind,
  lapply(names(bloques_ad), function(id) {
    
    bloque <- bloques_ad[[id]]
    
    data.frame(
      marcador = bloque$marcador,
      variable = bloque$variable,
      nivel = bloque$nivel,
      n_categorias_taxonomicas = nrow(bloque$abundancias),
      n_invernaderos = ncol(bloque$abundancias),
      n_propietarios = length(
        unique(bloque$metadatos$Owner_id)
      )
    )
  })
)

# Comprobaciones

length(bloques_ad)

print(resumen_bloques_ad)

# 4.7. Validacion integral de los bloques de abundancia diferencial

stopifnot(
  length(bloques_ad) == 10L,
  anyDuplicated(names(bloques_ad)) == 0L
)

validar_bloque_ad <- function(bloque) {
  
  abundancias <- bloque$abundancias
  datos <- bloque$metadatos
  
  clave_matriz <- paste(
    bloque$marcador, bloque$nivel, sep = "_"
  )
  
  referencia <- matrices_perfiles_ad[[clave_matriz]][
    , datos$ID_invernadero, drop = FALSE
  ]
  
  alineacion <- identical(
    colnames(abundancias),
    datos$ID_invernadero
  )
  
  composicion_valida <- all(is.finite(abundancias)) &&
    all(abundancias >= 0) &&
    all(abundancias <= 1) &&
    all(abs(colSums(abundancias) - 1) < 1e-10)
  
  perfiles_originales <- identical(
    abundancias,
    referencia
  )
  
  metadatos_correctos <- identical(
    datos,
    subconjuntos_manejo_ad[[bloque$variable]]
  )
  
  categorias_unicas <- anyDuplicated(
    rownames(abundancias)
  ) == 0L
  
  homogeneidad <- all(vapply(
    split(as.character(datos$categoria), datos$Owner_id),
    function(x) length(unique(x)) == 1L,
    FUN.VALUE = logical(1)
  ))
  
  stopifnot(
    alineacion,
    composicion_valida,
    perfiles_originales,
    metadatos_correctos,
    categorias_unicas,
    homogeneidad
  )
  
  data.frame(
    marcador = bloque$marcador,
    variable = bloque$variable,
    nivel = bloque$nivel,
    alineacion = alineacion,
    composicion_valida = composicion_valida,
    perfiles_originales = perfiles_originales,
    metadatos_correctos = metadatos_correctos,
    categorias_unicas = categorias_unicas,
    homogeneidad = homogeneidad
  )
}

resumen_validacion_bloques_ad <- do.call(
  rbind,
  lapply(bloques_ad, validar_bloque_ad)
)

rownames(resumen_validacion_bloques_ad) <- NULL

# Comprobacion

print(resumen_validacion_bloques_ad)

# ============================================================
# 5. FILTRADO DE TAXONES CANDIDATOS
# ============================================================

# 5.1. Definicion de los parametros de filtrado

parametros_filtrado_ad <- data.frame(
  escenario = c(
    "Permisivo",
    "Principal",
    "Restrictivo"
  ),
  prevalencia_minima = c(
    0.10,
    0.20,
    0.30
  ),
  abundancia_media_minima = c(
    0.0005,
    0.001,
    0.002
  ),
  min_propietarios = c(
    3L,
    3L,
    3L
  ),
  stringsAsFactors = FALSE
)

umbrales_prevalencia_ad <- expand.grid(
  n_invernaderos = sort(unique(
    resumen_bloques_ad$n_invernaderos
  )),
  escenario = parametros_filtrado_ad$escenario,
  stringsAsFactors = FALSE
)

umbrales_prevalencia_ad$prevalencia_minima <-
  parametros_filtrado_ad$prevalencia_minima[
    match(
      umbrales_prevalencia_ad$escenario,
      parametros_filtrado_ad$escenario
    )
  ]

umbrales_prevalencia_ad$min_invernaderos <- ceiling(
  umbrales_prevalencia_ad$n_invernaderos *
    umbrales_prevalencia_ad$prevalencia_minima
)

# Comprobaciones

print(parametros_filtrado_ad)

print(umbrales_prevalencia_ad)

# 5.2. Calculo de los indicadores de filtrado

calcular_indicadores_filtrado_ad <- function(bloque) {
  
  abundancias <- bloque$abundancias
  datos <- bloque$metadatos
  
  presencia <- abundancias > 0
  
  propietarios <- unique(datos$Owner_id)
  
  presencia_propietarios <- vapply(
    propietarios,
    function(propietario) {
      
      indices <- datos$Owner_id == propietario
      
      rowSums(
        presencia[, indices, drop = FALSE]
      ) > 0
    },
    FUN.VALUE = logical(nrow(abundancias))
  )
  
  resultado <- data.frame(
    taxon = rownames(abundancias),
    informativo = !startsWith(
      rownames(abundancias), "NC_"
    ),
    n_invernaderos_presencia = rowSums(presencia),
    prevalencia = rowMeans(presencia),
    abundancia_media = rowMeans(abundancias),
    n_propietarios_presencia = rowSums(
      presencia_propietarios
    ),
    stringsAsFactors = FALSE
  )
  
  rownames(resultado) <- NULL
  
  resultado
}

indicadores_filtrado_ad <- lapply(
  bloques_ad,
  calcular_indicadores_filtrado_ad
)

# Comprobaciones

print(vapply(
  indicadores_filtrado_ad,
  nrow,
  FUN.VALUE = integer(1)
))

print(head(
  indicadores_filtrado_ad[["16S__Crop__Familia"]],
  10
))

# 5.3. Validacion de los indicadores de filtrado

validar_indicadores_filtrado_ad <- function(indicadores, bloque) {
  
  abundancias <- bloque$abundancias
  n_invernaderos <- ncol(abundancias)
  n_propietarios <- length(unique(
    bloque$metadatos$Owner_id
  ))
  
  alineacion <- identical(
    indicadores$taxon,
    rownames(abundancias)
  )
  
  clasificacion_correcta <- identical(
    indicadores$informativo,
    !startsWith(rownames(abundancias), "NC_")
  )
  
  prevalencia_correcta <- all(
    abs(
      indicadores$prevalencia -
        indicadores$n_invernaderos_presencia /
        n_invernaderos
    ) < 1e-10
  )
  
  abundancia_correcta <- all(
    abs(
      indicadores$abundancia_media -
        rowSums(abundancias) / n_invernaderos
    ) < 1e-10
  )
  
  presencia_coherente <- all(
    indicadores$n_invernaderos_presencia >= 0 &
      indicadores$n_invernaderos_presencia <= n_invernaderos &
      indicadores$n_propietarios_presencia >= 0 &
      indicadores$n_propietarios_presencia <= n_propietarios &
      indicadores$n_propietarios_presencia <=
      indicadores$n_invernaderos_presencia
  )
  
  ausencias_coherentes <- all(
    (indicadores$n_invernaderos_presencia == 0) ==
      (indicadores$abundancia_media == 0)
  ) && all(
    (indicadores$n_invernaderos_presencia == 0) ==
      (indicadores$n_propietarios_presencia == 0)
  )
  
  stopifnot(
    alineacion,
    clasificacion_correcta,
    prevalencia_correcta,
    abundancia_correcta,
    presencia_coherente,
    ausencias_coherentes,
    !anyNA(indicadores),
    all(abs(sum(indicadores$abundancia_media) - 1) < 1e-10)
  )
  
  data.frame(
    marcador = bloque$marcador,
    variable = bloque$variable,
    nivel = bloque$nivel,
    alineacion = alineacion,
    clasificacion_correcta = clasificacion_correcta,
    prevalencia_correcta = prevalencia_correcta,
    abundancia_correcta = abundancia_correcta,
    presencia_coherente = presencia_coherente,
    ausencias_coherentes = ausencias_coherentes
  )
}

resumen_validacion_indicadores_ad <- do.call(
  rbind,
  lapply(names(bloques_ad), function(id) {
    
    validar_indicadores_filtrado_ad(
      indicadores_filtrado_ad[[id]],
      bloques_ad[[id]]
    )
  })
)

rownames(resumen_validacion_indicadores_ad) <- NULL

# Comprobacion

print(resumen_validacion_indicadores_ad)

# 5.4. Aplicacion del filtrado principal

filtrar_taxones_ad <- function(indicadores, parametros) {
  
  resultado <- indicadores
  
  resultado$cumple_clasificacion <-
    resultado$informativo
  
  resultado$cumple_prevalencia <-
    resultado$prevalencia >=
    parametros$prevalencia_minima
  
  resultado$cumple_abundancia <-
    resultado$abundancia_media >=
    parametros$abundancia_media_minima
  
  resultado$cumple_propietarios <-
    resultado$n_propietarios_presencia >=
    parametros$min_propietarios
  
  resultado$seleccionado <-
    resultado$cumple_clasificacion &
    resultado$cumple_prevalencia &
    resultado$cumple_abundancia &
    resultado$cumple_propietarios
  
  resultado
}

parametros_principales_ad <- parametros_filtrado_ad[
  parametros_filtrado_ad$escenario == "Principal",
  , drop = FALSE
]

filtrado_principal_ad <- lapply(
  indicadores_filtrado_ad,
  filtrar_taxones_ad,
  parametros = parametros_principales_ad
)

# Resumen del filtrado principal

resumen_filtrado_principal_ad <- do.call(
  rbind,
  lapply(names(bloques_ad), function(id) {
    
    bloque <- bloques_ad[[id]]
    datos <- filtrado_principal_ad[[id]]
    
    data.frame(
      marcador = bloque$marcador,
      variable = bloque$variable,
      nivel = bloque$nivel,
      n_categorias_totales = nrow(datos),
      n_informativas = sum(datos$informativo),
      n_seleccionadas = sum(datos$seleccionado),
      n_informativas_excluidas = sum(
        datos$informativo & !datos$seleccionado
      ),
      pct_informativas_retenidas = round(
        100 * sum(datos$seleccionado) /
          sum(datos$informativo),
        2
      )
    )
  })
)

rownames(resumen_filtrado_principal_ad) <- NULL

# Comprobaciones

print(resumen_filtrado_principal_ad)

sum(resumen_filtrado_principal_ad$n_seleccionadas)

# 5.5. Evaluacion de los motivos de exclusion

resumen_motivos_exclusion_ad <- do.call(
  rbind,
  lapply(names(bloques_ad), function(id) {
    
    bloque <- bloques_ad[[id]]
    
    datos <- filtrado_principal_ad[[id]]
    
    informativos <- datos[
      datos$informativo, , drop = FALSE
    ]
    
    data.frame(
      marcador = bloque$marcador,
      variable = bloque$variable,
      nivel = bloque$nivel,
      n_informativas = nrow(informativos),
      incumplen_prevalencia = sum(
        !informativos$cumple_prevalencia
      ),
      incumplen_abundancia = sum(
        !informativos$cumple_abundancia
      ),
      incumplen_propietarios = sum(
        !informativos$cumple_propietarios
      ),
      n_excluidas = sum(
        !informativos$seleccionado
      ),
      n_seleccionadas = sum(
        informativos$seleccionado
      )
    )
  })
)

rownames(resumen_motivos_exclusion_ad) <- NULL

# Comprobacion

print(resumen_motivos_exclusion_ad)

# 5.6. Evaluacion de la cobertura de abundancia relativa

resumen_cobertura_principal_ad <- do.call(
  rbind,
  lapply(names(bloques_ad), function(id) {
    
    bloque <- bloques_ad[[id]]
    datos <- filtrado_principal_ad[[id]]
    
    taxones_seleccionados <- datos$taxon[
      datos$seleccionado
    ]
    
    cobertura <- colSums(
      bloque$abundancias[
        taxones_seleccionados, , drop = FALSE
      ]
    )
    
    stopifnot(
      all(is.finite(cobertura)),
      all(cobertura >= 0),
      all(cobertura <= 1 + 1e-10)
    )
    
    data.frame(
      marcador = bloque$marcador,
      variable = bloque$variable,
      nivel = bloque$nivel,
      n_taxones_seleccionados = length(
        taxones_seleccionados
      ),
      cobertura_minima_pct = round(
        100 * min(cobertura), 2
      ),
      cobertura_mediana_pct = round(
        100 * median(cobertura), 2
      ),
      cobertura_media_pct = round(
        100 * mean(cobertura), 2
      ),
      cobertura_maxima_pct = round(
        100 * max(cobertura), 2
      ),
      n_invernaderos_sin_cobertura = sum(
        cobertura == 0
      )
    )
  })
)

rownames(resumen_cobertura_principal_ad) <- NULL

# Comprobacion

print(resumen_cobertura_principal_ad)

# 5.7. Aplicacion de los escenarios alternativos de filtrado

filtrado_escenarios_ad <- setNames(
  lapply(
    parametros_filtrado_ad$escenario,
    function(escenario) {
      
      parametros <- parametros_filtrado_ad[
        parametros_filtrado_ad$escenario == escenario,
        , drop = FALSE
      ]
      
      lapply(
        indicadores_filtrado_ad,
        filtrar_taxones_ad,
        parametros = parametros
      )
    }
  ),
  parametros_filtrado_ad$escenario
)

# Resumen comparativo del numero de taxones seleccionados

resumen_escenarios_filtrado_ad <- do.call(
  rbind,
  lapply(names(bloques_ad), function(id) {
    
    bloque <- bloques_ad[[id]]
    
    data.frame(
      marcador = bloque$marcador,
      variable = bloque$variable,
      nivel = bloque$nivel,
      n_informativas = sum(
        indicadores_filtrado_ad[[id]]$informativo
      ),
      n_permisivo = sum(
        filtrado_escenarios_ad$Permisivo[[id]]$seleccionado
      ),
      n_principal = sum(
        filtrado_escenarios_ad$Principal[[id]]$seleccionado
      ),
      n_restrictivo = sum(
        filtrado_escenarios_ad$Restrictivo[[id]]$seleccionado
      )
    )
  })
)

rownames(resumen_escenarios_filtrado_ad) <- NULL

# Comprobaciones

print(resumen_escenarios_filtrado_ad)

colSums(
  resumen_escenarios_filtrado_ad[
    , c("n_permisivo", "n_principal", "n_restrictivo")
  ]
)

# 5.8. Comparacion de la cobertura entre escenarios

resumen_cobertura_escenarios_ad <- do.call(
  rbind,
  lapply(names(bloques_ad), function(id) {
    
    bloque <- bloques_ad[[id]]
    
    do.call(
      rbind,
      lapply(names(filtrado_escenarios_ad), function(escenario) {
        
        datos <- filtrado_escenarios_ad[[escenario]][[id]]
        
        taxones <- datos$taxon[datos$seleccionado]
        
        cobertura <- colSums(
          bloque$abundancias[taxones, , drop = FALSE]
        )
        
        stopifnot(
          all(is.finite(cobertura)),
          all(cobertura >= 0),
          all(cobertura <= 1 + 1e-10)
        )
        
        data.frame(
          marcador = bloque$marcador,
          variable = bloque$variable,
          nivel = bloque$nivel,
          escenario = escenario,
          n_taxones = length(taxones),
          cobertura_minima_pct = round(
            100 * min(cobertura), 2
          ),
          cobertura_mediana_pct = round(
            100 * median(cobertura), 2
          ),
          cobertura_media_pct = round(
            100 * mean(cobertura), 2
          ),
          cobertura_maxima_pct = round(
            100 * max(cobertura), 2
          ),
          n_invernaderos_sin_cobertura = sum(
            cobertura == 0
          )
        )
      })
    )
  })
)

rownames(resumen_cobertura_escenarios_ad) <- NULL

# Comprobaciones

dim(resumen_cobertura_escenarios_ad)

print(resumen_cobertura_escenarios_ad)

identical(
  filtrado_escenarios_ad$Principal,
  filtrado_principal_ad
)

# 5.9. Diagnostico de baja cobertura de familias ITS

bloque_diagnostico_its_ad <-
  bloques_ad[["ITS__Crop_residues__Familia"]]

filtrado_diagnostico_its_ad <-
  filtrado_principal_ad[["ITS__Crop_residues__Familia"]]

matriz_diagnostico_its_ad <-
  bloque_diagnostico_its_ad$abundancias

stopifnot(
  identical(
    filtrado_diagnostico_its_ad$taxon,
    rownames(matriz_diagnostico_its_ad)
  )
)

diagnostico_cobertura_its_ad <- data.frame(
  ID_invernadero =
    bloque_diagnostico_its_ad$metadatos$ID_invernadero,
  
  Owner_id =
    bloque_diagnostico_its_ad$metadatos$Owner_id,
  
  n_muestras =
    bloque_diagnostico_its_ad$metadatos$n_muestras,
  
  seleccionadas_pct = 100 * colSums(
    matriz_diagnostico_its_ad[
      filtrado_diagnostico_its_ad$seleccionado,
      , drop = FALSE
    ]
  ),
  
  informativas_excluidas_pct = 100 * colSums(
    matriz_diagnostico_its_ad[
      filtrado_diagnostico_its_ad$informativo &
        !filtrado_diagnostico_its_ad$seleccionado,
      , drop = FALSE
    ]
  ),
  
  no_clasificadas_pct = 100 * colSums(
    matriz_diagnostico_its_ad[
      !filtrado_diagnostico_its_ad$informativo,
      , drop = FALSE
    ]
  ),
  
  row.names = NULL
)

diagnostico_cobertura_its_ad$total_pct <- rowSums(
  diagnostico_cobertura_its_ad[
    , c(
      "seleccionadas_pct",
      "informativas_excluidas_pct",
      "no_clasificadas_pct"
    )
  ]
)

stopifnot(
  nrow(diagnostico_cobertura_its_ad) == 26L,
  all(
    abs(diagnostico_cobertura_its_ad$total_pct - 100) <
      1e-8
  )
)

diagnostico_cobertura_its_ad <-
  diagnostico_cobertura_its_ad[
    order(diagnostico_cobertura_its_ad$seleccionadas_pct),
    , drop = FALSE
  ]

rownames(diagnostico_cobertura_its_ad) <- NULL

# Comprobacion

print(diagnostico_cobertura_its_ad)

# 5.10. Diagnostico de la resolucion taxonomica de AM__AM1

muestras_am_ad <- soil_ad$Code[
  soil_ad$ID_invernadero == "AM__AM1"
]

stopifnot(
  length(muestras_am_ad) == 3L,
  all(muestras_am_ad %in% colnames(asv_its_filtrada_ad)),
  identical(
    linajes_informativos_its_ad$ASV,
    rownames(asv_its_filtrada_ad)
  )
)

recuentos_am_ad <- asv_its_filtrada_ad[
  , muestras_am_ad, drop = FALSE
]

familia_informativa_am_ad <-
  !is.na(linajes_informativos_its_ad$Familia)

diagnostico_muestras_am_ad <- data.frame(
  Code = muestras_am_ad,
  
  lecturas_totales = colSums(recuentos_am_ad),
  
  lecturas_familia_informativa = colSums(
    recuentos_am_ad[
      familia_informativa_am_ad, , drop = FALSE
    ]
  ),
  
  lecturas_familia_no_informativa = colSums(
    recuentos_am_ad[
      !familia_informativa_am_ad, , drop = FALSE
    ]
  ),
  
  row.names = NULL
)

diagnostico_muestras_am_ad$informativas_pct <-
  100 * diagnostico_muestras_am_ad$lecturas_familia_informativa /
  diagnostico_muestras_am_ad$lecturas_totales

diagnostico_muestras_am_ad$no_informativas_pct <-
  100 - diagnostico_muestras_am_ad$informativas_pct

# Comprobaciones

print(diagnostico_muestras_am_ad)

mean(diagnostico_muestras_am_ad$no_informativas_pct)

# 5.11. Viabilidad de una sensibilidad sin AM__AM1

variables_sensibilidad_am_ad <- c(
  "Crop_residues",
  "How_organic_fertilizers",
  "Where_Organic_fertilizers"
)

viabilidad_sensibilidad_am_ad <- do.call(
  rbind,
  lapply(variables_sensibilidad_am_ad, function(variable) {
    
    datos <- subconjuntos_manejo_ad[[variable]]
    
    am <- datos[
      datos$ID_invernadero == "AM__AM1",
      , drop = FALSE
    ]
    
    stopifnot(
      nrow(am) == 1L,
      sum(datos$Owner_id == "AM") == 1L
    )
    
    datos_sin_am <- datos[
      datos$ID_invernadero != "AM__AM1",
      , drop = FALSE
    ]
    
    propietarios <- unique(
      datos_sin_am[, c("Owner_id", "categoria")]
    )
    
    representacion <- table(propietarios$categoria)
    
    data.frame(
      variable = variable,
      categoria_AM = as.character(am$categoria),
      n_invernaderos_sin_AM = nrow(datos_sin_am),
      n_propietarios_sin_AM = nrow(propietarios),
      n_muestras_sin_AM = sum(datos_sin_am$n_muestras),
      min_propietarios_categoria = min(representacion),
      viable = all(representacion >= 2L)
    )
  })
)

rownames(viabilidad_sensibilidad_am_ad) <- NULL

# Comprobacion

print(viabilidad_sensibilidad_am_ad)

# 5.12. Validacion de la inclusion jerarquica de los escenarios

resumen_inclusion_escenarios_ad <- do.call(
  rbind,
  lapply(names(bloques_ad), function(id) {
    
    bloque <- bloques_ad[[id]]
    
    permisivo <- filtrado_escenarios_ad$Permisivo[[id]]
    principal <- filtrado_escenarios_ad$Principal[[id]]
    restrictivo <- filtrado_escenarios_ad$Restrictivo[[id]]
    
    taxones_permisivo <- permisivo$taxon[
      permisivo$seleccionado
    ]
    
    taxones_principal <- principal$taxon[
      principal$seleccionado
    ]
    
    taxones_restrictivo <- restrictivo$taxon[
      restrictivo$seleccionado
    ]
    
    restrictivo_en_principal <- all(
      taxones_restrictivo %in% taxones_principal
    )
    
    principal_en_permisivo <- all(
      taxones_principal %in% taxones_permisivo
    )
    
    stopifnot(
      restrictivo_en_principal,
      principal_en_permisivo
    )
    
    data.frame(
      marcador = bloque$marcador,
      variable = bloque$variable,
      nivel = bloque$nivel,
      restrictivo_en_principal = restrictivo_en_principal,
      principal_en_permisivo = principal_en_permisivo,
      adicionales_permisivo = length(
        setdiff(taxones_permisivo, taxones_principal)
      ),
      perdidos_restrictivo = length(
        setdiff(taxones_principal, taxones_restrictivo)
      )
    )
  })
)

rownames(resumen_inclusion_escenarios_ad) <- NULL

# Comprobacion

print(resumen_inclusion_escenarios_ad)

# 5.13. Validacion final de los taxones seleccionados

resumen_validacion_filtrado_ad <- do.call(
  rbind,
  lapply(names(bloques_ad), function(id) {
    
    bloque <- bloques_ad[[id]]
    filtrado <- filtrado_principal_ad[[id]]
    
    taxones <- filtrado$taxon[
      filtrado$seleccionado
    ]
    
    abundancias <- bloque$abundancias[
      taxones, , drop = FALSE
    ]
    
    clasificacion_correcta <- all(
      !startsWith(taxones, "NC_")
    )
    
    prevalencia_correcta <- all(
      rowSums(abundancias > 0) >=
        ceiling(
          ncol(abundancias) *
            parametros_principales_ad$prevalencia_minima
        )
    )
    
    abundancia_correcta <- all(
      rowMeans(abundancias) >=
        parametros_principales_ad$abundancia_media_minima
    )
    
    propietarios_presencia <- apply(
      abundancias, 1, function(x) {
        length(unique(
          bloque$metadatos$Owner_id[x > 0]
        ))
      }
    )
    
    propietarios_correctos <- all(
      propietarios_presencia >=
        parametros_principales_ad$min_propietarios
    )
    
    taxones_suficientes <- nrow(abundancias) >= 2L
    
    sin_perfiles_nulos <- all(
      colSums(abundancias) > 0
    )
    
    sin_duplicados <- anyDuplicated(taxones) == 0L
    
    stopifnot(
      clasificacion_correcta,
      prevalencia_correcta,
      abundancia_correcta,
      propietarios_correctos,
      taxones_suficientes,
      sin_perfiles_nulos,
      sin_duplicados
    )
    
    data.frame(
      marcador = bloque$marcador,
      variable = bloque$variable,
      nivel = bloque$nivel,
      n_taxones = length(taxones),
      clasificacion_correcta = clasificacion_correcta,
      prevalencia_correcta = prevalencia_correcta,
      abundancia_correcta = abundancia_correcta,
      propietarios_correctos = propietarios_correctos,
      taxones_suficientes = taxones_suficientes,
      sin_perfiles_nulos = sin_perfiles_nulos,
      sin_duplicados = sin_duplicados
    )
  })
)

rownames(resumen_validacion_filtrado_ad) <- NULL

stopifnot(
  nrow(resumen_validacion_filtrado_ad) == 10L,
  sum(resumen_validacion_filtrado_ad$n_taxones) == 433L
)

# Comprobacion

print(resumen_validacion_filtrado_ad)

# ============================================================
# 6. CIERRE COMPOSICIONAL, SUSTITUCION DE CEROS Y CLR
# ============================================================

# 6.1. Construccion de las subcomposiciones seleccionadas

subcomposiciones_ad <- setNames(
  lapply(names(bloques_ad), function(id) {
    
    bloque <- bloques_ad[[id]]
    filtrado <- filtrado_principal_ad[[id]]
    
    taxones <- filtrado$taxon[
      filtrado$seleccionado
    ]
    
    subcomposicion <- bloque$abundancias[
      taxones, , drop = FALSE
    ]
    
    stopifnot(
      identical(
        rownames(subcomposicion),
        taxones
      ),
      identical(
        colnames(subcomposicion),
        bloque$metadatos$ID_invernadero
      ),
      nrow(subcomposicion) >= 2L,
      all(is.finite(subcomposicion)),
      all(subcomposicion >= 0),
      all(colSums(subcomposicion) > 0),
      all(colSums(subcomposicion) <= 1 + 1e-10)
    )
    
    subcomposicion
  }),
  names(bloques_ad)
)

# Resumen de las subcomposiciones

resumen_subcomposiciones_ad <- do.call(
  rbind,
  lapply(names(subcomposiciones_ad), function(id) {
    
    bloque <- bloques_ad[[id]]
    matriz <- subcomposiciones_ad[[id]]
    
    data.frame(
      marcador = bloque$marcador,
      variable = bloque$variable,
      nivel = bloque$nivel,
      n_taxones = nrow(matriz),
      n_invernaderos = ncol(matriz),
      suma_minima = min(colSums(matriz)),
      suma_maxima = max(colSums(matriz))
    )
  })
)

rownames(resumen_subcomposiciones_ad) <- NULL

# Comprobaciones

print(resumen_subcomposiciones_ad)

sum(resumen_subcomposiciones_ad$n_taxones)

# 6.2. Cierre composicional

subcomposiciones_cerradas_ad <- lapply(
  subcomposiciones_ad,
  function(matriz) {
    
    sumas <- colSums(matriz)
    
    stopifnot(
      all(is.finite(sumas)),
      all(sumas > 0)
    )
    
    cerrada <- sweep(
      matriz,
      2,
      sumas,
      FUN = "/"
    )
    
    stopifnot(
      identical(dimnames(cerrada), dimnames(matriz)),
      all(is.finite(cerrada)),
      all(cerrada >= 0),
      all(abs(colSums(cerrada) - 1) < 1e-10),
      identical(cerrada == 0, matriz == 0)
    )
    
    cerrada
  }
)

# Resumen y validacion del cierre composicional

resumen_cierre_ad <- do.call(
  rbind,
  lapply(names(subcomposiciones_cerradas_ad), function(id) {
    
    bloque <- bloques_ad[[id]]
    original <- subcomposiciones_ad[[id]]
    cerrada <- subcomposiciones_cerradas_ad[[id]]
    
    data.frame(
      marcador = bloque$marcador,
      variable = bloque$variable,
      nivel = bloque$nivel,
      n_taxones = nrow(cerrada),
      n_invernaderos = ncol(cerrada),
      suma_minima = min(colSums(cerrada)),
      suma_maxima = max(colSums(cerrada)),
      error_maximo_cierre = max(
        abs(colSums(cerrada) - 1)
      ),
      ceros_conservados = identical(
        original == 0,
        cerrada == 0
      )
    )
  })
)

rownames(resumen_cierre_ad) <- NULL

# Comprobaciones

print(resumen_cierre_ad)

max(resumen_cierre_ad$error_maximo_cierre)

# 6.3. Caracterizacion de la frecuencia y distribucion de ceros

resumen_ceros_ad <- do.call(
  rbind,
  lapply(names(subcomposiciones_cerradas_ad), function(id) {
    
    bloque <- bloques_ad[[id]]
    matriz <- subcomposiciones_cerradas_ad[[id]]
    
    ceros <- matriz == 0
    
    ceros_por_invernadero <- colSums(ceros)
    ceros_por_taxon <- rowSums(ceros)
    
    stopifnot(
      sum(ceros_por_invernadero) == sum(ceros),
      sum(ceros_por_taxon) == sum(ceros),
      all(ceros_por_invernadero < nrow(matriz)),
      all(ceros_por_taxon < ncol(matriz))
    )
    
    data.frame(
      marcador = bloque$marcador,
      variable = bloque$variable,
      nivel = bloque$nivel,
      n_taxones = nrow(matriz),
      n_invernaderos = ncol(matriz),
      n_elementos = length(matriz),
      n_ceros = sum(ceros),
      pct_ceros = round(
        100 * mean(ceros), 2
      ),
      n_invernaderos_con_ceros = sum(
        ceros_por_invernadero > 0
      ),
      n_taxones_con_ceros = sum(
        ceros_por_taxon > 0
      ),
      min_ceros_por_invernadero = min(
        ceros_por_invernadero
      ),
      mediana_ceros_por_invernadero = median(
        ceros_por_invernadero
      ),
      max_ceros_por_invernadero = max(
        ceros_por_invernadero
      ),
      max_pct_ceros_por_invernadero = round(
        100 * max(ceros_por_invernadero) /
          nrow(matriz), 2
      ),
      max_pct_ceros_por_taxon = round(
        100 * max(ceros_por_taxon) /
          ncol(matriz), 2
      )
    )
  })
)

rownames(resumen_ceros_ad) <- NULL

# Comprobaciones

dim(resumen_ceros_ad)

print(resumen_ceros_ad)

# 6.4. Determinacion del parametro de sustitucion de ceros

# 6.4.1. Distribucion de las abundancias positivas

resumen_abundancias_positivas_ad <- do.call(
  rbind,
  lapply(names(subcomposiciones_cerradas_ad), function(id) {
    
    bloque <- bloques_ad[[id]]
    matriz <- subcomposiciones_cerradas_ad[[id]]
    
    positivas <- matriz[matriz > 0]
    
    max_ceros <- max(colSums(matriz == 0))
    
    percentiles <- quantile(
      positivas,
      probs = c(0.01, 0.05, 0.10, 0.25, 0.50),
      names = FALSE
    )
    
    stopifnot(
      length(positivas) > 0L,
      all(is.finite(positivas)),
      all(positivas > 0),
      all(positivas <= 1 + 1e-10),
      length(positivas) + sum(matriz == 0) ==
        length(matriz)
    )
    
    data.frame(
      marcador = bloque$marcador,
      variable = bloque$variable,
      nivel = bloque$nivel,
      n_positivas = length(positivas),
      minimo_positivo = min(positivas),
      percentil_01 = percentiles[1],
      percentil_05 = percentiles[2],
      percentil_10 = percentiles[3],
      percentil_25 = percentiles[4],
      mediana_positivas = percentiles[5],
      media_positivas = mean(positivas),
      maximo_positivo = max(positivas),
      max_ceros_por_invernadero = max_ceros,
      limite_superior_delta = if (max_ceros > 0) {
        1 / max_ceros
      } else {
        Inf
      }
    )
  })
)

rownames(resumen_abundancias_positivas_ad) <- NULL

# Comprobaciones

dim(resumen_abundancias_positivas_ad)

print(
  resumen_abundancias_positivas_ad,
  digits = 7
)

# 6.4.2. Seleccion y validacion del parametro de sustitucion

delta_principal_ad <- 5e-6

parametros_sustitucion_ad <- data.frame(
  escenario = c("Reducido", "Principal", "Aumentado"),
  multiplicador = c(0.5, 1, 2),
  delta = delta_principal_ad * c(0.5, 1, 2)
)

validacion_delta_ad <- do.call(
  rbind,
  lapply(names(subcomposiciones_cerradas_ad), function(id) {
    
    bloque <- bloques_ad[[id]]
    matriz <- subcomposiciones_cerradas_ad[[id]]
    
    minimo_positivo <- min(matriz[matriz > 0])
    max_ceros <- max(colSums(matriz == 0))
    
    do.call(
      rbind,
      lapply(
        seq_len(nrow(parametros_sustitucion_ad)),
        function(i) {
          
          delta <- parametros_sustitucion_ad$delta[i]
          
          masa_maxima <- max_ceros * delta
          
          delta_inferior_minimo <-
            delta < minimo_positivo
          
          matematicamente_admisible <-
            delta > 0 && masa_maxima < 1
          
          inferior_positivos_ajustados <-
            delta < minimo_positivo * (1 - masa_maxima)
          
          stopifnot(
            delta_inferior_minimo,
            matematicamente_admisible,
            inferior_positivos_ajustados
          )
          
          data.frame(
            marcador = bloque$marcador,
            variable = bloque$variable,
            nivel = bloque$nivel,
            escenario =
              parametros_sustitucion_ad$escenario[i],
            delta = delta,
            minimo_positivo = minimo_positivo,
            max_ceros = max_ceros,
            masa_maxima_ceros_pct = 100 * masa_maxima,
            delta_inferior_minimo =
              delta_inferior_minimo,
            matematicamente_admisible =
              matematicamente_admisible,
            inferior_positivos_ajustados =
              inferior_positivos_ajustados
          )
        }
      )
    )
  })
)

rownames(validacion_delta_ad) <- NULL

# Comprobaciones

print(parametros_sustitucion_ad)

print(validacion_delta_ad)

# 6.5. Sustitucion multiplicativa de ceros

sustituir_ceros_multiplicativa_ad <- function(matriz, delta) {
  
  stopifnot(
    length(delta) == 1L,
    is.finite(delta),
    delta > 0,
    all(is.finite(matriz)),
    all(matriz >= 0),
    all(abs(colSums(matriz) - 1) < 1e-10)
  )
  
  ceros <- matriz == 0
  
  n_ceros <- colSums(ceros)
  
  factores_ajuste <- 1 - n_ceros * delta
  
  stopifnot(
    all(factores_ajuste > 0)
  )
  
  resultado <- sweep(
    matriz,
    2,
    factores_ajuste,
    FUN = "*"
  )
  
  resultado[ceros] <- delta
  
  stopifnot(
    identical(dimnames(resultado), dimnames(matriz)),
    all(is.finite(resultado)),
    all(resultado > 0),
    all(abs(colSums(resultado) - 1) < 1e-10),
    all(resultado[ceros] == delta),
    all(resultado[!ceros] > delta)
  )
  
  resultado
}

# Aplicacion al escenario principal

subcomposiciones_sin_ceros_ad <- lapply(
  subcomposiciones_cerradas_ad,
  sustituir_ceros_multiplicativa_ad,
  delta = delta_principal_ad
)

# Resumen de la sustitucion multiplicativa

resumen_sustitucion_ad <- do.call(
  rbind,
  lapply(names(subcomposiciones_sin_ceros_ad), function(id) {
    
    bloque <- bloques_ad[[id]]
    original <- subcomposiciones_cerradas_ad[[id]]
    resultado <- subcomposiciones_sin_ceros_ad[[id]]
    
    data.frame(
      marcador = bloque$marcador,
      variable = bloque$variable,
      nivel = bloque$nivel,
      n_ceros_originales = sum(original == 0),
      n_ceros_restantes = sum(resultado == 0),
      n_ceros_sustituidos = sum(
        original == 0 & resultado == delta_principal_ad
      ),
      minimo_positivo = min(resultado),
      suma_minima = min(colSums(resultado)),
      suma_maxima = max(colSums(resultado)),
      error_maximo_cierre = max(
        abs(colSums(resultado) - 1)
      ),
      perfiles_sin_ceros_intactos = identical(
        original[, colSums(original == 0) == 0, drop = FALSE],
        resultado[, colSums(original == 0) == 0, drop = FALSE]
      )
    )
  })
)

rownames(resumen_sustitucion_ad) <- NULL

# Comprobaciones

print(resumen_sustitucion_ad)

colSums(
  resumen_sustitucion_ad[
    , c(
      "n_ceros_originales",
      "n_ceros_restantes",
      "n_ceros_sustituidos"
    )
  ]
)

# 6.6. Transformacion CLR

transformar_clr_ad <- function(matriz) {
  
  stopifnot(
    nrow(matriz) >= 2L,
    all(is.finite(matriz)),
    all(matriz > 0),
    all(abs(colSums(matriz) - 1) < 1e-10)
  )
  
  log_abundancias <- log(matriz)
  
  medias_logaritmicas <- colMeans(log_abundancias)
  
  resultado <- sweep(
    log_abundancias,
    2,
    medias_logaritmicas,
    FUN = "-"
  )
  
  stopifnot(
    identical(dimnames(resultado), dimnames(matriz)),
    all(is.finite(resultado)),
    all(abs(colSums(resultado)) < 1e-10)
  )
  
  resultado
}

# Aplicacion de la transformacion CLR

subcomposiciones_clr_ad <- lapply(
  subcomposiciones_sin_ceros_ad,
  transformar_clr_ad
)

# Resumen de las matrices CLR

resumen_clr_ad <- do.call(
  rbind,
  lapply(names(subcomposiciones_clr_ad), function(id) {
    
    bloque <- bloques_ad[[id]]
    matriz <- subcomposiciones_clr_ad[[id]]
    
    data.frame(
      marcador = bloque$marcador,
      variable = bloque$variable,
      nivel = bloque$nivel,
      n_taxones = nrow(matriz),
      n_invernaderos = ncol(matriz),
      clr_minimo = min(matriz),
      clr_mediano = median(matriz),
      clr_maximo = max(matriz),
      n_no_finitos = sum(!is.finite(matriz)),
      error_maximo_centrado = max(
        abs(colSums(matriz))
      )
    )
  })
)

rownames(resumen_clr_ad) <- NULL

# Comprobaciones

print(resumen_clr_ad)

max(resumen_clr_ad$error_maximo_centrado)

# 6.7. Validacion matematica y numerica de las transformaciones

resumen_validacion_transformaciones_ad <- do.call(
  rbind,
  lapply(names(subcomposiciones_clr_ad), function(id) {
    
    bloque <- bloques_ad[[id]]
    
    original <- subcomposiciones_ad[[id]]
    cerrada <- subcomposiciones_cerradas_ad[[id]]
    sin_ceros <- subcomposiciones_sin_ceros_ad[[id]]
    clr <- subcomposiciones_clr_ad[[id]]
    
    # Conservacion de dimensiones e identificadores
    
    dimensiones_correctas <- all(
      identical(dimnames(original), dimnames(cerrada)),
      identical(dimnames(original), dimnames(sin_ceros)),
      identical(dimnames(original), dimnames(clr))
    )
    
    # Conservacion de relaciones entre taxones positivos
    
    errores_relaciones <- vapply(
      seq_len(ncol(original)),
      function(j) {
        
        positivos <- which(original[, j] > 0)
        
        referencia <- positivos[
          which.max(original[positivos, j])
        ]
        
        relaciones_originales <-
          original[positivos, j] /
          original[referencia, j]
        
        relaciones_transformadas <-
          sin_ceros[positivos, j] /
          sin_ceros[referencia, j]
        
        max(abs(
          relaciones_originales -
            relaciones_transformadas
        ))
      },
      numeric(1)
    )
    
    # Conservacion de las relaciones logaritmicas
    
    errores_log_relaciones <- vapply(
      seq_len(ncol(original)),
      function(j) {
        
        positivos <- which(original[, j] > 0)
        
        referencia <- positivos[
          which.max(original[positivos, j])
        ]
        
        log_relaciones_originales <- log(
          original[positivos, j] /
            original[referencia, j]
        )
        
        diferencias_clr <-
          clr[positivos, j] - clr[referencia, j]
        
        max(abs(
          log_relaciones_originales -
            diferencias_clr
        ))
      },
      numeric(1)
    )
    
    # Transformacion CLR inversa
    
    exponenciales <- exp(clr)
    
    reconstruida <- sweep(
      exponenciales,
      2,
      colSums(exponenciales),
      FUN = "/"
    )
    
    error_relaciones <- max(errores_relaciones)
    
    error_log_relaciones <- max(
      errores_log_relaciones
    )
    
    error_reconstruccion <- max(
      abs(reconstruida - sin_ceros)
    )
    
    error_centrado <- max(
      abs(colSums(clr))
    )
    
    stopifnot(
      dimensiones_correctas,
      all(is.finite(clr)),
      error_relaciones < 1e-10,
      error_log_relaciones < 1e-10,
      error_reconstruccion < 1e-10,
      error_centrado < 1e-10
    )
    
    data.frame(
      marcador = bloque$marcador,
      variable = bloque$variable,
      nivel = bloque$nivel,
      dimensiones_correctas = dimensiones_correctas,
      error_relaciones = error_relaciones,
      error_log_relaciones = error_log_relaciones,
      error_reconstruccion = error_reconstruccion,
      error_centrado = error_centrado,
      validacion_correcta = TRUE
    )
  })
)

rownames(resumen_validacion_transformaciones_ad) <- NULL

# Comprobaciones

print(resumen_validacion_transformaciones_ad)

all(
  resumen_validacion_transformaciones_ad$validacion_correcta
)

# ============================================================
# 7. DISENO Y VALIDACION DE LAS PERMUTACIONES AGRUPADAS
# ============================================================

# 7.1. Construccion de las estructuras de permutacion

estructuras_permutacion_ad <- setNames(
  lapply(variables_manejo_ad, function(variable) {
    
    datos <- subconjuntos_manejo_ad[[variable]]
    
    propietarios <- unique(
      datos[, c("Owner_id", "categoria")]
    )
    
    propietarios <- propietarios[
      order(propietarios$Owner_id),
      , drop = FALSE
    ]
    
    rownames(propietarios) <- NULL
    
    indice_propietario <- match(
      datos$Owner_id,
      propietarios$Owner_id
    )
    
    frecuencias_categorias <- table(
      propietarios$categoria
    )
    
    stopifnot(
      anyDuplicated(propietarios$Owner_id) == 0L,
      !anyNA(indice_propietario),
      identical(
        as.character(
          propietarios$categoria[indice_propietario]
        ),
        as.character(datos$categoria)
      ),
      all(frecuencias_categorias >= 2L),
      sum(frecuencias_categorias) == nrow(propietarios)
    )
    
    list(
      variable = variable,
      metadatos = datos,
      propietarios = propietarios,
      indice_propietario = indice_propietario,
      frecuencias_categorias = frecuencias_categorias
    )
  }),
  variables_manejo_ad
)

# Resumen de las estructuras de permutacion

resumen_estructuras_permutacion_ad <- do.call(
  rbind,
  lapply(estructuras_permutacion_ad, function(estructura) {
    
    data.frame(
      variable = estructura$variable,
      n_invernaderos = nrow(estructura$metadatos),
      n_propietarios = nrow(estructura$propietarios),
      n_categorias = length(
        estructura$frecuencias_categorias
      ),
      min_propietarios_categoria = min(
        estructura$frecuencias_categorias
      ),
      max_propietarios_categoria = max(
        estructura$frecuencias_categorias
      )
    )
  })
)

rownames(resumen_estructuras_permutacion_ad) <- NULL

# Comprobaciones

print(resumen_estructuras_permutacion_ad)

lapply(
  estructuras_permutacion_ad,
  function(x) x$frecuencias_categorias
)

# 7.2. Numero de asignaciones distintas y resolucion de p

n_permutaciones_max_ad <- 9999L

semilla_permutaciones_ad <- 123L

resumen_asignaciones_permutacion_ad <- do.call(
  rbind,
  lapply(estructuras_permutacion_ad, function(estructura) {
    
    frecuencias <- as.numeric(
      estructura$frecuencias_categorias
    )
    
    n_propietarios <- sum(frecuencias)
    
    log_n_asignaciones <-
      lfactorial(n_propietarios) -
      sum(lfactorial(frecuencias))
    
    n_asignaciones <- round(
      exp(log_n_asignaciones)
    )
    
    enumeracion_exacta <-
      n_asignaciones <= (n_permutaciones_max_ad + 1)
    
    n_permutaciones <- if (enumeracion_exacta) {
      n_asignaciones - 1
    } else {
      n_permutaciones_max_ad
    }
    
    stopifnot(
      is.finite(n_asignaciones),
      n_asignaciones > 1,
      n_permutaciones >= 1,
      n_permutaciones <= n_permutaciones_max_ad,
      n_permutaciones <= n_asignaciones - 1
    )
    
    data.frame(
      variable = estructura$variable,
      n_propietarios = n_propietarios,
      n_categorias = length(frecuencias),
      n_asignaciones_posibles = n_asignaciones,
      n_asignaciones_no_originales = n_asignaciones - 1,
      metodo = if (enumeracion_exacta) {
        "Exacto"
      } else {
        "Monte Carlo"
      },
      n_permutaciones = n_permutaciones,
      p_minimo_teorico_exacto = 1 / n_asignaciones,
      p_minimo_teorico_aplicado = 1 / (n_permutaciones + 1)
    )
  })
)

rownames(resumen_asignaciones_permutacion_ad) <- NULL

# Comprobacion

print(resumen_asignaciones_permutacion_ad)

# 7.3. Generacion de las asignaciones permutadas

generar_permutaciones_propietarios_ad <- function(
    estructura,
    n_permutaciones
) {
  
  etiquetas <- as.character(
    estructura$propietarios$categoria
  )
  
  n_propietarios <- length(etiquetas)
  
  clave_original <- paste(
    etiquetas, collapse = "|"
  )
  
  asignaciones <- matrix(
    NA_character_,
    nrow = n_permutaciones,
    ncol = n_propietarios,
    dimnames = list(
      NULL,
      estructura$propietarios$Owner_id
    )
  )
  
  claves_utilizadas <- new.env(
    hash = TRUE,
    parent = emptyenv()
  )
  
  assign(
    clave_original,
    TRUE,
    envir = claves_utilizadas
  )
  
  aceptadas <- 0L
  intentos <- 0L
  
  while (aceptadas < n_permutaciones) {
    
    permutada <- sample(
      etiquetas,
      size = n_propietarios,
      replace = FALSE
    )
    
    intentos <- intentos + 1L
    
    clave <- paste(
      permutada, collapse = "|"
    )
    
    if (!exists(
      clave,
      envir = claves_utilizadas,
      inherits = FALSE
    )) {
      
      aceptadas <- aceptadas + 1L
      
      asignaciones[aceptadas, ] <- permutada
      
      assign(
        clave,
        TRUE,
        envir = claves_utilizadas
      )
    }
  }
  
  list(
    asignaciones = asignaciones,
    n_intentos = intentos,
    n_aceptadas = aceptadas,
    n_rechazadas = intentos - aceptadas
  )
}

# Generacion reproducible

set.seed(semilla_permutaciones_ad)

permutaciones_propietarios_ad <- lapply(
  estructuras_permutacion_ad,
  generar_permutaciones_propietarios_ad,
  n_permutaciones = n_permutaciones_max_ad
)

# Resumen de las asignaciones generadas

resumen_generacion_permutaciones_ad <- do.call(
  rbind,
  lapply(names(permutaciones_propietarios_ad), function(variable) {
    
    resultado <- permutaciones_propietarios_ad[[variable]]
    
    data.frame(
      variable = variable,
      n_permutaciones = nrow(resultado$asignaciones),
      n_propietarios = ncol(resultado$asignaciones),
      n_intentos = resultado$n_intentos,
      n_aceptadas = resultado$n_aceptadas,
      n_rechazadas = resultado$n_rechazadas,
      pct_aceptacion = round(
        100 * resultado$n_aceptadas /
          resultado$n_intentos, 2
      )
    )
  })
)

rownames(resumen_generacion_permutaciones_ad) <- NULL

# Comprobaciones

print(resumen_generacion_permutaciones_ad)

lapply(
  permutaciones_propietarios_ad,
  function(x) dim(x$asignaciones)
)

# 7.4. Expansion de las permutaciones al nivel de invernadero

permutaciones_invernaderos_ad <- setNames(
  lapply(names(estructuras_permutacion_ad), function(variable) {
    
    estructura <- estructuras_permutacion_ad[[variable]]
    
    asignaciones <-
      permutaciones_propietarios_ad[[variable]]$asignaciones
    
    stopifnot(
      identical(
        colnames(asignaciones),
        estructura$propietarios$Owner_id
      )
    )
    
    expandidas <- asignaciones[
      , estructura$indice_propietario, drop = FALSE
    ]
    
    colnames(expandidas) <-
      estructura$metadatos$ID_invernadero
    
    stopifnot(
      nrow(expandidas) == nrow(asignaciones),
      ncol(expandidas) == nrow(estructura$metadatos),
      !anyNA(expandidas),
      anyDuplicated(colnames(expandidas)) == 0L,
      identical(
        colnames(expandidas),
        estructura$metadatos$ID_invernadero
      )
    )
    
    expandidas
  }),
  names(estructuras_permutacion_ad)
)

# Resumen de las permutaciones expandidas

resumen_expansion_permutaciones_ad <- do.call(
  rbind,
  lapply(names(permutaciones_invernaderos_ad), function(variable) {
    
    estructura <- estructuras_permutacion_ad[[variable]]
    
    matriz_propietarios <-
      permutaciones_propietarios_ad[[variable]]$asignaciones
    
    matriz_invernaderos <-
      permutaciones_invernaderos_ad[[variable]]
    
    data.frame(
      variable = variable,
      n_permutaciones = nrow(matriz_invernaderos),
      n_propietarios = ncol(matriz_propietarios),
      n_invernaderos = ncol(matriz_invernaderos),
      n_etiquetas_asignadas = length(matriz_invernaderos),
      n_valores_ausentes = sum(is.na(matriz_invernaderos)),
      identificadores_correctos = identical(
        colnames(matriz_invernaderos),
        estructura$metadatos$ID_invernadero
      )
    )
  })
)

rownames(resumen_expansion_permutaciones_ad) <- NULL

# Comprobaciones

print(resumen_expansion_permutaciones_ad)

lapply(permutaciones_invernaderos_ad, dim)

# 7.5. Validacion de las restricciones de las permutaciones

resumen_validacion_permutaciones_ad <- do.call(
  rbind,
  lapply(names(estructuras_permutacion_ad), function(variable) {
    
    estructura <- estructuras_permutacion_ad[[variable]]
    
    propietarios <-
      permutaciones_propietarios_ad[[variable]]$asignaciones
    
    invernaderos <-
      permutaciones_invernaderos_ad[[variable]]
    
    etiquetas_originales <- as.character(
      estructura$propietarios$categoria
    )
    
    categorias <- names(
      estructura$frecuencias_categorias
    )
    
    # Ausencia de asignaciones duplicadas
    
    claves <- apply(
      propietarios, 1, paste, collapse = "|"
    )
    
    sin_duplicados <- anyDuplicated(claves) == 0L
    
    # Exclusion de la asignacion original
    
    clave_original <- paste(
      etiquetas_originales, collapse = "|"
    )
    
    original_excluida <- !any(
      claves == clave_original
    )
    
    # Conservacion de propietarios por categoria
    
    frecuencias_correctas <- all(
      vapply(categorias, function(categoria) {
        
        all(
          rowSums(propietarios == categoria) ==
            sum(etiquetas_originales == categoria)
        )
      }, logical(1))
    )
    
    # Homogeneidad dentro de cada propietario
    
    homogeneidad_correcta <- all(
      vapply(
        estructura$propietarios$Owner_id,
        function(propietario) {
          
          columnas <- which(
            estructura$metadatos$Owner_id == propietario
          )
          
          all(
            vapply(columnas, function(j) {
              
              all(
                invernaderos[, j] ==
                  invernaderos[, columnas[1]]
              )
            }, logical(1))
          )
        },
        logical(1)
      )
    )
    
    # Correspondencia entre propietarios e invernaderos
    
    correspondencia_correcta <- all(
      vapply(
        seq_len(ncol(invernaderos)),
        function(j) {
          
          propietario <- estructura$metadatos$Owner_id[j]
          
          all(
            invernaderos[, j] ==
              propietarios[, propietario]
          )
        },
        logical(1)
      )
    )
    
    # Alineacion con las matrices CLR correspondientes
    
    ids_bloques <- names(bloques_ad)[
      vapply(bloques_ad, function(bloque) {
        bloque$variable == variable
      }, logical(1))
    ]
    
    alineacion_clr_correcta <- all(
      vapply(ids_bloques, function(id) {
        
        identical(
          colnames(invernaderos),
          colnames(subcomposiciones_clr_ad[[id]])
        )
      }, logical(1))
    )
    
    stopifnot(
      sin_duplicados,
      original_excluida,
      frecuencias_correctas,
      homogeneidad_correcta,
      correspondencia_correcta,
      alineacion_clr_correcta
    )
    
    data.frame(
      variable = variable,
      n_permutaciones = nrow(propietarios),
      sin_duplicados = sin_duplicados,
      original_excluida = original_excluida,
      frecuencias_correctas = frecuencias_correctas,
      homogeneidad_correcta = homogeneidad_correcta,
      correspondencia_correcta = correspondencia_correcta,
      alineacion_clr_correcta = alineacion_clr_correcta
    )
  })
)

rownames(resumen_validacion_permutaciones_ad) <- NULL

# Comprobaciones

print(resumen_validacion_permutaciones_ad)

all(resumen_validacion_permutaciones_ad[, 3:8])

# 7.6. Definicion y validacion del estadistico de contraste

# 7.6.1. Funcion de calculo del estadistico F

calcular_F_ad <- function(
    valores,
    categorias,
    pesos = rep(1, length(valores))
) {
  
  categorias <- droplevels(factor(categorias))
  
  n <- length(valores)
  k <- nlevels(categorias)
  
  stopifnot(
    length(categorias) == n,
    length(pesos) == n,
    all(is.finite(valores)),
    all(is.finite(pesos)),
    all(pesos > 0),
    !anyNA(categorias),
    k >= 2L,
    n > k
  )
  
  # Media global ponderada
  
  media_global <- weighted.mean(
    valores, pesos
  )
  
  # Suma de cuadrados entre categorias
  
  sc_entre <- sum(
    vapply(levels(categorias), function(categoria) {
      
      indices <- categorias == categoria
      
      media_categoria <- weighted.mean(
        valores[indices],
        pesos[indices]
      )
      
      sum(pesos[indices]) *
        (media_categoria - media_global)^2
      
    }, numeric(1))
  )
  
  # Suma de cuadrados dentro de las categorias
  
  sc_dentro <- sum(
    vapply(levels(categorias), function(categoria) {
      
      indices <- categorias == categoria
      
      media_categoria <- weighted.mean(
        valores[indices],
        pesos[indices]
      )
      
      sum(
        pesos[indices] *
          (valores[indices] - media_categoria)^2
      )
      
    }, numeric(1))
  )
  
  # Grados de libertad del estadistico
  
  gl_entre <- k - 1L
  gl_dentro <- n - k
  
  # Tratamiento de casos degenerados
  
  if (sc_dentro == 0) {
    
    if (sc_entre == 0) {
      return(0)
    }
    
    return(Inf)
  }
  
  # Estadistico F
  
  F_observado <-
    (sc_entre / gl_entre) /
    (sc_dentro / gl_dentro)
  
  F_observado
}

# Primera comprobacion con datos artificiales

valores_ejemplo_ad <- c(1, 2, 3, 4, 5, 6)

categorias_ejemplo_ad <- factor(
  rep(c("A", "B"), each = 3)
)

F_ejemplo_ad <- calcular_F_ad(
  valores_ejemplo_ad,
  categorias_ejemplo_ad
)

F_referencia_ad <- anova(
  lm(valores_ejemplo_ad ~ categorias_ejemplo_ad)
)$`F value`[1]

# Comparacion con el ANOVA convencional

validacion_F_ejemplo_ad <- data.frame(
  F_funcion_propia = F_ejemplo_ad,
  F_ANOVA = F_referencia_ad,
  diferencia_absoluta = abs(
    F_ejemplo_ad - F_referencia_ad
  ),
  coincidencia = abs(
    F_ejemplo_ad - F_referencia_ad
  ) < 1e-10
)

stopifnot(
  validacion_F_ejemplo_ad$coincidencia
)

print(validacion_F_ejemplo_ad)

# 7.6.2. Validacion del estadistico F con ponderaciones
# y tamanos desiguales de las categorias

datos_validacion_F_ad <- data.frame(
  invernadero = paste0("I", 1:9),
  propietario = c(
    "P1", "P1", "P2",
    "P3", "P3", "P4",
    "P5", "P5", "P6"
  ),
  valores = c(
    -2, -1, 0.5,
    1, 2, 1.5,
    3, 4, 2.5
  ),
  equilibrada = factor(
    c("A", "A", "A", "B", "B", "B", "C", "C", "C")
  ),
  desequilibrada = factor(
    c("A", "A", "A", "B", "B", "C", "C", "C", "C")
  )
)

# Pesos igualitarios por invernadero

datos_validacion_F_ad$peso_invernadero <- 1

# Pesos igualitarios por propietario

frecuencias_propietarios_F_ad <- table(
  datos_validacion_F_ad$propietario
)

datos_validacion_F_ad$peso_propietario <- 1 / as.numeric(
  frecuencias_propietarios_F_ad[
    datos_validacion_F_ad$propietario
  ]
)

# Comprobacion de los pesos por propietario

pesos_totales_propietarios_F_ad <- tapply(
  datos_validacion_F_ad$peso_propietario,
  datos_validacion_F_ad$propietario,
  sum
)

stopifnot(
  all(abs(pesos_totales_propietarios_F_ad - 1) < 1e-10)
)

# Definicion de los cuatro escenarios

escenarios_validacion_F_ad <- expand.grid(
  distribucion = c("equilibrada", "desequilibrada"),
  ponderacion = c("peso_invernadero", "peso_propietario"),
  stringsAsFactors = FALSE
)

# Comparacion con los modelos lineales de referencia

resumen_validacion_F_ponderado_ad <- do.call(
  rbind,
  lapply(seq_len(nrow(escenarios_validacion_F_ad)), function(i) {
    
    escenario <- escenarios_validacion_F_ad[i, ]
    
    valores <- datos_validacion_F_ad$valores
    
    categorias <- datos_validacion_F_ad[[escenario$distribucion]]
    
    pesos <- datos_validacion_F_ad[[escenario$ponderacion]]
    
    F_propio <- calcular_F_ad(
      valores,
      categorias,
      pesos
    )
    
    modelo_referencia <- lm(
      valores ~ categorias,
      weights = pesos
    )
    
    F_referencia <- anova(
      modelo_referencia
    )$`F value`[1]
    
    diferencia <- abs(F_propio - F_referencia)
    
    stopifnot(
      is.finite(F_propio),
      is.finite(F_referencia),
      diferencia < 1e-10
    )
    
    data.frame(
      distribucion = escenario$distribucion,
      ponderacion = escenario$ponderacion,
      n_invernaderos = length(valores),
      n_categorias = nlevels(categorias),
      min_invernaderos_categoria = min(table(categorias)),
      max_invernaderos_categoria = max(table(categorias)),
      F_funcion_propia = F_propio,
      F_referencia = F_referencia,
      diferencia_absoluta = diferencia,
      coincidencia = diferencia < 1e-10
    )
  })
)

rownames(resumen_validacion_F_ponderado_ad) <- NULL

# Comprobaciones

print(pesos_totales_propietarios_F_ad)

print(resumen_validacion_F_ponderado_ad)

all(resumen_validacion_F_ponderado_ad$coincidencia)

# 7.6.3. Casos degenerados y propiedades matematicas de F

valores_base_F_ad <- datos_validacion_F_ad$valores

categorias_base_F_ad <- datos_validacion_F_ad$desequilibrada

pesos_base_F_ad <- datos_validacion_F_ad$peso_propietario

F_base_ad <- calcular_F_ad(
  valores_base_F_ad,
  categorias_base_F_ad,
  pesos_base_F_ad
)

# Reordenacion determinista de las observaciones

orden_F_ad <- rev(seq_along(valores_base_F_ad))

# Casos degenerados y propiedades de invariancia

resultados_propiedades_F_ad <- c(
  
  valores_identicos = calcular_F_ad(
    rep(2, 6),
    rep(c("A", "B"), each = 3)
  ),
  
  medias_identicas = calcular_F_ad(
    c(1, 2, 3, 0, 2, 4),
    rep(c("A", "B"), each = 3)
  ),
  
  separacion_perfecta = calcular_F_ad(
    c(1, 1, 1, 5, 5, 5),
    rep(c("A", "B"), each = 3)
  ),
  
  traslacion = calcular_F_ad(
    valores_base_F_ad + 10,
    categorias_base_F_ad,
    pesos_base_F_ad
  ),
  
  cambio_escala = calcular_F_ad(
    valores_base_F_ad * (-3),
    categorias_base_F_ad,
    pesos_base_F_ad
  ),
  
  cambio_etiquetas = calcular_F_ad(
    valores_base_F_ad,
    paste0("Grupo_", categorias_base_F_ad),
    pesos_base_F_ad
  ),
  
  reordenacion = calcular_F_ad(
    valores_base_F_ad[orden_F_ad],
    categorias_base_F_ad[orden_F_ad],
    pesos_base_F_ad[orden_F_ad]
  ),
  
  reescalado_pesos = calcular_F_ad(
    valores_base_F_ad,
    categorias_base_F_ad,
    pesos_base_F_ad * 5
  )
)

# Valores esperados

resultados_esperados_F_ad <- c(
  0,
  0,
  Inf,
  rep(F_base_ad, 5)
)

# Validacion de los resultados

resumen_propiedades_F_ad <- data.frame(
  propiedad = names(resultados_propiedades_F_ad),
  F_obtenido = unname(resultados_propiedades_F_ad),
  F_esperado = resultados_esperados_F_ad,
  diferencia_absoluta = NA_real_,
  validacion_correcta = FALSE
)

for (i in seq_len(nrow(resumen_propiedades_F_ad))) {
  
  obtenido <- resumen_propiedades_F_ad$F_obtenido[i]
  
  esperado <- resumen_propiedades_F_ad$F_esperado[i]
  
  if (is.infinite(esperado)) {
    
    resumen_propiedades_F_ad$validacion_correcta[i] <-
      is.infinite(obtenido) && obtenido > 0
    
  } else {
    
    diferencia <- abs(obtenido - esperado)
    
    resumen_propiedades_F_ad$diferencia_absoluta[i] <-
      diferencia
    
    resumen_propiedades_F_ad$validacion_correcta[i] <-
      is.finite(obtenido) && diferencia < 1e-10
  }
}

stopifnot(
  all(resumen_propiedades_F_ad$validacion_correcta)
)

# Comprobaciones

print(resumen_propiedades_F_ad)

all(resumen_propiedades_F_ad$validacion_correcta)

# 7.7. Validacion del contraste permutacional completo

# 7.7.1. Calculo del valor p permutacional

calcular_p_permutacional_ad <- function(
    F_observado,
    F_permutados,
    tolerancia = 1e-12
) {
  
  stopifnot(
    length(F_observado) == 1L,
    !is.na(F_observado),
    F_observado >= 0,
    length(F_permutados) >= 1L,
    !anyNA(F_permutados),
    all(F_permutados >= 0),
    length(tolerancia) == 1L,
    is.finite(tolerancia),
    tolerancia >= 0,
    tolerancia < 1
  )
  
  # Numero de permutaciones
  
  B <- length(F_permutados)
  
  # Comparacion con el estadistico observado
  
  if (is.infinite(F_observado)) {
    
    n_extremos <- sum(is.infinite(F_permutados))
    
  } else {
    
    umbral <- F_observado * (1 - tolerancia)
    
    n_extremos <- sum(F_permutados >= umbral)
  }
  
  # Incorporacion de la asignacion original
  
  p <- (1 + n_extremos) / (B + 1)
  
  stopifnot(
    is.finite(p),
    p > 0,
    p <= 1
  )
  
  p
}

# Validacion mediante ejemplos controlados

resultados_validacion_p_ad <- c(
  
  sin_extremos = calcular_p_permutacional_ad(
    10, c(1, 2, 3, 4)
  ),
  
  con_extremos = calcular_p_permutacional_ad(
    3, c(1, 2, 4, 5)
  ),
  
  todos_extremos = calcular_p_permutacional_ad(
    1, c(2, 3, 4, 5)
  ),
  
  empates_exactos = calcular_p_permutacional_ad(
    3, c(1, 3, 3, 4)
  ),
  
  empates_numericos = calcular_p_permutacional_ad(
    3, c(1, 3 - 1e-14, 3, 4)
  ),
  
  observado_cero = calcular_p_permutacional_ad(
    0, c(0, 1, 2, 3)
  ),
  
  observado_infinito = calcular_p_permutacional_ad(
    Inf, c(1, 2, 3, Inf)
  ),
  
  todos_infinitos = calcular_p_permutacional_ad(
    Inf, rep(Inf, 4)
  )
)

# Valores esperados calculados manualmente

valores_esperados_p_ad <- c(
  0.2,
  0.6,
  1.0,
  0.8,
  0.8,
  1.0,
  0.4,
  1.0
)

# Resumen de la validacion

resumen_validacion_p_ad <- data.frame(
  escenario = names(resultados_validacion_p_ad),
  p_obtenido = unname(resultados_validacion_p_ad),
  p_esperado = valores_esperados_p_ad,
  diferencia_absoluta = abs(
    unname(resultados_validacion_p_ad) -
      valores_esperados_p_ad
  )
)

resumen_validacion_p_ad$validacion_correcta <-
  resumen_validacion_p_ad$diferencia_absoluta < 1e-10

stopifnot(
  all(resumen_validacion_p_ad$validacion_correcta)
)

# Comprobaciones

print(resumen_validacion_p_ad)

all(resumen_validacion_p_ad$validacion_correcta)

# 7.7.2. Validacion mediante enumeracion exhaustiva

datos_ejemplo_exacto_ad <- data.frame(
  invernadero = paste0("I", 1:6),
  propietario = c("P1", "P1", "P2", "P3", "P3", "P4"),
  categoria = c("A", "A", "A", "B", "B", "B"),
  valores = c(1, 2, 3, 7, 8, 9),
  stringsAsFactors = FALSE
)

# Identificadores de propietarios

propietarios_ejemplo_exacto_ad <- sort(
  unique(datos_ejemplo_exacto_ad$propietario)
)

# Enumeracion de todas las asignaciones posibles

combinaciones_ejemplo_exacto_ad <- combn(
  propietarios_ejemplo_exacto_ad,
  2
)

asignaciones_ejemplo_exacto_ad <- t(
  apply(
    combinaciones_ejemplo_exacto_ad,
    2,
    function(propietarios_A) {
      ifelse(
        propietarios_ejemplo_exacto_ad %in% propietarios_A,
        "A",
        "B"
      )
    }
  )
)

colnames(asignaciones_ejemplo_exacto_ad) <-
  propietarios_ejemplo_exacto_ad

# Expansion al nivel de invernadero

indice_ejemplo_exacto_ad <- match(
  datos_ejemplo_exacto_ad$propietario,
  propietarios_ejemplo_exacto_ad
)

asignaciones_invernaderos_ejemplo_ad <-
  asignaciones_ejemplo_exacto_ad[
    , indice_ejemplo_exacto_ad, drop = FALSE
  ]

colnames(asignaciones_invernaderos_ejemplo_ad) <-
  datos_ejemplo_exacto_ad$invernadero

# Identificacion de la asignacion original

es_original_ejemplo_ad <- apply(
  asignaciones_invernaderos_ejemplo_ad,
  1,
  function(etiquetas) {
    all(etiquetas == datos_ejemplo_exacto_ad$categoria)
  }
)

stopifnot(
  nrow(asignaciones_ejemplo_exacto_ad) == 6L,
  sum(es_original_ejemplo_ad) == 1L
)

# Calculo de F para todas las asignaciones

F_asignaciones_ejemplo_ad <- apply(
  asignaciones_invernaderos_ejemplo_ad,
  1,
  function(etiquetas) {
    calcular_F_ad(
      datos_ejemplo_exacto_ad$valores,
      etiquetas
    )
  }
)

# Estadistico observado y estadisticos permutados

F_observado_exacto_ad <-
  F_asignaciones_ejemplo_ad[es_original_ejemplo_ad]

F_permutados_exacto_ad <-
  F_asignaciones_ejemplo_ad[!es_original_ejemplo_ad]

# Calculo del valor p exacto

p_ejemplo_exacto_ad <- calcular_p_permutacional_ad(
  F_observado_exacto_ad,
  F_permutados_exacto_ad
)

# Resumen de las seis asignaciones

resumen_asignaciones_ejemplo_exacto_ad <- data.frame(
  asignacion = seq_len(
    nrow(asignaciones_ejemplo_exacto_ad)
  ),
  asignaciones_ejemplo_exacto_ad,
  original = es_original_ejemplo_ad,
  F = F_asignaciones_ejemplo_ad
)

# Validacion del contraste completo

validacion_contraste_exacto_ad <- data.frame(
  n_asignaciones = nrow(asignaciones_ejemplo_exacto_ad),
  n_permutaciones = length(F_permutados_exacto_ad),
  F_observado = F_observado_exacto_ad,
  p_obtenido = p_ejemplo_exacto_ad,
  p_esperado = 2 / 6,
  diferencia_absoluta = abs(
    p_ejemplo_exacto_ad - 2 / 6
  ),
  validacion_correcta = all(
    abs(F_observado_exacto_ad - 54) < 1e-10,
    abs(p_ejemplo_exacto_ad - 2 / 6) < 1e-10
  )
)

stopifnot(
  validacion_contraste_exacto_ad$validacion_correcta
)

# Comprobaciones

print(resumen_asignaciones_ejemplo_exacto_ad)

print(validacion_contraste_exacto_ad)

# 7.7.3. Comparacion entre contraste exacto y Monte Carlo

# Construccion del ejemplo artificial

set.seed(321L)

ids_propietarios_mc_ad <- sprintf("P%02d", 1:16)

n_invernaderos_mc_ad <- rep(c(1L, 2L), 8)

categorias_propietarios_mc_ad <- rep(
  c("A", "B"), each = 8
)

indice_propietarios_mc_ad <- rep(
  seq_len(16),
  times = n_invernaderos_mc_ad
)

categorias_mc_ad <- categorias_propietarios_mc_ad[
  indice_propietarios_mc_ad
]

# Generacion de valores artificiales con dependencia
# entre invernaderos del mismo propietario

efectos_propietarios_mc_ad <- rnorm(16)

valores_mc_ad <-
  efectos_propietarios_mc_ad[indice_propietarios_mc_ad] +
  rnorm(24, sd = 0.5) +
  0.8 * (categorias_mc_ad == "B")

# Estructura artificial de permutacion

estructura_ejemplo_mc_ad <- list(
  propietarios = data.frame(
    Owner_id = ids_propietarios_mc_ad,
    categoria = categorias_propietarios_mc_ad
  ),
  indice_propietario = indice_propietarios_mc_ad
)

# Enumeracion exhaustiva

combinaciones_mc_ad <- combn(16, 8)

asignaciones_exactas_mc_ad <- t(
  apply(combinaciones_mc_ad, 2, function(indices) {
    ifelse(seq_len(16) %in% indices, "A", "B")
  })
)

es_original_mc_ad <- apply(
  asignaciones_exactas_mc_ad,
  1,
  function(etiquetas) {
    all(etiquetas == categorias_propietarios_mc_ad)
  }
)

stopifnot(
  nrow(asignaciones_exactas_mc_ad) == 12870L,
  sum(es_original_mc_ad) == 1L
)

# Estadistico observado

F_observado_mc_ad <- calcular_F_ad(
  valores_mc_ad,
  categorias_mc_ad
)

# Estadisticos de la enumeracion exhaustiva

F_exactos_mc_ad <- apply(
  asignaciones_exactas_mc_ad[
    !es_original_mc_ad, , drop = FALSE
  ],
  1,
  function(etiquetas) {
    calcular_F_ad(
      valores_mc_ad,
      etiquetas[indice_propietarios_mc_ad]
    )
  }
)

p_exacto_mc_ad <- calcular_p_permutacional_ad(
  F_observado_mc_ad,
  F_exactos_mc_ad
)

# Generacion de las permutaciones Monte Carlo

set.seed(semilla_permutaciones_ad)

permutaciones_ejemplo_mc_ad <-
  generar_permutaciones_propietarios_ad(
    estructura_ejemplo_mc_ad,
    n_permutaciones_max_ad
  )

F_permutados_mc_ad <- apply(
  permutaciones_ejemplo_mc_ad$asignaciones,
  1,
  function(etiquetas) {
    calcular_F_ad(
      valores_mc_ad,
      etiquetas[indice_propietarios_mc_ad]
    )
  }
)

p_monte_carlo_ad <- calcular_p_permutacional_ad(
  F_observado_mc_ad,
  F_permutados_mc_ad
)

# Error estandar Monte Carlo con correccion
# por poblacion finita

M_mc_ad <- nrow(asignaciones_exactas_mc_ad) - 1L

B_mc_ad <- length(F_permutados_mc_ad)

q_exacto_mc_ad <- (
  p_exacto_mc_ad * (M_mc_ad + 1) - 1
) / M_mc_ad

error_estandar_mc_ad <- (B_mc_ad / (B_mc_ad + 1)) *
  sqrt(
    q_exacto_mc_ad * (1 - q_exacto_mc_ad) /
      B_mc_ad *
      (M_mc_ad - B_mc_ad) / (M_mc_ad - 1)
  )

p_esperado_mc_ad <- (
  1 + B_mc_ad * q_exacto_mc_ad
) / (B_mc_ad + 1)

# Resumen de la comparacion

resumen_comparacion_mc_ad <- data.frame(
  n_propietarios = 16,
  n_invernaderos = 24,
  n_asignaciones_exactas = M_mc_ad + 1,
  n_permutaciones_mc = B_mc_ad,
  F_observado = F_observado_mc_ad,
  p_exacto = p_exacto_mc_ad,
  p_monte_carlo = p_monte_carlo_ad,
  p_esperado_mc = p_esperado_mc_ad,
  diferencia_absoluta = abs(
    p_exacto_mc_ad - p_monte_carlo_ad
  ),
  error_estandar_mc = error_estandar_mc_ad,
  desviacion_mc = abs(
    p_monte_carlo_ad - p_esperado_mc_ad
  )
)

resumen_comparacion_mc_ad$concordancia_mc <-
  resumen_comparacion_mc_ad$desviacion_mc <=
  3 * error_estandar_mc_ad + 1e-12

# Comprobacion

print(resumen_comparacion_mc_ad)

# 7.7.4. Calculo conjunto de los estadisticos F

calcular_F_multiple_ad <- function(
    matriz,
    categorias,
    pesos = rep(1, ncol(matriz))
) {
  
  categorias <- droplevels(factor(categorias))
  
  n <- ncol(matriz)
  k <- nlevels(categorias)
  
  stopifnot(
    is.matrix(matriz),
    nrow(matriz) >= 1L,
    length(categorias) == n,
    length(pesos) == n,
    all(is.finite(matriz)),
    all(is.finite(pesos)),
    all(pesos > 0),
    !anyNA(categorias),
    k >= 2L,
    n > k
  )
  
  # Medias globales ponderadas por taxon
  
  medias_globales <- as.vector(
    matriz %*% pesos / sum(pesos)
  )
  
  # Inicializacion de las sumas de cuadrados
  
  sc_entre <- numeric(nrow(matriz))
  
  sc_dentro <- numeric(nrow(matriz))
  
  # Calculo por categoria
  
  for (categoria in levels(categorias)) {
    
    indices <- which(categorias == categoria)
    
    submatriz <- matriz[, indices, drop = FALSE]
    
    pesos_categoria <- pesos[indices]
    
    peso_total <- sum(pesos_categoria)
    
    medias_categoria <- as.vector(
      submatriz %*% pesos_categoria / peso_total
    )
    
    sc_entre <- sc_entre +
      peso_total *
      (medias_categoria - medias_globales)^2
    
    desviaciones <- sweep(
      submatriz,
      1,
      medias_categoria,
      FUN = "-"
    )
    
    sc_dentro <- sc_dentro +
      as.vector(
        (desviaciones^2) %*% pesos_categoria
      )
  }
  
  # Calculo de los estadisticos F
  
  resultado <- numeric(nrow(matriz))
  
  no_degenerados <- sc_dentro > 0
  
  resultado[no_degenerados] <-
    (sc_entre[no_degenerados] / (k - 1L)) /
    (sc_dentro[no_degenerados] / (n - k))
  
  resultado[
    sc_dentro == 0 & sc_entre > 0
  ] <- Inf
  
  names(resultado) <- rownames(matriz)
  
  stopifnot(
    !anyNA(resultado),
    all(resultado >= 0)
  )
  
  resultado
}

# Construccion de una matriz artificial de cinco taxones

matriz_validacion_multiple_ad <- rbind(
  Taxon_1 = datos_validacion_F_ad$valores,
  Taxon_2 = -datos_validacion_F_ad$valores,
  Taxon_3 = c(2, 1, 3, 5, 2, 4, 1, 3, 2),
  Taxon_4 = rep(2, 9),
  Taxon_5 = as.numeric(
    datos_validacion_F_ad$desequilibrada
  )
)

# Comparacion entre las funciones individual y multiple

resumen_validacion_F_multiple_ad <- do.call(
  rbind,
  lapply(seq_len(nrow(escenarios_validacion_F_ad)), function(i) {
    
    escenario <- escenarios_validacion_F_ad[i, ]
    
    categorias <- datos_validacion_F_ad[[escenario$distribucion]]
    
    pesos <- datos_validacion_F_ad[[escenario$ponderacion]]
    
    F_individual <- apply(
      matriz_validacion_multiple_ad,
      1,
      calcular_F_ad,
      categorias = categorias,
      pesos = pesos
    )
    
    F_multiple <- calcular_F_multiple_ad(
      matriz_validacion_multiple_ad,
      categorias,
      pesos
    )
    
    finitos <- is.finite(F_individual) &
      is.finite(F_multiple)
    
    infinitos <- is.infinite(F_individual) &
      is.infinite(F_multiple)
    
    diferencias <- rep(
      NA_real_,
      length(F_individual)
    )
    
    diferencias[finitos] <- abs(
      F_individual[finitos] -
        F_multiple[finitos]
    )
    
    coincidencias <- infinitos
    
    coincidencias[finitos] <-
      diferencias[finitos] < 1e-10
    
    data.frame(
      distribucion = escenario$distribucion,
      ponderacion = escenario$ponderacion,
      taxon = rownames(matriz_validacion_multiple_ad),
      F_individual = unname(F_individual),
      F_multiple = unname(F_multiple),
      diferencia_absoluta = diferencias,
      coincidencia = coincidencias
    )
  })
)

rownames(resumen_validacion_F_multiple_ad) <- NULL

stopifnot(
  all(resumen_validacion_F_multiple_ad$coincidencia)
)

# Comprobaciones

print(resumen_validacion_F_multiple_ad)

max(
  resumen_validacion_F_multiple_ad$diferencia_absoluta,
  na.rm = TRUE
)

all(resumen_validacion_F_multiple_ad$coincidencia)

# 7.8. Simulaciones bajo la hipotesis nula

# 7.8.1. Definicion de los parametros de simulacion

semilla_simulaciones_ad <- 456L

n_simulaciones_ad <- 1000L

n_permutaciones_simulacion_ad <- 999L

alfa_simulaciones_ad <- 0.05

# Definicion de los escenarios

escenarios_simulacion_ad <- data.frame(
  escenario = c("S1", "S2", "S3", "S4", "S5"),
  descripcion = c(
    "Independencia",
    "Dependencia moderada",
    "Dependencia elevada",
    "Heterocedasticidad",
    "Dependencia y heterocedasticidad"
  ),
  correlacion_intraclase_base = c(
    0, 0.3, 0.7, 0, 0.3
  ),
  heterocedasticidad = c(
    FALSE, FALSE, FALSE, TRUE, TRUE
  ),
  razon_max_min_sd_residual = c(
    1, 1, 1, 2, 2
  ),
  stringsAsFactors = FALSE
)

# Componentes de varianza de referencia

escenarios_simulacion_ad$varianza_propietario <-
  escenarios_simulacion_ad$correlacion_intraclase_base

escenarios_simulacion_ad$varianza_residual_base <-
  1 - escenarios_simulacion_ad$correlacion_intraclase_base

# Precision esperada de la estimacion del error de tipo I

error_estandar_tipo_I_ad <- sqrt(
  alfa_simulaciones_ad *
    (1 - alfa_simulaciones_ad) /
    n_simulaciones_ad
)

intervalo_referencia_tipo_I_ad <- c(
  inferior = alfa_simulaciones_ad -
    1.96 * error_estandar_tipo_I_ad,
  superior = alfa_simulaciones_ad +
    1.96 * error_estandar_tipo_I_ad
)

# Resumen de los parametros generales

parametros_simulacion_ad <- data.frame(
  semilla = semilla_simulaciones_ad,
  n_simulaciones = n_simulaciones_ad,
  n_permutaciones = n_permutaciones_simulacion_ad,
  n_escenarios = nrow(escenarios_simulacion_ad),
  n_variables_manejo = length(estructuras_permutacion_ad),
  n_ponderaciones = 2L,
  alfa = alfa_simulaciones_ad,
  resolucion_p = 1 / (n_permutaciones_simulacion_ad + 1),
  error_estandar_tipo_I = error_estandar_tipo_I_ad,
  limite_inferior_referencia =
    intervalo_referencia_tipo_I_ad["inferior"],
  limite_superior_referencia =
    intervalo_referencia_tipo_I_ad["superior"],
  row.names = NULL
)

# Comprobaciones

print(escenarios_simulacion_ad)

print(parametros_simulacion_ad)

# 7.8.2. Preparacion de las estructuras de simulacion

set.seed(semilla_simulaciones_ad)

estructuras_simulacion_ad <- setNames(
  lapply(names(estructuras_permutacion_ad), function(variable) {
    
    estructura <- estructuras_permutacion_ad[[variable]]
    
    datos <- estructura$metadatos
    
    n_invernaderos <- nrow(datos)
    
    n_propietarios <- nrow(estructura$propietarios)
    
    # Etiquetas originales
    
    categorias <- droplevels(factor(datos$categoria))
    
    # Correspondencia entre invernaderos y propietarios
    
    indice_propietario <- estructura$indice_propietario
    
    # Numero de invernaderos por propietario
    
    frecuencias_propietarios <- tabulate(
      indice_propietario,
      nbins = n_propietarios
    )
    
    # Ponderacion igualitaria por invernadero
    
    pesos_invernadero <- rep(1, n_invernaderos)
    
    # Ponderacion igualitaria por propietario
    
    pesos_propietario <- 1 /
      frecuencias_propietarios[indice_propietario]
    
    # Seleccion de las permutaciones para las simulaciones
    
    matriz_permutaciones <-
      permutaciones_invernaderos_ad[[variable]]
    
    indices_permutaciones <- sample.int(
      nrow(matriz_permutaciones),
      size = n_permutaciones_simulacion_ad,
      replace = FALSE
    )
    
    permutaciones <- matriz_permutaciones[
      indices_permutaciones, , drop = FALSE
    ]
    
    # Validacion de los pesos por propietario
    
    pesos_totales_propietarios <- tapply(
      pesos_propietario,
      indice_propietario,
      sum
    )
    
    # Comprobaciones de integridad
    
    stopifnot(
      length(categorias) == n_invernaderos,
      length(indice_propietario) == n_invernaderos,
      !anyNA(indice_propietario),
      all(frecuencias_propietarios >= 1L),
      sum(frecuencias_propietarios) == n_invernaderos,
      all(pesos_invernadero == 1),
      all(abs(pesos_totales_propietarios - 1) < 1e-10),
      nrow(permutaciones) == n_permutaciones_simulacion_ad,
      ncol(permutaciones) == n_invernaderos,
      anyDuplicated(indices_permutaciones) == 0L,
      identical(
        colnames(permutaciones),
        datos$ID_invernadero
      )
    )
    
    list(
      variable = variable,
      n_invernaderos = n_invernaderos,
      n_propietarios = n_propietarios,
      categorias = categorias,
      indice_propietario = indice_propietario,
      frecuencias_propietarios = frecuencias_propietarios,
      pesos_invernadero = pesos_invernadero,
      pesos_propietario = pesos_propietario,
      indices_permutaciones = indices_permutaciones,
      permutaciones = permutaciones
    )
  }),
  names(estructuras_permutacion_ad)
)

# Resumen de las estructuras de simulacion

resumen_estructuras_simulacion_ad <- do.call(
  rbind,
  lapply(estructuras_simulacion_ad, function(estructura) {
    
    data.frame(
      variable = estructura$variable,
      n_invernaderos = estructura$n_invernaderos,
      n_propietarios = estructura$n_propietarios,
      n_categorias = nlevels(estructura$categorias),
      min_invernaderos_propietario = min(
        estructura$frecuencias_propietarios
      ),
      max_invernaderos_propietario = max(
        estructura$frecuencias_propietarios
      ),
      suma_pesos_invernadero = sum(
        estructura$pesos_invernadero
      ),
      suma_pesos_propietario = sum(
        estructura$pesos_propietario
      ),
      n_permutaciones = nrow(
        estructura$permutaciones
      )
    )
  })
)

rownames(resumen_estructuras_simulacion_ad) <- NULL

# Comprobaciones

print(resumen_estructuras_simulacion_ad)

lapply(
  estructuras_simulacion_ad,
  function(x) dim(x$permutaciones)
)

# 7.8.3. Generacion de respuestas artificiales

generar_respuestas_simulacion_ad <- function(
    estructura,
    escenario,
    n_simulaciones
) {
  
  n_invernaderos <- estructura$n_invernaderos
  
  n_propietarios <- estructura$n_propietarios
  
  categorias <- estructura$categorias
  
  indice_propietario <- estructura$indice_propietario
  
  # Frecuencias de propietarios por categoria
  
  categorias_propietarios <- categorias[
    match(seq_len(n_propietarios), indice_propietario)
  ]
  
  frecuencias_categorias <- table(
    categorias_propietarios
  )
  
  # Multiplicadores de desviacion estandar residual
  
  multiplicadores_sd <- setNames(
    rep(1, nlevels(categorias)),
    levels(categorias)
  )
  
  if (escenario$heterocedasticidad) {
    
    orden_categorias <- order(
      -as.numeric(frecuencias_categorias),
      names(frecuencias_categorias)
    )
    
    categorias_ordenadas <- names(
      frecuencias_categorias
    )[orden_categorias]
    
    multiplicadores_sd[categorias_ordenadas] <- seq(
      from = 1,
      to = escenario$razon_max_min_sd_residual,
      length.out = nlevels(categorias)
    )
  }
  
  # Desviaciones estandar teoricas
  
  sd_propietario <- sqrt(
    escenario$varianza_propietario
  )
  
  sd_residual <- sqrt(
    escenario$varianza_residual_base
  ) * multiplicadores_sd[as.character(categorias)]
  
  # Efectos aleatorios de propietario
  
  efectos_propietarios <- matrix(
    rnorm(
      n_simulaciones * n_propietarios,
      mean = 0,
      sd = sd_propietario
    ),
    nrow = n_simulaciones,
    ncol = n_propietarios
  )
  
  # Errores residuales independientes
  
  errores_residuales <- matrix(
    rnorm(n_simulaciones * n_invernaderos),
    nrow = n_simulaciones,
    ncol = n_invernaderos
  )
  
  errores_residuales <- sweep(
    errores_residuales,
    2,
    sd_residual,
    FUN = "*"
  )
  
  # Respuestas artificiales
  
  respuestas <- efectos_propietarios[
    , indice_propietario, drop = FALSE
  ] + errores_residuales
  
  colnames(respuestas) <- colnames(
    estructura$permutaciones
  )
  
  # Validaciones
  
  stopifnot(
    nrow(respuestas) == n_simulaciones,
    ncol(respuestas) == n_invernaderos,
    all(is.finite(respuestas)),
    identical(
      colnames(respuestas),
      colnames(estructura$permutaciones)
    ),
    abs(
      max(sd_residual) / min(sd_residual) -
        escenario$razon_max_min_sd_residual
    ) < 1e-10
  )
  
  list(
    respuestas = respuestas,
    multiplicadores_sd = multiplicadores_sd,
    sd_propietario = sd_propietario,
    sd_residual = sd_residual
  )
}

# Validacion inicial de la funcion generadora

set.seed(semilla_simulaciones_ad)

resumen_generacion_respuestas_ad <- do.call(
  rbind,
  lapply(estructuras_simulacion_ad, function(estructura) {
    
    do.call(
      rbind,
      lapply(seq_len(nrow(escenarios_simulacion_ad)), function(i) {
        
        escenario <- escenarios_simulacion_ad[i, ]
        
        resultado <- generar_respuestas_simulacion_ad(
          estructura,
          escenario,
          n_simulaciones_ad
        )
        
        data.frame(
          variable = estructura$variable,
          escenario = escenario$escenario,
          n_simulaciones = nrow(resultado$respuestas),
          n_invernaderos = ncol(resultado$respuestas),
          media_global = mean(resultado$respuestas),
          sd_global = sd(as.vector(resultado$respuestas)),
          sd_propietario = resultado$sd_propietario,
          sd_residual_minima = min(resultado$sd_residual),
          sd_residual_maxima = max(resultado$sd_residual),
          razon_sd_residual = max(resultado$sd_residual) /
            min(resultado$sd_residual),
          n_no_finitos = sum(!is.finite(resultado$respuestas))
        )
      })
    )
  })
)

rownames(resumen_generacion_respuestas_ad) <- NULL

# Comprobaciones

print(resumen_generacion_respuestas_ad)

sum(resumen_generacion_respuestas_ad$n_no_finitos)

# 7.8.4. Simulacion del error de tipo I

# 7.8.4.1. Funcion de contraste permutacional simulado

evaluar_simulaciones_ad <- function(
    respuestas,
    categorias,
    permutaciones,
    pesos = rep(1, ncol(respuestas)),
    tolerancia = 1e-12
) {
  
  stopifnot(
    is.matrix(respuestas),
    is.matrix(permutaciones),
    ncol(respuestas) == ncol(permutaciones),
    ncol(respuestas) == length(categorias),
    identical(
      colnames(respuestas),
      colnames(permutaciones)
    ),
    nrow(permutaciones) >= 1L,
    length(tolerancia) == 1L,
    is.finite(tolerancia),
    tolerancia >= 0,
    tolerancia < 1
  )
  
  # Estadisticos observados
  
  F_observados <- calcular_F_multiple_ad(
    respuestas,
    categorias,
    pesos
  )
  
  # Inicializacion del contador de extremos
  
  n_extremos <- integer(nrow(respuestas))
  
  umbrales <- F_observados * (1 - tolerancia)
  
  # Evaluacion de las asignaciones permutadas
  
  for (b in seq_len(nrow(permutaciones))) {
    
    F_permutados <- calcular_F_multiple_ad(
      respuestas,
      permutaciones[b, ],
      pesos
    )
    
    n_extremos <- n_extremos +
      as.integer(F_permutados >= umbrales)
  }
  
  # Calculo de los valores p
  
  B <- nrow(permutaciones)
  
  valores_p <- (1 + n_extremos) / (B + 1)
  
  stopifnot(
    length(valores_p) == nrow(respuestas),
    all(is.finite(valores_p)),
    all(valores_p > 0),
    all(valores_p <= 1),
    all(n_extremos >= 0),
    all(n_extremos <= B)
  )
  
  list(
    F_observados = F_observados,
    n_extremos = n_extremos,
    valores_p = valores_p
  )
}

# Prueba reducida con dependencia intrapropietario

set.seed(semilla_simulaciones_ad)

estructura_prueba_sim_ad <-
  estructuras_simulacion_ad[["Crop"]]

escenario_prueba_sim_ad <-
  escenarios_simulacion_ad[
    escenarios_simulacion_ad$escenario == "S2",
    ,
    drop = FALSE
  ]

respuestas_prueba_sim_ad <-
  generar_respuestas_simulacion_ad(
    estructura_prueba_sim_ad,
    escenario_prueba_sim_ad,
    n_simulaciones = 10L
  )$respuestas

permutaciones_prueba_sim_ad <-
  estructura_prueba_sim_ad$permutaciones[
    1:99, , drop = FALSE
  ]

# Comparacion de las dos estrategias de ponderacion

pesos_prueba_sim_ad <- list(
  Invernadero =
    estructura_prueba_sim_ad$pesos_invernadero,
  Propietario =
    estructura_prueba_sim_ad$pesos_propietario
)

resumen_validacion_contraste_sim_ad <- do.call(
  rbind,
  lapply(names(pesos_prueba_sim_ad), function(ponderacion) {
    
    pesos <- pesos_prueba_sim_ad[[ponderacion]]
    
    # Procedimiento vectorizado
    
    resultado_multiple <- evaluar_simulaciones_ad(
      respuestas_prueba_sim_ad,
      estructura_prueba_sim_ad$categorias,
      permutaciones_prueba_sim_ad,
      pesos
    )
    
    # Procedimiento individual de referencia
    
    p_referencia <- apply(
      respuestas_prueba_sim_ad,
      1,
      function(valores) {
        
        F_observado <- calcular_F_ad(
          valores,
          estructura_prueba_sim_ad$categorias,
          pesos
        )
        
        F_permutados <- apply(
          permutaciones_prueba_sim_ad,
          1,
          function(etiquetas) {
            calcular_F_ad(
              valores,
              etiquetas,
              pesos
            )
          }
        )
        
        calcular_p_permutacional_ad(
          F_observado,
          F_permutados
        )
      }
    )
    
    data.frame(
      ponderacion = ponderacion,
      simulacion = seq_along(p_referencia),
      p_multiple = resultado_multiple$valores_p,
      p_referencia = unname(p_referencia),
      diferencia_absoluta = abs(
        resultado_multiple$valores_p -
          unname(p_referencia)
      ),
      coincidencia = abs(
        resultado_multiple$valores_p -
          unname(p_referencia)
      ) < 1e-10
    )
  })
)

rownames(resumen_validacion_contraste_sim_ad) <- NULL

stopifnot(
  all(resumen_validacion_contraste_sim_ad$coincidencia)
)

# Comprobaciones

print(resumen_validacion_contraste_sim_ad)

max(
  resumen_validacion_contraste_sim_ad$diferencia_absoluta
)

all(
  resumen_validacion_contraste_sim_ad$coincidencia
)

# 7.8.4.2. Ejecucion completa de las simulaciones

set.seed(semilla_simulaciones_ad)

tiempo_inicio_simulaciones_ad <- Sys.time()

resultados_simulaciones_ad <- do.call(
  rbind,
  lapply(estructuras_simulacion_ad, function(estructura) {
    
    do.call(
      rbind,
      lapply(seq_len(nrow(escenarios_simulacion_ad)), function(i) {
        
        escenario <- escenarios_simulacion_ad[i, ]
        
        # Generacion de respuestas artificiales
        
        datos_simulados <- generar_respuestas_simulacion_ad(
          estructura,
          escenario,
          n_simulaciones_ad
        )
        
        # Estrategias de ponderacion
        
        estrategias_pesos <- list(
          Invernadero = estructura$pesos_invernadero,
          Propietario = estructura$pesos_propietario
        )
        
        # Evaluacion de ambas ponderaciones
        
        do.call(
          rbind,
          lapply(names(estrategias_pesos), function(ponderacion) {
            
            message(
              "Simulando: ",
              estructura$variable,
              " | ",
              escenario$escenario,
              " | ",
              ponderacion
            )
            
            resultado <- evaluar_simulaciones_ad(
              respuestas = datos_simulados$respuestas,
              categorias = estructura$categorias,
              permutaciones = estructura$permutaciones,
              pesos = estrategias_pesos[[ponderacion]]
            )
            
            data.frame(
              variable = estructura$variable,
              escenario = escenario$escenario,
              ponderacion = ponderacion,
              simulacion = seq_len(n_simulaciones_ad),
              F_observado = resultado$F_observados,
              n_extremos = resultado$n_extremos,
              p_permutacional = resultado$valores_p,
              rechazo = resultado$valores_p <=
                alfa_simulaciones_ad,
              stringsAsFactors = FALSE
            )
          })
        )
      })
    )
  })
)

rownames(resultados_simulaciones_ad) <- NULL

# Tiempo de ejecucion

tiempo_fin_simulaciones_ad <- Sys.time()

duracion_simulaciones_ad <- as.numeric(
  difftime(
    tiempo_fin_simulaciones_ad,
    tiempo_inicio_simulaciones_ad,
    units = "secs"
  )
)

# Numero esperado de contrastes

n_contrastes_simulados_esperados_ad <-
  length(estructuras_simulacion_ad) *
  nrow(escenarios_simulacion_ad) *
  2L *
  n_simulaciones_ad

# Validaciones de integridad

stopifnot(
  nrow(resultados_simulaciones_ad) ==
    n_contrastes_simulados_esperados_ad,
  !anyNA(resultados_simulaciones_ad),
  all(is.finite(resultados_simulaciones_ad$F_observado)),
  all(resultados_simulaciones_ad$F_observado >= 0),
  all(resultados_simulaciones_ad$p_permutacional > 0),
  all(resultados_simulaciones_ad$p_permutacional <= 1),
  all(resultados_simulaciones_ad$n_extremos >= 0),
  all(
    resultados_simulaciones_ad$n_extremos <=
      n_permutaciones_simulacion_ad
  ),
  all(
    abs(
      resultados_simulaciones_ad$p_permutacional -
        (1 + resultados_simulaciones_ad$n_extremos) /
        (n_permutaciones_simulacion_ad + 1)
    ) < 1e-12
  ),
  anyDuplicated(
    resultados_simulaciones_ad[
      , c("variable", "escenario", "ponderacion", "simulacion")
    ]
  ) == 0L
)

# Comprobacion del numero de simulaciones por combinacion

frecuencias_simulaciones_ad <- with(
  resultados_simulaciones_ad,
  table(variable, escenario, ponderacion)
)

stopifnot(
  all(frecuencias_simulaciones_ad == n_simulaciones_ad)
)

# Resumen general de la ejecucion

resumen_ejecucion_simulaciones_ad <- data.frame(
  n_contrastes_esperados =
    n_contrastes_simulados_esperados_ad,
  n_contrastes_obtenidos =
    nrow(resultados_simulaciones_ad),
  n_combinaciones =
    length(frecuencias_simulaciones_ad),
  min_simulaciones_combinacion =
    min(frecuencias_simulaciones_ad),
  max_simulaciones_combinacion =
    max(frecuencias_simulaciones_ad),
  n_valores_ausentes =
    sum(is.na(resultados_simulaciones_ad)),
  p_minimo =
    min(resultados_simulaciones_ad$p_permutacional),
  p_maximo =
    max(resultados_simulaciones_ad$p_permutacional),
  duracion_segundos =
    duracion_simulaciones_ad,
  validacion_correcta = TRUE
)

# Comprobaciones

dim(resultados_simulaciones_ad)

print(resumen_ejecucion_simulaciones_ad)

print(frecuencias_simulaciones_ad)

# 7.8.4.3. Evaluacion del error de tipo I

# 7.8.4.3.1. Frecuencias empiricas de rechazo

resumen_error_tipo_I_ad <- do.call(
  rbind,
  lapply(names(estructuras_simulacion_ad), function(variable) {
    
    do.call(
      rbind,
      lapply(escenarios_simulacion_ad$escenario, function(escenario) {
        
        do.call(
          rbind,
          lapply(c("Invernadero", "Propietario"), function(ponderacion) {
            
            # Seleccion de los resultados
            
            datos <- resultados_simulaciones_ad[
              resultados_simulaciones_ad$variable == variable &
                resultados_simulaciones_ad$escenario == escenario &
                resultados_simulaciones_ad$ponderacion == ponderacion,
              ,
              drop = FALSE
            ]
            
            # Frecuencia empirica de rechazo
            
            n_simulaciones <- nrow(datos)
            
            n_rechazos <- sum(datos$rechazo)
            
            tasa_rechazo <- n_rechazos / n_simulaciones
            
            # Intervalo de confianza binomial exacto
            
            intervalo <- binom.test(
              n_rechazos,
              n_simulaciones,
              p = alfa_simulaciones_ad,
              conf.level = 0.95
            )$conf.int
            
            # Clasificacion diagnostica
            
            comportamiento <- if (
              tasa_rechazo <
              intervalo_referencia_tipo_I_ad["inferior"]
            ) {
              
              "Conservador"
              
            } else if (
              tasa_rechazo >
              intervalo_referencia_tipo_I_ad["superior"]
            ) {
              
              "Liberal"
              
            } else {
              
              "Compatible"
            }
            
            # Resumen de resultados
            
            data.frame(
              variable = variable,
              escenario = escenario,
              ponderacion = ponderacion,
              n_simulaciones = n_simulaciones,
              n_rechazos = n_rechazos,
              tasa_rechazo = tasa_rechazo,
              tasa_rechazo_pct = 100 * tasa_rechazo,
              IC95_inferior_pct = 100 * intervalo[1],
              IC95_superior_pct = 100 * intervalo[2],
              desviacion_nominal_pp =
                100 * (tasa_rechazo - alfa_simulaciones_ad),
              comportamiento = comportamiento,
              stringsAsFactors = FALSE
            )
          })
        )
      })
    )
  })
)

rownames(resumen_error_tipo_I_ad) <- NULL

# Validaciones de integridad

stopifnot(
  nrow(resumen_error_tipo_I_ad) == 40L,
  all(
    resumen_error_tipo_I_ad$n_simulaciones ==
      n_simulaciones_ad
  ),
  sum(resumen_error_tipo_I_ad$n_rechazos) ==
    sum(resultados_simulaciones_ad$rechazo),
  all(resumen_error_tipo_I_ad$tasa_rechazo >= 0),
  all(resumen_error_tipo_I_ad$tasa_rechazo <= 1),
  all(
    resumen_error_tipo_I_ad$IC95_inferior_pct <=
      resumen_error_tipo_I_ad$tasa_rechazo_pct
  ),
  all(
    resumen_error_tipo_I_ad$IC95_superior_pct >=
      resumen_error_tipo_I_ad$tasa_rechazo_pct
  ),
  !anyNA(resumen_error_tipo_I_ad)
)

# Comprobaciones

print(resumen_error_tipo_I_ad)

table(
  resumen_error_tipo_I_ad$ponderacion,
  resumen_error_tipo_I_ad$comportamiento
)

# 7.8.4.3.2. Comparacion pareada de ponderaciones

resumen_comparacion_ponderaciones_ad <- do.call(
  rbind,
  lapply(names(estructuras_simulacion_ad), function(variable) {
    
    do.call(
      rbind,
      lapply(escenarios_simulacion_ad$escenario, function(escenario) {
        
        # Seleccion de ambas ponderaciones
        
        datos_inv <- subset(
          resultados_simulaciones_ad,
          variable == variable & escenario == escenario
        )
        
        datos_inv <- resultados_simulaciones_ad[
          resultados_simulaciones_ad$variable == variable &
            resultados_simulaciones_ad$escenario == escenario &
            resultados_simulaciones_ad$ponderacion == "Invernadero",
          ,
          drop = FALSE
        ]
        
        datos_prop <- resultados_simulaciones_ad[
          resultados_simulaciones_ad$variable == variable &
            resultados_simulaciones_ad$escenario == escenario &
            resultados_simulaciones_ad$ponderacion == "Propietario",
          ,
          drop = FALSE
        ]
        
        # Ordenacion y comprobacion del emparejamiento
        
        datos_inv <- datos_inv[
          order(datos_inv$simulacion), , drop = FALSE
        ]
        
        datos_prop <- datos_prop[
          order(datos_prop$simulacion), , drop = FALSE
        ]
        
        stopifnot(
          nrow(datos_inv) == n_simulaciones_ad,
          nrow(datos_prop) == n_simulaciones_ad,
          identical(
            datos_inv$simulacion,
            datos_prop$simulacion
          )
        )
        
        # Clasificacion de las decisiones pareadas
        
        ambos_no <- sum(
          !datos_inv$rechazo & !datos_prop$rechazo
        )
        
        ambos_si <- sum(
          datos_inv$rechazo & datos_prop$rechazo
        )
        
        solo_inv <- sum(
          datos_inv$rechazo & !datos_prop$rechazo
        )
        
        solo_prop <- sum(
          !datos_inv$rechazo & datos_prop$rechazo
        )
        
        n_discordantes <- solo_inv + solo_prop
        
        # Prueba exacta de McNemar
        
        p_mcnemar <- if (n_discordantes == 0L) {
          
          1
          
        } else {
          
          binom.test(
            solo_inv,
            n_discordantes,
            p = 0.5
          )$p.value
        }
        
        # Resumen de la comparacion
        
        data.frame(
          variable = variable,
          escenario = escenario,
          n_simulaciones = nrow(datos_inv),
          ambos_no_rechazan = ambos_no,
          ambos_rechazan = ambos_si,
          solo_invernadero = solo_inv,
          solo_propietario = solo_prop,
          n_discordantes = n_discordantes,
          concordancia_pct =
            100 * (ambos_no + ambos_si) / nrow(datos_inv),
          tasa_invernadero_pct =
            100 * mean(datos_inv$rechazo),
          tasa_propietario_pct =
            100 * mean(datos_prop$rechazo),
          diferencia_pp =
            100 * (solo_inv - solo_prop) / nrow(datos_inv),
          p_mcnemar_exacto = p_mcnemar
        )
      })
    )
  })
)

rownames(resumen_comparacion_ponderaciones_ad) <- NULL

# Correccion por comparaciones multiples

resumen_comparacion_ponderaciones_ad$p_mcnemar_BH <-
  p.adjust(
    resumen_comparacion_ponderaciones_ad$p_mcnemar_exacto,
    method = "BH"
  )

# Validaciones

stopifnot(
  nrow(resumen_comparacion_ponderaciones_ad) == 20L,
  all(
    with(
      resumen_comparacion_ponderaciones_ad,
      ambos_no_rechazan + ambos_rechazan +
        solo_invernadero + solo_propietario
    ) == n_simulaciones_ad
  ),
  all(
    with(
      resumen_comparacion_ponderaciones_ad,
      abs(
        diferencia_pp -
          (tasa_invernadero_pct - tasa_propietario_pct)
      )
    ) < 1e-10
  ),
  !anyNA(resumen_comparacion_ponderaciones_ad)
)

# Comprobaciones

print(resumen_comparacion_ponderaciones_ad)

range(
  resumen_comparacion_ponderaciones_ad$concordancia_pct
)

sum(
  resumen_comparacion_ponderaciones_ad$p_mcnemar_BH < 0.05
)

# 7.8.5. Evaluacion del estadistico robusto CR2

# 7.8.5.2. Implementacion y validacion computacional

# 7.8.5.2.2. Ejemplo artificial controlado

datos_validacion_cr2_ad <- data.frame(
  invernadero = paste0("I", 1:9),
  propietario = factor(
    c("P1", "P1", "P2",
      "P3", "P3", "P4",
      "P5", "P5", "P6")
  ),
  categoria = factor(
    rep(c("A", "B", "C"), each = 3)
  ),
  respuesta = c(
    -2, -1, 0.5,
    1, 2, 1.5,
    3, 4, 2.5
  ),
  peso_invernadero = rep(1, 9),
  peso_propietario = c(
    0.5, 0.5, 1,
    0.5, 0.5, 1,
    0.5, 0.5, 1
  )
)

# Comprobaciones

print(datos_validacion_cr2_ad)

table(
  datos_validacion_cr2_ad$propietario,
  datos_validacion_cr2_ad$categoria
)

tapply(
  datos_validacion_cr2_ad$peso_propietario,
  datos_validacion_cr2_ad$propietario,
  sum
)

# 7.8.5.2.3. Modelo lineal y covarianza robusta CR2

modelo_validacion_cr2_ad <- lm(
  respuesta ~ categoria,
  data = datos_validacion_cr2_ad,
  weights = peso_invernadero
)

# Matriz de covarianzas robusta por propietario

vcov_validacion_cr2_ad <- clubSandwich::vcovCR(
  modelo_validacion_cr2_ad,
  cluster = datos_validacion_cr2_ad$propietario,
  type = "CR2",
  inverse_var = FALSE
)

# Validacion de la matriz de covarianzas

matriz_cr2_ad <- as.matrix(vcov_validacion_cr2_ad)

autovalores_cr2_ad <- eigen(
  matriz_cr2_ad,
  symmetric = TRUE,
  only.values = TRUE
)$values

resumen_validacion_cr2_ad <- data.frame(
  n_observaciones = nobs(modelo_validacion_cr2_ad),
  n_propietarios = nlevels(
    datos_validacion_cr2_ad$propietario
  ),
  n_coeficientes = length(
    coef(modelo_validacion_cr2_ad)
  ),
  n_filas_covarianza = nrow(matriz_cr2_ad),
  n_columnas_covarianza = ncol(matriz_cr2_ad),
  matriz_finita = all(is.finite(matriz_cr2_ad)),
  matriz_simetrica = isSymmetric(
    matriz_cr2_ad,
    tol = 1e-10
  ),
  rango_matriz = qr(matriz_cr2_ad)$rank,
  autovalor_minimo = min(autovalores_cr2_ad),
  definida_positiva = all(autovalores_cr2_ad > 0)
)

# Comprobaciones

print(coef(modelo_validacion_cr2_ad))

print(matriz_cr2_ad)

print(resumen_validacion_cr2_ad)

# 7.8.5.2.4. Calculo del estadistico de Wald robusto

# 7.8.5.2.4.1. Matriz de covarianzas del contraste

matriz_restricciones_cr2_ad <- rbind(
  c(0, 1, 0),
  c(0, 0, 1)
)
colnames(matriz_restricciones_cr2_ad) <-
  names(coef(modelo_validacion_cr2_ad))

rownames(matriz_restricciones_cr2_ad) <-
  c("B_vs_A", "C_vs_A")

# Coeficientes incluidos en el contraste

coeficientes_contraste_cr2_ad <-
  matriz_restricciones_cr2_ad %*%
  coef(modelo_validacion_cr2_ad)

# Matriz de covarianzas del contraste

covarianza_contraste_cr2_ad <-
  matriz_restricciones_cr2_ad %*%
  matriz_cr2_ad %*%
  t(matriz_restricciones_cr2_ad)

# Autovalores

autovalores_contraste_cr2_ad <- eigen(
  covarianza_contraste_cr2_ad,
  symmetric = TRUE,
  only.values = TRUE
)$values

# Validacion

resumen_covarianza_contraste_cr2_ad <- data.frame(
  n_restricciones = nrow(matriz_restricciones_cr2_ad),
  n_filas = nrow(covarianza_contraste_cr2_ad),
  n_columnas = ncol(covarianza_contraste_cr2_ad),
  matriz_finita = all(
    is.finite(covarianza_contraste_cr2_ad)
  ),
  matriz_simetrica = isSymmetric(
    covarianza_contraste_cr2_ad,
    tol = 1e-10
  ),
  rango_matriz = qr(
    covarianza_contraste_cr2_ad
  )$rank,
  determinante = det(
    covarianza_contraste_cr2_ad
  ),
  autovalor_minimo = min(
    autovalores_contraste_cr2_ad
  ),
  definida_positiva = all(
    autovalores_contraste_cr2_ad > 0
  )
)

# Comprobaciones

print(coeficientes_contraste_cr2_ad)

print(covarianza_contraste_cr2_ad)

print(resumen_covarianza_contraste_cr2_ad)

# 7.8.5.2.4.2. Calculo y validacion del estadistico de Wald

# Calculo matricial directo

W_manual_cr2_ad <- as.numeric(
  crossprod(
    coeficientes_contraste_cr2_ad,
    solve(
      covarianza_contraste_cr2_ad,
      coeficientes_contraste_cr2_ad
    )
  )
)

n_restricciones_cr2_ad <- nrow(
  matriz_restricciones_cr2_ad
)

F_manual_cr2_ad <-
  W_manual_cr2_ad / n_restricciones_cr2_ad

# Calculo mediante clubSandwich

wald_referencia_cr2_ad <- clubSandwich::Wald_test(
  modelo_validacion_cr2_ad,
  constraints = matriz_restricciones_cr2_ad,
  vcov = vcov_validacion_cr2_ad,
  test = "chi-sq"
)

F_referencia_cr2_ad <- as.numeric(
  wald_referencia_cr2_ad$Fstat
)

W_referencia_cr2_ad <-
  F_referencia_cr2_ad * n_restricciones_cr2_ad

# Comparacion de ambos procedimientos

resumen_validacion_wald_cr2_ad <- data.frame(
  n_restricciones = n_restricciones_cr2_ad,
  W_manual = W_manual_cr2_ad,
  W_referencia = W_referencia_cr2_ad,
  F_manual = F_manual_cr2_ad,
  F_referencia = F_referencia_cr2_ad,
  diferencia_W = abs(
    W_manual_cr2_ad - W_referencia_cr2_ad
  ),
  diferencia_F = abs(
    F_manual_cr2_ad - F_referencia_cr2_ad
  ),
  coincidencia = abs(
    F_manual_cr2_ad - F_referencia_cr2_ad
  ) < 1e-10
)

# Validaciones

stopifnot(
  is.finite(W_manual_cr2_ad),
  is.finite(F_manual_cr2_ad),
  W_manual_cr2_ad >= 0,
  F_manual_cr2_ad >= 0,
  resumen_validacion_wald_cr2_ad$coincidencia
)

# Comprobaciones

print(wald_referencia_cr2_ad)

print(resumen_validacion_wald_cr2_ad)


# 7.8.5.2.5. Aproximacion HTZ para muestras pequenas

wald_htz_cr2_ad <- clubSandwich::Wald_test(
  modelo_validacion_cr2_ad,
  constraints = matriz_restricciones_cr2_ad,
  vcov = vcov_validacion_cr2_ad,
  test = "HTZ"
)

# Comparacion de las aproximaciones inferenciales

resumen_aproximaciones_cr2_ad <- data.frame(
  metodo = c("Chi-cuadrado", "HTZ"),
  estadistico_F = c(
    wald_referencia_cr2_ad$Fstat,
    wald_htz_cr2_ad$Fstat
  ),
  gl_numerador = c(
    wald_referencia_cr2_ad$df_num,
    wald_htz_cr2_ad$df_num
  ),
  gl_denominador = c(
    wald_referencia_cr2_ad$df_denom,
    wald_htz_cr2_ad$df_denom
  ),
  valor_p = c(
    wald_referencia_cr2_ad$p_val,
    wald_htz_cr2_ad$p_val
  )
)

# Comprobaciones

print(wald_htz_cr2_ad)

print(resumen_aproximaciones_cr2_ad)

# 7.8.5.2.6. Implementacion de la funcion general CR2

# 7.8.5.2.6.1. Funcion general de referencia

calcular_contraste_cr2_ad <- function(
    respuesta,
    categorias,
    propietarios,
    pesos = rep(1, length(respuesta)),
    tolerancia = 1e-10
) {
  
  categorias <- droplevels(factor(categorias))
  propietarios <- droplevels(factor(propietarios))
  
  n <- length(respuesta)
  k <- nlevels(categorias)
  
  # Validacion de las entradas
  
  stopifnot(
    length(categorias) == n,
    length(propietarios) == n,
    length(pesos) == n,
    all(is.finite(respuesta)),
    all(is.finite(pesos)),
    all(pesos > 0),
    !anyNA(categorias),
    !anyNA(propietarios),
    k >= 2L,
    n > k
  )
  
  # Homogeneidad de categorias por propietario
  
  tabla_propietarios <- table(
    propietarios,
    categorias
  )
  
  stopifnot(
    all(rowSums(tabla_propietarios > 0) == 1L),
    all(colSums(tabla_propietarios > 0) >= 2L)
  )
  
  # Datos del modelo
  
  datos <- data.frame(
    respuesta = respuesta,
    categoria = categorias,
    propietario = propietarios,
    peso = pesos
  )
  
  modelo <- lm(
    respuesta ~ categoria,
    data = datos,
    weights = peso
  )
  # Deteccion de degeneracion residual numerica
  
  amplitud_respuesta <- diff(range(respuesta))
  
  tolerancia_residual <- 100 * .Machine$double.eps
  
  degeneracion_residual <-
    amplitud_respuesta == 0 ||
    max(abs(residuals(modelo))) / amplitud_respuesta <=
    tolerancia_residual
  
  if (degeneracion_residual) {
    
    return(data.frame(
      W = NA_real_,
      F_CR2 = NA_real_,
      F_HTZ = NA_real_,
      gl_numerador = k - 1L,
      gl_denominador_HTZ = NA_real_,
      p_HTZ = NA_real_,
      contraste_valido = FALSE
    ))
    
  }
  # Deteccion de degeneracion entre propietarios
  
  indices_propietarios <- split(
    seq_len(n),
    propietarios
  )
  
  medias_propietarios <- vapply(
    indices_propietarios,
    function(indices) {
      weighted.mean(
        respuesta[indices],
        pesos[indices]
      )
    },
    numeric(1)
  )
  
  categorias_propietarios <- vapply(
    indices_propietarios,
    function(indices) {
      as.character(categorias[indices[1]])
    },
    character(1)
  )
  
  amplitudes_entre_propietarios <- tapply(
    medias_propietarios,
    categorias_propietarios,
    function(x) diff(range(x))
  )
  
  degeneracion_propietarios <-
    max(amplitudes_entre_propietarios) /
    amplitud_respuesta <= tolerancia_residual
  
  if (degeneracion_propietarios) {
    
    return(data.frame(
      W = NA_real_,
      F_CR2 = NA_real_,
      F_HTZ = NA_real_,
      gl_numerador = k - 1L,
      gl_denominador_HTZ = NA_real_,
      p_HTZ = NA_real_,
      contraste_valido = FALSE
    ))
    
  }
  # Covarianza robusta CR2
  
  covarianza <- clubSandwich::vcovCR(
    modelo,
    cluster = datos$propietario,
    type = "CR2",
    inverse_var = FALSE
  )
  
  # Restricciones del contraste global
  
  restricciones <- diag(k)[-1, , drop = FALSE]
  
  colnames(restricciones) <- names(coef(modelo))
  
  coeficientes_contraste <-
    restricciones %*% coef(modelo)
  
  covarianza_contraste <-
    restricciones %*%
    as.matrix(covarianza) %*%
    t(restricciones)
  
  # Comprobacion de estabilidad numerica
  
  autovalores <- eigen(
    covarianza_contraste,
    symmetric = TRUE,
    only.values = TRUE
  )$values
  
  contraste_valido <-
    all(is.finite(autovalores)) &&
    max(autovalores) > 0 &&
    min(autovalores) >
    tolerancia * max(autovalores)
  
  # Identificacion de contrastes degenerados
  
  if (!contraste_valido) {
    
    return(data.frame(
      W = NA_real_,
      F_CR2 = NA_real_,
      F_HTZ = NA_real_,
      gl_numerador = k - 1L,
      gl_denominador_HTZ = NA_real_,
      p_HTZ = NA_real_,
      contraste_valido = FALSE
    ))
    
  }
  
  # Estadistico de Wald robusto
  
  W <- as.numeric(
    crossprod(
      coeficientes_contraste,
      solve(
        covarianza_contraste,
        coeficientes_contraste
      )
    )
  )
  
  F_CR2 <- W / (k - 1L)
  
  # Aproximacion HTZ
  
  resultado_htz <- clubSandwich::Wald_test(
    modelo,
    constraints = restricciones,
    vcov = covarianza,
    test = "HTZ"
  )
  
  # Resultados
  
  data.frame(
    W = W,
    F_CR2 = F_CR2,
    F_HTZ = resultado_htz$Fstat,
    gl_numerador = resultado_htz$df_num,
    gl_denominador_HTZ = resultado_htz$df_denom,
    p_HTZ = resultado_htz$p_val,
    contraste_valido = TRUE
  )
  
}

# Primera comprobacion de la funcion

print(is.function(calcular_contraste_cr2_ad))

# 7.8.5.2.6.2. Validacion de ambas ponderaciones

resultado_cr2_invernadero_ad <- calcular_contraste_cr2_ad(
  respuesta = datos_validacion_cr2_ad$respuesta,
  categorias = datos_validacion_cr2_ad$categoria,
  propietarios = datos_validacion_cr2_ad$propietario,
  pesos = datos_validacion_cr2_ad$peso_invernadero
)

resultado_cr2_propietario_ad <- calcular_contraste_cr2_ad(
  respuesta = datos_validacion_cr2_ad$respuesta,
  categorias = datos_validacion_cr2_ad$categoria,
  propietarios = datos_validacion_cr2_ad$propietario,
  pesos = datos_validacion_cr2_ad$peso_propietario
)

# Tabla conjunta de resultados

resumen_validacion_ponderaciones_cr2_ad <- rbind(
  cbind(
    ponderacion = "Invernadero",
    resultado_cr2_invernadero_ad
  ),
  cbind(
    ponderacion = "Propietario",
    resultado_cr2_propietario_ad
  )
)

# Comparacion con los resultados previos

stopifnot(
  all(
    resumen_validacion_ponderaciones_cr2_ad$contraste_valido
  ),
  abs(
    resultado_cr2_invernadero_ad$W -
      W_manual_cr2_ad
  ) < 1e-10,
  abs(
    resultado_cr2_invernadero_ad$F_CR2 -
      F_manual_cr2_ad
  ) < 1e-10,
  abs(
    resultado_cr2_invernadero_ad$F_HTZ -
      wald_htz_cr2_ad$Fstat
  ) < 1e-10,
  abs(
    resultado_cr2_invernadero_ad$gl_denominador_HTZ -
      wald_htz_cr2_ad$df_denom
  ) < 1e-10,
  abs(
    resultado_cr2_invernadero_ad$p_HTZ -
      wald_htz_cr2_ad$p_val
  ) < 1e-10,
  all(is.finite(
    resumen_validacion_ponderaciones_cr2_ad$F_CR2
  )),
  all(is.finite(
    resumen_validacion_ponderaciones_cr2_ad$F_HTZ
  )),
  all(
    resumen_validacion_ponderaciones_cr2_ad$gl_denominador_HTZ > 0
  ),
  all(
    resumen_validacion_ponderaciones_cr2_ad$p_HTZ >= 0 &
      resumen_validacion_ponderaciones_cr2_ad$p_HTZ <= 1
  )
)

# Comprobacion

print(resumen_validacion_ponderaciones_cr2_ad)

# 7.8.5.2.6.3. Validacion matematica independiente
# de la ponderacion por propietario

# Diferencias teoricas entre medias

coeficientes_teoricos_prop_cr2_ad <- c(
  2,
  3.5
)

# Matriz teorica de covarianzas del contraste

covarianza_teorica_prop_cr2_ad <- matrix(
  c(
    1, 1,
    1, 1.25
  ),
  nrow = 2,
  byrow = TRUE
)

# Estadistico de Wald teorico

W_teorico_prop_cr2_ad <- as.numeric(
  crossprod(
    coeficientes_teoricos_prop_cr2_ad,
    solve(
      covarianza_teorica_prop_cr2_ad,
      coeficientes_teoricos_prop_cr2_ad
    )
  )
)

F_teorico_prop_cr2_ad <-
  W_teorico_prop_cr2_ad / 2

# Comparacion con la funcion general

resumen_validacion_teorica_prop_cr2_ad <- data.frame(
  W_teorico = W_teorico_prop_cr2_ad,
  W_funcion = resultado_cr2_propietario_ad$W,
  F_teorico = F_teorico_prop_cr2_ad,
  F_funcion = resultado_cr2_propietario_ad$F_CR2,
  diferencia_W = abs(
    W_teorico_prop_cr2_ad -
      resultado_cr2_propietario_ad$W
  ),
  diferencia_F = abs(
    F_teorico_prop_cr2_ad -
      resultado_cr2_propietario_ad$F_CR2
  )
)

resumen_validacion_teorica_prop_cr2_ad$coincidencia <-
  with(
    resumen_validacion_teorica_prop_cr2_ad,
    diferencia_W < 1e-10 &
      diferencia_F < 1e-10
  )

# Validacion

stopifnot(
  resumen_validacion_teorica_prop_cr2_ad$coincidencia
)

# Comprobacion

print(resumen_validacion_teorica_prop_cr2_ad)

# 7.8.5.2.7. Validacion numerica y computacional

# 7.8.5.2.7.1. Invariancia del estadistico CR2

resumen_invariancia_cr2_ad <- do.call(
  rbind,
  lapply(
    c("Invernadero", "Propietario"),
    function(ponderacion) {
      
      datos <- datos_validacion_cr2_ad
      
      pesos <- if (ponderacion == "Invernadero") {
        datos$peso_invernadero
      } else {
        datos$peso_propietario
      }
      
      referencia <- calcular_contraste_cr2_ad(
        datos$respuesta,
        datos$categoria,
        datos$propietario,
        pesos
      )
      
      orden <- rev(seq_len(nrow(datos)))
      
      resultados <- list(
        
        Traslacion = calcular_contraste_cr2_ad(
          datos$respuesta + 10,
          datos$categoria,
          datos$propietario,
          pesos
        ),
        
        Escalado = calcular_contraste_cr2_ad(
          datos$respuesta * 3,
          datos$categoria,
          datos$propietario,
          pesos
        ),
        
        Categoria_referencia = calcular_contraste_cr2_ad(
          datos$respuesta,
          relevel(datos$categoria, ref = "C"),
          datos$propietario,
          pesos
        ),
        
        Orden_observaciones = calcular_contraste_cr2_ad(
          datos$respuesta[orden],
          datos$categoria[orden],
          datos$propietario[orden],
          pesos[orden]
        ),
        
        Escalado_pesos = calcular_contraste_cr2_ad(
          datos$respuesta,
          datos$categoria,
          datos$propietario,
          pesos * 5
        )
        
      )
      
      do.call(
        rbind,
        lapply(
          names(resultados),
          function(prueba) {
            
            resultado <- resultados[[prueba]]
            
            data.frame(
              ponderacion = ponderacion,
              prueba = prueba,
              F_referencia = referencia$F_CR2,
              F_transformado = resultado$F_CR2,
              diferencia_F = abs(
                referencia$F_CR2 - resultado$F_CR2
              ),
              diferencia_p_HTZ = abs(
                referencia$p_HTZ - resultado$p_HTZ
              ),
              contraste_valido = resultado$contraste_valido
            )
            
          }
        )
      )
      
    }
  )
)

resumen_invariancia_cr2_ad$coincidencia <-
  with(
    resumen_invariancia_cr2_ad,
    contraste_valido &
      diferencia_F < 1e-10 &
      diferencia_p_HTZ < 1e-10
  )

# Validaciones

stopifnot(
  nrow(resumen_invariancia_cr2_ad) == 10L,
  all(resumen_invariancia_cr2_ad$coincidencia)
)

# Comprobacion

print(resumen_invariancia_cr2_ad)

# 7.8.5.2.7.2. Validacion de casos degenerados

respuestas_degeneradas_cr2_ad <- list(
  
  D1_respuesta_constante = rep(0, 9),
  
  D2_constante_por_categoria = rep(
    c(1, 2, 3),
    each = 3
  ),
  
  D3_varianza_nula_parcial =
    datos_validacion_cr2_ad$respuesta
  
)

resumen_degenerados_cr2_ad <- do.call(
  rbind,
  lapply(
    c("Invernadero", "Propietario"),
    function(ponderacion) {
      
      datos <- datos_validacion_cr2_ad
      
      pesos <- if (ponderacion == "Invernadero") {
        datos$peso_invernadero
      } else {
        datos$peso_propietario
      }
      
      do.call(
        rbind,
        lapply(
          names(respuestas_degeneradas_cr2_ad),
          function(escenario) {
            
            resultado <- calcular_contraste_cr2_ad(
              respuesta =
                respuestas_degeneradas_cr2_ad[[escenario]],
              categorias = datos$categoria,
              propietarios = datos$propietario,
              pesos = pesos
            )
            
            data.frame(
              ponderacion = ponderacion,
              escenario = escenario,
              F_CR2 = resultado$F_CR2,
              p_HTZ = resultado$p_HTZ,
              contraste_valido =
                resultado$contraste_valido,
              validez_esperada =
                escenario == "D3_varianza_nula_parcial"
            )
            
          }
        )
      )
      
    }
  )
)

resumen_degenerados_cr2_ad$coincidencia <-
  with(
    resumen_degenerados_cr2_ad,
    contraste_valido == validez_esperada
  )

# Comprobacion diagnostica

print(resumen_degenerados_cr2_ad)

# 7.8.5.2.7.3. Diagnostico de degeneracion numerica

datos_diagnostico_cr2_ad <- datos_validacion_cr2_ad

datos_diagnostico_cr2_ad$respuesta <-
  respuestas_degeneradas_cr2_ad$D2_constante_por_categoria

modelo_diagnostico_cr2_ad <- lm(
  respuesta ~ categoria,
  data = datos_diagnostico_cr2_ad,
  weights = peso_propietario
)

residuos_diagnostico_cr2_ad <-
  residuals(modelo_diagnostico_cr2_ad)

resumen_diagnostico_cr2_ad <- data.frame(
  residuo_minimo = min(
    residuos_diagnostico_cr2_ad
  ),
  residuo_maximo = max(
    residuos_diagnostico_cr2_ad
  ),
  maximo_residuo_absoluto = max(
    abs(residuos_diagnostico_cr2_ad)
  ),
  suma_cuadrados_residuos = sum(
    residuos_diagnostico_cr2_ad^2
  ),
  amplitud_respuesta = diff(
    range(datos_diagnostico_cr2_ad$respuesta)
  ),
  precision_maquina = .Machine$double.eps
)

# Comprobaciones

print(residuos_diagnostico_cr2_ad)

print(resumen_diagnostico_cr2_ad)

# 7.8.5.2.7.7. Degeneracion entre propietarios

respuesta_d4_cr2_ad <- c(
  -2, 0, -1,
  0, 2,  1,
  2, 4,  3
)

resumen_d4_cr2_ad <- rbind(
  
  cbind(
    ponderacion = "Invernadero",
    calcular_contraste_cr2_ad(
      respuesta = respuesta_d4_cr2_ad,
      categorias = datos_validacion_cr2_ad$categoria,
      propietarios = datos_validacion_cr2_ad$propietario,
      pesos = datos_validacion_cr2_ad$peso_invernadero
    )
  ),
  
  cbind(
    ponderacion = "Propietario",
    calcular_contraste_cr2_ad(
      respuesta = respuesta_d4_cr2_ad,
      categorias = datos_validacion_cr2_ad$categoria,
      propietarios = datos_validacion_cr2_ad$propietario,
      pesos = datos_validacion_cr2_ad$peso_propietario
    )
  )
  
)

# Comprobacion diagnostica

print(resumen_d4_cr2_ad)

# 7.8.5.2.7.8. Diagnostico de degeneracion entre propietarios

datos_diagnostico_d4_cr2_ad <- datos_validacion_cr2_ad

datos_diagnostico_d4_cr2_ad$respuesta <-
  respuesta_d4_cr2_ad

# Medias de respuesta por propietario y categoria

medias_propietarios_d4_cr2_ad <- aggregate(
  respuesta ~ propietario + categoria,
  data = datos_diagnostico_d4_cr2_ad,
  FUN = mean
)

# Amplitud de las medias de propietarios
# dentro de cada categoria

amplitudes_categorias_d4_cr2_ad <- aggregate(
  respuesta ~ categoria,
  data = medias_propietarios_d4_cr2_ad,
  FUN = function(x) diff(range(x))
)

names(amplitudes_categorias_d4_cr2_ad)[2] <-
  "amplitud_entre_propietarios"

# Resumen diagnostico

resumen_diagnostico_d4_cr2_ad <- data.frame(
  n_propietarios = nrow(
    medias_propietarios_d4_cr2_ad
  ),
  n_categorias = nrow(
    amplitudes_categorias_d4_cr2_ad
  ),
  amplitud_respuesta = diff(
    range(respuesta_d4_cr2_ad)
  ),
  maxima_amplitud_entre_propietarios = max(
    amplitudes_categorias_d4_cr2_ad$
      amplitud_entre_propietarios
  ),
  degeneracion_entre_propietarios = all(
    amplitudes_categorias_d4_cr2_ad$
      amplitud_entre_propietarios == 0
  )
)

# Comprobaciones

print(medias_propietarios_d4_cr2_ad)

print(amplitudes_categorias_d4_cr2_ad)

print(resumen_diagnostico_d4_cr2_ad)

# 7.8.5.2.8. Optimizacion computacional del estadistico CR2

# 7.8.5.2.8.1. Evaluacion del coste computacional

n_pruebas_tiempo_cr2_ad <- 100L

tiempo_referencia_cr2_ad <- system.time({
  
  for (i in seq_len(n_pruebas_tiempo_cr2_ad)) {
    
    resultado_tiempo_cr2_ad <- calcular_contraste_cr2_ad(
      respuesta = datos_validacion_cr2_ad$respuesta,
      categorias = datos_validacion_cr2_ad$categoria,
      propietarios = datos_validacion_cr2_ad$propietario,
      pesos = datos_validacion_cr2_ad$peso_invernadero
    )
    
  }
  
})

segundos_por_contraste_cr2_ad <-
  as.numeric(tiempo_referencia_cr2_ad["elapsed"]) /
  n_pruebas_tiempo_cr2_ad

resumen_coste_computacional_cr2_ad <- data.frame(
  n_pruebas = n_pruebas_tiempo_cr2_ad,
  tiempo_total_segundos = as.numeric(
    tiempo_referencia_cr2_ad["elapsed"]
  ),
  segundos_por_contraste = segundos_por_contraste_cr2_ad,
  horas_estimadas_M2 =
    segundos_por_contraste_cr2_ad * 40000000 / 3600,
  minutos_estimados_M3 =
    segundos_por_contraste_cr2_ad * 40000 / 60
)

# Comprobacion

print(resumen_coste_computacional_cr2_ad)

# 7.8.5.2.8.2. Preparacion de la estructura optimizada

preparar_estructura_cr2_ad <- function(
    propietarios,
    pesos = rep(1, length(propietarios))
) {
  
  propietarios <- droplevels(factor(propietarios))
  
  n <- length(propietarios)
  
  stopifnot(
    n >= 2L,
    !anyNA(propietarios),
    length(pesos) == n,
    all(is.finite(pesos)),
    all(pesos > 0)
  )
  
  indices <- split(
    seq_len(n),
    propietarios
  )
  
  # Comprobar pesos constantes dentro de propietario
  
  pesos_constantes <- vapply(
    indices,
    function(i) length(unique(pesos[i])) == 1L,
    logical(1)
  )
  
  stopifnot(all(pesos_constantes))
  
  # Numero de invernaderos por propietario
  
  n_invernaderos <- lengths(indices)
  
  # Peso individual dentro de cada propietario
  
  peso_individual <- vapply(
    indices,
    function(i) pesos[i[1]],
    numeric(1)
  )
  
  # Peso total de cada propietario
  
  peso_total <- n_invernaderos * peso_individual
  
  data.frame(
    propietario = names(indices),
    n_invernaderos = as.integer(n_invernaderos),
    peso_individual = as.numeric(peso_individual),
    peso_total = as.numeric(peso_total)
  )
  
}

# Validacion con ambas ponderaciones

estructura_cr2_invernadero_ad <-
  preparar_estructura_cr2_ad(
    datos_validacion_cr2_ad$propietario,
    datos_validacion_cr2_ad$peso_invernadero
  )

estructura_cr2_propietario_ad <-
  preparar_estructura_cr2_ad(
    datos_validacion_cr2_ad$propietario,
    datos_validacion_cr2_ad$peso_propietario
  )

# Comprobaciones

print(estructura_cr2_invernadero_ad)

print(estructura_cr2_propietario_ad)

# 7.8.5.2.8.3. Calculo matricial de medias por propietario

calcular_medias_propietarios_cr2_ad <- function(
    respuestas,
    propietarios
) {
  
  propietarios <- droplevels(factor(propietarios))
  
  stopifnot(
    is.matrix(respuestas),
    nrow(respuestas) >= 1L,
    ncol(respuestas) == length(propietarios),
    all(is.finite(respuestas)),
    !anyNA(propietarios)
  )
  
  indices <- split(
    seq_along(propietarios),
    propietarios
  )
  
  medias <- matrix(
    NA_real_,
    nrow = nrow(respuestas),
    ncol = length(indices),
    dimnames = list(
      rownames(respuestas),
      names(indices)
    )
  )
  
  for (j in seq_along(indices)) {
    
    medias[, j] <- rowMeans(
      respuestas[, indices[[j]], drop = FALSE]
    )
    
  }
  
  stopifnot(all(is.finite(medias)))
  
  medias
  
}

# Matriz artificial de respuestas

matriz_respuestas_cr2_ad <- rbind(
  Original = datos_validacion_cr2_ad$respuesta,
  Traslacion = datos_validacion_cr2_ad$respuesta + 10,
  Escalado = datos_validacion_cr2_ad$respuesta * 3,
  Degenerado_D4 = respuesta_d4_cr2_ad
)

# Calculo matricial

medias_validacion_cr2_ad <-
  calcular_medias_propietarios_cr2_ad(
    respuestas = matriz_respuestas_cr2_ad,
    propietarios = datos_validacion_cr2_ad$propietario
  )

# Comprobaciones

print(dim(medias_validacion_cr2_ad))

print(medias_validacion_cr2_ad)

# 7.8.5.2.8.4. Covarianza CR2 optimizada por categoria

calcular_varianzas_cr2_ad <- function(
    medias_propietarios,
    categorias_propietarios,
    estructura
) {
  
  categorias <- droplevels(
    factor(categorias_propietarios)
  )
  
  stopifnot(
    is.matrix(medias_propietarios),
    all(is.finite(medias_propietarios)),
    ncol(medias_propietarios) == nrow(estructura),
    length(categorias) == nrow(estructura),
    identical(
      colnames(medias_propietarios),
      estructura$propietario
    ),
    !anyNA(categorias),
    nlevels(categorias) >= 2L,
    all(table(categorias) >= 2L)
  )
  
  medias_categorias <- matrix(
    NA_real_,
    nrow = nrow(medias_propietarios),
    ncol = nlevels(categorias),
    dimnames = list(
      rownames(medias_propietarios),
      levels(categorias)
    )
  )
  
  varianzas_categorias <- medias_categorias
  
  for (g in levels(categorias)) {
    
    indices <- which(categorias == g)
    
    n_j <- estructura$n_invernaderos[indices]
    w_j <- estructura$peso_individual[indices]
    W_j <- estructura$peso_total[indices]
    
    W_g <- sum(W_j)
    
    # Proporcion del peso total de la categoria
    
    h_j <- W_j / W_g
    
    # Factor de ajuste CR2
    # Matriz de trabajo identidad
    
    denominador <- 1 - 2 * h_j +
      n_j * sum(n_j * w_j^2) / W_g^2
    
    stopifnot(all(denominador > 0))
    
    a_j <- 1 / sqrt(denominador)
    
    # Medias de los propietarios de la categoria
    
    submatriz <- medias_propietarios[
      , indices, drop = FALSE
    ]
    
    # Media ponderada de la categoria
    
    media_g <- as.vector(
      submatriz %*% h_j
    )
    
    # Desviaciones respecto a la media ponderada
    
    desviaciones <- sweep(
      submatriz,
      1,
      media_g,
      FUN = "-"
    )
    
    # Contribuciones robustas CR2
    
    contribuciones <- sweep(
      desviaciones,
      2,
      h_j * a_j,
      FUN = "*"
    )
    
    medias_categorias[, g] <- media_g
    
    varianzas_categorias[, g] <-
      rowSums(contribuciones^2)
    
  }
  
  stopifnot(
    all(is.finite(medias_categorias)),
    all(is.finite(varianzas_categorias)),
    all(varianzas_categorias >= 0)
  )
  
  list(
    medias = medias_categorias,
    varianzas = varianzas_categorias
  )
  
}

# Categorias de los propietarios del ejemplo artificial

categorias_propietarios_cr2_ad <- c(
  "A", "A", "B", "B", "C", "C"
)

# Ponderacion por invernadero

resultado_varianzas_inv_cr2_ad <-
  calcular_varianzas_cr2_ad(
    medias_validacion_cr2_ad,
    categorias_propietarios_cr2_ad,
    estructura_cr2_invernadero_ad
  )

# Ponderacion por propietario

resultado_varianzas_prop_cr2_ad <-
  calcular_varianzas_cr2_ad(
    medias_validacion_cr2_ad,
    categorias_propietarios_cr2_ad,
    estructura_cr2_propietario_ad
  )

# Comprobaciones

print(resultado_varianzas_inv_cr2_ad)

print(resultado_varianzas_prop_cr2_ad)

# 7.8.5.2.8.5. Estadistico de Wald CR2 optimizado

calcular_wald_optimizado_cr2_ad <- function(
    medias,
    varianzas,
    tolerancia = 1e-10
) {
  
  stopifnot(
    is.matrix(medias),
    is.matrix(varianzas),
    identical(dim(medias), dim(varianzas)),
    nrow(medias) >= 1L,
    ncol(medias) >= 2L,
    all(is.finite(medias)),
    all(is.finite(varianzas)),
    all(varianzas >= 0)
  )
  
  k <- ncol(medias)
  
  # Matriz de restricciones
  
  restricciones <- cbind(
    -rep(1, k - 1L),
    diag(k - 1L)
  )
  
  # Inicializacion de resultados
  
  resultados <- rep(NA_real_, nrow(medias))
  
  names(resultados) <- rownames(medias)
  
  for (i in seq_len(nrow(medias))) {
    
    # Diferencias entre medias
    
    diferencias <- restricciones %*%
      medias[i, ]
    
    # Covarianza de las medias de categorias
    
    covarianza <- diag(
      varianzas[i, ],
      nrow = k,
      ncol = k
    )
    
    # Covarianza del contraste
    
    covarianza_contraste <-
      restricciones %*%
      covarianza %*%
      t(restricciones)
    
    # Comprobacion de estabilidad numerica
    
    autovalores <- eigen(
      covarianza_contraste,
      symmetric = TRUE,
      only.values = TRUE
    )$values
    
    contraste_valido <-
      all(is.finite(autovalores)) &&
      max(autovalores) > 0 &&
      min(autovalores) >
      tolerancia * max(autovalores)
    
    if (!contraste_valido) {
      next
    }
    
    # Estadistico de Wald
    
    W <- as.numeric(
      crossprod(
        diferencias,
        solve(
          covarianza_contraste,
          diferencias
        )
      )
    )
    
    resultados[i] <- W / (k - 1L)
    
  }
  
  resultados
  
}

# Validacion con ponderacion por invernadero

F_optimizado_inv_cr2_ad <-
  calcular_wald_optimizado_cr2_ad(
    resultado_varianzas_inv_cr2_ad$medias,
    resultado_varianzas_inv_cr2_ad$varianzas
  )

# Validacion con ponderacion por propietario

F_optimizado_prop_cr2_ad <-
  calcular_wald_optimizado_cr2_ad(
    resultado_varianzas_prop_cr2_ad$medias,
    resultado_varianzas_prop_cr2_ad$varianzas
  )

# Tabla conjunta de resultados

resumen_wald_optimizado_cr2_ad <- data.frame(
  respuesta = rownames(medias_validacion_cr2_ad),
  F_invernadero = as.numeric(
    F_optimizado_inv_cr2_ad
  ),
  F_propietario = as.numeric(
    F_optimizado_prop_cr2_ad
  )
)

# Comprobacion

print(resumen_wald_optimizado_cr2_ad)

# 7.8.5.2.8.6. Validacion con diseno desequilibrado

datos_desequilibrados_cr2_ad <- data.frame(
  propietario = factor(
    rep(
      paste0("P", 1:9),
      times = c(2, 1, 3, 1, 2, 1, 2, 3, 1)
    )
  ),
  categoria = factor(
    rep(c("A", "B", "C"), times = c(3, 6, 7))
  ),
  respuesta = c(
    -2, -1, 0.5,
    1, 2, 3, 0.5, 2, 4,
    3, 4, 5, 2, 3, 6, 1
  )
)

datos_desequilibrados_cr2_ad$peso_invernadero <- 1

frecuencias_desequilibradas_cr2_ad <- table(
  datos_desequilibrados_cr2_ad$propietario
)

datos_desequilibrados_cr2_ad$peso_propietario <-
  1 / as.numeric(
    frecuencias_desequilibradas_cr2_ad[
      as.character(
        datos_desequilibrados_cr2_ad$propietario
      )
    ]
  )

# Comparacion de ambas implementaciones

resumen_desequilibrado_cr2_ad <- do.call(
  rbind,
  lapply(
    c("Invernadero", "Propietario"),
    function(ponderacion) {
      
      datos <- datos_desequilibrados_cr2_ad
      
      pesos <- if (ponderacion == "Invernadero") {
        datos$peso_invernadero
      } else {
        datos$peso_propietario
      }
      
      # Funcion de referencia
      
      referencia <- calcular_contraste_cr2_ad(
        datos$respuesta,
        datos$categoria,
        datos$propietario,
        pesos
      )
      
      # Implementacion optimizada
      
      estructura <- preparar_estructura_cr2_ad(
        datos$propietario,
        pesos
      )
      
      medias <- calcular_medias_propietarios_cr2_ad(
        matrix(datos$respuesta, nrow = 1),
        datos$propietario
      )
      
      categorias_propietarios <- datos$categoria[
        match(
          estructura$propietario,
          as.character(datos$propietario)
        )
      ]
      
      componentes <- calcular_varianzas_cr2_ad(
        medias,
        categorias_propietarios,
        estructura
      )
      
      F_optimizado <- calcular_wald_optimizado_cr2_ad(
        componentes$medias,
        componentes$varianzas
      )
      
      diferencia <- abs(
        referencia$F_CR2 - F_optimizado
      )
      
      data.frame(
        ponderacion = ponderacion,
        F_referencia = referencia$F_CR2,
        F_optimizado = as.numeric(F_optimizado),
        diferencia = as.numeric(diferencia),
        coincidencia = referencia$contraste_valido &
          is.finite(F_optimizado) &
          diferencia < 1e-10
      )
      
    }
  )
)

# Comprobaciones

print(
  table(
    datos_desequilibrados_cr2_ad$propietario,
    datos_desequilibrados_cr2_ad$categoria
  )
)

print(resumen_desequilibrado_cr2_ad)

# 7.8.5.2.8.7. Validacion con asignaciones permutacionales

set.seed(789L)

datos_perm_cr2_ad <- datos_desequilibrados_cr2_ad

ids_prop_perm_cr2_ad <- levels(
  datos_perm_cr2_ad$propietario
)

categorias_originales_cr2_ad <- as.character(
  datos_perm_cr2_ad$categoria[
    match(
      ids_prop_perm_cr2_ad,
      as.character(datos_perm_cr2_ad$propietario)
    )
  ]
)

# Generacion de asignaciones distintas

asignaciones_validacion_cr2_ad <- matrix(
  categorias_originales_cr2_ad,
  nrow = 1
)

while (nrow(asignaciones_validacion_cr2_ad) < 21L) {
  
  candidata <- sample(categorias_originales_cr2_ad)
  
  clave <- paste(candidata, collapse = "|")
  
  claves_existentes <- apply(
    asignaciones_validacion_cr2_ad,
    1,
    paste,
    collapse = "|"
  )
  
  if (!clave %in% claves_existentes) {
    
    asignaciones_validacion_cr2_ad <- rbind(
      asignaciones_validacion_cr2_ad,
      candidata
    )
    
  }
  
}

colnames(asignaciones_validacion_cr2_ad) <-
  ids_prop_perm_cr2_ad

# Medias por propietario

medias_perm_cr2_ad <-
  calcular_medias_propietarios_cr2_ad(
    matrix(datos_perm_cr2_ad$respuesta, nrow = 1),
    datos_perm_cr2_ad$propietario
  )

# Comparacion de las implementaciones

resumen_validacion_perm_cr2_ad <- do.call(
  rbind,
  lapply(
    c("Invernadero", "Propietario"),
    function(ponderacion) {
      
      pesos <- if (ponderacion == "Invernadero") {
        datos_perm_cr2_ad$peso_invernadero
      } else {
        datos_perm_cr2_ad$peso_propietario
      }
      
      estructura <- preparar_estructura_cr2_ad(
        datos_perm_cr2_ad$propietario,
        pesos
      )
      
      do.call(
        rbind,
        lapply(
          seq_len(nrow(asignaciones_validacion_cr2_ad)),
          function(b) {
            
            categorias_prop <-
              asignaciones_validacion_cr2_ad[b, ]
            
            categorias_inv <- categorias_prop[
              match(
                as.character(
                  datos_perm_cr2_ad$propietario
                ),
                ids_prop_perm_cr2_ad
              )
            ]
            
            referencia <- calcular_contraste_cr2_ad(
              datos_perm_cr2_ad$respuesta,
              categorias_inv,
              datos_perm_cr2_ad$propietario,
              pesos
            )
            
            componentes <- calcular_varianzas_cr2_ad(
              medias_perm_cr2_ad,
              categorias_prop,
              estructura
            )
            
            F_optimizado <-
              calcular_wald_optimizado_cr2_ad(
                componentes$medias,
                componentes$varianzas
              )
            
            diferencia <- abs(
              referencia$F_CR2 - F_optimizado
            )
            
            coincidencia <- if (
              !referencia$contraste_valido
            ) {
              is.na(F_optimizado)
            } else {
              is.finite(F_optimizado) &&
                diferencia < 1e-10
            }
            
            data.frame(
              ponderacion = ponderacion,
              asignacion = b - 1L,
              F_referencia = referencia$F_CR2,
              F_optimizado = as.numeric(F_optimizado),
              diferencia = as.numeric(diferencia),
              coincidencia = coincidencia
            )
            
          }
        )
      )
      
    }
  )
)

# Resumen de las comprobaciones

resumen_equivalencia_perm_cr2_ad <- data.frame(
  n_comparaciones = nrow(
    resumen_validacion_perm_cr2_ad
  ),
  n_coincidencias = sum(
    resumen_validacion_perm_cr2_ad$coincidencia
  ),
  n_discrepancias = sum(
    !resumen_validacion_perm_cr2_ad$coincidencia
  ),
  n_degenerados_referencia = sum(
    is.na(resumen_validacion_perm_cr2_ad$F_referencia)
  ),
  n_degenerados_optimizado = sum(
    is.na(resumen_validacion_perm_cr2_ad$F_optimizado)
  ),
  diferencia_maxima = max(
    resumen_validacion_perm_cr2_ad$diferencia,
    na.rm = TRUE
  ),
  validacion_correcta = all(
    resumen_validacion_perm_cr2_ad$coincidencia
  )
)

# Comprobacion

print(resumen_equivalencia_perm_cr2_ad)

# 7.8.5.2.8.8. Vectorizacion del estadistico de Wald

calcular_wald_vectorizado_cr2_ad <- function(
    medias,
    varianzas,
    tolerancia = 1e-10
) {
  
  stopifnot(
    is.matrix(medias),
    is.matrix(varianzas),
    identical(dim(medias), dim(varianzas)),
    nrow(medias) >= 1L,
    ncol(medias) >= 2L,
    all(is.finite(medias)),
    all(is.finite(varianzas)),
    all(varianzas >= 0)
  )
  
  k <- ncol(medias)
  
  resultados <- rep(NA_real_, nrow(medias))
  
  names(resultados) <- rownames(medias)
  
  # Identificacion de filas con varianzas positivas
  # y suficientemente alejadas de la singularidad
  
  varianza_maxima <- apply(varianzas, 1, max)
  varianza_minima <- apply(varianzas, 1, min)
  
  indices_regulares <- which(
    varianza_maxima > 0 &
      varianza_minima >
      k * tolerancia * varianza_maxima
  )
  
  # Calculo vectorizado de los casos regulares
  
  if (length(indices_regulares) > 0L) {
    
    M <- medias[
      indices_regulares, , drop = FALSE
    ]
    
    V <- varianzas[
      indices_regulares, , drop = FALSE
    ]
    
    # Centrado para mejorar la estabilidad numerica
    
    M <- sweep(M, 1, M[, 1], FUN = "-")
    
    pesos_precision <- 1 / V
    
    media_precision <- rowSums(
      M * pesos_precision
    ) / rowSums(pesos_precision)
    
    desviaciones <- sweep(
      M,
      1,
      media_precision,
      FUN = "-"
    )
    
    resultados[indices_regulares] <-
      rowSums(desviaciones^2 / V) / (k - 1L)
    
  }
  
  # Casos especiales: varianzas nulas o pequenas
  
  indices_especiales <- setdiff(
    seq_len(nrow(medias)),
    indices_regulares
  )
  
  if (length(indices_especiales) > 0L) {
    
    resultados[indices_especiales] <-
      calcular_wald_optimizado_cr2_ad(
        medias[
          indices_especiales, , drop = FALSE
        ],
        varianzas[
          indices_especiales, , drop = FALSE
        ],
        tolerancia = tolerancia
      )
    
  }
  
  resultados
  
}

# Primera validacion con ambas ponderaciones

F_vectorizado_inv_cr2_ad <-
  calcular_wald_vectorizado_cr2_ad(
    resultado_varianzas_inv_cr2_ad$medias,
    resultado_varianzas_inv_cr2_ad$varianzas
  )

F_vectorizado_prop_cr2_ad <-
  calcular_wald_vectorizado_cr2_ad(
    resultado_varianzas_prop_cr2_ad$medias,
    resultado_varianzas_prop_cr2_ad$varianzas
  )

resumen_wald_vectorizado_cr2_ad <- data.frame(
  respuesta = rownames(medias_validacion_cr2_ad),
  F_matricial_inv = as.numeric(
    F_optimizado_inv_cr2_ad
  ),
  F_vectorizado_inv = as.numeric(
    F_vectorizado_inv_cr2_ad
  ),
  F_matricial_prop = as.numeric(
    F_optimizado_prop_cr2_ad
  ),
  F_vectorizado_prop = as.numeric(
    F_vectorizado_prop_cr2_ad
  )
)

# Comprobacion

print(resumen_wald_vectorizado_cr2_ad)

# 7.8.5.2.8.9. Validacion de la ruta vectorizada

set.seed(987L)

matriz_validacion_vectorizada_cr2_ad <- matrix(
  rnorm(1000L * nrow(datos_desequilibrados_cr2_ad)),
  nrow = 1000L
)

medias_validacion_vectorizada_cr2_ad <-
  calcular_medias_propietarios_cr2_ad(
    matriz_validacion_vectorizada_cr2_ad,
    datos_desequilibrados_cr2_ad$propietario
  )

resumen_ruta_vectorizada_cr2_ad <- do.call(
  rbind,
  lapply(
    c("Invernadero", "Propietario"),
    function(ponderacion) {
      
      datos <- datos_desequilibrados_cr2_ad
      
      pesos <- if (ponderacion == "Invernadero") {
        datos$peso_invernadero
      } else {
        datos$peso_propietario
      }
      
      estructura <- preparar_estructura_cr2_ad(
        datos$propietario,
        pesos
      )
      
      categorias_prop <- datos$categoria[
        match(
          estructura$propietario,
          as.character(datos$propietario)
        )
      ]
      
      componentes <- calcular_varianzas_cr2_ad(
        medias_validacion_vectorizada_cr2_ad,
        categorias_prop,
        estructura
      )
      
      # Identificacion de casos regulares
      
      V <- componentes$varianzas
      
      casos_regulares <-
        apply(V, 1, max) > 0 &
        apply(V, 1, min) >
        ncol(V) * 1e-10 * apply(V, 1, max)
      
      # Implementacion matricial
      
      F_matricial <- calcular_wald_optimizado_cr2_ad(
        componentes$medias,
        componentes$varianzas
      )
      
      # Implementacion vectorizada
      
      F_vectorizado <- calcular_wald_vectorizado_cr2_ad(
        componentes$medias,
        componentes$varianzas
      )
      
      # Comparacion numerica
      
      diferencias <- abs(
        F_matricial - F_vectorizado
      )
      
      coincidencias <-
        is.finite(F_matricial) &
        is.finite(F_vectorizado) &
        diferencias <=
        1e-10 * pmax(1, abs(F_matricial))
      
      data.frame(
        ponderacion = ponderacion,
        n_respuestas = nrow(V),
        n_casos_regulares = sum(casos_regulares),
        n_casos_especiales = sum(!casos_regulares),
        n_coincidencias = sum(coincidencias),
        diferencia_maxima = max(
          diferencias,
          na.rm = TRUE
        ),
        diferencia_relativa_maxima = max(
          diferencias / pmax(1, abs(F_matricial)),
          na.rm = TRUE
        ),
        validacion_correcta = all(coincidencias)
      )
      
    }
  )
)

# Validaciones

stopifnot(
  all(resumen_ruta_vectorizada_cr2_ad$validacion_correcta),
  all(resumen_ruta_vectorizada_cr2_ad$n_casos_regulares > 0)
)

# Comprobacion

print(resumen_ruta_vectorizada_cr2_ad)

# 7.8.5.2.8.10. Evaluacion del rendimiento computacional

n_repeticiones_vectorizacion_cr2_ad <- 10L

componentes_tiempo_cr2_ad <- calcular_varianzas_cr2_ad(
  medias_validacion_vectorizada_cr2_ad,
  datos_desequilibrados_cr2_ad$categoria[
    match(
      levels(datos_desequilibrados_cr2_ad$propietario),
      as.character(
        datos_desequilibrados_cr2_ad$propietario
      )
    )
  ],
  preparar_estructura_cr2_ad(
    datos_desequilibrados_cr2_ad$propietario,
    datos_desequilibrados_cr2_ad$peso_invernadero
  )
)

# Tiempo de la implementacion matricial

tiempo_matricial_cr2_ad <- system.time({
  
  for (i in seq_len(n_repeticiones_vectorizacion_cr2_ad)) {
    
    calcular_wald_optimizado_cr2_ad(
      componentes_tiempo_cr2_ad$medias,
      componentes_tiempo_cr2_ad$varianzas
    )
    
  }
  
})

# Tiempo de la implementacion vectorizada

tiempo_vectorizado_cr2_ad <- system.time({
  
  for (i in seq_len(n_repeticiones_vectorizacion_cr2_ad)) {
    
    calcular_wald_vectorizado_cr2_ad(
      componentes_tiempo_cr2_ad$medias,
      componentes_tiempo_cr2_ad$varianzas
    )
    
  }
  
})

# Resumen del rendimiento

resumen_rendimiento_vectorizado_cr2_ad <- data.frame(
  n_evaluaciones =
    n_repeticiones_vectorizacion_cr2_ad *
    nrow(componentes_tiempo_cr2_ad$medias),
  
  tiempo_matricial_segundos = as.numeric(
    tiempo_matricial_cr2_ad["elapsed"]
  ),
  
  tiempo_vectorizado_segundos = as.numeric(
    tiempo_vectorizado_cr2_ad["elapsed"]
  )
)

resumen_rendimiento_vectorizado_cr2_ad$factor_aceleracion <-
  with(
    resumen_rendimiento_vectorizado_cr2_ad,
    tiempo_matricial_segundos /
      tiempo_vectorizado_segundos
  )

resumen_rendimiento_vectorizado_cr2_ad$reduccion_tiempo_pct <-
  with(
    resumen_rendimiento_vectorizado_cr2_ad,
    100 * (
      1 - tiempo_vectorizado_segundos /
        tiempo_matricial_segundos
    )
  )

# Comprobacion

print(resumen_rendimiento_vectorizado_cr2_ad)

# 7.8.5.2.8.11. Controles de degeneracion numerica

detectar_degeneracion_cr2_ad <- function(
    respuestas,
    medias_propietarios,
    categorias_propietarios,
    tolerancia = 100 * .Machine$double.eps
) {
  
  categorias <- droplevels(
    factor(categorias_propietarios)
  )
  
  stopifnot(
    is.matrix(respuestas),
    is.matrix(medias_propietarios),
    nrow(respuestas) == nrow(medias_propietarios),
    ncol(medias_propietarios) == length(categorias),
    all(is.finite(respuestas)),
    all(is.finite(medias_propietarios)),
    !anyNA(categorias),
    nlevels(categorias) >= 2L,
    all(table(categorias) >= 2L)
  )
  
  # Amplitud global de cada respuesta
  
  amplitudes_respuestas <- apply(
    respuestas,
    1,
    function(x) diff(range(x))
  )
  
  # Maxima amplitud entre propietarios
  # dentro de las categorias
  
  amplitudes_maximas <- numeric(
    nrow(respuestas)
  )
  
  for (g in levels(categorias)) {
    
    indices <- which(categorias == g)
    
    amplitudes_g <- apply(
      medias_propietarios[
        , indices, drop = FALSE
      ],
      1,
      function(x) diff(range(x))
    )
    
    amplitudes_maximas <- pmax(
      amplitudes_maximas,
      amplitudes_g
    )
    
  }
  
  # Deteccion de degeneracion completa
  
  degenerados <-
    amplitudes_respuestas == 0 |
    amplitudes_maximas <=
    tolerancia * amplitudes_respuestas
  
  names(degenerados) <- rownames(respuestas)
  
  degenerados
  
}

# Matriz de los cuatro escenarios degenerados

matriz_degenerados_cr2_ad <- rbind(
  D1 = respuestas_degeneradas_cr2_ad$
    D1_respuesta_constante,
  D2 = respuestas_degeneradas_cr2_ad$
    D2_constante_por_categoria,
  D3 = respuestas_degeneradas_cr2_ad$
    D3_varianza_nula_parcial,
  D4 = respuesta_d4_cr2_ad
)

medias_degenerados_cr2_ad <-
  calcular_medias_propietarios_cr2_ad(
    matriz_degenerados_cr2_ad,
    datos_validacion_cr2_ad$propietario
  )

degeneracion_detectada_cr2_ad <-
  detectar_degeneracion_cr2_ad(
    matriz_degenerados_cr2_ad,
    medias_degenerados_cr2_ad,
    categorias_propietarios_cr2_ad
  )

# Resumen de validacion

resumen_control_degeneracion_cr2_ad <- data.frame(
  escenario = rownames(matriz_degenerados_cr2_ad),
  degeneracion_detectada = as.logical(
    degeneracion_detectada_cr2_ad
  ),
  degeneracion_esperada = c(
    TRUE, TRUE, FALSE, TRUE
  )
)

resumen_control_degeneracion_cr2_ad$coincidencia <-
  with(
    resumen_control_degeneracion_cr2_ad,
    degeneracion_detectada == degeneracion_esperada
  )

# Comprobaciones

print(resumen_control_degeneracion_cr2_ad)

stopifnot(
  all(resumen_control_degeneracion_cr2_ad$coincidencia)
)

# 7.8.5.2.8.12. Funcion integrada CR2 optimizada

calcular_F_multiple_cr2_ad <- function(
    respuestas,
    categorias,
    propietarios,
    pesos = rep(1, ncol(respuestas)),
    tolerancia = 1e-10
) {
  
  categorias <- droplevels(factor(categorias))
  propietarios <- droplevels(factor(propietarios))
  
  stopifnot(
    is.matrix(respuestas),
    nrow(respuestas) >= 1L,
    ncol(respuestas) == length(categorias),
    ncol(respuestas) == length(propietarios),
    ncol(respuestas) == length(pesos),
    all(is.finite(respuestas)),
    all(is.finite(pesos)),
    all(pesos > 0),
    !anyNA(categorias),
    !anyNA(propietarios),
    nlevels(categorias) >= 2L
  )
  
  # Comprobacion del anidamiento
  
  tabla_propietarios <- table(
    propietarios,
    categorias
  )
  
  stopifnot(
    all(rowSums(tabla_propietarios > 0) == 1L),
    all(colSums(tabla_propietarios > 0) >= 2L)
  )
  
  # Estructura de propietarios y ponderaciones
  
  estructura <- preparar_estructura_cr2_ad(
    propietarios,
    pesos
  )
  
  # Categorias asignadas a los propietarios
  
  categorias_prop <- categorias[
    match(
      estructura$propietario,
      as.character(propietarios)
    )
  ]
  
  # Medias por propietario
  
  medias_prop <- calcular_medias_propietarios_cr2_ad(
    respuestas,
    propietarios
  )
  
  # Control de degeneracion entre propietarios
  
  degenerados <- detectar_degeneracion_cr2_ad(
    respuestas,
    medias_prop,
    categorias_prop
  )
  
  # Medias y varianzas robustas CR2
  
  componentes <- calcular_varianzas_cr2_ad(
    medias_prop,
    categorias_prop,
    estructura
  )
  
  # Control adicional de degeneracion residual
  
  amplitudes <- apply(
    respuestas,
    1,
    function(x) diff(range(x))
  )
  
  ajustados <- componentes$medias[
    , as.integer(categorias), drop = FALSE
  ]
  
  residuos_maximos <- apply(
    abs(respuestas - ajustados),
    1,
    max
  )
  
  degeneracion_residual <-
    amplitudes == 0 |
    residuos_maximos <=
    100 * .Machine$double.eps * amplitudes
  
  degenerados <- degenerados | degeneracion_residual
  
  # Inicializacion del estadistico
  
  resultados <- rep(NA_real_, nrow(respuestas))
  
  names(resultados) <- rownames(respuestas)
  
  indices_validos <- which(!degenerados)
  
  # Calculo vectorizado de Wald
  
  if (length(indices_validos) > 0L) {
    
    resultados[indices_validos] <-
      calcular_wald_vectorizado_cr2_ad(
        componentes$medias[
          indices_validos, , drop = FALSE
        ],
        componentes$varianzas[
          indices_validos, , drop = FALSE
        ],
        tolerancia = tolerancia
      )
    
  }
  
  resultados
  
}

# Validacion inicial de la funcion integrada

F_integrado_inv_cr2_ad <- calcular_F_multiple_cr2_ad(
  matriz_degenerados_cr2_ad,
  datos_validacion_cr2_ad$categoria,
  datos_validacion_cr2_ad$propietario,
  datos_validacion_cr2_ad$peso_invernadero
)

F_integrado_prop_cr2_ad <- calcular_F_multiple_cr2_ad(
  matriz_degenerados_cr2_ad,
  datos_validacion_cr2_ad$categoria,
  datos_validacion_cr2_ad$propietario,
  datos_validacion_cr2_ad$peso_propietario
)

# Resumen de resultados

resumen_funcion_integrada_cr2_ad <- data.frame(
  escenario = rownames(matriz_degenerados_cr2_ad),
  F_invernadero = as.numeric(
    F_integrado_inv_cr2_ad
  ),
  F_propietario = as.numeric(
    F_integrado_prop_cr2_ad
  ),
  valido_invernadero = is.finite(
    F_integrado_inv_cr2_ad
  ),
  valido_propietario = is.finite(
    F_integrado_prop_cr2_ad
  )
)

# Comprobacion

print(resumen_funcion_integrada_cr2_ad)

# 7.8.5.2.8.13. Validacion con estructuras reales del TFM

set.seed(159L)

resumen_validacion_real_cr2_ad <- do.call(
  rbind,
  lapply(
    names(estructuras_simulacion_ad),
    function(variable) {
      
      estructura <- estructuras_simulacion_ad[[variable]]
      
      propietarios <- factor(
        estructura$indice_propietario
      )
      
      respuestas <- matrix(
        rnorm(10L * estructura$n_invernaderos),
        nrow = 10L
      )
      
      # Asignacion original y cinco permutaciones
      
      asignaciones <- rbind(
        as.character(estructura$categorias),
        estructura$permutaciones[
          1:5, , drop = FALSE
        ]
      )
      
      do.call(
        rbind,
        lapply(
          c("Invernadero", "Propietario"),
          function(ponderacion) {
            
            pesos <- if (
              ponderacion == "Invernadero"
            ) {
              estructura$pesos_invernadero
            } else {
              estructura$pesos_propietario
            }
            
            do.call(
              rbind,
              lapply(
                seq_len(nrow(asignaciones)),
                function(b) {
                  
                  categorias <- factor(
                    asignaciones[b, ]
                  )
                  
                  # Implementacion optimizada
                  
                  F_optimizado <-
                    calcular_F_multiple_cr2_ad(
                      respuestas,
                      categorias,
                      propietarios,
                      pesos
                    )
                  
                  # Implementacion de referencia
                  
                  F_referencia <- vapply(
                    seq_len(nrow(respuestas)),
                    function(i) {
                      
                      calcular_contraste_cr2_ad(
                        respuestas[i, ],
                        categorias,
                        propietarios,
                        pesos
                      )$F_CR2
                      
                    },
                    numeric(1)
                  )
                  
                  diferencias <- abs(
                    F_referencia - F_optimizado
                  )
                  
                  diferencias_relativas <-
                    diferencias /
                    pmax(1, abs(F_referencia))
                  
                  coincidencias <-
                    (
                      is.na(F_referencia) &
                        is.na(F_optimizado)
                    ) |
                    (
                      is.finite(F_referencia) &
                        is.finite(F_optimizado) &
                        diferencias_relativas <= 1e-10
                    )
                  
                  data.frame(
                    variable = variable,
                    ponderacion = ponderacion,
                    asignacion = b - 1L,
                    respuesta = seq_len(
                      nrow(respuestas)
                    ),
                    F_referencia = F_referencia,
                    F_optimizado = F_optimizado,
                    diferencia = diferencias,
                    diferencia_relativa =
                      diferencias_relativas,
                    coincidencia = coincidencias
                  )
                  
                }
              )
            )
            
          }
        )
      )
      
    }
  )
)

# Resumen global de la validacion

resumen_equivalencia_real_cr2_ad <- data.frame(
  n_comparaciones = nrow(
    resumen_validacion_real_cr2_ad
  ),
  n_coincidencias = sum(
    resumen_validacion_real_cr2_ad$coincidencia
  ),
  n_discrepancias = sum(
    !resumen_validacion_real_cr2_ad$coincidencia
  ),
  n_degenerados_referencia = sum(
    is.na(resumen_validacion_real_cr2_ad$F_referencia)
  ),
  n_degenerados_optimizado = sum(
    is.na(resumen_validacion_real_cr2_ad$F_optimizado)
  ),
  diferencia_maxima = max(
    resumen_validacion_real_cr2_ad$diferencia,
    na.rm = TRUE
  ),
  diferencia_relativa_maxima = max(
    resumen_validacion_real_cr2_ad$diferencia_relativa,
    na.rm = TRUE
  ),
  validacion_correcta = all(
    resumen_validacion_real_cr2_ad$coincidencia
  )
)

# Comprobacion

print(resumen_equivalencia_real_cr2_ad)

# 7.8.5.2.8.14. Rendimiento de la funcion integrada CR2

set.seed(258L)

n_respuestas_rendimiento_cr2_ad <- 1000L
n_permutaciones_rendimiento_cr2_ad <- 100L

resumen_rendimiento_integrado_cr2_ad <- do.call(
  rbind,
  lapply(
    names(estructuras_simulacion_ad),
    function(variable) {
      
      estructura <- estructuras_simulacion_ad[[variable]]
      
      propietarios <- factor(
        estructura$indice_propietario
      )
      
      respuestas <- matrix(
        rnorm(
          n_respuestas_rendimiento_cr2_ad *
            estructura$n_invernaderos
        ),
        nrow = n_respuestas_rendimiento_cr2_ad
      )
      
      do.call(
        rbind,
        lapply(
          c("Invernadero", "Propietario"),
          function(ponderacion) {
            
            pesos <- if (
              ponderacion == "Invernadero"
            ) {
              estructura$pesos_invernadero
            } else {
              estructura$pesos_propietario
            }
            
            n_invalidos <- 0L
            
            tiempo <- system.time({
              
              for (b in seq_len(
                n_permutaciones_rendimiento_cr2_ad
              )) {
                
                estadisticos <-
                  calcular_F_multiple_cr2_ad(
                    respuestas,
                    estructura$permutaciones[b, ],
                    propietarios,
                    pesos
                  )
                
                n_invalidos <- n_invalidos +
                  sum(!is.finite(estadisticos))
                
              }
              
            })
            
            data.frame(
              variable = variable,
              ponderacion = ponderacion,
              n_evaluaciones =
                n_respuestas_rendimiento_cr2_ad *
                n_permutaciones_rendimiento_cr2_ad,
              n_invalidos = n_invalidos,
              tiempo_segundos = as.numeric(
                tiempo["elapsed"]
              )
            )
            
          }
        )
      )
      
    }
  )
)

# Resumen global del rendimiento

resumen_global_rendimiento_cr2_ad <- data.frame(
  n_evaluaciones = sum(
    resumen_rendimiento_integrado_cr2_ad$n_evaluaciones
  ),
  n_invalidos = sum(
    resumen_rendimiento_integrado_cr2_ad$n_invalidos
  ),
  tiempo_total_segundos = sum(
    resumen_rendimiento_integrado_cr2_ad$tiempo_segundos
  )
)

# Tiempo medio por evaluacion

resumen_global_rendimiento_cr2_ad$tiempo_por_evaluacion <-
  with(
    resumen_global_rendimiento_cr2_ad,
    tiempo_total_segundos / n_evaluaciones
  )

# Proyeccion para los cinco escenarios:
# 40 millones de evaluaciones, incluyendo observadas

resumen_global_rendimiento_cr2_ad$tiempo_estimado_M2_minutos <-
  resumen_global_rendimiento_cr2_ad$
  tiempo_por_evaluacion * 40000000 / 60

# Comprobaciones

print(resumen_rendimiento_integrado_cr2_ad)

print(resumen_global_rendimiento_cr2_ad)

# 7.8.5.2.9. Tratamiento de contrastes CR2 invalidos

calcular_limites_p_cr2_ad <- function(
    F_observado,
    n_extremos,
    n_invalidos,
    B
) {
  
  stopifnot(
    length(F_observado) == length(n_extremos),
    length(F_observado) == length(n_invalidos),
    length(B) == 1L,
    is.finite(B),
    B >= 1,
    B == floor(B),
    all(is.finite(n_extremos)),
    all(is.finite(n_invalidos)),
    all(n_extremos >= 0),
    all(n_invalidos >= 0),
    all(n_extremos == floor(n_extremos)),
    all(n_invalidos == floor(n_invalidos)),
    all(n_extremos + n_invalidos <= B)
  )
  
  observado_valido <-
    is.finite(F_observado) &
    F_observado >= 0
  
  p_inferior <- rep(
    NA_real_, length(F_observado)
  )
  
  p_superior <- p_inferior
  
  p_inferior[observado_valido] <-
    (1 + n_extremos[observado_valido]) /
    (B + 1)
  
  p_superior[observado_valido] <-
    (
      1 +
        n_extremos[observado_valido] +
        n_invalidos[observado_valido]
    ) / (B + 1)
  
  data.frame(
    observado_valido = observado_valido,
    n_extremos = n_extremos,
    n_invalidos = n_invalidos,
    p_inferior = p_inferior,
    p_superior = p_superior,
    p_conservador = p_superior
  )
  
}

# Validacion mediante cinco escenarios artificiales

validacion_limites_p_cr2_ad <-
  calcular_limites_p_cr2_ad(
    F_observado = c(5, 5, 5, NA, 5),
    n_extremos = c(29, 29, 49, 0, 0),
    n_invalidos = c(0, 10, 10, 0, 999),
    B = 999L
  )

validacion_limites_p_cr2_ad$escenario <- c(
  "Sin_invalidos",
  "Invalidos_sin_cambio_decision",
  "Invalidos_con_decision_incierta",
  "Observado_invalido",
  "Todas_permutaciones_invalidas"
)

# Comprobacion

print(validacion_limites_p_cr2_ad)

# 7.8.5.2.10. Contraste permutacional M2

evaluar_simulaciones_cr2_ad <- function(
    respuestas,
    categorias,
    propietarios,
    permutaciones,
    pesos = rep(1, ncol(respuestas)),
    tolerancia = 1e-12
) {
  
  stopifnot(
    is.matrix(respuestas),
    is.matrix(permutaciones),
    nrow(respuestas) >= 1L,
    nrow(permutaciones) >= 1L,
    ncol(respuestas) == ncol(permutaciones),
    ncol(respuestas) == length(categorias),
    ncol(respuestas) == length(propietarios),
    ncol(respuestas) == length(pesos),
    all(is.finite(respuestas)),
    !anyNA(permutaciones)
  )
  
  # Estadisticos observados
  
  F_observados <- calcular_F_multiple_cr2_ad(
    respuestas,
    categorias,
    propietarios,
    pesos
  )
  
  observados_validos <-
    is.finite(F_observados) &
    F_observados >= 0
  
  # Inicializacion de contadores
  
  n_extremos <- integer(nrow(respuestas))
  
  n_invalidos <- integer(nrow(respuestas))
  
  umbrales <- F_observados * (1 - tolerancia)
  
  B <- nrow(permutaciones)
  
  # Evaluacion de las asignaciones permutacionales
  
  for (b in seq_len(B)) {
    
    F_permutados <- calcular_F_multiple_cr2_ad(
      respuestas,
      permutaciones[b, ],
      propietarios,
      pesos
    )
    
    permutados_validos <-
      is.finite(F_permutados) &
      F_permutados >= 0
    
    # Registro de permutaciones invalidas
    
    n_invalidos <- n_invalidos +
      as.integer(!permutados_validos)
    
    # Comparacion de estadisticos validos
    
    indices_validos <- which(
      observados_validos &
        permutados_validos
    )
    
    n_extremos[indices_validos] <-
      n_extremos[indices_validos] +
      as.integer(
        F_permutados[indices_validos] >=
          umbrales[indices_validos]
      )
    
  }
  
  # Limites del valor p permutacional
  
  limites <- calcular_limites_p_cr2_ad(
    F_observados,
    n_extremos,
    n_invalidos,
    B
  )
  
  data.frame(
    F_observado = F_observados,
    observado_valido = limites$observado_valido,
    n_permutaciones = B,
    n_extremos = limites$n_extremos,
    n_invalidos = limites$n_invalidos,
    p_inferior = limites$p_inferior,
    p_superior = limites$p_superior,
    p_permutacional = limites$p_conservador
  )
  
}

# Validacion inicial reducida sobre Crop

set.seed(369L)

estructura_prueba_M2_ad <-
  estructuras_simulacion_ad[["Crop"]]

respuestas_prueba_M2_ad <- matrix(
  rnorm(
    10L * estructura_prueba_M2_ad$n_invernaderos
  ),
  nrow = 10L
)

resultado_prueba_M2_ad <-
  evaluar_simulaciones_cr2_ad(
    respuestas = respuestas_prueba_M2_ad,
    categorias = estructura_prueba_M2_ad$categorias,
    propietarios =
      estructura_prueba_M2_ad$indice_propietario,
    permutaciones =
      estructura_prueba_M2_ad$permutaciones[
        1:99, , drop = FALSE
      ],
    pesos =
      estructura_prueba_M2_ad$pesos_invernadero
  )

# Comprobaciones

dim(resultado_prueba_M2_ad)

print(resultado_prueba_M2_ad)

# 7.8.5.2.11. Validacion de los valores p de M2

resumen_validacion_p_M2_ad <- do.call(
  rbind,
  lapply(
    c("Invernadero", "Propietario"),
    function(ponderacion) {
      
      estructura <- estructura_prueba_M2_ad
      
      respuestas <- respuestas_prueba_M2_ad
      
      propietarios <- estructura$indice_propietario
      
      categorias <- estructura$categorias
      
      permutaciones <- estructura$permutaciones[
        1:99, , drop = FALSE
      ]
      
      pesos <- if (ponderacion == "Invernadero") {
        estructura$pesos_invernadero
      } else {
        estructura$pesos_propietario
      }
      
      B <- nrow(permutaciones)
      
      # Implementacion optimizada
      
      optimizado <- evaluar_simulaciones_cr2_ad(
        respuestas,
        categorias,
        propietarios,
        permutaciones,
        pesos
      )
      
      # Implementacion de referencia
      
      do.call(
        rbind,
        lapply(
          seq_len(nrow(respuestas)),
          function(i) {
            
            respuesta <- respuestas[i, ]
            
            F_observado <- calcular_contraste_cr2_ad(
              respuesta,
              categorias,
              propietarios,
              pesos
            )$F_CR2
            
            F_permutados <- vapply(
              seq_len(B),
              function(b) {
                
                calcular_contraste_cr2_ad(
                  respuesta,
                  permutaciones[b, ],
                  propietarios,
                  pesos
                )$F_CR2
                
              },
              numeric(1)
            )
            
            validos <- is.finite(F_permutados) &
              F_permutados >= 0
            
            n_invalidos <- sum(!validos)
            
            observado_valido <-
              is.finite(F_observado) &&
              F_observado >= 0
            
            n_extremos <- if (observado_valido) {
              
              sum(
                F_permutados[validos] >=
                  F_observado * (1 - 1e-12)
              )
              
            } else {
              0L
            }
            
            p_referencia <- if (observado_valido) {
              (1 + n_extremos + n_invalidos) /
                (B + 1)
            } else {
              NA_real_
            }
            
            p_optimizado <-
              optimizado$p_permutacional[i]
            
            coincidencia_p <- isTRUE(
              all.equal(
                p_referencia,
                p_optimizado,
                tolerance = 1e-12
              )
            )
            
            coincidencia_extremos <-
              n_extremos ==
              optimizado$n_extremos[i]
            
            coincidencia_invalidos <-
              n_invalidos ==
              optimizado$n_invalidos[i]
            
            data.frame(
              ponderacion = ponderacion,
              respuesta = i,
              p_referencia = p_referencia,
              p_optimizado = p_optimizado,
              diferencia_p = abs(
                p_referencia - p_optimizado
              ),
              coincidencia_p = coincidencia_p,
              coincidencia_extremos =
                coincidencia_extremos,
              coincidencia_invalidos =
                coincidencia_invalidos,
              coincidencia_global =
                coincidencia_p &
                coincidencia_extremos &
                coincidencia_invalidos
            )
            
          }
        )
      )
      
    }
  )
)

# Resumen global

resumen_equivalencia_p_M2_ad <- data.frame(
  n_comparaciones = nrow(
    resumen_validacion_p_M2_ad
  ),
  n_coincidencias_p = sum(
    resumen_validacion_p_M2_ad$coincidencia_p
  ),
  n_coincidencias_extremos = sum(
    resumen_validacion_p_M2_ad$
      coincidencia_extremos
  ),
  n_coincidencias_invalidos = sum(
    resumen_validacion_p_M2_ad$
      coincidencia_invalidos
  ),
  n_discrepancias = sum(
    !resumen_validacion_p_M2_ad$
      coincidencia_global
  ),
  diferencia_maxima_p = max(
    resumen_validacion_p_M2_ad$diferencia_p,
    na.rm = TRUE
  ),
  validacion_correcta = all(
    resumen_validacion_p_M2_ad$
      coincidencia_global
  )
)

# Comprobacion

print(resumen_equivalencia_p_M2_ad)

# 7.8.5.2.12. Validacion integrada de contrastes invalidos M2

# Enumeracion de todas las asignaciones posibles

asignaciones_invalidos_M2_ad <- as.matrix(
  expand.grid(
    rep(list(c("A", "B", "C")), 6L),
    stringsAsFactors = FALSE
  )
)

asignaciones_invalidos_M2_ad <-
  asignaciones_invalidos_M2_ad[
    rowSums(asignaciones_invalidos_M2_ad == "A") == 2L &
      rowSums(asignaciones_invalidos_M2_ad == "B") == 2L &
      rowSums(asignaciones_invalidos_M2_ad == "C") == 2L,
    , drop = FALSE
  ]

# Exclusion de la asignacion original

es_original_M2_ad <- apply(
  asignaciones_invalidos_M2_ad,
  1,
  function(x) {
    all(x == categorias_propietarios_cr2_ad)
  }
)

permutaciones_invalidos_M2_ad <-
  asignaciones_invalidos_M2_ad[
    !es_original_M2_ad, , drop = FALSE
  ]

# Expansion de propietarios a invernaderos

permutaciones_invalidos_inv_M2_ad <-
  permutaciones_invalidos_M2_ad[
    , as.integer(datos_validacion_cr2_ad$propietario),
    drop = FALSE
  ]

stopifnot(
  nrow(asignaciones_invalidos_M2_ad) == 90L,
  nrow(permutaciones_invalidos_inv_M2_ad) == 89L,
  ncol(permutaciones_invalidos_inv_M2_ad) == 9L
)

# Evaluacion de ambas ponderaciones

resumen_invalidos_M2_ad <- do.call(
  rbind,
  lapply(
    c("Invernadero", "Propietario"),
    function(ponderacion) {
      
      pesos <- if (ponderacion == "Invernadero") {
        datos_validacion_cr2_ad$peso_invernadero
      } else {
        datos_validacion_cr2_ad$peso_propietario
      }
      
      resultado <- evaluar_simulaciones_cr2_ad(
        respuestas = matriz_degenerados_cr2_ad,
        categorias = datos_validacion_cr2_ad$categoria,
        propietarios = datos_validacion_cr2_ad$propietario,
        permutaciones = permutaciones_invalidos_inv_M2_ad,
        pesos = pesos
      )
      
      data.frame(
        ponderacion = ponderacion,
        escenario = rownames(matriz_degenerados_cr2_ad),
        resultado,
        row.names = NULL
      )
      
    }
  )
)

# Comprobaciones globales

stopifnot(
  nrow(resumen_invalidos_M2_ad) == 8L,
  all(resumen_invalidos_M2_ad$n_permutaciones == 89L),
  all(
    resumen_invalidos_M2_ad$observado_valido ==
      (resumen_invalidos_M2_ad$escenario == "D3")
  ),
  all(
    is.na(resumen_invalidos_M2_ad$p_permutacional) ==
      !resumen_invalidos_M2_ad$observado_valido
  ),
  all(
    resumen_invalidos_M2_ad$n_invalidos[
      resumen_invalidos_M2_ad$escenario == "D1"
    ] == 89L
  ),
  all(
    resumen_invalidos_M2_ad$p_permutacional[
      resumen_invalidos_M2_ad$observado_valido
    ] ==
      resumen_invalidos_M2_ad$p_superior[
        resumen_invalidos_M2_ad$observado_valido
      ]
  )
)

# Comprobacion

print(resumen_invalidos_M2_ad)

# 7.8.5.2.13. Validacion final del tratamiento conservador M2

categorias_mixtas_M2_ad <- c(
  "A", "B", "A", "C", "B", "C"
)

categorias_mixtas_inv_M2_ad <-
  categorias_mixtas_M2_ad[
    as.integer(datos_validacion_cr2_ad$propietario)
  ]

# Exclusion de la nueva asignacion observada

es_original_mixta_M2_ad <- apply(
  asignaciones_invalidos_M2_ad,
  1,
  function(x) {
    all(x == categorias_mixtas_M2_ad)
  }
)

permutaciones_mixtas_M2_ad <-
  asignaciones_invalidos_M2_ad[
    !es_original_mixta_M2_ad,
    as.integer(datos_validacion_cr2_ad$propietario),
    drop = FALSE
  ]

# Evaluacion de ambas ponderaciones

resumen_conservador_M2_ad <- do.call(
  rbind,
  lapply(
    c("Invernadero", "Propietario"),
    function(ponderacion) {
      
      pesos <- if (ponderacion == "Invernadero") {
        datos_validacion_cr2_ad$peso_invernadero
      } else {
        datos_validacion_cr2_ad$peso_propietario
      }
      
      resultado <- evaluar_simulaciones_cr2_ad(
        respuestas = matrix(
          respuesta_d4_cr2_ad,
          nrow = 1L
        ),
        categorias = categorias_mixtas_inv_M2_ad,
        propietarios = datos_validacion_cr2_ad$propietario,
        permutaciones = permutaciones_mixtas_M2_ad,
        pesos = pesos
      )
      
      data.frame(
        ponderacion = ponderacion,
        resultado,
        row.names = NULL
      )
      
    }
  )
)

# Validacion del tratamiento conservador

stopifnot(
  nrow(resumen_conservador_M2_ad) == 2L,
  all(resumen_conservador_M2_ad$observado_valido),
  all(resumen_conservador_M2_ad$n_permutaciones == 89L),
  all(resumen_conservador_M2_ad$n_invalidos == 6L),
  all(
    resumen_conservador_M2_ad$p_superior >
      resumen_conservador_M2_ad$p_inferior
  ),
  all(
    resumen_conservador_M2_ad$p_permutacional ==
      resumen_conservador_M2_ad$p_superior
  ),
  all(
    abs(
      resumen_conservador_M2_ad$p_superior -
        resumen_conservador_M2_ad$p_inferior -
        6 / 90
    ) < 1e-12
  )
)

# Comprobacion

print(resumen_conservador_M2_ad)

# 7.8.5.2.14. Implementacion y validacion de M3

evaluar_simulaciones_htz_ad <- function(
    respuestas,
    categorias,
    propietarios,
    pesos = rep(1, ncol(respuestas))
) {
  
  stopifnot(
    is.matrix(respuestas),
    nrow(respuestas) >= 1L,
    ncol(respuestas) == length(categorias),
    ncol(respuestas) == length(propietarios),
    ncol(respuestas) == length(pesos),
    all(is.finite(respuestas))
  )
  
  resultados <- do.call(
    rbind,
    lapply(
      seq_len(nrow(respuestas)),
      function(i) {
        
        calcular_contraste_cr2_ad(
          respuestas[i, ],
          categorias,
          propietarios,
          pesos
        )
        
      }
    )
  )
  
  # Comprobacion de la validez de la aproximacion HTZ
  
  resultados$htz_valido <-
    resultados$contraste_valido &
    is.finite(resultados$F_HTZ) &
    resultados$F_HTZ >= 0 &
    is.finite(resultados$gl_numerador) &
    resultados$gl_numerador > 0 &
    is.finite(resultados$gl_denominador_HTZ) &
    resultados$gl_denominador_HTZ > 0 &
    is.finite(resultados$p_HTZ) &
    resultados$p_HTZ >= 0 &
    resultados$p_HTZ <= 1
  
  resultados$p_HTZ[!resultados$htz_valido] <-
    NA_real_
  
  resultados
  
}

# Validacion sobre los cuatro escenarios artificiales

resumen_validacion_M3_ad <- do.call(
  rbind,
  lapply(
    c("Invernadero", "Propietario"),
    function(ponderacion) {
      
      pesos <- if (ponderacion == "Invernadero") {
        datos_validacion_cr2_ad$peso_invernadero
      } else {
        datos_validacion_cr2_ad$peso_propietario
      }
      
      resultado <- evaluar_simulaciones_htz_ad(
        matriz_degenerados_cr2_ad,
        datos_validacion_cr2_ad$categoria,
        datos_validacion_cr2_ad$propietario,
        pesos
      )
      
      data.frame(
        ponderacion = ponderacion,
        escenario = rownames(
          matriz_degenerados_cr2_ad
        ),
        resultado,
        row.names = NULL
      )
      
    }
  )
)

# Validacion de los resultados esperados

stopifnot(
  nrow(resumen_validacion_M3_ad) == 8L,
  all(
    resumen_validacion_M3_ad$htz_valido ==
      (resumen_validacion_M3_ad$escenario == "D3")
  ),
  all(
    is.na(resumen_validacion_M3_ad$p_HTZ) ==
      !resumen_validacion_M3_ad$htz_valido
  )
)

# Validacion sobre las cuatro estructuras reales

set.seed(741L)

resumen_validacion_real_M3_ad <- do.call(
  rbind,
  lapply(
    names(estructuras_simulacion_ad),
    function(variable) {
      
      estructura <- estructuras_simulacion_ad[[variable]]
      
      respuestas <- matrix(
        rnorm(100L * estructura$n_invernaderos),
        nrow = 100L
      )
      
      do.call(
        rbind,
        lapply(
          c("Invernadero", "Propietario"),
          function(ponderacion) {
            
            pesos <- if (
              ponderacion == "Invernadero"
            ) {
              estructura$pesos_invernadero
            } else {
              estructura$pesos_propietario
            }
            
            resultado <- evaluar_simulaciones_htz_ad(
              respuestas,
              estructura$categorias,
              estructura$indice_propietario,
              pesos
            )
            
            validos <- resultado$htz_valido
            
            data.frame(
              variable = variable,
              ponderacion = ponderacion,
              n_respuestas = nrow(resultado),
              n_validos = sum(validos),
              n_invalidos = sum(!validos),
              gl_denominador_minimo = if (any(validos)) {
                min(
                  resultado$gl_denominador_HTZ[validos]
                )
              } else {
                NA_real_
              },
              p_minimo = if (any(validos)) {
                min(resultado$p_HTZ[validos])
              } else {
                NA_real_
              },
              p_maximo = if (any(validos)) {
                max(resultado$p_HTZ[validos])
              } else {
                NA_real_
              }
            )
            
          }
        )
      )
      
    }
  )
)

# Comprobaciones

print(resumen_validacion_M3_ad)

print(resumen_validacion_real_M3_ad)

# 7.8.5.3. Simulaciones comparativas de M1, M2 y M3

set.seed(semilla_simulaciones_ad)

inicio_simulaciones_robustas_ad <- Sys.time()

resultados_simulaciones_robustas_ad <- do.call(
  rbind,
  lapply(
    names(estructuras_simulacion_ad),
    function(variable) {
      
      estructura <- estructuras_simulacion_ad[[variable]]
      
      do.call(
        rbind,
        lapply(
          seq_len(nrow(escenarios_simulacion_ad)),
          function(i) {
            
            escenario <- escenarios_simulacion_ad[
              i, , drop = FALSE
            ]
            
            datos_simulados <- generar_respuestas_simulacion_ad(
              estructura,
              escenario,
              n_simulaciones_ad
            )
            
            respuestas <- datos_simulados$respuestas
            
            do.call(
              rbind,
              lapply(
                c("Invernadero", "Propietario"),
                function(ponderacion) {
                  
                  pesos <- if (
                    ponderacion == "Invernadero"
                  ) {
                    estructura$pesos_invernadero
                  } else {
                    estructura$pesos_propietario
                  }
                  
                  message(
                    "Procesando: ",
                    variable, " | ",
                    escenario$escenario, " | ",
                    ponderacion
                  )
                  
                  # Recuperacion de los resultados originales M1
                  
                  referencia_M1 <- resultados_simulaciones_ad[
                    resultados_simulaciones_ad$variable ==
                      variable &
                      resultados_simulaciones_ad$escenario ==
                      escenario$escenario &
                      resultados_simulaciones_ad$ponderacion ==
                      ponderacion,
                    ,
                    drop = FALSE
                  ]
                  
                  referencia_M1 <- referencia_M1[
                    order(referencia_M1$simulacion),
                    ,
                    drop = FALSE
                  ]
                  
                  # Verificacion de las respuestas regeneradas
                  
                  F_M1 <- calcular_F_multiple_ad(
                    respuestas,
                    estructura$categorias,
                    pesos
                  )
                  
                  stopifnot(
                    nrow(referencia_M1) ==
                      n_simulaciones_ad,
                    isTRUE(
                      all.equal(
                        as.numeric(F_M1),
                        as.numeric(
                          referencia_M1$F_observado
                        ),
                        tolerance = 1e-12
                      )
                    )
                  )
                  
                  # M2: Wald CR2 permutacional
                  
                  resultado_M2 <- evaluar_simulaciones_cr2_ad(
                    respuestas = respuestas,
                    categorias = estructura$categorias,
                    propietarios = estructura$indice_propietario,
                    permutaciones = estructura$permutaciones,
                    pesos = pesos
                  )
                  
                  # M3: Wald CR2 con aproximacion HTZ
                  
                  resultado_M3 <- evaluar_simulaciones_htz_ad(
                    respuestas = respuestas,
                    categorias = estructura$categorias,
                    propietarios = estructura$indice_propietario,
                    pesos = pesos
                  )
                  
                  # Integracion de los tres metodos
                  
                  data.frame(
                    variable = variable,
                    escenario = escenario$escenario,
                    ponderacion = ponderacion,
                    simulacion = seq_len(n_simulaciones_ad),
                    
                    F_M1 = F_M1,
                    p_M1 = referencia_M1$p_permutacional,
                    
                    F_M2 = resultado_M2$F_observado,
                    valido_M2 = resultado_M2$observado_valido,
                    n_invalidos_M2 = resultado_M2$n_invalidos,
                    p_inferior_M2 = resultado_M2$p_inferior,
                    p_superior_M2 = resultado_M2$p_superior,
                    p_M2 = resultado_M2$p_permutacional,
                    
                    F_M3 = resultado_M3$F_HTZ,
                    gl_denominador_M3 =
                      resultado_M3$gl_denominador_HTZ,
                    valido_M3 = resultado_M3$htz_valido,
                    p_M3 = resultado_M3$p_HTZ,
                    
                    rechazo_M1 =
                      referencia_M1$p_permutacional <=
                      alfa_simulaciones_ad,
                    
                    rechazo_M2 =
                      resultado_M2$p_permutacional <=
                      alfa_simulaciones_ad,
                    
                    rechazo_M3 =
                      resultado_M3$p_HTZ <=
                      alfa_simulaciones_ad,
                    
                    row.names = NULL
                  )
                  
                }
              )
            )
            
          }
        )
      )
      
    }
  )
)

fin_simulaciones_robustas_ad <- Sys.time()

# Resumen de la ejecucion

resumen_ejecucion_robusta_ad <- data.frame(
  n_filas = nrow(resultados_simulaciones_robustas_ad),
  
  n_combinaciones = nrow(
    unique(
      resultados_simulaciones_robustas_ad[
        , c("variable", "escenario", "ponderacion")
      ]
    )
  ),
  
  n_invalidos_M1 = sum(
    is.na(resultados_simulaciones_robustas_ad$p_M1)
  ),
  
  n_invalidos_M2 = sum(
    !resultados_simulaciones_robustas_ad$valido_M2
  ),
  
  n_invalidos_M3 = sum(
    !resultados_simulaciones_robustas_ad$valido_M3
  ),
  
  n_permutaciones_invalidas_M2 = sum(
    resultados_simulaciones_robustas_ad$n_invalidos_M2
  ),
  
  duracion_minutos = as.numeric(
    difftime(
      fin_simulaciones_robustas_ad,
      inicio_simulaciones_robustas_ad,
      units = "mins"
    )
  )
)

stopifnot(
  resumen_ejecucion_robusta_ad$n_filas == 40000L,
  resumen_ejecucion_robusta_ad$n_combinaciones == 40L,
  resumen_ejecucion_robusta_ad$n_invalidos_M1 == 0L
)

print(resumen_ejecucion_robusta_ad)

# 7.8.5.4. Comparacion del error de tipo I entre M1, M2 y M3

metodos_comparacion_ad <- c("M1", "M2", "M3")

resumen_error_tipo_I_metodos_ad <- do.call(
  rbind,
  lapply(
    metodos_comparacion_ad,
    function(metodo) {
      
      datos <- resultados_simulaciones_robustas_ad
      
      datos$rechazo <- datos[[paste0("rechazo_", metodo)]]
      
      grupos <- split(
        datos,
        list(
          datos$variable,
          datos$escenario,
          datos$ponderacion
        ),
        drop = TRUE
      )
      
      do.call(
        rbind,
        lapply(
          grupos,
          function(grupo) {
            
            n_total <- nrow(grupo)
            n_validos <- sum(!is.na(grupo$rechazo))
            n_invalidos <- n_total - n_validos
            
            stopifnot(
              n_total == n_simulaciones_ad,
              n_invalidos == 0L
            )
            
            n_rechazos <- sum(grupo$rechazo)
            
            tasa <- n_rechazos / n_total
            
            IC <- binom.test(
              n_rechazos,
              n_total,
              conf.level = 0.95
            )$conf.int
            
            comportamiento <- if (
              IC[1] > alfa_simulaciones_ad
            ) {
              "Liberal"
            } else if (
              IC[2] < alfa_simulaciones_ad
            ) {
              "Conservador"
            } else {
              "Compatible"
            }
            
            data.frame(
              metodo = metodo,
              variable = grupo$variable[1],
              escenario = grupo$escenario[1],
              ponderacion = grupo$ponderacion[1],
              n_simulaciones = n_total,
              n_validos = n_validos,
              n_invalidos = n_invalidos,
              n_rechazos = n_rechazos,
              tasa_rechazo_pct = 100 * tasa,
              IC95_inferior_pct = 100 * IC[1],
              IC95_superior_pct = 100 * IC[2],
              desviacion_nominal_pp =
                100 * (tasa - alfa_simulaciones_ad),
              comportamiento = comportamiento,
              row.names = NULL
            )
            
          }
        )
      )
      
    }
  )
)

rownames(resumen_error_tipo_I_metodos_ad) <- NULL

# Ordenacion de los resultados

resumen_error_tipo_I_metodos_ad <-
  resumen_error_tipo_I_metodos_ad[
    order(
      resumen_error_tipo_I_metodos_ad$metodo,
      resumen_error_tipo_I_metodos_ad$variable,
      resumen_error_tipo_I_metodos_ad$escenario,
      resumen_error_tipo_I_metodos_ad$ponderacion
    ),
    ,
    drop = FALSE
  ]

# Resumen global por metodo y ponderacion

grupos_metodos_ad <- split(
  resumen_error_tipo_I_metodos_ad,
  list(
    resumen_error_tipo_I_metodos_ad$metodo,
    resumen_error_tipo_I_metodos_ad$ponderacion
  ),
  drop = TRUE
)

resumen_global_metodos_ad <- do.call(
  rbind,
  lapply(
    grupos_metodos_ad,
    function(grupo) {
      
      heterocedasticos <- grupo$escenario %in%
        c("S4", "S5")
      
      data.frame(
        metodo = grupo$metodo[1],
        ponderacion = grupo$ponderacion[1],
        n_combinaciones = nrow(grupo),
        
        compatibles = sum(
          grupo$comportamiento == "Compatible"
        ),
        
        conservadores = sum(
          grupo$comportamiento == "Conservador"
        ),
        
        liberales = sum(
          grupo$comportamiento == "Liberal"
        ),
        
        tasa_media_pct = mean(
          grupo$tasa_rechazo_pct
        ),
        
        tasa_minima_pct = min(
          grupo$tasa_rechazo_pct
        ),
        
        tasa_maxima_pct = max(
          grupo$tasa_rechazo_pct
        ),
        
        desviacion_absoluta_media_pp = mean(
          abs(grupo$desviacion_nominal_pp)
        ),
        
        tasa_media_S4_S5_pct = mean(
          grupo$tasa_rechazo_pct[heterocedasticos]
        ),
        
        liberales_S4_S5 = sum(
          grupo$comportamiento[heterocedasticos] ==
            "Liberal"
        ),
        
        row.names = NULL
      )
      
    }
  )
)

rownames(resumen_global_metodos_ad) <- NULL

# Comparacion directa por variable y escenario

comparacion_directa_metodos_ad <- reshape(
  resumen_error_tipo_I_metodos_ad[
    ,
    c(
      "variable",
      "escenario",
      "ponderacion",
      "metodo",
      "tasa_rechazo_pct"
    )
  ],
  idvar = c(
    "variable",
    "escenario",
    "ponderacion"
  ),
  timevar = "metodo",
  direction = "wide"
)

names(comparacion_directa_metodos_ad) <- c(
  "variable",
  "escenario",
  "ponderacion",
  "M1_pct",
  "M2_pct",
  "M3_pct"
)

rownames(comparacion_directa_metodos_ad) <- NULL

# Comprobaciones finales

stopifnot(
  nrow(resumen_error_tipo_I_metodos_ad) == 120L,
  nrow(resumen_global_metodos_ad) == 6L,
  nrow(comparacion_directa_metodos_ad) == 40L,
  all(resumen_global_metodos_ad$n_combinaciones == 20L),
  all(
    resumen_global_metodos_ad$compatibles +
      resumen_global_metodos_ad$conservadores +
      resumen_global_metodos_ad$liberales == 20L
  )
)

# Resultados

print(resumen_global_metodos_ad)

print(comparacion_directa_metodos_ad)

# 7.8.5.5. Decision metodologica definitiva
#
# M1: estadistico F convencional con permutaciones
# agrupadas por propietario.
#
# M2: estadistico Wald CR2 con permutaciones
# agrupadas por propietario.
#
# M3: estadistico Wald CR2 con aproximacion HTZ
# para muestras pequenas.
#
# Las simulaciones bajo la hipotesis nula mostraron:
#
# M1: 16 de 40 combinaciones liberales.
# M2: 16 de 40 combinaciones liberales.
# M3:  0 de 40 combinaciones liberales.
#
# Tasas maximas de rechazo:
# M1: 15.7 %
# M2: 10.0 %
# M3:  5.9 %
#
# M3 se adopta como metodo inferencial principal,
# priorizando el control del error de tipo I.
#
# M2 se conserva como analisis complementario
# de sensibilidad, reconociendo su comportamiento
# liberal bajo heterocedasticidad.
#
# M1 se conserva exclusivamente como referencia
# metodologica.
#
# M3 presenta un conservadurismo acusado en Crop
# y How_organic_fertilizers.
#
# La ausencia de significacion no implica ausencia
# de efecto.
#
# Las simulaciones no evaluaron la potencia
# estadistica ni garantizan la calibracion de los
# contrastes sobre los datos microbiologicos reales.

decision_metodologica_ad <- data.frame(
  metodo = c("M1", "M2", "M3"),
  estadistico = c(
    "F convencional permutacional",
    "Wald CR2 permutacional",
    "Wald CR2-HTZ"
  ),
  finalidad = c(
    "Referencia metodologica",
    "Sensibilidad complementaria",
    "Inferencia principal"
  ),
  metodo_principal = c(FALSE, FALSE, TRUE),
  stringsAsFactors = FALSE
)

metodo_principal_ad <- "M3"

metodo_sensibilidad_ad <- "M2"

ponderacion_principal_ad <- "Invernadero"

ponderacion_sensibilidad_ad <- "Propietario"

alfa_ad <- 0.05

# 7.9. Cierre del bloque 7

stopifnot(
  nrow(resultados_simulaciones_robustas_ad) == 40000L,
  nrow(resumen_error_tipo_I_metodos_ad) == 120L,
  nrow(resumen_global_metodos_ad) == 6L,
  all(resumen_global_metodos_ad$liberales[
    resumen_global_metodos_ad$metodo == "M3"
  ] == 0L),
  sum(decision_metodologica_ad$metodo_principal) == 1L,
  metodo_principal_ad == "M3",
  metodo_sensibilidad_ad == "M2",
  n_permutaciones_max_ad == 9999L
)

bloque_7_completado_ad <- TRUE

print(decision_metodologica_ad)

message(
  "BLOQUE 7 COMPLETADO: ",
  "diseno, validacion y seleccion metodologica."
)

# ============================================================
# BLOQUE 8. CONTRASTES DE ABUNDANCIA DIFERENCIAL
# ============================================================

# 8.1. Preparacion de las estructuras de analisis

stopifnot(
  isTRUE(bloque_7_completado_ad),
  length(subcomposiciones_clr_ad) == 10L,
  identical(
    names(subcomposiciones_clr_ad),
    names(bloques_ad)
  )
)

resumen_estructuras_contrastes_ad <- do.call(
  rbind,
  lapply(
    names(subcomposiciones_clr_ad),
    function(id_bloque) {
      
      bloque <- bloques_ad[[id_bloque]]
      
      matriz <- subcomposiciones_clr_ad[[id_bloque]]
      
      estructura <- estructuras_permutacion_ad[[bloque$variable]]
      
      permutaciones <- permutaciones_invernaderos_ad[[bloque$variable]]
      
      data.frame(
        bloque = id_bloque,
        marcador = bloque$marcador,
        variable = bloque$variable,
        nivel = bloque$nivel,
        n_taxones = nrow(matriz),
        n_invernaderos = ncol(matriz),
        n_propietarios = nrow(estructura$propietarios),
        n_categorias = length(
          estructura$frecuencias_categorias
        ),
        n_permutaciones = nrow(permutaciones),
        alineacion_metadatos = identical(
          colnames(matriz),
          as.character(
            estructura$metadatos$ID_invernadero
          )
        ),
        alineacion_permutaciones = identical(
          colnames(matriz),
          colnames(permutaciones)
        ),
        valores_finitos = all(is.finite(matriz)),
        row.names = NULL
      )
      
    }
  )
)

stopifnot(
  nrow(resumen_estructuras_contrastes_ad) == 10L,
  sum(resumen_estructuras_contrastes_ad$n_taxones) == 433L,
  all(resumen_estructuras_contrastes_ad$alineacion_metadatos),
  all(resumen_estructuras_contrastes_ad$alineacion_permutaciones),
  all(resumen_estructuras_contrastes_ad$valores_finitos),
  all(
    resumen_estructuras_contrastes_ad$n_permutaciones ==
      n_permutaciones_max_ad
  )
)

print(resumen_estructuras_contrastes_ad)

# 8.2. Aplicacion del metodo principal M3

resultados_principales_M3_ad <- do.call(
  rbind,
  lapply(
    names(subcomposiciones_clr_ad),
    function(id_bloque) {
      
      bloque <- bloques_ad[[id_bloque]]
      
      matriz <- subcomposiciones_clr_ad[[id_bloque]]
      
      estructura <- estructuras_permutacion_ad[[bloque$variable]]
      
      resultado <- evaluar_simulaciones_htz_ad(
        respuestas = matriz,
        categorias = estructura$metadatos$categoria,
        propietarios = estructura$indice_propietario,
        pesos = rep(1, ncol(matriz))
      )
      
      data.frame(
        bloque = id_bloque,
        marcador = bloque$marcador,
        variable = bloque$variable,
        nivel = bloque$nivel,
        taxon = rownames(matriz),
        ponderacion = "Invernadero",
        n_invernaderos = ncol(matriz),
        n_propietarios = nrow(estructura$propietarios),
        n_categorias = length(
          estructura$frecuencias_categorias
        ),
        resultado,
        significativo_nominal = resultado$p_HTZ < alfa_ad,
        row.names = NULL
      )
      
    }
  )
)

rownames(resultados_principales_M3_ad) <- NULL

# Resumen por bloque de analisis

resumen_principal_M3_ad <- do.call(
  rbind,
  lapply(
    split(
      resultados_principales_M3_ad,
      resultados_principales_M3_ad$bloque
    ),
    function(grupo) {
      
      validos <- grupo$htz_valido
      
      data.frame(
        bloque = grupo$bloque[1],
        n_taxones = nrow(grupo),
        n_validos = sum(validos),
        n_invalidos = sum(!validos),
        n_significativos_nominales = sum(
          grupo$significativo_nominal,
          na.rm = TRUE
        ),
        p_minimo = if (any(validos)) {
          min(grupo$p_HTZ[validos])
        } else {
          NA_real_
        },
        p_maximo = if (any(validos)) {
          max(grupo$p_HTZ[validos])
        } else {
          NA_real_
        },
        row.names = NULL
      )
      
    }
  )
)

rownames(resumen_principal_M3_ad) <- NULL

# Comprobaciones

stopifnot(
  nrow(resultados_principales_M3_ad) == 433L,
  nrow(resumen_principal_M3_ad) == 10L,
  sum(resumen_principal_M3_ad$n_taxones) == 433L,
  all(
    is.na(resultados_principales_M3_ad$p_HTZ) ==
      !resultados_principales_M3_ad$htz_valido
  ),
  !anyDuplicated(
    resultados_principales_M3_ad[, c("bloque", "taxon")]
  )
)

# Resultados

print(resumen_principal_M3_ad)

# 8.3. Aplicacion del metodo complementario M2

inicio_contrastes_M2_ad <- Sys.time()

resultados_complementarios_M2_ad <- do.call(
  rbind,
  lapply(
    names(subcomposiciones_clr_ad),
    function(id_bloque) {
      
      bloque <- bloques_ad[[id_bloque]]
      
      matriz <- subcomposiciones_clr_ad[[id_bloque]]
      
      estructura <- estructuras_permutacion_ad[[bloque$variable]]
      
      permutaciones <- permutaciones_invernaderos_ad[[bloque$variable]]
      
      message("Procesando M2: ", id_bloque)
      
      resultado <- evaluar_simulaciones_cr2_ad(
        respuestas = matriz,
        categorias = estructura$metadatos$categoria,
        propietarios = estructura$indice_propietario,
        permutaciones = permutaciones,
        pesos = rep(1, ncol(matriz))
      )
      
      data.frame(
        bloque = id_bloque,
        marcador = bloque$marcador,
        variable = bloque$variable,
        nivel = bloque$nivel,
        taxon = rownames(matriz),
        ponderacion = "Invernadero",
        n_invernaderos = ncol(matriz),
        n_propietarios = nrow(estructura$propietarios),
        n_categorias = length(
          estructura$frecuencias_categorias
        ),
        resultado,
        significativo_nominal =
          resultado$p_permutacional < alfa_ad,
        row.names = NULL
      )
      
    }
  )
)

rownames(resultados_complementarios_M2_ad) <- NULL

fin_contrastes_M2_ad <- Sys.time()

# Resumen por bloque de analisis

resumen_complementario_M2_ad <- do.call(
  rbind,
  lapply(
    split(
      resultados_complementarios_M2_ad,
      resultados_complementarios_M2_ad$bloque
    ),
    function(grupo) {
      
      validos <- grupo$observado_valido
      
      data.frame(
        bloque = grupo$bloque[1],
        n_taxones = nrow(grupo),
        n_validos = sum(validos),
        n_invalidos = sum(!validos),
        n_permutaciones_invalidas = sum(
          grupo$n_invalidos
        ),
        n_significativos_nominales = sum(
          grupo$significativo_nominal,
          na.rm = TRUE
        ),
        p_minimo = if (any(validos)) {
          min(grupo$p_permutacional[validos])
        } else {
          NA_real_
        },
        p_maximo = if (any(validos)) {
          max(grupo$p_permutacional[validos])
        } else {
          NA_real_
        },
        row.names = NULL
      )
      
    }
  )
)

rownames(resumen_complementario_M2_ad) <- NULL

# Comprobaciones

stopifnot(
  nrow(resultados_complementarios_M2_ad) == 433L,
  nrow(resumen_complementario_M2_ad) == 10L,
  sum(resumen_complementario_M2_ad$n_taxones) == 433L,
  all(
    resultados_complementarios_M2_ad$n_permutaciones ==
      n_permutaciones_max_ad
  ),
  all(
    is.na(resultados_complementarios_M2_ad$p_permutacional) ==
      !resultados_complementarios_M2_ad$observado_valido
  ),
  !anyDuplicated(
    resultados_complementarios_M2_ad[, c("bloque", "taxon")]
  )
)

# Resultados

print(resumen_complementario_M2_ad)

print(
  difftime(
    fin_contrastes_M2_ad,
    inicio_contrastes_M2_ad,
    units = "mins"
  )
)

# 8.4. Integracion de los resultados estadisticos

# Identificadores comunes de los contrastes

claves_contrastes_ad <- c(
  "bloque",
  "marcador",
  "variable",
  "nivel",
  "taxon",
  "ponderacion",
  "n_invernaderos",
  "n_propietarios",
  "n_categorias"
)

# Integracion de M3 y M2

resultados_integrados_ad <- merge(
  resultados_principales_M3_ad,
  resultados_complementarios_M2_ad,
  by = claves_contrastes_ad,
  all = TRUE,
  suffixes = c("_M3", "_M2"),
  sort = FALSE
)

# Comprobacion de equivalencia del estadistico CR2

stopifnot(
  nrow(resultados_integrados_ad) == 433L,
  !anyDuplicated(
    resultados_integrados_ad[, c("bloque", "taxon")]
  ),
  all(resultados_integrados_ad$htz_valido),
  all(resultados_integrados_ad$observado_valido),
  isTRUE(
    all.equal(
      resultados_integrados_ad$F_CR2,
      resultados_integrados_ad$F_observado,
      tolerance = 1e-10
    )
  )
)

# Clasificacion de la concordancia nominal

resultados_integrados_ad$concordancia_nominal <-
  with(
    resultados_integrados_ad,
    ifelse(
      significativo_nominal_M3 &
        significativo_nominal_M2,
      "Ambos",
      ifelse(
        significativo_nominal_M3,
        "Solo_M3",
        ifelse(
          significativo_nominal_M2,
          "Solo_M2",
          "Ninguno"
        )
      )
    )
  )

resultados_integrados_ad$concordancia_nominal <-
  factor(
    resultados_integrados_ad$concordancia_nominal,
    levels = c(
      "Ambos",
      "Solo_M3",
      "Solo_M2",
      "Ninguno"
    )
  )

# Resumen de concordancia por bloque

resumen_concordancia_nominal_ad <- as.data.frame.matrix(
  table(
    resultados_integrados_ad$bloque,
    resultados_integrados_ad$concordancia_nominal
  )
)

resumen_concordancia_nominal_ad <- data.frame(
  bloque = rownames(resumen_concordancia_nominal_ad),
  resumen_concordancia_nominal_ad,
  row.names = NULL
)

# Concordancia global

resumen_concordancia_global_ad <- data.frame(
  n_contrastes = nrow(resultados_integrados_ad),
  
  ambos = sum(
    resultados_integrados_ad$concordancia_nominal ==
      "Ambos"
  ),
  
  solo_M3 = sum(
    resultados_integrados_ad$concordancia_nominal ==
      "Solo_M3"
  ),
  
  solo_M2 = sum(
    resultados_integrados_ad$concordancia_nominal ==
      "Solo_M2"
  ),
  
  ninguno = sum(
    resultados_integrados_ad$concordancia_nominal ==
      "Ninguno"
  ),
  
  concordancia_pct = 100 * mean(
    resultados_integrados_ad$significativo_nominal_M3 ==
      resultados_integrados_ad$significativo_nominal_M2
  ),
  
  diferencia_maxima_F_CR2 = max(
    abs(
      resultados_integrados_ad$F_CR2 -
        resultados_integrados_ad$F_observado
    )
  )
)

# Comprobaciones finales

stopifnot(
  nrow(resumen_concordancia_nominal_ad) == 10L,
  sum(resumen_concordancia_nominal_ad[, -1]) == 433L,
  resumen_concordancia_global_ad$ambos +
    resumen_concordancia_global_ad$solo_M3 == 9L,
  resumen_concordancia_global_ad$ambos +
    resumen_concordancia_global_ad$solo_M2 == 34L
)

# Resultados

print(resumen_concordancia_nominal_ad)

print(resumen_concordancia_global_ad)

# 8.5. Estadisticos descriptivos por categoria

descriptivos_categorias_ad <- do.call(
  rbind,
  lapply(
    names(subcomposiciones_clr_ad),
    function(id_bloque) {
      
      bloque <- bloques_ad[[id_bloque]]
      
      matriz_clr <- subcomposiciones_clr_ad[[id_bloque]]
      
      matriz_original <- bloque$abundancias[
        rownames(matriz_clr),
        colnames(matriz_clr),
        drop = FALSE
      ]
      
      estructura <- estructuras_permutacion_ad[[bloque$variable]]
      
      categorias <- droplevels(
        factor(estructura$metadatos$categoria)
      )
      
      propietarios <- estructura$indice_propietario
      
      stopifnot(
        identical(
          dimnames(matriz_original),
          dimnames(matriz_clr)
        ),
        all(is.finite(matriz_original)),
        all(matriz_original >= 0),
        length(categorias) == ncol(matriz_clr),
        length(propietarios) == ncol(matriz_clr)
      )
      
      do.call(
        rbind,
        lapply(
          levels(categorias),
          function(categoria) {
            
            indices <- which(categorias == categoria)
            
            abundancias <- matriz_original[
              , indices, drop = FALSE
            ]
            
            valores_clr <- matriz_clr[
              , indices, drop = FALSE
            ]
            
            data.frame(
              bloque = id_bloque,
              marcador = bloque$marcador,
              variable = bloque$variable,
              nivel = bloque$nivel,
              taxon = rownames(matriz_clr),
              categoria = categoria,
              
              n_invernaderos = length(indices),
              
              n_propietarios = length(
                unique(propietarios[indices])
              ),
              
              abundancia_media = rowMeans(abundancias),
              
              abundancia_mediana = apply(
                abundancias, 1, median
              ),
              
              n_presencias = rowSums(abundancias > 0),
              
              prevalencia_pct = 100 * rowMeans(
                abundancias > 0
              ),
              
              CLR_media = rowMeans(valores_clr),
              
              CLR_mediana = apply(
                valores_clr, 1, median
              ),
              
              CLR_sd = apply(
                valores_clr, 1, sd
              ),
              
              row.names = NULL
            )
            
          }
        )
      )
      
    }
  )
)

rownames(descriptivos_categorias_ad) <- NULL

# Magnitud descriptiva de las diferencias entre categorias

magnitud_efecto_ad <- do.call(
  rbind,
  lapply(
    split(
      descriptivos_categorias_ad,
      list(
        descriptivos_categorias_ad$bloque,
        descriptivos_categorias_ad$taxon
      ),
      drop = TRUE
    ),
    function(grupo) {
      
      data.frame(
        bloque = grupo$bloque[1],
        taxon = grupo$taxon[1],
        
        categoria_CLR_maxima = grupo$categoria[
          which.max(grupo$CLR_media)
        ],
        
        categoria_CLR_minima = grupo$categoria[
          which.min(grupo$CLR_media)
        ],
        
        CLR_media_maxima = max(grupo$CLR_media),
        
        CLR_media_minima = min(grupo$CLR_media),
        
        amplitud_CLR = diff(range(grupo$CLR_media)),
        
        row.names = NULL
      )
      
    }
  )
)

rownames(magnitud_efecto_ad) <- NULL

# Resumen de comprobacion

resumen_descriptivos_ad <- data.frame(
  n_filas_descriptivos = nrow(descriptivos_categorias_ad),
  
  n_contrastes = nrow(magnitud_efecto_ad),
  
  n_bloques = length(
    unique(descriptivos_categorias_ad$bloque)
  ),
  
  n_valores_ausentes = sum(
    is.na(descriptivos_categorias_ad)
  ),
  
  prevalencia_minima_pct = min(
    descriptivos_categorias_ad$prevalencia_pct
  ),
  
  prevalencia_maxima_pct = max(
    descriptivos_categorias_ad$prevalencia_pct
  ),
  
  amplitud_CLR_minima = min(
    magnitud_efecto_ad$amplitud_CLR
  ),
  
  amplitud_CLR_maxima = max(
    magnitud_efecto_ad$amplitud_CLR
  )
)

# Comprobaciones

stopifnot(
  nrow(descriptivos_categorias_ad) == sum(
    resumen_estructuras_contrastes_ad$n_taxones *
      resumen_estructuras_contrastes_ad$n_categorias
  ),
  nrow(magnitud_efecto_ad) == 433L,
  resumen_descriptivos_ad$n_bloques == 10L,
  resumen_descriptivos_ad$n_valores_ausentes == 0L,
  all(descriptivos_categorias_ad$prevalencia_pct >= 0),
  all(descriptivos_categorias_ad$prevalencia_pct <= 100),
  all(magnitud_efecto_ad$amplitud_CLR >= 0),
  !anyDuplicated(
    descriptivos_categorias_ad[
      , c("bloque", "taxon", "categoria")
    ]
  )
)

print(resumen_descriptivos_ad)

# 8.6. Verificacion y cierre del bloque 8

# Integracion de las magnitudes descriptivas del efecto

resultados_contrastes_ad <- merge(
  resultados_integrados_ad,
  magnitud_efecto_ad,
  by = c("bloque", "taxon"),
  all.x = TRUE,
  sort = FALSE
)

# Ordenacion de los resultados

resultados_contrastes_ad <- resultados_contrastes_ad[
  order(
    match(
      resultados_contrastes_ad$bloque,
      names(bloques_ad)
    ),
    resultados_contrastes_ad$p_HTZ,
    resultados_contrastes_ad$taxon
  ),
  ,
  drop = FALSE
]

rownames(resultados_contrastes_ad) <- NULL

# Resumen final del bloque 8

resumen_final_bloque_8_ad <- data.frame(
  n_bloques = length(
    unique(resultados_contrastes_ad$bloque)
  ),
  
  n_contrastes = nrow(resultados_contrastes_ad),
  
  n_filos = sum(
    resultados_contrastes_ad$nivel == "Filo"
  ),
  
  n_familias = sum(
    resultados_contrastes_ad$nivel == "Familia"
  ),
  
  n_validos_M3 = sum(
    resultados_contrastes_ad$htz_valido
  ),
  
  n_validos_M2 = sum(
    resultados_contrastes_ad$observado_valido
  ),
  
  n_nominales_M3 = sum(
    resultados_contrastes_ad$significativo_nominal_M3
  ),
  
  n_nominales_M2 = sum(
    resultados_contrastes_ad$significativo_nominal_M2
  ),
  
  n_nominales_ambos = sum(
    resultados_contrastes_ad$concordancia_nominal ==
      "Ambos"
  ),
  
  n_descriptivos = nrow(descriptivos_categorias_ad),
  
  n_magnitudes_efecto = sum(
    is.finite(resultados_contrastes_ad$amplitud_CLR)
  ),
  
  n_valores_ausentes = sum(
    is.na(resultados_contrastes_ad)
  )
)

# Comprobaciones finales

stopifnot(
  isTRUE(bloque_7_completado_ad),
  resumen_final_bloque_8_ad$n_bloques == 10L,
  resumen_final_bloque_8_ad$n_contrastes == 433L,
  resumen_final_bloque_8_ad$n_filos == 78L,
  resumen_final_bloque_8_ad$n_familias == 355L,
  resumen_final_bloque_8_ad$n_validos_M3 == 433L,
  resumen_final_bloque_8_ad$n_validos_M2 == 433L,
  resumen_final_bloque_8_ad$n_nominales_M3 == 9L,
  resumen_final_bloque_8_ad$n_nominales_M2 == 34L,
  resumen_final_bloque_8_ad$n_nominales_ambos == 8L,
  resumen_final_bloque_8_ad$n_descriptivos ==
    sum(
      resumen_estructuras_contrastes_ad$n_taxones *
        resumen_estructuras_contrastes_ad$n_categorias
    ),
  resumen_final_bloque_8_ad$n_magnitudes_efecto == 433L,
  resumen_final_bloque_8_ad$n_valores_ausentes == 0L,
  !anyDuplicated(
    resultados_contrastes_ad[, c("bloque", "taxon")]
  )
)

bloque_8_completado_ad <- TRUE

print(resumen_final_bloque_8_ad)

message(
  "BLOQUE 8 COMPLETADO: ",
  "contrastes de abundancia diferencial."
)

# ============================================================
# BLOQUE 9. CORRECCION POR COMPARACIONES MULTIPLES
# ============================================================

# 9.1. Correccion Benjamini-Hochberg

resultados_BH_ad <- resultados_contrastes_ad

# Correccion principal: por bloque

resultados_BH_ad$p_BH_bloque_M3 <- ave(
  resultados_BH_ad$p_HTZ,
  resultados_BH_ad$bloque,
  FUN = function(p) {
    p.adjust(p, method = "BH", n = length(p))
  }
)

resultados_BH_ad$p_BH_bloque_M2 <- ave(
  resultados_BH_ad$p_permutacional,
  resultados_BH_ad$bloque,
  FUN = function(p) {
    p.adjust(p, method = "BH", n = length(p))
  }
)

# Correccion complementaria: por nivel taxonomico

resultados_BH_ad$p_BH_nivel_M3 <- ave(
  resultados_BH_ad$p_HTZ,
  resultados_BH_ad$nivel,
  FUN = function(p) {
    p.adjust(p, method = "BH", n = length(p))
  }
)

resultados_BH_ad$p_BH_nivel_M2 <- ave(
  resultados_BH_ad$p_permutacional,
  resultados_BH_ad$nivel,
  FUN = function(p) {
    p.adjust(p, method = "BH", n = length(p))
  }
)

# Indicadores de significacion tras la correccion

resultados_BH_ad$significativo_BH_bloque_M3 <-
  resultados_BH_ad$p_BH_bloque_M3 < alfa_ad

resultados_BH_ad$significativo_BH_bloque_M2 <-
  resultados_BH_ad$p_BH_bloque_M2 < alfa_ad

resultados_BH_ad$significativo_BH_nivel_M3 <-
  resultados_BH_ad$p_BH_nivel_M3 < alfa_ad

resultados_BH_ad$significativo_BH_nivel_M2 <-
  resultados_BH_ad$p_BH_nivel_M2 < alfa_ad

# Resumen global de las correcciones

resumen_BH_ad <- data.frame(
  metodo = c("M3", "M2"),
  
  n_contrastes = c(433L, 433L),
  
  n_nominales = c(
    sum(resultados_BH_ad$significativo_nominal_M3),
    sum(resultados_BH_ad$significativo_nominal_M2)
  ),
  
  n_BH_bloque = c(
    sum(resultados_BH_ad$significativo_BH_bloque_M3),
    sum(resultados_BH_ad$significativo_BH_bloque_M2)
  ),
  
  n_BH_nivel = c(
    sum(resultados_BH_ad$significativo_BH_nivel_M3),
    sum(resultados_BH_ad$significativo_BH_nivel_M2)
  ),
  
  p_BH_bloque_minimo = c(
    min(resultados_BH_ad$p_BH_bloque_M3),
    min(resultados_BH_ad$p_BH_bloque_M2)
  ),
  
  p_BH_nivel_minimo = c(
    min(resultados_BH_ad$p_BH_nivel_M3),
    min(resultados_BH_ad$p_BH_nivel_M2)
  )
)

# Comprobaciones

columnas_BH_ad <- c(
  "p_BH_bloque_M3",
  "p_BH_bloque_M2",
  "p_BH_nivel_M3",
  "p_BH_nivel_M2"
)

stopifnot(
  isTRUE(bloque_8_completado_ad),
  nrow(resultados_BH_ad) == 433L,
  all(is.finite(as.matrix(
    resultados_BH_ad[, columnas_BH_ad]
  ))),
  all(resultados_BH_ad[, columnas_BH_ad] >= 0),
  all(resultados_BH_ad[, columnas_BH_ad] <= 1),
  all(
    resultados_BH_ad$p_BH_bloque_M3 >=
      resultados_BH_ad$p_HTZ
  ),
  all(
    resultados_BH_ad$p_BH_nivel_M3 >=
      resultados_BH_ad$p_HTZ
  ),
  all(
    resultados_BH_ad$p_BH_bloque_M2 >=
      resultados_BH_ad$p_permutacional
  ),
  all(
    resultados_BH_ad$p_BH_nivel_M2 >=
      resultados_BH_ad$p_permutacional
  )
)

print(resumen_BH_ad)

# 9.2. Clasificacion de los resultados

clasificar_evidencia_ad <- function(
    p_nominal,
    p_BH_bloque,
    p_BH_nivel,
    alfa = alfa_ad
) {
  
  ifelse(
    p_BH_bloque < alfa & p_BH_nivel < alfa,
    "BH_ambos",
    ifelse(
      p_BH_bloque < alfa,
      "BH_solo_bloque",
      ifelse(
        p_BH_nivel < alfa,
        "BH_solo_nivel",
        ifelse(
          p_nominal < alfa,
          "Solo_nominal",
          "No_significativo"
        )
      )
    )
  )
}

niveles_evidencia_ad <- c(
  "BH_ambos",
  "BH_solo_bloque",
  "BH_solo_nivel",
  "Solo_nominal",
  "No_significativo"
)

# Clasificacion del metodo principal

resultados_BH_ad$evidencia_M3 <- factor(
  clasificar_evidencia_ad(
    resultados_BH_ad$p_HTZ,
    resultados_BH_ad$p_BH_bloque_M3,
    resultados_BH_ad$p_BH_nivel_M3
  ),
  levels = niveles_evidencia_ad
)

# Clasificacion del metodo complementario

resultados_BH_ad$evidencia_M2 <- factor(
  clasificar_evidencia_ad(
    resultados_BH_ad$p_permutacional,
    resultados_BH_ad$p_BH_bloque_M2,
    resultados_BH_ad$p_BH_nivel_M2
  ),
  levels = niveles_evidencia_ad
)

# Resumen de las categorias de evidencia

resumen_evidencia_ad <- data.frame(
  categoria = niveles_evidencia_ad,
  M3 = as.integer(table(resultados_BH_ad$evidencia_M3)),
  M2 = as.integer(table(resultados_BH_ad$evidencia_M2))
)

# Concordancia entre metodos

concordancia_evidencia_ad <- table(
  M3 = resultados_BH_ad$evidencia_M3,
  M2 = resultados_BH_ad$evidencia_M2
)

# Comprobaciones

stopifnot(
  sum(resumen_evidencia_ad$M3) == 433L,
  sum(resumen_evidencia_ad$M2) == 433L,
  sum(concordancia_evidencia_ad) == 433L,
  !anyNA(resultados_BH_ad$evidencia_M3),
  !anyNA(resultados_BH_ad$evidencia_M2)
)

print(resumen_evidencia_ad)
print(concordancia_evidencia_ad)

# 9.3. Verificacion y cierre del bloque 9

stopifnot(
  isTRUE(bloque_8_completado_ad),
  nrow(resultados_BH_ad) == 433L,
  !anyDuplicated(
    resultados_BH_ad[, c("bloque", "taxon")]
  ),
  all(resumen_BH_ad$n_BH_bloque == 0L),
  all(resumen_BH_ad$n_BH_nivel == 0L),
  all(resumen_BH_ad$n_nominales == c(9L, 34L))
)

bloque_9_completado_ad <- TRUE

print(resumen_BH_ad)

# ============================================================
# BLOQUE 10. ANALISIS DE SENSIBILIDAD
# ============================================================

# 10.1. Sensibilidad a la ponderacion por propietario

# 10.1.1. Metodo M3

resultados_ponderacion_M3_ad <- do.call(
  rbind,
  lapply(
    names(subcomposiciones_clr_ad),
    function(id_bloque) {

      bloque <- bloques_ad[[id_bloque]]
      matriz <- subcomposiciones_clr_ad[[id_bloque]]
      estructura <- estructuras_permutacion_ad[[bloque$variable]]

      propietarios <- estructura$indice_propietario

      frecuencias <- tabulate(
        propietarios,
        nbins = nrow(estructura$propietarios)
      )

      pesos <- 1 / frecuencias[propietarios]

      stopifnot(
        all(abs(tapply(pesos, propietarios, sum) - 1) < 1e-10)
      )

      resultado <- evaluar_simulaciones_htz_ad(
        respuestas = matriz,
        categorias = estructura$metadatos$categoria,
        propietarios = propietarios,
        pesos = pesos
      )

      data.frame(
        bloque = id_bloque,
        marcador = bloque$marcador,
        variable = bloque$variable,
        nivel = bloque$nivel,
        taxon = rownames(matriz),
        ponderacion = "Propietario",
        resultado,
        row.names = NULL
      )
    }
  )
)

rownames(resultados_ponderacion_M3_ad) <- NULL

resumen_ponderacion_M3_ad <- data.frame(
  n_contrastes = nrow(resultados_ponderacion_M3_ad),
  n_validos = sum(resultados_ponderacion_M3_ad$htz_valido),
  n_invalidos = sum(!resultados_ponderacion_M3_ad$htz_valido),
  n_nominales = sum(
    resultados_ponderacion_M3_ad$p_HTZ < alfa_ad,
    na.rm = TRUE
  ),
  p_minimo = min(
    resultados_ponderacion_M3_ad$p_HTZ,
    na.rm = TRUE
  )
)

stopifnot(
  nrow(resultados_ponderacion_M3_ad) == 433L,
  !anyDuplicated(
    resultados_ponderacion_M3_ad[, c("bloque", "taxon")]
  )
)

print(resumen_ponderacion_M3_ad)

message(
  "BLOQUE 9 COMPLETADO: ",
  "correccion por comparaciones multiples."
)
# ============================================================
# BLOQUE 10. ANALISIS DE SENSIBILIDAD
# ============================================================

# 10.1. Sensibilidad a la ponderacion por propietario

# 10.1.1. Metodo M3

resultados_ponderacion_M3_ad <- do.call(
  rbind,
  lapply(
    names(subcomposiciones_clr_ad),
    function(id_bloque) {
      
      bloque <- bloques_ad[[id_bloque]]
      matriz <- subcomposiciones_clr_ad[[id_bloque]]
      estructura <- estructuras_permutacion_ad[[bloque$variable]]
      
      propietarios <- estructura$indice_propietario
      
      frecuencias <- tabulate(
        propietarios,
        nbins = nrow(estructura$propietarios)
      )
      
      pesos <- 1 / frecuencias[propietarios]
      
      stopifnot(
        all(abs(tapply(pesos, propietarios, sum) - 1) < 1e-10)
      )
      
      resultado <- evaluar_simulaciones_htz_ad(
        respuestas = matriz,
        categorias = estructura$metadatos$categoria,
        propietarios = propietarios,
        pesos = pesos
      )
      
      data.frame(
        bloque = id_bloque,
        marcador = bloque$marcador,
        variable = bloque$variable,
        nivel = bloque$nivel,
        taxon = rownames(matriz),
        ponderacion = "Propietario",
        resultado,
        row.names = NULL
      )
    }
  )
)

rownames(resultados_ponderacion_M3_ad) <- NULL

resumen_ponderacion_M3_ad <- data.frame(
  n_contrastes = nrow(resultados_ponderacion_M3_ad),
  n_validos = sum(resultados_ponderacion_M3_ad$htz_valido),
  n_invalidos = sum(!resultados_ponderacion_M3_ad$htz_valido),
  n_nominales = sum(
    resultados_ponderacion_M3_ad$p_HTZ < alfa_ad,
    na.rm = TRUE
  ),
  p_minimo = min(
    resultados_ponderacion_M3_ad$p_HTZ,
    na.rm = TRUE
  )
)

stopifnot(
  nrow(resultados_ponderacion_M3_ad) == 433L,
  !anyDuplicated(
    resultados_ponderacion_M3_ad[, c("bloque", "taxon")]
  )
)

print(resumen_ponderacion_M3_ad)

# 10.1.2. Metodo M2

inicio_ponderacion_M2_ad <- Sys.time()

resultados_ponderacion_M2_ad <- do.call(
  rbind,
  lapply(
    names(subcomposiciones_clr_ad),
    function(id_bloque) {
      
      bloque <- bloques_ad[[id_bloque]]
      matriz <- subcomposiciones_clr_ad[[id_bloque]]
      estructura <- estructuras_permutacion_ad[[bloque$variable]]
      permutaciones <- permutaciones_invernaderos_ad[[bloque$variable]]
      
      propietarios <- estructura$indice_propietario
      
      frecuencias <- tabulate(
        propietarios,
        nbins = nrow(estructura$propietarios)
      )
      
      pesos <- 1 / frecuencias[propietarios]
      
      message("Procesando M2 ponderado: ", id_bloque)
      
      resultado <- evaluar_simulaciones_cr2_ad(
        respuestas = matriz,
        categorias = estructura$metadatos$categoria,
        propietarios = propietarios,
        permutaciones = permutaciones,
        pesos = pesos
      )
      
      data.frame(
        bloque = id_bloque,
        marcador = bloque$marcador,
        variable = bloque$variable,
        nivel = bloque$nivel,
        taxon = rownames(matriz),
        ponderacion = "Propietario",
        resultado,
        row.names = NULL
      )
    }
  )
)

rownames(resultados_ponderacion_M2_ad) <- NULL

fin_ponderacion_M2_ad <- Sys.time()

resumen_ponderacion_M2_ad <- data.frame(
  n_contrastes = nrow(resultados_ponderacion_M2_ad),
  n_validos = sum(resultados_ponderacion_M2_ad$observado_valido),
  n_invalidos = sum(!resultados_ponderacion_M2_ad$observado_valido),
  n_permutaciones_invalidas = sum(
    resultados_ponderacion_M2_ad$n_invalidos
  ),
  n_nominales = sum(
    resultados_ponderacion_M2_ad$p_permutacional < alfa_ad,
    na.rm = TRUE
  ),
  p_minimo = min(
    resultados_ponderacion_M2_ad$p_permutacional,
    na.rm = TRUE
  )
)

stopifnot(
  nrow(resultados_ponderacion_M2_ad) == 433L,
  all(
    resultados_ponderacion_M2_ad$n_permutaciones ==
      n_permutaciones_max_ad
  ),
  !anyDuplicated(
    resultados_ponderacion_M2_ad[, c("bloque", "taxon")]
  )
)

print(resumen_ponderacion_M2_ad)

print(
  difftime(
    fin_ponderacion_M2_ad,
    inicio_ponderacion_M2_ad,
    units = "mins"
  )
)

# 10.1.3. Correccion BH y comparacion de ponderaciones

resultados_ponderacion_BH_ad <- merge(
  resultados_ponderacion_M3_ad,
  resultados_ponderacion_M2_ad,
  by = c(
    "bloque", "marcador", "variable",
    "nivel", "taxon", "ponderacion"
  ),
  sort = FALSE
)

# Correccion BH por bloque

resultados_ponderacion_BH_ad$p_BH_bloque_M3 <- ave(
  resultados_ponderacion_BH_ad$p_HTZ,
  resultados_ponderacion_BH_ad$bloque,
  FUN = function(p) p.adjust(p, method = "BH")
)

resultados_ponderacion_BH_ad$p_BH_bloque_M2 <- ave(
  resultados_ponderacion_BH_ad$p_permutacional,
  resultados_ponderacion_BH_ad$bloque,
  FUN = function(p) p.adjust(p, method = "BH")
)

# Correccion BH por nivel taxonomico

resultados_ponderacion_BH_ad$p_BH_nivel_M3 <- ave(
  resultados_ponderacion_BH_ad$p_HTZ,
  resultados_ponderacion_BH_ad$nivel,
  FUN = function(p) p.adjust(p, method = "BH")
)

resultados_ponderacion_BH_ad$p_BH_nivel_M2 <- ave(
  resultados_ponderacion_BH_ad$p_permutacional,
  resultados_ponderacion_BH_ad$nivel,
  FUN = function(p) p.adjust(p, method = "BH")
)

# Resumen comparativo

resumen_sensibilidad_ponderacion_ad <- do.call(
  rbind,
  lapply(
    c("Invernadero", "Propietario"),
    function(ponderacion) {
      
      datos <- if (ponderacion == "Invernadero") {
        resultados_BH_ad
      } else {
        resultados_ponderacion_BH_ad
      }
      
      data.frame(
        ponderacion = ponderacion,
        metodo = c("M3", "M2"),
        n_contrastes = nrow(datos),
        n_nominales = c(
          sum(datos$p_HTZ < alfa_ad),
          sum(datos$p_permutacional < alfa_ad)
        ),
        n_BH_bloque = c(
          sum(datos$p_BH_bloque_M3 < alfa_ad),
          sum(datos$p_BH_bloque_M2 < alfa_ad)
        ),
        n_BH_nivel = c(
          sum(datos$p_BH_nivel_M3 < alfa_ad),
          sum(datos$p_BH_nivel_M2 < alfa_ad)
        ),
        p_BH_bloque_minimo = c(
          min(datos$p_BH_bloque_M3),
          min(datos$p_BH_bloque_M2)
        ),
        p_BH_nivel_minimo = c(
          min(datos$p_BH_nivel_M3),
          min(datos$p_BH_nivel_M2)
        )
      )
    }
  )
)

stopifnot(
  nrow(resultados_ponderacion_BH_ad) == 433L,
  !anyDuplicated(
    resultados_ponderacion_BH_ad[, c("bloque", "taxon")]
  ),
  isTRUE(all.equal(
    resultados_ponderacion_BH_ad$F_CR2,
    resultados_ponderacion_BH_ad$F_observado,
    tolerance = 1e-10
  ))
)

print(resumen_sensibilidad_ponderacion_ad)

# 10.2. Sensibilidad a la sustitucion de ceros

# 10.2.1. Generacion de matrices CLR alternativas

deltas_sensibilidad_ad <- c(
  Reducido = delta_principal_ad / 2,
  Aumentado = delta_principal_ad * 2
)

subcomposiciones_clr_sensibilidad_ad <- lapply(
  deltas_sensibilidad_ad,
  function(delta) {
    
    lapply(
      subcomposiciones_cerradas_ad,
      function(matriz) {
        
        transformar_clr_ad(
          sustituir_ceros_multiplicativa_ad(
            matriz,
            delta = delta
          )
        )
      }
    )
  }
)

resumen_clr_sensibilidad_ad <- do.call(
  rbind,
  lapply(
    names(subcomposiciones_clr_sensibilidad_ad),
    function(escenario) {
      
      matrices <- subcomposiciones_clr_sensibilidad_ad[[escenario]]
      
      data.frame(
        escenario = escenario,
        delta = deltas_sensibilidad_ad[[escenario]],
        n_bloques = length(matrices),
        n_contrastes = sum(vapply(matrices, nrow, integer(1))),
        valores_finitos = all(vapply(
          matrices,
          function(m) all(is.finite(m)),
          logical(1)
        )),
        dimensiones_conservadas = all(vapply(
          names(matrices),
          function(id) {
            identical(
              dimnames(matrices[[id]]),
              dimnames(subcomposiciones_clr_ad[[id]])
            )
          },
          logical(1)
        ))
      )
    }
  )
)

stopifnot(
  all(resumen_clr_sensibilidad_ad$n_bloques == 10L),
  all(resumen_clr_sensibilidad_ad$n_contrastes == 433L),
  all(resumen_clr_sensibilidad_ad$valores_finitos),
  all(resumen_clr_sensibilidad_ad$dimensiones_conservadas)
)

print(resumen_clr_sensibilidad_ad)

# 10.2.2. Contrastes M3 y correccion BH

resultados_delta_M3_ad <- do.call(
  rbind,
  lapply(
    names(subcomposiciones_clr_sensibilidad_ad),
    function(escenario) {
      
      matrices <- subcomposiciones_clr_sensibilidad_ad[[escenario]]
      
      do.call(
        rbind,
        lapply(names(matrices), function(id_bloque) {
          
          bloque <- bloques_ad[[id_bloque]]
          matriz <- matrices[[id_bloque]]
          estructura <- estructuras_permutacion_ad[[bloque$variable]]
          
          resultado <- evaluar_simulaciones_htz_ad(
            respuestas = matriz,
            categorias = estructura$metadatos$categoria,
            propietarios = estructura$indice_propietario,
            pesos = rep(1, ncol(matriz))
          )
          
          data.frame(
            escenario = escenario,
            delta = deltas_sensibilidad_ad[[escenario]],
            bloque = id_bloque,
            marcador = bloque$marcador,
            variable = bloque$variable,
            nivel = bloque$nivel,
            taxon = rownames(matriz),
            resultado,
            row.names = NULL
          )
        })
      )
    }
  )
)

rownames(resultados_delta_M3_ad) <- NULL

# Correccion BH independiente por escenario

resultados_delta_M3_ad$p_BH_bloque <- ave(
  resultados_delta_M3_ad$p_HTZ,
  resultados_delta_M3_ad$escenario,
  resultados_delta_M3_ad$bloque,
  FUN = function(p) p.adjust(p, method = "BH", n = length(p))
)

resultados_delta_M3_ad$p_BH_nivel <- ave(
  resultados_delta_M3_ad$p_HTZ,
  resultados_delta_M3_ad$escenario,
  resultados_delta_M3_ad$nivel,
  FUN = function(p) p.adjust(p, method = "BH", n = length(p))
)

# Resumen por escenario

resumen_sensibilidad_delta_ad <- do.call(
  rbind,
  lapply(
    split(
      resultados_delta_M3_ad,
      resultados_delta_M3_ad$escenario
    ),
    function(datos) {
      
      data.frame(
        escenario = datos$escenario[1],
        delta = datos$delta[1],
        n_contrastes = nrow(datos),
        n_validos = sum(datos$htz_valido),
        n_invalidos = sum(!datos$htz_valido),
        n_nominales = sum(datos$p_HTZ < alfa_ad, na.rm = TRUE),
        n_BH_bloque = sum(datos$p_BH_bloque < alfa_ad, na.rm = TRUE),
        n_BH_nivel = sum(datos$p_BH_nivel < alfa_ad, na.rm = TRUE),
        p_BH_bloque_minimo = min(datos$p_BH_bloque, na.rm = TRUE),
        p_BH_nivel_minimo = min(datos$p_BH_nivel, na.rm = TRUE),
        row.names = NULL
      )
    }
  )
)

rownames(resumen_sensibilidad_delta_ad) <- NULL

stopifnot(
  nrow(resultados_delta_M3_ad) == 866L,
  all(resumen_sensibilidad_delta_ad$n_contrastes == 433L),
  !anyDuplicated(
    resultados_delta_M3_ad[, c("escenario", "bloque", "taxon")]
  )
)

print(resumen_sensibilidad_delta_ad)

# 10.3. Sensibilidad al filtrado taxonomico

# 10.3.1. Comparacion descriptiva de escenarios

print(resumen_cobertura_escenarios_ad)

# 10.3.2. Comparacion respecto al escenario principal

cobertura_principal_ad <- subset(
  resumen_cobertura_escenarios_ad,
  escenario == "Principal"
)

resumen_sensibilidad_filtrado_ad <- merge(
  subset(
    resumen_cobertura_escenarios_ad,
    escenario != "Principal"
  ),
  cobertura_principal_ad[, c(
    "marcador",
    "variable",
    "nivel",
    "n_taxones",
    "cobertura_mediana_pct",
    "cobertura_media_pct"
  )],
  by = c("marcador", "variable", "nivel"),
  suffixes = c("", "_principal")
)

resumen_sensibilidad_filtrado_ad$diferencia_taxones <-
  with(
    resumen_sensibilidad_filtrado_ad,
    n_taxones - n_taxones_principal
  )

resumen_sensibilidad_filtrado_ad$diferencia_cobertura_mediana_pp <-
  with(
    resumen_sensibilidad_filtrado_ad,
    cobertura_mediana_pct - cobertura_mediana_pct_principal
  )

resumen_sensibilidad_filtrado_ad$diferencia_cobertura_media_pp <-
  with(
    resumen_sensibilidad_filtrado_ad,
    cobertura_media_pct - cobertura_media_pct_principal
  )

print(
  resumen_sensibilidad_filtrado_ad[, c(
    "marcador",
    "variable",
    "nivel",
    "escenario",
    "diferencia_taxones",
    "diferencia_cobertura_mediana_pp",
    "diferencia_cobertura_media_pp"
  )],
  row.names = FALSE
)

# 10.4. Sensibilidad a la exclusion de AM__AM1

# 10.4.1. Preparacion de matrices y metadatos

bloques_sin_AM_ad <- names(bloques_ad)[
  vapply(
    bloques_ad,
    function(b) {
      b$marcador == "ITS" && b$nivel == "Familia"
    },
    logical(1)
  )
]

estructuras_sin_AM_ad <- setNames(
  lapply(bloques_sin_AM_ad, function(id_bloque) {
    
    bloque <- bloques_ad[[id_bloque]]
    matriz <- subcomposiciones_clr_ad[[id_bloque]]
    estructura <- estructuras_permutacion_ad[[bloque$variable]]
    
    stopifnot("AM__AM1" %in% colnames(matriz))
    
    conservar <- colnames(matriz) != "AM__AM1"
    
    matriz <- matriz[, conservar, drop = FALSE]
    
    metadatos <- estructura$metadatos[
      conservar, , drop = FALSE
    ]
    
    metadatos$categoria <- droplevels(
      factor(metadatos$categoria)
    )
    
    propietarios <- droplevels(
      factor(metadatos$Owner_id)
    )
    
    stopifnot(
      identical(
        colnames(matriz),
        as.character(metadatos$ID_invernadero)
      ),
      nrow(matriz) == 21L,
      all(is.finite(matriz))
    )
    
    list(
      matriz = matriz,
      metadatos = metadatos,
      propietarios = propietarios
    )
  }),
  bloques_sin_AM_ad
)

resumen_estructuras_sin_AM_ad <- do.call(
  rbind,
  lapply(names(estructuras_sin_AM_ad), function(id) {
    
    datos <- estructuras_sin_AM_ad[[id]]
    
    tabla <- table(
      datos$propietarios,
      datos$metadatos$categoria
    )
    
    data.frame(
      bloque = id,
      n_taxones = nrow(datos$matriz),
      n_invernaderos = ncol(datos$matriz),
      n_propietarios = nlevels(datos$propietarios),
      n_categorias = nlevels(datos$metadatos$categoria),
      minimo_propietarios_categoria = min(
        colSums(tabla > 0)
      ),
      propietarios_homogeneos = all(
        rowSums(tabla > 0) == 1L
      )
    )
  })
)

stopifnot(
  nrow(resumen_estructuras_sin_AM_ad) == 3L,
  sum(resumen_estructuras_sin_AM_ad$n_taxones) == 63L,
  all(resumen_estructuras_sin_AM_ad$minimo_propietarios_categoria >= 2L),
  all(resumen_estructuras_sin_AM_ad$propietarios_homogeneos)
)

print(resumen_estructuras_sin_AM_ad)

# 10.4.2. Contrastes M3 sin AM__AM1

resultados_sin_AM_M3_ad <- do.call(
  rbind,
  lapply(names(estructuras_sin_AM_ad), function(id) {
    
    datos <- estructuras_sin_AM_ad[[id]]
    bloque <- bloques_ad[[id]]
    
    resultado <- evaluar_simulaciones_htz_ad(
      respuestas = datos$matriz,
      categorias = datos$metadatos$categoria,
      propietarios = datos$propietarios,
      pesos = rep(1, ncol(datos$matriz))
    )
    
    data.frame(
      bloque = id,
      marcador = bloque$marcador,
      variable = bloque$variable,
      nivel = bloque$nivel,
      taxon = rownames(datos$matriz),
      resultado,
      row.names = NULL
    )
  })
)

rownames(resultados_sin_AM_M3_ad) <- NULL

# Correccion BH por bloque

resultados_sin_AM_M3_ad$p_BH_bloque <- ave(
  resultados_sin_AM_M3_ad$p_HTZ,
  resultados_sin_AM_M3_ad$bloque,
  FUN = function(p) p.adjust(
    p, method = "BH", n = length(p)
  )
)

# Resumen por bloque

resumen_sin_AM_M3_ad <- do.call(
  rbind,
  lapply(
    split(
      resultados_sin_AM_M3_ad,
      resultados_sin_AM_M3_ad$bloque
    ),
    function(datos) {
      
      data.frame(
        bloque = datos$bloque[1],
        n_contrastes = nrow(datos),
        n_validos = sum(datos$htz_valido),
        n_invalidos = sum(!datos$htz_valido),
        n_nominales = sum(
          datos$p_HTZ < alfa_ad, na.rm = TRUE
        ),
        n_BH_bloque = sum(
          datos$p_BH_bloque < alfa_ad, na.rm = TRUE
        ),
        p_minimo = min(datos$p_HTZ, na.rm = TRUE),
        p_BH_minimo = min(
          datos$p_BH_bloque, na.rm = TRUE
        ),
        row.names = NULL
      )
    }
  )
)

rownames(resumen_sin_AM_M3_ad) <- NULL

stopifnot(
  nrow(resultados_sin_AM_M3_ad) == 63L,
  nrow(resumen_sin_AM_M3_ad) == 3L,
  !anyDuplicated(
    resultados_sin_AM_M3_ad[, c("bloque", "taxon")]
  )
)

print(resumen_sin_AM_M3_ad)

# 10.4.3. Reconstruccion de permutaciones sin AM__AM1

resumen_permutaciones_sin_AM_ad <- do.call(
  rbind,
  lapply(names(estructuras_sin_AM_ad), function(id) {
    
    datos <- estructuras_sin_AM_ad[[id]]
    
    propietarios <- unique(
      datos$metadatos[, c("Owner_id", "categoria")]
    )
    
    frecuencias <- table(propietarios$categoria)
    
    n_posibles <- round(
      exp(
        lfactorial(nrow(propietarios)) -
          sum(lfactorial(as.numeric(frecuencias)))
      )
    )
    
    data.frame(
      bloque = id,
      n_propietarios = nrow(propietarios),
      n_asignaciones_posibles = n_posibles,
      n_permutaciones_previstas = min(
        n_permutaciones_max_ad,
        n_posibles - 1
      )
    )
  })
)

print(resumen_permutaciones_sin_AM_ad)

# 10.4.4. Generacion de permutaciones sin AM__AM1

set.seed(semilla_permutaciones_ad)

permutaciones_sin_AM_ad <- setNames(
  lapply(names(estructuras_sin_AM_ad), function(id) {
    
    datos <- estructuras_sin_AM_ad[[id]]
    
    propietarios <- unique(
      datos$metadatos[, c("Owner_id", "categoria")]
    )
    
    propietarios <- propietarios[
      order(propietarios$Owner_id), , drop = FALSE
    ]
    
    etiquetas <- as.character(propietarios$categoria)
    
    indice_propietario <- match(
      datos$metadatos$Owner_id,
      propietarios$Owner_id
    )
    
    if (bloques_ad[[id]]$variable == "Crop_residues") {
      
      categorias <- sort(unique(etiquetas))
      
      combinaciones <- combn(
        seq_along(etiquetas),
        sum(etiquetas == categorias[1])
      )
      
      asignaciones <- t(
        apply(combinaciones, 2, function(indices) {
          asignacion <- rep(
            categorias[2], length(etiquetas)
          )
          asignacion[indices] <- categorias[1]
          asignacion
        })
      )
      
      original <- apply(
        asignaciones, 1,
        function(x) all(x == etiquetas)
      )
      
      stopifnot(sum(original) == 1L)
      
      asignaciones <- asignaciones[
        !original, , drop = FALSE
      ]
      
      metodo <- "Exhaustivo"
      
    } else {
      
      asignaciones <- generar_permutaciones_propietarios_ad(
        estructura = list(propietarios = propietarios),
        n_permutaciones = n_permutaciones_max_ad
      )$asignaciones
      
      metodo <- "Monte Carlo"
    }
    
    colnames(asignaciones) <- propietarios$Owner_id
    
    permutaciones <- asignaciones[
      , indice_propietario, drop = FALSE
    ]
    
    colnames(permutaciones) <- colnames(datos$matriz)
    
    list(
      propietarios = propietarios,
      indice_propietario = indice_propietario,
      asignaciones = asignaciones,
      permutaciones = permutaciones,
      metodo = metodo
    )
  }),
  names(estructuras_sin_AM_ad)
)

resumen_generacion_sin_AM_ad <- do.call(
  rbind,
  lapply(names(permutaciones_sin_AM_ad), function(id) {
    
    datos <- permutaciones_sin_AM_ad[[id]]
    
    data.frame(
      bloque = id,
      metodo = datos$metodo,
      n_permutaciones = nrow(datos$permutaciones),
      n_invernaderos = ncol(datos$permutaciones),
      n_duplicadas = sum(
        duplicated(datos$asignaciones)
      )
    )
  })
)

print(resumen_generacion_sin_AM_ad)

# 10.4.5. Validacion de permutaciones sin AM__AM1

validacion_permutaciones_sin_AM_ad <- do.call(
  rbind,
  lapply(names(permutaciones_sin_AM_ad), function(id) {
    
    datos <- permutaciones_sin_AM_ad[[id]]
    estructura <- estructuras_sin_AM_ad[[id]]
    
    etiquetas <- as.character(
      datos$propietarios$categoria
    )
    
    categorias <- sort(unique(etiquetas))
    
    frecuencias <- table(
      factor(etiquetas, levels = categorias)
    )
    
    data.frame(
      bloque = id,
      
      numero_correcto = nrow(datos$asignaciones) ==
        resumen_permutaciones_sin_AM_ad$n_permutaciones_previstas[
          match(id, resumen_permutaciones_sin_AM_ad$bloque)
        ],
      
      sin_duplicados = !anyDuplicated(datos$asignaciones),
      
      sin_original = !any(apply(
        datos$asignaciones, 1,
        function(x) all(x == etiquetas)
      )),
      
      frecuencias_conservadas = all(apply(
        datos$asignaciones, 1,
        function(x) {
          all(table(factor(x, levels = categorias)) ==
                frecuencias)
        }
      )),
      
      dependencia_conservada = all(
        datos$permutaciones ==
          datos$asignaciones[
            , datos$indice_propietario, drop = FALSE
          ]
      ),
      
      alineacion_metadatos = identical(
        colnames(datos$permutaciones),
        as.character(estructura$metadatos$ID_invernadero)
      ),
      
      alineacion_matriz = identical(
        colnames(datos$permutaciones),
        colnames(estructura$matriz)
      )
    )
  })
)

stopifnot(
  all(as.matrix(
    validacion_permutaciones_sin_AM_ad[, -1]
  ))
)

print(validacion_permutaciones_sin_AM_ad)

# 10.4.6. Contrastes M2 sin AM__AM1

resultados_sin_AM_M2_ad <- do.call(
  rbind,
  lapply(names(estructuras_sin_AM_ad), function(id) {
    
    datos <- estructuras_sin_AM_ad[[id]]
    bloque <- bloques_ad[[id]]
    perm <- permutaciones_sin_AM_ad[[id]]
    
    resultado <- evaluar_simulaciones_cr2_ad(
      respuestas = datos$matriz,
      categorias = datos$metadatos$categoria,
      propietarios = datos$propietarios,
      permutaciones = perm$permutaciones,
      pesos = rep(1, ncol(datos$matriz))
    )
    
    data.frame(
      bloque = id,
      marcador = bloque$marcador,
      variable = bloque$variable,
      nivel = bloque$nivel,
      taxon = rownames(datos$matriz),
      resultado,
      row.names = NULL
    )
  })
)

# Integracion de M3 y M2

resultados_sin_AM_ad <- merge(
  resultados_sin_AM_M3_ad,
  resultados_sin_AM_M2_ad,
  by = c("bloque", "marcador", "variable", "nivel", "taxon")
)

resultados_sin_AM_ad$p_BH_bloque_M3 <-
  resultados_sin_AM_ad$p_BH_bloque

resultados_sin_AM_ad$p_BH_bloque_M2 <- ave(
  resultados_sin_AM_ad$p_permutacional,
  resultados_sin_AM_ad$bloque,
  FUN = function(p) p.adjust(p, method = "BH")
)

# Correccion BH conjunta para las 355 familias

columnas_AM_ad <- c(
  "bloque", "marcador", "variable", "nivel",
  "taxon", "p_HTZ", "p_permutacional"
)

resultados_familias_sin_AM_ad <- rbind(
  subset(
    resultados_BH_ad,
    marcador == "16S" & nivel == "Familia"
  )[, columnas_AM_ad],
  resultados_sin_AM_ad[, columnas_AM_ad]
)

stopifnot(
  nrow(resultados_sin_AM_ad) == 63L,
  nrow(resultados_familias_sin_AM_ad) == 355L
)

resultados_familias_sin_AM_ad$p_BH_nivel_M3 <-
  p.adjust(
    resultados_familias_sin_AM_ad$p_HTZ,
    method = "BH"
  )

resultados_familias_sin_AM_ad$p_BH_nivel_M2 <-
  p.adjust(
    resultados_familias_sin_AM_ad$p_permutacional,
    method = "BH"
  )

resultados_sin_AM_ad <- merge(
  resultados_sin_AM_ad,
  resultados_familias_sin_AM_ad[, c(
    "bloque", "taxon",
    "p_BH_nivel_M3", "p_BH_nivel_M2"
  )],
  by = c("bloque", "taxon")
)

# Comparacion con los resultados originales

comparacion_sin_AM_ad <- merge(
  resultados_sin_AM_ad,
  resultados_BH_ad[, c(
    "bloque", "taxon", "p_HTZ", "p_permutacional"
  )],
  by = c("bloque", "taxon"),
  suffixes = c("_sin_AM", "_original")
)

resumen_final_sin_AM_ad <- do.call(
  rbind,
  lapply(
    split(comparacion_sin_AM_ad, comparacion_sin_AM_ad$bloque),
    function(d) {
      data.frame(
        bloque = d$bloque[1],
        n_contrastes = nrow(d),
        invalidos_M2 = sum(!d$observado_valido),
        permutaciones_invalidas = sum(d$n_invalidos),
        nominales_M3_original = sum(d$p_HTZ_original < alfa_ad),
        nominales_M3_sin_AM = sum(d$p_HTZ_sin_AM < alfa_ad),
        nominales_M2_original = sum(d$p_permutacional_original < alfa_ad),
        nominales_M2_sin_AM = sum(d$p_permutacional_sin_AM < alfa_ad),
        BH_bloque_M3 = sum(d$p_BH_bloque_M3 < alfa_ad, na.rm = TRUE),
        BH_bloque_M2 = sum(d$p_BH_bloque_M2 < alfa_ad, na.rm = TRUE),
        BH_nivel_M3 = sum(d$p_BH_nivel_M3 < alfa_ad, na.rm = TRUE),
        BH_nivel_M2 = sum(d$p_BH_nivel_M2 < alfa_ad, na.rm = TRUE)
      )
    }
  )
)

rownames(resumen_final_sin_AM_ad) <- NULL

print(resumen_final_sin_AM_ad)

# 10.5. Integracion y cierre del bloque de sensibilidad

resumen_final_sensibilidad_ad <- data.frame(
  analisis = c(
    "Ponderacion por propietario",
    "Sustitucion de ceros",
    "Filtrado taxonomico",
    "Exclusion de AM__AM1"
  ),
  metodos_evaluados = c(
    "M3 y M2",
    "M3",
    "Descriptivo",
    "M3 y M2"
  ),
  conclusion = c(
    "Sin cambios en la significacion tras BH",
    "Sin cambios en la significacion tras BH",
    "Mayor sensibilidad en familias 16S",
    "Sin cambios en la significacion tras BH"
  ),
  modifica_conclusion_inferencial = c(
    FALSE, FALSE, NA, FALSE
  )
)

bloque_10_completado_ad <- TRUE

print(resumen_final_sensibilidad_ad, row.names = FALSE)

cat("\nBloque 10 completado correctamente.\n")

# 11. Exportacion de resultados

# 11.1. Tablas principales

dir.create("results", showWarnings = FALSE)

tablas_principales_ad <- list(
  abundancia_diferencial_contrastes = resultados_BH_ad,
  abundancia_diferencial_resumen_BH = resumen_BH_ad,
  abundancia_diferencial_evidencia = resumen_evidencia_ad,
  abundancia_diferencial_descriptivos = descriptivos_categorias_ad,
  abundancia_diferencial_magnitud_efecto = magnitud_efecto_ad,
  abundancia_diferencial_concordancia = resumen_concordancia_nominal_ad
)

for (nombre in names(tablas_principales_ad)) {
  
  write.csv(
    tablas_principales_ad[[nombre]],
    file = file.path("results", paste0(nombre, ".csv")),
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

cat(
  "Tablas principales exportadas:",
  length(tablas_principales_ad),
  "\n"
)

# 11.2. Tablas de sensibilidad y metodologia

tablas_complementarias_ad <- list(
  abundancia_diferencial_sensibilidad_ponderacion =
    resultados_ponderacion_BH_ad,
  abundancia_diferencial_sensibilidad_delta =
    resultados_delta_M3_ad,
  abundancia_diferencial_sensibilidad_filtrado =
    resumen_sensibilidad_filtrado_ad,
  abundancia_diferencial_sensibilidad_sin_AM =
    comparacion_sin_AM_ad,
  abundancia_diferencial_resumen_sensibilidad =
    resumen_final_sensibilidad_ad,
  abundancia_diferencial_error_tipo_I =
    resumen_error_tipo_I_metodos_ad,
  abundancia_diferencial_comparacion_metodos =
    resumen_global_metodos_ad,
  abundancia_diferencial_decision_metodologica =
    decision_metodologica_ad,
  abundancia_diferencial_cobertura_taxonomica =
    resumen_cobertura_escenarios_ad
)

for (nombre in names(tablas_complementarias_ad)) {
  
  write.csv(
    tablas_complementarias_ad[[nombre]],
    file = file.path("results", paste0(nombre, ".csv")),
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

cat(
  "Tablas complementarias exportadas:",
  length(tablas_complementarias_ad),
  "\n"
)

# 11.3. Validacion y cierre de la exportacion

archivos_resultados_ad <- file.path(
  "results",
  paste0(
    c(
      names(tablas_principales_ad),
      names(tablas_complementarias_ad)
    ),
    ".csv"
  )
)

stopifnot(
  length(archivos_resultados_ad) == 15L,
  all(file.exists(archivos_resultados_ad)),
  all(file.info(archivos_resultados_ad)$size > 0)
)

bloque_11_completado_ad <- TRUE

cat("Archivos CSV verificados:", length(archivos_resultados_ad), "\n")
cat("Bloque 11 completado correctamente.\n")

# 11.4. Figura de abundancia diferencial

library(ggplot2)

datos_figura_ad <- subset(
  resultados_BH_ad,
  nivel == "Familia"
)

datos_figura_ad$significacion <-
  -log10(datos_figura_ad$p_BH_bloque_M3)

datos_figura_ad$panel <- factor(
  datos_figura_ad$bloque,
  levels = c(
    "16S__Crop__Familia",
    "16S__How_organic_fertilizers__Familia",
    "ITS__Crop_residues__Familia",
    "ITS__How_organic_fertilizers__Familia",
    "ITS__Where_Organic_fertilizers__Familia"
  ),
  labels = c(
    "A. 16S - Crop",
    "B. 16S - Fertilization method",
    "C. ITS - Crop residues",
    "D. ITS - Fertilization method",
    "E. ITS - Fertilization location"
  )
)

# Etiquetado de las tres familias con menor p nominal por panel

etiquetas_figura_ad <- do.call(
  rbind,
  lapply(
    split(datos_figura_ad, datos_figura_ad$panel),
    function(d) {
      head(d[order(d$p_HTZ), ], 3)
    }
  )
)

figura_abundancia_diferencial_ad <- ggplot(
  datos_figura_ad,
  aes(
    x = amplitud_CLR,
    y = significacion,
    colour = marcador
  )
) +
  geom_point(
    size = 2,
    alpha = 0.65
  ) +
  geom_hline(
    yintercept = -log10(alfa_ad),
    linetype = "dashed",
    colour = "grey35",
    linewidth = 0.5
  ) +
  ggrepel::geom_text_repel(
    data = etiquetas_figura_ad,
    aes(label = taxon),
    size = 3,
    colour = "grey20",
    seed = 123,
    direction = "y",
    nudge_y = 0.18,
    force = 3,
    force_pull = 0.3,
    box.padding = 0.5,
    point.padding = 0.3,
    min.segment.length = 0,
    segment.colour = "grey50",
    segment.size = 0.3,
    max.overlaps = Inf,
    show.legend = FALSE
  )  +
  facet_wrap(
    ~ panel,
    ncol = 2
  ) +
  scale_colour_manual(
    values = c(
      "16S" = "#0072B2",
      "ITS" = "#D55E00"
    )
  ) +
  expand_limits(y = -log10(alfa_ad) + 0.15) +
  labs(
    x = "Range of mean CLR values across categories",
    y = expression(-log[10](BH-adjusted~italic(p))),
    colour = "Marker"
  ) +
  theme_bw(base_size = 11) +
  theme(
    legend.position = "bottom",
    strip.background = element_rect(
      fill = "grey95"
    ),
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    panel.spacing = grid::unit(1.2, "lines")
  )

print(figura_abundancia_diferencial_ad)

dir.create(
  "results/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

ggsave(
  "results/figures/abundancia_diferencial_familias.pdf",
  figura_abundancia_diferencial_ad,
  width = 12,
  height = 11,
  units = "in"
)

ggsave(
  "results/figures/abundancia_diferencial_familias.png",
  figura_abundancia_diferencial_ad,
  width = 12,
  height = 11,
  units = "in",
  dpi = 300
)
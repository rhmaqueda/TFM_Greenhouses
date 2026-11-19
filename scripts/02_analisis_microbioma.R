# ============================================================
# TFM - ANÁLISIS DE LAS COMUNIDADES MICROBIANAS DEL SUELO
# ============================================================
#
# Comunidades bacterianas (16S) y fúngicas (ITS)
# Invernaderos agrícolas del sureste ibérico
#
# Objetivos:
# 1. Importar y verificar las tablas de abundancias.
# 2. Seleccionar las 74 muestras de suelo.
# 3. Evaluar la profundidad y cobertura de secuenciación.
# 4. Analizar la diversidad alfa y beta.
# 5. Integrar los resultados con las propiedades edáficas
#    y las prácticas de manejo agrícola.
#
# Los archivos originales de data/raw/ no se modifican.
# ============================================================

# ============================================================
# 1. IMPORTACIÓN DE LAS TABLAS DE ABUNDANCIAS
# ============================================================

# Tabla bacteriana (16S)
asv_16s <- read.delim(
  "data/raw/feature_table.tsv",
  skip = 1,
  row.names = 1,
  check.names = FALSE,
  comment.char = "",
  quote = ""
)

# Tabla fúngica (ITS)
asv_its <- read.delim(
  "data/raw/feature-table_ITS.tsv",
  skip = 1,
  row.names = 1,
  check.names = FALSE,
  comment.char = "",
  quote = ""
)

# Comprobar dimensiones
dim(asv_16s)
dim(asv_its)

# ============================================================
# 2. IMPORTACIÓN DE LOS METADATOS
# ============================================================

# Importar metadatos originales
metadata <- readxl::read_excel(
  "data/raw/20261008_MetadataINV.xlsx",
  sheet = "Ready"
)

# Comprobar dimensiones y nombres de columnas
dim(metadata)
names(metadata)

# Comprobar los identificadores de las muestras
metadata$Code

# ============================================================
# 3. SELECCIÓN DE LAS MUESTRAS DE SUELO
# ============================================================

# Identificadores de las ocho muestras de arena
ids_arena <- c(
  "7ArMK", "12ArMK", "17MA2B", "26MA2CB",
  "30AB1", "34AB3", "36ABC1", "61RA1"
)

# Conservar exclusivamente las muestras de suelo
soil <- metadata[!metadata$Code %in% ids_arena, ]

# Verificar la selección
dim(soil)
setdiff(metadata$Code, soil$Code)

# ============================================================
# 4. CORRESPONDENCIA ENTRE METADATOS Y TABLAS DE ASV
# ============================================================

# Normalizar los identificadores de las muestras
ids_soil <- sub("-16S$", "", soil$Code)
ids_16s <- sub("-16S$", "", colnames(asv_16s))
ids_its <- sub("-ITS2$", "", colnames(asv_its))

# Comprobar que todas las muestras de suelo tienen datos
# de secuenciación para ambos marcadores
c(
  muestras_suelo = length(ids_soil),
  ausentes_16s = length(setdiff(ids_soil, ids_16s)),
  ausentes_its = length(setdiff(ids_soil, ids_its))
)
# ============================================================
# 5. SELECCIÓN Y ORDENACIÓN DE LAS MUESTRAS DE SUELO
# ============================================================

# Seleccionar las 74 muestras en el orden de los metadatos
asv_16s_soil <- asv_16s[
  ,
  match(ids_soil, ids_16s),
  drop = FALSE
]

asv_its_soil <- asv_its[
  ,
  match(ids_soil, ids_its),
  drop = FALSE
]

# Unificar los identificadores de las muestras
colnames(asv_16s_soil) <- ids_soil
colnames(asv_its_soil) <- ids_soil

# Verificar la correspondencia exacta
c(
  bacterias = identical(colnames(asv_16s_soil), ids_soil),
  hongos = identical(colnames(asv_its_soil), ids_soil)
)

# ============================================================
# 6. ELIMINACIÓN DE ASV AUSENTES EN LAS MUESTRAS DE SUELO
# ============================================================

# Conservar las ASV presentes en al menos una muestra de suelo
asv_16s_soil_filtrado <- asv_16s_soil[
  rowSums(asv_16s_soil) > 0,
  ,
  drop = FALSE
]

asv_its_soil_filtrado <- asv_its_soil[
  rowSums(asv_its_soil) > 0,
  ,
  drop = FALSE
]

# Comprobar dimensiones y conservación de lecturas
rbind(
  bacterias = dim(asv_16s_soil_filtrado),
  hongos = dim(asv_its_soil_filtrado)
)

c(
  bacterias = identical(
    colSums(asv_16s_soil_filtrado),
    colSums(asv_16s_soil)
  ),
  hongos = identical(
    colSums(asv_its_soil_filtrado),
    colSums(asv_its_soil)
  )
)

# ============================================================
# 7. CONTROL DE CALIDAD: PROFUNDIDAD DE SECUENCIACIÓN
# ============================================================

# Número total de lecturas por muestra
lecturas_16s <- colSums(asv_16s_soil_filtrado)
lecturas_its <- colSums(asv_its_soil_filtrado)

# Resumen de la profundidad de secuenciación
summary(lecturas_16s)
summary(lecturas_its)

# ============================================================
# 8. RIQUEZA OBSERVADA DE ASV
# ============================================================

# Número de ASV presentes en cada muestra
riqueza_16s <- colSums(asv_16s_soil_filtrado > 0)
riqueza_its <- colSums(asv_its_soil_filtrado > 0)

# Resumen de la riqueza observada
summary(riqueza_16s)
summary(riqueza_its)

# ============================================================
# 9. RELACIÓN ENTRE RIQUEZA Y PROFUNDIDAD DE SECUENCIACIÓN
# ============================================================

# Correlación de Spearman: bacterias (16S)
cor_16s <- cor.test(
  lecturas_16s,
  riqueza_16s,
  method = "spearman"
)

# Correlación de Spearman: hongos (ITS)
cor_its <- cor.test(
  lecturas_its,
  riqueza_its,
  method = "spearman"
)

# Mostrar resultados
cor_16s
cor_its

# ============================================================
# 10. CURVAS DE RAREFACCIÓN
# ============================================================

# Cargar el paquete vegan
library(vegan)

# Curvas de rarefacción bacteriana (16S)
vegan::rarecurve(
  t(asv_16s_soil_filtrado),
  step = 1000,
  sample = min(lecturas_16s),
  label = FALSE,
  xlab = "Número de lecturas",
  ylab = "Riqueza esperada de ASV",
  main = "Curvas de rarefacción bacteriana (16S)"
)

# Curvas de rarefacción fúngica (ITS)
vegan::rarecurve(
  t(asv_its_soil_filtrado),
  step = 1000,
  sample = min(lecturas_its),
  label = FALSE,
  xlab = "Número de lecturas",
  ylab = "Riqueza esperada de ASV",
  main = "Curvas de rarefacción fúngica (ITS)"
)

# ============================================================
# 11. ESTIMACIÓN DE LA COBERTURA DE GOOD
# ============================================================

# Número de ASV con una única lectura por muestra
singletons_16s <- colSums(asv_16s_soil_filtrado == 1)
singletons_its <- colSums(asv_its_soil_filtrado == 1)

# Cobertura de Good
cobertura_16s <- 1 - singletons_16s / lecturas_16s
cobertura_its <- 1 - singletons_its / lecturas_its

# Resumen de resultados
summary(cobertura_16s)
summary(cobertura_its)

# Comprobar el número de singletons
summary(singletons_16s)
summary(singletons_its)

# ============================================================
# 12. DIVERSIDAD ALFA: SHANNON Y SIMPSON
# ============================================================

# Bacterias (16S)
shannon_16s <- vegan::diversity(
  t(asv_16s_soil_filtrado),
  index = "shannon"
)

simpson_16s <- vegan::diversity(
  t(asv_16s_soil_filtrado),
  index = "simpson"
)

# Hongos (ITS)
shannon_its <- vegan::diversity(
  t(asv_its_soil_filtrado),
  index = "shannon"
)

simpson_its <- vegan::diversity(
  t(asv_its_soil_filtrado),
  index = "simpson"
)

# Resumen de los índices
summary(shannon_16s)
summary(simpson_16s)

summary(shannon_its)
summary(simpson_its)

# ============================================================
# 13. RELACIÓN ENTRE SHANNON Y PROFUNDIDAD DE SECUENCIACIÓN
# ============================================================

# Bacterias (16S)
cor_shannon_16s <- cor.test(
  lecturas_16s,
  shannon_16s,
  method = "spearman"
)

# Hongos (ITS)
cor_shannon_its <- cor.test(
  lecturas_its,
  shannon_its,
  method = "spearman"
)

# Mostrar resultados
cor_shannon_16s
cor_shannon_its

# ============================================================
# 14. RELACIÓN ENTRE SIMPSON Y PROFUNDIDAD DE SECUENCIACIÓN
# ============================================================

# Bacterias (16S)
cor_simpson_16s <- cor.test(
  lecturas_16s,
  simpson_16s,
  method = "spearman"
)

# Hongos (ITS)
cor_simpson_its <- cor.test(
  lecturas_its,
  simpson_its,
  method = "spearman"
)

# Mostrar resultados
cor_simpson_16s
cor_simpson_its

# ============================================================
# 15. SENSIBILIDAD A LA PROFUNDIDAD DE SECUENCIACIÓN
# ============================================================

# Rarefacción exploratoria de 16S a 5000 lecturas
set.seed(123)

asv_16s_5000 <- vegan::rrarefy(
  t(asv_16s_soil_filtrado),
  sample = 5000
)

# Calcular Shannon sobre la tabla rarefactada
shannon_16s_5000 <- vegan::diversity(
  asv_16s_5000,
  index = "shannon"
)

# Comprobar la correlación con la profundidad original
cor.test(
  lecturas_16s,
  shannon_16s_5000,
  method = "spearman"
)

# Comparación de Shannon antes y después de rarefactar
summary(shannon_16s - shannon_16s_5000)

cor.test(
  shannon_16s,
  shannon_16s_5000,
  method = "spearman"
)
# ============================================================
# 16. ESTABILIDAD DE SHANNON ANTE RAREFACCIONES REPETIDAS
# ============================================================

set.seed(123)

# Matriz para almacenar Shannon de 100 rarefacciones
shannon_16s_repeticiones <- replicate(
  100,
  vegan::diversity(
    vegan::rrarefy(
      t(asv_16s_soil_filtrado),
      sample = 5000
    ),
    index = "shannon"
  )
)

# Variabilidad de Shannon entre rarefacciones, por muestra
sd_shannon_16s <- apply(
  shannon_16s_repeticiones,
  1,
  sd
)

# Resumen de la variabilidad
summary(sd_shannon_16s)

# Shannon medio de las 100 rarefacciones
shannon_16s_5000_media <- rowMeans(
  shannon_16s_repeticiones
)

# Comprobar el resultado
summary(shannon_16s_5000_media)

# Correlación con la profundidad original
cor.test(
  lecturas_16s,
  shannon_16s_5000_media,
  method = "spearman"
)

# ============================================================
# 17. TABLA DE DIVERSIDAD ALFA
# ============================================================

diversidad_alfa <- data.frame(
  Code = ids_soil,
  lecturas_16s = as.numeric(lecturas_16s),
  riqueza_16s = as.numeric(riqueza_16s),
  shannon_16s = as.numeric(shannon_16s),
  simpson_16s = as.numeric(simpson_16s),
  shannon_16s_5000_media = as.numeric(shannon_16s_5000_media),
  lecturas_its = as.numeric(lecturas_its),
  riqueza_its = as.numeric(riqueza_its),
  shannon_its = as.numeric(shannon_its),
  simpson_its = as.numeric(simpson_its)
)

# Verificar las dimensiones y los identificadores
dim(diversidad_alfa)
identical(diversidad_alfa$Code, ids_soil)

# ============================================================
# 18. INTEGRACIÓN DE DIVERSIDAD ALFA Y METADATOS
# ============================================================

# Crear una tabla conjunta
datos_alfa <- cbind(
  soil,
  diversidad_alfa[, -1, drop = FALSE]
)

# Verificar dimensiones y correspondencia
dim(datos_alfa)

identical(
  sub("-16S$", "", datos_alfa$Code),
  diversidad_alfa$Code
)

# Comprobar que no hay valores ausentes en los índices
colSums(is.na(diversidad_alfa))

# ============================================================
# 19. EXPORTACIÓN DE LA TABLA DE DIVERSIDAD ALFA
# ============================================================

# Guardar la tabla integrada con los metadatos
write.csv(
  datos_alfa,
  file = "results/diversidad_alfa_suelo.csv",
  row.names = FALSE
)

# Comprobar que se ha creado correctamente
file.exists("results/diversidad_alfa_suelo.csv")

# ============================================================
# 20. EXPLORACIÓN DE LAS VARIABLES EDÁFICAS
# ============================================================

# Variables fisicoquímicas del suelo
variables_edaficas <- c(
  "pH", "EC", "TOC", "TN", "WRA",
  "CIC_Ca", "CIC_Mg", "CIC_Na", "CIC_K",
  "NOx", "PO4", "SO4", "Cl",
  "Mn", "Fe", "Cu", "Mo"
)

# Comprobar valores ausentes
colSums(is.na(datos_alfa[, variables_edaficas]))
# ============================================================
# 21. RELACIÓN ENTRE DIVERSIDAD ALFA Y PROPIEDADES EDÁFICAS
# ============================================================

# Correlación entre pH y Shannon bacteriano
cor_ph_16s <- cor.test(
  datos_alfa$pH,
  datos_alfa$shannon_16s,
  method = "spearman"
)

# Correlación entre pH y Shannon fúngico
cor_ph_its <- cor.test(
  datos_alfa$pH,
  datos_alfa$shannon_its,
  method = "spearman"
)

# Mostrar resultados
cor_ph_16s
cor_ph_its

# ============================================================
# 22. RELACIÓN ENTRE pH Y PROFUNDIDAD DE SECUENCIACIÓN
# ============================================================

cor_ph_lecturas_16s <- cor.test(
  datos_alfa$pH,
  datos_alfa$lecturas_16s,
  method = "spearman",
  exact = FALSE
)

cor_ph_lecturas_16s

# ============================================================
# 23. MODELO EXPLORATORIO: pH Y PROFUNDIDAD DE SECUENCIACIÓN
# ============================================================

modelo_ph_16s <- lm(
  shannon_16s ~ pH + log10(lecturas_16s),
  data = datos_alfa
)

summary(modelo_ph_16s)

# ============================================================
# 24. ESTRUCTURA JERÁRQUICA DEL MUESTREO
# ============================================================

# Número de propietarios e invernaderos
c(
  propietarios = length(unique(datos_alfa$Owner_id)),
  invernaderos = length(unique(datos_alfa$Greenhouse_id))
)

# Número de muestras por invernadero
summary(table(datos_alfa$Greenhouse_id))
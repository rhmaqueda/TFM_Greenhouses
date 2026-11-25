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

# Modelo lineal mixto: Shannon bacteriano y pH

modelo_mixto_ph_16s <- lme4::lmer(
  shannon_16s ~ pH + log10(lecturas_16s) +
    (1 | Owner_id/Greenhouse_id),
  data = datos_alfa,
  REML = TRUE
)

summary(modelo_mixto_ph_16s)

lme4::isSingular(modelo_mixto_ph_16s)

modelo_mixto_ph_16s@optinfo$conv
# Diagnóstico de residuos del modelo mixto



plot(
  fitted(modelo_mixto_ph_16s),
  residuals(modelo_mixto_ph_16s),
  xlab = "Valores ajustados",
  ylab = "Residuos",
  main = "Diagnóstico del modelo mixto: Shannon 16S",
  pch = 19
)

abline(h = 0, col = "red", lty = 2)

# Evaluación de la normalidad de los residuos

qqnorm(
  residuals(modelo_mixto_ph_16s),
  main = "Normalidad de los residuos: Shannon 16S",
  pch = 19
)

qqline(
  residuals(modelo_mixto_ph_16s),
  col = "red",
  lty = 2
)

# Diagnóstico de los efectos aleatorios del propietario

qqnorm(
  lme4::ranef(modelo_mixto_ph_16s)$Owner_id[, 1],
  main = "Normalidad de los efectos aleatorios: propietario",
  pch = 19
)

qqline(
  lme4::ranef(modelo_mixto_ph_16s)$Owner_id[, 1],
  col = "red",
  lty = 2
)

# Diagnóstico de los efectos aleatorios del invernadero

qqnorm(
  lme4::ranef(modelo_mixto_ph_16s)$`Greenhouse_id:Owner_id`[, 1],
  main = "Normalidad de los efectos aleatorios: invernadero",
  pch = 19
)

qqline(
  lme4::ranef(modelo_mixto_ph_16s)$`Greenhouse_id:Owner_id`[, 1],
  col = "red",
  lty = 2
)

# Evaluación inferencial de los efectos fijos
# Aproximación de Satterthwaite

modelo_mixto_ph_16s_test <- lmerTest::as_lmerModLmerTest(
  modelo_mixto_ph_16s
)

summary(modelo_mixto_ph_16s_test)

# Intervalos de confianza del 95 % de los efectos fijos

coeficientes_ph_16s <- coef(summary(modelo_mixto_ph_16s_test))

cbind(
  coeficientes_ph_16s,
  IC95_inferior = coeficientes_ph_16s[, "Estimate"] -
    qt(0.975, coeficientes_ph_16s[, "df"]) *
    coeficientes_ph_16s[, "Std. Error"],
  IC95_superior = coeficientes_ph_16s[, "Estimate"] +
    qt(0.975, coeficientes_ph_16s[, "df"]) *
    coeficientes_ph_16s[, "Std. Error"]
)

# Identificación de los efectos aleatorios del propietario

efectos_propietario_16s <- lme4::ranef(
  modelo_mixto_ph_16s
)$Owner_id

efectos_propietario_16s[
  order(efectos_propietario_16s[, 1]),
  , drop = FALSE
]

# Análisis de sensibilidad: exclusión temporal del propietario MA

modelo_mixto_ph_16s_sin_MA <- update(
  modelo_mixto_ph_16s_test,
  data = subset(datos_alfa, Owner_id != "MA")
)

summary(modelo_mixto_ph_16s_sin_MA)

# Análisis de sensibilidad: exclusión sucesiva de propietarios

sensibilidad_propietarios_16s <- do.call(
  rbind,
  lapply(unique(datos_alfa$Owner_id), function(prop) {
    
    datos_reducidos <- subset(datos_alfa, Owner_id != prop)
    
    modelo <- lmerTest::lmer(
      shannon_16s ~ pH + log10(lecturas_16s) +
        (1 | Owner_id/Greenhouse_id),
      data = datos_reducidos,
      REML = TRUE
    )
    
    coeficientes <- coef(summary(modelo))
    
    data.frame(
      propietario_excluido = prop,
      n_muestras = nobs(modelo),
      beta_pH = coeficientes["pH", "Estimate"],
      p_pH = coeficientes["pH", "Pr(>|t|)"],
      beta_lecturas = coeficientes["log10(lecturas_16s)", "Estimate"],
      p_lecturas = coeficientes["log10(lecturas_16s)", "Pr(>|t|)"],
      singular = lme4::isSingular(modelo),
      convergencia_ok = isTRUE(modelo@optinfo$conv$opt == 0) &&
        is.null(modelo@optinfo$conv$lme4$messages)
    )
  })
)

print(sensibilidad_propietarios_16s)

# Exportación del análisis de sensibilidad por propietario

write.csv(
  sensibilidad_propietarios_16s,
  file = "results/sensibilidad_propietarios_shannon_16s.csv",
  row.names = FALSE
)

file.exists(
  "results/sensibilidad_propietarios_shannon_16s.csv"
)

# Análisis de sensibilidad con Shannon bacteriano rarefactado

modelo_mixto_ph_16s_rare <- lmerTest::lmer(
  shannon_16s_5000_media ~ pH + log10(lecturas_16s) +
    (1 | Owner_id/Greenhouse_id),
  data = datos_alfa,
  REML = TRUE
)

summary(modelo_mixto_ph_16s_rare)

# Modelo mixto con Shannon rarefactado sin ajuste por profundidad

modelo_mixto_ph_16s_rare_sin_lecturas <- lmerTest::lmer(
  shannon_16s_5000_media ~ pH +
    (1 | Owner_id/Greenhouse_id),
  data = datos_alfa,
  REML = TRUE
)

summary(modelo_mixto_ph_16s_rare_sin_lecturas)

# Comprobación de singularidad de los modelos rarefactados

c(
  rare_ajustado = lme4::isSingular(
    modelo_mixto_ph_16s_rare
  ),
  rare_sin_lecturas = lme4::isSingular(
    modelo_mixto_ph_16s_rare_sin_lecturas
  )
)

# Diagnóstico de convergencia de los modelos rarefactados

modelo_mixto_ph_16s_rare@optinfo$conv

modelo_mixto_ph_16s_rare_sin_lecturas@optinfo$conv

# Diagnóstico de residuos: Shannon rarefactado ajustado

plot(
  fitted(modelo_mixto_ph_16s_rare),
  residuals(modelo_mixto_ph_16s_rare),
  xlab = "Valores ajustados",
  ylab = "Residuos",
  main = "Diagnóstico del modelo mixto: Shannon 16S rarefactado",
  pch = 19
)

abline(h = 0, col = "red", lty = 2)

# Normalidad de los residuos: Shannon 16S rarefactado

qqnorm(
  residuals(modelo_mixto_ph_16s_rare),
  main = "Normalidad de los residuos: Shannon 16S rarefactado",
  pch = 19
)

qqline(
  residuals(modelo_mixto_ph_16s_rare),
  col = "red",
  lty = 2
)

# Diagnóstico de residuos: Shannon rarefactado sin ajuste por profundidad

plot(
  fitted(modelo_mixto_ph_16s_rare_sin_lecturas),
  residuals(modelo_mixto_ph_16s_rare_sin_lecturas),
  xlab = "Valores ajustados",
  ylab = "Residuos",
  main = "Diagnóstico: Shannon rarefactado sin ajuste por lecturas",
  pch = 19
)

abline(h = 0, col = "red", lty = 2)

# Normalidad de los residuos: Shannon rarefactado sin ajuste

qqnorm(
  residuals(modelo_mixto_ph_16s_rare_sin_lecturas),
  main = "Normalidad: Shannon rarefactado sin ajuste por lecturas",
  pch = 19
)

qqline(
  residuals(modelo_mixto_ph_16s_rare_sin_lecturas),
  col = "red",
  lty = 2
)

# Normalidad de los efectos aleatorios del propietario
# Modelo rarefactado ajustado por profundidad

qqnorm(
  lme4::ranef(modelo_mixto_ph_16s_rare)$Owner_id[, 1],
  main = "Normalidad de los efectos aleatorios: propietario (16S rarefactado)",
  pch = 19
)

qqline(
  lme4::ranef(modelo_mixto_ph_16s_rare)$Owner_id[, 1],
  col = "red",
  lty = 2
)

# Normalidad de los efectos aleatorios del invernadero
# Modelo rarefactado ajustado por profundidad

qqnorm(
  lme4::ranef(modelo_mixto_ph_16s_rare)$`Greenhouse_id:Owner_id`[, 1],
  main = "Normalidad de los efectos aleatorios: invernadero (16S rarefactado)",
  pch = 19
)

qqline(
  lme4::ranef(modelo_mixto_ph_16s_rare)$`Greenhouse_id:Owner_id`[, 1],
  col = "red",
  lty = 2
)

# Normalidad de los efectos aleatorios del propietario
# Modelo rarefactado sin ajuste por profundidad

qqnorm(
  lme4::ranef(modelo_mixto_ph_16s_rare_sin_lecturas)$Owner_id[, 1],
  main = "Normalidad: propietario (16S rarefactado sin ajuste)",
  pch = 19
)

qqline(
  lme4::ranef(modelo_mixto_ph_16s_rare_sin_lecturas)$Owner_id[, 1],
  col = "red",
  lty = 2
)

# Normalidad de los efectos aleatorios del invernadero
# Modelo rarefactado sin ajuste por profundidad

qqnorm(
  lme4::ranef(
    modelo_mixto_ph_16s_rare_sin_lecturas
  )$`Greenhouse_id:Owner_id`[, 1],
  main = "Normalidad: invernadero (16S rarefactado sin ajuste)",
  pch = 19
)

qqline(
  lme4::ranef(
    modelo_mixto_ph_16s_rare_sin_lecturas
  )$`Greenhouse_id:Owner_id`[, 1],
  col = "red",
  lty = 2
)

# Tabla comparativa de los modelos mixtos de Shannon bacteriano

modelos_shannon_16s <- list(
  original_ajustado = modelo_mixto_ph_16s_test,
  rarefactado_ajustado = modelo_mixto_ph_16s_rare,
  rarefactado_sin_ajuste = modelo_mixto_ph_16s_rare_sin_lecturas
)

comparacion_modelos_shannon_16s <- do.call(
  rbind,
  lapply(names(modelos_shannon_16s), function(nombre) {
    
    modelo <- modelos_shannon_16s[[nombre]]
    coefs <- coef(summary(modelo))
    
    margen <- qt(0.975, coefs[, "df"]) *
      coefs[, "Std. Error"]
    
    data.frame(
      modelo = nombre,
      variable = rownames(coefs),
      n_muestras = nobs(modelo),
      beta = coefs[, "Estimate"],
      error_estandar = coefs[, "Std. Error"],
      gl = coefs[, "df"],
      t = coefs[, "t value"],
      p = coefs[, "Pr(>|t|)"],
      IC95_inferior = coefs[, "Estimate"] - margen,
      IC95_superior = coefs[, "Estimate"] + margen,
      row.names = NULL
    )
  })
)

print(comparacion_modelos_shannon_16s)

# Exportación de los resultados de los modelos mixtos

write.csv(
  comparacion_modelos_shannon_16s,
  file = "results/comparacion_modelos_shannon_16s.csv",
  row.names = FALSE
)

file.exists(
  "results/comparacion_modelos_shannon_16s.csv"
)

# Evaluación de la colinealidad entre variables edáficas

cor_edaficas_alfa <- cor(
  datos_alfa[, variables_edaficas],
  method = "spearman",
  use = "complete.obs"
)

round(cor_edaficas_alfa, 2)

# Identificación de correlaciones edáficas elevadas

pares_cor_edaficas <- which(
  abs(cor_edaficas_alfa) >= 0.70 &
    upper.tri(cor_edaficas_alfa),
  arr.ind = TRUE
)

correlaciones_edaficas_altas <- data.frame(
  variable_1 = rownames(cor_edaficas_alfa)[
    pares_cor_edaficas[, 1]
  ],
  variable_2 = colnames(cor_edaficas_alfa)[
    pares_cor_edaficas[, 2]
  ],
  rho = cor_edaficas_alfa[pares_cor_edaficas]
)

correlaciones_edaficas_altas <- correlaciones_edaficas_altas[
  order(-abs(correlaciones_edaficas_altas$rho)),
]

print(correlaciones_edaficas_altas)

# Exportación de la matriz de correlaciones edáficas

write.csv(
  cor_edaficas_alfa,
  file = "results/correlaciones_edaficas_alfa.csv",
  row.names = TRUE
)

file.exists("results/correlaciones_edaficas_alfa.csv")

# Modelos mixtos individuales: propiedades edáficas y Shannon 16S

resultados_edaficos_shannon_16s <- do.call(
  rbind,
  lapply(variables_edaficas, function(variable) {
    
    datos_modelo <- datos_alfa
    
    datos_modelo$predictor <- as.numeric(
      scale(datos_modelo[[variable]])
    )
    
    modelo <- lmerTest::lmer(
      shannon_16s ~ predictor + log10(lecturas_16s) +
        (1 | Owner_id/Greenhouse_id),
      data = datos_modelo,
      REML = TRUE
    )
    
    coefs <- coef(summary(modelo))["predictor", ]
    
    margen <- qt(0.975, coefs["df"]) *
      coefs["Std. Error"]
    
    data.frame(
      variable = variable,
      n_muestras = nobs(modelo),
      beta = coefs["Estimate"],
      error_estandar = coefs["Std. Error"],
      gl = coefs["df"],
      t = coefs["t value"],
      p = coefs["Pr(>|t|)"],
      IC95_inferior = coefs["Estimate"] - margen,
      IC95_superior = coefs["Estimate"] + margen,
      singular = lme4::isSingular(modelo),
      convergencia_ok = isTRUE(modelo@optinfo$conv$opt == 0) &&
        is.null(modelo@optinfo$conv$lme4$messages),
      row.names = NULL
    )
  })
)

print(resultados_edaficos_shannon_16s)

# Corrección por comparaciones múltiples: Benjamini-Hochberg

resultados_edaficos_shannon_16s$p_FDR <- p.adjust(
  resultados_edaficos_shannon_16s$p,
  method = "BH"
)

resultados_edaficos_shannon_16s[
  order(resultados_edaficos_shannon_16s$p),
  c("variable", "beta", "p", "p_FDR")
]

# Exportación de los modelos mixtos edáficos: Shannon 16S

write.csv(
  resultados_edaficos_shannon_16s,
  file = "results/modelos_edaficos_shannon_16s.csv",
  row.names = FALSE
)

file.exists("results/modelos_edaficos_shannon_16s.csv")

# Almacenamiento de los modelos mixtos edáficos: Shannon 16S

modelos_edaficos_shannon_16s <- setNames(
  lapply(variables_edaficas, function(variable) {
    
    datos_modelo <- datos_alfa
    
    datos_modelo$predictor <- as.numeric(
      scale(datos_modelo[[variable]])
    )
    
    lmerTest::lmer(
      shannon_16s ~ predictor + log10(lecturas_16s) +
        (1 | Owner_id/Greenhouse_id),
      data = datos_modelo,
      REML = TRUE
    )
  }),
  variables_edaficas
)

length(modelos_edaficos_shannon_16s)

# Diagnóstico de residuos: modelos edáficos de Shannon 16S

par_anterior <- par(mfrow = c(3, 3), mar = c(4, 4, 3, 1))

for (variable in variables_edaficas) {
  
  modelo <- modelos_edaficos_shannon_16s[[variable]]
  
  plot(
    fitted(modelo),
    residuals(modelo),
    xlab = "Valores ajustados",
    ylab = "Residuos",
    main = variable,
    pch = 19,
    cex = 0.7
  )
  
  abline(h = 0, col = "red", lty = 2)
}

par(par_anterior)

# Diagnóstico de normalidad de los residuos:
# modelos edáficos de Shannon 16S

par_anterior <- par(mfrow = c(3, 3), mar = c(4, 4, 3, 1))

for (variable in variables_edaficas) {
  
  modelo <- modelos_edaficos_shannon_16s[[variable]]
  
  qqnorm(
    residuals(modelo),
    main = variable,
    xlab = "Cuantiles teóricos",
    ylab = "Cuantiles observados",
    pch = 19,
    cex = 0.7
  )
  
  qqline(
    residuals(modelo),
    col = "red",
    lty = 2
  )
}

par(par_anterior)

# Diagnóstico de los efectos aleatorios de propietario:
# modelos edáficos de Shannon 16S

par_anterior <- par(mfrow = c(3, 3), mar = c(4, 4, 3, 1))

for (variable in variables_edaficas) {
  
  modelo <- modelos_edaficos_shannon_16s[[variable]]
  
  efectos_propietario <- lme4::ranef(modelo)$Owner_id[, 1]
  
  qqnorm(
    efectos_propietario,
    main = variable,
    xlab = "Cuantiles teóricos",
    ylab = "Cuantiles observados",
    pch = 19,
    cex = 0.7
  )
  
  qqline(
    efectos_propietario,
    col = "red",
    lty = 2
  )
}

par(par_anterior)

# Diagnóstico de los efectos aleatorios de invernadero:
# modelos edáficos de Shannon 16S

par_anterior <- par(mfrow = c(3, 3), mar = c(4, 4, 3, 1))

for (variable in variables_edaficas) {
  
  modelo <- modelos_edaficos_shannon_16s[[variable]]
  
  efectos_invernadero <- lme4::ranef(modelo)$
    `Greenhouse_id:Owner_id`[, 1]
  
  qqnorm(
    efectos_invernadero,
    main = variable,
    xlab = "Cuantiles teóricos",
    ylab = "Cuantiles observados",
    pch = 19,
    cex = 0.7
  )
  
  qqline(
    efectos_invernadero,
    col = "red",
    lty = 2
  )
}

par(par_anterior)

# Identificación del propietario con menor efecto aleatorio

efectos_minimos_propietarios_16s <- do.call(
  rbind,
  lapply(variables_edaficas, function(variable) {
    
    modelo <- modelos_edaficos_shannon_16s[[variable]]
    
    efectos <- lme4::ranef(modelo)$Owner_id
    
    posicion <- which.min(efectos[, 1])
    
    data.frame(
      variable = variable,
      propietario = rownames(efectos)[posicion],
      efecto_aleatorio = efectos[posicion, 1]
    )
  })
)

print(efectos_minimos_propietarios_16s)

# Análisis de sensibilidad de los modelos edáficos
# de Shannon 16S excluyendo temporalmente MA

sensibilidad_edafica_16s_sin_MA <- do.call(
  rbind,
  lapply(variables_edaficas, function(variable) {
    
    datos_modelo <- datos_alfa
    
    datos_modelo$predictor <- as.numeric(
      scale(datos_modelo[[variable]])
    )
    
    datos_reducidos <- subset(
      datos_modelo,
      Owner_id != "MA"
    )
    
    modelo <- lmerTest::lmer(
      shannon_16s ~ predictor + log10(lecturas_16s) +
        (1 | Owner_id/Greenhouse_id),
      data = datos_reducidos,
      REML = TRUE
    )
    
    coefs <- coef(summary(modelo))["predictor", ]
    
    margen <- qt(0.975, coefs["df"]) *
      coefs["Std. Error"]
    
    data.frame(
      variable = variable,
      n_muestras = nobs(modelo),
      beta = coefs["Estimate"],
      error_estandar = coefs["Std. Error"],
      p = coefs["Pr(>|t|)"],
      IC95_inferior = coefs["Estimate"] - margen,
      IC95_superior = coefs["Estimate"] + margen,
      singular = lme4::isSingular(modelo),
      convergencia_ok = isTRUE(
        modelo@optinfo$conv$opt == 0
      ) && is.null(modelo@optinfo$conv$lme4$messages),
      row.names = NULL
    )
  })
)

print(sensibilidad_edafica_16s_sin_MA)

# Corrección FDR del análisis de sensibilidad sin MA

sensibilidad_edafica_16s_sin_MA$p_FDR <- p.adjust(
  sensibilidad_edafica_16s_sin_MA$p,
  method = "BH"
)

sensibilidad_edafica_16s_sin_MA[
  order(sensibilidad_edafica_16s_sin_MA$p),
  c("variable", "beta", "p", "p_FDR")
]

# Exportación del análisis de sensibilidad edáfico sin MA

write.csv(
  sensibilidad_edafica_16s_sin_MA,
  file = "results/sensibilidad_edafica_shannon_16s_sin_MA.csv",
  row.names = FALSE
)

file.exists(
  "results/sensibilidad_edafica_shannon_16s_sin_MA.csv"
)

# Modelos mixtos edáficos: Shannon 16S rarefactado
# con ajuste por profundidad de secuenciación original

resultados_edaficos_shannon_16s_rare <- do.call(
  rbind,
  lapply(variables_edaficas, function(variable) {
    
    datos_modelo <- datos_alfa
    
    datos_modelo$predictor <- as.numeric(
      scale(datos_modelo[[variable]])
    )
    
    modelo <- lmerTest::lmer(
      shannon_16s_5000_media ~ predictor +
        log10(lecturas_16s) +
        (1 | Owner_id/Greenhouse_id),
      data = datos_modelo,
      REML = TRUE
    )
    
    coefs <- coef(summary(modelo))["predictor", ]
    
    margen <- qt(0.975, coefs["df"]) *
      coefs["Std. Error"]
    
    data.frame(
      variable = variable,
      n_muestras = nobs(modelo),
      beta = coefs["Estimate"],
      error_estandar = coefs["Std. Error"],
      gl = coefs["df"],
      t = coefs["t value"],
      p = coefs["Pr(>|t|)"],
      IC95_inferior = coefs["Estimate"] - margen,
      IC95_superior = coefs["Estimate"] + margen,
      singular = lme4::isSingular(modelo),
      convergencia_ok = isTRUE(
        modelo@optinfo$conv$opt == 0
      ) && is.null(modelo@optinfo$conv$lme4$messages),
      row.names = NULL
    )
  })
)

print(resultados_edaficos_shannon_16s_rare)

# Corrección FDR: Shannon 16S rarefactado
# con ajuste por profundidad de secuenciación

resultados_edaficos_shannon_16s_rare$p_FDR <- p.adjust(
  resultados_edaficos_shannon_16s_rare$p,
  method = "BH"
)

resultados_edaficos_shannon_16s_rare[
  order(resultados_edaficos_shannon_16s_rare$p),
  c("variable", "beta", "p", "p_FDR")
]

# Exportación de los modelos edáficos de Shannon 16S
# rarefactado con ajuste por profundidad de secuenciación

write.csv(
  resultados_edaficos_shannon_16s_rare,
  file = "results/modelos_edaficos_shannon_16s_rare.csv",
  row.names = FALSE
)

file.exists(
  "results/modelos_edaficos_shannon_16s_rare.csv"
)

# Modelos mixtos edáficos: Shannon 16S rarefactado
# sin ajuste por profundidad de secuenciación original

resultados_edaficos_shannon_16s_rare_sin_ajuste <- do.call(
  rbind,
  lapply(variables_edaficas, function(variable) {
    
    datos_modelo <- datos_alfa
    
    datos_modelo$predictor <- as.numeric(
      scale(datos_modelo[[variable]])
    )
    
    modelo <- lmerTest::lmer(
      shannon_16s_5000_media ~ predictor +
        (1 | Owner_id/Greenhouse_id),
      data = datos_modelo,
      REML = TRUE
    )
    
    coefs <- coef(summary(modelo))["predictor", ]
    
    margen <- qt(0.975, coefs["df"]) *
      coefs["Std. Error"]
    
    data.frame(
      variable = variable,
      n_muestras = nobs(modelo),
      beta = coefs["Estimate"],
      error_estandar = coefs["Std. Error"],
      gl = coefs["df"],
      t = coefs["t value"],
      p = coefs["Pr(>|t|)"],
      IC95_inferior = coefs["Estimate"] - margen,
      IC95_superior = coefs["Estimate"] + margen,
      singular = lme4::isSingular(modelo),
      convergencia_ok = isTRUE(
        modelo@optinfo$conv$opt == 0
      ) && is.null(modelo@optinfo$conv$lme4$messages),
      row.names = NULL
    )
  })
)

print(resultados_edaficos_shannon_16s_rare_sin_ajuste)

# Corrección FDR: Shannon 16S rarefactado
# sin ajuste por profundidad de secuenciación

resultados_edaficos_shannon_16s_rare_sin_ajuste$p_FDR <- p.adjust(
  resultados_edaficos_shannon_16s_rare_sin_ajuste$p,
  method = "BH"
)

resultados_edaficos_shannon_16s_rare_sin_ajuste[
  order(resultados_edaficos_shannon_16s_rare_sin_ajuste$p),
  c("variable", "beta", "p", "p_FDR")
]

# Exportación de los modelos edáficos de Shannon 16S
# rarefactado sin ajuste por profundidad de secuenciación

write.csv(
  resultados_edaficos_shannon_16s_rare_sin_ajuste,
  file = "results/modelos_edaficos_shannon_16s_rare_sin_ajuste.csv",
  row.names = FALSE
)

file.exists(
  "results/modelos_edaficos_shannon_16s_rare_sin_ajuste.csv"
)

# Almacenamiento de los modelos mixtos con Shannon 16S rarefactado

modelos_edaficos_shannon_16s_rare <- setNames(
  lapply(variables_edaficas, function(variable) {
    
    datos_modelo <- datos_alfa
    
    datos_modelo$predictor <- as.numeric(
      scale(datos_modelo[[variable]])
    )
    
    list(
      ajustado = lmerTest::lmer(
        shannon_16s_5000_media ~ predictor +
          log10(lecturas_16s) +
          (1 | Owner_id/Greenhouse_id),
        data = datos_modelo,
        REML = TRUE
      ),
      
      sin_ajuste = lmerTest::lmer(
        shannon_16s_5000_media ~ predictor +
          (1 | Owner_id/Greenhouse_id),
        data = datos_modelo,
        REML = TRUE
      )
    )
  }),
  variables_edaficas
)

c(
  variables = length(modelos_edaficos_shannon_16s_rare),
  modelos = sum(lengths(modelos_edaficos_shannon_16s_rare))
)

# Diagnóstico de residuos: Shannon 16S rarefactado ajustado

par_anterior <- par(mfrow = c(3, 3), mar = c(4, 4, 3, 1))

for (variable in variables_edaficas) {
  
  modelo <- modelos_edaficos_shannon_16s_rare[[variable]]$ajustado
  
  plot(
    fitted(modelo),
    residuals(modelo),
    xlab = "Valores ajustados",
    ylab = "Residuos",
    main = variable,
    pch = 19,
    cex = 0.7
  )
  
  abline(h = 0, col = "red", lty = 2)
}

par(par_anterior)

# Diagnóstico de normalidad de los residuos:
# Shannon 16S rarefactado ajustado

par_anterior <- par(mfrow = c(3, 3), mar = c(4, 4, 3, 1))

for (variable in variables_edaficas) {
  
  modelo <- modelos_edaficos_shannon_16s_rare[[variable]]$ajustado
  
  qqnorm(
    residuals(modelo),
    main = variable,
    xlab = "Cuantiles teóricos",
    ylab = "Cuantiles observados",
    pch = 19,
    cex = 0.7
  )
  
  qqline(
    residuals(modelo),
    col = "red",
    lty = 2
  )
}

par(par_anterior)
# Diagnóstico de los efectos aleatorios de propietario:
# Shannon 16S rarefactado ajustado

par_anterior <- par(mfrow = c(3, 3), mar = c(4, 4, 3, 1))

for (variable in variables_edaficas) {
  
  modelo <- modelos_edaficos_shannon_16s_rare[[variable]]$ajustado
  
  efectos_propietario <- lme4::ranef(modelo)$Owner_id[, 1]
  
  qqnorm(
    efectos_propietario,
    main = variable,
    xlab = "Cuantiles teóricos",
    ylab = "Cuantiles observados",
    pch = 19,
    cex = 0.7
  )
  
  qqline(
    efectos_propietario,
    col = "red",
    lty = 2
  )
}

par(par_anterior)
# Diagnóstico de los efectos aleatorios de invernadero:
# Shannon 16S rarefactado ajustado

par_anterior <- par(mfrow = c(3, 3), mar = c(4, 4, 3, 1))

for (variable in variables_edaficas) {
  
  modelo <- modelos_edaficos_shannon_16s_rare[[variable]]$ajustado
  
  efectos_invernadero <- lme4::ranef(modelo)$
    `Greenhouse_id:Owner_id`[, 1]
  
  qqnorm(
    efectos_invernadero,
    main = variable,
    xlab = "Cuantiles teóricos",
    ylab = "Cuantiles observados",
    pch = 19,
    cex = 0.7
  )
  
  qqline(
    efectos_invernadero,
    col = "red",
    lty = 2
  )
}

par(par_anterior)
  
  # Diagnóstico de residuos:
  # Shannon 16S rarefactado sin ajuste por profundidad
  
  par_anterior <- par(mfrow = c(3, 3), mar = c(4, 4, 3, 1))
  
  for (variable in variables_edaficas) {
    
    modelo <- modelos_edaficos_shannon_16s_rare[[variable]]$sin_ajuste
    
    plot(
      fitted(modelo),
      residuals(modelo),
      xlab = "Valores ajustados",
      ylab = "Residuos",
      main = variable,
      pch = 19,
      cex = 0.7
    )
    
    abline(h = 0, col = "red", lty = 2)
  }
  
  par(par_anterior)
  
  # Diagnóstico de normalidad de los residuos:
  # Shannon 16S rarefactado sin ajuste por profundidad
  
  par_anterior <- par(mfrow = c(3, 3), mar = c(4, 4, 3, 1))
  
  for (variable in variables_edaficas) {
    
    modelo <- modelos_edaficos_shannon_16s_rare[[variable]]$sin_ajuste
    
    qqnorm(
      residuals(modelo),
      main = variable,
      xlab = "Cuantiles teóricos",
      ylab = "Cuantiles observados",
      pch = 19,
      cex = 0.7
    )
    
    qqline(
      residuals(modelo),
      col = "red",
      lty = 2
    )
  }
  
  par(par_anterior)

  # Diagnóstico de los efectos aleatorios de propietario:
  # Shannon 16S rarefactado sin ajuste por profundidad
  
  par_anterior <- par(mfrow = c(3, 3), mar = c(4, 4, 3, 1))
  
  for (variable in variables_edaficas) {
    
    modelo <- modelos_edaficos_shannon_16s_rare[[variable]]$sin_ajuste
    
    efectos_propietario <- lme4::ranef(modelo)$Owner_id[, 1]
    
    qqnorm(
      efectos_propietario,
      main = variable,
      xlab = "Cuantiles teóricos",
      ylab = "Cuantiles observados",
      pch = 19,
      cex = 0.7
    )
    
    qqline(
      efectos_propietario,
      col = "red",
      lty = 2
    )
  }
  
  par(par_anterior)
  
  # Diagnóstico de los efectos aleatorios de invernadero:
  # Shannon 16S rarefactado sin ajuste por profundidad
  
  par_anterior <- par(mfrow = c(3, 3), mar = c(4, 4, 3, 1))
  
  for (variable in variables_edaficas) {
    
    modelo <- modelos_edaficos_shannon_16s_rare[[variable]]$sin_ajuste
    
    efectos_invernadero <- lme4::ranef(modelo)[[
      "Greenhouse_id:Owner_id"
    ]][, 1]
    
    qqnorm(
      efectos_invernadero,
      main = variable,
      xlab = "Cuantiles teóricos",
      ylab = "Cuantiles observados",
      pch = 19,
      cex = 0.7
    )
    
    qqline(
      efectos_invernadero,
      col = "red",
      lty = 2
    )
  }
  
  par(par_anterior)
  
  # Comparación de la varianza residual de los modelos rarefactados
  
  comparacion_varianza_residual_16s <- do.call(
    rbind,
    lapply(variables_edaficas, function(variable) {
      
      modelos <- modelos_edaficos_shannon_16s_rare[[variable]]
      
      var_ajustado <- sigma(modelos$ajustado)^2
      var_sin_ajuste <- sigma(modelos$sin_ajuste)^2
      
      data.frame(
        variable = variable,
        varianza_ajustado = var_ajustado,
        varianza_sin_ajuste = var_sin_ajuste,
        razon_varianzas = var_sin_ajuste / var_ajustado,
        reduccion_porcentual = 100 *
          (1 - var_ajustado / var_sin_ajuste)
      )
    })
  )
  
  print(comparacion_varianza_residual_16s)
  
  # Exportación de la comparación de varianzas residuales
  
  write.csv(
    comparacion_varianza_residual_16s,
    file = "results/comparacion_varianza_residual_16s.csv",
    row.names = FALSE
  )
  
  file.exists("results/comparacion_varianza_residual_16s.csv")
  
  # Integración de los resultados edáficos de Shannon 16S
  
  comparacion_edafica_shannon_16s <- rbind(
    transform(
      resultados_edaficos_shannon_16s,
      modelo = "Original ajustado"
    ),
    transform(
      resultados_edaficos_shannon_16s_rare,
      modelo = "Rarefactado ajustado"
    ),
    transform(
      resultados_edaficos_shannon_16s_rare_sin_ajuste,
      modelo = "Rarefactado sin ajuste"
    )
  )
  
  table(comparacion_edafica_shannon_16s$modelo)
  
  # Exportación de la comparación integrada de Shannon 16S
  
  write.csv(
    comparacion_edafica_shannon_16s,
    file = "results/comparacion_edafica_shannon_16s.csv",
    row.names = FALSE
  )
  
  file.exists("results/comparacion_edafica_shannon_16s.csv")
  
  # Forest plot: propiedades edáficas y Shannon bacteriano
  
  library(ggplot2)
  
  figura_edafica_shannon_16s <- ggplot(
    comparacion_edafica_shannon_16s,
    aes(
      x = beta,
      y = factor(variable, levels = rev(variables_edaficas)),
      colour = modelo
    )
  ) +
    geom_vline(
      xintercept = 0,
      linetype = "dashed",
      colour = "grey50"
    ) +
    geom_errorbar(
      aes(
        xmin = IC95_inferior,
        xmax = IC95_superior
      ),
      orientation = "y",
      width = 0.15,
      position = position_dodge(width = 0.65),
      linewidth = 0.6
    ) +
    geom_point(
      position = position_dodge(width = 0.65),
      size = 2.3
    ) +
    scale_colour_manual(
      values = c(
        "Original ajustado" = "#0072B2",
        "Rarefactado ajustado" = "#009E73",
        "Rarefactado sin ajuste" = "#D55E00"
      )
    ) +
    labs(
      x = "Coeficiente del predictor estandarizado (β)",
      y = "Propiedad fisicoquímica del suelo",
      colour = "Modelo"
    ) +
    theme_bw(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      legend.position = "bottom",
      legend.title = element_blank(),
      legend.text = element_text(size = 9),
      axis.text = element_text(colour = "black")
    )
  
  print(figura_edafica_shannon_16s)
  
  # Exportación del forest plot de Shannon bacteriano
  
  ggsave(
    filename = "results/figures/forest_plot_edafico_shannon_16s.png",
    plot = figura_edafica_shannon_16s,
    width = 24,
    height = 20,
    units = "cm",
    dpi = 600,
    bg = "white"
  )
  
  file.exists(
    "results/figures/forest_plot_edafico_shannon_16s.png"
  )
  
  # Exportación del forest plot en formato vectorial
  
  ggplot2::ggsave(
    filename = "results/figures/forest_plot_edafico_shannon_16s.pdf",
    plot = figura_edafica_shannon_16s,
    device = grDevices::cairo_pdf,
    width = 24,
    height = 20,
    units = "cm",
    bg = "white"
  )
  
  file.exists(
    "results/figures/forest_plot_edafico_shannon_16s.pdf"
  )
  
  # Asociación entre Shannon fúngico y profundidad de secuenciación
  
  modelo_profundidad_shannon_its <- lmerTest::lmer(
    shannon_its ~ log10(lecturas_its) +
      (1 | Owner_id/Greenhouse_id),
    data = datos_alfa,
    REML = TRUE
  )
  
  summary(modelo_profundidad_shannon_its)
  
  # Modelo simplificado de profundidad de secuenciación y Shannon ITS
  
  modelo_profundidad_shannon_its_propietario <- lmerTest::lmer(
    shannon_its ~ log10(lecturas_its) + (1 | Owner_id),
    data = datos_alfa,
    REML = TRUE
  )
  
  summary(modelo_profundidad_shannon_its_propietario)
  
  # Comparación de la singularidad de los modelos ITS
  
  c(
    modelo_anidado = lme4::isSingular(
      modelo_profundidad_shannon_its
    ),
    modelo_simplificado = lme4::isSingular(
      modelo_profundidad_shannon_its_propietario
    )
  )
  
  # Comprobación de la convergencia del modelo simplificado ITS
  
  modelo_profundidad_shannon_its_propietario@optinfo$conv
  
  # Diagnóstico de residuos del modelo simplificado ITS
  
  plot(
    fitted(modelo_profundidad_shannon_its_propietario),
    residuals(modelo_profundidad_shannon_its_propietario),
    xlab = "Valores ajustados",
    ylab = "Residuos",
    main = "Shannon ITS: residuos frente a valores ajustados",
    pch = 19,
    col = "steelblue"
  )
  
  abline(h = 0, col = "red", lty = 2)
  
  # Normalidad de los residuos del modelo simplificado ITS
  
  par(mfrow = c(1, 1))
  
  qqnorm(
    residuals(modelo_profundidad_shannon_its_propietario),
    main = "Shannon ITS: Q-Q plot de residuos",
    pch = 19,
    col = "steelblue"
  )
  
  qqline(
    residuals(modelo_profundidad_shannon_its_propietario),
    col = "red",
    lwd = 2
  )
  
  # Normalidad de los efectos aleatorios de los propietarios ITS
  
  efectos_propietarios_its <- lme4::ranef(
    modelo_profundidad_shannon_its_propietario
  )$Owner_id[, 1]
  
  qqnorm(
    efectos_propietarios_its,
    main = "Shannon ITS: Q-Q plot de propietarios",
    pch = 19,
    col = "steelblue"
  )
  
  qqline(
    efectos_propietarios_its,
    col = "red",
    lwd = 2
  )
  
  # Identificación de los efectos aleatorios de los propietarios ITS
  
  efectos_propietarios_its_tabla <- lme4::ranef(
    modelo_profundidad_shannon_its_propietario
  )$Owner_id
  
  efectos_propietarios_its_tabla[
    order(efectos_propietarios_its_tabla[, 1]),
    ,
    drop = FALSE
  ]
  
  # Análisis de sensibilidad del modelo ITS sin el propietario AM
  
  modelo_profundidad_shannon_its_sin_AM <- lmerTest::lmer(
    shannon_its ~ log10(lecturas_its) + (1 | Owner_id),
    data = subset(datos_alfa, Owner_id != "AM"),
    REML = TRUE
  )
  
  summary(modelo_profundidad_shannon_its_sin_AM)
  
  # Análisis de sensibilidad por propietario: Shannon ITS
  
  sensibilidad_propietarios_its <- do.call(
    rbind,
    lapply(
      sort(unique(datos_alfa$Owner_id)),
      function(propietario) {
        
        modelo <- lmerTest::lmer(
          shannon_its ~ log10(lecturas_its) + (1 | Owner_id),
          data = subset(datos_alfa, Owner_id != propietario),
          REML = TRUE
        )
        
        coefs <- coef(summary(modelo))["log10(lecturas_its)", ]
        
        data.frame(
          propietario_excluido = propietario,
          n_muestras = nobs(modelo),
          beta = coefs["Estimate"],
          error_estandar = coefs["Std. Error"],
          p = coefs["Pr(>|t|)"],
          singular = lme4::isSingular(modelo),
          convergencia_ok =
            isTRUE(modelo@optinfo$conv$opt == 0) &&
            is.null(modelo@optinfo$conv$lme4$messages),
          row.names = NULL
        )
      }
    )
  )
  
  print(sensibilidad_propietarios_its)
  
  # Exportación del análisis de sensibilidad por propietario ITS
  
  write.csv(
    sensibilidad_propietarios_its,
    file = "results/sensibilidad_propietarios_shannon_its.csv",
    row.names = FALSE
  )
  
  file.exists(
    "results/sensibilidad_propietarios_shannon_its.csv"
  )
  
  # Rarefacción del microbioma fúngico a 7000 lecturas
  
  set.seed(123)
  
  asv_its_7000 <- vegan::rrarefy(
    t(asv_its_soil_filtrado),
    sample = 7000
  )
  
  summary(rowSums(asv_its_7000))
  
  # Cálculo de Shannon fúngico rarefactado a 7000 lecturas
  
  shannon_its_7000 <- vegan::diversity(
    asv_its_7000,
    index = "shannon"
  )
  
  summary(shannon_its_7000)
  
  # Correlación entre Shannon ITS rarefactado y profundidad original
  
  cor_shannon_its_7000 <- cor.test(
    lecturas_its,
    shannon_its_7000,
    method = "spearman",
    exact = FALSE
  )
  
  print(cor_shannon_its_7000)
  
  # Correlación entre Shannon ITS original y rarefactado
  
  cor_shannon_its_original_rare <- cor.test(
    shannon_its,
    shannon_its_7000,
    method = "spearman",
    exact = FALSE
  )
  
  print(cor_shannon_its_original_rare)
  
  # Rarefacción repetida del microbioma fúngico
  
  set.seed(123)
  
  shannon_its_repeticiones <- replicate(
    100,
    vegan::diversity(
      vegan::rrarefy(
        t(asv_its_soil_filtrado),
        sample = 7000
      ),
      index = "shannon"
    )
  )
  
  sd_shannon_its <- apply(
    shannon_its_repeticiones,
    1,
    sd
  )
  
  summary(sd_shannon_its)
  
  # Shannon fúngico medio de las 100 rarefacciones
  
  shannon_its_7000_media <- rowMeans(
    shannon_its_repeticiones
  )
  
  summary(shannon_its_7000_media)
  
  # Correlación entre Shannon ITS medio rarefactado y profundidad original
  
  cor_shannon_its_7000_media <- cor.test(
    lecturas_its,
    shannon_its_7000_media,
    method = "spearman",
    exact = FALSE
  )
  
  print(cor_shannon_its_7000_media)
  
  # Incorporación de Shannon ITS medio rarefactado
  
  stopifnot(
    identical(
      names(shannon_its_7000_media),
      sub("-16S$", "", datos_alfa$Code)
    )
  )
  
  datos_alfa$shannon_its_7000_media <- as.numeric(
    shannon_its_7000_media
  )
  
  summary(datos_alfa$shannon_its_7000_media)
  
  # Modelo mixto de Shannon ITS rarefactado y profundidad original
  
  modelo_profundidad_shannon_its_rare <- lmerTest::lmer(
    shannon_its_7000_media ~ log10(lecturas_its) +
      (1 | Owner_id),
    data = datos_alfa,
    REML = TRUE
  )
  
  summary(modelo_profundidad_shannon_its_rare)
  
  # Comprobación de la estabilidad numérica del modelo ITS rarefactado
  
  list(
    singular = lme4::isSingular(
      modelo_profundidad_shannon_its_rare
    ),
    convergencia = modelo_profundidad_shannon_its_rare@optinfo$conv
  )
  
  # Diagnóstico de residuos del modelo ITS rarefactado
  
  par(mfrow = c(1, 1))
  
  plot(
    fitted(modelo_profundidad_shannon_its_rare),
    residuals(modelo_profundidad_shannon_its_rare),
    xlab = "Valores ajustados",
    ylab = "Residuos",
    main = "Shannon ITS rarefactado: residuos frente a ajustados",
    pch = 19,
    col = "steelblue"
  )
  
  abline(h = 0, col = "red", lty = 2)
  
  # Normalidad de los residuos del modelo ITS rarefactado
  
  qqnorm(
    residuals(modelo_profundidad_shannon_its_rare),
    main = "Shannon ITS rarefactado: Q-Q plot de residuos",
    pch = 19,
    col = "steelblue"
  )
  
  qqline(
    residuals(modelo_profundidad_shannon_its_rare),
    col = "red",
    lwd = 2
  )
  
  # Normalidad de los efectos aleatorios de los propietarios ITS rarefactado
  
  efectos_propietarios_its_rare <- lme4::ranef(
    modelo_profundidad_shannon_its_rare
  )$Owner_id[, 1]
  
  qqnorm(
    efectos_propietarios_its_rare,
    main = "Shannon ITS rarefactado: Q-Q plot de propietarios",
    pch = 19,
    col = "steelblue"
  )
  
  qqline(
    efectos_propietarios_its_rare,
    col = "red",
    lwd = 2
  )
  
  # Identificación de los efectos aleatorios ITS rarefactado
  
  efectos_propietarios_its_rare_tabla <- lme4::ranef(
    modelo_profundidad_shannon_its_rare
  )$Owner_id
  
  efectos_propietarios_its_rare_tabla[
    order(efectos_propietarios_its_rare_tabla[, 1]),
    ,
    drop = FALSE
  ]
  
  # Modelo de Shannon ITS rarefactado sin ajuste por profundidad
  
  modelo_shannon_its_rare_sin_ajuste <- lmerTest::lmer(
    shannon_its_7000_media ~ 1 + (1 | Owner_id),
    data = datos_alfa,
    REML = TRUE
  )
  
  summary(modelo_shannon_its_rare_sin_ajuste)
  
  # Estabilidad numérica del modelo ITS rarefactado sin ajuste
  
  list(
    singular = lme4::isSingular(
      modelo_shannon_its_rare_sin_ajuste
    ),
    convergencia = modelo_shannon_its_rare_sin_ajuste@optinfo$conv
  )
  
  # Diagnóstico de residuos ITS rarefactado sin ajuste
  
  par(mfrow = c(1, 1))
  
  plot(
    fitted(modelo_shannon_its_rare_sin_ajuste),
    residuals(modelo_shannon_its_rare_sin_ajuste),
    xlab = "Valores ajustados",
    ylab = "Residuos",
    main = "Shannon ITS rarefactado sin ajuste: residuos",
    pch = 19,
    col = "steelblue"
  )
  
  abline(h = 0, col = "red", lty = 2)
  
  # Normalidad de los residuos ITS rarefactado sin ajuste
  
  qqnorm(
    residuals(modelo_shannon_its_rare_sin_ajuste),
    main = "Shannon ITS rarefactado sin ajuste: Q-Q plot de residuos",
    pch = 19,
    col = "steelblue"
  )
  
  qqline(
    residuals(modelo_shannon_its_rare_sin_ajuste),
    col = "red",
    lwd = 2
  )
  
  # Normalidad de los efectos aleatorios ITS rarefactado sin ajuste
  
  efectos_propietarios_its_rare_sin_ajuste <- lme4::ranef(
    modelo_shannon_its_rare_sin_ajuste
  )$Owner_id[, 1]
  
  qqnorm(
    efectos_propietarios_its_rare_sin_ajuste,
    main = "Shannon ITS sin ajuste: Q-Q plot de propietarios",
    pch = 19,
    col = "steelblue"
  )
  
  qqline(
    efectos_propietarios_its_rare_sin_ajuste,
    col = "red",
    lwd = 2
  )
  
  # Modelo mixto de Shannon ITS y pH con estructura anidada
  
  modelo_mixto_ph_its <- lmerTest::lmer(
    shannon_its ~ pH + log10(lecturas_its) +
      (1 | Owner_id/Greenhouse_id),
    data = datos_alfa,
    REML = TRUE
  )
  
  summary(modelo_mixto_ph_its)
  
  # Modelo mixto de Shannon ITS y pH con estructura simplificada
  
  modelo_mixto_ph_its_propietario <- lmerTest::lmer(
    shannon_its ~ pH + log10(lecturas_its) +
      (1 | Owner_id),
    data = datos_alfa,
    REML = TRUE
  )
  
  summary(modelo_mixto_ph_its_propietario)
  
  # Evaluación de la estructura jerárquica de los modelos edáficos ITS
  
  diagnostico_estructura_its <- do.call(
    rbind,
    lapply(variables_edaficas, function(variable) {
      
      datos_modelo <- datos_alfa
      datos_modelo$predictor <- as.numeric(
        scale(datos_modelo[[variable]])
      )
      
      modelo <- lmerTest::lmer(
        shannon_its ~ predictor + log10(lecturas_its) +
          (1 | Owner_id/Greenhouse_id),
        data = datos_modelo,
        REML = TRUE
      )
      
      varianzas <- as.data.frame(lme4::VarCorr(modelo))
      
      data.frame(
        variable = variable,
        varianza_invernadero = varianzas$vcov[
          varianzas$grp == "Greenhouse_id:Owner_id"
        ],
        varianza_propietario = varianzas$vcov[
          varianzas$grp == "Owner_id"
        ],
        singular = lme4::isSingular(modelo),
        convergencia_optimizador = modelo@optinfo$conv$opt
      )
    })
  )
  
  print(diagnostico_estructura_its)
  
  # Modelos edáficos de Shannon ITS original ajustado
  
  resultados_edaficos_shannon_its <- do.call(
    rbind,
    lapply(variables_edaficas, function(variable) {
      
      datos_modelo <- datos_alfa
      
      datos_modelo$predictor <- as.numeric(
        scale(datos_modelo[[variable]])
      )
      
      modelo <- lmerTest::lmer(
        shannon_its ~ predictor + log10(lecturas_its) +
          (1 | Owner_id),
        data = datos_modelo,
        REML = TRUE
      )
      
      coefs <- coef(summary(modelo))["predictor", ]
      
      margen <- qt(0.975, coefs["df"]) *
        coefs["Std. Error"]
      
      data.frame(
        variable = variable,
        n_muestras = nobs(modelo),
        beta = coefs["Estimate"],
        error_estandar = coefs["Std. Error"],
        gl = coefs["df"],
        t = coefs["t value"],
        p = coefs["Pr(>|t|)"],
        IC95_inferior = coefs["Estimate"] - margen,
        IC95_superior = coefs["Estimate"] + margen,
        singular = lme4::isSingular(modelo),
        convergencia_ok =
          isTRUE(modelo@optinfo$conv$opt == 0) &&
          is.null(modelo@optinfo$conv$lme4$messages),
        row.names = NULL
      )
    })
  )
  
  print(resultados_edaficos_shannon_its)
  
  # Corrección por comparaciones múltiples de los modelos edáficos ITS
  
  resultados_edaficos_shannon_its$p_FDR <- p.adjust(
    resultados_edaficos_shannon_its$p,
    method = "BH"
  )
  
  print(
    resultados_edaficos_shannon_its[
      order(resultados_edaficos_shannon_its$p),
      c("variable", "beta", "p", "p_FDR")
    ]
  )
  
  # Exportación de los modelos edáficos de Shannon ITS original
  
  write.csv(
    resultados_edaficos_shannon_its,
    file = "results/modelos_edaficos_shannon_its.csv",
    row.names = FALSE
  )
  
  file.exists(
    "results/modelos_edaficos_shannon_its.csv"
  )
  
  # Almacenamiento de los modelos edáficos de Shannon ITS original
  
  modelos_edaficos_shannon_its <- setNames(
    lapply(variables_edaficas, function(variable) {
      
      datos_modelo <- datos_alfa
      
      datos_modelo$predictor <- as.numeric(
        scale(datos_modelo[[variable]])
      )
      
      lmerTest::lmer(
        shannon_its ~ predictor + log10(lecturas_its) +
          (1 | Owner_id),
        data = datos_modelo,
        REML = TRUE
      )
    }),
    variables_edaficas
  )
  
  length(modelos_edaficos_shannon_its)
  
  # Diagnóstico de residuos de los modelos edáficos ITS original
  
  par(mfrow = c(3, 3), mar = c(4, 4, 3, 1))
  
  for (variable in variables_edaficas) {
    
    modelo <- modelos_edaficos_shannon_its[[variable]]
    
    plot(
      fitted(modelo),
      residuals(modelo),
      main = variable,
      xlab = "Valores ajustados",
      ylab = "Residuos",
      pch = 19,
      col = "steelblue",
      cex = 0.7
    )
    
    abline(h = 0, col = "red", lty = 2)
  }
  
  par(mfrow = c(1, 1))
  
  # Normalidad de los residuos de los modelos edáficos ITS original
  
  par(mfrow = c(3, 3), mar = c(4, 4, 3, 1))
  
  for (variable in variables_edaficas) {
    
    modelo <- modelos_edaficos_shannon_its[[variable]]
    
    qqnorm(
      residuals(modelo),
      main = variable,
      xlab = "Cuantiles teóricos",
      ylab = "Cuantiles observados",
      pch = 19,
      col = "steelblue",
      cex = 0.7
    )
    
    qqline(
      residuals(modelo),
      col = "red",
      lwd = 2
    )
  }
  
  par(mfrow = c(1, 1))
  
  # Normalidad de los efectos aleatorios de propietarios en ITS
  
  par(mfrow = c(3, 3), mar = c(4, 4, 3, 1))
  
  for (variable in variables_edaficas) {
    
    modelo <- modelos_edaficos_shannon_its[[variable]]
    
    efectos <- lme4::ranef(modelo)$Owner_id[, 1]
    
    qqnorm(
      efectos,
      main = variable,
      xlab = "Cuantiles teóricos",
      ylab = "Cuantiles observados",
      pch = 19,
      col = "steelblue",
      cex = 0.8
    )
    
    qqline(
      efectos,
      col = "red",
      lwd = 2
    )
  }
  
  par(mfrow = c(1, 1))
  
  # Identificación de los efectos aleatorios negativos extremos en ITS
  
  efectos_extremos_propietarios_its <- do.call(
    rbind,
    lapply(variables_edaficas, function(variable) {
      
      modelo <- modelos_edaficos_shannon_its[[variable]]
      
      efectos <- lme4::ranef(modelo)$Owner_id
      
      indice <- which.min(efectos[, 1])
      
      data.frame(
        variable = variable,
        propietario = rownames(efectos)[indice],
        efecto_aleatorio = efectos[indice, 1],
        row.names = NULL
      )
    })
  )
  
  print(efectos_extremos_propietarios_its)
  
  # Análisis de sensibilidad de los modelos edáficos ITS sin AM
  
  resultados_edaficos_shannon_its_sin_AM <- do.call(
    rbind,
    lapply(variables_edaficas, function(variable) {
      
      datos_modelo <- datos_alfa
      
      datos_modelo$predictor <- as.numeric(
        scale(datos_modelo[[variable]])
      )
      
      datos_modelo <- subset(
        datos_modelo,
        Owner_id != "AM"
      )
      
      modelo <- lmerTest::lmer(
        shannon_its ~ predictor + log10(lecturas_its) +
          (1 | Owner_id),
        data = datos_modelo,
        REML = TRUE
      )
      
      coefs <- coef(summary(modelo))["predictor", ]
      
      margen <- qt(0.975, coefs["df"]) *
        coefs["Std. Error"]
      
      data.frame(
        variable = variable,
        n_muestras = nobs(modelo),
        beta = coefs["Estimate"],
        error_estandar = coefs["Std. Error"],
        gl = coefs["df"],
        t = coefs["t value"],
        p = coefs["Pr(>|t|)"],
        IC95_inferior = coefs["Estimate"] - margen,
        IC95_superior = coefs["Estimate"] + margen,
        singular = lme4::isSingular(modelo),
        convergencia_ok =
          isTRUE(modelo@optinfo$conv$opt == 0) &&
          is.null(modelo@optinfo$conv$lme4$messages),
        row.names = NULL
      )
    })
  )
  
  print(resultados_edaficos_shannon_its_sin_AM)
  
  # Corrección FDR de los modelos edáficos ITS sin AM
  
  resultados_edaficos_shannon_its_sin_AM$p_FDR <- p.adjust(
    resultados_edaficos_shannon_its_sin_AM$p,
    method = "BH"
  )
  
  print(
    resultados_edaficos_shannon_its_sin_AM[
      order(resultados_edaficos_shannon_its_sin_AM$p),
      c("variable", "beta", "p", "p_FDR")
    ]
  )
  
  # Exportación de los modelos edáficos ITS sin AM
  
  write.csv(
    resultados_edaficos_shannon_its_sin_AM,
    file = "results/modelos_edaficos_shannon_its_sin_AM.csv",
    row.names = FALSE
  )
  
  file.exists(
    "results/modelos_edaficos_shannon_its_sin_AM.csv"
  )
  
  # Análisis de sensibilidad de los modelos edáficos ITS sin MA y sin AB
  
  resultados_edaficos_shannon_its_sin_MA_AB <- do.call(
    rbind,
    lapply(c("MA", "AB"), function(propietario) {
      
      do.call(
        rbind,
        lapply(variables_edaficas, function(variable) {
          
          datos_modelo <- datos_alfa
          
          datos_modelo$predictor <- as.numeric(
            scale(datos_modelo[[variable]])
          )
          
          datos_modelo <- subset(
            datos_modelo,
            Owner_id != propietario
          )
          
          modelo <- lmerTest::lmer(
            shannon_its ~ predictor + log10(lecturas_its) +
              (1 | Owner_id),
            data = datos_modelo,
            REML = TRUE
          )
          
          coefs <- coef(summary(modelo))["predictor", ]
          
          margen <- qt(0.975, coefs["df"]) *
            coefs["Std. Error"]
          
          data.frame(
            propietario_excluido = propietario,
            variable = variable,
            n_muestras = nobs(modelo),
            beta = coefs["Estimate"],
            error_estandar = coefs["Std. Error"],
            gl = coefs["df"],
            t = coefs["t value"],
            p = coefs["Pr(>|t|)"],
            IC95_inferior = coefs["Estimate"] - margen,
            IC95_superior = coefs["Estimate"] + margen,
            singular = lme4::isSingular(modelo),
            convergencia_ok =
              isTRUE(modelo@optinfo$conv$opt == 0) &&
              is.null(modelo@optinfo$conv$lme4$messages),
            row.names = NULL
          )
        })
      )
    })
  )
  
  print(resultados_edaficos_shannon_its_sin_MA_AB)
  
  # Corrección FDR de los modelos edáficos ITS sin MA y sin AB
  
  resultados_edaficos_shannon_its_sin_MA_AB$p_FDR <- ave(
    resultados_edaficos_shannon_its_sin_MA_AB$p,
    resultados_edaficos_shannon_its_sin_MA_AB$propietario_excluido,
    FUN = function(p) p.adjust(p, method = "BH")
  )
  
  print(
    resultados_edaficos_shannon_its_sin_MA_AB[
      order(
        resultados_edaficos_shannon_its_sin_MA_AB$propietario_excluido,
        resultados_edaficos_shannon_its_sin_MA_AB$p
      ),
      c("propietario_excluido", "variable", "beta", "p", "p_FDR")
    ]
  )
  
  # Exportación de los modelos edáficos ITS sin MA y sin AB
  
  write.csv(
    resultados_edaficos_shannon_its_sin_MA_AB,
    file = "results/modelos_edaficos_shannon_its_sin_MA_AB.csv",
    row.names = FALSE
  )
  
  file.exists(
    "results/modelos_edaficos_shannon_its_sin_MA_AB.csv"
  )
  
  # Evaluación de la estructura jerárquica de los modelos ITS rarefactados
  
  diagnostico_estructura_its_rare <- do.call(
    rbind,
    lapply(variables_edaficas, function(variable) {
      
      datos_modelo <- datos_alfa
      
      datos_modelo$predictor <- as.numeric(
        scale(datos_modelo[[variable]])
      )
      
      modelos <- list(
        ajustado = lmerTest::lmer(
          shannon_its_7000_media ~ predictor +
            log10(lecturas_its) +
            (1 | Owner_id/Greenhouse_id),
          data = datos_modelo,
          REML = TRUE
        ),
        sin_ajuste = lmerTest::lmer(
          shannon_its_7000_media ~ predictor +
            (1 | Owner_id/Greenhouse_id),
          data = datos_modelo,
          REML = TRUE
        )
      )
      
      do.call(
        rbind,
        lapply(names(modelos), function(estrategia) {
          
          modelo <- modelos[[estrategia]]
          
          varianzas <- as.data.frame(lme4::VarCorr(modelo))
          
          data.frame(
            variable = variable,
            estrategia = estrategia,
            varianza_invernadero = varianzas$vcov[
              varianzas$grp == "Greenhouse_id:Owner_id"
            ],
            varianza_propietario = varianzas$vcov[
              varianzas$grp == "Owner_id"
            ],
            singular = lme4::isSingular(modelo),
            convergencia_optimizador = modelo@optinfo$conv$opt,
            row.names = NULL
          )
        })
      )
    })
  )
  
  print(diagnostico_estructura_its_rare)
  
  # Identificación de problemas de convergencia en ITS rarefactado
  
  diagnostico_convergencia_its_rare <- do.call(
    rbind,
    lapply(variables_edaficas, function(variable) {
      
      datos_modelo <- datos_alfa
      
      datos_modelo$predictor <- as.numeric(
        scale(datos_modelo[[variable]])
      )
      
      modelos <- list(
        ajustado = lmerTest::lmer(
          shannon_its_7000_media ~ predictor +
            log10(lecturas_its) +
            (1 | Owner_id/Greenhouse_id),
          data = datos_modelo,
          REML = TRUE
        ),
        sin_ajuste = lmerTest::lmer(
          shannon_its_7000_media ~ predictor +
            (1 | Owner_id/Greenhouse_id),
          data = datos_modelo,
          REML = TRUE
        )
      )
      
      do.call(
        rbind,
        lapply(names(modelos), function(estrategia) {
          
          modelo <- modelos[[estrategia]]
          
          mensajes <- modelo@optinfo$conv$lme4$messages
          
          data.frame(
            variable = variable,
            estrategia = estrategia,
            singular = lme4::isSingular(modelo),
            mensaje = if (is.null(mensajes)) {
              "OK"
            } else {
              paste(mensajes, collapse = "; ")
            },
            row.names = NULL
          )
        })
      )
    })
  )
  
  print(
    subset(
      diagnostico_convergencia_its_rare,
      grepl("failed to converge", mensaje)
    )
  )
  
  # Reajuste del modelo EC rarefactado sin ajuste mediante BOBYQA
  
  datos_modelo_ec_its <- datos_alfa
  
  datos_modelo_ec_its$predictor <- as.numeric(
    scale(datos_modelo_ec_its$EC)
  )
  
  modelo_ec_its_rare_bobyqa <- lmerTest::lmer(
    shannon_its_7000_media ~ predictor +
      (1 | Owner_id/Greenhouse_id),
    data = datos_modelo_ec_its,
    REML = TRUE,
    control = lme4::lmerControl(
      optimizer = "bobyqa",
      optCtrl = list(maxfun = 200000)
    )
  )
  
  summary(modelo_ec_its_rare_bobyqa)
  
  # Verificación de la convergencia del modelo EC con BOBYQA
  
  lme4::isSingular(modelo_ec_its_rare_bobyqa)
  
  modelo_ec_its_rare_bobyqa@optinfo$conv
  
  # Comparación de estructuras aleatorias en ITS rarefactado sin ajuste
  
  comparacion_estructura_its_rare <- do.call(
    rbind,
    lapply(variables_edaficas, function(variable) {
      
      datos_modelo <- datos_alfa
      
      datos_modelo$predictor <- as.numeric(
        scale(datos_modelo[[variable]])
      )
      
      modelo_anidado <- lmerTest::lmer(
        shannon_its_7000_media ~ predictor +
          (1 | Owner_id/Greenhouse_id),
        data = datos_modelo,
        REML = TRUE,
        control = lme4::lmerControl(
          optimizer = "bobyqa",
          optCtrl = list(maxfun = 200000)
        )
      )
      
      modelo_simplificado <- lmerTest::lmer(
        shannon_its_7000_media ~ predictor +
          (1 | Owner_id),
        data = datos_modelo,
        REML = TRUE
      )
      
      data.frame(
        variable = variable,
        AIC_anidado = AIC(modelo_anidado),
        AIC_simplificado = AIC(modelo_simplificado),
        delta_AIC = AIC(modelo_simplificado) -
          AIC(modelo_anidado),
        singular_anidado = lme4::isSingular(modelo_anidado),
        singular_simplificado = lme4::isSingular(modelo_simplificado),
        row.names = NULL
      )
    })
  )
  
  print(comparacion_estructura_its_rare)
  
  # Modelos edáficos de Shannon ITS rarefactado ajustado
  
  resultados_edaficos_shannon_its_rare <- do.call(
    rbind,
    lapply(variables_edaficas, function(variable) {
      
      datos_modelo <- datos_alfa
      
      datos_modelo$predictor <- as.numeric(
        scale(datos_modelo[[variable]])
      )
      
      modelo <- lmerTest::lmer(
        shannon_its_7000_media ~ predictor +
          log10(lecturas_its) +
          (1 | Owner_id),
        data = datos_modelo,
        REML = TRUE
      )
      
      coefs <- coef(summary(modelo))["predictor", ]
      
      margen <- qt(0.975, coefs["df"]) *
        coefs["Std. Error"]
      
      data.frame(
        variable = variable,
        n_muestras = nobs(modelo),
        beta = coefs["Estimate"],
        error_estandar = coefs["Std. Error"],
        gl = coefs["df"],
        t = coefs["t value"],
        p = coefs["Pr(>|t|)"],
        IC95_inferior = coefs["Estimate"] - margen,
        IC95_superior = coefs["Estimate"] + margen,
        singular = lme4::isSingular(modelo),
        convergencia_ok =
          isTRUE(modelo@optinfo$conv$opt == 0) &&
          is.null(modelo@optinfo$conv$lme4$messages),
        row.names = NULL
      )
    })
  )
  
  print(resultados_edaficos_shannon_its_rare)
  
  # Corrección FDR de los modelos edáficos ITS rarefactados ajustados
  
  resultados_edaficos_shannon_its_rare$p_FDR <- p.adjust(
    resultados_edaficos_shannon_its_rare$p,
    method = "BH"
  )
  
  print(
    resultados_edaficos_shannon_its_rare[
      order(resultados_edaficos_shannon_its_rare$p),
      c("variable", "beta", "p", "p_FDR")
    ]
  )
  
  # Exportación de los modelos edáficos ITS rarefactados ajustados
  
  write.csv(
    resultados_edaficos_shannon_its_rare,
    file = "results/modelos_edaficos_shannon_its_rare.csv",
    row.names = FALSE
  )
  
  file.exists(
    "results/modelos_edaficos_shannon_its_rare.csv"
  )
  
  # Modelos edáficos de Shannon ITS rarefactado sin ajuste
  
  resultados_edaficos_shannon_its_rare_sin_ajuste <- do.call(
    rbind,
    lapply(variables_edaficas, function(variable) {
      
      datos_modelo <- datos_alfa
      
      datos_modelo$predictor <- as.numeric(
        scale(datos_modelo[[variable]])
      )
      
      modelo <- lmerTest::lmer(
        shannon_its_7000_media ~ predictor +
          (1 | Owner_id),
        data = datos_modelo,
        REML = TRUE
      )
      
      coefs <- coef(summary(modelo))["predictor", ]
      
      margen <- qt(0.975, coefs["df"]) *
        coefs["Std. Error"]
      
      data.frame(
        variable = variable,
        n_muestras = nobs(modelo),
        beta = coefs["Estimate"],
        error_estandar = coefs["Std. Error"],
        gl = coefs["df"],
        t = coefs["t value"],
        p = coefs["Pr(>|t|)"],
        IC95_inferior = coefs["Estimate"] - margen,
        IC95_superior = coefs["Estimate"] + margen,
        singular = lme4::isSingular(modelo),
        convergencia_ok =
          isTRUE(modelo@optinfo$conv$opt == 0) &&
          is.null(modelo@optinfo$conv$lme4$messages),
        row.names = NULL
      )
    })
  )
  
  print(resultados_edaficos_shannon_its_rare_sin_ajuste)
  
  # Corrección FDR de los modelos ITS rarefactados sin ajuste
  
  resultados_edaficos_shannon_its_rare_sin_ajuste$p_FDR <- p.adjust(
    resultados_edaficos_shannon_its_rare_sin_ajuste$p,
    method = "BH"
  )
  
  print(
    resultados_edaficos_shannon_its_rare_sin_ajuste[
      order(resultados_edaficos_shannon_its_rare_sin_ajuste$p),
      c("variable", "beta", "p", "p_FDR")
    ]
  )
  
  # Exportación de los modelos edáficos ITS rarefactados sin ajuste
  
  write.csv(
    resultados_edaficos_shannon_its_rare_sin_ajuste,
    file = "results/modelos_edaficos_shannon_its_rare_sin_ajuste.csv",
    row.names = FALSE
  )
  
  file.exists(
    "results/modelos_edaficos_shannon_its_rare_sin_ajuste.csv"
  )
  
  # Sensibilidad a la estructura jerárquica en ITS rarefactado
  
  sensibilidad_estructura_its_rare <- do.call(
    rbind,
    lapply(variables_edaficas, function(variable) {
      
      datos_modelo <- datos_alfa
      
      datos_modelo$predictor <- as.numeric(
        scale(datos_modelo[[variable]])
      )
      
      modelo_anidado <- lmerTest::lmer(
        shannon_its_7000_media ~ predictor +
          (1 | Owner_id/Greenhouse_id),
        data = datos_modelo,
        REML = TRUE,
        control = lme4::lmerControl(
          optimizer = "bobyqa",
          optCtrl = list(maxfun = 200000)
        )
      )
      
      coefs <- coef(summary(modelo_anidado))["predictor", ]
      
      referencia <- resultados_edaficos_shannon_its_rare_sin_ajuste[
        resultados_edaficos_shannon_its_rare_sin_ajuste$variable == variable,
        ,
        drop = FALSE
      ]
      
      data.frame(
        variable = variable,
        beta_simplificado = referencia$beta,
        beta_anidado = coefs["Estimate"],
        diferencia_beta = coefs["Estimate"] - referencia$beta,
        p_simplificado = referencia$p,
        p_anidado = coefs["Pr(>|t|)"],
        singular = lme4::isSingular(modelo_anidado),
        convergencia_ok =
          isTRUE(modelo_anidado@optinfo$conv$opt == 0) &&
          is.null(modelo_anidado@optinfo$conv$lme4$messages),
        row.names = NULL
      )
    })
  )
  
  print(sensibilidad_estructura_its_rare)
  
  # Corrección FDR y exportación de la sensibilidad jerárquica ITS
  
  sensibilidad_estructura_its_rare$p_FDR_anidado <- p.adjust(
    sensibilidad_estructura_its_rare$p_anidado,
    method = "BH"
  )
  
  write.csv(
    sensibilidad_estructura_its_rare,
    file = "results/sensibilidad_estructura_its_rare.csv",
    row.names = FALSE
  )
  
  c(
    p_FDR_minimo = min(
      sensibilidad_estructura_its_rare$p_FDR_anidado
    ),
    asociaciones_significativas = sum(
      sensibilidad_estructura_its_rare$p_FDR_anidado < 0.05
    ),
    archivo_exportado = file.exists(
      "results/sensibilidad_estructura_its_rare.csv"
    )
  )
  
  # Almacenamiento de los modelos edáficos ITS rarefactados
  
  modelos_edaficos_shannon_its_rare <- setNames(
    lapply(variables_edaficas, function(variable) {
      
      datos_modelo <- datos_alfa
      
      datos_modelo$predictor <- as.numeric(
        scale(datos_modelo[[variable]])
      )
      
      list(
        ajustado = lmerTest::lmer(
          shannon_its_7000_media ~ predictor +
            log10(lecturas_its) +
            (1 | Owner_id),
          data = datos_modelo,
          REML = TRUE
        ),
        sin_ajuste = lmerTest::lmer(
          shannon_its_7000_media ~ predictor +
            (1 | Owner_id),
          data = datos_modelo,
          REML = TRUE
        )
      )
    }),
    variables_edaficas
  )
  
  c(
    variables = length(modelos_edaficos_shannon_its_rare),
    modelos = sum(lengths(modelos_edaficos_shannon_its_rare))
  )
  
  # Diagnóstico de residuos de los modelos ITS rarefactados
  
  par_anterior <- par(mfrow = c(3, 3), mar = c(4, 4, 3, 1))
  
  for (estrategia in c("ajustado", "sin_ajuste")) {
    
    for (variable in variables_edaficas) {
      
      modelo <- modelos_edaficos_shannon_its_rare[[variable]][[estrategia]]
      
      plot(
        fitted(modelo),
        residuals(modelo),
        main = paste(variable, estrategia, sep = "\n"),
        xlab = "Valores ajustados",
        ylab = "Residuos",
        pch = 19,
        col = "steelblue"
      )
      
      abline(h = 0, col = "red", lty = 2)
    }
  }
  
  par(par_anterior)
  
  # Normalidad de los residuos de los modelos ITS rarefactados
  
  par_anterior <- par(mfrow = c(3, 3), mar = c(4, 4, 3, 1))
  
  for (estrategia in c("ajustado", "sin_ajuste")) {
    
    for (variable in variables_edaficas) {
      
      modelo <- modelos_edaficos_shannon_its_rare[[variable]][[estrategia]]
      
      qqnorm(
        residuals(modelo),
        main = paste(variable, estrategia, sep = "\n"),
        xlab = "Cuantiles teóricos",
        ylab = "Cuantiles observados",
        pch = 19,
        col = "steelblue"
      )
      
      qqline(
        residuals(modelo),
        col = "red",
        lwd = 2
      )
    }
  }
  
  par(par_anterior)
  
  # Normalidad de los efectos aleatorios en ITS rarefactado
  
  par_anterior <- par(mfrow = c(3, 3), mar = c(4, 4, 3, 1))
  
  for (estrategia in c("ajustado", "sin_ajuste")) {
    
    for (variable in variables_edaficas) {
      
      modelo <- modelos_edaficos_shannon_its_rare[[variable]][[estrategia]]
      
      efectos <- lme4::ranef(modelo)$Owner_id[, 1]
      
      qqnorm(
        efectos,
        main = paste(variable, estrategia, sep = "\n"),
        xlab = "Cuantiles teóricos",
        ylab = "Efectos aleatorios",
        pch = 19,
        col = "steelblue"
      )
      
      qqline(
        efectos,
        col = "red",
        lwd = 2
      )
    }
  }
  
  par(par_anterior)
  
  # Integración de las tres estrategias edáficas de Shannon ITS
  
  comparacion_edafica_shannon_its <- rbind(
    transform(
      resultados_edaficos_shannon_its,
      modelo = "Original ajustado"
    ),
    transform(
      resultados_edaficos_shannon_its_rare,
      modelo = "Rarefactado ajustado"
    ),
    transform(
      resultados_edaficos_shannon_its_rare_sin_ajuste,
      modelo = "Rarefactado sin ajuste"
    )
  )
  
  table(comparacion_edafica_shannon_its$modelo)
  
  dim(comparacion_edafica_shannon_its)
  
  # Exportación de la comparación edáfica de Shannon ITS
  
  write.csv(
    comparacion_edafica_shannon_its,
    file = "results/comparacion_edafica_shannon_its.csv",
    row.names = FALSE
  )
  
  file.exists(
    "results/comparacion_edafica_shannon_its.csv"
  )
  
  # Forest plot de los modelos edáficos de Shannon ITS
  
  figura_edafica_shannon_its <- ggplot2::ggplot(
    comparacion_edafica_shannon_its,
    ggplot2::aes(
      x = beta,
      y = factor(variable, levels = rev(variables_edaficas)),
      colour = modelo
    )
  ) +
    ggplot2::geom_vline(
      xintercept = 0,
      linetype = "dashed",
      colour = "grey50"
    ) +
    ggplot2::geom_errorbar(
      ggplot2::aes(
        xmin = IC95_inferior,
        xmax = IC95_superior
      ),
      orientation = "y",
      width = 0.15,
      position = ggplot2::position_dodge(width = 0.65),
      linewidth = 0.6
    ) +
    ggplot2::geom_point(
      position = ggplot2::position_dodge(width = 0.65),
      size = 2.3
    ) +
    ggplot2::scale_colour_manual(
      values = c(
        "Original ajustado" = "#0072B2",
        "Rarefactado ajustado" = "#009E73",
        "Rarefactado sin ajuste" = "#D55E00"
      )
    ) +
    ggplot2::labs(
      x = "Coeficiente del predictor estandarizado (β)",
      y = "Propiedad fisicoquímica del suelo",
      colour = NULL
    ) +
    ggplot2::theme_bw(base_size = 12) +
    ggplot2::theme(
      legend.position = "bottom"
    )
  
  print(figura_edafica_shannon_its)
  
  # Exportación del forest plot edáfico de Shannon ITS
  
  ggplot2::ggsave(
    filename = "results/figures/forest_plot_edafico_shannon_its.png",
    plot = figura_edafica_shannon_its,
    width = 24,
    height = 20,
    units = "cm",
    dpi = 600,
    bg = "white"
  )
  
  ggplot2::ggsave(
    filename = "results/figures/forest_plot_edafico_shannon_its.pdf",
    plot = figura_edafica_shannon_its,
    width = 24,
    height = 20,
    units = "cm",
    bg = "white"
  )
  
  file.exists(
    c(
      "results/figures/forest_plot_edafico_shannon_its.png",
      "results/figures/forest_plot_edafico_shannon_its.pdf"
    )
  )
  
  # Exportación del forest plot ITS en PDF con soporte Unicode
  
  ggplot2::ggsave(
    filename = "results/figures/forest_plot_edafico_shannon_its.pdf",
    plot = figura_edafica_shannon_its,
    device = grDevices::cairo_pdf,
    width = 24,
    height = 20,
    units = "cm",
    bg = "white"
  )
  
  file.exists(
    "results/figures/forest_plot_edafico_shannon_its.pdf"
  )
  
  # Actualización de la tabla general de diversidad alfa
  
  stopifnot(
    identical(
      diversidad_alfa$Code,
      names(shannon_its_7000_media)
    )
  )
  
  diversidad_alfa$shannon_its_7000_media <- as.numeric(
    shannon_its_7000_media
  )
  
  datos_alfa <- cbind(
    soil,
    diversidad_alfa[, -1, drop = FALSE]
  )
  
  write.csv(
    datos_alfa,
    file = "results/diversidad_alfa_suelo.csv",
    row.names = FALSE
  )
  
  dim(datos_alfa)
  
  sum(is.na(datos_alfa$shannon_its_7000_media))
  
  file.exists("results/diversidad_alfa_suelo.csv")
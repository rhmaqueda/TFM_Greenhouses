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
      x = expression("Coeficiente del predictor estandarizado (" * beta * ")"),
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
      x = expression("Coeficiente del predictor estandarizado (" * beta * ")"),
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

  # ============================================================
  # DIVERSIDAD ALFA Y MANEJO AGRÍCOLA
  # ============================================================

  # Identificación de las variables de manejo agrícola

  variables_manejo <- c(
    "Solarization_time",
    "Crop_residues",
    "Crop",
    "Sand_mulching",
    "Manure_or_compost",
    "Where_Organic_fertilizers",
    "How_organic_fertilizers",
    "Nanobubbles"
  )

  # Comprobación de su disponibilidad

  sapply(
    variables_manejo,
    function(variable) variable %in% names(datos_alfa)
  )

  # Distribución de las categorías de manejo agrícola

  distribucion_manejo <- setNames(
    lapply(
      variables_manejo,
      function(variable) {
        table(datos_alfa[[variable]], useNA = "always")
      }
    ),
    variables_manejo
  )

  distribucion_manejo

  # Distribución de las categorías de manejo por invernadero

  distribucion_manejo_invernaderos <- setNames(
    lapply(
      variables_manejo,
      function(variable) {

        datos_unicos <- unique(
          datos_alfa[, c("Greenhouse_id", variable)]
        )

        table(datos_unicos[[variable]], useNA = "always")
      }
    ),
    variables_manejo
  )

  distribucion_manejo_invernaderos

  # Distribución de las categorías de manejo por propietario

  distribucion_manejo_propietarios <- setNames(
    lapply(
      variables_manejo,
      function(variable) {

        datos_unicos <- unique(
          datos_alfa[, c("Owner_id", variable)]
        )

        table(datos_unicos[[variable]], useNA = "always")
      }
    ),
    variables_manejo
  )

  distribucion_manejo_propietarios

  # Variabilidad de las prácticas de manejo dentro de cada propietario

  variabilidad_manejo_propietarios <- setNames(
    lapply(
      variables_manejo,
      function(variable) {

        categorias_por_propietario <- tapply(
          datos_alfa[[variable]],
          datos_alfa$Owner_id,
          function(x) length(unique(x))
        )

        categorias_por_propietario[
          categorias_por_propietario > 1
        ]
      }
    ),
    variables_manejo
  )

  variabilidad_manejo_propietarios

  # Tabla de manejo agrícola a escala de invernadero

  manejo_invernaderos <- unique(
    datos_alfa[, c(
      "Owner_id",
      "Greenhouse_id",
      variables_manejo
    )]
  )

  dim(manejo_invernaderos)

  # Relación entre las variables de fertilización orgánica

  with(
    manejo_invernaderos,
    list(
      aplicacion_localizacion = table(
        Manure_or_compost,
        Where_Organic_fertilizers
      ),
      aplicacion_forma = table(
        Manure_or_compost,
        How_organic_fertilizers
      ),
      localizacion_forma = table(
        Where_Organic_fertilizers,
        How_organic_fertilizers
      )
    )
  )

  # Función para calcular el coeficiente V de Cramér

  calcular_v_cramer <- function(x, y) {

    tabla <- table(x, y)

    if (nrow(tabla) < 2 || ncol(tabla) < 2) {
      return(NA_real_)
    }

    chi2 <- suppressWarnings(
      chisq.test(tabla, correct = FALSE)$statistic
    )

    as.numeric(
      sqrt(
        chi2 / (
          sum(tabla) *
            min(nrow(tabla) - 1, ncol(tabla) - 1)
        )
      )
    )
  }

  # Matriz de asociaciones entre variables de manejo

  matriz_v_cramer <- outer(
    variables_manejo,
    variables_manejo,
    Vectorize(function(x, y) {
      calcular_v_cramer(
        manejo_invernaderos[[x]],
        manejo_invernaderos[[y]]
      )
    })
  )

  dimnames(matriz_v_cramer) <- list(
    variables_manejo,
    variables_manejo
  )

  round(matriz_v_cramer, 3)

  # Comprobación de asociaciones perfectas entre prácticas de manejo

  with(
    manejo_invernaderos,
    list(
      solarizacion_enarenado = table(
        Solarization_time,
        Sand_mulching
      ),
      restos_forma_fertilizacion = table(
        Crop_residues,
        How_organic_fertilizers
      ),
      enarenado_forma_fertilizacion = table(
        Sand_mulching,
        How_organic_fertilizers
      )
    )
  )

  # Clasificación de las variables de manejo agrícola

  variables_manejo_inferencial <- setdiff(
    variables_manejo,
    "Nanobubbles"
  )

  variables_manejo_descriptivo <- "Nanobubbles"

  variables_manejo_inferencial

  # Preparación de los datos para los modelos de manejo agrícola

  datos_alfa_manejo <- datos_alfa

  datos_alfa_manejo[variables_manejo] <- lapply(
    datos_alfa_manejo[variables_manejo],
    factor
  )

  # Comprobación de los niveles de los factores

  lapply(
    datos_alfa_manejo[variables_manejo],
    levels
  )

  # Definición de las categorías de referencia

  referencias_manejo <- c(
    Solarization_time = "Previous",
    Crop_residues = "No",
    Crop = "Tomato",
    Sand_mulching = "Yes",
    Manure_or_compost = "No",
    Where_Organic_fertilizers = "No",
    How_organic_fertilizers = "No",
    Nanobubbles = "No"
  )

  # Establecimiento de las categorías de referencia

  for (variable in names(referencias_manejo)) {

    datos_alfa_manejo[[variable]] <- relevel(
      datos_alfa_manejo[[variable]],
      ref = referencias_manejo[[variable]]
    )
  }

  # Comprobación de las categorías de referencia

  sapply(
    datos_alfa_manejo[variables_manejo],
    function(x) levels(x)[1]
  )

  # Función general para ajustar modelos mixtos de manejo agrícola

  ajustar_modelo_manejo <- function(
    datos,
    respuesta,
    variable,
    lecturas = NULL,
    estructura = "(1 | Owner_id/Greenhouse_id)"
  ) {

    terminos <- c(variable)

    if (!is.null(lecturas)) {
      terminos <- c(
        terminos,
        paste0("log10(", lecturas, ")")
      )
    }

    terminos <- c(terminos, estructura)

    formula_modelo <- reformulate(
      termlabels = terminos,
      response = respuesta
    )

    lmerTest::lmer(
      formula_modelo,
      data = datos,
      REML = TRUE
    )
  }

  # Comprobación de la creación de la función

  is.function(ajustar_modelo_manejo)

  # Modelo mixto de Shannon bacteriano y solarización

  modelo_solarizacion_16s <- ajustar_modelo_manejo(
    datos = datos_alfa_manejo,
    respuesta = "shannon_16s",
    variable = "Solarization_time",
    lecturas = "lecturas_16s"
  )

  summary(modelo_solarizacion_16s)

  # Evaluación de la significación global de la solarización

  anova(
    modelo_solarizacion_16s,
    type = 3,
    ddf = "Satterthwaite"
  )

  # Diagnóstico de singularidad y convergencia

  list(
    singular = lme4::isSingular(modelo_solarizacion_16s),
    codigo_optimizador = modelo_solarizacion_16s@optinfo$conv$opt,
    mensajes_convergencia = modelo_solarizacion_16s@optinfo$conv$lme4$messages
  )

  # Diagnóstico de residuos frente a valores ajustados

  plot(
    fitted(modelo_solarizacion_16s),
    residuals(modelo_solarizacion_16s),
    xlab = "Valores ajustados",
    ylab = "Residuos",
    main = "Shannon 16S - Solarización",
    pch = 19,
    col = "steelblue"
  )

  abline(h = 0, col = "red", lty = 2)

  # Diagnóstico de normalidad de los residuos

  qqnorm(
    residuals(modelo_solarizacion_16s),
    main = "Q-Q residuos - Shannon 16S - Solarización",
    pch = 19,
    col = "steelblue"
  )

  qqline(
    residuals(modelo_solarizacion_16s),
    col = "red",
    lty = 2
  )

  # Diagnóstico de normalidad de los efectos aleatorios

  efectos_solarizacion_16s <- lme4::ranef(
    modelo_solarizacion_16s
  )

  par(mfrow = c(1, 2))

  for (grupo in names(efectos_solarizacion_16s)) {

    efectos <- efectos_solarizacion_16s[[grupo]][, 1]

    qqnorm(
      efectos,
      main = paste("Q-Q", grupo),
      pch = 19,
      col = "steelblue"
    )

    qqline(
      efectos,
      col = "red",
      lty = 2
    )
  }

  par(mfrow = c(1, 1))

  # Identificación de los efectos aleatorios de los propietarios

  efectos_propietarios_solarizacion_16s <-
    efectos_solarizacion_16s$Owner_id

  efectos_propietarios_solarizacion_16s[
    order(efectos_propietarios_solarizacion_16s[, 1]),
    ,
    drop = FALSE
  ]

  # Análisis de sensibilidad de la solarización sin MA

  modelo_solarizacion_16s_sin_MA <- ajustar_modelo_manejo(
    datos = droplevels(
      subset(datos_alfa_manejo, Owner_id != "MA")
    ),
    respuesta = "shannon_16s",
    variable = "Solarization_time",
    lecturas = "lecturas_16s"
  )

  summary(modelo_solarizacion_16s_sin_MA)

  anova(
    modelo_solarizacion_16s_sin_MA,
    type = 3,
    ddf = "Satterthwaite"
  )

  summary(modelo_solarizacion_16s_sin_MA)

  # Sensibilidad de la asociación entre solarización y Shannon 16S
  # mediante exclusión individual de propietarios

  sensibilidad_propietarios_solarizacion_16s <- do.call(
    rbind,
    lapply(
      sort(unique(datos_alfa_manejo$Owner_id)),
      function(propietario) {

        datos_sensibilidad <- droplevels(
          subset(
            datos_alfa_manejo,
            Owner_id != propietario
          )
        )

        modelo <- ajustar_modelo_manejo(
          datos = datos_sensibilidad,
          respuesta = "shannon_16s",
          variable = "Solarization_time",
          lecturas = "lecturas_16s"
        )

        coeficientes <- coef(summary(modelo))

        prueba_global <- anova(
          modelo,
          type = 3,
          ddf = "Satterthwaite"
        )

        data.frame(
          propietario_excluido = propietario,
          n = nobs(modelo),
          beta_No_sol = coeficientes[
            "Solarization_timeNo_sol", "Estimate"
          ],
          p_No_sol = coeficientes[
            "Solarization_timeNo_sol", "Pr(>|t|)"
          ],
          beta_Recent = coeficientes[
            "Solarization_timeRecent", "Estimate"
          ],
          p_Recent = coeficientes[
            "Solarization_timeRecent", "Pr(>|t|)"
          ],
          F_global = prueba_global[
            "Solarization_time", "F value"
          ],
          p_global = prueba_global[
            "Solarization_time", "Pr(>F)"
          ],
          singular = lme4::isSingular(modelo),
          convergencia_ok = (
            isTRUE(modelo@optinfo$conv$opt == 0) &&
              is.null(modelo@optinfo$conv$lme4$messages)
          )
        )
      }
    )
  )

  sensibilidad_propietarios_solarizacion_16s

  # Reajuste del modelo de solarización sin ArM
  # mediante el optimizador BOBYQA

  modelo_solarizacion_16s_sin_ArM_bobyqa <- lmerTest::lmer(
    shannon_16s ~ Solarization_time +
      log10(lecturas_16s) +
      (1 | Owner_id/Greenhouse_id),
    data = droplevels(
      subset(datos_alfa_manejo, Owner_id != "ArM")
    ),
    REML = TRUE,
    control = lme4::lmerControl(
      optimizer = "bobyqa",
      optCtrl = list(maxfun = 200000)
    )
  )

  summary(modelo_solarizacion_16s_sin_ArM_bobyqa)

  # Modelo simplificado de solarización sin ArM

  modelo_solarizacion_16s_sin_ArM_simple <- ajustar_modelo_manejo(
    datos = droplevels(
      subset(datos_alfa_manejo, Owner_id != "ArM")
    ),
    respuesta = "shannon_16s",
    variable = "Solarization_time",
    lecturas = "lecturas_16s",
    estructura = "(1 | Greenhouse_id)"
  )

  summary(modelo_solarizacion_16s_sin_ArM_simple)

  # Validación del modelo simplificado sin ArM

  list(
    singular = lme4::isSingular(
      modelo_solarizacion_16s_sin_ArM_simple
    ),
    codigo_optimizador =
      modelo_solarizacion_16s_sin_ArM_simple@optinfo$conv$opt,
    mensajes_convergencia =
      modelo_solarizacion_16s_sin_ArM_simple@optinfo$conv$lme4$messages,
    prueba_global = anova(
      modelo_solarizacion_16s_sin_ArM_simple,
      type = 3,
      ddf = "Satterthwaite"
    )
  )

  # Consolidación del análisis de sensibilidad por propietarios

  sensibilidad_propietarios_solarizacion_16s_final <-
    sensibilidad_propietarios_solarizacion_16s

  sensibilidad_propietarios_solarizacion_16s_final$estructura <-
    "(1 | Owner_id/Greenhouse_id)"

  i_ArM <- which(
    sensibilidad_propietarios_solarizacion_16s_final$
      propietario_excluido == "ArM"
  )

  coef_ArM <- coef(
    summary(modelo_solarizacion_16s_sin_ArM_simple)
  )

  anova_ArM <- anova(
    modelo_solarizacion_16s_sin_ArM_simple,
    type = 3,
    ddf = "Satterthwaite"
  )

  sensibilidad_propietarios_solarizacion_16s_final[
    i_ArM,
    c(
      "beta_No_sol", "p_No_sol",
      "beta_Recent", "p_Recent",
      "F_global", "p_global",
      "singular", "convergencia_ok",
      "estructura"
    )
  ] <- list(
    coef_ArM["Solarization_timeNo_sol", "Estimate"],
    coef_ArM["Solarization_timeNo_sol", "Pr(>|t|)"],
    coef_ArM["Solarization_timeRecent", "Estimate"],
    coef_ArM["Solarization_timeRecent", "Pr(>|t|)"],
    anova_ArM["Solarization_time", "F value"],
    anova_ArM["Solarization_time", "Pr(>F)"],
    FALSE,
    TRUE,
    "(1 | Greenhouse_id)"
  )

  sensibilidad_propietarios_solarizacion_16s_final

  # Exportación del análisis de sensibilidad de solarización 16S

  write.csv(
    sensibilidad_propietarios_solarizacion_16s,
    "results/sensibilidad_propietarios_solarizacion_16s_original.csv",
    row.names = FALSE
  )

  write.csv(
    sensibilidad_propietarios_solarizacion_16s_final,
    "results/sensibilidad_propietarios_solarizacion_16s_final.csv",
    row.names = FALSE
  )

  file.exists(
    c(
      "results/sensibilidad_propietarios_solarizacion_16s_original.csv",
      "results/sensibilidad_propietarios_solarizacion_16s_final.csv"
    )
  )

  # Medias marginales estimadas de Shannon 16S según solarización

  medias_solarizacion_16s <- emmeans::emmeans(
    modelo_solarizacion_16s,
    specs = ~ Solarization_time,
    lmer.df = "satterthwaite"
  )

  summary(medias_solarizacion_16s)

  # Comparaciones por pares de solarización para Shannon 16S

  contrastes_solarizacion_16s <- pairs(
    medias_solarizacion_16s,
    adjust = "tukey"
  )

  summary(
    contrastes_solarizacion_16s,
    infer = c(TRUE, TRUE)
  )

  # Exportación de medias marginales y contrastes de solarización 16S

  write.csv(
    as.data.frame(summary(medias_solarizacion_16s)),
    "results/medias_marginales_solarizacion_16s.csv",
    row.names = FALSE
  )

  write.csv(
    as.data.frame(
      summary(
        contrastes_solarizacion_16s,
        infer = c(TRUE, TRUE)
      )
    ),
    "results/contrastes_tukey_solarizacion_16s.csv",
    row.names = FALSE
  )

  file.exists(
    c(
      "results/medias_marginales_solarizacion_16s.csv",
      "results/contrastes_tukey_solarizacion_16s.csv"
    )
  )

  # Modelo de solarización con Shannon 16S rarefactado
  # y ajuste por profundidad de secuenciación original

  modelo_solarizacion_16s_rare <- ajustar_modelo_manejo(
    datos = datos_alfa_manejo,
    respuesta = "shannon_16s_5000_media",
    variable = "Solarization_time",
    lecturas = "lecturas_16s"
  )

  summary(modelo_solarizacion_16s_rare)

  # Significación global de la solarización
  # con Shannon 16S rarefactado y ajustado por profundidad

  anova(
    modelo_solarizacion_16s_rare,
    type = 3,
    ddf = "Satterthwaite"
  )

  # Diagnóstico del modelo de solarización 16S rarefactado

  list(
    singular = lme4::isSingular(
      modelo_solarizacion_16s_rare
    ),
    codigo_optimizador =
      modelo_solarizacion_16s_rare@optinfo$conv$opt,
    mensajes_convergencia =
      modelo_solarizacion_16s_rare@optinfo$conv$lme4$messages
  )
  # Modelo de solarización con Shannon 16S rarefactado
  # sin ajuste por profundidad de secuenciación

  modelo_solarizacion_16s_rare_sin_ajuste <- ajustar_modelo_manejo(
    datos = datos_alfa_manejo,
    respuesta = "shannon_16s_5000_media",
    variable = "Solarization_time",
    lecturas = NULL
  )

  summary(modelo_solarizacion_16s_rare_sin_ajuste)

  # Significación global de la solarización
  # con Shannon 16S rarefactado sin ajuste por profundidad

  anova(
    modelo_solarizacion_16s_rare_sin_ajuste,
    type = 3,
    ddf = "Satterthwaite"
  )

  # Diagnóstico del modelo de solarización 16S
  # rarefactado sin ajuste por profundidad

  list(
    singular = lme4::isSingular(
      modelo_solarizacion_16s_rare_sin_ajuste
    ),
    codigo_optimizador =
      modelo_solarizacion_16s_rare_sin_ajuste@optinfo$conv$opt,
    mensajes_convergencia =
      modelo_solarizacion_16s_rare_sin_ajuste@optinfo$conv$lme4$messages
  )

  # Medias marginales y contrastes de Tukey
  # Solarización 16S rarefactado ajustado

  medias_solarizacion_16s_rare <- emmeans::emmeans(
    modelo_solarizacion_16s_rare,
    specs = ~ Solarization_time,
    lmer.df = "satterthwaite"
  )

  contrastes_solarizacion_16s_rare <- pairs(
    medias_solarizacion_16s_rare,
    adjust = "tukey"
  )

  summary(
    contrastes_solarizacion_16s_rare,
    infer = c(TRUE, TRUE)
  )

  # Medias marginales y contrastes de Tukey
  # Solarización 16S rarefactado sin ajuste por profundidad

  medias_solarizacion_16s_rare_sin_ajuste <- emmeans::emmeans(
    modelo_solarizacion_16s_rare_sin_ajuste,
    specs = ~ Solarization_time,
    lmer.df = "satterthwaite"
  )

  contrastes_solarizacion_16s_rare_sin_ajuste <- pairs(
    medias_solarizacion_16s_rare_sin_ajuste,
    adjust = "tukey"
  )

  summary(
    contrastes_solarizacion_16s_rare_sin_ajuste,
    infer = c(TRUE, TRUE)
  )

  # Comparación de contrastes de Tukey entre estrategias

  comparacion_contrastes_solarizacion_16s <- do.call(
    rbind,
    lapply(
      list(
        Original_ajustado = contrastes_solarizacion_16s,
        Rarefactado_ajustado = contrastes_solarizacion_16s_rare,
        Rarefactado_sin_ajuste =
          contrastes_solarizacion_16s_rare_sin_ajuste
      ),
      function(x) {
        as.data.frame(summary(x, infer = c(TRUE, TRUE)))
      }
    )
  )

  comparacion_contrastes_solarizacion_16s$estrategia <- rep(
    c(
      "Original_ajustado",
      "Rarefactado_ajustado",
      "Rarefactado_sin_ajuste"
    ),
    each = 3
  )

  rownames(comparacion_contrastes_solarizacion_16s) <- NULL

  write.csv(
    comparacion_contrastes_solarizacion_16s,
    "results/comparacion_contrastes_solarizacion_16s.csv",
    row.names = FALSE
  )

  comparacion_contrastes_solarizacion_16s

  # Comparación de la significación global de la solarización 16S

  modelos_solarizacion_16s <- list(
    Original_ajustado = modelo_solarizacion_16s,
    Rarefactado_ajustado = modelo_solarizacion_16s_rare,
    Rarefactado_sin_ajuste =
      modelo_solarizacion_16s_rare_sin_ajuste
  )

  comparacion_global_solarizacion_16s <- do.call(
    rbind,
    lapply(names(modelos_solarizacion_16s), function(estrategia) {

      modelo <- modelos_solarizacion_16s[[estrategia]]

      tabla <- anova(
        modelo,
        type = 3,
        ddf = "Satterthwaite"
      )

      data.frame(
        estrategia = estrategia,
        n = nobs(modelo),
        gl_numerador = tabla["Solarization_time", "NumDF"],
        gl_denominador = tabla["Solarization_time", "DenDF"],
        F_global = tabla["Solarization_time", "F value"],
        p_global = tabla["Solarization_time", "Pr(>F)"],
        singular = lme4::isSingular(modelo),
        convergencia_ok =
          isTRUE(modelo@optinfo$conv$opt == 0) &&
          is.null(modelo@optinfo$conv$lme4$messages)
      )
    })
  )

  comparacion_global_solarizacion_16s

  # Exportación de la comparación global de solarización 16S

  write.csv(
    comparacion_global_solarizacion_16s,
    "results/comparacion_global_solarizacion_16s.csv",
    row.names = FALSE
  )

  file.exists(
    "results/comparacion_global_solarizacion_16s.csv"
  )

  # Configuración de las estrategias de análisis de manejo

  estrategias_manejo <- data.frame(
    marcador = rep(c("16S", "ITS"), each = 3),
    estrategia = rep(
      c(
        "Original_ajustado",
        "Rarefactado_ajustado",
        "Rarefactado_sin_ajuste"
      ),
      times = 2
    ),
    respuesta = c(
      "shannon_16s",
      "shannon_16s_5000_media",
      "shannon_16s_5000_media",
      "shannon_its",
      "shannon_its_7000_media",
      "shannon_its_7000_media"
    ),
    lecturas = c(
      "lecturas_16s",
      "lecturas_16s",
      NA_character_,
      "lecturas_its",
      "lecturas_its",
      NA_character_
    ),
    stringsAsFactors = FALSE
  )

  estrategias_manejo

  # Generación del plan de modelos de manejo agrícola

  plan_modelos_manejo <- merge(
    estrategias_manejo,
    data.frame(
      variable = variables_manejo_inferencial,
      stringsAsFactors = FALSE
    ),
    by = NULL
  )

  plan_modelos_manejo$id_modelo <- with(
    plan_modelos_manejo,
    paste(marcador, estrategia, variable, sep = "_")
  )

  dim(plan_modelos_manejo)

  with(
    plan_modelos_manejo,
    table(marcador, estrategia)
  )

  anyDuplicated(plan_modelos_manejo$id_modelo)

  # Función de diagnóstico de modelos mixtos

  diagnosticar_modelo_manejo <- function(modelo) {

    data.frame(
      n = nobs(modelo),
      singular = lme4::isSingular(modelo),
      codigo_optimizador = modelo@optinfo$conv$opt,
      convergencia_ok =
        isTRUE(modelo@optinfo$conv$opt == 0) &&
        is.null(modelo@optinfo$conv$lme4$messages)
    )
  }

  # Comprobación con el modelo principal de solarización

  diagnosticar_modelo_manejo(modelo_solarizacion_16s)

  # Función de ajuste automatizado de modelos de manejo

  ajustar_modelo_desde_plan <- function(
    datos,
    configuracion,
    estructura = "(1 | Owner_id/Greenhouse_id)") {

    lecturas <- if (is.na(configuracion$lecturas)) {
      NULL
    } else {
      configuracion$lecturas
    }

    ajustar_modelo_manejo(
      datos = datos,
      respuesta = configuracion$respuesta,
      variable = configuracion$variable,
      lecturas = lecturas,
      estructura = estructura
    )
  }

  # Comprobación con el modelo principal de solarización 16S

  modelo_prueba_manejo <- ajustar_modelo_desde_plan(
    datos = datos_alfa_manejo,
    configuracion = subset(
      plan_modelos_manejo,
      id_modelo == "16S_Original_ajustado_Solarization_time"
    )
  )

  lme4::fixef(modelo_prueba_manejo)

  # Validación del ajuste automatizado sin profundidad

  modelo_prueba_manejo_sin_ajuste <- ajustar_modelo_desde_plan(
    datos = datos_alfa_manejo,
    configuracion = subset(
      plan_modelos_manejo,
      id_modelo == "16S_Rarefactado_sin_ajuste_Solarization_time"
    )
  )

  lme4::fixef(modelo_prueba_manejo_sin_ajuste)

  # Función de extracción de resultados globales de manejo

  extraer_resultados_globales_manejo <- function(modelo, variable) {

    tabla <- anova(
      modelo,
      type = 3,
      ddf = "Satterthwaite"
    )

    data.frame(
      variable = variable,
      gl_numerador = tabla[variable, "NumDF"],
      gl_denominador = tabla[variable, "DenDF"],
      F_global = tabla[variable, "F value"],
      p_global = tabla[variable, "Pr(>F)"]
    )
  }

  # Validación con el modelo principal de solarización 16S

  extraer_resultados_globales_manejo(
    modelo = modelo_prueba_manejo,
    variable = "Solarization_time"
  )

  # Función de extracción de coeficientes de manejo

  extraer_coeficientes_manejo <- function(modelo) {

    coeficientes <- coef(summary(modelo))

    margen <- qt(
      0.975,
      df = coeficientes[, "df"]
    ) * coeficientes[, "Std. Error"]

    data.frame(
      termino = rownames(coeficientes),
      beta = coeficientes[, "Estimate"],
      SE = coeficientes[, "Std. Error"],
      gl = coeficientes[, "df"],
      t = coeficientes[, "t value"],
      p = coeficientes[, "Pr(>|t|)"],
      IC95_inferior = coeficientes[, "Estimate"] - margen,
      IC95_superior = coeficientes[, "Estimate"] + margen,
      row.names = NULL
    )
  }

  # Validación con el modelo principal de solarización 16S

  extraer_coeficientes_manejo(modelo_prueba_manejo)

  # Función de extracción de medias marginales y contrastes

  extraer_comparaciones_manejo <- function(modelo, variable) {

    medias <- emmeans::emmeans(
      modelo,
      specs = reformulate(variable),
      lmer.df = "satterthwaite"
    )

    contrastes <- pairs(
      medias,
      adjust = "tukey"
    )

    list(
      medias = as.data.frame(summary(medias)),
      contrastes = as.data.frame(
        summary(
          contrastes,
          infer = c(TRUE, TRUE)
        )
      )
    )
  }

  # Validación con el modelo principal de solarización 16S

  comparaciones_prueba_manejo <- extraer_comparaciones_manejo(
    modelo = modelo_prueba_manejo,
    variable = "Solarization_time"
  )

  comparaciones_prueba_manejo

  # Función de ajuste seguro de modelos de manejo

  ajustar_modelo_manejo_seguro <- function(
    datos,
    configuracion,
    estructura = "(1 | Owner_id/Greenhouse_id)") {

    advertencias <- character(0)
    mensajes <- character(0)
    error <- NA_character_

    modelo <- tryCatch(
      withCallingHandlers(
        ajustar_modelo_desde_plan(
          datos = datos,
          configuracion = configuracion,
          estructura = estructura
        ),
        warning = function(w) {
          advertencias <<- c(advertencias, conditionMessage(w))
          invokeRestart("muffleWarning")
        },
        message = function(m) {
          mensajes <<- c(mensajes, conditionMessage(m))
          invokeRestart("muffleMessage")
        }
      ),
      error = function(e) {
        error <<- conditionMessage(e)
        NULL
      }
    )

    list(
      modelo = modelo,
      advertencias = advertencias,
      mensajes = mensajes,
      error = error
    )
  }

  # Validación con el modelo principal de solarización 16S

  ajuste_seguro_prueba <- ajustar_modelo_manejo_seguro(
    datos = datos_alfa_manejo,
    configuracion = subset(
      plan_modelos_manejo,
      id_modelo == "16S_Original_ajustado_Solarization_time"
    )
  )

  class(ajuste_seguro_prueba$modelo)
  ajuste_seguro_prueba$advertencias
  ajuste_seguro_prueba$mensajes
  ajuste_seguro_prueba$error

  # Ajuste inicial automatizado de los modelos de manejo

  ajustes_manejo_iniciales <- setNames(
    lapply(
      seq_len(nrow(plan_modelos_manejo)),
      function(i) {
        ajustar_modelo_manejo_seguro(
          datos = datos_alfa_manejo,
          configuracion = plan_modelos_manejo[i, , drop = FALSE]
        )
      }
    ),
    plan_modelos_manejo$id_modelo
  )

  # Comprobación del número de ajustes realizados

  length(ajustes_manejo_iniciales)

  # Comprobación del número de modelos ajustados sin error

  sum(vapply(
    ajustes_manejo_iniciales,
    function(x) !is.null(x$modelo),
    logical(1)
  ))

  # Tabla conjunta de diagnósticos iniciales

  diagnosticos_manejo_iniciales <- do.call(
    rbind,
    lapply(
      seq_len(nrow(plan_modelos_manejo)),
      function(i) {

        configuracion <- plan_modelos_manejo[i, , drop = FALSE]

        ajuste <- ajustes_manejo_iniciales[[
          configuracion$id_modelo
        ]]

        cbind(
          configuracion,
          diagnosticar_modelo_manejo(ajuste$modelo),
          advertencias = paste(
            ajuste$advertencias,
            collapse = " | "
          ),
          mensajes = paste(
            ajuste$mensajes,
            collapse = " | "
          ),
          error = ajuste$error
        )
      }
    )
  )

  rownames(diagnosticos_manejo_iniciales) <- NULL

  # Resumen de singularidad y convergencia

  with(
    diagnosticos_manejo_iniciales,
    table(marcador, estrategia, singular, convergencia_ok)
  )

  # Identificación de modelos con incidencias

  subset(
    diagnosticos_manejo_iniciales,
    singular | !convergencia_ok,
    select = c(
      marcador,
      estrategia,
      variable,
      singular,
      codigo_optimizador,
      advertencias,
      mensajes
    )
  )

  # Componentes de varianza de los modelos iniciales de manejo

  varianzas_manejo_iniciales <- do.call(
    rbind,
    lapply(
      names(ajustes_manejo_iniciales),
      function(id) {

        modelo <- ajustes_manejo_iniciales[[id]]$modelo

        componentes <- as.data.frame(lme4::VarCorr(modelo))

        data.frame(
          id_modelo = id,
          componente = componentes$grp,
          varianza = componentes$vcov,
          desviacion_estandar = componentes$sdcor
        )
      }
    )
  )

  rownames(varianzas_manejo_iniciales) <- NULL

  # Componentes de varianza de los modelos singulares

  subset(
    varianzas_manejo_iniciales,
    id_modelo %in%
      diagnosticos_manejo_iniciales$id_modelo[
        diagnosticos_manejo_iniciales$singular
      ]
  )

  # Componentes de varianza de ITS rarefactado sin ajuste

  varianzas_its_manejo_sin_ajuste <- subset(
    varianzas_manejo_iniciales,
    grepl("^ITS_Rarefactado_sin_ajuste_", id_modelo)
  )

  # Porcentaje de varianza de cada componente

  varianzas_its_manejo_sin_ajuste$porcentaje <-
    with(
      varianzas_its_manejo_sin_ajuste,
      100 * varianza / ave(
        varianza,
        id_modelo,
        FUN = sum
      )
    )

  varianzas_its_manejo_sin_ajuste

  # Plan de modelos ITS con estructura simplificada

  plan_manejo_its <- subset(
    plan_modelos_manejo,
    marcador == "ITS"
  )

  # Ajuste de modelos ITS con intercepto aleatorio por propietario

  ajustes_manejo_its_simples <- setNames(
    lapply(
      seq_len(nrow(plan_manejo_its)),
      function(i) {
        ajustar_modelo_manejo_seguro(
          datos = datos_alfa_manejo,
          configuracion = plan_manejo_its[i, , drop = FALSE],
          estructura = "(1 | Owner_id)"
        )
      }
    ),
    plan_manejo_its$id_modelo
  )

  # Comprobación de los ajustes realizados sin error

  sum(vapply(
    ajustes_manejo_its_simples,
    function(x) !is.null(x$modelo),
    logical(1)
  ))

  # Diagnósticos de los modelos ITS simplificados

  diagnosticos_manejo_its_simples <- do.call(
    rbind,
    lapply(
      seq_len(nrow(plan_manejo_its)),
      function(i) {

        configuracion <- plan_manejo_its[i, , drop = FALSE]

        ajuste <- ajustes_manejo_its_simples[[
          configuracion$id_modelo
        ]]

        cbind(
          configuracion,
          diagnosticar_modelo_manejo(ajuste$modelo),
          advertencias = paste(
            ajuste$advertencias,
            collapse = " | "
          ),
          mensajes = paste(
            ajuste$mensajes,
            collapse = " | "
          ),
          error = ajuste$error
        )
      }
    )
  )

  rownames(diagnosticos_manejo_its_simples) <- NULL

  # Resumen de singularidad y convergencia

  with(
    diagnosticos_manejo_its_simples,
    table(estrategia, singular, convergencia_ok)
  )

  # Comparación de estructuras de efectos aleatorios en ITS

  comparacion_estructura_manejo_its <- do.call(
    rbind,
    lapply(
      seq_len(nrow(plan_manejo_its)),
      function(i) {

        configuracion <- plan_manejo_its[i, , drop = FALSE]
        id <- configuracion$id_modelo

        modelo_completo <- ajustes_manejo_iniciales[[id]]$modelo
        modelo_simple <- ajustes_manejo_its_simples[[id]]$modelo

        data.frame(
          estrategia = configuracion$estrategia,
          variable = configuracion$variable,
          n_completo = nobs(modelo_completo),
          n_simple = nobs(modelo_simple),
          AIC_completo = AIC(modelo_completo),
          AIC_simple = AIC(modelo_simple),
          delta_AIC = AIC(modelo_simple) - AIC(modelo_completo)
        )
      }
    )
  )

  rownames(comparacion_estructura_manejo_its) <- NULL

  comparacion_estructura_manejo_its

  # Sensibilidad de los resultados globales ITS
  # a la estructura de efectos aleatorios

  sensibilidad_estructura_manejo_its <- do.call(
    rbind,
    lapply(
      seq_len(nrow(plan_manejo_its)),
      function(i) {

        configuracion <- plan_manejo_its[i, , drop = FALSE]
        id <- configuracion$id_modelo

        completo <- extraer_resultados_globales_manejo(
          ajustes_manejo_iniciales[[id]]$modelo,
          configuracion$variable
        )

        simple <- extraer_resultados_globales_manejo(
          ajustes_manejo_its_simples[[id]]$modelo,
          configuracion$variable
        )

        data.frame(
          estrategia = configuracion$estrategia,
          variable = configuracion$variable,
          F_completo = completo$F_global,
          F_simple = simple$F_global,
          p_completo = completo$p_global,
          p_simple = simple$p_global,
          diferencia_p = simple$p_global - completo$p_global,
          cambio_significacion =
            (completo$p_global < 0.05) !=
            (simple$p_global < 0.05)
        )
      }
    )
  )

  rownames(sensibilidad_estructura_manejo_its) <- NULL

  sensibilidad_estructura_manejo_its

  # Simplificación del modelo singular de cultivo en 16S

  ajuste_manejo_16s_crop_simple <- ajustar_modelo_manejo_seguro(
    datos = datos_alfa_manejo,
    configuracion = subset(
      plan_modelos_manejo,
      id_modelo == "16S_Rarefactado_sin_ajuste_Crop"
    ),
    estructura = "(1 | Owner_id)"
  )

  diagnosticar_modelo_manejo(
    ajuste_manejo_16s_crop_simple$modelo
  )

  # Plan de modelos de cultivo en 16S

  plan_manejo_16s_crop <- subset(
    plan_modelos_manejo,
    marcador == "16S" & variable == "Crop"
  )

  # Ajuste de los modelos con estructura simplificada

  ajustes_manejo_16s_crop_simples <- setNames(
    lapply(
      seq_len(nrow(plan_manejo_16s_crop)),
      function(i) {

        configuracion <- plan_manejo_16s_crop[i, , drop = FALSE]

        if (configuracion$estrategia == "Rarefactado_sin_ajuste") {
          return(ajuste_manejo_16s_crop_simple)
        }

        ajustar_modelo_manejo_seguro(
          datos = datos_alfa_manejo,
          configuracion = configuracion,
          estructura = "(1 | Owner_id)"
        )
      }
    ),
    plan_manejo_16s_crop$id_modelo
  )

  # Diagnóstico de los tres modelos simplificados

  do.call(
    rbind,
    lapply(
      ajustes_manejo_16s_crop_simples,
      function(x) diagnosticar_modelo_manejo(x$modelo)
    )
  )

  # Comparación de estructuras de efectos aleatorios
  # para el cultivo en 16S

  comparacion_estructura_manejo_16s_crop <- do.call(
    rbind,
    lapply(
      seq_len(nrow(plan_manejo_16s_crop)),
      function(i) {

        configuracion <- plan_manejo_16s_crop[i, , drop = FALSE]
        id <- configuracion$id_modelo

        modelo_completo <- ajustes_manejo_iniciales[[id]]$modelo
        modelo_simple <- ajustes_manejo_16s_crop_simples[[id]]$modelo

        data.frame(
          estrategia = configuracion$estrategia,
          n_completo = nobs(modelo_completo),
          n_simple = nobs(modelo_simple),
          AIC_completo = AIC(modelo_completo),
          AIC_simple = AIC(modelo_simple),
          delta_AIC = AIC(modelo_simple) - AIC(modelo_completo)
        )
      }
    )
  )

  rownames(comparacion_estructura_manejo_16s_crop) <- NULL

  comparacion_estructura_manejo_16s_crop

  # Sensibilidad del efecto global del cultivo en 16S
  # a la estructura de efectos aleatorios

  sensibilidad_estructura_manejo_16s_crop <- do.call(
    rbind,
    lapply(
      seq_len(nrow(plan_manejo_16s_crop)),
      function(i) {

        configuracion <- plan_manejo_16s_crop[i, , drop = FALSE]
        id <- configuracion$id_modelo

        completo <- extraer_resultados_globales_manejo(
          ajustes_manejo_iniciales[[id]]$modelo,
          "Crop"
        )

        simple <- extraer_resultados_globales_manejo(
          ajustes_manejo_16s_crop_simples[[id]]$modelo,
          "Crop"
        )

        data.frame(
          estrategia = configuracion$estrategia,
          F_completo = completo$F_global,
          F_simple = simple$F_global,
          p_completo = completo$p_global,
          p_simple = simple$p_global,
          diferencia_p = simple$p_global - completo$p_global,
          cambio_significacion =
            (completo$p_global < 0.05) !=
            (simple$p_global < 0.05)
        )
      }
    )
  )

  rownames(sensibilidad_estructura_manejo_16s_crop) <- NULL

  sensibilidad_estructura_manejo_16s_crop

  # Plan definitivo de estructuras de efectos aleatorios

  plan_modelos_manejo$estructura <- ifelse(
    plan_modelos_manejo$marcador == "ITS" |
      plan_modelos_manejo$variable == "Crop",
    "(1 | Owner_id)",
    "(1 | Owner_id/Greenhouse_id)"
  )

  # Comprobación de las estructuras seleccionadas

  with(
    plan_modelos_manejo,
    table(marcador, estructura)
  )

  # Lista definitiva de ajustes de manejo

  ajustes_manejo_finales <- ajustes_manejo_iniciales

  # Sustitución de los 21 modelos ITS

  ajustes_manejo_finales[
    names(ajustes_manejo_its_simples)
  ] <- ajustes_manejo_its_simples

  # Sustitución de los tres modelos de cultivo en 16S

  ajustes_manejo_finales[
    names(ajustes_manejo_16s_crop_simples)
  ] <- ajustes_manejo_16s_crop_simples

  # Extracción de los modelos definitivos

  modelos_manejo_finales <- lapply(
    ajustes_manejo_finales,
    function(x) x$modelo
  )

  # Comprobación de la integridad de la lista

  length(modelos_manejo_finales)

  identical(
    names(modelos_manejo_finales),
    plan_modelos_manejo$id_modelo
  )

  sum(vapply(
    modelos_manejo_finales,
    function(x) !is.null(x),
    logical(1)
  ))

  # Tabla de diagnósticos de los modelos definitivos

  diagnosticos_manejo_finales <- do.call(
    rbind,
    lapply(
      seq_len(nrow(plan_modelos_manejo)),
      function(i) {

        configuracion <- plan_modelos_manejo[i, , drop = FALSE]

        ajuste <- ajustes_manejo_finales[[
          configuracion$id_modelo
        ]]

        cbind(
          configuracion,
          diagnosticar_modelo_manejo(ajuste$modelo),
          advertencias = paste(
            ajuste$advertencias,
            collapse = " | "
          ),
          mensajes = paste(
            ajuste$mensajes,
            collapse = " | "
          ),
          error = ajuste$error
        )
      }
    )
  )

  rownames(diagnosticos_manejo_finales) <- NULL

  # Resumen de los diagnósticos definitivos

  with(
    diagnosticos_manejo_finales,
    table(marcador, estrategia, singular, convergencia_ok)
  )

  # Resultados globales de los modelos definitivos de manejo

  resultados_globales_manejo <- do.call(
    rbind,
    lapply(
      seq_len(nrow(plan_modelos_manejo)),
      function(i) {

        configuracion <- plan_modelos_manejo[i, , drop = FALSE]

        modelo <- modelos_manejo_finales[[
          configuracion$id_modelo
        ]]

        resultados <- extraer_resultados_globales_manejo(
          modelo = modelo,
          variable = configuracion$variable
        )

        cbind(
          configuracion,
          n = nobs(modelo),
          resultados[, -1, drop = FALSE]
        )
      }
    )
  )

  rownames(resultados_globales_manejo) <- NULL

  resultados_globales_manejo

  # Corrección de Benjamini-Hochberg de las pruebas globales

  resultados_globales_manejo$p_BH <- with(
    resultados_globales_manejo,
    ave(
      p_global,
      marcador,
      estrategia,
      FUN = function(p) p.adjust(p, method = "BH")
    )
  )

  # Resultados nominalmente significativos y su corrección

  subset(
    resultados_globales_manejo,
    p_global < 0.05,
    select = c(
      marcador,
      estrategia,
      variable,
      F_global,
      p_global,
      p_BH
    )
  )

  # Resumen de significación estadística de los modelos de manejo

  resumen_significacion_manejo <- do.call(
    rbind,
    lapply(
      split(
        resultados_globales_manejo,
        list(
          resultados_globales_manejo$marcador,
          resultados_globales_manejo$estrategia
        )
      ),
      function(x) {

        data.frame(
          marcador = unique(x$marcador),
          estrategia = unique(x$estrategia),
          n_modelos = nrow(x),
          significativos_nominales = sum(x$p_global < 0.05),
          significativos_BH = sum(x$p_BH < 0.05),
          p_minimo = min(x$p_global),
          p_BH_minimo = min(x$p_BH)
        )
      }
    )
  )

  rownames(resumen_significacion_manejo) <- NULL

  resumen_significacion_manejo

  # Coeficientes de los modelos definitivos de manejo

  coeficientes_manejo_finales <- do.call(
    rbind,
    lapply(
      seq_len(nrow(plan_modelos_manejo)),
      function(i) {

        configuracion <- plan_modelos_manejo[i, , drop = FALSE]

        modelo <- modelos_manejo_finales[[
          configuracion$id_modelo
        ]]

        coeficientes <- extraer_coeficientes_manejo(modelo)

        cbind(
          configuracion,
          coeficientes
        )
      }
    )
  )

  rownames(coeficientes_manejo_finales) <- NULL

  # Comprobación de dimensiones y contenido

  dim(coeficientes_manejo_finales)

  head(coeficientes_manejo_finales, 10)

  # Clasificación de los coeficientes de los modelos de manejo

  coeficientes_manejo_finales$tipo_coeficiente <- with(
    coeficientes_manejo_finales,
    ifelse(
      termino == "(Intercept)",
      "Intercepto",
      ifelse(
        startsWith(termino, "log10("),
        "Profundidad_secuenciacion",
        "Manejo"
      )
    )
  )

  # Comprobación de dimensiones y distribución

  dim(coeficientes_manejo_finales)

  with(
    coeficientes_manejo_finales,
    table(marcador, tipo_coeficiente)
  )

  # Medias marginales y contrastes de los modelos definitivos

  comparaciones_manejo_finales <- setNames(
    lapply(
      seq_len(nrow(plan_modelos_manejo)),
      function(i) {

        configuracion <- plan_modelos_manejo[i, , drop = FALSE]

        modelo <- modelos_manejo_finales[[
          configuracion$id_modelo
        ]]

        extraer_comparaciones_manejo(
          modelo = modelo,
          variable = configuracion$variable
        )
      }
    ),
    plan_modelos_manejo$id_modelo
  )

  # Comprobación de los resultados obtenidos

  length(comparaciones_manejo_finales)

  sum(vapply(
    comparaciones_manejo_finales,
    function(x) nrow(x$medias),
    integer(1)
  ))

  sum(vapply(
    comparaciones_manejo_finales,
    function(x) nrow(x$contrastes),
    integer(1)
  ))

  # Tabla conjunta de medias marginales estimadas

  medias_marginales_manejo <- do.call(
    rbind,
    lapply(
      seq_len(nrow(plan_modelos_manejo)),
      function(i) {

        configuracion <- plan_modelos_manejo[i, , drop = FALSE]

        medias <- comparaciones_manejo_finales[[
          configuracion$id_modelo
        ]]$medias

        names(medias)[
          names(medias) == configuracion$variable
        ] <- "categoria"

        medias$categoria <- as.character(medias$categoria)

        # Replicación explícita de la configuración

        configuracion <- configuracion[
          rep(1, nrow(medias)),
          ,
          drop = FALSE
        ]

        rownames(configuracion) <- NULL
        rownames(medias) <- NULL

        cbind(
          configuracion,
          medias
        )
      }
    )
  )

  rownames(medias_marginales_manejo) <- NULL

  # Comprobación de dimensiones

  dim(medias_marginales_manejo)

  # Tabla conjunta de contrastes de Tukey

  contrastes_tukey_manejo <- do.call(
    rbind,
    lapply(
      seq_len(nrow(plan_modelos_manejo)),
      function(i) {

        configuracion <- plan_modelos_manejo[i, , drop = FALSE]

        contrastes <- comparaciones_manejo_finales[[
          configuracion$id_modelo
        ]]$contrastes

        contrastes$contrast <- as.character(contrastes$contrast)

        # Replicación explícita de la configuración

        configuracion <- configuracion[
          rep(1, nrow(contrastes)),
          ,
          drop = FALSE
        ]

        rownames(configuracion) <- NULL
        rownames(contrastes) <- NULL

        cbind(
          configuracion,
          contrastes
        )
      }
    )
  )

  rownames(contrastes_tukey_manejo) <- NULL

  # Comprobación de dimensiones y contenido

  dim(contrastes_tukey_manejo)

  head(contrastes_tukey_manejo, 9)

  # Incorporación de los resultados globales a los contrastes

  contrastes_tukey_manejo$p_global <-
    resultados_globales_manejo$p_global[
      match(
        contrastes_tukey_manejo$id_modelo,
        resultados_globales_manejo$id_modelo
      )
    ]

  contrastes_tukey_manejo$p_BH_global <-
    resultados_globales_manejo$p_BH[
      match(
        contrastes_tukey_manejo$id_modelo,
        resultados_globales_manejo$id_modelo
      )
    ]

  # Identificación de los contrastes significativos

  contrastes_significativos_manejo <- subset(
    contrastes_tukey_manejo,
    p.value < 0.05
  )

  # Comprobación de dimensiones

  dim(contrastes_tukey_manejo)

  # Visualización de los contrastes significativos

  contrastes_significativos_manejo[, c(
    "marcador",
    "estrategia",
    "variable",
    "contrast",
    "estimate",
    "lower.CL",
    "upper.CL",
    "p.value",
    "p_global",
    "p_BH_global"
  )]

  # Representatividad de las categorías de manejo

  representatividad_manejo <- do.call(
    rbind,
    lapply(
      variables_manejo_inferencial,
      function(variable) {

        do.call(
          rbind,
          lapply(
            levels(datos_alfa_manejo[[variable]]),
            function(categoria) {

              datos_categoria <- datos_alfa_manejo[
                datos_alfa_manejo[[variable]] == categoria,
                ,
                drop = FALSE
              ]

              data.frame(
                variable = variable,
                categoria = categoria,
                n_muestras = nrow(datos_categoria),
                n_invernaderos = length(
                  unique(datos_categoria$Greenhouse_id)
                ),
                n_propietarios = length(
                  unique(datos_categoria$Owner_id)
                )
              )
            }
          )
        )
      }
    )
  )

  rownames(representatividad_manejo) <- NULL

  representatividad_manejo

  # Clasificación de la representatividad de las categorías

  representatividad_manejo$representatividad <- with(
    representatividad_manejo,
    ifelse(
      n_propietarios <= 1 | n_invernaderos <= 1,
      "Muy_limitada",
      ifelse(
        n_propietarios <= 2 | n_invernaderos <= 2,
        "Limitada",
        "Mayor_representatividad"
      )
    )
  )

  # Resumen de la clasificación

  table(representatividad_manejo$representatividad)

  # Incorporación de la representatividad a las medias marginales

  indice_representatividad <- match(
    paste(
      medias_marginales_manejo$variable,
      medias_marginales_manejo$categoria
    ),
    paste(
      representatividad_manejo$variable,
      representatividad_manejo$categoria
    )
  )

  stopifnot(!anyNA(indice_representatividad))

  medias_marginales_manejo <- cbind(
    medias_marginales_manejo,
    representatividad_manejo[
      indice_representatividad,
      c(
        "n_muestras",
        "n_invernaderos",
        "n_propietarios",
        "representatividad"
      ),
      drop = FALSE
    ]
  )

  rownames(medias_marginales_manejo) <- NULL

  # Comprobación de dimensiones y representatividad

  dim(medias_marginales_manejo)

  table(medias_marginales_manejo$representatividad)

  # Incorporación de la representatividad a los contrastes

  categorias_contrastes <- strsplit(
    contrastes_tukey_manejo$contrast,
    " - ",
    fixed = TRUE
  )

  stopifnot(all(lengths(categorias_contrastes) == 2))

  contrastes_tukey_manejo$categoria_1 <- vapply(
    categorias_contrastes,
    function(x) x[1],
    character(1)
  )

  contrastes_tukey_manejo$categoria_2 <- vapply(
    categorias_contrastes,
    function(x) x[2],
    character(1)
  )

  for (i in 1:2) {

    indice <- match(
      paste(
        contrastes_tukey_manejo$variable,
        contrastes_tukey_manejo[[paste0("categoria_", i)]]
      ),
      paste(
        representatividad_manejo$variable,
        representatividad_manejo$categoria
      )
    )

    stopifnot(!anyNA(indice))

    for (columna in c(
      "n_muestras",
      "n_invernaderos",
      "n_propietarios",
      "representatividad"
    )) {

      contrastes_tukey_manejo[[paste0(columna, "_", i)]] <-
        representatividad_manejo[[columna]][indice]
    }
  }

  # Clasificación conjunta de cada contraste

  contrastes_tukey_manejo$representatividad_contraste <- with(
    contrastes_tukey_manejo,
    ifelse(
      representatividad_1 == "Muy_limitada" |
        representatividad_2 == "Muy_limitada",
      "Muy_limitada",
      ifelse(
        representatividad_1 == "Limitada" |
          representatividad_2 == "Limitada",
        "Limitada",
        "Mayor_representatividad"
      )
    )
  )

  # Comprobación de los resultados

  dim(contrastes_tukey_manejo)

  table(contrastes_tukey_manejo$representatividad_contraste)

  # Actualización de los contrastes significativos

  contrastes_significativos_manejo <- subset(
    contrastes_tukey_manejo,
    p.value < 0.05
  )

  # Evaluación de la representatividad de los contrastes

  contrastes_significativos_manejo[, c(
    "marcador",
    "estrategia",
    "variable",
    "contrast",
    "n_propietarios_1",
    "n_propietarios_2",
    "n_invernaderos_1",
    "n_invernaderos_2",
    "representatividad_contraste",
    "p.value",
    "p_BH_global"
  )]

  # Verificación de la profundidad de referencia en 16S e ITS

  list(
    referencia_16s = emmeans::ref_grid(
      modelos_manejo_finales[[
        "16S_Original_ajustado_Solarization_time"
      ]]
    )@grid,

    referencia_its = emmeans::ref_grid(
      modelos_manejo_finales[[
        "ITS_Original_ajustado_Solarization_time"
      ]]
    )@grid,

    resumen_lecturas = data.frame(
      marcador = c("16S", "ITS"),
      media_aritmetica = c(
        mean(datos_alfa_manejo$lecturas_16s),
        mean(datos_alfa_manejo$lecturas_its)
      ),
      media_geometrica = c(
        10^mean(log10(datos_alfa_manejo$lecturas_16s)),
        10^mean(log10(datos_alfa_manejo$lecturas_its))
      )
    )
  )

  # Profundidad de referencia de las medias marginales

  profundidad_referencia_manejo <- do.call(
    rbind,
    lapply(
      seq_len(nrow(plan_modelos_manejo)),
      function(i) {

        configuracion <- plan_modelos_manejo[i, , drop = FALSE]

        profundidad <- NA_real_

        if (!is.na(configuracion$lecturas)) {

          rejilla <- emmeans::ref_grid(
            modelos_manejo_finales[[configuracion$id_modelo]],
            lmer.df = "satterthwaite"
          )@grid

          profundidad <- unique(
            rejilla[[configuracion$lecturas]]
          )

          stopifnot(length(profundidad) == 1)
        }

        data.frame(
          marcador = configuracion$marcador,
          estrategia = configuracion$estrategia,
          variable = configuracion$variable,
          id_modelo = configuracion$id_modelo,
          profundidad_referencia = profundidad
        )
      }
    )
  )

  rownames(profundidad_referencia_manejo) <- NULL

  unique(
    profundidad_referencia_manejo[, c(
      "marcador",
      "estrategia",
      "profundidad_referencia"
    )]
  )

  # Función de diagnóstico descriptivo de residuos

  diagnosticar_residuos_manejo <- function(modelo) {

    residuos <- residuals(modelo)
    ajustados <- fitted(modelo)

    residuos_estandarizados <- residuos / sigma(modelo)

    residuos_centrados <- residuos - mean(residuos)

    momento_2 <- mean(residuos_centrados^2)

    data.frame(
      n = length(residuos),
      sigma_residual = sigma(modelo),
      asimetria = mean(residuos_centrados^3) /
        momento_2^(3/2),
      exceso_curtosis = mean(residuos_centrados^4) /
        momento_2^2 - 3,
      rho_heterocedasticidad = cor(
        ajustados,
        abs(residuos),
        method = "spearman"
      ),
      max_residuo_estandarizado = max(
        abs(residuos_estandarizados)
      ),
      n_residuos_extremos = sum(
        abs(residuos_estandarizados) > 3
      )
    )
  }

  # Comprobación de la función en un modelo conocido

  diagnosticar_residuos_manejo(
    modelos_manejo_finales[[
      "16S_Original_ajustado_Solarization_time"
    ]]
  )

  # Diagnóstico conjunto de los residuos de los modelos de manejo

  diagnosticos_residuos_manejo <- do.call(
    rbind,
    lapply(
      seq_len(nrow(plan_modelos_manejo)),
      function(i) {

        configuracion <- plan_modelos_manejo[i, , drop = FALSE]

        modelo <- modelos_manejo_finales[[
          configuracion$id_modelo
        ]]

        cbind(
          configuracion,
          diagnosticar_residuos_manejo(modelo)
        )
      }
    )
  )

  rownames(diagnosticos_residuos_manejo) <- NULL

  # Comprobación de dimensiones

  dim(diagnosticos_residuos_manejo)

  # Visualización de los indicadores de diagnóstico

  diagnosticos_residuos_manejo[, c(
    "marcador",
    "estrategia",
    "variable",
    "sigma_residual",
    "asimetria",
    "exceso_curtosis",
    "rho_heterocedasticidad",
    "max_residuo_estandarizado",
    "n_residuos_extremos"
  )]

  # Identificación de posibles incidencias en los residuos

  diagnosticos_residuos_manejo$alerta_asimetria <- with(
    diagnosticos_residuos_manejo,
    abs(asimetria) > 1
  )

  diagnosticos_residuos_manejo$alerta_curtosis <- with(
    diagnosticos_residuos_manejo,
    abs(exceso_curtosis) > 1
  )

  diagnosticos_residuos_manejo$alerta_heterocedasticidad <- with(
    diagnosticos_residuos_manejo,
    abs(rho_heterocedasticidad) > 0.3
  )

  diagnosticos_residuos_manejo$alerta_residuos_extremos <- with(
    diagnosticos_residuos_manejo,
    n_residuos_extremos > 0
  )

  # Resumen conjunto de alertas

  columnas_alertas <- c(
    "alerta_asimetria",
    "alerta_curtosis",
    "alerta_heterocedasticidad",
    "alerta_residuos_extremos"
  )

  colSums(
    diagnosticos_residuos_manejo[, columnas_alertas]
  )

  # Diagnóstico gráfico conjunto de los modelos de manejo

  pdf(
    "results/figures/diagnosticos_residuos_manejo.pdf",
    width = 12,
    height = 21,
    onefile = TRUE
  )

  for (marcador in unique(plan_modelos_manejo$marcador)) {

    for (estrategia in unique(plan_modelos_manejo$estrategia)) {

      configuraciones <- plan_modelos_manejo[
        plan_modelos_manejo$marcador == marcador &
          plan_modelos_manejo$estrategia == estrategia,
        ,
        drop = FALSE
      ]

      stopifnot(nrow(configuraciones) == 7)

      par(
        mfrow = c(7, 2),
        mar = c(4, 4, 2.5, 1),
        oma = c(0, 0, 3, 0)
      )

      for (i in seq_len(nrow(configuraciones))) {

        modelo <- modelos_manejo_finales[[
          configuraciones$id_modelo[i]
        ]]

        residuos <- residuals(modelo) / sigma(modelo)
        ajustados <- fitted(modelo)

        plot(
          ajustados,
          residuos,
          pch = 19,
          col = adjustcolor("#0072B2", alpha.f = 0.6),
          xlab = "Valores ajustados",
          ylab = "Residuos estandarizados",
          main = configuraciones$variable[i],
          cex.main = 0.9
        )

        abline(h = 0, col = "red", lty = 2)

        lines(
          lowess(ajustados, residuos),
          col = "#D55E00",
          lwd = 2
        )

        qqnorm(
          residuos,
          pch = 19,
          col = adjustcolor("#0072B2", alpha.f = 0.6),
          main = paste("Q-Q:", configuraciones$variable[i]),
          xlab = "Cuantiles teóricos",
          ylab = "Cuantiles observados",
          cex.main = 0.9
        )

        qqline(residuos, col = "red", lwd = 2)
      }

      mtext(
        paste(marcador, estrategia, sep = " - "),
        outer = TRUE,
        side = 3,
        line = 1,
        cex = 1.4,
        font = 2
      )
    }
  }

  dev.off()

  file.exists(
    "results/figures/diagnosticos_residuos_manejo.pdf"
  )

  # Extracción conjunta de los efectos aleatorios

  efectos_aleatorios_manejo <- do.call(
    rbind,
    lapply(
      seq_len(nrow(plan_modelos_manejo)),
      function(i) {

        configuracion <- plan_modelos_manejo[i, , drop = FALSE]

        modelo <- modelos_manejo_finales[[
          configuracion$id_modelo
        ]]

        efectos <- as.data.frame(lme4::ranef(modelo))

        data.frame(
          marcador = configuracion$marcador,
          estrategia = configuracion$estrategia,
          variable = configuracion$variable,
          id_modelo = configuracion$id_modelo,
          grupo = efectos$grpvar,
          nivel = efectos$grp,
          efecto_aleatorio = efectos$condval,
          desviacion_condicional = efectos$condsd
        )
      }
    )
  )

  rownames(efectos_aleatorios_manejo) <- NULL

  # Comprobación de los resultados

  dim(efectos_aleatorios_manejo)

  table(
    efectos_aleatorios_manejo$marcador,
    efectos_aleatorios_manejo$grupo
  )

  # Identificación de propietarios con efectos aleatorios extremos

  efectos_propietarios_manejo <- subset(
    efectos_aleatorios_manejo,
    grupo == "Owner_id"
  )

  extremos_propietarios_manejo <- do.call(
    rbind,
    lapply(
      split(
        efectos_propietarios_manejo,
        efectos_propietarios_manejo$id_modelo
      ),
      function(datos) {

        minimo <- which.min(datos$efecto_aleatorio)
        maximo <- which.max(datos$efecto_aleatorio)

        data.frame(
          marcador = datos$marcador[1],
          estrategia = datos$estrategia[1],
          variable = datos$variable[1],
          propietario_minimo = datos$nivel[minimo],
          efecto_minimo = datos$efecto_aleatorio[minimo],
          propietario_maximo = datos$nivel[maximo],
          efecto_maximo = datos$efecto_aleatorio[maximo]
        )
      }
    )
  )

  rownames(extremos_propietarios_manejo) <- NULL

  # Frecuencia de aparición en los extremos

  table(
    extremos_propietarios_manejo$marcador,
    extremos_propietarios_manejo$propietario_minimo
  )

  table(
    extremos_propietarios_manejo$marcador,
    extremos_propietarios_manejo$propietario_maximo
  )

  list(
    efectos_minimos = table(
      extremos_propietarios_manejo$marcador,
      droplevels(extremos_propietarios_manejo$propietario_minimo)
    ),

    efectos_maximos = table(
      extremos_propietarios_manejo$marcador,
      droplevels(extremos_propietarios_manejo$propietario_maximo)
    )
  )

  # Diagnóstico gráfico de los efectos aleatorios

  pdf(
    "results/figures/diagnosticos_efectos_aleatorios_manejo.pdf",
    width = 12,
    height = 21,
    onefile = TRUE
  )

  for (marcador in unique(plan_modelos_manejo$marcador)) {

    for (estrategia in unique(plan_modelos_manejo$estrategia)) {

      configuraciones <- plan_modelos_manejo[
        plan_modelos_manejo$marcador == marcador &
          plan_modelos_manejo$estrategia == estrategia,
        ,
        drop = FALSE
      ]

      stopifnot(nrow(configuraciones) == 7)

      par(
        mfrow = c(7, 2),
        mar = c(4, 4, 2.5, 1),
        oma = c(0, 0, 3, 0)
      )

      for (i in seq_len(nrow(configuraciones))) {

        modelo <- modelos_manejo_finales[[
          configuraciones$id_modelo[i]
        ]]

        efectos <- lme4::ranef(modelo)

        for (grupo in c(
          "Owner_id",
          "Greenhouse_id:Owner_id"
        )) {

          if (grupo %in% names(efectos)) {

            valores <- efectos[[grupo]][, 1]

            qqnorm(
              valores,
              pch = 19,
              col = "#0072B2",
              main = paste(
                configuraciones$variable[i],
                grupo,
                sep = " - "
              ),
              xlab = "Cuantiles teóricos",
              ylab = "Efectos aleatorios estimados",
              cex.main = 0.8
            )

            qqline(valores, col = "red", lwd = 2)

          } else {

            plot.new()
            text(0.5, 0.5, "Componente no incluido")
          }
        }
      }

      mtext(
        paste(marcador, estrategia, sep = " - "),
        outer = TRUE,
        side = 3,
        line = 1,
        cex = 1.4,
        font = 2
      )
    }
  }

  dev.off()

  file.exists(
    "results/figures/diagnosticos_efectos_aleatorios_manejo.pdf"
  )

  # Selección de modelos para el análisis de sensibilidad

  variables_sensibilidad_manejo <- c(
    "Solarization_time",
    "Crop_residues",
    "Crop"
  )

  plan_sensibilidad_manejo <- subset(
    plan_modelos_manejo,
    marcador == "16S" &
      variable %in% variables_sensibilidad_manejo
  )

  propietarios_sensibilidad_manejo <- sort(
    unique(as.character(datos_alfa_manejo$Owner_id))
  )

  # Comprobación del plan de sensibilidad

  table(
    plan_sensibilidad_manejo$variable,
    plan_sensibilidad_manejo$estrategia
  )

  length(propietarios_sensibilidad_manejo)

  nrow(plan_sensibilidad_manejo) *
    length(propietarios_sensibilidad_manejo)

  # Función de sensibilidad por exclusión de propietarios

  evaluar_sensibilidad_manejo <- function(
    datos, configuracion, propietario) {

    datos_reducidos <- droplevels(
      datos[datos$Owner_id != propietario, , drop = FALSE]
    )

    variable <- configuracion$variable

    niveles_perdidos <- setdiff(
      levels(datos[[variable]]),
      levels(datos_reducidos[[variable]])
    )

    ajuste <- ajustar_modelo_manejo_seguro(
      datos = datos_reducidos,
      configuracion = configuracion,
      estructura = configuracion$estructura
    )

    resultado <- data.frame(
      configuracion,
      propietario_excluido = propietario,
      n_muestras = nrow(datos_reducidos),
      n_invernaderos = length(unique(datos_reducidos$Greenhouse_id)),
      n_propietarios = length(unique(datos_reducidos$Owner_id)),
      n_categorias = nlevels(datos_reducidos[[variable]]),
      niveles_perdidos = paste(niveles_perdidos, collapse = " | "),
      hipotesis_comparable = length(niveles_perdidos) == 0,
      F_global = NA_real_,
      p_global = NA_real_,
      singular = NA,
      convergencia_ok = NA,
      advertencias = paste(ajuste$advertencias, collapse = " | "),
      mensajes = paste(ajuste$mensajes, collapse = " | "),
      error = ajuste$error
    )

    if (!is.null(ajuste$modelo)) {

      diagnostico <- diagnosticar_modelo_manejo(ajuste$modelo)

      resultado$singular <- diagnostico$singular
      resultado$convergencia_ok <- diagnostico$convergencia_ok

      global <- extraer_resultados_globales_manejo(
        ajuste$modelo,
        variable
      )

      resultado$F_global <- global$F_global
      resultado$p_global <- global$p_global
    }

    list(
      resultado = resultado,
      modelo = ajuste$modelo
    )
  }

  # Comprobación de la función excluyendo a MA

  prueba_sensibilidad_manejo <- evaluar_sensibilidad_manejo(
    datos = datos_alfa_manejo,
    configuracion = subset(
      plan_sensibilidad_manejo,
      id_modelo == "16S_Original_ajustado_Solarization_time"
    ),
    propietario = "MA"
  )

  prueba_sensibilidad_manejo$resultado

  # Ejecución conjunta del análisis de sensibilidad

  ajustes_sensibilidad_manejo <- list()

  for (i in seq_len(nrow(plan_sensibilidad_manejo))) {

    configuracion <- plan_sensibilidad_manejo[i, , drop = FALSE]

    for (propietario in propietarios_sensibilidad_manejo) {

      identificador <- paste(
        configuracion$id_modelo,
        propietario,
        sep = "__sin_"
      )

      ajustes_sensibilidad_manejo[[identificador]] <-
        evaluar_sensibilidad_manejo(
          datos = datos_alfa_manejo,
          configuracion = configuracion,
          propietario = propietario
        )
    }
  }

  # Comprobación del número de ajustes

  length(ajustes_sensibilidad_manejo)

  # Comprobación de los modelos obtenidos

  table(
    vapply(
      ajustes_sensibilidad_manejo,
      function(x) !is.null(x$modelo),
      logical(1)
    )
  )

  # Consolidación de los resultados de sensibilidad

  resultados_sensibilidad_manejo <- do.call(
    rbind,
    lapply(
      ajustes_sensibilidad_manejo,
      function(x) x$resultado
    )
  )

  rownames(resultados_sensibilidad_manejo) <- NULL

  # Comprobación de dimensiones

  dim(resultados_sensibilidad_manejo)

  # Resumen de singularidad y convergencia

  with(
    resultados_sensibilidad_manejo,
    table(singular, convergencia_ok, useNA = "ifany")
  )

  # Comparabilidad de las hipótesis globales

  table(
    resultados_sensibilidad_manejo$variable,
    resultados_sensibilidad_manejo$hipotesis_comparable
  )

  # Identificación de ajustes con incidencias

  subset(
    resultados_sensibilidad_manejo,
    singular | !convergencia_ok | !hipotesis_comparable |
      !is.na(error),
    select = c(
      estrategia,
      variable,
      propietario_excluido,
      niveles_perdidos,
      singular,
      convergencia_ok,
      hipotesis_comparable,
      p_global,
      advertencias,
      mensajes,
      error
    )
  )

  # Identificación de los ajustes singulares

  ids_singulares_sensibilidad <- names(
    ajustes_sensibilidad_manejo
  )[
    vapply(
      ajustes_sensibilidad_manejo,
      function(x) isTRUE(x$resultado$singular),
      logical(1)
    )
  ]

  # Extracción de los componentes de varianza

  varianzas_singulares_sensibilidad <- do.call(
    rbind,
    lapply(
      ids_singulares_sensibilidad,
      function(id) {

        ajuste <- ajustes_sensibilidad_manejo[[id]]

        varianzas <- as.data.frame(
          lme4::VarCorr(ajuste$modelo)
        )

        data.frame(
          id_ajuste = id,
          estrategia = ajuste$resultado$estrategia,
          variable = ajuste$resultado$variable,
          propietario_excluido =
            ajuste$resultado$propietario_excluido,
          componente = varianzas$grp,
          varianza = varianzas$vcov,
          desviacion_estandar = varianzas$sdcor
        )
      }
    )
  )

  rownames(varianzas_singulares_sensibilidad) <- NULL

  varianzas_singulares_sensibilidad

  # Reajuste de los modelos singulares de sensibilidad

  ajustes_sensibilidad_manejo_finales <- ajustes_sensibilidad_manejo

  for (id in ids_singulares_sensibilidad) {

    ajuste_original <- ajustes_sensibilidad_manejo[[id]]

    configuracion <- plan_sensibilidad_manejo[
      plan_sensibilidad_manejo$id_modelo ==
        ajuste_original$resultado$id_modelo,
      ,
      drop = FALSE
    ]

    varianzas <- subset(
      varianzas_singulares_sensibilidad,
      id_ajuste == id & componente != "Residual"
    )

    componente_minimo <- varianzas$componente[
      which.min(varianzas$varianza)
    ]

    configuracion$estructura <- if (
      componente_minimo == "Owner_id"
    ) {
      "(1 | Greenhouse_id)"
    } else {
      "(1 | Owner_id)"
    }

    ajustes_sensibilidad_manejo_finales[[id]] <-
      evaluar_sensibilidad_manejo(
        datos = datos_alfa_manejo,
        configuracion = configuracion,
        propietario = ajuste_original$resultado$propietario_excluido
      )
  }

  # Comprobación de los siete modelos reajustados

  resultados_reajustes_sensibilidad <- do.call(
    rbind,
    lapply(
      ajustes_sensibilidad_manejo_finales[
        ids_singulares_sensibilidad
      ],
      function(x) x$resultado
    )
  )

  rownames(resultados_reajustes_sensibilidad) <- NULL

  resultados_reajustes_sensibilidad[, c(
    "estrategia",
    "variable",
    "propietario_excluido",
    "estructura",
    "F_global",
    "p_global",
    "singular",
    "convergencia_ok",
    "advertencias",
    "mensajes",
    "error"
  )]

  # Comparación de los ajustes singulares y simplificados

  comparacion_reajustes_sensibilidad <- do.call(
    rbind,
    lapply(
      ids_singulares_sensibilidad,
      function(id) {

        original <- ajustes_sensibilidad_manejo[[id]]$resultado

        final <- ajustes_sensibilidad_manejo_finales[[id]]$resultado

        data.frame(
          estrategia = original$estrategia,
          variable = original$variable,
          propietario_excluido = original$propietario_excluido,
          estructura_original = original$estructura,
          estructura_final = final$estructura,
          F_original = original$F_global,
          F_final = final$F_global,
          p_original = original$p_global,
          p_final = final$p_global,
          diferencia_p = final$p_global - original$p_global,
          cambio_significacion =
            (original$p_global < 0.05) !=
            (final$p_global < 0.05)
        )
      }
    )
  )

  rownames(comparacion_reajustes_sensibilidad) <- NULL

  comparacion_reajustes_sensibilidad

  # Consolidación definitiva del análisis de sensibilidad

  resultados_sensibilidad_manejo_finales <- do.call(
    rbind,
    lapply(
      ajustes_sensibilidad_manejo_finales,
      function(x) x$resultado
    )
  )

  rownames(resultados_sensibilidad_manejo_finales) <- NULL

  # Identificación de cambios en la estructura aleatoria

  resultados_sensibilidad_manejo_finales$estructura_modificada <-
    names(ajustes_sensibilidad_manejo_finales) %in%
    ids_singulares_sensibilidad

  # Comprobaciones finales

  dim(resultados_sensibilidad_manejo_finales)

  with(
    resultados_sensibilidad_manejo_finales,
    table(singular, convergencia_ok)
  )

  table(
    resultados_sensibilidad_manejo_finales$estructura_modificada
  )

  table(
    resultados_sensibilidad_manejo_finales$variable,
    resultados_sensibilidad_manejo_finales$hipotesis_comparable
  )

  # Evaluación de la robustez de las asociaciones globales

  resumen_sensibilidad_global_manejo <- do.call(
    rbind,
    lapply(
      split(
        resultados_sensibilidad_manejo_finales,
        resultados_sensibilidad_manejo_finales$id_modelo
      ),
      function(datos) {

        referencia <- resultados_globales_manejo[
          resultados_globales_manejo$id_modelo ==
            datos$id_modelo[1],
          ,
          drop = FALSE
        ]

        comparables <- subset(
          datos,
          hipotesis_comparable &
            !singular &
            convergencia_ok &
            !is.na(p_global)
        )

        data.frame(
          variable = datos$variable[1],
          estrategia = datos$estrategia[1],
          p_referencia = referencia$p_global,
          p_BH_referencia = referencia$p_BH,
          n_ajustes = nrow(datos),
          n_comparables = nrow(comparables),
          p_minimo = min(comparables$p_global),
          p_maximo = max(comparables$p_global),
          p_mediana = median(comparables$p_global),
          n_significativos = sum(comparables$p_global < 0.05),
          porcentaje_significativos = 100 *
            mean(comparables$p_global < 0.05),
          n_cambios_significacion = sum(
            (comparables$p_global < 0.05) !=
              (referencia$p_global < 0.05)
          )
        )
      }
    )
  )

  rownames(resumen_sensibilidad_global_manejo) <- NULL

  resumen_sensibilidad_global_manejo

  # Incorporación de los valores p de referencia

  resultados_sensibilidad_manejo_finales$p_referencia <-
    resultados_globales_manejo$p_global[
      match(
        resultados_sensibilidad_manejo_finales$id_modelo,
        resultados_globales_manejo$id_modelo
      )
    ]

  # Identificación de cambios de significación nominal

  resultados_sensibilidad_manejo_finales$cambio_significacion <-
    with(
      resultados_sensibilidad_manejo_finales,
      ifelse(
        hipotesis_comparable & !singular & convergencia_ok,
        (p_global < 0.05) != (p_referencia < 0.05),
        NA
      )
    )

  # Propietarios asociados a cambios de significación

  cambios_significacion_sensibilidad_manejo <- subset(
    resultados_sensibilidad_manejo_finales,
    cambio_significacion,
    select = c(
      variable,
      estrategia,
      propietario_excluido,
      p_referencia,
      p_global,
      estructura_modificada
    )
  )

  rownames(cambios_significacion_sensibilidad_manejo) <- NULL

  cambios_significacion_sensibilidad_manejo

  # Definición de los contrastes de interés

  contrastes_interes_sensibilidad <- data.frame(
    variable = c(
      "Solarization_time",
      "Solarization_time",
      "Crop_residues",
      "Crop"
    ),
    contrast = c(
      "No_sol - Recent",
      "Previous - Recent",
      "No - Yes",
      "No_crop - Zucchini"
    ),
    stringsAsFactors = FALSE
  )

  # Selección de los contrastes de referencia

  contrastes_referencia_sensibilidad <- merge(
    subset(contrastes_tukey_manejo, marcador == "16S"),
    contrastes_interes_sensibilidad,
    by = c("variable", "contrast")
  )

  # Comprobación de los contrastes seleccionados

  contrastes_referencia_sensibilidad[, c(
    "variable",
    "estrategia",
    "contrast",
    "estimate",
    "SE",
    "lower.CL",
    "upper.CL",
    "p.value"
  )]

  # Extracción de los contrastes de sensibilidad

  contrastes_sensibilidad_manejo <- do.call(
    rbind,
    lapply(
      ajustes_sensibilidad_manejo_finales,
      function(ajuste) {

        resultado <- ajuste$resultado
        variable <- resultado$variable

        comparaciones <- extraer_comparaciones_manejo(
          modelo = ajuste$modelo,
          variable = variable
        )$contrastes

        comparaciones$contrast <- as.character(
          comparaciones$contrast
        )

        seleccion <- contrastes_interes_sensibilidad[
          contrastes_interes_sensibilidad$variable == variable,
          ,
          drop = FALSE
        ]

        contrastes <- merge(
          seleccion,
          comparaciones,
          by = "contrast",
          all.x = TRUE,
          sort = FALSE
        )

        informacion <- resultado[
          rep(1, nrow(contrastes)),
          c(
            "marcador",
            "estrategia",
            "id_modelo",
            "propietario_excluido",
            "estructura",
            "n_muestras",
            "n_categorias",
            "hipotesis_comparable"
          ),
          drop = FALSE
        ]

        rownames(informacion) <- NULL
        rownames(contrastes) <- NULL

        cbind(informacion, contrastes)
      }
    )
  )

  rownames(contrastes_sensibilidad_manejo) <- NULL

  # Comprobación de dimensiones

  dim(contrastes_sensibilidad_manejo)

  # Número de contrastes por estrategia

  with(
    contrastes_sensibilidad_manejo,
    table(contrast, estrategia)
  )

  # Comprobación de estimaciones disponibles

  table(is.na(contrastes_sensibilidad_manejo$estimate))

  # Evaluación de la estabilidad de los contrastes

  resumen_sensibilidad_contrastes_manejo <- do.call(
    rbind,
    lapply(
      split(
        contrastes_sensibilidad_manejo,
        interaction(
          contrastes_sensibilidad_manejo$id_modelo,
          contrastes_sensibilidad_manejo$contrast,
          drop = TRUE
        )
      ),
      function(datos) {

        referencia <- contrastes_referencia_sensibilidad[
          contrastes_referencia_sensibilidad$id_modelo ==
            datos$id_modelo[1] &
            contrastes_referencia_sensibilidad$contrast ==
            datos$contrast[1],
          ,
          drop = FALSE
        ]

        data.frame(
          variable = datos$variable[1],
          estrategia = datos$estrategia[1],
          contraste = datos$contrast[1],
          estimacion_referencia = referencia$estimate,
          n_ajustes = nrow(datos),
          estimacion_minima = min(datos$estimate),
          estimacion_maxima = max(datos$estimate),
          estimacion_mediana = median(datos$estimate),
          n_misma_direccion = sum(
            sign(datos$estimate) == sign(referencia$estimate)
          ),
          porcentaje_misma_direccion = 100 * mean(
            sign(datos$estimate) == sign(referencia$estimate)
          ),
          n_cambios_direccion = sum(
            sign(datos$estimate) != sign(referencia$estimate)
          ),
          max_variacion_absoluta = max(
            abs(datos$estimate - referencia$estimate)
          ),
          propietario_max_variacion =
            datos$propietario_excluido[
              which.max(
                abs(datos$estimate - referencia$estimate)
              )
            ]
        )
      }
    )
  )

  rownames(resumen_sensibilidad_contrastes_manejo) <- NULL

  resumen_sensibilidad_contrastes_manejo

  # Estabilidad de la significación de los contrastes

  resumen_significacion_contrastes_sensibilidad <- do.call(
    rbind,
    lapply(
      split(
        contrastes_sensibilidad_manejo,
        interaction(
          contrastes_sensibilidad_manejo$id_modelo,
          contrastes_sensibilidad_manejo$contrast,
          drop = TRUE
        )
      ),
      function(datos) {

        referencia <- contrastes_referencia_sensibilidad[
          contrastes_referencia_sensibilidad$id_modelo ==
            datos$id_modelo[1] &
            contrastes_referencia_sensibilidad$contrast ==
            datos$contrast[1],
          ,
          drop = FALSE
        ]

        comparables <- subset(
          datos,
          hipotesis_comparable & !is.na(p.value)
        )

        data.frame(
          variable = datos$variable[1],
          estrategia = datos$estrategia[1],
          contraste = datos$contrast[1],
          p_Tukey_referencia = referencia$p.value,
          n_comparables = nrow(comparables),
          p_minimo = min(comparables$p.value),
          p_maximo = max(comparables$p.value),
          p_mediana = median(comparables$p.value),
          n_significativos = sum(comparables$p.value < 0.05),
          porcentaje_significativos = 100 *
            mean(comparables$p.value < 0.05),
          n_cambios_significacion = sum(
            (comparables$p.value < 0.05) !=
              (referencia$p.value < 0.05)
          )
        )
      }
    )
  )

  rownames(resumen_significacion_contrastes_sensibilidad) <- NULL

  resumen_significacion_contrastes_sensibilidad

  # Representación gráfica de la sensibilidad de los contrastes

  figura_sensibilidad_contrastes_manejo <- ggplot2::ggplot() +

    ggplot2::geom_vline(
      xintercept = 0,
      linetype = "dashed",
      colour = "grey50"
    ) +

    ggplot2::geom_point(
      data = contrastes_sensibilidad_manejo,
      ggplot2::aes(
        x = estimate,
        y = estrategia,
        colour = estrategia
      ),
      position = ggplot2::position_jitter(
        width = 0,
        height = 0.12,
        seed = 123
      ),
      alpha = 0.45,
      size = 1.8
    ) +

    ggplot2::geom_segment(
      data = contrastes_referencia_sensibilidad,
      ggplot2::aes(
        x = lower.CL,
        xend = upper.CL,
        y = estrategia,
        yend = estrategia,
        colour = estrategia
      ),
      linewidth = 0.8
    ) +

    ggplot2::geom_point(
      data = contrastes_referencia_sensibilidad,
      ggplot2::aes(
        x = estimate,
        y = estrategia,
        colour = estrategia
      ),
      shape = 18,
      size = 4
    ) +

    ggplot2::facet_wrap(
      ~ contrast,
      ncol = 2
    ) +

    ggplot2::scale_colour_manual(
      values = c(
        Original_ajustado = "#0072B2",
        Rarefactado_ajustado = "#009E73",
        Rarefactado_sin_ajuste = "#D55E00"
      )
    ) +

    ggplot2::scale_y_discrete(
      limits = c(
        "Rarefactado_sin_ajuste",
        "Rarefactado_ajustado",
        "Original_ajustado"
      ),
      labels = c(
        "Rarefactado sin ajuste",
        "Rarefactado ajustado",
        "Original ajustado"
      )
    ) +

    ggplot2::labs(
      title = "Sensibilidad de los contrastes de Shannon 16S",
      subtitle = "Exclusión individual de propietarios",
      x = "Diferencia estimada de Shannon",
      y = NULL,
      caption = paste(
        "Rombos: modelos completos.",
        "Líneas: IC95 % de Tukey.",
        "\nPuntos: estimaciones tras excluir cada propietario."
      )
    ) +

    ggplot2::theme_bw(base_size = 11) +

    ggplot2::theme(
      legend.position = "none",
      strip.text = ggplot2::element_text(face = "bold"),
      panel.grid.minor = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(face = "bold"),
      plot.caption = ggplot2::element_text(hjust = 0)
    )

  figura_sensibilidad_contrastes_manejo

  # Exportación de la figura de sensibilidad de los contrastes

  ggplot2::ggsave(
    filename = "results/figures/sensibilidad_contrastes_manejo_16s.pdf",
    plot = figura_sensibilidad_contrastes_manejo,
    device = grDevices::cairo_pdf,
    width = 24,
    height = 20,
    units = "cm"
  )

  ggplot2::ggsave(
    filename = "results/figures/sensibilidad_contrastes_manejo_16s.png",
    plot = figura_sensibilidad_contrastes_manejo,
    width = 24,
    height = 20,
    units = "cm",
    dpi = 600,
    bg = "white"
  )

  # Comprobación de los archivos exportados

  file.exists(
    c(
      "results/figures/sensibilidad_contrastes_manejo_16s.pdf",
      "results/figures/sensibilidad_contrastes_manejo_16s.png"
    )
  )

  # Exportación conjunta de los resultados de manejo

  tablas_exportacion_manejo <- list(
    diagnosticos_modelos_manejo = diagnosticos_manejo_finales,
    resultados_globales_manejo = resultados_globales_manejo,
    resumen_significacion_manejo = resumen_significacion_manejo,
    coeficientes_manejo = coeficientes_manejo_finales,
    medias_marginales_manejo = medias_marginales_manejo,
    contrastes_tukey_manejo = contrastes_tukey_manejo,
    contrastes_significativos_manejo = contrastes_significativos_manejo,
    representatividad_manejo = representatividad_manejo,
    profundidad_referencia_manejo = profundidad_referencia_manejo,
    diagnosticos_residuos_manejo = diagnosticos_residuos_manejo,
    efectos_aleatorios_manejo = efectos_aleatorios_manejo,
    extremos_propietarios_manejo = extremos_propietarios_manejo,
    sensibilidad_global_manejo_original = resultados_sensibilidad_manejo,
    sensibilidad_global_manejo_final = resultados_sensibilidad_manejo_finales,
    varianzas_singulares_sensibilidad = varianzas_singulares_sensibilidad,
    comparacion_reajustes_sensibilidad = comparacion_reajustes_sensibilidad,
    resumen_sensibilidad_global_manejo = resumen_sensibilidad_global_manejo,
    cambios_significacion_sensibilidad_manejo =
      cambios_significacion_sensibilidad_manejo,
    contrastes_referencia_sensibilidad = contrastes_referencia_sensibilidad,
    contrastes_sensibilidad_manejo = contrastes_sensibilidad_manejo,
    resumen_sensibilidad_contrastes_manejo =
      resumen_sensibilidad_contrastes_manejo,
    resumen_significacion_contrastes_sensibilidad =
      resumen_significacion_contrastes_sensibilidad
  )

  archivos_exportacion_manejo <- file.path(
    "results",
    paste0(names(tablas_exportacion_manejo), ".csv")
  )

  for (i in seq_along(tablas_exportacion_manejo)) {

    write.csv(
      tablas_exportacion_manejo[[i]],
      file = archivos_exportacion_manejo[i],
      row.names = FALSE
    )
  }

  # Comprobación de las exportaciones

  resumen_exportacion_manejo <- data.frame(
    archivo = basename(archivos_exportacion_manejo),
    filas = vapply(tablas_exportacion_manejo, nrow, integer(1)),
    columnas = vapply(tablas_exportacion_manejo, ncol, integer(1)),
    exportado = file.exists(archivos_exportacion_manejo),
    row.names = NULL
  )

  resumen_exportacion_manejo

  table(resumen_exportacion_manejo$exportado)

  # Comprobación de la integridad de los archivos CSV

  integridad_exportacion_manejo <- do.call(
    rbind,
    lapply(
      seq_along(tablas_exportacion_manejo),
      function(i) {

        original <- tablas_exportacion_manejo[[i]]

        importado <- read.csv(
          archivos_exportacion_manejo[i],
          stringsAsFactors = FALSE,
          check.names = FALSE,
          colClasses = "character"
        )

        contenido_correcto <- isTRUE(
          all.equal(
            lapply(original, as.character),
            lapply(importado, as.character)
          )
        )

        data.frame(
          archivo = basename(archivos_exportacion_manejo[i]),
          filas_correctas = nrow(original) == nrow(importado),
          columnas_correctas = ncol(original) == ncol(importado),
          nombres_correctos = identical(
            names(original),
            names(importado)
          ),
          contenido_correcto = contenido_correcto,
          tamano_KB = round(
            file.info(archivos_exportacion_manejo[i])$size / 1024,
            2
          )
        )
      }
    )
  )

  rownames(integridad_exportacion_manejo) <- NULL

  integridad_exportacion_manejo

  colSums(integridad_exportacion_manejo[, 2:5])

  # Diagnóstico de las discrepancias de exportación

  for (i in which(!integridad_exportacion_manejo$contenido_correcto)) {

    original <- tablas_exportacion_manejo[[i]]

    importado <- read.csv(
      archivos_exportacion_manejo[i],
      stringsAsFactors = FALSE,
      check.names = FALSE
    )

    cat("\nArchivo:", basename(archivos_exportacion_manejo[i]), "\n")

    for (columna in names(original)) {

      comparacion <- all.equal(
        as.character(original[[columna]]),
        as.character(importado[[columna]])
      )

      if (!isTRUE(comparacion)) {

        cat("\nColumna:", columna, "\n")

        print(comparacion)

        cat("Clase original:", class(original[[columna]]), "\n")
        cat("Clase importada:", class(importado[[columna]]), "\n")

        print(table(original[[columna]], useNA = "always"))
        print(table(importado[[columna]], useNA = "always"))
      }
    }
  }

# ============================================================
# 06. COMPOSICIÓN TAXONÓMICA DE LAS COMUNIDADES MICROBIANAS
# ============================================================
#
# TFM - Comunidades microbianas de suelos agrícolas
# de invernaderos del sureste de la península ibérica.
#
# Marcadores:
#   16S: comunidades procariotas (Bacteria y Archaea).
#   ITS: comunidades fúngicas (Fungi).
#
# Objetivos:
#   1. Evaluar la calidad y resolución taxonómica.
#   2. Caracterizar las comunidades procariotas y fúngicas.
#   3. Analizar la composición por niveles taxonómicos.
#   4. Caracterizar específicamente las arqueas.
#   5. Explorar patrones edáficos y de manejo agrícola.
#   6. Generar y exportar tablas y figuras científicas.
#   7. Facilitar la reutilización en PROSUELO y FIGURA.
#
# Criterios metodológicos:
#   - Conservación de las 74 muestras de suelo.
#   - Inclusión de Bacteria y Archaea en el análisis 16S.
#   - Selección de Fungi en el análisis de composición ITS.
#   - Conservación de los linajes taxonómicos no resueltos.
#   - Abundancias relativas calculadas por muestra.
#   - Sin rarefacción para la composición descriptiva.
#   - Conservación de las matrices originales.
#
# Salidas:
#   Tablas CSV: results/
#   Figuras PDF y PNG (600 dpi): results/figures/
#
# ============================================================


# 1. PREPARACIÓN DEL ENTORNO Y CARGA DE DATOS
# ============================================================

# Carga de paquetes necesarios
# ------------------------------------------------------------

library(ggplot2)

# 1.1. Importación de las tablas de abundancias
# ------------------------------------------------------------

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


# 1.2. Importación de los metadatos
# ------------------------------------------------------------

metadata <- readxl::read_excel(
  "data/raw/20261008_MetadataINV.xlsx",
  sheet = "Ready"
)


# 1.3. Selección de las muestras de suelo
# ------------------------------------------------------------

# Identificadores de las ocho muestras de arena
ids_arena <- c(
  "7ArMK", "12ArMK", "17MA2B", "26MA2CB",
  "30AB1", "34AB3", "36ABC1", "61RA1"
)

soil <- metadata[!metadata$Code %in% ids_arena, ]

stopifnot(
  nrow(metadata) == 82,
  nrow(soil) == 74,
  all(ids_arena %in% metadata$Code),
  !anyNA(metadata$Code),
  !anyDuplicated(metadata$Code)
)


# 1.4. Normalización y correspondencia de identificadores
# ------------------------------------------------------------

ids_soil <- sub("-16S$", "", soil$Code)
ids_16s <- sub("-16S$", "", colnames(asv_16s))
ids_its <- sub("-ITS2$", "", colnames(asv_its))

stopifnot(
  !anyDuplicated(ids_soil),
  !anyDuplicated(ids_16s),
  !anyDuplicated(ids_its),
  all(ids_soil %in% ids_16s),
  all(ids_soil %in% ids_its)
)


# 1.5. Selección y ordenación de las muestras de suelo
# ------------------------------------------------------------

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

colnames(asv_16s_soil) <- ids_soil
colnames(asv_its_soil) <- ids_soil

stopifnot(
  identical(colnames(asv_16s_soil), ids_soil),
  identical(colnames(asv_its_soil), ids_soil)
)


# 1.6. Eliminación de ASVs ausentes en las muestras de suelo
# ------------------------------------------------------------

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


# 1.7. Comprobaciones de integridad
# ------------------------------------------------------------

stopifnot(
  !anyNA(asv_16s_soil_filtrado),
  !anyNA(asv_its_soil_filtrado),
  all(asv_16s_soil_filtrado >= 0),
  all(asv_its_soil_filtrado >= 0),
  identical(
    colSums(asv_16s_soil),
    colSums(asv_16s_soil_filtrado)
  ),
  identical(
    colSums(asv_its_soil),
    colSums(asv_its_soil_filtrado)
  ),
  all(colSums(asv_16s_soil_filtrado) > 0),
  all(colSums(asv_its_soil_filtrado) > 0)
)

resumen_datos_composicion <- rbind(
  procariotas = c(
    ASV = nrow(asv_16s_soil_filtrado),
    muestras = ncol(asv_16s_soil_filtrado),
    lecturas = sum(asv_16s_soil_filtrado)
  ),
  hongos = c(
    ASV = nrow(asv_its_soil_filtrado),
    muestras = ncol(asv_its_soil_filtrado),
    lecturas = sum(asv_its_soil_filtrado)
  )
)

print(resumen_datos_composicion)


# 1.8. Preparación de los directorios de resultados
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
# 2. IMPORTACIÓN Y VALIDACIÓN DE LAS TABLAS TAXONÓMICAS
# ============================================================

# 2.1. Importación de las tablas taxonómicas
# ------------------------------------------------------------

# Taxonomía de las comunidades procariotas (16S)
taxonomia_16s <- read.delim(
  "data/raw/taxonomy.tsv",
  header = TRUE,
  sep = "\t",
  check.names = FALSE,
  stringsAsFactors = FALSE
)

# Taxonomía de las comunidades fúngicas (ITS)
taxonomia_its <- read.delim(
  "data/raw/taxonomy_ITS.tsv",
  header = TRUE,
  sep = "\t",
  check.names = FALSE,
  stringsAsFactors = FALSE
)


# 2.2. Validación de la estructura de las tablas
# ------------------------------------------------------------

stopifnot(
  identical(
    names(taxonomia_16s),
    c("Feature ID", "Taxon", "Confidence")
  ),
  identical(
    names(taxonomia_its),
    c("Feature ID", "Taxon", "Consensus")
  ),
  !anyNA(taxonomia_16s$`Feature ID`),
  !anyNA(taxonomia_its$`Feature ID`),
  !anyDuplicated(taxonomia_16s$`Feature ID`),
  !anyDuplicated(taxonomia_its$`Feature ID`),
  all(nzchar(taxonomia_16s$`Feature ID`)),
  all(nzchar(taxonomia_its$`Feature ID`)),
  is.numeric(taxonomia_16s$Confidence),
  is.numeric(taxonomia_its$Consensus),
  !anyNA(taxonomia_16s$Confidence),
  !anyNA(taxonomia_its$Consensus),
  all(taxonomia_16s$Confidence >= 0 &
        taxonomia_16s$Confidence <= 1),
  all(taxonomia_its$Consensus >= 0 &
        taxonomia_its$Consensus <= 1)
)


# 2.3. Correspondencia entre ASVs de suelo y taxonomía
# ------------------------------------------------------------

stopifnot(
  all(
    rownames(asv_16s_soil_filtrado) %in%
      taxonomia_16s$`Feature ID`
  ),
  all(
    rownames(asv_its_soil_filtrado) %in%
      taxonomia_its$`Feature ID`
  )
)


# 2.4. Selección y ordenación de la taxonomía del suelo
# ------------------------------------------------------------

taxonomia_16s_soil <- taxonomia_16s[
  match(
    rownames(asv_16s_soil_filtrado),
    taxonomia_16s$`Feature ID`
  ),
  , drop = FALSE
]

taxonomia_its_soil <- taxonomia_its[
  match(
    rownames(asv_its_soil_filtrado),
    taxonomia_its$`Feature ID`
  ),
  , drop = FALSE
]

rownames(taxonomia_16s_soil) <- NULL
rownames(taxonomia_its_soil) <- NULL

stopifnot(
  identical(
    rownames(asv_16s_soil_filtrado),
    taxonomia_16s_soil$`Feature ID`
  ),
  identical(
    rownames(asv_its_soil_filtrado),
    taxonomia_its_soil$`Feature ID`
  )
)


# 2.5. Resumen de las tablas taxonómicas
# ------------------------------------------------------------

resumen_importacion_taxonomica <- data.frame(
  marcador = c("16S", "ITS"),
  ASV_taxonomia_original = c(
    nrow(taxonomia_16s),
    nrow(taxonomia_its)
  ),
  ASV_suelo = c(
    nrow(asv_16s_soil_filtrado),
    nrow(asv_its_soil_filtrado)
  ),
  ASV_taxonomia_suelo = c(
    nrow(taxonomia_16s_soil),
    nrow(taxonomia_its_soil)
  )
)

print(resumen_importacion_taxonomica)

# ============================================================
# 3. EVALUACIÓN DE LA CONFIANZA Y EL CONSENSO TAXONÓMICO
# ============================================================

# 3.1. Estadísticos descriptivos de la asignación
# ------------------------------------------------------------

resumen_metricas_taxonomicas <- rbind(
  Confidence_16S = summary(taxonomia_16s_soil$Confidence),
  Consensus_ITS = summary(taxonomia_its_soil$Consensus)
)

print(resumen_metricas_taxonomicas)


# 3.2. Definición de los intervalos de asignación
# ------------------------------------------------------------

intervalos_asignacion <- c(
  0, 0.5, 0.7, 0.8, 0.9, 0.95, 1
)


# 3.3. Función para resumir las métricas de asignación
# ------------------------------------------------------------

resumir_metricas_asignacion <- function(
    valores, abundancias, marcador, metrica) {
  
  stopifnot(
    length(valores) == nrow(abundancias),
    !anyNA(valores),
    all(valores >= 0 & valores <= 1)
  )
  
  grupos <- cut(
    valores,
    breaks = intervalos_asignacion,
    include.lowest = TRUE
  )
  
  n_asv <- table(grupos)
  
  lecturas <- tapply(
    rowSums(abundancias),
    grupos,
    sum,
    default = 0
  )
  
  resultado <- data.frame(
    marcador = marcador,
    metrica = metrica,
    intervalo = levels(grupos),
    n_ASV = as.integer(n_asv),
    porcentaje_ASV = as.numeric(
      prop.table(n_asv)
    ) * 100,
    lecturas = as.numeric(lecturas),
    porcentaje_lecturas = as.numeric(
      lecturas / sum(lecturas)
    ) * 100
  )
  
  stopifnot(
    sum(resultado$n_ASV) == nrow(abundancias),
    sum(resultado$lecturas) == sum(abundancias),
    abs(sum(resultado$porcentaje_ASV) - 100) < 1e-8,
    abs(sum(resultado$porcentaje_lecturas) - 100) < 1e-8
  )
  
  resultado
}


# 3.4. Aplicación a ambos marcadores
# ------------------------------------------------------------

distribucion_metricas_16s <- resumir_metricas_asignacion(
  valores = taxonomia_16s_soil$Confidence,
  abundancias = asv_16s_soil_filtrado,
  marcador = "16S",
  metrica = "Confidence"
)

distribucion_metricas_its <- resumir_metricas_asignacion(
  valores = taxonomia_its_soil$Consensus,
  abundancias = asv_its_soil_filtrado,
  marcador = "ITS",
  metrica = "Consensus"
)

distribucion_metricas_taxonomicas <- rbind(
  distribucion_metricas_16s,
  distribucion_metricas_its
)

print(distribucion_metricas_taxonomicas)

# 3.5. Figura de distribución de las métricas taxonómicas
# ------------------------------------------------------------

datos_figura_metricas_taxonomicas <- rbind(
  data.frame(
    marcador = distribucion_metricas_taxonomicas$marcador,
    metrica = distribucion_metricas_taxonomicas$metrica,
    intervalo = distribucion_metricas_taxonomicas$intervalo,
    indicador = "ASVs",
    porcentaje = distribucion_metricas_taxonomicas$porcentaje_ASV
  ),
  data.frame(
    marcador = distribucion_metricas_taxonomicas$marcador,
    metrica = distribucion_metricas_taxonomicas$metrica,
    intervalo = distribucion_metricas_taxonomicas$intervalo,
    indicador = "Lecturas",
    porcentaje = distribucion_metricas_taxonomicas$porcentaje_lecturas
  )
)

# Mantener el orden natural de los intervalos
datos_figura_metricas_taxonomicas$intervalo <- factor(
  datos_figura_metricas_taxonomicas$intervalo,
  levels = levels(cut(
    intervalos_asignacion,
    breaks = intervalos_asignacion,
    include.lowest = TRUE
  ))
)

# Definir los cuatro paneles
datos_figura_metricas_taxonomicas$panel <- factor(
  paste(
    datos_figura_metricas_taxonomicas$marcador,
    datos_figura_metricas_taxonomicas$indicador
  ),
  levels = c(
    "16S ASVs",
    "16S Lecturas",
    "ITS ASVs",
    "ITS Lecturas"
  ),
  labels = c(
    "A. 16S - Confidence (ASVs)",
    "B. 16S - Confidence (lecturas)",
    "C. ITS - Consensus (ASVs)",
    "D. ITS - Consensus (lecturas)"
  )
)

# Generación de la figura
figura_metricas_taxonomicas <- ggplot2::ggplot(
  datos_figura_metricas_taxonomicas,
  ggplot2::aes(
    x = intervalo,
    y = porcentaje,
    fill = marcador
  )
) +
  ggplot2::geom_col(
    width = 0.75,
    colour = "grey25",
    linewidth = 0.2
  ) +
  ggplot2::geom_text(
    ggplot2::aes(
      label = ifelse(
        porcentaje >= 0.1,
        sprintf("%.1f", porcentaje),
        ""
      )
    ),
    vjust = -0.5,
    size = 3
  ) +
  ggplot2::facet_wrap(
    ~ panel,
    ncol = 2
  ) +
  ggplot2::scale_fill_manual(
    values = c(
      "16S" = "#0072B2",
      "ITS" = "#009E73"
    )
  ) +
  ggplot2::scale_y_continuous(
    breaks = seq(0, 60, 10),
    limits = c(0, 65),
    expand = ggplot2::expansion(mult = c(0, 0))
  ) +
  ggplot2::labs(
    x = "Intervalo de asignación taxonómica",
    y = "Porcentaje (%)"
  ) +
  ggplot2::theme_bw(base_size = 11) +
  ggplot2::theme(
    legend.position = "none",
    panel.grid.major.x = ggplot2::element_blank(),
    panel.grid.minor = ggplot2::element_blank(),
    strip.background = ggplot2::element_rect(
      fill = "grey95"
    ),
    strip.text = ggplot2::element_text(
      face = "bold",
      size = 10
    ),
    axis.text.x = ggplot2::element_text(
      angle = 45,
      hjust = 1,
      vjust = 1
    ),
    panel.spacing = grid::unit(1, "lines")
  )

print(figura_metricas_taxonomicas)

# 3.6. Exportación de las tablas de asignación taxonómica
# ------------------------------------------------------------

write.csv(
  distribucion_metricas_taxonomicas,
  "results/distribucion_metricas_taxonomicas.csv",
  row.names = FALSE
)

write.csv(
  resumen_metricas_taxonomicas,
  "results/resumen_metricas_taxonomicas.csv",
  row.names = TRUE
)


# 3.7. Exportación de la figura
# ------------------------------------------------------------

# PDF vectorial
ggplot2::ggsave(
  filename = "results/figures/distribucion_metricas_taxonomicas.pdf",
  plot = figura_metricas_taxonomicas,
  device = grDevices::cairo_pdf,
  width = 24,
  height = 20,
  units = "cm",
  bg = "white"
)

# PNG de alta resolución
ggplot2::ggsave(
  filename = "results/figures/distribucion_metricas_taxonomicas.png",
  plot = figura_metricas_taxonomicas,
  width = 24,
  height = 20,
  units = "cm",
  dpi = 600,
  bg = "white"
)


# 3.8. Comprobación de los archivos exportados
# ------------------------------------------------------------

archivos_metricas_taxonomicas <- c(
  "results/distribucion_metricas_taxonomicas.csv",
  "results/resumen_metricas_taxonomicas.csv",
  "results/figures/distribucion_metricas_taxonomicas.pdf",
  "results/figures/distribucion_metricas_taxonomicas.png"
)

stopifnot(
  all(file.exists(archivos_metricas_taxonomicas)),
  all(file.info(archivos_metricas_taxonomicas)$size > 0)
)

print(
  setNames(
    file.exists(archivos_metricas_taxonomicas),
    basename(archivos_metricas_taxonomicas)
  )
)

# ============================================================
# 4. SEPARACIÓN DE LOS NIVELES TAXONÓMICOS
# ============================================================

# 4.1. Función para separar los niveles taxonómicos
# ------------------------------------------------------------

separar_taxonomia <- function(tabla, prefijos) {
  
  niveles <- lapply(
    strsplit(tabla$Taxon, ";", fixed = TRUE),
    trimws
  )
  
  resultado <- tabla
  
  for (nivel in names(prefijos)) {
    
    prefijo <- prefijos[[nivel]]
    
    resultado[[nivel]] <- vapply(
      niveles,
      function(x) {
        
        coincidencia <- x[startsWith(x, prefijo)]
        
        if (length(coincidencia) == 0) {
          return(NA_character_)
        }
        
        valor <- trimws(
          substring(
            coincidencia[1],
            nchar(prefijo) + 1
          )
        )
        
        if (is.na(valor) || valor == "") {
          return(NA_character_)
        }
        
        valor
      },
      FUN.VALUE = character(1)
    )
  }
  
  resultado
}


# 4.2. Separación taxonómica de procariotas (16S)
# ------------------------------------------------------------

taxonomia_16s_niveles <- separar_taxonomia(
  taxonomia_16s_soil,
  prefijos = c(
    Dominio = "d__",
    Filo = "p__",
    Clase = "c__",
    Orden = "o__",
    Familia = "f__",
    Genero = "g__",
    Especie = "s__"
  )
)


# 4.3. Separación taxonómica de hongos (ITS)
# ------------------------------------------------------------

taxonomia_its_niveles <- separar_taxonomia(
  taxonomia_its_soil,
  prefijos = c(
    Reino = "k__",
    Filo = "p__",
    Clase = "c__",
    Orden = "o__",
    Familia = "f__",
    Genero = "g__",
    Especie = "s__"
  )
)


# 4.4. Comprobaciones de integridad
# ------------------------------------------------------------

stopifnot(
  ncol(taxonomia_16s_niveles) == 10,
  ncol(taxonomia_its_niveles) == 10,
  identical(
    taxonomia_16s_niveles[, 1:3],
    taxonomia_16s_soil
  ),
  identical(
    taxonomia_its_niveles[, 1:3],
    taxonomia_its_soil
  ),
  identical(
    taxonomia_16s_niveles$`Feature ID`,
    rownames(asv_16s_soil_filtrado)
  ),
  identical(
    taxonomia_its_niveles$`Feature ID`,
    rownames(asv_its_soil_filtrado)
  )
)

print(
  rbind(
    procariotas = dim(taxonomia_16s_niveles),
    hongos = dim(taxonomia_its_niveles)
  )
)

# ============================================================
# 5. CARACTERIZACIÓN Y RESOLUCIÓN TAXONÓMICA
# ============================================================

# 5.1. Función para resumir grupos taxonómicos
# ------------------------------------------------------------

resumir_grupo_taxonomico <- function(grupos, abundancias) {
  
  stopifnot(
    length(grupos) == nrow(abundancias)
  )
  
  grupos[is.na(grupos)] <- "Sin_asignacion"
  
  n_asv <- table(grupos)
  
  lecturas <- tapply(
    rowSums(abundancias),
    grupos,
    sum
  )
  
  resultado <- data.frame(
    grupo = names(n_asv),
    n_ASV = as.integer(n_asv),
    porcentaje_ASV = as.numeric(
      prop.table(n_asv)
    ) * 100,
    lecturas = as.numeric(lecturas),
    porcentaje_lecturas = as.numeric(
      lecturas / sum(lecturas)
    ) * 100
  )
  
  stopifnot(
    sum(resultado$n_ASV) == nrow(abundancias),
    sum(resultado$lecturas) == sum(abundancias)
  )
  
  resultado
}


# 5.2. Caracterización de los dominios de 16S
# ------------------------------------------------------------

resumen_dominio_16s <- resumir_grupo_taxonomico(
  grupos = taxonomia_16s_niveles$Dominio,
  abundancias = asv_16s_soil_filtrado
)

print(resumen_dominio_16s)


# 5.3. Caracterización de los reinos de ITS
# ------------------------------------------------------------

resumen_reino_its <- resumir_grupo_taxonomico(
  grupos = taxonomia_its_niveles$Reino,
  abundancias = asv_its_soil_filtrado
)

print(resumen_reino_its)


# 5.4. Detección de asignaciones a orgánulos celulares
# ------------------------------------------------------------

taxonomia_16s_organelos <- grepl(
  "chloroplast|mitochondri",
  taxonomia_16s_niveles$Taxon,
  ignore.case = TRUE
)

print(
  c(
    ASV_organelos = sum(taxonomia_16s_organelos),
    lecturas_organelos = sum(
      asv_16s_soil_filtrado[
        taxonomia_16s_organelos, , drop = FALSE
      ]
    )
  )
)

# 5.5. Definición de las asignaciones ambiguas
# ------------------------------------------------------------

patron_taxonomia_ambigua <- paste(
  c(
    "uncultur",
    "unclassif",
    "unidentif",
    "unknown",
    "unassign",
    "incertae",
    "metagenom",
    "environmental",
    "uncharacter"
  ),
  collapse = "|"
)


# 5.6. Función para evaluar la resolución informativa
# ------------------------------------------------------------

resumir_resolucion_informativa <- function(
    tabla, abundancias) {
  
  stopifnot(
    identical(
      tabla$`Feature ID`,
      rownames(abundancias)
    )
  )
  
  niveles <- names(tabla)[4:10]
  lecturas_asv <- rowSums(abundancias)
  
  resultado <- do.call(
    rbind,
    lapply(niveles, function(nivel) {
      
      valores <- tabla[[nivel]]
      
      ausentes <- is.na(valores)
      
      ambiguas <- !ausentes & grepl(
        patron_taxonomia_ambigua,
        valores,
        ignore.case = TRUE
      )
      
      informativas <- !ausentes & !ambiguas
      
      data.frame(
        nivel = nivel,
        ASV_ausentes = sum(ausentes),
        ASV_ambiguas = sum(ambiguas),
        ASV_informativas = sum(informativas),
        porcentaje_ASV_informativas =
          mean(informativas) * 100,
        lecturas_ausentes =
          sum(lecturas_asv[ausentes]),
        lecturas_ambiguas =
          sum(lecturas_asv[ambiguas]),
        lecturas_informativas =
          sum(lecturas_asv[informativas]),
        porcentaje_lecturas_informativas =
          sum(lecturas_asv[informativas]) /
          sum(lecturas_asv) * 100
      )
    })
  )
  
  stopifnot(
    all(
      resultado$ASV_ausentes +
        resultado$ASV_ambiguas +
        resultado$ASV_informativas ==
        nrow(abundancias)
    ),
    all(
      resultado$lecturas_ausentes +
        resultado$lecturas_ambiguas +
        resultado$lecturas_informativas ==
        sum(abundancias)
    )
  )
  
  resultado
}


# 5.7. Evaluación de ambos marcadores
# ------------------------------------------------------------

resolucion_informativa_16s <- resumir_resolucion_informativa(
  taxonomia_16s_niveles,
  asv_16s_soil_filtrado
)

resolucion_informativa_its <- resumir_resolucion_informativa(
  taxonomia_its_niveles,
  asv_its_soil_filtrado
)

print(resolucion_informativa_16s)

print(resolucion_informativa_its)

# 5.8. Preparación de los datos para la figura de resolución
# ------------------------------------------------------------

preparar_figura_resolucion <- function(tabla, marcador) {
  
  datos <- rbind(
    data.frame(
      nivel = tabla$nivel,
      indicador = "ASVs",
      estado = "Informativa",
      cantidad = tabla$ASV_informativas
    ),
    data.frame(
      nivel = tabla$nivel,
      indicador = "ASVs",
      estado = "Ambigua",
      cantidad = tabla$ASV_ambiguas
    ),
    data.frame(
      nivel = tabla$nivel,
      indicador = "ASVs",
      estado = "Ausente",
      cantidad = tabla$ASV_ausentes
    ),
    data.frame(
      nivel = tabla$nivel,
      indicador = "Lecturas",
      estado = "Informativa",
      cantidad = tabla$lecturas_informativas
    ),
    data.frame(
      nivel = tabla$nivel,
      indicador = "Lecturas",
      estado = "Ambigua",
      cantidad = tabla$lecturas_ambiguas
    ),
    data.frame(
      nivel = tabla$nivel,
      indicador = "Lecturas",
      estado = "Ausente",
      cantidad = tabla$lecturas_ausentes
    )
  )
  
  datos$marcador <- marcador
  
  datos$porcentaje <- ave(
    datos$cantidad,
    datos$nivel,
    datos$indicador,
    FUN = function(x) x / sum(x) * 100
  )
  
  datos
}

datos_figura_resolucion <- rbind(
  preparar_figura_resolucion(
    resolucion_informativa_16s, "16S"
  ),
  preparar_figura_resolucion(
    resolucion_informativa_its, "ITS"
  )
)

# Unificar el primer nivel para la representación gráfica
datos_figura_resolucion$nivel[
  datos_figura_resolucion$nivel %in% c("Dominio", "Reino")
] <- "Dominio/Reino"

datos_figura_resolucion$nivel <- factor(
  datos_figura_resolucion$nivel,
  levels = c(
    "Dominio/Reino", "Filo", "Clase", "Orden",
    "Familia", "Genero", "Especie"
  ),
  labels = c(
    "Dominio/Reino", "Filo", "Clase", "Orden",
    "Familia", "Género", "Especie"
  )
)

datos_figura_resolucion$estado <- factor(
  datos_figura_resolucion$estado,
  levels = c("Ausente", "Ambigua", "Informativa")
)

datos_figura_resolucion$panel <- factor(
  paste(
    datos_figura_resolucion$marcador,
    datos_figura_resolucion$indicador
  ),
  levels = c(
    "16S ASVs",
    "16S Lecturas",
    "ITS ASVs",
    "ITS Lecturas"
  ),
  labels = c(
    "A. 16S - ASVs",
    "B. 16S - Lecturas",
    "C. ITS - ASVs",
    "D. ITS - Lecturas"
  )
)

# Comprobar que cada barra representa el 100 %
stopifnot(
  all(
    abs(
      with(
        datos_figura_resolucion,
        tapply(porcentaje, list(panel, nivel), sum)
      ) - 100
    ) < 1e-8
  )
)


# 5.9. Generación de la figura de resolución taxonómica
# ------------------------------------------------------------

figura_resolucion_taxonomica <- ggplot2::ggplot(
  datos_figura_resolucion,
  ggplot2::aes(
    x = nivel,
    y = porcentaje,
    fill = estado
  )
) +
  ggplot2::geom_col(
    width = 0.75
  ) +
  ggplot2::geom_text(
    ggplot2::aes(
      label = ifelse(
        estado == "Informativa",
        sprintf("%.1f", porcentaje),
        ""
      )
    ),
    position = ggplot2::position_stack(vjust = 0.5),
    colour = "white",
    size = 3
  ) +
  ggplot2::facet_wrap(
    ~ panel,
    ncol = 2
  ) +
  ggplot2::scale_fill_manual(
    values = c(
      "Informativa" = "#0072B2",
      "Ambigua" = "#E69F00",
      "Ausente" = "#D9D9D9"
    ),
    breaks = c(
      "Informativa",
      "Ambigua",
      "Ausente"
    )
  ) +
  ggplot2::scale_y_continuous(
    breaks = seq(0, 100, 20),
    expand = ggplot2::expansion(mult = c(0, 0.02))
  ) +
  ggplot2::labs(
    x = "Nivel taxonómico",
    y = "Porcentaje (%)",
    fill = "Asignación taxonómica"
  ) +
  ggplot2::theme_bw(base_size = 11) +
  ggplot2::theme(
    legend.position = "bottom",
    panel.grid.major.x = ggplot2::element_blank(),
    panel.grid.minor = ggplot2::element_blank(),
    strip.background = ggplot2::element_rect(
      fill = "grey95"
    ),
    strip.text = ggplot2::element_text(
      face = "bold",
      size = 10
    ),
    axis.text.x = ggplot2::element_text(
      angle = 45,
      hjust = 1,
      vjust = 1
    ),
    panel.spacing = grid::unit(1, "lines")
  )

print(figura_resolucion_taxonomica)

# 5.10. Exportación de las tablas de resolución taxonómica
# ------------------------------------------------------------

tablas_resolucion_taxonomica <- list(
  resumen_dominio_16s = resumen_dominio_16s,
  resumen_reino_its = resumen_reino_its,
  resolucion_informativa_16s = resolucion_informativa_16s,
  resolucion_informativa_its = resolucion_informativa_its,
  datos_figura_resolucion_taxonomica = datos_figura_resolucion
)

for (nombre in names(tablas_resolucion_taxonomica)) {
  
  write.csv(
    tablas_resolucion_taxonomica[[nombre]],
    file = file.path(
      "results",
      paste0(nombre, ".csv")
    ),
    row.names = FALSE
  )
}


# 5.11. Exportación de la figura de resolución taxonómica
# ------------------------------------------------------------

# PDF vectorial
ggplot2::ggsave(
  filename = "results/figures/resolucion_taxonomica.pdf",
  plot = figura_resolucion_taxonomica,
  device = grDevices::cairo_pdf,
  width = 24,
  height = 20,
  units = "cm",
  bg = "white"
)

# PNG de alta resolución
ggplot2::ggsave(
  filename = "results/figures/resolucion_taxonomica.png",
  plot = figura_resolucion_taxonomica,
  width = 24,
  height = 20,
  units = "cm",
  dpi = 600,
  bg = "white"
)


# 5.12. Comprobación de los archivos exportados
# ------------------------------------------------------------

archivos_resolucion_taxonomica <- c(
  file.path(
    "results",
    paste0(
      names(tablas_resolucion_taxonomica),
      ".csv"
    )
  ),
  "results/figures/resolucion_taxonomica.pdf",
  "results/figures/resolucion_taxonomica.png"
)

stopifnot(
  all(file.exists(archivos_resolucion_taxonomica)),
  all(file.info(archivos_resolucion_taxonomica)$size > 0)
)

print(
  setNames(
    file.exists(archivos_resolucion_taxonomica),
    basename(archivos_resolucion_taxonomica)
  )
)

# ============================================================
# 6. SELECCIÓN DE LAS COMUNIDADES PROCARIOTAS Y FÚNGICAS
# ============================================================

# 6.1. Definición de los criterios de selección taxonómica
# ------------------------------------------------------------

seleccion_taxonomica_16s <- with(
  taxonomia_16s_niveles,
  Dominio %in% c("Bacteria", "Archaea") &
    !taxonomia_16s_organelos
)

seleccion_taxonomica_its <- with(
  taxonomia_its_niveles,
  Reino %in% "Fungi"
)


# 6.2. Selección de las matrices de abundancia
# ------------------------------------------------------------

asv_16s_composicion <- asv_16s_soil_filtrado[
  seleccion_taxonomica_16s,
  , drop = FALSE
]

asv_its_composicion <- asv_its_soil_filtrado[
  seleccion_taxonomica_its,
  , drop = FALSE
]


# 6.3. Selección de las tablas taxonómicas
# ------------------------------------------------------------

taxonomia_16s_composicion <- taxonomia_16s_niveles[
  seleccion_taxonomica_16s,
  , drop = FALSE
]

taxonomia_its_composicion <- taxonomia_its_niveles[
  seleccion_taxonomica_its,
  , drop = FALSE
]


# 6.4. Comprobaciones de integridad
# ------------------------------------------------------------

stopifnot(
  identical(
    rownames(asv_16s_composicion),
    taxonomia_16s_composicion$`Feature ID`
  ),
  identical(
    rownames(asv_its_composicion),
    taxonomia_its_composicion$`Feature ID`
  ),
  identical(
    colnames(asv_16s_composicion),
    ids_soil
  ),
  identical(
    colnames(asv_its_composicion),
    ids_soil
  ),
  all(colSums(asv_16s_composicion) > 0),
  all(colSums(asv_its_composicion) > 0),
  all(
    taxonomia_16s_composicion$Dominio %in%
      c("Bacteria", "Archaea")
  ),
  all(taxonomia_its_composicion$Reino == "Fungi"),
  sum(taxonomia_16s_composicion$Dominio == "Archaea") ==
    sum(taxonomia_16s_niveles$Dominio == "Archaea",
        na.rm = TRUE)
)


# 6.5. Resumen del filtrado taxonómico
# ------------------------------------------------------------

resumen_filtrado_taxonomico <- data.frame(
  marcador = c("16S", "ITS"),
  ASV_originales = c(
    nrow(asv_16s_soil_filtrado),
    nrow(asv_its_soil_filtrado)
  ),
  ASV_conservadas = c(
    nrow(asv_16s_composicion),
    nrow(asv_its_composicion)
  ),
  ASV_excluidas = c(
    sum(!seleccion_taxonomica_16s),
    sum(!seleccion_taxonomica_its)
  ),
  lecturas_originales = c(
    sum(asv_16s_soil_filtrado),
    sum(asv_its_soil_filtrado)
  ),
  lecturas_conservadas = c(
    sum(asv_16s_composicion),
    sum(asv_its_composicion)
  )
)

resumen_filtrado_taxonomico$lecturas_excluidas <- with(
  resumen_filtrado_taxonomico,
  lecturas_originales - lecturas_conservadas
)

resumen_filtrado_taxonomico$porcentaje_lecturas_excluidas <- with(
  resumen_filtrado_taxonomico,
  lecturas_excluidas / lecturas_originales * 100
)

print(resumen_filtrado_taxonomico)

# ============================================================
# 7. EVALUACIÓN DEL IMPACTO DEL FILTRADO TAXONÓMICO
# ============================================================

# 7.1. Cuantificación de las lecturas excluidas por muestra
# ------------------------------------------------------------

impacto_filtrado_taxonomico <- data.frame(
  muestra = ids_soil,
  lecturas_originales_16S = colSums(asv_16s_soil_filtrado),
  lecturas_conservadas_16S = colSums(asv_16s_composicion),
  lecturas_originales_ITS = colSums(asv_its_soil_filtrado),
  lecturas_conservadas_ITS = colSums(asv_its_composicion)
)

impacto_filtrado_taxonomico$excluidas_16S <- with(
  impacto_filtrado_taxonomico,
  lecturas_originales_16S - lecturas_conservadas_16S
)

impacto_filtrado_taxonomico$excluidas_ITS <- with(
  impacto_filtrado_taxonomico,
  lecturas_originales_ITS - lecturas_conservadas_ITS
)

impacto_filtrado_taxonomico$porcentaje_excluido_16S <- with(
  impacto_filtrado_taxonomico,
  excluidas_16S / lecturas_originales_16S * 100
)

impacto_filtrado_taxonomico$porcentaje_excluido_ITS <- with(
  impacto_filtrado_taxonomico,
  excluidas_ITS / lecturas_originales_ITS * 100
)


# 7.2. Comprobaciones de integridad
# ------------------------------------------------------------

stopifnot(
  nrow(impacto_filtrado_taxonomico) == length(ids_soil),
  identical(
    impacto_filtrado_taxonomico$muestra,
    ids_soil
  ),
  all(impacto_filtrado_taxonomico$excluidas_16S >= 0),
  all(impacto_filtrado_taxonomico$excluidas_ITS >= 0),
  sum(impacto_filtrado_taxonomico$excluidas_16S) ==
    resumen_filtrado_taxonomico$lecturas_excluidas[1],
  sum(impacto_filtrado_taxonomico$excluidas_ITS) ==
    resumen_filtrado_taxonomico$lecturas_excluidas[2]
)


# 7.3. Resumen descriptivo del impacto del filtrado
# ------------------------------------------------------------

resumen_impacto_filtrado <- summary(
  impacto_filtrado_taxonomico[, c(
    "porcentaje_excluido_16S",
    "porcentaje_excluido_ITS"
  )]
)

print(resumen_impacto_filtrado)


# 7.4. Identificación de las muestras más afectadas
# ------------------------------------------------------------

muestras_mas_afectadas_its <- head(
  impacto_filtrado_taxonomico[
    order(
      impacto_filtrado_taxonomico$porcentaje_excluido_ITS,
      decreasing = TRUE
    ),
    c(
      "muestra",
      "lecturas_originales_ITS",
      "lecturas_conservadas_ITS",
      "excluidas_ITS",
      "porcentaje_excluido_ITS"
    )
  ],
  5
)

print(muestras_mas_afectadas_its)


# 7.5. Profundidad de secuenciación tras el filtrado
# ------------------------------------------------------------

resumir_profundidad_composicion <- function(
    abundancias, marcador, umbral_referencia) {
  
  profundidad <- colSums(abundancias)
  
  data.frame(
    marcador = marcador,
    muestras = ncol(abundancias),
    lecturas_totales = sum(profundidad),
    profundidad_minima = min(profundidad),
    profundidad_media = mean(profundidad),
    profundidad_maxima = max(profundidad),
    umbral_referencia = umbral_referencia,
    muestras_bajo_umbral = sum(
      profundidad < umbral_referencia
    )
  )
}

profundidad_composicion <- rbind(
  resumir_profundidad_composicion(
    asv_16s_composicion, "16S", 5000
  ),
  resumir_profundidad_composicion(
    asv_its_composicion, "ITS", 7000
  )
)

print(profundidad_composicion)

# 7.6. Preparación de los datos para la figura de impacto
# ------------------------------------------------------------

datos_figura_impacto_filtrado <- rbind(
  data.frame(
    muestra = impacto_filtrado_taxonomico$muestra,
    marcador = "16S",
    porcentaje = impacto_filtrado_taxonomico$
      porcentaje_excluido_16S
  ),
  data.frame(
    muestra = impacto_filtrado_taxonomico$muestra,
    marcador = "ITS",
    porcentaje = impacto_filtrado_taxonomico$
      porcentaje_excluido_ITS
  )
)

# Ordenar las muestras dentro de cada marcador
datos_figura_impacto_filtrado <- do.call(
  rbind,
  lapply(
    split(
      datos_figura_impacto_filtrado,
      datos_figura_impacto_filtrado$marcador
    ),
    function(x) {
      
      x <- x[order(
        x$porcentaje,
        decreasing = TRUE
      ), ]
      
      x$posicion <- seq_len(nrow(x))
      
      x
    }
  )
)

# Identificar la muestra más afectada de cada marcador
datos_figura_impacto_filtrado$etiqueta <- with(
  datos_figura_impacto_filtrado,
  ifelse(
    posicion == 1,
    paste0(
      muestra, "\n",
      sprintf("%.3f", porcentaje), " %"
    ),
    ""
  )
)

datos_figura_impacto_filtrado$panel <- factor(
  datos_figura_impacto_filtrado$marcador,
  levels = c("16S", "ITS"),
  labels = c(
    "A. Comunidades procariotas (16S)",
    "B. Comunidades fúngicas (ITS)"
  )
)


# 7.7. Generación de la figura de impacto del filtrado
# ------------------------------------------------------------

figura_impacto_filtrado_taxonomico <- ggplot2::ggplot(
  datos_figura_impacto_filtrado,
  ggplot2::aes(
    x = posicion,
    y = porcentaje,
    colour = marcador
  )
) +
  ggplot2::geom_segment(
    ggplot2::aes(
      xend = posicion,
      y = 0,
      yend = porcentaje
    ),
    linewidth = 0.4,
    alpha = 0.6
  ) +
  ggplot2::geom_point(
    size = 1.8
  ) +
  ggplot2::geom_text(
    ggplot2::aes(label = etiqueta),
    hjust = -0.15,
    vjust = 0.5,
    size = 3.3,
    colour = "grey20"
  ) +
  ggplot2::facet_wrap(
    ~ panel,
    ncol = 1,
    scales = "free_y"
  ) +
  ggplot2::scale_colour_manual(
    values = c(
      "16S" = "#0072B2",
      "ITS" = "#009E73"
    )
  ) +
  ggplot2::scale_x_continuous(
    breaks = c(1, 10, 20, 30, 40, 50, 60, 74)
  ) +
  ggplot2::scale_y_continuous(
    expand = ggplot2::expansion(
      mult = c(0.03, 0.15)
    )
  ) +
  ggplot2::labs(
    x = "Muestras ordenadas por porcentaje de exclusión",
    y = "Lecturas excluidas (%)",
    caption = "Los paneles presentan escalas verticales independientes."
  ) +
  ggplot2::theme_bw(base_size = 11) +
  ggplot2::theme(
    legend.position = "none",
    panel.grid.major.x = ggplot2::element_blank(),
    panel.grid.minor = ggplot2::element_blank(),
    strip.background = ggplot2::element_rect(
      fill = "grey95"
    ),
    strip.text = ggplot2::element_text(
      face = "bold",
      size = 10
    ),
    plot.caption = ggplot2::element_text(
      size = 9,
      colour = "grey40",
      hjust = 0
    ),
    panel.spacing = grid::unit(1, "lines")
  )

print(figura_impacto_filtrado_taxonomico)

# 7.8. Exportación de las tablas del filtrado taxonómico
# ------------------------------------------------------------

tablas_filtrado_taxonomico <- list(
  resumen_filtrado_taxonomico = resumen_filtrado_taxonomico,
  impacto_filtrado_taxonomico = impacto_filtrado_taxonomico,
  muestras_mas_afectadas_its = muestras_mas_afectadas_its,
  profundidad_composicion = profundidad_composicion,
  datos_figura_impacto_filtrado = datos_figura_impacto_filtrado
)

for (nombre in names(tablas_filtrado_taxonomico)) {
  
  write.csv(
    tablas_filtrado_taxonomico[[nombre]],
    file = file.path(
      "results",
      paste0(nombre, ".csv")
    ),
    row.names = FALSE
  )
}


# 7.9. Exportación de la figura de impacto del filtrado
# ------------------------------------------------------------

# PDF vectorial
ggplot2::ggsave(
  filename = "results/figures/impacto_filtrado_taxonomico.pdf",
  plot = figura_impacto_filtrado_taxonomico,
  device = grDevices::cairo_pdf,
  width = 24,
  height = 20,
  units = "cm",
  bg = "white"
)

# PNG de alta resolución
ggplot2::ggsave(
  filename = "results/figures/impacto_filtrado_taxonomico.png",
  plot = figura_impacto_filtrado_taxonomico,
  width = 24,
  height = 20,
  units = "cm",
  dpi = 600,
  bg = "white"
)


# 7.10. Comprobación de los archivos exportados
# ------------------------------------------------------------

archivos_filtrado_taxonomico <- c(
  file.path(
    "results",
    paste0(
      names(tablas_filtrado_taxonomico),
      ".csv"
    )
  ),
  "results/figures/impacto_filtrado_taxonomico.pdf",
  "results/figures/impacto_filtrado_taxonomico.png"
)

stopifnot(
  all(file.exists(archivos_filtrado_taxonomico)),
  all(file.info(archivos_filtrado_taxonomico)$size > 0)
)

print(
  setNames(
    file.exists(archivos_filtrado_taxonomico),
    basename(archivos_filtrado_taxonomico)
  )
)

# ============================================================
# 8. CARACTERIZACIÓN DE LAS ASVs EXCLUIDAS
# ============================================================

# 8.1. Función para caracterizar las ASVs excluidas
# ------------------------------------------------------------

resumir_asv_excluidas <- function(
    abundancias, taxonomia, seleccion, metrica) {
  
  stopifnot(
    identical(
      rownames(abundancias),
      taxonomia$`Feature ID`
    ),
    length(seleccion) == nrow(abundancias),
    !anyNA(seleccion)
  )
  
  abundancias_excluidas <- abundancias[
    !seleccion, , drop = FALSE
  ]
  
  resultado <- data.frame(
    ASV = rownames(abundancias_excluidas),
    Taxon = taxonomia$Taxon[!seleccion],
    metrica_asignacion = metrica,
    valor_asignacion = taxonomia[[metrica]][!seleccion],
    lecturas_totales = rowSums(abundancias_excluidas),
    n_muestras = rowSums(abundancias_excluidas > 0),
    prevalencia = rowMeans(
      abundancias_excluidas > 0
    ) * 100
  )
  
  resultado <- resultado[
    order(
      resultado$lecturas_totales,
      decreasing = TRUE
    ),
    , drop = FALSE
  ]
  
  rownames(resultado) <- NULL
  
  stopifnot(
    nrow(resultado) == sum(!seleccion),
    sum(resultado$lecturas_totales) ==
      sum(abundancias_excluidas)
  )
  
  resultado
}


# 8.2. Caracterización de las ASVs excluidas de 16S
# ------------------------------------------------------------

resumen_asv_excluidas_16s <- resumir_asv_excluidas(
  abundancias = asv_16s_soil_filtrado,
  taxonomia = taxonomia_16s_niveles,
  seleccion = seleccion_taxonomica_16s,
  metrica = "Confidence"
)

print(resumen_asv_excluidas_16s)


# 8.3. Caracterización de las ASVs excluidas de ITS
# ------------------------------------------------------------

resumen_asv_excluidas_its <- resumir_asv_excluidas(
  abundancias = asv_its_soil_filtrado,
  taxonomia = taxonomia_its_niveles,
  seleccion = seleccion_taxonomica_its,
  metrica = "Consensus"
)

print(resumen_asv_excluidas_its)


# 8.4. Comprobación de las lecturas excluidas
# ------------------------------------------------------------

resumen_asv_excluidas <- rbind(
  procariotas = c(
    ASV = nrow(resumen_asv_excluidas_16s),
    lecturas = sum(
      resumen_asv_excluidas_16s$lecturas_totales
    )
  ),
  hongos = c(
    ASV = nrow(resumen_asv_excluidas_its),
    lecturas = sum(
      resumen_asv_excluidas_its$lecturas_totales
    )
  )
)

print(resumen_asv_excluidas)

# 8.5. Identificación de la ASV excluida dominante en ITS
# ------------------------------------------------------------

asv_dominante_excluida_its <- resumen_asv_excluidas_its$ASV[1]

lecturas_asv_dominante_its <- as.numeric(
  asv_its_soil_filtrado[
    asv_dominante_excluida_its, 
  ]
)

presencia_asv_dominante_its <- data.frame(
  muestra = colnames(asv_its_soil_filtrado),
  lecturas_ASV = lecturas_asv_dominante_its,
  lecturas_totales = colSums(asv_its_soil_filtrado)
)

presencia_asv_dominante_its$abundancia_relativa <- with(
  presencia_asv_dominante_its,
  lecturas_ASV / lecturas_totales * 100
)

presencia_asv_dominante_its <- subset(
  presencia_asv_dominante_its,
  lecturas_ASV > 0
)

rownames(presencia_asv_dominante_its) <- NULL

print(presencia_asv_dominante_its)


# 8.6. Integración de los metadatos de las muestras
# ------------------------------------------------------------

variables_asv_excluida <- c(
  "Code",
  "Owner_id",
  "Greenhouse_id",
  "Solarization_time",
  "Crop_residues",
  "Crop",
  "Sand_mulching",
  "Manure_or_compost",
  "Where_Organic_fertilizers",
  "How_organic_fertilizers",
  "Texture",
  "pH",
  "EC",
  "TOC",
  "TN"
)

metadatos_asv_dominante_its <- as.data.frame(
  soil[
    match(
      presencia_asv_dominante_its$muestra,
      soil$Code
    ),
    variables_asv_excluida
  ]
)

stopifnot(
  identical(
    as.character(metadatos_asv_dominante_its$Code),
    presencia_asv_dominante_its$muestra
  ),
  sum(presencia_asv_dominante_its$lecturas_ASV) ==
    resumen_asv_excluidas_its$lecturas_totales[1],
  nrow(presencia_asv_dominante_its) ==
    resumen_asv_excluidas_its$n_muestras[1]
)

caracterizacion_asv_dominante_its <- cbind(
  presencia_asv_dominante_its,
  metadatos_asv_dominante_its[
    , setdiff(variables_asv_excluida, "Code"),
    drop = FALSE
  ]
)

print(caracterizacion_asv_dominante_its)

# 8.7. Exportación de las tablas de ASVs excluidas
# ------------------------------------------------------------

tablas_asv_excluidas <- list(
  resumen_asv_excluidas_16s = resumen_asv_excluidas_16s,
  resumen_asv_excluidas_its = resumen_asv_excluidas_its,
  presencia_asv_dominante_its = presencia_asv_dominante_its,
  caracterizacion_asv_dominante_its =
    caracterizacion_asv_dominante_its
)

for (nombre in names(tablas_asv_excluidas)) {
  
  write.csv(
    tablas_asv_excluidas[[nombre]],
    file = file.path(
      "results",
      paste0(nombre, ".csv")
    ),
    row.names = FALSE
  )
}


# 8.8. Comprobación de los archivos exportados
# ------------------------------------------------------------

archivos_asv_excluidas <- file.path(
  "results",
  paste0(
    names(tablas_asv_excluidas),
    ".csv"
  )
)

stopifnot(
  all(file.exists(archivos_asv_excluidas)),
  all(file.info(archivos_asv_excluidas)$size > 0)
)

print(
  setNames(
    file.exists(archivos_asv_excluidas),
    basename(archivos_asv_excluidas)
  )
)

# ============================================================
# 9. AGREGACIÓN POR NIVELES TAXONÓMICOS
# ============================================================

# 9.1. Función para generar etiquetas taxonómicas
# ------------------------------------------------------------

generar_etiquetas_taxonomicas <- function(tabla, nivel) {
  
  niveles <- names(tabla)[4:10]
  
  stopifnot(nivel %in% niveles)
  
  posicion <- match(nivel, niveles)
  
  es_informativa <- function(x) {
    !is.na(x) & nzchar(x) & !grepl(
      patron_taxonomia_ambigua,
      x,
      ignore.case = TRUE
    )
  }
  
  etiquetas <- vapply(
    seq_len(nrow(tabla)),
    function(i) {
      
      valor <- tabla[[nivel]][i]
      
      if (es_informativa(valor)) {
        return(valor)
      }
      
      if (posicion > 1) {
        
        for (j in seq.int(posicion - 1, 1)) {
          
          superior <- tabla[[niveles[j]]][i]
          
          if (es_informativa(superior)) {
            
            return(
              paste0(
                "No_clasificado_en_", nivel,
                " (", niveles[j], ": ",
                superior, ")"
              )
            )
          }
        }
      }
      
      paste0("No_clasificado_en_", nivel)
    },
    FUN.VALUE = character(1)
  )
  
  stopifnot(
    length(etiquetas) == nrow(tabla),
    !anyNA(etiquetas),
    all(nzchar(etiquetas))
  )
  
  etiquetas
}


# 9.2. Generación de etiquetas a nivel de filo
# ------------------------------------------------------------

etiquetas_filo_16s <- generar_etiquetas_taxonomicas(
  taxonomia_16s_composicion,
  nivel = "Filo"
)

etiquetas_filo_its <- generar_etiquetas_taxonomicas(
  taxonomia_its_composicion,
  nivel = "Filo"
)

print(table(etiquetas_filo_16s))

print(table(etiquetas_filo_its))

# 9.3. Comprobación de coincidencias taxonómicas
# ------------------------------------------------------------

comprobar_coincidencias_taxonomicas <- function(
    tabla, etiquetas, nivel) {
  
  niveles <- names(tabla)[4:10]
  
  stopifnot(
    nivel %in% niveles,
    length(etiquetas) == nrow(tabla),
    !anyNA(etiquetas)
  )
  
  posicion <- match(nivel, niveles)
  
  correspondencias <- unique(
    data.frame(
      etiqueta = etiquetas,
      tabla[, niveles[seq_len(posicion)], drop = FALSE],
      stringsAsFactors = FALSE
    )
  )
  
  coincidencias <- correspondencias[
    duplicated(correspondencias$etiqueta) |
      duplicated(
        correspondencias$etiqueta,
        fromLast = TRUE
      ),
    , drop = FALSE
  ]
  
  coincidencias[
    order(coincidencias$etiqueta),
    , drop = FALSE
  ]
}


# Comprobación a nivel de filo en 16S
coincidencias_filo_16s <- comprobar_coincidencias_taxonomicas(
  taxonomia_16s_composicion,
  etiquetas_filo_16s,
  "Filo"
)

print(coincidencias_filo_16s)


# Comprobación a nivel de filo en ITS
coincidencias_filo_its <- comprobar_coincidencias_taxonomicas(
  taxonomia_its_composicion,
  etiquetas_filo_its,
  "Filo"
)

print(coincidencias_filo_its)

# 9.4. Función para agregar abundancias por taxón
# ------------------------------------------------------------

agregar_abundancias_taxonomicas <- function(
    abundancias, etiquetas) {
  
  stopifnot(
    length(etiquetas) == nrow(abundancias),
    !anyNA(etiquetas),
    all(nzchar(etiquetas))
  )
  
  resultado <- rowsum(
    as.matrix(abundancias),
    group = etiquetas,
    reorder = TRUE
  )
  
  stopifnot(
    identical(
      colnames(resultado),
      colnames(abundancias)
    ),
    nrow(resultado) == length(unique(etiquetas)),
    all(
      colSums(resultado) == colSums(abundancias)
    ),
    sum(resultado) == sum(abundancias),
    all(resultado >= 0),
    !anyNA(resultado)
  )
  
  resultado
}


# 9.5. Agregación de las abundancias a nivel de filo
# ------------------------------------------------------------

abundancia_filo_16s <- agregar_abundancias_taxonomicas(
  asv_16s_composicion,
  etiquetas_filo_16s
)

abundancia_filo_its <- agregar_abundancias_taxonomicas(
  asv_its_composicion,
  etiquetas_filo_its
)


# 9.6. Comprobación de las matrices agregadas
# ------------------------------------------------------------

resumen_agregacion_filo <- data.frame(
  marcador = c("16S", "ITS"),
  categorias_taxonomicas = c(
    nrow(abundancia_filo_16s),
    nrow(abundancia_filo_its)
  ),
  muestras = c(
    ncol(abundancia_filo_16s),
    ncol(abundancia_filo_its)
  ),
  lecturas_totales = c(
    sum(abundancia_filo_16s),
    sum(abundancia_filo_its)
  ),
  conservacion_lecturas = c(
    all(
      colSums(abundancia_filo_16s) ==
        colSums(asv_16s_composicion)
    ),
    all(
      colSums(abundancia_filo_its) ==
        colSums(asv_its_composicion)
    )
  )
)

print(resumen_agregacion_filo)

# 9.7. Función para calcular abundancias relativas
# ------------------------------------------------------------

calcular_abundancia_relativa <- function(abundancias) {
  
  abundancias <- as.matrix(abundancias)
  
  profundidad <- colSums(abundancias)
  
  stopifnot(
    !anyNA(abundancias),
    all(abundancias >= 0),
    all(profundidad > 0)
  )
  
  resultado <- sweep(
    abundancias,
    MARGIN = 2,
    STATS = profundidad,
    FUN = "/"
  ) * 100
  
  stopifnot(
    identical(dim(resultado), dim(abundancias)),
    identical(dimnames(resultado), dimnames(abundancias)),
    all(abs(colSums(resultado) - 100) < 1e-8),
    all(resultado >= 0),
    all(resultado <= 100),
    !anyNA(resultado)
  )
  
  resultado
}


# 9.8. Abundancias relativas a nivel de filo
# ------------------------------------------------------------

abundancia_relativa_filo_16s <- calcular_abundancia_relativa(
  abundancia_filo_16s
)

abundancia_relativa_filo_its <- calcular_abundancia_relativa(
  abundancia_filo_its
)


# 9.9. Comprobación de las matrices de abundancia relativa
# ------------------------------------------------------------

print(
  rbind(
    procariotas = dim(abundancia_relativa_filo_16s),
    hongos = dim(abundancia_relativa_filo_its)
  )
)

print(
  rbind(
    procariotas = range(
      colSums(abundancia_relativa_filo_16s)
    ),
    hongos = range(
      colSums(abundancia_relativa_filo_its)
    )
  )
)

# 9.10. Función para resumir la composición taxonómica
# ------------------------------------------------------------

resumir_composicion_taxonomica <- function(abundancias) {
  
  abundancias <- as.matrix(abundancias)
  
  stopifnot(
    !anyNA(abundancias),
    all(abundancias >= 0),
    all(abs(colSums(abundancias) - 100) < 1e-8)
  )
  
  resultado <- data.frame(
    taxon = rownames(abundancias),
    media = rowMeans(abundancias),
    mediana = apply(abundancias, 1, median),
    desviacion_estandar = apply(abundancias, 1, sd),
    minimo = apply(abundancias, 1, min),
    maximo = apply(abundancias, 1, max),
    n_muestras = rowSums(abundancias > 0),
    prevalencia = rowMeans(abundancias > 0) * 100
  )
  
  resultado <- resultado[
    order(resultado$media, decreasing = TRUE),
    , drop = FALSE
  ]
  
  rownames(resultado) <- NULL
  
  stopifnot(
    nrow(resultado) == nrow(abundancias),
    abs(sum(resultado$media) - 100) < 1e-8,
    all(resultado$prevalencia >= 0),
    all(resultado$prevalencia <= 100),
    all(resultado$n_muestras <= ncol(abundancias))
  )
  
  resultado
}


# 9.11. Estadísticos descriptivos a nivel de filo
# ------------------------------------------------------------

resumen_filo_16s <- resumir_composicion_taxonomica(
  abundancia_relativa_filo_16s
)

resumen_filo_its <- resumir_composicion_taxonomica(
  abundancia_relativa_filo_its
)

print(head(resumen_filo_16s, 15))

print(resumen_filo_its)

# ============================================================
# 10. COMPOSICIÓN TAXONÓMICA GLOBAL POR FILO
# ============================================================

# 10.1. Preparación de los datos para la figura
# ------------------------------------------------------------

umbral_visualizacion_filo <- 1

preparar_composicion_global <- function(
    resumen, marcador, umbral = 1) {
  
  conservar <- resumen$media >= umbral |
    grepl("^No_clasificado_en_", resumen$taxon)
  
  resultado <- data.frame(
    taxon = resumen$taxon[conservar],
    media = resumen$media[conservar]
  )
  
  if (any(!conservar)) {
    
    resultado <- rbind(
      resultado,
      data.frame(
        taxon = "Otros filos",
        media = sum(resumen$media[!conservar])
      )
    )
  }
  
  resultado$marcador <- marcador
  
  stopifnot(
    abs(sum(resultado$media) - 100) < 1e-8
  )
  
  resultado
}

datos_figura_composicion_global <- rbind(
  preparar_composicion_global(
    resumen_filo_16s,
    "A. Procariotas (16S)",
    umbral_visualizacion_filo
  ),
  preparar_composicion_global(
    resumen_filo_its,
    "B. Hongos (ITS)",
    umbral_visualizacion_filo
  )
)


# Simplificación de las etiquetas para la figura

datos_figura_composicion_global$taxon <- sub(
  "No_clasificado_en_Filo \\(Dominio: Bacteria\\)",
  "Bacteria sin filo asignado",
  datos_figura_composicion_global$taxon
)

datos_figura_composicion_global$taxon <- sub(
  "No_clasificado_en_Filo \\(Dominio: Archaea\\)",
  "Archaea sin filo asignado",
  datos_figura_composicion_global$taxon
)

datos_figura_composicion_global$taxon <- sub(
  "No_clasificado_en_Filo \\(Reino: Fungi\\)",
  "Fungi sin filo asignado",
  datos_figura_composicion_global$taxon
)


# Ordenación independiente dentro de cada panel

datos_figura_composicion_global <- 
  datos_figura_composicion_global[
    order(
      datos_figura_composicion_global$marcador,
      -datos_figura_composicion_global$media
    ),
  ]

datos_figura_composicion_global$etiqueta <- paste(
  datos_figura_composicion_global$taxon,
  datos_figura_composicion_global$marcador,
  sep = "___"
)

datos_figura_composicion_global$etiqueta <- factor(
  datos_figura_composicion_global$etiqueta,
  levels = rev(
    unique(datos_figura_composicion_global$etiqueta)
  )
)


# 10.2. Figura de composición taxonómica global
# ------------------------------------------------------------

figura_composicion_global_filo <- ggplot2::ggplot(
  datos_figura_composicion_global,
  ggplot2::aes(
    x = media,
    y = etiqueta,
    fill = marcador
  )
) +
  ggplot2::geom_col(
    width = 0.75
  ) +
  ggplot2::geom_text(
    ggplot2::aes(
      label = sprintf("%.2f %%", media)
    ),
    hjust = -0.15,
    size = 3
  ) +
  ggplot2::facet_wrap(
    ~ marcador,
    ncol = 1,
    scales = "free",
    space = "free_y"
  ) +
  ggplot2::scale_y_discrete(
    labels = function(x) sub("___.*$", "", x)
  ) +
  ggplot2::scale_x_continuous(
    expand = ggplot2::expansion(
      mult = c(0, 0.20)
    )
  ) +
  ggplot2::scale_fill_manual(
    values = c(
      "A. Procariotas (16S)" = "#0072B2",
      "B. Hongos (ITS)" = "#009E73"
    )
  ) +
  ggplot2::labs(
    x = "Abundancia relativa media (%)",
    y = NULL,
    caption = paste(
      "Media de 74 muestras de suelo por marcador.",
      "Los filos con abundancia media inferior al 1 %",
      "se agrupan en Otros filos.",
      "Se conservan las categorías sin filo asignado.",
      "Escalas independientes entre paneles.",
      sep = "\n"
    )
  ) +
  ggplot2::theme_bw(base_size = 11) +
  ggplot2::theme(
    legend.position = "none",
    panel.grid.major.y = ggplot2::element_blank(),
    panel.grid.minor = ggplot2::element_blank(),
    strip.background = ggplot2::element_rect(
      fill = "grey95"
    ),
    strip.text = ggplot2::element_text(
      face = "bold"
    ),
    plot.caption = ggplot2::element_text(
      hjust = 0,
      size = 9
    )
  )

print(figura_composicion_global_filo)

# 10.3. Exportación de los resultados de composición por filo
# ------------------------------------------------------------

tablas_composicion_filo <- list(
  resumen_agregacion_filo = resumen_agregacion_filo,
  abundancia_filo_16s = abundancia_filo_16s,
  abundancia_filo_its = abundancia_filo_its,
  abundancia_relativa_filo_16s = abundancia_relativa_filo_16s,
  abundancia_relativa_filo_its = abundancia_relativa_filo_its,
  resumen_filo_16s = resumen_filo_16s,
  resumen_filo_its = resumen_filo_its,
  datos_figura_composicion_global = datos_figura_composicion_global
)

for (nombre in names(tablas_composicion_filo)) {
  
  tabla <- tablas_composicion_filo[[nombre]]
  
  if (is.matrix(tabla)) {
    
    tabla <- data.frame(
      taxon = rownames(tabla),
      tabla,
      check.names = FALSE
    )
  }
  
  write.csv(
    tabla,
    file = file.path(
      "results",
      paste0(nombre, ".csv")
    ),
    row.names = FALSE
  )
}


# Exportación de la figura en PDF

ggplot2::ggsave(
  filename = "results/figures/composicion_global_filo.pdf",
  plot = figura_composicion_global_filo,
  device = grDevices::cairo_pdf,
  width = 24,
  height = 24,
  units = "cm",
  bg = "white"
)


# Exportación de la figura en PNG

ggplot2::ggsave(
  filename = "results/figures/composicion_global_filo.png",
  plot = figura_composicion_global_filo,
  width = 24,
  height = 24,
  units = "cm",
  dpi = 600,
  bg = "white"
)


# 10.4. Comprobación de los archivos exportados
# ------------------------------------------------------------

archivos_composicion_filo <- c(
  file.path(
    "results",
    paste0(names(tablas_composicion_filo), ".csv")
  ),
  "results/figures/composicion_global_filo.pdf",
  "results/figures/composicion_global_filo.png"
)

stopifnot(
  all(file.exists(archivos_composicion_filo)),
  all(file.info(archivos_composicion_filo)$size > 0)
)

print(
  setNames(
    file.exists(archivos_composicion_filo),
    basename(archivos_composicion_filo)
  )
)

# ============================================================
# 11. DISTRIBUCIÓN Y VARIABILIDAD TAXONÓMICA POR FILO
# ============================================================

# 11.1. Preparación de los datos en formato largo
# ------------------------------------------------------------

preparar_distribucion_taxonomica <- function(
    abundancias, resumen, marcador, n_taxones) {
  
  taxones <- head(resumen$taxon, n_taxones)
  
  stopifnot(
    all(taxones %in% rownames(abundancias))
  )
  
  matriz <- abundancias[taxones, , drop = FALSE]
  
  resultado <- data.frame(
    taxon = rep(
      rownames(matriz),
      times = ncol(matriz)
    ),
    muestra = rep(
      colnames(matriz),
      each = nrow(matriz)
    ),
    abundancia_relativa = as.vector(matriz),
    marcador = marcador,
    stringsAsFactors = FALSE
  )
  
  stopifnot(
    nrow(resultado) == length(taxones) * ncol(matriz),
    !anyNA(resultado),
    all(resultado$abundancia_relativa >= 0),
    all(resultado$abundancia_relativa <= 100),
    !anyDuplicated(resultado[, c("taxon", "muestra")])
  )
  
  resultado
}


datos_distribucion_filo_16s <-
  preparar_distribucion_taxonomica(
    abundancia_relativa_filo_16s,
    resumen_filo_16s,
    "16S",
    n_taxones = 10
  )

datos_distribucion_filo_its <-
  preparar_distribucion_taxonomica(
    abundancia_relativa_filo_its,
    resumen_filo_its,
    "ITS",
    n_taxones = nrow(resumen_filo_its)
  )

datos_distribucion_filo <- rbind(
  datos_distribucion_filo_16s,
  datos_distribucion_filo_its
)

print(dim(datos_distribucion_filo))

print(
  table(
    datos_distribucion_filo$taxon,
    datos_distribucion_filo$marcador
  )
)

# 11.2. Preparación de los paneles de distribución
# ------------------------------------------------------------

datos_distribucion_filo$panel <- ifelse(
  datos_distribucion_filo$marcador == "16S",
  "A. Procariotas: categorias dominantes",
  ifelse(
    datos_distribucion_filo$taxon %in%
      c("Ascomycota", "Basidiomycota"),
    "B. Hongos: filos dominantes",
    "C. Hongos: categorias restantes"
  )
)

datos_distribucion_filo$etiqueta <-
  datos_distribucion_filo$taxon

datos_distribucion_filo$etiqueta <- sub(
  "No_clasificado_en_Filo \\(Dominio: Bacteria\\)",
  "Bacteria sin filo asignado",
  datos_distribucion_filo$etiqueta
)

datos_distribucion_filo$etiqueta <- sub(
  "No_clasificado_en_Filo \\(Reino: Fungi\\)",
  "Fungi sin filo asignado",
  datos_distribucion_filo$etiqueta
)

# Ordenación según la abundancia relativa media

orden_taxones <- aggregate(
  abundancia_relativa ~ panel + etiqueta,
  data = datos_distribucion_filo,
  FUN = mean
)

orden_taxones <- orden_taxones[
  order(
    orden_taxones$panel,
    -orden_taxones$abundancia_relativa
  ),
]

datos_distribucion_filo$etiqueta <- factor(
  datos_distribucion_filo$etiqueta,
  levels = rev(orden_taxones$etiqueta)
)


# 11.3. Figura de distribución taxonómica por filo
# ------------------------------------------------------------

figura_distribucion_filo <- ggplot2::ggplot(
  datos_distribucion_filo,
  ggplot2::aes(
    x = abundancia_relativa,
    y = etiqueta,
    fill = marcador,
    colour = marcador
  )
) +
  ggplot2::geom_boxplot(
    width = 0.55,
    alpha = 0.25,
    outlier.shape = NA,
    orientation = "y"
  ) +
  ggplot2::geom_point(
    position = ggplot2::position_jitter(
      width = 0,
      height = 0.13,
      seed = 123
    ),
    size = 1.2,
    alpha = 0.40
  ) +
  ggplot2::facet_wrap(
    ~ panel,
    ncol = 1,
    scales = "free",
    space = "free_y"
  ) +
  ggplot2::scale_fill_manual(
    values = c(
      "16S" = "#0072B2",
      "ITS" = "#009E73"
    )
  ) +
  ggplot2::scale_colour_manual(
    values = c(
      "16S" = "#0072B2",
      "ITS" = "#009E73"
    )
  ) +
  ggplot2::scale_x_continuous(
    expand = ggplot2::expansion(
      mult = c(0.02, 0.05)
    )
  ) +
  ggplot2::labs(
    x = "Abundancia relativa (%)",
    y = NULL,
    caption = paste(
      "Cada punto representa una muestra de suelo",
      "(n = 74 por categoria).",
      "Las cajas representan el rango intercuartil",
      "y la linea central indica la mediana.",
      "Bigotes: hasta 1,5 veces el rango intercuartil.",
      "Se incluyen los valores cero.",
      "Escalas independientes entre paneles.",
      sep = "\n"
    )
  ) +
  ggplot2::theme_bw(base_size = 11) +
  ggplot2::theme(
    legend.position = "none",
    panel.grid.major.y = ggplot2::element_blank(),
    panel.grid.minor = ggplot2::element_blank(),
    strip.background = ggplot2::element_rect(
      fill = "grey95"
    ),
    strip.text = ggplot2::element_text(
      face = "bold"
    ),
    plot.caption = ggplot2::element_text(
      hjust = 0,
      size = 9
    )
  )

print(figura_distribucion_filo)

# 11.4. Exportación de los datos y la figura
# ------------------------------------------------------------

write.csv(
  datos_distribucion_filo,
  file = "results/datos_distribucion_filo.csv",
  row.names = FALSE
)


# Exportación en PDF

ggplot2::ggsave(
  filename = "results/figures/distribucion_filo.pdf",
  plot = figura_distribucion_filo,
  device = grDevices::cairo_pdf,
  width = 24,
  height = 24,
  units = "cm",
  bg = "white"
)


# Exportación en PNG

ggplot2::ggsave(
  filename = "results/figures/distribucion_filo.png",
  plot = figura_distribucion_filo,
  width = 24,
  height = 24,
  units = "cm",
  dpi = 600,
  bg = "white"
)


# 11.5. Comprobación de los archivos exportados
# ------------------------------------------------------------

archivos_distribucion_filo <- c(
  "results/datos_distribucion_filo.csv",
  "results/figures/distribucion_filo.pdf",
  "results/figures/distribucion_filo.png"
)

stopifnot(
  all(file.exists(archivos_distribucion_filo)),
  all(file.info(archivos_distribucion_filo)$size > 0)
)

print(
  setNames(
    file.exists(archivos_distribucion_filo),
    basename(archivos_distribucion_filo)
  )
)

# ============================================================
# 12. RELACIÓN ENTRE ABUNDANCIA RELATIVA Y PREVALENCIA
# ============================================================

# 12.1. Preparación de los datos
# ------------------------------------------------------------

datos_abundancia_prevalencia <- rbind(
  transform(
    resumen_filo_16s,
    marcador = "16S"
  ),
  transform(
    resumen_filo_its,
    marcador = "ITS"
  )
)

rownames(datos_abundancia_prevalencia) <- NULL

stopifnot(
  nrow(datos_abundancia_prevalencia) ==
    nrow(resumen_filo_16s) + nrow(resumen_filo_its),
  !anyNA(datos_abundancia_prevalencia),
  all(datos_abundancia_prevalencia$media > 0),
  all(datos_abundancia_prevalencia$prevalencia > 0),
  all(datos_abundancia_prevalencia$prevalencia <= 100),
  !anyDuplicated(
    datos_abundancia_prevalencia[, c("marcador", "taxon")]
  )
)


# Resumen de los rangos de abundancia y prevalencia

resumen_abundancia_prevalencia <- do.call(
  rbind,
  lapply(
    split(
      datos_abundancia_prevalencia,
      datos_abundancia_prevalencia$marcador
    ),
    function(x) {
      
      data.frame(
        marcador = unique(x$marcador),
        categorias = nrow(x),
        abundancia_media_minima = min(x$media),
        abundancia_media_maxima = max(x$media),
        prevalencia_minima = min(x$prevalencia),
        prevalencia_maxima = max(x$prevalencia),
        categorias_prevalencia_100 = sum(
          x$prevalencia == 100
        )
      )
    }
  )
)

rownames(resumen_abundancia_prevalencia) <- NULL

print(resumen_abundancia_prevalencia)

# 12.2. Figura de abundancia relativa y prevalencia
# ------------------------------------------------------------

datos_abundancia_prevalencia$panel <- ifelse(
  datos_abundancia_prevalencia$marcador == "16S",
  "A. Procariotas (16S)",
  "B. Hongos (ITS)"
)

figura_abundancia_prevalencia <- ggplot2::ggplot(
  datos_abundancia_prevalencia,
  ggplot2::aes(
    x = prevalencia,
    y = media,
    colour = marcador
  )
) +
  
  ggplot2::geom_point(
    size = 2.8,
    alpha = 0.75
  ) +
  ggrepel::geom_text_repel(
    ggplot2::aes(
      label = ifelse(
        taxon %in% c(
          "Proteobacteria",
          "Firmicutes",
          "Crenarchaeota",
          "Ascomycota",
          "Basidiomycota",
          "Olpidiomycota",
          "Mortierellomycota"
        ),
        taxon,
        ""
      )
    ),
    size = 3.2,
    colour = "grey20",
    box.padding = 0.6,
    point.padding = 0.5,
    segment.colour = "grey50",
    segment.size = 0.4,
    min.segment.length = 0,
    max.overlaps = Inf,
    force = 2,
    seed = 123
  )  +
  ggplot2::facet_wrap(
    ~ panel,
    ncol = 2,
    scales = "fixed"
  ) +
  ggplot2::scale_x_continuous(
    breaks = seq(0, 100, by = 25),
    limits = c(0, 100),
    expand = ggplot2::expansion(
      mult = c(0.03, 0.05)
    )
  ) +
  ggplot2::scale_y_log10(
    breaks = 10^seq(-5, 2),
    labels = function(x) {
      vapply(
        x,
        function(valor) {
          format(
            valor,
            scientific = FALSE,
            trim = TRUE,
            decimal.mark = ","
          )
        },
        FUN.VALUE = character(1)
      )
    }
  )  +
  ggplot2::scale_colour_manual(
    values = c(
      "16S" = "#0072B2",
      "ITS" = "#009E73"
    )
  ) +
  ggplot2::labs(
    x = "Prevalencia (%)",
    y = "Abundancia relativa media (%)",
    caption = paste(
      "Cada punto representa una categoria taxonomica",
      "a nivel de filo.",
      "Prevalencia: porcentaje de muestras con deteccion",
      "del taxon (n = 74 por marcador).",
      "Abundancia media calculada incluyendo los ceros.",
      "Escala logaritmica en el eje vertical.",
      "No se aplican filtros de abundancia ni prevalencia.",
      sep = "\n"
    )
  ) +
  ggplot2::theme_bw(base_size = 11) +
  ggplot2::theme(
    legend.position = "none",
    panel.grid.minor = ggplot2::element_blank(),
    strip.background = ggplot2::element_rect(
      fill = "grey95"
    ),
    strip.text = ggplot2::element_text(
      face = "bold"
    ),
    plot.caption = ggplot2::element_text(
      hjust = 0,
      size = 9
    )
  )

print(figura_abundancia_prevalencia)

# 12.3. Exportación de los datos y la figura
# ------------------------------------------------------------

write.csv(
  datos_abundancia_prevalencia,
  file = "results/datos_abundancia_prevalencia.csv",
  row.names = FALSE
)

write.csv(
  resumen_abundancia_prevalencia,
  file = "results/resumen_abundancia_prevalencia.csv",
  row.names = FALSE
)


# Exportación en PDF

ggplot2::ggsave(
  filename = "results/figures/abundancia_prevalencia_filo.pdf",
  plot = figura_abundancia_prevalencia,
  device = grDevices::cairo_pdf,
  width = 24,
  height = 20,
  units = "cm",
  bg = "white"
)


# Exportación en PNG

ggplot2::ggsave(
  filename = "results/figures/abundancia_prevalencia_filo.png",
  plot = figura_abundancia_prevalencia,
  width = 24,
  height = 20,
  units = "cm",
  dpi = 600,
  bg = "white"
)


# 12.4. Comprobación de los archivos exportados
# ------------------------------------------------------------

archivos_abundancia_prevalencia <- c(
  "results/datos_abundancia_prevalencia.csv",
  "results/resumen_abundancia_prevalencia.csv",
  "results/figures/abundancia_prevalencia_filo.pdf",
  "results/figures/abundancia_prevalencia_filo.png"
)

stopifnot(
  all(file.exists(archivos_abundancia_prevalencia)),
  all(file.info(archivos_abundancia_prevalencia)$size > 0)
)

print(
  setNames(
    file.exists(archivos_abundancia_prevalencia),
    basename(archivos_abundancia_prevalencia)
  )
)

# 13.1. Ordenación jerárquica de las muestras
# ------------------------------------------------------------

orden_muestras_composicion <- soil[
  , c("Code", "Owner_id", "Greenhouse_id"),
  drop = FALSE
]

# Normalización de los identificadores de muestra

orden_muestras_composicion$Code <- sub(
  "-(16S|ITS2)$",
  "",
  as.character(orden_muestras_composicion$Code)
)

# Ordenación por propietario, invernadero y muestra

orden_muestras_composicion <- orden_muestras_composicion[
  order(
    orden_muestras_composicion$Owner_id,
    orden_muestras_composicion$Greenhouse_id,
    match(
      orden_muestras_composicion$Code,
      colnames(abundancia_relativa_filo_16s)
    )
  ),
  , drop = FALSE
]

rownames(orden_muestras_composicion) <- NULL


# Comprobaciones de integridad

stopifnot(
  nrow(orden_muestras_composicion) == 74,
  !anyNA(orden_muestras_composicion),
  !anyDuplicated(orden_muestras_composicion$Code),
  setequal(
    orden_muestras_composicion$Code,
    colnames(abundancia_relativa_filo_16s)
  ),
  setequal(
    orden_muestras_composicion$Code,
    colnames(abundancia_relativa_filo_its)
  )
)

print(orden_muestras_composicion)

print(
  c(
    muestras = nrow(orden_muestras_composicion),
    invernaderos = nrow(
      unique(
        orden_muestras_composicion[
          , c("Owner_id", "Greenhouse_id")
        ]
      )
    ),
    propietarios = length(
      unique(orden_muestras_composicion$Owner_id)
    )
  )
)

# 13.2. Preparación de las matrices para barras apiladas
# ------------------------------------------------------------

preparar_matriz_composicion <- function(
    abundancias, resumen, orden_muestras, umbral = 1) {
  
  stopifnot(
    setequal(orden_muestras, colnames(abundancias)),
    !anyDuplicated(orden_muestras),
    setequal(resumen$taxon, rownames(abundancias))
  )
  
  conservar <- resumen$taxon[
    resumen$media >= umbral |
      grepl("^No_clasificado_en_", resumen$taxon)
  ]
  
  restantes <- setdiff(
    rownames(abundancias),
    conservar
  )
  
  resultado <- abundancias[
    conservar,
    orden_muestras,
    drop = FALSE
  ]
  
  if (length(restantes) > 0) {
    
    resultado <- rbind(
      resultado,
      "Otros filos" = colSums(
        abundancias[
          restantes,
          orden_muestras,
          drop = FALSE
        ]
      )
    )
  }
  
  stopifnot(
    identical(colnames(resultado), orden_muestras),
    !anyNA(resultado),
    all(resultado >= 0),
    all(resultado <= 100),
    all(abs(colSums(resultado) - 100) < 1e-8)
  )
  
  resultado
}


# Matriz de composición por muestra: 16S

matriz_composicion_filo_16s <-
  preparar_matriz_composicion(
    abundancia_relativa_filo_16s,
    resumen_filo_16s,
    orden_muestras_composicion$Code,
    umbral = umbral_visualizacion_filo
  )


# Matriz de composición por muestra: ITS

matriz_composicion_filo_its <-
  preparar_matriz_composicion(
    abundancia_relativa_filo_its,
    resumen_filo_its,
    orden_muestras_composicion$Code,
    umbral = umbral_visualizacion_filo
  )


# Comprobación de las dimensiones

print(
  rbind(
    procariotas = dim(matriz_composicion_filo_16s),
    hongos = dim(matriz_composicion_filo_its)
  )
)


# Comprobación de la conservación de porcentajes

print(
  rbind(
    procariotas = range(
      colSums(matriz_composicion_filo_16s)
    ),
    hongos = range(
      colSums(matriz_composicion_filo_its)
    )
  )
)


# Comprobación del orden de las muestras

print(
  identical(
    colnames(matriz_composicion_filo_16s),
    colnames(matriz_composicion_filo_its)
  )
)

# 13.3. Transformación al formato largo
# ------------------------------------------------------------

preparar_datos_composicion_muestras <- function(
    matriz, metadatos, marcador) {
  
  stopifnot(
    identical(colnames(matriz), metadatos$Code)
  )
  
  resultado <- data.frame(
    taxon = rep(
      rownames(matriz),
      times = ncol(matriz)
    ),
    muestra = rep(
      colnames(matriz),
      each = nrow(matriz)
    ),
    abundancia_relativa = as.vector(matriz),
    marcador = marcador,
    stringsAsFactors = FALSE
  )
  
  posiciones <- match(
    resultado$muestra,
    metadatos$Code
  )
  
  resultado$Owner_id <-
    metadatos$Owner_id[posiciones]
  
  resultado$Greenhouse_id <-
    metadatos$Greenhouse_id[posiciones]
  
  resultado$muestra <- factor(
    resultado$muestra,
    levels = metadatos$Code
  )
  
  resultado$taxon <- factor(
    resultado$taxon,
    levels = rownames(matriz)
  )
  
  sumas <- tapply(
    resultado$abundancia_relativa,
    resultado$muestra,
    sum
  )
  
  stopifnot(
    !anyNA(resultado),
    nrow(resultado) == nrow(matriz) * ncol(matriz),
    !anyDuplicated(resultado[, c("taxon", "muestra")]),
    all(abs(sumas - 100) < 1e-8)
  )
  
  resultado
}


# Datos de composición por muestra: 16S

datos_composicion_muestras_16s <-
  preparar_datos_composicion_muestras(
    matriz_composicion_filo_16s,
    orden_muestras_composicion,
    "16S"
  )


# Datos de composición por muestra: ITS

datos_composicion_muestras_its <-
  preparar_datos_composicion_muestras(
    matriz_composicion_filo_its,
    orden_muestras_composicion,
    "ITS"
  )


# Comprobación de las dimensiones

print(
  rbind(
    procariotas = dim(datos_composicion_muestras_16s),
    hongos = dim(datos_composicion_muestras_its)
  )
)


# Comprobación de la estructura de las tablas

print(head(datos_composicion_muestras_16s))

print(head(datos_composicion_muestras_its))

# 13.4. Definición de las paletas cromáticas
# ------------------------------------------------------------

paleta_filo_16s <- c(
  "Proteobacteria" = "#0072B2",
  "Firmicutes" = "#E69F00",
  "Chloroflexi" = "#009E73",
  "Patescibacteria" = "#CC79A7",
  "Bacteroidota" = "#D55E00",
  "Acidobacteriota" = "#56B4E9",
  "Planctomycetota" = "#882255",
  "Actinobacteriota" = "#DDCC77",
  "Gemmatimonadota" = "#44AA99",
  "Verrucomicrobiota" = "#332288",
  "Myxococcota" = "#AA4499",
  "Nitrospirota" = "#117733",
  "Methylomirabilota" = "#88CCEE",
  "MBNT15" = "#CC6677",
  "Crenarchaeota" = "#999933",
  "No_clasificado_en_Filo (Dominio: Bacteria)" = "#666666",
  "No_clasificado_en_Filo (Dominio: Archaea)" = "#999999",
  "Otros filos" = "#DDDDDD"
)

paleta_filo_its <- c(
  "Ascomycota" = "#009E73",
  "Basidiomycota" = "#E69F00",
  "No_clasificado_en_Filo (Reino: Fungi)" = "#666666",
  "Otros filos" = "#DDDDDD"
)


# Comprobación de la cobertura de las paletas

print(
  list(
    categorias_sin_color_16s = setdiff(
      rownames(matriz_composicion_filo_16s),
      names(paleta_filo_16s)
    ),
    categorias_sin_color_its = setdiff(
      rownames(matriz_composicion_filo_its),
      names(paleta_filo_its)
    ),
    colores_no_utilizados_16s = setdiff(
      names(paleta_filo_16s),
      rownames(matriz_composicion_filo_16s)
    ),
    colores_no_utilizados_its = setdiff(
      names(paleta_filo_its),
      rownames(matriz_composicion_filo_its)
    )
  )
)

# 13.5. Figura de composición procariota por muestra
# ------------------------------------------------------------

# Identificación de los límites entre invernaderos

limites_invernaderos_composicion <- do.call(
  rbind,
  lapply(
    split(
      orden_muestras_composicion,
      orden_muestras_composicion$Owner_id
    ),
    function(datos) {
      
      posiciones <- which(
        head(datos$Greenhouse_id, -1) !=
          tail(datos$Greenhouse_id, -1)
      )
      
      data.frame(
        Owner_id = rep(
          datos$Owner_id[1],
          length(posiciones)
        ),
        posicion = posiciones + 0.5
      )
    }
  )
)

rownames(limites_invernaderos_composicion) <- NULL


# Etiquetas de las categorías taxonómicas

etiquetas_composicion_16s <-
  names(paleta_filo_16s)

etiquetas_composicion_16s <- sub(
  "No_clasificado_en_Filo (Dominio: Bacteria)",
  "Bacteria sin filo informativo",
  etiquetas_composicion_16s,
  fixed = TRUE
)

etiquetas_composicion_16s <- sub(
  "No_clasificado_en_Filo (Dominio: Archaea)",
  "Archaea sin filo informativo",
  etiquetas_composicion_16s,
  fixed = TRUE
)

names(etiquetas_composicion_16s) <-
  names(paleta_filo_16s)


# Construcción de la figura

figura_composicion_muestras_16s <- ggplot2::ggplot(
  datos_composicion_muestras_16s,
  ggplot2::aes(
    x = muestra,
    y = abundancia_relativa,
    fill = taxon
  )
) +
  ggplot2::geom_col(
    width = 0.95,
    position = ggplot2::position_stack(reverse = TRUE)
  ) +
  ggplot2::geom_vline(
    data = limites_invernaderos_composicion,
    ggplot2::aes(xintercept = posicion),
    inherit.aes = FALSE,
    colour = "grey20",
    linetype = "dashed",
    linewidth = 0.3
  ) +
  ggplot2::facet_grid(
    cols = ggplot2::vars(Owner_id),
    scales = "free_x",
    space = "free_x"
  ) +
  ggplot2::scale_fill_manual(
    values = paleta_filo_16s,
    breaks = rownames(matriz_composicion_filo_16s),
    labels = function(x) {
      unname(etiquetas_composicion_16s[x])
    }
  ) +
  ggplot2::scale_y_continuous(
    breaks = seq(0, 100, by = 20),
    expand = ggplot2::expansion(mult = c(0, 0))
  ) +
  ggplot2::coord_cartesian(
    ylim = c(0, 100)
  ) +
  ggplot2::labs(
    x = "Muestra de suelo",
    y = "Abundancia relativa (%)",
    fill = "Filo",
    title = "Composición taxonómica procariota por muestra",
    subtitle = paste(
      "74 muestras de suelo agrupadas",
      "por propietario e invernadero"
    )
  ) +
  ggplot2::guides(
    fill = ggplot2::guide_legend(
      nrow = 4,
      byrow = TRUE
    )
  ) +
  ggplot2::theme_bw(base_size = 11) +
  ggplot2::theme(
    axis.text.x = ggplot2::element_text(
      angle = 90,
      hjust = 1,
      vjust = 0.5,
      size = 7
    ),
    axis.ticks.x = ggplot2::element_blank(),
    panel.grid = ggplot2::element_blank(),
    panel.spacing.x = grid::unit(1.5, "mm"),
    strip.background = ggplot2::element_rect(
      fill = "grey95",
      colour = "grey60"
    ),
    strip.text = ggplot2::element_text(
      face = "bold",
      size = 8
    ),
    legend.position = "bottom",
    legend.text = ggplot2::element_text(size = 9),
    plot.title = ggplot2::element_text(face = "bold")
  )

print(figura_composicion_muestras_16s)

# 13.6. Figura de composición fúngica por muestra
# ------------------------------------------------------------

# Etiquetas de las categorías taxonómicas

etiquetas_composicion_its <-
  names(paleta_filo_its)

etiquetas_composicion_its <- sub(
  "No_clasificado_en_Filo (Reino: Fungi)",
  "Hongos sin filo informativo",
  etiquetas_composicion_its,
  fixed = TRUE
)

names(etiquetas_composicion_its) <-
  names(paleta_filo_its)


# Construcción de la figura

figura_composicion_muestras_its <- ggplot2::ggplot(
  datos_composicion_muestras_its,
  ggplot2::aes(
    x = muestra,
    y = abundancia_relativa,
    fill = taxon
  )
) +
  ggplot2::geom_col(
    width = 0.95,
    position = ggplot2::position_stack(reverse = TRUE)
  ) +
  ggplot2::geom_vline(
    data = limites_invernaderos_composicion,
    ggplot2::aes(xintercept = posicion),
    inherit.aes = FALSE,
    colour = "grey20",
    linetype = "dashed",
    linewidth = 0.3
  ) +
  ggplot2::facet_grid(
    cols = ggplot2::vars(Owner_id),
    scales = "free_x",
    space = "free_x"
  ) +
  ggplot2::scale_fill_manual(
    values = paleta_filo_its,
    breaks = rownames(matriz_composicion_filo_its),
    labels = function(x) {
      unname(etiquetas_composicion_its[x])
    }
  ) +
  ggplot2::scale_y_continuous(
    breaks = seq(0, 100, by = 20),
    expand = ggplot2::expansion(mult = c(0, 0))
  ) +
  ggplot2::coord_cartesian(
    ylim = c(0, 100)
  ) +
  ggplot2::labs(
    x = "Muestra de suelo",
    y = "Abundancia relativa (%)",
    fill = "Filo",
    title = "Composición taxonómica fúngica por muestra",
    subtitle = paste(
      "74 muestras de suelo agrupadas",
      "por propietario e invernadero"
    )
  ) +
  ggplot2::guides(
    fill = ggplot2::guide_legend(
      nrow = 1,
      byrow = TRUE
    )
  ) +
  ggplot2::theme_bw(base_size = 11) +
  ggplot2::theme(
    axis.text.x = ggplot2::element_text(
      angle = 90,
      hjust = 1,
      vjust = 0.5,
      size = 7
    ),
    axis.ticks.x = ggplot2::element_blank(),
    panel.grid = ggplot2::element_blank(),
    panel.spacing.x = grid::unit(1.5, "mm"),
    strip.background = ggplot2::element_rect(
      fill = "grey95",
      colour = "grey60"
    ),
    strip.text = ggplot2::element_text(
      face = "bold",
      size = 8
    ),
    legend.position = "bottom",
    legend.text = ggplot2::element_text(size = 9),
    plot.title = ggplot2::element_text(face = "bold")
  )

print(figura_composicion_muestras_its)

# 13.7. Exportación de los datos y las figuras
# ------------------------------------------------------------

# Exportación de las tablas de datos

write.csv(
  datos_composicion_muestras_16s,
  file = "results/datos_composicion_muestras_16s.csv",
  row.names = FALSE
)

write.csv(
  datos_composicion_muestras_its,
  file = "results/datos_composicion_muestras_its.csv",
  row.names = FALSE
)


# Exportación de la figura de 16S

ggplot2::ggsave(
  filename = "results/figures/composicion_muestras_16s.pdf",
  plot = figura_composicion_muestras_16s,
  device = grDevices::cairo_pdf,
  width = 36,
  height = 22,
  units = "cm",
  bg = "white"
)

ggplot2::ggsave(
  filename = "results/figures/composicion_muestras_16s.png",
  plot = figura_composicion_muestras_16s,
  width = 36,
  height = 22,
  units = "cm",
  dpi = 600,
  bg = "white"
)


# Exportación de la figura de ITS

ggplot2::ggsave(
  filename = "results/figures/composicion_muestras_its.pdf",
  plot = figura_composicion_muestras_its,
  device = grDevices::cairo_pdf,
  width = 36,
  height = 22,
  units = "cm",
  bg = "white"
)

ggplot2::ggsave(
  filename = "results/figures/composicion_muestras_its.png",
  plot = figura_composicion_muestras_its,
  width = 36,
  height = 22,
  units = "cm",
  dpi = 600,
  bg = "white"
)


# 13.8. Comprobación de los archivos exportados
# ------------------------------------------------------------

archivos_composicion_muestras <- c(
  "results/datos_composicion_muestras_16s.csv",
  "results/datos_composicion_muestras_its.csv",
  "results/figures/composicion_muestras_16s.pdf",
  "results/figures/composicion_muestras_16s.png",
  "results/figures/composicion_muestras_its.pdf",
  "results/figures/composicion_muestras_its.png"
)

stopifnot(
  all(file.exists(archivos_composicion_muestras)),
  all(file.info(archivos_composicion_muestras)$size > 0)
)

print(
  setNames(
    file.exists(archivos_composicion_muestras),
    basename(archivos_composicion_muestras)
  )
)

# ============================================================
# 14. COMPOSICIÓN TAXONÓMICA POR INVERNADERO
# ============================================================

# 14.1. Agregación de abundancias relativas por invernadero
# ------------------------------------------------------------

agregar_composicion_invernadero <- function(
    abundancias, metadatos) {
  
  stopifnot(
    !anyDuplicated(metadatos$Code),
    setequal(colnames(abundancias), metadatos$Code)
  )
  
  abundancias <- abundancias[
    , metadatos$Code,
    drop = FALSE
  ]
  
  grupos <- interaction(
    metadatos$Owner_id,
    metadatos$Greenhouse_id,
    drop = TRUE,
    lex.order = TRUE,
    sep = "__"
  )
  
  identificadores <- unique(as.character(grupos))
  
  resultado <- do.call(
    cbind,
    lapply(
      identificadores,
      function(grupo) {
        
        rowMeans(
          abundancias[
            , grupos == grupo,
            drop = FALSE
          ]
        )
      }
    )
  )
  
  rownames(resultado) <- rownames(abundancias)
  colnames(resultado) <- identificadores
  
  stopifnot(
    nrow(resultado) == nrow(abundancias),
    ncol(resultado) == length(identificadores),
    !anyNA(resultado),
    all(resultado >= 0),
    all(abs(colSums(resultado) - 100) < 1e-8)
  )
  
  resultado
}


# Composición procariota por invernadero

abundancia_relativa_filo_invernadero_16s <-
  agregar_composicion_invernadero(
    abundancia_relativa_filo_16s,
    orden_muestras_composicion
  )


# Composición fúngica por invernadero

abundancia_relativa_filo_invernadero_its <-
  agregar_composicion_invernadero(
    abundancia_relativa_filo_its,
    orden_muestras_composicion
  )


# Comprobación de las dimensiones

print(
  rbind(
    procariotas = dim(
      abundancia_relativa_filo_invernadero_16s
    ),
    hongos = dim(
      abundancia_relativa_filo_invernadero_its
    )
  )
)


# Comprobación de las abundancias relativas totales

print(
  rbind(
    procariotas = range(
      colSums(abundancia_relativa_filo_invernadero_16s)
    ),
    hongos = range(
      colSums(abundancia_relativa_filo_invernadero_its)
    )
  )
)


# Comprobación de la correspondencia entre marcadores

print(
  identical(
    colnames(abundancia_relativa_filo_invernadero_16s),
    colnames(abundancia_relativa_filo_invernadero_its)
  )
)

# 14.2. Metadatos asociados a los invernaderos
# ------------------------------------------------------------

metadatos_composicion_invernaderos <- unique(
  orden_muestras_composicion[
    , c("Owner_id", "Greenhouse_id")
  ]
)

rownames(metadatos_composicion_invernaderos) <- NULL

metadatos_composicion_invernaderos$ID_invernadero <-
  paste(
    metadatos_composicion_invernaderos$Owner_id,
    metadatos_composicion_invernaderos$Greenhouse_id,
    sep = "__"
  )

grupos_muestras_invernaderos <- paste(
  orden_muestras_composicion$Owner_id,
  orden_muestras_composicion$Greenhouse_id,
  sep = "__"
)

metadatos_composicion_invernaderos$n_muestras <-
  as.integer(
    table(grupos_muestras_invernaderos)[
      metadatos_composicion_invernaderos$ID_invernadero
    ]
  )


# Comprobaciones de integridad

stopifnot(
  nrow(metadatos_composicion_invernaderos) == 26,
  !anyNA(metadatos_composicion_invernaderos),
  !anyDuplicated(
    metadatos_composicion_invernaderos$ID_invernadero
  ),
  sum(metadatos_composicion_invernaderos$n_muestras) == 74,
  all(metadatos_composicion_invernaderos$n_muestras > 0),
  identical(
    metadatos_composicion_invernaderos$ID_invernadero,
    colnames(abundancia_relativa_filo_invernadero_16s)
  ),
  identical(
    metadatos_composicion_invernaderos$ID_invernadero,
    colnames(abundancia_relativa_filo_invernadero_its)
  )
)


# Visualización de los metadatos

print(metadatos_composicion_invernaderos)


# Distribución del número de muestras por invernadero

print(
  table(metadatos_composicion_invernaderos$n_muestras)
)

# 14.3. Preparación de las matrices gráficas
# ------------------------------------------------------------

matriz_composicion_invernaderos_16s <-
  preparar_matriz_composicion(
    abundancia_relativa_filo_invernadero_16s,
    resumen_filo_16s,
    metadatos_composicion_invernaderos$ID_invernadero,
    umbral = umbral_visualizacion_filo
  )

matriz_composicion_invernaderos_its <-
  preparar_matriz_composicion(
    abundancia_relativa_filo_invernadero_its,
    resumen_filo_its,
    metadatos_composicion_invernaderos$ID_invernadero,
    umbral = umbral_visualizacion_filo
  )


# Comprobación de las dimensiones

print(
  rbind(
    procariotas = dim(
      matriz_composicion_invernaderos_16s
    ),
    hongos = dim(
      matriz_composicion_invernaderos_its
    )
  )
)


# Comprobación de las categorías taxonómicas

stopifnot(
  identical(
    rownames(matriz_composicion_invernaderos_16s),
    rownames(matriz_composicion_filo_16s)
  ),
  identical(
    rownames(matriz_composicion_invernaderos_its),
    rownames(matriz_composicion_filo_its)
  )
)


# Comprobación de los porcentajes totales

print(
  rbind(
    procariotas = range(
      colSums(matriz_composicion_invernaderos_16s)
    ),
    hongos = range(
      colSums(matriz_composicion_invernaderos_its)
    )
  )
)


# Comprobación del orden de los invernaderos

print(
  identical(
    colnames(matriz_composicion_invernaderos_16s),
    colnames(matriz_composicion_invernaderos_its)
  )
)

# 14.4. Transformación al formato largo
# ------------------------------------------------------------

preparar_datos_composicion_invernaderos <- function(
    matriz, metadatos, marcador) {
  
  stopifnot(
    identical(
      colnames(matriz),
      metadatos$ID_invernadero
    )
  )
  
  resultado <- data.frame(
    taxon = rep(
      rownames(matriz),
      times = ncol(matriz)
    ),
    ID_invernadero = rep(
      colnames(matriz),
      each = nrow(matriz)
    ),
    abundancia_relativa = as.vector(matriz),
    marcador = marcador,
    stringsAsFactors = FALSE
  )
  
  posiciones <- match(
    resultado$ID_invernadero,
    metadatos$ID_invernadero
  )
  
  resultado$Owner_id <-
    metadatos$Owner_id[posiciones]
  
  resultado$Greenhouse_id <-
    metadatos$Greenhouse_id[posiciones]
  
  resultado$n_muestras <-
    metadatos$n_muestras[posiciones]
  
  resultado$ID_invernadero <- factor(
    resultado$ID_invernadero,
    levels = metadatos$ID_invernadero
  )
  
  resultado$taxon <- factor(
    resultado$taxon,
    levels = rownames(matriz)
  )
  
  sumas <- tapply(
    resultado$abundancia_relativa,
    resultado$ID_invernadero,
    sum
  )
  
  stopifnot(
    !anyNA(resultado),
    nrow(resultado) == nrow(matriz) * ncol(matriz),
    !anyDuplicated(
      resultado[, c("taxon", "ID_invernadero")]
    ),
    all(abs(sumas - 100) < 1e-8)
  )
  
  resultado
}


# Datos de composición por invernadero: 16S

datos_composicion_invernaderos_16s <-
  preparar_datos_composicion_invernaderos(
    matriz_composicion_invernaderos_16s,
    metadatos_composicion_invernaderos,
    "16S"
  )


# Datos de composición por invernadero: ITS

datos_composicion_invernaderos_its <-
  preparar_datos_composicion_invernaderos(
    matriz_composicion_invernaderos_its,
    metadatos_composicion_invernaderos,
    "ITS"
  )


# Comprobación de las dimensiones

print(
  rbind(
    procariotas = dim(
      datos_composicion_invernaderos_16s
    ),
    hongos = dim(
      datos_composicion_invernaderos_its
    )
  )
)


# Visualización de las primeras filas

print(head(datos_composicion_invernaderos_16s))

print(head(datos_composicion_invernaderos_its))

# 14.5. Figura de composición procariota por invernadero
# ------------------------------------------------------------

# Etiquetas de los invernaderos y número de muestras

etiquetas_invernaderos_composicion <- setNames(
  paste0(
    metadatos_composicion_invernaderos$Greenhouse_id,
    "\n(n = ",
    metadatos_composicion_invernaderos$n_muestras,
    ")"
  ),
  metadatos_composicion_invernaderos$ID_invernadero
)


# Construcción de la figura

figura_composicion_invernaderos_16s <- ggplot2::ggplot(
  datos_composicion_invernaderos_16s,
  ggplot2::aes(
    x = ID_invernadero,
    y = abundancia_relativa,
    fill = taxon
  )
) +
  ggplot2::geom_col(
    width = 0.90,
    position = ggplot2::position_stack(reverse = TRUE)
  ) +
  ggplot2::facet_grid(
    cols = ggplot2::vars(Owner_id),
    scales = "free_x",
    space = "free_x"
  ) +
  ggplot2::scale_x_discrete(
    labels = function(x) {
      unname(etiquetas_invernaderos_composicion[x])
    }
  ) +
  ggplot2::scale_fill_manual(
    values = paleta_filo_16s,
    breaks = rownames(
      matriz_composicion_invernaderos_16s
    ),
    labels = function(x) {
      unname(etiquetas_composicion_16s[x])
    }
  ) +
  ggplot2::scale_y_continuous(
    breaks = seq(0, 100, by = 20),
    expand = ggplot2::expansion(mult = c(0, 0))
  ) +
  ggplot2::coord_cartesian(
    ylim = c(0, 100)
  ) +
  ggplot2::labs(
    x = "Invernadero",
    y = "Abundancia relativa media (%)",
    fill = "Filo",
    title = "Composición taxonómica procariota por invernadero",
    subtitle = paste(
      "26 invernaderos agrupados por propietario",
      "(74 muestras de suelo)"
    ),
    caption = paste(
      "n: número de muestras de suelo",
      "representadas en cada invernadero."
    )
  ) +
  ggplot2::guides(
    fill = ggplot2::guide_legend(
      nrow = 4,
      byrow = TRUE
    )
  ) +
  ggplot2::theme_bw(base_size = 11) +
  ggplot2::theme(
    axis.text.x = ggplot2::element_text(
      angle = 90,
      hjust = 1,
      vjust = 0.5,
      size = 8
    ),
    axis.ticks.x = ggplot2::element_blank(),
    panel.grid = ggplot2::element_blank(),
    panel.spacing.x = grid::unit(1.5, "mm"),
    strip.background = ggplot2::element_rect(
      fill = "grey95",
      colour = "grey60"
    ),
    strip.text = ggplot2::element_text(
      face = "bold",
      size = 8
    ),
    legend.position = "bottom",
    legend.text = ggplot2::element_text(size = 9),
    plot.title = ggplot2::element_text(face = "bold"),
    plot.caption = ggplot2::element_text(
      size = 9,
      hjust = 0
    )
  )

print(figura_composicion_invernaderos_16s)

# 14.6. Figura de composición fúngica por invernadero
# ------------------------------------------------------------

figura_composicion_invernaderos_its <- ggplot2::ggplot(
  datos_composicion_invernaderos_its,
  ggplot2::aes(
    x = ID_invernadero,
    y = abundancia_relativa,
    fill = taxon
  )
) +
  ggplot2::geom_col(
    width = 0.90,
    position = ggplot2::position_stack(reverse = TRUE)
  ) +
  ggplot2::facet_grid(
    cols = ggplot2::vars(Owner_id),
    scales = "free_x",
    space = "free_x"
  ) +
  ggplot2::scale_x_discrete(
    labels = function(x) {
      unname(etiquetas_invernaderos_composicion[x])
    }
  ) +
  ggplot2::scale_fill_manual(
    values = paleta_filo_its,
    breaks = rownames(
      matriz_composicion_invernaderos_its
    ),
    labels = function(x) {
      unname(etiquetas_composicion_its[x])
    }
  ) +
  ggplot2::scale_y_continuous(
    breaks = seq(0, 100, by = 20),
    expand = ggplot2::expansion(mult = c(0, 0))
  ) +
  ggplot2::coord_cartesian(
    ylim = c(0, 100)
  ) +
  ggplot2::labs(
    x = "Invernadero",
    y = "Abundancia relativa media (%)",
    fill = "Filo",
    title = "Composición taxonómica fúngica por invernadero",
    subtitle = paste(
      "26 invernaderos agrupados por propietario",
      "(74 muestras de suelo)"
    ),
    caption = paste(
      "n: número de muestras de suelo",
      "representadas en cada invernadero."
    )
  ) +
  ggplot2::guides(
    fill = ggplot2::guide_legend(
      nrow = 1,
      byrow = TRUE
    )
  ) +
  ggplot2::theme_bw(base_size = 11) +
  ggplot2::theme(
    axis.text.x = ggplot2::element_text(
      angle = 90,
      hjust = 1,
      vjust = 0.5,
      size = 8
    ),
    axis.ticks.x = ggplot2::element_blank(),
    panel.grid = ggplot2::element_blank(),
    panel.spacing.x = grid::unit(1.5, "mm"),
    strip.background = ggplot2::element_rect(
      fill = "grey95",
      colour = "grey60"
    ),
    strip.text = ggplot2::element_text(
      face = "bold",
      size = 8
    ),
    legend.position = "bottom",
    legend.text = ggplot2::element_text(size = 9),
    plot.title = ggplot2::element_text(face = "bold"),
    plot.caption = ggplot2::element_text(
      size = 9,
      hjust = 0
    )
  )

print(figura_composicion_invernaderos_its)

# 14.7. Exportación de los datos y las figuras
# ------------------------------------------------------------

# Exportación de los metadatos

write.csv(
  metadatos_composicion_invernaderos,
  file = "results/metadatos_composicion_invernaderos.csv",
  row.names = FALSE
)


# Exportación de las matrices completas

write.csv(
  data.frame(
    taxon = rownames(
      abundancia_relativa_filo_invernadero_16s
    ),
    abundancia_relativa_filo_invernadero_16s,
    check.names = FALSE
  ),
  file = "results/abundancia_relativa_filo_invernadero_16s.csv",
  row.names = FALSE
)

write.csv(
  data.frame(
    taxon = rownames(
      abundancia_relativa_filo_invernadero_its
    ),
    abundancia_relativa_filo_invernadero_its,
    check.names = FALSE
  ),
  file = "results/abundancia_relativa_filo_invernadero_its.csv",
  row.names = FALSE
)


# Exportación de las tablas de datos gráficos

write.csv(
  datos_composicion_invernaderos_16s,
  file = "results/datos_composicion_invernaderos_16s.csv",
  row.names = FALSE
)

write.csv(
  datos_composicion_invernaderos_its,
  file = "results/datos_composicion_invernaderos_its.csv",
  row.names = FALSE
)


# Exportación de la figura de 16S

ggplot2::ggsave(
  filename = "results/figures/composicion_invernaderos_16s.pdf",
  plot = figura_composicion_invernaderos_16s,
  device = grDevices::cairo_pdf,
  width = 36,
  height = 22,
  units = "cm",
  bg = "white"
)

ggplot2::ggsave(
  filename = "results/figures/composicion_invernaderos_16s.png",
  plot = figura_composicion_invernaderos_16s,
  width = 36,
  height = 22,
  units = "cm",
  dpi = 600,
  bg = "white"
)


# Exportación de la figura de ITS

ggplot2::ggsave(
  filename = "results/figures/composicion_invernaderos_its.pdf",
  plot = figura_composicion_invernaderos_its,
  device = grDevices::cairo_pdf,
  width = 36,
  height = 22,
  units = "cm",
  bg = "white"
)

ggplot2::ggsave(
  filename = "results/figures/composicion_invernaderos_its.png",
  plot = figura_composicion_invernaderos_its,
  width = 36,
  height = 22,
  units = "cm",
  dpi = 600,
  bg = "white"
)


# 14.8. Comprobación de los archivos exportados
# ------------------------------------------------------------

archivos_composicion_invernaderos <- c(
  "results/metadatos_composicion_invernaderos.csv",
  "results/abundancia_relativa_filo_invernadero_16s.csv",
  "results/abundancia_relativa_filo_invernadero_its.csv",
  "results/datos_composicion_invernaderos_16s.csv",
  "results/datos_composicion_invernaderos_its.csv",
  "results/figures/composicion_invernaderos_16s.pdf",
  "results/figures/composicion_invernaderos_16s.png",
  "results/figures/composicion_invernaderos_its.pdf",
  "results/figures/composicion_invernaderos_its.png"
)

stopifnot(
  all(file.exists(archivos_composicion_invernaderos)),
  all(file.info(archivos_composicion_invernaderos)$size > 0)
)

print(
  setNames(
    file.exists(archivos_composicion_invernaderos),
    basename(archivos_composicion_invernaderos)
  )
)

# ============================================================
# 15. COMPOSICIÓN TAXONÓMICA POR PROPIETARIO
# ============================================================

# 15.1. Agregación de abundancias relativas por propietario
# ------------------------------------------------------------

agregar_composicion_propietario <- function(
    abundancias, metadatos) {
  
  stopifnot(
    !anyDuplicated(metadatos$ID_invernadero),
    !anyNA(metadatos$Owner_id),
    setequal(
      colnames(abundancias),
      metadatos$ID_invernadero
    )
  )
  
  abundancias <- abundancias[
    , metadatos$ID_invernadero,
    drop = FALSE
  ]
  
  propietarios <- unique(
    as.character(metadatos$Owner_id)
  )
  
  resultado <- do.call(
    cbind,
    lapply(
      propietarios,
      function(propietario) {
        
        rowMeans(
          abundancias[
            , metadatos$Owner_id == propietario,
            drop = FALSE
          ]
        )
      }
    )
  )
  
  rownames(resultado) <- rownames(abundancias)
  colnames(resultado) <- propietarios
  
  stopifnot(
    nrow(resultado) == nrow(abundancias),
    ncol(resultado) == length(propietarios),
    !anyNA(resultado),
    all(resultado >= 0),
    all(abs(colSums(resultado) - 100) < 1e-8)
  )
  
  resultado
}


# Composición procariota por propietario

abundancia_relativa_filo_propietario_16s <-
  agregar_composicion_propietario(
    abundancia_relativa_filo_invernadero_16s,
    metadatos_composicion_invernaderos
  )


# Composición fúngica por propietario

abundancia_relativa_filo_propietario_its <-
  agregar_composicion_propietario(
    abundancia_relativa_filo_invernadero_its,
    metadatos_composicion_invernaderos
  )


# Comprobación de las dimensiones

print(
  rbind(
    procariotas = dim(
      abundancia_relativa_filo_propietario_16s
    ),
    hongos = dim(
      abundancia_relativa_filo_propietario_its
    )
  )
)


# Comprobación de los porcentajes totales

print(
  rbind(
    procariotas = range(
      colSums(abundancia_relativa_filo_propietario_16s)
    ),
    hongos = range(
      colSums(abundancia_relativa_filo_propietario_its)
    )
  )
)


# Comprobación de la correspondencia entre marcadores

print(
  identical(
    colnames(abundancia_relativa_filo_propietario_16s),
    colnames(abundancia_relativa_filo_propietario_its)
  )
)

# 15.2. Metadatos y matrices gráficas por propietario
# ------------------------------------------------------------

# Preparación de los metadatos

metadatos_composicion_propietarios <- data.frame(
  Owner_id = colnames(
    abundancia_relativa_filo_propietario_16s
  ),
  stringsAsFactors = FALSE
)

metadatos_composicion_propietarios$n_invernaderos <-
  as.integer(
    table(metadatos_composicion_invernaderos$Owner_id)[
      metadatos_composicion_propietarios$Owner_id
    ]
  )

metadatos_composicion_propietarios$n_muestras <-
  as.integer(
    table(orden_muestras_composicion$Owner_id)[
      metadatos_composicion_propietarios$Owner_id
    ]
  )


# Comprobaciones de integridad

stopifnot(
  nrow(metadatos_composicion_propietarios) == 18,
  !anyNA(metadatos_composicion_propietarios),
  !anyDuplicated(
    metadatos_composicion_propietarios$Owner_id
  ),
  sum(
    metadatos_composicion_propietarios$n_invernaderos
  ) == 26,
  sum(
    metadatos_composicion_propietarios$n_muestras
  ) == 74,
  all(metadatos_composicion_propietarios$n_invernaderos > 0),
  all(metadatos_composicion_propietarios$n_muestras > 0)
)


# Preparación de las matrices gráficas

matriz_composicion_propietarios_16s <-
  preparar_matriz_composicion(
    abundancia_relativa_filo_propietario_16s,
    resumen_filo_16s,
    metadatos_composicion_propietarios$Owner_id,
    umbral = umbral_visualizacion_filo
  )

matriz_composicion_propietarios_its <-
  preparar_matriz_composicion(
    abundancia_relativa_filo_propietario_its,
    resumen_filo_its,
    metadatos_composicion_propietarios$Owner_id,
    umbral = umbral_visualizacion_filo
  )


# Comprobación de las categorías y el orden

stopifnot(
  identical(
    rownames(matriz_composicion_propietarios_16s),
    rownames(matriz_composicion_filo_16s)
  ),
  identical(
    rownames(matriz_composicion_propietarios_its),
    rownames(matriz_composicion_filo_its)
  ),
  identical(
    colnames(matriz_composicion_propietarios_16s),
    colnames(matriz_composicion_propietarios_its)
  )
)


# Visualización de los metadatos

print(metadatos_composicion_propietarios)


# Comprobación de las dimensiones

print(
  rbind(
    procariotas = dim(
      matriz_composicion_propietarios_16s
    ),
    hongos = dim(
      matriz_composicion_propietarios_its
    )
  )
)


# Distribución del número de invernaderos por propietario

print(
  table(
    metadatos_composicion_propietarios$n_invernaderos
  )
)

# 15.3. Transformación al formato largo
# ------------------------------------------------------------

preparar_datos_composicion_propietarios <- function(
    matriz, metadatos, marcador) {
  
  stopifnot(
    identical(
      colnames(matriz),
      metadatos$Owner_id
    )
  )
  
  resultado <- data.frame(
    taxon = rep(
      rownames(matriz),
      times = ncol(matriz)
    ),
    Owner_id = rep(
      colnames(matriz),
      each = nrow(matriz)
    ),
    abundancia_relativa = as.vector(matriz),
    marcador = marcador,
    stringsAsFactors = FALSE
  )
  
  posiciones <- match(
    resultado$Owner_id,
    metadatos$Owner_id
  )
  
  resultado$n_invernaderos <-
    metadatos$n_invernaderos[posiciones]
  
  resultado$n_muestras <-
    metadatos$n_muestras[posiciones]
  
  resultado$Owner_id <- factor(
    resultado$Owner_id,
    levels = metadatos$Owner_id
  )
  
  resultado$taxon <- factor(
    resultado$taxon,
    levels = rownames(matriz)
  )
  
  sumas <- tapply(
    resultado$abundancia_relativa,
    resultado$Owner_id,
    sum
  )
  
  stopifnot(
    !anyNA(resultado),
    nrow(resultado) == nrow(matriz) * ncol(matriz),
    !anyDuplicated(
      resultado[, c("taxon", "Owner_id")]
    ),
    all(abs(sumas - 100) < 1e-8)
  )
  
  resultado
}


# Datos de composición por propietario: 16S

datos_composicion_propietarios_16s <-
  preparar_datos_composicion_propietarios(
    matriz_composicion_propietarios_16s,
    metadatos_composicion_propietarios,
    "16S"
  )


# Datos de composición por propietario: ITS

datos_composicion_propietarios_its <-
  preparar_datos_composicion_propietarios(
    matriz_composicion_propietarios_its,
    metadatos_composicion_propietarios,
    "ITS"
  )


# Comprobación de las dimensiones

print(
  rbind(
    procariotas = dim(
      datos_composicion_propietarios_16s
    ),
    hongos = dim(
      datos_composicion_propietarios_its
    )
  )
)


# Visualización de las primeras filas

print(head(datos_composicion_propietarios_16s))

print(head(datos_composicion_propietarios_its))

# 15.4. Figura de composición procariota por propietario
# ------------------------------------------------------------

# Etiquetas de los propietarios y esfuerzo de muestreo

etiquetas_propietarios_composicion <- setNames(
  paste0(
    metadatos_composicion_propietarios$Owner_id,
    "\n(",
    metadatos_composicion_propietarios$n_invernaderos,
    "; ",
    metadatos_composicion_propietarios$n_muestras,
    ")"
  ),
  metadatos_composicion_propietarios$Owner_id
)


# Construcción de la figura

figura_composicion_propietarios_16s <- ggplot2::ggplot(
  datos_composicion_propietarios_16s,
  ggplot2::aes(
    x = Owner_id,
    y = abundancia_relativa,
    fill = taxon
  )
) +
  ggplot2::geom_col(
    width = 0.85,
    position = ggplot2::position_stack(reverse = TRUE)
  ) +
  ggplot2::scale_x_discrete(
    labels = function(x) {
      unname(etiquetas_propietarios_composicion[x])
    }
  ) +
  ggplot2::scale_fill_manual(
    values = paleta_filo_16s,
    breaks = rownames(
      matriz_composicion_propietarios_16s
    ),
    labels = function(x) {
      unname(etiquetas_composicion_16s[x])
    }
  ) +
  ggplot2::scale_y_continuous(
    breaks = seq(0, 100, by = 20),
    expand = ggplot2::expansion(mult = c(0, 0))
  ) +
  ggplot2::coord_cartesian(
    ylim = c(0, 100)
  ) +
  ggplot2::labs(
    x = "Propietario",
    y = "Abundancia relativa media (%)",
    fill = "Filo",
    title = "Composición taxonómica procariota por propietario",
    subtitle = paste(
      "18 propietarios, 26 invernaderos",
      "y 74 muestras de suelo"
    ),
    caption = paste(
      "Valores entre paréntesis: número de invernaderos;",
      "número de muestras.\n",
      "Composición media calculada con igual",
      "ponderación por invernadero."
    )
  ) +
  ggplot2::guides(
    fill = ggplot2::guide_legend(
      nrow = 4,
      byrow = TRUE
    )
  ) +
  ggplot2::theme_bw(base_size = 11) +
  ggplot2::theme(
    axis.text.x = ggplot2::element_text(
      angle = 0,
      hjust = 0.5,
      size = 8
    ),
    axis.ticks.x = ggplot2::element_blank(),
    panel.grid = ggplot2::element_blank(),
    legend.position = "bottom",
    legend.text = ggplot2::element_text(size = 9),
    plot.title = ggplot2::element_text(face = "bold"),
    plot.caption = ggplot2::element_text(
      size = 9,
      hjust = 0
    )
  )

print(figura_composicion_propietarios_16s)

# 15.5. Figura de composición fúngica por propietario
# ------------------------------------------------------------

figura_composicion_propietarios_its <- ggplot2::ggplot(
  datos_composicion_propietarios_its,
  ggplot2::aes(
    x = Owner_id,
    y = abundancia_relativa,
    fill = taxon
  )
) +
  ggplot2::geom_col(
    width = 0.85,
    position = ggplot2::position_stack(reverse = TRUE)
  ) +
  ggplot2::scale_x_discrete(
    labels = function(x) {
      unname(etiquetas_propietarios_composicion[x])
    }
  ) +
  ggplot2::scale_fill_manual(
    values = paleta_filo_its,
    breaks = rownames(
      matriz_composicion_propietarios_its
    ),
    labels = function(x) {
      unname(etiquetas_composicion_its[x])
    }
  ) +
  ggplot2::scale_y_continuous(
    breaks = seq(0, 100, by = 20),
    expand = ggplot2::expansion(mult = c(0, 0))
  ) +
  ggplot2::coord_cartesian(
    ylim = c(0, 100)
  ) +
  ggplot2::labs(
    x = "Propietario",
    y = "Abundancia relativa media (%)",
    fill = "Filo",
    title = "Composición taxonómica fúngica por propietario",
    subtitle = paste(
      "18 propietarios, 26 invernaderos",
      "y 74 muestras de suelo"
    ),
    caption = paste(
      "Valores entre paréntesis: número de invernaderos;",
      "número de muestras.\n",
      "Composición media calculada con igual",
      "ponderación por invernadero."
    )
  ) +
  ggplot2::guides(
    fill = ggplot2::guide_legend(
      nrow = 1,
      byrow = TRUE
    )
  ) +
  ggplot2::theme_bw(base_size = 11) +
  ggplot2::theme(
    axis.text.x = ggplot2::element_text(
      angle = 0,
      hjust = 0.5,
      size = 8
    ),
    axis.ticks.x = ggplot2::element_blank(),
    panel.grid = ggplot2::element_blank(),
    legend.position = "bottom",
    legend.text = ggplot2::element_text(size = 9),
    plot.title = ggplot2::element_text(face = "bold"),
    plot.caption = ggplot2::element_text(
      size = 9,
      hjust = 0
    )
  )

print(figura_composicion_propietarios_its)

# 15.6. Exportación de los datos y las figuras
# ------------------------------------------------------------

# Exportación de los metadatos

write.csv(
  metadatos_composicion_propietarios,
  file = "results/metadatos_composicion_propietarios.csv",
  row.names = FALSE
)


# Exportación de las matrices completas

write.csv(
  data.frame(
    taxon = rownames(
      abundancia_relativa_filo_propietario_16s
    ),
    abundancia_relativa_filo_propietario_16s,
    check.names = FALSE
  ),
  file = "results/abundancia_relativa_filo_propietario_16s.csv",
  row.names = FALSE
)

write.csv(
  data.frame(
    taxon = rownames(
      abundancia_relativa_filo_propietario_its
    ),
    abundancia_relativa_filo_propietario_its,
    check.names = FALSE
  ),
  file = "results/abundancia_relativa_filo_propietario_its.csv",
  row.names = FALSE
)


# Exportación de las tablas de datos gráficos

write.csv(
  datos_composicion_propietarios_16s,
  file = "results/datos_composicion_propietarios_16s.csv",
  row.names = FALSE
)

write.csv(
  datos_composicion_propietarios_its,
  file = "results/datos_composicion_propietarios_its.csv",
  row.names = FALSE
)


# Exportación de la figura de 16S

ggplot2::ggsave(
  filename = "results/figures/composicion_propietarios_16s.pdf",
  plot = figura_composicion_propietarios_16s,
  device = grDevices::cairo_pdf,
  width = 36,
  height = 22,
  units = "cm",
  bg = "white"
)

ggplot2::ggsave(
  filename = "results/figures/composicion_propietarios_16s.png",
  plot = figura_composicion_propietarios_16s,
  width = 36,
  height = 22,
  units = "cm",
  dpi = 600,
  bg = "white"
)


# Exportación de la figura de ITS

ggplot2::ggsave(
  filename = "results/figures/composicion_propietarios_its.pdf",
  plot = figura_composicion_propietarios_its,
  device = grDevices::cairo_pdf,
  width = 36,
  height = 22,
  units = "cm",
  bg = "white"
)

ggplot2::ggsave(
  filename = "results/figures/composicion_propietarios_its.png",
  plot = figura_composicion_propietarios_its,
  width = 36,
  height = 22,
  units = "cm",
  dpi = 600,
  bg = "white"
)


# 15.7. Comprobación de los archivos exportados
# ------------------------------------------------------------

archivos_composicion_propietarios <- c(
  "results/metadatos_composicion_propietarios.csv",
  "results/abundancia_relativa_filo_propietario_16s.csv",
  "results/abundancia_relativa_filo_propietario_its.csv",
  "results/datos_composicion_propietarios_16s.csv",
  "results/datos_composicion_propietarios_its.csv",
  "results/figures/composicion_propietarios_16s.pdf",
  "results/figures/composicion_propietarios_16s.png",
  "results/figures/composicion_propietarios_its.pdf",
  "results/figures/composicion_propietarios_its.png"
)

stopifnot(
  all(file.exists(archivos_composicion_propietarios)),
  all(file.info(archivos_composicion_propietarios)$size > 0)
)

print(
  setNames(
    file.exists(archivos_composicion_propietarios),
    basename(archivos_composicion_propietarios)
  )
)

# ============================================================
# 16. COMPOSICIÓN TAXONÓMICA A NIVEL DE FAMILIA
# ============================================================

# 16.1. Evaluación de etiquetas y linajes taxonómicos
# ------------------------------------------------------------

# Generación provisional de etiquetas

etiquetas_familia_16s <- generar_etiquetas_taxonomicas(
  taxonomia_16s_composicion,
  "Familia"
)

etiquetas_familia_its <- generar_etiquetas_taxonomicas(
  taxonomia_its_composicion,
  "Familia"
)


# Identificación de coincidencias entre linajes

coincidencias_familia_16s <-
  comprobar_coincidencias_taxonomicas(
    taxonomia_16s_composicion,
    etiquetas_familia_16s,
    "Familia"
  )

coincidencias_familia_its <-
  comprobar_coincidencias_taxonomicas(
    taxonomia_its_composicion,
    etiquetas_familia_its,
    "Familia"
  )


# Número de etiquetas taxonómicas diferentes

print(
  c(
    categorias_16s = length(
      unique(etiquetas_familia_16s)
    ),
    categorias_its = length(
      unique(etiquetas_familia_its)
    )
  )
)


# Número de registros con coincidencias

print(
  c(
    coincidencias_16s = nrow(
      coincidencias_familia_16s
    ),
    coincidencias_its = nrow(
      coincidencias_familia_its
    )
  )
)


# Inspección de las coincidencias

print(head(coincidencias_familia_16s, 20))

print(head(coincidencias_familia_its, 20))

# 16.2. Evaluación de coincidencias entre linajes informativos
# ------------------------------------------------------------

normalizar_linajes_informativos <- function(tabla) {
  
  resultado <- tabla
  
  niveles <- names(tabla)[4:10]
  
  for (nivel in niveles) {
    
    valores <- as.character(resultado[[nivel]])
    
    no_informativos <-
      is.na(valores) |
      !nzchar(trimws(valores)) |
      grepl(
        patron_taxonomia_ambigua,
        valores,
        ignore.case = TRUE
      )
    
    valores[no_informativos] <- NA_character_
    
    resultado[[nivel]] <- valores
  }
  
  resultado
}


# Copias taxonómicas con linajes informativos

taxonomia_informativa_16s <-
  normalizar_linajes_informativos(
    taxonomia_16s_composicion
  )

taxonomia_informativa_its <-
  normalizar_linajes_informativos(
    taxonomia_its_composicion
  )


# Comprobación de coincidencias informativas

coincidencias_informativas_familia_16s <-
  comprobar_coincidencias_taxonomicas(
    taxonomia_informativa_16s,
    etiquetas_familia_16s,
    "Familia"
  )

coincidencias_informativas_familia_its <-
  comprobar_coincidencias_taxonomicas(
    taxonomia_informativa_its,
    etiquetas_familia_its,
    "Familia"
  )


# Comparación antes y después de la normalización

print(
  data.frame(
    marcador = c("16S", "ITS"),
    categorias = c(
      length(unique(etiquetas_familia_16s)),
      length(unique(etiquetas_familia_its))
    ),
    coincidencias_originales = c(
      nrow(coincidencias_familia_16s),
      nrow(coincidencias_familia_its)
    ),
    coincidencias_informativas = c(
      nrow(coincidencias_informativas_familia_16s),
      nrow(coincidencias_informativas_familia_its)
    )
  )
)


# Inspección de las coincidencias restantes

print(coincidencias_informativas_familia_16s)

print(coincidencias_informativas_familia_its)

# 16.3. Agregación de abundancias a nivel de familia
# ------------------------------------------------------------

# Agregación de las comunidades procariotas

abundancia_familia_16s <-
  agregar_abundancias_taxonomicas(
    asv_16s_composicion,
    etiquetas_familia_16s
  )


# Agregación de las comunidades fúngicas

abundancia_familia_its <-
  agregar_abundancias_taxonomicas(
    asv_its_composicion,
    etiquetas_familia_its
  )


# Resumen de la agregación taxonómica

resumen_agregacion_familia <- data.frame(
  marcador = c("16S", "ITS"),
  
  ASV_originales = c(
    nrow(asv_16s_composicion),
    nrow(asv_its_composicion)
  ),
  
  categorias_familia = c(
    nrow(abundancia_familia_16s),
    nrow(abundancia_familia_its)
  ),
  
  n_muestras = c(
    ncol(abundancia_familia_16s),
    ncol(abundancia_familia_its)
  ),
  
  lecturas_antes = c(
    sum(asv_16s_composicion),
    sum(asv_its_composicion)
  ),
  
  lecturas_despues = c(
    sum(abundancia_familia_16s),
    sum(abundancia_familia_its)
  )
)

resumen_agregacion_familia$conservacion_lecturas <-
  resumen_agregacion_familia$lecturas_antes ==
  resumen_agregacion_familia$lecturas_despues


# Comprobaciones de integridad

stopifnot(
  all(
    resumen_agregacion_familia$conservacion_lecturas
  ),
  all(
    colSums(abundancia_familia_16s) ==
      colSums(asv_16s_composicion)
  ),
  all(
    colSums(abundancia_familia_its) ==
      colSums(asv_its_composicion)
  ),
  nrow(abundancia_familia_16s) == 691,
  nrow(abundancia_familia_its) == 160,
  ncol(abundancia_familia_16s) == 74,
  ncol(abundancia_familia_its) == 74
)

print(resumen_agregacion_familia)

# 16.4. Cálculo de las abundancias relativas
# ------------------------------------------------------------

# Abundancias relativas de las comunidades procariotas

abundancia_relativa_familia_16s <-
  calcular_abundancia_relativa(
    abundancia_familia_16s
  )


# Abundancias relativas de las comunidades fúngicas

abundancia_relativa_familia_its <-
  calcular_abundancia_relativa(
    abundancia_familia_its
  )


# Comprobación de las dimensiones

print(
  rbind(
    procariotas = dim(
      abundancia_relativa_familia_16s
    ),
    hongos = dim(
      abundancia_relativa_familia_its
    )
  )
)


# Comprobación de los porcentajes totales por muestra

print(
  rbind(
    procariotas = range(
      colSums(abundancia_relativa_familia_16s)
    ),
    hongos = range(
      colSums(abundancia_relativa_familia_its)
    )
  )
)


# Comprobación del rango de abundancias relativas

print(
  rbind(
    procariotas = range(
      abundancia_relativa_familia_16s
    ),
    hongos = range(
      abundancia_relativa_familia_its
    )
  )
)


# Correspondencia de muestras con las matrices de filo

stopifnot(
  identical(
    colnames(abundancia_relativa_familia_16s),
    colnames(abundancia_relativa_filo_16s)
  ),
  identical(
    colnames(abundancia_relativa_familia_its),
    colnames(abundancia_relativa_filo_its)
  )
)

print("Correspondencia entre niveles taxonómicos validada")

# 16.5. Caracterización de la abundancia y prevalencia
# ------------------------------------------------------------

# Resumen de las comunidades procariotas

resumen_familia_16s <-
  resumir_composicion_taxonomica(
    abundancia_relativa_familia_16s
  )


# Resumen de las comunidades fúngicas

resumen_familia_its <-
  resumir_composicion_taxonomica(
    abundancia_relativa_familia_its
  )


# Comprobación de las dimensiones

print(
  rbind(
    procariotas = dim(resumen_familia_16s),
    hongos = dim(resumen_familia_its)
  )
)


# Comprobación de la suma de abundancias medias

print(
  c(
    procariotas = sum(resumen_familia_16s$media),
    hongos = sum(resumen_familia_its$media)
  )
)


# Veinte categorías procariotas más abundantes

print(head(resumen_familia_16s, 20))


# Veinte categorías fúngicas más abundantes

print(head(resumen_familia_its, 20))

# 16.6. Evaluación de criterios de representación gráfica
# ------------------------------------------------------------

stopifnot(
  identical(dim(resumen_familia_16s), c(691L, 8L)),
  identical(dim(resumen_familia_its), c(160L, 8L)),
  abs(sum(resumen_familia_16s$media) - 100) < 1e-8,
  abs(sum(resumen_familia_its$media) - 100) < 1e-8
)


evaluar_umbral_abundancia <- function(resumen, marcador) {
  
  umbrales <- c(0.1, 0.25, 0.5, 1, 2)
  
  do.call(
    rbind,
    lapply(umbrales, function(umbral) {
      
      seleccion <- resumen$media >= umbral
      
      data.frame(
        marcador = marcador,
        umbral = umbral,
        n_categorias = sum(seleccion),
        n_categorias_informativas = sum(
          seleccion &
            !grepl("^No_clasificado_en_", resumen$taxon)
        ),
        abundancia_acumulada = sum(
          resumen$media[seleccion]
        ),
        abundancia_restante = sum(
          resumen$media[!seleccion]
        )
      )
    })
  )
}


evaluacion_umbral_familia <- rbind(
  evaluar_umbral_abundancia(
    resumen_familia_16s,
    "16S"
  ),
  evaluar_umbral_abundancia(
    resumen_familia_its,
    "ITS"
  )
)

print(evaluacion_umbral_familia)

# 16.7. Evaluación conjunta de abundancia y prevalencia
# ------------------------------------------------------------

evaluar_criterios_heatmap <- function(resumen, marcador) {
  
  criterios <- list(
    
    media_05 =
      resumen$media >= 0.5,
    
    media_025 =
      resumen$media >= 0.25,
    
    media_05_o_maximo_5 =
      resumen$media >= 0.5 |
      resumen$maximo >= 5,
    
    media_05_o_maximo_10 =
      resumen$media >= 0.5 |
      resumen$maximo >= 10,
    
    media_025_y_prevalencia_50 =
      resumen$media >= 0.25 &
      resumen$prevalencia >= 50,
    
    media_05_o_maximo_5_prevalencia_10 =
      resumen$media >= 0.5 |
      (resumen$maximo >= 5 &
         resumen$prevalencia >= 10)
  )
  
  do.call(
    rbind,
    lapply(names(criterios), function(criterio) {
      
      seleccion <- criterios[[criterio]]
      
      data.frame(
        marcador = marcador,
        criterio = criterio,
        n_categorias = sum(seleccion),
        n_categorias_informativas = sum(
          seleccion &
            !grepl("^No_clasificado_en_", resumen$taxon)
        ),
        abundancia_acumulada = sum(
          resumen$media[seleccion]
        ),
        abundancia_restante = sum(
          resumen$media[!seleccion]
        )
      )
    })
  )
}


evaluacion_criterios_heatmap_familia <- rbind(
  evaluar_criterios_heatmap(
    resumen_familia_16s,
    "16S"
  ),
  evaluar_criterios_heatmap(
    resumen_familia_its,
    "ITS"
  )
)

print(
  evaluacion_criterios_heatmap_familia,
  row.names = FALSE
)

# 16.8. Selección de categorías para los heatmaps
# ------------------------------------------------------------

seleccionar_taxones_heatmap <- function(
    resumen,
    umbral_media = 0.5,
    umbral_maximo = 5,
    umbral_prevalencia = 10) {
  
  seleccion_media <-
    resumen$media >= umbral_media
  
  seleccion_localizada <-
    resumen$maximo >= umbral_maximo &
    resumen$prevalencia >= umbral_prevalencia
  
  resultado <- resumen
  
  resultado$seleccion_media <- seleccion_media
  
  resultado$seleccion_localizada <- seleccion_localizada
  
  resultado$seleccion_heatmap <-
    seleccion_media | seleccion_localizada
  
  resultado$criterio_inclusion <- ifelse(
    seleccion_media,
    "Abundancia media",
    ifelse(
      seleccion_localizada,
      "Dominancia localizada",
      "No seleccionado"
    )
  )
  
  resultado
}


# Aplicación del criterio a ambos marcadores

seleccion_heatmap_familia_16s <-
  seleccionar_taxones_heatmap(
    resumen_familia_16s
  )

seleccion_heatmap_familia_its <-
  seleccionar_taxones_heatmap(
    resumen_familia_its
  )


# Categorías seleccionadas

taxones_heatmap_familia_16s <-
  seleccion_heatmap_familia_16s$taxon[
    seleccion_heatmap_familia_16s$seleccion_heatmap
  ]

taxones_heatmap_familia_its <-
  seleccion_heatmap_familia_its$taxon[
    seleccion_heatmap_familia_its$seleccion_heatmap
  ]


# Comprobación del número de categorías

stopifnot(
  length(taxones_heatmap_familia_16s) == 53,
  length(taxones_heatmap_familia_its) == 25
)


# Resumen de los criterios de inclusión

print(
  table(
    seleccion_heatmap_familia_16s$criterio_inclusion
  )
)

print(
  table(
    seleccion_heatmap_familia_its$criterio_inclusion
  )
)


# Categorías adicionales por dominancia localizada

print(
  subset(
    seleccion_heatmap_familia_16s,
    criterio_inclusion == "Dominancia localizada",
    select = c(
      taxon, media, mediana,
      maximo, n_muestras, prevalencia
    )
  )
)

print(
  subset(
    seleccion_heatmap_familia_its,
    criterio_inclusion == "Dominancia localizada",
    select = c(
      taxon, media, mediana,
      maximo, n_muestras, prevalencia
    )
  )
)

# 16.9. Preparación de matrices para los heatmaps
# ------------------------------------------------------------

preparar_matriz_heatmap <- function(
    abundancias,
    taxones,
    orden_muestras) {
  
  stopifnot(
    all(taxones %in% rownames(abundancias)),
    !anyDuplicated(taxones),
    !anyDuplicated(orden_muestras),
    setequal(
      orden_muestras,
      colnames(abundancias)
    )
  )
  
  resultado <- abundancias[
    taxones,
    orden_muestras,
    drop = FALSE
  ]
  
  stopifnot(
    nrow(resultado) == length(taxones),
    identical(
      rownames(resultado),
      taxones
    ),
    identical(
      colnames(resultado),
      orden_muestras
    ),
    all(is.finite(resultado)),
    all(resultado >= 0),
    all(resultado <= 100),
    all(colSums(resultado) <= 100 + 1e-8)
  )
  
  resultado
}


# Matriz de familias procariotas

matriz_heatmap_familia_16s <-
  preparar_matriz_heatmap(
    abundancia_relativa_familia_16s,
    taxones_heatmap_familia_16s,
    orden_muestras_composicion$Code
  )


# Matriz de familias fúngicas

matriz_heatmap_familia_its <-
  preparar_matriz_heatmap(
    abundancia_relativa_familia_its,
    taxones_heatmap_familia_its,
    orden_muestras_composicion$Code
  )


# Comprobación de las dimensiones

print(
  rbind(
    procariotas = dim(matriz_heatmap_familia_16s),
    hongos = dim(matriz_heatmap_familia_its)
  )
)


# Cobertura taxonómica por muestra

print(
  summary(colSums(matriz_heatmap_familia_16s))
)

print(
  summary(colSums(matriz_heatmap_familia_its))
)


# Correspondencia del orden de las muestras

print(
  identical(
    colnames(matriz_heatmap_familia_16s),
    colnames(matriz_heatmap_familia_its)
  )
)

# 16.10. Evaluación de transformaciones para los heatmaps
# ------------------------------------------------------------

evaluar_transformaciones_heatmap <- function(
    matriz,
    marcador) {
  
  transformaciones <- list(
    Original = matriz,
    Raiz_cuadrada = sqrt(matriz),
    Log10 = log10(1 + matriz),
    Z_score = t(scale(t(matriz)))
  )
  
  do.call(
    rbind,
    lapply(names(transformaciones), function(nombre) {
      
      valores <- as.numeric(
        transformaciones[[nombre]]
      )
      
      stopifnot(all(is.finite(valores)))
      
      data.frame(
        marcador = marcador,
        transformacion = nombre,
        minimo = min(valores),
        Q25 = unname(quantile(valores, 0.25)),
        mediana = median(valores),
        Q75 = unname(quantile(valores, 0.75)),
        Q95 = unname(quantile(valores, 0.95)),
        Q99 = unname(quantile(valores, 0.99)),
        maximo = max(valores)
      )
    })
  )
}


evaluacion_transformaciones_familia <- rbind(
  evaluar_transformaciones_heatmap(
    matriz_heatmap_familia_16s,
    "16S"
  ),
  evaluar_transformaciones_heatmap(
    matriz_heatmap_familia_its,
    "ITS"
  )
)

print(
  evaluacion_transformaciones_familia,
  row.names = FALSE,
  digits = 4
)

# 16.11. Transformación logarítmica para los heatmaps
# ------------------------------------------------------------

transformar_matriz_heatmap <- function(matriz) {
  
  resultado <- log10(1 + matriz)
  
  stopifnot(
    identical(dim(resultado), dim(matriz)),
    identical(dimnames(resultado), dimnames(matriz)),
    all(is.finite(resultado)),
    all(resultado >= 0),
    all((resultado == 0) == (matriz == 0)),
    max(abs((10^resultado - 1) - matriz)) < 1e-8
  )
  
  resultado
}


# Transformación de las matrices

matriz_heatmap_log_familia_16s <-
  transformar_matriz_heatmap(
    matriz_heatmap_familia_16s
  )

matriz_heatmap_log_familia_its <-
  transformar_matriz_heatmap(
    matriz_heatmap_familia_its
  )


# Comprobación de las dimensiones

print(
  rbind(
    procariotas = dim(
      matriz_heatmap_log_familia_16s
    ),
    hongos = dim(
      matriz_heatmap_log_familia_its
    )
  )
)


# Comprobación del rango de valores transformados

print(
  rbind(
    procariotas = range(
      matriz_heatmap_log_familia_16s
    ),
    hongos = range(
      matriz_heatmap_log_familia_its
    )
  )
)


# Definición de la escala cromática común

limites_heatmap_familia <- log10(1 + c(0, 100))

cortes_heatmap_familia <- c(
  0, 0.1, 0.5, 1, 5, 10, 25, 50, 100
)

print(
  data.frame(
    abundancia_relativa = cortes_heatmap_familia,
    valor_transformado = log10(
      1 + cortes_heatmap_familia
    )
  )
)

# 16.12. Preparación de anotaciones taxonómicas
# ------------------------------------------------------------

preparar_anotaciones_taxonomicas_heatmap <- function(
    tabla,
    etiquetas,
    taxones,
    nivel) {
  
  niveles <- names(tabla)[4:10]
  
  posicion <- match(nivel, niveles)
  
  stopifnot(
    !is.na(posicion),
    nrow(tabla) == length(etiquetas),
    !anyDuplicated(taxones)
  )
  
  anotaciones <- unique(
    data.frame(
      taxon = etiquetas,
      tabla[, niveles[seq_len(posicion)], drop = FALSE],
      stringsAsFactors = FALSE
    )
  )
  
  anotaciones <- anotaciones[
    anotaciones$taxon %in% taxones,
    ,
    drop = FALSE
  ]
  
  stopifnot(
    !anyDuplicated(anotaciones$taxon),
    setequal(anotaciones$taxon, taxones)
  )
  
  anotaciones <- anotaciones[
    match(taxones, anotaciones$taxon),
    ,
    drop = FALSE
  ]
  
  rownames(anotaciones) <- NULL
  
  stopifnot(
    identical(anotaciones$taxon, taxones)
  )
  
  anotaciones
}


# Anotaciones de las categorías procariotas

anotaciones_heatmap_familia_16s <-
  preparar_anotaciones_taxonomicas_heatmap(
    taxonomia_informativa_16s,
    etiquetas_familia_16s,
    taxones_heatmap_familia_16s,
    "Familia"
  )


# Anotaciones de las categorías fúngicas

anotaciones_heatmap_familia_its <-
  preparar_anotaciones_taxonomicas_heatmap(
    taxonomia_informativa_its,
    etiquetas_familia_its,
    taxones_heatmap_familia_its,
    "Familia"
  )


# Comprobación de las dimensiones

print(
  rbind(
    procariotas = dim(anotaciones_heatmap_familia_16s),
    hongos = dim(anotaciones_heatmap_familia_its)
  )
)


# Distribución de las categorías seleccionadas por filo

print(
  table(
    anotaciones_heatmap_familia_16s$Filo,
    useNA = "ifany"
  )
)

print(
  table(
    anotaciones_heatmap_familia_its$Filo,
    useNA = "ifany"
  )
)


# Inspección de las primeras anotaciones

print(head(anotaciones_heatmap_familia_16s, 10))

print(head(anotaciones_heatmap_familia_its, 10))

# 16.13. Preparación de anotaciones de las muestras
# ------------------------------------------------------------

anotaciones_muestras_heatmap <-
  orden_muestras_composicion[
    ,
    c("Code", "Owner_id", "Greenhouse_id"),
    drop = FALSE
  ]


# Identificador jerárquico del invernadero

anotaciones_muestras_heatmap$ID_invernadero <-
  paste(
    anotaciones_muestras_heatmap$Owner_id,
    anotaciones_muestras_heatmap$Greenhouse_id,
    sep = "__"
  )


# Posición de cada muestra en el heatmap

anotaciones_muestras_heatmap$posicion <-
  seq_len(nrow(anotaciones_muestras_heatmap))


# Comprobaciones de integridad

stopifnot(
  nrow(anotaciones_muestras_heatmap) == 74,
  !anyNA(anotaciones_muestras_heatmap),
  !anyDuplicated(anotaciones_muestras_heatmap$Code),
  
  length(unique(
    anotaciones_muestras_heatmap$Owner_id
  )) == 18,
  
  length(unique(
    anotaciones_muestras_heatmap$ID_invernadero
  )) == 26,
  
  identical(
    anotaciones_muestras_heatmap$Code,
    colnames(matriz_heatmap_log_familia_16s)
  ),
  
  identical(
    anotaciones_muestras_heatmap$Code,
    colnames(matriz_heatmap_log_familia_its)
  )
)


# Límites entre propietarios

limites_propietarios_heatmap <- which(
  head(anotaciones_muestras_heatmap$Owner_id, -1) !=
    tail(anotaciones_muestras_heatmap$Owner_id, -1)
) + 0.5


# Límites entre invernaderos

limites_invernaderos_heatmap <- which(
  head(anotaciones_muestras_heatmap$ID_invernadero, -1) !=
    tail(anotaciones_muestras_heatmap$ID_invernadero, -1)
) + 0.5


# Comprobación de la estructura jerárquica

stopifnot(
  length(limites_propietarios_heatmap) == 17,
  length(limites_invernaderos_heatmap) == 25,
  all(
    limites_propietarios_heatmap %in%
      limites_invernaderos_heatmap
  )
)


# Inspección de los resultados

print(dim(anotaciones_muestras_heatmap))

print(head(anotaciones_muestras_heatmap, 10))

print(limites_propietarios_heatmap)

print(limites_invernaderos_heatmap)

print(
  c(
    propietarios = length(unique(
      anotaciones_muestras_heatmap$Owner_id
    )),
    invernaderos = length(unique(
      anotaciones_muestras_heatmap$ID_invernadero
    )),
    muestras = nrow(anotaciones_muestras_heatmap)
  )
)

# 16.14. Preparación de datos para los heatmaps
# ------------------------------------------------------------

preparar_datos_heatmap <- function(
    matriz,
    matriz_transformada,
    anotaciones_taxonomicas,
    anotaciones_muestras,
    marcador) {
  
  stopifnot(
    identical(
      dimnames(matriz),
      dimnames(matriz_transformada)
    ),
    identical(
      rownames(matriz),
      anotaciones_taxonomicas$taxon
    ),
    identical(
      colnames(matriz),
      anotaciones_muestras$Code
    )
  )
  
  resultado <- data.frame(
    taxon = rep(
      rownames(matriz),
      times = ncol(matriz)
    ),
    muestra = rep(
      colnames(matriz),
      each = nrow(matriz)
    ),
    abundancia_relativa = as.vector(matriz),
    abundancia_transformada = as.vector(
      matriz_transformada
    ),
    marcador = marcador,
    stringsAsFactors = FALSE
  )
  
  indice_taxon <- match(
    resultado$taxon,
    anotaciones_taxonomicas$taxon
  )
  
  indice_muestra <- match(
    resultado$muestra,
    anotaciones_muestras$Code
  )
  
  resultado$Filo <-
    anotaciones_taxonomicas$Filo[indice_taxon]
  
  resultado$Filo[
    is.na(resultado$Filo)
  ] <- "Sin filo informativo"
  
  resultado$Owner_id <-
    anotaciones_muestras$Owner_id[indice_muestra]
  
  resultado$Greenhouse_id <-
    anotaciones_muestras$Greenhouse_id[indice_muestra]
  
  resultado$ID_invernadero <-
    anotaciones_muestras$ID_invernadero[indice_muestra]
  
  resultado$posicion <-
    anotaciones_muestras$posicion[indice_muestra]
  
  resultado$taxon <- factor(
    resultado$taxon,
    levels = rev(rownames(matriz))
  )
  
  resultado$muestra <- factor(
    resultado$muestra,
    levels = colnames(matriz)
  )
  
  stopifnot(
    nrow(resultado) == prod(dim(matriz)),
    !anyNA(resultado),
    !anyDuplicated(
      resultado[, c("taxon", "muestra")]
    ),
    all(
      resultado$abundancia_transformada ==
        log10(1 + resultado$abundancia_relativa)
    )
  )
  
  resultado
}


# Datos del heatmap procariota

datos_heatmap_familia_16s <-
  preparar_datos_heatmap(
    matriz_heatmap_familia_16s,
    matriz_heatmap_log_familia_16s,
    anotaciones_heatmap_familia_16s,
    anotaciones_muestras_heatmap,
    "16S"
  )


# Datos del heatmap fúngico

datos_heatmap_familia_its <-
  preparar_datos_heatmap(
    matriz_heatmap_familia_its,
    matriz_heatmap_log_familia_its,
    anotaciones_heatmap_familia_its,
    anotaciones_muestras_heatmap,
    "ITS"
  )


# Paleta secuencial común de abundancia

paleta_abundancia_heatmap <- c(
  "#FFFFFF",
  "#BDD7E7",
  "#6BAED6",
  "#3182BD",
  "#08519C",
  "#08306B"
)

posiciones_paleta_heatmap <- c(
  0, 0.10, 0.25, 0.45, 0.70, 1
)


# Comprobación de las dimensiones

print(
  rbind(
    procariotas = dim(datos_heatmap_familia_16s),
    hongos = dim(datos_heatmap_familia_its)
  )
)


# Inspección de los datos

print(head(datos_heatmap_familia_16s))

print(head(datos_heatmap_familia_its))


# Comprobación de la conservación de abundancias

print(
  c(
    procariotas = isTRUE(all.equal(
      sum(datos_heatmap_familia_16s$abundancia_relativa),
      sum(matriz_heatmap_familia_16s)
    )),
    hongos = isTRUE(all.equal(
      sum(datos_heatmap_familia_its$abundancia_relativa),
      sum(matriz_heatmap_familia_its)
    ))
  )
)

# 16.15. Heatmap de familias procariotas por muestra
# ------------------------------------------------------------

figura_heatmap_familia_16s <- ggplot(
  datos_heatmap_familia_16s,
  aes(
    x = posicion,
    y = taxon,
    fill = abundancia_transformada
  )
) +
  
  geom_tile(
    width = 1,
    height = 1
  ) +
  
  geom_vline(
    xintercept = setdiff(
      limites_invernaderos_heatmap,
      limites_propietarios_heatmap
    ),
    colour = "grey50",
    linewidth = 0.25,
    linetype = "dashed"
  ) +
  
  geom_vline(
    xintercept = limites_propietarios_heatmap,
    colour = "grey20",
    linewidth = 0.45
  ) +
  
  scale_fill_gradientn(
    colours = paleta_abundancia_heatmap,
    values = posiciones_paleta_heatmap,
    limits = limites_heatmap_familia,
    breaks = log10(
      1 + c(0, 0.5, 1, 5, 10, 25, 50, 100)
    ),
    labels = c(
      "0", "0,5", "1", "5",
      "10", "25", "50", "100"
    ),
    name = "Abundancia relativa (%)"
  ) +
  
  scale_x_continuous(
    breaks = anotaciones_muestras_heatmap$posicion,
    labels = anotaciones_muestras_heatmap$Code,
    expand = c(0, 0)
  ) +
  
  scale_y_discrete(
    expand = c(0, 0)
  ) +
  
  labs(
    title = "Composición taxonómica de las comunidades procariotas",
    subtitle = paste(
      "53 categorías a nivel de familia |",
      "74 muestras | 26 invernaderos | 18 propietarios"
    ),
    x = "Muestras de suelo",
    y = NULL,
    caption = paste(
      "Escala cromática: log10(1 + abundancia relativa porcentual).",
      "Líneas continuas: propietarios.",
      "Líneas discontinuas: invernaderos.",
      "\nCobertura media de las categorías seleccionadas: 61,24 %."
    )
  ) +
  
  theme_bw(base_size = 11) +
  
  theme(
    panel.grid = element_blank(),
    
    axis.text.x = element_text(
      angle = 90,
      hjust = 1,
      vjust = 0.5,
      size = 6
    ),
    
    axis.text.y = element_text(
      size = 7
    ),
    
    axis.ticks = element_blank(),
    
    plot.title = element_text(
      face = "bold"
    ),
    
    plot.subtitle = element_text(
      size = 10
    ),
    
    plot.caption = element_text(
      size = 8,
      hjust = 0
    ),
    
    legend.position = "bottom",
    
    legend.key.width = grid::unit(2, "cm"),
    
    legend.key.height = grid::unit(0.4, "cm")
  )


print(figura_heatmap_familia_16s)

# 16.16. Simplificación de etiquetas taxonómicas
# ------------------------------------------------------------

simplificar_etiquetas_heatmap <- function(taxones) {
  
  etiquetas <- sub(
    "^No_clasificado_en_[^ ]+",
    "NC",
    taxones
  )
  
  stopifnot(
    length(etiquetas) == length(taxones),
    !anyNA(etiquetas),
    !anyDuplicated(etiquetas)
  )
  
  setNames(etiquetas, taxones)
}


# Etiquetas de las categorías procariotas

etiquetas_heatmap_familia_16s <-
  simplificar_etiquetas_heatmap(
    taxones_heatmap_familia_16s
  )


# Etiquetas de las categorías fúngicas

etiquetas_heatmap_familia_its <-
  simplificar_etiquetas_heatmap(
    taxones_heatmap_familia_its
  )


# Comprobación de las etiquetas modificadas

print(
  etiquetas_heatmap_familia_16s[
    grepl(
      "^No_clasificado_en_",
      names(etiquetas_heatmap_familia_16s)
    )
  ]
)

print(
  etiquetas_heatmap_familia_its[
    grepl(
      "^No_clasificado_en_",
      names(etiquetas_heatmap_familia_its)
    )
  ]
)


# Número de etiquetas modificadas

print(
  c(
    procariotas = sum(
      names(etiquetas_heatmap_familia_16s) !=
        etiquetas_heatmap_familia_16s
    ),
    hongos = sum(
      names(etiquetas_heatmap_familia_its) !=
        etiquetas_heatmap_familia_its
    )
  )
)

# 16.17. Incorporación de etiquetas simplificadas
# ------------------------------------------------------------

figura_heatmap_familia_16s <-
  figura_heatmap_familia_16s +
  
  scale_y_discrete(
    labels = etiquetas_heatmap_familia_16s,
    expand = c(0, 0)
  ) +
  
  labs(
    caption = paste(
      "Escala cromática: log10(1 + abundancia relativa porcentual).",
      "\nLíneas continuas: propietarios.",
      "Líneas discontinuas: invernaderos.",
      "\nNC: sin clasificación informativa a nivel de familia.",
      "\nCobertura media de las categorías seleccionadas: 61,24 %."
    )
  )


print(figura_heatmap_familia_16s)

# 16.18. Paletas de anotación taxonómica
# ------------------------------------------------------------

# Filos representados en los heatmaps

filos_heatmap_16s <- sort(
  unique(datos_heatmap_familia_16s$Filo)
)

filos_heatmap_its <- sort(
  unique(datos_heatmap_familia_its$Filo)
)


# Ampliación de la paleta procariota

paleta_filos_heatmap_16s <- c(
  paleta_filo_16s,
  "Deinococcota" = "#A6761D",
  "GAL15" = "#7570B3",
  "RCP2-54" = "#E7298A",
  "Sin filo informativo" = "#666666"
)


# Ampliación de la paleta fúngica

paleta_filos_heatmap_its <- c(
  paleta_filo_its,
  "Aphelidiomycota" = "#CC79A7",
  "Chytridiomycota" = "#0072B2",
  "Glomeromycota" = "#882255",
  "Mortierellomycota" = "#56B4E9",
  "Olpidiomycota" = "#D55E00",
  "Sin filo informativo" = "#666666"
)


# Conservación exclusiva de los filos representados

paleta_filos_heatmap_16s <-
  paleta_filos_heatmap_16s[filos_heatmap_16s]

paleta_filos_heatmap_its <-
  paleta_filos_heatmap_its[filos_heatmap_its]


# Comprobaciones de integridad

stopifnot(
  identical(
    names(paleta_filos_heatmap_16s),
    filos_heatmap_16s
  ),
  identical(
    names(paleta_filos_heatmap_its),
    filos_heatmap_its
  ),
  !anyNA(paleta_filos_heatmap_16s),
  !anyNA(paleta_filos_heatmap_its),
  !anyDuplicated(paleta_filos_heatmap_16s),
  !anyDuplicated(paleta_filos_heatmap_its),
  length(paleta_filos_heatmap_16s) == 19,
  length(paleta_filos_heatmap_its) == 8
)


# Inspección de las paletas definitivas

print(paleta_filos_heatmap_16s)

print(paleta_filos_heatmap_its)


# Número de colores asignados

print(
  c(
    procariotas = length(paleta_filos_heatmap_16s),
    hongos = length(paleta_filos_heatmap_its)
  )
)


# Comprobación de categorías sin color

print(
  setdiff(
    filos_heatmap_16s,
    names(paleta_filos_heatmap_16s)
  )
)

print(
  setdiff(
    filos_heatmap_its,
    names(paleta_filos_heatmap_its)
  )
)

# 16.19. Banda lateral de anotación taxonómica
# ------------------------------------------------------------

preparar_banda_taxonomica_heatmap <- function(
    anotaciones,
    paleta) {
  
  datos <- anotaciones[, c("taxon", "Filo")]
  
  datos$Filo[
    is.na(datos$Filo)
  ] <- "Sin filo informativo"
  
  datos$taxon <- factor(
    datos$taxon,
    levels = rev(anotaciones$taxon)
  )
  
  stopifnot(
    nrow(datos) == nrow(anotaciones),
    !anyNA(datos),
    !anyDuplicated(datos$taxon),
    all(datos$Filo %in% names(paleta))
  )
  
  ggplot(
    datos,
    aes(
      x = 1,
      y = taxon,
      fill = Filo
    )
  ) +
    
    geom_tile(
      width = 1,
      height = 1
    ) +
    
    scale_fill_manual(
      values = paleta,
      breaks = names(paleta),
      name = "Filo"
    ) +
    
    scale_x_continuous(
      expand = c(0, 0)
    ) +
    
    scale_y_discrete(
      expand = c(0, 0)
    ) +
    
    theme_void(base_size = 10) +
    
    theme(
      legend.position = "right",
      legend.title = element_text(
        face = "bold"
      ),
      legend.text = element_text(
        size = 8
      ),
      legend.key.height = grid::unit(
        0.4, "cm"
      ),
      legend.key.width = grid::unit(
        0.4, "cm"
      ),
      plot.margin = margin(0, 0, 0, 0)
    )
}


# Banda taxonómica procariota

banda_taxonomica_familia_16s <-
  preparar_banda_taxonomica_heatmap(
    anotaciones_heatmap_familia_16s,
    paleta_filos_heatmap_16s
  )


print(banda_taxonomica_familia_16s)

# 16.20. Integración del heatmap y la banda taxonómica
# ------------------------------------------------------------

# Comprobación del orden de las categorías

stopifnot(
  identical(
    levels(datos_heatmap_familia_16s$taxon),
    levels(banda_taxonomica_familia_16s$data$taxon)
  )
)


# Integración de los componentes gráficos

figura_heatmap_anotado_familia_16s <-
  patchwork::wrap_plots(
    figura_heatmap_familia_16s,
    banda_taxonomica_familia_16s,
    nrow = 1,
    widths = c(30, 0.6)
  )


print(figura_heatmap_anotado_familia_16s)

# 16.21. Preparación de anotaciones jerárquicas superiores
# ------------------------------------------------------------

preparar_intervalos_heatmap <- function(
    anotaciones,
    variable) {
  
  grupos <- unique(anotaciones[[variable]])
  
  resultado <- do.call(
    rbind,
    lapply(grupos, function(grupo) {
      
      posiciones <- anotaciones$posicion[
        anotaciones[[variable]] == grupo
      ]
      
      stopifnot(
        length(posiciones) ==
          max(posiciones) - min(posiciones) + 1
      )
      
      data.frame(
        grupo = grupo,
        inicio = min(posiciones) - 0.5,
        final = max(posiciones) + 0.5,
        centro = mean(range(posiciones)),
        n_muestras = length(posiciones),
        stringsAsFactors = FALSE
      )
    })
  )
  
  rownames(resultado) <- NULL
  
  stopifnot(
    !anyNA(resultado),
    !anyDuplicated(resultado$grupo),
    sum(resultado$n_muestras) == nrow(anotaciones),
    all(
      resultado$final - resultado$inicio ==
        resultado$n_muestras
    )
  )
  
  resultado
}


# Intervalos correspondientes a los propietarios

intervalos_propietarios_heatmap <-
  preparar_intervalos_heatmap(
    anotaciones_muestras_heatmap,
    "Owner_id"
  )


# Intervalos correspondientes a los invernaderos

intervalos_invernaderos_heatmap <-
  preparar_intervalos_heatmap(
    anotaciones_muestras_heatmap,
    "ID_invernadero"
  )


# Etiquetas de los invernaderos

intervalos_invernaderos_heatmap$etiqueta <-
  sub(
    "^.*__",
    "",
    intervalos_invernaderos_heatmap$grupo
  )


# Comprobaciones de integridad

stopifnot(
  nrow(intervalos_propietarios_heatmap) == 18,
  nrow(intervalos_invernaderos_heatmap) == 26,
  
  identical(
    head(intervalos_propietarios_heatmap$final, -1),
    limites_propietarios_heatmap
  ),
  
  identical(
    head(intervalos_invernaderos_heatmap$final, -1),
    limites_invernaderos_heatmap
  )
)


# Inspección de los resultados

print(intervalos_propietarios_heatmap)

print(intervalos_invernaderos_heatmap)


# Comprobación de las dimensiones

print(
  rbind(
    propietarios = dim(
      intervalos_propietarios_heatmap
    ),
    invernaderos = dim(
      intervalos_invernaderos_heatmap
    )
  )
)

# 16.22. Bandas superiores de anotación jerárquica
# ------------------------------------------------------------

banda_jerarquica_heatmap <- ggplot() +
  
  # Banda de propietarios
  
  geom_rect(
    data = intervalos_propietarios_heatmap,
    aes(
      xmin = inicio,
      xmax = final,
      ymin = 1,
      ymax = 2
    ),
    fill = "grey80",
    colour = "white",
    linewidth = 0.4
  ) +
  
  geom_text(
    data = intervalos_propietarios_heatmap,
    aes(
      x = centro,
      y = 1.5,
      label = grupo
    ),
    size = 2.2,
    fontface = "bold"
  ) +
  
  # Banda de invernaderos
  
  geom_rect(
    data = intervalos_invernaderos_heatmap,
    aes(
      xmin = inicio,
      xmax = final,
      ymin = 0,
      ymax = 1
    ),
    fill = "grey93",
    colour = "grey60",
    linewidth = 0.25
  ) +
  
  geom_text(
    data = intervalos_invernaderos_heatmap,
    aes(
      x = centro,
      y = 0.5,
      label = etiqueta
    ),
    size = 2.0,
    angle = 90
  ) +
  
  scale_x_continuous(
    limits = c(
      0.5,
      nrow(anotaciones_muestras_heatmap) + 0.5
    ),
    expand = c(0, 0)
  ) +
  
  scale_y_continuous(
    limits = c(0, 2),
    breaks = c(0.5, 1.5),
    labels = c("Invernadero", "Propietario"),
    expand = c(0, 0)
  ) +
  
  theme_void(base_size = 10) +
  
  theme(
    axis.text.y = element_text(
      size = 8,
      face = "bold"
    ),
    plot.margin = margin(0, 0, 0, 0)
  )


print(banda_jerarquica_heatmap)

# 16.23. Heatmap completo de familias procariotas
# ------------------------------------------------------------

figura_heatmap_completo_familia_16s <-
  patchwork::wrap_plots(
    A = banda_jerarquica_heatmap +
      theme(
        plot.margin = margin(0, 0, 0, 0)
      ),
    
    B = figura_heatmap_familia_16s +
      labs(
        title = NULL,
        subtitle = NULL
      ) +
      theme(
        plot.margin = margin(0, 5.5, 5.5, 5.5)
      ),
    
    C = banda_taxonomica_familia_16s,
    
    design = "
A#
BC
",
    widths = c(30, 0.6),
    heights = c(10, 53)
  ) +
  
  patchwork::plot_annotation(
    title = paste(
      "Composición taxonómica de las",
      "comunidades procariotas"
    ),
    
    subtitle = paste(
      "53 categorías a nivel de familia |",
      "74 muestras | 26 invernaderos |",
      "18 propietarios"
    ),
    
    theme = theme(
      plot.title = element_text(
        size = 14,
        face = "bold"
      ),
      plot.subtitle = element_text(
        size = 10
      )
    )
  )


print(figura_heatmap_completo_familia_16s)

# 16.24. Exportación del heatmap de familias procariotas
# ------------------------------------------------------------

# Exportación en formato PDF vectorial

ggsave(
  filename = "results/figures/heatmap_familia_muestras_16s.pdf",
  plot = figura_heatmap_completo_familia_16s,
  device = cairo_pdf,
  width = 42,
  height = 36,
  units = "cm",
  bg = "white"
)


# Exportación en formato PNG de alta resolución

ggsave(
  filename = "results/figures/heatmap_familia_muestras_16s.png",
  plot = figura_heatmap_completo_familia_16s,
  width = 42,
  height = 36,
  units = "cm",
  dpi = 600,
  bg = "white"
)


# Comprobación de los archivos generados

archivos_heatmap_familia_16s <- c(
  "results/figures/heatmap_familia_muestras_16s.pdf",
  "results/figures/heatmap_familia_muestras_16s.png"
)

print(
  file.exists(archivos_heatmap_familia_16s)
)

# 16.25. Heatmap de familias fúngicas por muestra
# ------------------------------------------------------------

figura_heatmap_familia_its <- ggplot(
  datos_heatmap_familia_its,
  aes(
    x = posicion,
    y = taxon,
    fill = log10(1 + abundancia_relativa)
  )
) +
  
  geom_tile(
    width = 1,
    height = 1
  ) +
  
  geom_vline(
    xintercept = limites_invernaderos_heatmap,
    colour = "grey50",
    linetype = "dashed",
    linewidth = 0.25
  ) +
  
  geom_vline(
    xintercept = limites_propietarios_heatmap,
    colour = "grey20",
    linewidth = 0.4
  ) +
  
  scale_fill_gradientn(
    colours = paleta_abundancia_heatmap,
    values = posiciones_paleta_heatmap,
    limits = limites_heatmap_familia,
    breaks = log10(
      1 + c(0, 0.5, 1, 5, 10, 25, 50, 100)
    ),
    labels = c(
      "0", "0,5", "1", "5",
      "10", "25", "50", "100"
    ),
    name = "Abundancia relativa (%)"
  ) +
  
  scale_x_continuous(
    breaks = anotaciones_muestras_heatmap$posicion,
    labels = anotaciones_muestras_heatmap$Code,
    limits = c(0.5, 74.5),
    expand = c(0, 0)
  ) +
  
  scale_y_discrete(
    labels = etiquetas_heatmap_familia_its,
    expand = c(0, 0)
  ) +
  
  labs(
    title = paste(
      "Composición taxonómica de las",
      "comunidades fúngicas"
    ),
    subtitle = paste(
      "25 categorías a nivel de familia |",
      "74 muestras | 26 invernaderos |",
      "18 propietarios"
    ),
    x = "Muestras de suelo",
    y = NULL,
    caption = paste0(
      "Escala cromática: log10(1 + abundancia relativa porcentual).\n",
      "Líneas continuas: propietarios. ",
      "Líneas discontinuas: invernaderos.\n",
      "NC: sin clasificación informativa a nivel de familia.\n",
      "Cobertura media de las categorías seleccionadas: 96,67 %."
    )
  ) +
  
  theme_bw(base_size = 11) +
  
  theme(
    panel.grid = element_blank(),
    
    axis.text.x = element_text(
      angle = 90,
      hjust = 1,
      vjust = 0.5,
      size = 6
    ),
    
    axis.text.y = element_text(
      size = 8
    ),
    
    axis.ticks = element_blank(),
    
    plot.title = element_text(
      face = "bold"
    ),
    
    plot.caption = element_text(
      hjust = 0,
      size = 8
    ),
    
    legend.position = "bottom",
    
    legend.key.width = grid::unit(
      1.2, "cm"
    )
  )


print(figura_heatmap_familia_its)

# 16.26. Banda lateral de anotación taxonómica fúngica
# ------------------------------------------------------------

banda_taxonomica_familia_its <-
  preparar_banda_taxonomica_heatmap(
    anotaciones_heatmap_familia_its,
    paleta_filos_heatmap_its
  )


# Comprobación del orden de las categorías

stopifnot(
  identical(
    levels(datos_heatmap_familia_its$taxon),
    levels(banda_taxonomica_familia_its$data$taxon)
  )
)


print(banda_taxonomica_familia_its)

# 16.27. Heatmap completo de familias fúngicas
# ------------------------------------------------------------

figura_heatmap_completo_familia_its <-
  patchwork::wrap_plots(
    A = banda_jerarquica_heatmap +
      theme(
        plot.margin = margin(0, 0, 0, 0)
      ),
    
    B = figura_heatmap_familia_its +
      labs(
        title = NULL,
        subtitle = NULL
      ) +
      theme(
        plot.margin = margin(0, 5.5, 5.5, 5.5)
      ),
    
    C = banda_taxonomica_familia_its,
    
    design = "
A#
BC
",
    widths = c(30, 0.6),
    heights = c(10, 53)
  ) +
  
  patchwork::plot_annotation(
    title = paste(
      "Composición taxonómica de las",
      "comunidades fúngicas"
    ),
    
    subtitle = paste(
      "25 categorías a nivel de familia |",
      "74 muestras | 26 invernaderos |",
      "18 propietarios"
    ),
    
    theme = theme(
      plot.title = element_text(
        size = 14,
        face = "bold"
      ),
      plot.subtitle = element_text(
        size = 10
      )
    )
  )


print(figura_heatmap_completo_familia_its)

# 16.28. Exportación del heatmap de familias fúngicas
# ------------------------------------------------------------

# Exportación en formato PDF vectorial

ggsave(
  filename = "results/figures/heatmap_familia_muestras_its.pdf",
  plot = figura_heatmap_completo_familia_its,
  device = cairo_pdf,
  width = 42,
  height = 28,
  units = "cm",
  bg = "white"
)


# Exportación en formato PNG de alta resolución

ggsave(
  filename = "results/figures/heatmap_familia_muestras_its.png",
  plot = figura_heatmap_completo_familia_its,
  width = 42,
  height = 28,
  units = "cm",
  dpi = 600,
  bg = "white"
)


# Comprobación de los archivos generados

archivos_heatmap_familia_its <- c(
  "results/figures/heatmap_familia_muestras_its.pdf",
  "results/figures/heatmap_familia_muestras_its.png"
)

print(
  file.exists(archivos_heatmap_familia_its)
)

# 16.29. Abundancias relativas de familias por invernadero
# ------------------------------------------------------------

abundancia_relativa_familia_invernadero_16s <-
  agregar_composicion_invernadero(
    abundancia_relativa_familia_16s,
    orden_muestras_composicion
  )


abundancia_relativa_familia_invernadero_its <-
  agregar_composicion_invernadero(
    abundancia_relativa_familia_its,
    orden_muestras_composicion
  )


# Comprobaciones de integridad

stopifnot(
  all(
    dim(abundancia_relativa_familia_invernadero_16s) ==
      c(691, 26)
  ),
  
  all(
    dim(abundancia_relativa_familia_invernadero_its) ==
      c(160, 26)
  ),
  
  identical(
    colnames(abundancia_relativa_familia_invernadero_16s),
    colnames(abundancia_relativa_familia_invernadero_its)
  ),
  
  identical(
    colnames(abundancia_relativa_familia_invernadero_16s),
    metadatos_composicion_invernaderos$ID_invernadero
  ),
  
  all(
    abs(
      colSums(abundancia_relativa_familia_invernadero_16s) - 100
    ) < 1e-8
  ),
  
  all(
    abs(
      colSums(abundancia_relativa_familia_invernadero_its) - 100
    ) < 1e-8
  )
)


# Dimensiones de las matrices

print(
  rbind(
    procariotas = dim(
      abundancia_relativa_familia_invernadero_16s
    ),
    hongos = dim(
      abundancia_relativa_familia_invernadero_its
    )
  )
)


# Comprobación de las sumas porcentuales

print(
  range(
    colSums(abundancia_relativa_familia_invernadero_16s)
  )
)

print(
  range(
    colSums(abundancia_relativa_familia_invernadero_its)
  )
)

# 16.30. Exportación de resultados a nivel de familia
# ------------------------------------------------------------

tablas_familia_exportacion <- list(
  resumen_agregacion_familia =
    resumen_agregacion_familia,
  
  abundancia_familia_16s =
    abundancia_familia_16s,
  
  abundancia_familia_its =
    abundancia_familia_its,
  
  abundancia_relativa_familia_16s =
    abundancia_relativa_familia_16s,
  
  abundancia_relativa_familia_its =
    abundancia_relativa_familia_its,
  
  resumen_familia_16s =
    resumen_familia_16s,
  
  resumen_familia_its =
    resumen_familia_its,
  
  evaluacion_umbral_familia =
    evaluacion_umbral_familia,
  
  evaluacion_criterios_heatmap_familia =
    evaluacion_criterios_heatmap_familia,
  
  seleccion_heatmap_familia_16s =
    seleccion_heatmap_familia_16s,
  
  seleccion_heatmap_familia_its =
    seleccion_heatmap_familia_its,
  
  anotaciones_heatmap_familia_16s =
    anotaciones_heatmap_familia_16s,
  
  anotaciones_heatmap_familia_its =
    anotaciones_heatmap_familia_its,
  
  datos_heatmap_familia_16s =
    datos_heatmap_familia_16s,
  
  datos_heatmap_familia_its =
    datos_heatmap_familia_its,
  
  abundancia_relativa_familia_invernadero_16s =
    abundancia_relativa_familia_invernadero_16s,
  
  abundancia_relativa_familia_invernadero_its =
    abundancia_relativa_familia_invernadero_its
)


# Exportación de las tablas

for (nombre in names(tablas_familia_exportacion)) {
  
  tabla <- tablas_familia_exportacion[[nombre]]
  
  if (is.matrix(tabla)) {
    
    tabla <- data.frame(
      taxon = rownames(tabla),
      tabla,
      check.names = FALSE
    )
    
  }
  
  write.csv(
    tabla,
    file = file.path(
      "results",
      paste0(nombre, ".csv")
    ),
    row.names = FALSE
  )
}


# Comprobación de los archivos generados

archivos_resultados_familia <- file.path(
  "results",
  paste0(
    names(tablas_familia_exportacion),
    ".csv"
  )
)

print(
  data.frame(
    archivo = basename(archivos_resultados_familia),
    generado = file.exists(archivos_resultados_familia)
  )
)

stopifnot(
  all(file.exists(archivos_resultados_familia))
)

# ============================================================
# 17. CARACTERIZACIÓN ESPECÍFICA DE LAS ARQUEAS
# ============================================================

# 17.1. Identificación y extracción de ASV de arqueas
# ------------------------------------------------------------

seleccion_arqueas <-
  taxonomia_16s_composicion$Dominio %in% "Archaea"


asv_arqueas <- asv_16s_composicion[
  seleccion_arqueas,
  ,
  drop = FALSE
]


taxonomia_arqueas <- taxonomia_16s_composicion[
  seleccion_arqueas,
  ,
  drop = FALSE
]


# Comprobaciones de integridad

stopifnot(
  nrow(asv_arqueas) == 500,
  ncol(asv_arqueas) == 74,
  
  nrow(asv_arqueas) == nrow(taxonomia_arqueas),
  
  identical(
    colnames(asv_arqueas),
    colnames(asv_16s_composicion)
  ),
  
  all(taxonomia_arqueas$Dominio == "Archaea"),
  
  !anyNA(asv_arqueas),
  
  all(asv_arqueas >= 0),
  
  sum(asv_arqueas) == 85160
)


# Resumen inicial

resumen_arqueas <- data.frame(
  n_ASV = nrow(asv_arqueas),
  
  n_muestras = ncol(asv_arqueas),
  
  lecturas_arqueas = sum(asv_arqueas),
  
  lecturas_procariotas = sum(asv_16s_composicion),
  
  porcentaje_ASV = 100 *
    nrow(asv_arqueas) /
    nrow(asv_16s_composicion),
  
  porcentaje_lecturas = 100 *
    sum(asv_arqueas) /
    sum(asv_16s_composicion)
)


print(resumen_arqueas)

# 17.2. Abundancia relativa y prevalencia de las arqueas
# ------------------------------------------------------------

datos_arqueas_muestras <- data.frame(
  Code = colnames(asv_arqueas),
  
  lecturas_arqueas = colSums(asv_arqueas),
  
  lecturas_procariotas = colSums(asv_16s_composicion),
  
  riqueza_ASV_arqueas = colSums(asv_arqueas > 0),
  
  row.names = NULL
)


# Abundancia relativa respecto a la comunidad procariota

datos_arqueas_muestras$abundancia_relativa <-
  100 *
  datos_arqueas_muestras$lecturas_arqueas /
  datos_arqueas_muestras$lecturas_procariotas


# Presencia de arqueas

datos_arqueas_muestras$presencia <-
  datos_arqueas_muestras$lecturas_arqueas > 0


# Comprobaciones de integridad

stopifnot(
  nrow(datos_arqueas_muestras) == 74,
  
  !anyNA(datos_arqueas_muestras),
  
  !anyDuplicated(datos_arqueas_muestras$Code),
  
  all(datos_arqueas_muestras$lecturas_procariotas > 0),
  
  all(datos_arqueas_muestras$abundancia_relativa >= 0),
  
  all(datos_arqueas_muestras$abundancia_relativa <= 100),
  
  sum(datos_arqueas_muestras$lecturas_arqueas) == 85160
)


# Resumen de abundancia relativa

print(
  summary(datos_arqueas_muestras$abundancia_relativa)
)


# Resumen de riqueza observada de ASV de arqueas

print(
  summary(datos_arqueas_muestras$riqueza_ASV_arqueas)
)


# Presencia y prevalencia de arqueas

print(
  data.frame(
    muestras_con_arqueas =
      sum(datos_arqueas_muestras$presencia),
    
    muestras_sin_arqueas =
      sum(!datos_arqueas_muestras$presencia),
    
    prevalencia =
      100 * mean(datos_arqueas_muestras$presencia)
  )
)


# Diez muestras con mayor abundancia relativa de arqueas

print(
  head(
    datos_arqueas_muestras[
      order(
        datos_arqueas_muestras$abundancia_relativa,
        decreasing = TRUE
      ),
    ],
    10
  )
)

summary(datos_arqueas_muestras$abundancia_relativa)

summary(datos_arqueas_muestras$riqueza_ASV_arqueas)

data.frame(
  muestras_con_arqueas =
    sum(datos_arqueas_muestras$presencia),
  muestras_sin_arqueas =
    sum(!datos_arqueas_muestras$presencia),
  prevalencia =
    100 * mean(datos_arqueas_muestras$presencia)
)

# 17.3. Incorporación de los metadatos de muestreo
# ------------------------------------------------------------

indices_arqueas_metadatos <- match(
  datos_arqueas_muestras$Code,
  orden_muestras_composicion$Code
)


stopifnot(
  !anyNA(indices_arqueas_metadatos),
  !anyDuplicated(indices_arqueas_metadatos)
)


datos_arqueas_muestras$Owner_id <-
  orden_muestras_composicion$Owner_id[
    indices_arqueas_metadatos
  ]


datos_arqueas_muestras$Greenhouse_id <-
  orden_muestras_composicion$Greenhouse_id[
    indices_arqueas_metadatos
  ]


datos_arqueas_muestras$ID_invernadero <- paste(
  datos_arqueas_muestras$Owner_id,
  datos_arqueas_muestras$Greenhouse_id,
  sep = "__"
)


# Ordenación jerárquica de las muestras

datos_arqueas_muestras <- datos_arqueas_muestras[
  match(
    orden_muestras_composicion$Code,
    datos_arqueas_muestras$Code
  ),
]


rownames(datos_arqueas_muestras) <- NULL


# Comprobaciones de integridad

stopifnot(
  nrow(datos_arqueas_muestras) == 74,
  
  !anyNA(datos_arqueas_muestras),
  
  length(unique(datos_arqueas_muestras$Owner_id)) == 18,
  
  length(unique(datos_arqueas_muestras$ID_invernadero)) == 26,
  
  identical(
    datos_arqueas_muestras$Code,
    orden_muestras_composicion$Code
  )
)


# Resumen de la estructura jerárquica

print(
  c(
    muestras = nrow(datos_arqueas_muestras),
    
    invernaderos = length(
      unique(datos_arqueas_muestras$ID_invernadero)
    ),
    
    propietarios = length(
      unique(datos_arqueas_muestras$Owner_id)
    )
  )
)


# Identificación de la muestra sin detección de arqueas

print(
  datos_arqueas_muestras[
    !datos_arqueas_muestras$presencia,
  ]
)

# 17.4. Abundancia relativa de arqueas por invernadero
#       y propietario
# ------------------------------------------------------------

datos_arqueas_invernaderos <-
  metadatos_composicion_invernaderos


datos_arqueas_invernaderos$abundancia_relativa <-
  vapply(
    datos_arqueas_invernaderos$ID_invernadero,
    function(id) {
      
      mean(
        datos_arqueas_muestras$abundancia_relativa[
          datos_arqueas_muestras$ID_invernadero == id
        ]
      )
      
    },
    numeric(1)
  )


# Abundancia relativa media por propietario

datos_arqueas_propietarios <-
  metadatos_composicion_propietarios


datos_arqueas_propietarios$abundancia_relativa <-
  vapply(
    datos_arqueas_propietarios$Owner_id,
    function(id) {
      
      mean(
        datos_arqueas_invernaderos$abundancia_relativa[
          datos_arqueas_invernaderos$Owner_id == id
        ]
      )
      
    },
    numeric(1)
  )


# Comprobaciones de integridad

stopifnot(
  nrow(datos_arqueas_invernaderos) == 26,
  
  nrow(datos_arqueas_propietarios) == 18,
  
  !anyNA(datos_arqueas_invernaderos),
  
  !anyNA(datos_arqueas_propietarios),
  
  sum(datos_arqueas_invernaderos$n_muestras) == 74,
  
  sum(datos_arqueas_propietarios$n_invernaderos) == 26,
  
  sum(datos_arqueas_propietarios$n_muestras) == 74,
  
  all(
    datos_arqueas_invernaderos$abundancia_relativa >= 0 &
      datos_arqueas_invernaderos$abundancia_relativa <= 100
  ),
  
  all(
    datos_arqueas_propietarios$abundancia_relativa >= 0 &
      datos_arqueas_propietarios$abundancia_relativa <= 100
  )
)


# Resumen por invernadero

print(
  summary(
    datos_arqueas_invernaderos$abundancia_relativa
  )
)


# Resumen por propietario

print(
  summary(
    datos_arqueas_propietarios$abundancia_relativa
  )
)


# Invernaderos ordenados por abundancia relativa

print(
  datos_arqueas_invernaderos[
    order(
      datos_arqueas_invernaderos$abundancia_relativa,
      decreasing = TRUE
    ),
  ]
)


# Propietarios ordenados por abundancia relativa

print(
  datos_arqueas_propietarios[
    order(
      datos_arqueas_propietarios$abundancia_relativa,
      decreasing = TRUE
    ),
  ]
)

# 17.5. Representación gráfica de la abundancia relativa
#       de arqueas
# ------------------------------------------------------------

orden_propietarios_arqueas <-
  datos_arqueas_propietarios$Owner_id[
    order(
      datos_arqueas_propietarios$abundancia_relativa,
      decreasing = FALSE
    )
  ]


# Integración de las tres escalas de análisis

datos_figura_arqueas <- rbind(
  
  data.frame(
    Owner_id = datos_arqueas_muestras$Owner_id,
    abundancia_relativa =
      datos_arqueas_muestras$abundancia_relativa,
    escala = "Muestra"
  ),
  
  data.frame(
    Owner_id = datos_arqueas_invernaderos$Owner_id,
    abundancia_relativa =
      datos_arqueas_invernaderos$abundancia_relativa,
    escala = "Invernadero"
  ),
  
  data.frame(
    Owner_id = datos_arqueas_propietarios$Owner_id,
    abundancia_relativa =
      datos_arqueas_propietarios$abundancia_relativa,
    escala = "Propietario"
  )
  
)


datos_figura_arqueas$Owner_id <- factor(
  datos_figura_arqueas$Owner_id,
  levels = orden_propietarios_arqueas
)


datos_figura_arqueas$escala <- factor(
  datos_figura_arqueas$escala,
  levels = c(
    "Muestra",
    "Invernadero",
    "Propietario"
  )
)


# Comprobaciones de integridad

stopifnot(
  nrow(datos_figura_arqueas) == 118,
  
  !anyNA(datos_figura_arqueas),
  
  all(
    as.integer(table(datos_figura_arqueas$escala)) ==
      c(74, 26, 18)
  )
)


# Representación gráfica

figura_abundancia_arqueas <- ggplot(
  datos_figura_arqueas,
  aes(
    x = abundancia_relativa,
    y = Owner_id,
    colour = escala,
    shape = escala
  )
) +
  
  geom_point(
    data = subset(
      datos_figura_arqueas,
      escala == "Muestra"
    ),
    position = position_jitter(
      width = 0,
      height = 0.13,
      seed = 123
    ),
    size = 2,
    alpha = 0.65
  ) +
  
  geom_point(
    data = subset(
      datos_figura_arqueas,
      escala == "Invernadero"
    ),
    position = position_nudge(y = -0.22),
    size = 3
  ) +
  
  geom_point(
    data = subset(
      datos_figura_arqueas,
      escala == "Propietario"
    ),
    position = position_nudge(y = 0.22),
    size = 3
  ) +
  
  scale_colour_manual(
    values = c(
      "Muestra" = "#999999",
      "Invernadero" = "#0072B2",
      "Propietario" = "#D55E00"
    )
  ) +
  
  scale_shape_manual(
    values = c(
      "Muestra" = 16,
      "Invernadero" = 18,
      "Propietario" = 15
    )
  ) +
  
  scale_x_continuous(
    breaks = seq(0, 16, by = 2),
    limits = c(0, 16)
  ) +
  
  labs(
    title = "Contribución de las arqueas a las comunidades procariotas",
    subtitle = "74 muestras | 26 invernaderos | 18 propietarios",
    x = "Abundancia relativa de arqueas (%)",
    y = "Propietario",
    colour = NULL,
    shape = NULL,
    caption = paste(
      "Medias por invernadero calculadas a partir de las muestras.",
      "Medias por propietario calculadas a partir de los invernaderos.",
      sep = "\n"
    )
  ) +
  
  theme_bw(base_size = 11) +
  
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(
      colour = "grey90"
    ),
    plot.title = element_text(
      face = "bold",
      size = 13
    ),
    plot.caption = element_text(
      hjust = 0,
      size = 8
    ),
    legend.position = "bottom"
  )


print(figura_abundancia_arqueas)

# 17.6. Exportación de resultados de abundancia de arqueas
# ------------------------------------------------------------

tablas_arqueas_exportacion <- list(
  resumen_arqueas = resumen_arqueas,
  
  datos_arqueas_muestras =
    datos_arqueas_muestras,
  
  datos_arqueas_invernaderos =
    datos_arqueas_invernaderos,
  
  datos_arqueas_propietarios =
    datos_arqueas_propietarios,
  
  datos_figura_arqueas =
    datos_figura_arqueas
)


# Exportación de tablas

for (nombre in names(tablas_arqueas_exportacion)) {
  
  write.csv(
    tablas_arqueas_exportacion[[nombre]],
    file = file.path(
      "results",
      paste0(nombre, ".csv")
    ),
    row.names = FALSE
  )
}


# Exportación de la figura en PDF

ggsave(
  filename = "results/figures/abundancia_relativa_arqueas.pdf",
  plot = figura_abundancia_arqueas,
  device = grDevices::cairo_pdf,
  width = 28,
  height = 24,
  units = "cm",
  bg = "white"
)


# Exportación de la figura en PNG

ggsave(
  filename = "results/figures/abundancia_relativa_arqueas.png",
  plot = figura_abundancia_arqueas,
  width = 28,
  height = 24,
  units = "cm",
  dpi = 600,
  bg = "white"
)


# Comprobación de los archivos generados

archivos_resultados_arqueas <- c(
  file.path(
    "results",
    paste0(
      names(tablas_arqueas_exportacion),
      ".csv"
    )
  ),
  "results/figures/abundancia_relativa_arqueas.pdf",
  "results/figures/abundancia_relativa_arqueas.png"
)


print(
  data.frame(
    archivo = basename(archivos_resultados_arqueas),
    generado = file.exists(archivos_resultados_arqueas)
  )
)


stopifnot(
  all(file.exists(archivos_resultados_arqueas))
)

# 17.7. Agregación taxonómica de arqueas a nivel de
#       filo y familia
# ------------------------------------------------------------

etiquetas_filo_arqueas <-
  generar_etiquetas_taxonomicas(
    taxonomia_arqueas,
    "Filo"
  )


etiquetas_familia_arqueas <-
  generar_etiquetas_taxonomicas(
    taxonomia_arqueas,
    "Familia"
  )


# Agregación de abundancias absolutas

abundancia_filo_arqueas <-
  agregar_abundancias_taxonomicas(
    asv_arqueas,
    etiquetas_filo_arqueas
  )


abundancia_familia_arqueas <-
  agregar_abundancias_taxonomicas(
    asv_arqueas,
    etiquetas_familia_arqueas
  )


# Comprobaciones de integridad

stopifnot(
  ncol(abundancia_filo_arqueas) == 74,
  
  ncol(abundancia_familia_arqueas) == 74,
  
  identical(
    colnames(abundancia_filo_arqueas),
    colnames(asv_arqueas)
  ),
  
  identical(
    colnames(abundancia_familia_arqueas),
    colnames(asv_arqueas)
  ),
  
  sum(abundancia_filo_arqueas) == 85160,
  
  sum(abundancia_familia_arqueas) == 85160,
  
  all(
    colSums(abundancia_filo_arqueas) ==
      colSums(asv_arqueas)
  ),
  
  all(
    colSums(abundancia_familia_arqueas) ==
      colSums(asv_arqueas)
  )
)


# Resumen de la agregación taxonómica

resumen_agregacion_arqueas <- data.frame(
  nivel = c("Filo", "Familia"),
  
  n_ASV = nrow(asv_arqueas),
  
  n_categorias = c(
    nrow(abundancia_filo_arqueas),
    nrow(abundancia_familia_arqueas)
  ),
  
  n_muestras = ncol(asv_arqueas),
  
  lecturas_totales = c(
    sum(abundancia_filo_arqueas),
    sum(abundancia_familia_arqueas)
  )
)


print(resumen_agregacion_arqueas)


# Categorías taxonómicas identificadas

print(rownames(abundancia_filo_arqueas))

print(rownames(abundancia_familia_arqueas))

# 17.8. Composición relativa interna de las arqueas
# ------------------------------------------------------------

# Selección de muestras con detección de arqueas

muestras_con_arqueas <- colnames(asv_arqueas)[
  colSums(asv_arqueas) > 0
]


stopifnot(
  length(muestras_con_arqueas) == 73,
  
  identical(
    setdiff(colnames(asv_arqueas), muestras_con_arqueas),
    "F9"
  )
)


# Abundancia relativa interna a nivel de filo

abundancia_relativa_filo_arqueas <-
  calcular_abundancia_relativa(
    abundancia_filo_arqueas[
      ,
      muestras_con_arqueas,
      drop = FALSE
    ]
  )


# Abundancia relativa interna a nivel de familia

abundancia_relativa_familia_arqueas <-
  calcular_abundancia_relativa(
    abundancia_familia_arqueas[
      ,
      muestras_con_arqueas,
      drop = FALSE
    ]
  )


# Comprobaciones de integridad

stopifnot(
  all(
    dim(abundancia_relativa_filo_arqueas) ==
      c(10, 73)
  ),
  
  all(
    dim(abundancia_relativa_familia_arqueas) ==
      c(31, 73)
  ),
  
  !anyNA(abundancia_relativa_filo_arqueas),
  
  !anyNA(abundancia_relativa_familia_arqueas),
  
  all(
    abs(
      colSums(abundancia_relativa_filo_arqueas) - 100
    ) < 1e-8
  ),
  
  all(
    abs(
      colSums(abundancia_relativa_familia_arqueas) - 100
    ) < 1e-8
  )
)


# Resúmenes estadísticos

resumen_filo_arqueas <-
  resumir_composicion_taxonomica(
    abundancia_relativa_filo_arqueas
  )


resumen_familia_arqueas <-
  resumir_composicion_taxonomica(
    abundancia_relativa_familia_arqueas
  )


# Resultados a nivel de filo

print(resumen_filo_arqueas)


# Resultados a nivel de familia

print(resumen_familia_arqueas)

summary(resumen_filo_arqueas$media)

print(resumen_filo_arqueas)

summary(
  datos_arqueas_muestras$lecturas_arqueas[
    datos_arqueas_muestras$presencia
  ]
)

print(
  sapply(
    c(10, 50, 100, 500),
    function(umbral) {
      sum(
        datos_arqueas_muestras$lecturas_arqueas > 0 &
          datos_arqueas_muestras$lecturas_arqueas < umbral
      )
    }
  )
)

# 17.9. Sensibilidad de la composición interna de arqueas
#       a la profundidad de secuenciación
# ------------------------------------------------------------

muestras_arqueas_100 <- colnames(asv_arqueas)[
  colSums(asv_arqueas) >= 100
]


stopifnot(
  length(muestras_arqueas_100) == 59,
  
  all(
    muestras_arqueas_100 %in% muestras_con_arqueas
  )
)


# Comparación de abundancias relativas medias

comparar_sensibilidad_arqueas <- function(
    abundancias,
    muestras_seleccionadas
) {
  
  media_completa <- rowMeans(abundancias)
  
  media_sensibilidad <- rowMeans(
    abundancias[
      ,
      muestras_seleccionadas,
      drop = FALSE
    ]
  )
  
  resultado <- data.frame(
    taxon = rownames(abundancias),
    
    media_73_muestras = media_completa,
    
    media_59_muestras = media_sensibilidad,
    
    diferencia_pp =
      media_sensibilidad - media_completa,
    
    row.names = NULL
  )
  
  resultado <- resultado[
    order(
      resultado$media_73_muestras,
      decreasing = TRUE
    ),
  ]
  
  rownames(resultado) <- NULL
  
  return(resultado)
}


sensibilidad_filo_arqueas <-
  comparar_sensibilidad_arqueas(
    abundancia_relativa_filo_arqueas,
    muestras_arqueas_100
  )


sensibilidad_familia_arqueas <-
  comparar_sensibilidad_arqueas(
    abundancia_relativa_familia_arqueas,
    muestras_arqueas_100
  )


# Resultados de sensibilidad

print(sensibilidad_filo_arqueas)

print(head(sensibilidad_familia_arqueas, 15))

# 17.10. Figura de composición taxonómica interna
#        de las arqueas
# ------------------------------------------------------------

datos_figura_composicion_arqueas <- rbind(
  
  transform(
    sensibilidad_filo_arqueas,
    panel = "A. Composición a nivel de filo"
  ),
  
  transform(
    head(sensibilidad_familia_arqueas, 15),
    panel = "B. Composición a nivel de familia"
  )
  
)


# Simplificación de etiquetas taxonómicas

datos_figura_composicion_arqueas$etiqueta <- sub(
  "^No_clasificado_en_[^ ]+",
  "NC",
  datos_figura_composicion_arqueas$taxon
)


# Identificador independiente para cada panel

datos_figura_composicion_arqueas$taxon_panel <- paste(
  datos_figura_composicion_arqueas$panel,
  datos_figura_composicion_arqueas$etiqueta,
  sep = "__"
)


datos_figura_composicion_arqueas$taxon_panel <- factor(
  datos_figura_composicion_arqueas$taxon_panel,
  levels = rev(
    datos_figura_composicion_arqueas$taxon_panel
  )
)


# Comprobaciones de integridad

stopifnot(
  nrow(datos_figura_composicion_arqueas) == 25,
  
  !anyNA(datos_figura_composicion_arqueas),
  
  !anyDuplicated(
    datos_figura_composicion_arqueas$taxon_panel
  )
)


# Representación gráfica

figura_composicion_arqueas <- ggplot(
  datos_figura_composicion_arqueas,
  aes(y = taxon_panel)
) +
  
  geom_col(
    aes(
      x = media_73_muestras,
      fill = "Análisis principal (n = 73)"
    ),
    width = 0.65
  ) +
  
  geom_point(
    aes(
      x = media_59_muestras,
      colour = "Sensibilidad (n = 59)"
    ),
    shape = 18,
    size = 3
  ) +
  
  facet_wrap(
    ~ panel,
    ncol = 1,
    scales = "free_y",
    space = "free_y"
  ) +
  
  scale_y_discrete(
    labels = function(x) {
      sub("^.*?__", "", x, perl = TRUE)
    }
  ) +
  
  scale_x_continuous(
    breaks = seq(0, 50, by = 10),
    limits = c(0, 50),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  scale_fill_manual(
    values = c(
      "Análisis principal (n = 73)" = "#0072B2"
    )
  ) +
  
  scale_colour_manual(
    values = c(
      "Sensibilidad (n = 59)" = "#E69F00"
    )
  ) +
  
  labs(
    title = "Composición taxonómica interna de las arqueas",
    subtitle = paste(
      "Análisis principal y sensibilidad",
      "a la profundidad de secuenciación"
    ),
    x = "Abundancia relativa media (%)",
    y = NULL,
    fill = NULL,
    colour = NULL,
    caption = paste(
      "Sensibilidad: muestras con al menos 100 lecturas de arqueas.",
      "Panel B: 15 categorías más abundantes del análisis principal.",
      "NC: sin clasificación informativa en el rango correspondiente.",
      sep = "\n"
    )
  ) +
  
  theme_bw(base_size = 11) +
  
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    strip.background = element_rect(
      fill = "grey95"
    ),
    strip.text = element_text(
      face = "bold",
      size = 11
    ),
    axis.text.y = element_text(size = 9),
    plot.title = element_text(
      face = "bold",
      size = 13
    ),
    plot.caption = element_text(
      hjust = 0,
      size = 8
    ),
    legend.position = "bottom"
  )


print(figura_composicion_arqueas)

# 17.11. Exportación de la composición taxonómica
#        interna de las arqueas
# ------------------------------------------------------------

tablas_composicion_arqueas_exportacion <- list(
  
  resumen_agregacion_arqueas =
    resumen_agregacion_arqueas,
  
  abundancia_filo_arqueas =
    abundancia_filo_arqueas,
  
  abundancia_familia_arqueas =
    abundancia_familia_arqueas,
  
  abundancia_relativa_filo_arqueas =
    abundancia_relativa_filo_arqueas,
  
  abundancia_relativa_familia_arqueas =
    abundancia_relativa_familia_arqueas,
  
  resumen_filo_arqueas =
    resumen_filo_arqueas,
  
  resumen_familia_arqueas =
    resumen_familia_arqueas,
  
  sensibilidad_filo_arqueas =
    sensibilidad_filo_arqueas,
  
  sensibilidad_familia_arqueas =
    sensibilidad_familia_arqueas,
  
  datos_figura_composicion_arqueas =
    datos_figura_composicion_arqueas
  
)


# Exportación de tablas y matrices

for (nombre in names(tablas_composicion_arqueas_exportacion)) {
  
  tabla <- tablas_composicion_arqueas_exportacion[[nombre]]
  
  if (is.matrix(tabla)) {
    
    tabla <- data.frame(
      taxon = rownames(tabla),
      tabla,
      check.names = FALSE
    )
    
  }
  
  write.csv(
    tabla,
    file = file.path(
      "results",
      paste0(nombre, ".csv")
    ),
    row.names = FALSE
  )
}


# Exportación de la figura en PDF

ggsave(
  filename = "results/figures/composicion_interna_arqueas.pdf",
  plot = figura_composicion_arqueas,
  device = grDevices::cairo_pdf,
  width = 28,
  height = 28,
  units = "cm",
  bg = "white"
)


# Exportación de la figura en PNG

ggsave(
  filename = "results/figures/composicion_interna_arqueas.png",
  plot = figura_composicion_arqueas,
  width = 28,
  height = 28,
  units = "cm",
  dpi = 600,
  bg = "white"
)


# Comprobación de los archivos generados

archivos_composicion_arqueas <- c(
  
  file.path(
    "results",
    paste0(
      names(tablas_composicion_arqueas_exportacion),
      ".csv"
    )
  ),
  
  "results/figures/composicion_interna_arqueas.pdf",
  
  "results/figures/composicion_interna_arqueas.png"
  
)


print(
  data.frame(
    archivo = basename(archivos_composicion_arqueas),
    generado = file.exists(archivos_composicion_arqueas)
  )
)


stopifnot(
  all(file.exists(archivos_composicion_arqueas))
)

# ============================================================
# 18. SÍNTESIS GENERAL DE LA COMPOSICIÓN TAXONÓMICA
# ============================================================

# 18.1. Resumen cuantitativo general
# ------------------------------------------------------------

resumen_general_composicion <- data.frame(
  
  marcador = c("16S", "ITS"),
  
  n_muestras = c(
    ncol(asv_16s_composicion),
    ncol(asv_its_composicion)
  ),
  
  n_invernaderos =
    nrow(metadatos_composicion_invernaderos),
  
  n_propietarios =
    nrow(metadatos_composicion_propietarios),
  
  n_ASV = c(
    nrow(asv_16s_composicion),
    nrow(asv_its_composicion)
  ),
  
  lecturas_totales = c(
    sum(asv_16s_composicion),
    sum(asv_its_composicion)
  ),
  
  n_categorias_filo = c(
    nrow(abundancia_filo_16s),
    nrow(abundancia_filo_its)
  ),
  
  n_categorias_familia = c(
    nrow(abundancia_familia_16s),
    nrow(abundancia_familia_its)
  ),
  
  filo_dominante = c(
    resumen_filo_16s$taxon[1],
    resumen_filo_its$taxon[1]
  ),
  
  abundancia_media_filo_dominante = c(
    resumen_filo_16s$media[1],
    resumen_filo_its$media[1]
  ),
  
  categoria_familia_dominante = c(
    resumen_familia_16s$taxon[1],
    resumen_familia_its$taxon[1]
  ),
  
  abundancia_media_familia_dominante = c(
    resumen_familia_16s$media[1],
    resumen_familia_its$media[1]
  ),
  
  n_categorias_heatmap = c(
    nrow(matriz_heatmap_familia_16s),
    nrow(matriz_heatmap_familia_its)
  ),
  
  cobertura_media_heatmap = c(
    mean(colSums(matriz_heatmap_familia_16s)),
    mean(colSums(matriz_heatmap_familia_its))
  )
  
)


# Comprobaciones de integridad

stopifnot(
  nrow(resumen_general_composicion) == 2,
  !anyNA(resumen_general_composicion),
  all(resumen_general_composicion$n_muestras == 74),
  all(resumen_general_composicion$n_invernaderos == 26),
  all(resumen_general_composicion$n_propietarios == 18)
)


# Visualización del resumen

print(t(resumen_general_composicion), quote = FALSE)


# Exportación

write.csv(
  resumen_general_composicion,
  "results/resumen_general_composicion.csv",
  row.names = FALSE
)


stopifnot(
  file.exists("results/resumen_general_composicion.csv")
)
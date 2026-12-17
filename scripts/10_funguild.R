# ============================================================
# 10. ANALISIS FUNCIONAL FUNGICO MEDIANTE FUNGuild
# ============================================================

# 1. Importacion de datos
# 1.1. Archivos originales y base de datos de referencia

library(FUNGuildR)
library(readxl)
library(vegan)
library(permute)

taxonomia_funguild <- read.delim(
  "data/raw/taxonomy_ITS.tsv",
  check.names = FALSE,
  stringsAsFactors = FALSE
)

abundancias_funguild <- read.delim(
  "data/raw/feature-table_ITS.tsv",
  skip = 1,
  row.names = 1,
  check.names = FALSE,
  comment.char = "",
  quote = ""
)

metadata_funguild <- read_excel(
  "data/raw/20261008_MetadataINV.xlsx",
  sheet = "Ready"
)

base_funguild <- readRDS(
  "data/raw/FUNGuild/funguild_db.rds"
)

# 1.2. Validacion inicial de identificadores

ids_taxonomia_funguild <- taxonomia_funguild[["Feature ID"]]
ids_abundancias_funguild <- rownames(abundancias_funguild)

resumen_importacion_funguild <- data.frame(
  ASV_taxonomia = nrow(taxonomia_funguild),
  ASV_abundancias = nrow(abundancias_funguild),
  muestras = ncol(abundancias_funguild),
  ASV_comunes = length(intersect(
    ids_taxonomia_funguild,
    ids_abundancias_funguild
  )),
  ASV_sin_taxonomia = length(setdiff(
    ids_abundancias_funguild,
    ids_taxonomia_funguild
  )),
  ASV_sin_abundancias = length(setdiff(
    ids_taxonomia_funguild,
    ids_abundancias_funguild
  )),
  duplicados_taxonomia = sum(duplicated(
    ids_taxonomia_funguild
  )),
  registros_FUNGuild = nrow(base_funguild)
)

print(
  resumen_importacion_funguild,
  row.names = FALSE
)

# 1.3. Seleccion de muestras de suelo

soil_funguild <- metadata_funguild[
  metadata_funguild$Sampling == "Soil",
]

soil_funguild$Code <- sub(
  "-(16S|ITS2)$", "", soil_funguild$Code
)

soil_funguild$ID_invernadero <- paste(
  soil_funguild$Owner_id,
  soil_funguild$Greenhouse_id,
  sep = "__"
)

colnames(abundancias_funguild) <- sub(
  "-ITS2$", "", colnames(abundancias_funguild)
)

stopifnot(
  !anyDuplicated(soil_funguild$Code),
  !anyDuplicated(colnames(abundancias_funguild)),
  all(soil_funguild$Code %in% colnames(abundancias_funguild))
)

abundancias_suelo_funguild <- as.matrix(
  abundancias_funguild[, soil_funguild$Code, drop = FALSE]
)

abundancias_suelo_funguild <- abundancias_suelo_funguild[
  rowSums(abundancias_suelo_funguild) > 0,
  , drop = FALSE
]

taxonomia_suelo_funguild <- taxonomia_funguild[
  match(
    rownames(abundancias_suelo_funguild),
    taxonomia_funguild[["Feature ID"]]
  ),
]

stopifnot(
  identical(
    rownames(abundancias_suelo_funguild),
    taxonomia_suelo_funguild[["Feature ID"]]
  ),
  all(is.finite(abundancias_suelo_funguild)),
  all(abundancias_suelo_funguild >= 0),
  all(colSums(abundancias_suelo_funguild) > 0)
)

resumen_suelo_funguild <- data.frame(
  muestras = ncol(abundancias_suelo_funguild),
  invernaderos = length(unique(soil_funguild$ID_invernadero)),
  propietarios = length(unique(soil_funguild$Owner_id)),
  ASV_originales = nrow(abundancias_funguild),
  ASV_suelo = nrow(abundancias_suelo_funguild),
  ASV_ausentes_suelo = nrow(abundancias_funguild) -
    nrow(abundancias_suelo_funguild),
  lecturas_suelo = sum(abundancias_suelo_funguild)
)

print(resumen_suelo_funguild, row.names = FALSE)

# 2. Asignacion funcional mediante FUNGuild
# 2.1. Asignacion taxonomica a gremios ecologicos

entrada_funguild <- data.frame(
  ASV = taxonomia_suelo_funguild[["Feature ID"]],
  Taxonomy = taxonomia_suelo_funguild$Taxon,
  stringsAsFactors = FALSE
)

asignaciones_funguild <- FUNGuildR::funguild_assign(
  otu_table = entrada_funguild,
  db = base_funguild,
  tax_col = "Taxonomy",
  engine = "cpp"
)

# Comprobacion de la estructura de las asignaciones

dim(asignaciones_funguild)

names(asignaciones_funguild)

head(asignaciones_funguild, 5)

table(
  asignaciones_funguild$confidenceRanking,
  useNA = "always"
)

# 3. Control de calidad y cobertura funcional
# 3.1. Cobertura segun nivel de confianza

stopifnot(
  !anyDuplicated(asignaciones_funguild$ASV),
  identical(
    asignaciones_funguild$ASV,
    rownames(abundancias_suelo_funguild)
  )
)

asignaciones_funguild$lecturas_totales <- rowSums(
  abundancias_suelo_funguild
)

asignaciones_funguild$confianza <- ifelse(
  is.na(asignaciones_funguild$confidenceRanking),
  "Sin asignacion",
  asignaciones_funguild$confidenceRanking
)

resumen_confianza_funguild <- do.call(
  rbind,
  lapply(
    c(
      "Highly Probable",
      "Probable",
      "Possible",
      "Sin asignacion"
    ),
    function(nivel) {
      
      seleccion <- asignaciones_funguild$confianza == nivel
      
      data.frame(
        confianza = nivel,
        n_ASV = sum(seleccion),
        ASV_pct = 100 * mean(seleccion),
        lecturas = sum(
          asignaciones_funguild$lecturas_totales[seleccion]
        ),
        lecturas_pct = 100 * sum(
          asignaciones_funguild$lecturas_totales[seleccion]
        ) / sum(abundancias_suelo_funguild)
      )
    }
  )
)

print(resumen_confianza_funguild, row.names = FALSE)

# 3.2. Cobertura funcional por muestra e invernadero

seleccion_principal_funguild <-
  asignaciones_funguild$confianza %in%
  c("Probable", "Highly Probable")

seleccion_ampliada_funguild <-
  asignaciones_funguild$confianza %in%
  c("Probable", "Highly Probable", "Possible")

cobertura_muestras_funguild <- data.frame(
  Code = soil_funguild$Code,
  ID_invernadero = soil_funguild$ID_invernadero,
  Owner_id = soil_funguild$Owner_id,
  
  lecturas_totales = colSums(
    abundancias_suelo_funguild
  ),
  
  lecturas_principal = colSums(
    abundancias_suelo_funguild[
      seleccion_principal_funguild, , drop = FALSE
    ]
  ),
  
  lecturas_ampliada = colSums(
    abundancias_suelo_funguild[
      seleccion_ampliada_funguild, , drop = FALSE
    ]
  ),
  
  row.names = NULL
)

cobertura_muestras_funguild$cobertura_principal_pct <-
  100 * cobertura_muestras_funguild$lecturas_principal /
  cobertura_muestras_funguild$lecturas_totales

cobertura_muestras_funguild$cobertura_ampliada_pct <-
  100 * cobertura_muestras_funguild$lecturas_ampliada /
  cobertura_muestras_funguild$lecturas_totales

cobertura_invernaderos_funguild <- do.call(
  rbind,
  lapply(
    split(
      cobertura_muestras_funguild,
      cobertura_muestras_funguild$ID_invernadero
    ),
    function(datos) {
      data.frame(
        ID_invernadero = datos$ID_invernadero[1],
        Owner_id = datos$Owner_id[1],
        n_muestras = nrow(datos),
        cobertura_principal_media_pct =
          mean(datos$cobertura_principal_pct),
        cobertura_principal_minima_pct =
          min(datos$cobertura_principal_pct),
        cobertura_ampliada_media_pct =
          mean(datos$cobertura_ampliada_pct),
        cobertura_principal_ponderada_pct =
          100 * sum(datos$lecturas_principal) /
          sum(datos$lecturas_totales)
      )
    }
  )
)

cobertura_invernaderos_funguild <-
  cobertura_invernaderos_funguild[
    order(
      cobertura_invernaderos_funguild$
        cobertura_principal_media_pct
    ),
  ]

summary(
  cobertura_muestras_funguild[
    c("cobertura_principal_pct",
      "cobertura_ampliada_pct")
  ]
)

print(
  cobertura_invernaderos_funguild,
  row.names = FALSE
)

# 3.3. Diagnostico de baja cobertura funcional

lecturas_AM_funguild <- rowSums(
  abundancias_suelo_funguild[
    ,
    soil_funguild$ID_invernadero == "AM__AM1",
    drop = FALSE
  ]
)

diagnostico_AM_funguild <- data.frame(
  ASV = asignaciones_funguild$ASV,
  Taxonomy = asignaciones_funguild$Taxonomy,
  confianza = asignaciones_funguild$confianza,
  lecturas = lecturas_AM_funguild,
  abundancia_pct = 100 * lecturas_AM_funguild /
    sum(lecturas_AM_funguild)
)

diagnostico_AM_funguild <- diagnostico_AM_funguild[
  diagnostico_AM_funguild$lecturas > 0,
]

diagnostico_AM_funguild <- diagnostico_AM_funguild[
  order(
    diagnostico_AM_funguild$lecturas,
    decreasing = TRUE
  ),
]

print(
  head(
    diagnostico_AM_funguild[
      c("Taxonomy", "confianza",
        "lecturas", "abundancia_pct")
    ],
    10
  ),
  row.names = FALSE
)

# 3.4. Resumen de calidad funcional

resumen_calidad_funguild <- data.frame(
  n_muestras = nrow(soil_funguild),
  n_invernaderos = length(unique(
    soil_funguild$ID_invernadero
  )),
  n_propietarios = length(unique(
    soil_funguild$Owner_id
  )),
  ASV_suelo = nrow(abundancias_suelo_funguild),
  lecturas_suelo = sum(abundancias_suelo_funguild),
  ASV_principal = sum(seleccion_principal_funguild),
  ASV_ampliada = sum(seleccion_ampliada_funguild),
  cobertura_ASV_principal_pct =
    100 * mean(seleccion_principal_funguild),
  cobertura_ASV_ampliada_pct =
    100 * mean(seleccion_ampliada_funguild),
  cobertura_global_principal_pct =
    100 * sum(cobertura_muestras_funguild$lecturas_principal) /
    sum(cobertura_muestras_funguild$lecturas_totales),
  cobertura_global_ampliada_pct =
    100 * sum(cobertura_muestras_funguild$lecturas_ampliada) /
    sum(cobertura_muestras_funguild$lecturas_totales),
  cobertura_media_invernaderos_pct =
    mean(cobertura_invernaderos_funguild$
           cobertura_principal_media_pct),
  cobertura_media_invernaderos_sin_AM_pct =
    mean(cobertura_invernaderos_funguild$
           cobertura_principal_media_pct[
             cobertura_invernaderos_funguild$
               ID_invernadero != "AM__AM1"
           ]),
  abundancia_cinco_ASV_dominantes_AM_pct =
    sum(head(diagnostico_AM_funguild$abundancia_pct, 5))
)

print(
  t(resumen_calidad_funguild)
)

# 4. Caracterizacion funcional fungica
# 4.1. Inventario de categorias funcionales

inventario_categorias_funguild <- function(variable) {
  
  categorias <- asignaciones_funguild[[variable]]
  
  categorias <- trimws(categorias)
  
  categorias[
    is.na(categorias) |
      categorias %in% c("", "NULL")
  ] <- "Sin asignacion"
  
  datos <- data.frame(
    categoria = categorias,
    ASV = 1L,
    lecturas = asignaciones_funguild$lecturas_totales,
    ASV_principal = as.integer(
      seleccion_principal_funguild
    ),
    lecturas_principal =
      asignaciones_funguild$lecturas_totales *
      seleccion_principal_funguild
  )
  
  resumen <- aggregate(
    . ~ categoria,
    data = datos,
    FUN = sum
  )
  
  resumen$lecturas_pct <- 100 *
    resumen$lecturas /
    sum(abundancias_suelo_funguild)
  
  resumen$lecturas_principal_pct <- 100 *
    resumen$lecturas_principal /
    sum(abundancias_suelo_funguild)
  
  resumen[
    order(resumen$lecturas, decreasing = TRUE),
  ]
}

inventario_modos_funguild <-
  inventario_categorias_funguild("trophicMode")

inventario_gremios_funguild <-
  inventario_categorias_funguild("guild")

print(
  inventario_modos_funguild,
  row.names = FALSE
)

cat(
  "\nNumero de categorias de gremios:",
  nrow(inventario_gremios_funguild), "\n"
)

print(
  head(inventario_gremios_funguild, 15),
  row.names = FALSE
)

# 4.2. Normalizacion de etiquetas funcionales

normalizar_categorias_funguild <- function(x) {
  
  vapply(x, function(etiqueta) {
    
    if (is.na(etiqueta) ||
        trimws(etiqueta) %in% c("", "NULL")) {
      return("Sin asignacion")
    }
    
    componentes <- strsplit(
      etiqueta, "-", fixed = TRUE
    )[[1]]
    
    componentes <- trimws(
      gsub("|", "", componentes, fixed = TRUE)
    )
    
    componentes <- sort(unique(
      componentes[nzchar(componentes)]
    ))
    
    paste(componentes, collapse = "-")
    
  }, character(1), USE.NAMES = FALSE)
}

asignaciones_funguild$modo_normalizado <-
  normalizar_categorias_funguild(
    asignaciones_funguild$trophicMode
  )

asignaciones_funguild$gremio_normalizado <-
  normalizar_categorias_funguild(
    asignaciones_funguild$guild
  )

resumen_etiquetas_funguild <- data.frame(
  perfil = c("Modos troficos", "Gremios"),
  categorias_originales = c(
    nrow(inventario_modos_funguild),
    nrow(inventario_gremios_funguild)
  ),
  categorias_normalizadas = c(
    length(unique(
      asignaciones_funguild$modo_normalizado
    )),
    length(unique(
      asignaciones_funguild$gremio_normalizado
    ))
  )
)

print(resumen_etiquetas_funguild, row.names = FALSE)

print(
  table(asignaciones_funguild$modo_normalizado)
)

# 4.3. Construccion de perfiles funcionales por muestra

construir_perfil_funguild <- function(variable, seleccion) {
  
  categorias <- asignaciones_funguild[[variable]]
  
  seleccion <- seleccion &
    categorias != "Sin asignacion"
  
  matriz <- rowsum(
    abundancias_suelo_funguild[
      seleccion, , drop = FALSE
    ],
    group = categorias[seleccion]
  )
  
  stopifnot(
    all(colSums(matriz) ==
          colSums(abundancias_suelo_funguild[
            seleccion, , drop = FALSE
          ])),
    all(colSums(matriz) > 0)
  )
  
  matriz
}

perfiles_muestras_funguild <- list(
  
  Modos_principal = construir_perfil_funguild(
    "modo_normalizado",
    seleccion_principal_funguild
  ),
  
  Gremios_principal = construir_perfil_funguild(
    "gremio_normalizado",
    seleccion_principal_funguild
  ),
  
  Modos_ampliado = construir_perfil_funguild(
    "modo_normalizado",
    seleccion_ampliada_funguild
  ),
  
  Gremios_ampliado = construir_perfil_funguild(
    "gremio_normalizado",
    seleccion_ampliada_funguild
  )
)

resumen_perfiles_muestras_funguild <- data.frame(
  perfil = names(perfiles_muestras_funguild),
  categorias = sapply(
    perfiles_muestras_funguild, nrow
  ),
  muestras = sapply(
    perfiles_muestras_funguild, ncol
  ),
  lecturas = sapply(
    perfiles_muestras_funguild, sum
  )
)

print(
  resumen_perfiles_muestras_funguild,
  row.names = FALSE
)

# 4.4. Normalizacion y agregacion por invernadero

perfiles_relativos_funguild <- lapply(
  perfiles_muestras_funguild,
  function(matriz) {
    sweep(matriz, 2, colSums(matriz), "/")
  }
)

perfiles_totales_funguild <- lapply(
  perfiles_muestras_funguild,
  function(matriz) {
    sweep(
      matriz, 2,
      colSums(abundancias_suelo_funguild),
      "/"
    )
  }
)

agregar_invernaderos_funguild <- function(matriz) {
  
  grupos <- split(
    seq_len(ncol(matriz)),
    soil_funguild$ID_invernadero
  )
  
  resultado <- sapply(
    grupos,
    function(indices) {
      rowMeans(matriz[, indices, drop = FALSE])
    }
  )
  
  resultado
}

perfiles_invernaderos_funguild <- lapply(
  perfiles_relativos_funguild,
  agregar_invernaderos_funguild
)

perfiles_invernaderos_totales_funguild <- lapply(
  perfiles_totales_funguild,
  agregar_invernaderos_funguild
)

stopifnot(
  all(sapply(
    perfiles_invernaderos_funguild,
    function(matriz) {
      ncol(matriz) == 26 &&
        all(abs(colSums(matriz) - 1) < 1e-10)
    }
  ))
)

resumen_perfiles_invernaderos_funguild <- data.frame(
  perfil = names(perfiles_invernaderos_funguild),
  categorias = sapply(
    perfiles_invernaderos_funguild, nrow
  ),
  invernaderos = sapply(
    perfiles_invernaderos_funguild, ncol
  ),
  cobertura_minima_pct = sapply(
    perfiles_invernaderos_totales_funguild,
    function(matriz) 100 * min(colSums(matriz))
  ),
  cobertura_media_pct = sapply(
    perfiles_invernaderos_totales_funguild,
    function(matriz) 100 * mean(colSums(matriz))
  ),
  cobertura_maxima_pct = sapply(
    perfiles_invernaderos_totales_funguild,
    function(matriz) 100 * max(colSums(matriz))
  )
)

print(
  resumen_perfiles_invernaderos_funguild,
  row.names = FALSE
)

# 4.5. Composicion funcional predominante

resumir_composicion_funguild <- function(perfil) {
  
  matriz <- perfiles_invernaderos_funguild[[perfil]]
  matriz_total <- perfiles_invernaderos_totales_funguild[[perfil]]
  
  resumen <- data.frame(
    categoria = rownames(matriz),
    abundancia_media_asignada_pct = 100 * rowMeans(matriz),
    abundancia_mediana_asignada_pct = 100 * apply(
      matriz, 1, median
    ),
    abundancia_media_total_pct = 100 * rowMeans(matriz_total),
    prevalencia_pct = 100 * rowMeans(matriz > 0),
    CV_pct = 100 * apply(matriz, 1, sd) / rowMeans(matriz),
    row.names = NULL
  )
  
  resumen[
    order(
      resumen$abundancia_media_asignada_pct,
      decreasing = TRUE
    ),
  ]
}

composicion_modos_funguild <-
  resumir_composicion_funguild("Modos_principal")

composicion_gremios_funguild <-
  resumir_composicion_funguild("Gremios_principal")

print(
  composicion_modos_funguild,
  row.names = FALSE
)

print(
  head(composicion_gremios_funguild, 15),
  row.names = FALSE
)

# 4.6. Distancias funcionales entre invernaderos

distancias_funguild <- lapply(
  perfiles_invernaderos_funguild,
  function(matriz) {
    list(
      Bray = vegan::vegdist(
        t(matriz), method = "bray"
      ),
      Hellinger = dist(
        t(sqrt(matriz)), method = "euclidean"
      )
    )
  }
)

resumen_distancias_funguild <- do.call(
  rbind,
  lapply(
    names(distancias_funguild),
    function(perfil) {
      
      d <- distancias_funguild[[perfil]]
      
      data.frame(
        perfil = perfil,
        comparaciones = length(d$Bray),
        Bray_min = min(d$Bray),
        Bray_mediana = median(d$Bray),
        Bray_max = max(d$Bray),
        Hellinger_mediana = median(d$Hellinger),
        Spearman = cor(
          as.vector(d$Bray),
          as.vector(d$Hellinger),
          method = "spearman"
        )
      )
    }
  )
)

print(
  resumen_distancias_funguild,
  row.names = FALSE
)

# 4.7. Ordenacion funcional mediante PCoA

pcoa_funguild <- lapply(
  distancias_funguild,
  function(d) {
    list(
      Bray = vegan::wcmdscale(
        d$Bray,
        k = 2,
        eig = TRUE,
        add = "lingoes"
      ),
      Hellinger = vegan::wcmdscale(
        d$Hellinger,
        k = 2,
        eig = TRUE
      )
    )
  }
)

resumen_pcoa_funguild <- do.call(
  rbind,
  lapply(names(pcoa_funguild), function(perfil) {
    
    do.call(
      rbind,
      lapply(c("Bray", "Hellinger"), function(metrica) {
        
        modelo <- pcoa_funguild[[perfil]][[metrica]]
        
        porcentajes <- 100 * modelo$eig[1:2] /
          sum(modelo$eig[modelo$eig > 0])
        
        data.frame(
          perfil = perfil,
          metrica = metrica,
          PCoA1_pct = porcentajes[1],
          PCoA2_pct = porcentajes[2],
          acumulado_pct = sum(porcentajes),
          correccion_Lingoes = if (
            metrica == "Bray"
          ) modelo$ac else 0
        )
      })
    )
  })
)

print(resumen_pcoa_funguild, row.names = FALSE)

# 4.8. Variabilidad funcional intra e interinvernadero

variabilidad_funguild <- do.call(
  rbind,
  lapply(
    names(perfiles_relativos_funguild),
    function(perfil) {
      
      matriz <- perfiles_relativos_funguild[[perfil]]
      
      distancias <- as.matrix(
        vegan::vegdist(t(matriz), method = "bray")
      )
      
      mismo_invernadero <- outer(
        soil_funguild$ID_invernadero,
        soil_funguild$ID_invernadero,
        FUN = "=="
      )
      
      intra <- distancias[
        upper.tri(distancias) & mismo_invernadero
      ]
      
      inter <- distancias[
        upper.tri(distancias) & !mismo_invernadero
      ]
      
      data.frame(
        perfil = perfil,
        pares_intra = length(intra),
        pares_inter = length(inter),
        Bray_media_intra = mean(intra),
        Bray_media_inter = mean(inter),
        Bray_mediana_intra = median(intra),
        Bray_mediana_inter = median(inter),
        ratio_intra_inter = mean(intra) / mean(inter)
      )
    }
  )
)

print(variabilidad_funguild, row.names = FALSE)

# 5. Asociaciones funcionales con manejo y propiedades edaficas
# 5.1. Preparacion del conjunto inferencial principal

ids_principal_funguild <- setdiff(
  colnames(perfiles_invernaderos_funguild$Modos_principal),
  "AM__AM1"
)

perfiles_inferenciales_funguild <- lapply(
  perfiles_invernaderos_funguild[
    c("Modos_principal", "Gremios_principal")
  ],
  function(matriz) {
    matriz <- matriz[, ids_principal_funguild, drop = FALSE]
    matriz[rowSums(matriz) > 0, , drop = FALSE]
  }
)

soil_inferencial_funguild <- soil_funguild[
  soil_funguild$ID_invernadero %in% ids_principal_funguild,
]

distancias_inferenciales_funguild <- lapply(
  perfiles_inferenciales_funguild,
  function(matriz) {
    list(
      Bray = vegan::vegdist(t(matriz), method = "bray"),
      Hellinger = dist(t(sqrt(matriz)))
    )
  }
)

resumen_inferencial_funguild <- data.frame(
  perfil = names(perfiles_inferenciales_funguild),
  categorias = sapply(perfiles_inferenciales_funguild, nrow),
  invernaderos = sapply(perfiles_inferenciales_funguild, ncol),
  muestras = nrow(soil_inferencial_funguild),
  propietarios = length(unique(
    soil_inferencial_funguild$Owner_id
  )),
  comparaciones = sapply(
    distancias_inferenciales_funguild,
    function(d) length(d$Bray)
  )
)

print(resumen_inferencial_funguild, row.names = FALSE)

# 5.2. Preparacion de subconjuntos de manejo agricola

variables_manejo_funguild <- c(
  "Solarization_time",
  "Crop_residues",
  "Crop",
  "Sand_mulching",
  "Manure_or_compost",
  "Where_Organic_fertilizers",
  "How_organic_fertilizers"
)

subconjuntos_manejo_funguild <- lapply(
  variables_manejo_funguild,
  function(variable) {
    
    datos <- unique(data.frame(
      Owner_id = soil_inferencial_funguild$Owner_id,
      ID_invernadero =
        soil_inferencial_funguild$ID_invernadero,
      categoria = trimws(as.character(
        soil_inferencial_funguild[[variable]]
      ))
    ))
    
    grupos <- split(datos, datos$Owner_id)
    
    propietarios <- do.call(
      rbind,
      lapply(grupos, function(d) {
        
        if (anyNA(d$categoria) ||
            any(d$categoria == "") ||
            length(unique(d$categoria)) != 1) {
          return(NULL)
        }
        
        data.frame(
          Owner_id = d$Owner_id[1],
          categoria = d$categoria[1],
          n_invernaderos = length(unique(
            d$ID_invernadero
          ))
        )
      })
    )
    
    frecuencias <- table(propietarios$categoria)
    
    propietarios <- propietarios[
      propietarios$categoria %in%
        names(frecuencias[frecuencias >= 2]),
    ]
    
    propietarios$categoria <- factor(
      propietarios$categoria
    )
    
    rownames(propietarios) <- propietarios$Owner_id
    
    propietarios
  }
)

names(subconjuntos_manejo_funguild) <-
  variables_manejo_funguild

resumen_manejo_funguild <- do.call(
  rbind,
  lapply(variables_manejo_funguild, function(variable) {
    
    datos <- subconjuntos_manejo_funguild[[variable]]
    
    data.frame(
      variable = variable,
      propietarios = nrow(datos),
      invernaderos = sum(datos$n_invernaderos),
      categorias = nlevels(datos$categoria),
      minimo_propietarios_categoria =
        min(table(datos$categoria)),
      gl_residuales =
        nrow(datos) - nlevels(datos$categoria)
    )
  })
)

print(resumen_manejo_funguild, row.names = FALSE)

# 5.3. PERMANOVA de manejo agricola

perfiles_propietarios_funguild <- lapply(
  perfiles_inferenciales_funguild,
  function(matriz) {
    
    propietarios <- soil_inferencial_funguild$Owner_id[
      match(
        colnames(matriz),
        soil_inferencial_funguild$ID_invernadero
      )
    ]
    
    sapply(
      split(seq_len(ncol(matriz)), propietarios),
      function(indices) {
        rowMeans(matriz[, indices, drop = FALSE])
      }
    )
  }
)

distancias_propietarios_funguild <- lapply(
  perfiles_propietarios_funguild,
  function(matriz) {
    list(
      Bray = vegan::vegdist(t(matriz), method = "bray"),
      Hellinger = dist(t(sqrt(matriz)))
    )
  }
)

set.seed(123)

permutaciones_manejo_funguild <- lapply(
  subconjuntos_manejo_funguild,
  function(datos) {
    permute::shuffleSet(
      n = nrow(datos),
      nset = 9999,
      control = permute::how(
        within = permute::Within(type = "free")
      )
    )
  }
)

resultados_manejo_funguild <- do.call(
  rbind,
  lapply(names(distancias_propietarios_funguild),
         function(perfil) {
           
           do.call(rbind, lapply(
             c("Bray", "Hellinger"), function(metrica) {
               
               do.call(rbind, lapply(
                 variables_manejo_funguild, function(variable) {
                   
                   datos <- subconjuntos_manejo_funguild[[variable]]
                   ids <- datos$Owner_id
                   
                   distancias <- as.dist(
                     as.matrix(distancias_propietarios_funguild[[perfil]][[metrica]]
                     )[ids, ids]
                   )
                   
                   modelo <- vegan::adonis2(
                     distancias ~ categoria,
                     data = datos,
                     permutations =
                       permutaciones_manejo_funguild[[variable]]
                   )
                   
                   data.frame(
                     perfil = perfil,
                     metrica = metrica,
                     variable = variable,
                     n_propietarios = nrow(datos),
                     R2 = modelo$R2[1],
                     R2_ajustado = 1 -
                       (1 - modelo$R2[1]) *
                       (nrow(datos) - 1) / modelo$Df[2],
                     F = modelo$F[1],
                     p = modelo[["Pr(>F)"]][1]
                   )
                 }
               ))
             }
           ))
         })
)

resultados_manejo_funguild$p_BH <- ave(
  resultados_manejo_funguild$p,
  resultados_manejo_funguild$perfil,
  resultados_manejo_funguild$metrica,
  FUN = function(p) p.adjust(p, method = "BH")
)

print(
  resultados_manejo_funguild,
  row.names = FALSE
)

# 5.4. PERMDISP de manejo agricola

resultados_permdisp_funguild <- do.call(
  rbind,
  lapply(
    names(distancias_propietarios_funguild),
    function(perfil) {
      
      do.call(rbind, lapply(
        variables_manejo_funguild,
        function(variable) {
          
          datos <- subconjuntos_manejo_funguild[[variable]]
          ids <- datos$Owner_id
          
          distancias <- as.dist(
            as.matrix(
              distancias_propietarios_funguild[[perfil]]$Bray
            )[ids, ids]
          )
          
          modelo <- vegan::betadisper(
            distancias,
            group = datos$categoria,
            type = "median",
            bias.adjust = TRUE
          )
          
          contraste <- vegan::permutest(
            modelo,
            permutations =
              permutaciones_manejo_funguild[[variable]],
            pairwise = FALSE
          )
          
          data.frame(
            perfil = perfil,
            variable = variable,
            n_propietarios = nrow(datos),
            F = contraste$tab[1, "F"],
            p = contraste$tab[1, "Pr(>F)"]
          )
        }
      ))
    }
  )
)

resultados_permdisp_funguild$p_BH <- ave(
  resultados_permdisp_funguild$p,
  resultados_permdisp_funguild$perfil,
  FUN = function(p) p.adjust(p, method = "BH")
)

print(
  resultados_permdisp_funguild,
  row.names = FALSE
)

# 5.5. Preparacion de metadatos edaficos

variables_edaficas_funguild <- c(
  "pH", "EC", "TOC", "TN", "WRA",
  "CIC_Ca", "CIC_Mg", "CIC_Na", "CIC_K",
  "NOx", "PO4", "SO4", "Cl",
  "Mn", "Fe", "Cu", "Mo"
)

metadatos_invernaderos_funguild <- do.call(
  rbind,
  lapply(ids_principal_funguild, function(id) {
    
    datos <- soil_inferencial_funguild[
      soil_inferencial_funguild$ID_invernadero == id,
    ]
    
    data.frame(
      ID_invernadero = id,
      Owner_id = datos$Owner_id[1],
      n_muestras = nrow(datos),
      as.list(vapply(
        datos[variables_edaficas_funguild],
        mean,
        numeric(1)
      ))
    )
  })
)

rownames(metadatos_invernaderos_funguild) <-
  metadatos_invernaderos_funguild$ID_invernadero

stopifnot(
  identical(
    rownames(metadatos_invernaderos_funguild),
    colnames(
      perfiles_inferenciales_funguild$Modos_principal
    )
  ),
  all(is.finite(as.matrix(
    metadatos_invernaderos_funguild[
      variables_edaficas_funguild
    ]
  )))
)

resumen_edafico_funguild <- data.frame(
  invernaderos = nrow(metadatos_invernaderos_funguild),
  propietarios = length(unique(
    metadatos_invernaderos_funguild$Owner_id
  )),
  muestras = sum(
    metadatos_invernaderos_funguild$n_muestras
  ),
  variables_edaficas = length(variables_edaficas_funguild),
  valores_ausentes = sum(is.na(
    metadatos_invernaderos_funguild[
      variables_edaficas_funguild
    ]
  ))
)

print(resumen_edafico_funguild, row.names = FALSE)

# 5.6. Asociaciones edaficas globales

resultados_edaficos_globales_funguild <- do.call(
  rbind,
  lapply(names(distancias_inferenciales_funguild),
         function(perfil) {
           
           do.call(rbind, lapply(
             c("Bray", "Hellinger"), function(metrica) {
               
               distancias <-
                 distancias_inferenciales_funguild[[perfil]][[metrica]]
               
               do.call(rbind, lapply(
                 variables_edaficas_funguild, function(variable) {
                   
                   modelo <- vegan::adonis2(
                     reformulate(variable, response = "distancias"),
                     data = metadatos_invernaderos_funguild,
                     permutations = 0
                   )
                   
                   n <- nrow(metadatos_invernaderos_funguild)
                   
                   data.frame(
                     perfil = perfil,
                     metrica = metrica,
                     variable = variable,
                     n_invernaderos = n,
                     R2 = modelo$R2[1],
                     R2_ajustado = 1 -
                       (1 - modelo$R2[1]) * (n - 1) / (n - 2)
                   )
                 }
               ))
             }
           ))
         })
)

cat(
  "Numero de modelos:",
  nrow(resultados_edaficos_globales_funguild),
  "\n"
)

print(
  do.call(
    rbind,
    lapply(
      split(
        resultados_edaficos_globales_funguild,
        list(
          resultados_edaficos_globales_funguild$perfil,
          resultados_edaficos_globales_funguild$metrica
        )
      ),
      function(datos) {
        head(
          datos[order(
            datos$R2_ajustado,
            decreasing = TRUE
          ), ],
          5
        )
      }
    )
  ),
  row.names = FALSE
)

# 5.7. Asociaciones edaficas intrapropietario

bloques_edaficos_funguild <- factor(
  metadatos_invernaderos_funguild$Owner_id
)

control_edafico_funguild <- permute::how(
  within = permute::Within(type = "free"),
  blocks = bloques_edaficos_funguild,
  complete = TRUE,
  observed = FALSE,
  maxperm = 1000
)

permutaciones_edaficas_funguild <- permute::allPerms(
  nrow(metadatos_invernaderos_funguild),
  control = control_edafico_funguild
)

resultados_edaficos_intra_funguild <- do.call(
  rbind,
  lapply(names(distancias_inferenciales_funguild),
         function(perfil) {
           
           do.call(rbind, lapply(
             c("Bray", "Hellinger"), function(metrica) {
               
               distancias <-
                 distancias_inferenciales_funguild[[perfil]][[metrica]]
               
               do.call(rbind, lapply(
                 variables_edaficas_funguild, function(variable) {
                   
                   modelo <- vegan::dbrda(
                     reformulate(
                       c(variable, "Condition(factor(Owner_id))"),
                       response = "distancias"
                     ),
                     data = metadatos_invernaderos_funguild
                   )
                   
                   contraste <- anova(
                     modelo,
                     permutations = permutaciones_edaficas_funguild,
                     model = "reduced"
                   )
                   
                   data.frame(
                     perfil = perfil,
                     metrica = metrica,
                     variable = variable,
                     R2_total =
                       modelo$CCA$tot.chi / modelo$tot.chi,
                     R2_parcial =
                       modelo$CCA$tot.chi /
                       (modelo$tot.chi - modelo$pCCA$tot.chi),
                     F = contraste$F[1],
                     p = contraste[["Pr(>F)"]][1]
                   )
                 }
               ))
             }
           ))
         })
)

resultados_edaficos_intra_funguild$p_BH <- ave(
  resultados_edaficos_intra_funguild$p,
  resultados_edaficos_intra_funguild$perfil,
  resultados_edaficos_intra_funguild$metrica,
  FUN = function(p) p.adjust(p, method = "BH")
)

cat(
  "Permutaciones:", nrow(permutaciones_edaficas_funguild),
  "\nContrastes:", nrow(resultados_edaficos_intra_funguild),
  "\nSignificativos nominales:",
  sum(resultados_edaficos_intra_funguild$p < 0.05),
  "\nSignificativos BH:",
  sum(resultados_edaficos_intra_funguild$p_BH < 0.05),
  "\n"
)

print(
  head(
    resultados_edaficos_intra_funguild[
      order(resultados_edaficos_intra_funguild$p),
    ],
    15
  ),
  row.names = FALSE
)

# 5.8. Asociaciones edaficas entre propietarios

metadatos_propietarios_funguild <- aggregate(
  metadatos_invernaderos_funguild[
    variables_edaficas_funguild
  ],
  by = list(
    Owner_id = metadatos_invernaderos_funguild$Owner_id
  ),
  FUN = mean
)

rownames(metadatos_propietarios_funguild) <-
  metadatos_propietarios_funguild$Owner_id

set.seed(123)

permutaciones_entre_funguild <- permute::shuffleSet(
  n = nrow(metadatos_propietarios_funguild),
  nset = 9999,
  control = permute::how(
    within = permute::Within(type = "free")
  )
)

resultados_edaficos_entre_funguild <- do.call(
  rbind,
  lapply(names(distancias_propietarios_funguild),
         function(perfil) {
           
           ids <- metadatos_propietarios_funguild$Owner_id
           
           distancias <- as.dist(
             as.matrix(
               distancias_propietarios_funguild[[perfil]]$Bray
             )[ids, ids]
           )
           
           do.call(rbind, lapply(
             variables_edaficas_funguild, function(variable) {
               
               modelo <- vegan::adonis2(
                 reformulate(variable, response = "distancias"),
                 data = metadatos_propietarios_funguild,
                 permutations = permutaciones_entre_funguild
               )
               
               n <- nrow(metadatos_propietarios_funguild)
               
               data.frame(
                 perfil = perfil,
                 variable = variable,
                 n_propietarios = n,
                 R2 = modelo$R2[1],
                 R2_ajustado = 1 -
                   (1 - modelo$R2[1]) * (n - 1) / (n - 2),
                 F = modelo$F[1],
                 p = modelo[["Pr(>F)"]][1]
               )
             }
           ))
         })
)

resultados_edaficos_entre_funguild$p_BH <- ave(
  resultados_edaficos_entre_funguild$p,
  resultados_edaficos_entre_funguild$perfil,
  FUN = function(p) p.adjust(p, method = "BH")
)

cat(
  "Propietarios:", nrow(metadatos_propietarios_funguild),
  "\nContrastes:", nrow(resultados_edaficos_entre_funguild),
  "\nSignificativos nominales:",
  sum(resultados_edaficos_entre_funguild$p < 0.05),
  "\nSignificativos BH:",
  sum(resultados_edaficos_entre_funguild$p_BH < 0.05),
  "\n"
)

print(
  head(
    resultados_edaficos_entre_funguild[
      order(resultados_edaficos_entre_funguild$p),
    ],
    10
  ),
  row.names = FALSE
)

# 5.9. Integracion de resultados inferenciales

tablas_inferencia_funguild <- list(
  Manejo_PERMANOVA = resultados_manejo_funguild,
  Manejo_PERMDISP = resultados_permdisp_funguild,
  Edafico_intrapropietario = resultados_edaficos_intra_funguild,
  Edafico_entre_propietarios = resultados_edaficos_entre_funguild
)

resumen_inferencia_funguild <- do.call(
  rbind,
  lapply(names(tablas_inferencia_funguild), function(bloque) {
    
    datos <- tablas_inferencia_funguild[[bloque]]
    
    data.frame(
      bloque = bloque,
      contrastes = nrow(datos),
      significativos_nominales = sum(datos$p < 0.05),
      significativos_BH = sum(datos$p_BH < 0.05),
      p_minima = min(datos$p),
      p_BH_minima = min(datos$p_BH)
    )
  })
)

print(resumen_inferencia_funguild, row.names = FALSE)

cat(
  "\nTotal de contrastes:",
  sum(resumen_inferencia_funguild$contrastes),
  "\n"
)

# 6. ANALISIS DE SENSIBILIDAD
# 6.1. Preparacion de escenarios alternativos

escenarios_sensibilidad_funguild <- list(
  Incluir_AM = list(
    Modos = perfiles_invernaderos_funguild$Modos_principal,
    Gremios = perfiles_invernaderos_funguild$Gremios_principal
  ),
  Incluir_Possible = list(
    Modos = perfiles_invernaderos_funguild$Modos_ampliado[
      , ids_principal_funguild, drop = FALSE
    ],
    Gremios = perfiles_invernaderos_funguild$Gremios_ampliado[
      , ids_principal_funguild, drop = FALSE
    ]
  )
)

escenarios_sensibilidad_funguild <- lapply(
  escenarios_sensibilidad_funguild,
  function(escenario) {
    lapply(escenario, function(matriz) {
      matriz[rowSums(matriz) > 0, , drop = FALSE]
    })
  }
)

resumen_escenarios_funguild <- do.call(
  rbind,
  lapply(names(escenarios_sensibilidad_funguild),
         function(escenario) {
           
           do.call(rbind, lapply(
             names(escenarios_sensibilidad_funguild[[escenario]]),
             function(perfil) {
               
               matriz <-
                 escenarios_sensibilidad_funguild[[escenario]][[perfil]]
               
               datos <- soil_funguild[
                 soil_funguild$ID_invernadero %in% colnames(matriz),
               ]
               
               data.frame(
                 escenario = escenario,
                 perfil = perfil,
                 categorias = nrow(matriz),
                 invernaderos = ncol(matriz),
                 muestras = nrow(datos),
                 propietarios = length(unique(datos$Owner_id))
               )
             }
           ))
         })
)

print(resumen_escenarios_funguild, row.names = FALSE)

# 6.2. Sensibilidad de las asociaciones con el manejo

set.seed(123)

resultados_sensibilidad_manejo_funguild <- do.call(
  rbind,
  lapply(names(escenarios_sensibilidad_funguild),
         function(escenario) {
           
           perfiles <- escenarios_sensibilidad_funguild[[escenario]]
           
           datos_suelo <- soil_funguild[
             soil_funguild$ID_invernadero %in% colnames(perfiles$Modos),
           ]
           
           subconjuntos <- lapply(
             variables_manejo_funguild, function(variable) {
               
               datos <- unique(data.frame(
                 Owner_id = datos_suelo$Owner_id,
                 ID_invernadero = datos_suelo$ID_invernadero,
                 categoria = trimws(as.character(datos_suelo[[variable]]))
               ))
               
               grupos <- split(datos, datos$Owner_id)
               
               grupos <- Filter(function(x) {
                 all(!is.na(x$categoria) & x$categoria != "") &&
                   length(unique(x$categoria)) == 1
               }, grupos)
               
               tabla <- do.call(rbind, lapply(grupos, function(x) {
                 data.frame(
                   Owner_id = x$Owner_id[1],
                   categoria = x$categoria[1]
                 )
               }))
               
               frecuencias <- table(tabla$categoria)
               
               tabla <- tabla[
                 tabla$categoria %in%
                   names(frecuencias[frecuencias >= 2]),
               ]
               
               tabla$categoria <- factor(tabla$categoria)
               rownames(tabla) <- tabla$Owner_id
               
               tabla
             }
           )
           
           names(subconjuntos) <- variables_manejo_funguild
           
           set.seed(123)
           
           permutaciones <- lapply(subconjuntos, function(datos) {
             permute::shuffleSet(
               n = nrow(datos),
               nset = 9999,
               control = permute::how(
                 within = permute::Within(type = "free")
               )
             )
           })
           
           do.call(rbind, lapply(names(perfiles), function(perfil) {
             
             matriz <- perfiles[[perfil]]
             
             propietarios <- datos_suelo$Owner_id[
               match(colnames(matriz), datos_suelo$ID_invernadero)
             ]
             
             matriz_propietarios <- sapply(
               split(seq_len(ncol(matriz)), propietarios),
               function(indices) {
                 rowMeans(matriz[, indices, drop = FALSE])
               }
             )
             
             distancias_perfil <- list(
               Bray = vegan::vegdist(
                 t(matriz_propietarios), method = "bray"
               ),
               Hellinger = dist(t(sqrt(matriz_propietarios)))
             )
             
             do.call(rbind, lapply(
               names(distancias_perfil), function(metrica) {
                 
                 do.call(rbind, lapply(
                   variables_manejo_funguild, function(variable) {
                     
                     datos <- subconjuntos[[variable]]
                     ids <- datos$Owner_id
                     
                     distancias <- as.dist(
                       as.matrix(distancias_perfil[[metrica]])[ids, ids]
                     )
                     
                     modelo <- vegan::adonis2(
                       distancias ~ categoria,
                       data = datos,
                       permutations = permutaciones[[variable]]
                     )
                     
                     data.frame(
                       escenario = escenario,
                       perfil = paste0(perfil, "_principal"),
                       metrica = metrica,
                       variable = variable,
                       n_propietarios = nrow(datos),
                       R2 = modelo$R2[1],
                       R2_ajustado = 1 -
                         (1 - modelo$R2[1]) *
                         (nrow(datos) - 1) / modelo$Df[2],
                       F = modelo$F[1],
                       p = modelo[["Pr(>F)"]][1]
                     )
                   }
                 ))
               }
             ))
           }))
         })
)

resultados_sensibilidad_manejo_funguild$p_BH <- ave(
  resultados_sensibilidad_manejo_funguild$p,
  resultados_sensibilidad_manejo_funguild$escenario,
  resultados_sensibilidad_manejo_funguild$perfil,
  resultados_sensibilidad_manejo_funguild$metrica,
  FUN = function(p) p.adjust(p, method = "BH")
)

resumen_sensibilidad_manejo_funguild <- do.call(
  rbind,
  lapply(
    split(
      resultados_sensibilidad_manejo_funguild,
      resultados_sensibilidad_manejo_funguild$escenario
    ),
    function(datos) {
      data.frame(
        escenario = datos$escenario[1],
        contrastes = nrow(datos),
        significativos_nominales = sum(datos$p < 0.05),
        significativos_BH = sum(datos$p_BH < 0.05),
        p_minima = min(datos$p),
        p_BH_minima = min(datos$p_BH)
      )
    }
  )
)

print(
  resumen_sensibilidad_manejo_funguild,
  row.names = FALSE
)

print(
  subset(
    resultados_sensibilidad_manejo_funguild,
    p < 0.05
  ),
  row.names = FALSE
)

# 6.3. Sensibilidad edafica intrapropietario

resultados_sensibilidad_intra_funguild <- do.call(
  rbind,
  lapply(names(escenarios_sensibilidad_funguild),
         function(escenario) {
           
           perfiles <- escenarios_sensibilidad_funguild[[escenario]]
           
           ids <- colnames(perfiles$Modos)
           
           metadatos <- do.call(rbind, lapply(ids, function(id) {
             
             datos <- soil_funguild[
               soil_funguild$ID_invernadero == id,
             ]
             
             data.frame(
               ID_invernadero = id,
               Owner_id = datos$Owner_id[1],
               as.list(vapply(
                 datos[variables_edaficas_funguild],
                 mean,
                 numeric(1)
               ))
             )
           }))
           
           rownames(metadatos) <- metadatos$ID_invernadero
           
           control <- permute::how(
             within = permute::Within(type = "free"),
             blocks = factor(metadatos$Owner_id),
             complete = TRUE,
             observed = FALSE,
             maxperm = 1000
           )
           
           permutaciones <- permute::allPerms(
             nrow(metadatos),
             control = control
           )
           
           do.call(rbind, lapply(names(perfiles), function(perfil) {
             
             matriz <- perfiles[[perfil]]
             
             distancias_perfil <- list(
               Bray = vegan::vegdist(t(matriz), method = "bray"),
               Hellinger = dist(t(sqrt(matriz)))
             )
             
             do.call(rbind, lapply(
               names(distancias_perfil), function(metrica) {
                 
                 distancias <- distancias_perfil[[metrica]]
                 
                 do.call(rbind, lapply(
                   variables_edaficas_funguild, function(variable) {
                     
                     modelo <- vegan::dbrda(
                       reformulate(
                         c(variable, "Condition(factor(Owner_id))"),
                         response = "distancias"
                       ),
                       data = metadatos
                     )
                     
                     contraste <- anova(
                       modelo,
                       permutations = permutaciones,
                       model = "reduced"
                     )
                     
                     data.frame(
                       escenario = escenario,
                       perfil = paste0(perfil, "_principal"),
                       metrica = metrica,
                       variable = variable,
                       n_invernaderos = nrow(metadatos),
                       n_permutaciones = nrow(permutaciones),
                       R2_total =
                         modelo$CCA$tot.chi / modelo$tot.chi,
                       R2_parcial =
                         modelo$CCA$tot.chi /
                         (modelo$tot.chi - modelo$pCCA$tot.chi),
                       F = contraste$F[1],
                       p = contraste[["Pr(>F)"]][1]
                     )
                   }
                 ))
               }
             ))
           }))
         })
)

resultados_sensibilidad_intra_funguild$p_BH <- ave(
  resultados_sensibilidad_intra_funguild$p,
  resultados_sensibilidad_intra_funguild$escenario,
  resultados_sensibilidad_intra_funguild$perfil,
  resultados_sensibilidad_intra_funguild$metrica,
  FUN = function(p) p.adjust(p, method = "BH")
)

resumen_sensibilidad_intra_funguild <- do.call(
  rbind,
  lapply(
    split(
      resultados_sensibilidad_intra_funguild,
      resultados_sensibilidad_intra_funguild$escenario
    ),
    function(datos) {
      data.frame(
        escenario = datos$escenario[1],
        contrastes = nrow(datos),
        permutaciones = unique(datos$n_permutaciones),
        significativos_nominales = sum(datos$p < 0.05),
        significativos_BH = sum(datos$p_BH < 0.05),
        p_minima = min(datos$p),
        p_BH_minima = min(datos$p_BH)
      )
    }
  )
)

print(
  resumen_sensibilidad_intra_funguild,
  row.names = FALSE
)

print(
  subset(
    resultados_sensibilidad_intra_funguild,
    p < 0.05
  ),
  row.names = FALSE
)

# 6.4. Sensibilidad edafica entre propietarios

resultados_sensibilidad_entre_funguild <- do.call(
  rbind,
  lapply(names(escenarios_sensibilidad_funguild),
         function(escenario) {
           
           perfiles <- escenarios_sensibilidad_funguild[[escenario]]
           ids <- colnames(perfiles$Modos)
           
           metadatos <- do.call(rbind, lapply(ids, function(id) {
             
             datos <- soil_funguild[
               soil_funguild$ID_invernadero == id,
             ]
             
             data.frame(
               ID_invernadero = id,
               Owner_id = datos$Owner_id[1],
               as.list(vapply(
                 datos[variables_edaficas_funguild],
                 mean,
                 numeric(1)
               ))
             )
           }))
           
           metadatos_propietarios <- aggregate(
             metadatos[variables_edaficas_funguild],
             by = list(Owner_id = metadatos$Owner_id),
             FUN = mean
           )
           
           rownames(metadatos_propietarios) <-
             metadatos_propietarios$Owner_id
           
           set.seed(123)
           
           permutaciones <- permute::shuffleSet(
             n = nrow(metadatos_propietarios),
             nset = 9999,
             control = permute::how(
               within = permute::Within(type = "free")
             )
           )
           
           do.call(rbind, lapply(names(perfiles), function(perfil) {
             
             matriz <- perfiles[[perfil]]
             
             propietarios <- metadatos$Owner_id[
               match(colnames(matriz), metadatos$ID_invernadero)
             ]
             
             matriz_propietarios <- sapply(
               split(seq_len(ncol(matriz)), propietarios),
               function(indices) {
                 rowMeans(matriz[, indices, drop = FALSE])
               }
             )
             
             matriz_propietarios <- matriz_propietarios[
               , metadatos_propietarios$Owner_id, drop = FALSE
             ]
             
             distancias <- vegan::vegdist(
               t(matriz_propietarios),
               method = "bray"
             )
             
             do.call(rbind, lapply(
               variables_edaficas_funguild, function(variable) {
                 
                 modelo <- vegan::adonis2(
                   reformulate(variable, response = "distancias"),
                   data = metadatos_propietarios,
                   permutations = permutaciones
                 )
                 
                 n <- nrow(metadatos_propietarios)
                 
                 data.frame(
                   escenario = escenario,
                   perfil = paste0(perfil, "_principal"),
                   variable = variable,
                   n_propietarios = n,
                   R2 = modelo$R2[1],
                   R2_ajustado = 1 -
                     (1 - modelo$R2[1]) * (n - 1) / (n - 2),
                   F = modelo$F[1],
                   p = modelo[["Pr(>F)"]][1]
                 )
               }
             ))
           }))
         })
)

resultados_sensibilidad_entre_funguild$p_BH <- ave(
  resultados_sensibilidad_entre_funguild$p,
  resultados_sensibilidad_entre_funguild$escenario,
  resultados_sensibilidad_entre_funguild$perfil,
  FUN = function(p) p.adjust(p, method = "BH")
)

resumen_sensibilidad_entre_funguild <- do.call(
  rbind,
  lapply(
    split(
      resultados_sensibilidad_entre_funguild,
      resultados_sensibilidad_entre_funguild$escenario
    ),
    function(datos) {
      data.frame(
        escenario = datos$escenario[1],
        contrastes = nrow(datos),
        significativos_nominales = sum(datos$p < 0.05),
        significativos_BH = sum(datos$p_BH < 0.05),
        p_minima = min(datos$p),
        p_BH_minima = min(datos$p_BH)
      )
    }
  )
)

print(resumen_sensibilidad_intra_funguild, row.names = FALSE)
print(resumen_sensibilidad_entre_funguild, row.names = FALSE)

print(
  subset(
    resultados_sensibilidad_entre_funguild,
    p < 0.05
  ),
  row.names = FALSE
)

# 7. EXPORTACION DE RESULTADOS Y FIGURAS
# 7.1. Exportacion de tablas

dir.create("results", showWarnings = FALSE, recursive = TRUE)

tablas_exportacion_funguild <- list(
  resumen_calidad = resumen_calidad_funguild,
  confianza = resumen_confianza_funguild,
  cobertura_muestras = cobertura_muestras_funguild,
  cobertura_invernaderos = cobertura_invernaderos_funguild,
  diagnostico_AM = diagnostico_AM_funguild,
  asignaciones_ASV = asignaciones_funguild,
  inventario_modos = inventario_modos_funguild,
  inventario_gremios = inventario_gremios_funguild,
  resumen_etiquetas = resumen_etiquetas_funguild,
  perfiles_muestras = resumen_perfiles_muestras_funguild,
  perfiles_invernaderos = resumen_perfiles_invernaderos_funguild,
  composicion_modos = composicion_modos_funguild,
  composicion_gremios = composicion_gremios_funguild,
  distancias = resumen_distancias_funguild,
  PCoA = resumen_pcoa_funguild,
  variabilidad_intra_inter = variabilidad_funguild,
  resumen_inferencial = resumen_inferencial_funguild,
  subconjuntos_manejo = resumen_manejo_funguild,
  manejo_PERMANOVA = resultados_manejo_funguild,
  manejo_PERMDISP = resultados_permdisp_funguild,
  edafico_global = resultados_edaficos_globales_funguild,
  edafico_intrapropietario = resultados_edaficos_intra_funguild,
  edafico_entre_propietarios = resultados_edaficos_entre_funguild,
  resumen_inferencia = resumen_inferencia_funguild,
  escenarios_sensibilidad = resumen_escenarios_funguild,
  sensibilidad_manejo = resultados_sensibilidad_manejo_funguild,
  sensibilidad_edafica_intra = resultados_sensibilidad_intra_funguild,
  sensibilidad_edafica_entre = resultados_sensibilidad_entre_funguild
)

archivos_tablas_funguild <- file.path(
  "results",
  paste0(
    "funguild_",
    names(tablas_exportacion_funguild),
    ".csv"
  )
)

for (i in seq_along(tablas_exportacion_funguild)) {
  write.csv(
    tablas_exportacion_funguild[[i]],
    archivos_tablas_funguild[i],
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

cat(
  "Tablas exportadas:",
  sum(file.exists(archivos_tablas_funguild)),
  "\nArchivos vacios:",
  sum(file.info(archivos_tablas_funguild)$size == 0),
  "\n"
)

# 7.2. Figura de cobertura y confianza funcional

library(ggplot2)
library(patchwork)

dir.create(
  "results/figures",
  showWarnings = FALSE,
  recursive = TRUE
)

datos_confianza_figura_funguild <- data.frame(
  confianza = factor(
    c("Highly Probable", "Probable", "Possible",
      "Sin asignacion"),
    levels = c("Highly Probable", "Probable",
               "Possible", "Sin asignacion")
  ),
  lecturas = c(
    sum(asignaciones_funguild$lecturas_totales[
      asignaciones_funguild$confianza == "Highly Probable"
    ]),
    sum(asignaciones_funguild$lecturas_totales[
      asignaciones_funguild$confianza == "Probable"
    ]),
    sum(asignaciones_funguild$lecturas_totales[
      asignaciones_funguild$confianza == "Possible"
    ]),
    sum(asignaciones_funguild$lecturas_totales[
      asignaciones_funguild$confianza == "Sin asignacion"
    ])
  )
)

datos_confianza_figura_funguild$porcentaje <-
  100 * datos_confianza_figura_funguild$lecturas /
  sum(datos_confianza_figura_funguild$lecturas)

panel_confianza_funguild <- ggplot(
  datos_confianza_figura_funguild,
  aes(confianza, porcentaje, fill = confianza)
) +
  geom_col(width = 0.7) +
  geom_text(
    aes(label = sprintf("%.1f%%", porcentaje)),
    hjust = -0.15,
    size = 3.8
  ) +
  coord_flip() +
  scale_x_discrete(limits = rev) +
  scale_y_continuous(
    limits = c(0, 100),
    expand = expansion(mult = c(0, 0.02))
  ) +
  scale_fill_manual(values = c(
    "Highly Probable" = "#2166AC",
    "Probable" = "#67A9CF",
    "Possible" = "#E6AB02",
    "Sin asignacion" = "#BDBDBD"
  )) +
  labs(
    x = NULL,
    y = "Lecturas fungicas (%)",
    title = "Confianza de las asignaciones"
  ) +
  theme_bw(base_size = 12) +
  theme(legend.position = "none")

datos_cobertura_figura_funguild <-
  cobertura_invernaderos_funguild

datos_cobertura_figura_funguild$ID_invernadero <-
  with(
    datos_cobertura_figura_funguild,
    reorder(
      ID_invernadero,
      cobertura_principal_media_pct
    )
  )

panel_cobertura_funguild <- ggplot(
  datos_cobertura_figura_funguild,
  aes(y = ID_invernadero)
) +
  geom_segment(
    aes(
      x = cobertura_principal_media_pct,
      xend = cobertura_ampliada_media_pct,
      yend = ID_invernadero
    ),
    colour = "grey65"
  ) +
  geom_point(
    aes(
      x = cobertura_principal_media_pct,
      colour = "Principal"
    ),
    size = 2.5
  ) +
  geom_point(
    aes(
      x = cobertura_ampliada_media_pct,
      colour = "Ampliado"
    ),
    size = 2.5
  ) +
  geom_point(
    data = subset(
      datos_cobertura_figura_funguild,
      ID_invernadero == "AM__AM1"
    ),
    aes(x = cobertura_principal_media_pct),
    shape = 1,
    colour = "#B2182B",
    size = 5,
    stroke = 1.2
  ) +
  scale_colour_manual(values = c(
    "Principal" = "#2166AC",
    "Ampliado" = "#E6AB02"
  )) +
  scale_x_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20)
  ) +
  labs(
    x = "Cobertura funcional media (%)",
    y = "Invernadero",
    colour = "Criterio",
    title = "Cobertura por invernadero"
  ) +
  theme_bw(base_size = 12) +
  theme(legend.position = "bottom")

figura_cobertura_funguild <-
  panel_confianza_funguild +
  panel_cobertura_funguild +
  plot_layout(widths = c(1, 1.5)) +
  plot_annotation(tag_levels = "A")

ggsave(
  "results/figures/funguild_cobertura.pdf",
  figura_cobertura_funguild,
  width = 13,
  height = 9,
  units = "in"
)

ggsave(
  "results/figures/funguild_cobertura.png",
  figura_cobertura_funguild,
  width = 13,
  height = 9,
  units = "in",
  dpi = 300
)

print(figura_cobertura_funguild)

# 7.3. Figura de composicion funcional

matriz_modos_figura_funguild <-
  perfiles_invernaderos_funguild$Modos_principal

matriz_gremios_figura_funguild <-
  perfiles_invernaderos_funguild$Gremios_principal

top_gremios_funguild <- names(
  sort(
    rowMeans(matriz_gremios_figura_funguild),
    decreasing = TRUE
  )
)[1:10]

matriz_gremios_reducida_funguild <- rbind(
  matriz_gremios_figura_funguild[
    top_gremios_funguild, , drop = FALSE
  ],
  "Otros gremios" = colSums(
    matriz_gremios_figura_funguild[
      setdiff(
        rownames(matriz_gremios_figura_funguild),
        top_gremios_funguild
      ), , drop = FALSE
    ]
  )
)

preparar_composicion_figura_funguild <- function(matriz) {
  
  datos <- as.data.frame(as.table(matriz))
  
  names(datos) <- c(
    "Categoria", "Invernadero", "Abundancia"
  )
  
  datos$Abundancia <- 100 * datos$Abundancia
  
  datos$Categoria <- factor(
    datos$Categoria,
    levels = names(sort(
      rowMeans(matriz),
      decreasing = TRUE
    ))
  )
  
  datos
}

datos_modos_figura_funguild <-
  preparar_composicion_figura_funguild(
    matriz_modos_figura_funguild
  )

datos_gremios_figura_funguild <-
  preparar_composicion_figura_funguild(
    matriz_gremios_reducida_funguild
  )

colores_modos_funguild <- c(
  "Saprotroph" = "#1B9E77",
  "Pathotroph" = "#D95F02",
  "Symbiotroph" = "#7570B3",
  "Pathotroph-Saprotroph" = "#E6AB02",
  "Pathotroph-Symbiotroph" = "#E7298A",
  "Saprotroph-Symbiotroph" = "#66A61E",
  "Pathotroph-Saprotroph-Symbiotroph" = "#A6761D"
)

colores_gremios_funguild <- setNames(
  grDevices::hcl.colors(10, palette = "Dark 3"),
  top_gremios_funguild
)

colores_gremios_funguild <- c(
  colores_gremios_funguild,
  "Otros gremios" = "#BDBDBD"
)

panel_composicion_modos_funguild <- ggplot(
  datos_modos_figura_funguild,
  aes(Invernadero, Abundancia, fill = Categoria)
) +
  geom_col(width = 0.85) +
  scale_fill_manual(values = colores_modos_funguild) +
  scale_y_continuous(
    breaks = seq(0, 100, 25),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    x = NULL,
    y = "Abundancia relativa asignada (%)",
    fill = "Modo trofico",
    title = "Composicion de modos troficos"
  ) +
  theme_bw(base_size = 12) +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    legend.position = "right",
    panel.grid.major.x = element_blank()
  )

panel_composicion_gremios_funguild <- ggplot(
  datos_gremios_figura_funguild,
  aes(Invernadero, Abundancia, fill = Categoria)
) +
  geom_col(width = 0.85) +
  scale_fill_manual(
    values = colores_gremios_funguild,
    labels = function(x) {
      vapply(
        x,
        function(z) paste(strwrap(z, width = 38),
                          collapse = "\n"),
        character(1)
      )
    }
  ) +
  scale_y_continuous(
    breaks = seq(0, 100, 25),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    x = "Invernadero",
    y = "Abundancia relativa asignada (%)",
    fill = "Gremio ecologico",
    title = "Composicion de los principales gremios"
  ) +
  theme_bw(base_size = 12) +
  theme(
    axis.text.x = element_text(
      angle = 90, hjust = 1, vjust = 0.5
    ),
    legend.position = "right",
    legend.text = element_text(size = 9),
    panel.grid.major.x = element_blank()
  )

figura_composicion_funguild <-
  panel_composicion_modos_funguild /
  panel_composicion_gremios_funguild +
  plot_annotation(tag_levels = "A")

ggsave(
  "results/figures/funguild_composicion.pdf",
  figura_composicion_funguild,
  width = 16,
  height = 11,
  units = "in"
)

ggsave(
  "results/figures/funguild_composicion.png",
  figura_composicion_funguild,
  width = 16,
  height = 11,
  units = "in",
  dpi = 300
)

print(figura_composicion_funguild)

# 7.4. Figura de ordenacion PCoA

preparar_pcoa_figura_funguild <- function(perfil) {
  
  ordenacion <- pcoa_funguild[[perfil]]$Bray
  
  datos <- as.data.frame(ordenacion$points)
  
  names(datos)[1:2] <- c("PCoA1", "PCoA2")
  
  datos$ID_invernadero <- rownames(datos)
  
  datos$Where_Organic_fertilizers <-
    soil_funguild$Where_Organic_fertilizers[
      match(
        datos$ID_invernadero,
        soil_funguild$ID_invernadero
      )
    ]
  
  datos
}

crear_panel_pcoa_funguild <- function(perfil, titulo) {
  
  datos <- preparar_pcoa_figura_funguild(perfil)
  
  ordenacion <- pcoa_funguild[[perfil]]$Bray
  
  porcentaje <- 100 *
    ordenacion$eig[1:2] /
    sum(ordenacion$eig[ordenacion$eig > 0])
  
  ggplot(
    datos,
    aes(PCoA1, PCoA2, colour = Where_Organic_fertilizers)
  ) +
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
    geom_point(size = 3.5) +
    geom_point(
      data = subset(
        datos,
        ID_invernadero == "AM__AM1"
      ),
      shape = 1,
      colour = "#B2182B",
      size = 6,
      stroke = 1.2
    ) +
    geom_text(
      data = subset(
        datos,
        ID_invernadero == "AM__AM1"
      ),
      aes(label = ID_invernadero),
      colour = "#B2182B",
      vjust = if (perfil == "Gremios_principal") 2 else -1.5,
      size = 3.5
    ) +
    scale_colour_brewer(palette = "Dark2") +
    labs(
      x = sprintf("PCoA1 (%.1f%%)", porcentaje[1]),
      y = sprintf("PCoA2 (%.1f%%)", porcentaje[2]),
      colour = "Localización de la fertilización orgánica",
      title = titulo
    ) +
    coord_equal() +
    theme_bw(base_size = 12)
}

panel_pcoa_modos_funguild <-
  crear_panel_pcoa_funguild(
    "Modos_principal",
    "Modos troficos"
  )

panel_pcoa_gremios_funguild <-
  crear_panel_pcoa_funguild(
    "Gremios_principal",
    "Gremios ecologicos"
  )

figura_pcoa_funguild <- (
  panel_pcoa_modos_funguild +
    panel_pcoa_gremios_funguild +
    plot_layout(guides = "collect") +
    plot_annotation(tag_levels = "A")
) & theme(legend.position = "bottom")

ggsave(
  "results/figures/funguild_pcoa.pdf",
  figura_pcoa_funguild,
  width = 13,
  height = 6,
  units = "in"
)

ggsave(
  "results/figures/funguild_pcoa.png",
  figura_pcoa_funguild,
  width = 13,
  height = 6,
  units = "in",
  dpi = 300
)

print(figura_pcoa_funguild)

# 8. REPRODUCIBILIDAD Y VALIDACION
# 8.1. Versiones y base de datos

paquetes_funguild <- c(
  "FUNGuildR", "readxl", "vegan",
  "permute", "ggplot2", "patchwork"
)

versiones_funguild <- data.frame(
  componente = c("R", paquetes_funguild),
  version = c(
    as.character(getRversion()),
    vapply(
      paquetes_funguild,
      function(x) as.character(packageVersion(x)),
      character(1)
    )
  )
)

descripcion_funguild <- packageDescription("FUNGuildR")

sha_funguild <- descripcion_funguild$RemoteSha

if (is.null(sha_funguild)) {
  sha_funguild <- "No disponible"
}

documentacion_db_funguild <- data.frame(
  parametro = c(
    "Repositorio FUNGuildR",
    "Commit FUNGuildR",
    "Fecha descarga base de datos",
    "Archivo base de datos",
    "Registros",
    "Columnas",
    "MD5"
  ),
  valor = c(
    "https://github.com/brendanf/FUNGuildR",
    sha_funguild,
    "2026-12-15",
    "data/raw/FUNGuild/funguild_db.rds",
    nrow(base_funguild),
    ncol(base_funguild),
    unname(tools::md5sum(
      "data/raw/FUNGuild/funguild_db.rds"
    ))
  )
)

write.csv(
  versiones_funguild,
  "results/funguild_versiones.csv",
  row.names = FALSE
)

write.csv(
  documentacion_db_funguild,
  "results/funguild_documentacion_db.csv",
  row.names = FALSE
)

print(versiones_funguild, row.names = FALSE)
print(documentacion_db_funguild, row.names = FALSE)

# 8.2. Decisiones metodologicas

decisiones_funguild <- data.frame(
  criterio = c(
    "Unidad de analisis",
    "Confianza principal",
    "Denominador funcional",
    "Exclusion inferencial",
    "Normalizacion de etiquetas",
    "Asignaciones multiples",
    "Sensibilidad",
    "Interpretacion funcional"
  ),
  decision = c(
    "Invernadero; control de dependencia por propietario",
    "Highly Probable y Probable",
    "Lecturas asignadas; normalizacion por muestra y media por invernadero",
    "AM__AM1 por cobertura funcional media del 4.72%",
    "Ordenacion de categorias, eliminacion de duplicados y barras verticales; significado original de las barras no verificado",
    "Conservacion de categorias combinadas sin duplicar lecturas",
    "Inclusion de AM__AM1 e inclusion de Possible por separado",
    "Funciones ecologicas potenciales, no actividad biologica demostrada"
  )
)

write.csv(
  decisiones_funguild,
  "results/funguild_decisiones_metodologicas.csv",
  row.names = FALSE
)

cat(
  "Decisiones documentadas:",
  nrow(decisiones_funguild),
  "\n"
)

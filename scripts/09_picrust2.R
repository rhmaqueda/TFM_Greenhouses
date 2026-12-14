# ============================================================
# 09. ANALISIS FUNCIONAL MEDIANTE PICRUSt2
# ============================================================
# Proyecto: TFM_Greenhouses
# Unidad principal de analisis: invernadero
# Potencial funcional predicho de comunidades procariotas
# ============================================================

# 1. IMPORTACION E INSPECCION DE DATOS

# 1.1. Importacion de resultados originales

ruta_picrust <- "data/raw/PICRUST2"

archivos_picrust <- c(
  pathways = "pathway_out/path_abun_unstrat.tsv.gz",
  EC = "EC_metagenome_out/pred_metagenome_unstrat.tsv.gz",
  KO = "KO_metagenome_out/pred_metagenome_unstrat.tsv.gz",
  seqtab = "EC_metagenome_out/seqtab_norm.tsv.gz",
  NSTI = "EC_metagenome_out/weighted_nsti.tsv.gz"
)

datos_picrust <- lapply(
  file.path(ruta_picrust, archivos_picrust),
  function(archivo) {
    read.delim(
      archivo,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  }
)

names(datos_picrust) <- names(archivos_picrust)

# 1.2. Inspeccion inicial

lapply(datos_picrust, function(x) {
  list(
    dimensiones = dim(x),
    primeras_columnas = head(colnames(x), 6),
    primeros_valores = head(x[, 1:min(4, ncol(x))], 3)
  )
})

# 1.3. Validacion de la estructura de los datos

muestras_picrust <- lapply(
  datos_picrust[c("pathways", "EC", "KO", "seqtab")],
  function(x) colnames(x)[-1]
)

muestras_picrust$NSTI <- datos_picrust$NSTI$sample

validacion_picrust <- do.call(
  rbind,
  lapply(names(datos_picrust), function(nombre) {
    tabla <- datos_picrust[[nombre]]
    valores <- as.matrix(tabla[, -1, drop = FALSE])
    
    data.frame(
      tabla = nombre,
      n_muestras = length(muestras_picrust[[nombre]]),
      muestras_duplicadas = anyDuplicated(
        muestras_picrust[[nombre]]
      ),
      identificadores_duplicados = anyDuplicated(tabla[[1]]),
      mismas_muestras = setequal(
        muestras_picrust[[nombre]],
        muestras_picrust$EC
      ),
      mismo_orden = identical(
        muestras_picrust[[nombre]],
        muestras_picrust$EC
      ),
      valores_no_finitos = sum(!is.finite(valores)),
      valores_negativos = sum(valores < 0, na.rm = TRUE)
    )
  })
)

print(validacion_picrust, row.names = FALSE)

# 1.4. Importacion y seleccion de metadatos

metadata_picrust <- readxl::read_excel(
  "data/raw/20261008_MetadataINV.xlsx",
  sheet = "Ready"
)

soil_picrust <- metadata_picrust[
  metadata_picrust$Sampling == "Soil", 
]

soil_picrust$Code <- sub(
  "-(16S|ITS2)$", "", soil_picrust$Code
)

soil_picrust$ID_invernadero <- paste(
  soil_picrust$Owner_id,
  soil_picrust$Greenhouse_id,
  sep = "__"
)

# Correspondencia de muestras

muestras_adicionales_picrust <- setdiff(
  muestras_picrust$EC,
  soil_picrust$Code
)

muestras_ausentes_picrust <- setdiff(
  soil_picrust$Code,
  muestras_picrust$EC
)

list(
  n_muestras_suelo = nrow(soil_picrust),
  n_invernaderos = length(unique(soil_picrust$ID_invernadero)),
  n_propietarios = length(unique(soil_picrust$Owner_id)),
  duplicados = anyDuplicated(soil_picrust$Code),
  muestras_adicionales = muestras_adicionales_picrust,
  muestras_ausentes = muestras_ausentes_picrust
)

# Identificacion de las muestras adicionales

metadata_picrust[
  sub("-(16S|ITS2)$", "", metadata_picrust$Code) %in%
    muestras_adicionales_picrust,
  c("Code", "Sampling")
]

# 1.5. Normalizacion de identificadores de PICRUSt2

for (nombre in c("pathways", "EC", "KO", "seqtab")) {
  colnames(datos_picrust[[nombre]])[-1] <- sub(
    "-(16S|ITS2)$", "",
    colnames(datos_picrust[[nombre]])[-1]
  )
}

datos_picrust$NSTI$sample <- sub(
  "-(16S|ITS2)$", "",
  datos_picrust$NSTI$sample
)

muestras_picrust <- lapply(
  datos_picrust[c("pathways", "EC", "KO", "seqtab")],
  function(x) colnames(x)[-1]
)

muestras_picrust$NSTI <- datos_picrust$NSTI$sample

muestras_adicionales_picrust <- setdiff(
  muestras_picrust$EC,
  soil_picrust$Code
)

muestras_ausentes_picrust <- setdiff(
  soil_picrust$Code,
  muestras_picrust$EC
)

list(
  duplicados = sapply(muestras_picrust, anyDuplicated),
  muestras_coincidentes = sum(
    soil_picrust$Code %in% muestras_picrust$EC
  ),
  muestras_adicionales = muestras_adicionales_picrust,
  muestras_ausentes = muestras_ausentes_picrust
)

# 1.6. Seleccion y alineacion de muestras de suelo

matrices_suelo_picrust <- lapply(
  datos_picrust[c("pathways", "EC", "KO", "seqtab")],
  function(tabla) {
    matriz <- as.matrix(
      tabla[, soil_picrust$Code, drop = FALSE]
    )
    rownames(matriz) <- tabla[[1]]
    matriz
  }
)

nsti_suelo_picrust <- datos_picrust$NSTI[
  match(soil_picrust$Code, datos_picrust$NSTI$sample),
  , drop = FALSE
]

# Validacion de dimensiones y alineacion

lapply(matrices_suelo_picrust, dim)

sapply(matrices_suelo_picrust, function(matriz) {
  identical(colnames(matriz), soil_picrust$Code)
})

dim(nsti_suelo_picrust)

identical(nsti_suelo_picrust$sample, soil_picrust$Code)

# ============================================================
# 2. EVALUACION DE LA CALIDAD DE LAS PREDICCIONES
# ============================================================

# 2.1. Caracterizacion del NSTI ponderado

resumen_nsti_picrust <- data.frame(
  n_muestras = nrow(nsti_suelo_picrust),
  minimo = min(nsti_suelo_picrust$weighted_NSTI),
  P5 = quantile(nsti_suelo_picrust$weighted_NSTI, 0.05),
  Q1 = quantile(nsti_suelo_picrust$weighted_NSTI, 0.25),
  mediana = median(nsti_suelo_picrust$weighted_NSTI),
  media = mean(nsti_suelo_picrust$weighted_NSTI),
  Q3 = quantile(nsti_suelo_picrust$weighted_NSTI, 0.75),
  P95 = quantile(nsti_suelo_picrust$weighted_NSTI, 0.95),
  maximo = max(nsti_suelo_picrust$weighted_NSTI),
  desviacion_estandar = sd(nsti_suelo_picrust$weighted_NSTI),
  row.names = NULL
)

print(resumen_nsti_picrust, row.names = FALSE)

# 2.2. Caracterizacion del NSTI por invernadero

nsti_suelo_picrust$ID_invernadero <- soil_picrust$ID_invernadero
nsti_suelo_picrust$Owner_id <- soil_picrust$Owner_id

nsti_invernaderos_picrust <- do.call(
  rbind,
  lapply(
    split(
      nsti_suelo_picrust,
      nsti_suelo_picrust$ID_invernadero
    ),
    function(x) {
      data.frame(
        ID_invernadero = x$ID_invernadero[1],
        Owner_id = x$Owner_id[1],
        n_muestras = nrow(x),
        NSTI_medio = mean(x$weighted_NSTI),
        NSTI_mediano = median(x$weighted_NSTI),
        NSTI_minimo = min(x$weighted_NSTI),
        NSTI_maximo = max(x$weighted_NSTI),
        NSTI_amplitud = diff(range(x$weighted_NSTI))
      )
    }
  )
)

rownames(nsti_invernaderos_picrust) <- NULL

print(nsti_invernaderos_picrust, row.names = FALSE)

summary(nsti_invernaderos_picrust$NSTI_medio)
summary(nsti_invernaderos_picrust$NSTI_amplitud)

# 2.3. Evaluacion de la cobertura de ASV

asv_originales_picrust <- read.delim(
  "data/raw/feature_table.tsv",
  skip = 1,
  row.names = 1,
  check.names = FALSE,
  comment.char = "",
  quote = ""
)

colnames(asv_originales_picrust) <- sub(
  "-(16S|ITS2)$", "",
  colnames(asv_originales_picrust)
)

asv_originales_picrust <- asv_originales_picrust[
  , soil_picrust$Code, drop = FALSE
]

asv_originales_picrust <- asv_originales_picrust[
  rowSums(asv_originales_picrust) > 0,
  , drop = FALSE
]

asv_predichas_picrust <- rownames(
  matrices_suelo_picrust$seqtab
)[rowSums(matrices_suelo_picrust$seqtab) > 0]

asv_comunes_picrust <- intersect(
  rownames(asv_originales_picrust),
  asv_predichas_picrust
)

list(
  ASV_originales = nrow(asv_originales_picrust),
  ASV_predichas = length(asv_predichas_picrust),
  ASV_coincidentes = length(asv_comunes_picrust),
  ASV_predichas_no_reconocidas = length(
    setdiff(
      asv_predichas_picrust,
      rownames(asv_originales_picrust)
    )
  ),
  cobertura_ASV_pct = 100 *
    length(asv_comunes_picrust) /
    nrow(asv_originales_picrust)
)

# 2.4. Cobertura ponderada por abundancia original

lecturas_totales_picrust <- colSums(
  asv_originales_picrust
)

lecturas_representadas_picrust <- colSums(
  as.matrix(
    asv_originales_picrust[
      asv_comunes_picrust, , drop = FALSE
    ]
  ) *
    (matrices_suelo_picrust$seqtab[
      asv_comunes_picrust, , drop = FALSE
    ] > 0)
)

cobertura_muestras_picrust <- data.frame(
  Code = soil_picrust$Code,
  ID_invernadero = soil_picrust$ID_invernadero,
  Owner_id = soil_picrust$Owner_id,
  lecturas_totales = lecturas_totales_picrust,
  lecturas_representadas = lecturas_representadas_picrust,
  cobertura_pct = 100 *
    lecturas_representadas_picrust /
    lecturas_totales_picrust,
  row.names = NULL
)

summary(cobertura_muestras_picrust$cobertura_pct)

# Cobertura global ponderada por lecturas

100 * sum(lecturas_representadas_picrust) /
  sum(lecturas_totales_picrust)

# Cinco muestras con menor cobertura

head(
  cobertura_muestras_picrust[
    order(cobertura_muestras_picrust$cobertura_pct),
  ],
  5
)

# 2.5. Evaluacion conjunta de cobertura y NSTI

cobertura_invernaderos_picrust <- do.call(
  rbind,
  lapply(
    split(
      cobertura_muestras_picrust,
      cobertura_muestras_picrust$ID_invernadero
    ),
    function(x) {
      data.frame(
        ID_invernadero = x$ID_invernadero[1],
        cobertura_media_pct = mean(x$cobertura_pct),
        cobertura_minima_pct = min(x$cobertura_pct),
        cobertura_maxima_pct = max(x$cobertura_pct),
        cobertura_ponderada_pct = 100 *
          sum(x$lecturas_representadas) /
          sum(x$lecturas_totales)
      )
    }
  )
)

calidad_invernaderos_picrust <- merge(
  nsti_invernaderos_picrust,
  cobertura_invernaderos_picrust,
  by = "ID_invernadero"
)

calidad_invernaderos_picrust <-
  calidad_invernaderos_picrust[
    order(calidad_invernaderos_picrust$cobertura_media_pct),
  ]

rownames(calidad_invernaderos_picrust) <- NULL

print(
  calidad_invernaderos_picrust[
    , c(
      "ID_invernadero",
      "n_muestras",
      "NSTI_medio",
      "cobertura_media_pct",
      "cobertura_minima_pct",
      "cobertura_ponderada_pct"
    )
  ],
  row.names = FALSE
)

summary(calidad_invernaderos_picrust$cobertura_media_pct)

# 2.6. Resumen global del control de calidad

resumen_calidad_picrust <- data.frame(
  n_muestras = nrow(soil_picrust),
  n_invernaderos = nrow(calidad_invernaderos_picrust),
  n_propietarios = length(unique(soil_picrust$Owner_id)),
  ASV_originales = nrow(asv_originales_picrust),
  ASV_representadas = length(asv_comunes_picrust),
  ASV_no_representadas = nrow(asv_originales_picrust) -
    length(asv_comunes_picrust),
  cobertura_ASV_pct = 100 *
    length(asv_comunes_picrust) /
    nrow(asv_originales_picrust),
  cobertura_global_lecturas_pct = 100 *
    sum(lecturas_representadas_picrust) /
    sum(lecturas_totales_picrust),
  cobertura_media_muestras_pct = mean(
    cobertura_muestras_picrust$cobertura_pct
  ),
  cobertura_media_invernaderos_pct = mean(
    calidad_invernaderos_picrust$cobertura_media_pct
  ),
  NSTI_medio_muestras = mean(
    nsti_suelo_picrust$weighted_NSTI
  ),
  NSTI_medio_invernaderos = mean(
    calidad_invernaderos_picrust$NSTI_medio
  ),
  invernaderos_cobertura_inferior_95 = sum(
    calidad_invernaderos_picrust$cobertura_media_pct < 95
  )
)

print(t(resumen_calidad_picrust))

bloque_2_completado_picrust <- TRUE

# ============================================================
# 3. PREPARACION Y CARACTERIZACION DE PERFILES FUNCIONALES
# ============================================================

# 3.1. Eliminacion de funciones sin representacion en suelo

matrices_funcionales_picrust <- lapply(
  matrices_suelo_picrust[c("pathways", "EC", "KO")],
  function(matriz) {
    matriz[rowSums(matriz) > 0, , drop = FALSE]
  }
)

resumen_depuracion_picrust <- do.call(
  rbind,
  lapply(names(matrices_funcionales_picrust), function(nombre) {
    original <- matrices_suelo_picrust[[nombre]]
    depurada <- matrices_funcionales_picrust[[nombre]]
    
    data.frame(
      perfil = nombre,
      funciones_originales = nrow(original),
      funciones_retenidas = nrow(depurada),
      funciones_eliminadas = nrow(original) - nrow(depurada),
      n_muestras = ncol(depurada),
      muestras_sin_abundancia = sum(colSums(depurada) == 0),
      conservacion_abundancia = isTRUE(
        all.equal(colSums(original), colSums(depurada))
      )
    )
  })
)

print(resumen_depuracion_picrust, row.names = FALSE)

# 3.2. Normalizacion de perfiles funcionales por muestra

perfiles_relativos_picrust <- lapply(
  matrices_funcionales_picrust,
  function(matriz) {
    sweep(matriz, 2, colSums(matriz), FUN = "/")
  }
)

validacion_normalizacion_picrust <- do.call(
  rbind,
  lapply(names(perfiles_relativos_picrust), function(nombre) {
    matriz <- perfiles_relativos_picrust[[nombre]]
    
    data.frame(
      perfil = nombre,
      n_funciones = nrow(matriz),
      n_muestras = ncol(matriz),
      suma_minima = min(colSums(matriz)),
      suma_maxima = max(colSums(matriz)),
      valores_no_finitos = sum(!is.finite(matriz)),
      valores_negativos = sum(matriz < 0),
      ceros_conservados = identical(
        matriz == 0,
        matrices_funcionales_picrust[[nombre]] == 0
      )
    )
  })
)

print(validacion_normalizacion_picrust, row.names = FALSE)

# 3.3. Agregacion de perfiles funcionales por invernadero

indices_invernaderos_picrust <- split(
  seq_len(nrow(soil_picrust)),
  soil_picrust$ID_invernadero
)

perfiles_invernaderos_picrust <- lapply(
  perfiles_relativos_picrust,
  function(matriz) {
    vapply(
      indices_invernaderos_picrust,
      function(indices) {
        rowMeans(matriz[, indices, drop = FALSE])
      },
      FUN.VALUE = numeric(nrow(matriz))
    )
  }
)

# Conservacion de los identificadores funcionales

for (nombre in names(perfiles_invernaderos_picrust)) {
  rownames(perfiles_invernaderos_picrust[[nombre]]) <-
    rownames(perfiles_relativos_picrust[[nombre]])
}

# Validacion de la agregacion

validacion_agregacion_picrust <- do.call(
  rbind,
  lapply(names(perfiles_invernaderos_picrust), function(nombre) {
    matriz <- perfiles_invernaderos_picrust[[nombre]]
    
    data.frame(
      perfil = nombre,
      n_funciones = nrow(matriz),
      n_invernaderos = ncol(matriz),
      suma_minima = min(colSums(matriz)),
      suma_maxima = max(colSums(matriz)),
      valores_no_finitos = sum(!is.finite(matriz)),
      valores_negativos = sum(matriz < 0),
      alineacion = identical(
        colnames(matriz),
        names(indices_invernaderos_picrust)
      )
    )
  })
)

print(validacion_agregacion_picrust, row.names = FALSE)

# 3.4. Caracterizacion descriptiva de perfiles funcionales

descriptivos_funciones_picrust <- lapply(
  perfiles_invernaderos_picrust,
  function(matriz) {
    data.frame(
      funcion = rownames(matriz),
      n_invernaderos_presencia = rowSums(matriz > 0),
      prevalencia_pct = 100 * rowMeans(matriz > 0),
      abundancia_media_pct = 100 * rowMeans(matriz),
      abundancia_mediana_pct = 100 * apply(matriz, 1, median),
      abundancia_maxima_pct = 100 * apply(matriz, 1, max)
    )
  }
)

resumen_perfiles_picrust <- do.call(
  rbind,
  lapply(names(perfiles_invernaderos_picrust), function(nombre) {
    matriz <- perfiles_invernaderos_picrust[[nombre]]
    descriptivos <- descriptivos_funciones_picrust[[nombre]]
    
    data.frame(
      perfil = nombre,
      n_funciones = nrow(matriz),
      riqueza_minima = min(colSums(matriz > 0)),
      riqueza_mediana = median(colSums(matriz > 0)),
      riqueza_maxima = max(colSums(matriz > 0)),
      funciones_ubicuas = sum(
        descriptivos$prevalencia_pct == 100
      ),
      funciones_prevalencia_menor_20 = sum(
        descriptivos$prevalencia_pct < 20
      ),
      prevalencia_mediana_pct = median(
        descriptivos$prevalencia_pct
      ),
      abundancia_mediana_pct = median(
        descriptivos$abundancia_media_pct
      ),
      ceros_pct = 100 * mean(matriz == 0)
    )
  })
)

print(resumen_perfiles_picrust, row.names = FALSE)

# 3.5. Identificacion de las funciones predominantes

funciones_predominantes_picrust <- lapply(
  descriptivos_funciones_picrust,
  function(tabla) {
    tabla <- tabla[
      order(tabla$abundancia_media_pct, decreasing = TRUE),
    ]
    
    tabla <- head(tabla, 10)
    
    tabla$abundancia_acumulada_pct <- cumsum(
      tabla$abundancia_media_pct
    )
    
    rownames(tabla) <- NULL
    tabla
  }
)

lapply(
  funciones_predominantes_picrust,
  function(tabla) {
    tabla[, c(
      "funcion",
      "prevalencia_pct",
      "abundancia_media_pct",
      "abundancia_acumulada_pct"
    )]
  }
)

# 3.6. Caracterizacion del nucleo funcional compartido

resumen_nucleo_funcional_picrust <- do.call(
  rbind,
  lapply(names(perfiles_invernaderos_picrust), function(nombre) {
    matriz <- perfiles_invernaderos_picrust[[nombre]]
    
    ubicuas <- rowSums(matriz > 0) == ncol(matriz)
    
    cobertura <- 100 * colSums(
      matriz[ubicuas, , drop = FALSE]
    )
    
    data.frame(
      perfil = nombre,
      funciones_totales = nrow(matriz),
      funciones_nucleo = sum(ubicuas),
      riqueza_nucleo_pct = 100 * mean(ubicuas),
      abundancia_nucleo_media_pct = mean(cobertura),
      abundancia_nucleo_mediana_pct = median(cobertura),
      abundancia_nucleo_minima_pct = min(cobertura),
      abundancia_nucleo_maxima_pct = max(cobertura)
    )
  })
)

print(resumen_nucleo_funcional_picrust, row.names = FALSE)

bloque_3_completado_picrust <- TRUE

# ============================================================
# 4. COMPARACION DE PERFILES FUNCIONALES
# ============================================================

# 4.1. Variabilidad funcional intra e interinvernadero

distancias_muestras_picrust <- lapply(
  perfiles_relativos_picrust,
  function(matriz) {
    vegan::vegdist(t(matriz), method = "bray")
  }
)

pares_muestras_picrust <- combn(
  seq_len(nrow(soil_picrust)), 2
)

mismo_invernadero_picrust <-
  soil_picrust$ID_invernadero[pares_muestras_picrust[1, ]] ==
  soil_picrust$ID_invernadero[pares_muestras_picrust[2, ]]

resumen_variabilidad_picrust <- do.call(
  rbind,
  lapply(names(distancias_muestras_picrust), function(nombre) {
    
    matriz <- as.matrix(distancias_muestras_picrust[[nombre]])
    
    valores <- matriz[t(pares_muestras_picrust)]
    
    intra <- valores[mismo_invernadero_picrust]
    inter <- valores[!mismo_invernadero_picrust]
    
    data.frame(
      perfil = nombre,
      n_pares_intra = length(intra),
      n_pares_inter = length(inter),
      Bray_media_intra = mean(intra),
      Bray_mediana_intra = median(intra),
      Bray_media_inter = mean(inter),
      Bray_mediana_inter = median(inter),
      ratio_intra_inter = mean(intra) / mean(inter)
    )
  })
)

print(resumen_variabilidad_picrust, row.names = FALSE)

# 4.2. Comparacion global de perfiles funcionales

# 4.2.1. Construccion de matrices de disimilitud

distancias_bray_picrust <- lapply(
  perfiles_invernaderos_picrust,
  function(matriz) {
    vegan::vegdist(t(matriz), method = "bray")
  }
)

distancias_hellinger_picrust <- lapply(
  perfiles_invernaderos_picrust,
  function(matriz) {
    dist(t(sqrt(matriz)), method = "euclidean")
  }
)

resumen_distancias_picrust <- do.call(
  rbind,
  lapply(names(perfiles_invernaderos_picrust), function(nombre) {
    bray <- distancias_bray_picrust[[nombre]]
    hellinger <- distancias_hellinger_picrust[[nombre]]
    
    data.frame(
      perfil = nombre,
      n_invernaderos = attr(bray, "Size"),
      n_distancias = length(bray),
      Bray_minimo = min(bray),
      Bray_mediana = median(bray),
      Bray_maximo = max(bray),
      Hellinger_minimo = min(hellinger),
      Hellinger_mediana = median(hellinger),
      Hellinger_maximo = max(hellinger),
      concordancia_Spearman = cor(
        as.vector(bray),
        as.vector(hellinger),
        method = "spearman"
      ),
      alineacion = identical(
        attr(bray, "Labels"),
        attr(hellinger, "Labels")
      )
    )
  })
)

print(resumen_distancias_picrust, row.names = FALSE)

# 4.2.2. Ordenacion funcional mediante PCoA

pcoa_picrust <- list(
  Bray = lapply(
    distancias_bray_picrust,
    function(d) {
      vegan::wcmdscale(
        d, k = 2, eig = TRUE, add = "lingoes"
      )
    }
  ),
  Hellinger = lapply(
    distancias_hellinger_picrust,
    function(d) {
      vegan::wcmdscale(
        d, k = 2, eig = TRUE
      )
    }
  )
)

resumen_pcoa_picrust <- do.call(
  rbind,
  lapply(names(pcoa_picrust), function(metrica) {
    do.call(
      rbind,
      lapply(names(pcoa_picrust[[metrica]]), function(perfil) {
        modelo <- pcoa_picrust[[metrica]][[perfil]]
        positivos <- modelo$eig[modelo$eig > 0]
        
        data.frame(
          metrica = metrica,
          perfil = perfil,
          n_invernaderos = nrow(modelo$points),
          eje1_pct = 100 * positivos[1] / sum(positivos),
          eje2_pct = 100 * positivos[2] / sum(positivos),
          acumulado_pct = 100 *
            sum(positivos[1:2]) / sum(positivos),
          correccion_Lingoes = if (metrica == "Bray") {
            modelo$ac
          } else {
            0
          }
        )
      })
    )
  })
)

print(resumen_pcoa_picrust, row.names = FALSE)

# 4.3.1. Definicion de los subconjuntos de manejo

variables_manejo_picrust <- c(
  "Solarization_time",
  "Crop_residues",
  "Crop",
  "Sand_mulching",
  "Manure_or_compost",
  "Where_Organic_fertilizers",
  "How_organic_fertilizers"
)

ids_propietarios_picrust <- sort(
  unique(soil_picrust$Owner_id)
)

subconjuntos_manejo_picrust <- setNames(
  lapply(variables_manejo_picrust, function(variable) {
    
    datos <- do.call(
      rbind,
      lapply(ids_propietarios_picrust, function(id) {
        
        seleccion <- soil_picrust$Owner_id == id
        
        categorias <- unique(
          as.character(soil_picrust[[variable]][seleccion])
        )
        
        stopifnot(!anyNA(categorias))
        
        if (length(categorias) != 1L) {
          return(NULL)
        }
        
        data.frame(
          Owner_id = id,
          categoria = categorias,
          n_invernaderos = length(unique(
            soil_picrust$ID_invernadero[seleccion]
          ))
        )
      })
    )
    
    frecuencias <- table(datos$categoria)
    
    datos <- datos[
      datos$categoria %in%
        names(frecuencias[frecuencias >= 2]), ]
    
    datos$categoria <- factor(datos$categoria)
    rownames(datos) <- NULL
    
    stopifnot(
      !anyNA(datos),
      !anyDuplicated(datos$Owner_id),
      nlevels(datos$categoria) >= 2,
      all(table(datos$categoria) >= 2),
      nrow(datos) > nlevels(datos$categoria)
    )
    
    datos
  }),
  variables_manejo_picrust
)

resumen_subconjuntos_manejo_picrust <- do.call(
  rbind,
  lapply(names(subconjuntos_manejo_picrust), function(variable) {
    
    datos <- subconjuntos_manejo_picrust[[variable]]
    
    data.frame(
      variable = variable,
      n_propietarios = nrow(datos),
      n_invernaderos = sum(datos$n_invernaderos),
      n_categorias = nlevels(datos$categoria),
      min_propietarios_categoria = min(table(datos$categoria)),
      gl_residual = nrow(datos) - nlevels(datos$categoria)
    )
  })
)

print(
  resumen_subconjuntos_manejo_picrust,
  row.names = FALSE
)

# 4.3.2. Agregacion funcional por propietario

perfiles_propietarios_picrust <- lapply(
  perfiles_invernaderos_picrust,
  function(matriz) {
    
    propietarios <- soil_picrust$Owner_id[
      match(
        colnames(matriz),
        soil_picrust$ID_invernadero
      )
    ]
    
    stopifnot(!anyNA(propietarios))
    
    resultado <- vapply(
      ids_propietarios_picrust,
      function(id) {
        rowMeans(
          matriz[, propietarios == id, drop = FALSE]
        )
      },
      FUN.VALUE = numeric(nrow(matriz))
    )
    
    rownames(resultado) <- rownames(matriz)
    colnames(resultado) <- ids_propietarios_picrust
    
    stopifnot(
      ncol(resultado) == 18,
      all(is.finite(resultado)),
      all(resultado >= 0),
      all(abs(colSums(resultado) - 1) < 1e-8)
    )
    
    resultado
  }
)

# 4.3.3. Distancias funcionales entre propietarios

distancias_propietarios_picrust <- list(
  Bray = lapply(
    perfiles_propietarios_picrust,
    function(matriz) {
      vegan::vegdist(t(matriz), method = "bray")
    }
  ),
  Hellinger = lapply(
    perfiles_propietarios_picrust,
    function(matriz) {
      dist(t(sqrt(matriz)), method = "euclidean")
    }
  )
)

resumen_distancias_propietarios_picrust <- do.call(
  rbind,
  lapply(names(distancias_propietarios_picrust), function(metrica) {
    
    perfiles <- distancias_propietarios_picrust[[metrica]]
    
    do.call(
      rbind,
      lapply(names(perfiles), function(perfil) {
        
        d <- perfiles[[perfil]]
        
        data.frame(
          metrica = metrica,
          perfil = perfil,
          n_propietarios = attr(d, "Size"),
          n_distancias = length(d),
          minimo = min(d),
          mediana = median(d),
          maximo = max(d),
          alineacion = identical(
            attr(d, "Labels"),
            ids_propietarios_picrust
          )
        )
      })
    )
  })
)

print(
  resumen_distancias_propietarios_picrust,
  row.names = FALSE
)

# 4.3.4. PERMANOVA funcional del manejo agricola

set.seed(123)

permutaciones_manejo_picrust <- lapply(
  subconjuntos_manejo_picrust,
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

evaluar_manejo_picrust <- function(
    distancias_perfiles, metrica) {
  
  do.call(
    rbind,
    lapply(names(subconjuntos_manejo_picrust), function(variable) {
      
      datos <- subconjuntos_manejo_picrust[[variable]]
      ids <- datos$Owner_id
      n <- nrow(datos)
      
      permutaciones <- permutaciones_manejo_picrust[[variable]]
      
      do.call(
        rbind,
        lapply(names(distancias_perfiles), function(perfil) {
          
          matriz <- as.matrix(distancias_perfiles[[perfil]])
          
          distancias <- as.dist(
            matriz[ids, ids, drop = FALSE]
          )
          
          stopifnot(
            identical(attr(distancias, "Labels"), ids)
          )
          
          modelo <- vegan::adonis2(
            distancias ~ categoria,
            data = datos,
            permutations = permutaciones
          )
          
          r2 <- modelo$R2[1]
          gl_residual <- modelo$Df[2]
          
          data.frame(
            metrica = metrica,
            perfil = perfil,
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
            n_permutaciones = nrow(permutaciones)
          )
        })
      )
    })
  )
}

contrastes_manejo_picrust <- do.call(
  rbind,
  lapply(names(distancias_propietarios_picrust), function(metrica) {
    
    evaluar_manejo_picrust(
      distancias_propietarios_picrust[[metrica]],
      metrica
    )
  })
)

# Correccion BH por perfil funcional y metrica

contrastes_manejo_picrust$p_BH <- ave(
  contrastes_manejo_picrust$p_valor,
  contrastes_manejo_picrust$perfil,
  contrastes_manejo_picrust$metrica,
  FUN = function(p) p.adjust(p, method = "BH")
)

# Validacion

stopifnot(
  nrow(contrastes_manejo_picrust) == 42,
  !anyNA(contrastes_manejo_picrust),
  all(contrastes_manejo_picrust$p_valor > 0),
  all(contrastes_manejo_picrust$p_valor <= 1),
  all(is.finite(contrastes_manejo_picrust$R2_ajustado))
)

# Resultados principales

print(
  contrastes_manejo_picrust[
    order(
      contrastes_manejo_picrust$metrica,
      contrastes_manejo_picrust$perfil,
      contrastes_manejo_picrust$p_valor
    ),
    c(
      "metrica", "perfil", "variable",
      "R2", "R2_ajustado", "pseudo_F",
      "p_valor", "p_BH"
    )
  ],
  row.names = FALSE
)

# 4.3.5. PERMDISP funcional del manejo agricola

dispersion_manejo_picrust <- do.call(
  rbind,
  lapply(names(subconjuntos_manejo_picrust), function(variable) {
    
    datos <- subconjuntos_manejo_picrust[[variable]]
    ids <- datos$Owner_id
    
    do.call(
      rbind,
      lapply(
        names(distancias_propietarios_picrust$Bray),
        function(perfil) {
          
          matriz <- as.matrix(
            distancias_propietarios_picrust$Bray[[perfil]]
          )
          
          distancias <- as.dist(
            matriz[ids, ids, drop = FALSE]
          )
          
          stopifnot(
            identical(attr(distancias, "Labels"), ids)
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
              permutaciones_manejo_picrust[[variable]],
            pairwise = FALSE
          )
          
          data.frame(
            perfil = perfil,
            variable = variable,
            n_propietarios = nrow(datos),
            n_categorias = nlevels(datos$categoria),
            F_dispersion = as.numeric(
              contraste$tab[1, "F"]
            ),
            p_valor = as.numeric(
              contraste$tab[1, "Pr(>F)"]
            )
          )
        }
      )
    )
  })
)

dispersion_manejo_picrust$p_BH <- ave(
  dispersion_manejo_picrust$p_valor,
  dispersion_manejo_picrust$perfil,
  FUN = function(p) p.adjust(p, method = "BH")
)

stopifnot(
  nrow(dispersion_manejo_picrust) == 21,
  !anyNA(dispersion_manejo_picrust),
  all(is.finite(dispersion_manejo_picrust$F_dispersion)),
  all(dispersion_manejo_picrust$p_valor > 0),
  all(dispersion_manejo_picrust$p_valor <= 1)
)

print(
  dispersion_manejo_picrust[
    order(
      dispersion_manejo_picrust$perfil,
      dispersion_manejo_picrust$p_valor
    ), ],
  row.names = FALSE
)

# 4.3.6. Integracion de los resultados del manejo

bray_manejo_picrust <- subset(
  contrastes_manejo_picrust,
  metrica == "Bray"
)

hellinger_manejo_picrust <- subset(
  contrastes_manejo_picrust,
  metrica == "Hellinger"
)

resultados_integrados_manejo_picrust <- merge(
  bray_manejo_picrust[
    , c(
      "perfil", "variable",
      "n_propietarios", "n_invernaderos",
      "n_categorias",
      "R2", "R2_ajustado",
      "pseudo_F", "p_valor", "p_BH"
    )
  ],
  hellinger_manejo_picrust[
    , c(
      "perfil", "variable",
      "R2", "R2_ajustado",
      "pseudo_F", "p_valor", "p_BH"
    )
  ],
  by = c("perfil", "variable"),
  suffixes = c("_Bray", "_Hellinger")
)

resultados_integrados_manejo_picrust <- merge(
  resultados_integrados_manejo_picrust,
  dispersion_manejo_picrust[
    , c(
      "perfil", "variable",
      "F_dispersion", "p_valor", "p_BH"
    )
  ],
  by = c("perfil", "variable")
)

names(resultados_integrados_manejo_picrust)[
  names(resultados_integrados_manejo_picrust) ==
    "p_valor"
] <- "p_PERMDISP"

names(resultados_integrados_manejo_picrust)[
  names(resultados_integrados_manejo_picrust) ==
    "p_BH"
] <- "p_BH_PERMDISP"

resultados_integrados_manejo_picrust$nominal_ambas <-
  with(
    resultados_integrados_manejo_picrust,
    p_valor_Bray < 0.05 & p_valor_Hellinger < 0.05
  )

resultados_integrados_manejo_picrust$BH_ambas <-
  with(
    resultados_integrados_manejo_picrust,
    p_BH_Bray < 0.05 & p_BH_Hellinger < 0.05
  )

stopifnot(
  nrow(resultados_integrados_manejo_picrust) == 21,
  !anyNA(resultados_integrados_manejo_picrust),
  !anyDuplicated(
    resultados_integrados_manejo_picrust[
      , c("perfil", "variable")
    ]
  )
)

print(
  resultados_integrados_manejo_picrust[
    order(
      resultados_integrados_manejo_picrust$perfil,
      -resultados_integrados_manejo_picrust$R2_ajustado_Bray
    ),
    c(
      "perfil", "variable",
      "R2_ajustado_Bray",
      "R2_ajustado_Hellinger",
      "p_BH_Bray",
      "p_BH_Hellinger",
      "p_BH_PERMDISP",
      "nominal_ambas",
      "BH_ambas"
    )
  ],
  row.names = FALSE
)

# 4.4. Asociaciones funcionales con propiedades edaficas
# 4.4.1. Preparacion de los metadatos

variables_edaficas_picrust <- c(
  "pH", "EC", "TOC", "TN", "WRA",
  "CIC_Ca", "CIC_Mg", "CIC_Na", "CIC_K",
  "NOx", "PO4", "SO4", "Cl",
  "Mn", "Fe", "Cu", "Mo"
)

ids_invernaderos_picrust <- colnames(
  perfiles_invernaderos_picrust$pathways
)

metadatos_invernaderos_picrust <- data.frame(
  ID_invernadero = ids_invernaderos_picrust,
  Owner_id = soil_picrust$Owner_id[
    match(
      ids_invernaderos_picrust,
      soil_picrust$ID_invernadero
    )
  ],
  n_muestras = as.integer(
    table(soil_picrust$ID_invernadero)[
      ids_invernaderos_picrust
    ]
  )
)

for (variable in variables_edaficas_picrust) {
  
  medias <- tapply(
    soil_picrust[[variable]],
    soil_picrust$ID_invernadero,
    mean,
    na.rm = TRUE
  )
  
  metadatos_invernaderos_picrust[[variable]] <-
    as.numeric(medias[ids_invernaderos_picrust])
}

stopifnot(
  nrow(metadatos_invernaderos_picrust) == 26,
  ncol(metadatos_invernaderos_picrust) == 20,
  length(unique(
    metadatos_invernaderos_picrust$Owner_id
  )) == 18,
  sum(metadatos_invernaderos_picrust$n_muestras) == 74,
  all(is.finite(as.matrix(
    metadatos_invernaderos_picrust[
      , variables_edaficas_picrust
    ]
  ))),
  all(vapply(
    distancias_bray_picrust,
    function(d) {
      identical(
        attr(d, "Labels"),
        metadatos_invernaderos_picrust$ID_invernadero
      )
    },
    logical(1)
  ))
)

print(dim(metadatos_invernaderos_picrust))

print(summary(
  metadatos_invernaderos_picrust[
    , variables_edaficas_picrust
  ]
))

# 4.4.2. Asociaciones edaficas globales descriptivas

distancias_edaficas_picrust <- list(
  Bray = distancias_bray_picrust,
  Hellinger = distancias_hellinger_picrust
)

resultados_edaficos_globales_picrust <- do.call(
  rbind,
  lapply(names(distancias_edaficas_picrust), function(metrica) {
    
    do.call(
      rbind,
      lapply(names(distancias_edaficas_picrust[[metrica]]),
             function(perfil) {
               
               distancias <- distancias_edaficas_picrust[[metrica]][[perfil]]
               n <- attr(distancias, "Size")
               
               do.call(
                 rbind,
                 lapply(variables_edaficas_picrust, function(variable) {
                   
                   formula <- reformulate(
                     variable,
                     response = "distancias"
                   )
                   
                   modelo <- vegan::adonis2(
                     formula,
                     data = metadatos_invernaderos_picrust,
                     permutations = 0
                   )
                   
                   r2 <- modelo$R2[1]
                   
                   data.frame(
                     metrica = metrica,
                     perfil = perfil,
                     variable = variable,
                     n_invernaderos = n,
                     R2 = r2,
                     R2_ajustado =
                       1 - (1 - r2) * (n - 1) / (n - 2)
                   )
                 })
               )
             })
    )
  })
)

stopifnot(
  nrow(resultados_edaficos_globales_picrust) == 102,
  !anyNA(resultados_edaficos_globales_picrust),
  all(is.finite(
    resultados_edaficos_globales_picrust$R2_ajustado
  )),
  all(resultados_edaficos_globales_picrust$n_invernaderos == 26)
)

# Cinco mayores asociaciones por perfil y metrica

resumen_edafico_global_picrust <- do.call(
  rbind,
  lapply(
    split(
      resultados_edaficos_globales_picrust,
      list(
        resultados_edaficos_globales_picrust$metrica,
        resultados_edaficos_globales_picrust$perfil
      )
    ),
    function(datos) {
      head(
        datos[order(-datos$R2_ajustado), ],
        5
      )
    }
  )
)

print(dim(resultados_edaficos_globales_picrust))

print(
  resumen_edafico_global_picrust,
  row.names = FALSE
)

# 4.4.3. Modelos dbRDA condicionados por propietario

modelos_edaficos_condicionados_picrust <- lapply(
  distancias_edaficas_picrust,
  function(perfiles) {
    
    lapply(perfiles, function(distancias) {
      
      setNames(
        lapply(variables_edaficas_picrust, function(variable) {
          
          formula <- reformulate(
            c(variable, "Condition(factor(Owner_id))"),
            response = "distancias"
          )
          
          vegan::dbrda(
            formula,
            data = metadatos_invernaderos_picrust
          )
        }),
        variables_edaficas_picrust
      )
    })
  }
)

# Permutaciones restringidas dentro de propietario

bloques_edaficos_picrust <- factor(
  metadatos_invernaderos_picrust$Owner_id
)

control_edafico_picrust <- permute::how(
  within = permute::Within(type = "free"),
  blocks = bloques_edaficos_picrust,
  complete = TRUE,
  observed = FALSE,
  maxperm = 1000
)

permutaciones_edaficas_picrust <- permute::allPerms(
  nrow(metadatos_invernaderos_picrust),
  control = control_edafico_picrust
)

# Validacion conjunta

validacion_edafica_condicionada_picrust <- data.frame(
  n_modelos = sum(vapply(
    modelos_edaficos_condicionados_picrust,
    function(perfiles) sum(lengths(perfiles)),
    integer(1)
  )),
  n_permutaciones = nrow(permutaciones_edaficas_picrust),
  n_invernaderos = ncol(permutaciones_edaficas_picrust),
  permutaciones_unicas =
    !anyDuplicated(permutaciones_edaficas_picrust),
  bloques_respetados = all(apply(
    permutaciones_edaficas_picrust,
    1,
    function(indices) {
      all(
        bloques_edaficos_picrust[indices] ==
          bloques_edaficos_picrust
      )
    }
  )),
  identidad_excluida = !any(apply(
    permutaciones_edaficas_picrust,
    1,
    function(indices) {
      all(indices == seq_len(
        nrow(metadatos_invernaderos_picrust)
      ))
    }
  ))
)

stopifnot(
  validacion_edafica_condicionada_picrust$n_modelos == 102,
  nrow(permutaciones_edaficas_picrust) == 383,
  ncol(permutaciones_edaficas_picrust) == 26,
  validacion_edafica_condicionada_picrust$permutaciones_unicas,
  validacion_edafica_condicionada_picrust$bloques_respetados,
  validacion_edafica_condicionada_picrust$identidad_excluida
)

print(
  validacion_edafica_condicionada_picrust,
  row.names = FALSE
)

# 4.4.4. Contrastes inferenciales edaficos condicionados

resultados_edaficos_condicionados_picrust <- do.call(
  rbind,
  lapply(
    names(modelos_edaficos_condicionados_picrust),
    function(metrica) {
      
      perfiles <- modelos_edaficos_condicionados_picrust[[metrica]]
      
      do.call(
        rbind,
        lapply(names(perfiles), function(perfil) {
          
          do.call(
            rbind,
            lapply(variables_edaficas_picrust, function(variable) {
              
              modelo <- perfiles[[perfil]][[variable]]
              
              contraste <- anova(
                modelo,
                permutations = permutaciones_edaficas_picrust,
                model = "reduced"
              )
              
              inercia_total <- modelo$tot.chi
              inercia_propietario <- modelo$pCCA$tot.chi
              inercia_variable <- modelo$CCA$tot.chi
              
              data.frame(
                metrica = metrica,
                perfil = perfil,
                variable = variable,
                n_invernaderos = 26,
                n_propietarios = 18,
                gl_modelo = contraste$Df[1],
                gl_residual = contraste$Df[2],
                R2_total = inercia_variable / inercia_total,
                R2_parcial = inercia_variable /
                  (inercia_total - inercia_propietario),
                pseudo_F = contraste$F[1],
                p_valor = contraste[1, "Pr(>F)"],
                n_permutaciones = nrow(
                  permutaciones_edaficas_picrust
                )
              )
            })
          )
        })
      )
    }
  )
)

# Correccion BH por perfil funcional y metrica

resultados_edaficos_condicionados_picrust$p_BH <- ave(
  resultados_edaficos_condicionados_picrust$p_valor,
  resultados_edaficos_condicionados_picrust$perfil,
  resultados_edaficos_condicionados_picrust$metrica,
  FUN = function(p) p.adjust(p, method = "BH")
)

# Validacion

stopifnot(
  nrow(resultados_edaficos_condicionados_picrust) == 102,
  !anyNA(resultados_edaficos_condicionados_picrust),
  all(resultados_edaficos_condicionados_picrust$gl_modelo == 1),
  all(resultados_edaficos_condicionados_picrust$gl_residual == 7),
  all(is.finite(
    resultados_edaficos_condicionados_picrust$R2_parcial
  )),
  all(resultados_edaficos_condicionados_picrust$p_valor > 0),
  all(resultados_edaficos_condicionados_picrust$p_valor <= 1)
)

# Resumen de significacion

resumen_edafico_condicionado_picrust <- do.call(
  rbind,
  lapply(
    split(
      resultados_edaficos_condicionados_picrust,
      list(
        resultados_edaficos_condicionados_picrust$metrica,
        resultados_edaficos_condicionados_picrust$perfil
      )
    ),
    function(datos) {
      data.frame(
        metrica = datos$metrica[1],
        perfil = datos$perfil[1],
        n_contrastes = nrow(datos),
        nominales = sum(datos$p_valor < 0.05),
        significativos_BH = sum(datos$p_BH < 0.05),
        p_minimo = min(datos$p_valor),
        BH_minimo = min(datos$p_BH)
      )
    }
  )
)

print(
  resumen_edafico_condicionado_picrust,
  row.names = FALSE
)

# Cinco mayores asociaciones por perfil y metrica

print(
  do.call(
    rbind,
    lapply(
      split(
        resultados_edaficos_condicionados_picrust,
        list(
          resultados_edaficos_condicionados_picrust$metrica,
          resultados_edaficos_condicionados_picrust$perfil
        )
      ),
      function(datos) {
        head(
          datos[
            order(datos$p_valor, -datos$R2_parcial),
            c(
              "metrica", "perfil", "variable",
              "R2_total", "R2_parcial",
              "pseudo_F", "p_valor", "p_BH"
            )
          ],
          5
        )
      }
    )
  ),
  row.names = FALSE
)

# 4.4.5. Asociaciones edaficas entre propietarios

metadatos_propietarios_picrust <- data.frame(
  Owner_id = ids_propietarios_picrust
)

for (variable in variables_edaficas_picrust) {
  
  medias <- tapply(
    metadatos_invernaderos_picrust[[variable]],
    metadatos_invernaderos_picrust$Owner_id,
    mean
  )
  
  metadatos_propietarios_picrust[[variable]] <-
    as.numeric(medias[ids_propietarios_picrust])
}

stopifnot(
  nrow(metadatos_propietarios_picrust) == 18,
  all(is.finite(as.matrix(
    metadatos_propietarios_picrust[
      , variables_edaficas_picrust
    ]
  )))
)

# Permutaciones libres entre propietarios

set.seed(123)

permutaciones_edaficas_propietarios_picrust <-
  permute::shuffleSet(
    n = 18,
    nset = 9999,
    control = permute::how(
      within = permute::Within(type = "free")
    )
  )

# Contrastes PERMANOVA univariantes

resultados_edaficos_propietarios_picrust <- do.call(
  rbind,
  lapply(
    names(distancias_propietarios_picrust$Bray),
    function(perfil) {
      
      distancias <- distancias_propietarios_picrust$Bray[[perfil]]
      
      stopifnot(
        identical(
          attr(distancias, "Labels"),
          metadatos_propietarios_picrust$Owner_id
        )
      )
      
      do.call(
        rbind,
        lapply(variables_edaficas_picrust, function(variable) {
          
          formula <- reformulate(
            variable,
            response = "distancias"
          )
          
          modelo <- vegan::adonis2(
            formula,
            data = metadatos_propietarios_picrust,
            permutations =
              permutaciones_edaficas_propietarios_picrust
          )
          
          r2 <- modelo$R2[1]
          
          data.frame(
            perfil = perfil,
            variable = variable,
            n_propietarios = 18,
            R2 = r2,
            R2_ajustado = 1 - (1 - r2) * 17 / 16,
            pseudo_F = modelo$F[1],
            p_valor = modelo[1, "Pr(>F)"],
            n_permutaciones = nrow(
              permutaciones_edaficas_propietarios_picrust
            )
          )
        })
      )
    }
  )
)

# Correccion BH por perfil funcional

resultados_edaficos_propietarios_picrust$p_BH <- ave(
  resultados_edaficos_propietarios_picrust$p_valor,
  resultados_edaficos_propietarios_picrust$perfil,
  FUN = function(p) p.adjust(p, method = "BH")
)

stopifnot(
  nrow(resultados_edaficos_propietarios_picrust) == 51,
  !anyNA(resultados_edaficos_propietarios_picrust),
  all(is.finite(
    resultados_edaficos_propietarios_picrust$R2_ajustado
  )),
  all(resultados_edaficos_propietarios_picrust$p_valor > 0),
  all(resultados_edaficos_propietarios_picrust$p_valor <= 1)
)

# Resumen conjunto de los contrastes edaficos

print(resumen_edafico_condicionado_picrust,
      row.names = FALSE)

resumen_edafico_propietarios_picrust <- do.call(
  rbind,
  lapply(
    split(
      resultados_edaficos_propietarios_picrust,
      resultados_edaficos_propietarios_picrust$perfil
    ),
    function(datos) {
      data.frame(
        perfil = datos$perfil[1],
        n_contrastes = nrow(datos),
        nominales = sum(datos$p_valor < 0.05),
        significativos_BH = sum(datos$p_BH < 0.05),
        p_minimo = min(datos$p_valor),
        BH_minimo = min(datos$p_BH)
      )
    }
  )
)

print(
  resumen_edafico_propietarios_picrust,
  row.names = FALSE
)

# Cinco principales asociaciones por perfil

print(
  do.call(
    rbind,
    lapply(
      split(
        resultados_edaficos_propietarios_picrust,
        resultados_edaficos_propietarios_picrust$perfil
      ),
      function(datos) {
        head(datos[order(datos$p_valor), ], 5)
      }
    )
  ),
  row.names = FALSE
)

# 4.4.6. Integracion de los resultados edaficos

resultados_integrados_edaficos_picrust <- merge(
  subset(
    resultados_edaficos_condicionados_picrust,
    metrica == "Bray",
    select = c(
      perfil, variable, R2_total, R2_parcial,
      pseudo_F, p_valor, p_BH
    )
  ),
  subset(
    resultados_edaficos_condicionados_picrust,
    metrica == "Hellinger",
    select = c(
      perfil, variable, R2_total, R2_parcial,
      pseudo_F, p_valor, p_BH
    )
  ),
  by = c("perfil", "variable"),
  suffixes = c("_Bray", "_Hellinger")
)

# Incorporacion de los resultados globales descriptivos

globales_bray_picrust <- subset(
  resultados_edaficos_globales_picrust,
  metrica == "Bray",
  select = c(perfil, variable, R2, R2_ajustado)
)

names(globales_bray_picrust)[3:4] <- c(
  "R2_global_Bray",
  "R2_ajustado_global_Bray"
)

resultados_integrados_edaficos_picrust <- merge(
  resultados_integrados_edaficos_picrust,
  globales_bray_picrust,
  by = c("perfil", "variable")
)

# Incorporacion de los resultados entre propietarios

entre_propietarios_picrust <- 
  resultados_edaficos_propietarios_picrust[
    , c(
      "perfil", "variable", "R2", "R2_ajustado",
      "pseudo_F", "p_valor", "p_BH"
    )
  ]

names(entre_propietarios_picrust)[3:7] <- c(
  "R2_entre",
  "R2_ajustado_entre",
  "pseudo_F_entre",
  "p_valor_entre",
  "p_BH_entre"
)

resultados_integrados_edaficos_picrust <- merge(
  resultados_integrados_edaficos_picrust,
  entre_propietarios_picrust,
  by = c("perfil", "variable")
)

# Clasificacion de la evidencia estadistica

resultados_integrados_edaficos_picrust$BH_intra_ambas <-
  with(
    resultados_integrados_edaficos_picrust,
    p_BH_Bray < 0.05 & p_BH_Hellinger < 0.05
  )

resultados_integrados_edaficos_picrust$BH_entre <-
  resultados_integrados_edaficos_picrust$p_BH_entre < 0.05

resultados_integrados_edaficos_picrust$BH_ambas_escalas <-
  with(
    resultados_integrados_edaficos_picrust,
    BH_intra_ambas & BH_entre
  )

stopifnot(
  nrow(resultados_integrados_edaficos_picrust) == 51,
  !anyNA(resultados_integrados_edaficos_picrust),
  !anyDuplicated(
    resultados_integrados_edaficos_picrust[
      , c("perfil", "variable")
    ]
  )
)

# Resumen inferencial completo

print(
  resumen_edafico_condicionado_picrust,
  row.names = FALSE
)

print(
  resumen_edafico_propietarios_picrust,
  row.names = FALSE
)

# Asociaciones significativas en alguna estrategia

print(
  subset(
    resultados_integrados_edaficos_picrust,
    BH_intra_ambas | BH_entre |
      p_BH_Bray < 0.05 | p_BH_Hellinger < 0.05,
    select = c(
      perfil, variable,
      R2_ajustado_global_Bray,
      R2_parcial_Bray,
      R2_parcial_Hellinger,
      R2_ajustado_entre,
      p_BH_Bray,
      p_BH_Hellinger,
      p_BH_entre,
      BH_intra_ambas,
      BH_entre,
      BH_ambas_escalas
    )
  ),
  row.names = FALSE
)

# 4.5. Analisis de sensibilidad excluyendo AM__AM1
# 4.5.1. Preparacion del subconjunto

invernadero_excluido_picrust <- "AM__AM1"

metadatos_sin_AM_picrust <- subset(
  metadatos_invernaderos_picrust,
  ID_invernadero != invernadero_excluido_picrust
)

ids_sin_AM_picrust <-
  metadatos_sin_AM_picrust$ID_invernadero

perfiles_sin_AM_picrust <- lapply(
  perfiles_invernaderos_picrust,
  function(matriz) {
    matriz[, ids_sin_AM_picrust, drop = FALSE]
  }
)

distancias_sin_AM_picrust <- list(
  Bray = lapply(
    perfiles_sin_AM_picrust,
    function(matriz) {
      vegan::vegdist(t(matriz), method = "bray")
    }
  ),
  Hellinger = lapply(
    perfiles_sin_AM_picrust,
    function(matriz) {
      dist(t(sqrt(matriz)), method = "euclidean")
    }
  )
)

resumen_subconjunto_sin_AM_picrust <- data.frame(
  n_invernaderos = nrow(metadatos_sin_AM_picrust),
  n_muestras = sum(metadatos_sin_AM_picrust$n_muestras),
  n_propietarios = length(unique(
    metadatos_sin_AM_picrust$Owner_id
  )),
  n_pathways = nrow(perfiles_sin_AM_picrust$pathways),
  n_EC = nrow(perfiles_sin_AM_picrust$EC),
  n_KO = nrow(perfiles_sin_AM_picrust$KO),
  n_distancias = length(
    distancias_sin_AM_picrust$Bray$pathways
  ),
  alineacion = all(vapply(
    c(
      distancias_sin_AM_picrust$Bray,
      distancias_sin_AM_picrust$Hellinger
    ),
    function(d) {
      identical(attr(d, "Labels"), ids_sin_AM_picrust)
    },
    logical(1)
  ))
)

stopifnot(
  nrow(metadatos_sin_AM_picrust) == 25,
  sum(metadatos_sin_AM_picrust$n_muestras) == 71,
  !invernadero_excluido_picrust %in% ids_sin_AM_picrust,
  resumen_subconjunto_sin_AM_picrust$alineacion,
  all(vapply(
    perfiles_sin_AM_picrust,
    function(matriz) {
      all(abs(colSums(matriz) - 1) < 1e-8)
    },
    logical(1)
  ))
)

print(
  resumen_subconjunto_sin_AM_picrust,
  row.names = FALSE
)

# 4.5.2. Sensibilidad edafica intrapropietario

bloques_sin_AM_picrust <- factor(
  metadatos_sin_AM_picrust$Owner_id
)

permutaciones_sin_AM_picrust <- permute::allPerms(
  nrow(metadatos_sin_AM_picrust),
  control = permute::how(
    within = permute::Within(type = "free"),
    blocks = bloques_sin_AM_picrust,
    complete = TRUE,
    observed = FALSE,
    maxperm = 1000
  )
)

stopifnot(
  nrow(permutaciones_sin_AM_picrust) == 383,
  !anyDuplicated(permutaciones_sin_AM_picrust),
  all(apply(
    permutaciones_sin_AM_picrust,
    1,
    function(indices) {
      all(
        bloques_sin_AM_picrust[indices] ==
          bloques_sin_AM_picrust
      )
    }
  )),
  !any(apply(
    permutaciones_sin_AM_picrust,
    1,
    function(indices) {
      all(indices == seq_len(nrow(metadatos_sin_AM_picrust)))
    }
  ))
)

resultados_edaficos_intra_sin_AM_picrust <- do.call(
  rbind,
  lapply(names(distancias_sin_AM_picrust), function(metrica) {
    
    do.call(
      rbind,
      lapply(names(distancias_sin_AM_picrust[[metrica]]),
             function(perfil) {
               
               distancias <- distancias_sin_AM_picrust[[metrica]][[perfil]]
               
               do.call(
                 rbind,
                 lapply(variables_edaficas_picrust, function(variable) {
                   
                   formula <- reformulate(
                     c(variable, "Condition(factor(Owner_id))"),
                     response = "distancias"
                   )
                   
                   modelo <- vegan::dbrda(
                     formula,
                     data = metadatos_sin_AM_picrust
                   )
                   
                   contraste <- anova(
                     modelo,
                     permutations = permutaciones_sin_AM_picrust,
                     model = "reduced"
                   )
                   
                   data.frame(
                     metrica = metrica,
                     perfil = perfil,
                     variable = variable,
                     n_invernaderos = 25,
                     n_propietarios = 17,
                     gl_residual = contraste$Df[2],
                     R2_total = modelo$CCA$tot.chi /
                       modelo$tot.chi,
                     R2_parcial = modelo$CCA$tot.chi /
                       (modelo$tot.chi - modelo$pCCA$tot.chi),
                     pseudo_F = contraste$F[1],
                     p_valor = contraste[1, "Pr(>F)"]
                   )
                 })
               )
             })
    )
  })
)

resultados_edaficos_intra_sin_AM_picrust$p_BH <- ave(
  resultados_edaficos_intra_sin_AM_picrust$p_valor,
  resultados_edaficos_intra_sin_AM_picrust$perfil,
  resultados_edaficos_intra_sin_AM_picrust$metrica,
  FUN = function(p) p.adjust(p, method = "BH")
)

stopifnot(
  nrow(resultados_edaficos_intra_sin_AM_picrust) == 102,
  !anyNA(resultados_edaficos_intra_sin_AM_picrust),
  all(resultados_edaficos_intra_sin_AM_picrust$gl_residual == 7),
  all(is.finite(
    resultados_edaficos_intra_sin_AM_picrust$R2_parcial
  ))
)

# Comparacion con el analisis principal

comparacion_edafica_intra_sin_AM_picrust <- merge(
  resultados_edaficos_condicionados_picrust[
    , c(
      "metrica", "perfil", "variable",
      "R2_total", "R2_parcial", "p_valor", "p_BH"
    )
  ],
  resultados_edaficos_intra_sin_AM_picrust[
    , c(
      "metrica", "perfil", "variable",
      "R2_total", "R2_parcial", "p_valor", "p_BH"
    )
  ],
  by = c("metrica", "perfil", "variable"),
  suffixes = c("_principal", "_sin_AM")
)

stopifnot(
  nrow(comparacion_edafica_intra_sin_AM_picrust) == 102
)

print(
  subset(
    comparacion_edafica_intra_sin_AM_picrust,
    p_BH_principal < 0.05 | p_BH_sin_AM < 0.05,
    select = c(
      metrica, perfil, variable,
      R2_parcial_principal,
      R2_parcial_sin_AM,
      p_BH_principal,
      p_BH_sin_AM
    )
  ),
  row.names = FALSE
)

# 4.5.3. Sensibilidad edafica entre propietarios

ids_propietarios_sin_AM_picrust <- sort(
  unique(metadatos_sin_AM_picrust$Owner_id)
)

metadatos_propietarios_sin_AM_picrust <-
  metadatos_propietarios_picrust[
    match(
      ids_propietarios_sin_AM_picrust,
      metadatos_propietarios_picrust$Owner_id
    ), ,
    drop = FALSE
  ]

distancias_propietarios_sin_AM_picrust <- lapply(
  distancias_propietarios_picrust$Bray,
  function(d) {
    matriz <- as.matrix(d)
    
    as.dist(
      matriz[
        ids_propietarios_sin_AM_picrust,
        ids_propietarios_sin_AM_picrust,
        drop = FALSE
      ]
    )
  }
)

set.seed(123)

permutaciones_propietarios_sin_AM_picrust <-
  permute::shuffleSet(
    n = 17,
    nset = 9999,
    control = permute::how(
      within = permute::Within(type = "free")
    )
  )

resultados_edaficos_entre_sin_AM_picrust <- do.call(
  rbind,
  lapply(
    names(distancias_propietarios_sin_AM_picrust),
    function(perfil) {
      
      distancias <-
        distancias_propietarios_sin_AM_picrust[[perfil]]
      
      stopifnot(
        identical(
          attr(distancias, "Labels"),
          metadatos_propietarios_sin_AM_picrust$Owner_id
        )
      )
      
      do.call(
        rbind,
        lapply(variables_edaficas_picrust, function(variable) {
          
          formula <- reformulate(
            variable,
            response = "distancias"
          )
          
          modelo <- vegan::adonis2(
            formula,
            data = metadatos_propietarios_sin_AM_picrust,
            permutations =
              permutaciones_propietarios_sin_AM_picrust
          )
          
          r2 <- modelo$R2[1]
          
          data.frame(
            perfil = perfil,
            variable = variable,
            n_propietarios = 17,
            R2 = r2,
            R2_ajustado = 1 - (1 - r2) * 16 / 15,
            pseudo_F = modelo$F[1],
            p_valor = modelo[1, "Pr(>F)"]
          )
        })
      )
    }
  )
)

resultados_edaficos_entre_sin_AM_picrust$p_BH <- ave(
  resultados_edaficos_entre_sin_AM_picrust$p_valor,
  resultados_edaficos_entre_sin_AM_picrust$perfil,
  FUN = function(p) p.adjust(p, method = "BH")
)

# Comparacion con el analisis principal

comparacion_edafica_entre_sin_AM_picrust <- merge(
  resultados_edaficos_propietarios_picrust[
    , c(
      "perfil", "variable",
      "R2_ajustado", "p_valor", "p_BH"
    )
  ],
  resultados_edaficos_entre_sin_AM_picrust[
    , c(
      "perfil", "variable",
      "R2_ajustado", "p_valor", "p_BH"
    )
  ],
  by = c("perfil", "variable"),
  suffixes = c("_principal", "_sin_AM")
)

stopifnot(
  nrow(resultados_edaficos_entre_sin_AM_picrust) == 51,
  nrow(comparacion_edafica_entre_sin_AM_picrust) == 51,
  !anyNA(comparacion_edafica_entre_sin_AM_picrust),
  all(is.finite(
    resultados_edaficos_entre_sin_AM_picrust$R2_ajustado
  ))
)

print(
  subset(
    comparacion_edafica_entre_sin_AM_picrust,
    p_BH_principal < 0.05 | p_BH_sin_AM < 0.05
  ),
  row.names = FALSE
)

# 4.5.4. Sensibilidad del manejo agricola

subconjuntos_manejo_sin_AM_picrust <- lapply(
  subconjuntos_manejo_picrust,
  function(datos) {
    
    datos <- datos[
      datos$Owner_id %in% ids_propietarios_sin_AM_picrust,
      , drop = FALSE
    ]
    
    frecuencias <- table(datos$categoria)
    
    datos <- datos[
      datos$categoria %in%
        names(frecuencias[frecuencias >= 2]),
      , drop = FALSE
    ]
    
    datos$categoria <- droplevels(datos$categoria)
    
    stopifnot(
      nlevels(datos$categoria) >= 2,
      all(table(datos$categoria) >= 2),
      nrow(datos) > nlevels(datos$categoria)
    )
    
    datos
  }
)

distancias_manejo_sin_AM_picrust <- lapply(
  distancias_propietarios_picrust,
  function(perfiles) {
    
    lapply(perfiles, function(d) {
      
      matriz <- as.matrix(d)
      
      as.dist(
        matriz[
          ids_propietarios_sin_AM_picrust,
          ids_propietarios_sin_AM_picrust,
          drop = FALSE
        ]
      )
    })
  }
)

set.seed(123)

permutaciones_manejo_sin_AM_picrust <- lapply(
  subconjuntos_manejo_sin_AM_picrust,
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

# Reutilizacion de la funcion del analisis principal

evaluar_manejo_sin_AM_picrust <- evaluar_manejo_picrust

entorno_manejo_sin_AM_picrust <- new.env(
  parent = environment(evaluar_manejo_picrust)
)

entorno_manejo_sin_AM_picrust$subconjuntos_manejo_picrust <-
  subconjuntos_manejo_sin_AM_picrust

entorno_manejo_sin_AM_picrust$permutaciones_manejo_picrust <-
  permutaciones_manejo_sin_AM_picrust

environment(evaluar_manejo_sin_AM_picrust) <-
  entorno_manejo_sin_AM_picrust

contrastes_manejo_sin_AM_picrust <- do.call(
  rbind,
  lapply(
    names(distancias_manejo_sin_AM_picrust),
    function(metrica) {
      
      evaluar_manejo_sin_AM_picrust(
        distancias_manejo_sin_AM_picrust[[metrica]],
        metrica
      )
    }
  )
)

contrastes_manejo_sin_AM_picrust$p_BH <- ave(
  contrastes_manejo_sin_AM_picrust$p_valor,
  contrastes_manejo_sin_AM_picrust$perfil,
  contrastes_manejo_sin_AM_picrust$metrica,
  FUN = function(p) p.adjust(p, method = "BH")
)

# Comparacion con el analisis principal

columnas_comparacion_manejo_picrust <- c(
  "metrica", "perfil", "variable",
  "n_propietarios", "n_invernaderos",
  "n_categorias", "R2_ajustado",
  "p_valor", "p_BH"
)

comparacion_manejo_sin_AM_picrust <- merge(
  contrastes_manejo_picrust[
    , columnas_comparacion_manejo_picrust
  ],
  contrastes_manejo_sin_AM_picrust[
    , columnas_comparacion_manejo_picrust
  ],
  by = c("metrica", "perfil", "variable"),
  suffixes = c("_principal", "_sin_AM")
)

stopifnot(
  nrow(comparacion_manejo_sin_AM_picrust) == 42,
  !anyNA(comparacion_manejo_sin_AM_picrust)
)

# Resumen de significacion

print(data.frame(
  analisis = c("Principal", "Sin AM"),
  n_contrastes = c(
    nrow(contrastes_manejo_picrust),
    nrow(contrastes_manejo_sin_AM_picrust)
  ),
  nominales = c(
    sum(contrastes_manejo_picrust$p_valor < 0.05),
    sum(contrastes_manejo_sin_AM_picrust$p_valor < 0.05)
  ),
  significativos_BH = c(
    sum(contrastes_manejo_picrust$p_BH < 0.05),
    sum(contrastes_manejo_sin_AM_picrust$p_BH < 0.05)
  )
), row.names = FALSE)

# Asociaciones nominales en alguno de los analisis

print(
  subset(
    comparacion_manejo_sin_AM_picrust,
    p_valor_principal < 0.05 | p_valor_sin_AM < 0.05 |
      p_BH_principal < 0.05 | p_BH_sin_AM < 0.05
  ),
  row.names = FALSE
)

# Cambios en el numero de categorias

print(
  unique(subset(
    comparacion_manejo_sin_AM_picrust,
    n_categorias_principal != n_categorias_sin_AM,
    select = c(
      variable,
      n_propietarios_principal,
      n_propietarios_sin_AM,
      n_categorias_principal,
      n_categorias_sin_AM
    )
  )),
  row.names = FALSE
)

# 5. Caracterizacion funcional de los ciclos biogeoquimicos
# 5.1. Importacion y validacion de anotaciones funcionales

version_picrust <- "2.6.2"

archivos_anotaciones_picrust <- c(
  pathways = "metacyc-pwy_name.txt.gz",
  EC = "ec_name.txt.gz",
  KO = "ko_name.txt.gz"
)

anotaciones_picrust <- lapply(
  archivos_anotaciones_picrust,
  function(archivo) {
    
    tabla <- read.delim(
      file.path(
        "data/raw/PICRUST2/annotations",
        archivo
      ),
      header = FALSE,
      sep = "\t",
      quote = "",
      comment.char = "",
      stringsAsFactors = FALSE
    )
    
    stopifnot(ncol(tabla) == 2)
    
    colnames(tabla) <- c("funcion", "descripcion")
    
    tabla$funcion <- trimws(tabla$funcion)
    tabla$descripcion <- trimws(tabla$descripcion)
    
    tabla
  }
)

# Homogeneizacion de identificadores KO

anotaciones_picrust$KO$funcion <- paste0(
  "ko:",
  sub("^ko:", "", anotaciones_picrust$KO$funcion)
)

# Incorporacion de las descripciones a los perfiles

funciones_anotadas_picrust <- lapply(
  names(descriptivos_funciones_picrust),
  function(perfil) {
    
    datos <- descriptivos_funciones_picrust[[perfil]]
    anotaciones <- anotaciones_picrust[[perfil]]
    
    stopifnot(!anyDuplicated(anotaciones$funcion))
    
    datos$descripcion <- anotaciones$descripcion[
      match(datos$funcion, anotaciones$funcion)
    ]
    
    datos$anotada <- !is.na(datos$descripcion) &
      nzchar(trimws(datos$descripcion))
    
    datos
  }
)

names(funciones_anotadas_picrust) <-
  names(descriptivos_funciones_picrust)

# Resumen de cobertura de anotacion

resumen_anotaciones_picrust <- do.call(
  rbind,
  lapply(names(funciones_anotadas_picrust), function(perfil) {
    
    datos <- funciones_anotadas_picrust[[perfil]]
    
    data.frame(
      perfil = perfil,
      registros_referencia = nrow(
        anotaciones_picrust[[perfil]]
      ),
      funciones_totales = nrow(datos),
      funciones_anotadas = sum(datos$anotada),
      funciones_sin_anotar = sum(!datos$anotada),
      cobertura_anotacion_pct = 100 * mean(datos$anotada),
      abundancia_anotada_pct = sum(
        datos$abundancia_media_pct[datos$anotada]
      )
    )
  })
)

stopifnot(
  all(
    resumen_anotaciones_picrust$funciones_totales ==
      c(572, 3116, 9653)
  )
)

print(
  resumen_anotaciones_picrust,
  row.names = FALSE
)

# 5.2. Seleccion de funciones biogeoquimicas
# 5.2.1. Identificacion de rutas MetaCyc candidatas

patrones_metacyc_picrust <- c(
  C = paste(
    "cellulose|hemicellulose|xylan|lignin|",
    "pectin|chitin|starch|carbon fixation|",
    "carbon dioxide|methane|methanol|",
    "formaldehyde|glyoxylate",
    sep = ""
  ),
  N = paste(
    "nitrogen fixation|nitrification|",
    "denitrification|nitrate|nitrite|",
    "ammonia|ammonium|urea degradation|",
    "urea cycle|nitrous oxide",
    sep = ""
  ),
  P = paste(
    "phosphate|phosphonate|phosphite|",
    "phytate|phytic acid|phosphorus",
    sep = ""
  ),
  S = paste(
    "sulfate|sulfite|sulfide|sulfur|",
    "sulphate|sulphite|sulphide|sulphur|",
    "thiosulfate|sulfonate",
    sep = ""
  )
)

candidatas_metacyc_picrust <- do.call(
  rbind,
  lapply(names(patrones_metacyc_picrust), function(ciclo) {
    
    datos <- funciones_anotadas_picrust$pathways
    
    seleccion <- grepl(
      patrones_metacyc_picrust[[ciclo]],
      datos$descripcion,
      ignore.case = TRUE
    )
    
    datos <- datos[
      seleccion,
      c(
        "funcion",
        "descripcion",
        "prevalencia_pct",
        "abundancia_media_pct"
      ),
      drop = FALSE
    ]
    
    datos$ciclo <- ciclo
    
    datos[, c(
      "ciclo",
      "funcion",
      "descripcion",
      "prevalencia_pct",
      "abundancia_media_pct"
    )]
  })
)

# 5.2.2. Seleccion biologica de rutas MetaCyc

seleccion_metacyc_picrust <- list(
  C = c(
    "GLYOXYLATE-BYPASS",
    "P185-PWY",
    "PWY-1622",
    "PWY-1861",
    "PWY-561",
    "PWY-5744",
    "PWY-6731",
    "PWY-6902",
    "PWY-6906",
    "PWY-7118",
    "RUMP-PWY"
  ),
  N = c(
    "DENITRIFICATION-PWY",
    "PWY-6748",
    "PWY-7084",
    "PWY490-3"
  ),
  P = c(
    "PWY-4702",
    "PWY-7399",
    "PWY-7805",
    "PWY0-1533"
  ),
  S = c(
    "PWY-5304",
    "PWY-6676",
    "PWY1ZNC-1",
    "SO4ASSIM-PWY",
    "SULFATE-CYS-PWY"
  )
)

rutas_biogeoquimicas_picrust <- do.call(
  rbind,
  lapply(names(seleccion_metacyc_picrust), function(ciclo) {
    
    datos <- candidatas_metacyc_picrust[
      candidatas_metacyc_picrust$ciclo == ciclo &
        candidatas_metacyc_picrust$funcion %in%
        seleccion_metacyc_picrust[[ciclo]],
      , drop = FALSE
    ]
    
    stopifnot(
      nrow(datos) ==
        length(seleccion_metacyc_picrust[[ciclo]])
    )
    
    datos
  })
)

rownames(rutas_biogeoquimicas_picrust) <- NULL

stopifnot(
  nrow(rutas_biogeoquimicas_picrust) == 24,
  !anyDuplicated(rutas_biogeoquimicas_picrust$funcion),
  !anyNA(rutas_biogeoquimicas_picrust)
)

resumen_rutas_biogeoquimicas_picrust <- do.call(
  rbind,
  lapply(names(seleccion_metacyc_picrust), function(ciclo) {
    
    datos <- rutas_biogeoquimicas_picrust[
      rutas_biogeoquimicas_picrust$ciclo == ciclo,
      , drop = FALSE
    ]
    
    data.frame(
      ciclo = ciclo,
      n_rutas = nrow(datos),
      rutas_ubicuas = sum(datos$prevalencia_pct == 100),
      prevalencia_minima_pct = min(datos$prevalencia_pct),
      prevalencia_mediana_pct = median(datos$prevalencia_pct)
    )
  })
)

print(
  resumen_rutas_biogeoquimicas_picrust,
  row.names = FALSE
)



print(
  candidatas_metacyc_picrust,
  row.names = FALSE
)

# 5.2.3. Identificacion de funciones EC y KO candidatas

patrones_marcadores_picrust <- c(
  C = paste0(
    "cellulase|cellobiohydrolase|glucosidase|",
    "xylanase|xylosidase|chitinase|",
    "chitin deacetylase|pectate lyase|",
    "polygalacturonase|amylase|",
    "ribulose.bisphosphate carboxylase|",
    "methane monooxygenase|",
    "methanol dehydrogenase|",
    "methyl.coenzyme M reductase"
  ),
  N = paste0(
    "nitrogenase|ammonia monooxygenase|",
    "hydroxylamine oxidoreductase|",
    "hydroxylamine dehydrogenase|",
    "nitrate reductase|nitrite reductase|",
    "nitric oxide reductase|",
    "nitrous oxide reductase|",
    "urease|hydrazine synthase|",
    "hydrazine dehydrogenase"
  ),
  P = paste0(
    "alkaline phosphatase|acid phosphatase|",
    "phytase|phosphonoacetaldehyde hydrolase|",
    "phosphonoacetate hydrolase|",
    "carbon.phosphorus lyase|",
    "phosphonate transport|",
    "phosphate transport|",
    "polyphosphate kinase|exopolyphosphatase"
  ),
  S = paste0(
    "sulfate adenylyltransferase|",
    "adenylylsulfate reductase|",
    "adenylylsulfate kinase|",
    "phosphoadenylylsulfate reductase|",
    "sulfite reductase|sulfite oxidase|",
    "sulfite dehydrogenase|",
    "sulfide.quinone oxidoreductase|",
    "sulfur dioxygenase|",
    "sulfur oxygenase|",
    "thiosulfate dehydrogenase|",
    "sulfur oxidation protein|",
    "alkanesulfonate monooxygenase"
  )
)

candidatas_marcadores_picrust <- do.call(
  rbind,
  lapply(c("EC", "KO"), function(perfil) {
    
    do.call(
      rbind,
      lapply(names(patrones_marcadores_picrust), function(ciclo) {
        
        datos <- funciones_anotadas_picrust[[perfil]]
        
        seleccion <- datos$anotada & grepl(
          patrones_marcadores_picrust[[ciclo]],
          datos$descripcion,
          ignore.case = TRUE
        )
        
        datos <- datos[seleccion, , drop = FALSE]
        
        datos$perfil <- rep(perfil, nrow(datos))
        datos$ciclo <- rep(ciclo, nrow(datos))
        
        datos[, c(
          "perfil",
          "ciclo",
          "funcion",
          "descripcion",
          "prevalencia_pct",
          "abundancia_media_pct"
        )]
      })
    )
  })
)

rownames(candidatas_marcadores_picrust) <- NULL

print(
  with(
    candidatas_marcadores_picrust,
    table(ciclo, perfil)
  )
)

# 5.2.4. Recuperacion de marcadores complementarios

ids_complementarios_picrust <- list(
  EC = c(
    "2.8.4.1",
    "3.2.1.91",
    "3.2.1.176",
    "3.2.1.52",
    "1.7.2.4",
    "1.7.2.5",
    "1.9.6.1",
    "1.7.1.4",
    "3.1.3.72",
    "1.8.99.2",
    "1.8.5.4",
    "1.8.4.8",
    "1.13.11.18"
  ),
  KO = paste0(
    "ko:",
    c(
      "K01179",
      "K01207",
      "K01205",
      "K01443",
      "K00376",
      "K00377",
      "K00378",
      "K20932",
      "K20933",
      "K20934",
      "K10536",
      "K06163",
      "K06164",
      "K06165",
      "K06166",
      "K06167",
      "K06168",
      "K06169",
      "K07093",
      "K01082",
      "K00390",
      "K17222",
      "K17223",
      "K17224",
      "K17225",
      "K17226",
      "K17227"
    )
  )
)

marcadores_complementarios_picrust <- do.call(
  rbind,
  lapply(names(ids_complementarios_picrust), function(perfil) {
    
    ids <- ids_complementarios_picrust[[perfil]]
    
    referencia <- anotaciones_picrust[[perfil]]
    datos <- funciones_anotadas_picrust[[perfil]]
    
    data.frame(
      perfil = perfil,
      funcion = ids,
      descripcion = referencia$descripcion[
        match(ids, referencia$funcion)
      ],
      presente = ids %in% datos$funcion,
      prevalencia_pct = datos$prevalencia_pct[
        match(ids, datos$funcion)
      ]
    )
  })
)

print(
  marcadores_complementarios_picrust,
  row.names = FALSE
)

# 5.2.5. Seleccion definitiva de marcadores EC y KO

seleccion_marcadores_picrust <- list(
  
  EC = list(
    C = c(
      "3.2.1.4", "3.2.1.91", "3.2.1.176",
      "3.2.1.21", "3.2.1.8", "3.2.1.37",
      "3.2.1.136", "3.2.1.156",
      "3.2.1.14", "3.2.1.52", "3.5.1.41",
      "3.2.1.15", "4.2.2.2",
      "3.2.1.1", "3.2.1.3",
      "4.1.1.39",
      "1.14.13.25", "1.14.18.3",
      "1.1.2.7", "1.1.99.37",
      "2.8.4.1"
    ),
    
    N = c(
      "1.18.6.1",
      "1.14.99.39", "1.7.2.6",
      "1.7.5.1", "1.7.7.2",
      "1.7.2.1", "1.7.2.5",
      "1.7.2.4", "1.7.1.14",
      "1.7.2.2", "1.7.1.15",
      "1.7.7.1", "3.5.1.5"
    ),
    
    P = c(
      "3.1.3.1", "3.1.3.2",
      "3.1.3.26", "3.1.3.8",
      "3.11.1.1", "3.11.1.2",
      "2.7.4.1", "3.6.1.11"
    ),
    
    S = c(
      "2.7.7.4", "1.8.99.2",
      "1.8.4.8", "1.8.1.2",
      "1.8.7.1", "1.8.99.5",
      "1.8.5.4", "1.8.3.1",
      "1.8.2.1", "1.8.5.6",
      "1.8.2.2", "1.8.5.2",
      "1.13.11.55", "1.13.11.18",
      "1.14.14.5"
    )
  ),
  
  KO = list(
    C = c(
      "K01179", "K05349", "K05350",
      "K01181", "K01198", "K15920",
      "K15924", "K15531",
      "K01183", "K01207", "K01452",
      "K01184", "K01728",
      "K01176", "K01178",
      "K01601",
      "K16157", "K14028",
      "K00399"
    ),
    
    N = c(
      "K02586", "K02588", "K02591",
      "K10944", "K10535",
      "K00370", "K02567",
      "K00367", "K00372",
      "K00368", "K04561", "K00376",
      "K03385", "K00362", "K00366",
      "K01427", "K01428"
    ),
    
    P = c(
      "K01077", "K01113",
      "K03788", "K09474", "K14379",
      "K01083", "K01093",
      "K05306", "K19670", "K06163",
      "K02040", "K03306", "K08176",
      "K02044",
      "K00937", "K22468", "K01524"
    ),
    
    S = c(
      "K00956", "K00958",
      "K00394", "K00390",
      "K00381", "K00392",
      "K11180", "K11181",
      "K17218", "K00387",
      "K05301", "K21307",
      "K19713", "K16937",
      "K16952", "K17725",
      "K17225", "K04091"
    )
  )
)

# Homogeneizacion de identificadores KO

seleccion_marcadores_picrust$KO <- lapply(
  seleccion_marcadores_picrust$KO,
  function(ids) paste0("ko:", ids)
)

# Incorporacion de anotaciones y descriptivos

marcadores_biogeoquimicos_picrust <- do.call(
  rbind,
  lapply(names(seleccion_marcadores_picrust), function(perfil) {
    
    do.call(
      rbind,
      lapply(
        names(seleccion_marcadores_picrust[[perfil]]),
        function(ciclo) {
          
          ids <- seleccion_marcadores_picrust[[perfil]][[ciclo]]
          
          datos <- funciones_anotadas_picrust[[perfil]]
          
          stopifnot(all(ids %in% datos$funcion))
          
          datos <- datos[
            match(ids, datos$funcion),
            , drop = FALSE
          ]
          
          datos$perfil <- perfil
          datos$ciclo <- ciclo
          
          datos[, c(
            "perfil", "ciclo", "funcion",
            "descripcion", "prevalencia_pct",
            "abundancia_media_pct"
          )]
        }
      )
    )
  })
)

rownames(marcadores_biogeoquimicos_picrust) <- NULL

# Identificacion de ambiguedades funcionales

marcadores_biogeoquimicos_picrust$observacion <- ""

observaciones_marcadores_picrust <- c(
  "ko:K10944" = "Oxidacion de metano o amoniaco",
  "ko:K00370" = "Reduccion de nitrato u oxidacion de nitrito",
  "ko:K01524" = "Actividad enzimatica multifuncional",
  "ko:K01093" = "Fitasa o fosfatasa acida",
  "ko:K11180" = "Dsr: reduccion u oxidacion de azufre",
  "ko:K11181" = "Dsr: reduccion u oxidacion de azufre",
  "1.8.99.5" = "Dsr: direccion metabolica no resuelta",
  "1.8.99.2" = "Apr: direccion metabolica no resuelta",
  "ko:K00394" = "Apr: direccion metabolica no resuelta",
  "2.8.4.1" = "Metanogenesis o metabolismo inverso del metano",
  "ko:K00399" = "Metanogenesis o metabolismo inverso del metano",
  "4.1.1.39" = "Carboxilacion: no demuestra fijacion neta de CO2",
  "ko:K01601" = "Carboxilacion: no demuestra fijacion neta de CO2"
)

for (id in names(observaciones_marcadores_picrust)) {
  
  marcadores_biogeoquimicos_picrust$observacion[
    marcadores_biogeoquimicos_picrust$funcion == id
  ] <- observaciones_marcadores_picrust[[id]]
}

# Validacion y resumen

stopifnot(
  !anyNA(marcadores_biogeoquimicos_picrust),
  !anyDuplicated(
    marcadores_biogeoquimicos_picrust[
      , c("perfil", "funcion")
    ]
  )
)

resumen_marcadores_biogeoquimicos_picrust <- with(
  marcadores_biogeoquimicos_picrust,
  table(ciclo, perfil)
)

print(resumen_marcadores_biogeoquimicos_picrust)

# 5.3. Caracterizacion descriptiva del panel biogeoquimico
# 5.3.1. Integracion y descriptivos

rutas_integracion_picrust <- rutas_biogeoquimicas_picrust

rutas_integracion_picrust$perfil <- "pathways"
rutas_integracion_picrust$observacion <- ""

panel_biogeoquimico_picrust <- rbind(
  rutas_integracion_picrust[
    , names(marcadores_biogeoquimicos_picrust)
  ],
  marcadores_biogeoquimicos_picrust
)

rownames(panel_biogeoquimico_picrust) <- NULL

# Abundancias relativas por invernadero

abundancias_panel_picrust <- do.call(
  rbind,
  lapply(seq_len(nrow(panel_biogeoquimico_picrust)), function(i) {
    
    registro <- panel_biogeoquimico_picrust[i, ]
    
    valores <- perfiles_invernaderos_picrust[[registro$perfil]][registro$funcion, ]
    
    data.frame(
      perfil = registro$perfil,
      ciclo = registro$ciclo,
      funcion = registro$funcion,
      descripcion = registro$descripcion,
      ID_invernadero = names(valores),
      abundancia_pct = 100 * as.numeric(valores)
    )
  })
)

# Variabilidad entre invernaderos

panel_biogeoquimico_picrust$abundancia_mediana_pct <- NA_real_
panel_biogeoquimico_picrust$abundancia_minima_pct <- NA_real_
panel_biogeoquimico_picrust$abundancia_maxima_pct <- NA_real_
panel_biogeoquimico_picrust$abundancia_IQR_pct <- NA_real_
panel_biogeoquimico_picrust$CV_pct <- NA_real_

for (i in seq_len(nrow(panel_biogeoquimico_picrust))) {
  
  registro <- panel_biogeoquimico_picrust[i, ]
  
  valores <- 100 * perfiles_invernaderos_picrust[[registro$perfil]][registro$funcion, ]
  
  panel_biogeoquimico_picrust$abundancia_mediana_pct[i] <-
    median(valores)
  
  panel_biogeoquimico_picrust$abundancia_minima_pct[i] <-
    min(valores)
  
  panel_biogeoquimico_picrust$abundancia_maxima_pct[i] <-
    max(valores)
  
  panel_biogeoquimico_picrust$abundancia_IQR_pct[i] <-
    IQR(valores)
  
  panel_biogeoquimico_picrust$CV_pct[i] <-
    100 * sd(valores) / mean(valores)
}

# Resumen por ciclo y perfil

resumen_panel_biogeoquimico_picrust <- do.call(
  rbind,
  lapply(
    split(
      panel_biogeoquimico_picrust,
      list(
        panel_biogeoquimico_picrust$ciclo,
        panel_biogeoquimico_picrust$perfil
      )
    ),
    function(datos) {
      
      data.frame(
        ciclo = datos$ciclo[1],
        perfil = datos$perfil[1],
        n_funciones = nrow(datos),
        funciones_ubicuas = sum(
          datos$prevalencia_pct == 100
        ),
        prevalencia_minima_pct = min(
          datos$prevalencia_pct
        ),
        prevalencia_mediana_pct = median(
          datos$prevalencia_pct
        ),
        CV_mediano_pct = median(datos$CV_pct)
      )
    }
  )
)

stopifnot(
  nrow(panel_biogeoquimico_picrust) == 152,
  nrow(abundancias_panel_picrust) == 3952,
  nrow(resumen_panel_biogeoquimico_picrust) == 12,
  !anyNA(panel_biogeoquimico_picrust),
  all(is.finite(panel_biogeoquimico_picrust$CV_pct)),
  !anyDuplicated(
    panel_biogeoquimico_picrust[, c("perfil", "funcion")]
  )
)

print(
  resumen_panel_biogeoquimico_picrust,
  row.names = FALSE
)

# 5.3.2. Preparacion de matrices para el mapa de calor

matrices_panel_picrust <- setNames(
  lapply(c("C", "N", "P", "S"), function(ciclo) {
    
    datos <- panel_biogeoquimico_picrust[
      panel_biogeoquimico_picrust$ciclo == ciclo,
      , drop = FALSE
    ]
    
    matriz <- t(vapply(
      seq_len(nrow(datos)),
      function(i) {
        
        perfiles_invernaderos_picrust[[datos$perfil[i]]][datos$funcion[i], ids_invernaderos_picrust]
      },
      numeric(length(ids_invernaderos_picrust))
    ))
    
    rownames(matriz) <- paste(
      datos$perfil,
      datos$funcion,
      sep = " | "
    )
    
    colnames(matriz) <- ids_invernaderos_picrust
    
    100 * matriz
  }),
  c("C", "N", "P", "S")
)

# Estandarizacion por funcion

matrices_z_panel_picrust <- lapply(
  matrices_panel_picrust,
  function(matriz) {
    
    t(apply(matriz, 1, function(valores) {
      
      if (sd(valores) == 0) {
        return(rep(0, length(valores)))
      }
      
      (valores - mean(valores)) / sd(valores)
    }))
  }
)

# Validacion

resumen_matrices_panel_picrust <- do.call(
  rbind,
  lapply(names(matrices_z_panel_picrust), function(ciclo) {
    
    matriz <- matrices_z_panel_picrust[[ciclo]]
    
    data.frame(
      ciclo = ciclo,
      n_funciones = nrow(matriz),
      n_invernaderos = ncol(matriz),
      Z_minimo = min(matriz),
      Z_maximo = max(matriz),
      valores_no_finitos = sum(!is.finite(matriz)),
      funciones_sin_variacion = sum(
        apply(matrices_panel_picrust[[ciclo]], 1, sd) == 0
      ),
      alineacion = identical(
        colnames(matriz),
        ids_invernaderos_picrust
      )
    )
  })
)

stopifnot(
  sum(resumen_matrices_panel_picrust$n_funciones) == 152,
  all(resumen_matrices_panel_picrust$n_invernaderos == 26),
  all(resumen_matrices_panel_picrust$valores_no_finitos == 0),
  all(resumen_matrices_panel_picrust$alineacion)
)

print(
  resumen_matrices_panel_picrust,
  row.names = FALSE
)

# 6. Representacion grafica de PICRUSt2
# 6.1. PCoA multipanel de los perfiles funcionales

library(ggplot2)
library(patchwork)

dir.create(
  "results/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

# Incorporacion del tipo de cultivo

cultivos_invernaderos_picrust <- vapply(
  ids_invernaderos_picrust,
  function(id) {
    
    valores <- unique(as.character(
      soil_picrust$Crop[
        soil_picrust$ID_invernadero == id
      ]
    ))
    
    stopifnot(length(valores) == 1, !anyNA(valores))
    
    valores
  },
  character(1)
)

# Preparacion de coordenadas

datos_pcoa_figura_picrust <- do.call(
  rbind,
  lapply(names(pcoa_picrust$Bray), function(perfil) {
    
    coordenadas <- pcoa_picrust$Bray[[perfil]]$points
    
    data.frame(
      perfil = perfil,
      ID_invernadero = rownames(coordenadas),
      PCoA1 = coordenadas[, 1],
      PCoA2 = coordenadas[, 2],
      Crop = unname(
        cultivos_invernaderos_picrust[
          rownames(coordenadas)
        ]
      )
    )
  })
)

datos_pcoa_figura_picrust$Crop <- factor(
  gsub("_", " ", datos_pcoa_figura_picrust$Crop)
)

stopifnot(
  nrow(datos_pcoa_figura_picrust) == 78,
  !anyNA(datos_pcoa_figura_picrust)
)

# Paleta comun para los cultivos

colores_cultivos_picrust <- setNames(
  scales::hue_pal()(
    nlevels(datos_pcoa_figura_picrust$Crop)
  ),
  levels(datos_pcoa_figura_picrust$Crop)
)

titulos_perfiles_picrust <- c(
  pathways = "MetaCyc pathways",
  EC = "EC profiles",
  KO = "KEGG orthologs"
)

# Construccion de los tres paneles

paneles_pcoa_picrust <- lapply(
  c("pathways", "EC", "KO"),
  function(perfil) {
    
    datos <- datos_pcoa_figura_picrust[
      datos_pcoa_figura_picrust$perfil == perfil,
      , drop = FALSE
    ]
    
    ejes <- resumen_pcoa_picrust[
      resumen_pcoa_picrust$metrica == "Bray" &
        resumen_pcoa_picrust$perfil == perfil,
      , drop = FALSE
    ]
    
    ggplot(
      datos,
      aes(PCoA1, PCoA2, colour = Crop)
    ) +
      geom_hline(
        yintercept = 0,
        linewidth = 0.3,
        colour = "grey80"
      ) +
      geom_vline(
        xintercept = 0,
        linewidth = 0.3,
        colour = "grey80"
      ) +
      geom_point(size = 3.2, alpha = 0.9) +
      scale_colour_manual(
        values = colores_cultivos_picrust,
        drop = FALSE
      ) +
      coord_equal() +
      labs(
        title = titulos_perfiles_picrust[[perfil]],
        x = sprintf(
          "PCoA 1 (%.1f%%)", ejes$eje1_pct
        ),
        y = sprintf(
          "PCoA 2 (%.1f%%)", ejes$eje2_pct
        ),
        colour = "Crop"
      ) +
      theme_bw(base_size = 12) +
      theme(
        panel.grid = element_blank(),
        plot.title = element_text(
          face = "bold",
          hjust = 0.5
        )
      )
  }
)

# Composicion multipanel

figura_pcoa_picrust <- (
  wrap_plots(
    paneles_pcoa_picrust,
    ncol = 3,
    guides = "collect"
  ) +
    plot_annotation(
      tag_levels = "A",
      title = "Predicted functional composition",
      subtitle = "Bray-Curtis dissimilarity | 26 greenhouses"
    )
) & theme(
  legend.position = "bottom",
  plot.tag = element_text(face = "bold")
)

# Exportacion

ggsave(
  "results/figures/picrust2_pcoa.pdf",
  figura_pcoa_picrust,
  width = 13,
  height = 5.5,
  units = "in"
)

ggsave(
  "results/figures/picrust2_pcoa.png",
  figura_pcoa_picrust,
  width = 13,
  height = 5.5,
  units = "in",
  dpi = 300,
  bg = "white"
)

print(figura_pcoa_picrust)

# 6.2. Asociaciones funcionales con el ambiente

datos_figura_asociaciones_picrust <- list(
  
  Manejo = data.frame(
    subset(
      contrastes_manejo_picrust,
      metrica == "Bray",
      select = c(perfil, variable, p_valor, p_BH)
    ),
    efecto = contrastes_manejo_picrust$R2_ajustado[
      contrastes_manejo_picrust$metrica == "Bray"
    ]
  ),
  
  Intra = data.frame(
    subset(
      resultados_edaficos_condicionados_picrust,
      metrica == "Bray",
      select = c(perfil, variable, p_valor, p_BH)
    ),
    efecto = resultados_edaficos_condicionados_picrust$R2_parcial[
      resultados_edaficos_condicionados_picrust$metrica == "Bray"
    ]
  ),
  
  Entre = data.frame(
    resultados_edaficos_propietarios_picrust[
      , c("perfil", "variable", "p_valor", "p_BH")
    ],
    efecto = resultados_edaficos_propietarios_picrust$R2_ajustado
  )
)

etiquetas_manejo_picrust <- c(
  Solarization_time = "Solarization time",
  Crop_residues = "Crop residues",
  Crop = "Crop",
  Sand_mulching = "Sand mulching",
  Manure_or_compost = "Manure or compost",
  Where_Organic_fertilizers = "Fertilization location",
  How_organic_fertilizers = "Fertilization method"
)

titulos_asociaciones_picrust <- c(
  Manejo = "Agricultural management",
  Intra = "Within-owner soil associations",
  Entre = "Between-owner soil associations"
)

paneles_asociaciones_picrust <- lapply(
  names(datos_figura_asociaciones_picrust),
  function(analisis) {
    
    datos <- datos_figura_asociaciones_picrust[[analisis]]
    
    datos$perfil <- factor(
      datos$perfil,
      levels = c("pathways", "EC", "KO"),
      labels = c("MetaCyc", "EC", "KO")
    )
    
    datos$significacion <- factor(
      ifelse(
        datos$p_BH < 0.05,
        "BH < 0.05",
        ifelse(
          datos$p_valor < 0.05,
          "Nominal p < 0.05",
          "Not significant"
        )
      ),
      levels = c(
        "Not significant",
        "Nominal p < 0.05",
        "BH < 0.05"
      )
    )
    
    if (analisis == "Manejo") {
      
      datos$variable <- factor(
        datos$variable,
        levels = rev(names(etiquetas_manejo_picrust)),
        labels = rev(unname(etiquetas_manejo_picrust))
      )
      
    } else {
      
      datos$variable <- factor(
        datos$variable,
        levels = rev(variables_edaficas_picrust)
      )
    }
    
    ggplot(
      datos,
      aes(
        x = 100 * efecto,
        y = variable,
        colour = perfil,
        shape = significacion
      )
    ) +
      geom_vline(
        xintercept = 0,
        linetype = "dashed",
        colour = "grey65",
        linewidth = 0.4
      ) +
      geom_point(
        size = 3,
        position = position_dodge(width = 0.65)
      ) +
      scale_colour_manual(
        values = c(
          MetaCyc = "#0072B2",
          EC = "#D55E00",
          KO = "#009E73"
        ),
        drop = FALSE
      ) +
      scale_shape_manual(
        values = c(
          "Not significant" = 1,
          "Nominal p < 0.05" = 17,
          "BH < 0.05" = 16
        ),
        limits = c(
          "Not significant",
          "Nominal p < 0.05",
          "BH < 0.05"
        ),
        drop = FALSE,
        guide = guide_legend(
          override.aes = list(
            shape = c(1, 17, 16),
            colour = "black"
          )
        )
      )  +
      labs(
        title = titulos_asociaciones_picrust[[analisis]],
        x = if (analisis == "Intra") {
          "Partial R² (%)"
        } else {
          "Adjusted R² (%)"
        },
        y = NULL,
        colour = "Functional profile",
        shape = "Statistical evidence"
      ) +
      theme_bw(base_size = 11) +
      theme(
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_line(
          colour = "grey92"
        ),
        plot.title = element_text(
          face = "bold",
          hjust = 0.5,
          size = 11
        )
      )
  }
)
paneles_asociaciones_picrust[[1]] <-
  paneles_asociaciones_picrust[[1]] +
  guides(shape = "none")

paneles_asociaciones_picrust[[3]] <-
  paneles_asociaciones_picrust[[3]] +
  guides(shape = "none")

figura_asociaciones_picrust <- (
  wrap_plots(
    paneles_asociaciones_picrust,
    ncol = 3,
    guides = "collect"
  ) +
    plot_annotation(
      tag_levels = "A",
      title = "Environmental associations of predicted functional profiles",
      subtitle = "Bray-Curtis dissimilarity"
    )
) & theme(
  legend.position = "bottom",
  plot.tag = element_text(face = "bold")
)

ggsave(
  "results/figures/picrust2_asociaciones.pdf",
  figura_asociaciones_picrust,
  width = 16,
  height = 8,
  units = "in"
)

ggsave(
  "results/figures/picrust2_asociaciones.png",
  figura_asociaciones_picrust,
  width = 16,
  height = 8,
  units = "in",
  dpi = 300,
  bg = "white"
)

print(figura_asociaciones_picrust)

# 6.3. Mapas de calor independientes de los ciclos biogeoquimicos

datos_heatmap_picrust <- do.call(
  rbind,
  lapply(names(matrices_z_panel_picrust), function(ciclo) {
    
    matriz <- matrices_z_panel_picrust[[ciclo]]
    
    datos <- as.data.frame(
      as.table(matriz),
      stringsAsFactors = FALSE
    )
    
    colnames(datos) <- c(
      "registro", "ID_invernadero", "Z"
    )
    
    datos$ciclo <- ciclo
    datos$perfil <- sub(" \\| .*", "", datos$registro)
    datos$funcion <- sub("^.* \\| ", "", datos$registro)
    
    datos
  })
)

# Incorporacion de las descripciones funcionales

claves_panel_picrust <- paste(
  panel_biogeoquimico_picrust$perfil,
  panel_biogeoquimico_picrust$funcion,
  sep = " | "
)

datos_heatmap_picrust$descripcion <-
  panel_biogeoquimico_picrust$descripcion[
    match(
      datos_heatmap_picrust$registro,
      claves_panel_picrust
    )
  ]

stopifnot(
  nrow(datos_heatmap_picrust) == 3952,
  !anyNA(datos_heatmap_picrust)
)

# Orden de perfiles e invernaderos

datos_heatmap_picrust$perfil <- factor(
  datos_heatmap_picrust$perfil,
  levels = c("pathways", "EC", "KO"),
  labels = c("MetaCyc", "EC", "KO")
)

datos_heatmap_picrust$ID_invernadero <- factor(
  datos_heatmap_picrust$ID_invernadero,
  levels = ids_invernaderos_picrust
)

limite_z_picrust <- max(abs(datos_heatmap_picrust$Z))

titulos_ciclos_picrust <- c(
  C = "Carbon cycle",
  N = "Nitrogen cycle",
  P = "Phosphorus cycle",
  S = "Sulfur cycle"
)

# Construccion de las cuatro figuras independientes

figuras_ciclos_picrust <- setNames(
  lapply(c("C", "N", "P", "S"), function(ciclo) {
    
    datos <- datos_heatmap_picrust[
      datos_heatmap_picrust$ciclo == ciclo,
      , drop = FALSE
    ]
    
    # Mantener funciones distintas aunque compartan descripcion
    
    etiquetas <- unique(
      datos[, c("registro", "descripcion")]
    )
    
    etiquetas$descripcion <- vapply(
      etiquetas$descripcion,
      function(x) {
        paste(strwrap(x, width = 65), collapse = "\n")
      },
      character(1)
    )
    
    etiquetas_funciones <- setNames(
      etiquetas$descripcion,
      etiquetas$registro
    )
    
    datos$registro <- factor(
      datos$registro,
      levels = rev(etiquetas$registro)
    )
    
    ggplot(
      datos,
      aes(
        x = ID_invernadero,
        y = registro,
        fill = Z
      )
    ) +
      geom_tile(
        colour = "white",
        linewidth = 0.15
      ) +
      facet_grid(
        perfil ~ .,
        scales = "free_y",
        space = "free_y"
      ) +
      scale_fill_gradient2(
        low = "#2166AC",
        mid = "#F7F7F7",
        high = "#B2182B",
        midpoint = 0,
        limits = c(
          -limite_z_picrust,
          limite_z_picrust
        ),
        breaks = c(-4, -2, 0, 2, 4)
      ) +
      scale_x_discrete(
        expand = c(0, 0),
        drop = FALSE
      ) +
      scale_y_discrete(
        labels = etiquetas_funciones,
        expand = c(0, 0)
      ) +
      labs(
        title = titulos_ciclos_picrust[[ciclo]],
        subtitle = paste(
          nrow(etiquetas),
          "selected functional records | 26 greenhouses"
        ),
        x = "Greenhouse",
        y = NULL,
        fill = "Z-score"
      ) +
      theme_bw(base_size = 12) +
      theme(
        panel.grid = element_blank(),
        panel.spacing.y = grid::unit(4, "mm"),
        axis.text.x = element_text(
          angle = 90,
          hjust = 1,
          vjust = 0.5,
          size = 9
        ),
        axis.text.y = element_text(
          size = 9,
          colour = "black"
        ),
        axis.ticks = element_blank(),
        strip.text.y = element_text(
          face = "bold",
          size = 11
        ),
        strip.background = element_rect(
          fill = "grey95"
        ),
        plot.title = element_text(
          face = "bold",
          size = 17
        ),
        plot.subtitle = element_text(size = 11),
        legend.position = "bottom",
        legend.key.width = grid::unit(2, "cm"),
        plot.margin = margin(15, 15, 15, 15)
      )
  }),
  c("C", "N", "P", "S")
)

# Alturas adaptadas al numero de funciones

alturas_ciclos_picrust <- c(
  C = 24,
  N = 17,
  P = 15,
  S = 19
)

# Exportacion individual en PDF y PNG

for (ciclo in names(figuras_ciclos_picrust)) {
  
  archivo <- paste0(
    "results/figures/picrust2_ciclo_",
    ciclo
  )
  
  ggsave(
    paste0(archivo, ".pdf"),
    figuras_ciclos_picrust[[ciclo]],
    width = 16,
    height = alturas_ciclos_picrust[[ciclo]],
    units = "in"
  )
  
  ggsave(
    paste0(archivo, ".png"),
    figuras_ciclos_picrust[[ciclo]],
    width = 16,
    height = alturas_ciclos_picrust[[ciclo]],
    units = "in",
    dpi = 300,
    bg = "white"
  )
}

# Visualizacion inicial del ciclo del carbono

print(figuras_ciclos_picrust$C)

# 6.4. Representacion de asociaciones edaficas significativas
# 6.4.1. Preparacion de modelos de ordenacion

modelos_figura_intra_picrust <-
  modelos_edaficos_condicionados_picrust$Bray$pathways[
    c("pH", "TOC", "TN")
  ]

modelos_figura_entre_picrust <- setNames(
  lapply(c("pathways", "EC"), function(perfil) {
    
    distancias <- distancias_propietarios_picrust$Bray[[perfil]]
    
    setNames(
      lapply(c("pH", "PO4"), function(variable) {
        
        vegan::dbrda(
          reformulate(variable, response = "distancias"),
          data = metadatos_propietarios_picrust
        )
      }),
      c("pH", "PO4")
    )
  }),
  c("pathways", "EC")
)

# Validacion de los ejes restringidos

resumen_modelos_figura_picrust <- data.frame(
  escala = c(rep("Intra", 3), rep("Entre", 4)),
  perfil = c(rep("pathways", 5), rep("EC", 2)),
  variable = c("pH", "TOC", "TN", "pH", "PO4", "pH", "PO4"),
  rango_restringido = c(
    vapply(
      modelos_figura_intra_picrust,
      function(m) m$CCA$rank,
      integer(1)
    ),
    unlist(lapply(
      modelos_figura_entre_picrust,
      function(modelos) {
        vapply(
          modelos,
          function(m) m$CCA$rank,
          integer(1)
        )
      }
    ), use.names = FALSE)
  )
)

stopifnot(
  nrow(resumen_modelos_figura_picrust) == 7,
  all(resumen_modelos_figura_picrust$rango_restringido == 1)
)

print(
  resumen_modelos_figura_picrust,
  row.names = FALSE
)

# 6.4.2. Representacion grafica de las asociaciones edaficas

paneles_edaficos_picrust <- lapply(
  seq_len(nrow(resumen_modelos_figura_picrust)),
  function(i) {
    
    registro <- resumen_modelos_figura_picrust[i, ]
    
    escala <- registro$escala
    perfil <- registro$perfil
    variable <- registro$variable
    
    if (escala == "Intra") {
      
      modelo <- modelos_figura_intra_picrust[[variable]]
      metadatos <- metadatos_invernaderos_picrust
      ids <- metadatos$ID_invernadero
      
      x <- metadatos[[variable]]
      
      x <- x - ave(
        x,
        metadatos$Owner_id,
        FUN = mean
      )
      
      resultado <- subset(
        resultados_edaficos_condicionados_picrust,
        metrica == "Bray" &
          perfil == registro$perfil &
          variable == registro$variable
      )
      
      efecto <- resultado$R2_parcial
      etiqueta_efecto <- "Partial R²"
      
    } else {
      
      modelo <- modelos_figura_entre_picrust[[perfil]][[variable]]
      
      metadatos <- metadatos_propietarios_picrust
      ids <- metadatos$Owner_id
      x <- metadatos[[variable]]
      
      resultado <- subset(
        resultados_edaficos_propietarios_picrust,
        perfil == registro$perfil &
          variable == registro$variable
      )
      
      efecto <- resultado$R2_ajustado
      etiqueta_efecto <- "Adjusted R²"
    }
    
    # Puntuaciones de sitios, no valores ajustados
    
    puntuaciones <- vegan::scores(
      modelo,
      display = "sites",
      choices = 1,
      scaling = 1
    )
    
    stopifnot(
      nrow(puntuaciones) == length(ids),
      nrow(resultado) == 1
    )
    
    y <- as.numeric(puntuaciones[, 1])
    
    if (escala == "Intra") {
      
      y <- y - ave(
        y,
        metadatos$Owner_id,
        FUN = mean
      )
    }
    
    # Orientacion coherente del eje de ordenacion
    
    if (cor(x, y) < 0) {
      y <- -y
    }
    
    datos <- data.frame(
      ID = ids,
      x = x,
      y = y
    )
    
    # Los propietarios con un solo invernadero
    # no aportan informacion intrapropietario
    
    if (escala == "Intra") {
      
      frecuencias <- table(metadatos$Owner_id)
      
      datos <- datos[
        frecuencias[metadatos$Owner_id] > 1,
        , drop = FALSE
      ]
    }
    
    ggplot(datos, aes(x, y)) +
      geom_hline(
        yintercept = 0,
        colour = "grey80",
        linewidth = 0.3
      ) +
      geom_smooth(
        method = "lm",
        formula = y ~ x,
        se = FALSE,
        colour = "grey40",
        linewidth = 0.7
      ) +
      geom_point(
        colour = if (perfil == "pathways") {
          "#0072B2"
        } else {
          "#D55E00"
        },
        size = 2.8,
        alpha = 0.85
      ) +
      labs(
        title = paste(
          if (perfil == "pathways") "MetaCyc" else "EC",
          variable,
          sep = " | "
        ),
        subtitle = sprintf(
          "%s = %.1f%% | BH = %.4f",
          etiqueta_efecto,
          100 * efecto,
          resultado$p_BH
        ),
        x = if (escala == "Intra") {
          paste(variable, "(within-owner centred)")
        } else {
          paste(variable, "(owner mean)")
        },
        y = "dbRDA site score"
      ) +
      theme_bw(base_size = 11) +
      theme(
        panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(size = 9)
      )
  }
)

# Composicion en dos filas

fila_intra_picrust <- wrap_plots(
  paneles_edaficos_picrust[1:3],
  nrow = 1
)

fila_entre_picrust <- wrap_plots(
  paneles_edaficos_picrust[4:7],
  nrow = 1
)

figura_edafica_picrust <- (
  fila_intra_picrust /
    fila_entre_picrust
) +
  plot_annotation(
    tag_levels = "A",
    title = "Significant soil associations of predicted functional profiles",
    subtitle = paste(
      "Top: within-owner associations |",
      "Bottom: between-owner associations"
    ),
    caption = paste(
      "Bray-Curtis dbRDA.",
      "Lines illustrate associations;",
      "axis orientation is arbitrary."
    )
  )

# Exportacion

ggsave(
  "results/figures/picrust2_asociaciones_edaficas.pdf",
  figura_edafica_picrust,
  width = 17,
  height = 9,
  units = "in"
)

ggsave(
  "results/figures/picrust2_asociaciones_edaficas.png",
  figura_edafica_picrust,
  width = 17,
  height = 9,
  units = "in",
  dpi = 300,
  bg = "white"
)

print(figura_edafica_picrust)

# 7. Exportacion de resultados
# 7.1. Tablas cientificas

dir.create(
  "results",
  recursive = TRUE,
  showWarnings = FALSE
)

tablas_exportacion_picrust <- list(
  resumen_calidad = resumen_calidad_picrust,
  calidad_invernaderos = calidad_invernaderos_picrust,
  cobertura_muestras = cobertura_muestras_picrust,
  NSTI_muestras = nsti_suelo_picrust,
  resumen_perfiles = resumen_perfiles_picrust,
  nucleo_funcional = resumen_nucleo_funcional_picrust,
  variabilidad_intra_inter = resumen_variabilidad_picrust,
  distancias = resumen_distancias_picrust,
  PCoA = resumen_pcoa_picrust,
  subconjuntos_manejo = resumen_subconjuntos_manejo_picrust,
  manejo_PERMANOVA = contrastes_manejo_picrust,
  manejo_PERMDISP = dispersion_manejo_picrust,
  manejo_integrado = resultados_integrados_manejo_picrust,
  edafico_global = resultados_edaficos_globales_picrust,
  edafico_intrapropietario = resultados_edaficos_condicionados_picrust,
  edafico_entre_propietarios = resultados_edaficos_propietarios_picrust,
  edafico_integrado = resultados_integrados_edaficos_picrust,
  sensibilidad_manejo_sin_AM = comparacion_manejo_sin_AM_picrust,
  panel_biogeoquimico = panel_biogeoquimico_picrust,
  resumen_panel_biogeoquimico = resumen_panel_biogeoquimico_picrust,
  abundancias_panel_biogeoquimico = abundancias_panel_picrust
)

archivos_tablas_picrust <- file.path(
  "results",
  paste0(
    "picrust2_",
    names(tablas_exportacion_picrust),
    ".csv"
  )
)

for (i in seq_along(tablas_exportacion_picrust)) {
  
  write.csv(
    tablas_exportacion_picrust[[i]],
    archivos_tablas_picrust[i],
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

resumen_exportacion_picrust <- data.frame(
  tabla = names(tablas_exportacion_picrust),
  filas = vapply(
    tablas_exportacion_picrust,
    nrow,
    integer(1)
  ),
  columnas = vapply(
    tablas_exportacion_picrust,
    ncol,
    integer(1)
  ),
  exportada = file.exists(archivos_tablas_picrust)
)

stopifnot(
  all(resumen_exportacion_picrust$exportada)
)

print(
  resumen_exportacion_picrust,
  row.names = FALSE
)

# 7.2. Exportacion complementaria

tablas_complementarias_picrust <- list(
  sensibilidad_edafica_intra_sin_AM =
    comparacion_edafica_intra_sin_AM_picrust,
  
  sensibilidad_edafica_entre_sin_AM =
    comparacion_edafica_entre_sin_AM_picrust,
  
  funciones_anotadas_MetaCyc =
    funciones_anotadas_picrust$pathways,
  
  funciones_anotadas_EC =
    funciones_anotadas_picrust$EC,
  
  funciones_anotadas_KO =
    funciones_anotadas_picrust$KO,
  
  funciones_predominantes_MetaCyc =
    funciones_predominantes_picrust$pathways,
  
  funciones_predominantes_EC =
    funciones_predominantes_picrust$EC,
  
  funciones_predominantes_KO =
    funciones_predominantes_picrust$KO
)

archivos_complementarios_picrust <- file.path(
  "results",
  paste0(
    "picrust2_",
    names(tablas_complementarias_picrust),
    ".csv"
  )
)

for (i in seq_along(tablas_complementarias_picrust)) {
  
  write.csv(
    tablas_complementarias_picrust[[i]],
    archivos_complementarios_picrust[i],
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

# Integracion del inventario de exportaciones

tablas_exportacion_picrust <- c(
  tablas_exportacion_picrust,
  tablas_complementarias_picrust
)

archivos_tablas_picrust <- c(
  archivos_tablas_picrust,
  archivos_complementarios_picrust
)

# Validacion conjunta

stopifnot(
  length(archivos_tablas_picrust) == 29,
  !anyDuplicated(archivos_tablas_picrust),
  all(file.exists(archivos_tablas_picrust)),
  all(file.info(archivos_tablas_picrust)$size > 0)
)

resumen_exportacion_complementaria_picrust <- data.frame(
  tabla = names(tablas_complementarias_picrust),
  filas = vapply(
    tablas_complementarias_picrust,
    nrow,
    integer(1)
  ),
  exportada = file.exists(
    archivos_complementarios_picrust
  )
)

print(
  resumen_exportacion_complementaria_picrust,
  row.names = FALSE
)
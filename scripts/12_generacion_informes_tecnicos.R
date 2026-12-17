# ============================================================
# 12. GENERACIÓN DE INFORMES TÉCNICOS
#     PROSUELO Y FIGURA
# ============================================================

# Objetivos:
# 1. Recuperar los subconjuntos definidos en el script 03.
# 2. Reutilizar los resultados analíticos del TFM.
# 3. Automatizar las tablas y figuras por proyecto.
# 4. Generar fichas individualizadas por invernadero.
# 5. Facilitar la elaboración de los informes técnicos.

# ============================================================
# 12.1. PREPARACIÓN Y RECUPERACIÓN DE LOS SUBCONJUNTOS
# ============================================================

# 12.1.1. Comprobación de los objetos existentes

objetos_requeridos_informes <- c(
  "datos_proyectos",
  "propietarios_proyectos",
  "ids_proyectos",
  "carpetas_proyectos",
  "resumen_proyectos"
)

control_objetos_informes <- data.frame(
  Objeto = objetos_requeridos_informes,
  Disponible = vapply(
    objetos_requeridos_informes,
    function(x) exists(
      x,
      envir = .GlobalEnv,
      inherits = FALSE
    ),
    logical(1)
  ),
  row.names = NULL
)

print(
  control_objetos_informes,
  row.names = FALSE
)

# 12.1.2. Comprobación de las dependencias del script 03

dependencias_script03 <- c(
  "soil",
  "asv_16s_soil_filtrado",
  "asv_its_soil_filtrado",
  "datos_alfa"
)

control_dependencias_script03 <- data.frame(
  Objeto = dependencias_script03,
  Disponible = vapply(
    dependencias_script03,
    function(x) exists(
      x,
      envir = .GlobalEnv,
      inherits = FALSE
    ),
    logical(1)
  ),
  row.names = NULL
)

print(
  control_dependencias_script03,
  row.names = FALSE
)

# 12.1.3. Comprobación de los resultados exportados

archivos_subconjuntos <- c(
  "results/resumen_proyectos.csv",
  "results/PROSUELO/resumen_caracterizacion.csv",
  "results/FIGURA/resumen_caracterizacion.csv",
  "results/PROSUELO/diversidad_alfa_suelo.csv",
  "results/FIGURA/diversidad_alfa_suelo.csv"
)

control_archivos_subconjuntos <- data.frame(
  Archivo = archivos_subconjuntos,
  Disponible = file.exists(archivos_subconjuntos)
)

print(
  control_archivos_subconjuntos,
  row.names = FALSE
)

# 12.1.4. Importación de los resultados del script 03

# Definición de los proyectos

proyectos_informes <- c("PROSUELO", "FIGURA")

# Comprobación de los archivos necesarios

stopifnot(all(control_archivos_subconjuntos$Disponible))

# Importación del resumen general

resumen_proyectos_informes <- read.csv(
  "results/resumen_proyectos.csv",
  stringsAsFactors = FALSE,
  check.names = FALSE
)

# Importación automatizada de los resultados por proyecto

datos_proyectos_informes <- setNames(
  lapply(proyectos_informes, function(proyecto) {
    
    directorio <- file.path("results", proyecto)
    
    list(
      caracterizacion = read.csv(
        file.path(directorio, "resumen_caracterizacion.csv"),
        stringsAsFactors = FALSE,
        check.names = FALSE
      ),
      
      diversidad_alfa = read.csv(
        file.path(directorio, "diversidad_alfa_suelo.csv"),
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
    )
  }),
  proyectos_informes
)

# Comprobación de la estructura recuperada

str(datos_proyectos_informes, max.level = 2)

# 12.1.5. Validación de los resultados importados

control_importacion_informes <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    tablas <- datos_proyectos_informes[[proyecto]]
    
    data.frame(
      Proyecto = proyecto,
      Tabla = names(tablas),
      Filas = vapply(tablas, nrow, integer(1)),
      Columnas = vapply(tablas, ncol, integer(1)),
      row.names = NULL
    )
  })
)

print(
  control_importacion_informes,
  row.names = FALSE
)

# Inspección de los nombres de las variables

columnas_proyectos_informes <- lapply(
  datos_proyectos_informes,
  function(proyecto) {
    lapply(proyecto, names)
  }
)

print(columnas_proyectos_informes)

# Inspección del resumen general

print(resumen_proyectos_informes)

# 12.1.6. Validación de los identificadores de los subconjuntos

control_identificadores_informes <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    datos <- datos_proyectos_informes[[proyecto]]$diversidad_alfa
    
    identificadores <- datos[, c(
      "Code",
      "Owner_id",
      "Greenhouse_id"
    )]
    
    data.frame(
      Proyecto = proyecto,
      Muestras = nrow(datos),
      Codigos_unicos = length(unique(datos$Code)),
      Propietarios = length(unique(datos$Owner_id)),
      Invernaderos = nrow(unique(
        datos[, c("Owner_id", "Greenhouse_id")]
      )),
      Codigos_duplicados = sum(duplicated(datos$Code)),
      Identificadores_ausentes = sum(
        is.na(identificadores) |
          trimws(as.matrix(identificadores)) == ""
      ),
      row.names = NULL
    )
  })
)

print(
  control_identificadores_informes,
  row.names = FALSE
)

# 12.1.7. Recuperación automatizada de los identificadores

ids_proyectos_informes <- lapply(
  datos_proyectos_informes,
  function(proyecto) {
    
    datos <- proyecto$diversidad_alfa
    
    list(
      muestras = unique(datos$Code),
      
      propietarios = unique(datos$Owner_id),
      
      invernaderos = unique(
        paste(
          datos$Owner_id,
          datos$Greenhouse_id,
          sep = "__"
        )
      )
    )
  }
)

# Comprobación de los identificadores recuperados

print(ids_proyectos_informes)

# 12.1.8. Comprobación de la independencia de los subconjuntos

control_solapamiento_informes <- data.frame(
  Nivel = c(
    "muestras",
    "propietarios",
    "invernaderos"
  ),
  
  Elementos_compartidos = vapply(
    c("muestras", "propietarios", "invernaderos"),
    function(nivel) {
      length(
        intersect(
          ids_proyectos_informes$PROSUELO[[nivel]],
          ids_proyectos_informes$FIGURA[[nivel]]
        )
      )
    },
    integer(1)
  ),
  
  row.names = NULL
)

print(
  control_solapamiento_informes,
  row.names = FALSE
)

stopifnot(
  all(control_solapamiento_informes$Elementos_compartidos == 0)
)

# ============================================================
# 12.2. RECUPERACIÓN DE LOS RESULTADOS ANALÍTICOS DEL TFM
# ============================================================

# 12.2.1. Inventario de resultados disponibles

archivos_resultados_informes <- list.files(
  path = "results",
  pattern = "\\.csv$",
  recursive = TRUE,
  full.names = TRUE
)

inventario_resultados_informes <- data.frame(
  Archivo = archivos_resultados_informes,
  Tamano_KB = round(
    file.info(archivos_resultados_informes)$size / 1024,
    2
  ),
  row.names = NULL
)

print(
  inventario_resultados_informes,
  row.names = FALSE
)

# 12.2.2. Selección de las fuentes de información prioritarias

fuentes_resultados_informes <- c(
  
  # Composición taxonómica
  filo_16s = "results/abundancia_relativa_filo_invernadero_16s.csv",
  filo_its = "results/abundancia_relativa_filo_invernadero_its.csv",
  familia_16s = "results/abundancia_relativa_familia_invernadero_16s.csv",
  familia_its = "results/abundancia_relativa_familia_invernadero_its.csv",
  arqueas = "results/datos_arqueas_invernaderos.csv",
  
  # Diversidad beta
  beta_pcoa = "results/beta_coordenadas_pcoa_invernaderos.csv",
  
  # PICRUSt2
  picrust2_calidad = "results/picrust2_calidad_invernaderos.csv",
  picrust2_cobertura = "results/picrust2_cobertura_muestras.csv",
  picrust2_nsti = "results/picrust2_NSTI_muestras.csv",
  picrust2_ciclos = "results/picrust2_abundancias_panel_biogeoquimico.csv",
  
  # FUNGuild
  funguild_cobertura = "results/funguild_cobertura_invernaderos.csv",
  funguild_gremios = "results/funguild_composicion_gremios.csv",
  funguild_perfiles = "results/funguild_perfiles_invernaderos.csv",
  
  # Integración multivariante
  integracion_grupos = paste0(
    "results/integracion_multivariante/",
    "asignacion_grupos.csv"
  ),
  
  integracion_pcoa = paste0(
    "results/integracion_multivariante/",
    "coordenadas_pcoa.csv"
  ),
  
  integracion_distancias = paste0(
    "results/integracion_multivariante/",
    "distancia_global.csv"
  )
)

# Validación de las fuentes seleccionadas

control_fuentes_informes <- data.frame(
  Fuente = names(fuentes_resultados_informes),
  Disponible = file.exists(fuentes_resultados_informes),
  row.names = NULL
)

print(
  control_fuentes_informes,
  row.names = FALSE
)

stopifnot(all(control_fuentes_informes$Disponible))

# 12.2.3. Importación automatizada de los resultados

resultados_tfm_informes <- lapply(
  fuentes_resultados_informes,
  function(archivo) {
    
    read.csv(
      archivo,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  }
)

# Comprobación de las dimensiones de las tablas importadas

control_resultados_tfm_informes <- data.frame(
  Fuente = names(resultados_tfm_informes),
  Filas = vapply(
    resultados_tfm_informes,
    nrow,
    integer(1)
  ),
  Columnas = vapply(
    resultados_tfm_informes,
    ncol,
    integer(1)
  ),
  row.names = NULL
)

print(
  control_resultados_tfm_informes,
  row.names = FALSE
)

# 12.2.4. Identificación de la estructura de las tablas

columnas_resultados_tfm_informes <- lapply(
  resultados_tfm_informes,
  names
)

print(columnas_resultados_tfm_informes)

# 12.2.5. Validación de la correspondencia de identificadores

control_correspondencia_informes <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    ids <- ids_proyectos_informes[[proyecto]]
    
    do.call(
      rbind,
      lapply(names(resultados_tfm_informes), function(fuente) {
        
        tabla <- resultados_tfm_informes[[fuente]]
        
        if ("taxon" %in% names(tabla)) {
          
          esperados <- ids$invernaderos
          disponibles <- setdiff(names(tabla), "taxon")
          
        } else if (fuente == "integracion_distancias") {
          
          esperados <- ids$invernaderos
          disponibles <- intersect(
            tabla$ID_invernadero,
            names(tabla)
          )
          
        } else if ("Code" %in% names(tabla)) {
          
          esperados <- ids$muestras
          disponibles <- unique(tabla$Code)
          
        } else if ("sample" %in% names(tabla)) {
          
          esperados <- ids$muestras
          disponibles <- unique(tabla$sample)
          
        } else if ("ID_invernadero" %in% names(tabla)) {
          
          esperados <- ids$invernaderos
          disponibles <- unique(tabla$ID_invernadero)
          
        } else {
          
          return(NULL)
          
        }
        
        data.frame(
          Proyecto = proyecto,
          Fuente = fuente,
          Esperados = length(esperados),
          Encontrados = sum(esperados %in% disponibles),
          Ausentes = sum(!esperados %in% disponibles),
          row.names = NULL
        )
      })
    )
  })
)

print(
  control_correspondencia_informes,
  row.names = FALSE
)

# 12.2.6. Diagnóstico de los identificadores de PICRUSt2

# Identificadores esperados de FIGURA

ids_figura_esperados <- ids_proyectos_informes$FIGURA$muestras

# Identificadores disponibles en PICRUSt2

ids_figura_cobertura <- unique(
  resultados_tfm_informes$picrust2_cobertura$Code[
    resultados_tfm_informes$picrust2_cobertura$ID_invernadero %in%
      ids_proyectos_informes$FIGURA$invernaderos
  ]
)

ids_figura_nsti <- unique(
  resultados_tfm_informes$picrust2_nsti$sample[
    resultados_tfm_informes$picrust2_nsti$ID_invernadero %in%
      ids_proyectos_informes$FIGURA$invernaderos
  ]
)

# Diagnóstico de las discrepancias

diagnostico_ids_picrust2_figura <- list(
  
  muestras_esperadas = length(ids_figura_esperados),
  
  muestras_disponibles_cobertura = length(ids_figura_cobertura),
  
  muestras_disponibles_nsti = length(ids_figura_nsti),
  
  ausentes_cobertura = setdiff(
    ids_figura_esperados,
    ids_figura_cobertura
  ),
  
  adicionales_cobertura = setdiff(
    ids_figura_cobertura,
    ids_figura_esperados
  ),
  
  ausentes_nsti = setdiff(
    ids_figura_esperados,
    ids_figura_nsti
  ),
  
  adicionales_nsti = setdiff(
    ids_figura_nsti,
    ids_figura_esperados
  ),
  
  coincidencia_cobertura_nsti = setequal(
    ids_figura_cobertura,
    ids_figura_nsti
  )
)

print(diagnostico_ids_picrust2_figura)

# 12.2.7. Armonización y validación de los identificadores de PICRUSt2

correspondencia_picrust2_informes <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    datos <- datos_proyectos_informes[[proyecto]]$diversidad_alfa
    
    data.frame(
      Proyecto = proyecto,
      Code_original = datos$Code,
      Code_PICRUSt2 = if (proyecto == "FIGURA") {
        sub("-16S$", "", datos$Code)
      } else {
        datos$Code
      },
      Owner_id = datos$Owner_id,
      ID_invernadero = paste(
        datos$Owner_id,
        datos$Greenhouse_id,
        sep = "__"
      ),
      row.names = NULL
    )
  })
)

# Validación de la correspondencia unívoca

stopifnot(
  !anyDuplicated(correspondencia_picrust2_informes$Code_original),
  !anyDuplicated(correspondencia_picrust2_informes$Code_PICRUSt2),
  !anyDuplicated(resultados_tfm_informes$picrust2_cobertura$Code),
  !anyDuplicated(resultados_tfm_informes$picrust2_nsti$sample)
)

# Validación frente a las tablas de PICRUSt2

control_armonizacion_picrust2 <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    mapa <- correspondencia_picrust2_informes[
      correspondencia_picrust2_informes$Proyecto == proyecto,
    ]
    
    cobertura <- resultados_tfm_informes$picrust2_cobertura
    nsti <- resultados_tfm_informes$picrust2_nsti
    
    idx_cobertura <- match(mapa$Code_PICRUSt2, cobertura$Code)
    idx_nsti <- match(mapa$Code_PICRUSt2, nsti$sample)
    
    data.frame(
      Proyecto = proyecto,
      Muestras = nrow(mapa),
      Codigos_armonizados = sum(
        mapa$Code_original != mapa$Code_PICRUSt2
      ),
      Coincidencias_cobertura = sum(!is.na(idx_cobertura)),
      Coincidencias_NSTI = sum(!is.na(idx_nsti)),
      Invernaderos_coherentes = sum(
        mapa$ID_invernadero == cobertura$ID_invernadero[idx_cobertura] &
          mapa$ID_invernadero == nsti$ID_invernadero[idx_nsti],
        na.rm = TRUE
      ),
      Propietarios_coherentes = sum(
        mapa$Owner_id == cobertura$Owner_id[idx_cobertura] &
          mapa$Owner_id == nsti$Owner_id[idx_nsti],
        na.rm = TRUE
      ),
      row.names = NULL
    )
  })
)

print(control_armonizacion_picrust2, row.names = FALSE)

# 12.2.8. Función automatizada de selección de resultados por proyecto

seleccionar_resultados_proyecto <- function(proyecto) {
  
  stopifnot(
    proyecto %in% proyectos_informes
  )
  
  ids <- ids_proyectos_informes[[proyecto]]
  
  mapa_picrust2 <- correspondencia_picrust2_informes[
    correspondencia_picrust2_informes$Proyecto == proyecto,
  ]
  
  resultados <- lapply(
    names(resultados_tfm_informes),
    function(fuente) {
      
      tabla <- resultados_tfm_informes[[fuente]]
      
      # Matrices de composición taxonómica
      
      if ("taxon" %in% names(tabla)) {
        
        return(
          tabla[, c("taxon", ids$invernaderos), drop = FALSE]
        )
      }
      
      # Matriz de distancias de integración
      
      if (fuente == "integracion_distancias") {
        
        return(
          tabla[
            match(ids$invernaderos, tabla$ID_invernadero),
            c("ID_invernadero", ids$invernaderos),
            drop = FALSE
          ]
        )
      }
      
      # Cobertura de PICRUSt2 por muestra
      
      if (fuente == "picrust2_cobertura") {
        
        seleccion <- tabla[
          match(mapa_picrust2$Code_PICRUSt2, tabla$Code),
          ,
          drop = FALSE
        ]
        
        seleccion$Code_original <- mapa_picrust2$Code_original
        
        return(seleccion)
      }
      
      # NSTI de PICRUSt2 por muestra
      
      if (fuente == "picrust2_nsti") {
        
        seleccion <- tabla[
          match(mapa_picrust2$Code_PICRUSt2, tabla$sample),
          ,
          drop = FALSE
        ]
        
        seleccion$Code_original <- mapa_picrust2$Code_original
        
        return(seleccion)
      }
      
      # Resultados identificados por invernadero
      
      if ("ID_invernadero" %in% names(tabla)) {
        
        return(
          tabla[
            tabla$ID_invernadero %in% ids$invernaderos,
            ,
            drop = FALSE
          ]
        )
      }
      
      # Resultados agregados globales
      
      return(NULL)
    }
  )
  
  names(resultados) <- names(resultados_tfm_informes)
  
  # Excluir las tablas no individualizables
  
  resultados <- Filter(Negate(is.null), resultados)
  
  return(resultados)
}

# Aplicación automatizada a ambos proyectos

resultados_proyectos_informes <- setNames(
  lapply(
    proyectos_informes,
    seleccionar_resultados_proyecto
  ),
  proyectos_informes
)

# Comprobación de las dimensiones obtenidas

control_seleccion_proyectos <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    resultados <- resultados_proyectos_informes[[proyecto]]
    
    data.frame(
      Proyecto = proyecto,
      Fuente = names(resultados),
      Filas = vapply(resultados, nrow, integer(1)),
      Columnas = vapply(resultados, ncol, integer(1)),
      row.names = NULL
    )
  })
)

print(control_seleccion_proyectos, row.names = FALSE)

# 12.2.9. Validación final de los resultados seleccionados

control_final_seleccion_informes <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    ids <- ids_proyectos_informes[[proyecto]]
    resultados <- resultados_proyectos_informes[[proyecto]]
    
    # Validación de identificadores por fuente
    
    correspondencia <- vapply(
      names(resultados),
      function(fuente) {
        
        tabla <- resultados[[fuente]]
        
        if ("taxon" %in% names(tabla)) {
          
          setequal(
            setdiff(names(tabla), "taxon"),
            ids$invernaderos
          )
          
        } else if (fuente == "integracion_distancias") {
          
          identical(tabla$ID_invernadero, ids$invernaderos) &&
            identical(names(tabla)[-1], ids$invernaderos)
          
        } else if ("Code_original" %in% names(tabla)) {
          
          setequal(tabla$Code_original, ids$muestras) &&
            !anyDuplicated(tabla$Code_original) &&
            setequal(tabla$ID_invernadero, ids$invernaderos)
          
        } else {
          
          setequal(tabla$ID_invernadero, ids$invernaderos)
          
        }
      },
      logical(1)
    )
    
    # Validación de la matriz de distancias
    
    matriz_distancias <- as.matrix(
      resultados$integracion_distancias[, -1, drop = FALSE]
    )
    
    rownames(matriz_distancias) <-
      resultados$integracion_distancias$ID_invernadero
    
    # Validación del panel biogeoquímico
    
    panel <- resultados$picrust2_ciclos
    
    claves_panel <- paste(
      panel$perfil,
      panel$ciclo,
      panel$funcion,
      sep = "__"
    )
    
    panel_invernaderos <- split(
      claves_panel,
      panel$ID_invernadero
    )
    
    panel_homogeneo <- all(
      vapply(
        panel_invernaderos,
        function(x) {
          !anyDuplicated(x) &&
            setequal(x, panel_invernaderos[[1]])
        },
        logical(1)
      )
    )
    
    # Resumen de validación
    
    data.frame(
      Proyecto = proyecto,
      Fuentes = length(resultados),
      Fuentes_validadas = sum(correspondencia),
      Identificadores_correctos = all(correspondencia),
      Distancias_finitas = all(is.finite(matriz_distancias)),
      Distancias_no_negativas = all(matriz_distancias >= 0),
      Distancias_simetricas = isSymmetric(
        matriz_distancias,
        tol = 1e-10
      ),
      Diagonal_nula = all(
        abs(diag(matriz_distancias)) < 1e-10
      ),
      Panel_homogeneo = panel_homogeneo,
      row.names = NULL
    )
  })
)

print(
  control_final_seleccion_informes,
  row.names = FALSE
)

# ============================================================
# 12.3. RECUPERACIÓN DE LAS MATRICES FUNCIONALES COMPLEMENTARIAS
# ============================================================

# 12.3.1. Localización de las matrices funcionales

directorio_matrices_informes <- file.path(
  "data",
  "processed",
  "integracion"
)

stopifnot(dir.exists(directorio_matrices_informes))

archivos_matrices_informes <- list.files(
  path = directorio_matrices_informes,
  pattern = "\\.csv$",
  full.names = TRUE
)

inventario_matrices_informes <- data.frame(
  Archivo = archivos_matrices_informes,
  Tamano_KB = round(
    file.info(archivos_matrices_informes)$size / 1024,
    2
  ),
  row.names = NULL
)

print(
  inventario_matrices_informes,
  row.names = FALSE
)

# 12.3.2. Importación de las matrices funcionales

fuentes_matrices_funcionales <- setNames(
  file.path(
    directorio_matrices_informes,
    c("MetaCyc.csv", "Gremios.csv")
  ),
  c("MetaCyc", "Gremios")
)

matrices_funcionales_informes <- lapply(
  fuentes_matrices_funcionales,
  function(archivo) {
    
    read.csv(
      archivo,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  }
)

# Comprobación de dimensiones y estructura

control_matrices_funcionales <- data.frame(
  Matriz = names(matrices_funcionales_informes),
  Filas = vapply(
    matrices_funcionales_informes,
    nrow,
    integer(1)
  ),
  Columnas = vapply(
    matrices_funcionales_informes,
    ncol,
    integer(1)
  ),
  Primera_columna = vapply(
    matrices_funcionales_informes,
    function(x) names(x)[1],
    character(1)
  ),
  row.names = NULL
)

print(
  control_matrices_funcionales,
  row.names = FALSE
)

# Inspección de los primeros identificadores y variables

print(
  lapply(
    matrices_funcionales_informes,
    function(x) head(x[, 1:5, drop = FALSE], 3)
  )
)

# 12.3.3. Estandarización y validación de las matrices funcionales

matrices_funcionales_informes <- lapply(
  matrices_funcionales_informes,
  function(tabla) {
    
    names(tabla)[1] <- "ID_invernadero"
    
    return(tabla)
  }
)

# Identificadores de referencia del conjunto del TFM

ids_referencia_funcionales <-
  resultados_tfm_informes$integracion_grupos$ID_invernadero

# Validación de las matrices funcionales

control_integridad_funcionales <- do.call(
  rbind,
  lapply(names(matrices_funcionales_informes), function(nombre) {
    
    tabla <- matrices_funcionales_informes[[nombre]]
    
    abundancias <- tabla[, -1, drop = FALSE]
    
    variables_numericas <- all(
      vapply(abundancias, is.numeric, logical(1))
    )
    
    stopifnot(variables_numericas)
    
    matriz <- as.matrix(abundancias)
    
    sumas <- rowSums(matriz)
    
    data.frame(
      Matriz = nombre,
      Invernaderos = nrow(tabla),
      Variables = ncol(matriz),
      IDs_duplicados = sum(duplicated(tabla$ID_invernadero)),
      Variables_duplicadas = sum(duplicated(names(abundancias))),
      IDs_correctos = setequal(
        tabla$ID_invernadero,
        ids_referencia_funcionales
      ),
      Valores_no_finitos = sum(!is.finite(matriz)),
      Valores_negativos = sum(matriz < 0, na.rm = TRUE),
      Suma_minima = min(sumas),
      Suma_maxima = max(sumas),
      Sumas_unitarias = all(abs(sumas - 1) < 1e-8),
      row.names = NULL
    )
  })
)

print(
  control_integridad_funcionales,
  row.names = FALSE
)

# 12.3.4. Incorporación automatizada de los perfiles funcionales

# Incorporación de las matrices al objeto general

resultados_tfm_informes$metacyc_perfiles <-
  matrices_funcionales_informes$MetaCyc

resultados_tfm_informes$funguild_gremios_invernaderos <-
  matrices_funcionales_informes$Gremios

# Actualización automatizada de los resultados por proyecto

resultados_proyectos_informes <- setNames(
  lapply(
    proyectos_informes,
    seleccionar_resultados_proyecto
  ),
  proyectos_informes
)

# Validación de los perfiles funcionales seleccionados

control_funcionales_proyectos <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    resultados <- resultados_proyectos_informes[[proyecto]]
    ids <- ids_proyectos_informes[[proyecto]]$invernaderos
    
    do.call(
      rbind,
      lapply(
        c("metacyc_perfiles", "funguild_gremios_invernaderos"),
        function(fuente) {
          
          tabla <- resultados[[fuente]]
          
          matriz <- as.matrix(
            tabla[, -1, drop = FALSE]
          )
          
          data.frame(
            Proyecto = proyecto,
            Fuente = fuente,
            Invernaderos = nrow(tabla),
            Variables = ncol(matriz),
            IDs_correctos = setequal(
              tabla$ID_invernadero,
              ids
            ),
            IDs_duplicados = sum(
              duplicated(tabla$ID_invernadero)
            ),
            Sumas_unitarias = all(
              abs(rowSums(matriz) - 1) < 1e-8
            ),
            Total_fuentes_proyecto = length(resultados),
            row.names = NULL
          )
        }
      )
    )
  })
)

print(
  control_funcionales_proyectos,
  row.names = FALSE
)

stopifnot(
  all(control_funcionales_proyectos$IDs_correctos),
  all(control_funcionales_proyectos$IDs_duplicados == 0),
  all(control_funcionales_proyectos$Sumas_unitarias),
  all(control_funcionales_proyectos$Total_fuentes_proyecto == 16)
)

# 12.3.5. Recuperación de las anotaciones funcionales de MetaCyc

anotaciones_metacyc_informes <- read.csv(
  file.path(
    "results",
    "integracion_multivariante",
    "metacyc_anotaciones.csv"
  ),
  stringsAsFactors = FALSE,
  check.names = FALSE
)

# Identificadores de las rutas presentes en la matriz funcional

rutas_metacyc_informes <- setdiff(
  names(matrices_funcionales_informes$MetaCyc),
  "ID_invernadero"
)

# Validación de la correspondencia de las anotaciones

control_anotaciones_metacyc <- data.frame(
  Rutas_matriz = length(rutas_metacyc_informes),
  Rutas_anotadas = sum(
    rutas_metacyc_informes %in%
      anotaciones_metacyc_informes$Ruta_MetaCyc
  ),
  Rutas_sin_anotacion = sum(
    !rutas_metacyc_informes %in%
      anotaciones_metacyc_informes$Ruta_MetaCyc
  ),
  IDs_duplicados = sum(
    duplicated(anotaciones_metacyc_informes$Ruta_MetaCyc)
  ),
  Descripciones_ausentes = sum(
    is.na(anotaciones_metacyc_informes$Descripcion) |
      trimws(anotaciones_metacyc_informes$Descripcion) == ""
  )
)

print(
  control_anotaciones_metacyc,
  row.names = FALSE
)

# Inspección de las primeras anotaciones

print(head(anotaciones_metacyc_informes, 5))

# Validación final

stopifnot(
  control_anotaciones_metacyc$Rutas_sin_anotacion == 0,
  control_anotaciones_metacyc$IDs_duplicados == 0,
  control_anotaciones_metacyc$Descripciones_ausentes == 0
)

# ============================================================
# 12.4. AUTOMATIZACIÓN DE TABLAS DESCRIPTIVAS
# ============================================================

# 12.4.1. Caracterización del muestreo por invernadero

generar_tabla_muestreo <- function(proyecto) {
  
  datos <- datos_proyectos_informes[[proyecto]]$diversidad_alfa
  
  datos$ID_invernadero <- paste(
    datos$Owner_id,
    datos$Greenhouse_id,
    sep = "__"
  )
  
  grupos <- split(
    datos,
    datos$ID_invernadero
  )
  
  tabla <- do.call(
    rbind,
    lapply(grupos, function(x) {
      
      data.frame(
        Proyecto = proyecto,
        ID_invernadero = unique(x$ID_invernadero),
        Owner_id = unique(x$Owner_id),
        Greenhouse_id = unique(x$Greenhouse_id),
        N_muestras = nrow(x),
        Codigos_muestras = paste(
          x$Code,
          collapse = "; "
        ),
        Tipos_muestreo = paste(
          unique(x$Sampling),
          collapse = "; "
        ),
        row.names = NULL
      )
    })
  )
  
  rownames(tabla) <- NULL
  
  return(tabla)
}

# Aplicación automatizada a ambos proyectos

tablas_muestreo_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_tabla_muestreo
  ),
  proyectos_informes
)

# Validación de la estructura del muestreo

control_muestreo_informes <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    tabla <- tablas_muestreo_informes[[proyecto]]
    ids <- ids_proyectos_informes[[proyecto]]
    
    data.frame(
      Proyecto = proyecto,
      Propietarios = length(unique(tabla$Owner_id)),
      Invernaderos = nrow(tabla),
      Muestras = sum(tabla$N_muestras),
      Min_muestras_invernadero = min(tabla$N_muestras),
      Max_muestras_invernadero = max(tabla$N_muestras),
      IDs_correctos = setequal(
        tabla$ID_invernadero,
        ids$invernaderos
      ),
      Muestras_correctas = sum(tabla$N_muestras) ==
        length(ids$muestras),
      row.names = NULL
    )
  })
)

print(control_muestreo_informes, row.names = FALSE)

print(tablas_muestreo_informes)

# 12.4.2. Caracterización del manejo agrícola
# Comprobación de la homogeneidad intrainvernadero

variables_manejo_informes <- c(
  "Solarization_time",
  "Crop_residues",
  "Crop",
  "Sand_mulching",
  "Manure_or_compost",
  "Where_Organic_fertilizers",
  "How_organic_fertilizers",
  "Nanobubbles"
)

control_manejo_informes <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    datos <- datos_proyectos_informes[[proyecto]]$diversidad_alfa
    
    stopifnot(
      all(variables_manejo_informes %in% names(datos))
    )
    
    datos$ID_invernadero <- paste(
      datos$Owner_id,
      datos$Greenhouse_id,
      sep = "__"
    )
    
    grupos <- split(
      datos,
      datos$ID_invernadero
    )
    
    do.call(
      rbind,
      lapply(grupos, function(x) {
        
        do.call(
          rbind,
          lapply(variables_manejo_informes, function(variable) {
            
            valores <- trimws(as.character(x[[variable]]))
            
            ausentes <- is.na(valores) | valores == ""
            
            categorias <- unique(valores[!ausentes])
            
            data.frame(
              Proyecto = proyecto,
              ID_invernadero = unique(x$ID_invernadero),
              Variable = variable,
              N_muestras = nrow(x),
              N_categorias = length(categorias),
              Categorias = paste(categorias, collapse = "; "),
              Valores_ausentes = sum(ausentes),
              Homogeneo = length(categorias) == 1 &&
                !any(ausentes),
              row.names = NULL
            )
          })
        )
      })
    )
  })
)

# Resumen de homogeneidad por proyecto

resumen_homogeneidad_manejo <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    tabla <- control_manejo_informes[
      control_manejo_informes$Proyecto == proyecto,
    ]
    
    data.frame(
      Proyecto = proyecto,
      Comprobaciones = nrow(tabla),
      Homogeneas = sum(tabla$Homogeneo),
      Heterogeneas = sum(tabla$N_categorias > 1),
      Con_ausentes = sum(tabla$Valores_ausentes > 0),
      row.names = NULL
    )
  })
)

print(
  resumen_homogeneidad_manejo,
  row.names = FALSE
)

# Identificación de posibles discrepancias

discrepancias_manejo_informes <- subset(
  control_manejo_informes,
  !Homogeneo
)

print(
  discrepancias_manejo_informes,
  row.names = FALSE
)

# 12.4.3. Generación de las tablas descriptivas de manejo agrícola

stopifnot(all(control_manejo_informes$Homogeneo))

generar_tablas_manejo <- function(proyecto) {
  
  datos <- control_manejo_informes[
    control_manejo_informes$Proyecto == proyecto,
  ]
  
  # Tabla de caracterización individual
  
  tabla_individual <- tablas_muestreo_informes[[proyecto]][
    , c("Proyecto", "ID_invernadero", "Owner_id", "Greenhouse_id")
  ]
  
  for (variable in variables_manejo_informes) {
    
    seleccion <- datos[datos$Variable == variable, ]
    
    tabla_individual[[variable]] <- seleccion$Categorias[
      match(
        tabla_individual$ID_invernadero,
        seleccion$ID_invernadero
      )
    ]
  }
  
  # Tabla de frecuencias por proyecto
  
  tabla_general <- do.call(
    rbind,
    lapply(variables_manejo_informes, function(variable) {
      
      frecuencias <- table(tabla_individual[[variable]])
      
      data.frame(
        Proyecto = proyecto,
        Variable = variable,
        Categoria = names(frecuencias),
        Invernaderos = as.integer(frecuencias),
        Total_invernaderos = nrow(tabla_individual),
        Porcentaje = 100 * as.integer(frecuencias) /
          nrow(tabla_individual),
        row.names = NULL
      )
    })
  )
  
  return(
    list(
      individual = tabla_individual,
      general = tabla_general
    )
  )
}

# Aplicación automatizada a ambos proyectos

tablas_manejo_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_tablas_manejo
  ),
  proyectos_informes
)

# Validación de las tablas generadas

control_tablas_manejo <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    individual <- tablas_manejo_informes[[proyecto]]$individual
    general <- tablas_manejo_informes[[proyecto]]$general
    
    suma_frecuencias <- tapply(
      general$Invernaderos,
      general$Variable,
      sum
    )
    
    suma_porcentajes <- tapply(
      general$Porcentaje,
      general$Variable,
      sum
    )
    
    data.frame(
      Proyecto = proyecto,
      Invernaderos = nrow(individual),
      Variables_manejo = length(variables_manejo_informes),
      Filas_tabla_general = nrow(general),
      IDs_correctos = setequal(
        individual$ID_invernadero,
        ids_proyectos_informes[[proyecto]]$invernaderos
      ),
      Valores_ausentes = sum(is.na(individual)),
      Frecuencias_correctas = all(
        suma_frecuencias == nrow(individual)
      ),
      Porcentajes_correctos = all(
        abs(suma_porcentajes - 100) < 1e-8
      ),
      row.names = NULL
    )
  })
)

print(control_tablas_manejo, row.names = FALSE)

# Inspección de las tablas generales de manejo

print(
  lapply(
    tablas_manejo_informes,
    function(x) x$general
  )
)

# Validación final

stopifnot(
  all(control_tablas_manejo$IDs_correctos),
  all(control_tablas_manejo$Valores_ausentes == 0),
  all(control_tablas_manejo$Frecuencias_correctas),
  all(control_tablas_manejo$Porcentajes_correctos)
)

# 12.4.4. Caracterización de las propiedades edáficas
# Validación de las variables edáficas

variables_edaficas_informes <- c(
  "pH",
  "EC",
  "TOC",
  "TN",
  "WRA",
  "CIC_Ca",
  "CIC_Mg",
  "CIC_Na",
  "CIC_K",
  "NOx",
  "PO4",
  "SO4",
  "Cl",
  "Mn",
  "Fe",
  "Cu",
  "Mo"
)

control_edafico_informes <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    datos <- datos_proyectos_informes[[proyecto]]$diversidad_alfa
    
    stopifnot(
      all(
        c(variables_edaficas_informes, "Texture") %in%
          names(datos)
      )
    )
    
    do.call(
      rbind,
      lapply(variables_edaficas_informes, function(variable) {
        
        valores <- datos[[variable]]
        
        numerica <- is.numeric(valores)
        
        validos <- if (numerica) {
          valores[is.finite(valores)]
        } else {
          numeric(0)
        }
        
        data.frame(
          Proyecto = proyecto,
          Variable = variable,
          N_muestras = length(valores),
          Numerica = numerica,
          Ausentes = sum(is.na(valores)),
          No_finitos = if (numerica) {
            sum(!is.finite(valores) & !is.na(valores))
          } else {
            NA_integer_
          },
          Negativos = sum(validos < 0),
          Ceros = sum(validos == 0),
          Minimo = if (length(validos) > 0) {
            min(validos)
          } else {
            NA_real_
          },
          Maximo = if (length(validos) > 0) {
            max(validos)
          } else {
            NA_real_
          },
          row.names = NULL
        )
      })
    )
  })
)

# Comprobación de la textura por invernadero

control_textura_informes <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    datos <- datos_proyectos_informes[[proyecto]]$diversidad_alfa
    
    datos$ID_invernadero <- paste(
      datos$Owner_id,
      datos$Greenhouse_id,
      sep = "__"
    )
    
    grupos <- split(
      datos,
      datos$ID_invernadero
    )
    
    do.call(
      rbind,
      lapply(grupos, function(x) {
        
        valores <- trimws(as.character(x$Texture))
        
        ausentes <- is.na(valores) | valores == ""
        
        categorias <- unique(valores[!ausentes])
        
        data.frame(
          Proyecto = proyecto,
          ID_invernadero = unique(x$ID_invernadero),
          N_muestras = nrow(x),
          N_texturas = length(categorias),
          Texturas = paste(categorias, collapse = "; "),
          Ausentes = sum(ausentes),
          Homogenea = length(categorias) == 1 &&
            !any(ausentes),
          row.names = NULL
        )
      })
    )
  })
)

# Inspección de los resultados

print(
  control_edafico_informes,
  row.names = FALSE
)

print(
  control_textura_informes,
  row.names = FALSE
)

# 12.4.5. Diagnóstico de los valores edáficos iguales a cero

diagnostico_ceros_edaficos <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    datos <- datos_proyectos_informes[[proyecto]]$diversidad_alfa
    
    matriz <- as.matrix(
      datos[, variables_edaficas_informes, drop = FALSE]
    )
    
    posiciones <- which(
      matriz == 0,
      arr.ind = TRUE
    )
    
    data.frame(
      Proyecto = rep(proyecto, nrow(posiciones)),
      Code = datos$Code[posiciones[, 1]],
      Owner_id = datos$Owner_id[posiciones[, 1]],
      Greenhouse_id = datos$Greenhouse_id[posiciones[, 1]],
      Variable = colnames(matriz)[posiciones[, 2]],
      Valor = matriz[posiciones],
      row.names = NULL
    )
  })
)

# Ordenación por proyecto y muestra

diagnostico_ceros_edaficos <- diagnostico_ceros_edaficos[
  order(
    diagnostico_ceros_edaficos$Proyecto,
    diagnostico_ceros_edaficos$Code,
    diagnostico_ceros_edaficos$Variable
  ),
]

rownames(diagnostico_ceros_edaficos) <- NULL

print(
  diagnostico_ceros_edaficos,
  row.names = FALSE
)

# Resumen de las variables afectadas por muestra

resumen_ceros_muestras <- aggregate(
  Variable ~ Proyecto + Code + Owner_id + Greenhouse_id,
  data = diagnostico_ceros_edaficos,
  FUN = function(x) paste(x, collapse = "; ")
)

names(resumen_ceros_muestras)[5] <- "Variables_con_ceros"

print(
  resumen_ceros_muestras,
  row.names = FALSE
)

# Validación del número total de ceros

stopifnot(
  nrow(diagnostico_ceros_edaficos) ==
    sum(control_edafico_informes$Ceros)
)

# 12.4.6. Generación automatizada de las tablas edáficas cuantitativas

# Función auxiliar de estadísticos descriptivos

calcular_estadisticos_informes <- function(x) {
  
  x <- x[is.finite(x)]
  
  n <- length(x)
  
  data.frame(
    N = n,
    Media = if (n > 0) mean(x) else NA_real_,
    Mediana = if (n > 0) median(x) else NA_real_,
    SD = if (n > 1) sd(x) else NA_real_,
    Q1 = if (n > 0) {
      quantile(x, 0.25, names = FALSE)
    } else NA_real_,
    Q3 = if (n > 0) {
      quantile(x, 0.75, names = FALSE)
    } else NA_real_,
    Minimo = if (n > 0) min(x) else NA_real_,
    Maximo = if (n > 0) max(x) else NA_real_,
    Ceros = sum(x == 0)
  )
}

# Función de caracterización edáfica por proyecto

generar_tablas_edaficas <- function(proyecto) {
  
  datos <- datos_proyectos_informes[[proyecto]]$diversidad_alfa
  
  datos$ID_invernadero <- paste(
    datos$Owner_id,
    datos$Greenhouse_id,
    sep = "__"
  )
  
  grupos <- split(
    datos,
    datos$ID_invernadero
  )
  
  # Caracterización individual por invernadero
  
  tabla_individual <- do.call(
    rbind,
    lapply(grupos, function(x) {
      
      do.call(
        rbind,
        lapply(variables_edaficas_informes, function(variable) {
          
          cbind(
            data.frame(
              Proyecto = proyecto,
              ID_invernadero = unique(x$ID_invernadero),
              Owner_id = unique(x$Owner_id),
              Greenhouse_id = unique(x$Greenhouse_id),
              Variable = variable,
              N_muestras = nrow(x)
            ),
            calcular_estadisticos_informes(x[[variable]])
          )
        })
      )
    })
  )
  
  rownames(tabla_individual) <- NULL
  
  # Caracterización general a partir de las medias
  # de los invernaderos del propio proyecto
  
  tabla_general <- do.call(
    rbind,
    lapply(variables_edaficas_informes, function(variable) {
      
      seleccion <- tabla_individual[
        tabla_individual$Variable == variable,
      ]
      
      cbind(
        data.frame(
          Proyecto = proyecto,
          Variable = variable,
          N_invernaderos = nrow(seleccion)
        ),
        calcular_estadisticos_informes(seleccion$Media)
      )
    })
  )
  
  rownames(tabla_general) <- NULL
  
  return(
    list(
      individual = tabla_individual,
      general = tabla_general
    )
  )
}

# Aplicación independiente a cada proyecto

tablas_edaficas_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_tablas_edaficas
  ),
  proyectos_informes
)

# Validación de las tablas generadas

control_tablas_edaficas <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    individual <- tablas_edaficas_informes[[proyecto]]$individual
    general <- tablas_edaficas_informes[[proyecto]]$general
    
    ids <- ids_proyectos_informes[[proyecto]]
    
    data.frame(
      Proyecto = proyecto,
      Invernaderos = length(unique(individual$ID_invernadero)),
      Variables = length(unique(individual$Variable)),
      Filas_individual = nrow(individual),
      Filas_general = nrow(general),
      IDs_correctos = setequal(
        individual$ID_invernadero,
        ids$invernaderos
      ),
      Registros_correctos = nrow(individual) ==
        length(ids$invernaderos) *
        length(variables_edaficas_informes),
      Muestras_validas = all(
        individual$N == individual$N_muestras
      ),
      SD_no_estimables = sum(is.na(individual$SD)),
      Ceros_originales = sum(individual$Ceros),
      Peso_equilibrado = all(
        general$N == length(ids$invernaderos)
      ),
      row.names = NULL
    )
  })
)

print(
  control_tablas_edaficas,
  row.names = FALSE
)

# Inspección de los estadísticos generales de cada proyecto

print(tablas_edaficas_informes$PROSUELO$general)

print(tablas_edaficas_informes$FIGURA$general)

# Validación final

stopifnot(
  all(control_tablas_edaficas$IDs_correctos),
  all(control_tablas_edaficas$Registros_correctos),
  all(control_tablas_edaficas$Muestras_validas),
  all(control_tablas_edaficas$Peso_equilibrado),
  sum(control_tablas_edaficas$Ceros_originales) ==
    nrow(diagnostico_ceros_edaficos)
)

# 12.4.7. Generación automatizada de las tablas de textura

generar_tablas_textura <- function(proyecto) {
  
  datos <- datos_proyectos_informes[[proyecto]]$diversidad_alfa
  
  datos$ID_invernadero <- paste(
    datos$Owner_id,
    datos$Greenhouse_id,
    sep = "__"
  )
  
  grupos <- split(
    datos,
    datos$ID_invernadero
  )
  
  # Caracterización textural individual
  
  tabla_individual <- do.call(
    rbind,
    lapply(grupos, function(x) {
      
      frecuencias <- table(
        trimws(as.character(x$Texture))
      )
      
      data.frame(
        Proyecto = proyecto,
        ID_invernadero = unique(x$ID_invernadero),
        Owner_id = unique(x$Owner_id),
        Greenhouse_id = unique(x$Greenhouse_id),
        Textura = names(frecuencias),
        N_muestras = as.integer(frecuencias),
        Total_muestras = nrow(x),
        Porcentaje_muestras = 100 *
          as.integer(frecuencias) / nrow(x),
        row.names = NULL
      )
    })
  )
  
  rownames(tabla_individual) <- NULL
  
  # Caracterización textural general del proyecto
  
  total_invernaderos <- length(
    unique(tabla_individual$ID_invernadero)
  )
  
  texturas <- split(
    tabla_individual,
    tabla_individual$Textura
  )
  
  tabla_general <- do.call(
    rbind,
    lapply(texturas, function(x) {
      
      n_invernaderos <- length(
        unique(x$ID_invernadero)
      )
      
      data.frame(
        Proyecto = proyecto,
        Textura = unique(x$Textura),
        Invernaderos_presencia = n_invernaderos,
        Total_invernaderos = total_invernaderos,
        Porcentaje_presencia = 100 *
          n_invernaderos / total_invernaderos,
        N_muestras = sum(x$N_muestras),
        row.names = NULL
      )
    })
  )
  
  rownames(tabla_general) <- NULL
  
  return(
    list(
      individual = tabla_individual,
      general = tabla_general
    )
  )
}

# Aplicación independiente a cada proyecto

tablas_textura_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_tablas_textura
  ),
  proyectos_informes
)

# Validación de las tablas generadas

control_tablas_textura <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    individual <- tablas_textura_informes[[proyecto]]$individual
    general <- tablas_textura_informes[[proyecto]]$general
    
    ids <- ids_proyectos_informes[[proyecto]]
    
    suma_porcentajes <- tapply(
      individual$Porcentaje_muestras,
      individual$ID_invernadero,
      sum
    )
    
    numero_texturas <- table(
      individual$ID_invernadero
    )
    
    data.frame(
      Proyecto = proyecto,
      Invernaderos = length(
        unique(individual$ID_invernadero)
      ),
      Clases_texturales = nrow(general),
      Filas_individual = nrow(individual),
      Muestras = sum(individual$N_muestras),
      Invernaderos_varias_texturas = sum(
        numero_texturas > 1
      ),
      IDs_correctos = setequal(
        individual$ID_invernadero,
        ids$invernaderos
      ),
      Muestras_correctas = sum(individual$N_muestras) ==
        length(ids$muestras),
      Porcentajes_individuales_correctos = all(
        abs(suma_porcentajes - 100) < 1e-8
      ),
      Presencias_correctas = all(
        general$Porcentaje_presencia > 0 &
          general$Porcentaje_presencia <= 100
      ),
      row.names = NULL
    )
  })
)

print(control_tablas_textura, row.names = FALSE)

# Inspección de las tablas generales independientes

print(tablas_textura_informes$PROSUELO$general)

print(tablas_textura_informes$FIGURA$general)

# Validación final

stopifnot(
  all(control_tablas_textura$IDs_correctos),
  all(control_tablas_textura$Muestras_correctas),
  all(control_tablas_textura$Porcentajes_individuales_correctos),
  all(control_tablas_textura$Presencias_correctas)
)

# 12.4.8. Caracterización de la diversidad alfa microbiana

# 12.4.8.1. Validación de las variables de diversidad alfa

variables_alfa_informes <- c(
  "lecturas_16s",
  "riqueza_16s",
  "shannon_16s",
  "simpson_16s",
  "shannon_16s_5000_media",
  "lecturas_its",
  "riqueza_its",
  "shannon_its",
  "simpson_its",
  "shannon_its_7000_media"
)

control_alfa_informes <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    datos <- datos_proyectos_informes[[proyecto]]$diversidad_alfa
    
    stopifnot(
      all(variables_alfa_informes %in% names(datos))
    )
    
    do.call(
      rbind,
      lapply(variables_alfa_informes, function(variable) {
        
        valores <- datos[[variable]]
        
        numerica <- is.numeric(valores)
        
        validos <- if (numerica) {
          valores[is.finite(valores)]
        } else {
          numeric(0)
        }
        
        data.frame(
          Proyecto = proyecto,
          Variable = variable,
          N_muestras = length(valores),
          Numerica = numerica,
          N_validos = length(validos),
          Ausentes = sum(is.na(valores)),
          No_finitos = if (numerica) {
            sum(!is.finite(valores) & !is.na(valores))
          } else {
            NA_integer_
          },
          Negativos = sum(validos < 0),
          Ceros = sum(validos == 0),
          Minimo = if (length(validos) > 0) {
            min(validos)
          } else NA_real_,
          Maximo = if (length(validos) > 0) {
            max(validos)
          } else NA_real_,
          row.names = NULL
        )
      })
    )
  })
)

print(
  control_alfa_informes,
  row.names = FALSE
)

# Comprobación de las profundidades de secuenciación

control_profundidad_alfa <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    datos <- datos_proyectos_informes[[proyecto]]$diversidad_alfa
    
    data.frame(
      Proyecto = proyecto,
      Marcador = c("16S", "ITS"),
      N_muestras = nrow(datos),
      Profundidad_referencia = c(5000, 7000),
      Muestras_bajo_profundidad = c(
        sum(datos$lecturas_16s < 5000, na.rm = TRUE),
        sum(datos$lecturas_its < 7000, na.rm = TRUE)
      ),
      Shannon_estandarizado_ausente = c(
        sum(is.na(datos$shannon_16s_5000_media)),
        sum(is.na(datos$shannon_its_7000_media))
      ),
      row.names = NULL
    )
  })
)

print(
  control_profundidad_alfa,
  row.names = FALSE
)

# 12.4.8.2. Generación automatizada de las tablas de diversidad alfa

generar_tablas_alfa <- function(proyecto) {
  
  datos <- datos_proyectos_informes[[proyecto]]$diversidad_alfa
  
  datos$ID_invernadero <- paste(
    datos$Owner_id,
    datos$Greenhouse_id,
    sep = "__"
  )
  
  grupos <- split(
    datos,
    datos$ID_invernadero
  )
  
  # Caracterización individual por invernadero
  
  tabla_individual <- do.call(
    rbind,
    lapply(grupos, function(x) {
      
      do.call(
        rbind,
        lapply(variables_alfa_informes, function(variable) {
          
          cbind(
            data.frame(
              Proyecto = proyecto,
              ID_invernadero = unique(x$ID_invernadero),
              Owner_id = unique(x$Owner_id),
              Greenhouse_id = unique(x$Greenhouse_id),
              Marcador = if (
                grepl("_16s", variable)
              ) "16S" else "ITS",
              Variable = variable,
              N_muestras = nrow(x)
            ),
            calcular_estadisticos_informes(x[[variable]])
          )
        })
      )
    })
  )
  
  rownames(tabla_individual) <- NULL
  
  # Caracterización general del proyecto
  # Cada invernadero tiene el mismo peso descriptivo
  
  tabla_general <- do.call(
    rbind,
    lapply(variables_alfa_informes, function(variable) {
      
      seleccion <- tabla_individual[
        tabla_individual$Variable == variable,
      ]
      
      cbind(
        data.frame(
          Proyecto = proyecto,
          Marcador = unique(seleccion$Marcador),
          Variable = variable,
          N_invernaderos = nrow(seleccion)
        ),
        calcular_estadisticos_informes(seleccion$Media)
      )
    })
  )
  
  rownames(tabla_general) <- NULL
  
  return(
    list(
      individual = tabla_individual,
      general = tabla_general
    )
  )
}

# Aplicación independiente a cada proyecto

tablas_alfa_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_tablas_alfa
  ),
  proyectos_informes
)

# Validación de las tablas generadas

control_tablas_alfa <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    individual <- tablas_alfa_informes[[proyecto]]$individual
    general <- tablas_alfa_informes[[proyecto]]$general
    
    ids <- ids_proyectos_informes[[proyecto]]
    
    data.frame(
      Proyecto = proyecto,
      Invernaderos = length(
        unique(individual$ID_invernadero)
      ),
      Variables = length(unique(individual$Variable)),
      Filas_individual = nrow(individual),
      Filas_general = nrow(general),
      IDs_correctos = setequal(
        individual$ID_invernadero,
        ids$invernaderos
      ),
      Registros_correctos = nrow(individual) ==
        length(ids$invernaderos) *
        length(variables_alfa_informes),
      Muestras_validas = all(
        individual$N == individual$N_muestras
      ),
      SD_no_estimables = sum(is.na(individual$SD)),
      Ceros = sum(individual$Ceros),
      Peso_equilibrado = all(
        general$N == length(ids$invernaderos)
      ),
      row.names = NULL
    )
  })
)

print(
  control_tablas_alfa,
  row.names = FALSE
)

# Inspección de las tablas generales independientes

print(tablas_alfa_informes$PROSUELO$general)

print(tablas_alfa_informes$FIGURA$general)

# Validación final

stopifnot(
  all(control_tablas_alfa$IDs_correctos),
  all(control_tablas_alfa$Registros_correctos),
  all(control_tablas_alfa$Muestras_validas),
  all(control_tablas_alfa$Peso_equilibrado),
  all(control_tablas_alfa$Ceros == 0)
)

# 12.4.9. Caracterización de la diversidad beta

# 12.4.9.1. Validación de las coordenadas de diversidad beta

control_beta_informes <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    tabla <- resultados_proyectos_informes[[proyecto]]$beta_pcoa
    
    ids <- ids_proyectos_informes[[proyecto]]$invernaderos
    
    marcadores <- unique(tabla$marcador)
    
    do.call(
      rbind,
      lapply(marcadores, function(marcador) {
        
        seleccion <- tabla[
          tabla$marcador == marcador,
        ]
        
        muestreo <- tablas_muestreo_informes[[proyecto]]
        
        n_muestras_referencia <- muestreo$N_muestras[
          match(
            seleccion$ID_invernadero,
            muestreo$ID_invernadero
          )
        ]
        
        coordenadas <- as.matrix(
          seleccion[, c("PCoA1", "PCoA2"), drop = FALSE]
        )
        
        data.frame(
          Proyecto = proyecto,
          Marcador = marcador,
          Invernaderos = nrow(seleccion),
          IDs_correctos = setequal(
            seleccion$ID_invernadero,
            ids
          ),
          IDs_duplicados = sum(
            duplicated(seleccion$ID_invernadero)
          ),
          Coordenadas_numericas = is.numeric(coordenadas),
          Coordenadas_finitas = all(
            is.finite(coordenadas)
          ),
          Muestras_correctas = all(
            seleccion$n_muestras == n_muestras_referencia
          ),
          PCoA1_min = min(seleccion$PCoA1),
          PCoA1_max = max(seleccion$PCoA1),
          PCoA2_min = min(seleccion$PCoA2),
          PCoA2_max = max(seleccion$PCoA2),
          row.names = NULL
        )
      })
    )
  })
)

print(
  control_beta_informes,
  row.names = FALSE
)

# Validación final

stopifnot(
  nrow(control_beta_informes) == 4,
  all(table(control_beta_informes$Proyecto) == 2),
  all(control_beta_informes$IDs_correctos),
  all(control_beta_informes$IDs_duplicados == 0),
  all(control_beta_informes$Coordenadas_numericas),
  all(control_beta_informes$Coordenadas_finitas),
  all(control_beta_informes$Muestras_correctas)
)

# 12.4.9.2. Recuperación de los resultados complementarios
# de diversidad beta

archivos_beta_informes <- inventario_resultados_informes[
  grepl(
    "beta|pcoa|bray|distancia|disimilitud|eigen|varianza",
    basename(inventario_resultados_informes$Archivo),
    ignore.case = TRUE
  ) &
    !grepl(
      "integracion_multivariante",
      inventario_resultados_informes$Archivo,
      fixed = TRUE
    ),
  ,
  drop = FALSE
]

print(
  archivos_beta_informes,
  row.names = FALSE
)

# 12.4.9.3. Recuperación de los parámetros de diversidad beta

fuentes_beta_complementarias <- c(
  evaluacion_pcoa = "results/beta_evaluacion_pcoa_bray.csv",
  resumen_general = "results/beta_resumen_general.csv",
  concordancia_metricas = "results/beta_concordancia_metricas.csv",
  factores_metodologicos = "results/beta_factores_metodologicos.csv"
)

# Comprobación de disponibilidad

stopifnot(
  all(file.exists(fuentes_beta_complementarias))
)

# Importación de los resultados originales

resultados_beta_complementarios <- lapply(
  fuentes_beta_complementarias,
  function(archivo) {
    
    read.csv(
      archivo,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  }
)

# Inspección conjunta de los resultados

for (nombre in names(resultados_beta_complementarios)) {
  
  cat("\n========================================\n")
  cat(nombre, "\n")
  cat("========================================\n")
  
  print(
    resultados_beta_complementarios[[nombre]],
    row.names = FALSE
  )
}

# 12.4.9.4. Preparación de los datos de diversidad beta
# para los informes técnicos

parametros_pcoa_informes <-
  resultados_beta_complementarios$evaluacion_pcoa

# Comprobación de los parámetros recuperados

stopifnot(
  setequal(
    parametros_pcoa_informes$marcador,
    c("16S", "ITS")
  ),
  !anyDuplicated(parametros_pcoa_informes$marcador),
  all(is.finite(parametros_pcoa_informes$porcentaje_eje1)),
  all(is.finite(parametros_pcoa_informes$porcentaje_eje2)),
  all(
    abs(
      parametros_pcoa_informes$porcentaje_eje1 +
        parametros_pcoa_informes$porcentaje_eje2 -
        parametros_pcoa_informes$porcentaje_ejes12
    ) < 1e-4
  )
)

# Función de preparación de las tablas de diversidad beta

generar_tablas_beta <- function(proyecto) {
  
  tabla <- resultados_proyectos_informes[[proyecto]]$beta_pcoa
  
  tabla$Proyecto <- proyecto
  
  # Correspondencia con los parámetros de la PCoA original
  
  posiciones <- match(
    tabla$marcador,
    parametros_pcoa_informes$marcador
  )
  
  stopifnot(!anyNA(posiciones))
  
  tabla$Porcentaje_PCoA1 <-
    parametros_pcoa_informes$porcentaje_eje1[posiciones]
  
  tabla$Porcentaje_PCoA2 <-
    parametros_pcoa_informes$porcentaje_eje2[posiciones]
  
  tabla$Porcentaje_acumulado <-
    parametros_pcoa_informes$porcentaje_ejes12[posiciones]
  
  # Etiquetas automatizadas para las futuras figuras
  
  tabla$Etiqueta_PCoA1 <- sprintf(
    "PCoA1 (%.2f %%)",
    tabla$Porcentaje_PCoA1
  )
  
  tabla$Etiqueta_PCoA2 <- sprintf(
    "PCoA2 (%.2f %%)",
    tabla$Porcentaje_PCoA2
  )
  
  # Identificación explícita del origen de la ordenación
  
  tabla$Origen_ordenacion <- "PCoA global del TFM"
  
  tabla <- tabla[
    order(tabla$marcador, tabla$ID_invernadero),
  ]
  
  rownames(tabla) <- NULL
  
  return(tabla)
}

# Aplicación independiente a cada proyecto

tablas_beta_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_tablas_beta
  ),
  proyectos_informes
)

# Validación de las tablas generadas

control_tablas_beta <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    tabla <- tablas_beta_informes[[proyecto]]
    
    ids <- ids_proyectos_informes[[proyecto]]$invernaderos
    
    data.frame(
      Proyecto = proyecto,
      Invernaderos = length(unique(tabla$ID_invernadero)),
      Marcadores = length(unique(tabla$marcador)),
      Registros = nrow(tabla),
      IDs_correctos = setequal(
        tabla$ID_invernadero,
        ids
      ),
      Registros_correctos = nrow(tabla) ==
        length(ids) * 2,
      Duplicados = sum(
        duplicated(
          tabla[, c("ID_invernadero", "marcador")]
        )
      ),
      Parametros_completos = all(
        is.finite(tabla$Porcentaje_PCoA1) &
          is.finite(tabla$Porcentaje_PCoA2) &
          is.finite(tabla$Porcentaje_acumulado)
      ),
      Origen_correcto = all(
        tabla$Origen_ordenacion == "PCoA global del TFM"
      ),
      row.names = NULL
    )
  })
)

print(
  control_tablas_beta,
  row.names = FALSE
)

# Comprobación de las etiquetas y del origen

for (proyecto in proyectos_informes) {
  
  cat("\n", proyecto, "\n")
  
  print(
    unique(
      tablas_beta_informes[[proyecto]][,
                                       c(
                                         "marcador",
                                         "Etiqueta_PCoA1",
                                         "Etiqueta_PCoA2",
                                         "Porcentaje_acumulado",
                                         "Origen_ordenacion"
                                       )
      ]
    ),
    row.names = FALSE
  )
}

# Validación final

stopifnot(
  all(control_tablas_beta$IDs_correctos),
  all(control_tablas_beta$Registros_correctos),
  all(control_tablas_beta$Duplicados == 0),
  all(control_tablas_beta$Parametros_completos),
  all(control_tablas_beta$Origen_correcto)
)

# 12.4.10. Caracterización de la composición taxonómica

# 12.4.10.1. Validación de las matrices taxonómicas

fuentes_taxonomicas_informes <- c(
  "filo_16s",
  "familia_16s",
  "filo_its",
  "familia_its"
)

control_taxonomia_informes <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    resultados <- resultados_proyectos_informes[[proyecto]]
    
    ids <- ids_proyectos_informes[[proyecto]]$invernaderos
    
    do.call(
      rbind,
      lapply(fuentes_taxonomicas_informes, function(fuente) {
        
        tabla <- resultados[[fuente]]
        
        matriz <- as.matrix(
          tabla[, ids, drop = FALSE]
        )
        
        stopifnot(is.numeric(matriz))
        
        sumas <- colSums(matriz)
        
        escala <- if (
          all(is.finite(sumas)) &&
          all(abs(sumas - 1) < 1e-6)
        ) {
          "Proporcion"
        } else if (
          all(is.finite(sumas)) &&
          all(abs(sumas - 100) < 1e-4)
        ) {
          "Porcentaje"
        } else {
          "Revisar"
        }
        
        data.frame(
          Proyecto = proyecto,
          Fuente = fuente,
          Invernaderos = ncol(matriz),
          Taxones_totales = nrow(matriz),
          Taxones_presentes = sum(
            rowSums(matriz > 0, na.rm = TRUE) > 0
          ),
          Taxones_ausentes = sum(
            rowSums(matriz > 0, na.rm = TRUE) == 0
          ),
          Taxones_duplicados = sum(
            duplicated(tabla$taxon)
          ),
          Etiquetas_ausentes = sum(
            is.na(tabla$taxon) |
              trimws(tabla$taxon) == ""
          ),
          IDs_correctos = setequal(
            setdiff(names(tabla), "taxon"),
            ids
          ),
          Numerica = is.numeric(matriz),
          Valores_ausentes = sum(is.na(matriz)),
          Valores_no_finitos = sum(
            !is.finite(matriz) & !is.na(matriz)
          ),
          Valores_negativos = sum(
            matriz < 0,
            na.rm = TRUE
          ),
          Suma_minima = min(sumas),
          Suma_maxima = max(sumas),
          Escala = escala,
          row.names = NULL
        )
      })
    )
  })
)

print(
  control_taxonomia_informes,
  row.names = FALSE
)

# Validación de la integridad taxonómica

stopifnot(
  nrow(control_taxonomia_informes) == 8,
  all(control_taxonomia_informes$IDs_correctos),
  all(control_taxonomia_informes$Numerica),
  all(control_taxonomia_informes$Taxones_duplicados == 0),
  all(control_taxonomia_informes$Etiquetas_ausentes == 0),
  all(control_taxonomia_informes$Valores_ausentes == 0),
  all(control_taxonomia_informes$Valores_no_finitos == 0),
  all(control_taxonomia_informes$Valores_negativos == 0),
  all(
    control_taxonomia_informes$Taxones_presentes +
      control_taxonomia_informes$Taxones_ausentes ==
      control_taxonomia_informes$Taxones_totales
  )
)

# 12.4.10.2. Generación automatizada de las tablas
# de composición taxonómica

generar_tablas_taxonomicas <- function(proyecto, fuente) {
  
  tabla <- resultados_proyectos_informes[[proyecto]][[fuente]]
  
  ids <- ids_proyectos_informes[[proyecto]]$invernaderos
  
  matriz <- as.matrix(
    tabla[, ids, drop = FALSE]
  )
  
  rownames(matriz) <- tabla$taxon
  
  # Identificación del marcador y nivel taxonómico
  
  marcador <- if (
    grepl("_16s$", fuente)
  ) "16S" else "ITS"
  
  nivel <- if (
    grepl("^filo_", fuente)
  ) "Filo" else "Familia"
  
  # Conservación de las categorías presentes
  # en al menos un invernadero del proyecto
  
  presentes <- rowSums(matriz > 0) > 0
  
  matriz <- matriz[
    presentes,
    ,
    drop = FALSE
  ]
  
  # Tabla individual de abundancias relativas
  
  tabla_individual <- do.call(
    rbind,
    lapply(ids, function(id) {
      
      data.frame(
        Proyecto = proyecto,
        ID_invernadero = id,
        Marcador = marcador,
        Nivel = nivel,
        Taxon = rownames(matriz),
        Abundancia_pct = as.numeric(matriz[, id]),
        row.names = NULL
      )
    })
  )
  
  # Tabla general de estadísticos descriptivos
  
  tabla_general <- do.call(
    rbind,
    lapply(seq_len(nrow(matriz)), function(i) {
      
      valores <- as.numeric(matriz[i, ])
      
      n_presencia <- sum(valores > 0)
      
      cbind(
        data.frame(
          Proyecto = proyecto,
          Marcador = marcador,
          Nivel = nivel,
          Taxon = rownames(matriz)[i],
          N_invernaderos = length(ids),
          Invernaderos_presencia = n_presencia,
          Prevalencia_pct = 100 *
            n_presencia / length(ids)
        ),
        calcular_estadisticos_informes(valores)
      )
    })
  )
  
  # Ordenación por abundancia relativa
  
  tabla_individual <- tabla_individual[
    order(
      tabla_individual$ID_invernadero,
      -tabla_individual$Abundancia_pct,
      tabla_individual$Taxon
    ),
  ]
  
  tabla_general <- tabla_general[
    order(
      -tabla_general$Media,
      tabla_general$Taxon
    ),
  ]
  
  rownames(tabla_individual) <- NULL
  rownames(tabla_general) <- NULL
  
  return(
    list(
      individual = tabla_individual,
      general = tabla_general
    )
  )
}

# Aplicación automatizada a las cuatro fuentes
# taxonómicas de cada proyecto

tablas_taxonomicas_informes <- setNames(
  lapply(proyectos_informes, function(proyecto) {
    
    setNames(
      lapply(fuentes_taxonomicas_informes, function(fuente) {
        
        generar_tablas_taxonomicas(
          proyecto,
          fuente
        )
      }),
      fuentes_taxonomicas_informes
    )
  }),
  proyectos_informes
)

# Validación de las tablas generadas

control_tablas_taxonomicas <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    ids <- ids_proyectos_informes[[proyecto]]$invernaderos
    
    do.call(
      rbind,
      lapply(fuentes_taxonomicas_informes, function(fuente) {
        
        tablas <- tablas_taxonomicas_informes[[proyecto]][[fuente]]
        
        individual <- tablas$individual
        general <- tablas$general
        
        referencia <- control_taxonomia_informes[
          control_taxonomia_informes$Proyecto == proyecto &
            control_taxonomia_informes$Fuente == fuente,
        ]
        
        sumas_individuales <- tapply(
          individual$Abundancia_pct,
          individual$ID_invernadero,
          sum
        )
        
        data.frame(
          Proyecto = proyecto,
          Fuente = fuente,
          Invernaderos = length(
            unique(individual$ID_invernadero)
          ),
          Taxones = nrow(general),
          Filas_individual = nrow(individual),
          Filas_general = nrow(general),
          IDs_correctos = setequal(
            individual$ID_invernadero,
            ids
          ),
          Taxones_correctos = nrow(general) ==
            referencia$Taxones_presentes,
          Registros_correctos = nrow(individual) ==
            referencia$Taxones_presentes * length(ids),
          Duplicados = sum(
            duplicated(
              individual[, c("ID_invernadero", "Taxon")]
            )
          ),
          Sumas_individuales_correctas = all(
            abs(sumas_individuales - 100) < 1e-4
          ),
          Suma_media_correcta = abs(
            sum(general$Media) - 100
          ) < 1e-4,
          Prevalencias_correctas = all(
            general$Prevalencia_pct > 0 &
              general$Prevalencia_pct <= 100
          ),
          Peso_equilibrado = all(
            general$N == length(ids)
          ),
          Ceros_correctos = all(
            general$Ceros + general$Invernaderos_presencia ==
              length(ids)
          ),
          row.names = NULL
        )
      })
    )
  })
)

print(
  control_tablas_taxonomicas,
  row.names = FALSE
)

# Inspección de las cinco categorías más abundantes
# de cada fuente taxonómica y proyecto

for (proyecto in proyectos_informes) {
  
  cat("\n========================================\n")
  cat(proyecto, "\n")
  cat("========================================\n")
  
  for (fuente in fuentes_taxonomicas_informes) {
    
    cat("\n", fuente, "\n")
    
    print(
      head(
        tablas_taxonomicas_informes[[proyecto]][[fuente]]$general[
          ,
          c(
            "Taxon",
            "Media",
            "Mediana",
            "SD",
            "Prevalencia_pct"
          )
        ],
        5
      ),
      row.names = FALSE
    )
  }
}

# Validación final

stopifnot(
  nrow(control_tablas_taxonomicas) == 8,
  all(control_tablas_taxonomicas$IDs_correctos),
  all(control_tablas_taxonomicas$Taxones_correctos),
  all(control_tablas_taxonomicas$Registros_correctos),
  all(control_tablas_taxonomicas$Duplicados == 0),
  all(control_tablas_taxonomicas$Sumas_individuales_correctas),
  all(control_tablas_taxonomicas$Suma_media_correcta),
  all(control_tablas_taxonomicas$Prevalencias_correctas),
  all(control_tablas_taxonomicas$Peso_equilibrado),
  all(control_tablas_taxonomicas$Ceros_correctos)
)

# 12.4.10.3. Caracterización específica de las arqueas

# 12.4.10.3.1. Validación de los datos de arqueas

control_arqueas_informes <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    tabla <- resultados_proyectos_informes[[proyecto]]$arqueas
    
    ids <- ids_proyectos_informes[[proyecto]]$invernaderos
    
    muestreo <- tablas_muestreo_informes[[proyecto]]
    
    valores <- tabla$abundancia_relativa
    
    stopifnot(is.numeric(valores))
    
    posiciones <- match(
      tabla$ID_invernadero,
      muestreo$ID_invernadero
    )
    
    data.frame(
      Proyecto = proyecto,
      Invernaderos = nrow(tabla),
      IDs_correctos = setequal(
        tabla$ID_invernadero,
        ids
      ),
      Duplicados = sum(
        duplicated(tabla$ID_invernadero)
      ),
      Muestras_correctas = !anyNA(posiciones) &&
        all(
          tabla$n_muestras ==
            muestreo$N_muestras[posiciones]
        ),
      Numerica = is.numeric(valores),
      Ausentes = sum(is.na(valores)),
      No_finitos = sum(
        !is.finite(valores) & !is.na(valores)
      ),
      Negativos = sum(valores < 0, na.rm = TRUE),
      Ceros = sum(valores == 0, na.rm = TRUE),
      Invernaderos_presencia = sum(
        valores > 0,
        na.rm = TRUE
      ),
      Minimo = min(valores),
      Maximo = max(valores),
      row.names = NULL
    )
  })
)

print(
  control_arqueas_informes,
  row.names = FALSE
)

# Inspección independiente de los valores originales

for (proyecto in proyectos_informes) {
  
  cat("\n========================================\n")
  cat(proyecto, "\n")
  cat("========================================\n")
  
  tabla <- resultados_proyectos_informes[[proyecto]]$arqueas
  
  print(
    tabla[
      order(-tabla$abundancia_relativa),
    ],
    row.names = FALSE
  )
}

# Validación de la integridad de los datos

stopifnot(
  all(control_arqueas_informes$IDs_correctos),
  all(control_arqueas_informes$Duplicados == 0),
  all(control_arqueas_informes$Muestras_correctas),
  all(control_arqueas_informes$Numerica),
  all(control_arqueas_informes$Ausentes == 0),
  all(control_arqueas_informes$No_finitos == 0),
  all(control_arqueas_informes$Negativos == 0),
  all(control_arqueas_informes$Maximo <= 100),
  all(
    control_arqueas_informes$Ceros +
      control_arqueas_informes$Invernaderos_presencia ==
      control_arqueas_informes$Invernaderos
  )
)

# 12.4.10.3.2. Generación automatizada de las tablas
# descriptivas de arqueas

generar_tablas_arqueas <- function(proyecto) {
  
  tabla_individual <-
    resultados_proyectos_informes[[proyecto]]$arqueas
  
  tabla_individual$Proyecto <- proyecto
  
  tabla_individual <- tabla_individual[
    ,
    c(
      "Proyecto",
      "ID_invernadero",
      "Owner_id",
      "Greenhouse_id",
      "n_muestras",
      "abundancia_relativa"
    )
  ]
  
  valores <- tabla_individual$abundancia_relativa
  
  n_invernaderos <- nrow(tabla_individual)
  
  # Caracterización general del proyecto
  
  tabla_general <- cbind(
    data.frame(
      Proyecto = proyecto,
      Variable = "Abundancia relativa de arqueas",
      N_invernaderos = n_invernaderos,
      Invernaderos_presencia = sum(valores > 0),
      Prevalencia_pct = 100 *
        sum(valores > 0) / n_invernaderos
    ),
    calcular_estadisticos_informes(valores)
  )
  
  # Contextualización de cada invernadero
  # respecto a la distribución de su propio proyecto
  
  tabla_contextualizacion <- tabla_individual
  
  tabla_contextualizacion$Mediana_proyecto <-
    tabla_general$Mediana
  
  tabla_contextualizacion$Q1_proyecto <-
    tabla_general$Q1
  
  tabla_contextualizacion$Q3_proyecto <-
    tabla_general$Q3
  
  tabla_contextualizacion$Diferencia_mediana <-
    valores - tabla_general$Mediana
  
  tabla_contextualizacion$Posicion_relativa <- ifelse(
    valores < tabla_general$Q1,
    "Por debajo de Q1",
    ifelse(
      valores > tabla_general$Q3,
      "Por encima de Q3",
      "Dentro del intervalo intercuartilico"
    )
  )
  
  # Ordenación por identificador
  
  tabla_individual <- tabla_individual[
    order(tabla_individual$ID_invernadero),
  ]
  
  tabla_contextualizacion <- tabla_contextualizacion[
    order(tabla_contextualizacion$ID_invernadero),
  ]
  
  rownames(tabla_individual) <- NULL
  rownames(tabla_general) <- NULL
  rownames(tabla_contextualizacion) <- NULL
  
  return(
    list(
      individual = tabla_individual,
      general = tabla_general,
      contextualizacion = tabla_contextualizacion
    )
  )
}

# Aplicación independiente a cada proyecto

tablas_arqueas_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_tablas_arqueas
  ),
  proyectos_informes
)

# Validación de las tablas generadas

control_tablas_arqueas <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    tablas <- tablas_arqueas_informes[[proyecto]]
    
    individual <- tablas$individual
    general <- tablas$general
    contexto <- tablas$contextualizacion
    
    ids <- ids_proyectos_informes[[proyecto]]
    
    original <- resultados_proyectos_informes[[proyecto]]$arqueas
    
    posiciones <- match(
      individual$ID_invernadero,
      original$ID_invernadero
    )
    
    data.frame(
      Proyecto = proyecto,
      Filas_individual = nrow(individual),
      Filas_general = nrow(general),
      Filas_contextualizacion = nrow(contexto),
      IDs_correctos = setequal(
        individual$ID_invernadero,
        ids$invernaderos
      ),
      Duplicados = sum(
        duplicated(individual$ID_invernadero)
      ),
      Valores_conservados = !anyNA(posiciones) &&
        all(
          individual$abundancia_relativa ==
            original$abundancia_relativa[posiciones]
        ),
      Prevalencia_correcta = general$Prevalencia_pct == 100,
      Peso_equilibrado = general$N ==
        length(ids$invernaderos),
      Contextualizacion_completa =
        nrow(contexto) == length(ids$invernaderos) &&
        identical(
          contexto$ID_invernadero,
          individual$ID_invernadero
        ) &&
        !anyNA(contexto$Posicion_relativa),
      row.names = NULL
    )
  })
)

print(
  control_tablas_arqueas,
  row.names = FALSE
)

# Inspección de los resultados independientes

for (proyecto in proyectos_informes) {
  
  cat("\n========================================\n")
  cat(proyecto, "\n")
  cat("========================================\n")
  
  print(
    tablas_arqueas_informes[[proyecto]]$general,
    row.names = FALSE
  )
  
  print(
    tablas_arqueas_informes[[proyecto]]$contextualizacion[
      ,
      c(
        "ID_invernadero",
        "abundancia_relativa",
        "Diferencia_mediana",
        "Posicion_relativa"
      )
    ],
    row.names = FALSE
  )
}

# Validación final

stopifnot(
  all(control_tablas_arqueas$IDs_correctos),
  all(control_tablas_arqueas$Duplicados == 0),
  all(control_tablas_arqueas$Valores_conservados),
  all(control_tablas_arqueas$Prevalencia_correcta),
  all(control_tablas_arqueas$Peso_equilibrado),
  all(control_tablas_arqueas$Contextualizacion_completa)
)

# ============================================================
# 12.4.11. CARACTERIZACIÓN FUNCIONAL MEDIANTE PICRUSt2
# ============================================================

# 12.4.11.1. Calidad y cobertura de las predicciones funcionales

# 12.4.11.1.1. Validación de los resultados recuperados

control_picrust2_informes <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    resultados <- resultados_proyectos_informes[[proyecto]]
    ids <- ids_proyectos_informes[[proyecto]]
    
    calidad <- resultados$picrust2_calidad
    cobertura <- resultados$picrust2_cobertura
    nsti <- resultados$picrust2_nsti
    
    muestreo <- tablas_muestreo_informes[[proyecto]]
    
    # Correspondencia entre las tablas recuperadas
    
    idx_muestreo <- match(
      calidad$ID_invernadero,
      muestreo$ID_invernadero
    )
    
    idx_nsti <- match(
      cobertura$Code_original,
      nsti$Code_original
    )
    
    # Variables cuantitativas de calidad por invernadero
    
    variables_calidad <- setdiff(
      names(calidad),
      c("ID_invernadero", "Owner_id", "n_muestras")
    )
    
    stopifnot(
      all(vapply(
        calidad[, variables_calidad, drop = FALSE],
        is.numeric,
        logical(1)
      )),
      is.numeric(cobertura$cobertura_pct),
      is.numeric(nsti$weighted_NSTI)
    )
    
    matriz_calidad <- as.matrix(
      calidad[, variables_calidad, drop = FALSE]
    )
    
    # Resumen de las comprobaciones
    
    data.frame(
      Proyecto = proyecto,
      
      Invernaderos = nrow(calidad),
      
      Muestras_cobertura = nrow(cobertura),
      
      Muestras_NSTI = nrow(nsti),
      
      IDs_invernaderos_correctos = setequal(
        calidad$ID_invernadero,
        ids$invernaderos
      ),
      
      IDs_cobertura_correctos = setequal(
        cobertura$Code_original,
        ids$muestras
      ),
      
      IDs_NSTI_correctos = setequal(
        nsti$Code_original,
        ids$muestras
      ),
      
      Duplicados_invernaderos = sum(
        duplicated(calidad$ID_invernadero)
      ),
      
      Duplicados_cobertura = sum(
        duplicated(cobertura$Code_original)
      ),
      
      Duplicados_NSTI = sum(
        duplicated(nsti$Code_original)
      ),
      
      Muestras_por_invernadero_correctas =
        !anyNA(idx_muestreo) &&
        isTRUE(all(
          calidad$n_muestras ==
            muestreo$N_muestras[idx_muestreo]
        )),
      
      Correspondencia_cobertura_NSTI =
        !anyNA(idx_nsti) &&
        isTRUE(all(
          cobertura$ID_invernadero ==
            nsti$ID_invernadero[idx_nsti] &
            cobertura$Owner_id ==
            nsti$Owner_id[idx_nsti]
        )),
      
      Valores_no_finitos =
        sum(!is.finite(matriz_calidad)) +
        sum(!is.finite(cobertura$cobertura_pct)) +
        sum(!is.finite(nsti$weighted_NSTI)),
      
      Valores_negativos =
        sum(matriz_calidad < 0, na.rm = TRUE) +
        sum(cobertura$cobertura_pct < 0, na.rm = TRUE) +
        sum(nsti$weighted_NSTI < 0, na.rm = TRUE),
      
      Cobertura_rango_correcto = isTRUE(all(
        cobertura$cobertura_pct >= 0 &
          cobertura$cobertura_pct <= 100
      )) &&
        isTRUE(all(
          matriz_calidad[
            ,
            grepl("^cobertura_", variables_calidad),
            drop = FALSE
          ] >= 0 &
            matriz_calidad[
              ,
              grepl("^cobertura_", variables_calidad),
              drop = FALSE
            ] <= 100
        )),
      
      row.names = NULL
    )
  })
)

print(
  control_picrust2_informes,
  row.names = FALSE
)

# Inspección independiente de los resultados de calidad

for (proyecto in proyectos_informes) {
  
  cat("\n========================================\n")
  cat(proyecto, "\n")
  cat("========================================\n")
  
  calidad <- resultados_proyectos_informes[[proyecto]]$picrust2_calidad
  
  # Inspección de los indicadores por invernadero
  
  print(
    calidad[
      order(calidad$cobertura_media_pct),
      c(
        "ID_invernadero",
        "n_muestras",
        "NSTI_medio",
        "NSTI_minimo",
        "NSTI_maximo",
        "cobertura_media_pct",
        "cobertura_minima_pct",
        "cobertura_ponderada_pct"
      )
    ],
    row.names = FALSE
  )
  
  # Resumen descriptivo preliminar
  
  variables <- c(
    "NSTI_medio",
    "cobertura_media_pct",
    "cobertura_ponderada_pct"
  )
  
  resumen <- do.call(
    rbind,
    lapply(variables, function(variable) {
      
      cbind(
        data.frame(Variable = variable),
        calcular_estadisticos_informes(
          calidad[[variable]]
        )
      )
    })
  )
  
  print(resumen, row.names = FALSE)
}

# Validación final

stopifnot(
  all(control_picrust2_informes$IDs_invernaderos_correctos),
  all(control_picrust2_informes$IDs_cobertura_correctos),
  all(control_picrust2_informes$IDs_NSTI_correctos),
  all(control_picrust2_informes$Duplicados_invernaderos == 0),
  all(control_picrust2_informes$Duplicados_cobertura == 0),
  all(control_picrust2_informes$Duplicados_NSTI == 0),
  all(control_picrust2_informes$Muestras_por_invernadero_correctas),
  all(control_picrust2_informes$Correspondencia_cobertura_NSTI),
  all(control_picrust2_informes$Valores_no_finitos == 0),
  all(control_picrust2_informes$Valores_negativos == 0),
  all(control_picrust2_informes$Cobertura_rango_correcto)
)

# 12.4.11.1.2. Generación automatizada de las tablas
# descriptivas de calidad y cobertura de PICRUSt2

# Definición de los indicadores de calidad

variables_calidad_picrust2_informes <- c(
  "NSTI_medio",
  "NSTI_minimo",
  "NSTI_maximo",
  "cobertura_media_pct",
  "cobertura_minima_pct",
  "cobertura_ponderada_pct"
)

# Función de caracterización de la calidad funcional

generar_tablas_calidad_picrust2 <- function(proyecto) {

  calidad <- resultados_proyectos_informes[[proyecto]]$picrust2_calidad

  muestreo <- tablas_muestreo_informes[[proyecto]]

  stopifnot(
    all(
      variables_calidad_picrust2_informes %in%
        names(calidad)
    ),
    !anyDuplicated(calidad$ID_invernadero),
    setequal(
      calidad$ID_invernadero,
      muestreo$ID_invernadero
    )
  )

  # Tabla de caracterización individual

  tabla_individual <- muestreo[, c(
    "Proyecto",
    "ID_invernadero",
    "Owner_id",
    "Greenhouse_id",
    "N_muestras"
  )]

  idx <- match(
    tabla_individual$ID_invernadero,
    calidad$ID_invernadero
  )

  tabla_individual <- cbind(
    tabla_individual,
    calidad[
      idx,
      variables_calidad_picrust2_informes,
      drop = FALSE
    ]
  )

  rownames(tabla_individual) <- NULL

  # Tabla de caracterización general del proyecto
  # Cada invernadero constituye una unidad descriptiva

  tabla_general <- do.call(
    rbind,
    lapply(
      variables_calidad_picrust2_informes,
      function(variable) {

        cbind(
          data.frame(
            Proyecto = proyecto,
            Variable = variable,
            N_invernaderos = nrow(tabla_individual)
          ),
          calcular_estadisticos_informes(
            tabla_individual[[variable]]
          )
        )
      }
    )
  )

  rownames(tabla_general) <- NULL

  return(
    list(
      individual = tabla_individual,
      general = tabla_general
    )
  )
}

# Aplicación independiente a cada proyecto

tablas_calidad_picrust2_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_tablas_calidad_picrust2
  ),
  proyectos_informes
)

# Validación de las tablas generadas

control_tablas_calidad_picrust2 <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {

    individual <- tablas_calidad_picrust2_informes[[proyecto]]$individual

    general <- tablas_calidad_picrust2_informes[[proyecto]]$general

    calidad <- resultados_proyectos_informes[[proyecto]]$picrust2_calidad

    ids <- ids_proyectos_informes[[proyecto]]

    idx <- match(
      individual$ID_invernadero,
      calidad$ID_invernadero
    )

    # Comprobación de la conservación de los valores

    valores_originales <- all(
      vapply(
        variables_calidad_picrust2_informes,
        function(variable) {

          identical(
            individual[[variable]],
            calidad[[variable]][idx]
          )
        },
        logical(1)
      )
    )

    # Resumen de las comprobaciones

    data.frame(
      Proyecto = proyecto,

      Invernaderos = nrow(individual),

      Muestras = sum(individual$N_muestras),

      Indicadores = length(
        variables_calidad_picrust2_informes
      ),

      Filas_individual = nrow(individual),

      Filas_general = nrow(general),

      IDs_correctos = setequal(
        individual$ID_invernadero,
        ids$invernaderos
      ),

      IDs_duplicados = sum(
        duplicated(individual$ID_invernadero)
      ),

      Muestras_correctas = 
        sum(individual$N_muestras) ==
          length(ids$muestras) &&
        isTRUE(all(
          individual$N_muestras ==
            calidad$n_muestras[idx]
        )),

      Indicadores_correctos = setequal(
        general$Variable,
        variables_calidad_picrust2_informes
      ),

      Valores_originales = valores_originales,

      Valores_ausentes = sum(
        is.na(individual)
      ),

      Valores_no_finitos = sum(
        !is.finite(
          as.matrix(
            individual[
              ,
              variables_calidad_picrust2_informes,
              drop = FALSE
            ]
          )
        )
      ),

      Orden_NSTI_correcto = isTRUE(all(
        individual$NSTI_minimo <=
          individual$NSTI_medio &
        individual$NSTI_medio <=
          individual$NSTI_maximo
      )),

      Orden_cobertura_correcto = isTRUE(all(
        individual$cobertura_minima_pct <=
          individual$cobertura_media_pct &
        individual$cobertura_minima_pct <=
          individual$cobertura_ponderada_pct
      )),

      Peso_equilibrado = all(
        general$N == length(ids$invernaderos)
      ),

      Invernaderos_muestra_unica = sum(
        individual$N_muestras == 1
      ),

      row.names = NULL
    )
  })
)

# Inspección de las comprobaciones

print(
  control_tablas_calidad_picrust2,
  row.names = FALSE
)

# Inspección de las tablas generales independientes

print(
  tablas_calidad_picrust2_informes$PROSUELO$general,
  row.names = FALSE
)

print(
  tablas_calidad_picrust2_informes$FIGURA$general,
  row.names = FALSE
)

# Validación final

stopifnot(
  all(control_tablas_calidad_picrust2$IDs_correctos),
  all(control_tablas_calidad_picrust2$IDs_duplicados == 0),
  all(control_tablas_calidad_picrust2$Muestras_correctas),
  all(control_tablas_calidad_picrust2$Indicadores_correctos),
  all(control_tablas_calidad_picrust2$Valores_originales),
  all(control_tablas_calidad_picrust2$Valores_ausentes == 0),
  all(control_tablas_calidad_picrust2$Valores_no_finitos == 0),
  all(control_tablas_calidad_picrust2$Orden_NSTI_correcto),
  all(control_tablas_calidad_picrust2$Orden_cobertura_correcto),
  all(control_tablas_calidad_picrust2$Peso_equilibrado),
  all(
    control_tablas_calidad_picrust2$Filas_general ==
      length(variables_calidad_picrust2_informes)
  )
)

# 12.4.11.1.2. Generación automatizada de las tablas
# descriptivas de calidad y cobertura de PICRUSt2

# Definición de los indicadores de calidad

variables_calidad_picrust2_informes <- c(
  "NSTI_medio",
  "NSTI_minimo",
  "NSTI_maximo",
  "cobertura_media_pct",
  "cobertura_minima_pct",
  "cobertura_ponderada_pct"
)

# Función de caracterización de la calidad funcional

generar_tablas_calidad_picrust2 <- function(proyecto) {
  
  calidad <- resultados_proyectos_informes[[proyecto]]$picrust2_calidad
  
  muestreo <- tablas_muestreo_informes[[proyecto]]
  
  stopifnot(
    all(
      variables_calidad_picrust2_informes %in%
        names(calidad)
    ),
    !anyDuplicated(calidad$ID_invernadero),
    setequal(
      calidad$ID_invernadero,
      muestreo$ID_invernadero
    )
  )
  
  # Tabla de caracterización individual
  
  tabla_individual <- muestreo[, c(
    "Proyecto",
    "ID_invernadero",
    "Owner_id",
    "Greenhouse_id",
    "N_muestras"
  )]
  
  idx <- match(
    tabla_individual$ID_invernadero,
    calidad$ID_invernadero
  )
  
  tabla_individual <- cbind(
    tabla_individual,
    calidad[
      idx,
      variables_calidad_picrust2_informes,
      drop = FALSE
    ]
  )
  
  rownames(tabla_individual) <- NULL
  
  # Tabla de caracterización general del proyecto
  # Cada invernadero constituye una unidad descriptiva
  
  tabla_general <- do.call(
    rbind,
    lapply(
      variables_calidad_picrust2_informes,
      function(variable) {
        
        cbind(
          data.frame(
            Proyecto = proyecto,
            Variable = variable,
            N_invernaderos = nrow(tabla_individual)
          ),
          calcular_estadisticos_informes(
            tabla_individual[[variable]]
          )
        )
      }
    )
  )
  
  rownames(tabla_general) <- NULL
  
  return(
    list(
      individual = tabla_individual,
      general = tabla_general
    )
  )
}

# Aplicación independiente a cada proyecto

tablas_calidad_picrust2_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_tablas_calidad_picrust2
  ),
  proyectos_informes
)

# Validación de las tablas generadas

control_tablas_calidad_picrust2 <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    individual <- tablas_calidad_picrust2_informes[[proyecto]]$individual
    
    general <- tablas_calidad_picrust2_informes[[proyecto]]$general
    
    calidad <- resultados_proyectos_informes[[proyecto]]$picrust2_calidad
    
    ids <- ids_proyectos_informes[[proyecto]]
    
    idx <- match(
      individual$ID_invernadero,
      calidad$ID_invernadero
    )
    
    # Comprobación de la conservación de los valores
    
    valores_originales <- all(
      vapply(
        variables_calidad_picrust2_informes,
        function(variable) {
          
          identical(
            individual[[variable]],
            calidad[[variable]][idx]
          )
        },
        logical(1)
      )
    )
    
    # Resumen de las comprobaciones
    
    data.frame(
      Proyecto = proyecto,
      
      Invernaderos = nrow(individual),
      
      Muestras = sum(individual$N_muestras),
      
      Indicadores = length(
        variables_calidad_picrust2_informes
      ),
      
      Filas_individual = nrow(individual),
      
      Filas_general = nrow(general),
      
      IDs_correctos = setequal(
        individual$ID_invernadero,
        ids$invernaderos
      ),
      
      IDs_duplicados = sum(
        duplicated(individual$ID_invernadero)
      ),
      
      Muestras_correctas = 
        sum(individual$N_muestras) ==
        length(ids$muestras) &&
        isTRUE(all(
          individual$N_muestras ==
            calidad$n_muestras[idx]
        )),
      
      Indicadores_correctos = setequal(
        general$Variable,
        variables_calidad_picrust2_informes
      ),
      
      Valores_originales = valores_originales,
      
      Valores_ausentes = sum(
        is.na(individual)
      ),
      
      Valores_no_finitos = sum(
        !is.finite(
          as.matrix(
            individual[
              ,
              variables_calidad_picrust2_informes,
              drop = FALSE
            ]
          )
        )
      ),
      
      Orden_NSTI_correcto = isTRUE(all(
        individual$NSTI_minimo <=
          individual$NSTI_medio &
          individual$NSTI_medio <=
          individual$NSTI_maximo
      )),
      
      Orden_cobertura_correcto = isTRUE(all(
        individual$cobertura_minima_pct <=
          individual$cobertura_media_pct &
          individual$cobertura_minima_pct <=
          individual$cobertura_ponderada_pct
      )),
      
      Peso_equilibrado = all(
        general$N == length(ids$invernaderos)
      ),
      
      Invernaderos_muestra_unica = sum(
        individual$N_muestras == 1
      ),
      
      row.names = NULL
    )
  })
)

# Inspección de las comprobaciones

print(
  control_tablas_calidad_picrust2,
  row.names = FALSE
)

# Inspección de las tablas generales independientes

print(
  tablas_calidad_picrust2_informes$PROSUELO$general,
  row.names = FALSE
)

print(
  tablas_calidad_picrust2_informes$FIGURA$general,
  row.names = FALSE
)

# Validación final

stopifnot(
  all(control_tablas_calidad_picrust2$IDs_correctos),
  all(control_tablas_calidad_picrust2$IDs_duplicados == 0),
  all(control_tablas_calidad_picrust2$Muestras_correctas),
  all(control_tablas_calidad_picrust2$Indicadores_correctos),
  all(control_tablas_calidad_picrust2$Valores_originales),
  all(control_tablas_calidad_picrust2$Valores_ausentes == 0),
  all(control_tablas_calidad_picrust2$Valores_no_finitos == 0),
  all(control_tablas_calidad_picrust2$Orden_NSTI_correcto),
  all(control_tablas_calidad_picrust2$Orden_cobertura_correcto),
  all(control_tablas_calidad_picrust2$Peso_equilibrado),
  all(
    control_tablas_calidad_picrust2$Filas_general ==
      length(variables_calidad_picrust2_informes)
  )
)

# ============================================================
# 12.4.11.2. Caracterización del panel biogeoquímico
# ============================================================

# 12.4.11.2.1. Validación y caracterización del panel

# Definición de los perfiles y ciclos funcionales

perfiles_panel_informes <- c(
  "pathways",
  "EC",
  "KO"
)

ciclos_panel_informes <- c(
  "C",
  "N",
  "P",
  "S"
)

columnas_panel_informes <- c(
  "perfil",
  "ciclo",
  "funcion",
  "descripcion",
  "ID_invernadero",
  "abundancia_pct"
)

# Recuperación del catálogo funcional del panel original

panel_referencia_informes <-
  resultados_tfm_informes$picrust2_ciclos

stopifnot(
  all(
    columnas_panel_informes %in%
      names(panel_referencia_informes)
  )
)

catalogo_panel_informes <- unique(
  panel_referencia_informes[, c(
    "perfil",
    "ciclo",
    "funcion",
    "descripcion"
  )]
)

# Identificación unívoca de las funciones del panel

claves_panel_referencia <- with(
  catalogo_panel_informes,
  paste(perfil, ciclo, funcion, sep = "__")
)

stopifnot(
  !anyDuplicated(claves_panel_referencia),
  setequal(
    catalogo_panel_informes$perfil,
    perfiles_panel_informes
  ),
  setequal(
    catalogo_panel_informes$ciclo,
    ciclos_panel_informes
  )
)

# Caracterización de la estructura del panel original

print(
  with(
    catalogo_panel_informes,
    table(perfil, ciclo)
  )
)

# Validación automatizada por proyecto

control_panel_biogeoquimico_informes <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    panel <- resultados_proyectos_informes[[proyecto]]$picrust2_ciclos
    
    ids <- ids_proyectos_informes[[proyecto]]$invernaderos
    
    stopifnot(
      all(columnas_panel_informes %in% names(panel)),
      is.numeric(panel$abundancia_pct)
    )
    
    # Identificación de las funciones
    
    claves_funciones <- with(
      panel,
      paste(perfil, ciclo, funcion, sep = "__")
    )
    
    # Identificación de cada registro funcional
    
    claves_registros <- paste(
      panel$ID_invernadero,
      claves_funciones,
      sep = "__"
    )
    
    # Comprobación del panel por invernadero
    
    funciones_invernaderos <- split(
      claves_funciones,
      panel$ID_invernadero
    )
    
    panel_homogeneo <- all(
      vapply(
        funciones_invernaderos,
        function(x) {
          
          !anyDuplicated(x) &&
            setequal(x, claves_panel_referencia)
        },
        logical(1)
      )
    )
    
    # Correspondencia de las descripciones funcionales
    
    idx_catalogo <- match(
      claves_funciones,
      claves_panel_referencia
    )
    
    descripciones_correctas <-
      !anyNA(idx_catalogo) &&
      isTRUE(all(
        panel$descripcion ==
          catalogo_panel_informes$descripcion[
            idx_catalogo
          ]
      ))
    
    # Conservación de los resultados originales
    
    panel_original <- panel_referencia_informes[
      panel_referencia_informes$ID_invernadero %in% ids,
      columnas_panel_informes,
      drop = FALSE
    ]
    
    claves_originales <- with(
      panel_original,
      paste(
        ID_invernadero,
        perfil,
        ciclo,
        funcion,
        sep = "__"
      )
    )
    
    idx_original <- match(
      claves_registros,
      claves_originales
    )
    
    valores_originales <-
      !anyNA(idx_original) &&
      !anyDuplicated(claves_originales) &&
      setequal(claves_registros, claves_originales) &&
      identical(
        panel$abundancia_pct,
        panel_original$abundancia_pct[idx_original]
      )
    
    # Resumen de las comprobaciones
    
    data.frame(
      Proyecto = proyecto,
      
      Invernaderos = length(
        unique(panel$ID_invernadero)
      ),
      
      Perfiles = length(unique(panel$perfil)),
      
      Ciclos = length(unique(panel$ciclo)),
      
      Funciones = length(unique(claves_funciones)),
      
      Registros = nrow(panel),
      
      Registros_esperados =
        length(ids) * nrow(catalogo_panel_informes),
      
      IDs_correctos = setequal(
        panel$ID_invernadero,
        ids
      ),
      
      Funciones_correctas = setequal(
        claves_funciones,
        claves_panel_referencia
      ),
      
      Registros_duplicados = sum(
        duplicated(claves_registros)
      ),
      
      Panel_homogeneo = panel_homogeneo,
      
      Descripciones_correctas =
        descripciones_correctas,
      
      Valores_originales = valores_originales,
      
      Valores_ausentes = sum(
        is.na(panel$abundancia_pct)
      ),
      
      Valores_no_finitos = sum(
        !is.finite(panel$abundancia_pct)
      ),
      
      Valores_negativos = sum(
        panel$abundancia_pct < 0,
        na.rm = TRUE
      ),
      
      Valores_superiores_100 = sum(
        panel$abundancia_pct > 100,
        na.rm = TRUE
      ),
      
      Ceros = sum(
        panel$abundancia_pct == 0,
        na.rm = TRUE
      ),
      
      row.names = NULL
    )
  })
)

# Inspección de los resultados

print(
  control_panel_biogeoquimico_informes,
  row.names = FALSE
)

# Validación final de la integridad del panel

stopifnot(
  all(
    control_panel_biogeoquimico_informes$IDs_correctos
  ),
  all(
    control_panel_biogeoquimico_informes$Funciones_correctas
  ),
  all(
    control_panel_biogeoquimico_informes$Registros ==
      control_panel_biogeoquimico_informes$Registros_esperados
  ),
  all(
    control_panel_biogeoquimico_informes$Registros_duplicados == 0
  ),
  all(
    control_panel_biogeoquimico_informes$Panel_homogeneo
  ),
  all(
    control_panel_biogeoquimico_informes$Descripciones_correctas
  ),
  all(
    control_panel_biogeoquimico_informes$Valores_originales
  ),
  all(
    control_panel_biogeoquimico_informes$Valores_ausentes == 0
  ),
  all(
    control_panel_biogeoquimico_informes$Valores_no_finitos == 0
  ),
  all(
    control_panel_biogeoquimico_informes$Valores_negativos == 0
  ),
  all(
    control_panel_biogeoquimico_informes$Valores_superiores_100 == 0
  )
)

# Caracterización preliminar por perfil y ciclo

resumen_panel_biogeoquimico_informes <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    panel <- resultados_proyectos_informes[[proyecto]]$picrust2_ciclos
    
    grupos <- split(
      panel,
      list(panel$perfil, panel$ciclo),
      drop = TRUE
    )
    
    do.call(
      rbind,
      lapply(grupos, function(x) {
        
        # Prevalencia de cada función en el proyecto
        
        prevalencias <- tapply(
          x$abundancia_pct > 0,
          x$funcion,
          function(y) 100 * mean(y)
        )
        
        data.frame(
          Proyecto = proyecto,
          
          Perfil = unique(x$perfil),
          
          Ciclo = unique(x$ciclo),
          
          Invernaderos = length(
            unique(x$ID_invernadero)
          ),
          
          Funciones = length(prevalencias),
          
          Funciones_detectadas = sum(
            prevalencias > 0
          ),
          
          Funciones_ubicuas = sum(
            prevalencias == 100
          ),
          
          Funciones_no_detectadas = sum(
            prevalencias == 0
          ),
          
          Prevalencia_minima_pct = min(
            prevalencias
          ),
          
          Prevalencia_mediana_pct = median(
            prevalencias
          ),
          
          Prevalencia_maxima_pct = max(
            prevalencias
          ),
          
          Registros = nrow(x),
          
          Ceros = sum(
            x$abundancia_pct == 0
          ),
          
          row.names = NULL
        )
      })
    )
  })
)

# Ordenación de los resultados

resumen_panel_biogeoquimico_informes <-
  resumen_panel_biogeoquimico_informes[
    order(
      match(
        resumen_panel_biogeoquimico_informes$Proyecto,
        proyectos_informes
      ),
      match(
        resumen_panel_biogeoquimico_informes$Perfil,
        perfiles_panel_informes
      ),
      match(
        resumen_panel_biogeoquimico_informes$Ciclo,
        ciclos_panel_informes
      )
    ),
  ]

rownames(resumen_panel_biogeoquimico_informes) <- NULL

# Inspección independiente por proyecto

for (proyecto in proyectos_informes) {
  
  cat("\n========================================\n")
  cat(proyecto, "\n")
  cat("========================================\n")
  
  print(
    resumen_panel_biogeoquimico_informes[
      resumen_panel_biogeoquimico_informes$Proyecto ==
        proyecto,
    ],
    row.names = FALSE
  )
}

# 12.4.11.2.2. Generación automatizada de las tablas
# descriptivas del panel biogeoquímico

generar_tablas_panel_biogeoquimico <- function(proyecto) {
  
  panel <- resultados_proyectos_informes[[proyecto]]$picrust2_ciclos
  
  muestreo <- tablas_muestreo_informes[[proyecto]]
  
  # Correspondencia con la estructura del muestreo
  
  idx <- match(
    panel$ID_invernadero,
    muestreo$ID_invernadero
  )
  
  stopifnot(
    !anyNA(idx),
    !anyDuplicated(muestreo$ID_invernadero)
  )
  
  # Tabla de caracterización individual
  
  tabla_individual <- cbind(
    muestreo[
      idx,
      c(
        "Proyecto",
        "ID_invernadero",
        "Owner_id",
        "Greenhouse_id",
        "N_muestras"
      ),
      drop = FALSE
    ],
    panel[, c(
      "perfil",
      "ciclo",
      "funcion",
      "descripcion",
      "abundancia_pct"
    )]
  )
  
  # Ordenación de la tabla individual
  
  tabla_individual <- tabla_individual[
    order(
      tabla_individual$ID_invernadero,
      match(
        tabla_individual$perfil,
        perfiles_panel_informes
      ),
      match(
        tabla_individual$ciclo,
        ciclos_panel_informes
      ),
      tabla_individual$funcion
    ),
  ]
  
  rownames(tabla_individual) <- NULL
  
  # Agrupación por entrada funcional
  
  claves_funciones <- with(
    tabla_individual,
    paste(perfil, ciclo, funcion, sep = "__")
  )
  
  grupos <- split(
    tabla_individual,
    claves_funciones
  )
  
  # Tabla de caracterización general del proyecto
  
  tabla_general <- do.call(
    rbind,
    lapply(grupos, function(x) {
      
      abundancias <- x$abundancia_pct
      
      n_invernaderos <- nrow(x)
      
      n_presencia <- sum(abundancias > 0)
      
      cbind(
        data.frame(
          Proyecto = proyecto,
          perfil = unique(x$perfil),
          ciclo = unique(x$ciclo),
          funcion = unique(x$funcion),
          descripcion = unique(x$descripcion),
          N_invernaderos = n_invernaderos
        ),
        
        calcular_estadisticos_informes(
          abundancias
        ),
        
        data.frame(
          Invernaderos_presencia = n_presencia,
          
          Prevalencia_pct =
            100 * n_presencia / n_invernaderos,
          
          Ubicua = n_presencia == n_invernaderos,
          
          No_detectada = n_presencia == 0
        )
      )
    })
  )
  
  # Ordenación de la tabla general
  
  tabla_general <- tabla_general[
    order(
      match(
        tabla_general$perfil,
        perfiles_panel_informes
      ),
      match(
        tabla_general$ciclo,
        ciclos_panel_informes
      ),
      -tabla_general$Media,
      tabla_general$funcion
    ),
  ]
  
  rownames(tabla_general) <- NULL
  
  return(
    list(
      individual = tabla_individual,
      general = tabla_general
    )
  )
}

# Aplicación independiente a cada proyecto

tablas_panel_biogeoquimico_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_tablas_panel_biogeoquimico
  ),
  proyectos_informes
)

# Validación de las tablas generadas

control_tablas_panel_biogeoquimico <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    individual <- tablas_panel_biogeoquimico_informes[[proyecto]]$individual
    
    general <- tablas_panel_biogeoquimico_informes[[proyecto]]$general
    
    panel <- resultados_proyectos_informes[[proyecto]]$picrust2_ciclos
    
    ids <- ids_proyectos_informes[[proyecto]]$invernaderos
    
    # Correspondencia de los registros originales
    
    claves_individual <- with(
      individual,
      paste(
        ID_invernadero,
        perfil,
        ciclo,
        funcion,
        sep = "__"
      )
    )
    
    claves_originales <- with(
      panel,
      paste(
        ID_invernadero,
        perfil,
        ciclo,
        funcion,
        sep = "__"
      )
    )
    
    idx_original <- match(
      claves_individual,
      claves_originales
    )
    
    # Correspondencia del catálogo funcional
    
    claves_general <- with(
      general,
      paste(perfil, ciclo, funcion, sep = "__")
    )
    
    # Resumen de las comprobaciones
    
    data.frame(
      Proyecto = proyecto,
      
      Invernaderos = length(
        unique(individual$ID_invernadero)
      ),
      
      Funciones = nrow(general),
      
      Filas_individual = nrow(individual),
      
      Filas_general = nrow(general),
      
      IDs_correctos = setequal(
        individual$ID_invernadero,
        ids
      ),
      
      Funciones_correctas = setequal(
        claves_general,
        claves_panel_referencia
      ),
      
      Registros_correctos =
        nrow(individual) ==
        length(ids) * nrow(catalogo_panel_informes),
      
      Registros_duplicados = sum(
        duplicated(claves_individual)
      ),
      
      Funciones_duplicadas = sum(
        duplicated(claves_general)
      ),
      
      Valores_originales =
        !anyNA(idx_original) &&
        identical(
          individual$abundancia_pct,
          panel$abundancia_pct[idx_original]
        ),
      
      Valores_ausentes = sum(
        is.na(individual$abundancia_pct)
      ),
      
      Valores_no_finitos = sum(
        !is.finite(individual$abundancia_pct)
      ),
      
      Peso_equilibrado = all(
        general$N == length(ids) &
          general$N_invernaderos == length(ids)
      ),
      
      Prevalencias_correctas = all(
        abs(
          general$Prevalencia_pct -
            100 * general$Invernaderos_presencia /
            general$N_invernaderos
        ) < 1e-8
      ),
      
      Presencias_correctas = all(
        general$Invernaderos_presencia +
          general$Ceros ==
          general$N_invernaderos
      ),
      
      Ceros_conservados =
        sum(general$Ceros) ==
        sum(panel$abundancia_pct == 0),
      
      Orden_estadisticos_correcto = all(
        general$Minimo <= general$Q1 &
          general$Q1 <= general$Mediana &
          general$Mediana <= general$Q3 &
          general$Q3 <= general$Maximo &
          general$Minimo <= general$Media + 1e-12 &
          general$Media <= general$Maximo + 1e-12
      ),
      
      Funciones_detectadas = sum(
        general$Invernaderos_presencia > 0
      ),
      
      Funciones_ubicuas = sum(
        general$Ubicua
      ),
      
      Funciones_no_detectadas = sum(
        general$No_detectada
      ),
      
      Ceros = sum(general$Ceros),
      
      row.names = NULL
    )
  })
)

# Inspección de las comprobaciones

print(
  control_tablas_panel_biogeoquimico,
  row.names = FALSE
)

# Validación final

stopifnot(
  all(control_tablas_panel_biogeoquimico$IDs_correctos),
  all(control_tablas_panel_biogeoquimico$Funciones_correctas),
  all(control_tablas_panel_biogeoquimico$Registros_correctos),
  all(control_tablas_panel_biogeoquimico$Registros_duplicados == 0),
  all(control_tablas_panel_biogeoquimico$Funciones_duplicadas == 0),
  all(control_tablas_panel_biogeoquimico$Valores_originales),
  all(control_tablas_panel_biogeoquimico$Valores_ausentes == 0),
  all(control_tablas_panel_biogeoquimico$Valores_no_finitos == 0),
  all(control_tablas_panel_biogeoquimico$Peso_equilibrado),
  all(control_tablas_panel_biogeoquimico$Prevalencias_correctas),
  all(control_tablas_panel_biogeoquimico$Presencias_correctas),
  all(control_tablas_panel_biogeoquimico$Ceros_conservados),
  all(control_tablas_panel_biogeoquimico$Orden_estadisticos_correcto)
)

# Identificación de las funciones no detectadas

funciones_no_detectadas_informes <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    general <- tablas_panel_biogeoquimico_informes[[proyecto]]$general
    
    general[
      general$No_detectada,
      c(
        "Proyecto",
        "perfil",
        "ciclo",
        "funcion",
        "descripcion",
        "Media",
        "Prevalencia_pct"
      ),
      drop = FALSE
    ]
  })
)

rownames(funciones_no_detectadas_informes) <- NULL

print(
  funciones_no_detectadas_informes,
  row.names = FALSE
)

# Inspección de las funciones con presencia parcial

funciones_presencia_parcial_informes <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    general <- tablas_panel_biogeoquimico_informes[[proyecto]]$general
    
    seleccion <- general[
      !general$Ubicua & !general$No_detectada,
      c(
        "Proyecto",
        "perfil",
        "ciclo",
        "funcion",
        "descripcion",
        "Media",
        "Mediana",
        "Maximo",
        "Invernaderos_presencia",
        "Prevalencia_pct"
      )
    ]
    
    seleccion[
      order(seleccion$Prevalencia_pct),
    ]
  })
)

rownames(funciones_presencia_parcial_informes) <- NULL

print(
  funciones_presencia_parcial_informes,
  row.names = FALSE
)

# 12.4.11.2.3. Contextualización individual por invernadero

# Función de contextualización del panel biogeoquímico

generar_contextualizacion_panel <- function(proyecto) {
  
  individual <- tablas_panel_biogeoquimico_informes[[proyecto]]$individual
  
  general <- tablas_panel_biogeoquimico_informes[[proyecto]]$general
  
  # Correspondencia entre las entradas funcionales
  
  claves_individual <- with(
    individual,
    paste(perfil, ciclo, funcion, sep = "__")
  )
  
  claves_general <- with(
    general,
    paste(perfil, ciclo, funcion, sep = "__")
  )
  
  idx <- match(
    claves_individual,
    claves_general
  )
  
  stopifnot(
    !anyNA(idx),
    !anyDuplicated(claves_general)
  )
  
  # Recuperación de los estadísticos de referencia
  
  contextualizacion <- individual
  
  contextualizacion$Media_proyecto <-
    general$Media[idx]
  
  contextualizacion$Mediana_proyecto <-
    general$Mediana[idx]
  
  contextualizacion$Q1_proyecto <-
    general$Q1[idx]
  
  contextualizacion$Q3_proyecto <-
    general$Q3[idx]
  
  contextualizacion$Minimo_proyecto <-
    general$Minimo[idx]
  
  contextualizacion$Maximo_proyecto <-
    general$Maximo[idx]
  
  contextualizacion$Prevalencia_proyecto_pct <-
    general$Prevalencia_pct[idx]
  
  # Diferencia respecto a la mediana del proyecto
  # Expresada en puntos porcentuales
  
  contextualizacion$Diferencia_mediana <-
    contextualizacion$abundancia_pct -
    contextualizacion$Mediana_proyecto
  
  # Presencia funcional predicha
  
  contextualizacion$Presencia_predicha <-
    contextualizacion$abundancia_pct > 0
  
  # Posición relativa respecto al proyecto
  
  contextualizacion$Posicion_relativa <- with(
    contextualizacion,
    ifelse(
      Prevalencia_proyecto_pct == 0,
      "No detectada en el proyecto",
      ifelse(
        Minimo_proyecto == Maximo_proyecto,
        "Sin variabilidad entre invernaderos",
        ifelse(
          abundancia_pct < Q1_proyecto,
          "Por debajo de Q1",
          ifelse(
            abundancia_pct > Q3_proyecto,
            "Por encima de Q3",
            "Dentro del intervalo intercuartilico"
          )
        )
      )
    )
  )
  
  rownames(contextualizacion) <- NULL
  
  return(contextualizacion)
}

# Incorporación de la contextualización al objeto existente

for (proyecto in proyectos_informes) {
  
  tablas_panel_biogeoquimico_informes[[proyecto]]$contextualizacion <-
    generar_contextualizacion_panel(proyecto)
}

# Definición de las categorías de contextualización

categorias_panel_informes <- c(
  "No detectada en el proyecto",
  "Sin variabilidad entre invernaderos",
  "Por debajo de Q1",
  "Dentro del intervalo intercuartilico",
  "Por encima de Q3"
)

# Validación de la contextualización funcional

control_contextualizacion_panel <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    individual <- tablas_panel_biogeoquimico_informes[[proyecto]]$individual
    
    general <- tablas_panel_biogeoquimico_informes[[proyecto]]$general
    
    contexto <- tablas_panel_biogeoquimico_informes[[proyecto]]$contextualizacion
    
    ids <- ids_proyectos_informes[[proyecto]]$invernaderos
    
    # Correspondencia con la tabla general
    
    idx <- match(
      with(
        contexto,
        paste(perfil, ciclo, funcion, sep = "__")
      ),
      with(
        general,
        paste(perfil, ciclo, funcion, sep = "__")
      )
    )
    
    # Comprobación de los estadísticos recuperados
    
    variables_referencia <- c(
      Media_proyecto = "Media",
      Mediana_proyecto = "Mediana",
      Q1_proyecto = "Q1",
      Q3_proyecto = "Q3",
      Minimo_proyecto = "Minimo",
      Maximo_proyecto = "Maximo",
      Prevalencia_proyecto_pct = "Prevalencia_pct"
    )
    
    referencias_correctas <-
      !anyNA(idx) &&
      all(
        vapply(
          names(variables_referencia),
          function(variable) {
            
            identical(
              contexto[[variable]],
              general[[
                variables_referencia[[variable]]
              ]][idx]
            )
          },
          logical(1)
        )
      )
    
    # Comprobación de la clasificación relativa
    
    posiciones_correctas <- with(
      contexto,
      
      (
        Posicion_relativa ==
          "No detectada en el proyecto" &
          Prevalencia_proyecto_pct == 0 &
          abundancia_pct == 0
      ) |
        
        (
          Posicion_relativa ==
            "Sin variabilidad entre invernaderos" &
            Prevalencia_proyecto_pct > 0 &
            Minimo_proyecto == Maximo_proyecto
        ) |
        
        (
          Posicion_relativa == "Por debajo de Q1" &
            Prevalencia_proyecto_pct > 0 &
            Minimo_proyecto < Maximo_proyecto &
            abundancia_pct < Q1_proyecto
        ) |
        
        (
          Posicion_relativa ==
            "Dentro del intervalo intercuartilico" &
            Prevalencia_proyecto_pct > 0 &
            Minimo_proyecto < Maximo_proyecto &
            abundancia_pct >= Q1_proyecto &
            abundancia_pct <= Q3_proyecto
        ) |
        
        (
          Posicion_relativa == "Por encima de Q3" &
            Prevalencia_proyecto_pct > 0 &
            Minimo_proyecto < Maximo_proyecto &
            abundancia_pct > Q3_proyecto
        )
    )
    
    # Resumen de las comprobaciones
    
    data.frame(
      Proyecto = proyecto,
      
      Invernaderos = length(
        unique(contexto$ID_invernadero)
      ),
      
      Registros = nrow(contexto),
      
      Registros_esperados = nrow(individual),
      
      IDs_correctos = setequal(
        contexto$ID_invernadero,
        ids
      ),
      
      Datos_individuales_conservados = identical(
        contexto[, names(individual), drop = FALSE],
        individual
      ),
      
      Referencias_correctas = referencias_correctas,
      
      Diferencias_correctas = identical(
        contexto$Diferencia_mediana,
        contexto$abundancia_pct -
          contexto$Mediana_proyecto
      ),
      
      Presencias_correctas = identical(
        contexto$Presencia_predicha,
        contexto$abundancia_pct > 0
      ),
      
      Categorias_correctas = all(
        contexto$Posicion_relativa %in%
          categorias_panel_informes
      ),
      
      Posiciones_correctas = isTRUE(
        all(posiciones_correctas)
      ),
      
      Valores_ausentes = sum(is.na(contexto)),
      
      Registros_no_detectados_proyecto = sum(
        contexto$Posicion_relativa ==
          "No detectada en el proyecto"
      ),
      
      Registros_sin_variabilidad = sum(
        contexto$Posicion_relativa ==
          "Sin variabilidad entre invernaderos"
      ),
      
      Ceros = sum(
        !contexto$Presencia_predicha
      ),
      
      row.names = NULL
    )
  })
)

# Inspección de las comprobaciones

print(
  control_contextualizacion_panel,
  row.names = FALSE
)

# Validación final

stopifnot(
  all(
    control_contextualizacion_panel$Registros ==
      control_contextualizacion_panel$Registros_esperados
  ),
  all(control_contextualizacion_panel$IDs_correctos),
  all(
    control_contextualizacion_panel$
      Datos_individuales_conservados
  ),
  all(control_contextualizacion_panel$Referencias_correctas),
  all(control_contextualizacion_panel$Diferencias_correctas),
  all(control_contextualizacion_panel$Presencias_correctas),
  all(control_contextualizacion_panel$Categorias_correctas),
  all(control_contextualizacion_panel$Posiciones_correctas),
  all(control_contextualizacion_panel$Valores_ausentes == 0)
)

# Resumen de las categorías de contextualización
# por proyecto

for (proyecto in proyectos_informes) {
  
  contexto <- tablas_panel_biogeoquimico_informes[[proyecto]]$contextualizacion
  
  cat("\n========================================\n")
  cat(proyecto, "\n")
  cat("========================================\n")
  
  print(
    table(
      factor(
        contexto$Posicion_relativa,
        levels = categorias_panel_informes
      )
    )
  )
  
  # Distribución de las categorías por perfil funcional
  
  print(
    table(
      Perfil = factor(
        contexto$perfil,
        levels = perfiles_panel_informes
      ),
      Posicion = factor(
        contexto$Posicion_relativa,
        levels = categorias_panel_informes
      )
    )
  )
}

# ============================================================
# 12.4.11.3. Caracterización de los perfiles funcionales MetaCyc
# ============================================================

# 12.4.11.3.1. Validación y caracterización general
# de los perfiles MetaCyc

# Recuperación de la matriz funcional de referencia

metacyc_referencia_informes <-
  resultados_tfm_informes$metacyc_perfiles

# Validación automatizada por proyecto

control_metacyc_informes <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    tabla <- resultados_proyectos_informes[[proyecto]]$metacyc_perfiles
    
    ids <- ids_proyectos_informes[[proyecto]]$invernaderos
    
    rutas <- setdiff(
      names(tabla),
      "ID_invernadero"
    )
    
    # Comprobación de las variables numéricas
    
    stopifnot(
      all(
        vapply(
          tabla[, rutas, drop = FALSE],
          is.numeric,
          logical(1)
        )
      )
    )
    
    matriz <- as.matrix(
      tabla[, rutas, drop = FALSE]
    )
    
    # Correspondencia con la matriz original
    
    idx_original <- match(
      tabla$ID_invernadero,
      metacyc_referencia_informes$ID_invernadero
    )
    
    valores_originales <-
      !anyNA(idx_original) &&
      all(rutas %in% names(metacyc_referencia_informes)) &&
      identical(
        matriz,
        as.matrix(
          metacyc_referencia_informes[
            idx_original,
            rutas,
            drop = FALSE
          ]
        )
      )
    
    # Correspondencia con las anotaciones MetaCyc
    
    idx_anotaciones <- match(
      rutas,
      anotaciones_metacyc_informes$Ruta_MetaCyc
    )
    
    descripciones <-
      anotaciones_metacyc_informes$Descripcion[
        idx_anotaciones
      ]
    
    # Comprobación de las sumas por invernadero
    
    sumas <- rowSums(matriz)
    
    # Caracterización de las presencias funcionales
    
    presencias <- colSums(matriz > 0)
    
    # Resumen de las comprobaciones
    
    data.frame(
      Proyecto = proyecto,
      
      Invernaderos = nrow(matriz),
      
      Rutas = ncol(matriz),
      
      Registros = length(matriz),
      
      IDs_correctos = setequal(
        tabla$ID_invernadero,
        ids
      ),
      
      IDs_duplicados = sum(
        duplicated(tabla$ID_invernadero)
      ),
      
      Rutas_correctas = setequal(
        rutas,
        rutas_metacyc_informes
      ),
      
      Rutas_duplicadas = sum(
        duplicated(names(tabla))
      ),
      
      Rutas_sin_anotacion = sum(
        is.na(idx_anotaciones)
      ),
      
      Descripciones_ausentes = sum(
        is.na(descripciones) |
          trimws(descripciones) == ""
      ),
      
      Valores_originales = valores_originales,
      
      Valores_ausentes = sum(is.na(matriz)),
      
      Valores_no_finitos = sum(
        !is.finite(matriz)
      ),
      
      Valores_negativos = sum(
        matriz < 0,
        na.rm = TRUE
      ),
      
      Valores_superiores_1 = sum(
        matriz > 1,
        na.rm = TRUE
      ),
      
      Suma_minima = min(sumas),
      
      Suma_maxima = max(sumas),
      
      Sumas_unitarias = all(
        abs(sumas - 1) < 1e-8
      ),
      
      Rutas_detectadas = sum(
        presencias > 0
      ),
      
      Rutas_ubicuas = sum(
        presencias == nrow(matriz)
      ),
      
      Rutas_presencia_parcial = sum(
        presencias > 0 &
          presencias < nrow(matriz)
      ),
      
      Rutas_no_detectadas = sum(
        presencias == 0
      ),
      
      Ceros = sum(matriz == 0),
      
      row.names = NULL
    )
  })
)

# Inspección de las comprobaciones

print(
  control_metacyc_informes,
  row.names = FALSE
)

# Validación final

stopifnot(
  all(control_metacyc_informes$IDs_correctos),
  all(control_metacyc_informes$IDs_duplicados == 0),
  all(control_metacyc_informes$Rutas_correctas),
  all(control_metacyc_informes$Rutas_duplicadas == 0),
  all(control_metacyc_informes$Rutas_sin_anotacion == 0),
  all(control_metacyc_informes$Descripciones_ausentes == 0),
  all(control_metacyc_informes$Valores_originales),
  all(control_metacyc_informes$Valores_ausentes == 0),
  all(control_metacyc_informes$Valores_no_finitos == 0),
  all(control_metacyc_informes$Valores_negativos == 0),
  all(control_metacyc_informes$Valores_superiores_1 == 0),
  all(control_metacyc_informes$Sumas_unitarias),
  all(
    control_metacyc_informes$Rutas_detectadas +
      control_metacyc_informes$Rutas_no_detectadas ==
      control_metacyc_informes$Rutas
  ),
  all(
    control_metacyc_informes$Rutas_ubicuas +
      control_metacyc_informes$Rutas_presencia_parcial ==
      control_metacyc_informes$Rutas_detectadas
  )
)

# 12.4.11.3.2. Generación automatizada de las tablas
# descriptivas de MetaCyc

# Función de generación de las tablas descriptivas

generar_tablas_metacyc <- function(proyecto) {
  
  tabla <- resultados_proyectos_informes[[proyecto]]$metacyc_perfiles
  
  muestreo <- tablas_muestreo_informes[[proyecto]]
  
  rutas <- setdiff(
    names(tabla),
    "ID_invernadero"
  )
  
  matriz <- as.matrix(
    tabla[, rutas, drop = FALSE]
  )
  
  # Correspondencia con la estructura del muestreo
  
  idx_muestreo <- match(
    tabla$ID_invernadero,
    muestreo$ID_invernadero
  )
  
  # Correspondencia con las anotaciones MetaCyc
  
  idx_anotaciones <- match(
    rutas,
    anotaciones_metacyc_informes$Ruta_MetaCyc
  )
  
  stopifnot(
    !anyNA(idx_muestreo),
    !anyNA(idx_anotaciones),
    !anyDuplicated(tabla$ID_invernadero),
    !anyDuplicated(muestreo$ID_invernadero),
    !anyDuplicated(
      anotaciones_metacyc_informes$Ruta_MetaCyc
    )
  )
  
  # Transformación de la matriz a formato largo
  # Conversión de proporciones a porcentajes
  
  idx_invernaderos <- rep(
    seq_len(nrow(matriz)),
    times = ncol(matriz)
  )
  
  idx_rutas <- rep(
    seq_len(ncol(matriz)),
    each = nrow(matriz)
  )
  
  # Tabla de caracterización individual
  
  tabla_individual <- cbind(
    muestreo[
      idx_muestreo[idx_invernaderos],
      c(
        "Proyecto",
        "ID_invernadero",
        "Owner_id",
        "Greenhouse_id",
        "N_muestras"
      ),
      drop = FALSE
    ],
    
    data.frame(
      Ruta_MetaCyc = rutas[idx_rutas],
      
      Descripcion =
        anotaciones_metacyc_informes$Descripcion[
          idx_anotaciones[idx_rutas]
        ],
      
      abundancia_pct = 100 * as.vector(matriz)
    )
  )
  
  # Ordenación de la tabla individual
  
  tabla_individual <- tabla_individual[
    order(
      tabla_individual$ID_invernadero,
      -tabla_individual$abundancia_pct,
      tabla_individual$Ruta_MetaCyc
    ),
  ]
  
  rownames(tabla_individual) <- NULL
  
  # Agrupación por ruta metabólica
  
  grupos <- split(
    tabla_individual,
    tabla_individual$Ruta_MetaCyc
  )
  
  # Tabla de caracterización general
  
  tabla_general <- do.call(
    rbind,
    lapply(grupos, function(x) {
      
      abundancias <- x$abundancia_pct
      
      n_invernaderos <- nrow(x)
      
      n_presencia <- sum(abundancias > 0)
      
      cbind(
        data.frame(
          Proyecto = proyecto,
          
          Ruta_MetaCyc = unique(
            x$Ruta_MetaCyc
          ),
          
          Descripcion = unique(
            x$Descripcion
          ),
          
          N_invernaderos = n_invernaderos
        ),
        
        calcular_estadisticos_informes(
          abundancias
        ),
        
        data.frame(
          Invernaderos_presencia = n_presencia,
          
          Prevalencia_pct =
            100 * n_presencia / n_invernaderos,
          
          Ubicua = n_presencia == n_invernaderos,
          
          No_detectada = n_presencia == 0
        )
      )
    })
  )
  
  # Ordenación por abundancia relativa media
  
  tabla_general <- tabla_general[
    order(
      -tabla_general$Media,
      tabla_general$Ruta_MetaCyc
    ),
  ]
  
  rownames(tabla_general) <- NULL
  
  return(
    list(
      individual = tabla_individual,
      general = tabla_general
    )
  )
}

# Aplicación independiente a cada proyecto

tablas_metacyc_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_tablas_metacyc
  ),
  proyectos_informes
)

# Comprobación de las dimensiones

lapply(tablas_metacyc_informes, function(x) {
  lapply(x, dim)
})


# Validación de las tablas descriptivas de MetaCyc

control_tablas_metacyc <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    individual <- tablas_metacyc_informes[[proyecto]]$individual
    
    general <- tablas_metacyc_informes[[proyecto]]$general
    
    tabla <- resultados_proyectos_informes[[proyecto]]$metacyc_perfiles
    
    ids <- ids_proyectos_informes[[proyecto]]$invernaderos
    
    rutas <- setdiff(
      names(tabla),
      "ID_invernadero"
    )
    
    matriz <- as.matrix(
      tabla[, rutas, drop = FALSE]
    )
    
    # Identificación de los registros individuales
    
    claves_individual <- with(
      individual,
      paste(
        ID_invernadero,
        Ruta_MetaCyc,
        sep = "__"
      )
    )
    
    # Correspondencia con la matriz original
    
    idx_filas <- match(
      individual$ID_invernadero,
      tabla$ID_invernadero
    )
    
    idx_columnas <- match(
      individual$Ruta_MetaCyc,
      rutas
    )
    
    valores_originales <-
      !anyNA(idx_filas) &&
      !anyNA(idx_columnas) &&
      identical(
        individual$abundancia_pct,
        100 * matriz[
          cbind(idx_filas, idx_columnas)
        ]
      )
    
    # Correspondencia con las anotaciones
    
    idx_anotaciones <- match(
      individual$Ruta_MetaCyc,
      anotaciones_metacyc_informes$Ruta_MetaCyc
    )
    
    descripciones_correctas <-
      !anyNA(idx_anotaciones) &&
      identical(
        individual$Descripcion,
        anotaciones_metacyc_informes$Descripcion[
          idx_anotaciones
        ]
      )
    
    # Conservación del catálogo por invernadero
    
    rutas_por_invernadero <- split(
      individual$Ruta_MetaCyc,
      individual$ID_invernadero
    )
    
    catalogo_completo <- all(
      vapply(
        rutas_por_invernadero,
        function(x) {
          !anyDuplicated(x) &&
            setequal(x, rutas)
        },
        logical(1)
      )
    )
    
    # Correspondencia de los estadísticos generales
    # con la matriz funcional original
    
    idx_general <- match(
      general$Ruta_MetaCyc,
      rutas
    )
    
    stopifnot(!anyNA(idx_general))
    
    medias_originales <- 100 * colMeans(matriz)
    
    presencias_originales <- colSums(matriz > 0)
    
    ceros_originales <- colSums(matriz == 0)
    
    medias_correctas <- all(
      abs(
        general$Media -
          medias_originales[idx_general]
      ) < 1e-10
    )
    
    presencias_correctas <- all(
      general$Invernaderos_presencia ==
        presencias_originales[idx_general]
    )
    
    ceros_correctos <- all(
      general$Ceros ==
        ceros_originales[idx_general]
    )
    
    # Sumas porcentuales por invernadero
    
    sumas_individuales <- tapply(
      individual$abundancia_pct,
      individual$ID_invernadero,
      sum
    )
    
    # Suma del perfil medio del proyecto
    
    suma_medias <- sum(general$Media)
    
    # Resumen de las comprobaciones
    
    data.frame(
      Proyecto = proyecto,
      
      Invernaderos = length(
        unique(individual$ID_invernadero)
      ),
      
      Rutas = nrow(general),
      
      Filas_individual = nrow(individual),
      
      Filas_general = nrow(general),
      
      IDs_correctos = setequal(
        individual$ID_invernadero,
        ids
      ),
      
      Rutas_correctas = setequal(
        general$Ruta_MetaCyc,
        rutas
      ),
      
      Registros_correctos =
        nrow(individual) ==
        length(ids) * length(rutas),
      
      Registros_duplicados = sum(
        duplicated(claves_individual)
      ),
      
      Rutas_duplicadas = sum(
        duplicated(general$Ruta_MetaCyc)
      ),
      
      Catalogo_completo = catalogo_completo,
      
      Valores_originales = valores_originales,
      
      Descripciones_correctas =
        descripciones_correctas,
      
      Valores_ausentes = sum(
        is.na(individual$abundancia_pct)
      ),
      
      Valores_no_finitos = sum(
        !is.finite(individual$abundancia_pct)
      ),
      
      Peso_equilibrado = all(
        general$N == length(ids) &
          general$N_invernaderos == length(ids)
      ),
      
      Medias_correctas = medias_correctas,
      
      Presencias_correctas = presencias_correctas,
      
      Prevalencias_correctas = all(
        abs(
          general$Prevalencia_pct -
            100 * presencias_originales[idx_general] /
            length(ids)
        ) < 1e-8
      ),
      
      Ceros_correctos = ceros_correctos,
      
      Ceros_conservados =
        sum(general$Ceros) == sum(matriz == 0),
      
      Categorias_correctas = all(
        general$Ubicua ==
          (presencias_originales[idx_general] == length(ids)) &
          general$No_detectada ==
          (presencias_originales[idx_general] == 0)
      ),
      
      Orden_estadisticos_correcto = all(
        general$Minimo <= general$Q1 &
          general$Q1 <= general$Mediana &
          general$Mediana <= general$Q3 &
          general$Q3 <= general$Maximo &
          general$Minimo <= general$Media + 1e-12 &
          general$Media <= general$Maximo + 1e-12
      ),
      
      Suma_minima_pct = min(sumas_individuales),
      
      Suma_maxima_pct = max(sumas_individuales),
      
      Sumas_individuales_correctas = all(
        abs(sumas_individuales - 100) < 1e-6
      ),
      
      Suma_medias_pct = suma_medias,
      
      Suma_medias_correcta =
        abs(suma_medias - 100) < 1e-6,
      
      Rutas_detectadas = sum(
        general$Invernaderos_presencia > 0
      ),
      
      Rutas_ubicuas = sum(
        general$Ubicua
      ),
      
      Rutas_presencia_parcial = sum(
        !general$Ubicua &
          !general$No_detectada
      ),
      
      Rutas_no_detectadas = sum(
        general$No_detectada
      ),
      
      Ceros = sum(general$Ceros),
      
      row.names = NULL
    )
  })
)

# Inspección de las comprobaciones

print(
  control_tablas_metacyc,
  row.names = FALSE
)

# Validación final

stopifnot(
  all(control_tablas_metacyc$IDs_correctos),
  all(control_tablas_metacyc$Rutas_correctas),
  all(control_tablas_metacyc$Registros_correctos),
  all(control_tablas_metacyc$Registros_duplicados == 0),
  all(control_tablas_metacyc$Rutas_duplicadas == 0),
  all(control_tablas_metacyc$Catalogo_completo),
  all(control_tablas_metacyc$Valores_originales),
  all(control_tablas_metacyc$Descripciones_correctas),
  all(control_tablas_metacyc$Valores_ausentes == 0),
  all(control_tablas_metacyc$Valores_no_finitos == 0),
  all(control_tablas_metacyc$Peso_equilibrado),
  all(control_tablas_metacyc$Medias_correctas),
  all(control_tablas_metacyc$Presencias_correctas),
  all(control_tablas_metacyc$Prevalencias_correctas),
  all(control_tablas_metacyc$Ceros_correctos),
  all(control_tablas_metacyc$Ceros_conservados),
  all(control_tablas_metacyc$Categorias_correctas),
  all(control_tablas_metacyc$Orden_estadisticos_correcto),
  all(control_tablas_metacyc$Sumas_individuales_correctas),
  all(control_tablas_metacyc$Suma_medias_correcta)
)

# 12.4.11.3.3. Selección de las rutas metabólicas
# predominantes de MetaCyc

n_rutas_metacyc_informes <- 10

generar_perfiles_predominantes_metacyc <- function(proyecto) {
  
  individual <- tablas_metacyc_informes[[proyecto]]$individual
  general <- tablas_metacyc_informes[[proyecto]]$general
  
  # Selección de las rutas predominantes del proyecto
  
  rutas_predominantes <- head(
    general$Ruta_MetaCyc,
    n_rutas_metacyc_informes
  )
  
  # Tabla descriptiva de las rutas seleccionadas
  
  tabla_rutas <- general[
    match(rutas_predominantes, general$Ruta_MetaCyc),
  ]
  
  # Agrupación de las rutas restantes
  
  individual$Ruta_representacion <- ifelse(
    individual$Ruta_MetaCyc %in% rutas_predominantes,
    individual$Ruta_MetaCyc,
    "Otras rutas"
  )
  
  # Perfil funcional individual
  
  perfil_individual <- aggregate(
    abundancia_pct ~ Proyecto + ID_invernadero +
      Owner_id + Greenhouse_id + N_muestras +
      Ruta_representacion,
    data = individual,
    FUN = sum
  )
  
  # Perfil funcional medio del proyecto
  # Cada invernadero tiene el mismo peso
  
  perfil_general <- aggregate(
    abundancia_pct ~ Proyecto + Ruta_representacion,
    data = perfil_individual,
    FUN = mean
  )
  
  # Orden común para las representaciones gráficas
  
  niveles_rutas <- c(
    rutas_predominantes,
    "Otras rutas"
  )
  
  perfil_individual$Ruta_representacion <- factor(
    perfil_individual$Ruta_representacion,
    levels = niveles_rutas
  )
  
  perfil_general$Ruta_representacion <- factor(
    perfil_general$Ruta_representacion,
    levels = niveles_rutas
  )
  
  perfil_individual <- perfil_individual[
    order(
      perfil_individual$ID_invernadero,
      perfil_individual$Ruta_representacion
    ),
  ]
  
  perfil_general <- perfil_general[
    order(perfil_general$Ruta_representacion),
  ]
  
  rownames(tabla_rutas) <- NULL
  rownames(perfil_individual) <- NULL
  rownames(perfil_general) <- NULL
  
  # Validación de los perfiles composicionales
  
  sumas_individuales <- tapply(
    perfil_individual$abundancia_pct,
    perfil_individual$ID_invernadero,
    sum
  )
  
  stopifnot(
    nrow(tabla_rutas) == n_rutas_metacyc_informes,
    
    nrow(perfil_general) ==
      n_rutas_metacyc_informes + 1,
    
    nrow(perfil_individual) ==
      length(unique(individual$ID_invernadero)) *
      (n_rutas_metacyc_informes + 1),
    
    all(abs(sumas_individuales - 100) < 1e-6),
    
    abs(sum(perfil_general$abundancia_pct) - 100) < 1e-6
  )
  
  return(
    list(
      rutas_predominantes = tabla_rutas,
      individual = perfil_individual,
      general = perfil_general
    )
  )
}

# Aplicación independiente a cada proyecto

perfiles_predominantes_metacyc_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_perfiles_predominantes_metacyc
  ),
  proyectos_informes
)

# Inspección de los perfiles generales

lapply(
  perfiles_predominantes_metacyc_informes,
  function(x) x$general
)

# 12.4.11.3.4. Contextualización individualizada
# de las rutas predominantes de MetaCyc

generar_contextualizacion_metacyc <- function(proyecto) {
  
  individual <- tablas_metacyc_informes[[proyecto]]$individual
  
  referencia <- perfiles_predominantes_metacyc_informes[[proyecto]]$rutas_predominantes
  
  # Selección de las rutas predominantes del proyecto
  
  tabla <- individual[
    individual$Ruta_MetaCyc %in% referencia$Ruta_MetaCyc,
  ]
  
  # Correspondencia con los estadísticos del proyecto
  
  idx <- match(
    tabla$Ruta_MetaCyc,
    referencia$Ruta_MetaCyc
  )
  
  stopifnot(!anyNA(idx))
  
  # Incorporación de los valores de referencia
  
  tabla$Media_proyecto <- referencia$Media[idx]
  
  tabla$Mediana_proyecto <- referencia$Mediana[idx]
  
  tabla$Q1_proyecto <- referencia$Q1[idx]
  
  tabla$Q3_proyecto <- referencia$Q3[idx]
  
  tabla$Prevalencia_proyecto_pct <-
    referencia$Prevalencia_pct[idx]
  
  # Diferencia respecto a la mediana del proyecto
  # Expresada en puntos porcentuales
  
  tabla$Diferencia_mediana <-
    tabla$abundancia_pct - tabla$Mediana_proyecto
  
  # Contextualización descriptiva
  
  tabla$Posicion_relativa <- ifelse(
    referencia$Minimo[idx] == referencia$Maximo[idx],
    "Sin variabilidad entre invernaderos",
    ifelse(
      tabla$abundancia_pct < tabla$Q1_proyecto,
      "Por debajo de Q1",
      ifelse(
        tabla$abundancia_pct > tabla$Q3_proyecto,
        "Por encima de Q3",
        "Dentro del intervalo intercuartilico"
      )
    )
  )
  
  # Ordenación común de las rutas por invernadero
  
  tabla <- tabla[
    order(
      tabla$ID_invernadero,
      match(
        tabla$Ruta_MetaCyc,
        referencia$Ruta_MetaCyc
      )
    ),
  ]
  
  rownames(tabla) <- NULL
  
  # Validación
  
  stopifnot(
    !anyNA(tabla),
    
    setequal(
      tabla$ID_invernadero,
      individual$ID_invernadero
    ),
    
    all(
      table(tabla$ID_invernadero) ==
        nrow(referencia)
    ),
    
    !anyDuplicated(
      tabla[, c("ID_invernadero", "Ruta_MetaCyc")]
    )
  )
  
  return(tabla)
}

# Incorporación de la contextualización
# al objeto existente

for (proyecto in proyectos_informes) {
  
  perfiles_predominantes_metacyc_informes[[proyecto]]$contextualizacion <-
    generar_contextualizacion_metacyc(proyecto)
}

# Comprobación de las dimensiones

lapply(
  perfiles_predominantes_metacyc_informes,
  function(x) dim(x$contextualizacion)
)

# 12.4.12. Caracterización funcional mediante FUNGuild

# 12.4.12.1. Caracterización de la cobertura funcional

variables_cobertura_funguild_informes <- c(
  "cobertura_principal_media_pct",
  "cobertura_principal_minima_pct",
  "cobertura_ampliada_media_pct",
  "cobertura_principal_ponderada_pct"
)

generar_tablas_cobertura_funguild <- function(proyecto) {
  
  cobertura <- resultados_proyectos_informes[[proyecto]]$funguild_cobertura
  
  muestreo <- tablas_muestreo_informes[[proyecto]]
  
  # Correspondencia con la estructura del muestreo
  
  idx <- match(
    muestreo$ID_invernadero,
    cobertura$ID_invernadero
  )
  
  stopifnot(
    !anyNA(idx),
    !anyDuplicated(cobertura$ID_invernadero),
    setequal(
      muestreo$ID_invernadero,
      cobertura$ID_invernadero
    ),
    all(
      muestreo$N_muestras ==
        cobertura$n_muestras[idx]
    )
  )
  
  # Tabla de caracterización individual
  
  tabla_individual <- cbind(
    muestreo[, c(
      "Proyecto",
      "ID_invernadero",
      "Owner_id",
      "Greenhouse_id",
      "N_muestras"
    )],
    
    cobertura[
      idx,
      variables_cobertura_funguild_informes,
      drop = FALSE
    ]
  )
  
  rownames(tabla_individual) <- NULL
  
  # Tabla de caracterización general
  # Cada invernadero tiene el mismo peso
  
  tabla_general <- do.call(
    rbind,
    lapply(
      variables_cobertura_funguild_informes,
      function(variable) {
        
        cbind(
          data.frame(
            Proyecto = proyecto,
            Variable = variable,
            N_invernaderos = nrow(tabla_individual)
          ),
          
          calcular_estadisticos_informes(
            tabla_individual[[variable]]
          )
        )
      }
    )
  )
  
  rownames(tabla_general) <- NULL
  
  # Validación de los indicadores de cobertura
  
  valores <- as.matrix(
    tabla_individual[
      , variables_cobertura_funguild_informes,
      drop = FALSE
    ]
  )
  
  stopifnot(
    all(is.finite(valores)),
    all(valores >= 0 & valores <= 100),
    
    all(
      tabla_general$N == nrow(tabla_individual)
    ),
    
    all(
      tabla_individual$cobertura_principal_minima_pct <=
        tabla_individual$cobertura_principal_media_pct + 1e-8
    ),
    
    all(
      tabla_individual$cobertura_principal_media_pct <=
        tabla_individual$cobertura_ampliada_media_pct + 1e-8
    )
  )
  
  return(
    list(
      individual = tabla_individual,
      general = tabla_general
    )
  )
}

# Aplicación independiente a cada proyecto

tablas_cobertura_funguild_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_tablas_cobertura_funguild
  ),
  proyectos_informes
)

# Inspección de las tablas generales

lapply(
  tablas_cobertura_funguild_informes,
  function(x) x$general
)

# 12.4.12.2. Caracterización de los gremios
# funcionales fúngicos

generar_tablas_gremios_funguild <- function(proyecto) {
  
  tabla <- resultados_proyectos_informes[[proyecto]]$
    funguild_gremios_invernaderos
  
  muestreo <- tablas_muestreo_informes[[proyecto]]
  
  gremios <- setdiff(
    names(tabla),
    "ID_invernadero"
  )
  
  matriz <- as.matrix(
    tabla[, gremios, drop = FALSE]
  )
  
  # Correspondencia con la estructura del muestreo
  
  idx <- match(
    tabla$ID_invernadero,
    muestreo$ID_invernadero
  )
  
  stopifnot(
    !anyNA(idx),
    !anyDuplicated(tabla$ID_invernadero),
    setequal(
      tabla$ID_invernadero,
      muestreo$ID_invernadero
    ),
    all(is.finite(matriz)),
    all(matriz >= 0),
    all(abs(rowSums(matriz) - 1) < 1e-8)
  )
  
  # Transformación a formato largo
  
  idx_invernaderos <- rep(
    seq_len(nrow(matriz)),
    times = ncol(matriz)
  )
  
  idx_gremios <- rep(
    seq_len(ncol(matriz)),
    each = nrow(matriz)
  )
  
  # Tabla de caracterización individual
  
  tabla_individual <- cbind(
    muestreo[
      idx[idx_invernaderos],
      c(
        "Proyecto",
        "ID_invernadero",
        "Owner_id",
        "Greenhouse_id",
        "N_muestras"
      ),
      drop = FALSE
    ],
    
    data.frame(
      Gremio = gremios[idx_gremios],
      abundancia_pct = 100 * as.vector(matriz)
    )
  )
  
  tabla_individual <- tabla_individual[
    order(
      tabla_individual$ID_invernadero,
      -tabla_individual$abundancia_pct,
      tabla_individual$Gremio
    ),
  ]
  
  rownames(tabla_individual) <- NULL
  
  # Tabla de caracterización general
  # Cada invernadero tiene el mismo peso
  
  tabla_general <- do.call(
    rbind,
    lapply(
      split(tabla_individual, tabla_individual$Gremio),
      function(x) {
        
        abundancias <- x$abundancia_pct
        
        n_invernaderos <- nrow(x)
        
        n_presencia <- sum(abundancias > 0)
        
        cbind(
          data.frame(
            Proyecto = proyecto,
            Gremio = unique(x$Gremio),
            N_invernaderos = n_invernaderos
          ),
          
          calcular_estadisticos_informes(
            abundancias
          ),
          
          data.frame(
            Invernaderos_presencia = n_presencia,
            
            Prevalencia_pct =
              100 * n_presencia / n_invernaderos,
            
            Ubicuo = n_presencia == n_invernaderos,
            
            No_detectado = n_presencia == 0
          )
        )
      }
    )
  )
  
  tabla_general <- tabla_general[
    order(
      -tabla_general$Media,
      tabla_general$Gremio
    ),
  ]
  
  rownames(tabla_general) <- NULL
  
  # Validación de las tablas generadas
  
  idx_filas <- match(
    tabla_individual$ID_invernadero,
    tabla$ID_invernadero
  )
  
  idx_columnas <- match(
    tabla_individual$Gremio,
    gremios
  )
  
  stopifnot(
    nrow(tabla_individual) ==
      nrow(matriz) * ncol(matriz),
    
    nrow(tabla_general) == length(gremios),
    
    !anyDuplicated(
      tabla_individual[, c("ID_invernadero", "Gremio")]
    ),
    
    identical(
      tabla_individual$abundancia_pct,
      100 * matriz[cbind(idx_filas, idx_columnas)]
    ),
    
    all(tabla_general$N == nrow(matriz)),
    
    sum(tabla_general$Ceros) == sum(matriz == 0),
    
    abs(sum(tabla_general$Media) - 100) < 1e-6
  )
  
  return(
    list(
      individual = tabla_individual,
      general = tabla_general
    )
  )
}

# Aplicación independiente a cada proyecto

tablas_gremios_funguild_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_tablas_gremios_funguild
  ),
  proyectos_informes
)

# Inspección de los gremios predominantes

lapply(
  tablas_gremios_funguild_informes,
  function(x) {
    head(
      x$general[, c(
        "Gremio",
        "N_invernaderos",
        "Media",
        "Mediana",
        "Q1",
        "Q3",
        "Prevalencia_pct"
      )],
      10
    )
  }
)

# 12.4.12.3. Preparación de los perfiles
# de gremios funcionales predominantes

n_gremios_funguild_informes <- 10

generar_perfiles_predominantes_funguild <- function(proyecto) {
  
  individual <- tablas_gremios_funguild_informes[[proyecto]]$individual
  
  general <- tablas_gremios_funguild_informes[[proyecto]]$general
  
  # Selección de los gremios predominantes
  
  gremios_predominantes <- head(
    general$Gremio,
    n_gremios_funguild_informes
  )
  
  tabla_gremios <- general[
    match(gremios_predominantes, general$Gremio),
  ]
  
  # Agrupación de los gremios restantes
  
  individual$Gremio_representacion <- ifelse(
    individual$Gremio %in% gremios_predominantes,
    individual$Gremio,
    "Otros gremios"
  )
  
  # Perfil funcional individual
  
  perfil_individual <- aggregate(
    abundancia_pct ~ Proyecto + ID_invernadero +
      Owner_id + Greenhouse_id + N_muestras +
      Gremio_representacion,
    data = individual,
    FUN = sum
  )
  
  # Perfil funcional medio del proyecto
  # Cada invernadero tiene el mismo peso
  
  perfil_general <- aggregate(
    abundancia_pct ~ Proyecto + Gremio_representacion,
    data = perfil_individual,
    FUN = mean
  )
  
  # Orden común para las representaciones gráficas
  
  niveles_gremios <- c(
    gremios_predominantes,
    "Otros gremios"
  )
  
  perfil_individual$Gremio_representacion <- factor(
    perfil_individual$Gremio_representacion,
    levels = niveles_gremios
  )
  
  perfil_general$Gremio_representacion <- factor(
    perfil_general$Gremio_representacion,
    levels = niveles_gremios
  )
  
  perfil_individual <- perfil_individual[
    order(
      perfil_individual$ID_invernadero,
      perfil_individual$Gremio_representacion
    ),
  ]
  
  perfil_general <- perfil_general[
    order(perfil_general$Gremio_representacion),
  ]
  
  rownames(tabla_gremios) <- NULL
  rownames(perfil_individual) <- NULL
  rownames(perfil_general) <- NULL
  
  # Validación de los perfiles composicionales
  
  sumas_individuales <- tapply(
    perfil_individual$abundancia_pct,
    perfil_individual$ID_invernadero,
    sum
  )
  
  stopifnot(
    nrow(tabla_gremios) ==
      n_gremios_funguild_informes,
    
    nrow(perfil_general) ==
      n_gremios_funguild_informes + 1,
    
    nrow(perfil_individual) ==
      length(unique(individual$ID_invernadero)) *
      (n_gremios_funguild_informes + 1),
    
    all(abs(sumas_individuales - 100) < 1e-6),
    
    abs(sum(perfil_general$abundancia_pct) - 100) < 1e-6
  )
  
  return(
    list(
      gremios_predominantes = tabla_gremios,
      individual = perfil_individual,
      general = perfil_general
    )
  )
}

# Aplicación independiente a cada proyecto

perfiles_predominantes_funguild_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_perfiles_predominantes_funguild
  ),
  proyectos_informes
)

# Inspección de los perfiles generales

lapply(
  perfiles_predominantes_funguild_informes,
  function(x) x$general
)

# 12.4.12.4. Contextualización individualizada
# de los gremios funcionales predominantes

generar_contextualizacion_funguild <- function(proyecto) {
  
  individual <- tablas_gremios_funguild_informes[[proyecto]]$individual
  
  referencia <- perfiles_predominantes_funguild_informes[[proyecto]]$
    gremios_predominantes
  
  # Selección de los gremios predominantes del proyecto
  
  tabla <- individual[
    individual$Gremio %in% referencia$Gremio,
  ]
  
  # Correspondencia con los estadísticos del proyecto
  
  idx <- match(
    tabla$Gremio,
    referencia$Gremio
  )
  
  stopifnot(!anyNA(idx))
  
  # Incorporación de los valores de referencia
  
  tabla$Media_proyecto <- referencia$Media[idx]
  
  tabla$Mediana_proyecto <- referencia$Mediana[idx]
  
  tabla$Q1_proyecto <- referencia$Q1[idx]
  
  tabla$Q3_proyecto <- referencia$Q3[idx]
  
  tabla$Prevalencia_proyecto_pct <-
    referencia$Prevalencia_pct[idx]
  
  # Diferencia respecto a la mediana
  # Expresada en puntos porcentuales
  
  tabla$Diferencia_mediana <-
    tabla$abundancia_pct - tabla$Mediana_proyecto
  
  # Presencia del gremio en el perfil individual
  
  tabla$Presencia_predicha <- tabla$abundancia_pct > 0
  
  # Contextualización descriptiva
  
  tabla$Posicion_relativa <- ifelse(
    referencia$Minimo[idx] == referencia$Maximo[idx],
    "Sin variabilidad entre invernaderos",
    ifelse(
      tabla$abundancia_pct < tabla$Q1_proyecto,
      "Por debajo de Q1",
      ifelse(
        tabla$abundancia_pct > tabla$Q3_proyecto,
        "Por encima de Q3",
        "Dentro del intervalo intercuartilico"
      )
    )
  )
  
  # Ordenación común de los gremios por invernadero
  
  tabla <- tabla[
    order(
      tabla$ID_invernadero,
      match(
        tabla$Gremio,
        referencia$Gremio
      )
    ),
  ]
  
  rownames(tabla) <- NULL
  
  # Validación
  
  stopifnot(
    !anyNA(tabla),
    
    setequal(
      tabla$ID_invernadero,
      individual$ID_invernadero
    ),
    
    all(
      table(tabla$ID_invernadero) ==
        nrow(referencia)
    ),
    
    !anyDuplicated(
      tabla[, c("ID_invernadero", "Gremio")]
    )
  )
  
  return(tabla)
}

# Incorporación de la contextualización
# al objeto existente

for (proyecto in proyectos_informes) {
  
  perfiles_predominantes_funguild_informes[[proyecto]]$
    contextualizacion <-
    generar_contextualizacion_funguild(proyecto)
}

# Comprobación de las dimensiones

lapply(
  perfiles_predominantes_funguild_informes,
  function(x) dim(x$contextualizacion)
)

# 12.4.13. Integración multivariante

# 12.4.13.1. Recuperación de los perfiles
# multivariantes por invernadero

generar_tablas_integracion <- function(proyecto) {
  
  resultados <- resultados_proyectos_informes[[proyecto]]
  
  muestreo <- tablas_muestreo_informes[[proyecto]]
  
  grupos <- resultados$integracion_grupos
  
  pcoa <- resultados$integracion_pcoa
  
  # Correspondencia con la estructura del muestreo
  
  idx_grupos <- match(
    muestreo$ID_invernadero,
    grupos$ID_invernadero
  )
  
  idx_pcoa <- match(
    muestreo$ID_invernadero,
    pcoa$ID_invernadero
  )
  
  stopifnot(
    !anyNA(idx_grupos),
    !anyNA(idx_pcoa),
    !anyDuplicated(grupos$ID_invernadero),
    !anyDuplicated(pcoa$ID_invernadero)
  )
  
  # Tabla de caracterización individual
  
  tabla_individual <- cbind(
    muestreo[, c(
      "Proyecto",
      "ID_invernadero",
      "Owner_id",
      "Greenhouse_id",
      "N_muestras"
    )],
    
    grupos[
      idx_grupos,
      c("Grupo", "Silueta"),
      drop = FALSE
    ],
    
    pcoa[
      idx_pcoa,
      c("PCoA1", "PCoA2"),
      drop = FALSE
    ]
  )
  
  rownames(tabla_individual) <- NULL
  
  # Distribución de los grupos originales
  # dentro de cada proyecto
  
  tabla_general <- as.data.frame(
    table(tabla_individual$Grupo),
    stringsAsFactors = FALSE
  )
  
  names(tabla_general) <- c(
    "Grupo",
    "N_invernaderos"
  )
  
  tabla_general$Proyecto <- proyecto
  
  tabla_general$Porcentaje <-
    100 * tabla_general$N_invernaderos /
    nrow(tabla_individual)
  
  tabla_general <- tabla_general[, c(
    "Proyecto",
    "Grupo",
    "N_invernaderos",
    "Porcentaje"
  )]
  
  # Validación
  
  stopifnot(
    !anyNA(tabla_individual),
    
    all(is.finite(tabla_individual$PCoA1)),
    all(is.finite(tabla_individual$PCoA2)),
    
    all(
      tabla_individual$Silueta >= -1 &
        tabla_individual$Silueta <= 1
    ),
    
    sum(tabla_general$N_invernaderos) ==
      nrow(muestreo),
    
    abs(sum(tabla_general$Porcentaje) - 100) < 1e-8
  )
  
  return(
    list(
      individual = tabla_individual,
      general = tabla_general
    )
  )
}

# Aplicación independiente a cada proyecto

tablas_integracion_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_tablas_integracion
  ),
  proyectos_informes
)

# Distribución de los grupos por proyecto

lapply(
  tablas_integracion_informes,
  function(x) x$general
)

# 12.4.13.2. Contextualización multivariante
# individualizada

generar_contextualizacion_integracion <- function(proyecto) {
  
  tabla <- tablas_integracion_informes[[proyecto]]$individual
  
  datos_distancias <- resultados_proyectos_informes[[proyecto]]$
    integracion_distancias
  
  ids <- tabla$ID_invernadero
  
  # Recuperación de los identificadores y conversión
  # de las distancias a formato matricial
  
  columnas_distancias <- setdiff(
    names(datos_distancias),
    "ID_invernadero"
  )
  
  distancias <- as.matrix(
    datos_distancias[, columnas_distancias, drop = FALSE]
  )
  
  rownames(distancias) <- datos_distancias$ID_invernadero
  
  # Correspondencia con los invernaderos del proyecto
  
  stopifnot(
    setequal(rownames(distancias), ids),
    setequal(colnames(distancias), ids),
    !anyDuplicated(rownames(distancias)),
    !anyDuplicated(colnames(distancias))
  )
  
  # Ordenación según la tabla individual
  
  distancias <- distancias[ids, ids, drop = FALSE]
  
  # Validación de la matriz de distancias
  
  stopifnot(
    length(ids) > 1,
    is.numeric(distancias),
    all(is.finite(distancias)),
    all(distancias >= 0),
    all(abs(diag(distancias)) < 1e-8),
    isSymmetric(distancias, tol = 1e-8)
  )
  
  # Exclusión de las distancias respecto a sí mismo
  
  diag(distancias) <- NA_real_
  
  # Distancia media respecto al resto del proyecto
  
  tabla$Distancia_media_proyecto <- rowMeans(
    distancias,
    na.rm = TRUE
  )
  
  # Invernadero más próximo dentro del proyecto
  
  idx_proximo <- apply(
    distancias,
    1,
    which.min
  )
  
  tabla$Invernadero_mas_proximo <- ids[idx_proximo]
  
  tabla$Distancia_invernadero_proximo <- distancias[
    cbind(seq_along(ids), idx_proximo)
  ]
  
  # Validación de la contextualización individual
  
  stopifnot(
    !anyNA(tabla),
    
    nrow(tabla) == length(ids),
    
    all(
      tabla$ID_invernadero !=
        tabla$Invernadero_mas_proximo
    ),
    
    all(
      tabla$Distancia_invernadero_proximo <=
        tabla$Distancia_media_proyecto + 1e-8
    )
  )
  
  return(tabla)
}

# Incorporación de la contextualización
# al objeto existente

for (proyecto in proyectos_informes) {
  
  tablas_integracion_informes[[proyecto]]$
    contextualizacion <-
    generar_contextualizacion_integracion(proyecto)
}

# Inspección de los resultados

lapply(
  tablas_integracion_informes,
  function(x) {
    x$contextualizacion[, c(
      "ID_invernadero",
      "Grupo",
      "Silueta",
      "Distancia_media_proyecto",
      "Invernadero_mas_proximo",
      "Distancia_invernadero_proximo"
    )]
  }
)

# 12.5. Preparación de las tablas y figuras
# de los informes técnicos

# 12.5.1. Organización de las carpetas de salida

carpetas_informes <- setNames(
  lapply(proyectos_informes, function(proyecto) {
    
    carpeta_base <- file.path("results", proyecto)
    
    carpetas <- c(
      general = carpeta_base,
      tablas = file.path(carpeta_base, "tablas"),
      figuras = file.path(carpeta_base, "figures"),
      fichas = file.path(carpeta_base, "fichas")
    )
    
    for (carpeta in carpetas) {
      
      dir.create(
        carpeta,
        recursive = TRUE,
        showWarnings = FALSE
      )
    }
    
    stopifnot(all(dir.exists(carpetas)))
    
    return(carpetas)
  }),
  proyectos_informes
)

print(carpetas_informes)

# 12.5.2. Exportación de las tablas descriptivas

# 12.5.2.1. Función de exportación automatizada

exportar_tablas_informes <- function(objeto, prefijo) {
  
  stopifnot(
    all(proyectos_informes %in% names(objeto))
  )
  
  for (proyecto in proyectos_informes) {
    
    carpeta <- carpetas_informes[[proyecto]][["tablas"]]
    
    tablas <- objeto[[proyecto]]
    
    # Adaptación de objetos con una única tabla
    
    if (is.data.frame(tablas)) {
      
      tablas <- list(general = tablas)
    }
    
    # Exportación de las tablas disponibles
    
    for (nombre in names(tablas)) {
      
      tabla <- tablas[[nombre]]
      
      if (!is.data.frame(tabla)) next
      
      archivo <- file.path(
        carpeta,
        paste0(prefijo, "_", nombre, ".csv")
      )
      
      write.csv(
        tabla,
        file = archivo,
        row.names = FALSE,
        fileEncoding = "UTF-8"
      )
      
      stopifnot(file.exists(archivo))
    }
  }
  
  invisible(NULL)
}

# Exportación de las tablas de caracterización del muestreo

exportar_tablas_informes(
  tablas_muestreo_informes,
  "muestreo"
)

# Comprobación de los archivos generados

lapply(
  carpetas_informes,
  function(x) {
    list.files(x[["tablas"]])
  }
)

# 12.5.2.2. Exportación de las tablas descriptivas

# Relación de objetos y prefijos de exportación

objetos_exportacion_informes <- list(
  manejo = tablas_manejo_informes,
  edafica = tablas_edaficas_informes,
  textura = tablas_textura_informes,
  diversidad_alfa = tablas_alfa_informes,
  diversidad_beta = tablas_beta_informes,
  arqueas = tablas_arqueas_informes,
  picrust2_calidad = tablas_calidad_picrust2_informes,
  picrust2_panel = tablas_panel_biogeoquimico_informes,
  metacyc = tablas_metacyc_informes,
  metacyc_predominantes = perfiles_predominantes_metacyc_informes,
  funguild_cobertura = tablas_cobertura_funguild_informes,
  funguild_gremios = tablas_gremios_funguild_informes,
  funguild_predominantes = perfiles_predominantes_funguild_informes,
  integracion = tablas_integracion_informes
)

# Exportación automatizada

for (nombre in names(objetos_exportacion_informes)) {
  
  exportar_tablas_informes(
    objetos_exportacion_informes[[nombre]],
    nombre
  )
}

# Exportación de las tablas taxonómicas
# por marcador y nivel taxonómico

for (fuente in fuentes_taxonomicas_informes) {
  
  tablas_fuente <- setNames(
    lapply(proyectos_informes, function(proyecto) {
      
      tablas_taxonomicas_informes[[proyecto]][[fuente]]
    }),
    proyectos_informes
  )
  
  exportar_tablas_informes(
    tablas_fuente,
    paste0("taxonomia_", fuente)
  )
}

# Comprobación de los archivos exportados

lapply(
  carpetas_informes,
  function(x) {
    list.files(
      x[["tablas"]],
      pattern = "\\.csv$"
    )
  }
)

# 12.5.3. Generación de las figuras de los informes técnicos

# 12.5.3.1. Función común para la exportación de figuras

exportar_figura_informes <- function(
    figura,
    proyecto,
    nombre,
    ancho = 10,
    alto = 6,
    carpeta = "figuras"
) {
  
  stopifnot(
    proyecto %in% proyectos_informes,
    carpeta %in% names(carpetas_informes[[proyecto]])
  )
  
  archivo <- file.path(
    carpetas_informes[[proyecto]][[carpeta]],
    paste0(nombre, ".png")
  )
  
  ggplot2::ggsave(
    filename = archivo,
    plot = figura,
    width = ancho,
    height = alto,
    units = "in",
    dpi = 300,
    bg = "white"
  )
  
  stopifnot(
    file.exists(archivo),
    file.info(archivo)$size > 0
  )
  
  invisible(archivo)
}

# Comprobación de la disponibilidad de la función

stopifnot(
  requireNamespace("ggplot2", quietly = TRUE),
  is.function(exportar_figura_informes)
)

# 12.5.3.2. Figuras de caracterización del muestreo

generar_figura_muestreo <- function(proyecto) {
  
  tabla <- tablas_muestreo_informes[[proyecto]]
  
  figura <- ggplot2::ggplot(
    tabla,
    ggplot2::aes(
      x = reorder(ID_invernadero, N_muestras),
      y = N_muestras,
      fill = Owner_id
    )
  ) +
    ggplot2::geom_col(width = 0.7) +
    
    ggplot2::geom_text(
      ggplot2::aes(label = N_muestras),
      hjust = -0.3,
      size = 3.5
    ) +
    
    ggplot2::coord_flip() +
    
    ggplot2::scale_y_continuous(
      breaks = seq(0, max(tabla$N_muestras), by = 1),
      expand = ggplot2::expansion(mult = c(0, 0.15))
    ) +
    
    ggplot2::labs(
      title = paste("Caracterización del muestreo:", proyecto),
      subtitle = paste(
        sum(tabla$N_muestras), "muestras |",
        nrow(tabla), "invernaderos |",
        length(unique(tabla$Owner_id)), "propietarios"
      ),
      x = "Invernadero",
      y = "Número de muestras",
      fill = "Propietario"
    ) +
    
    ggplot2::theme_bw(base_size = 11) +
    
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(face = "bold"),
      legend.position = "bottom"
    )
  
  return(figura)
}

# Generación independiente de las figuras

figuras_muestreo_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_figura_muestreo
  ),
  proyectos_informes
)

# Exportación automatizada

for (proyecto in proyectos_informes) {
  
  exportar_figura_informes(
    figura = figuras_muestreo_informes[[proyecto]],
    proyecto = proyecto,
    nombre = "caracterizacion_muestreo",
    ancho = 9,
    alto = 6
  )
}

# Visualización de las figuras

print(figuras_muestreo_informes$PROSUELO)

print(figuras_muestreo_informes$FIGURA)

# 12.5.3.3. Figuras de caracterización del manejo agrícola

generar_figura_manejo <- function(proyecto) {
  
  tabla <- tablas_manejo_informes[[proyecto]]$general
  
  # Selección de variables con variabilidad
  
  frecuencias <- table(tabla$Variable)
  
  variables_representacion <- names(
    frecuencias[frecuencias > 1]
  )
  
  tabla <- tabla[
    tabla$Variable %in% variables_representacion,
  ]
  
  stopifnot(nrow(tabla) > 0)
  
  # Denominaciones de las variables en español
  
  etiquetas_variables <- c(
    Crop = "Cultivo",
    Crop_residues = "Restos de cultivo",
    How_organic_fertilizers = "Aplicación de abonos orgánicos",
    Manure_or_compost = "Estiércol o compost",
    Sand_mulching = "Enarenado",
    Solarization_time = "Solarización",
    Where_Organic_fertilizers = "Localización del abonado orgánico"
  )
  
  # Etiquetas de frecuencia y porcentaje
  
  tabla$Etiqueta <- paste0(
    tabla$Invernaderos,
    " (",
    round(tabla$Porcentaje, 1),
    " %)"
  )
  
  # Representación gráfica
  
  figura <- ggplot2::ggplot(
    tabla,
    ggplot2::aes(
      x = Porcentaje,
      y = Categoria
    )
  ) +
    
    ggplot2::geom_col(
      fill = "#4682B4",
      width = 0.65
    ) +
    
    ggplot2::geom_text(
      ggplot2::aes(label = Etiqueta),
      hjust = -0.1,
      size = 3
    ) +
    
    ggplot2::facet_wrap(
      ~ Variable,
      scales = "free_y",
      ncol = 2,
      labeller = ggplot2::as_labeller(
        etiquetas_variables,
        default = ggplot2::label_value
      )
    ) +
    
    ggplot2::scale_x_continuous(
      breaks = seq(0, 100, by = 25),
      limits = c(0, 120),
      expand = ggplot2::expansion(mult = c(0, 0))
    ) +
    
    ggplot2::labs(
      title = paste(
        "Caracterización del manejo agrícola:", proyecto
      ),
      subtitle = paste(
        nrow(tablas_muestreo_informes[[proyecto]]),
        "invernaderos"
      ),
      x = "Porcentaje de invernaderos (%)",
      y = NULL
    ) +
    
    ggplot2::theme_bw(base_size = 11) +
    
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      
      plot.title = ggplot2::element_text(
        face = "bold"
      ),
      
      strip.text = ggplot2::element_text(
        face = "bold",
        size = 10
      ),
      
      strip.background = ggplot2::element_rect(
        fill = "grey95"
      ),
      
      axis.text.y = ggplot2::element_text(
        size = 9
      ),
      
      panel.spacing = grid::unit(1.2, "lines")
    )
  
  return(figura)
}

# Generación independiente de las figuras

figuras_manejo_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_figura_manejo
  ),
  proyectos_informes
)

# Exportación automatizada

for (proyecto in proyectos_informes) {
  
  exportar_figura_informes(
    figura = figuras_manejo_informes[[proyecto]],
    proyecto = proyecto,
    nombre = "caracterizacion_manejo",
    ancho = 12,
    alto = 9
  )
}

# Visualización de las figuras

print(figuras_manejo_informes$PROSUELO)

print(figuras_manejo_informes$FIGURA)

# 12.5.3.4. Figuras de caracterización edáfica

generar_figura_edafica <- function(proyecto) {
  
  tabla <- tablas_edaficas_informes[[proyecto]]$individual
  
  # Orden de las variables edáficas
  
  tabla$Variable <- factor(
    tabla$Variable,
    levels = variables_edaficas_informes
  )
  
  # Representación de las medias por invernadero
  
  figura <- ggplot2::ggplot(
    tabla,
    ggplot2::aes(
      x = "",
      y = Media
    )
  ) +
    
    ggplot2::geom_boxplot(
      fill = "#DCE8F2",
      colour = "#4682B4",
      width = 0.45,
      outlier.shape = NA
    ) +
    
    ggplot2::geom_jitter(
      width = 0.12,
      height = 0,
      size = 2,
      alpha = 0.8,
      colour = "#34495E",
      seed = 123
    ) +
    
    ggplot2::facet_wrap(
      ~ Variable,
      scales = "free_y",
      ncol = 4
    ) +
    
    ggplot2::labs(
      title = paste(
        "Caracterización edáfica:", proyecto
      ),
      subtitle = paste(
        nrow(tablas_muestreo_informes[[proyecto]]),
        "invernaderos | Cada punto representa un invernadero"
      ),
      x = NULL,
      y = "Valor medio por invernadero"
    ) +
    
    ggplot2::theme_bw(base_size = 11) +
    
    ggplot2::theme(
      axis.text.x = ggplot2::element_blank(),
      axis.ticks.x = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      
      plot.title = ggplot2::element_text(
        face = "bold"
      ),
      
      strip.text = ggplot2::element_text(
        face = "bold"
      ),
      
      strip.background = ggplot2::element_rect(
        fill = "grey95"
      ),
      
      panel.spacing = grid::unit(1.2, "lines")
    )
  
  return(figura)
}

# Generación independiente de las figuras

figuras_edaficas_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_figura_edafica
  ),
  proyectos_informes
)

# Exportación automatizada

for (proyecto in proyectos_informes) {
  
  exportar_figura_informes(
    figura = figuras_edaficas_informes[[proyecto]],
    proyecto = proyecto,
    nombre = "caracterizacion_edafica",
    ancho = 12,
    alto = 11
  )
}

# Visualización de las figuras

print(figuras_edaficas_informes$PROSUELO)

print(figuras_edaficas_informes$FIGURA)

# 12.5.3.5. Tabla de presentación de la textura del suelo

generar_tabla_presentacion_textura <- function(proyecto) {
  
  textura <- tablas_textura_informes[[proyecto]]$individual
  
  muestreo <- tablas_muestreo_informes[[proyecto]]
  
  # Traducción de las clases texturales
  
  etiquetas_textura <- c(
    "Sand" = "Arenosa",
    "Loamy sand" = "Arenosa franca",
    "Sandy loam" = "Franco-arenosa",
    "Loam" = "Franca",
    "Silt loam" = "Franco-limosa",
    "Silt" = "Limosa",
    "Sandy clay loam" = "Franco-arcillo-arenosa",
    "Clay loam" = "Franco-arcillosa",
    "Silty clay loam" = "Franco-arcillo-limosa",
    "Sandy clay" = "Arcillo-arenosa",
    "Silty clay" = "Arcillo-limosa",
    "Clay" = "Arcillosa"
  )
  
  textura$Clase_textural <- unname(
    etiquetas_textura[as.character(textura$Textura)]
  )
  
  # Conservación de denominaciones no contempladas
  
  sin_traduccion <- is.na(textura$Clase_textural)
  
  textura$Clase_textural[sin_traduccion] <-
    as.character(textura$Textura[sin_traduccion])
  
  # Recuperación del número de muestras por invernadero
  
  idx <- match(
    textura$ID_invernadero,
    muestreo$ID_invernadero
  )
  
  stopifnot(!anyNA(idx))
  
  # Recuperación de las frecuencias absolutas
  # a partir de los porcentajes existentes
  
  frecuencias <- textura$Porcentaje_muestras *
    muestreo$N_muestras[idx] / 100
  
  stopifnot(
    all(is.finite(frecuencias)),
    all(abs(frecuencias - round(frecuencias)) < 0.01)
  )
  
  textura$N_muestras_textura <- round(frecuencias)
  
  # Exclusión de categorías sin muestras
  
  textura <- textura[
    textura$N_muestras_textura > 0,
  ]
  
  # Agrupación de las clases texturales por invernadero
  
  grupos <- split(
    textura,
    textura$ID_invernadero
  )
  
  resumen <- do.call(
    rbind,
    lapply(grupos, function(x) {
      
      x <- x[
        order(
          -x$N_muestras_textura,
          x$Clase_textural
        ),
      ]
      
      data.frame(
        ID_invernadero = unique(x$ID_invernadero),
        
        N_muestras_textura = sum(x$N_muestras_textura),
        
        Clases_texturales = paste(
          paste0(
            x$Clase_textural,
            " (",
            x$N_muestras_textura,
            ")"
          ),
          collapse = "; "
        )
      )
    })
  )
  
  # Tabla de presentación para el informe técnico
  
  tabla <- muestreo[, c(
    "Proyecto",
    "ID_invernadero",
    "Owner_id",
    "Greenhouse_id",
    "N_muestras"
  )]
  
  idx_resumen <- match(
    tabla$ID_invernadero,
    resumen$ID_invernadero
  )
  
  stopifnot(!anyNA(idx_resumen))
  
  tabla$Clases_texturales <-
    resumen$Clases_texturales[idx_resumen]
  
  rownames(tabla) <- NULL
  
  # Validación
  
  stopifnot(
    !anyNA(tabla),
    !anyDuplicated(tabla$ID_invernadero),
    
    all(
      tabla$N_muestras ==
        resumen$N_muestras_textura[idx_resumen]
    )
  )
  
  return(tabla)
}

# Generación independiente de las tablas

tablas_presentacion_textura_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_tabla_presentacion_textura
  ),
  proyectos_informes
)

# Exportación automatizada

exportar_tablas_informes(
  tablas_presentacion_textura_informes,
  "textura_presentacion"
)

# Eliminación de las figuras sustituidas

for (proyecto in proyectos_informes) {
  
  archivo <- file.path(
    carpetas_informes[[proyecto]][["figuras"]],
    "caracterizacion_textura.png"
  )
  
  if (file.exists(archivo)) {
    unlink(archivo)
  }
}

# Inspección de las tablas de presentación

lapply(
  tablas_presentacion_textura_informes,
  function(x) {
    x[, c(
      "ID_invernadero",
      "N_muestras",
      "Clases_texturales"
    )]
  }
)

# 12.5.3.6. Figuras de diversidad alfa

generar_figura_alfa <- function(proyecto) {
  
  tabla <- tablas_alfa_informes[[proyecto]]$individual
  
  # Ordenación de los índices de diversidad alfa
  
  tabla$Variable <- factor(
    tabla$Variable,
    levels = variables_alfa_informes
  )
  
  tabla$Marcador <- factor(
    tabla$Marcador,
    levels = c("16S", "ITS")
  )
  
  # Representación de los valores medios por invernadero
  
  figura <- ggplot2::ggplot(
    tabla,
    ggplot2::aes(
      x = "",
      y = Media,
      fill = Marcador
    )
  ) +
    
    ggplot2::geom_boxplot(
      width = 0.45,
      alpha = 0.5,
      outlier.shape = NA,
      na.rm = TRUE
    ) +
    
    ggplot2::geom_point(
      position = ggplot2::position_jitter(
        width = 0.12,
        height = 0,
        seed = 123
      ),
      size = 2.2,
      alpha = 0.8,
      colour = "#34495E",
      na.rm = TRUE
    ) +
    
    ggplot2::facet_wrap(
      ~ Variable,
      scales = "free_y",
      ncol = 3
    ) +
    
    ggplot2::scale_fill_manual(
      values = c(
        "16S" = "#4682B4",
        "ITS" = "#D49A46"
      )
    ) +
    
    ggplot2::labs(
      title = paste(
        "Diversidad alfa del microbioma:", proyecto
      ),
      subtitle = "Cada punto representa un invernadero",
      x = NULL,
      y = "Valor medio por invernadero",
      fill = "Marcador"
    ) +
    
    ggplot2::theme_bw(base_size = 11) +
    
    ggplot2::theme(
      axis.text.x = ggplot2::element_blank(),
      axis.ticks.x = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      
      plot.title = ggplot2::element_text(
        face = "bold"
      ),
      
      strip.text = ggplot2::element_text(
        face = "bold",
        size = 10
      ),
      
      strip.background = ggplot2::element_rect(
        fill = "grey95"
      ),
      
      legend.position = "bottom",
      
      panel.spacing = grid::unit(1.2, "lines")
    )
  
  return(figura)
}

# Generación independiente de las figuras

figuras_alfa_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_figura_alfa
  ),
  proyectos_informes
)

# Exportación automatizada

for (proyecto in proyectos_informes) {
  
  exportar_figura_informes(
    figura = figuras_alfa_informes[[proyecto]],
    proyecto = proyecto,
    nombre = "diversidad_alfa",
    ancho = 12,
    alto = max(
      6,
      2.5 * ceiling(length(variables_alfa_informes) / 3)
    )
  )
}

# Visualización de las figuras

print(figuras_alfa_informes$PROSUELO)

print(figuras_alfa_informes$FIGURA)

# 12.5.3.7. Figuras de diversidad beta

generar_figura_beta <- function(proyecto, marcador) {
  
  tabla <- tablas_beta_informes[[proyecto]]
  
  tabla <- tabla[
    tabla$marcador == marcador,
  ]
  
  stopifnot(
    nrow(tabla) ==
      nrow(tablas_muestreo_informes[[proyecto]])
  )
  
  # Representación de la ordenación original
  
  figura <- ggplot2::ggplot(
    tabla,
    ggplot2::aes(
      x = PCoA1,
      y = PCoA2,
      colour = Owner_id
    )
  ) +
    
    ggplot2::geom_hline(
      yintercept = 0,
      linetype = "dashed",
      colour = "grey75"
    ) +
    
    ggplot2::geom_vline(
      xintercept = 0,
      linetype = "dashed",
      colour = "grey75"
    ) +
    
    ggplot2::geom_point(size = 3.5) +
    
    ggrepel::geom_text_repel(
      ggplot2::aes(label = ID_invernadero),
      size = 3.2,
      seed = 123,
      max.overlaps = Inf,
      show.legend = FALSE
    ) +
    
    ggplot2::coord_equal() +
    
    ggplot2::labs(
      title = paste(
        "Diversidad beta", marcador, "-", proyecto
      ),
      subtitle = "Distancia Bray-Curtis | Ordenación global del TFM",
      x = unique(tabla$Etiqueta_PCoA1),
      y = unique(tabla$Etiqueta_PCoA2),
      colour = "Propietario"
    ) +
    
    ggplot2::theme_bw(base_size = 11) +
    
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(face = "bold"),
      legend.position = "bottom"
    )
  
  return(figura)
}

# Comprobación de las dependencias

stopifnot(
  requireNamespace("ggrepel", quietly = TRUE)
)

# Generación independiente por proyecto y marcador

figuras_beta_informes <- setNames(
  lapply(proyectos_informes, function(proyecto) {
    
    setNames(
      lapply(c("16S", "ITS"), function(marcador) {
        
        generar_figura_beta(proyecto, marcador)
      }),
      c("16S", "ITS")
    )
  }),
  proyectos_informes
)

# Exportación automatizada

for (proyecto in proyectos_informes) {
  
  for (marcador in c("16S", "ITS")) {
    
    exportar_figura_informes(
      figura = figuras_beta_informes[[proyecto]][[marcador]],
      proyecto = proyecto,
      nombre = paste0("diversidad_beta_", marcador),
      ancho = 9,
      alto = 7
    )
  }
}

# Visualización de las figuras

for (proyecto in proyectos_informes) {
  
  for (marcador in c("16S", "ITS")) {
    
    print(
      figuras_beta_informes[[proyecto]][[marcador]]
    )
  }
}

# 12.5.3.8. Figuras de composición taxonómica
# a nivel de filo

n_filos_informes <- 10

generar_figura_filos <- function(proyecto, marcador) {
  
  fuente <- paste0("filo_", tolower(marcador))
  
  individual <- tablas_taxonomicas_informes[[proyecto]][[fuente]]$individual
  
  general <- tablas_taxonomicas_informes[[proyecto]][[fuente]]$general
  
  # Selección de los filos predominantes
  
  filos_predominantes <- head(
    general$Taxon,
    n_filos_informes
  )
  
  # Agrupación de los filos restantes
  
  individual$Filo_representacion <- ifelse(
    individual$Taxon %in% filos_predominantes,
    individual$Taxon,
    "Otros filos"
  )
  
  # Perfil taxonómico por invernadero
  
  tabla <- aggregate(
    Abundancia_pct ~ ID_invernadero + Filo_representacion,
    data = individual,
    FUN = sum
  )
  
  # Ordenación de los filos e invernaderos
  
  tabla$Filo_representacion <- factor(
    tabla$Filo_representacion,
    levels = c(
      filos_predominantes,
      "Otros filos"
    )
  )
  
  tabla$ID_invernadero <- factor(
    tabla$ID_invernadero,
    levels = rev(sort(unique(tabla$ID_invernadero)))
  )
  
  # Validación de las abundancias relativas
  
  sumas <- tapply(
    tabla$Abundancia_pct,
    tabla$ID_invernadero,
    sum
  )
  
  stopifnot(
    all(abs(sumas - 100) < 1e-4)
  )
  
  # Paleta de colores
  
  colores <- setNames(
    grDevices::hcl.colors(
      length(filos_predominantes),
      palette = "Dark 3"
    ),
    filos_predominantes
  )
  
  colores <- c(
    colores,
    "Otros filos" = "grey80"
  )
  
  # Representación gráfica
  
  figura <- ggplot2::ggplot(
    tabla,
    ggplot2::aes(
      x = Abundancia_pct,
      y = ID_invernadero,
      fill = Filo_representacion
    )
  ) +
    
    ggplot2::geom_col(
      width = 0.75,
      colour = "white",
      linewidth = 0.2
    ) +
    
    ggplot2::scale_fill_manual(
      values = colores
    ) +
    
    ggplot2::scale_x_continuous(
      breaks = seq(0, 100, by = 25),
      expand = ggplot2::expansion(mult = c(0, 0))
    ) +
    
    ggplot2::labs(
      title = paste(
        "Composición taxonómica", marcador, "-", proyecto
      ),
      subtitle = "Abundancia relativa a nivel de filo",
      x = "Abundancia relativa (%)",
      y = "Invernadero",
      fill = "Filo"
    ) +
    
    ggplot2::theme_bw(base_size = 11) +
    
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      
      plot.title = ggplot2::element_text(
        face = "bold"
      ),
      
      legend.position = "bottom",
      
      legend.text = ggplot2::element_text(
        size = 9
      )
    ) +
    
    ggplot2::guides(
      fill = ggplot2::guide_legend(ncol = 3)
    )
  
  return(figura)
}

# Generación independiente por proyecto y marcador

figuras_filos_informes <- setNames(
  lapply(proyectos_informes, function(proyecto) {
    
    setNames(
      lapply(c("16S", "ITS"), function(marcador) {
        
        generar_figura_filos(proyecto, marcador)
      }),
      c("16S", "ITS")
    )
  }),
  proyectos_informes
)

# Exportación automatizada

for (proyecto in proyectos_informes) {
  
  for (marcador in c("16S", "ITS")) {
    
    exportar_figura_informes(
      figura = figuras_filos_informes[[proyecto]][[marcador]],
      proyecto = proyecto,
      nombre = paste0("composicion_filos_", marcador),
      ancho = 11,
      alto = 7
    )
  }
}

# Visualización de las figuras

for (proyecto in proyectos_informes) {
  
  for (marcador in c("16S", "ITS")) {
    
    print(
      figuras_filos_informes[[proyecto]][[marcador]]
    )
  }
}

# 12.5.3.9. Figuras de composición taxonómica
# a nivel de familia

n_familias_informes <- 10

generar_figura_familias <- function(proyecto, marcador) {
  
  fuente <- paste0("familia_", tolower(marcador))
  
  individual <- tablas_taxonomicas_informes[[proyecto]][[fuente]]$individual
  
  general <- tablas_taxonomicas_informes[[proyecto]][[fuente]]$general
  
  # Selección de las familias predominantes
  
  familias_predominantes <- head(
    general$Taxon[order(general$Media, decreasing = TRUE)],
    n_familias_informes
  )
  
  # Agrupación de las familias restantes
  
  individual$Familia_representacion <- ifelse(
    individual$Taxon %in% familias_predominantes,
    individual$Taxon,
    "Otras familias"
  )
  
  # Perfil taxonómico por invernadero
  
  tabla <- aggregate(
    Abundancia_pct ~ ID_invernadero + Familia_representacion,
    data = individual,
    FUN = sum
  )
  
  # Ordenación de las familias e invernaderos
  
  tabla$Familia_representacion <- factor(
    tabla$Familia_representacion,
    levels = c(
      familias_predominantes,
      "Otras familias"
    )
  )
  
  tabla$ID_invernadero <- factor(
    tabla$ID_invernadero,
    levels = rev(sort(unique(tabla$ID_invernadero)))
  )
  
  # Validación de las abundancias relativas
  
  sumas <- tapply(
    tabla$Abundancia_pct,
    tabla$ID_invernadero,
    sum
  )
  
  stopifnot(
    length(sumas) ==
      nrow(tablas_muestreo_informes[[proyecto]]),
    all(abs(sumas - 100) < 1e-4)
  )
  
  # Paleta de colores
  
  colores <- setNames(
    grDevices::hcl.colors(
      length(familias_predominantes),
      palette = "Dark 3"
    ),
    familias_predominantes
  )
  
  colores <- c(
    colores,
    "Otras familias" = "grey80"
  )
  
  # Representación gráfica
  
  figura <- ggplot2::ggplot(
    tabla,
    ggplot2::aes(
      x = Abundancia_pct,
      y = ID_invernadero,
      fill = Familia_representacion
    )
  ) +
    
    ggplot2::geom_col(
      width = 0.75,
      colour = "white",
      linewidth = 0.2
    ) +
    
    ggplot2::scale_fill_manual(
      values = colores
    ) +
    
    ggplot2::scale_x_continuous(
      breaks = seq(0, 100, by = 25),
      expand = ggplot2::expansion(mult = c(0, 0))
    ) +
    
    ggplot2::labs(
      title = paste(
        "Composición taxonómica", marcador, "-", proyecto
      ),
      subtitle = "Abundancia relativa a nivel de familia",
      x = "Abundancia relativa (%)",
      y = "Invernadero",
      fill = "Familia"
    ) +
    
    ggplot2::theme_bw(base_size = 11) +
    
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      
      plot.title = ggplot2::element_text(
        face = "bold"
      ),
      
      legend.position = "bottom",
      
      legend.text = ggplot2::element_text(
        size = 9
      )
    ) +
    
    ggplot2::guides(
      fill = ggplot2::guide_legend(ncol = 3)
    )
  
  return(figura)
}

# Generación independiente por proyecto y marcador

figuras_familias_informes <- setNames(
  lapply(proyectos_informes, function(proyecto) {
    
    setNames(
      lapply(c("16S", "ITS"), function(marcador) {
        
        generar_figura_familias(proyecto, marcador)
      }),
      c("16S", "ITS")
    )
  }),
  proyectos_informes
)

# Exportación automatizada

for (proyecto in proyectos_informes) {
  
  for (marcador in c("16S", "ITS")) {
    
    exportar_figura_informes(
      figura = figuras_familias_informes[[proyecto]][[marcador]],
      proyecto = proyecto,
      nombre = paste0("composicion_familias_", marcador),
      ancho = 12,
      alto = 7
    )
  }
}

# Visualización de las figuras

for (proyecto in proyectos_informes) {
  
  for (marcador in c("16S", "ITS")) {
    
    print(
      figuras_familias_informes[[proyecto]][[marcador]]
    )
  }
}

# 12.5.3.10. Figura de abundancia relativa de arqueas

generar_figura_arqueas <- function(proyecto) {
  
  tabla <- tablas_arqueas_informes[[proyecto]]$individual
  
  contexto <- tablas_arqueas_informes[[proyecto]]$contextualizacion
  
  # Recuperación de la mediana del proyecto
  
  mediana_proyecto <- unique(contexto$Mediana_proyecto)
  
  # Validación
  
  stopifnot(
    length(mediana_proyecto) == 1,
    is.finite(mediana_proyecto),
    all(is.finite(tabla$abundancia_relativa)),
    all(tabla$abundancia_relativa >= 0),
    nrow(tabla) ==
      nrow(tablas_muestreo_informes[[proyecto]])
  )
  
  # Ordenación de los invernaderos
  
  tabla$ID_invernadero <- factor(
    tabla$ID_invernadero,
    levels = rev(sort(unique(tabla$ID_invernadero)))
  )
  
  # Representación gráfica
  
  figura <- ggplot2::ggplot(
    tabla,
    ggplot2::aes(
      x = abundancia_relativa,
      y = ID_invernadero
    )
  ) +
    
    ggplot2::geom_col(
      fill = "#4682B4",
      width = 0.65
    ) +
    
    ggplot2::geom_vline(
      xintercept = mediana_proyecto,
      colour = "#34495E",
      linetype = "dashed",
      linewidth = 0.8
    ) +
    
    ggplot2::geom_text(
      ggplot2::aes(
        label = signif(abundancia_relativa, 3)
      ),
      hjust = -0.15,
      size = 3.2
    ) +
    
    ggplot2::scale_x_continuous(
      expand = ggplot2::expansion(
        mult = c(0, 0.20)
      )
    ) +
    
    ggplot2::labs(
      title = paste(
        "Abundancia relativa de arqueas:", proyecto
      ),
      subtitle = "Línea discontinua: mediana del proyecto",
      x = "Abundancia relativa de arqueas",
      y = "Invernadero"
    ) +
    
    ggplot2::theme_bw(base_size = 11) +
    
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      
      plot.title = ggplot2::element_text(
        face = "bold"
      )
    )
  
  return(figura)
}

# Generación independiente por proyecto

figuras_arqueas_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_figura_arqueas
  ),
  proyectos_informes
)

# Exportación automatizada

for (proyecto in proyectos_informes) {
  
  exportar_figura_informes(
    figura = figuras_arqueas_informes[[proyecto]],
    proyecto = proyecto,
    nombre = "abundancia_arqueas",
    ancho = 10,
    alto = 6
  )
}

# Visualización de las figuras

print(figuras_arqueas_informes$PROSUELO)

print(figuras_arqueas_informes$FIGURA)

# 12.5.3.11. Figuras del panel biogeoquímico PICRUSt2

ciclos_panel_informes <- c(
  "C" = "Carbono",
  "N" = "Nitrógeno",
  "P" = "Fósforo",
  "S" = "Azufre"
)

generar_figura_panel_biogeoquimico <- function(
    proyecto, ciclo_seleccionado) {
  
  tabla <- tablas_panel_biogeoquimico_informes[[proyecto]]$contextualizacion
  
  # Selección del ciclo biogeoquímico
  
  tabla <- tabla[
    tabla$ciclo == ciclo_seleccionado,
  ]
  
  stopifnot(
    nrow(tabla) > 0,
    !anyNA(tabla$Posicion_relativa)
  )
  
  # Recuperación de las anotaciones funcionales
  
  tabla$Anotacion <- trimws(
    as.character(tabla$descripcion)
  )
  
  sin_anotacion <- is.na(tabla$Anotacion) |
    tabla$Anotacion == ""
  
  tabla$Anotacion[sin_anotacion] <-
    as.character(tabla$funcion[sin_anotacion])
  
  # Identificación inequívoca de cada función
  
  tabla$Funcion_ID <- paste(
    tabla$perfil,
    tabla$funcion,
    sep = " | "
  )
  
  anotaciones <- unique(
    tabla[, c(
      "Funcion_ID",
      "perfil",
      "funcion",
      "Anotacion"
    )]
  )
  
  stopifnot(
    !anyDuplicated(anotaciones$Funcion_ID)
  )
  
  # Diferenciación de anotaciones idénticas
  
  duplicadas <- duplicated(anotaciones$Anotacion) |
    duplicated(
      anotaciones$Anotacion,
      fromLast = TRUE
    )
  
  anotaciones$Anotacion[duplicadas] <- paste0(
    anotaciones$Anotacion[duplicadas],
    " (",
    anotaciones$funcion[duplicadas],
    ")"
  )
  
  # Ajuste de las anotaciones largas
  
  anotaciones$Etiqueta <- vapply(
    anotaciones$Anotacion,
    function(x) {
      paste(
        strwrap(x, width = 65),
        collapse = "\n"
      )
    },
    character(1)
  )
  
  anotaciones <- anotaciones[
    order(
      anotaciones$perfil,
      anotaciones$Anotacion
    ),
  ]
  
  etiquetas <- setNames(
    anotaciones$Etiqueta,
    anotaciones$Funcion_ID
  )
  
  # Ordenación de las funciones e invernaderos
  
  tabla$Funcion_ID <- factor(
    tabla$Funcion_ID,
    levels = rev(anotaciones$Funcion_ID)
  )
  
  tabla$ID_invernadero <- factor(
    tabla$ID_invernadero,
    levels = sort(unique(tabla$ID_invernadero))
  )
  
  tabla$Perfil_representacion <- factor(
    tabla$perfil,
    levels = c("pathways", "EC", "KO"),
    labels = c(
      "Rutas metabólicas",
      "Enzimas (EC)",
      "Ortólogos (KO)"
    )
  )
  
  # Categorías originales de contextualización
  # y etiquetas de presentación
  
  tabla$Posicion_representacion <- factor(
    as.character(tabla$Posicion_relativa),
    levels = c(
      "Por debajo de Q1",
      "Dentro del intervalo intercuartilico",
      "Por encima de Q3",
      "No detectada en el proyecto"
    ),
    labels = c(
      "Por debajo de Q1",
      "Dentro del intervalo intercuartílico",
      "Por encima de Q3",
      "No detectada en el proyecto"
    )
  )
  
  # Validación de las categorías representadas
  
  stopifnot(
    !anyNA(tabla$Perfil_representacion),
    !anyNA(tabla$Posicion_representacion),
    !anyDuplicated(
      tabla[, c("ID_invernadero", "Funcion_ID")]
    ),
    nrow(tabla) ==
      nrow(anotaciones) *
      nrow(tablas_muestreo_informes[[proyecto]])
  )
  
  # Representación gráfica
  
  figura <- ggplot2::ggplot(
    tabla,
    ggplot2::aes(
      x = ID_invernadero,
      y = Funcion_ID,
      fill = Posicion_representacion
    )
  ) +
    
    ggplot2::geom_tile(
      colour = "white",
      linewidth = 0.3
    ) +
    
    ggplot2::facet_grid(
      Perfil_representacion ~ .,
      scales = "free_y",
      space = "free_y"
    ) +
    
    ggplot2::scale_y_discrete(
      labels = etiquetas
    ) +
    
    ggplot2::scale_fill_manual(
      values = c(
        "Por debajo de Q1" = "#D49A46",
        "Dentro del intervalo intercuartílico" = "#D9D9D9",
        "Por encima de Q3" = "#4682B4",
        "No detectada en el proyecto" = "#404040"
      ),
      drop = FALSE
    ) +
    
    ggplot2::labs(
      title = paste0(
        "Potencial funcional del ciclo del ",
        tolower(ciclos_panel_informes[ciclo_seleccionado]),
        ": ",
        proyecto
      ),
      subtitle = paste(
        "PICRUSt2 | Posición relativa respecto",
        "a la distribución del proyecto"
      ),
      x = "Invernadero",
      y = NULL,
      fill = "Posición relativa"
    ) +
    
    ggplot2::theme_bw(base_size = 11) +
    
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      
      axis.text.x = ggplot2::element_text(
        angle = 45,
        hjust = 1,
        size = 9
      ),
      
      axis.text.y = ggplot2::element_text(
        size = 9,
        colour = "black",
        lineheight = 0.95
      ),
      
      axis.ticks.y = ggplot2::element_blank(),
      
      plot.title = ggplot2::element_text(
        face = "bold"
      ),
      
      strip.text = ggplot2::element_text(
        face = "bold",
        size = 10
      ),
      
      strip.background = ggplot2::element_rect(
        fill = "grey95"
      ),
      
      legend.position = "bottom",
      
      panel.spacing = grid::unit(0.8, "lines")
    ) +
    
    ggplot2::guides(
      fill = ggplot2::guide_legend(nrow = 2)
    )
  
  # Altura adaptada a la anotación más larga
  
  max_lineas <- max(
    vapply(
      strsplit(anotaciones$Etiqueta, "\n", fixed = TRUE),
      length,
      integer(1)
    )
  )
  
  attr(figura, "alto_exportacion") <- max(
    8,
    3 + nrow(anotaciones) *
      max(0.28, 0.15 * max_lineas + 0.08)
  )
  
  return(figura)
}

# Generación independiente por proyecto y ciclo

figuras_panel_biogeoquimico_informes <- setNames(
  lapply(proyectos_informes, function(proyecto) {
    
    setNames(
      lapply(
        names(ciclos_panel_informes),
        function(ciclo) {
          generar_figura_panel_biogeoquimico(
            proyecto,
            ciclo
          )
        }
      ),
      names(ciclos_panel_informes)
    )
  }),
  proyectos_informes
)

# Exportación automatizada

for (proyecto in proyectos_informes) {
  
  for (ciclo in names(ciclos_panel_informes)) {
    
    figura <- figuras_panel_biogeoquimico_informes[[proyecto]][[ciclo]]
    
    exportar_figura_informes(
      figura = figura,
      proyecto = proyecto,
      nombre = paste0(
        "picrust2_panel_",
        ciclo
      ),
      ancho = 16,
      alto = attr(figura, "alto_exportacion")
    )
  }
  
  # Eliminación de la figura conjunta sustituida
  
  archivo_anterior <- file.path(
    carpetas_informes[[proyecto]][["figuras"]],
    "picrust2_panel_biogeoquimico.png"
  )
  
  if (file.exists(archivo_anterior)) {
    unlink(archivo_anterior)
  }
}

# Visualización inicial

print(
  figuras_panel_biogeoquimico_informes$PROSUELO$N
)

print(
  figuras_panel_biogeoquimico_informes$FIGURA$N
)

# 12.5.3.12. Figuras de las rutas metabólicas
# predominantes de MetaCyc

generar_figura_metacyc <- function(proyecto) {
  
  tabla <- perfiles_predominantes_metacyc_informes[[proyecto]]$rutas_predominantes
  
  # Validación de las rutas seleccionadas
  
  stopifnot(
    nrow(tabla) == 10,
    !anyDuplicated(tabla$Ruta_MetaCyc),
    all(is.finite(tabla$Media)),
    all(tabla$Media >= 0)
  )
  
  # Recuperación de las anotaciones funcionales
  
  tabla$Anotacion <- trimws(
    as.character(tabla$Descripcion)
  )
  
  sin_anotacion <- is.na(tabla$Anotacion) |
    tabla$Anotacion == ""
  
  tabla$Anotacion[sin_anotacion] <-
    tabla$Ruta_MetaCyc[sin_anotacion]
  
  # Diferenciación de anotaciones idénticas
  
  duplicadas <- duplicated(tabla$Anotacion) |
    duplicated(
      tabla$Anotacion,
      fromLast = TRUE
    )
  
  tabla$Anotacion[duplicadas] <- paste0(
    tabla$Anotacion[duplicadas],
    " (",
    tabla$Ruta_MetaCyc[duplicadas],
    ")"
  )
  
  # Ajuste de las anotaciones largas
  
  tabla$Etiqueta <- vapply(
    tabla$Anotacion,
    function(x) {
      paste(
        strwrap(x, width = 60),
        collapse = "\n"
      )
    },
    character(1)
  )
  
  # Ordenación por abundancia relativa media
  
  tabla <- tabla[
    order(tabla$Media, decreasing = TRUE),
  ]
  
  tabla$Ruta_MetaCyc <- factor(
    tabla$Ruta_MetaCyc,
    levels = rev(tabla$Ruta_MetaCyc)
  )
  
  etiquetas <- setNames(
    tabla$Etiqueta,
    as.character(tabla$Ruta_MetaCyc)
  )
  
  # Abundancia conjunta de las diez rutas
  
  porcentaje_predominantes <- sum(tabla$Media)
  
  # Representación gráfica
  
  figura <- ggplot2::ggplot(
    tabla,
    ggplot2::aes(
      x = Media,
      y = Ruta_MetaCyc
    )
  ) +
    
    ggplot2::geom_col(
      fill = "#4682B4",
      width = 0.65
    ) +
    
    ggplot2::geom_text(
      ggplot2::aes(
        label = paste0(
          formatC(
            Media,
            format = "f",
            digits = 3,
            decimal.mark = ","
          ),
          " %"
        )
      ),
      hjust = -0.15,
      size = 3.3
    ) +
    
    ggplot2::scale_y_discrete(
      labels = etiquetas
    ) +
    
    ggplot2::scale_x_continuous(
      expand = ggplot2::expansion(
        mult = c(0, 0.20)
      )
    ) +
    
    ggplot2::labs(
      title = paste(
        "Rutas metabólicas predominantes:", proyecto
      ),
      
      subtitle = paste0(
        "PICRUSt2 - MetaCyc | Las diez rutas representan el ",
        formatC(
          porcentaje_predominantes,
          format = "f",
          digits = 2,
          decimal.mark = ","
        ),
        " % del perfil funcional medio"
      ),
      
      x = "Abundancia relativa media predicha (%)",
      y = NULL
    ) +
    
    ggplot2::theme_bw(base_size = 11) +
    
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      
      axis.text.y = ggplot2::element_text(
        size = 10,
        colour = "black",
        lineheight = 0.95
      ),
      
      axis.ticks.y = ggplot2::element_blank(),
      
      plot.title = ggplot2::element_text(
        face = "bold"
      )
    )
  
  return(figura)
}

# Generación independiente por proyecto

figuras_metacyc_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_figura_metacyc
  ),
  proyectos_informes
)

# Exportación automatizada

for (proyecto in proyectos_informes) {
  
  exportar_figura_informes(
    figura = figuras_metacyc_informes[[proyecto]],
    proyecto = proyecto,
    nombre = "metacyc_rutas_predominantes",
    ancho = 13,
    alto = 8
  )
}

# Visualización de las figuras

print(figuras_metacyc_informes$PROSUELO)

print(figuras_metacyc_informes$FIGURA)

# 12.5.3.13. Figuras de los gremios funcionales FUNGuild

generar_figura_funguild <- function(proyecto) {
  
  tabla <- perfiles_predominantes_funguild_informes[[proyecto]]$individual
  
  predominantes <- perfiles_predominantes_funguild_informes[[proyecto]]$gremios_predominantes
  
  # Recuperación de los gremios seleccionados
  
  gremios <- as.character(predominantes$Gremio)
  
  # Validación de los perfiles funcionales
  
  sumas <- tapply(
    tabla$abundancia_pct,
    tabla$ID_invernadero,
    sum
  )
  
  stopifnot(
    length(sumas) ==
      nrow(tablas_muestreo_informes[[proyecto]]),
    all(is.finite(tabla$abundancia_pct)),
    all(tabla$abundancia_pct >= 0),
    all(abs(sumas - 100) < 1e-4)
  )
  
  # Ordenación de los gremios e invernaderos
  
  tabla$Gremio_representacion <- factor(
    tabla$Gremio_representacion,
    levels = c(
      gremios,
      "Otros gremios"
    )
  )
  
  tabla$ID_invernadero <- factor(
    tabla$ID_invernadero,
    levels = rev(sort(unique(tabla$ID_invernadero)))
  )
  
  stopifnot(
    !anyNA(tabla$Gremio_representacion)
  )
  
  # Paleta de colores
  
  colores <- setNames(
    grDevices::hcl.colors(
      length(gremios),
      palette = "Dark 3"
    ),
    gremios
  )
  
  colores <- c(
    colores,
    "Otros gremios" = "grey80"
  )
  
  # Ajuste de las etiquetas largas
  
  etiquetas <- setNames(
    vapply(
      c(gremios, "Otros gremios"),
      function(x) {
        paste(
          strwrap(x, width = 45),
          collapse = "\n"
        )
      },
      character(1)
    ),
    c(gremios, "Otros gremios")
  )
  
  # Representación gráfica
  
  figura <- ggplot2::ggplot(
    tabla,
    ggplot2::aes(
      x = abundancia_pct,
      y = ID_invernadero,
      fill = Gremio_representacion
    )
  ) +
    
    ggplot2::geom_col(
      width = 0.75,
      colour = "white",
      linewidth = 0.2
    ) +
    
    ggplot2::scale_fill_manual(
      values = colores,
      labels = etiquetas
    ) +
    
    ggplot2::scale_x_continuous(
      breaks = seq(0, 100, by = 25),
      expand = ggplot2::expansion(
        mult = c(0, 0)
      )
    ) +
    
    ggplot2::labs(
      title = paste(
        "Gremios funcionales fúngicos:", proyecto
      ),
      
      subtitle = paste(
        "FUNGuild | Categorías de confianza",
        "Highly Probable y Probable"
      ),
      
      x = "Abundancia relativa de gremios asignados (%)",
      y = "Invernadero",
      fill = "Gremio funcional",
      
      caption = paste(
        "Abundancias normalizadas respecto a las lecturas",
        "con asignación funcional."
      )
    ) +
    
    ggplot2::theme_bw(base_size = 11) +
    
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      
      plot.title = ggplot2::element_text(
        face = "bold"
      ),
      
      legend.position = "bottom",
      
      legend.text = ggplot2::element_text(
        size = 9
      ),
      
      plot.caption = ggplot2::element_text(
        hjust = 0,
        size = 9,
        colour = "grey40"
      )
    ) +
    
    ggplot2::guides(
      fill = ggplot2::guide_legend(
        ncol = 2,
        byrow = TRUE
      )
    )
  
  return(figura)
}

# Generación independiente por proyecto

figuras_funguild_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_figura_funguild
  ),
  proyectos_informes
)

# Exportación automatizada

for (proyecto in proyectos_informes) {
  
  exportar_figura_informes(
    figura = figuras_funguild_informes[[proyecto]],
    proyecto = proyecto,
    nombre = "funguild_gremios_funcionales",
    ancho = 13,
    alto = 9
  )
}

# Visualización de las figuras

print(figuras_funguild_informes$PROSUELO)

print(figuras_funguild_informes$FIGURA)

# 12.5.3.14. Figuras de integración multivariante

# Recuperación de los grupos presentes en ambos proyectos
# para mantener una correspondencia cromática común

grupos_integracion_informes <- sort(
  unique(
    unlist(
      lapply(proyectos_informes, function(proyecto) {
        as.character(
          tablas_integracion_informes[[proyecto]]$individual$Grupo
        )
      })
    )
  )
)

colores_integracion_informes <- setNames(
  grDevices::hcl.colors(
    length(grupos_integracion_informes),
    palette = "Dark 3"
  ),
  grupos_integracion_informes
)

generar_figura_integracion <- function(proyecto) {
  
  tabla <- tablas_integracion_informes[[proyecto]]$individual
  
  # Validación de las coordenadas y los grupos
  
  stopifnot(
    nrow(tabla) ==
      nrow(tablas_muestreo_informes[[proyecto]]),
    !anyDuplicated(tabla$ID_invernadero),
    all(is.finite(tabla$PCoA1)),
    all(is.finite(tabla$PCoA2)),
    !anyNA(tabla$Grupo)
  )
  
  # Conservación de los grupos originales
  
  tabla$Grupo <- factor(
    as.character(tabla$Grupo),
    levels = grupos_integracion_informes
  )
  
  # Representación gráfica
  
  figura <- ggplot2::ggplot(
    tabla,
    ggplot2::aes(
      x = PCoA1,
      y = PCoA2,
      colour = Grupo
    )
  ) +
    
    ggplot2::geom_hline(
      yintercept = 0,
      linetype = "dashed",
      colour = "grey75"
    ) +
    
    ggplot2::geom_vline(
      xintercept = 0,
      linetype = "dashed",
      colour = "grey75"
    ) +
    
    ggplot2::geom_point(
      size = 4
    ) +
    
    ggrepel::geom_text_repel(
      ggplot2::aes(
        label = ID_invernadero
      ),
      size = 3.5,
      seed = 123,
      max.overlaps = Inf,
      show.legend = FALSE,
      box.padding = 0.5
    ) +
    
    ggplot2::scale_colour_manual(
      values = colores_integracion_informes,
      labels = function(x) paste("Grupo", x)
    ) +
    
    ggplot2::coord_equal() +
    
    ggplot2::labs(
      title = paste(
        "Integración multivariante:", proyecto
      ),
      
      subtitle = paste(
        "Ordenación y grupos procedentes",
        "del análisis integrativo global"
      ),
      
      x = "PCoA1",
      y = "PCoA2",
      colour = "Grupo integrativo",
      
      caption = paste(
        "La proximidad entre invernaderos refleja",
        "similitud multivariante, no calidad del suelo."
      )
    ) +
    
    ggplot2::theme_bw(base_size = 11) +
    
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      
      plot.title = ggplot2::element_text(
        face = "bold"
      ),
      
      legend.position = "bottom",
      
      plot.caption = ggplot2::element_text(
        hjust = 0,
        size = 9,
        colour = "grey40"
      )
    )
  
  return(figura)
}

# Generación independiente por proyecto

figuras_integracion_informes <- setNames(
  lapply(
    proyectos_informes,
    generar_figura_integracion
  ),
  proyectos_informes
)

# Exportación automatizada

for (proyecto in proyectos_informes) {
  
  exportar_figura_informes(
    figura = figuras_integracion_informes[[proyecto]],
    proyecto = proyecto,
    nombre = "integracion_multivariante",
    ancho = 10,
    alto = 8
  )
}

# Visualización de las figuras

print(figuras_integracion_informes$PROSUELO)

print(figuras_integracion_informes$FIGURA)

# 12.6. Generación de fichas individualizadas

# 12.6.1. Definición de la estructura de las fichas

# 12.6.2. Creación del registro maestro de fichas

registro_fichas_informes <- setNames(
  lapply(proyectos_informes, function(proyecto) {
    
    tabla <- tablas_muestreo_informes[[proyecto]]
    
    # Identificación de cada ficha
    
    registro <- tabla[, c(
      "Proyecto",
      "ID_invernadero",
      "Owner_id",
      "Greenhouse_id",
      "N_muestras",
      "Codigos_muestras",
      "Tipos_muestreo"
    )]
    
    # Nombre individual de la ficha
    
    registro$Nombre_ficha <- paste(
      "Ficha",
      registro$Proyecto,
      registro$ID_invernadero,
      sep = "_"
    )
    
    # Directorio de destino
    
    registro$Directorio_ficha <-
      carpetas_informes[[proyecto]][["fichas"]]
    
    # Validación del registro
    
    stopifnot(
      !anyNA(registro),
      !anyDuplicated(registro$ID_invernadero),
      !anyDuplicated(registro$Nombre_ficha),
      all(registro$Proyecto == proyecto),
      all(registro$N_muestras > 0),
      all(dir.exists(registro$Directorio_ficha))
    )
    
    rownames(registro) <- NULL
    
    return(registro)
  }),
  proyectos_informes
)

# Validación conjunta

stopifnot(
  nrow(registro_fichas_informes$PROSUELO) == 10,
  nrow(registro_fichas_informes$FIGURA) == 13,
  
  sum(registro_fichas_informes$PROSUELO$N_muestras) == 36,
  sum(registro_fichas_informes$FIGURA$N_muestras) == 33
)

# Exportación del registro maestro

exportar_tablas_informes(
  registro_fichas_informes,
  "registro_fichas"
)

# Inspección del registro

lapply(
  registro_fichas_informes,
  function(x) {
    x[, c(
      "Proyecto",
      "ID_invernadero",
      "N_muestras",
      "Nombre_ficha"
    )]
  }
)

# 12.6.3. Recopilación automatizada de los resultados individuales

# Función auxiliar para seleccionar los resultados
# correspondientes a un invernadero

seleccionar_resultados_ficha <- function(tabla, id_invernadero) {
  
  stopifnot(
    is.data.frame(tabla),
    "ID_invernadero" %in% names(tabla)
  )
  
  resultado <- tabla[
    tabla$ID_invernadero == id_invernadero,
    ,
    drop = FALSE
  ]
  
  stopifnot(nrow(resultado) > 0)
  
  rownames(resultado) <- NULL
  
  return(resultado)
}

# Función de recopilación de resultados individuales

recopilar_resultados_ficha <- function(proyecto, id_invernadero) {
  
  stopifnot(
    proyecto %in% proyectos_informes,
    id_invernadero %in%
      registro_fichas_informes[[proyecto]]$ID_invernadero
  )
  
  # 1. Identificación y muestreo
  
  identificacion <- seleccionar_resultados_ficha(
    registro_fichas_informes[[proyecto]],
    id_invernadero
  )
  
  # 2. Caracterización del manejo
  
  manejo <- seleccionar_resultados_ficha(
    tablas_manejo_informes[[proyecto]]$individual,
    id_invernadero
  )
  
  # 3. Caracterización edáfica
  
  edafica <- seleccionar_resultados_ficha(
    tablas_edaficas_informes[[proyecto]]$individual,
    id_invernadero
  )
  
  textura <- seleccionar_resultados_ficha(
    tablas_presentacion_textura_informes[[proyecto]],
    id_invernadero
  )
  
  # 4. Diversidad microbiana
  
  diversidad_alfa <- seleccionar_resultados_ficha(
    tablas_alfa_informes[[proyecto]]$individual,
    id_invernadero
  )
  
  diversidad_beta <- seleccionar_resultados_ficha(
    tablas_beta_informes[[proyecto]],
    id_invernadero
  )
  
  # 5. Composición taxonómica
  
  taxonomia <- setNames(
    lapply(fuentes_taxonomicas_informes, function(fuente) {
      
      seleccionar_resultados_ficha(
        tablas_taxonomicas_informes[[proyecto]][[fuente]]$individual,
        id_invernadero
      )
    }),
    fuentes_taxonomicas_informes
  )
  
  # 6. Arqueas
  
  arqueas <- seleccionar_resultados_ficha(
    tablas_arqueas_informes[[proyecto]]$contextualizacion,
    id_invernadero
  )
  
  # 7. Potencial funcional procariota
  
  picrust2_calidad <- seleccionar_resultados_ficha(
    tablas_calidad_picrust2_informes[[proyecto]]$individual,
    id_invernadero
  )
  
  picrust2_panel <- seleccionar_resultados_ficha(
    tablas_panel_biogeoquimico_informes[[proyecto]]$contextualizacion,
    id_invernadero
  )
  
  metacyc <- seleccionar_resultados_ficha(
    perfiles_predominantes_metacyc_informes[[proyecto]]$contextualizacion,
    id_invernadero
  )
  
  # 8. Potencial funcional fúngico
  
  funguild_cobertura <- seleccionar_resultados_ficha(
    tablas_cobertura_funguild_informes[[proyecto]]$individual,
    id_invernadero
  )
  
  funguild_gremios <- seleccionar_resultados_ficha(
    perfiles_predominantes_funguild_informes[[proyecto]]$contextualizacion,
    id_invernadero
  )
  
  # 9. Integración multivariante
  
  integracion <- seleccionar_resultados_ficha(
    tablas_integracion_informes[[proyecto]]$contextualizacion,
    id_invernadero
  )
  
  # Organización de los resultados de la ficha
  
  ficha <- list(
    identificacion = identificacion,
    manejo = manejo,
    edafica = edafica,
    textura = textura,
    diversidad_alfa = diversidad_alfa,
    diversidad_beta = diversidad_beta,
    taxonomia = taxonomia,
    arqueas = arqueas,
    picrust2_calidad = picrust2_calidad,
    picrust2_panel = picrust2_panel,
    metacyc = metacyc,
    funguild_cobertura = funguild_cobertura,
    funguild_gremios = funguild_gremios,
    integracion = integracion
  )
  
  return(ficha)
}

# Recopilación automatizada para todos los invernaderos

resultados_fichas_informes <- setNames(
  lapply(proyectos_informes, function(proyecto) {
    
    ids <- registro_fichas_informes[[proyecto]]$ID_invernadero
    
    setNames(
      lapply(ids, function(id_invernadero) {
        
        recopilar_resultados_ficha(
          proyecto,
          id_invernadero
        )
      }),
      ids
    )
  }),
  proyectos_informes
)

# Validación de los resultados recopilados

control_resultados_fichas <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    fichas <- resultados_fichas_informes[[proyecto]]
    
    do.call(
      rbind,
      lapply(names(fichas), function(id_invernadero) {
        
        ficha <- fichas[[id_invernadero]]
        
        data.frame(
          Proyecto = proyecto,
          ID_invernadero = id_invernadero,
          N_apartados = length(ficha),
          N_variables_edaficas = nrow(ficha$edafica),
          N_indices_alfa = nrow(ficha$diversidad_alfa),
          N_registros_beta = nrow(ficha$diversidad_beta),
          N_perfiles_taxonomicos = length(ficha$taxonomia),
          N_funciones_panel = nrow(ficha$picrust2_panel),
          N_rutas_metacyc = nrow(ficha$metacyc),
          N_gremios_funguild = nrow(ficha$funguild_gremios)
        )
      })
    )
  })
)

rownames(control_resultados_fichas) <- NULL

# Comprobaciones finales

stopifnot(
  nrow(control_resultados_fichas) == 23,
  all(control_resultados_fichas$N_apartados == 14),
  all(control_resultados_fichas$N_variables_edaficas == 17),
  all(control_resultados_fichas$N_registros_beta == 2),
  all(control_resultados_fichas$N_perfiles_taxonomicos == 4),
  all(control_resultados_fichas$N_funciones_panel == 152),
  all(control_resultados_fichas$N_rutas_metacyc == 10),
  all(control_resultados_fichas$N_gremios_funguild == 10)
)

print(control_resultados_fichas)

# 12.6.4. Preparación de las tablas de presentación

# 12.6.4.1. Comprobación de las estructuras

ficha_referencia_informes <-
  resultados_fichas_informes$PROSUELO$AB__AB1

# Estructura de los resultados individuales

lapply(
  ficha_referencia_informes,
  function(x) {
    
    if (is.data.frame(x)) {
      return(names(x))
    }
    
    if (is.list(x)) {
      return(lapply(x, names))
    }
  }
)

# Estructura de las tablas de referencia del proyecto

lapply(
  list(
    edafica = tablas_edaficas_informes$PROSUELO$general,
    diversidad_alfa = tablas_alfa_informes$PROSUELO$general,
    picrust2_calidad = tablas_calidad_picrust2_informes$PROSUELO$general,
    funguild_cobertura = tablas_cobertura_funguild_informes$PROSUELO$general
  ),
  names
)

# 12.6.4.2. Tablas de caracterización edáfica
# y diversidad alfa

# Función auxiliar para incorporar las referencias
# descriptivas del proyecto

incorporar_referencia_ficha <- function(
    individual, general, claves) {
  
  columnas_individual <- c(
    claves,
    "N",
    "Media"
  )
  
  columnas_general <- c(
    claves,
    "N",
    "Mediana",
    "Q1",
    "Q3"
  )
  
  stopifnot(
    all(columnas_individual %in% names(individual)),
    all(columnas_general %in% names(general))
  )
  
  # Selección de las columnas necesarias
  
  tabla <- individual[, columnas_individual, drop = FALSE]
  
  referencia <- general[, columnas_general, drop = FALSE]
  
  # Construcción de claves de correspondencia
  
  clave_individual <- do.call(
    paste,
    c(tabla[claves], sep = "__")
  )
  
  clave_general <- do.call(
    paste,
    c(referencia[claves], sep = "__")
  )
  
  stopifnot(
    !anyDuplicated(clave_individual),
    !anyDuplicated(clave_general)
  )
  
  idx <- match(
    clave_individual,
    clave_general
  )
  
  stopifnot(!anyNA(idx))
  
  # Incorporación de los estadísticos de referencia
  
  names(tabla)[names(tabla) == "N"] <-
    "N_muestras_validas"
  
  names(tabla)[names(tabla) == "Media"] <-
    "Media_invernadero"
  
  tabla$N_invernaderos_referencia <- referencia$N[idx]
  
  tabla$Mediana_proyecto <- referencia$Mediana[idx]
  
  tabla$Q1_proyecto <- referencia$Q1[idx]
  
  tabla$Q3_proyecto <- referencia$Q3[idx]
  
  rownames(tabla) <- NULL
  
  return(tabla)
}

# Preparación de las tablas de presentación

preparar_tablas_edafica_alfa_ficha <- function(
    proyecto, id_invernadero) {
  
  ficha <- resultados_fichas_informes[[proyecto]][[id_invernadero]]
  
  # Caracterización edáfica
  
  edafica <- incorporar_referencia_ficha(
    individual = ficha$edafica,
    general = tablas_edaficas_informes[[proyecto]]$general,
    claves = "Variable"
  )
  
  # Diversidad alfa
  
  diversidad_alfa <- incorporar_referencia_ficha(
    individual = ficha$diversidad_alfa,
    general = tablas_alfa_informes[[proyecto]]$general,
    claves = c("Marcador", "Variable")
  )
  
  # Validación
  
  stopifnot(
    nrow(edafica) == 17,
    nrow(diversidad_alfa) == 10,
    
    all(
      edafica$N_muestras_validas <=
        ficha$identificacion$N_muestras
    ),
    
    all(
      diversidad_alfa$N_muestras_validas <=
        ficha$identificacion$N_muestras
    )
  )
  
  return(
    list(
      edafica = edafica,
      diversidad_alfa = diversidad_alfa
    )
  )
}

# Inicialización de las tablas de presentación
# de los 23 invernaderos

tablas_presentacion_fichas_informes <- setNames(
  lapply(proyectos_informes, function(proyecto) {
    
    ids <- registro_fichas_informes[[proyecto]]$ID_invernadero
    
    setNames(
      lapply(ids, function(id_invernadero) {
        
        preparar_tablas_edafica_alfa_ficha(
          proyecto,
          id_invernadero
        )
      }),
      ids
    )
  }),
  proyectos_informes
)

# Validación conjunta

stopifnot(
  length(tablas_presentacion_fichas_informes$PROSUELO) == 10,
  length(tablas_presentacion_fichas_informes$FIGURA) == 13
)

# Inspección de un invernadero de referencia

print(
  tablas_presentacion_fichas_informes$PROSUELO$AB__AB1$edafica
)

print(
  tablas_presentacion_fichas_informes$PROSUELO$AB__AB1$diversidad_alfa
)

# 12.6.4.3. Tablas de presentación de la composición taxonómica

preparar_tabla_taxonomica_ficha <- function(
    proyecto, id_invernadero, fuente) {
  
  individual <- resultados_fichas_informes[[proyecto]][[id_invernadero]]$taxonomia[[fuente]]
  
  general <- tablas_taxonomicas_informes[[proyecto]][[fuente]]$general
  
  # Número máximo de taxones representados
  
  n_taxones <- if (startsWith(fuente, "filo_")) {
    5
  } else {
    10
  }
  
  # Validación de las tablas originales
  
  stopifnot(
    !anyDuplicated(individual$Taxon),
    !anyDuplicated(general$Taxon),
    all(is.finite(individual$Abundancia_pct)),
    all(individual$Abundancia_pct >= 0),
    abs(sum(individual$Abundancia_pct) - 100) < 1e-4
  )
  
  # Selección de los taxones presentes
  
  tabla <- individual[
    individual$Abundancia_pct > 0,
    c("Taxon", "Abundancia_pct"),
    drop = FALSE
  ]
  
  # Ordenación por abundancia relativa individual
  
  tabla <- tabla[
    order(-tabla$Abundancia_pct, tabla$Taxon),
    ,
    drop = FALSE
  ]
  
  tabla <- head(tabla, n_taxones)
  
  # Correspondencia con las referencias del proyecto
  
  idx <- match(
    tabla$Taxon,
    general$Taxon
  )
  
  stopifnot(!anyNA(idx))
  
  # Incorporación de los estadísticos de referencia
  
  names(tabla)[names(tabla) == "Abundancia_pct"] <-
    "Abundancia_invernadero_pct"
  
  tabla$Mediana_proyecto_pct <- general$Mediana[idx]
  
  tabla$Q1_proyecto_pct <- general$Q1[idx]
  
  tabla$Q3_proyecto_pct <- general$Q3[idx]
  
  rownames(tabla) <- NULL
  
  # Validación de la tabla de presentación
  
  stopifnot(
    nrow(tabla) > 0,
    nrow(tabla) <= n_taxones,
    sum(tabla$Abundancia_invernadero_pct) <= 100 + 1e-4
  )
  
  return(tabla)
}

# Preparación de los cuatro perfiles taxonómicos
# de cada invernadero

for (proyecto in proyectos_informes) {
  
  ids <- registro_fichas_informes[[proyecto]]$ID_invernadero
  
  for (id_invernadero in ids) {
    
    taxonomia <- setNames(
      lapply(
        fuentes_taxonomicas_informes,
        function(fuente) {
          
          preparar_tabla_taxonomica_ficha(
            proyecto,
            id_invernadero,
            fuente
          )
        }
      ),
      fuentes_taxonomicas_informes
    )
    
    tablas_presentacion_fichas_informes[[proyecto]][[id_invernadero]]$taxonomia <-
      taxonomia
  }
}

# Validación conjunta de las tablas taxonómicas

control_taxonomia_fichas <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    fichas <- tablas_presentacion_fichas_informes[[proyecto]]
    
    do.call(
      rbind,
      lapply(names(fichas), function(id_invernadero) {
        
        taxonomia <- fichas[[id_invernadero]]$taxonomia
        
        data.frame(
          Proyecto = proyecto,
          ID_invernadero = id_invernadero,
          Filos_16S = nrow(taxonomia$filo_16s),
          Familias_16S = nrow(taxonomia$familia_16s),
          Filos_ITS = nrow(taxonomia$filo_its),
          Familias_ITS = nrow(taxonomia$familia_its)
        )
      })
    )
  })
)

rownames(control_taxonomia_fichas) <- NULL

stopifnot(
  nrow(control_taxonomia_fichas) == 23,
  all(control_taxonomia_fichas$Filos_16S <= 5),
  all(control_taxonomia_fichas$Filos_ITS <= 5),
  all(control_taxonomia_fichas$Familias_16S <= 10),
  all(control_taxonomia_fichas$Familias_ITS <= 10)
)

# Inspección de los perfiles taxonómicos
# del invernadero de referencia

print(
  tablas_presentacion_fichas_informes$PROSUELO$AB__AB1$taxonomia
)

# Inspección del control conjunto

print(control_taxonomia_fichas)

# 12.6.4.4. Tablas de presentación de arqueas
# e indicadores de calidad de las predicciones funcionales

# Función auxiliar para contextualizar indicadores
# individuales almacenados en formato ancho

preparar_indicadores_funcionales_ficha <- function(
    individual, general) {
  
  stopifnot(
    nrow(individual) == 1,
    !anyDuplicated(general$Variable)
  )
  
  variables <- as.character(general$Variable)
  
  stopifnot(
    all(variables %in% names(individual))
  )
  
  # Transformación a formato largo
  
  tabla <- data.frame(
    Variable = variables,
    
    Valor_invernadero = vapply(
      variables,
      function(variable) {
        as.numeric(individual[[variable]])
      },
      numeric(1)
    ),
    
    N_invernaderos_referencia = general$N,
    Mediana_proyecto = general$Mediana,
    Q1_proyecto = general$Q1,
    Q3_proyecto = general$Q3
  )
  
  rownames(tabla) <- NULL
  
  return(tabla)
}

# Preparación de las tablas de cada invernadero

preparar_tablas_calidad_funcional_ficha <- function(
    proyecto, id_invernadero) {
  
  ficha <- resultados_fichas_informes[[proyecto]][[id_invernadero]]
  
  # 1. Abundancia relativa de arqueas
  
  arqueas <- ficha$arqueas[, c(
    "n_muestras",
    "abundancia_relativa",
    "Mediana_proyecto",
    "Q1_proyecto",
    "Q3_proyecto",
    "Posicion_relativa"
  )]
  
  names(arqueas)[names(arqueas) == "n_muestras"] <-
    "N_muestras"
  
  names(arqueas)[names(arqueas) == "abundancia_relativa"] <-
    "Abundancia_invernadero"
  
  # 2. Calidad de la predicción PICRUSt2
  
  picrust2_calidad <- preparar_indicadores_funcionales_ficha(
    individual = ficha$picrust2_calidad,
    general = tablas_calidad_picrust2_informes[[proyecto]]$general
  )
  
  # 3. Cobertura funcional de FUNGuild
  
  funguild_cobertura <- preparar_indicadores_funcionales_ficha(
    individual = ficha$funguild_cobertura,
    general = tablas_cobertura_funguild_informes[[proyecto]]$general
  )
  
  # Validación
  
  stopifnot(
    nrow(arqueas) == 1,
    nrow(picrust2_calidad) == 6,
    nrow(funguild_cobertura) == 4
  )
  
  return(
    list(
      arqueas = arqueas,
      picrust2_calidad = picrust2_calidad,
      funguild_cobertura = funguild_cobertura
    )
  )
}

# Incorporación de las tablas de presentación

for (proyecto in proyectos_informes) {
  
  ids <- registro_fichas_informes[[proyecto]]$ID_invernadero
  
  for (id_invernadero in ids) {
    
    tablas <- preparar_tablas_calidad_funcional_ficha(
      proyecto,
      id_invernadero
    )
    
    for (nombre in names(tablas)) {
      
      tablas_presentacion_fichas_informes[[proyecto]][[id_invernadero]][[nombre]] <-
        tablas[[nombre]]
    }
  }
}

# Validación conjunta

control_calidad_funcional_fichas <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    fichas <- tablas_presentacion_fichas_informes[[proyecto]]
    
    do.call(
      rbind,
      lapply(names(fichas), function(id_invernadero) {
        
        ficha <- fichas[[id_invernadero]]
        
        data.frame(
          Proyecto = proyecto,
          ID_invernadero = id_invernadero,
          N_registros_arqueas = nrow(ficha$arqueas),
          N_indicadores_picrust2 = nrow(ficha$picrust2_calidad),
          N_indicadores_funguild = nrow(ficha$funguild_cobertura)
        )
      })
    )
  })
)

rownames(control_calidad_funcional_fichas) <- NULL

stopifnot(
  nrow(control_calidad_funcional_fichas) == 23,
  all(control_calidad_funcional_fichas$N_registros_arqueas == 1),
  all(control_calidad_funcional_fichas$N_indicadores_picrust2 == 6),
  all(control_calidad_funcional_fichas$N_indicadores_funguild == 4)
)

# Inspección del invernadero de referencia

print(
  tablas_presentacion_fichas_informes$PROSUELO$AB__AB1$arqueas
)

print(
  tablas_presentacion_fichas_informes$PROSUELO$AB__AB1$picrust2_calidad
)

print(
  tablas_presentacion_fichas_informes$PROSUELO$AB__AB1$funguild_cobertura
)

# Inspección del control conjunto

print(control_calidad_funcional_fichas)

# 12.6.4.5. Tablas de presentación del potencial
# funcional procariota y fúngico

preparar_tablas_potencial_funcional_ficha <- function(
    proyecto, id_invernadero) {
  
  ficha <- resultados_fichas_informes[[proyecto]][[id_invernadero]]
  
  # 1. Panel biogeoquímico PICRUSt2
  
  panel <- ficha$picrust2_panel[, c(
    "ciclo",
    "perfil",
    "funcion",
    "descripcion",
    "abundancia_pct",
    "Mediana_proyecto",
    "Q1_proyecto",
    "Q3_proyecto",
    "Prevalencia_proyecto_pct",
    "Presencia_predicha",
    "Posicion_relativa"
  )]
  
  names(panel)[names(panel) == "abundancia_pct"] <-
    "Abundancia_invernadero_pct"
  
  # Organización independiente por ciclo biogeoquímico
  
  panel_biogeoquimico <- setNames(
    lapply(names(ciclos_panel_informes), function(ciclo) {
      
      tabla <- panel[
        panel$ciclo == ciclo,
        ,
        drop = FALSE
      ]
      
      tabla <- tabla[
        order(
          match(tabla$perfil, c("pathways", "EC", "KO")),
          tabla$descripcion,
          tabla$funcion
        ),
        ,
        drop = FALSE
      ]
      
      rownames(tabla) <- NULL
      
      return(tabla)
    }),
    names(ciclos_panel_informes)
  )
  
  # 2. Rutas metabólicas predominantes de MetaCyc
  
  metacyc <- ficha$metacyc[, c(
    "Ruta_MetaCyc",
    "Descripcion",
    "abundancia_pct",
    "Media_proyecto",
    "Mediana_proyecto",
    "Q1_proyecto",
    "Q3_proyecto",
    "Prevalencia_proyecto_pct",
    "Posicion_relativa"
  )]
  
  names(metacyc)[names(metacyc) == "abundancia_pct"] <-
    "Abundancia_invernadero_pct"
  
  # Ordenación según la abundancia media del proyecto
  
  metacyc <- metacyc[
    order(
      -metacyc$Media_proyecto,
      metacyc$Ruta_MetaCyc
    ),
    ,
    drop = FALSE
  ]
  
  rownames(metacyc) <- NULL
  
  # 3. Gremios funcionales predominantes de FUNGuild
  
  funguild_gremios <- ficha$funguild_gremios[, c(
    "Gremio",
    "abundancia_pct",
    "Media_proyecto",
    "Mediana_proyecto",
    "Q1_proyecto",
    "Q3_proyecto",
    "Prevalencia_proyecto_pct",
    "Presencia_predicha",
    "Posicion_relativa"
  )]
  
  names(funguild_gremios)[
    names(funguild_gremios) == "abundancia_pct"
  ] <- "Abundancia_invernadero_pct"
  
  # Ordenación según la abundancia media del proyecto
  
  funguild_gremios <- funguild_gremios[
    order(
      -funguild_gremios$Media_proyecto,
      funguild_gremios$Gremio
    ),
    ,
    drop = FALSE
  ]
  
  rownames(funguild_gremios) <- NULL
  
  # Validación de las tablas de presentación
  
  stopifnot(
    length(panel_biogeoquimico) == 4,
    
    sum(
      vapply(
        panel_biogeoquimico,
        nrow,
        integer(1)
      )
    ) == 152,
    
    !anyDuplicated(
      panel[, c("ciclo", "perfil", "funcion")]
    ),
    
    nrow(metacyc) == 10,
    !anyDuplicated(metacyc$Ruta_MetaCyc),
    
    nrow(funguild_gremios) == 10,
    !anyDuplicated(funguild_gremios$Gremio),
    
    !anyNA(panel$Posicion_relativa),
    !anyNA(metacyc$Posicion_relativa),
    !anyNA(funguild_gremios$Posicion_relativa)
  )
  
  return(
    list(
      picrust2_panel = panel_biogeoquimico,
      metacyc = metacyc,
      funguild_gremios = funguild_gremios
    )
  )
}

# Incorporación de las tablas de presentación

for (proyecto in proyectos_informes) {
  
  ids <- registro_fichas_informes[[proyecto]]$ID_invernadero
  
  for (id_invernadero in ids) {
    
    tablas <- preparar_tablas_potencial_funcional_ficha(
      proyecto,
      id_invernadero
    )
    
    for (nombre in names(tablas)) {
      
      tablas_presentacion_fichas_informes[[proyecto]][[id_invernadero]][[nombre]] <-
        tablas[[nombre]]
    }
  }
}

# Validación conjunta

control_potencial_funcional_fichas <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    fichas <- tablas_presentacion_fichas_informes[[proyecto]]
    
    do.call(
      rbind,
      lapply(names(fichas), function(id_invernadero) {
        
        ficha <- fichas[[id_invernadero]]
        
        data.frame(
          Proyecto = proyecto,
          ID_invernadero = id_invernadero,
          Carbono = nrow(ficha$picrust2_panel$C),
          Nitrogeno = nrow(ficha$picrust2_panel$N),
          Fosforo = nrow(ficha$picrust2_panel$P),
          Azufre = nrow(ficha$picrust2_panel$S),
          
          Total_panel = sum(
            vapply(
              ficha$picrust2_panel,
              nrow,
              integer(1)
            )
          ),
          
          N_rutas_metacyc = nrow(ficha$metacyc),
          N_gremios_funguild = nrow(ficha$funguild_gremios)
        )
      })
    )
  })
)

rownames(control_potencial_funcional_fichas) <- NULL

stopifnot(
  nrow(control_potencial_funcional_fichas) == 23,
  all(control_potencial_funcional_fichas$Carbono == 51),
  all(control_potencial_funcional_fichas$Nitrogeno == 34),
  all(control_potencial_funcional_fichas$Fosforo == 29),
  all(control_potencial_funcional_fichas$Azufre == 38),
  all(control_potencial_funcional_fichas$Total_panel == 152),
  all(control_potencial_funcional_fichas$N_rutas_metacyc == 10),
  all(control_potencial_funcional_fichas$N_gremios_funguild == 10)
)

# Inspección del control conjunto

print(control_potencial_funcional_fichas)

# Inspección de las rutas MetaCyc del invernadero
# de referencia

print(
  tablas_presentacion_fichas_informes$PROSUELO$AB__AB1$metacyc
)

# Inspección de los gremios funcionales

print(
  tablas_presentacion_fichas_informes$PROSUELO$AB__AB1$funguild_gremios
)

# 12.6.4.6. Tablas de identificación, manejo, textura,
# diversidad beta e integración multivariante

# Denominaciones de las variables de manejo

etiquetas_manejo_fichas <- c(
  Solarization_time = "Solarización",
  Crop_residues = "Restos de cultivo",
  Crop = "Cultivo",
  Sand_mulching = "Enarenado",
  Manure_or_compost = "Estiércol o compost",
  Where_Organic_fertilizers = "Localización del abonado orgánico",
  How_organic_fertilizers = "Aplicación de abonos orgánicos",
  Nanobubbles = "Nanoburbujas"
)

# Función de preparación de las tablas restantes

preparar_tablas_complementarias_ficha <- function(
    proyecto, id_invernadero) {
  
  ficha <- resultados_fichas_informes[[proyecto]][[id_invernadero]]
  
  # 1. Identificación y muestreo
  
  identificacion <- ficha$identificacion[, c(
    "Proyecto",
    "ID_invernadero",
    "Owner_id",
    "Greenhouse_id",
    "N_muestras",
    "Codigos_muestras",
    "Tipos_muestreo"
  )]
  
  # 2. Caracterización del manejo
  
  variables_manejo <- names(etiquetas_manejo_fichas)
  
  stopifnot(
    nrow(ficha$manejo) == 1,
    all(variables_manejo %in% names(ficha$manejo))
  )
  
  manejo <- data.frame(
    Variable = variables_manejo,
    
    Denominacion = unname(
      etiquetas_manejo_fichas[variables_manejo]
    ),
    
    Valor = vapply(
      variables_manejo,
      function(variable) {
        as.character(ficha$manejo[[variable]])
      },
      character(1)
    ),
    
    stringsAsFactors = FALSE
  )
  
  rownames(manejo) <- NULL
  
  # 3. Caracterización textural
  
  textura <- ficha$textura[, c(
    "N_muestras",
    "Clases_texturales"
  )]
  
  # 4. Diversidad beta
  
  diversidad_beta <- ficha$diversidad_beta[, c(
    "marcador",
    "PCoA1",
    "PCoA2",
    "Porcentaje_PCoA1",
    "Porcentaje_PCoA2",
    "Porcentaje_acumulado",
    "Etiqueta_PCoA1",
    "Etiqueta_PCoA2",
    "Origen_ordenacion"
  )]
  
  names(diversidad_beta)[
    names(diversidad_beta) == "marcador"
  ] <- "Marcador"
  
  diversidad_beta <- diversidad_beta[
    order(
      match(diversidad_beta$Marcador, c("16S", "ITS"))
    ),
    ,
    drop = FALSE
  ]
  
  rownames(diversidad_beta) <- NULL
  
  # 5. Integración multivariante
  
  integracion <- ficha$integracion[, c(
    "Grupo",
    "Silueta",
    "PCoA1",
    "PCoA2",
    "Distancia_media_proyecto",
    "Distancia_invernadero_proximo"
  )]
  
  # Validación de las tablas
  
  stopifnot(
    nrow(identificacion) == 1,
    nrow(manejo) == 8,
    nrow(textura) == 1,
    nrow(diversidad_beta) == 2,
    nrow(integracion) == 1,
    
    identificacion$ID_invernadero == id_invernadero,
    identificacion$Proyecto == proyecto,
    
    textura$N_muestras == identificacion$N_muestras,
    
    setequal(
      diversidad_beta$Marcador,
      c("16S", "ITS")
    ),
    
    all(is.finite(diversidad_beta$PCoA1)),
    all(is.finite(diversidad_beta$PCoA2)),
    
    all(is.finite(integracion$PCoA1)),
    all(is.finite(integracion$PCoA2))
  )
  
  return(
    list(
      identificacion = identificacion,
      manejo = manejo,
      textura = textura,
      diversidad_beta = diversidad_beta,
      integracion = integracion
    )
  )
}

# Incorporación de las tablas de presentación

for (proyecto in proyectos_informes) {
  
  ids <- registro_fichas_informes[[proyecto]]$ID_invernadero
  
  for (id_invernadero in ids) {
    
    tablas <- preparar_tablas_complementarias_ficha(
      proyecto,
      id_invernadero
    )
    
    for (nombre in names(tablas)) {
      
      tablas_presentacion_fichas_informes[[proyecto]][[id_invernadero]][[nombre]] <-
        tablas[[nombre]]
    }
  }
}

# Ordenación definitiva de los componentes
# de las fichas individualizadas

orden_componentes_fichas <- c(
  "identificacion",
  "manejo",
  "edafica",
  "textura",
  "diversidad_alfa",
  "diversidad_beta",
  "taxonomia",
  "arqueas",
  "picrust2_calidad",
  "picrust2_panel",
  "metacyc",
  "funguild_cobertura",
  "funguild_gremios",
  "integracion"
)

for (proyecto in proyectos_informes) {
  
  for (id_invernadero in names(
    tablas_presentacion_fichas_informes[[proyecto]]
  )) {
    
    ficha <- tablas_presentacion_fichas_informes[[proyecto]][[id_invernadero]]
    
    stopifnot(
      setequal(
        names(ficha),
        orden_componentes_fichas
      )
    )
    
    tablas_presentacion_fichas_informes[[proyecto]][[id_invernadero]] <-
      ficha[orden_componentes_fichas]
  }
}

# Validación conjunta de las tablas complementarias

control_tablas_complementarias_fichas <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    fichas <- tablas_presentacion_fichas_informes[[proyecto]]
    
    do.call(
      rbind,
      lapply(names(fichas), function(id_invernadero) {
        
        ficha <- fichas[[id_invernadero]]
        
        data.frame(
          Proyecto = proyecto,
          ID_invernadero = id_invernadero,
          N_identificacion = nrow(ficha$identificacion),
          N_variables_manejo = nrow(ficha$manejo),
          N_registros_textura = nrow(ficha$textura),
          N_registros_beta = nrow(ficha$diversidad_beta),
          N_registros_integracion = nrow(ficha$integracion),
          N_componentes = length(ficha)
        )
      })
    )
  })
)

rownames(control_tablas_complementarias_fichas) <- NULL

stopifnot(
  nrow(control_tablas_complementarias_fichas) == 23,
  all(control_tablas_complementarias_fichas$N_identificacion == 1),
  all(control_tablas_complementarias_fichas$N_variables_manejo == 8),
  all(control_tablas_complementarias_fichas$N_registros_textura == 1),
  all(control_tablas_complementarias_fichas$N_registros_beta == 2),
  all(control_tablas_complementarias_fichas$N_registros_integracion == 1),
  all(control_tablas_complementarias_fichas$N_componentes == 14)
)

# Inspección del control conjunto

print(control_tablas_complementarias_fichas)

# Inspección de las cinco tablas del invernadero
# de referencia

print(
  tablas_presentacion_fichas_informes$PROSUELO$AB__AB1[
    c(
      "identificacion",
      "manejo",
      "textura",
      "diversidad_beta",
      "integracion"
    )
  ]
)

# 12.6.5. Preparación de figuras individualizadas

# 12.6.5.1. Función auxiliar de exportación
# de figuras individualizadas

# Creación de los directorios individuales

carpetas_fichas_informes <- setNames(
  lapply(proyectos_informes, function(proyecto) {
    
    ids <- registro_fichas_informes[[proyecto]]$ID_invernadero
    
    setNames(
      lapply(ids, function(id_invernadero) {
        
        carpeta_ficha <- file.path(
          carpetas_informes[[proyecto]][["fichas"]],
          id_invernadero
        )
        
        carpeta_figuras <- file.path(
          carpeta_ficha,
          "figuras"
        )
        
        dir.create(
          carpeta_figuras,
          recursive = TRUE,
          showWarnings = FALSE
        )
        
        stopifnot(
          dir.exists(carpeta_ficha),
          dir.exists(carpeta_figuras)
        )
        
        return(
          c(
            general = carpeta_ficha,
            figuras = carpeta_figuras
          )
        )
      }),
      ids
    )
  }),
  proyectos_informes
)

# Función auxiliar de exportación de figuras

exportar_figura_ficha <- function(
    figura,
    proyecto,
    id_invernadero,
    nombre,
    ancho = 9,
    alto = 6) {
  
  stopifnot(
    proyecto %in% proyectos_informes,
    
    id_invernadero %in%
      names(carpetas_fichas_informes[[proyecto]])
  )
  
  carpeta <- carpetas_fichas_informes[[proyecto]][[id_invernadero]][["figuras"]]
  
  archivo <- file.path(
    carpeta,
    paste0(nombre, ".png")
  )
  
  ggplot2::ggsave(
    filename = archivo,
    plot = figura,
    width = ancho,
    height = alto,
    units = "in",
    dpi = 300,
    bg = "white"
  )
  
  stopifnot(
    file.exists(archivo),
    file.info(archivo)$size > 0
  )
  
  invisible(archivo)
}

# Validación de los directorios individuales

control_carpetas_fichas <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    carpetas <- carpetas_fichas_informes[[proyecto]]
    
    do.call(
      rbind,
      lapply(names(carpetas), function(id_invernadero) {
        
        data.frame(
          Proyecto = proyecto,
          ID_invernadero = id_invernadero,
          
          Directorio_ficha = unname(
            carpetas[[id_invernadero]][["general"]]
          ),
          
          Directorio_figuras = unname(
            carpetas[[id_invernadero]][["figuras"]]
          ),
          
          Directorios_creados = all(
            dir.exists(carpetas[[id_invernadero]])
          )
        )
      })
    )
  })
)

rownames(control_carpetas_fichas) <- NULL

stopifnot(
  nrow(control_carpetas_fichas) == 23,
  all(control_carpetas_fichas$Directorios_creados),
  !anyDuplicated(control_carpetas_fichas$Directorio_ficha),
  !anyDuplicated(control_carpetas_fichas$Directorio_figuras)
)

print(control_carpetas_fichas)

# 12.6.5.2. Figuras individualizadas de diversidad beta

# Función de generación de figuras individuales

generar_figura_beta_ficha <- function(
    proyecto, id_invernadero, marcador) {
  
  # Recuperación de la ordenación existente
  
  tabla <- tablas_beta_informes[[proyecto]]
  
  tabla <- tabla[
    tabla$marcador == marcador,
    ,
    drop = FALSE
  ]
  
  # Identificación del invernadero de interés
  
  seleccionado <- tabla[
    tabla$ID_invernadero == id_invernadero,
    ,
    drop = FALSE
  ]
  
  referencia <- tabla[
    tabla$ID_invernadero != id_invernadero,
    ,
    drop = FALSE
  ]
  
  # Validación
  
  stopifnot(
    nrow(seleccionado) == 1,
    
    nrow(tabla) ==
      nrow(registro_fichas_informes[[proyecto]]),
    
    all(is.finite(tabla$PCoA1)),
    all(is.finite(tabla$PCoA2)),
    
    length(unique(tabla$Etiqueta_PCoA1)) == 1,
    length(unique(tabla$Etiqueta_PCoA2)) == 1
  )
  
  # Construcción de la figura
  
  figura <- ggplot2::ggplot(
    tabla,
    ggplot2::aes(x = PCoA1, y = PCoA2)
  ) +
    
    ggplot2::geom_hline(
      yintercept = 0,
      linetype = "dashed",
      colour = "grey80"
    ) +
    
    ggplot2::geom_vline(
      xintercept = 0,
      linetype = "dashed",
      colour = "grey80"
    ) +
    
    # Invernaderos de referencia
    
    ggplot2::geom_point(
      data = referencia,
      ggplot2::aes(colour = "Otros invernaderos"),
      size = 3,
      alpha = 0.8
    ) +
    
    # Invernadero individual
    
    ggplot2::geom_point(
      data = seleccionado,
      ggplot2::aes(colour = "Invernadero evaluado"),
      size = 4.5
    ) +
    
    ggplot2::scale_colour_manual(
      name = NULL,
      values = c(
        "Invernadero evaluado" = "#4682B4",
        "Otros invernaderos" = "#BDBDBD"
      ),
      breaks = c(
        "Invernadero evaluado",
        "Otros invernaderos"
      )
    ) +
    
    ggplot2::coord_equal() +
    
    ggplot2::labs(
      title = paste(
        "Diversidad beta:", marcador
      ),
      
      subtitle = paste(
        proyecto, "|", id_invernadero
      ),
      
      x = unique(tabla$Etiqueta_PCoA1),
      y = unique(tabla$Etiqueta_PCoA2),
      
      caption = paste(
        "Ordenación PCoA global del TFM (Bray-Curtis).",
        "\nSe muestran únicamente los invernaderos",
        "del proyecto correspondiente."
      )
    ) +
    
    ggplot2::theme_bw(base_size = 11) +
    
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold"
      ),
      
      legend.position = "bottom",
      
      panel.grid.minor = ggplot2::element_blank(),
      
      plot.caption = ggplot2::element_text(
        hjust = 0,
        size = 9
      )
    )
  
  return(figura)
}

# Generación y exportación de las figuras

figuras_beta_fichas_informes <- setNames(
  lapply(proyectos_informes, function(proyecto) {
    
    ids <- registro_fichas_informes[[proyecto]]$ID_invernadero
    
    setNames(
      lapply(ids, function(id_invernadero) {
        
        marcadores <- c("16S", "ITS")
        
        setNames(
          lapply(marcadores, function(marcador) {
            
            figura <- generar_figura_beta_ficha(
              proyecto,
              id_invernadero,
              marcador
            )
            
            exportar_figura_ficha(
              figura = figura,
              proyecto = proyecto,
              id_invernadero = id_invernadero,
              nombre = paste0(
                "diversidad_beta_", marcador
              ),
              ancho = 8,
              alto = 6
            )
            
            return(figura)
          }),
          marcadores
        )
      }),
      ids
    )
  }),
  proyectos_informes
)

# Validación de las figuras exportadas

control_beta_fichas <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    ids <- registro_fichas_informes[[proyecto]]$ID_invernadero
    
    do.call(
      rbind,
      lapply(ids, function(id_invernadero) {
        
        carpeta <- carpetas_fichas_informes[[proyecto]][[id_invernadero]][["figuras"]]
        
        archivos <- file.path(
          carpeta,
          c(
            "diversidad_beta_16S.png",
            "diversidad_beta_ITS.png"
          )
        )
        
        data.frame(
          Proyecto = proyecto,
          ID_invernadero = id_invernadero,
          Figura_16S = file.exists(archivos[1]),
          Figura_ITS = file.exists(archivos[2]),
          N_figuras = sum(file.exists(archivos)),
          Archivos_validos = all(
            file.exists(archivos) &
              file.info(archivos)$size > 0
          )
        )
      })
    )
  })
)

rownames(control_beta_fichas) <- NULL

stopifnot(
  nrow(control_beta_fichas) == 23,
  all(control_beta_fichas$Figura_16S),
  all(control_beta_fichas$Figura_ITS),
  all(control_beta_fichas$Archivos_validos),
  sum(control_beta_fichas$N_figuras) == 46
)

print(control_beta_fichas)

# Inspección visual del invernadero de referencia

print(
  figuras_beta_fichas_informes$PROSUELO$AB__AB1$`16S`
)

print(
  figuras_beta_fichas_informes$PROSUELO$AB__AB1$ITS
)

# 12.6.5.3. Figuras individualizadas de composición taxonómica

# Denominaciones de los perfiles taxonómicos

etiquetas_taxonomia_fichas <- c(
  filo_16s = "Filos (16S)",
  familia_16s = "Familias (16S)",
  filo_its = "Filos (ITS)",
  familia_its = "Familias (ITS)"
)

# Función de generación de figuras taxonómicas

generar_figura_taxonomia_ficha <- function(
    proyecto, id_invernadero, fuente) {
  
  tabla <- tablas_presentacion_fichas_informes[[proyecto]][[id_invernadero]]$taxonomia[[fuente]]
  
  # Validación de los datos
  
  stopifnot(
    fuente %in% names(etiquetas_taxonomia_fichas),
    nrow(tabla) > 0,
    !anyDuplicated(tabla$Taxon),
    all(is.finite(tabla$Abundancia_invernadero_pct)),
    all(is.finite(tabla$Mediana_proyecto_pct)),
    all(is.finite(tabla$Q1_proyecto_pct)),
    all(is.finite(tabla$Q3_proyecto_pct)),
    all(tabla$Q1_proyecto_pct <= tabla$Mediana_proyecto_pct),
    all(tabla$Mediana_proyecto_pct <= tabla$Q3_proyecto_pct)
  )
  
  # Ordenación por abundancia individual
  
  tabla <- tabla[
    order(
      -tabla$Abundancia_invernadero_pct,
      tabla$Taxon
    ),
    ,
    drop = FALSE
  ]
  
  # Adaptación de las etiquetas para facilitar la lectura
  
  tabla$Taxon_representacion <- gsub(
    "_",
    " ",
    tabla$Taxon,
    fixed = TRUE
  )
  
  tabla$Taxon_representacion <- vapply(
    tabla$Taxon_representacion,
    function(x) {
      paste(strwrap(x, width = 42), collapse = "\n")
    },
    character(1)
  )
  
  stopifnot(
    !anyDuplicated(tabla$Taxon_representacion)
  )
  
  tabla$Taxon_representacion <- factor(
    tabla$Taxon_representacion,
    levels = rev(tabla$Taxon_representacion)
  )
  
  # Construcción de la figura
  
  figura <- ggplot2::ggplot(
    tabla,
    ggplot2::aes(y = Taxon_representacion)
  ) +
    
    # Abundancia relativa del invernadero
    
    ggplot2::geom_col(
      ggplot2::aes(
        x = Abundancia_invernadero_pct,
        fill = "Invernadero evaluado"
      ),
      width = 0.6,
      orientation = "y"
    ) +
    
    # Intervalo intercuartílico del proyecto
    
    ggplot2::geom_segment(
      ggplot2::aes(
        x = Q1_proyecto_pct,
        xend = Q3_proyecto_pct,
        yend = Taxon_representacion,
        colour = "Intervalo intercuartílico"
      ),
      linewidth = 1.2
    ) +
    
    # Mediana del proyecto
    
    ggplot2::geom_point(
      ggplot2::aes(
        x = Mediana_proyecto_pct,
        colour = "Mediana del proyecto"
      ),
      shape = 18,
      size = 3.5
    ) +
    
    ggplot2::scale_fill_manual(
      name = NULL,
      values = c(
        "Invernadero evaluado" = "#4682B4"
      )
    ) +
    
    ggplot2::scale_colour_manual(
      name = NULL,
      values = c(
        "Intervalo intercuartílico" = "#404040",
        "Mediana del proyecto" = "#D49A46"
      ),
      breaks = c(
        "Mediana del proyecto",
        "Intervalo intercuartílico"
      )
    ) +
    
    ggplot2::scale_x_continuous(
      limits = c(0, NA),
      expand = ggplot2::expansion(
        mult = c(0, 0.08)
      )
    ) +
    
    ggplot2::labs(
      title = paste(
        "Composición taxonómica:",
        etiquetas_taxonomia_fichas[[fuente]]
      ),
      
      subtitle = paste(
        proyecto, "|", id_invernadero
      ),
      
      x = "Abundancia relativa (%)",
      y = NULL,
      
      caption = paste(
        "Categorías predominantes del invernadero.",
        "\nReferencias calculadas sobre los invernaderos",
        "del mismo proyecto."
      )
    ) +
    
    ggplot2::theme_bw(base_size = 11) +
    
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold"
      ),
      
      axis.text.y = ggplot2::element_text(
        size = 10
      ),
      
      legend.position = "bottom",
      
      legend.box = "vertical",
      
      panel.grid.major.y = ggplot2::element_blank(),
      
      panel.grid.minor = ggplot2::element_blank(),
      
      plot.caption = ggplot2::element_text(
        hjust = 0,
        size = 9
      )
    )
  
  return(figura)
}

# Generación y exportación de las figuras

figuras_taxonomia_fichas_informes <- setNames(
  lapply(proyectos_informes, function(proyecto) {
    
    ids <- registro_fichas_informes[[proyecto]]$ID_invernadero
    
    setNames(
      lapply(ids, function(id_invernadero) {
        
        setNames(
          lapply(
            fuentes_taxonomicas_informes,
            function(fuente) {
              
              figura <- generar_figura_taxonomia_ficha(
                proyecto,
                id_invernadero,
                fuente
              )
              
              alto <- if (startsWith(fuente, "filo_")) {
                5.5
              } else {
                8
              }
              
              exportar_figura_ficha(
                figura = figura,
                proyecto = proyecto,
                id_invernadero = id_invernadero,
                nombre = paste0(
                  "composicion_", fuente
                ),
                ancho = 11,
                alto = alto
              )
              
              return(figura)
            }
          ),
          fuentes_taxonomicas_informes
        )
      }),
      ids
    )
  }),
  proyectos_informes
)

# Validación de las figuras exportadas

control_taxonomia_figuras_fichas <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    ids <- registro_fichas_informes[[proyecto]]$ID_invernadero
    
    do.call(
      rbind,
      lapply(ids, function(id_invernadero) {
        
        carpeta <- carpetas_fichas_informes[[proyecto]][[id_invernadero]][["figuras"]]
        
        archivos <- file.path(
          carpeta,
          paste0(
            "composicion_",
            fuentes_taxonomicas_informes,
            ".png"
          )
        )
        
        data.frame(
          Proyecto = proyecto,
          ID_invernadero = id_invernadero,
          N_figuras = sum(file.exists(archivos)),
          
          Archivos_validos = all(
            file.exists(archivos) &
              file.info(archivos)$size > 0
          )
        )
      })
    )
  })
)

rownames(control_taxonomia_figuras_fichas) <- NULL

stopifnot(
  nrow(control_taxonomia_figuras_fichas) == 23,
  all(control_taxonomia_figuras_fichas$N_figuras == 4),
  all(control_taxonomia_figuras_fichas$Archivos_validos),
  sum(control_taxonomia_figuras_fichas$N_figuras) == 92
)

print(control_taxonomia_figuras_fichas)

# Inspección visual del invernadero de referencia

for (fuente in fuentes_taxonomicas_informes) {
  
  print(
    figuras_taxonomia_fichas_informes$PROSUELO$AB__AB1[[fuente]]
  )
}

# 12.6.5.4. Figuras individualizadas del panel biogeoquímico

# Función de generación de figuras individuales por ciclo

generar_figura_panel_ficha <- function(
    proyecto, id_invernadero, ciclo_seleccionado) {
  
  # Recuperación de las tablas de presentación existentes
  
  tabla <- tablas_presentacion_fichas_informes[[proyecto]][[id_invernadero]]$picrust2_panel[[ciclo_seleccionado]]
  
  # Validación de los datos
  
  stopifnot(
    ciclo_seleccionado %in% names(ciclos_panel_informes),
    nrow(tabla) > 0,
    all(tabla$ciclo == ciclo_seleccionado),
    all(tabla$perfil %in% c("pathways", "EC", "KO")),
    !anyNA(tabla$Posicion_relativa)
  )
  
  # Identificación de las funciones
  
  tabla$Funcion_ID <- paste(
    tabla$perfil,
    tabla$funcion,
    sep = "__"
  )
  
  stopifnot(
    !anyDuplicated(tabla$Funcion_ID)
  )
  
  # Preparación de las anotaciones descriptivas
  
  tabla$Anotacion <- trimws(
    as.character(tabla$descripcion)
  )
  
  sin_anotacion <- is.na(tabla$Anotacion) |
    tabla$Anotacion == ""
  
  tabla$Anotacion[sin_anotacion] <-
    tabla$funcion[sin_anotacion]
  
  # Diferenciación de anotaciones duplicadas
  
  duplicadas <- duplicated(tabla$Anotacion) |
    duplicated(tabla$Anotacion, fromLast = TRUE)
  
  tabla$Anotacion[duplicadas] <- paste0(
    tabla$Anotacion[duplicadas],
    " (",
    tabla$funcion[duplicadas],
    ")"
  )
  
  # Adaptación de las etiquetas
  
  tabla$Anotacion <- vapply(
    tabla$Anotacion,
    function(x) {
      paste(
        strwrap(x, width = 65),
        collapse = "\n"
      )
    },
    character(1)
  )
  
  # Ordenación de los perfiles funcionales
  
  tabla$Perfil_representacion <- factor(
    tabla$perfil,
    levels = c("pathways", "EC", "KO"),
    labels = c(
      "Rutas metabólicas",
      "Enzimas (EC)",
      "Ortólogos (KO)"
    )
  )
  
  tabla <- tabla[
    order(
      tabla$Perfil_representacion,
      tabla$Anotacion,
      tabla$funcion
    ),
    ,
    drop = FALSE
  ]
  
  etiquetas_funciones <- setNames(
    tabla$Anotacion,
    tabla$Funcion_ID
  )
  
  tabla$Funcion_ID <- factor(
    tabla$Funcion_ID,
    levels = rev(tabla$Funcion_ID)
  )
  
  # Contextualización respecto al proyecto
  
  tabla$Posicion_representacion <- factor(
    tabla$Posicion_relativa,
    levels = c(
      "Por debajo de Q1",
      "Dentro del intervalo intercuartilico",
      "Por encima de Q3",
      "No detectada en el proyecto"
    ),
    labels = c(
      "Por debajo de Q1",
      "Dentro del intervalo intercuartílico",
      "Por encima de Q3",
      "No detectada en el proyecto"
    )
  )
  
  stopifnot(
    !anyNA(tabla$Posicion_representacion)
  )
  
  # Identificación de la columna individual
  
  tabla$Invernadero <- id_invernadero
  
  # Construcción de la figura
  
  figura <- ggplot2::ggplot(
    tabla,
    ggplot2::aes(
      x = Invernadero,
      y = Funcion_ID,
      fill = Posicion_representacion
    )
  ) +
    
    ggplot2::geom_tile(
      colour = "white",
      linewidth = 0.4,
      width = 0.85,
      height = 0.95
    ) +
    
    ggplot2::facet_grid(
      Perfil_representacion ~ .,
      scales = "free_y",
      space = "free_y"
    ) +
    
    ggplot2::scale_y_discrete(
      labels = etiquetas_funciones,
      expand = ggplot2::expansion(add = 0.5)
    ) +
    
    ggplot2::scale_fill_manual(
      name = NULL,
      values = c(
        "Por debajo de Q1" = "#D49A46",
        "Dentro del intervalo intercuartílico" = "#D9D9D9",
        "Por encima de Q3" = "#4682B4",
        "No detectada en el proyecto" = "#404040"
      ),
      drop = FALSE
    ) +
    
    ggplot2::guides(
      fill = ggplot2::guide_legend(
        ncol = 2,
        byrow = TRUE
      )
    ) +
    
    ggplot2::labs(
      title = paste0(
        "Potencial funcional predicho: ",
        ciclos_panel_informes[[ciclo_seleccionado]]
      ),
      
      subtitle = paste(
        proyecto, "|", id_invernadero
      ),
      
      x = NULL,
      y = NULL,
      
      caption = paste(
        "Predicción funcional mediante PICRUSt2.",
        "\nContextualización respecto al mismo proyecto.",
        "\nNo representa actividad metabólica medida."
      )
    ) +
    
    ggplot2::theme_bw(base_size = 11) +
    
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold"
      ),
      
      axis.text.y = ggplot2::element_text(
        size = 9,
        colour = "black"
      ),
      
      axis.text.x = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      
      panel.grid = ggplot2::element_blank(),
      
      strip.background = ggplot2::element_rect(
        fill = "grey95"
      ),
      
      strip.text.y = ggplot2::element_text(
        face = "bold",
        size = 10
      ),
      
      legend.position = "bottom",
      
      legend.text = ggplot2::element_text(
        size = 9
      ),
      
      plot.caption = ggplot2::element_text(
        hjust = 0,
        size = 9
      )
    )
  
  # Ajuste de la altura según el número de funciones
  # y la longitud de las anotaciones
  
  numero_lineas <- vapply(
    strsplit(tabla$Anotacion, "\n", fixed = TRUE),
    length,
    integer(1)
  )
  
  altura_figura <- max(
    8,
    3 + nrow(tabla) *
      max(0.28, 0.15 * max(numero_lineas) + 0.08)
  )
  
  attr(figura, "altura_exportacion") <- altura_figura
  
  return(figura)
}

# Generación y exportación de las figuras

figuras_panel_fichas_informes <- setNames(
  lapply(proyectos_informes, function(proyecto) {
    
    ids <- registro_fichas_informes[[proyecto]]$ID_invernadero
    
    setNames(
      lapply(ids, function(id_invernadero) {
        
        setNames(
          lapply(
            names(ciclos_panel_informes),
            function(ciclo_seleccionado) {
              
              figura <- generar_figura_panel_ficha(
                proyecto,
                id_invernadero,
                ciclo_seleccionado
              )
              
              exportar_figura_ficha(
                figura = figura,
                proyecto = proyecto,
                id_invernadero = id_invernadero,
                
                nombre = paste0(
                  "picrust2_panel_",
                  ciclo_seleccionado
                ),
                
                ancho = 10,
                
                alto = attr(
                  figura,
                  "altura_exportacion"
                )
              )
              
              return(figura)
            }
          ),
          names(ciclos_panel_informes)
        )
      }),
      ids
    )
  }),
  proyectos_informes
)

# Validación de las figuras exportadas

control_panel_figuras_fichas <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    ids <- registro_fichas_informes[[proyecto]]$ID_invernadero
    
    do.call(
      rbind,
      lapply(ids, function(id_invernadero) {
        
        carpeta <- carpetas_fichas_informes[[proyecto]][[id_invernadero]][["figuras"]]
        
        archivos <- file.path(
          carpeta,
          paste0(
            "picrust2_panel_",
            names(ciclos_panel_informes),
            ".png"
          )
        )
        
        data.frame(
          Proyecto = proyecto,
          ID_invernadero = id_invernadero,
          
          Figura_C = file.exists(archivos[1]),
          Figura_N = file.exists(archivos[2]),
          Figura_P = file.exists(archivos[3]),
          Figura_S = file.exists(archivos[4]),
          
          N_figuras = sum(file.exists(archivos)),
          
          Archivos_validos = all(
            file.exists(archivos) &
              file.info(archivos)$size > 0
          )
        )
      })
    )
  })
)

rownames(control_panel_figuras_fichas) <- NULL

stopifnot(
  nrow(control_panel_figuras_fichas) == 23,
  all(control_panel_figuras_fichas$N_figuras == 4),
  all(control_panel_figuras_fichas$Archivos_validos),
  sum(control_panel_figuras_fichas$N_figuras) == 92
)

print(control_panel_figuras_fichas)

# Inspección visual del invernadero de referencia

for (ciclo_seleccionado in names(ciclos_panel_informes)) {
  
  print(
    figuras_panel_fichas_informes$PROSUELO$AB__AB1[[ciclo_seleccionado]]
  )
}

# 12.6.5.5. Figuras individualizadas de los gremios
# funcionales FUNGuild

# Función de generación de figuras individuales

generar_figura_funguild_ficha <- function(
    proyecto, id_invernadero) {
  
  # Recuperación de las tablas de presentación
  
  tabla <- tablas_presentacion_fichas_informes[[proyecto]][[id_invernadero]]$funguild_gremios
  
  # Validación de los datos
  
  stopifnot(
    nrow(tabla) == 10,
    !anyDuplicated(tabla$Gremio),
    all(is.finite(tabla$Abundancia_invernadero_pct)),
    all(is.finite(tabla$Media_proyecto)),
    all(is.finite(tabla$Mediana_proyecto)),
    all(is.finite(tabla$Q1_proyecto)),
    all(is.finite(tabla$Q3_proyecto)),
    all(tabla$Abundancia_invernadero_pct >= 0),
    all(tabla$Q1_proyecto <= tabla$Mediana_proyecto),
    all(tabla$Mediana_proyecto <= tabla$Q3_proyecto)
  )
  
  # Ordenación según la abundancia media del proyecto
  
  tabla <- tabla[
    order(
      -tabla$Media_proyecto,
      tabla$Gremio
    ),
    ,
    drop = FALSE
  ]
  
  # Adaptación de las etiquetas de los gremios
  
  tabla$Gremio_representacion <- vapply(
    as.character(tabla$Gremio),
    function(x) {
      paste(
        strwrap(x, width = 45),
        collapse = "\n"
      )
    },
    character(1)
  )
  
  stopifnot(
    !anyDuplicated(tabla$Gremio_representacion)
  )
  
  tabla$Gremio_representacion <- factor(
    tabla$Gremio_representacion,
    levels = rev(tabla$Gremio_representacion)
  )
  
  # Construcción de la figura
  
  figura <- ggplot2::ggplot(
    tabla,
    ggplot2::aes(y = Gremio_representacion)
  ) +
    
    # Abundancia relativa del invernadero
    
    ggplot2::geom_col(
      ggplot2::aes(
        x = Abundancia_invernadero_pct,
        fill = "Invernadero evaluado"
      ),
      width = 0.6,
      orientation = "y"
    ) +
    
    # Intervalo intercuartílico del proyecto
    
    ggplot2::geom_segment(
      ggplot2::aes(
        x = Q1_proyecto,
        xend = Q3_proyecto,
        yend = Gremio_representacion,
        colour = "Intervalo intercuartílico"
      ),
      linewidth = 1.2
    ) +
    
    # Mediana del proyecto
    
    ggplot2::geom_point(
      ggplot2::aes(
        x = Mediana_proyecto,
        colour = "Mediana del proyecto"
      ),
      shape = 18,
      size = 3.5
    ) +
    
    ggplot2::scale_fill_manual(
      name = NULL,
      values = c(
        "Invernadero evaluado" = "#4682B4"
      )
    ) +
    
    ggplot2::scale_colour_manual(
      name = NULL,
      values = c(
        "Intervalo intercuartílico" = "#404040",
        "Mediana del proyecto" = "#D49A46"
      ),
      breaks = c(
        "Mediana del proyecto",
        "Intervalo intercuartílico"
      )
    ) +
    
    ggplot2::scale_x_continuous(
      limits = c(0, 100),
      breaks = seq(0, 100, by = 20),
      expand = ggplot2::expansion(
        mult = c(0, 0.02)
      )
    ) +
    
    ggplot2::labs(
      title = "Gremios funcionales fúngicos",
      
      subtitle = paste(
        proyecto, "|", id_invernadero
      ),
      
      x = "Abundancia relativa (%)",
      y = NULL,
      
      caption = paste(
        "Diez gremios predominantes del proyecto.",
        "\nAbundancias relativas respecto a las lecturas",
        "con asignación funcional principal.",
        "\nAsignación funcional inferida mediante FUNGuild."
      )
    ) +
    
    ggplot2::theme_bw(base_size = 11) +
    
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold"
      ),
      
      axis.text.y = ggplot2::element_text(
        size = 10
      ),
      
      legend.position = "bottom",
      
      legend.box = "vertical",
      
      panel.grid.major.y = ggplot2::element_blank(),
      
      panel.grid.minor = ggplot2::element_blank(),
      
      plot.caption = ggplot2::element_text(
        hjust = 0,
        size = 9
      )
    )
  
  return(figura)
}

# Generación y exportación de las figuras

figuras_funguild_fichas_informes <- setNames(
  lapply(proyectos_informes, function(proyecto) {
    
    ids <- registro_fichas_informes[[proyecto]]$ID_invernadero
    
    setNames(
      lapply(ids, function(id_invernadero) {
        
        figura <- generar_figura_funguild_ficha(
          proyecto,
          id_invernadero
        )
        
        exportar_figura_ficha(
          figura = figura,
          proyecto = proyecto,
          id_invernadero = id_invernadero,
          nombre = "funguild_gremios_funcionales",
          ancho = 12,
          alto = 9
        )
        
        return(figura)
      }),
      ids
    )
  }),
  proyectos_informes
)

# Validación de las figuras exportadas

control_funguild_figuras_fichas <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    ids <- registro_fichas_informes[[proyecto]]$ID_invernadero
    
    do.call(
      rbind,
      lapply(ids, function(id_invernadero) {
        
        carpeta <- carpetas_fichas_informes[[proyecto]][[id_invernadero]][["figuras"]]
        
        archivo <- file.path(
          carpeta,
          "funguild_gremios_funcionales.png"
        )
        
        data.frame(
          Proyecto = proyecto,
          ID_invernadero = id_invernadero,
          
          Figura_FUNGuild = file.exists(archivo),
          
          Archivo_valido = (
            file.exists(archivo) &
              file.info(archivo)$size > 0
          )
        )
      })
    )
  })
)

rownames(control_funguild_figuras_fichas) <- NULL

stopifnot(
  nrow(control_funguild_figuras_fichas) == 23,
  all(control_funguild_figuras_fichas$Figura_FUNGuild),
  all(control_funguild_figuras_fichas$Archivo_valido)
)

print(control_funguild_figuras_fichas)

# Inspección visual de un invernadero de cada proyecto

print(
  figuras_funguild_fichas_informes$PROSUELO$AB__AB1
)

print(
  figuras_funguild_fichas_informes$FIGURA$FAO__FAO1
)

# 12.6.5.6. Figuras individualizadas de integración multivariante

# Función de generación de figuras individuales

generar_figura_integracion_ficha <- function(
    proyecto, id_invernadero) {
  
  # Recuperación de los resultados existentes
  
  tabla <- tablas_integracion_informes[[proyecto]]$individual
  
  # Identificación del invernadero evaluado
  
  seleccionado <- tabla[
    tabla$ID_invernadero == id_invernadero,
    ,
    drop = FALSE
  ]
  
  referencia <- tabla[
    tabla$ID_invernadero != id_invernadero,
    ,
    drop = FALSE
  ]
  
  # Validación de los datos
  
  stopifnot(
    nrow(seleccionado) == 1,
    
    nrow(tabla) ==
      nrow(registro_fichas_informes[[proyecto]]),
    
    !anyDuplicated(tabla$ID_invernadero),
    
    all(is.finite(tabla$PCoA1)),
    all(is.finite(tabla$PCoA2)),
    
    !anyNA(tabla$Grupo)
  )
  
  # Construcción de la figura
  
  figura <- ggplot2::ggplot(
    tabla,
    ggplot2::aes(x = PCoA1, y = PCoA2)
  ) +
    
    ggplot2::geom_hline(
      yintercept = 0,
      linetype = "dashed",
      colour = "grey80"
    ) +
    
    ggplot2::geom_vline(
      xintercept = 0,
      linetype = "dashed",
      colour = "grey80"
    ) +
    
    # Invernaderos de referencia
    
    ggplot2::geom_point(
      data = referencia,
      ggplot2::aes(
        colour = "Otros invernaderos"
      ),
      size = 3,
      alpha = 0.8
    ) +
    
    # Invernadero evaluado
    
    ggplot2::geom_point(
      data = seleccionado,
      ggplot2::aes(
        colour = "Invernadero evaluado"
      ),
      size = 4.5
    ) +
    
    ggplot2::scale_colour_manual(
      name = NULL,
      
      values = c(
        "Invernadero evaluado" = "#4682B4",
        "Otros invernaderos" = "#BDBDBD"
      ),
      
      breaks = c(
        "Invernadero evaluado",
        "Otros invernaderos"
      )
    ) +
    
    ggplot2::coord_equal() +
    
    ggplot2::labs(
      title = "Integración multivariante",
      
      subtitle = paste(
        proyecto,
        "|",
        id_invernadero,
        "| Grupo",
        seleccionado$Grupo
      ),
      
      x = "PCoA1",
      y = "PCoA2",
      
      caption = paste(
        "Ordenación multivariante global del TFM.",
        "\nSe muestran únicamente los invernaderos",
        "del proyecto correspondiente.",
        "\nLa proximidad representa similitud multivariante",
        "en los ejes mostrados, no calidad del suelo."
      )
    ) +
    
    ggplot2::theme_bw(base_size = 11) +
    
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold"
      ),
      
      legend.position = "bottom",
      
      panel.grid.minor = ggplot2::element_blank(),
      
      plot.caption = ggplot2::element_text(
        hjust = 0,
        size = 9
      )
    )
  
  return(figura)
}

# Generación y exportación de las figuras

figuras_integracion_fichas_informes <- setNames(
  lapply(proyectos_informes, function(proyecto) {
    
    ids <- registro_fichas_informes[[proyecto]]$ID_invernadero
    
    setNames(
      lapply(ids, function(id_invernadero) {
        
        figura <- generar_figura_integracion_ficha(
          proyecto,
          id_invernadero
        )
        
        exportar_figura_ficha(
          figura = figura,
          proyecto = proyecto,
          id_invernadero = id_invernadero,
          nombre = "integracion_multivariante",
          ancho = 8,
          alto = 6
        )
        
        return(figura)
      }),
      ids
    )
  }),
  proyectos_informes
)

# Validación de las figuras exportadas

control_integracion_figuras_fichas <- do.call(
  rbind,
  lapply(proyectos_informes, function(proyecto) {
    
    ids <- registro_fichas_informes[[proyecto]]$ID_invernadero
    
    do.call(
      rbind,
      lapply(ids, function(id_invernadero) {
        
        carpeta <- carpetas_fichas_informes[[proyecto]][[id_invernadero]][["figuras"]]
        
        archivo <- file.path(
          carpeta,
          "integracion_multivariante.png"
        )
        
        data.frame(
          Proyecto = proyecto,
          ID_invernadero = id_invernadero,
          
          Figura_integracion = file.exists(archivo),
          
          Archivo_valido = (
            file.exists(archivo) &
              file.info(archivo)$size > 0
          )
        )
      })
    )
  })
)

rownames(control_integracion_figuras_fichas) <- NULL

stopifnot(
  nrow(control_integracion_figuras_fichas) == 23,
  all(control_integracion_figuras_fichas$Figura_integracion),
  all(control_integracion_figuras_fichas$Archivo_valido)
)

print(control_integracion_figuras_fichas)

# Inspección visual de un invernadero de cada proyecto

print(
  figuras_integracion_fichas_informes$PROSUELO$AB__AB1
)

print(
  figuras_integracion_fichas_informes$FIGURA$FAO__FAO1
)

# 12.6.6. Construcción de la plantilla de las fichas
# individualizadas

# 12.6.6.1. Definición del formato y estructura definitiva

# Formatos de entrega: Word (.docx) y PDF (.pdf)
# Plantilla común parametrizada mediante R Markdown
# Documento Word como versión editable de trabajo
# Documento PDF como versión definitiva de entrega


# ============================================================
# 12.6.6.2. Preparación y validación del entorno de generación
#           de documentos
# ============================================================

# Paquetes necesarios para la generación de documentos Word

paquetes_documentos_informes <- c(
  "rmarkdown",
  "knitr",
  "flextable",
  "officer"
)

# Comprobación de disponibilidad y versiones

control_paquetes_documentos <- data.frame(
  Paquete = paquetes_documentos_informes,
  
  Disponible = vapply(
    paquetes_documentos_informes,
    requireNamespace,
    logical(1),
    quietly = TRUE
  ),
  
  Version = vapply(
    paquetes_documentos_informes,
    function(paquete) {
      
      if (requireNamespace(paquete, quietly = TRUE)) {
        return(
          as.character(
            utils::packageVersion(paquete)
          )
        )
      }
      
      return(NA_character_)
    },
    character(1)
  ),
  
  row.names = NULL
)

print(control_paquetes_documentos)

# Identificación de paquetes pendientes

paquetes_pendientes_documentos <-
  control_paquetes_documentos$Paquete[
    !control_paquetes_documentos$Disponible
  ]

if (length(paquetes_pendientes_documentos) > 0) {
  
  stop(
    paste(
      "Faltan los siguientes paquetes:",
      paste(
        paquetes_pendientes_documentos,
        collapse = ", "
      )
    )
  )
}

# Comprobación de Pandoc

pandoc_disponible_informes <-
  rmarkdown::pandoc_available()

version_pandoc_informes <- if (
  pandoc_disponible_informes
) {
  as.character(rmarkdown::pandoc_version())
} else {
  NA_character_
}

# Identificación del sistema operativo

sistema_operativo_informes <- unname(
  Sys.info()[["sysname"]]
)

# Localización de LibreOffice

ruta_libreoffice_informes <- unname(
  Sys.which("libreoffice")
)

# Función auxiliar para ejecutar LibreOffice
# En Linux se excluyen las variables de entorno que
# interfieren con la carga de sus bibliotecas desde RStudio.
# La modificación afecta únicamente al proceso ejecutado.

ejecutar_libreoffice_informes <- function(argumentos) {
  
  if (!nzchar(ruta_libreoffice_informes)) {
    stop("LibreOffice no está disponible en el PATH.")
  }
  
  if (sistema_operativo_informes == "Linux") {
    
    salida <- system2(
      "env",
      args = c(
        "-u", "LD_LIBRARY_PATH",
        "-u", "LD_PRELOAD",
        shQuote(ruta_libreoffice_informes),
        argumentos
      ),
      stdout = TRUE,
      stderr = TRUE
    )
    
  } else {
    
    salida <- system2(
      ruta_libreoffice_informes,
      args = argumentos,
      stdout = TRUE,
      stderr = TRUE
    )
    
  }
  
  estado <- attr(salida, "status")
  
  if (!is.null(estado) && estado != 0) {
    
    stop(
      paste(
        "Error durante la ejecución de LibreOffice:",
        paste(salida, collapse = "\n")
      )
    )
    
  }
  
  return(salida)
}

# Comprobación efectiva del funcionamiento de LibreOffice

libreoffice_disponible_informes <- FALSE

version_libreoffice_informes <- NA_character_

if (nzchar(ruta_libreoffice_informes)) {
  
  comprobacion_libreoffice <- tryCatch(
    ejecutar_libreoffice_informes("--version"),
    error = function(e) {
      message(conditionMessage(e))
      return(character(0))
    }
  )
  
  linea_version_libreoffice <- grep(
    "^LibreOffice",
    comprobacion_libreoffice,
    value = TRUE
  )
  
  if (length(linea_version_libreoffice) > 0) {
    
    libreoffice_disponible_informes <- TRUE
    
    version_libreoffice_informes <-
      linea_version_libreoffice[1]
    
  }
}

# Registro de las herramientas externas

control_herramientas_documentos <- data.frame(
  Sistema_operativo = sistema_operativo_informes,
  Pandoc_disponible = pandoc_disponible_informes,
  Version_Pandoc = version_pandoc_informes,
  LibreOffice_en_PATH = nzchar(
    ruta_libreoffice_informes
  ),
  LibreOffice_operativo = libreoffice_disponible_informes,
  Version_LibreOffice = version_libreoffice_informes
)

print(control_herramientas_documentos)

# Validación del entorno para documentos Word

entorno_word_preparado <-
  all(control_paquetes_documentos$Disponible) &&
  pandoc_disponible_informes

# Validación del entorno para documentos PDF

entorno_pdf_preparado <-
  entorno_word_preparado &&
  libreoffice_disponible_informes

# Validación conjunta

control_entorno_documentos <- data.frame(
  Formato = c("Word", "PDF"),
  Entorno_preparado = c(
    entorno_word_preparado,
    entorno_pdf_preparado
  )
)

print(control_entorno_documentos)

stopifnot(
  entorno_word_preparado,
  entorno_pdf_preparado
)

# ============================================================
# 12.6.6.3. Denominaciones, unidades y formatos de presentación
# ============================================================

# ------------------------------------------------------------
# 12.6.6.3.1. Diccionario de variables edáficas
# ------------------------------------------------------------

# Diccionario común para las fichas individualizadas
# y los informes generales de PROSUELO y FIGURA.
#
# Las unidades corresponden a las determinaciones originales.
# No se realizan conversiones ni modificaciones de los datos.
# La precisión decimal se aplica exclusivamente a la presentación.

diccionario_edafico_informes <- data.frame(
  
  Variable = c(
    "pH",
    "EC",
    "TOC",
    "TN",
    "WRA",
    "CIC_Ca",
    "CIC_Mg",
    "CIC_Na",
    "CIC_K",
    "NOx",
    "PO4",
    "SO4",
    "Cl",
    "Mn",
    "Fe",
    "Cu",
    "Mo"
  ),
  
  Denominacion = c(
    "pH del suelo",
    "Conductividad eléctrica",
    "Carbono orgánico total",
    "Nitrógeno total",
    "Agregados resistentes",
    "Calcio intercambiable",
    "Magnesio intercambiable",
    "Sodio intercambiable",
    "Potasio intercambiable",
    "Nitrato y nitrito",
    "Fosfato",
    "Sulfato",
    "Cloruro",
    "Manganeso",
    "Hierro",
    "Cobre",
    "Molibdeno"
  ),
  
  Unidad = c(
    "Adimensional",
    "dS/m",
    "g/kg",
    "g/kg",
    "%",
    rep("mmol/kg", 8),
    rep("\u00B5g/kg", 4)
  ),
  
  Decimales = rep(2L, 17),
  
  stringsAsFactors = FALSE
)

# Validación de la correspondencia con las variables
# edáficas utilizadas en los análisis anteriores

stopifnot(
  nrow(diccionario_edafico_informes) ==
    length(variables_edaficas_informes),
  
  !anyDuplicated(
    diccionario_edafico_informes$Variable
  ),
  
  setequal(
    diccionario_edafico_informes$Variable,
    variables_edaficas_informes
  ),
  
  !anyNA(diccionario_edafico_informes),
  
  all(
    nzchar(diccionario_edafico_informes$Denominacion)
  ),
  
  all(
    nzchar(diccionario_edafico_informes$Unidad)
  ),
  
  all(
    diccionario_edafico_informes$Decimales >= 0
  )
)

# Mantener el orden establecido en los análisis anteriores

diccionario_edafico_informes <-
  diccionario_edafico_informes[
    match(
      variables_edaficas_informes,
      diccionario_edafico_informes$Variable
    ),
    ,
    drop = FALSE
  ]

rownames(diccionario_edafico_informes) <- NULL

# Construcción de etiquetas para tablas y figuras

diccionario_edafico_informes$Etiqueta <- ifelse(
  
  diccionario_edafico_informes$Unidad == "Adimensional",
  
  diccionario_edafico_informes$Denominacion,
  
  paste0(
    diccionario_edafico_informes$Denominacion,
    " (",
    diccionario_edafico_informes$Unidad,
    ")"
  )
)

# Comprobación del diccionario definitivo

print(diccionario_edafico_informes)

# Control de validación

control_diccionario_edafico <- data.frame(
  
  N_variables_esperadas = length(
    variables_edaficas_informes
  ),
  
  N_variables_diccionario = nrow(
    diccionario_edafico_informes
  ),
  
  Correspondencia_correcta = identical(
    as.character(
      diccionario_edafico_informes$Variable
    ),
    as.character(
      variables_edaficas_informes
    )
  ),
  
  Denominaciones_completas = all(
    nzchar(diccionario_edafico_informes$Denominacion)
  ),
  
  Unidades_completas = all(
    nzchar(diccionario_edafico_informes$Unidad)
  ),
  
  Etiquetas_completas = all(
    nzchar(diccionario_edafico_informes$Etiqueta)
  )
)

print(control_diccionario_edafico)

stopifnot(
  control_diccionario_edafico$Correspondencia_correcta,
  control_diccionario_edafico$Denominaciones_completas,
  control_diccionario_edafico$Unidades_completas,
  control_diccionario_edafico$Etiquetas_completas
)

# ------------------------------------------------------------
# 12.6.6.3.2. Diccionario de variables de manejo agrícola
# ------------------------------------------------------------

# 12.6.6.3.2.1. Recuperación de las categorías originales

categorias_manejo_informes <- do.call(
  rbind,
  lapply(
    proyectos_informes,
    function(proyecto) {
      
      tabla <- tablas_manejo_informes[[proyecto]]$general
      
      data.frame(
        Proyecto = proyecto,
        Variable = as.character(tabla$Variable),
        Categoria = as.character(tabla$Categoria),
        stringsAsFactors = FALSE
      )
    }
  )
)

# Recuperar las combinaciones únicas de variable y categoría

categorias_unicas_manejo_informes <- unique(
  categorias_manejo_informes[
    ,
    c("Variable", "Categoria"),
    drop = FALSE
  ]
)

# Incorporar las denominaciones previamente establecidas

categorias_unicas_manejo_informes$Denominacion <-
  unname(
    etiquetas_manejo_fichas[
      categorias_unicas_manejo_informes$Variable
    ]
  )

# Ordenar según las variables de manejo de las fichas

categorias_unicas_manejo_informes <-
  categorias_unicas_manejo_informes[
    order(
      match(
        categorias_unicas_manejo_informes$Variable,
        names(etiquetas_manejo_fichas)
      ),
      categorias_unicas_manejo_informes$Categoria
    ),
    ,
    drop = FALSE
  ]

rownames(categorias_unicas_manejo_informes) <- NULL

# Validación de las categorías recuperadas

stopifnot(
  setequal(
    categorias_unicas_manejo_informes$Variable,
    names(etiquetas_manejo_fichas)
  ),
  
  !anyNA(
    categorias_unicas_manejo_informes$Denominacion
  ),
  
  !anyDuplicated(
    categorias_unicas_manejo_informes[
      ,
      c("Variable", "Categoria")
    ]
  )
)

# Mostrar las categorías que requieren traducción

print(
  categorias_unicas_manejo_informes,
  row.names = FALSE
)

# ------------------------------------------------------------
# 12.6.6.3.2.2. Diccionario de traducción de las categorías
#               de manejo agrícola
# ------------------------------------------------------------

# Traducción contextual de las categorías originales.
# Se mantienen las variables y categorías originales
# para garantizar la trazabilidad de los resultados.

traducciones_manejo_informes <- list(
  
  Solarization_time = c(
    No_sol = "Sin solarización",
    Previous = "Solarización anterior",
    Recent = "Solarización reciente"
  ),
  
  Crop_residues = c(
    "No" = "No",
    "Yes" = "Sí"
  ),
  
  Crop = c(
    Cherry = "Tomate cherry",
    Eggplant = "Berenjena",
    No_crop = "Sin cultivo",
    Pepper = "Pimiento",
    Tomato = "Tomate",
    Zucchini = "Calabacín",
    Zucchiolo = "Zucchiolo"
  ),
  
  Sand_mulching = c(
    "No" = "No",
    "Yes" = "Sí"
  ),
  
  Manure_or_compost = c(
    "No" = "No",
    "Yes" = "Sí"
  ),
  
  Where_Organic_fertilizers = c(
    "No" = "Sin abonado orgánico",
    Sand = "Arena",
    Soil = "Suelo"
  ),
  
  How_organic_fertilizers = c(
    Covered_furrow = "Surco cubierto",
    "No" = "Sin abonado orgánico",
    Open_furrow = "Surco abierto",
    Sand_Mixed = "Mezclado con la arena",
    Soil_Mixed = "Mezclado con el suelo"
  ),
  
  Nanobubbles = c(
    "No" = "No"
  )
)

# Construcción del diccionario de presentación
# a partir de las categorías previamente recuperadas

diccionario_manejo_informes <-
  categorias_unicas_manejo_informes

diccionario_manejo_informes$Categoria_presentacion <-
  vapply(
    
    seq_len(nrow(diccionario_manejo_informes)),
    
    function(i) {
      
      variable <- diccionario_manejo_informes$Variable[i]
      
      categoria <- diccionario_manejo_informes$Categoria[i]
      
      traduccion <- traducciones_manejo_informes[[variable]]
      
      if (is.null(traduccion)) {
        return(NA_character_)
      }
      
      if (!categoria %in% names(traduccion)) {
        return(NA_character_)
      }
      
      unname(traduccion[categoria])
    },
    
    character(1)
  )

# Validación de la correspondencia entre las categorías
# originales y las categorías de presentación

control_diccionario_manejo <- data.frame(
  
  N_variables_esperadas = length(
    etiquetas_manejo_fichas
  ),
  
  N_variables_diccionario = length(
    unique(diccionario_manejo_informes$Variable)
  ),
  
  N_categorias_esperadas = nrow(
    categorias_unicas_manejo_informes
  ),
  
  N_categorias_diccionario = nrow(
    diccionario_manejo_informes
  ),
  
  Correspondencia_variables = setequal(
    diccionario_manejo_informes$Variable,
    names(etiquetas_manejo_fichas)
  ),
  
  Denominaciones_completas = all(
    !is.na(diccionario_manejo_informes$Denominacion) &
      nzchar(diccionario_manejo_informes$Denominacion)
  ),
  
  Traducciones_completas = all(
    !is.na(
      diccionario_manejo_informes$Categoria_presentacion
    ) &
      nzchar(
        diccionario_manejo_informes$Categoria_presentacion
      )
  ),
  
  Sin_duplicados = !anyDuplicated(
    diccionario_manejo_informes[
      ,
      c("Variable", "Categoria")
    ]
  )
)

# Mostrar el diccionario de presentación

print(
  diccionario_manejo_informes,
  row.names = FALSE
)

# Mostrar el control de validación

print(control_diccionario_manejo)

stopifnot(
  
  control_diccionario_manejo$N_variables_esperadas ==
    control_diccionario_manejo$N_variables_diccionario,
  
  control_diccionario_manejo$N_categorias_esperadas ==
    control_diccionario_manejo$N_categorias_diccionario,
  
  control_diccionario_manejo$Correspondencia_variables,
  
  control_diccionario_manejo$Denominaciones_completas,
  
  control_diccionario_manejo$Traducciones_completas,
  
  control_diccionario_manejo$Sin_duplicados
)

# ------------------------------------------------------------
# 12.6.6.3.3. Diccionario de indicadores de diversidad
#             microbiológica
# ------------------------------------------------------------

# Denominaciones y formatos de presentación de los
# indicadores de diversidad alfa y profundidad de secuenciación.

diccionario_alfa_informes <- data.frame(
  
  Variable = c(
    "lecturas_16s",
    "riqueza_16s",
    "shannon_16s",
    "simpson_16s",
    "shannon_16s_5000_media",
    "lecturas_its",
    "riqueza_its",
    "shannon_its",
    "simpson_its",
    "shannon_its_7000_media"
  ),
  
  Marcador = rep(
    c("16S", "ITS"),
    each = 5
  ),
  
  Denominacion = c(
    "Número de lecturas",
    "Riqueza observada",
    "Índice de Shannon",
    "Índice de Simpson",
    "Shannon a 5.000 lecturas",
    "Número de lecturas",
    "Riqueza observada",
    "Índice de Shannon",
    "Índice de Simpson",
    "Shannon a 7.000 lecturas"
  ),
  
  Tipo_indicador = rep(
    c(
      "Profundidad de secuenciación",
      "Diversidad alfa",
      "Diversidad alfa",
      "Diversidad alfa",
      "Diversidad alfa"
    ),
    times = 2
  ),
  
  Unidad = rep(
    c(
      "Lecturas",
      "Recuento",
      "Adimensional",
      "Adimensional",
      "Adimensional"
    ),
    times = 2
  ),
  
  Decimales = rep(
    c(0L, 1L, 3L, 3L, 3L),
    times = 2
  ),
  
  stringsAsFactors = FALSE
)

# Validación de la correspondencia con los indicadores
# utilizados en los análisis anteriores

stopifnot(
  !anyDuplicated(
    diccionario_alfa_informes$Variable
  ),
  
  setequal(
    diccionario_alfa_informes$Variable,
    variables_alfa_informes
  ),
  
  !anyNA(diccionario_alfa_informes),
  
  all(
    diccionario_alfa_informes$Decimales >= 0
  )
)

# Mantener el orden de los análisis anteriores

diccionario_alfa_informes <-
  diccionario_alfa_informes[
    match(
      variables_alfa_informes,
      diccionario_alfa_informes$Variable
    ),
    ,
    drop = FALSE
  ]

rownames(diccionario_alfa_informes) <- NULL

# Etiquetas completas para tablas y figuras

diccionario_alfa_informes$Etiqueta <- paste0(
  diccionario_alfa_informes$Denominacion,
  " (",
  diccionario_alfa_informes$Marcador,
  ")"
)

# Comprobar la correspondencia de los marcadores
# con las tablas de diversidad alfa existentes

control_marcadores_alfa <- vapply(
  
  proyectos_informes,
  
  function(proyecto) {
    
    tabla <- tablas_alfa_informes[[proyecto]]$individual
    
    posicion <- match(
      tabla$Variable,
      diccionario_alfa_informes$Variable
    )
    
    if (anyNA(posicion)) {
      return(FALSE)
    }
    
    all(
      as.character(tabla$Marcador) ==
        diccionario_alfa_informes$Marcador[posicion]
    )
  },
  
  logical(1)
)

# Control de validación del diccionario

control_diccionario_alfa <- data.frame(
  
  N_variables_esperadas = length(
    variables_alfa_informes
  ),
  
  N_variables_diccionario = nrow(
    diccionario_alfa_informes
  ),
  
  N_indicadores_16S = sum(
    diccionario_alfa_informes$Marcador == "16S"
  ),
  
  N_indicadores_ITS = sum(
    diccionario_alfa_informes$Marcador == "ITS"
  ),
  
  N_indicadores_profundidad = sum(
    diccionario_alfa_informes$Tipo_indicador ==
      "Profundidad de secuenciación"
  ),
  
  N_indicadores_diversidad = sum(
    diccionario_alfa_informes$Tipo_indicador ==
      "Diversidad alfa"
  ),
  
  Correspondencia_correcta = identical(
    as.character(diccionario_alfa_informes$Variable),
    as.character(variables_alfa_informes)
  ),
  
  Marcadores_correctos = all(
    control_marcadores_alfa
  ),
  
  Denominaciones_completas = all(
    nzchar(diccionario_alfa_informes$Denominacion)
  ),
  
  Etiquetas_completas = all(
    nzchar(diccionario_alfa_informes$Etiqueta)
  )
)

# Mostrar los resultados

print(diccionario_alfa_informes)

print(control_diccionario_alfa)

# Validación final

stopifnot(
  control_diccionario_alfa$N_variables_esperadas ==
    control_diccionario_alfa$N_variables_diccionario,
  
  control_diccionario_alfa$N_indicadores_16S == 5,
  
  control_diccionario_alfa$N_indicadores_ITS == 5,
  
  control_diccionario_alfa$N_indicadores_profundidad == 2,
  
  control_diccionario_alfa$N_indicadores_diversidad == 8,
  
  control_diccionario_alfa$Correspondencia_correcta,
  
  control_diccionario_alfa$Marcadores_correctos,
  
  control_diccionario_alfa$Denominaciones_completas,
  
  control_diccionario_alfa$Etiquetas_completas
)

# ------------------------------------------------------------
# 12.6.6.3.4. Diccionario de indicadores de calidad y
#             cobertura funcional de PICRUSt2 y FUNGuild
# ------------------------------------------------------------

# Diccionario de indicadores de PICRUSt2

diccionario_picrust2_calidad_informes <- data.frame(
  
  Variable = c(
    "NSTI_medio",
    "NSTI_minimo",
    "NSTI_maximo",
    "cobertura_media_pct",
    "cobertura_minima_pct",
    "cobertura_ponderada_pct"
  ),
  
  Denominacion = c(
    "NSTI medio",
    "NSTI mínimo",
    "NSTI máximo",
    "Cobertura media",
    "Cobertura mínima",
    "Cobertura ponderada"
  ),
  
  Tipo_indicador = c(
    rep("Distancia filogenética de referencia", 3),
    rep("Cobertura de la predicción", 3)
  ),
  
  Unidad = c(
    rep("Adimensional", 3),
    rep("%", 3)
  ),
  
  Decimales = c(
    rep(3L, 3),
    rep(2L, 3)
  ),
  
  stringsAsFactors = FALSE
)

# Diccionario de indicadores de FUNGuild

diccionario_funguild_cobertura_informes <- data.frame(
  
  Variable = c(
    "cobertura_principal_media_pct",
    "cobertura_principal_minima_pct",
    "cobertura_ampliada_media_pct",
    "cobertura_principal_ponderada_pct"
  ),
  
  Denominacion = c(
    "Cobertura principal media",
    "Cobertura principal mínima",
    "Cobertura ampliada media",
    "Cobertura principal ponderada"
  ),
  
  Tipo_indicador = c(
    "Cobertura principal",
    "Cobertura principal",
    "Cobertura ampliada",
    "Cobertura principal"
  ),
  
  Unidad = rep("%", 4),
  
  Decimales = rep(2L, 4),
  
  stringsAsFactors = FALSE
)

# Construcción de etiquetas de presentación

diccionario_picrust2_calidad_informes$Etiqueta <- ifelse(
  
  diccionario_picrust2_calidad_informes$Unidad ==
    "Adimensional",
  
  diccionario_picrust2_calidad_informes$Denominacion,
  
  paste0(
    diccionario_picrust2_calidad_informes$Denominacion,
    " (%)"
  )
)

diccionario_funguild_cobertura_informes$Etiqueta <- paste0(
  diccionario_funguild_cobertura_informes$Denominacion,
  " (%)"
)

# Agrupación de los diccionarios funcionales

diccionarios_calidad_funcional_informes <- list(
  
  PICRUSt2 = diccionario_picrust2_calidad_informes,
  
  FUNGuild = diccionario_funguild_cobertura_informes
)

# Reutilización de las tablas de calidad y cobertura
# generadas en los apartados anteriores

tablas_control_calidad_funcional <- list(
  
  PICRUSt2 = tablas_calidad_picrust2_informes,
  
  FUNGuild = tablas_cobertura_funguild_informes
)

# Validación de los diccionarios frente a las tablas
# individuales y generales de ambos proyectos

control_diccionarios_calidad_funcional <- do.call(
  
  rbind,
  
  lapply(
    
    names(diccionarios_calidad_funcional_informes),
    
    function(metodo) {
      
      diccionario <-
        diccionarios_calidad_funcional_informes[[metodo]]
      
      do.call(
        
        rbind,
        
        lapply(
          
          proyectos_informes,
          
          function(proyecto) {
            
            tablas <-
              tablas_control_calidad_funcional[[metodo]][[proyecto]]
            
            data.frame(
              
              Proyecto = proyecto,
              
              Metodo = metodo,
              
              N_indicadores_diccionario = nrow(
                diccionario
              ),
              
              N_indicadores_tabla = length(
                unique(tablas$general$Variable)
              ),
              
              Correspondencia_general = setequal(
                diccionario$Variable,
                tablas$general$Variable
              ),
              
              Correspondencia_individual = all(
                diccionario$Variable %in%
                  names(tablas$individual)
              ),
              
              Denominaciones_completas = all(
                !is.na(diccionario$Denominacion) &
                  nzchar(diccionario$Denominacion)
              ),
              
              Unidades_completas = all(
                !is.na(diccionario$Unidad) &
                  nzchar(diccionario$Unidad)
              ),
              
              Etiquetas_completas = all(
                !is.na(diccionario$Etiqueta) &
                  nzchar(diccionario$Etiqueta)
              ),
              
              Precision_correcta = all(
                !is.na(diccionario$Decimales) &
                  diccionario$Decimales >= 0
              ),
              
              Sin_duplicados = !anyDuplicated(
                diccionario$Variable
              ),
              
              stringsAsFactors = FALSE
            )
          }
        )
      )
    }
  )
)

rownames(control_diccionarios_calidad_funcional) <- NULL

# Mostrar los diccionarios

print(diccionario_picrust2_calidad_informes)

print(diccionario_funguild_cobertura_informes)

# Mostrar el control de validación

print(control_diccionarios_calidad_funcional)

# Validación final

stopifnot(
  
  nrow(diccionario_picrust2_calidad_informes) == 6,
  
  nrow(diccionario_funguild_cobertura_informes) == 4,
  
  nrow(control_diccionarios_calidad_funcional) ==
    length(proyectos_informes) * 2,
  
  all(
    control_diccionarios_calidad_funcional$N_indicadores_diccionario ==
      control_diccionarios_calidad_funcional$N_indicadores_tabla
  ),
  
  all(
    control_diccionarios_calidad_funcional$Correspondencia_general
  ),
  
  all(
    control_diccionarios_calidad_funcional$Correspondencia_individual
  ),
  
  all(
    control_diccionarios_calidad_funcional$Denominaciones_completas
  ),
  
  all(
    control_diccionarios_calidad_funcional$Unidades_completas
  ),
  
  all(
    control_diccionarios_calidad_funcional$Etiquetas_completas
  ),
  
  all(
    control_diccionarios_calidad_funcional$Precision_correcta
  ),
  
  all(
    control_diccionarios_calidad_funcional$Sin_duplicados
  )
)

# ------------------------------------------------------------
# 12.6.6.3.5. Denominaciones y formatos de los restantes
#             indicadores microbiológicos, funcionales
#             y de integración multivariante
# ------------------------------------------------------------

# 12.6.6.3.5.1. Diccionario de indicadores cuantitativos

# La abundancia relativa de arqueas está expresada
# originalmente en porcentaje respecto al total de
# lecturas procariotas.
#
# Referencia: script 06_composicion_taxonomica.R,
# líneas 7403-7406 y 7589-7598.
#
# No se realizan conversiones de escala ni modificaciones
# de los resultados originales.

diccionario_cuantitativo_informes <- data.frame(
  
  Indicador = c(
    "taxonomia_abundancia",
    "arqueas_abundancia",
    "beta_coordenadas",
    "beta_variacion",
    "picrust2_abundancia",
    "picrust2_prevalencia",
    "metacyc_abundancia",
    "metacyc_prevalencia",
    "funguild_abundancia",
    "funguild_prevalencia",
    "integracion_grupo",
    "integracion_silueta",
    "integracion_coordenadas",
    "integracion_distancia_media",
    "integracion_distancia_proximo"
  ),
  
  Componente = c(
    "Taxonomía",
    "Arqueas",
    rep("Diversidad beta", 2),
    rep("PICRUSt2", 2),
    rep("MetaCyc", 2),
    rep("FUNGuild", 2),
    rep("Integración multivariante", 5)
  ),
  
  Denominacion = c(
    "Abundancia relativa",
    "Abundancia relativa respecto a procariotas",
    "Coordenadas PCoA",
    "Variación explicada",
    "Abundancia funcional predicha",
    "Prevalencia de la función predicha",
    "Abundancia relativa de la ruta predicha",
    "Prevalencia de la ruta predicha",
    "Abundancia relativa del gremio",
    "Prevalencia del gremio",
    "Grupo multivariante",
    "Coeficiente de silueta",
    "Coordenadas PCoA",
    "Distancia media intraproyecto",
    "Distancia al invernadero más próximo"
  ),
  
  Unidad = c(
    "%",
    "%",
    "Adimensional",
    "%",
    "%",
    "%",
    "%",
    "%",
    "%",
    "%",
    "Identificador",
    "Adimensional",
    "Adimensional",
    "Adimensional",
    "Adimensional"
  ),
  
  Decimales = c(
    2L,
    3L,
    4L,
    2L,
    3L,
    1L,
    3L,
    1L,
    2L,
    1L,
    0L,
    3L,
    4L,
    3L,
    3L
  ),
  
  stringsAsFactors = FALSE
)

# Construcción de etiquetas de presentación

diccionario_cuantitativo_informes$Etiqueta <- ifelse(
  
  diccionario_cuantitativo_informes$Unidad == "%",
  
  paste0(
    diccionario_cuantitativo_informes$Denominacion,
    " (%)"
  ),
  
  diccionario_cuantitativo_informes$Denominacion
)

# Comprobar la escala de la abundancia relativa
# de arqueas en las tablas existentes.
#
# Esta comprobación valida el intervalo numérico,
# no sustituye la definición metodológica del script 06.

control_escala_arqueas_informes <- vapply(
  
  proyectos_informes,
  
  function(proyecto) {
    
    valores <-
      tablas_arqueas_informes[[proyecto]]$individual$abundancia_relativa
    
    length(valores) ==
      nrow(tablas_muestreo_informes[[proyecto]]) &&
      
      all(is.finite(valores)) &&
      
      all(valores >= 0 & valores <= 100)
  },
  
  logical(1)
)

# Control de validación del diccionario

control_diccionario_cuantitativo <- data.frame(
  
  N_indicadores = nrow(
    diccionario_cuantitativo_informes
  ),
  
  N_componentes = length(
    unique(
      diccionario_cuantitativo_informes$Componente
    )
  ),
  
  Sin_duplicados = !anyDuplicated(
    diccionario_cuantitativo_informes$Indicador
  ),
  
  Denominaciones_completas = all(
    !is.na(
      diccionario_cuantitativo_informes$Denominacion
    ) &
      nzchar(
        diccionario_cuantitativo_informes$Denominacion
      )
  ),
  
  Unidades_completas = all(
    !is.na(
      diccionario_cuantitativo_informes$Unidad
    ) &
      nzchar(
        diccionario_cuantitativo_informes$Unidad
      )
  ),
  
  Precision_correcta = all(
    !is.na(
      diccionario_cuantitativo_informes$Decimales
    ) &
      diccionario_cuantitativo_informes$Decimales >= 0
  ),
  
  Etiquetas_completas = all(
    !is.na(
      diccionario_cuantitativo_informes$Etiqueta
    ) &
      nzchar(
        diccionario_cuantitativo_informes$Etiqueta
      )
  ),
  
  Escala_arqueas_correcta = all(
    control_escala_arqueas_informes
  )
)

# Mostrar el diccionario

print(diccionario_cuantitativo_informes)

# Mostrar el control de arqueas por proyecto

print(control_escala_arqueas_informes)

# Mostrar el control general

print(control_diccionario_cuantitativo)

# Validación final

stopifnot(
  control_diccionario_cuantitativo$N_indicadores == 15,
  
  control_diccionario_cuantitativo$N_componentes == 7,
  
  control_diccionario_cuantitativo$Sin_duplicados,
  
  control_diccionario_cuantitativo$Denominaciones_completas,
  
  control_diccionario_cuantitativo$Unidades_completas,
  
  control_diccionario_cuantitativo$Precision_correcta,
  
  control_diccionario_cuantitativo$Etiquetas_completas,
  
  control_diccionario_cuantitativo$Escala_arqueas_correcta
)

# ------------------------------------------------------------
# 12.6.6.3.5.2. Denominaciones de las categorías
#               de contextualización
# ------------------------------------------------------------

# Denominaciones de las posiciones relativas respecto
# a la distribución de referencia del propio proyecto.

diccionario_posicion_relativa_informes <- c(
  
  "Por debajo de Q1" =
    "Por debajo del primer cuartil",
  
  "Dentro del intervalo intercuartilico" =
    "Dentro del intervalo intercuartílico",
  
  "Por encima de Q3" =
    "Por encima del tercer cuartil",
  
  "No detectada en el proyecto" =
    "No detectada en el proyecto"
)

# Reutilización de las denominaciones de los ciclos
# biogeoquímicos establecidas en el apartado 12.5.3.11

diccionario_ciclos_informes <- ciclos_panel_informes

# Denominaciones de los perfiles funcionales de PICRUSt2

diccionario_perfiles_funcionales_informes <- c(
  
  pathways = "Rutas metabólicas",
  
  EC = "Enzimas (EC)",
  
  KO = "Ortólogos KEGG (KO)"
)

# Denominaciones de la presencia funcional predicha

diccionario_presencia_predicha_informes <- c(
  
  "TRUE" = "Presencia predicha",
  
  "FALSE" = "Sin presencia predicha"
)

# Agrupación de los diccionarios de contextualización

diccionarios_contextualizacion_informes <- list(
  
  posicion_relativa =
    diccionario_posicion_relativa_informes,
  
  ciclos =
    diccionario_ciclos_informes,
  
  perfiles_funcionales =
    diccionario_perfiles_funcionales_informes,
  
  presencia_predicha =
    diccionario_presencia_predicha_informes
)

# Recuperación de las categorías realmente utilizadas
# en las tablas de presentación de las fichas.
#
# No se recalculan posiciones relativas, abundancias
# ni indicadores funcionales.

categorias_contextualizacion_informes <- do.call(
  
  rbind,
  
  lapply(
    
    proyectos_informes,
    
    function(proyecto) {
      
      do.call(
        
        rbind,
        
        lapply(
          
          names(tablas_presentacion_fichas_informes[[proyecto]]),
          
          function(id_invernadero) {
            
            ficha <-
              tablas_presentacion_fichas_informes[[proyecto]][[id_invernadero]]
            
            panel <- do.call(
              rbind,
              ficha$picrust2_panel
            )
            
            posiciones <- unique(
              as.character(
                c(
                  ficha$arqueas$Posicion_relativa,
                  panel$Posicion_relativa,
                  ficha$metacyc$Posicion_relativa,
                  ficha$funguild_gremios$Posicion_relativa
                )
              )
            )
            
            ciclos <- unique(
              as.character(panel$ciclo)
            )
            
            perfiles <- unique(
              as.character(panel$perfil)
            )
            
            presencia <- unique(
              as.character(
                c(
                  panel$Presencia_predicha,
                  ficha$funguild_gremios$Presencia_predicha
                )
              )
            )
            
            data.frame(
              
              Proyecto = proyecto,
              
              ID_invernadero = id_invernadero,
              
              Diccionario = rep(
                c(
                  "posicion_relativa",
                  "ciclos",
                  "perfiles_funcionales",
                  "presencia_predicha"
                ),
                times = c(
                  length(posiciones),
                  length(ciclos),
                  length(perfiles),
                  length(presencia)
                )
              ),
              
              Categoria = c(
                posiciones,
                ciclos,
                perfiles,
                presencia
              ),
              
              stringsAsFactors = FALSE
            )
          }
        )
      )
    }
  )
)

# Recuperar las combinaciones únicas de diccionario
# y categoría utilizadas en ambos proyectos

categorias_unicas_contextualizacion_informes <- unique(
  
  categorias_contextualizacion_informes[
    ,
    c("Diccionario", "Categoria"),
    drop = FALSE
  ]
)

rownames(categorias_unicas_contextualizacion_informes) <- NULL

# Incorporar las denominaciones de presentación

categorias_unicas_contextualizacion_informes$Denominacion <-
  vapply(
    
    seq_len(
      nrow(categorias_unicas_contextualizacion_informes)
    ),
    
    function(i) {
      
      diccionario <-
        categorias_unicas_contextualizacion_informes$Diccionario[i]
      
      categoria <-
        categorias_unicas_contextualizacion_informes$Categoria[i]
      
      traducciones <-
        diccionarios_contextualizacion_informes[[diccionario]]
      
      unname(traducciones[categoria])
    },
    
    character(1)
  )

# Control de validación de los diccionarios

control_diccionarios_contextualizacion <- do.call(
  
  rbind,
  
  lapply(
    
    names(diccionarios_contextualizacion_informes),
    
    function(nombre) {
      
      diccionario <-
        diccionarios_contextualizacion_informes[[nombre]]
      
      categorias <-
        categorias_unicas_contextualizacion_informes[
          categorias_unicas_contextualizacion_informes$Diccionario ==
            nombre,
          ,
          drop = FALSE
        ]
      
      data.frame(
        
        Diccionario = nombre,
        
        N_categorias_utilizadas = nrow(categorias),
        
        N_categorias_diccionario = length(diccionario),
        
        Correspondencia_correcta = all(
          categorias$Categoria %in% names(diccionario)
        ),
        
        Denominaciones_completas = all(
          !is.na(categorias$Denominacion) &
            nzchar(categorias$Denominacion)
        ),
        
        Sin_duplicados = !anyDuplicated(
          names(diccionario)
        ),
        
        stringsAsFactors = FALSE
      )
    }
  )
)

rownames(control_diccionarios_contextualizacion) <- NULL

# Mostrar las categorías y sus denominaciones

print(
  categorias_unicas_contextualizacion_informes,
  row.names = FALSE
)

# Mostrar el control de validación

print(control_diccionarios_contextualizacion)

# Validación final

stopifnot(
  
  nrow(control_diccionarios_contextualizacion) == 4,
  
  all(
    control_diccionarios_contextualizacion$Correspondencia_correcta
  ),
  
  all(
    control_diccionarios_contextualizacion$Denominaciones_completas
  ),
  
  all(
    control_diccionarios_contextualizacion$Sin_duplicados
  )
)

# ============================================================
# 12.6.6.4. FUNCIONES AUXILIARES DE PRESENTACIÓN
# ============================================================

# ------------------------------------------------------------
# 12.6.6.4.1. Formato de valores numéricos
# ------------------------------------------------------------

formatear_numero_informes <- function(
    x,
    decimales = 2L,
    valor_no_disponible = "ND",
    conservar_valores_pequenos = TRUE
) {
  
  stopifnot(
    is.numeric(x),
    is.numeric(decimales),
    length(decimales) %in% c(1L, length(x)),
    all(is.finite(decimales)),
    all(decimales >= 0),
    all(decimales == floor(decimales))
  )
  
  decimales <- rep_len(decimales, length(x))
  
  resultado <- rep(
    valor_no_disponible,
    length(x)
  )
  
  formato_decimal <- function(valor, precision) {
    
    formatC(
      valor,
      format = "f",
      digits = precision,
      decimal.mark = ",",
      big.mark = "."
    )
  }
  
  for (i in which(is.finite(x))) {
    
    valor <- x[i]
    precision <- decimales[i]
    
    limite <- 10^(-precision)
    
    redondeado <- round(
      valor,
      digits = precision
    )
    
    if (
      conservar_valores_pequenos &&
      valor != 0 &&
      redondeado == 0
    ) {
      
      resultado[i] <- if (valor > 0) {
        
        paste0(
          "<",
          formato_decimal(limite, precision)
        )
        
      } else {
        
        paste0(
          ">",
          formato_decimal(-limite, precision)
        )
      }
      
    } else {
      
      if (redondeado == 0) {
        redondeado <- 0
      }
      
      resultado[i] <- formato_decimal(
        redondeado,
        precision
      )
    }
  }
  
  names(resultado) <- names(x)
  
  resultado
}

# Validación del formato numérico

stopifnot(
  
  identical(
    formatear_numero_informes(
      c(7.456, 12345.678, 0, NA_real_),
      2L
    ),
    c("7,46", "12.345,68", "0,00", "ND")
  ),
  
  identical(
    formatear_numero_informes(
      c(0.00012, -0.00012),
      3L
    ),
    c("<0,001", ">-0,001")
  ),
  
  identical(
    formatear_numero_informes(
      c(12345, 98.8153, 0.03453648),
      c(0L, 2L, 4L)
    ),
    c("12.345", "98,82", "0,0345")
  )
)

# ------------------------------------------------------------
# 12.6.6.4.2. Aplicación de los diccionarios de presentación
# ------------------------------------------------------------

# Traducción estricta de categorías.
# No se admiten categorías desconocidas silenciosamente.

traducir_categoria_informes <- function(
    x,
    diccionario
) {
  
  x <- as.character(x)
  
  posicion <- match(
    x,
    names(diccionario)
  )
  
  desconocidas <- !is.na(x) & is.na(posicion)
  
  if (any(desconocidas)) {
    
    stop(
      paste(
        "Categorías sin denominación:",
        paste(
          unique(x[desconocidas]),
          collapse = ", "
        )
      )
    )
  }
  
  resultado <- unname(
    diccionario[posicion]
  )
  
  resultado[is.na(x)] <- "ND"
  
  resultado
}

# Recuperación de denominaciones y precisión decimal
# a partir de los diccionarios de variables.

consultar_diccionario_informes <- function(
    variables,
    diccionario,
    clave = "Variable"
) {
  
  stopifnot(
    clave %in% names(diccionario),
    !anyDuplicated(diccionario[[clave]])
  )
  
  posicion <- match(
    variables,
    diccionario[[clave]]
  )
  
  if (anyNA(posicion)) {
    
    stop(
      paste(
        "Variables no recogidas en el diccionario:",
        paste(
          unique(variables[is.na(posicion)]),
          collapse = ", "
        )
      )
    )
  }
  
  resultado <- diccionario[
    posicion,
    ,
    drop = FALSE
  ]
  
  rownames(resultado) <- NULL
  
  resultado
}

# Recuperación de la precisión de un indicador
# cuantitativo previamente definido.

precision_indicador_informes <- function(indicador) {
  
  consultar_diccionario_informes(
    variables = indicador,
    diccionario = diccionario_cuantitativo_informes,
    clave = "Indicador"
  )$Decimales
}

# Presentación de un intervalo intercuartílico

formatear_intervalo_informes <- function(
    q1,
    q3,
    decimales = 2L
) {
  
  stopifnot(
    length(q1) == length(q3)
  )
  
  resultado <- paste0(
    
    formatear_numero_informes(
      q1,
      decimales
    ),
    
    " – ",
    
    formatear_numero_informes(
      q3,
      decimales
    )
  )
  
  resultado[
    !is.finite(q1) | !is.finite(q3)
  ] <- "ND"
  
  resultado
}

# Presentación de tablas con referencia intraproyecto:
# variables edáficas y diversidad alfa.

presentar_tabla_referencia_informes <- function(
    tabla,
    diccionario
) {
  
  metadatos <- consultar_diccionario_informes(
    tabla$Variable,
    diccionario
  )
  
  data.frame(
    
    Indicador = metadatos$Denominacion,
    
    Unidad = ifelse(
      metadatos$Unidad == "Adimensional",
      "—",
      metadatos$Unidad
    ),
    
    Invernadero = formatear_numero_informes(
      tabla$Media_invernadero,
      metadatos$Decimales
    ),
    
    Mediana_proyecto = formatear_numero_informes(
      tabla$Mediana_proyecto,
      metadatos$Decimales
    ),
    
    Intervalo_Q1_Q3 = formatear_intervalo_informes(
      tabla$Q1_proyecto,
      tabla$Q3_proyecto,
      metadatos$Decimales
    ),
    
    N_muestras = formatear_numero_informes(
      tabla$N_muestras_validas,
      0L
    ),
    
    N_invernaderos = formatear_numero_informes(
      tabla$N_invernaderos_referencia,
      0L
    ),
    
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

# Presentación de los indicadores de calidad funcional

presentar_tabla_calidad_informes <- function(
    tabla,
    diccionario
) {
  
  metadatos <- consultar_diccionario_informes(
    tabla$Variable,
    diccionario
  )
  
  data.frame(
    
    Indicador = metadatos$Etiqueta,
    
    Invernadero = formatear_numero_informes(
      tabla$Valor_invernadero,
      metadatos$Decimales
    ),
    
    Mediana_proyecto = formatear_numero_informes(
      tabla$Mediana_proyecto,
      metadatos$Decimales
    ),
    
    Intervalo_Q1_Q3 = formatear_intervalo_informes(
      tabla$Q1_proyecto,
      tabla$Q3_proyecto,
      metadatos$Decimales
    ),
    
    N_invernaderos = formatear_numero_informes(
      tabla$N_invernaderos_referencia,
      0L
    ),
    
    stringsAsFactors = FALSE
  )
}

# Presentación de las variables de manejo

presentar_tabla_manejo_informes <- function(tabla) {
  
  claves_diccionario <- paste(
    diccionario_manejo_informes$Variable,
    diccionario_manejo_informes$Categoria,
    sep = "__"
  )
  
  claves_tabla <- paste(
    tabla$Variable,
    tabla$Valor,
    sep = "__"
  )
  
  posicion <- match(
    claves_tabla,
    claves_diccionario
  )
  
  desconocidas <-
    !is.na(tabla$Valor) & is.na(posicion)
  
  if (any(desconocidas)) {
    
    stop(
      paste(
        "Categorías de manejo sin traducción:",
        paste(
          claves_tabla[desconocidas],
          collapse = ", "
        )
      )
    )
  }
  
  valores <-
    diccionario_manejo_informes$Categoria_presentacion[
      posicion
    ]
  
  valores[is.na(tabla$Valor)] <- "ND"
  
  data.frame(
    
    Variable = tabla$Denominacion,
    
    Valor = valores,
    
    stringsAsFactors = FALSE
  )
}

# Presentación de las tablas taxonómicas

presentar_tabla_taxonomica_informes <- function(tabla) {
  
  precision <- precision_indicador_informes(
    "taxonomia_abundancia"
  )
  
  data.frame(
    
    Taxon = gsub(
      "_",
      " ",
      tabla$Taxon,
      fixed = TRUE
    ),
    
    Invernadero_pct = formatear_numero_informes(
      tabla$Abundancia_invernadero_pct,
      precision
    ),
    
    Mediana_proyecto_pct = formatear_numero_informes(
      tabla$Mediana_proyecto_pct,
      precision
    ),
    
    Intervalo_Q1_Q3_pct = formatear_intervalo_informes(
      tabla$Q1_proyecto_pct,
      tabla$Q3_proyecto_pct,
      precision
    ),
    
    stringsAsFactors = FALSE
  )
}

# Presentación de la abundancia relativa de arqueas

presentar_tabla_arqueas_informes <- function(tabla) {
  
  precision <- precision_indicador_informes(
    "arqueas_abundancia"
  )
  
  data.frame(
    
    Indicador = "Abundancia relativa de arqueas (%)",
    
    Invernadero = formatear_numero_informes(
      tabla$Abundancia_invernadero,
      precision
    ),
    
    Mediana_proyecto = formatear_numero_informes(
      tabla$Mediana_proyecto,
      precision
    ),
    
    Intervalo_Q1_Q3 = formatear_intervalo_informes(
      tabla$Q1_proyecto,
      tabla$Q3_proyecto,
      precision
    ),
    
    Posicion_relativa = traducir_categoria_informes(
      tabla$Posicion_relativa,
      diccionario_posicion_relativa_informes
    ),
    
    stringsAsFactors = FALSE
  )
}

# Presentación de los perfiles funcionales:
# PICRUSt2, MetaCyc y FUNGuild

presentar_tabla_funcional_informes <- function(
    tabla,
    tipo
) {
  
  stopifnot(
    tipo %in% c(
      "picrust2",
      "metacyc",
      "funguild"
    )
  )
  
  precision_abundancia <-
    precision_indicador_informes(
      paste0(tipo, "_abundancia")
    )
  
  precision_prevalencia <-
    precision_indicador_informes(
      paste0(tipo, "_prevalencia")
    )
  
  # Recuperar las anotaciones originales.
  # Utilizar el código únicamente cuando no exista
  # una descripción disponible.
  
  if (tipo == "picrust2") {
    
    anotacion <- trimws(
      as.character(tabla$descripcion)
    )
    
    sin_anotacion <-
      is.na(anotacion) | !nzchar(anotacion)
    
    anotacion[sin_anotacion] <-
      tabla$funcion[sin_anotacion]
    
  } else if (tipo == "metacyc") {
    
    anotacion <- trimws(
      as.character(tabla$Descripcion)
    )
    
    sin_anotacion <-
      is.na(anotacion) | !nzchar(anotacion)
    
    anotacion[sin_anotacion] <-
      tabla$Ruta_MetaCyc[sin_anotacion]
    
  } else {
    
    anotacion <- as.character(
      tabla$Gremio
    )
  }
  
  resultado <- data.frame(
    
    Funcion = anotacion,
    
    Invernadero_pct = formatear_numero_informes(
      tabla$Abundancia_invernadero_pct,
      precision_abundancia
    ),
    
    Mediana_proyecto_pct = formatear_numero_informes(
      tabla$Mediana_proyecto,
      precision_abundancia
    ),
    
    Intervalo_Q1_Q3_pct = formatear_intervalo_informes(
      tabla$Q1_proyecto,
      tabla$Q3_proyecto,
      precision_abundancia
    ),
    
    Prevalencia_pct = formatear_numero_informes(
      tabla$Prevalencia_proyecto_pct,
      precision_prevalencia
    ),
    
    Posicion_relativa = traducir_categoria_informes(
      tabla$Posicion_relativa,
      diccionario_posicion_relativa_informes
    ),
    
    stringsAsFactors = FALSE
  )
  
  # Mantener los identificadores originales
  # para garantizar la trazabilidad.
  
  if (tipo == "picrust2") {
    
    resultado <- cbind(
      
      data.frame(
        Codigo = tabla$funcion,
        stringsAsFactors = FALSE
      ),
      
      resultado
    )
  }
  
  if (tipo == "metacyc") {
    
    resultado <- cbind(
      
      data.frame(
        Codigo = tabla$Ruta_MetaCyc,
        stringsAsFactors = FALSE
      ),
      
      resultado
    )
  }
  
  if ("Presencia_predicha" %in% names(tabla)) {
    
    resultado$Presencia <- traducir_categoria_informes(
      tabla$Presencia_predicha,
      diccionario_presencia_predicha_informes
    )
  }
  
  resultado
}

# Presentación de la diversidad beta

presentar_tabla_beta_informes <- function(tabla) {
  
  precision_coord <- precision_indicador_informes(
    "beta_coordenadas"
  )
  
  precision_var <- precision_indicador_informes(
    "beta_variacion"
  )
  
  data.frame(
    
    Marcador = tabla$Marcador,
    
    PCoA1 = formatear_numero_informes(
      tabla$PCoA1,
      precision_coord
    ),
    
    PCoA2 = formatear_numero_informes(
      tabla$PCoA2,
      precision_coord
    ),
    
    Variacion_PCoA1_pct = formatear_numero_informes(
      tabla$Porcentaje_PCoA1,
      precision_var
    ),
    
    Variacion_PCoA2_pct = formatear_numero_informes(
      tabla$Porcentaje_PCoA2,
      precision_var
    ),
    
    Variacion_acumulada_pct = formatear_numero_informes(
      tabla$Porcentaje_acumulado,
      precision_var
    ),
    
    stringsAsFactors = FALSE
  )
}

# Presentación de los indicadores de integración

presentar_tabla_integracion_informes <- function(tabla) {
  
  data.frame(
    
    Indicador = c(
      "Grupo multivariante",
      "Coeficiente de silueta",
      "Coordenada PCoA1",
      "Coordenada PCoA2",
      "Distancia media intraproyecto",
      "Distancia al invernadero más próximo"
    ),
    
    Valor = c(
      
      as.character(tabla$Grupo),
      
      formatear_numero_informes(
        tabla$Silueta,
        precision_indicador_informes(
          "integracion_silueta"
        )
      ),
      
      formatear_numero_informes(
        tabla$PCoA1,
        precision_indicador_informes(
          "integracion_coordenadas"
        )
      ),
      
      formatear_numero_informes(
        tabla$PCoA2,
        precision_indicador_informes(
          "integracion_coordenadas"
        )
      ),
      
      formatear_numero_informes(
        tabla$Distancia_media_proyecto,
        precision_indicador_informes(
          "integracion_distancia_media"
        )
      ),
      
      formatear_numero_informes(
        tabla$Distancia_invernadero_proximo,
        precision_indicador_informes(
          "integracion_distancia_proximo"
        )
      )
    ),
    
    stringsAsFactors = FALSE
  )
}

# ------------------------------------------------------------
# 12.6.6.4.3. Formato y maquetación de tablas Word
# ------------------------------------------------------------

# Diccionario común de encabezados

encabezados_tablas_informes <- c(
  
  Indicador = "Indicador",
  Variable = "Variable",
  Valor = "Valor",
  Unidad = "Unidad",
  Taxon = "Taxón",
  Funcion = "Función / anotación",
  Codigo = "Código",
  Marcador = "Marcador",
  Invernadero = "Invernadero",
  Mediana_proyecto = "Mediana del proyecto",
  Intervalo_Q1_Q3 = "Q1–Q3",
  N_muestras = "n muestras",
  N_invernaderos = "n invernaderos",
  Invernadero_pct = "Invernadero (%)",
  Mediana_proyecto_pct = "Mediana (%)",
  Intervalo_Q1_Q3_pct = "Q1–Q3 (%)",
  Prevalencia_pct = "Prevalencia (%)",
  Posicion_relativa = "Posición relativa",
  Presencia = "Presencia predicha",
  Variacion_PCoA1_pct = "PCoA1 (%)",
  Variacion_PCoA2_pct = "PCoA2 (%)",
  Variacion_acumulada_pct = "Acumulada (%)",
  Clases_texturales = "Clases texturales",
  Proyecto = "Proyecto",
  ID_invernadero = "Invernadero",
  Owner_id = "Código de propietario",
  Greenhouse_id = "Código de invernadero",
  Codigos_muestras = "Códigos de muestras",
  Tipos_muestreo = "Tipo de muestreo"
)

# Función común de maquetación

crear_tabla_word_informes <- function(
    tabla,
    titulo = NULL,
    tamano = 9,
    ancho = 6.3
) {
  
  stopifnot(
    is.data.frame(tabla),
    ncol(tabla) > 0,
    nrow(tabla) > 0
  )
  
  tabla <- as.data.frame(
    tabla,
    stringsAsFactors = FALSE
  )
  
  for (columna in names(tabla)) {
    
    tabla[[columna]] <- as.character(
      tabla[[columna]]
    )
    
    tabla[[columna]][
      is.na(tabla[[columna]])
    ] <- "ND"
  }
  
  ft <- flextable::flextable(tabla)
  
  encabezados <- intersect(
    names(tabla),
    names(encabezados_tablas_informes)
  )
  
  ft <- flextable::set_header_labels(
    
    ft,
    
    values = as.list(
      encabezados_tablas_informes[encabezados]
    )
  )
  
  ft <- flextable::theme_vanilla(ft)
  
  ft <- flextable::font(
    ft,
    fontname = "Calibri",
    part = "all"
  )
  
  ft <- flextable::fontsize(
    ft,
    size = tamano,
    part = "all"
  )
  
  ft <- flextable::bg(
    ft,
    bg = "#264653",
    part = "header"
  )
  
  ft <- flextable::color(
    ft,
    color = "#FFFFFF",
    part = "header"
  )
  
  ft <- flextable::bold(
    ft,
    bold = TRUE,
    part = "header"
  )
  
  if (nrow(tabla) >= 2) {
    
    ft <- flextable::bg(
      
      ft,
      
      i = seq.int(
        2L,
        nrow(tabla),
        by = 2L
      ),
      
      bg = "#F0F4F5",
      
      part = "body"
    )
  }
  
  ft <- flextable::padding(
    ft,
    padding = 4,
    part = "all"
  )
  
  ft <- flextable::valign(
    ft,
    valign = "center",
    part = "all"
  )
  
  ft <- flextable::align(
    ft,
    align = "center",
    part = "all"
  )
  
  columnas_texto <- intersect(
    
    names(tabla),
    
    c(
      "Indicador",
      "Variable",
      "Taxon",
      "Funcion",
      "Codigo",
      "Posicion_relativa",
      "Presencia",
      "Clases_texturales",
      "Valor"
    )
  )
  
  if (length(columnas_texto) > 0) {
    
    ft <- flextable::align(
      ft,
      j = columnas_texto,
      align = "left",
      part = "body"
    )
  }
  
  # Ajuste de anchos.
  # Se concede más espacio a las anotaciones y textos
  # que a las columnas estrictamente numéricas.
  
  pesos <- rep(
    1,
    ncol(tabla)
  )
  
  names(pesos) <- names(tabla)
  
  pesos[columnas_texto] <- 1.8
  
  if ("Funcion" %in% names(pesos)) {
    pesos["Funcion"] <- 3
  }
  
  if ("Indicador" %in% names(pesos)) {
    pesos["Indicador"] <- 2.4
  }
  
  if ("Intervalo_Q1_Q3" %in% names(pesos)) {
    pesos["Intervalo_Q1_Q3"] <- 1.5
  }
  
  if ("Intervalo_Q1_Q3_pct" %in% names(pesos)) {
    pesos["Intervalo_Q1_Q3_pct"] <- 1.5
  }
  
  if ("Valor" %in% names(pesos)) {
    pesos["Valor"] <- 2.5
  }
  
  anchos <- ancho * pesos / sum(pesos)
  
  ft <- flextable::width(
    ft,
    j = names(anchos),
    width = unname(anchos)
  )
  
  ft <- flextable::set_table_properties(
    
    ft,
    
    layout = "fixed",
    
    align = "center",
    
    opts_word = list(
      split = FALSE,
      repeat_headers = TRUE
    )
  )
  
  if (!is.null(titulo)) {
    
    ft <- flextable::set_caption(
      ft,
      caption = titulo
    )
  }
  
  ft
}

# ------------------------------------------------------------
# 12.6.6.4.4. Incorporación de figuras a los documentos
# ------------------------------------------------------------

obtener_ruta_figura_ficha <- function(
    proyecto,
    id_invernadero,
    nombre
) {
  
  stopifnot(
    proyecto %in% proyectos_informes,
    id_invernadero %in%
      names(carpetas_fichas_informes[[proyecto]])
  )
  
  archivo <- file.path(
    
    carpetas_fichas_informes[[proyecto]][[id_invernadero]][["figuras"]],
    
    paste0(nombre, ".png")
  )
  
  stopifnot(
    file.exists(archivo),
    file.info(archivo)$size > 0
  )
  
  normalizePath(
    archivo,
    winslash = "/",
    mustWork = TRUE
  )
}

# Incorporar las figuras conservando las rutas absolutas.
# Evitar su transformación en rutas relativas durante
# el procesamiento de la plantilla R Markdown.

incluir_figura_ficha <- function(
    proyecto,
    id_invernadero,
    nombre
) {
  
  ruta_absoluta <- obtener_ruta_figura_ficha(
    proyecto,
    id_invernadero,
    nombre
  )
  
  knitr::include_graphics(
    path = ruta_absoluta,
    auto_pdf = FALSE,
    rel_path = FALSE
  )
}

# ============================================================
# 12.6.6.5. FUNCIONES DE REDACCIÓN TÉCNICA INDIVIDUALIZADA
# ============================================================

# ------------------------------------------------------------
# 12.6.6.5.1. Redacción de la caracterización del muestreo
# ------------------------------------------------------------

redactar_muestreo_ficha <- function(ficha) {
  
  identificacion <- ficha$identificacion
  
  n <- identificacion$N_muestras
  
  texto <- paste0(
    
    "La presente ficha recoge los resultados del ",
    
    "invernadero ",
    
    identificacion$ID_invernadero,
    
    ", perteneciente al proyecto ",
    
    identificacion$Proyecto,
    
    ". La caracterización se basa en ",
    
    n,
    
    if (n == 1) " muestra de suelo." else " muestras de suelo.",
    
    " Los resultados se contextualizan respecto al conjunto ",
    
    "de invernaderos del mismo proyecto."
  )
  
  if (n == 1) {
    
    texto <- paste0(
      
      texto,
      
      " Al disponer de una única muestra, no es posible ",
      
      "caracterizar la variabilidad interna del invernadero ",
      
      "a partir del muestreo disponible."
    )
  }
  
  texto
}

# ------------------------------------------------------------
# 12.6.6.5.2. Redacción de la caracterización edáfica
# ------------------------------------------------------------

redactar_edafica_ficha <- function(ficha) {
  
  tabla <- ficha$edafica
  
  variables <- c(
    "pH",
    "EC",
    "TOC",
    "TN"
  )
  
  posiciones <- match(
    variables,
    tabla$Variable
  )
  
  stopifnot(!anyNA(posiciones))
  
  seleccion <- tabla[
    posiciones,
    ,
    drop = FALSE
  ]
  
  metadatos <- consultar_diccionario_informes(
    seleccion$Variable,
    diccionario_edafico_informes
  )
  
  valores <- formatear_numero_informes(
    seleccion$Media_invernadero,
    metadatos$Decimales
  )
  
  unidades <- ifelse(
    metadatos$Unidad == "Adimensional",
    "",
    paste0(" ", metadatos$Unidad)
  )
  
  frases <- paste0(
    metadatos$Denominacion,
    ": ",
    valores,
    unidades
  )
  
  paste0(
    
    "Entre los principales parámetros edáficos ",
    
    "caracterizados se encuentran ",
    
    paste(frases, collapse = "; "),
    
    ". La tabla de resultados incorpora la mediana ",
    
    "y el intervalo intercuartílico del proyecto ",
    
    "como referencias descriptivas, no como ",
    
    "umbrales de suficiencia agronómica."
  )
}

# ------------------------------------------------------------
# 12.6.6.5.3. Redacción de la diversidad microbiológica
# ------------------------------------------------------------

redactar_diversidad_ficha <- function(ficha) {
  
  tabla <- ficha$diversidad_alfa
  
  variables <- c(
    "riqueza_16s",
    "shannon_16s_5000_media",
    "riqueza_its",
    "shannon_its_7000_media"
  )
  
  posicion <- match(
    variables,
    tabla$Variable
  )
  
  stopifnot(!anyNA(posicion))
  
  seleccion <- tabla[
    posicion,
    ,
    drop = FALSE
  ]
  
  valores <- formatear_numero_informes(
    seleccion$Media_invernadero,
    c(1L, 3L, 1L, 3L)
  )
  
  paste0(
    
    "La comunidad procariota (16S) presenta una riqueza ",
    
    "observada media de ",
    
    valores[1],
    
    " y un índice de Shannon a 5.000 lecturas de ",
    
    valores[2],
    
    ". Para la comunidad fúngica (ITS), los valores ",
    
    "correspondientes son ",
    
    valores[3],
    
    " y ",
    
    valores[4],
    
    ", respectivamente, considerando 7.000 lecturas ",
    
    "para el índice de Shannon estandarizado de ITS. ",
    
    "Los resultados de ambos marcadores se interpretan ",
    
    "de forma independiente. Una mayor diversidad no ",
    
    "implica necesariamente una mejor calidad del suelo."
  )
}

# ------------------------------------------------------------
# 12.6.6.5.4. Redacción de la composición taxonómica
# ------------------------------------------------------------

redactar_taxonomia_ficha <- function(
    ficha,
    fuente
) {
  
  tabla <- ficha$taxonomia[[fuente]]
  
  tabla <- tabla[
    order(
      tabla$Abundancia_invernadero_pct,
      decreasing = TRUE
    ),
    ,
    drop = FALSE
  ]
  
  seleccion <- head(
    tabla,
    3
  )
  
  nombres <- gsub(
    "_",
    " ",
    seleccion$Taxon,
    fixed = TRUE
  )
  
  valores <- formatear_numero_informes(
    seleccion$Abundancia_invernadero_pct,
    precision_indicador_informes(
      "taxonomia_abundancia"
    )
  )
  
  elementos <- paste0(
    nombres,
    " (",
    valores,
    " %)"
  )
  
  paste0(
    
    "Entre las categorías taxonómicas con mayor ",
    
    "representación relativa en el invernadero ",
    
    "se encuentran ",
    
    paste(elementos, collapse = "; "),
    
    ". Las abundancias corresponden a porcentajes ",
    
    "de lecturas y no a recuentos absolutos de organismos."
  )
}

# ------------------------------------------------------------
# 12.6.6.5.5. Redacción de la abundancia de arqueas
# ------------------------------------------------------------

redactar_arqueas_ficha <- function(ficha) {
  
  tabla <- ficha$arqueas
  
  precision <- precision_indicador_informes(
    "arqueas_abundancia"
  )
  
  paste0(
    
    "La abundancia relativa media de arqueas representa ",
    
    formatear_numero_informes(
      tabla$Abundancia_invernadero,
      precision
    ),
    
    " % de las lecturas procariotas. ",
    
    "La mediana del proyecto es ",
    
    formatear_numero_informes(
      tabla$Mediana_proyecto,
      precision
    ),
    
    " %. La posición relativa del invernadero es: ",
    
    traducir_categoria_informes(
      tabla$Posicion_relativa,
      diccionario_posicion_relativa_informes
    ),
    
    ". Este indicador no cuantifica la biomasa ",
    
    "ni la actividad metabólica de las arqueas."
  )
}

# ------------------------------------------------------------
# 12.6.6.5.6. Redacción de la calidad funcional PICRUSt2
# ------------------------------------------------------------

redactar_picrust2_ficha <- function(ficha) {
  
  tabla <- ficha$picrust2_calidad
  
  nsti <- tabla$Valor_invernadero[
    match(
      "NSTI_medio",
      tabla$Variable
    )
  ]
  
  cobertura <- tabla$Valor_invernadero[
    match(
      "cobertura_media_pct",
      tabla$Variable
    )
  ]
  
  paste0(
    
    "El NSTI medio del invernadero es ",
    
    formatear_numero_informes(
      nsti,
      3L
    ),
    
    " y la cobertura media de la predicción funcional ",
    
    "es del ",
    
    formatear_numero_informes(
      cobertura,
      2L
    ),
    
    " %. Estos indicadores contextualizan la ",
    
    "representación de los datos y la proximidad ",
    
    "filogenética a los genomas de referencia. ",
    
    "Las funciones obtenidas mediante PICRUSt2 ",
    
    "constituyen predicciones del potencial funcional ",
    
    "y no mediciones directas de actividad metabólica."
  )
}

# ------------------------------------------------------------
# 12.6.6.5.7. Síntesis del panel biogeoquímico
# ------------------------------------------------------------

resumir_panel_biogeoquimico_ficha <- function(ficha) {
  
  do.call(
    
    rbind,
    
    lapply(
      
      names(ficha$picrust2_panel),
      
      function(ciclo) {
        
        tabla <- ficha$picrust2_panel[[ciclo]]
        
        data.frame(
          
          Ciclo = unname(
            diccionario_ciclos_informes[ciclo]
          ),
          
          Funciones_evaluadas = nrow(tabla),
          
          Presencia_predicha = sum(
            tabla$Presencia_predicha == TRUE
          ),
          
          Sin_presencia_predicha = sum(
            tabla$Presencia_predicha == FALSE
          ),
          
          Por_debajo_Q1 = sum(
            tabla$Posicion_relativa ==
              "Por debajo de Q1"
          ),
          
          Dentro_Q1_Q3 = sum(
            tabla$Posicion_relativa ==
              "Dentro del intervalo intercuartilico"
          ),
          
          Por_encima_Q3 = sum(
            tabla$Posicion_relativa ==
              "Por encima de Q3"
          ),
          
          No_detectadas_proyecto = sum(
            tabla$Posicion_relativa ==
              "No detectada en el proyecto"
          ),
          
          stringsAsFactors = FALSE
        )
      }
    )
  )
}

redactar_panel_ficha <- function(ficha) {
  
  resumen <- resumir_panel_biogeoquimico_ficha(
    ficha
  )
  
  paste0(
    
    "El panel funcional comprende ",
    
    sum(resumen$Funciones_evaluadas),
    
    " entradas correspondientes a los ciclos del ",
    
    "carbono, nitrógeno, fósforo y azufre. ",
    
    "Se registra abundancia predicha positiva en ",
    
    sum(resumen$Presencia_predicha),
    
    " entradas. La contextualización se realiza ",
    
    "individualmente para cada función respecto a ",
    
    "su distribución en el proyecto. Las rutas ",
    
    "metabólicas, enzimas y ortólogos se mantienen ",
    
    "diferenciados y no se suman sus abundancias. ",
    
    "El recuento de entradas no equivale al número ",
    
    "de procesos metabólicos independientes."
  )
}

# ------------------------------------------------------------
# 12.6.6.5.8. Redacción de los perfiles MetaCyc
# ------------------------------------------------------------

redactar_metacyc_ficha <- function(ficha) {
  
  paste0(
    
    "Se presentan las diez rutas metabólicas MetaCyc ",
    
    "con mayor abundancia media en el conjunto del ",
    
    "proyecto, junto con los valores correspondientes ",
    
    "al invernadero. La selección es común para todos ",
    
    "los invernaderos del proyecto y permite comparar ",
    
    "sus perfiles respecto a una referencia compartida. ",
    
    "Estas rutas constituyen una selección del perfil ",
    
    "funcional completo y no representan su totalidad."
  )
}

# ------------------------------------------------------------
# 12.6.6.5.9. Redacción de los perfiles FUNGuild
# ------------------------------------------------------------

redactar_funguild_ficha <- function(ficha) {
  
  cobertura <- ficha$funguild_cobertura
  
  valor <- cobertura$Valor_invernadero[
    match(
      "cobertura_principal_media_pct",
      cobertura$Variable
    )
  ]
  
  tabla <- ficha$funguild_gremios
  
  seleccion <- tabla[
    which.max(
      tabla$Abundancia_invernadero_pct
    ),
    ,
    drop = FALSE
  ]
  
  paste0(
    
    "La cobertura principal media de las asignaciones ",
    
    "funcionales de FUNGuild es del ",
    
    formatear_numero_informes(
      valor,
      2L
    ),
    
    " %. Esta cobertura considera las asignaciones ",
    
    "con confianza Highly Probable y Probable. ",
    
    "Entre los diez gremios predominantes del proyecto, ",
    
    "el de mayor representación en el invernadero es ",
    
    seleccion$Gremio,
    
    ", con una abundancia relativa del ",
    
    formatear_numero_informes(
      seleccion$Abundancia_invernadero_pct,
      2L
    ),
    
    " %. Las abundancias se expresan respecto a las ",
    
    "lecturas con asignación funcional principal. ",
    
    "La asignación de gremios no demuestra actividad ",
    
    "ecológica efectiva ni presencia de enfermedad."
  )
}

# ------------------------------------------------------------
# 12.6.6.5.10. Redacción de la integración multivariante
# ------------------------------------------------------------

redactar_integracion_ficha <- function(ficha) {
  
  tabla <- ficha$integracion
  
  paste0(
    
    "El invernadero pertenece al grupo multivariante ",
    
    as.character(tabla$Grupo),
    
    ", definido en el análisis integrado global. ",
    
    "Su coeficiente de silueta es ",
    
    formatear_numero_informes(
      tabla$Silueta,
      3L
    ),
    
    " y la distancia media respecto a los restantes ",
    
    "invernaderos del proyecto es ",
    
    formatear_numero_informes(
      tabla$Distancia_media_proyecto,
      3L
    ),
    
    ". La agrupación refleja similitudes y diferencias ",
    
    "en el conjunto de variables integradas. ",
    
    "Los grupos no constituyen una clasificación ",
    
    "ordinal de calidad del suelo."
  )
}

# ------------------------------------------------------------
# 12.6.6.5.11. Síntesis técnica y limitaciones
# ------------------------------------------------------------

redactar_sintesis_ficha <- function(ficha) {
  
  edafica <- ficha$edafica
  
  validas <- is.finite(
    edafica$Media_invernadero
  ) &
    is.finite(edafica$Q1_proyecto) &
    is.finite(edafica$Q3_proyecto)
  
  por_debajo <- sum(
    
    validas &
      
      edafica$Media_invernadero <
      edafica$Q1_proyecto,
    
    na.rm = TRUE
  )
  
  por_encima <- sum(
    
    validas &
      
      edafica$Media_invernadero >
      edafica$Q3_proyecto,
    
    na.rm = TRUE
  )
  
  dentro <- sum(validas) -
    por_debajo -
    por_encima
  
  paste0(
    
    "La caracterización edáfica dispone de ",
    
    sum(validas),
    
    " indicadores con información suficiente para ",
    
    "su contextualización intraproyecto. De ellos, ",
    
    dentro,
    
    " se sitúan dentro del intervalo intercuartílico, ",
    
    por_debajo,
    
    " por debajo del primer cuartil y ",
    
    por_encima,
    
    " por encima del tercer cuartil. ",
    
    "Estas posiciones describen diferencias relativas ",
    
    "y no implican condiciones favorables o desfavorables. ",
    
    "La caracterización microbiológica y funcional ",
    
    "complementa la información fisicoquímica del suelo. ",
    
    "La interpretación conjunta debe considerar el ",
    
    "manejo, el contexto del muestreo y las limitaciones ",
    
    "de los procedimientos de secuenciación y predicción."
  )
}

redactar_limitaciones_ficha <- function(ficha) {
  
  texto <- c(
    
    paste0(
      "Los resultados corresponden a las muestras ",
      "disponibles y no representan necesariamente ",
      "la variabilidad temporal del invernadero."
    ),
    
    paste0(
      "Las medianas y los cuartiles del proyecto ",
      "son referencias descriptivas internas, no ",
      "valores óptimos agronómicos."
    ),
    
    paste0(
      "Las abundancias relativas derivadas de la ",
      "secuenciación no equivalen a abundancias ",
      "absolutas de microorganismos."
    ),
    
    paste0(
      "PICRUSt2 estima potencial funcional y FUNGuild ",
      "asigna gremios ecológicos a partir de información ",
      "taxonómica. Ninguno mide directamente la ",
      "actividad funcional del suelo."
    ),
    
    paste0(
      "La ausencia de una predicción positiva no ",
      "demuestra la ausencia biológica de una función."
    ),
    
    paste0(
      "La integración multivariante describe patrones ",
      "de similitud y no establece categorías de ",
      "calidad agronómica."
    )
  )
  
  if (ficha$identificacion$N_muestras == 1) {
    
    texto <- c(
      
      texto,
      
      paste0(
        "El invernadero dispone de una única muestra, ",
        "por lo que no se puede estimar su variabilidad ",
        "interna mediante el muestreo disponible."
      )
    )
  }
  
  texto
}

# ------------------------------------------------------------
# 12.6.6.5.12. Recopilación de los textos individualizados
# ------------------------------------------------------------

recopilar_textos_ficha <- function(
    proyecto,
    id_invernadero
) {
  
  ficha <-
    tablas_presentacion_fichas_informes[[proyecto]][[id_invernadero]]
  
  stopifnot(
    !is.null(ficha)
  )
  
  list(
    
    muestreo = redactar_muestreo_ficha(ficha),
    
    edafica = redactar_edafica_ficha(ficha),
    
    diversidad = redactar_diversidad_ficha(ficha),
    
    taxonomia = lapply(
      
      names(ficha$taxonomia),
      
      function(fuente) {
        redactar_taxonomia_ficha(
          ficha,
          fuente
        )
      }
    ) |>
      setNames(names(ficha$taxonomia)),
    
    arqueas = redactar_arqueas_ficha(ficha),
    
    picrust2 = redactar_picrust2_ficha(ficha),
    
    panel = redactar_panel_ficha(ficha),
    
    metacyc = redactar_metacyc_ficha(ficha),
    
    funguild = redactar_funguild_ficha(ficha),
    
    integracion = redactar_integracion_ficha(ficha),
    
    sintesis = redactar_sintesis_ficha(ficha),
    
    limitaciones = redactar_limitaciones_ficha(ficha)
  )
}

# Generar los textos de las 23 fichas

textos_fichas_informes <- setNames(
  
  lapply(
    
    proyectos_informes,
    
    function(proyecto) {
      
      ids <- names(
        tablas_presentacion_fichas_informes[[proyecto]]
      )
      
      setNames(
        
        lapply(
          
          ids,
          
          function(id) {
            
            recopilar_textos_ficha(
              proyecto,
              id
            )
          }
        ),
        
        ids
      )
    }
  ),
  
  proyectos_informes
)

# Validación de los textos

control_textos_fichas <- do.call(
  
  rbind,
  
  lapply(
    
    proyectos_informes,
    
    function(proyecto) {
      
      do.call(
        
        rbind,
        
        lapply(
          
          names(textos_fichas_informes[[proyecto]]),
          
          function(id) {
            
            textos <-
              textos_fichas_informes[[proyecto]][[id]]
            
            contenido <- unlist(
              textos,
              use.names = FALSE
            )
            
            data.frame(
              
              Proyecto = proyecto,
              
              ID_invernadero = id,
              
              N_componentes = length(textos),
              
              Textos_completos = all(
                !is.na(contenido) &
                  nzchar(contenido)
              ),
              
              stringsAsFactors = FALSE
            )
          }
        )
      )
    }
  )
)

rownames(control_textos_fichas) <- NULL

stopifnot(
  
  nrow(control_textos_fichas) == 23,
  
  all(control_textos_fichas$N_componentes == 12),
  
  all(control_textos_fichas$Textos_completos)
)

print(control_textos_fichas)


# ============================================================
# 12.6.6.6. CONSTRUCCIÓN DE LA PLANTILLA R MARKDOWN
# ============================================================

# ------------------------------------------------------------
# 12.6.6.6.1. Directorio de plantillas
# ------------------------------------------------------------

directorio_plantillas_informes <- file.path(
  "scripts",
  "plantillas"
)

dir.create(
  
  directorio_plantillas_informes,
  
  recursive = TRUE,
  
  showWarnings = FALSE
)

ruta_plantilla_ficha_informes <- file.path(
  directorio_plantillas_informes,
  "plantilla_ficha_invernadero.Rmd"
)

# ------------------------------------------------------------
# 12.6.6.6.2. Funciones auxiliares para construir la plantilla
# ------------------------------------------------------------

bloque_rmd_informes <- function(
    codigo,
    opciones = ""
) {
  
  c(
    
    paste0(
      "```{r",
      if (nzchar(opciones)) {
        paste0(" ", opciones)
      } else {
        ""
      },
      "}"
    ),
    
    codigo,
    
    "```",
    
    ""
  )
}

bloque_texto_rmd_informes <- function(nombre) {
  
  bloque_rmd_informes(
    
    paste0(
      "cat(textos$",
      nombre,
      ", '\\n\\n')"
    ),
    
    "results='asis'"
  )
}

bloque_tabla_rmd_informes <- function(
    expresion,
    titulo = NULL,
    tamano = 9
) {
  
  codigo <- paste0(
    
    "crear_tabla_word_informes(",
    
    expresion,
    
    ", titulo = ",
    
    if (is.null(titulo)) {
      "NULL"
    } else {
      encodeString(
        titulo,
        quote = '"'
      )
    },
    
    ", tamano = ",
    
    tamano,
    
    ")"
  )
  
  bloque_rmd_informes(codigo)
}

bloque_figura_rmd_informes <- function(
    nombre,
    titulo,
    ancho = "100%"
) {
  
  bloque_rmd_informes(
    
    paste0(
      "incluir_figura_ficha(proyecto, id, ",
      encodeString(nombre, quote = '"'),
      ")"
    ),
    
    paste0(
      
      "out.width='",
      
      ancho,
      
      "', fig.cap=",
      
      encodeString(titulo, quote = '"')
    )
  )
}

# ------------------------------------------------------------
# 12.6.6.6.3. Encabezado y configuración de la plantilla
# ------------------------------------------------------------

plantilla_ficha_informes <- c(
  
  "---",
  
  "output:",
  
  "  word_document:",
  
  "    toc: false",
  
  "    number_sections: false",
  
  "params:",
  
  "  proyecto: 'PROSUELO'",
  
  "  id_invernadero: 'AB__AB1'",
  
  "  raiz_proyecto: '.'",
  
  "---",
  
  "",
  
  bloque_rmd_informes(
    
    c(
      
      "knitr::opts_chunk$set(",
      
      "  echo = FALSE,",
      
      "  warning = FALSE,",
      
      "  message = FALSE,",
      
      "  error = FALSE,",
      
      "  fig.align = 'center',",
      
      "  dpi = 300",
      
      ")",
      
      "",
      
      "knitr::opts_knit$set(",
      
      "  root.dir = params$raiz_proyecto",
      
      ")",
      
      "",
      
      "proyecto <- params$proyecto",
      
      "id <- params$id_invernadero",
      
      "",
      
      "stopifnot(proyecto %in% proyectos_informes)",
      
      "",
      
      paste0(
        "ficha <- ",
        "tablas_presentacion_fichas_informes",
        "[[proyecto]][[id]]"
      ),
      
      "",
      
      "textos <- textos_fichas_informes[[proyecto]][[id]]",
      
      "",
      
      "stopifnot(!is.null(ficha), !is.null(textos))"
    ),
    
    "setup, include=FALSE"
  ),
  
  "# Ficha técnica individualizada",
  
  "",
  
  "**Caracterización edáfica, microbiológica y funcional del suelo**",
  
  "",
  
  "**Proyecto:** `r proyecto`",
  
  "",
  
  "**Invernadero:** `r id`",
  
  "",
  
  "**Número de muestras:** `r ficha$identificacion$N_muestras`",
  
  "",
  
  "**Fecha de generación:** `r format(Sys.Date(), '%d/%m/%Y')`",
  
  "",
  
  "Documento técnico de uso individualizado.",
  
  "",
  
  paste0(
    "Los resultados se contextualizan exclusivamente ",
    "respecto al conjunto de invernaderos del proyecto."
  ),
  
  "",
  
  "\\newpage",
  
  "",
  
  "# 1. Identificación y caracterización del muestreo",
  
  "",
  
  bloque_texto_rmd_informes("muestreo"),
  
  bloque_rmd_informes(
    
    c(
      
      "identificacion <- ficha$identificacion",
      
      "",
      
      "tabla_identificacion <- data.frame(",
      
      "  Indicador = c(",
      
      "    'Proyecto',",
      
      "    'Código de propietario',",
      
      "    'Código de invernadero',",
      
      "    'Identificador',",
      
      "    'Número de muestras',",
      
      "    'Códigos de muestras',",
      
      "    'Tipo de muestreo'",
      
      "  ),",
      
      "  Valor = c(",
      
      "    identificacion$Proyecto,",
      
      "    identificacion$Owner_id,",
      
      "    identificacion$Greenhouse_id,",
      
      "    identificacion$ID_invernadero,",
      
      "    identificacion$N_muestras,",
      
      "    identificacion$Codigos_muestras,",
      
      "    identificacion$Tipos_muestreo",
      
      "  )",
      
      ")",
      
      "",
      
      paste0(
        "crear_tabla_word_informes(",
        "tabla_identificacion, ",
        "titulo = 'Identificación del invernadero')"
      )
    )
  ),
  
  "# 2. Caracterización del manejo",
  
  "",
  
  paste0(
    "Información de manejo registrada para el ",
    "invernadero en los datos del proyecto."
  ),
  
  "",
  
  bloque_tabla_rmd_informes(
    
    "presentar_tabla_manejo_informes(ficha$manejo)",
    
    "Variables de manejo"
  ),
  
  "# 3. Caracterización edáfica",
  
  "",
  
  bloque_texto_rmd_informes("edafica"),
  
  bloque_tabla_rmd_informes(
    
    paste0(
      "presentar_tabla_referencia_informes(",
      "ficha$edafica, diccionario_edafico_informes)"
    ),
    
    "Indicadores fisicoquímicos del suelo",
    
    tamano = 8.5
  ),
  
  paste0(
    "Q1–Q3: intervalo comprendido entre el primer ",
    "y el tercer cuartil. n: número de observaciones ",
    "válidas utilizadas."
  ),
  
  "",
  
  "## 3.1. Textura del suelo",
  
  "",
  
  bloque_tabla_rmd_informes(
    "ficha$textura",
    "Clases texturales registradas"
  ),
  
  paste0(
    "Los números entre paréntesis indican el ",
    "número de muestras de cada clase textural."
  ),
  
  "",
  
  "\\newpage",
  
  "",
  
  "# 4. Diversidad microbiológica",
  
  "",
  
  "## 4.1. Profundidad de secuenciación",
  
  "",
  
  paste0(
    "El número de lecturas constituye un indicador ",
    "técnico del esfuerzo de secuenciación y no una ",
    "medida directa de diversidad."
  ),
  
  "",
  
  bloque_rmd_informes(
    
    c(
      
      "for (marcador in c('16S', 'ITS')) {",
      
      "",
      
      "  seleccion <- ficha$diversidad_alfa[",
      
      "    ficha$diversidad_alfa$Marcador == marcador &",
      
      "      grepl('^lecturas_', ficha$diversidad_alfa$Variable),",
      
      "    , drop = FALSE",
      
      "  ]",
      
      "",
      
      "  tabla <- presentar_tabla_referencia_informes(",
      
      "    seleccion, diccionario_alfa_informes",
      
      "  )",
      
      "",
      
      "  tabla$Indicador <- paste0(",
      
      "    tabla$Indicador, ' (', marcador, ')'",
      
      "  )",
      
      "",
      
      "  if (marcador == '16S') {",
      
      "    tabla_lecturas <- tabla",
      
      "  } else {",
      
      "    tabla_lecturas <- rbind(tabla_lecturas, tabla)",
      
      "  }",
      
      "}",
      
      "",
      
      "crear_tabla_word_informes(",
      
      "  tabla_lecturas,",
      
      "  titulo = 'Profundidad de secuenciación'",
      
      ")"
    )
  ),
  
  "## 4.2. Diversidad alfa",
  
  "",
  
  bloque_texto_rmd_informes("diversidad"),
  
  "### Comunidad procariota (16S)",
  
  "",
  
  bloque_tabla_rmd_informes(
    
    paste0(
      "presentar_tabla_referencia_informes(",
      "subset(ficha$diversidad_alfa, ",
      "Marcador == '16S' & !grepl('^lecturas_', Variable)), ",
      "diccionario_alfa_informes)"
    ),
    
    "Diversidad alfa procariota"
  ),
  
  "### Comunidad fúngica (ITS)",
  
  "",
  
  bloque_tabla_rmd_informes(
    
    paste0(
      "presentar_tabla_referencia_informes(",
      "subset(ficha$diversidad_alfa, ",
      "Marcador == 'ITS' & !grepl('^lecturas_', Variable)), ",
      "diccionario_alfa_informes)"
    ),
    
    "Diversidad alfa fúngica"
  ),
  
  "## 4.3. Diversidad beta",
  
  "",
  
  paste0(
    "Las ordenaciones PCoA proceden del análisis ",
    "global de diversidad beta basado en distancias ",
    "de Bray-Curtis. Se representa el invernadero ",
    "individualizado junto a los restantes ",
    "invernaderos de su proyecto."
  ),
  
  "",
  
  bloque_tabla_rmd_informes(
    
    "presentar_tabla_beta_informes(ficha$diversidad_beta)",
    
    "Coordenadas y variación explicada"
  ),
  
  bloque_figura_rmd_informes(
    "diversidad_beta_16S",
    "Ordenación PCoA de la comunidad procariota.",
    "90%"
  ),
  
  bloque_figura_rmd_informes(
    "diversidad_beta_ITS",
    "Ordenación PCoA de la comunidad fúngica.",
    "90%"
  ),
  
  "\\newpage",
  
  "",
  
  "# 5. Composición taxonómica",
  
  "",
  
  paste0(
    "Se presentan hasta cinco filos y diez familias ",
    "con abundancia positiva y mayor representación ",
    "en el invernadero para cada marcador. ",
    "Los porcentajes conservan su escala original ",
    "y no se renormalizan sobre los taxones seleccionados."
  ),
  
  ""
)

# ------------------------------------------------------------
# 12.6.6.6.4. Incorporación de los perfiles taxonómicos
# ------------------------------------------------------------

titulos_taxonomia_rmd <- c(
  
  filo_16s = "5.1. Filos procariotas (16S)",
  
  familia_16s = "5.2. Familias procariotas (16S)",
  
  filo_its = "5.3. Filos fúngicos (ITS)",
  
  familia_its = "5.4. Familias fúngicas (ITS)"
)

for (fuente in names(titulos_taxonomia_rmd)) {
  
  plantilla_ficha_informes <- c(
    
    plantilla_ficha_informes,
    
    paste0(
      "## ",
      titulos_taxonomia_rmd[fuente]
    ),
    
    "",
    
    bloque_rmd_informes(
      
      paste0(
        "cat(textos$taxonomia[['",
        fuente,
        "']], '\\n\\n')"
      ),
      
      "results='asis'"
    ),
    
    bloque_tabla_rmd_informes(
      
      paste0(
        "presentar_tabla_taxonomica_informes(",
        "ficha$taxonomia[['",
        fuente,
        "']])"
      ),
      
      unname(titulos_taxonomia_rmd[fuente])
    ),
    
    bloque_figura_rmd_informes(
      
      paste0("composicion_", fuente),
      
      paste0(
        "Composición taxonómica: ",
        etiquetas_taxonomia_fichas[fuente],
        "."
      )
    ),
    
    ""
  )
}

# ------------------------------------------------------------
# 12.6.6.6.5. Arqueas y potencial funcional
# ------------------------------------------------------------

plantilla_ficha_informes <- c(
  
  plantilla_ficha_informes,
  
  "\\newpage",
  
  "",
  
  "# 6. Abundancia relativa de arqueas",
  
  "",
  
  bloque_texto_rmd_informes("arqueas"),
  
  bloque_tabla_rmd_informes(
    
    "presentar_tabla_arqueas_informes(ficha$arqueas)",
    
    "Abundancia relativa de arqueas"
  ),
  
  "# 7. Potencial funcional predicho mediante PICRUSt2",
  
  "",
  
  "## 7.1. Calidad y cobertura de la predicción",
  
  "",
  
  bloque_texto_rmd_informes("picrust2"),
  
  bloque_tabla_rmd_informes(
    
    paste0(
      "presentar_tabla_calidad_informes(",
      "ficha$picrust2_calidad, ",
      "diccionario_picrust2_calidad_informes)"
    ),
    
    "Indicadores de calidad de PICRUSt2"
  ),
  
  "## 7.2. Panel de ciclos biogeoquímicos",
  
  "",
  
  bloque_texto_rmd_informes("panel"),
  
  bloque_rmd_informes(
    
    c(
      
      "resumen_panel <- resumir_panel_biogeoquimico_ficha(ficha)",
      
      "",
      
      "tabla_presencia <- resumen_panel[, c(",
      
      "  'Ciclo',",
      
      "  'Funciones_evaluadas',",
      
      "  'Presencia_predicha',",
      
      "  'Sin_presencia_predicha'",
      
      ")]",
      
      "",
      
      "names(tabla_presencia) <- c(",
      
      "  'Ciclo',",
      
      "  'Entradas evaluadas',",
      
      "  'Presencia predicha',",
      
      "  'Sin presencia predicha'",
      
      ")",
      
      "",
      
      "crear_tabla_word_informes(",
      
      "  tabla_presencia,",
      
      "  titulo = 'Resumen de presencia funcional predicha'",
      
      ")"
    )
  ),
  
  bloque_rmd_informes(
    
    c(
      
      "tabla_posicion <- resumen_panel[, c(",
      
      "  'Ciclo',",
      
      "  'Por_debajo_Q1',",
      
      "  'Dentro_Q1_Q3',",
      
      "  'Por_encima_Q3',",
      
      "  'No_detectadas_proyecto'",
      
      ")]",
      
      "",
      
      "names(tabla_posicion) <- c(",
      
      "  'Ciclo',",
      
      "  'Por debajo de Q1',",
      
      "  'Dentro de Q1–Q3',",
      
      "  'Por encima de Q3',",
      
      "  'No detectadas en el proyecto'",
      
      ")",
      
      "",
      
      "crear_tabla_word_informes(",
      
      "  tabla_posicion,",
      
      "  titulo = 'Contextualización del panel funcional',",
      
      "  tamano = 8.5",
      
      ")"
    )
  ),
  
  paste0(
    "Los resultados detallados de las 152 entradas ",
    "funcionales se incluyen en el anexo I, ",
    "separados por ciclo y tipo de perfil."
  ),
  
  "",
  
  "## 7.3. Rutas metabólicas MetaCyc",
  
  "",
  
  bloque_texto_rmd_informes("metacyc"),
  
  bloque_tabla_rmd_informes(
    
    paste0(
      "presentar_tabla_funcional_informes(",
      "ficha$metacyc, 'metacyc')"
    ),
    
    "Rutas MetaCyc predominantes del proyecto",
    
    tamano = 8
  ),
  
  "\\newpage",
  
  "",
  
  "# 8. Caracterización funcional fúngica mediante FUNGuild",
  
  "",
  
  "## 8.1. Cobertura de las asignaciones",
  
  "",
  
  bloque_texto_rmd_informes("funguild"),
  
  bloque_tabla_rmd_informes(
    
    paste0(
      "presentar_tabla_calidad_informes(",
      "ficha$funguild_cobertura, ",
      "diccionario_funguild_cobertura_informes)"
    ),
    
    "Cobertura de las asignaciones funcionales"
  ),
  
  "## 8.2. Gremios funcionales predominantes",
  
  "",
  
  paste0(
    "La selección corresponde a los diez gremios ",
    "con mayor abundancia media en el proyecto. ",
    "Las asignaciones combinadas se conservan ",
    "sin dividir sus abundancias entre gremios."
  ),
  
  "",
  
  bloque_tabla_rmd_informes(
    
    paste0(
      "presentar_tabla_funcional_informes(",
      "ficha$funguild_gremios, 'funguild')"
    ),
    
    "Gremios funcionales predominantes",
    
    tamano = 8
  ),
  
  bloque_figura_rmd_informes(
    "funguild_gremios_funcionales",
    "Contextualización de los gremios funcionales."
  ),
  
  "\\newpage",
  
  "",
  
  "# 9. Integración multivariante",
  
  "",
  
  bloque_texto_rmd_informes("integracion"),
  
  bloque_tabla_rmd_informes(
    
    "presentar_tabla_integracion_informes(ficha$integracion)",
    
    "Indicadores de integración multivariante"
  ),
  
  bloque_figura_rmd_informes(
    "integracion_multivariante",
    "Posición del invernadero en la ordenación integrada.",
    "90%"
  ),
  
  "# 10. Síntesis técnica y limitaciones",
  
  "",
  
  "## 10.1. Síntesis de los resultados",
  
  "",
  
  bloque_texto_rmd_informes("sintesis"),
  
  "## 10.2. Consideraciones metodológicas",
  
  "",
  
  bloque_rmd_informes(
    
    paste0(
      "cat(paste0('- ', textos$limitaciones), ",
      "sep = '\\n'); cat('\\n\\n')"
    ),
    
    "results='asis'"
  ),
  
  "## 10.3. Convenciones de presentación",
  
  "",
  
  paste0(
    "- ND: dato no disponible. No equivale ",
    "a una función o taxón no detectado."
  ),
  
  paste0(
    "- Q1–Q3: intervalo intercuartílico ",
    "del conjunto de invernaderos del proyecto."
  ),
  
  paste0(
    "- Los símbolos de desigualdad asociados ",
    "a valores próximos a cero indican límites ",
    "de presentación decimal, no límites ",
    "de detección analítica."
  ),
  
  paste0(
    "- Las prevalencias funcionales corresponden ",
    "al porcentaje de invernaderos del proyecto ",
    "con abundancia positiva para cada entrada."
  ),
  
  "",
  
  "\\newpage",
  
  "",
  
  "# Anexo I. Panel funcional biogeoquímico detallado",
  
  "",
  
  paste0(
    "Se incluyen las 152 entradas funcionales ",
    "del panel de PICRUSt2. Los resultados se ",
    "presentan por ciclo y perfil funcional, ",
    "manteniendo los códigos originales y las ",
    "anotaciones disponibles."
  ),
  
  "",
  
  paste0(
    "Las abundancias de rutas metabólicas, enzimas ",
    "y ortólogos no se suman ni se comparan como ",
    "si pertenecieran a una única composición."
  ),
  
  ""
)

# ------------------------------------------------------------
# 12.6.6.6.6. Construcción del anexo funcional
# ------------------------------------------------------------

for (ciclo in names(diccionario_ciclos_informes)) {
  
  plantilla_ficha_informes <- c(
    
    plantilla_ficha_informes,
    
    "\\newpage",
    
    "",
    
    paste0(
      "## Ciclo del ",
      tolower(diccionario_ciclos_informes[ciclo])
    ),
    
    ""
  )
  
  for (
    perfil in names(
      diccionario_perfiles_funcionales_informes
    )
  ) {
    
    plantilla_ficha_informes <- c(
      
      plantilla_ficha_informes,
      
      paste0(
        "### ",
        diccionario_perfiles_funcionales_informes[perfil]
      ),
      
      "",
      
      bloque_rmd_informes(
        
        c(
          
          paste0(
            "tabla_panel <- ficha$picrust2_panel[['",
            ciclo,
            "']]"
          ),
          
          "",
          
          paste0(
            "tabla_panel <- tabla_panel[",
            "tabla_panel$perfil == '",
            perfil,
            "', , drop = FALSE]"
          ),
          
          "",
          
          "if (nrow(tabla_panel) > 0) {",
          
          "",
          
          "  tabla_panel <- presentar_tabla_funcional_informes(",
          
          "    tabla_panel,",
          
          "    tipo = 'picrust2'",
          
          "  )",
          
          "",
          
          "  # Dividir la información en dos tablas",
          
          "  # para evitar columnas excesivamente estrechas.",
          
          "",
          
          "  tabla_abundancia <- tabla_panel[, c(",
          
          "    'Codigo',",
          
          "    'Funcion',",
          
          "    'Invernadero_pct',",
          
          "    'Mediana_proyecto_pct',",
          
          "    'Intervalo_Q1_Q3_pct'",
          
          "  )]",
          
          "",
          
          "  tabla_contexto <- tabla_panel[, c(",
          
          "    'Codigo',",
          
          "    'Prevalencia_pct',",
          
          "    'Presencia',",
          
          "    'Posicion_relativa'",
          
          "  )]",
          
          "",
          
          "} else {",
          
          "",
          
          "  tabla_abundancia <- NULL",
          
          "  tabla_contexto <- NULL",
          
          "}",
          
          "",
          
          "if (!is.null(tabla_abundancia)) {",
          
          "  crear_tabla_word_informes(",
          
          "    tabla_abundancia,",
          
          "    titulo = 'Abundancias funcionales predichas',",
          
          "    tamano = 8.5",
          
          "  )",
          
          "} else {",
          
          "  knitr::asis_output(",
          
          "    'No hay entradas de este perfil en el panel.\\n\\n'",
          
          "  )",
          
          "}"
        )
      ),
      
      bloque_rmd_informes(
        
        c(
          
          "if (!is.null(tabla_contexto)) {",
          
          "  crear_tabla_word_informes(",
          
          "    tabla_contexto,",
          
          "    titulo = 'Prevalencia y contextualización',",
          
          "    tamano = 8.5",
          
          "  )",
          
          "}"
        )
      )
    )
  }
}

# Cierre de la plantilla

plantilla_ficha_informes <- c(
  
  plantilla_ficha_informes,
  
  "",
  
  "---",
  
  "",
  
  "**Fin de la ficha técnica individualizada.**",
  
  ""
)

# ------------------------------------------------------------
# 12.6.6.6.7. Escritura y validación de la plantilla
# ------------------------------------------------------------

writeLines(
  
  enc2utf8(plantilla_ficha_informes),
  
  con = ruta_plantilla_ficha_informes,
  
  useBytes = TRUE
)

stopifnot(
  
  file.exists(ruta_plantilla_ficha_informes),
  
  file.info(ruta_plantilla_ficha_informes)$size > 0
)

# Extraer los bloques R y comprobar su sintaxis
# sin ejecutar todavía la plantilla.

archivo_validacion_plantilla <- tempfile(
  fileext = ".R"
)

knitr::purl(
  
  input = ruta_plantilla_ficha_informes,
  
  output = archivo_validacion_plantilla,
  
  documentation = 0,
  
  quiet = TRUE
)

sintaxis_plantilla_correcta <- tryCatch(
  
  {
    
    parse(
      file = archivo_validacion_plantilla,
      encoding = "UTF-8"
    )
    
    TRUE
  },
  
  error = function(e) {
    
    message(conditionMessage(e))
    
    FALSE
  }
)

unlink(archivo_validacion_plantilla)

control_plantilla_ficha <- data.frame(
  
  Archivo = ruta_plantilla_ficha_informes,
  
  Existe = file.exists(
    ruta_plantilla_ficha_informes
  ),
  
  Tamano_bytes = file.info(
    ruta_plantilla_ficha_informes
  )$size,
  
  N_lineas = length(
    readLines(
      ruta_plantilla_ficha_informes,
      warn = FALSE
    )
  ),
  
  Sintaxis_correcta = sintaxis_plantilla_correcta,
  
  stringsAsFactors = FALSE
)

stopifnot(
  
  control_plantilla_ficha$Existe,
  
  control_plantilla_ficha$Tamano_bytes > 0,
  
  control_plantilla_ficha$Sintaxis_correcta
)

print(control_plantilla_ficha)


# ============================================================
# 12.6.6.7. FUNCIÓN DE GENERACIÓN DE DOCUMENTOS WORD Y PDF
# ============================================================

# ------------------------------------------------------------
# 12.6.6.7.1. Conversión de documentos Word a PDF
# ------------------------------------------------------------

convertir_word_pdf_informes <- function(
    archivo_word,
    directorio_salida = dirname(archivo_word)
) {
  
  stopifnot(
    
    file.exists(archivo_word),
    
    entorno_pdf_preparado
  )
  
  dir.create(
    
    directorio_salida,
    
    recursive = TRUE,
    
    showWarnings = FALSE
  )
  
  archivo_word <- normalizePath(
    
    archivo_word,
    
    winslash = "/",
    
    mustWork = TRUE
  )
  
  directorio_salida <- normalizePath(
    
    directorio_salida,
    
    winslash = "/",
    
    mustWork = TRUE
  )
  
  archivo_pdf <- file.path(
    
    directorio_salida,
    
    paste0(
      
      tools::file_path_sans_ext(
        basename(archivo_word)
      ),
      
      ".pdf"
    )
  )
  
  # Utilizar un perfil temporal de LibreOffice
  # independiente de la sesión gráfica del usuario.
  
  perfil_temporal <- tempfile(
    pattern = "libreoffice_informes_"
  )
  
  dir.create(perfil_temporal)
  
  on.exit(
    
    unlink(
      perfil_temporal,
      recursive = TRUE
    ),
    
    add = TRUE
  )
  
  perfil_temporal <- normalizePath(
    
    perfil_temporal,
    
    winslash = "/",
    
    mustWork = TRUE
  )
  
  # Convertir la ruta a URI file://
  
  ruta_uri <- utils::URLencode(
    perfil_temporal,
    reserved = FALSE
  )
  
  uri_perfil <- paste0(
    
    if (
      grepl("^[A-Za-z]:/", ruta_uri)
    ) {
      "file:///"
    } else {
      "file://"
    },
    
    ruta_uri
  )
  
  # Eliminar un PDF anterior para evitar que un
  # archivo antiguo se interprete como resultado
  # de una nueva conversión.
  
  if (file.exists(archivo_pdf)) {
    unlink(archivo_pdf)
  }
  
  argumentos <- c(
    
    shQuote(
      paste0(
        "-env:UserInstallation=",
        uri_perfil
      )
    ),
    
    "--headless",
    
    "--convert-to",
    
    "pdf",
    
    "--outdir",
    
    shQuote(directorio_salida),
    
    shQuote(archivo_word)
  )
  
  salida <- ejecutar_libreoffice_informes(
    argumentos
  )
  
  if (
    !file.exists(archivo_pdf) ||
    file.info(archivo_pdf)$size <= 0
  ) {
    
    stop(
      
      paste(
        
        "No se ha generado correctamente el PDF.",
        
        paste(
          salida,
          collapse = "\n"
        )
      )
    )
  }
  
  # Verificar la cabecera del archivo PDF
  
  conexion <- file(
    archivo_pdf,
    open = "rb"
  )
  
  cabecera <- tryCatch(
    
    readBin(
      conexion,
      what = "raw",
      n = 5L
    ),
    
    finally = close(conexion)
  )
  
  stopifnot(
    identical(
      rawToChar(cabecera),
      "%PDF-"
    )
  )
  
  invisible(archivo_pdf)
}

# ------------------------------------------------------------
# 12.6.6.7.2. Generación de la ficha individualizada
# ------------------------------------------------------------

generar_ficha_invernadero <- function(
    proyecto,
    id_invernadero,
    generar_pdf = FALSE
) {
  
  stopifnot(
    
    proyecto %in% proyectos_informes,
    
    id_invernadero %in%
      names(
        tablas_presentacion_fichas_informes[[proyecto]]
      ),
    
    entorno_word_preparado,
    
    file.exists(
      ruta_plantilla_ficha_informes
    )
  )
  
  if (generar_pdf) {
    
    stopifnot(
      entorno_pdf_preparado
    )
  }
  
  raiz_proyecto <- normalizePath(
    
    getwd(),
    
    winslash = "/",
    
    mustWork = TRUE
  )
  
  registro <- registro_fichas_informes[[proyecto]]
  
  posicion <- match(
    id_invernadero,
    registro$ID_invernadero
  )
  
  stopifnot(
    !is.na(posicion)
  )
  
  nombre_ficha <- registro$Nombre_ficha[posicion]
  
  directorio_salida <-
    carpetas_fichas_informes[[proyecto]][[id_invernadero]][["general"]]
  
  directorio_salida <- normalizePath(
    
    directorio_salida,
    
    winslash = "/",
    
    mustWork = TRUE
  )
  
  plantilla <- normalizePath(
    
    ruta_plantilla_ficha_informes,
    
    winslash = "/",
    
    mustWork = TRUE
  )
  
  archivo_word <- file.path(
    
    directorio_salida,
    
    paste0(
      nombre_ficha,
      ".docx"
    )
  )
  
  message(
    "Generando ficha Word: ",
    proyecto,
    " / ",
    id_invernadero
  )
  
  # La plantilla utiliza los objetos y funciones
  # preparados previamente en el script 12.
  
  entorno_render <- new.env(
    parent = environment(generar_ficha_invernadero)
  )
  
  archivo_generado <- rmarkdown::render(
    
    input = plantilla,
    
    output_format = "word_document",
    
    output_file = basename(archivo_word),
    
    output_dir = directorio_salida,
    
    knit_root_dir = raiz_proyecto,
    
    params = list(
      
      proyecto = proyecto,
      
      id_invernadero = id_invernadero,
      
      raiz_proyecto = raiz_proyecto
    ),
    
    envir = entorno_render,
    
    clean = TRUE,
    
    quiet = TRUE,
    
    encoding = "UTF-8"
  )
  
  stopifnot(
    
    file.exists(archivo_generado),
    
    file.info(archivo_generado)$size > 0
  )
  
  # Comprobar que el documento Word es legible
  # mediante officer.
  
  documento <- officer::read_docx(
    path = archivo_generado
  )
  
  contenido <- officer::docx_summary(
    documento
  )
  
  stopifnot(
    nrow(contenido) > 0
  )
  
  archivo_pdf <- NA_character_
  
  if (generar_pdf) {
    
    message(
      "Convirtiendo ficha a PDF: ",
      id_invernadero
    )
    
    archivo_pdf <- convertir_word_pdf_informes(
      archivo_generado,
      directorio_salida
    )
  }
  
  resultado <- data.frame(
    
    Proyecto = proyecto,
    
    ID_invernadero = id_invernadero,
    
    Archivo_Word = normalizePath(
      archivo_generado,
      winslash = "/"
    ),
    
    Word_generado = file.exists(
      archivo_generado
    ),
    
    Word_bytes = file.info(
      archivo_generado
    )$size,
    
    Archivo_PDF = archivo_pdf,
    
    PDF_generado = if (generar_pdf) {
      file.exists(archivo_pdf)
    } else {
      FALSE
    },
    
    PDF_bytes = if (generar_pdf) {
      file.info(archivo_pdf)$size
    } else {
      NA_real_
    },
    
    stringsAsFactors = FALSE
  )
  
  resultado
}

# ------------------------------------------------------------
# 12.6.6.7.3. Control final de preparación de documentos
# ------------------------------------------------------------

control_preparacion_documentos_fichas <- data.frame(
  
  N_proyectos = length(
    proyectos_informes
  ),
  
  N_fichas_preparadas = nrow(
    control_funciones_presentacion
  ),
  
  Funciones_presentacion_correctas = all(
    control_funciones_presentacion$Tablas_correctas
  ),
  
  Tablas_sin_NA = all(
    control_funciones_presentacion$Sin_NA_presentacion
  ),
  
  Figuras_disponibles = all(
    control_funciones_presentacion$Figuras_disponibles
  ),
  
  Textos_completos = all(
    control_textos_fichas$Textos_completos
  ),
  
  Plantilla_disponible = file.exists(
    ruta_plantilla_ficha_informes
  ),
  
  Sintaxis_plantilla_correcta =
    sintaxis_plantilla_correcta,
  
  Funcion_generacion_word = is.function(
    generar_ficha_invernadero
  ),
  
  Funcion_conversion_pdf = is.function(
    convertir_word_pdf_informes
  ),
  
  Entorno_Word_preparado =
    entorno_word_preparado,
  
  Entorno_PDF_preparado =
    entorno_pdf_preparado
)

stopifnot(
  
  control_preparacion_documentos_fichas$N_proyectos == 2,
  
  control_preparacion_documentos_fichas$N_fichas_preparadas == 23,
  
  all(
    unlist(
      control_preparacion_documentos_fichas[
        ,
        -(1:2),
        drop = FALSE
      ]
    )
  )
)

print(control_preparacion_documentos_fichas)

cat(
  
  "\n============================================\n",
  
  "PREPARACIÓN DE LAS FICHAS COMPLETADA\n",
  
  "============================================\n",
  
  "Proyectos: 2\n",
  
  "Fichas preparadas: 23\n",
  
  "Plantilla R Markdown disponible.\n",
  
  "Funciones de generación Word y PDF disponibles.\n",
  
  "Pendiente: generación y revisión de fichas piloto.\n",
  
  "============================================\n"
)

# ============================================================
# 12.6.7. GENERACIÓN Y REVISIÓN DE LAS FICHAS PILOTO
# ============================================================

# ------------------------------------------------------------
# 12.6.7.1. Selección y generación de las fichas piloto
# ------------------------------------------------------------

seleccion_fichas_piloto <- data.frame(
  
  Proyecto = c(
    "PROSUELO",
    "FIGURA",
    "FIGURA"
  ),
  
  ID_invernadero = c(
    "AB__AB1",
    "FAO__FAO1",
    "FUN__FUN1"
  ),
  
  stringsAsFactors = FALSE
)

# Generación de las fichas piloto en formato Word.
# No se generan todavía los documentos PDF.

control_fichas_piloto <- do.call(
  
  rbind,
  
  lapply(
    
    seq_len(nrow(seleccion_fichas_piloto)),
    
    function(i) {
      
      generar_ficha_invernadero(
        
        proyecto =
          seleccion_fichas_piloto$Proyecto[i],
        
        id_invernadero =
          seleccion_fichas_piloto$ID_invernadero[i],
        
        generar_pdf = FALSE
      )
    }
  )
)

rownames(control_fichas_piloto) <- NULL

# Validación de los documentos generados

stopifnot(
  
  nrow(control_fichas_piloto) == 3,
  
  all(control_fichas_piloto$Word_generado),
  
  all(control_fichas_piloto$Word_bytes > 0),
  
  all(file.exists(control_fichas_piloto$Archivo_Word)),
  
  !anyDuplicated(control_fichas_piloto$Archivo_Word)
)

# Mostrar el control de generación

print(
  
  control_fichas_piloto[
    ,
    c(
      "Proyecto",
      "ID_invernadero",
      "Word_generado",
      "Word_bytes"
    )
  ]
)

# Mostrar las rutas de los documentos

cat(
  
  "\nDOCUMENTOS WORD GENERADOS:\n\n",
  
  paste(
    control_fichas_piloto$Archivo_Word,
    collapse = "\n\n"
  ),
  
  "\n"
)

# ------------------------------------------------------------
# 12.6.7.1.1. Validación de las imágenes de las fichas piloto
# ------------------------------------------------------------

control_fichas_piloto$Imagenes_esperadas <- 8L

control_fichas_piloto$Imagenes_incorporadas <- vapply(
  
  control_fichas_piloto$Archivo_Word,
  
  function(archivo) {
    
    contenido <- unzip(
      archivo,
      list = TRUE
    )
    
    sum(
      grepl(
        "^word/media/.*\\.png$",
        contenido$Name,
        ignore.case = TRUE
      )
    )
  },
  
  integer(1)
)

control_fichas_piloto$Imagenes_completas <-
  control_fichas_piloto$Imagenes_incorporadas ==
  control_fichas_piloto$Imagenes_esperadas

# Validación conjunta

stopifnot(
  
  nrow(control_fichas_piloto) == 3,
  
  all(control_fichas_piloto$Word_generado),
  
  all(control_fichas_piloto$Word_bytes > 0),
  
  all(control_fichas_piloto$Imagenes_completas)
)

# Mostrar el control final

print(
  
  control_fichas_piloto[
    ,
    c(
      "Proyecto",
      "ID_invernadero",
      "Word_generado",
      "Word_bytes",
      "Imagenes_esperadas",
      "Imagenes_incorporadas",
      "Imagenes_completas"
    )
  ]
)

# ------------------------------------------------------------
# 12.6.7.3. Conversión y validación de las fichas piloto en PDF
# ------------------------------------------------------------

control_fichas_piloto$Archivo_PDF <- vapply(
  
  control_fichas_piloto$Archivo_Word,
  
  function(archivo_word) {
    
    convertir_word_pdf_informes(
      
      archivo_word = archivo_word,
      
      directorio_salida = dirname(archivo_word)
    )
  },
  
  character(1)
)

# Comprobar la existencia de los documentos PDF

control_fichas_piloto$PDF_generado <- file.exists(
  control_fichas_piloto$Archivo_PDF
)

# Comprobar el tamaño de los documentos PDF

control_fichas_piloto$PDF_bytes <- file.info(
  control_fichas_piloto$Archivo_PDF
)$size

# Validación de la cabecera de los documentos PDF

control_fichas_piloto$PDF_valido <- vapply(
  
  control_fichas_piloto$Archivo_PDF,
  
  function(archivo) {
    
    if (!file.exists(archivo)) {
      return(FALSE)
    }
    
    conexion <- file(
      archivo,
      open = "rb"
    )
    
    on.exit(close(conexion))
    
    cabecera <- readBin(
      conexion,
      what = "raw",
      n = 5L
    )
    
    identical(
      cabecera,
      charToRaw("%PDF-")
    )
  },
  
  logical(1)
)

# Validación conjunta de las fichas piloto

stopifnot(
  
  nrow(control_fichas_piloto) == 3L,
  
  all(control_fichas_piloto$Word_generado),
  
  all(control_fichas_piloto$Imagenes_completas),
  
  all(control_fichas_piloto$PDF_generado),
  
  all(control_fichas_piloto$PDF_bytes > 0),
  
  all(control_fichas_piloto$PDF_valido),
  
  !anyDuplicated(control_fichas_piloto$Archivo_PDF)
)

# Mostrar los resultados de la validación

print(
  
  control_fichas_piloto[
    ,
    c(
      "Proyecto",
      "ID_invernadero",
      "Word_generado",
      "Imagenes_completas",
      "PDF_generado",
      "PDF_bytes",
      "PDF_valido"
    )
  ]
)

cat(
  
  "\n============================================\n",
  " FICHAS PILOTO GENERADAS EN WORD Y PDF\n",
  "============================================\n",
  "Documentos Word: ",
  sum(control_fichas_piloto$Word_generado),
  "\n",
  "Documentos PDF: ",
  sum(control_fichas_piloto$PDF_generado),
  "\n",
  "Pendiente: revisión visual de los PDF.\n",
  
  sep = ""
)

# ============================================================
# 12.6.8. GENERACIÓN DEFINITIVA DE LAS FICHAS INDIVIDUALIZADAS
# ============================================================

# ------------------------------------------------------------
# 12.6.8.1. Registro conjunto de fichas
# ------------------------------------------------------------

registro_fichas_definitivas <- do.call(
  
  rbind,
  
  lapply(
    
    proyectos_informes,
    
    function(proyecto) {
      
      registro_fichas_informes[[proyecto]]
    }
  )
)

rownames(registro_fichas_definitivas) <- NULL

stopifnot(
  
  nrow(registro_fichas_definitivas) == 23L,
  
  !anyDuplicated(
    registro_fichas_definitivas[
      ,
      c("Proyecto", "ID_invernadero")
    ]
  ),
  
  sum(registro_fichas_definitivas$N_muestras) == 69L
)


# ------------------------------------------------------------
# 12.6.8.2. Generación automatizada de documentos Word y PDF
# ------------------------------------------------------------

resultados_generacion_fichas <- vector(
  
  mode = "list",
  
  length = nrow(registro_fichas_definitivas)
)

tiempo_inicio_fichas <- Sys.time()

for (i in seq_len(nrow(registro_fichas_definitivas))) {
  
  proyecto <- registro_fichas_definitivas$Proyecto[i]
  
  id_invernadero <-
    registro_fichas_definitivas$ID_invernadero[i]
  
  cat(
    
    "\n[", i, "/", nrow(registro_fichas_definitivas), "] ",
    
    proyecto, " - ", id_invernadero, "\n",
    
    sep = ""
  )
  
  resultados_generacion_fichas[[i]] <- tryCatch(
    
    {
      
      resultado <- generar_ficha_invernadero(
        
        proyecto = proyecto,
        
        id_invernadero = id_invernadero,
        
        generar_pdf = TRUE
      )
      
      resultado$Error <- NA_character_
      
      cat("Generación completada.\n")
      
      resultado
    },
    
    error = function(e) {
      
      cat(
        "ERROR: ",
        conditionMessage(e),
        "\n",
        sep = ""
      )
      
      data.frame(
        
        Proyecto = proyecto,
        
        ID_invernadero = id_invernadero,
        
        Archivo_Word = NA_character_,
        
        Word_generado = FALSE,
        
        Word_bytes = NA_real_,
        
        Archivo_PDF = NA_character_,
        
        PDF_generado = FALSE,
        
        PDF_bytes = NA_real_,
        
        Error = conditionMessage(e),
        
        stringsAsFactors = FALSE
      )
    }
  )
}

control_fichas_definitivas <- do.call(
  
  rbind,
  
  resultados_generacion_fichas
)

rownames(control_fichas_definitivas) <- NULL

tiempo_fin_fichas <- Sys.time()

duracion_generacion_fichas <- difftime(
  
  tiempo_fin_fichas,
  
  tiempo_inicio_fichas,
  
  units = "mins"
)


# ------------------------------------------------------------
# 12.6.8.3. Validación de los documentos generados
# ------------------------------------------------------------

# Comprobar la incorporación de las ocho figuras previstas
# en cada documento Word.

control_fichas_definitivas$Imagenes_esperadas <- 8L

control_fichas_definitivas$Imagenes_incorporadas <- vapply(
  
  control_fichas_definitivas$Archivo_Word,
  
  function(archivo) {
    
    if (is.na(archivo) || !file.exists(archivo)) {
      
      return(0L)
    }
    
    contenido <- unzip(
      
      archivo,
      
      list = TRUE
    )
    
    sum(
      
      grepl(
        
        "^word/media/.*\\.png$",
        
        contenido$Name,
        
        ignore.case = TRUE
      )
    )
  },
  
  integer(1)
)

control_fichas_definitivas$Imagenes_completas <-
  control_fichas_definitivas$Imagenes_incorporadas ==
  control_fichas_definitivas$Imagenes_esperadas


# Comprobar la cabecera de los documentos PDF.

control_fichas_definitivas$PDF_valido <- vapply(
  
  control_fichas_definitivas$Archivo_PDF,
  
  function(archivo) {
    
    if (is.na(archivo) || !file.exists(archivo)) {
      
      return(FALSE)
    }
    
    conexion <- file(
      
      archivo,
      
      open = "rb"
    )
    
    on.exit(close(conexion))
    
    cabecera <- readBin(
      
      conexion,
      
      what = "raw",
      
      n = 5L
    )
    
    identical(
      
      cabecera,
      
      charToRaw("%PDF-")
    )
  },
  
  logical(1)
)


# Validación individual conjunta.

control_fichas_definitivas$Ficha_completa <- with(
  
  control_fichas_definitivas,
  
  Word_generado &
    
    PDF_generado &
    
    file.exists(Archivo_Word) &
    
    file.exists(Archivo_PDF) &
    
    !is.na(Word_bytes) &
    
    Word_bytes > 0 &
    
    !is.na(PDF_bytes) &
    
    PDF_bytes > 0 &
    
    Imagenes_completas &
    
    PDF_valido &
    
    is.na(Error)
)


# ------------------------------------------------------------
# 12.6.8.4. Resumen de generación por proyecto
# ------------------------------------------------------------

resumen_fichas_definitivas <- do.call(
  
  rbind,
  
  lapply(
    
    proyectos_informes,
    
    function(proyecto) {
      
      tabla <- control_fichas_definitivas[
        
        control_fichas_definitivas$Proyecto == proyecto,
        
        ,
        
        drop = FALSE
      ]
      
      data.frame(
        
        Proyecto = proyecto,
        
        Fichas_esperadas = nrow(
          registro_fichas_informes[[proyecto]]
        ),
        
        Word_generados = sum(tabla$Word_generado),
        
        PDF_generados = sum(tabla$PDF_generado),
        
        Fichas_completas = sum(tabla$Ficha_completa),
        
        Fichas_con_error = sum(!tabla$Ficha_completa),
        
        Imagenes_incorporadas = sum(
          tabla$Imagenes_incorporadas
        ),
        
        stringsAsFactors = FALSE
      )
    }
  )
)

rownames(resumen_fichas_definitivas) <- NULL


# ------------------------------------------------------------
# 12.6.8.5. Exportación del registro de documentos
# ------------------------------------------------------------

for (proyecto in proyectos_informes) {
  
  registro_proyecto <- control_fichas_definitivas[
    
    control_fichas_definitivas$Proyecto == proyecto,
    
    ,
    
    drop = FALSE
  ]
  
  archivo_registro <- file.path(
    
    carpetas_informes[[proyecto]][["tablas"]],
    
    "control_fichas_definitivas.csv"
  )
  
  write.csv(
    
    registro_proyecto,
    
    file = archivo_registro,
    
    row.names = FALSE,
    
    fileEncoding = "UTF-8"
  )
  
  stopifnot(
    
    file.exists(archivo_registro),
    
    file.info(archivo_registro)$size > 0
  )
}


# ------------------------------------------------------------
# 12.6.8.6. Control final de las fichas individualizadas
# ------------------------------------------------------------

print(resumen_fichas_definitivas)

fichas_con_error <- control_fichas_definitivas[
  
  !control_fichas_definitivas$Ficha_completa,
  
  ,
  
  drop = FALSE
]

if (nrow(fichas_con_error) > 0L) {
  
  print(fichas_con_error)
}

stopifnot(
  
  nrow(control_fichas_definitivas) == 23L,
  
  all(control_fichas_definitivas$Ficha_completa),
  
  sum(control_fichas_definitivas$Word_generado) == 23L,
  
  sum(control_fichas_definitivas$PDF_generado) == 23L,
  
  sum(control_fichas_definitivas$Imagenes_incorporadas) == 184L,
  
  !anyDuplicated(control_fichas_definitivas$Archivo_Word),
  
  !anyDuplicated(control_fichas_definitivas$Archivo_PDF),
  
  nrow(fichas_con_error) == 0L
)

cat(
  
  "\n============================================\n",
  " FICHAS INDIVIDUALIZADAS COMPLETADAS\n",
  "============================================\n",
  
  "Proyectos: ", length(proyectos_informes), "\n",
  
  "Invernaderos: ", nrow(control_fichas_definitivas), "\n",
  
  "Documentos Word: ",
  sum(control_fichas_definitivas$Word_generado), "\n",
  
  "Documentos PDF: ",
  sum(control_fichas_definitivas$PDF_generado), "\n",
  
  "Figuras incorporadas en Word: ",
  sum(control_fichas_definitivas$Imagenes_incorporadas), "\n",
  
  "Fichas completas: ",
  sum(control_fichas_definitivas$Ficha_completa), "\n",
  
  "Fichas con error: ", nrow(fichas_con_error), "\n",
  
  "Tiempo de generación (minutos): ",
  round(as.numeric(duracion_generacion_fichas), 2), "\n",
  
  "============================================\n",
  
  sep = ""
)

# ============================================================
# 12.7. ELABORACIÓN DE LOS INFORMES TÉCNICOS GENERALES
# ============================================================

# ------------------------------------------------------------
# 12.7.1. Definición de la estructura de los informes generales
# ------------------------------------------------------------

# Estructura común aprobada para PROSUELO y FIGURA:
#
# Portada
# Resumen ejecutivo
# 1. Introducción
# 2. Objetivos
# 3. Materiales y métodos
# 4. Caracterización del muestreo y manejo
# 5. Caracterización edáfica
# 6. Diversidad microbiológica
# 7. Composición taxonómica
# 8. Caracterización de arqueas
# 9. Potencial funcional procariota
# 10. Potencial funcional fúngico
# 11. Integración multivariante
# 12. Discusión integrada
# 13. Limitaciones del estudio
# 14. Conclusiones
# Referencias bibliográficas
# Anexos


# ============================================================
# 12.7.2. PREPARACIÓN DE LOS CONTENIDOS DE LOS INFORMES
# ============================================================

# ------------------------------------------------------------
# 12.7.2.1. Recopilación de los resultados generales
# ------------------------------------------------------------

recopilar_resultados_informe_general <- function(proyecto) {
  
  stopifnot(
    proyecto %in% proyectos_informes
  )
  
  muestreo <- tablas_muestreo_informes[[proyecto]]
  
  identificacion <- data.frame(
    Proyecto = proyecto,
    N_propietarios = length(unique(muestreo$Owner_id)),
    N_invernaderos = nrow(muestreo),
    N_muestras = sum(muestreo$N_muestras),
    Min_muestras_invernadero = min(muestreo$N_muestras),
    Max_muestras_invernadero = max(muestreo$N_muestras),
    Invernaderos_muestra_unica = sum(muestreo$N_muestras == 1),
    stringsAsFactors = FALSE
  )
  
  resultados <- list(
    
    identificacion = identificacion,
    
    muestreo = muestreo,
    
    manejo = tablas_manejo_informes[[proyecto]],
    
    edafica = tablas_edaficas_informes[[proyecto]],
    
    textura = tablas_presentacion_textura_informes[[proyecto]],
    
    diversidad_alfa = tablas_alfa_informes[[proyecto]],
    
    diversidad_beta = tablas_beta_informes[[proyecto]],
    
    taxonomia = tablas_taxonomicas_informes[[proyecto]],
    
    arqueas = tablas_arqueas_informes[[proyecto]],
    
    picrust2_calidad = tablas_calidad_picrust2_informes[[proyecto]],
    
    picrust2_panel = tablas_panel_biogeoquimico_informes[[proyecto]],
    
    metacyc = tablas_metacyc_informes[[proyecto]],
    
    metacyc_predominantes =
      perfiles_predominantes_metacyc_informes[[proyecto]],
    
    funguild_cobertura = tablas_cobertura_funguild_informes[[proyecto]],
    
    funguild_gremios = tablas_gremios_funguild_informes[[proyecto]],
    
    funguild_predominantes =
      perfiles_predominantes_funguild_informes[[proyecto]],
    
    integracion = tablas_integracion_informes[[proyecto]]
  )
  
  stopifnot(
    length(resultados) == 17L,
    !any(vapply(resultados, is.null, logical(1)))
  )
  
  resultados
}


resultados_informes_generales <- setNames(
  
  lapply(
    proyectos_informes,
    recopilar_resultados_informe_general
  ),
  
  proyectos_informes
)


# ------------------------------------------------------------
# 12.7.2.2. Registro de las figuras generales
# ------------------------------------------------------------

nombres_figuras_informes_generales <- c(
  
  muestreo = "caracterizacion_muestreo",
  
  manejo = "caracterizacion_manejo",
  
  edafica = "caracterizacion_edafica",
  
  diversidad_alfa = "diversidad_alfa",
  
  diversidad_beta_16s = "diversidad_beta_16S",
  
  diversidad_beta_its = "diversidad_beta_ITS",
  
  filos_16s = "composicion_filos_16S",
  
  familias_16s = "composicion_familias_16S",
  
  filos_its = "composicion_filos_ITS",
  
  familias_its = "composicion_familias_ITS",
  
  arqueas = "abundancia_arqueas",
  
  panel_carbono = "picrust2_panel_C",
  
  panel_nitrogeno = "picrust2_panel_N",
  
  panel_fosforo = "picrust2_panel_P",
  
  panel_azufre = "picrust2_panel_S",
  
  metacyc = "metacyc_rutas_predominantes",
  
  funguild = "funguild_gremios_funcionales",
  
  integracion = "integracion_multivariante"
)


recopilar_figuras_informe_general <- function(proyecto) {
  
  stopifnot(
    proyecto %in% proyectos_informes
  )
  
  archivos <- file.path(
    
    carpetas_informes[[proyecto]][["figuras"]],
    
    paste0(
      nombres_figuras_informes_generales,
      ".png"
    )
  )
  
  names(archivos) <- names(
    nombres_figuras_informes_generales
  )
  
  if (!all(file.exists(archivos))) {
    
    stop(
      paste(
        "Figuras no encontradas:",
        paste(
          archivos[!file.exists(archivos)],
          collapse = "\n"
        )
      )
    )
  }
  
  stopifnot(
    all(file.info(archivos)$size > 0)
  )
  
  rutas <- normalizePath(
    archivos,
    winslash = "/",
    mustWork = TRUE
  )
  
  names(rutas) <- names(archivos)
  
  rutas
}


rutas_figuras_informes_generales <- setNames(
  
  lapply(
    proyectos_informes,
    recopilar_figuras_informe_general
  ),
  
  proyectos_informes
)


# ------------------------------------------------------------
# 12.7.2.3. Validación conjunta de los contenidos recuperados
# ------------------------------------------------------------

control_contenidos_informes_generales <- do.call(
  
  rbind,
  
  lapply(
    
    proyectos_informes,
    
    function(proyecto) {
      
      resultados <- resultados_informes_generales[[proyecto]]
      
      identificacion <- resultados$identificacion
      
      data.frame(
        
        Proyecto = proyecto,
        
        Propietarios = identificacion$N_propietarios,
        
        Invernaderos = identificacion$N_invernaderos,
        
        Muestras = identificacion$N_muestras,
        
        Invernaderos_muestra_unica =
          identificacion$Invernaderos_muestra_unica,
        
        Componentes = length(resultados),
        
        Variables_edaficas = length(
          unique(resultados$edafica$general$Variable)
        ),
        
        Indicadores_alfa = length(
          unique(resultados$diversidad_alfa$general$Variable)
        ),
        
        Fuentes_taxonomicas = length(resultados$taxonomia),
        
        Funciones_panel = nrow(resultados$picrust2_panel$general),
        
        Rutas_MetaCyc = nrow(resultados$metacyc$general),
        
        Figuras = length(
          rutas_figuras_informes_generales[[proyecto]]
        ),
        
        stringsAsFactors = FALSE
      )
    }
  )
)

rownames(control_contenidos_informes_generales) <- NULL


# Validación de las dimensiones esperadas

stopifnot(
  
  nrow(control_contenidos_informes_generales) == 2L,
  
  sum(control_contenidos_informes_generales$Propietarios) == 16L,
  
  sum(control_contenidos_informes_generales$Invernaderos) == 23L,
  
  sum(control_contenidos_informes_generales$Muestras) == 69L,
  
  sum(
    control_contenidos_informes_generales$Invernaderos_muestra_unica
  ) == 3L,
  
  all(control_contenidos_informes_generales$Componentes == 17L),
  
  all(control_contenidos_informes_generales$Variables_edaficas == 17L),
  
  all(control_contenidos_informes_generales$Indicadores_alfa == 10L),
  
  all(control_contenidos_informes_generales$Fuentes_taxonomicas == 4L),
  
  all(control_contenidos_informes_generales$Funciones_panel == 152L),
  
  all(control_contenidos_informes_generales$Rutas_MetaCyc == 572L),
  
  all(control_contenidos_informes_generales$Figuras == 18L)
)


print(control_contenidos_informes_generales)


cat(
  
  "\n============================================\n",
  " CONTENIDOS GENERALES RECOPILADOS\n",
  "============================================\n",
  
  "Proyectos: ", length(proyectos_informes), "\n",
  
  "Componentes por proyecto: 17\n",
  
  "Figuras por proyecto: 18\n",
  
  "Resultados recuperados y validados.\n",
  
  "No se han recalculado los análisis originales.\n",
  
  "============================================\n",
  
  sep = ""
)

# ============================================================
# 12.7.3. PREPARACIÓN DE LAS TABLAS Y FIGURAS GENERALES
# ============================================================

# ------------------------------------------------------------
# 12.7.3.1. Funciones auxiliares de presentación estadística
# ------------------------------------------------------------

presentar_estadisticos_generales <- function(
    tabla,
    denominaciones,
    unidades,
    decimales
) {
  
  columnas_requeridas <- c(
    "N", "Media", "Mediana", "SD",
    "Q1", "Q3", "Minimo", "Maximo"
  )
  
  stopifnot(
    all(columnas_requeridas %in% names(tabla)),
    length(denominaciones) == nrow(tabla),
    length(unidades) == nrow(tabla),
    length(decimales) == nrow(tabla)
  )
  
  formatear_columna <- function(columna) {
    
    vapply(
      
      seq_len(nrow(tabla)),
      
      function(i) {
        
        formatear_numero_informes(
          tabla[[columna]][i],
          decimales = decimales[i]
        )
      },
      
      character(1)
    )
  }
  
  intervalos <- paste(
    
    formatear_columna("Q1"),
    
    formatear_columna("Q3"),
    
    sep = " – "
  )
  
  data.frame(
    
    Indicador = denominaciones,
    
    Unidad = ifelse(
      unidades == "Adimensional",
      "—",
      unidades
    ),
    
    N_invernaderos = tabla$N,
    
    Media = formatear_columna("Media"),
    
    Mediana = formatear_columna("Mediana"),
    
    SD = formatear_columna("SD"),
    
    Q1_Q3 = intervalos,
    
    Minimo = formatear_columna("Minimo"),
    
    Maximo = formatear_columna("Maximo"),
    
    stringsAsFactors = FALSE
  )
}


presentar_tabla_diccionario_general <- function(
    tabla,
    diccionario
) {
  
  stopifnot(
    !anyDuplicated(diccionario$Variable),
    !anyDuplicated(tabla$Variable)
  )
  
  posiciones <- match(
    diccionario$Variable,
    tabla$Variable
  )
  
  stopifnot(
    !anyNA(posiciones)
  )
  
  tabla <- tabla[
    posiciones,
    ,
    drop = FALSE
  ]
  
  presentar_estadisticos_generales(
    
    tabla = tabla,
    
    denominaciones = diccionario$Denominacion,
    
    unidades = diccionario$Unidad,
    
    decimales = diccionario$Decimales
  )
}


# ------------------------------------------------------------
# 12.7.3.2. Identificación, muestreo y manejo
# ------------------------------------------------------------

preparar_caracterizacion_general <- function(proyecto) {
  
  resultados <- resultados_informes_generales[[proyecto]]
  
  identificacion <- resultados$identificacion
  
  tabla_identificacion <- data.frame(
    
    Indicador = c(
      "Proyecto",
      "Propietarios participantes",
      "Invernaderos caracterizados",
      "Muestras analizadas",
      "Mínimo de muestras por invernadero",
      "Máximo de muestras por invernadero",
      "Invernaderos con una única muestra"
    ),
    
    Valor = c(
      proyecto,
      identificacion$N_propietarios,
      identificacion$N_invernaderos,
      identificacion$N_muestras,
      identificacion$Min_muestras_invernadero,
      identificacion$Max_muestras_invernadero,
      identificacion$Invernaderos_muestra_unica
    ),
    
    stringsAsFactors = FALSE
  )
  
  tabla_muestreo <- resultados$muestreo[
    ,
    c(
      "Owner_id",
      "Greenhouse_id",
      "N_muestras"
    ),
    drop = FALSE
  ]
  
  names(tabla_muestreo) <- c(
    "Propietario",
    "Invernadero",
    "N_muestras"
  )
  
  manejo <- resultados$manejo$general
  
  claves_manejo <- paste(
    manejo$Variable,
    manejo$Categoria,
    sep = "__"
  )
  
  claves_diccionario <- paste(
    diccionario_manejo_informes$Variable,
    diccionario_manejo_informes$Categoria,
    sep = "__"
  )
  
  posiciones <- match(
    claves_manejo,
    claves_diccionario
  )
  
  stopifnot(
    !anyNA(posiciones)
  )
  
  tabla_manejo <- data.frame(
    
    Variable =
      diccionario_manejo_informes$Denominacion[posiciones],
    
    Categoria =
      diccionario_manejo_informes$Categoria_presentacion[posiciones],
    
    N_invernaderos = manejo$Invernaderos,
    
    Porcentaje = formatear_numero_informes(
      manejo$Porcentaje,
      decimales = 1L
    ),
    
    stringsAsFactors = FALSE
  )
  
  list(
    
    identificacion = tabla_identificacion,
    
    muestreo = tabla_muestreo,
    
    manejo = tabla_manejo
  )
}


# ------------------------------------------------------------
# 12.7.3.3. Caracterización edáfica y textura
# ------------------------------------------------------------

preparar_edafica_general <- function(proyecto) {
  
  resultados <- resultados_informes_generales[[proyecto]]
  
  tabla_edafica <- presentar_tabla_diccionario_general(
    
    tabla = resultados$edafica$general,
    
    diccionario = diccionario_edafico_informes
  )
  
  tabla_textura <- resultados$textura[
    ,
    c(
      "ID_invernadero",
      "N_muestras",
      "Clases_texturales"
    ),
    drop = FALSE
  ]
  
  names(tabla_textura) <- c(
    "Invernadero",
    "N_muestras",
    "Clases_texturales"
  )
  
  list(
    
    edafica = tabla_edafica,
    
    textura = tabla_textura
  )
}


# ------------------------------------------------------------
# 12.7.3.4. Diversidad microbiológica
# ------------------------------------------------------------

preparar_diversidad_general <- function(proyecto) {
  
  resultados <- resultados_informes_generales[[proyecto]]
  
  tabla_alfa <- resultados$diversidad_alfa$general
  
  diccionario_lecturas <- diccionario_alfa_informes[
    diccionario_alfa_informes$Tipo_indicador ==
      "Profundidad de secuenciación",
    ,
    drop = FALSE
  ]
  
  diccionario_lecturas$Denominacion <-
    diccionario_lecturas$Etiqueta
  
  tabla_lecturas <- presentar_tabla_diccionario_general(
    
    tabla = tabla_alfa[
      tabla_alfa$Variable %in%
        diccionario_lecturas$Variable,
      ,
      drop = FALSE
    ],
    
    diccionario = diccionario_lecturas
  )
  
  tablas_alfa_marcadores <- setNames(
    
    lapply(
      
      c("16S", "ITS"),
      
      function(marcador) {
        
        diccionario <- diccionario_alfa_informes[
          diccionario_alfa_informes$Marcador == marcador &
            diccionario_alfa_informes$Tipo_indicador ==
            "Diversidad alfa",
          ,
          drop = FALSE
        ]
        
        presentar_tabla_diccionario_general(
          
          tabla = tabla_alfa[
            tabla_alfa$Variable %in% diccionario$Variable,
            ,
            drop = FALSE
          ],
          
          diccionario = diccionario
        )
      }
    ),
    
    c("16S", "ITS")
  )
  
  beta <- resultados$diversidad_beta
  
  tabla_beta <- unique(
    
    beta[
      ,
      c(
        "marcador",
        "Porcentaje_PCoA1",
        "Porcentaje_PCoA2",
        "Porcentaje_acumulado"
      ),
      drop = FALSE
    ]
  )
  
  stopifnot(
    nrow(tabla_beta) == 2L,
    setequal(tabla_beta$marcador, c("16S", "ITS"))
  )
  
  tabla_beta <- tabla_beta[
    match(c("16S", "ITS"), tabla_beta$marcador),
    ,
    drop = FALSE
  ]
  
  tabla_beta <- data.frame(
    
    Marcador = tabla_beta$marcador,
    
    PCoA1_pct = formatear_numero_informes(
      tabla_beta$Porcentaje_PCoA1,
      decimales = 2L
    ),
    
    PCoA2_pct = formatear_numero_informes(
      tabla_beta$Porcentaje_PCoA2,
      decimales = 2L
    ),
    
    Acumulada_pct = formatear_numero_informes(
      tabla_beta$Porcentaje_acumulado,
      decimales = 2L
    ),
    
    stringsAsFactors = FALSE
  )
  
  list(
    
    profundidad_secuenciacion = tabla_lecturas,
    
    diversidad_alfa_16s = tablas_alfa_marcadores[["16S"]],
    
    diversidad_alfa_its = tablas_alfa_marcadores[["ITS"]],
    
    diversidad_beta = tabla_beta
  )
}


# ------------------------------------------------------------
# 12.7.3.5. Calidad y cobertura de las predicciones funcionales
# ------------------------------------------------------------

preparar_calidad_funcional_general <- function(proyecto) {
  
  resultados <- resultados_informes_generales[[proyecto]]
  
  tabla_picrust2 <- presentar_tabla_diccionario_general(
    
    tabla = resultados$picrust2_calidad$general,
    
    diccionario = diccionario_picrust2_calidad_informes
  )
  
  tabla_funguild <- presentar_tabla_diccionario_general(
    
    tabla = resultados$funguild_cobertura$general,
    
    diccionario = diccionario_funguild_cobertura_informes
  )
  
  list(
    
    picrust2_calidad = tabla_picrust2,
    
    funguild_cobertura = tabla_funguild
  )
}


# ------------------------------------------------------------
# Recopilación de las primeras tablas de presentación general
# ------------------------------------------------------------

tablas_presentacion_informes_generales <- setNames(
  
  lapply(
    
    proyectos_informes,
    
    function(proyecto) {
      
      c(
        
        preparar_caracterizacion_general(proyecto),
        
        preparar_edafica_general(proyecto),
        
        preparar_diversidad_general(proyecto),
        
        preparar_calidad_funcional_general(proyecto)
      )
    }
  ),
  
  proyectos_informes
)


# ------------------------------------------------------------
# Validación conjunta de las tablas preparadas
# ------------------------------------------------------------

control_tablas_generales_bloque1 <- do.call(
  
  rbind,
  
  lapply(
    
    proyectos_informes,
    
    function(proyecto) {
      
      tablas <- tablas_presentacion_informes_generales[[proyecto]]
      
      data.frame(
        
        Proyecto = proyecto,
        
        Tablas = length(tablas),
        
        Identificacion = nrow(tablas$identificacion),
        
        Muestreo = nrow(tablas$muestreo),
        
        Manejo = nrow(tablas$manejo),
        
        Edafica = nrow(tablas$edafica),
        
        Textura = nrow(tablas$textura),
        
        Lecturas = nrow(tablas$profundidad_secuenciacion),
        
        Alfa_16S = nrow(tablas$diversidad_alfa_16s),
        
        Alfa_ITS = nrow(tablas$diversidad_alfa_its),
        
        Beta = nrow(tablas$diversidad_beta),
        
        PICRUSt2 = nrow(tablas$picrust2_calidad),
        
        FUNGuild = nrow(tablas$funguild_cobertura),
        
        Sin_NA = all(
          
          vapply(
            
            tablas,
            
            function(tabla) {
              !anyNA(tabla)
            },
            
            logical(1)
          )
        ),
        
        stringsAsFactors = FALSE
      )
    }
  )
)

rownames(control_tablas_generales_bloque1) <- NULL


stopifnot(
  
  nrow(control_tablas_generales_bloque1) == 2L,
  
  all(control_tablas_generales_bloque1$Tablas == 11L),
  
  all(control_tablas_generales_bloque1$Identificacion == 7L),
  
  sum(control_tablas_generales_bloque1$Muestreo) == 23L,
  
  all(control_tablas_generales_bloque1$Edafica == 17L),
  
  sum(control_tablas_generales_bloque1$Textura) == 23L,
  
  all(control_tablas_generales_bloque1$Lecturas == 2L),
  
  all(control_tablas_generales_bloque1$Alfa_16S == 4L),
  
  all(control_tablas_generales_bloque1$Alfa_ITS == 4L),
  
  all(control_tablas_generales_bloque1$Beta == 2L),
  
  all(control_tablas_generales_bloque1$PICRUSt2 == 6L),
  
  all(control_tablas_generales_bloque1$FUNGuild == 4L),
  
  all(control_tablas_generales_bloque1$Sin_NA)
)


print(control_tablas_generales_bloque1)

# ------------------------------------------------------------
# 12.7.3.6. Composición taxonómica
# ------------------------------------------------------------

preparar_taxonomia_general <- function(proyecto) {
  
  resultados <- resultados_informes_generales[[proyecto]]
  
  tablas <- setNames(
    
    lapply(
      
      fuentes_taxonomicas_informes,
      
      function(fuente) {
        
        tabla <- resultados$taxonomia[[fuente]]$general
        
        tabla <- tabla[
          order(tabla$Media, decreasing = TRUE),
          ,
          drop = FALSE
        ]
        
        tabla <- head(tabla[tabla$Media > 0, ], 10L)
        
        presentacion <- presentar_estadisticos_generales(
          
          tabla = tabla,
          
          denominaciones = tabla$Taxon,
          
          unidades = rep("%", nrow(tabla)),
          
          decimales = rep(2L, nrow(tabla))
        )
        
        names(presentacion)[1] <- "Taxon"
        
        presentacion
      }
    ),
    
    paste0("taxonomia_", fuentes_taxonomicas_informes)
  )
  
  tablas
}


# ------------------------------------------------------------
# 12.7.3.7. Abundancia relativa de arqueas
# ------------------------------------------------------------

preparar_arqueas_general <- function(proyecto) {
  
  resultados <- resultados_informes_generales[[proyecto]]
  
  tabla <- resultados$arqueas$general
  
  stopifnot(nrow(tabla) == 1L)
  
  presentacion <- presentar_estadisticos_generales(
    
    tabla = tabla,
    
    denominaciones =
      "Abundancia relativa de arqueas respecto a procariotas",
    
    unidades = "%",
    
    decimales = 3L
  )
  
  list(arqueas = presentacion)
}


# ------------------------------------------------------------
# 12.7.3.8. Potencial funcional procariota: panel biogeoquímico
# ------------------------------------------------------------

# Función auxiliar para presentar catálogos funcionales.
# Las abundancias mantienen sus denominadores originales.

presentar_catalogo_funcional_general <- function(
    tabla,
    codigos,
    denominaciones,
    decimales = 3L
) {
  
  stopifnot(
    
    length(codigos) == nrow(tabla),
    
    length(denominaciones) == nrow(tabla),
    
    all(
      c(
        "N",
        "Media",
        "Mediana",
        "Q1",
        "Q3",
        "Prevalencia_pct"
      ) %in% names(tabla)
    )
  )
  
  denominaciones <- as.character(denominaciones)
  
  sin_descripcion <- is.na(denominaciones) |
    !nzchar(trimws(denominaciones))
  
  denominaciones[sin_descripcion] <-
    codigos[sin_descripcion]
  
  data.frame(
    
    Codigo = codigos,
    
    Funcion = denominaciones,
    
    N_invernaderos = tabla$N,
    
    Media_pct = formatear_numero_informes(
      tabla$Media,
      decimales = decimales
    ),
    
    Mediana_pct = formatear_numero_informes(
      tabla$Mediana,
      decimales = decimales
    ),
    
    Q1_Q3_pct = paste(
      
      formatear_numero_informes(
        tabla$Q1,
        decimales = decimales
      ),
      
      formatear_numero_informes(
        tabla$Q3,
        decimales = decimales
      ),
      
      sep = " – "
    ),
    
    Prevalencia_pct = formatear_numero_informes(
      tabla$Prevalencia_pct,
      decimales = 1L
    ),
    
    stringsAsFactors = FALSE
  )
}


preparar_panel_biogeoquimico_general <- function(proyecto) {
  
  resultados <- resultados_informes_generales[[proyecto]]
  
  tabla <- resultados$picrust2_panel$general
  
  stopifnot(
    
    nrow(tabla) == 152L,
    
    !anyNA(tabla$Ubicua),
    
    !anyNA(tabla$No_detectada),
    
    !any(tabla$Ubicua & tabla$No_detectada)
  )
  
  resumen <- list()
  
  contador <- 0L
  
  for (ciclo in names(diccionario_ciclos_informes)) {
    
    for (perfil in names(diccionario_perfiles_funcionales_informes)) {
      
      seleccion <- tabla[
        tabla$ciclo == ciclo &
          tabla$perfil == perfil,
        ,
        drop = FALSE
      ]
      
      if (nrow(seleccion) == 0L) {
        next
      }
      
      contador <- contador + 1L
      
      resumen[[contador]] <- data.frame(
        
        Ciclo = unname(
          diccionario_ciclos_informes[ciclo]
        ),
        
        Perfil = unname(
          diccionario_perfiles_funcionales_informes[perfil]
        ),
        
        Funciones = nrow(seleccion),
        
        Ubicuas = sum(seleccion$Ubicua),
        
        Presencia_parcial = sum(
          !seleccion$Ubicua &
            !seleccion$No_detectada
        ),
        
        No_detectadas = sum(
          seleccion$No_detectada
        ),
        
        stringsAsFactors = FALSE
      )
    }
  }
  
  tabla_resumen <- do.call(rbind, resumen)
  
  rownames(tabla_resumen) <- NULL
  
  stopifnot(
    
    sum(tabla_resumen$Funciones) == 152L,
    
    all(
      tabla_resumen$Funciones ==
        tabla_resumen$Ubicuas +
        tabla_resumen$Presencia_parcial +
        tabla_resumen$No_detectadas
    )
  )
  
  # Catálogo completo, separado por ciclos.
  # Se mantienen diferenciados pathways, EC y KO.
  
  catalogos <- setNames(
    
    lapply(
      
      names(diccionario_ciclos_informes),
      
      function(ciclo) {
        
        seleccion <- tabla[
          tabla$ciclo == ciclo,
          ,
          drop = FALSE
        ]
        
        seleccion <- seleccion[
          order(
            match(
              seleccion$perfil,
              names(diccionario_perfiles_funcionales_informes)
            ),
            seleccion$descripcion,
            seleccion$funcion
          ),
          ,
          drop = FALSE
        ]
        
        presentacion <- presentar_catalogo_funcional_general(
          
          tabla = seleccion,
          
          codigos = seleccion$funcion,
          
          denominaciones = seleccion$descripcion,
          
          decimales = 3L
        )
        
        data.frame(
          
          Perfil = unname(
            diccionario_perfiles_funcionales_informes[
              seleccion$perfil
            ]
          ),
          
          presentacion,
          
          stringsAsFactors = FALSE
        )
      }
    ),
    
    names(diccionario_ciclos_informes)
  )
  
  list(
    
    panel_biogeoquimico_resumen = tabla_resumen,
    
    panel_biogeoquimico_C = catalogos[["C"]],
    
    panel_biogeoquimico_N = catalogos[["N"]],
    
    panel_biogeoquimico_P = catalogos[["P"]],
    
    panel_biogeoquimico_S = catalogos[["S"]]
  )
}


# ------------------------------------------------------------
# 12.7.3.9. Potencial funcional procariota: MetaCyc
# ------------------------------------------------------------

preparar_metacyc_general <- function(proyecto) {
  
  resultados <- resultados_informes_generales[[proyecto]]
  
  tabla <- resultados$metacyc$general
  
  predominantes <-
    resultados$metacyc_predominantes$rutas_predominantes
  
  stopifnot(
    
    nrow(tabla) == 572L,
    
    nrow(predominantes) == 10L,
    
    !anyDuplicated(tabla$Ruta_MetaCyc),
    
    !anyNA(tabla$Ubicua),
    
    !anyNA(tabla$No_detectada)
  )
  
  posiciones <- match(
    
    predominantes$Ruta_MetaCyc,
    
    tabla$Ruta_MetaCyc
  )
  
  stopifnot(!anyNA(posiciones))
  
  tabla_predominantes <- tabla[
    posiciones,
    ,
    drop = FALSE
  ]
  
  resumen <- data.frame(
    
    Indicador = c(
      "Rutas incluidas en el catálogo",
      "Rutas detectadas",
      "Rutas ubicuas",
      "Rutas con presencia parcial",
      "Rutas no detectadas",
      "Abundancia acumulada de las diez rutas predominantes (%)"
    ),
    
    Valor = c(
      
      nrow(tabla),
      
      sum(!tabla$No_detectada),
      
      sum(tabla$Ubicua),
      
      sum(!tabla$Ubicua & !tabla$No_detectada),
      
      sum(tabla$No_detectada),
      
      formatear_numero_informes(
        sum(tabla_predominantes$Media),
        decimales = 2L
      )
    ),
    
    stringsAsFactors = FALSE
  )
  
  tabla_completa <- tabla[
    order(tabla$Media, decreasing = TRUE),
    ,
    drop = FALSE
  ]
  
  list(
    
    metacyc_resumen = resumen,
    
    metacyc_predominantes =
      presentar_catalogo_funcional_general(
        
        tabla = tabla_predominantes,
        
        codigos = tabla_predominantes$Ruta_MetaCyc,
        
        denominaciones = tabla_predominantes$Descripcion,
        
        decimales = 3L
      ),
    
    metacyc_catalogo =
      presentar_catalogo_funcional_general(
        
        tabla = tabla_completa,
        
        codigos = tabla_completa$Ruta_MetaCyc,
        
        denominaciones = tabla_completa$Descripcion,
        
        decimales = 3L
      )
  )
}


# ------------------------------------------------------------
# 12.7.3.10. Potencial funcional fúngico: FUNGuild
# ------------------------------------------------------------

preparar_funguild_general <- function(proyecto) {
  
  resultados <- resultados_informes_generales[[proyecto]]
  
  tabla <- resultados$funguild_gremios$general
  
  predominantes <-
    resultados$funguild_predominantes$gremios_predominantes
  
  stopifnot(
    
    nrow(predominantes) == 10L,
    
    !anyDuplicated(tabla$Gremio)
  )
  
  posiciones <- match(
    
    predominantes$Gremio,
    
    tabla$Gremio
  )
  
  stopifnot(!anyNA(posiciones))
  
  tabla_predominantes <- tabla[
    posiciones,
    ,
    drop = FALSE
  ]
  
  tabla_completa <- tabla[
    order(tabla$Media, decreasing = TRUE),
    ,
    drop = FALSE
  ]
  
  presentar_gremios <- function(tabla) {
    
    presentacion <- presentar_catalogo_funcional_general(
      
      tabla = tabla,
      
      codigos = tabla$Gremio,
      
      denominaciones = tabla$Gremio,
      
      decimales = 2L
    )
    
    presentacion$Codigo <- NULL
    
    names(presentacion)[1] <- "Gremio"
    
    presentacion
  }
  
  resumen <- data.frame(
    
    Indicador = c(
      "Gremios incluidos en el catálogo",
      "Gremios detectados",
      "Gremios ubicuos",
      "Gremios con presencia parcial",
      "Gremios no detectados",
      "Abundancia acumulada de los diez gremios predominantes (%)"
    ),
    
    Valor = c(
      
      nrow(tabla),
      
      sum(!tabla$No_detectado),
      
      sum(tabla$Ubicuo),
      
      sum(!tabla$Ubicuo & !tabla$No_detectado),
      
      sum(tabla$No_detectado),
      
      formatear_numero_informes(
        sum(tabla_predominantes$Media),
        decimales = 2L
      )
    ),
    
    stringsAsFactors = FALSE
  )
  
  list(
    
    funguild_resumen = resumen,
    
    funguild_predominantes =
      presentar_gremios(tabla_predominantes),
    
    funguild_catalogo =
      presentar_gremios(tabla_completa)
  )
}


# ------------------------------------------------------------
# 12.7.3.11. Integración multivariante
# ------------------------------------------------------------

preparar_integracion_general <- function(proyecto) {
  
  resultados <- resultados_informes_generales[[proyecto]]
  
  general <- resultados$integracion$general
  
  individual <- resultados$integracion$contextualizacion
  
  tabla_grupos <- data.frame(
    
    Grupo = as.character(general$Grupo),
    
    N_invernaderos = general$N_invernaderos,
    
    Porcentaje = formatear_numero_informes(
      general$Porcentaje,
      decimales = 1L
    ),
    
    stringsAsFactors = FALSE
  )
  
  tabla_individual <- data.frame(
    
    Invernadero = individual$ID_invernadero,
    
    Grupo = as.character(individual$Grupo),
    
    Silueta = formatear_numero_informes(
      individual$Silueta,
      decimales = 3L
    ),
    
    PCoA1 = formatear_numero_informes(
      individual$PCoA1,
      decimales = 4L
    ),
    
    PCoA2 = formatear_numero_informes(
      individual$PCoA2,
      decimales = 4L
    ),
    
    Distancia_media = formatear_numero_informes(
      individual$Distancia_media_proyecto,
      decimales = 3L
    ),
    
    Distancia_proximo = formatear_numero_informes(
      individual$Distancia_invernadero_proximo,
      decimales = 3L
    ),
    
    stringsAsFactors = FALSE
  )
  
  stopifnot(
    
    sum(tabla_grupos$N_invernaderos) ==
      nrow(individual)
  )
  
  list(
    
    integracion_grupos = tabla_grupos,
    
    integracion_invernaderos = tabla_individual
  )
}


# ------------------------------------------------------------
# Recopilación definitiva de las tablas de presentación
# ------------------------------------------------------------

for (proyecto in proyectos_informes) {
  
  # Conservar exclusivamente las once tablas del primer bloque.
  # Permite repetir esta sección sin duplicar componentes.
  
  tablas_iniciales <-
    tablas_presentacion_informes_generales[[proyecto]][
      c(
        "identificacion",
        "muestreo",
        "manejo",
        "edafica",
        "textura",
        "profundidad_secuenciacion",
        "diversidad_alfa_16s",
        "diversidad_alfa_its",
        "diversidad_beta",
        "picrust2_calidad",
        "funguild_cobertura"
      )
    ]
  
  tablas_presentacion_informes_generales[[proyecto]] <- c(
    
    tablas_iniciales,
    
    preparar_taxonomia_general(proyecto),
    
    preparar_arqueas_general(proyecto),
    
    preparar_panel_biogeoquimico_general(proyecto),
    
    preparar_metacyc_general(proyecto),
    
    preparar_funguild_general(proyecto),
    
    preparar_integracion_general(proyecto)
  )
}


# ------------------------------------------------------------
# Validación de las tablas definitivas
# ------------------------------------------------------------

control_tablas_generales_definitivas <- do.call(
  
  rbind,
  
  lapply(
    
    proyectos_informes,
    
    function(proyecto) {
      
      tablas <- tablas_presentacion_informes_generales[[proyecto]]
      
      data.frame(
        
        Proyecto = proyecto,
        
        Tablas = length(tablas),
        
        Taxonomia = sum(
          grepl("^taxonomia_", names(tablas))
        ),
        
        Arqueas = nrow(tablas$arqueas),
        
        Panel_C = nrow(tablas$panel_biogeoquimico_C),
        
        Panel_N = nrow(tablas$panel_biogeoquimico_N),
        
        Panel_P = nrow(tablas$panel_biogeoquimico_P),
        
        Panel_S = nrow(tablas$panel_biogeoquimico_S),
        
        MetaCyc_predominantes =
          nrow(tablas$metacyc_predominantes),
        
        MetaCyc_catalogo =
          nrow(tablas$metacyc_catalogo),
        
        FUNGuild_predominantes =
          nrow(tablas$funguild_predominantes),
        
        FUNGuild_catalogo =
          nrow(tablas$funguild_catalogo),
        
        Grupos =
          nrow(tablas$integracion_grupos),
        
        Integracion_invernaderos =
          nrow(tablas$integracion_invernaderos),
        
        Sin_NA = all(
          vapply(
            tablas,
            function(tabla) {
              !anyNA(tabla)
            },
            logical(1)
          )
        ),
        
        Sin_duplicados =
          !anyDuplicated(names(tablas)),
        
        stringsAsFactors = FALSE
      )
    }
  )
)

rownames(control_tablas_generales_definitivas) <- NULL

stopifnot(
  
  all(control_tablas_generales_definitivas$Tablas == 29L),
  
  all(control_tablas_generales_definitivas$Taxonomia == 4L),
  
  all(control_tablas_generales_definitivas$Arqueas == 1L),
  
  all(control_tablas_generales_definitivas$Panel_C == 51L),
  
  all(control_tablas_generales_definitivas$Panel_N == 34L),
  
  all(control_tablas_generales_definitivas$Panel_P == 29L),
  
  all(control_tablas_generales_definitivas$Panel_S == 38L),
  
  all(
    control_tablas_generales_definitivas$MetaCyc_predominantes == 10L
  ),
  
  all(
    control_tablas_generales_definitivas$MetaCyc_catalogo == 572L
  ),
  
  all(
    control_tablas_generales_definitivas$FUNGuild_predominantes == 10L
  ),
  
  all(control_tablas_generales_definitivas$Grupos == 3L),
  
  sum(
    control_tablas_generales_definitivas$Integracion_invernaderos
  ) == 23L,
  
  all(control_tablas_generales_definitivas$Sin_NA),
  
  all(control_tablas_generales_definitivas$Sin_duplicados)
)


print(control_tablas_generales_definitivas)


# ------------------------------------------------------------
# 12.7.3.12. Actualización de las figuras generales
# ------------------------------------------------------------

# Se actualizan exclusivamente las etiquetas y unidades.
# No se modifican los datos ni los análisis originales.

etiquetas_edaficas_generales <- setNames(
  
  diccionario_edafico_informes$Etiqueta,
  
  diccionario_edafico_informes$Variable
)

etiquetas_alfa_generales <- setNames(
  
  diccionario_alfa_informes$Etiqueta,
  
  diccionario_alfa_informes$Variable
)


for (proyecto in proyectos_informes) {
  
  # ----------------------------------------------------------
  # Caracterización edáfica
  # ----------------------------------------------------------
  
  figura_edafica <- figuras_edaficas_informes[[proyecto]] +
    
    ggplot2::facet_wrap(
      
      ~ Variable,
      
      scales = "free_y",
      
      ncol = 4,
      
      labeller = ggplot2::as_labeller(
        etiquetas_edaficas_generales
      )
    ) +
    
    ggplot2::labs(
      x = NULL,
      y = NULL
    ) +
    
    ggplot2::theme(
      
      strip.text = ggplot2::element_text(
        size = 8,
        face = "bold"
      )
    )
  
  figuras_edaficas_informes[[proyecto]] <- figura_edafica
  
  exportar_figura_informes(
    
    figura = figura_edafica,
    
    proyecto = proyecto,
    
    nombre = "caracterizacion_edafica",
    
    ancho = 15,
    
    alto = 12
  )
  
  
  # ----------------------------------------------------------
  # Diversidad alfa y profundidad de secuenciación
  # ----------------------------------------------------------
  
  figura_alfa <- figuras_alfa_informes[[proyecto]] +
    
    ggplot2::facet_wrap(
      
      ~ Variable,
      
      scales = "free_y",
      
      ncol = 3,
      
      labeller = ggplot2::as_labeller(
        etiquetas_alfa_generales
      )
    ) +
    
    ggplot2::labs(
      x = NULL,
      y = NULL,
      title = "Profundidad de secuenciación y diversidad alfa"
    ) +
    
    ggplot2::theme(
      
      strip.text = ggplot2::element_text(
        size = 9,
        face = "bold"
      )
    )
  
  figuras_alfa_informes[[proyecto]] <- figura_alfa
  
  exportar_figura_informes(
    
    figura = figura_alfa,
    
    proyecto = proyecto,
    
    nombre = "diversidad_alfa",
    
    ancho = 13,
    
    alto = max(
      6,
      2.5 * ceiling(length(variables_alfa_informes) / 3)
    )
  )
  
  
  # ----------------------------------------------------------
  # Abundancia relativa de arqueas
  # ----------------------------------------------------------
  
  figura_arqueas <- figuras_arqueas_informes[[proyecto]] +
    
    ggplot2::labs(
      
      x = "Abundancia relativa respecto a procariotas (%)"
    )
  
  figuras_arqueas_informes[[proyecto]] <- figura_arqueas
  
  exportar_figura_informes(
    
    figura = figura_arqueas,
    
    proyecto = proyecto,
    
    nombre = "abundancia_arqueas",
    
    ancho = 10,
    
    alto = 6
  )
  
  
  # ----------------------------------------------------------
  # Caracterización del manejo
  # ----------------------------------------------------------
  
  # Reconstrucción exclusivamente gráfica utilizando las
  # denominaciones y categorías traducidas.
  
  manejo <-
    resultados_informes_generales[[proyecto]]$manejo$general
  
  claves <- paste(
    
    manejo$Variable,
    
    manejo$Categoria,
    
    sep = "__"
  )
  
  claves_diccionario <- paste(
    
    diccionario_manejo_informes$Variable,
    
    diccionario_manejo_informes$Categoria,
    
    sep = "__"
  )
  
  posiciones <- match(claves, claves_diccionario)
  
  stopifnot(!anyNA(posiciones))
  
  manejo$Denominacion <-
    diccionario_manejo_informes$Denominacion[posiciones]
  
  manejo$Categoria_presentacion <-
    diccionario_manejo_informes$Categoria_presentacion[posiciones]
  
  frecuencias <- table(manejo$Variable)
  
  variables_representadas <- names(
    frecuencias[frecuencias > 1L]
  )
  
  manejo <- manejo[
    manejo$Variable %in% variables_representadas,
    ,
    drop = FALSE
  ]
  
  manejo$Denominacion <- factor(
    
    manejo$Denominacion,
    
    levels = unique(
      diccionario_manejo_informes$Denominacion
    )
  )
  
  manejo$Etiqueta <- paste0(
    
    manejo$Invernaderos,
    
    " (",
    
    formatear_numero_informes(
      manejo$Porcentaje,
      decimales = 1L
    ),
    
    " %)"
  )
  
  figura_manejo <- ggplot2::ggplot(
    
    manejo,
    
    ggplot2::aes(
      x = Porcentaje,
      y = Categoria_presentacion
    )
  ) +
    
    ggplot2::geom_col(
      fill = "#4682B4",
      width = 0.65
    ) +
    
    ggplot2::geom_text(
      
      ggplot2::aes(label = Etiqueta),
      
      hjust = -0.1,
      
      size = 3
    ) +
    
    ggplot2::facet_wrap(
      
      ~ Denominacion,
      
      scales = "free_y",
      
      ncol = 2
    ) +
    
    ggplot2::scale_x_continuous(
      
      limits = c(0, 125),
      
      breaks = seq(0, 100, 25)
    ) +
    
    ggplot2::labs(
      
      title = "Caracterización del manejo agrícola",
      
      subtitle = proyecto,
      
      x = "Invernaderos (%)",
      
      y = NULL,
      
      caption = paste(
        "Se representan las variables con más de una",
        "categoría registrada en el proyecto."
      )
    ) +
    
    ggplot2::theme_bw(base_size = 11) +
    
    ggplot2::theme(
      
      strip.text = ggplot2::element_text(
        face = "bold"
      ),
      
      panel.grid.major.y = ggplot2::element_blank(),
      
      panel.grid.minor = ggplot2::element_blank()
    )
  
  figuras_manejo_informes[[proyecto]] <- figura_manejo
  
  exportar_figura_informes(
    
    figura = figura_manejo,
    
    proyecto = proyecto,
    
    nombre = "caracterizacion_manejo",
    
    ancho = 13,
    
    alto = 9
  )
}


# ------------------------------------------------------------
# Actualización del registro de figuras
# ------------------------------------------------------------

rutas_figuras_informes_generales <- setNames(
  
  lapply(
    
    proyectos_informes,
    
    recopilar_figuras_informe_general
  ),
  
  proyectos_informes
)


# ------------------------------------------------------------
# Control final del apartado 12.7.3
# ------------------------------------------------------------

control_presentacion_informes_generales <- do.call(
  
  rbind,
  
  lapply(
    
    proyectos_informes,
    
    function(proyecto) {
      
      tablas <- tablas_presentacion_informes_generales[[proyecto]]
      
      figuras <- rutas_figuras_informes_generales[[proyecto]]
      
      data.frame(
        
        Proyecto = proyecto,
        
        Tablas_presentacion = length(tablas),
        
        Figuras_disponibles = length(figuras),
        
        Tablas_correctas = all(
          
          vapply(
            
            tablas,
            
            function(tabla) {
              
              is.data.frame(tabla) &&
                nrow(tabla) > 0L &&
                !anyNA(tabla)
            },
            
            logical(1)
          )
        ),
        
        Figuras_correctas = all(
          file.exists(figuras) &
            file.info(figuras)$size > 0
        ),
        
        stringsAsFactors = FALSE
      )
    }
  )
)

rownames(control_presentacion_informes_generales) <- NULL

stopifnot(
  
  all(
    control_presentacion_informes_generales$Tablas_presentacion == 29L
  ),
  
  all(
    control_presentacion_informes_generales$Figuras_disponibles == 18L
  ),
  
  all(control_presentacion_informes_generales$Tablas_correctas),
  
  all(control_presentacion_informes_generales$Figuras_correctas)
)


print(control_presentacion_informes_generales)

cat(
  
  "\n============================================\n",
  " PRESENTACIÓN DE LOS INFORMES PREPARADA\n",
  "============================================\n",
  "Proyectos: 2\n",
  "Tablas por proyecto: 29\n",
  "Figuras por proyecto: 18\n",
  "Tablas totales: 58\n",
  "Figuras totales: 36\n",
  "Figuras actualizadas: 8\n",
  "No se han recalculado los análisis originales.\n",
  "============================================\n",
  
  sep = ""
)

# ============================================================
# 12.7.4. FUNDAMENTACIÓN CIENTÍFICA Y METODOLÓGICA
# ============================================================

# ------------------------------------------------------------
# 12.7.4.1. Introducción y objetivos
# ------------------------------------------------------------

redactar_introduccion_informe_general <- function(proyecto) {
  
  paste0(
    
    "El suelo constituye un componente fundamental de los ",
    "sistemas agrícolas, en el que interaccionan propiedades ",
    "fisicoquímicas, comunidades microbianas y procesos ",
    "biológicos relacionados con la transformación de la ",
    "materia orgánica y el ciclado de nutrientes.\n\n",
    
    "La caracterización conjunta de estos componentes ",
    "permite obtener una descripción integrada del suelo ",
    "que complementa la información proporcionada por los ",
    "análisis fisicoquímicos convencionales.\n\n",
    
    "El presente informe recoge los resultados obtenidos ",
    "en los invernaderos incluidos en el proyecto ",
    proyecto, ", considerando las características edáficas, ",
    "la composición y diversidad de las comunidades ",
    "procariotas y fúngicas, y su potencial funcional ",
    "inferido mediante herramientas bioinformáticas.\n\n",
    
    "Los resultados se presentan a escala de invernadero ",
    "y se contextualizan dentro del propio proyecto. ",
    "El informe tiene una finalidad descriptiva e ",
    "interpretativa y no constituye una certificación ",
    "de la calidad o fertilidad del suelo."
  )
}


objetivos_informes_generales <- list(
  
  general = paste(
    
    "Caracterizar de forma integrada las propiedades",
    
    "edáficas, microbiológicas y funcionales del suelo",
    
    "de los invernaderos incluidos en el proyecto."
  ),
  
  especificos = c(
    
    paste(
      "Describir las características del muestreo",
      "y las prácticas de manejo agrícola registradas."
    ),
    
    paste(
      "Caracterizar las propiedades fisicoquímicas",
      "y las clases texturales del suelo."
    ),
    
    paste(
      "Describir la diversidad y composición taxonómica",
      "de las comunidades procariotas y fúngicas."
    ),
    
    paste(
      "Caracterizar la representación relativa de",
      "las arqueas en las comunidades procariotas."
    ),
    
    paste(
      "Describir el potencial funcional procariota",
      "predicho y los perfiles de gremios fúngicos."
    ),
    
    paste(
      "Integrar los diferentes componentes de",
      "caracterización para identificar patrones",
      "de similitud entre invernaderos."
    ),
    
    paste(
      "Contextualizar los resultados individuales",
      "respecto al conjunto de invernaderos",
      "del propio proyecto."
    )
  )
)


# ------------------------------------------------------------
# 12.7.4.2. Diseño del estudio y unidad de análisis
# ------------------------------------------------------------

redactar_metodologia_muestreo_general <- function(proyecto) {
  
  identificacion <-
    resultados_informes_generales[[proyecto]]$identificacion
  
  texto <- paste0(
    
    "El conjunto de datos correspondiente al proyecto ",
    proyecto, " comprende ",
    
    identificacion$N_muestras,
    
    " muestras de suelo procedentes de ",
    
    identificacion$N_invernaderos,
    
    " invernaderos pertenecientes a ",
    
    identificacion$N_propietarios,
    
    " propietarios participantes.\n\n",
    
    "El número de muestras disponibles por invernadero ",
    "varía entre ",
    
    identificacion$Min_muestras_invernadero,
    
    " y ",
    
    identificacion$Max_muestras_invernadero,
    
    ". El invernadero constituye la unidad de ",
    "referencia para la caracterización descriptiva ",
    "general del proyecto.\n\n",
    
    "La información de manejo se ha recuperado de ",
    "los metadatos asociados a los invernaderos, ",
    "incluyendo solarización, restos de cultivo, ",
    "cultivo establecido, enarenado, aplicación ",
    "de estiércol o compost, localización y forma ",
    "de aplicación del abonado orgánico y empleo ",
    "de nanoburbujas."
  )
  
  if (identificacion$Invernaderos_muestra_unica > 0L) {
    
    texto <- paste0(
      
      texto,
      
      "\n\n",
      
      "En el proyecto se incluyen ",
      
      identificacion$Invernaderos_muestra_unica,
      
      " invernaderos representados por una única ",
      "muestra de suelo. En estos casos, los ",
      "resultados describen la muestra disponible ",
      "y no permiten estimar la variabilidad ",
      "interna del invernadero."
    )
  }
  
  texto
}


# ------------------------------------------------------------
# 12.7.4.3. Caracterización fisicoquímica y textural
# ------------------------------------------------------------

metodologia_edafica_informes <- paste(
  
  "La caracterización edáfica comprende 17 variables",
  
  "fisicoquímicas relacionadas con la reacción del suelo,",
  
  "conductividad eléctrica, contenido de carbono",
  
  "orgánico total y nitrógeno total, estabilidad de",
  
  "agregados, cationes intercambiables, aniones y",
  
  "micronutrientes.",
  
  "\n\n",
  
  "Las variables cuantitativas se presentan utilizando",
  
  "las unidades correspondientes a los datos analíticos",
  
  "originales. Para la caracterización por invernadero",
  
  "se emplean los valores medios de las muestras",
  
  "disponibles con resultados válidos.",
  
  "\n\n",
  
  "La textura se presenta mediante las clases",
  
  "texturales registradas en las muestras de cada",
  
  "invernadero, indicando el número de muestras",
  
  "correspondiente a cada clase.",
  
  "\n\n",
  
  "La contextualización estadística se realiza",
  
  "respecto al conjunto de invernaderos del proyecto,",
  
  "sin utilizar los estadísticos descriptivos como",
  
  "umbrales de suficiencia agronómica."
)


# ------------------------------------------------------------
# 12.7.4.4. Caracterización molecular y bioinformática
# ------------------------------------------------------------

metodologia_molecular_informes <- paste(
  
  "La caracterización microbiológica se basa en",
  
  "los resultados de secuenciación de los marcadores",
  
  "16S e ITS, utilizados para describir las",
  
  "comunidades procariotas y fúngicas, respectivamente.",
  
  "\n\n",
  
  "El tratamiento bioinformático posterior utiliza",
  
  "las tablas de abundancia de las unidades",
  
  "taxonómicas y sus correspondientes asignaciones",
  
  "taxonómicas, junto con los metadatos asociados",
  
  "a las muestras de suelo.",
  
  "\n\n",
  
  "Los dos marcadores se procesan e interpretan",
  
  "de forma independiente, teniendo en cuenta sus",
  
  "diferencias biológicas y metodológicas.",
  
  "\n\n",
  
  "El número de lecturas se utiliza como indicador",
  
  "del esfuerzo de secuenciación y no como una",
  
  "medida directa de biomasa o abundancia absoluta",
  
  "de microorganismos."
)


# ------------------------------------------------------------
# 12.7.4.5. Diversidad microbiológica
# ------------------------------------------------------------

metodologia_diversidad_alfa_informes <- paste(
  
  "La diversidad alfa se caracteriza mediante la",
  
  "riqueza observada y los índices de Shannon",
  
  "y Simpson, calculados independientemente para",
  
  "los marcadores 16S e ITS.",
  
  "\n\n",
  
  "Adicionalmente, se incorporan los resultados",
  
  "del índice de Shannon obtenidos mediante",
  
  "estandarización de la profundidad de",
  
  "secuenciación a 5.000 lecturas para 16S",
  
  "y 7.000 lecturas para ITS.",
  
  "\n\n",
  
  "Los indicadores se resumen a escala de",
  
  "invernadero y posteriormente a escala de",
  
  "proyecto. La profundidad de secuenciación",
  
  "se presenta de forma diferenciada respecto",
  
  "a los índices de diversidad.",
  
  "\n\n",
  
  "La diversidad alfa describe diferentes",
  
  "atributos de la estructura de las comunidades",
  
  "microbianas y no constituye por sí misma",
  
  "un indicador de calidad del suelo."
)


metodologia_diversidad_beta_informes <- paste(
  
  "La diversidad beta se caracteriza mediante",
  
  "distancias de Bray-Curtis, calculadas",
  
  "independientemente para las comunidades",
  
  "procariotas y fúngicas a escala de invernadero.",
  
  "\n\n",
  
  "Las matrices de disimilitud se representan",
  
  "mediante análisis de coordenadas principales",
  
  "(PCoA), utilizando las funciones vegdist y",
  
  "wcmdscale del paquete vegan de R.",
  
  "\n\n",
  
  "Los informes recuperan las coordenadas",
  
  "procedentes de las ordenaciones globales",
  
  "del estudio y representan exclusivamente",
  
  "los invernaderos pertenecientes al proyecto",
  
  "correspondiente.",
  
  "\n\n",
  
  "Por tanto, las coordenadas y los porcentajes",
  
  "de variación explicada corresponden a las",
  
  "ordenaciones originales y no a nuevas",
  
  "ordenaciones calculadas por separado",
  
  "para cada proyecto."
)


# ------------------------------------------------------------
# 12.7.4.6. Composición taxonómica y arqueas
# ------------------------------------------------------------

metodologia_taxonomia_informes <- paste(
  
  "La composición taxonómica se describe mediante",
  
  "las abundancias relativas de las categorías",
  
  "identificadas a nivel de filo y familia,",
  
  "independientemente para los marcadores",
  
  "16S e ITS.",
  
  "\n\n",
  
  "Las categorías sin clasificación completa",
  
  "en el nivel taxonómico correspondiente se",
  
  "mantienen diferenciadas, conservando la",
  
  "información disponible de los niveles",
  
  "taxonómicos superiores.",
  
  "\n\n",
  
  "Para facilitar la presentación de los",
  
  "resultados generales se seleccionan las",
  
  "categorías con mayor abundancia relativa",
  
  "media dentro de cada proyecto.",
  
  "Las categorías restantes se agrupan",
  
  "exclusivamente para determinadas",
  
  "representaciones gráficas.",
  
  "\n\n",
  
  "Las abundancias relativas corresponden",
  
  "a proporciones de lecturas asignadas",
  
  "y no a estimaciones directas del número",
  
  "de organismos presentes en el suelo."
)


metodologia_arqueas_informes <- paste(
  
  "La representación relativa de las arqueas",
  
  "se calcula como el porcentaje de lecturas",
  
  "asignadas al dominio Archaea respecto al",
  
  "conjunto de lecturas procariotas.",
  
  "\n\n",
  
  "Los porcentajes obtenidos a escala de",
  
  "muestra se resumen mediante su media",
  
  "por invernadero y se contextualizan",
  
  "respecto a la distribución de los",
  
  "invernaderos del proyecto.",
  
  "\n\n",
  
  "La abundancia relativa de arqueas no",
  
  "permite determinar directamente su",
  
  "abundancia absoluta ni su actividad",
  
  "metabólica."
)


# ------------------------------------------------------------
# 12.7.4.7. Potencial funcional procariota: PICRUSt2
# ------------------------------------------------------------

metodologia_picrust2_informes <- paste(
  
  "El potencial funcional procariota se",
  
  "caracteriza a partir de las predicciones",
  
  "obtenidas mediante PICRUSt2, herramienta",
  
  "bioinformática que permite inferir perfiles",
  
  "funcionales a partir de información",
  
  "filogenética asociada al marcador 16S",
  
  "y genomas de referencia.",
  
  "\n\n",
  
  "La evaluación de las predicciones incorpora",
  
  "el índice NSTI ponderado y los indicadores",
  
  "de cobertura recuperados del procesamiento",
  
  "original.",
  
  "\n\n",
  
  "El NSTI proporciona información sobre",
  
  "la proximidad filogenética respecto a",
  
  "los organismos con información genómica",
  
  "de referencia. Los indicadores de cobertura",
  
  "describen la representación de las lecturas",
  
  "en el proceso de predicción funcional.",
  
  "\n\n",
  
  "Ambos indicadores se utilizan para",
  
  "contextualizar las limitaciones técnicas",
  
  "de las predicciones y no como medidas",
  
  "de calidad del suelo.",
  
  "\n\n",
  
  "Las predicciones funcionales se interpretan",
  
  "como estimaciones del potencial genético",
  
  "de las comunidades y no como mediciones",
  
  "directas de expresión génica, actividad",
  
  "enzimática o tasas de procesos biogeoquímicos."
)


metodologia_panel_informes <- paste(
  
  "Se utiliza un panel seleccionado de",
  
  "152 entradas funcionales relacionadas",
  
  "con los ciclos del carbono, nitrógeno,",
  
  "fósforo y azufre.",
  
  "\n\n",
  
  "El panel incluye rutas metabólicas,",
  
  "enzimas identificadas mediante códigos",
  
  "EC y ortólogos funcionales identificados",
  
  "mediante códigos KEGG KO.",
  
  "\n\n",
  
  "Los tres tipos de perfiles funcionales",
  
  "se mantienen diferenciados durante la",
  
  "presentación e interpretación de los",
  
  "resultados, dado que sus abundancias",
  
  "no constituyen magnitudes directamente",
  
  "aditivas entre perfiles.",
  
  "\n\n",
  
  "La presencia predicha se define",
  
  "operativamente mediante una abundancia",
  
  "relativa superior a cero.",
  
  "La prevalencia corresponde al porcentaje",
  
  "de invernaderos del proyecto en los que",
  
  "se registra dicha presencia.",
  
  "\n\n",
  
  "Las funciones se consideran ubicuas",
  
  "cuando presentan abundancia positiva",
  
  "en todos los invernaderos del proyecto.",
  
  "La ausencia de detección en la predicción",
  
  "no demuestra la ausencia biológica",
  
  "de una función.",
  
  "\n\n",
  
  "La contextualización individual se",
  
  "realiza respecto al primer y tercer",
  
  "cuartil de cada función dentro del",
  
  "proyecto correspondiente."
)


metodologia_metacyc_informes <- paste(
  
  "La caracterización funcional se complementa",
  
  "mediante los perfiles de rutas metabólicas",
  
  "MetaCyc obtenidos a partir de las",
  
  "predicciones de PICRUSt2.",
  
  "\n\n",
  
  "El catálogo recuperado comprende 572",
  
  "rutas metabólicas. Se utilizan sus",
  
  "abundancias relativas, prevalencias",
  
  "y estadísticos descriptivos a escala",
  
  "de invernadero y proyecto.",
  
  "\n\n",
  
  "Las diez rutas con mayor abundancia",
  
  "media se seleccionan para facilitar",
  
  "la descripción de los perfiles",
  
  "predominantes, manteniendo las",
  
  "abundancias relativas originales.",
  
  "\n\n",
  
  "El catálogo completo se conserva",
  
  "como documentación complementaria",
  
  "de los resultados funcionales."
)


# ------------------------------------------------------------
# 12.7.4.8. Potencial funcional fúngico: FUNGuild
# ------------------------------------------------------------

metodologia_funguild_informes <- paste(
  
  "La caracterización funcional de las",
  
  "comunidades fúngicas se realiza mediante",
  
  "las asignaciones ecológicas obtenidas",
  
  "con FUNGuild, herramienta que relaciona",
  
  "la información taxonómica con gremios",
  
  "funcionales descritos para los hongos.",
  
  "\n\n",
  
  "El perfil principal incluye las",
  
  "asignaciones correspondientes a los",
  
  "niveles de confianza Highly Probable",
  
  "y Probable.",
  
  "Las asignaciones Possible se consideran",
  
  "adicionalmente en la evaluación de",
  
  "la cobertura ampliada.",
  
  "\n\n",
  
  "Los indicadores de cobertura permiten",
  
  "describir la proporción de lecturas",
  
  "representadas mediante las asignaciones",
  
  "funcionales consideradas.",
  
  "\n\n",
  
  "Las abundancias relativas de los",
  
  "gremios se expresan respecto al",
  
  "conjunto de lecturas con asignación",
  
  "funcional incluida en el perfil principal.",
  
  "\n\n",
  
  "Las asignaciones que comprenden varios",
  
  "gremios se conservan como categorías",
  
  "combinadas, evitando distribuir",
  
  "artificialmente su abundancia entre",
  
  "los diferentes componentes.",
  
  "\n\n",
  
  "Las asignaciones funcionales se",
  
  "interpretan como inferencias ecológicas",
  
  "basadas en información taxonómica",
  
  "y no como evidencias directas de",
  
  "actividad metabólica, patogenicidad",
  
  "o efectos beneficiosos sobre el cultivo."
)


# ------------------------------------------------------------
# 12.7.4.9. Integración multivariante
# ------------------------------------------------------------

metodologia_integracion_informes <- paste(
  
  "La integración multivariante considera",
  
  "cinco bloques de información: propiedades",
  
  "edáficas, composición de familias",
  
  "procariotas, composición de familias",
  
  "fúngicas, rutas metabólicas MetaCyc",
  
  "y gremios funcionales fúngicos.",
  
  "\n\n",
  
  "En el análisis original se emplean",
  
  "distancias euclídeas sobre las variables",
  
  "edáficas estandarizadas y distancias",
  
  "de Bray-Curtis para los bloques",
  
  "de composición taxonómica y funcional.",
  
  "\n\n",
  
  "Las matrices de distancia se integran",
  
  "para obtener una representación",
  
  "conjunta de las diferencias entre",
  
  "invernaderos.",
  
  "\n\n",
  
  "El análisis incluye agrupamiento",
  
  "jerárquico, evaluación mediante",
  
  "el coeficiente de silueta y",
  
  "representación mediante análisis",
  
  "de coordenadas principales.",
  
  "\n\n",
  
  "Los informes conservan los grupos",
  
  "y coordenadas obtenidos en el",
  
  "análisis global original, sin",
  
  "realizar nuevos agrupamientos",
  
  "independientes por proyecto.",
  
  "\n\n",
  
  "La contextualización dentro de",
  
  "cada proyecto incorpora la distancia",
  
  "media de cada invernadero respecto",
  
  "a los restantes y la distancia",
  
  "al invernadero más próximo.",
  
  "\n\n",
  
  "Los grupos y las distancias describen",
  
  "patrones de similitud multivariante",
  
  "y no categorías ordinales de",
  
  "calidad o fertilidad del suelo."
)


# ------------------------------------------------------------
# 12.7.4.10. Tratamiento estadístico y presentación
# ------------------------------------------------------------

metodologia_estadistica_informes <- paste(
  
  "El tratamiento de los datos y la",
  
  "elaboración de los informes se",
  
  "realizan mediante el entorno",
  
  "estadístico R.",
  
  "\n\n",
  
  "Los resultados cuantitativos se",
  
  "presentan a escala de invernadero",
  
  "utilizando los perfiles y estadísticos",
  
  "recuperados del procesamiento original.",
  
  "\n\n",
  
  "La caracterización descriptiva",
  
  "general se realiza considerando",
  
  "los invernaderos como unidades",
  
  "de referencia, evitando ponderar",
  
  "la distribución del proyecto",
  
  "por el número de muestras",
  
  "disponibles en cada invernadero.",
  
  "\n\n",
  
  "Los estadísticos descriptivos",
  
  "incluyen, cuando corresponde,",
  
  "media, mediana, desviación estándar,",
  
  "primer y tercer cuartil, mínimo,",
  
  "máximo y número de invernaderos",
  
  "con resultados válidos.",
  
  "\n\n",
  
  "La contextualización individual",
  
  "se basa en la distribución",
  
  "observada dentro del propio",
  
  "proyecto.",
  
  "Los cuartiles se utilizan como",
  
  "referencias descriptivas y no",
  
  "como umbrales de significación",
  
  "estadística o suficiencia agronómica.",
  
  "\n\n",
  
  "Las diferencias descriptivas",
  
  "entre invernaderos no se",
  
  "interpretan como efectos causales",
  
  "de las prácticas de manejo.",
  
  "\n\n",
  
  "La elaboración documental se",
  
  "realiza mediante R Markdown,",
  
  "utilizando los resultados",
  
  "previamente validados y",
  
  "generando documentos editables",
  
  "en formato Word y versiones PDF."
)


# ------------------------------------------------------------
# 12.7.4.11. Recopilación de los contenidos metodológicos
# ------------------------------------------------------------

recopilar_metodologia_informe_general <- function(proyecto) {
  
  stopifnot(
    proyecto %in% proyectos_informes
  )
  
  list(
    
    introduccion =
      redactar_introduccion_informe_general(proyecto),
    
    objetivo_general =
      objetivos_informes_generales$general,
    
    objetivos_especificos =
      objetivos_informes_generales$especificos,
    
    muestreo =
      redactar_metodologia_muestreo_general(proyecto),
    
    edafica =
      metodologia_edafica_informes,
    
    molecular =
      metodologia_molecular_informes,
    
    diversidad_alfa =
      metodologia_diversidad_alfa_informes,
    
    diversidad_beta =
      metodologia_diversidad_beta_informes,
    
    taxonomia =
      metodologia_taxonomia_informes,
    
    arqueas =
      metodologia_arqueas_informes,
    
    picrust2 =
      metodologia_picrust2_informes,
    
    panel_biogeoquimico =
      metodologia_panel_informes,
    
    metacyc =
      metodologia_metacyc_informes,
    
    funguild =
      metodologia_funguild_informes,
    
    integracion =
      metodologia_integracion_informes,
    
    estadistica =
      metodologia_estadistica_informes
  )
}


metodologia_informes_generales <- setNames(
  
  lapply(
    
    proyectos_informes,
    
    recopilar_metodologia_informe_general
  ),
  
  proyectos_informes
)


# ------------------------------------------------------------
# 12.7.4.12. Registro de información pendiente de completar
# ------------------------------------------------------------

informacion_metodologica_pendiente <- data.frame(
  
  Apartado = c(
    
    "Diseño y ejecución del muestreo",
    
    "Determinaciones fisicoquímicas",
    
    "Extracción de ADN",
    
    "Amplificación molecular",
    
    "Secuenciación",
    
    "Procesamiento primario de secuencias"
  ),
  
  Informacion = c(
    
    paste(
      "Fechas, profundidad, procedimiento de toma",
      "y conservación de las muestras."
    ),
    
    paste(
      "Protocolos analíticos, métodos de extracción",
      "y equipos de medida."
    ),
    
    paste(
      "Protocolo de extracción, reactivos",
      "y controles experimentales."
    ),
    
    paste(
      "Regiones amplificadas, cebadores",
      "y condiciones de PCR."
    ),
    
    paste(
      "Plataforma, tecnología y condiciones",
      "de secuenciación."
    ),
    
    paste(
      "Versiones de herramientas, parámetros",
      "de filtrado y bases de datos taxonómicas",
      "pendientes de confirmación."
    )
  ),
  
  Estado = rep(
    "Pendiente de confirmación documental",
    6L
  ),
  
  stringsAsFactors = FALSE
)


# Exportación del registro de información pendiente.
# Este registro es de trabajo interno y no se incorpora
# automáticamente al cuerpo de los informes.

for (proyecto in proyectos_informes) {
  
  write.csv(
    
    informacion_metodologica_pendiente,
    
    file = file.path(
      
      carpetas_informes[[proyecto]][["tablas"]],
      
      "informacion_metodologica_pendiente.csv"
    ),
    
    row.names = FALSE,
    
    fileEncoding = "UTF-8"
  )
}


# ------------------------------------------------------------
# 12.7.4.13. Validación de los contenidos metodológicos
# ------------------------------------------------------------

control_metodologia_informes_generales <- do.call(
  
  rbind,
  
  lapply(
    
    proyectos_informes,
    
    function(proyecto) {
      
      textos <- metodologia_informes_generales[[proyecto]]
      
      data.frame(
        
        Proyecto = proyecto,
        
        Componentes = length(textos),
        
        Objetivos_especificos =
          length(textos$objetivos_especificos),
        
        Textos_completos = all(
          
          vapply(
            
            textos,
            
            function(texto) {
              
              is.character(texto) &&
                length(texto) > 0L &&
                !anyNA(texto) &&
                all(nzchar(trimws(texto)))
            },
            
            logical(1)
          )
        ),
        
        stringsAsFactors = FALSE
      )
    }
  )
)

rownames(control_metodologia_informes_generales) <- NULL


stopifnot(
  
  nrow(control_metodologia_informes_generales) == 2L,
  
  all(
    control_metodologia_informes_generales$Componentes == 16L
  ),
  
  all(
    control_metodologia_informes_generales$Objetivos_especificos == 7L
  ),
  
  all(
    control_metodologia_informes_generales$Textos_completos
  )
)


print(control_metodologia_informes_generales)


cat(
  
  "\n============================================\n",
  " CONTENIDOS METODOLÓGICOS PREPARADOS\n",
  "============================================\n",
  "Proyectos: 2\n",
  "Componentes por proyecto: 16\n",
  "Objetivos específicos: 7\n",
  "Información experimental pendiente registrada.\n",
  "Pendiente: fundamentación bibliográfica.\n",
  "============================================\n",
  
  sep = ""
)

# ============================================================
# 12.7.5. FUNDAMENTACIÓN BIBLIOGRÁFICA
# ============================================================

# ------------------------------------------------------------
# 12.7.5.1. Registro de referencias científicas
# ------------------------------------------------------------

crear_referencia_informes <- function(
    id,
    autores,
    anio,
    titulo,
    revista,
    volumen,
    paginas,
    doi,
    tipo,
    aplicacion
) {
  
  data.frame(
    
    ID = id,
    
    Autores = autores,
    
    Anio = as.integer(anio),
    
    Titulo = titulo,
    
    Revista = revista,
    
    Volumen = volumen,
    
    Paginas = paginas,
    
    DOI = doi,
    
    URL = paste0("https://doi.org/", doi),
    
    Tipo = tipo,
    
    Aplicacion = aplicacion,
    
    stringsAsFactors = FALSE
  )
}


referencias_cientificas_informes <- do.call(
  
  rbind,
  
  list(
    
    crear_referencia_informes(
      
      id = "Shannon1948",
      
      autores = "Shannon, C. E.",
      
      anio = 1948,
      
      titulo = "A mathematical theory of communication",
      
      revista = "Bell System Technical Journal",
      
      volumen = "27",
      
      paginas = "379–423",
      
      doi = "10.1002/j.1538-7305.1948.tb01338.x",
      
      tipo = "Metodológica",
      
      aplicacion = "Diversidad alfa"
    ),
    
    crear_referencia_informes(
      
      id = "Simpson1949",
      
      autores = "Simpson, E. H.",
      
      anio = 1949,
      
      titulo = "Measurement of diversity",
      
      revista = "Nature",
      
      volumen = "163",
      
      paginas = "688",
      
      doi = "10.1038/163688a0",
      
      tipo = "Metodológica",
      
      aplicacion = "Diversidad alfa"
    ),
    
    crear_referencia_informes(
      
      id = "BrayCurtis1957",
      
      autores = "Bray, J. R., & Curtis, J. T.",
      
      anio = 1957,
      
      titulo = paste(
        "An ordination of the upland forest",
        "communities of southern Wisconsin"
      ),
      
      revista = "Ecological Monographs",
      
      volumen = "27",
      
      paginas = "325–349",
      
      doi = "10.2307/1942268",
      
      tipo = "Metodológica",
      
      aplicacion = "Diversidad beta e integración"
    ),
    
    crear_referencia_informes(
      
      id = "Rousseeuw1987",
      
      autores = "Rousseeuw, P. J.",
      
      anio = 1987,
      
      titulo = paste(
        "Silhouettes: A graphical aid to the",
        "interpretation and validation of cluster analysis"
      ),
      
      revista = "Journal of Computational and Applied Mathematics",
      
      volumen = "20",
      
      paginas = "53–65",
      
      doi = "10.1016/0377-0427(87)90125-7",
      
      tipo = "Metodológica",
      
      aplicacion = "Integración multivariante"
    ),
    
    crear_referencia_informes(
      
      id = "Nguyen2016",
      
      autores = paste(
        "Nguyen, N. H., Song, Z., Bates, S. T.,",
        "Branco, S., Tedersoo, L., Menke, J.,",
        "Schilling, J. S., & Kennedy, P. G."
      ),
      
      anio = 2016,
      
      titulo = paste(
        "FUNGuild: An open annotation tool for",
        "parsing fungal community datasets",
        "by ecological guild"
      ),
      
      revista = "Fungal Ecology",
      
      volumen = "20",
      
      paginas = "241–248",
      
      doi = "10.1016/j.funeco.2015.06.006",
      
      tipo = "Metodológica",
      
      aplicacion = "Potencial funcional fúngico"
    ),
    
    crear_referencia_informes(
      
      id = "DelgadoBaquerizo2016",
      
      autores = paste(
        "Delgado-Baquerizo, M., Maestre, F. T.,",
        "Reich, P. B., Jeffries, T. C., Gaitan, J. J.,",
        "Encinar, D., Berdugo, M., Campbell, C. D.,",
        "& Singh, B. K."
      ),
      
      anio = 2016,
      
      titulo = paste(
        "Microbial diversity drives multifunctionality",
        "in terrestrial ecosystems"
      ),
      
      revista = "Nature Communications",
      
      volumen = "7",
      
      paginas = "10541",
      
      doi = "10.1038/ncomms10541",
      
      tipo = "Interpretativa",
      
      aplicacion = "Diversidad y multifuncionalidad"
    ),
    
    crear_referencia_informes(
      
      id = "Fierer2017",
      
      autores = "Fierer, N.",
      
      anio = 2017,
      
      titulo = paste(
        "Embracing the unknown: Disentangling",
        "the complexities of the soil microbiome"
      ),
      
      revista = "Nature Reviews Microbiology",
      
      volumen = "15",
      
      paginas = "579–590",
      
      doi = "10.1038/nrmicro.2017.87",
      
      tipo = "Interpretativa",
      
      aplicacion = "Ecología microbiana del suelo"
    ),
    
    crear_referencia_informes(
      
      id = "DelgadoBaquerizo2017",
      
      autores = paste(
        "Delgado-Baquerizo, M., Eldridge, D. J.,",
        "Ochoa, V., Gozalo, B., Singh, B. K.,",
        "& Maestre, F. T."
      ),
      
      anio = 2017,
      
      titulo = paste(
        "Soil microbial communities drive the",
        "resistance of ecosystem multifunctionality",
        "to global change in drylands across the globe"
      ),
      
      revista = "Ecology Letters",
      
      volumen = "20",
      
      paginas = "1295–1305",
      
      doi = "10.1111/ele.12826",
      
      tipo = "Interpretativa",
      
      aplicacion = "Composición microbiana y funcionamiento"
    ),
    
    crear_referencia_informes(
      
      id = "Caspi2020",
      
      autores = paste(
        "Caspi, R., Billington, R., Keseler, I. M.,",
        "Kothari, A., Krummenacker, M., Midford, P. E.,",
        "Ong, W. K., Paley, S., Subhraveti, P.,",
        "& Karp, P. D."
      ),
      
      anio = 2020,
      
      titulo = paste(
        "The MetaCyc database of metabolic pathways",
        "and enzymes - a 2019 update"
      ),
      
      revista = "Nucleic Acids Research",
      
      volumen = "48",
      
      paginas = "D445–D453",
      
      doi = "10.1093/nar/gkz862",
      
      tipo = "Metodológica",
      
      aplicacion = "Rutas metabólicas MetaCyc"
    ),
    
    crear_referencia_informes(
      
      id = "Douglas2020",
      
      autores = paste(
        "Douglas, G. M., Maffei, V. J.,",
        "Zaneveld, J. R., Yurgel, S. N.,",
        "Brown, J. R., Taylor, C. M.,",
        "Huttenhower, C., & Langille, M. G. I."
      ),
      
      anio = 2020,
      
      titulo = "PICRUSt2 for prediction of metagenome functions",
      
      revista = "Nature Biotechnology",
      
      volumen = "38",
      
      paginas = "685–688",
      
      doi = "10.1038/s41587-020-0548-6",
      
      tipo = "Metodológica",
      
      aplicacion = "Potencial funcional procariota"
    )
  )
)

rownames(referencias_cientificas_informes) <- NULL


# Ordenación alfabética y cronológica

referencias_cientificas_informes <-
  referencias_cientificas_informes[
    order(
      referencias_cientificas_informes$Autores,
      referencias_cientificas_informes$Anio
    ),
    ,
    drop = FALSE
  ]

rownames(referencias_cientificas_informes) <- NULL


# ------------------------------------------------------------
# 12.7.5.2. Referencias del software estadístico
# ------------------------------------------------------------

# Las referencias se recuperan directamente de las
# versiones instaladas en el entorno de trabajo actual.

stopifnot(
  requireNamespace("vegan", quietly = TRUE)
)


referencias_software_informes <- list(
  
  R = citation(),
  
  vegan = citation("vegan")
)


extraer_cita_software_informes <- function(referencia) {
  
  texto <- format(
    referencia,
    style = "text"
  )
  
  texto <- trimws(
    as.character(texto)
  )
  
  texto[nzchar(texto)]
}


bibliografia_software_informes <- lapply(
  
  referencias_software_informes,
  
  extraer_cita_software_informes
)


versiones_software_informes <- data.frame(
  
  Software = c(
    "R",
    "vegan"
  ),
  
  Version = c(
    
    as.character(getRversion()),
    
    as.character(packageVersion("vegan"))
  ),
  
  stringsAsFactors = FALSE
)


# ------------------------------------------------------------
# 12.7.5.3. Diccionario de citas autor-año
# ------------------------------------------------------------

citas_autor_anio_informes <- c(
  
  Shannon1948 = "Shannon, 1948",
  
  Simpson1949 = "Simpson, 1949",
  
  BrayCurtis1957 = "Bray y Curtis, 1957",
  
  Rousseeuw1987 = "Rousseeuw, 1987",
  
  Nguyen2016 = "Nguyen et al., 2016",
  
  DelgadoBaquerizo2016 = "Delgado-Baquerizo et al., 2016",
  
  Fierer2017 = "Fierer, 2017",
  
  DelgadoBaquerizo2017 = "Delgado-Baquerizo et al., 2017",
  
  Caspi2020 = "Caspi et al., 2020",
  
  Douglas2020 = "Douglas et al., 2020"
)


generar_cita_informes <- function(ids) {
  
  stopifnot(
    
    length(ids) > 0L,
    
    all(ids %in% names(citas_autor_anio_informes))
  )
  
  paste0(
    
    "(",
    
    paste(
      
      unname(citas_autor_anio_informes[ids]),
      
      collapse = "; "
    ),
    
    ")"
  )
}


# ------------------------------------------------------------
# 12.7.5.4. Incorporación de citas a la metodología
# ------------------------------------------------------------

# Se mantienen intactos los textos metodológicos originales.
# Las versiones con referencias se almacenan por separado.

insertar_cita_metodologica_informes <- function(
    texto,
    fragmento,
    ids
) {
  
  stopifnot(
    
    length(texto) == 1L,
    
    grepl(
      fragmento,
      texto,
      fixed = TRUE
    )
  )
  
  sustitucion <- paste0(
    
    fragmento,
    
    " ",
    
    generar_cita_informes(ids)
  )
  
  sub(
    
    pattern = fragmento,
    
    replacement = sustitucion,
    
    x = texto,
    
    fixed = TRUE
  )
}


preparar_metodologia_citada_informes <- function(proyecto) {
  
  textos <- metodologia_informes_generales[[proyecto]]
  
  
  # Introducción
  
  textos$introduccion <- insertar_cita_metodologica_informes(
    
    texto = textos$introduccion,
    
    fragmento = paste(
      "procesos biológicos relacionados con la",
      "transformación de la materia orgánica",
      "y el ciclado de nutrientes"
    ),
    
    ids = c(
      "Fierer2017",
      "DelgadoBaquerizo2016"
    )
  )
  
  
  # Diversidad alfa
  
  textos$diversidad_alfa <- insertar_cita_metodologica_informes(
    
    texto = textos$diversidad_alfa,
    
    fragmento = "índices de Shannon y Simpson",
    
    ids = c(
      "Shannon1948",
      "Simpson1949"
    )
  )
  
  
  # Diversidad beta
  
  textos$diversidad_beta <- insertar_cita_metodologica_informes(
    
    texto = textos$diversidad_beta,
    
    fragmento = "distancias de Bray-Curtis",
    
    ids = "BrayCurtis1957"
  )
  
  
  # PICRUSt2
  
  textos$picrust2 <- insertar_cita_metodologica_informes(
    
    texto = textos$picrust2,
    
    fragmento = "y genomas de referencia",
    
    ids = "Douglas2020"
  )
  
  
  # MetaCyc
  
  textos$metacyc <- insertar_cita_metodologica_informes(
    
    texto = textos$metacyc,
    
    fragmento = "predicciones de PICRUSt2",
    
    ids = c(
      "Douglas2020",
      "Caspi2020"
    )
  )
  
  
  # FUNGuild
  
  textos$funguild <- insertar_cita_metodologica_informes(
    
    texto = textos$funguild,
    
    fragmento = "gremios funcionales descritos para los hongos",
    
    ids = "Nguyen2016"
  )
  
  
  # Integración multivariante
  
  textos$integracion <- insertar_cita_metodologica_informes(
    
    texto = textos$integracion,
    
    fragmento = "coeficiente de silueta",
    
    ids = "Rousseeuw1987"
  )
  
  
  textos
}


metodologia_citada_informes_generales <- setNames(
  
  lapply(
    
    proyectos_informes,
    
    preparar_metodologia_citada_informes
  ),
  
  proyectos_informes
)


# ------------------------------------------------------------
# 12.7.5.5. Preparación de la bibliografía para Word
# ------------------------------------------------------------

formatear_referencia_cientifica_informes <- function(tabla) {
  
  paste0(
    
    tabla$Autores,
    
    " (",
    
    tabla$Anio,
    
    "). ",
    
    tabla$Titulo,
    
    ". ",
    
    tabla$Revista,
    
    ", ",
    
    tabla$Volumen,
    
    ", ",
    
    tabla$Paginas,
    
    ". ",
    
    tabla$URL
  )
}


bibliografia_cientifica_informes <- setNames(
  
  formatear_referencia_cientifica_informes(
    referencias_cientificas_informes
  ),
  
  referencias_cientificas_informes$ID
)


# Registro bibliográfico inicial.
# La selección definitiva dependerá de las referencias
# efectivamente citadas en cada informe.

bibliografia_inicial_informes_generales <- c(
  
  unname(bibliografia_cientifica_informes),
  
  unlist(
    bibliografia_software_informes,
    use.names = FALSE
  )
)


# ------------------------------------------------------------
# Exportación de los registros bibliográficos
# ------------------------------------------------------------

for (proyecto in proyectos_informes) {
  
  directorio <- carpetas_informes[[proyecto]][["tablas"]]
  
  write.csv(
    
    referencias_cientificas_informes,
    
    file = file.path(
      directorio,
      "referencias_cientificas.csv"
    ),
    
    row.names = FALSE,
    
    fileEncoding = "UTF-8"
  )
  
  
  write.csv(
    
    versiones_software_informes,
    
    file = file.path(
      directorio,
      "versiones_software_documentacion.csv"
    ),
    
    row.names = FALSE,
    
    fileEncoding = "UTF-8"
  )
  
  
  writeLines(
    
    enc2utf8(
      bibliografia_inicial_informes_generales
    ),
    
    con = file.path(
      directorio,
      "bibliografia_inicial.txt"
    ),
    
    useBytes = TRUE
  )
}


# ------------------------------------------------------------
# 12.7.5.6. Validación de la fundamentación bibliográfica
# ------------------------------------------------------------

stopifnot(
  
  nrow(referencias_cientificas_informes) == 10L,
  
  !anyNA(referencias_cientificas_informes),
  
  !anyDuplicated(referencias_cientificas_informes$ID),
  
  !anyDuplicated(referencias_cientificas_informes$DOI),
  
  all(
    grepl(
      "^10\\.",
      referencias_cientificas_informes$DOI
    )
  ),
  
  setequal(
    
    referencias_cientificas_informes$ID,
    
    names(citas_autor_anio_informes)
  ),
  
  length(bibliografia_cientifica_informes) == 10L,
  
  length(bibliografia_software_informes) == 2L
)


componentes_metodologicos_citados <- c(
  
  "introduccion",
  
  "diversidad_alfa",
  
  "diversidad_beta",
  
  "picrust2",
  
  "metacyc",
  
  "funguild",
  
  "integracion"
)


control_bibliografia_informes_generales <- do.call(
  
  rbind,
  
  lapply(
    
    proyectos_informes,
    
    function(proyecto) {
      
      originales <- metodologia_informes_generales[[proyecto]]
      
      citados <- metodologia_citada_informes_generales[[proyecto]]
      
      componentes_modificados <- names(citados)[
        
        !vapply(
          
          names(citados),
          
          function(nombre) {
            
            identical(
              originales[[nombre]],
              citados[[nombre]]
            )
          },
          
          logical(1)
        )
      ]
      
      
      archivos <- file.path(
        
        carpetas_informes[[proyecto]][["tablas"]],
        
        c(
          "referencias_cientificas.csv",
          "versiones_software_documentacion.csv",
          "bibliografia_inicial.txt"
        )
      )
      
      
      data.frame(
        
        Proyecto = proyecto,
        
        Referencias_cientificas =
          nrow(referencias_cientificas_informes),
        
        Referencias_metodologicas = sum(
          
          referencias_cientificas_informes$Tipo ==
            "Metodológica"
        ),
        
        Referencias_interpretativas = sum(
          
          referencias_cientificas_informes$Tipo ==
            "Interpretativa"
        ),
        
        Software_documentado =
          length(bibliografia_software_informes),
        
        Componentes_metodologicos =
          length(citados),
        
        Componentes_con_citas =
          length(componentes_modificados),
        
        Citas_correctas = setequal(
          
          componentes_modificados,
          
          componentes_metodologicos_citados
        ),
        
        Archivos_exportados = all(
          
          file.exists(archivos) &
            file.info(archivos)$size > 0
        ),
        
        stringsAsFactors = FALSE
      )
    }
  )
)


rownames(control_bibliografia_informes_generales) <- NULL


stopifnot(
  
  nrow(control_bibliografia_informes_generales) == 2L,
  
  all(
    control_bibliografia_informes_generales$Referencias_cientificas == 10L
  ),
  
  all(
    control_bibliografia_informes_generales$Referencias_metodologicas == 7L
  ),
  
  all(
    control_bibliografia_informes_generales$Referencias_interpretativas == 3L
  ),
  
  all(
    control_bibliografia_informes_generales$Software_documentado == 2L
  ),
  
  all(
    control_bibliografia_informes_generales$Componentes_metodologicos == 16L
  ),
  
  all(
    control_bibliografia_informes_generales$Componentes_con_citas == 7L
  ),
  
  all(
    control_bibliografia_informes_generales$Citas_correctas
  ),
  
  all(
    control_bibliografia_informes_generales$Archivos_exportados
  )
)


print(control_bibliografia_informes_generales)


cat(
  
  "\n============================================\n",
  " FUNDAMENTACIÓN BIBLIOGRÁFICA PREPARADA\n",
  "============================================\n",
  "Proyectos: 2\n",
  "Referencias científicas: 10\n",
  "Referencias metodológicas: 7\n",
  "Referencias interpretativas: 3\n",
  "Herramientas estadísticas documentadas: 2\n",
  "Componentes metodológicos con citas: 7\n",
  "Registros bibliográficos exportados.\n",
  "Textos metodológicos originales conservados.\n",
  "============================================\n",
  
  sep = ""
)

# ============================================================
# 12.7.6. REDACCIÓN DE LOS RESULTADOS GENERALES
# ============================================================

# ------------------------------------------------------------
# 12.7.6.1. Recuperación de resultados para la redacción
# ------------------------------------------------------------

generar_dossier_redaccion_informes <- function(proyecto) {
  
  stopifnot(
    proyecto %in% proyectos_informes
  )
  
  tablas <- tablas_presentacion_informes_generales[[proyecto]]
  
  componentes <- c(
    
    "identificacion",
    
    "muestreo",
    
    "manejo",
    
    "edafica",
    
    "textura",
    
    "profundidad_secuenciacion",
    
    "diversidad_alfa_16s",
    
    "diversidad_alfa_its",
    
    "diversidad_beta",
    
    "taxonomia_filo_16s",
    
    "taxonomia_familia_16s",
    
    "taxonomia_filo_its",
    
    "taxonomia_familia_its",
    
    "arqueas",
    
    "picrust2_calidad",
    
    "panel_biogeoquimico_resumen",
    
    "panel_biogeoquimico_C",
    
    "panel_biogeoquimico_N",
    
    "panel_biogeoquimico_P",
    
    "panel_biogeoquimico_S",
    
    "metacyc_resumen",
    
    "metacyc_predominantes",
    
    "funguild_cobertura",
    
    "funguild_resumen",
    
    "funguild_predominantes",
    
    "integracion_grupos",
    
    "integracion_invernaderos"
  )
  
  stopifnot(
    
    all(componentes %in% names(tablas))
  )
  
  texto <- capture.output({
    
    cat(
      "\n============================================================\n",
      " PROYECTO: ", proyecto, "\n",
      "============================================================\n",
      sep = ""
    )
    
    for (componente in componentes) {
      
      cat(
        
        "\n------------------------------------------------------------\n",
        
        toupper(componente),
        
        "\n------------------------------------------------------------\n",
        
        sep = ""
      )
      
      print(
        
        tablas[[componente]],
        
        row.names = FALSE,
        
        right = FALSE,
        
        max = 100000L
      )
    }
  })
  
  texto
}


# ------------------------------------------------------------
# Recopilación conjunta de los dos proyectos
# ------------------------------------------------------------

dossier_redaccion_informes <- unlist(
  
  lapply(
    
    proyectos_informes,
    
    generar_dossier_redaccion_informes
  ),
  
  use.names = FALSE
)


# ------------------------------------------------------------
# Exportación del dossier de trabajo
# ------------------------------------------------------------

directorio_redaccion_informes <- file.path(
  
  "backups",
  
  "redaccion_informes"
)

dir.create(
  
  directorio_redaccion_informes,
  
  recursive = TRUE,
  
  showWarnings = FALSE
)


ruta_dossier_redaccion_informes <- file.path(
  
  directorio_redaccion_informes,
  
  "Resultados_generales_PROSUELO_FIGURA.txt"
)


writeLines(
  
  enc2utf8(dossier_redaccion_informes),
  
  con = ruta_dossier_redaccion_informes,
  
  useBytes = TRUE
)


# ------------------------------------------------------------
# Validación del archivo generado
# ------------------------------------------------------------

stopifnot(
  
  file.exists(ruta_dossier_redaccion_informes),
  
  file.info(ruta_dossier_redaccion_informes)$size > 0,
  
  length(dossier_redaccion_informes) > 0L
)


cat(
  
  "\n============================================\n",
  
  " DOSSIER DE RESULTADOS PREPARADO\n",
  
  "============================================\n",
  
  "Proyectos: ", length(proyectos_informes), "\n",
  
  "Tablas por proyecto: 27\n",
  
  "Tablas recuperadas: 54\n",
  
  "Archivo: ", ruta_dossier_redaccion_informes, "\n",
  
  "Tamaño (bytes): ",
  
  file.info(ruta_dossier_redaccion_informes)$size, "\n",
  
  "============================================\n",
  
  sep = ""
)

# ============================================================
# 12.7.6. REDACCIÓN DE LOS RESULTADOS GENERALES
# ============================================================

# ------------------------------------------------------------
# 12.7.6.2. Caracterización del muestreo y manejo
# ------------------------------------------------------------

resultados_muestreo_manejo_informes <- list(
  
  PROSUELO = paste0(
    
    "El proyecto PROSUELO comprende 36 muestras de suelo ",
    "procedentes de 10 invernaderos pertenecientes a siete ",
    "propietarios. Ocho invernaderos están representados ",
    "por tres muestras y los dos restantes por seis muestras.\n\n",
    
    "En relación con el manejo agrícola, el 90 % de los ",
    "invernaderos presenta antecedentes de solarización, ",
    "correspondiendo el 50 % a solarización anterior y el ",
    "40 % a solarización reciente. El 50 % presenta restos ",
    "de cultivo y el 90 % dispone de enarenado.\n\n",
    
    "En el momento registrado en los metadatos, cuatro ",
    "invernaderos se encontraban sin cultivo y tres estaban ",
    "dedicados al cultivo de pimiento. Los restantes ",
    "correspondían a tomate cherry, berenjena y calabacín.\n\n",
    
    "La aplicación de estiércol o compost se registra en ",
    "cuatro invernaderos. Respecto a la localización del ",
    "abonado orgánico, cuatro presentan aplicación en la ",
    "arena, uno en el suelo y cinco figuran sin abonado ",
    "orgánico. Estas variables se presentan de acuerdo ",
    "con sus respectivos registros originales.\n\n",
    
    "No se registra el empleo de nanoburbujas en ninguno ",
    "de los invernaderos caracterizados."
  ),
  
  FIGURA = paste0(
    
    "El proyecto FIGURA comprende 33 muestras de suelo ",
    "procedentes de 13 invernaderos pertenecientes a nueve ",
    "propietarios. Diez invernaderos están representados ",
    "por tres muestras y tres por una única muestra.\n\n",
    
    "La solarización anterior se registra en 12 invernaderos ",
    "(92,3 %), mientras que uno no presenta solarización. ",
    "Los restos de cultivo se registran únicamente en un ",
    "invernadero. El enarenado está presente en el 92,3 % ",
    "de los invernaderos.\n\n",
    
    "El tomate constituye el cultivo más representado, ",
    "con siete invernaderos (53,8 %), seguido del calabacín, ",
    "con tres (23,1 %). Los restantes corresponden a ",
    "berenjena, pimiento y zucchiolo.\n\n",
    
    "La aplicación de estiércol o compost se registra en ",
    "11 invernaderos (84,6 %). El abonado orgánico se ",
    "localiza en el suelo en estos 11 invernaderos. ",
    "La modalidad de aplicación más frecuente es el surco ",
    "cubierto, registrado en seis invernaderos, seguido ",
    "del surco abierto, registrado en cuatro. En un ",
    "invernadero se registra la mezcla con el suelo.\n\n",
    
    "No se registra el empleo de nanoburbujas en ninguno ",
    "de los invernaderos caracterizados."
  )
)


# ------------------------------------------------------------
# 12.7.6.3. Caracterización edáfica
# ------------------------------------------------------------

resultados_edafica_informes <- list(
  
  PROSUELO = paste0(
    
    "Las 17 variables fisicoquímicas consideradas disponen ",
    "de resultados válidos para los diez invernaderos. ",
    "Los valores medios de pH por invernadero se sitúan ",
    "entre 8,56 y 9,45, con una media de 8,95 y una ",
    "mediana de 8,96, mostrando una reacción alcalina ",
    "en el conjunto de suelos caracterizados.\n\n",
    
    "La conductividad eléctrica presenta una media de ",
    "0,54 dS/m y un intervalo comprendido entre 0,35 ",
    "y 0,68 dS/m. Su distribución muestra una dispersión ",
    "relativamente reducida dentro del proyecto.\n\n",
    
    "El carbono orgánico total presenta una concentración ",
    "media de 6,05 g/kg y una mediana de 5,46 g/kg, ",
    "con valores comprendidos entre 2,85 y 12,84 g/kg. ",
    "El nitrógeno total presenta una media de 0,82 g/kg ",
    "y un intervalo de 0,63 a 1,40 g/kg.\n\n",
    
    "El porcentaje de agregados resistentes muestra una ",
    "variabilidad considerable, con una media del 7,51 %, ",
    "una mediana del 3,29 % y valores comprendidos entre ",
    "el 1,37 y el 29,58 %. La diferencia entre media y ",
    "mediana refleja la presencia de valores elevados ",
    "en una parte de los invernaderos.\n\n",
    
    "Entre los cationes intercambiables, el calcio ",
    "presenta la mayor concentración media ",
    "(14,37 mmol/kg), seguido del magnesio ",
    "(2,53 mmol/kg), sodio (1,10 mmol/kg) y ",
    "potasio (1,07 mmol/kg).\n\n",
    
    "Las concentraciones medias de nitrato y nitrito, ",
    "fosfato, sulfato y cloruro son de 1,75, 0,27, ",
    "0,25 y 13,82 mmol/kg, respectivamente. El cloruro ",
    "presenta valores comprendidos entre 5,66 y ",
    "25,00 mmol/kg.\n\n",
    
    "Los micronutrientes muestran diferentes grados ",
    "de variabilidad. Destaca el hierro, cuya concentración ",
    "media alcanza 4.880,61 µg/kg, con una mediana de ",
    "2.390,19 µg/kg y valores comprendidos entre ",
    "67,13 y 22.089,78 µg/kg. El manganeso, cobre ",
    "y molibdeno también presentan diferencias ",
    "entre invernaderos.\n\n",
    
    "En cuanto a la textura, las clases franco-arcillo-",
    "arenosa y franco-arenosa se encuentran ampliamente ",
    "representadas. También se registran clases francas, ",
    "franco-limosas, franco-arcillosas, arcillo-limosas, ",
    "arcillosas y arenosas francas. Algunos invernaderos ",
    "presentan más de una clase textural entre sus muestras."
  ),
  
  FIGURA = paste0(
    
    "Las 17 variables fisicoquímicas consideradas disponen ",
    "de resultados válidos para los 13 invernaderos. ",
    "El pH presenta una media de 8,21 y una mediana ",
    "de 8,33, con valores comprendidos entre 7,68 ",
    "y 8,73, correspondientes a suelos de reacción ",
    "alcalina.\n\n",
    
    "La conductividad eléctrica presenta una media de ",
    "0,92 dS/m y una mediana de 0,53 dS/m. Los valores ",
    "oscilan entre 0,20 y 4,36 dS/m, mientras que el ",
    "intervalo intercuartílico se sitúa entre 0,45 ",
    "y 0,77 dS/m. Esta distribución refleja la presencia ",
    "de valores elevados respecto a la tendencia central ",
    "del proyecto.\n\n",
    
    "El carbono orgánico total presenta una media de ",
    "12,15 g/kg y una mediana de 9,01 g/kg, con valores ",
    "comprendidos entre 4,15 y 30,32 g/kg. El nitrógeno ",
    "total presenta una media de 1,82 g/kg y una ",
    "mediana de 1,25 g/kg, con un máximo de 5,11 g/kg.\n\n",
    
    "El porcentaje de agregados resistentes presenta ",
    "una media del 27,06 % y una mediana del 23,15 %. ",
    "Los valores se sitúan entre el 12,89 y el 62,32 %, ",
    "con un intervalo intercuartílico comprendido ",
    "entre el 17,60 y el 28,33 %.\n\n",
    
    "El calcio constituye el catión intercambiable ",
    "con mayor concentración media (11,41 mmol/kg), ",
    "seguido del sodio (2,26 mmol/kg), magnesio ",
    "(1,89 mmol/kg) y potasio (1,68 mmol/kg).\n\n",
    
    "Entre los aniones analizados destaca la variabilidad ",
    "del nitrato y nitrito, cuya concentración media ",
    "es de 10,12 mmol/kg, frente a una mediana de ",
    "1,40 mmol/kg y un máximo de 97,51 mmol/kg. ",
    "El cloruro presenta igualmente una distribución ",
    "con valores elevados respecto a la mediana, ",
    "alcanzando un máximo de 209,14 mmol/kg.\n\n",
    
    "Las concentraciones medias de fosfato y sulfato ",
    "son de 0,47 y 3,06 mmol/kg, respectivamente. ",
    "Los micronutrientes presentan diferencias entre ",
    "invernaderos, destacando la dispersión del ",
    "manganeso y el molibdeno. Las concentraciones ",
    "medias de hierro y cobre son de 452,33 y ",
    "385,78 µg/kg, respectivamente.\n\n",
    
    "Las clases texturales más representadas son la ",
    "franca y la franco-arenosa. También se registran ",
    "texturas franco-arcillo-arenosas, arenosas francas ",
    "y franco-arcillo-limosas. La coexistencia de ",
    "diferentes clases texturales en algunos invernaderos ",
    "refleja la heterogeneidad de las muestras disponibles."
  )
)


# ------------------------------------------------------------
# 12.7.6.4. Diversidad microbiológica
# ------------------------------------------------------------

resultados_diversidad_informes <- list(
  
  PROSUELO = paste0(
    
    "**Profundidad de secuenciación.** El número medio ",
    "de lecturas por invernadero es de 33.875 para ",
    "el marcador 16S y de 54.223 para ITS. Los valores ",
    "se sitúan entre 12.814 y 59.509 lecturas para ",
    "16S y entre 24.001 y 87.095 para ITS.\n\n",
    
    "**Diversidad alfa procariota.** La riqueza observada ",
    "presenta una media de 557,7 y valores comprendidos ",
    "entre 210,3 y 994,0. El índice de Shannon presenta ",
    "una media de 5,424 y una mediana de 5,429, con ",
    "un intervalo de 4,489 a 6,228. El índice de Simpson ",
    "presenta una media de 0,990.\n\n",
    
    "Tras la estandarización a 5.000 lecturas, el índice ",
    "de Shannon presenta una media de 5,374 y una ",
    "mediana de 5,385, manteniéndose próximo a los ",
    "valores obtenidos sin dicha estandarización.\n\n",
    
    "**Diversidad alfa fúngica.** La riqueza observada ",
    "presenta una media de 128,6 y valores comprendidos ",
    "entre 30,7 y 306,7. El índice de Shannon presenta ",
    "una media de 3,175 y una mediana de 3,258, ",
    "mientras que el índice de Simpson alcanza una ",
    "media de 0,893. El Shannon estandarizado a ",
    "7.000 lecturas presenta una media de 3,167.\n\n",
    
    "**Diversidad beta.** Los dos primeros ejes de la ",
    "ordenación global representan conjuntamente el ",
    "20,98 % de la variación para 16S y el 16,24 % ",
    "para ITS. Las representaciones permiten visualizar ",
    "la posición relativa de los invernaderos del ",
    "proyecto en las ordenaciones originales, aunque ",
    "solo recogen una parte de la variación total."
  ),
  
  FIGURA = paste0(
    
    "**Profundidad de secuenciación.** El número medio ",
    "de lecturas por invernadero es de 40.783 para ",
    "16S y de 46.283 para ITS. Los valores se sitúan ",
    "entre 24.415 y 56.549 lecturas para 16S y ",
    "entre 15.147 y 93.740 para ITS.\n\n",
    
    "**Diversidad alfa procariota.** La riqueza observada ",
    "presenta una media de 759,2 y una mediana de ",
    "701,0, con valores comprendidos entre 531,3 ",
    "y 1.143,0. El índice de Shannon presenta una ",
    "media de 5,844 y una mediana de 5,803, con ",
    "valores entre 5,350 y 6,536. El índice de ",
    "Simpson presenta una media de 0,994.\n\n",
    
    "El Shannon estandarizado a 5.000 lecturas presenta ",
    "una media de 5,773 y una mediana de 5,742. ",
    "Sus valores centrales se mantienen próximos a ",
    "los obtenidos sin estandarización.\n\n",
    
    "**Diversidad alfa fúngica.** La riqueza observada ",
    "presenta una media de 123,6 y valores comprendidos ",
    "entre 43,7 y 240,0. El índice de Shannon presenta ",
    "una media de 3,310 y una mediana de 3,286. ",
    "El índice de Simpson alcanza una media de 0,907. ",
    "El Shannon estandarizado a 7.000 lecturas ",
    "presenta una media de 3,303.\n\n",
    
    "**Diversidad beta.** Los dos primeros ejes de la ",
    "ordenación global representan conjuntamente el ",
    "20,98 % de la variación para 16S y el 16,24 % ",
    "para ITS. Los invernaderos se representan mediante ",
    "sus coordenadas originales, sin recalcular la ",
    "ordenación para el proyecto. La interpretación ",
    "de las proximidades gráficas debe considerar ",
    "la proporción de variación no representada."
  )
)


# ------------------------------------------------------------
# 12.7.6.5. Composición taxonómica
# ------------------------------------------------------------

resultados_taxonomia_informes <- list(
  
  PROSUELO = paste0(
    
    "**Composición procariota a nivel de filo.** ",
    "Proteobacteria presenta la mayor abundancia ",
    "relativa media (14,45 %), seguido de Patescibacteria ",
    "(11,54 %), Chloroflexi (10,90 %), Bacteroidota ",
    "(8,24 %) y Planctomycetota (6,93 %).\n\n",
    
    "Patescibacteria muestra una variabilidad considerable, ",
    "con abundancias comprendidas entre el 2,23 y el ",
    "20,73 %. Firmicutes presenta una media del 5,33 %, ",
    "frente a una mediana del 2,94 % y un máximo ",
    "del 19,64 %. Las lecturas clasificadas únicamente ",
    "dentro del dominio Bacteria representan, en promedio, ",
    "el 6,72 %.\n\n",
    
    "**Composición procariota a nivel de familia.** ",
    "La categoría sin clasificación familiar asignada ",
    "al dominio Bacteria presenta una abundancia media ",
    "del 6,72 %. Entre las familias identificadas ",
    "destacan Gemmatimonadaceae (2,98 %), ",
    "Nitrosomonadaceae (2,35 %) y Phycisphaeraceae ",
    "(2,07 %), junto con otras categorías taxonómicas ",
    "como A4b y MBNT15. La composición familiar se ",
    "distribuye entre numerosas categorías sin una ",
    "familia claramente dominante.\n\n",
    
    "**Composición fúngica a nivel de filo.** ",
    "Ascomycota constituye el filo predominante, con ",
    "una abundancia relativa media del 78,85 % y una ",
    "mediana del 85,35 %. Basidiomycota presenta una ",
    "media del 16,73 %, aunque su abundancia varía ",
    "entre el 3,22 y el 54,71 %. Los restantes filos ",
    "presentan abundancias medias inferiores al 1 %.\n\n",
    
    "**Composición fúngica a nivel de familia.** ",
    "Orbiliaceae constituye la familia predominante, ",
    "con una abundancia media del 55,19 % y valores ",
    "comprendidos entre el 26,98 y el 86,12 %. ",
    "Las categorías de Ascomycota sin clasificación ",
    "familiar representan el 11,60 %, mientras que ",
    "Cladosporiaceae alcanza el 7,51 %.\n\n",
    
    "Otras familias, como Filobasidiaceae, ",
    "Psathyrellaceae y Sporidiobolaceae, presentan ",
    "diferencias pronunciadas entre sus abundancias ",
    "medias y medianas, mostrando una representación ",
    "desigual entre invernaderos."
  ),
  
  FIGURA = paste0(
    
    "**Composición procariota a nivel de filo.** ",
    "Proteobacteria presenta la mayor abundancia ",
    "relativa media (21,15 %), seguido de Firmicutes ",
    "(14,52 %), Acidobacteriota (8,89 %), Chloroflexi ",
    "(8,61 %) y Actinobacteriota (7,74 %).\n\n",
    
    "Firmicutes muestra una variabilidad considerable, ",
    "con abundancias comprendidas entre el 1,24 y el ",
    "35,22 % y una mediana del 9,33 %. También se ",
    "registran diferencias entre invernaderos en ",
    "Acidobacteriota y Bacteroidota. Las lecturas ",
    "clasificadas únicamente dentro del dominio ",
    "Bacteria representan, en promedio, el 4,25 %.\n\n",
    
    "**Composición procariota a nivel de familia.** ",
    "Bacillaceae constituye la familia identificada ",
    "con mayor abundancia media (9,19 %), con valores ",
    "comprendidos entre el 0,94 y el 26,24 %. ",
    "Le siguen Gemmatimonadaceae (3,39 %), ",
    "Nitrosomonadaceae (3,23 %) y Nitrospiraceae ",
    "(1,97 %). Las categorías sin clasificación ",
    "familiar también contribuyen de forma apreciable ",
    "a la composición del perfil.\n\n",
    
    "**Composición fúngica a nivel de filo.** ",
    "Ascomycota constituye el filo predominante, con ",
    "una abundancia media del 82,93 % y una mediana ",
    "del 89,06 %. Basidiomycota presenta una media ",
    "del 12,76 % y valores comprendidos entre el ",
    "0,20 y el 44,09 %. Mortierellomycota presenta ",
    "una abundancia media del 1,00 %, mientras que ",
    "los restantes filos identificados presentan ",
    "abundancias medias inferiores al 1 %.\n\n",
    
    "**Composición fúngica a nivel de familia.** ",
    "Orbiliaceae constituye la familia predominante, ",
    "con una abundancia media del 64,60 %, una ",
    "mediana del 68,51 % y valores comprendidos ",
    "entre el 25,11 y el 93,05 %.\n\n",
    
    "Las categorías de Ascomycota sin clasificación ",
    "familiar representan el 10,69 %, seguidas de ",
    "Malasseziaceae (5,02 %) y Filobasidiaceae ",
    "(2,86 %). Estas dos últimas familias presentan ",
    "medianas considerablemente inferiores a sus ",
    "medias, reflejando una distribución desigual ",
    "de sus abundancias entre invernaderos."
  )
)


# ------------------------------------------------------------
# 12.7.6.6. Caracterización de arqueas
# ------------------------------------------------------------

resultados_arqueas_informes <- list(
  
  PROSUELO = paste0(
    
    "Las arqueas se encuentran representadas en los ",
    "perfiles procariotas de los diez invernaderos. ",
    "Su abundancia relativa media es del 5,547 %, ",
    "con una mediana del 5,515 % y una desviación ",
    "estándar de 3,169 puntos porcentuales.\n\n",
    
    "Los valores se sitúan entre el 0,952 y el ",
    "11,072 %, con un intervalo intercuartílico ",
    "comprendido entre el 3,602 y el 7,160 %. ",
    "Estos resultados muestran diferencias en la ",
    "representación relativa de las arqueas dentro ",
    "de las comunidades procariotas del proyecto.\n\n",
    
    "Las abundancias descritas corresponden a ",
    "proporciones de lecturas y no a estimaciones ",
    "de biomasa o actividad metabólica."
  ),
  
  FIGURA = paste0(
    
    "Las arqueas se encuentran representadas en los ",
    "perfiles procariotas de los 13 invernaderos. ",
    "Su abundancia relativa media es del 0,930 %, ",
    "con una mediana del 0,845 % y una desviación ",
    "estándar de 0,778 puntos porcentuales.\n\n",
    
    "Los valores se sitúan entre el 0,053 y el ",
    "2,334 %, con un intervalo intercuartílico ",
    "comprendido entre el 0,274 y el 1,521 %. ",
    "Aunque su contribución relativa es reducida ",
    "dentro del conjunto de lecturas procariotas, ",
    "se observan diferencias entre invernaderos.\n\n",
    
    "Estas proporciones no permiten determinar ",
    "directamente la abundancia absoluta ni la ",
    "actividad metabólica de las arqueas."
  )
)


# ------------------------------------------------------------
# 12.7.6.7. Potencial funcional procariota
# ------------------------------------------------------------

# 12.7.6.7.1. Calidad técnica de las predicciones PICRUSt2

resultados_picrust2_calidad_informes <- list(
  
  PROSUELO = paste0(
    
    "El NSTI medio presenta un valor promedio de ",
    "0,195 y una mediana de 0,198. Los valores medios ",
    "por invernadero se sitúan entre 0,161 y 0,226.\n\n",
    
    "La cobertura media de las predicciones alcanza ",
    "el 98,82 %, con valores comprendidos entre ",
    "el 95,88 y el 99,84 %. La cobertura ponderada ",
    "presenta una media del 98,79 %.\n\n",
    
    "Los resultados muestran una elevada representación ",
    "de las lecturas en el proceso de predicción. ",
    "No obstante, la cobertura no constituye una ",
    "validación experimental de las funciones inferidas."
  ),
  
  FIGURA = paste0(
    
    "El NSTI medio presenta un valor promedio de ",
    "0,163 y una mediana de 0,166. Los valores medios ",
    "por invernadero se sitúan entre 0,122 y 0,232.\n\n",
    
    "La cobertura media de las predicciones alcanza ",
    "el 99,74 %, con valores comprendidos entre ",
    "el 99,04 y el 100,00 %. La cobertura ponderada ",
    "presenta una media del 99,75 %.\n\n",
    
    "La proporción de lecturas representadas en el ",
    "proceso de predicción es elevada en el conjunto ",
    "de invernaderos. Estos indicadores describen ",
    "las características técnicas de las predicciones ",
    "y no su exactitud funcional experimental."
  )
)


# 12.7.6.7.2. Panel biogeoquímico

resultados_panel_biogeoquimico_informes <- list(
  
  PROSUELO = paste0(
    
    "De las 152 entradas funcionales consideradas ",
    "en el panel biogeoquímico, 150 presentan ",
    "abundancia predicha positiva en al menos un ",
    "invernadero. Un total de 133 son ubicuas, ",
    "17 presentan una distribución parcial y dos ",
    "no se detectan en las predicciones del proyecto.\n\n",
    
    "**Ciclo del carbono.** De las 51 entradas ",
    "funcionales consideradas, 43 son ubicuas, ",
    "seis presentan una distribución parcial y ",
    "dos no se detectan. Se registran predicciones ",
    "relacionadas con la degradación de quitina, ",
    "almidón y otros polisacáridos, así como con ",
    "la transformación de compuestos de un carbono. ",
    "Las funciones no detectadas corresponden a ",
    "la celobiosidasa EC 3.2.1.176 y al ortólogo ",
    "K15920 asociado a xilosidasa.\n\n",
    
    "**Ciclo del nitrógeno.** De las 34 entradas ",
    "funcionales, 33 son ubicuas y una presenta ",
    "una distribución parcial. Las cuatro rutas ",
    "metabólicas y los 17 ortólogos KEGG incluidos ",
    "en este ciclo presentan abundancia predicha ",
    "positiva en todos los invernaderos. Se incluyen ",
    "funciones relacionadas con la transformación ",
    "de compuestos nitrogenados, fijación de nitrógeno ",
    "y reducción de nitrato y nitrito.\n\n",
    
    "**Ciclo del fósforo.** De las 29 entradas ",
    "funcionales, 24 son ubicuas y cinco presentan ",
    "una distribución parcial. Se registran funciones ",
    "relacionadas con fosfatasas, fitasas, transporte ",
    "de fosfato y metabolismo de fosfonatos y ",
    "polifosfatos.\n\n",
    
    "**Ciclo del azufre.** De las 38 entradas ",
    "funcionales, 33 son ubicuas y cinco presentan ",
    "una distribución parcial. Las predicciones ",
    "incluyen funciones relacionadas con la ",
    "asimilación de sulfato y la transformación ",
    "de diferentes compuestos de azufre.\n\n",
    
    "Las representaciones gráficas contextualizan ",
    "cada entrada funcional respecto a su propia ",
    "distribución dentro del proyecto. Las categorías ",
    "representadas no constituyen niveles de ",
    "actividad biogeoquímica."
  ),
  
  FIGURA = paste0(
    
    "Las 152 entradas funcionales consideradas ",
    "en el panel biogeoquímico presentan abundancia ",
    "predicha positiva en al menos un invernadero. ",
    "Un total de 132 son ubicuas y 20 presentan ",
    "una distribución parcial. No se registran ",
    "entradas completamente ausentes de las ",
    "predicciones del proyecto.\n\n",
    
    "**Ciclo del carbono.** De las 51 entradas ",
    "funcionales, 43 son ubicuas y ocho presentan ",
    "una distribución parcial. Las predicciones ",
    "incluyen funciones relacionadas con la ",
    "degradación de quitina, almidón y otros ",
    "polisacáridos, así como con la transformación ",
    "de compuestos de un carbono.\n\n",
    
    "**Ciclo del nitrógeno.** De las 34 entradas ",
    "funcionales, 32 son ubicuas y dos presentan ",
    "una distribución parcial. Las cuatro rutas ",
    "metabólicas consideradas presentan abundancia ",
    "predicha positiva en todos los invernaderos. ",
    "Se registran funciones relacionadas con la ",
    "fijación de nitrógeno y la transformación ",
    "de diferentes compuestos nitrogenados.\n\n",
    
    "**Ciclo del fósforo.** De las 29 entradas ",
    "funcionales, 24 son ubicuas y cinco presentan ",
    "una distribución parcial. Se incluyen funciones ",
    "relacionadas con fosfatasas, fitasas, transporte ",
    "de fosfato y metabolismo de fosfonatos y ",
    "polifosfatos.\n\n",
    
    "**Ciclo del azufre.** De las 38 entradas ",
    "funcionales, 33 son ubicuas y cinco presentan ",
    "una distribución parcial. Las predicciones ",
    "incluyen funciones relacionadas con la ",
    "asimilación de sulfato y la transformación ",
    "de diferentes compuestos de azufre.\n\n",
    
    "La presencia generalizada de numerosas entradas ",
    "funcionales coexiste con diferencias en sus ",
    "abundancias relativas predichas. Estas diferencias ",
    "se representan mediante la contextualización ",
    "individual de cada función dentro del proyecto."
  )
)


# 12.7.6.7.3. Perfiles de rutas metabólicas MetaCyc

resultados_metacyc_informes <- list(
  
  PROSUELO = paste0(
    
    "El catálogo MetaCyc comprende 572 rutas ",
    "metabólicas, de las cuales 560 presentan ",
    "abundancia predicha positiva en al menos ",
    "un invernadero. Un total de 459 rutas son ",
    "ubicuas, 101 presentan una distribución ",
    "parcial y 12 no se detectan.\n\n",
    
    "La ruta con mayor abundancia relativa media ",
    "corresponde a la maduración del peptidoglicano ",
    "(PWY0-1586; 1,341 %), seguida de la degradación ",
    "del fitol (PWY66-389; 0,969 %) y la rama ",
    "no oxidativa de la vía de las pentosas fosfato ",
    "(NONOXIPENT-PWY; 0,776 %).\n\n",
    
    "Entre las rutas predominantes también se ",
    "encuentran procesos relacionados con la ",
    "biosíntesis de ácidos grasos, aminoácidos ",
    "y otros componentes celulares.\n\n",
    
    "Las diez rutas predominantes representan ",
    "conjuntamente el 8,13 % de la abundancia ",
    "relativa media del perfil MetaCyc. Todas ",
    "ellas presentan abundancia predicha positiva ",
    "en los diez invernaderos. La proporción ",
    "acumulada muestra que el perfil funcional ",
    "se distribuye entre un elevado número de rutas."
  ),
  
  FIGURA = paste0(
    
    "El catálogo MetaCyc comprende 572 rutas ",
    "metabólicas, de las cuales 566 presentan ",
    "abundancia predicha positiva en al menos ",
    "un invernadero. Un total de 477 rutas son ",
    "ubicuas, 89 presentan una distribución ",
    "parcial y seis no se detectan.\n\n",
    
    "La ruta con mayor abundancia relativa media ",
    "corresponde a la maduración del peptidoglicano ",
    "(PWY0-1586; 1,593 %), seguida de la degradación ",
    "del fitol (PWY66-389; 1,076 %) y la biosíntesis ",
    "de cis-vaccenato (PWY-5973; 0,729 %).\n\n",
    
    "Entre las rutas predominantes también se ",
    "encuentran procesos relacionados con el ",
    "aprovechamiento de ácidos grasos, la vía ",
    "de las pentosas fosfato y la biosíntesis ",
    "de aminoácidos y componentes celulares.\n\n",
    
    "Las diez rutas predominantes representan ",
    "conjuntamente el 8,16 % de la abundancia ",
    "relativa media del perfil MetaCyc. Todas ",
    "ellas presentan abundancia predicha positiva ",
    "en los 13 invernaderos. El perfil muestra ",
    "una distribución de las abundancias entre ",
    "numerosas rutas metabólicas."
  )
)


# ------------------------------------------------------------
# 12.7.6.8. Potencial funcional fúngico
# ------------------------------------------------------------

# 12.7.6.8.1. Cobertura de las asignaciones FUNGuild

resultados_funguild_cobertura_informes <- list(
  
  PROSUELO = paste0(
    
    "La cobertura principal media de las asignaciones ",
    "funcionales alcanza el 76,05 %, con una mediana ",
    "del 79,06 % y valores comprendidos entre el ",
    "52,24 y el 94,08 %.\n\n",
    
    "La cobertura ampliada presenta una media del ",
    "84,88 %, mientras que la cobertura principal ",
    "ponderada alcanza el 76,04 %. La cobertura ",
    "principal muestra diferencias entre invernaderos, ",
    "por lo que la proporción de lecturas representadas ",
    "en los perfiles funcionales no es homogénea."
  ),
  
  FIGURA = paste0(
    
    "La cobertura principal media de las asignaciones ",
    "funcionales alcanza el 81,15 %, con una mediana ",
    "del 81,32 % y valores comprendidos entre el ",
    "53,49 y el 96,98 %.\n\n",
    
    "La cobertura ampliada presenta una media del ",
    "85,29 %, mientras que la cobertura principal ",
    "ponderada alcanza el 81,29 %. Se observan ",
    "diferencias entre invernaderos en la proporción ",
    "de lecturas representadas mediante las ",
    "asignaciones funcionales consideradas."
  )
)


# 12.7.6.8.2. Composición de los gremios funcionales

resultados_funguild_gremios_informes <- list(
  
  PROSUELO = paste0(
    
    "De las 72 categorías funcionales incluidas ",
    "en el catálogo, 49 presentan abundancia ",
    "positiva en al menos un invernadero. Tres ",
    "categorías son ubicuas, 46 presentan una ",
    "distribución parcial y 23 no se detectan.\n\n",
    
    "El perfil funcional está dominado por la ",
    "categoría Wood Saprotroph, correspondiente ",
    "a saprótrofos de madera, con una abundancia ",
    "relativa media del 72,69 % y una mediana ",
    "del 71,47 %. Su intervalo intercuartílico ",
    "se sitúa entre el 66,27 y el 91,05 %.\n\n",
    
    "La segunda categoría predominante es Undefined ",
    "Saprotroph, correspondiente a saprótrofos ",
    "no especificados, con una abundancia media ",
    "del 11,05 %. Ambas categorías presentan ",
    "abundancia positiva en todos los invernaderos.\n\n",
    
    "También se registran categorías combinadas ",
    "que incluyen asignaciones saprotróficas, ",
    "patogénicas, simbióticas y endofíticas. La ",
    "categoría Plant Pathogen presenta una media ",
    "del 1,49 % y una prevalencia del 80 %. ",
    "La categoría Arbuscular Mycorrhizal presenta ",
    "una media del 0,34 % y una prevalencia del 20 %.\n\n",
    
    "Las diez categorías predominantes representan ",
    "conjuntamente el 98,36 % de la abundancia ",
    "relativa media de los perfiles funcionales ",
    "asignados. Estos porcentajes se refieren a ",
    "las lecturas incluidas en el perfil principal ",
    "de FUNGuild, no al conjunto de lecturas ITS."
  ),
  
  FIGURA = paste0(
    
    "De las 72 categorías funcionales incluidas ",
    "en el catálogo, 57 presentan abundancia ",
    "positiva en al menos un invernadero. Dos ",
    "categorías son ubicuas, 55 presentan una ",
    "distribución parcial y 15 no se detectan.\n\n",
    
    "El perfil funcional está dominado por la ",
    "categoría Wood Saprotroph, correspondiente ",
    "a saprótrofos de madera, con una abundancia ",
    "relativa media del 78,72 % y una mediana ",
    "del 88,61 %. Su intervalo intercuartílico ",
    "se sitúa entre el 58,73 y el 94,71 %.\n\n",
    
    "La categoría Undefined Saprotroph presenta ",
    "una abundancia relativa media del 8,51 % ",
    "y una mediana del 2,99 %. Ambas categorías ",
    "saprotróficas presentan abundancia positiva ",
    "en los 13 invernaderos.\n\n",
    
    "La categoría combinada Animal Pathogen-Undefined ",
    "Saprotroph presenta una media del 5,59 % y ",
    "una mediana del 0,10 %, mostrando una distribución ",
    "desigual entre invernaderos. La categoría ",
    "Plant Pathogen presenta una media del 1,35 % ",
    "y una prevalencia del 69,2 %.\n\n",
    
    "Entre las categorías predominantes también ",
    "se registra Arbuscular Mycorrhizal-Endophyte, ",
    "con una abundancia media del 0,25 % y una ",
    "prevalencia del 23,1 %.\n\n",
    
    "Las diez categorías predominantes representan ",
    "conjuntamente el 98,10 % de la abundancia ",
    "relativa media de los perfiles funcionales ",
    "asignados. Las abundancias corresponden al ",
    "conjunto de lecturas incluidas en el perfil ",
    "principal de FUNGuild."
  )
)


# ------------------------------------------------------------
# 12.7.6.9. Integración multivariante
# ------------------------------------------------------------

resultados_integracion_informes <- list(
  
  PROSUELO = paste0(
    
    "Los diez invernaderos del proyecto se distribuyen ",
    "entre tres grupos procedentes del análisis ",
    "multivariante global. El grupo 1 comprende siete ",
    "invernaderos (70 %), el grupo 3 comprende dos ",
    "(20 %) y el grupo 4 comprende uno (10 %).\n\n",
    
    "Los coeficientes individuales de silueta se ",
    "sitúan entre -0,005 y 0,340. Se registra un ",
    "invernadero con un coeficiente ligeramente ",
    "negativo, mientras que los restantes presentan ",
    "valores positivos. En conjunto, los valores ",
    "indican una separación limitada entre los ",
    "grupos para los invernaderos del proyecto.\n\n",
    
    "Las distancias medias respecto a los restantes ",
    "invernaderos del proyecto se sitúan entre ",
    "0,835 y 1,107. Las distancias al invernadero ",
    "más próximo oscilan entre 0,505 y 0,834.\n\n",
    
    "La representación mediante coordenadas principales ",
    "permite visualizar la posición de los invernaderos ",
    "en el espacio multivariante integrado. Los grupos ",
    "recuperados describen patrones de similitud y ",
    "diferenciación conjunta de las propiedades ",
    "edáficas, taxonómicas y funcionales, sin establecer ",
    "una jerarquía de calidad del suelo."
  ),
  
  FIGURA = paste0(
    
    "Los 13 invernaderos del proyecto se distribuyen ",
    "entre tres grupos procedentes del análisis ",
    "multivariante global. El grupo 1 comprende nueve ",
    "invernaderos (69,2 %), el grupo 3 comprende tres ",
    "(23,1 %) y el grupo 4 comprende uno (7,7 %).\n\n",
    
    "Los coeficientes individuales de silueta son ",
    "positivos y se sitúan entre 0,048 y 0,331. ",
    "Estos valores muestran una separación limitada ",
    "entre los grupos para los invernaderos del ",
    "proyecto, con diferentes grados de ajuste ",
    "individual a sus respectivos agrupamientos.\n\n",
    
    "Las distancias medias respecto a los restantes ",
    "invernaderos del proyecto se sitúan entre ",
    "0,737 y 1,180. Las distancias al invernadero ",
    "más próximo oscilan entre 0,325 y 0,955.\n\n",
    
    "La ordenación multivariante permite representar ",
    "la posición relativa de los invernaderos a ",
    "partir de la integración de las características ",
    "edáficas, taxonómicas y funcionales. Los grupos ",
    "identificados constituyen agrupaciones descriptivas ",
    "y no categorías de calidad o aptitud agronómica."
  )
)


# ------------------------------------------------------------
# 12.7.6.10. Recopilación de los textos de resultados
# ------------------------------------------------------------

recopilar_textos_resultados_generales <- function(proyecto) {
  
  stopifnot(
    proyecto %in% proyectos_informes
  )
  
  list(
    
    muestreo_manejo =
      resultados_muestreo_manejo_informes[[proyecto]],
    
    edafica =
      resultados_edafica_informes[[proyecto]],
    
    diversidad =
      resultados_diversidad_informes[[proyecto]],
    
    taxonomia =
      resultados_taxonomia_informes[[proyecto]],
    
    arqueas =
      resultados_arqueas_informes[[proyecto]],
    
    picrust2_calidad =
      resultados_picrust2_calidad_informes[[proyecto]],
    
    panel_biogeoquimico =
      resultados_panel_biogeoquimico_informes[[proyecto]],
    
    metacyc =
      resultados_metacyc_informes[[proyecto]],
    
    funguild_cobertura =
      resultados_funguild_cobertura_informes[[proyecto]],
    
    funguild_gremios =
      resultados_funguild_gremios_informes[[proyecto]],
    
    integracion =
      resultados_integracion_informes[[proyecto]]
  )
}


textos_resultados_informes_generales <- setNames(
  
  lapply(
    
    proyectos_informes,
    
    recopilar_textos_resultados_generales
  ),
  
  proyectos_informes
)


# ------------------------------------------------------------
# Exportación de los textos de resultados
# ------------------------------------------------------------

for (proyecto in proyectos_informes) {
  
  textos <- textos_resultados_informes_generales[[proyecto]]
  
  contenido <- unlist(
    
    lapply(
      
      names(textos),
      
      function(componente) {
        
        c(
          
          paste0(
            "\n",
            toupper(componente),
            "\n"
          ),
          
          textos[[componente]],
          
          "\n"
        )
      }
    ),
    
    use.names = FALSE
  )
  
  writeLines(
    
    enc2utf8(contenido),
    
    con = file.path(
      
      carpetas_informes[[proyecto]][["tablas"]],
      
      "textos_resultados_generales.txt"
    ),
    
    useBytes = TRUE
  )
}


# ------------------------------------------------------------
# 12.7.6.11. Validación de los textos de resultados
# ------------------------------------------------------------

control_textos_resultados_generales <- do.call(
  
  rbind,
  
  lapply(
    
    proyectos_informes,
    
    function(proyecto) {
      
      textos <- textos_resultados_informes_generales[[proyecto]]
      
      otro_proyecto <- setdiff(
        proyectos_informes,
        proyecto
      )
      
      archivo <- file.path(
        
        carpetas_informes[[proyecto]][["tablas"]],
        
        "textos_resultados_generales.txt"
      )
      
      texto_completo <- paste(
        unlist(textos),
        collapse = "\n"
      )
      
      data.frame(
        
        Proyecto = proyecto,
        
        Componentes = length(textos),
        
        Palabras = length(
          
          strsplit(
            
            trimws(texto_completo),
            
            "[[:space:]]+"
          )[[1]]
        ),
        
        Textos_completos = all(
          
          vapply(
            
            textos,
            
            function(texto) {
              
              is.character(texto) &&
                length(texto) == 1L &&
                !anyNA(texto) &&
                nzchar(trimws(texto))
            },
            
            logical(1)
          )
        ),
        
        Informe_independiente = !grepl(
          
          otro_proyecto,
          
          texto_completo,
          
          fixed = TRUE
        ),
        
        Archivo_exportado =
          
          file.exists(archivo) &&
          file.info(archivo)$size > 0,
        
        stringsAsFactors = FALSE
      )
    }
  )
)


rownames(control_textos_resultados_generales) <- NULL


stopifnot(
  
  nrow(control_textos_resultados_generales) == 2L,
  
  all(
    control_textos_resultados_generales$Componentes == 11L
  ),
  
  all(
    control_textos_resultados_generales$Textos_completos
  ),
  
  all(
    control_textos_resultados_generales$Informe_independiente
  ),
  
  all(
    control_textos_resultados_generales$Archivo_exportado
  )
)


print(control_textos_resultados_generales)


cat(
  
  "\n============================================\n",
  
  " REDACCIÓN DE RESULTADOS COMPLETADA\n",
  
  "============================================\n",
  
  "Proyectos: 2\n",
  
  "Apartados de resultados por informe: 8\n",
  
  "Componentes de redacción por proyecto: 11\n",
  
  "Componentes de redacción totales: 22\n",
  
  "Textos específicos e independientes.\n",
  
  "Resultados originales conservados.\n",
  
  "Textos exportados correctamente.\n",
  
  "============================================\n",
  
  sep = ""
)

# ============================================================
# 12.7.7. DISCUSIÓN INTEGRADA Y LIMITACIONES DEL ESTUDIO
# ============================================================

# 12.7.7.1. Discusión integrada del proyecto PROSUELO

discusion_prosuelo_informes <- paste0(
  
  "Los resultados obtenidos en el proyecto PROSUELO muestran ",
  "un conjunto de suelos de reacción alcalina, con una ",
  "conductividad eléctrica relativamente homogénea y diferencias ",
  "entre invernaderos en el contenido de carbono orgánico, ",
  "la estabilidad de los agregados y las concentraciones de ",
  "determinados elementos. Esta heterogeneidad debe interpretarse ",
  "en el contexto de las distintas características texturales ",
  "y prácticas de manejo agrícola registradas. Las propiedades ",
  "fisicoquímicas del suelo constituyen factores relevantes ",
  "en la configuración de las comunidades microbiológicas ",
  generar_cita_informes("Fierer2017"),
  ". No obstante, el diseño del estudio no permite atribuir ",
  "las diferencias observadas a prácticas agrícolas concretas.",
  
  "\n\n",
  
  "La caracterización microbiológica evidencia una diversidad ",
  "procariota y fúngica variable entre invernaderos. La proximidad ",
  "entre los valores centrales del índice de Shannon original ",
  "y estandarizado indica que el patrón descriptivo general ",
  "de este indicador se mantiene tras la estandarización ",
  "de la profundidad de secuenciación. La composición procariota ",
  "se distribuye entre numerosos grupos taxonómicos, mientras ",
  "que la comunidad fúngica presenta un predominio de Ascomycota ",
  "y, particularmente, de la familia Orbiliaceae. Las arqueas ",
  "también constituyen una fracción variable de los perfiles ",
  "procariotas. Estos resultados ponen de manifiesto la ",
  "heterogeneidad microbiológica de los suelos caracterizados, ",
  "sin que puedan establecerse categorías de calidad a partir ",
  "de las abundancias relativas o los índices de diversidad.",
  
  "\n\n",
  
  "Las predicciones funcionales obtenidas mediante PICRUSt2 ",
  "muestran una amplia representación de funciones relacionadas ",
  "con los ciclos del carbono, nitrógeno, fósforo y azufre. ",
  "La presencia predicha generalizada de numerosas funciones ",
  "y rutas MetaCyc sugiere la existencia de un repertorio ",
  "funcional potencial compartido entre los invernaderos, ",
  "aunque con diferencias en su representación relativa. ",
  "Estas predicciones constituyen aproximaciones al potencial ",
  "funcional de las comunidades y no mediciones directas ",
  "de su actividad metabólica ",
  generar_cita_informes("Douglas2020"),
  ". Por su parte, las asignaciones de FUNGuild muestran ",
  "un predominio de categorías saprotróficas entre las ",
  "lecturas con asignación funcional. Su interpretación ",
  "debe considerar la cobertura y la naturaleza inferida ",
  "de estas asignaciones ",
  generar_cita_informes("Nguyen2016"),
  ".",
  
  "\n\n",
  
  "La integración multivariante permite sintetizar las ",
  "diferencias conjuntas en las características edáficas, ",
  "taxonómicas y funcionales. La separación limitada de ",
  "los grupos indica que los agrupamientos deben entenderse ",
  "como patrones descriptivos de similitud y no como tipos ",
  "de suelo claramente diferenciados o categorías de aptitud ",
  "agronómica.",
  
  "\n\n",
  
  "Entre las principales limitaciones del estudio se encuentran ",
  "el número de invernaderos caracterizados, la distribución ",
  "desigual de muestras y la naturaleza descriptiva del ",
  "diseño. Las abundancias relativas obtenidas mediante ",
  "secuenciación no representan cantidades absolutas de ",
  "microorganismos, y las predicciones funcionales no permiten ",
  "confirmar procesos biogeoquímicos activos, patogenicidad ",
  "o asociaciones simbióticas efectivas. En consecuencia, ",
  "los resultados deben considerarse una caracterización ",
  "de referencia de los suelos estudiados, útil para orientar ",
  "futuras evaluaciones y seguimientos, pero insuficiente ",
  "por sí sola para establecer recomendaciones específicas ",
  "de manejo agrícola."
)


# 12.7.7.2. Discusión integrada del proyecto FIGURA

discusion_figura_informes <- paste0(
  
  "Los resultados obtenidos en el proyecto FIGURA muestran ",
  "suelos de reacción alcalina con diferencias entre ",
  "invernaderos en sus propiedades fisicoquímicas. Destaca ",
  "la variabilidad de la conductividad eléctrica, el carbono ",
  "orgánico total, el nitrógeno total, los agregados resistentes ",
  "y determinados aniones. Estas diferencias deben interpretarse ",
  "considerando la heterogeneidad textural y las características ",
  "del manejo agrícola registrado. Las condiciones edáficas ",
  "constituyen un contexto relevante para comprender la ",
  "estructura de las comunidades microbiológicas del suelo ",
  generar_cita_informes("Fierer2017"),
  ". Sin embargo, los resultados disponibles no permiten ",
  "identificar relaciones causales entre prácticas de manejo ",
  "y características microbiológicas.",
  
  "\n\n",
  
  "Los perfiles microbiológicos muestran diferencias entre ",
  "invernaderos tanto en riqueza como en diversidad y ",
  "composición taxonómica. Los valores centrales del índice ",
  "de Shannon se mantienen próximos tras la estandarización ",
  "de la profundidad de secuenciación. La composición procariota ",
  "presenta una representación destacada de Proteobacteria ",
  "y Firmicutes, con una distribución heterogénea de determinados ",
  "grupos taxonómicos, como Bacillaceae. En las comunidades ",
  "fúngicas predomina Ascomycota, con una contribución ",
  "especialmente relevante de Orbiliaceae. Las arqueas ",
  "representan una fracción reducida y variable de las lecturas ",
  "procariotas. Estos patrones describen la estructura ",
  "microbiológica de los suelos, pero no constituyen por ",
  "sí mismos indicadores de su calidad o funcionamiento.",
  
  "\n\n",
  
  "El potencial funcional procariota inferido mediante ",
  "PICRUSt2 presenta una amplia representación de funciones ",
  "asociadas a los principales ciclos biogeoquímicos. ",
  "La presencia predicha de todas las entradas consideradas ",
  "en el panel en al menos un invernadero, junto con la ",
  "representación generalizada de numerosas rutas MetaCyc, ",
  "describe un repertorio funcional potencial amplio. ",
  "No obstante, la cobertura de las predicciones no equivale ",
  "a una validación experimental de las funciones inferidas ",
  generar_cita_informes("Douglas2020"),
  ". Las asignaciones funcionales fúngicas muestran un ",
  "predominio de categorías saprotróficas, acompañado de ",
  "otras categorías con una representación desigual entre ",
  "invernaderos. Estas asignaciones deben interpretarse ",
  "como aproximaciones ecológicas basadas en la identidad ",
  "taxonómica y no como evidencias directas de actividad ",
  "funcional ",
  generar_cita_informes("Nguyen2016"),
  ".",
  
  "\n\n",
  
  "La integración multivariante sintetiza la variabilidad ",
  "conjunta de las propiedades edáficas, taxonómicas y ",
  "funcionales. Los agrupamientos recuperados muestran ",
  "una separación limitada, por lo que su utilidad reside ",
  "principalmente en la identificación descriptiva de ",
  "similitudes y diferencias entre invernaderos, sin ",
  "establecer jerarquías de calidad agronómica.",
  
  "\n\n",
  
  "Las principales limitaciones del estudio están relacionadas ",
  "con el número de invernaderos caracterizados, la naturaleza ",
  "descriptiva del diseño y la distribución desigual del ",
  "esfuerzo de muestreo. En particular, los tres invernaderos ",
  "representados por una única muestra presentan una capacidad ",
  "limitada para caracterizar su variabilidad interna. ",
  "Asimismo, las abundancias relativas no permiten estimar ",
  "directamente la biomasa microbiológica, y las asignaciones ",
  "funcionales no confirman actividad metabólica, patogenicidad ",
  "ni colonización simbiótica. Los resultados proporcionan ",
  "una caracterización de referencia de los suelos estudiados ",
  "que puede servir de base para futuros seguimientos, ",
  "sin constituir por sí sola un diagnóstico agronómico ",
  "ni justificar recomendaciones específicas de manejo."
)


# 12.7.7.3. Recopilación de las discusiones por proyecto

textos_discusion_informes_generales <- list(
  
  PROSUELO = discusion_prosuelo_informes,
  
  FIGURA = discusion_figura_informes
)


# 12.7.7.4. Validación de los textos generados

stopifnot(
  
  identical(
    names(textos_discusion_informes_generales),
    proyectos_informes
  ),
  
  all(
    vapply(
      textos_discusion_informes_generales,
      function(x) {
        is.character(x) &&
          length(x) == 1L &&
          !is.na(x) &&
          nzchar(trimws(x))
      },
      logical(1)
    )
  ),
  
  !identical(
    textos_discusion_informes_generales$PROSUELO,
    textos_discusion_informes_generales$FIGURA
  )
)


# 12.7.7.5. Exportación de las discusiones integradas

rutas_discusion_informes_generales <- setNames(
  
  vapply(
    
    proyectos_informes,
    
    function(proyecto) {
      
      archivo <- file.path(
        carpetas_informes[[proyecto]][["tablas"]],
        "discusion_integrada_limitaciones.txt"
      )
      
      writeLines(
        
        enc2utf8(
          textos_discusion_informes_generales[[proyecto]]
        ),
        
        con = archivo,
        useBytes = TRUE
      )
      
      stopifnot(
        file.exists(archivo),
        file.info(archivo)$size > 0
      )
      
      archivo
    },
    
    character(1)
  ),
  
  proyectos_informes
)


# 12.7.7.6. Control final de la discusión integrada

control_discusion_informes_generales <- do.call(
  
  rbind,
  
  lapply(
    
    proyectos_informes,
    
    function(proyecto) {
      
      texto <- textos_discusion_informes_generales[[proyecto]]
      
      parrafos <- strsplit(
        texto,
        "\n\n",
        fixed = TRUE
      )[[1]]
      
      palabras <- strsplit(
        trimws(texto),
        "\\s+"
      )[[1]]
      
      otro_proyecto <- setdiff(
        proyectos_informes,
        proyecto
      )
      
      data.frame(
        
        Proyecto = proyecto,
        
        Parrafos = length(parrafos),
        
        Palabras = length(palabras),
        
        Texto_completo = nzchar(trimws(texto)),
        
        Limitaciones_integradas = grepl(
          "limitaciones",
          texto,
          ignore.case = TRUE
        ),
        
        Informe_independiente = !any(
          vapply(
            otro_proyecto,
            function(x) grepl(x, texto, fixed = TRUE),
            logical(1)
          )
        ),
        
        Archivo_exportado = file.exists(
          rutas_discusion_informes_generales[[proyecto]]
        ),
        
        stringsAsFactors = FALSE
      )
    }
  )
)


rownames(control_discusion_informes_generales) <- NULL

print(
  control_discusion_informes_generales,
  row.names = FALSE
)


stopifnot(
  
  nrow(control_discusion_informes_generales) == 2L,
  
  all(control_discusion_informes_generales$Parrafos == 5L),
  
  all(control_discusion_informes_generales$Texto_completo),
  
  all(control_discusion_informes_generales$Limitaciones_integradas),
  
  all(control_discusion_informes_generales$Informe_independiente),
  
  all(control_discusion_informes_generales$Archivo_exportado)
)


cat(
  
  "\n============================================\n",
  
  " DISCUSIÓN INTEGRADA COMPLETADA\n",
  
  "============================================\n",
  
  "Proyectos: ",
  nrow(control_discusion_informes_generales), "\n",
  
  "Discusión y limitaciones integradas.\n",
  
  "Textos específicos e independientes.\n",
  
  "Referencias bibliográficas reutilizadas.\n",
  
  "Sin nuevos análisis estadísticos.\n",
  
  "Textos exportados correctamente.\n",
  
  "============================================\n",
  
  sep = ""
)

# ============================================================
# 12.7.8. CONCLUSIONES DE LOS INFORMES GENERALES
# ============================================================

# 12.7.8.1. Conclusiones del proyecto PROSUELO

conclusiones_prosuelo_informes <- c(
  
  paste0(
    "La caracterización de los diez invernaderos del proyecto ",
    "PROSUELO muestra suelos de reacción alcalina, con una ",
    "conductividad eléctrica relativamente homogénea y ",
    "diferencias en el contenido de carbono orgánico, ",
    "la estabilidad de los agregados y las concentraciones ",
    "de determinados elementos."
  ),
  
  paste0(
    "Las comunidades procariotas y fúngicas presentan ",
    "diferencias de riqueza, diversidad y composición ",
    "taxonómica entre invernaderos. La composición procariota ",
    "se distribuye entre numerosos grupos taxonómicos, ",
    "mientras que en los perfiles fúngicos destacan ",
    "Ascomycota y la familia Orbiliaceae."
  ),
  
  paste0(
    "Las arqueas se encuentran representadas en todos ",
    "los invernaderos, con una abundancia relativa media ",
    "del 5,55 % respecto al conjunto de lecturas procariotas ",
    "y una representación variable entre invernaderos."
  ),
  
  paste0(
    "Las predicciones de PICRUSt2 muestran un amplio ",
    "repertorio funcional potencial, con 133 de las 152 ",
    "entradas del panel biogeoquímico representadas en ",
    "todos los invernaderos y 459 rutas MetaCyc ubicuas. ",
    "Estos resultados describen potencial funcional ",
    "inferido y no actividad metabólica medida."
  ),
  
  paste0(
    "Las asignaciones funcionales de FUNGuild muestran ",
    "un predominio de categorías saprotróficas, ",
    "especialmente Wood Saprotroph, dentro del conjunto ",
    "de lecturas con asignación funcional principal."
  ),
  
  paste0(
    "La integración multivariante permite identificar ",
    "patrones descriptivos de similitud y diferenciación ",
    "entre invernaderos. En conjunto, los resultados ",
    "proporcionan una caracterización edáfica y ",
    "microbiológica de referencia para futuras evaluaciones, ",
    "sin establecer categorías de calidad del suelo ",
    "ni relaciones causales con el manejo agrícola."
  )
)


# 12.7.8.2. Conclusiones del proyecto FIGURA

conclusiones_figura_informes <- c(
  
  paste0(
    "La caracterización de los trece invernaderos del ",
    "proyecto FIGURA muestra suelos de reacción alcalina ",
    "con una notable heterogeneidad en determinadas ",
    "propiedades fisicoquímicas, especialmente la ",
    "conductividad eléctrica, el contenido de carbono ",
    "orgánico, el nitrógeno total y la estabilidad ",
    "de los agregados."
  ),
  
  paste0(
    "Las comunidades microbiológicas presentan diferencias ",
    "de riqueza, diversidad y composición taxonómica ",
    "entre invernaderos. En los perfiles procariotas ",
    "destacan Proteobacteria y Firmicutes, mientras ",
    "que en los perfiles fúngicos predominan Ascomycota ",
    "y la familia Orbiliaceae."
  ),
  
  paste0(
    "Las arqueas se encuentran representadas en todos ",
    "los invernaderos, aunque constituyen una fracción ",
    "reducida y variable de los perfiles procariotas, ",
    "con una abundancia relativa media del 0,93 %."
  ),
  
  paste0(
    "Las predicciones de PICRUSt2 muestran un amplio ",
    "repertorio funcional potencial. Las 152 entradas ",
    "del panel biogeoquímico presentan abundancia predicha ",
    "positiva en al menos un invernadero, siendo 132 ",
    "ubicuas. Asimismo, 477 rutas MetaCyc se encuentran ",
    "representadas en todos los invernaderos. Estos ",
    "resultados no constituyen mediciones directas ",
    "de actividad metabólica."
  ),
  
  paste0(
    "Las asignaciones funcionales de FUNGuild muestran ",
    "un predominio de categorías saprotróficas, ",
    "especialmente Wood Saprotroph, acompañado de ",
    "otras categorías funcionales con una representación ",
    "desigual entre invernaderos."
  ),
  
  paste0(
    "La integración multivariante permite sintetizar ",
    "las diferencias conjuntas en las características ",
    "edáficas, taxonómicas y funcionales. Los resultados ",
    "constituyen una caracterización de referencia ",
    "para futuras evaluaciones, cuya interpretación ",
    "debe considerar la distribución desigual del ",
    "muestreo y la representación mediante una única ",
    "muestra de tres invernaderos. Los agrupamientos ",
    "obtenidos no constituyen categorías de calidad ",
    "o aptitud agronómica."
  )
)


# 12.7.8.3. Recopilación de las conclusiones

textos_conclusiones_informes_generales <- list(
  
  PROSUELO = conclusiones_prosuelo_informes,
  
  FIGURA = conclusiones_figura_informes
)


# 12.7.8.4. Validación de las conclusiones

stopifnot(
  
  identical(
    names(textos_conclusiones_informes_generales),
    proyectos_informes
  ),
  
  all(
    vapply(
      textos_conclusiones_informes_generales,
      length,
      integer(1)
    ) == 6L
  ),
  
  all(
    vapply(
      textos_conclusiones_informes_generales,
      function(x) {
        is.character(x) &&
          !anyNA(x) &&
          all(nzchar(trimws(x))) &&
          !anyDuplicated(x)
      },
      logical(1)
    )
  ),
  
  !identical(
    textos_conclusiones_informes_generales$PROSUELO,
    textos_conclusiones_informes_generales$FIGURA
  )
)


# 12.7.8.5. Exportación de las conclusiones

rutas_conclusiones_informes_generales <- setNames(
  
  vapply(
    
    proyectos_informes,
    
    function(proyecto) {
      
      conclusiones <-
        textos_conclusiones_informes_generales[[proyecto]]
      
      archivo <- file.path(
        carpetas_informes[[proyecto]][["tablas"]],
        "conclusiones_generales.txt"
      )
      
      texto_exportacion <- paste0(
        seq_along(conclusiones),
        ". ",
        conclusiones,
        "\n"
      )
      
      writeLines(
        enc2utf8(texto_exportacion),
        con = archivo,
        useBytes = TRUE
      )
      
      stopifnot(
        file.exists(archivo),
        file.info(archivo)$size > 0
      )
      
      archivo
    },
    
    character(1)
  ),
  
  proyectos_informes
)


# 12.7.8.6. Control final de las conclusiones

control_conclusiones_informes_generales <- do.call(
  
  rbind,
  
  lapply(
    
    proyectos_informes,
    
    function(proyecto) {
      
      conclusiones <-
        textos_conclusiones_informes_generales[[proyecto]]
      
      texto <- paste(conclusiones, collapse = " ")
      
      otro_proyecto <- setdiff(
        proyectos_informes,
        proyecto
      )
      
      data.frame(
        
        Proyecto = proyecto,
        
        Conclusiones = length(conclusiones),
        
        Palabras = length(
          strsplit(trimws(texto), "\\s+")[[1]]
        ),
        
        Textos_completos = all(
          nzchar(trimws(conclusiones))
        ),
        
        Informe_independiente = !any(
          vapply(
            otro_proyecto,
            function(x) grepl(x, texto, fixed = TRUE),
            logical(1)
          )
        ),
        
        Archivo_exportado = file.exists(
          rutas_conclusiones_informes_generales[[proyecto]]
        ),
        
        stringsAsFactors = FALSE
      )
    }
  )
)


rownames(control_conclusiones_informes_generales) <- NULL

print(
  control_conclusiones_informes_generales,
  row.names = FALSE
)


stopifnot(
  
  nrow(control_conclusiones_informes_generales) == 2L,
  
  all(
    control_conclusiones_informes_generales$Conclusiones == 6L
  ),
  
  all(
    control_conclusiones_informes_generales$Textos_completos
  ),
  
  all(
    control_conclusiones_informes_generales$Informe_independiente
  ),
  
  all(
    control_conclusiones_informes_generales$Archivo_exportado
  )
)


cat(
  
  "\n============================================\n",
  
  " CONCLUSIONES GENERALES COMPLETADAS\n",
  
  "============================================\n",
  
  "Proyectos: ",
  nrow(control_conclusiones_informes_generales), "\n",
  
  "Conclusiones por proyecto: 6\n",
  
  "Conclusiones totales: ",
  sum(control_conclusiones_informes_generales$Conclusiones),
  "\n",
  
  "Textos específicos e independientes.\n",
  
  "Sin incorporación de nuevos resultados.\n",
  
  "Textos exportados correctamente.\n",
  
  "============================================\n",
  
  sep = ""
)

# ============================================================
# 12.7.9. RESÚMENES EJECUTIVOS DE LOS INFORMES GENERALES
# ============================================================

# 12.7.9.1. Resumen ejecutivo del proyecto PROSUELO

resumen_ejecutivo_prosuelo_informes <- paste0(
  
  "El presente informe recoge los resultados de la ",
  "caracterización edáfica y microbiológica de los suelos ",
  "agrícolas incluidos en el proyecto PROSUELO. El estudio ",
  "comprende 36 muestras de suelo procedentes de diez ",
  "invernaderos pertenecientes a siete propietarios. ",
  "La caracterización integra información sobre el manejo ",
  "agrícola, las propiedades fisicoquímicas del suelo, ",
  "la diversidad y composición de las comunidades ",
  "microbiológicas y su potencial funcional.",
  
  "\n\n",
  
  "Los suelos caracterizados presentan una reacción alcalina, ",
  "con un pH medio de 8,95 y una conductividad eléctrica ",
  "media de 0,54 dS/m. Se observan diferencias entre ",
  "invernaderos en el contenido de carbono orgánico, ",
  "la estabilidad de los agregados, la textura y las ",
  "concentraciones de determinados elementos.",
  
  "\n\n",
  
  "La caracterización microbiológica mediante los marcadores ",
  "16S e ITS muestra comunidades procariotas y fúngicas ",
  "con una composición y diversidad variables entre ",
  "invernaderos. En los perfiles procariotas destacan ",
  "Proteobacteria, Patescibacteria y Chloroflexi, mientras ",
  "que en los perfiles fúngicos predominan Ascomycota ",
  "y la familia Orbiliaceae. Las arqueas representan, ",
  "en promedio, el 5,55 % de las lecturas procariotas.",
  
  "\n\n",
  
  "Las predicciones funcionales obtenidas mediante PICRUSt2 ",
  "muestran una amplia representación de funciones ",
  "relacionadas con los ciclos del carbono, nitrógeno, ",
  "fósforo y azufre. Las asignaciones de FUNGuild muestran ",
  "un predominio de categorías saprotróficas entre las ",
  "lecturas con asignación funcional. La integración ",
  "multivariante permite identificar patrones conjuntos ",
  "de similitud y diferenciación entre invernaderos.",
  
  "\n\n",
  
  "En conjunto, el estudio proporciona una caracterización ",
  "de referencia de los suelos agrícolas del proyecto, ",
  "complementada mediante fichas individualizadas para ",
  "cada invernadero. Los resultados permiten documentar ",
  "su heterogeneidad edáfica y microbiológica y constituyen ",
  "una base para futuras evaluaciones y seguimientos. ",
  "Su interpretación debe considerar el carácter descriptivo ",
  "del estudio y la naturaleza inferida de las asignaciones ",
  "funcionales, sin establecer diagnósticos directos de ",
  "calidad del suelo ni relaciones causales con el manejo."
)


# 12.7.9.2. Resumen ejecutivo del proyecto FIGURA

resumen_ejecutivo_figura_informes <- paste0(
  
  "El presente informe recoge los resultados de la ",
  "caracterización edáfica y microbiológica de los suelos ",
  "agrícolas incluidos en el proyecto FIGURA. El estudio ",
  "comprende 33 muestras de suelo procedentes de trece ",
  "invernaderos pertenecientes a nueve propietarios. ",
  "La caracterización integra información sobre el manejo ",
  "agrícola, las propiedades fisicoquímicas del suelo, ",
  "la diversidad y composición de las comunidades ",
  "microbiológicas y su potencial funcional.",
  
  "\n\n",
  
  "Los suelos caracterizados presentan una reacción alcalina, ",
  "con un pH medio de 8,21 y una conductividad eléctrica ",
  "media de 0,92 dS/m. Se observa heterogeneidad entre ",
  "invernaderos en determinadas propiedades edáficas, ",
  "especialmente la conductividad eléctrica, el carbono ",
  "orgánico total, el nitrógeno total y la estabilidad ",
  "de los agregados.",
  
  "\n\n",
  
  "La caracterización microbiológica mediante los marcadores ",
  "16S e ITS muestra diferencias entre invernaderos en ",
  "la diversidad y composición de las comunidades. ",
  "En los perfiles procariotas destacan Proteobacteria ",
  "y Firmicutes, mientras que en los perfiles fúngicos ",
  "predominan Ascomycota y la familia Orbiliaceae. ",
  "Las arqueas representan, en promedio, el 0,93 % ",
  "de las lecturas procariotas.",
  
  "\n\n",
  
  "Las predicciones de PICRUSt2 muestran una amplia ",
  "representación del potencial funcional asociado a los ",
  "ciclos del carbono, nitrógeno, fósforo y azufre. ",
  "Las asignaciones de FUNGuild muestran un predominio ",
  "de categorías saprotróficas entre las lecturas con ",
  "asignación funcional. La integración multivariante ",
  "permite sintetizar las diferencias conjuntas en las ",
  "características edáficas, taxonómicas y funcionales.",
  
  "\n\n",
  
  "En conjunto, el estudio proporciona una caracterización ",
  "de referencia de los suelos agrícolas del proyecto, ",
  "complementada mediante fichas individualizadas para ",
  "cada invernadero. Los resultados constituyen una base ",
  "para futuras evaluaciones y seguimientos. Su interpretación ",
  "debe considerar el carácter descriptivo del estudio, ",
  "la representación mediante una única muestra de tres ",
  "invernaderos y la naturaleza inferida de las asignaciones ",
  "funcionales. Los resultados no constituyen por sí solos ",
  "un diagnóstico de calidad del suelo ni permiten establecer ",
  "relaciones causales con el manejo agrícola."
)


# 12.7.9.3. Recopilación de los resúmenes ejecutivos

textos_resumen_ejecutivo_informes_generales <- list(
  
  PROSUELO = resumen_ejecutivo_prosuelo_informes,
  
  FIGURA = resumen_ejecutivo_figura_informes
)


# 12.7.9.4. Validación de los resúmenes ejecutivos

stopifnot(
  
  identical(
    names(textos_resumen_ejecutivo_informes_generales),
    proyectos_informes
  ),
  
  all(
    vapply(
      textos_resumen_ejecutivo_informes_generales,
      function(x) {
        is.character(x) &&
          length(x) == 1L &&
          !is.na(x) &&
          nzchar(trimws(x))
      },
      logical(1)
    )
  ),
  
  !identical(
    textos_resumen_ejecutivo_informes_generales$PROSUELO,
    textos_resumen_ejecutivo_informes_generales$FIGURA
  )
)


# 12.7.9.5. Exportación de los resúmenes ejecutivos

rutas_resumen_ejecutivo_informes_generales <- setNames(
  
  vapply(
    
    proyectos_informes,
    
    function(proyecto) {
      
      archivo <- file.path(
        carpetas_informes[[proyecto]][["tablas"]],
        "resumen_ejecutivo.txt"
      )
      
      writeLines(
        
        enc2utf8(
          textos_resumen_ejecutivo_informes_generales[[proyecto]]
        ),
        
        con = archivo,
        useBytes = TRUE
      )
      
      stopifnot(
        file.exists(archivo),
        file.info(archivo)$size > 0
      )
      
      archivo
    },
    
    character(1)
  ),
  
  proyectos_informes
)


# 12.7.9.6. Control final de los resúmenes ejecutivos

control_resumen_ejecutivo_informes_generales <- do.call(
  
  rbind,
  
  lapply(
    
    proyectos_informes,
    
    function(proyecto) {
      
      texto <-
        textos_resumen_ejecutivo_informes_generales[[proyecto]]
      
      otro_proyecto <- setdiff(
        proyectos_informes,
        proyecto
      )
      
      data.frame(
        
        Proyecto = proyecto,
        
        Parrafos = length(
          strsplit(texto, "\n\n", fixed = TRUE)[[1]]
        ),
        
        Palabras = length(
          strsplit(trimws(texto), "\\s+")[[1]]
        ),
        
        Texto_completo = nzchar(trimws(texto)),
        
        Informe_independiente = !any(
          vapply(
            otro_proyecto,
            function(x) grepl(x, texto, fixed = TRUE),
            logical(1)
          )
        ),
        
        Archivo_exportado = file.exists(
          rutas_resumen_ejecutivo_informes_generales[[proyecto]]
        ),
        
        stringsAsFactors = FALSE
      )
    }
  )
)


rownames(control_resumen_ejecutivo_informes_generales) <- NULL

print(
  control_resumen_ejecutivo_informes_generales,
  row.names = FALSE
)


stopifnot(
  
  nrow(control_resumen_ejecutivo_informes_generales) == 2L,
  
  all(
    control_resumen_ejecutivo_informes_generales$Parrafos == 5L
  ),
  
  all(
    control_resumen_ejecutivo_informes_generales$Texto_completo
  ),
  
  all(
    control_resumen_ejecutivo_informes_generales$Informe_independiente
  ),
  
  all(
    control_resumen_ejecutivo_informes_generales$Archivo_exportado
  )
)


cat(
  
  "\n============================================\n",
  
  " RESÚMENES EJECUTIVOS COMPLETADOS\n",
  
  "============================================\n",
  
  "Proyectos: ",
  nrow(control_resumen_ejecutivo_informes_generales), "\n",
  
  "Resúmenes ejecutivos: 2\n",
  
  "Textos específicos e independientes.\n",
  
  "Principales resultados sintetizados.\n",
  
  "Sin incorporación de nuevos análisis.\n",
  
  "Textos exportados correctamente.\n",
  
  "============================================\n",
  
  sep = ""
)

# ============================================================
# 12.7.10. CONSTRUCCIÓN DE LA PLANTILLA GENERAL DE INFORMES
# ============================================================

# 12.7.10.1. Organización definitiva del documento
# 12.7.10.2. Criterios de presentación documental
# 12.7.10.3. Comprobación de recursos disponibles

objetos_plantilla_general_informes <- c(
  
  "proyectos_informes",
  "carpetas_informes",
  
  "resultados_informes_generales",
  "tablas_presentacion_informes_generales",
  "rutas_figuras_informes_generales",
  
  "metodologia_citada_informes_generales",
  "textos_resultados_informes_generales",
  "textos_discusion_informes_generales",
  "textos_conclusiones_informes_generales",
  "textos_resumen_ejecutivo_informes_generales",
  
  "referencias_cientificas_informes",
  "bibliografia_inicial_informes_generales",
  
  "crear_tabla_word_informes",
  "formatear_numero_informes",
  
  "directorio_plantillas_informes",
  "bloque_rmd_informes",
  "bloque_texto_rmd_informes",
  "bloque_tabla_rmd_informes",
  "bloque_figura_rmd_informes",
  
  "convertir_word_pdf_informes"
)


# Comprobar disponibilidad de objetos y funciones

control_recursos_plantilla_general <- data.frame(
  
  Recurso = objetos_plantilla_general_informes,
  
  Disponible = vapply(
    
    objetos_plantilla_general_informes,
    
    exists,
    
    logical(1),
    
    envir = .GlobalEnv,
    
    inherits = FALSE
  ),
  
  stringsAsFactors = FALSE
)


print(
  control_recursos_plantilla_general,
  row.names = FALSE
)


# Comprobar paquetes necesarios

paquetes_plantilla_general_informes <- c(
  
  "rmarkdown",
  "knitr",
  "flextable",
  "officer"
)


control_paquetes_plantilla_general <- data.frame(
  
  Paquete = paquetes_plantilla_general_informes,
  
  Disponible = vapply(
    
    paquetes_plantilla_general_informes,
    
    requireNamespace,
    
    logical(1),
    
    quietly = TRUE
  ),
  
  stringsAsFactors = FALSE
)


print(
  control_paquetes_plantilla_general,
  row.names = FALSE
)


# Comprobar disponibilidad de tablas y figuras

control_contenidos_plantilla_general <- do.call(
  
  rbind,
  
  lapply(
    
    proyectos_informes,
    
    function(proyecto) {
      
      tablas <-
        tablas_presentacion_informes_generales[[proyecto]]
      
      figuras <-
        rutas_figuras_informes_generales[[proyecto]]
      
      data.frame(
        
        Proyecto = proyecto,
        
        Tablas = length(tablas),
        
        Tablas_validas = sum(
          vapply(tablas, is.data.frame, logical(1))
        ),
        
        Figuras = length(figuras),
        
        Figuras_disponibles = sum(
          file.exists(figuras)
        ),
        
        Figuras_no_vacias = sum(
          file.exists(figuras) &
            !is.na(file.info(figuras)$size) &
            file.info(figuras)$size > 0
        ),
        
        stringsAsFactors = FALSE
      )
    }
  )
)


rownames(control_contenidos_plantilla_general) <- NULL

print(
  control_contenidos_plantilla_general,
  row.names = FALSE
)


# Identificar recursos pendientes de recuperación

recursos_pendientes_plantilla_general <-
  control_recursos_plantilla_general$Recurso[
    !control_recursos_plantilla_general$Disponible
  ]


# Validar los contenidos imprescindibles

stopifnot(
  
  all(control_paquetes_plantilla_general$Disponible),
  
  rmarkdown::pandoc_available(),
  
  all(
    control_contenidos_plantilla_general$Tablas == 29L
  ),
  
  all(
    control_contenidos_plantilla_general$Tablas_validas == 29L
  ),
  
  all(
    control_contenidos_plantilla_general$Figuras == 18L
  ),
  
  all(
    control_contenidos_plantilla_general$Figuras_disponibles == 18L
  ),
  
  all(
    control_contenidos_plantilla_general$Figuras_no_vacias == 18L
  )
)


# Control final

cat(
  
  "\n============================================\n",
  
  " COMPROBACIÓN DE RECURSOS DOCUMENTALES\n",
  
  "============================================\n",
  
  "Proyectos: ",
  length(proyectos_informes), "\n",
  
  "Recursos comprobados: ",
  nrow(control_recursos_plantilla_general), "\n",
  
  "Recursos disponibles: ",
  sum(control_recursos_plantilla_general$Disponible), "\n",
  
  "Recursos pendientes: ",
  length(recursos_pendientes_plantilla_general), "\n",
  
  "Paquetes disponibles: ",
  sum(control_paquetes_plantilla_general$Disponible), "\n",
  
  "Pandoc disponible: ",
  rmarkdown::pandoc_available(), "\n",
  
  "Tablas disponibles: ",
  sum(control_contenidos_plantilla_general$Tablas_validas),
  "\n",
  
  "Figuras disponibles: ",
  sum(control_contenidos_plantilla_general$Figuras_disponibles),
  "\n",
  
  "============================================\n",
  
  sep = ""
)


if (length(recursos_pendientes_plantilla_general) > 0L) {
  
  cat("\nRecursos pendientes de recuperación:\n")
  
  print(recursos_pendientes_plantilla_general)
  
} else {
  
  cat("\nTodos los recursos comprobados están disponibles.\n")
}

# ============================================================
# 12.7.10.4. RECUPERACIÓN DE FUNCIONES AUXILIARES
# ============================================================

# Localizar el script 12

archivos_script12 <- list.files(
  
  "scripts",
  
  pattern = "^12.*\\.R$",
  
  full.names = TRUE,
  
  recursive = TRUE,
  
  ignore.case = TRUE
)

stopifnot(length(archivos_script12) == 1L)


# Analizar el script sin ejecutarlo

expresiones_script12 <- parse(
  
  file = archivos_script12[1],
  
  encoding = "UTF-8",
  
  keep.source = FALSE
)


# Identificar asignaciones directas de objetos

identificar_asignacion_informes <- function(expresion) {
  
  if (
    
    is.call(expresion) &&
    
    length(expresion) == 3L &&
    
    as.character(expresion[[1]])[1] %in% c("<-", "=") &&
    
    is.symbol(expresion[[2]])
    
  ) {
    
    return(as.character(expresion[[2]]))
  }
  
  NA_character_
}


nombres_asignaciones_script12 <- vapply(
  
  expresiones_script12,
  
  identificar_asignacion_informes,
  
  character(1)
)


# Localizar las definiciones originales pendientes

indices_recuperacion_documental <- setNames(
  
  lapply(
    
    recursos_pendientes_plantilla_general,
    
    function(recurso) {
      
      which(
        nombres_asignaciones_script12 == recurso
      )
    }
  ),
  
  recursos_pendientes_plantilla_general
)


# Comprobar que existe una definición inequívoca

control_definiciones_documentales <- data.frame(
  
  Recurso = names(indices_recuperacion_documental),
  
  Definiciones = lengths(
    indices_recuperacion_documental
  ),
  
  stringsAsFactors = FALSE
)


print(
  control_definiciones_documentales,
  row.names = FALSE
)


stopifnot(
  
  all(
    control_definiciones_documentales$Definiciones == 1L
  )
)


# Recuperar únicamente las asignaciones seleccionadas

indices_ordenados_recuperacion <- sort(
  
  unique(
    unlist(
      indices_recuperacion_documental,
      use.names = FALSE
    )
  )
)


for (indice in indices_ordenados_recuperacion) {
  
  eval(
    
    expresiones_script12[[indice]],
    
    envir = .GlobalEnv
  )
}


# Comprobar el directorio de plantillas

dir.create(
  
  directorio_plantillas_informes,
  
  recursive = TRUE,
  
  showWarnings = FALSE
)


stopifnot(
  
  dir.exists(directorio_plantillas_informes)
)


# Actualizar el control de recursos documentales

control_recursos_plantilla_general$Disponible <- vapply(
  
  control_recursos_plantilla_general$Recurso,
  
  exists,
  
  logical(1),
  
  envir = .GlobalEnv,
  
  inherits = FALSE
)


# Comprobar que los recursos recuperados son funciones

funciones_documentales_recuperadas <- c(
  
  "bloque_rmd_informes",
  
  "bloque_texto_rmd_informes",
  
  "bloque_tabla_rmd_informes",
  
  "bloque_figura_rmd_informes",
  
  "convertir_word_pdf_informes"
)


control_funciones_documentales <- data.frame(
  
  Funcion = funciones_documentales_recuperadas,
  
  Disponible = vapply(
    
    funciones_documentales_recuperadas,
    
    function(nombre) {
      
      exists(
        nombre,
        envir = .GlobalEnv,
        inherits = FALSE
      ) &&
        
        is.function(
    get(nombre, envir = .GlobalEnv)
        )
    },
    
    logical(1)
  ),
  
  stringsAsFactors = FALSE
)


print(
  control_funciones_documentales,
  row.names = FALSE
)


# Comprobar las dependencias de las funciones recuperadas

dependencias_documentales <- unique(
  
  unlist(
    
    lapply(
      
      funciones_documentales_recuperadas,
      
      function(nombre) {
        
        codetools::findGlobals(
          
          get(nombre, envir = .GlobalEnv),
          
          merge = TRUE
        )
      }
    ),
    
    use.names = FALSE
  )
)


dependencias_documentales_pendientes <-
  dependencias_documentales[
    
    !vapply(
      
      dependencias_documentales,
      
      exists,
      
      logical(1),
      
      envir = .GlobalEnv,
      
      inherits = TRUE
    )
  ]


# Actualizar los recursos pendientes

recursos_pendientes_plantilla_general <-
  control_recursos_plantilla_general$Recurso[
    !control_recursos_plantilla_general$Disponible
  ]


# Validación final de los recursos recuperados

stopifnot(
  
  all(control_recursos_plantilla_general$Disponible),
  
  all(control_funciones_documentales$Disponible),
  
  length(recursos_pendientes_plantilla_general) == 0L
)


# Control final

cat(
  
  "\n============================================\n",
  
  " RECUPERACIÓN DE RECURSOS DOCUMENTALES\n",
  
  "============================================\n",
  
  "Recursos comprobados: ",
  nrow(control_recursos_plantilla_general), "\n",
  
  "Recursos disponibles: ",
  sum(control_recursos_plantilla_general$Disponible), "\n",
  
  "Recursos pendientes: ",
  length(recursos_pendientes_plantilla_general), "\n",
  
  "Funciones recuperadas: ",
  sum(control_funciones_documentales$Disponible), "\n",
  
  "Dependencias pendientes: ",
  length(dependencias_documentales_pendientes), "\n",
  
  "Directorio de plantillas: ",
  directorio_plantillas_informes, "\n",
  
  "Definiciones originales conservadas.\n",
  
  "Fichas individuales no regeneradas.\n",
  
  "============================================\n",
  
  sep = ""
)


if (length(dependencias_documentales_pendientes) > 0L) {
  
  cat("\nDependencias pendientes de comprobación:\n")
  
  print(dependencias_documentales_pendientes)
}

# ============================================================
# 12.7.10.5. CONSTRUCCIÓN DE LA PLANTILLA R MARKDOWN
# ============================================================

# 12.7.10.5.1. Configuración y funciones auxiliares


# Ruta de la plantilla general

ruta_plantilla_general_informes <- file.path(
  directorio_plantillas_informes,
  "plantilla_informe_general.Rmd"
)


# Configuración documental

configuracion_documental_general_informes <- list(
  
  titulo = paste(
    "Caracterización edáfica y microbiológica",
    "de suelos agrícolas de invernadero"
  ),
  
  subtitulo = "Informe técnico de resultados",
  
  formato = "word_document",
  
  idioma = "es-ES",
  
  ancho_tablas = 6.3,
  
  tamano_tablas = 9,
  
  ancho_figuras = 6.3,
  
  resolucion_figuras = 300L
)


# Incorporación de textos al documento

incluir_texto_general_informes <- function(texto) {
  
  stopifnot(
    is.character(texto),
    length(texto) > 0L,
    !anyNA(texto),
    all(nzchar(trimws(texto)))
  )
  
  cat(
    paste(texto, collapse = "\n\n"),
    "\n\n",
    sep = ""
  )
  
  invisible(NULL)
}


# Incorporación de listas numeradas

incluir_lista_general_informes <- function(textos) {
  
  stopifnot(
    is.character(textos),
    length(textos) > 0L,
    !anyNA(textos),
    all(nzchar(trimws(textos)))
  )
  
  cat(
    paste0(
      seq_along(textos),
      ". ",
      textos,
      collapse = "\n"
    ),
    "\n\n",
    sep = ""
  )
  
  invisible(NULL)
}


# Recuperación de tablas generales de presentación

obtener_tabla_general_informes <- function(
    proyecto,
    nombre
) {
  
  stopifnot(
    proyecto %in% proyectos_informes,
    nombre %in%
      names(tablas_presentacion_informes_generales[[proyecto]])
  )
  
  tabla <-
    tablas_presentacion_informes_generales[[proyecto]][[nombre]]
  
  stopifnot(
    is.data.frame(tabla),
    nrow(tabla) > 0L,
    ncol(tabla) > 0L
  )
  
  tabla
}


# Incorporación de tablas editables a Word

incluir_tabla_general_informes <- function(
    proyecto,
    nombre,
    titulo = NULL,
    tamano = configuracion_documental_general_informes$tamano_tablas,
    ancho = configuracion_documental_general_informes$ancho_tablas
) {
  
  tabla <- obtener_tabla_general_informes(
    proyecto = proyecto,
    nombre = nombre
  )
  
  crear_tabla_word_informes(
    tabla = tabla,
    titulo = titulo,
    tamano = tamano,
    ancho = ancho
  )
}


# Recuperación de rutas de figuras generales

obtener_ruta_figura_general_informes <- function(
    proyecto,
    nombre
) {
  
  stopifnot(
    proyecto %in% proyectos_informes,
    nombre %in%
      names(rutas_figuras_informes_generales[[proyecto]])
  )
  
  ruta <- unname(
    rutas_figuras_informes_generales[[proyecto]][[nombre]]
  )
  
  stopifnot(
    length(ruta) == 1L,
    file.exists(ruta),
    file.info(ruta)$size > 0
  )
  
  normalizePath(
    ruta,
    winslash = "/",
    mustWork = TRUE
  )
}


# Incorporación de figuras generales

incluir_figura_general_informes <- function(
    proyecto,
    nombre
) {
  
  ruta <- obtener_ruta_figura_general_informes(
    proyecto = proyecto,
    nombre = nombre
  )
  
  knitr::include_graphics(
    path = ruta,
    auto_pdf = FALSE,
    rel_path = FALSE
  )
}


# Recopilación de los contenidos de cada informe

recopilar_contenidos_documentales_generales <- function(
    proyecto
) {
  
  stopifnot(
    proyecto %in% proyectos_informes
  )
  
  list(
    
    proyecto = proyecto,
    
    identificacion =
      resultados_informes_generales[[proyecto]]$identificacion,
    
    resumen_ejecutivo =
      textos_resumen_ejecutivo_informes_generales[[proyecto]],
    
    metodologia =
      metodologia_citada_informes_generales[[proyecto]],
    
    resultados =
      textos_resultados_informes_generales[[proyecto]],
    
    discusion =
      textos_discusion_informes_generales[[proyecto]],
    
    conclusiones =
      textos_conclusiones_informes_generales[[proyecto]],
    
    tablas =
      tablas_presentacion_informes_generales[[proyecto]],
    
    figuras =
      rutas_figuras_informes_generales[[proyecto]],
    
    bibliografia =
      bibliografia_inicial_informes_generales
  )
}


contenidos_documentales_generales <- setNames(
  
  lapply(
    proyectos_informes,
    recopilar_contenidos_documentales_generales
  ),
  
  proyectos_informes
)


# Validación de los contenidos documentales

control_contenidos_documentales_generales <- do.call(
  
  rbind,
  
  lapply(
    
    proyectos_informes,
    
    function(proyecto) {
      
      contenido <-
        contenidos_documentales_generales[[proyecto]]
      
      tablas_validas <- vapply(
        
        names(contenido$tablas),
        
        function(nombre) {
          
          tabla <- obtener_tabla_general_informes(
            proyecto,
            nombre
          )
          
          is.data.frame(tabla) &&
            nrow(tabla) > 0L &&
            ncol(tabla) > 0L
        },
        
        logical(1)
      )
      
      figuras_validas <- vapply(
        
        names(contenido$figuras),
        
        function(nombre) {
          
          ruta <- obtener_ruta_figura_general_informes(
            proyecto,
            nombre
          )
          
          file.exists(ruta) &&
            file.info(ruta)$size > 0
        },
        
        logical(1)
      )
      
      # Prueba de reutilización de flextable
      
      tabla_prueba <- incluir_tabla_general_informes(
        proyecto = proyecto,
        nombre = "identificacion"
      )
      
      # Prueba de incorporación de figuras
      
      figura_prueba <- incluir_figura_general_informes(
        proyecto = proyecto,
        nombre = "muestreo"
      )
      
      data.frame(
        
        Proyecto = proyecto,
        
        Componentes = length(contenido),
        
        Tablas = sum(tablas_validas),
        
        Figuras = sum(figuras_validas),
        
        Metodologia = length(contenido$metodologia),
        
        Resultados = length(contenido$resultados),
        
        Conclusiones = length(contenido$conclusiones),
        
        Resumen_disponible =
          nzchar(contenido$resumen_ejecutivo),
        
        Discusion_disponible =
          nzchar(contenido$discusion),
        
        Flextable_correcta =
          inherits(tabla_prueba, "flextable"),
        
        Figura_correcta =
          inherits(figura_prueba, "knit_image_paths"),
        
        stringsAsFactors = FALSE
      )
    }
  )
)


rownames(control_contenidos_documentales_generales) <- NULL

print(
  control_contenidos_documentales_generales,
  row.names = FALSE
)


# Validación final

stopifnot(
  
  nrow(control_contenidos_documentales_generales) == 2L,
  
  all(control_contenidos_documentales_generales$Componentes == 10L),
  
  all(control_contenidos_documentales_generales$Tablas == 29L),
  
  all(control_contenidos_documentales_generales$Figuras == 18L),
  
  all(control_contenidos_documentales_generales$Metodologia == 16L),
  
  all(control_contenidos_documentales_generales$Resultados == 11L),
  
  all(control_contenidos_documentales_generales$Conclusiones == 6L),
  
  all(control_contenidos_documentales_generales$Resumen_disponible),
  
  all(control_contenidos_documentales_generales$Discusion_disponible),
  
  all(control_contenidos_documentales_generales$Flextable_correcta),
  
  all(control_contenidos_documentales_generales$Figura_correcta)
)


# Control final

cat(
  
  "\n============================================\n",
  
  " CONFIGURACIÓN DOCUMENTAL GENERAL COMPLETADA\n",
  
  "============================================\n",
  
  "Proyectos: ",
  length(contenidos_documentales_generales), "\n",
  
  "Componentes documentales por proyecto: 10\n",
  
  "Tablas disponibles: ",
  sum(control_contenidos_documentales_generales$Tablas),
  "\n",
  
  "Figuras disponibles: ",
  sum(control_contenidos_documentales_generales$Figuras),
  "\n",
  
  "Pruebas de tablas editables: correctas.\n",
  
  "Pruebas de incorporación de figuras: correctas.\n",
  
  "Contenidos científicos conservados.\n",
  
  "Ruta prevista de la plantilla:\n",
  
  ruta_plantilla_general_informes, "\n",
  
  "============================================\n",
  
  sep = ""
)

# ============================================================
# 12.7.10.5. CONSTRUCCIÓN COMPLETA DE LA PLANTILLA GENERAL
# ============================================================


# ------------------------------------------------------------
# 12.7.10.5.2. Funciones auxiliares de construcción R Markdown
# ------------------------------------------------------------

bloque_texto_general_rmd_informes <- function(expresion) {
  
  bloque_rmd_informes(
    codigo = paste0(
      "incluir_texto_general_informes(",
      expresion,
      ")"
    ),
    opciones = "results='asis'"
  )
}


bloque_lista_general_rmd_informes <- function(expresion) {
  
  bloque_rmd_informes(
    codigo = paste0(
      "incluir_lista_general_informes(",
      expresion,
      ")"
    ),
    opciones = "results='asis'"
  )
}


# Contadores independientes de tablas y figuras

contador_tablas_general <- 0L

contador_figuras_general <- 0L

tablas_incorporadas_general <- character()

figuras_incorporadas_general <- character()


# Generar bloques de tablas

bloque_tabla_general_rmd_informes <- function(
    nombre,
    titulo,
    tamano = 9
) {
  
  contador_tablas_general <<- contador_tablas_general + 1L
  
  tablas_incorporadas_general <<- c(
    tablas_incorporadas_general,
    nombre
  )
  
  titulo_completo <- paste0(
    "Tabla ",
    contador_tablas_general,
    ". ",
    titulo
  )
  
  c(
    
    paste0("**", titulo_completo, "**"),
    
    "",
    
    bloque_rmd_informes(
      
      codigo = paste0(
        
        "incluir_tabla_general_informes(",
        
        "proyecto = proyecto, ",
        
        "nombre = ", deparse(nombre), ", ",
        
        "tamano = ", tamano,
        
        ")"
      )
    ),
    
    ""
  )
}


# Generar bloques de figuras

bloque_figura_general_rmd_informes <- function(
    nombre,
    titulo,
    ancho = "100%"
) {
  
  contador_figuras_general <<- contador_figuras_general + 1L
  
  figuras_incorporadas_general <<- c(
    figuras_incorporadas_general,
    nombre
  )
  
  titulo_completo <- paste0(
    "Figura ",
    contador_figuras_general,
    ". ",
    titulo
  )
  
  c(
    
    bloque_rmd_informes(
      
      codigo = paste0(
        
        "incluir_figura_general_informes(",
        
        "proyecto = proyecto, ",
        
        "nombre = ", deparse(nombre),
        
        ")"
      ),
      
      opciones = paste0(
        "out.width = ",
        deparse(ancho)
      )
    ),
    
    paste0("*", titulo_completo, "*"),
    
    ""
  )
}


# Generar un encabezado Markdown

encabezado_general_rmd_informes <- function(
    titulo,
    nivel = 1L
) {
  
  c(
    paste0(
      strrep("#", nivel),
      " ",
      titulo
    ),
    ""
  )
}


# Salto de página

salto_pagina_general_informes <- c(
  
  "```{=openxml}",
  
  '<w:p><w:r><w:br w:type="page"/></w:r></w:p>',
  
  "```",
  
  ""
)


# ------------------------------------------------------------
# 12.7.10.5.3. Configuración inicial de la plantilla
# ------------------------------------------------------------

cabecera_plantilla_general_informes <- c(
  
  "---",
  
  "lang: es-ES",
  
  "output:",
  
  "  word_document:",
  
  "    toc: false",
  
  "    number_sections: false",
  
  "params:",
  
  "  proyecto: 'PROSUELO'",
  
  "  raiz_proyecto: '.'",
  
  "---",
  
  ""
)


configuracion_rmd_general_informes <- bloque_rmd_informes(
  
  codigo = c(
    
    "knitr::opts_chunk$set(",
    
    "  echo = FALSE,",
    
    "  warning = FALSE,",
    
    "  message = FALSE,",
    
    "  error = FALSE,",
    
    "  fig.align = 'center',",
    
    "  out.width = '100%',",
    
    "  dpi = 300",
    
    ")",
    
    "",
    
    "proyecto <- params$proyecto",
    
    "stopifnot(proyecto %in% proyectos_informes)",
    
    "",
    
    "contenido <- contenidos_documentales_generales[[proyecto]]",
    
    "metodologia <- contenido$metodologia",
    
    "resultados <- contenido$resultados",
    
    "identificacion <- contenido$identificacion",
    
    "configuracion <- configuracion_documental_general_informes",
    
    "",
    
    "stopifnot(",
    
    "  nrow(identificacion) == 1L,",
    
    "  length(metodologia) == 16L,",
    
    "  length(resultados) == 11L",
    
    ")"
  ),
  
  opciones = "setup, include=FALSE"
)


# ------------------------------------------------------------
# 12.7.10.5.4. Portada
# ------------------------------------------------------------

portada_plantilla_general_informes <- c(
  
  "```{r results='asis'}",
  
  "parrafo_portada <- function(texto, tamano, negrita = FALSE) {",
  
  "  texto <- gsub('&', '&amp;', texto, fixed = TRUE)",
  
  "  texto <- gsub('<', '&lt;', texto, fixed = TRUE)",
  
  "  texto <- gsub('>', '&gt;', texto, fixed = TRUE)",
  
  "  paste0(",
  
  "    '<w:p><w:pPr>',",
  
  "    '<w:jc w:val=\"center\"/>',",
  
  "    '<w:spacing w:before=\"240\" w:after=\"240\"/>',",
  
  "    '</w:pPr><w:r><w:rPr>',",
  
  "    if (negrita) '<w:b/>' else '',",
  
  "    '<w:color w:val=\"244B5A\"/>',",
  
  "    '<w:sz w:val=\"', tamano * 2, '\"/>',",
  
  "    '</w:rPr><w:t xml:space=\"preserve\">',",
  
  "    texto,",
  
  "    '</w:t></w:r></w:p>'",
  
  "  )",
  
  "}",
  
  "",
  
  "cat('```{=openxml}\\n')",
  
  "",
  
  "cat('<w:p><w:pPr><w:spacing w:before=\"1800\"/></w:pPr></w:p>\\n')",
  
  "",
  
  "cat(parrafo_portada('INFORME TÉCNICO DE RESULTADOS', 18, TRUE), '\\n')",
  
  "",
  
  "cat(parrafo_portada(paste('PROYECTO', proyecto), 26, TRUE), '\\n')",
  
  "",
  
  "cat(parrafo_portada(configuracion$titulo, 22, TRUE), '\\n')",
  
  "",
  
  "cat(parrafo_portada(",
  
  "  'Caracterización del suelo y sus comunidades microbiológicas',",
  
  "  13",
  
  "), '\\n')",
  
  "",
  
  "cat(parrafo_portada(",
  
  "  paste('Invernaderos caracterizados:', identificacion$N_invernaderos),",
  
  "  12",
  
  "), '\\n')",
  
  "",
  
  "cat(parrafo_portada(",
  
  "  paste('Muestras de suelo:', identificacion$N_muestras),",
  
  "  12",
  
  "), '\\n')",
  
  "",
  
  "cat(parrafo_portada(",
  
  "  paste('Propietarios participantes:', identificacion$N_propietarios),",
  
  "  12",
  
  "), '\\n')",
  
  "",
  
  "cat(parrafo_portada(format(Sys.Date(), '%Y'), 14), '\\n')",
  
  "",
  
  "cat('```\\n\\n')",
  
  "```",
  
  "",
  
  salto_pagina_general_informes
)


# ------------------------------------------------------------
# 12.7.10.5.5. Índice automático
# ------------------------------------------------------------

indice_plantilla_general_informes <- c(
  
  "**Índice de contenidos**",
  
  "",
  
  "```{=openxml}",
  
  paste0(
    
    '<w:p>',
    
    '<w:r><w:fldChar w:fldCharType="begin" w:dirty="true"/></w:r>',
    
    '<w:r><w:instrText xml:space="preserve">',
    
    ' TOC \\o "1-3" \\h \\z \\u ',
    
    '</w:instrText></w:r>',
    
    '<w:r><w:fldChar w:fldCharType="separate"/></w:r>',
    
    '<w:r><w:t>Actualizar índice en Word.</w:t></w:r>',
    
    '<w:r><w:fldChar w:fldCharType="end"/></w:r>',
    
    '</w:p>'
  ),
  
  "```",
  
  "",
  
  salto_pagina_general_informes
)


# ------------------------------------------------------------
# 12.7.10.5.6. Resumen ejecutivo, introducción y objetivos
# ------------------------------------------------------------

introduccion_objetivos_plantilla_general <- c(
  
  encabezado_general_rmd_informes(
    "Resumen ejecutivo"
  ),
  
  bloque_texto_general_rmd_informes(
    "contenido$resumen_ejecutivo"
  ),
  
  salto_pagina_general_informes,
  
  encabezado_general_rmd_informes(
    "1. Introducción"
  ),
  
  bloque_texto_general_rmd_informes(
    "metodologia$introduccion"
  ),
  
  encabezado_general_rmd_informes(
    "2. Objetivos"
  ),
  
  encabezado_general_rmd_informes(
    "2.1. Objetivo general",
    2L
  ),
  
  bloque_texto_general_rmd_informes(
    "metodologia$objetivo_general"
  ),
  
  encabezado_general_rmd_informes(
    "2.2. Objetivos específicos",
    2L
  ),
  
  bloque_lista_general_rmd_informes(
    "metodologia$objetivos_especificos"
  )
)


# ------------------------------------------------------------
# 12.7.10.5.7. Materiales y métodos
# ------------------------------------------------------------

metodos_plantilla_general_informes <- c(
  
  encabezado_general_rmd_informes(
    "3. Materiales y métodos"
  ),
  
  encabezado_general_rmd_informes(
    "3.1. Diseño y caracterización del muestreo",
    2L
  ),
  
  bloque_texto_general_rmd_informes(
    "metodologia$muestreo"
  ),
  
  encabezado_general_rmd_informes(
    "3.2. Caracterización fisicoquímica del suelo",
    2L
  ),
  
  bloque_texto_general_rmd_informes(
    "metodologia$edafica"
  ),
  
  encabezado_general_rmd_informes(
    "3.3. Caracterización molecular de las comunidades",
    2L
  ),
  
  bloque_texto_general_rmd_informes(
    "metodologia$molecular"
  ),
  
  encabezado_general_rmd_informes(
    "3.4. Diversidad microbiológica",
    2L
  ),
  
  encabezado_general_rmd_informes(
    "3.4.1. Diversidad alfa",
    3L
  ),
  
  bloque_texto_general_rmd_informes(
    "metodologia$diversidad_alfa"
  ),
  
  encabezado_general_rmd_informes(
    "3.4.2. Diversidad beta",
    3L
  ),
  
  bloque_texto_general_rmd_informes(
    "metodologia$diversidad_beta"
  ),
  
  encabezado_general_rmd_informes(
    "3.5. Composición taxonómica",
    2L
  ),
  
  bloque_texto_general_rmd_informes(
    "metodologia$taxonomia"
  ),
  
  encabezado_general_rmd_informes(
    "3.6. Caracterización de arqueas",
    2L
  ),
  
  bloque_texto_general_rmd_informes(
    "metodologia$arqueas"
  ),
  
  encabezado_general_rmd_informes(
    "3.7. Predicción del potencial funcional procariota",
    2L
  ),
  
  encabezado_general_rmd_informes(
    "3.7.1. Predicciones mediante PICRUSt2",
    3L
  ),
  
  bloque_texto_general_rmd_informes(
    "metodologia$picrust2"
  ),
  
  encabezado_general_rmd_informes(
    "3.7.2. Panel de funciones biogeoquímicas",
    3L
  ),
  
  bloque_texto_general_rmd_informes(
    "metodologia$panel_biogeoquimico"
  ),
  
  encabezado_general_rmd_informes(
    "3.7.3. Rutas metabólicas MetaCyc",
    3L
  ),
  
  bloque_texto_general_rmd_informes(
    "metodologia$metacyc"
  ),
  
  encabezado_general_rmd_informes(
    "3.8. Asignación funcional fúngica mediante FUNGuild",
    2L
  ),
  
  bloque_texto_general_rmd_informes(
    "metodologia$funguild"
  ),
  
  encabezado_general_rmd_informes(
    "3.9. Integración multivariante",
    2L
  ),
  
  bloque_texto_general_rmd_informes(
    "metodologia$integracion"
  ),
  
  encabezado_general_rmd_informes(
    "3.10. Tratamiento estadístico y presentación de resultados",
    2L
  ),
  
  bloque_texto_general_rmd_informes(
    "metodologia$estadistica"
  ),
  
  "El tratamiento y la presentación de los resultados se realizaron en R, utilizando, entre otros recursos, el paquete vegan para los análisis ecológicos.",
  
  ""
)


# ------------------------------------------------------------
# 12.7.10.5.8. Caracterización del muestreo y manejo
# ------------------------------------------------------------

muestreo_manejo_plantilla_general <- c(
  
  salto_pagina_general_informes,
  
  encabezado_general_rmd_informes(
    "4. Caracterización del muestreo y manejo agrícola"
  ),
  
  bloque_texto_general_rmd_informes(
    "resultados$muestreo_manejo"
  ),
  
  encabezado_general_rmd_informes(
    "4.1. Caracterización del muestreo",
    2L
  ),
  
  bloque_tabla_general_rmd_informes(
    "identificacion",
    "Resumen del diseño de muestreo."
  ),
  
  bloque_tabla_general_rmd_informes(
    "muestreo",
    "Distribución de las muestras por invernadero."
  ),
  
  bloque_figura_general_rmd_informes(
    "muestreo",
    "Distribución del esfuerzo de muestreo."
  ),
  
  encabezado_general_rmd_informes(
    "4.2. Características del manejo agrícola",
    2L
  ),
  
  bloque_tabla_general_rmd_informes(
    "manejo",
    "Características del manejo agrícola registrado."
  ),
  
  bloque_figura_general_rmd_informes(
    "manejo",
    "Distribución de las principales prácticas de manejo."
  )
)


# ------------------------------------------------------------
# 12.7.10.5.9. Caracterización edáfica
# ------------------------------------------------------------

edafica_plantilla_general <- c(
  
  salto_pagina_general_informes,
  
  encabezado_general_rmd_informes(
    "5. Caracterización edáfica"
  ),
  
  bloque_texto_general_rmd_informes(
    "resultados$edafica"
  ),
  
  encabezado_general_rmd_informes(
    "5.1. Propiedades fisicoquímicas",
    2L
  ),
  
  bloque_tabla_general_rmd_informes(
    "edafica",
    "Estadísticos descriptivos de las propiedades edáficas.",
    tamano = 8
  ),
  
  bloque_figura_general_rmd_informes(
    "edafica",
    "Distribución de las propiedades edáficas entre invernaderos."
  ),
  
  encabezado_general_rmd_informes(
    "5.2. Caracterización textural",
    2L
  ),
  
  bloque_tabla_general_rmd_informes(
    "textura",
    "Clases texturales registradas por invernadero."
  )
)


# ------------------------------------------------------------
# 12.7.10.5.10. Diversidad microbiológica
# ------------------------------------------------------------

diversidad_plantilla_general <- c(
  
  salto_pagina_general_informes,
  
  encabezado_general_rmd_informes(
    "6. Diversidad microbiológica"
  ),
  
  bloque_texto_general_rmd_informes(
    "resultados$diversidad"
  ),
  
  encabezado_general_rmd_informes(
    "6.1. Profundidad de secuenciación",
    2L
  ),
  
  bloque_tabla_general_rmd_informes(
    "profundidad_secuenciacion",
    "Estadísticos descriptivos de la profundidad de secuenciación.",
    tamano = 8
  ),
  
  encabezado_general_rmd_informes(
    "6.2. Diversidad alfa",
    2L
  ),
  
  bloque_tabla_general_rmd_informes(
    "diversidad_alfa_16s",
    "Indicadores de diversidad alfa procariota (16S).",
    tamano = 8
  ),
  
  bloque_tabla_general_rmd_informes(
    "diversidad_alfa_its",
    "Indicadores de diversidad alfa fúngica (ITS).",
    tamano = 8
  ),
  
  bloque_figura_general_rmd_informes(
    "diversidad_alfa",
    "Distribución de los indicadores de diversidad alfa."
  ),
  
  encabezado_general_rmd_informes(
    "6.3. Diversidad beta",
    2L
  ),
  
  bloque_tabla_general_rmd_informes(
    "diversidad_beta",
    "Variación representada por los ejes de las ordenaciones globales."
  ),
  
  bloque_figura_general_rmd_informes(
    "diversidad_beta_16s",
    "Ordenación PCoA de las comunidades procariotas."
  ),
  
  bloque_figura_general_rmd_informes(
    "diversidad_beta_its",
    "Ordenación PCoA de las comunidades fúngicas."
  )
)


# ------------------------------------------------------------
# 12.7.10.5.11. Composición taxonómica
# ------------------------------------------------------------

taxonomia_plantilla_general <- c(
  
  salto_pagina_general_informes,
  
  encabezado_general_rmd_informes(
    "7. Composición taxonómica"
  ),
  
  bloque_texto_general_rmd_informes(
    "resultados$taxonomia"
  ),
  
  encabezado_general_rmd_informes(
    "7.1. Composición taxonómica procariota",
    2L
  ),
  
  encabezado_general_rmd_informes(
    "7.1.1. Composición a nivel de filo",
    3L
  ),
  
  bloque_tabla_general_rmd_informes(
    "taxonomia_filo_16s",
    "Principales filos de los perfiles procariotas.",
    tamano = 8
  ),
  
  bloque_figura_general_rmd_informes(
    "filos_16s",
    "Composición procariota a nivel de filo."
  ),
  
  encabezado_general_rmd_informes(
    "7.1.2. Composición a nivel de familia",
    3L
  ),
  
  bloque_tabla_general_rmd_informes(
    "taxonomia_familia_16s",
    "Principales familias de los perfiles procariotas.",
    tamano = 8
  ),
  
  bloque_figura_general_rmd_informes(
    "familias_16s",
    "Composición procariota a nivel de familia."
  ),
  
  encabezado_general_rmd_informes(
    "7.2. Composición taxonómica fúngica",
    2L
  ),
  
  encabezado_general_rmd_informes(
    "7.2.1. Composición a nivel de filo",
    3L
  ),
  
  bloque_tabla_general_rmd_informes(
    "taxonomia_filo_its",
    "Principales filos de los perfiles fúngicos.",
    tamano = 8
  ),
  
  bloque_figura_general_rmd_informes(
    "filos_its",
    "Composición fúngica a nivel de filo."
  ),
  
  encabezado_general_rmd_informes(
    "7.2.2. Composición a nivel de familia",
    3L
  ),
  
  bloque_tabla_general_rmd_informes(
    "taxonomia_familia_its",
    "Principales familias de los perfiles fúngicos.",
    tamano = 8
  ),
  
  bloque_figura_general_rmd_informes(
    "familias_its",
    "Composición fúngica a nivel de familia."
  )
)


# ------------------------------------------------------------
# 12.7.10.5.12. Caracterización de arqueas
# ------------------------------------------------------------

arqueas_plantilla_general <- c(
  
  salto_pagina_general_informes,
  
  encabezado_general_rmd_informes(
    "8. Caracterización de arqueas"
  ),
  
  bloque_texto_general_rmd_informes(
    "resultados$arqueas"
  ),
  
  bloque_tabla_general_rmd_informes(
    "arqueas",
    "Estadísticos descriptivos de la abundancia relativa de arqueas.",
    tamano = 8
  ),
  
  bloque_figura_general_rmd_informes(
    "arqueas",
    "Abundancia relativa de arqueas por invernadero."
  )
)


# ------------------------------------------------------------
# 12.7.10.5.13. Potencial funcional procariota
# ------------------------------------------------------------

picrust2_plantilla_general <- c(
  
  salto_pagina_general_informes,
  
  encabezado_general_rmd_informes(
    "9. Potencial funcional procariota"
  ),
  
  encabezado_general_rmd_informes(
    "9.1. Calidad y cobertura de las predicciones",
    2L
  ),
  
  bloque_texto_general_rmd_informes(
    "resultados$picrust2_calidad"
  ),
  
  bloque_tabla_general_rmd_informes(
    "picrust2_calidad",
    "Indicadores de calidad y cobertura de PICRUSt2.",
    tamano = 8
  ),
  
  encabezado_general_rmd_informes(
    "9.2. Panel de funciones biogeoquímicas",
    2L
  ),
  
  bloque_texto_general_rmd_informes(
    "resultados$panel_biogeoquimico"
  ),
  
  bloque_tabla_general_rmd_informes(
    "panel_biogeoquimico_resumen",
    "Resumen de la presencia predicha de funciones por ciclo y perfil.",
    tamano = 8
  ),
  
  paste(
    "Las figuras completas del panel biogeoquímico y",
    "los estadísticos descriptivos de sus 152 entradas",
    "se presentan en el Anexo I."
  ),
  
  "",
  
  encabezado_general_rmd_informes(
    "9.3. Rutas metabólicas MetaCyc",
    2L
  ),
  
  bloque_texto_general_rmd_informes(
    "resultados$metacyc"
  ),
  
  bloque_tabla_general_rmd_informes(
    "metacyc_resumen",
    "Resumen del repertorio de rutas metabólicas predichas."
  ),
  
  bloque_tabla_general_rmd_informes(
    "metacyc_predominantes",
    "Principales rutas metabólicas MetaCyc.",
    tamano = 8
  ),
  
  bloque_figura_general_rmd_informes(
    "metacyc",
    "Rutas metabólicas MetaCyc con mayor abundancia relativa media."
  )
)


# ------------------------------------------------------------
# 12.7.10.5.14. Potencial funcional fúngico
# ------------------------------------------------------------

funguild_plantilla_general <- c(
  
  salto_pagina_general_informes,
  
  encabezado_general_rmd_informes(
    "10. Potencial funcional fúngico"
  ),
  
  encabezado_general_rmd_informes(
    "10.1. Cobertura de las asignaciones funcionales",
    2L
  ),
  
  bloque_texto_general_rmd_informes(
    "resultados$funguild_cobertura"
  ),
  
  bloque_tabla_general_rmd_informes(
    "funguild_cobertura",
    "Indicadores de cobertura de las asignaciones FUNGuild.",
    tamano = 8
  ),
  
  encabezado_general_rmd_informes(
    "10.2. Composición de los gremios funcionales",
    2L
  ),
  
  bloque_texto_general_rmd_informes(
    "resultados$funguild_gremios"
  ),
  
  bloque_tabla_general_rmd_informes(
    "funguild_resumen",
    "Resumen de las categorías funcionales fúngicas."
  ),
  
  bloque_tabla_general_rmd_informes(
    "funguild_predominantes",
    "Principales gremios funcionales fúngicos.",
    tamano = 8
  ),
  
  bloque_figura_general_rmd_informes(
    "funguild",
    "Composición de los gremios funcionales asignados mediante FUNGuild."
  )
)


# ------------------------------------------------------------
# 12.7.10.5.15. Integración multivariante
# ------------------------------------------------------------

integracion_plantilla_general <- c(
  
  salto_pagina_general_informes,
  
  encabezado_general_rmd_informes(
    "11. Integración multivariante"
  ),
  
  bloque_texto_general_rmd_informes(
    "resultados$integracion"
  ),
  
  bloque_tabla_general_rmd_informes(
    "integracion_grupos",
    "Distribución de los invernaderos en los grupos originales."
  ),
  
  bloque_tabla_general_rmd_informes(
    "integracion_invernaderos",
    "Indicadores de integración multivariante por invernadero.",
    tamano = 8
  ),
  
  bloque_figura_general_rmd_informes(
    "integracion",
    "Ordenación multivariante integrada de los invernaderos."
  )
)


# ------------------------------------------------------------
# 12.7.10.5.16. Discusión y conclusiones
# ------------------------------------------------------------

discusion_conclusiones_plantilla_general <- c(
  
  salto_pagina_general_informes,
  
  encabezado_general_rmd_informes(
    "12. Discusión integrada y limitaciones"
  ),
  
  bloque_texto_general_rmd_informes(
    "contenido$discusion"
  ),
  
  encabezado_general_rmd_informes(
    "13. Conclusiones"
  ),
  
  bloque_lista_general_rmd_informes(
    "contenido$conclusiones"
  )
)


# ------------------------------------------------------------
# 12.7.10.5.17. Selección de referencias bibliográficas
# ------------------------------------------------------------

seleccionar_bibliografia_general_informes <- function(
    proyecto
) {
  
  contenido <- contenidos_documentales_generales[[proyecto]]
  
  texto_completo <- paste(
    
    c(
      
      unlist(
        contenido$metodologia,
        use.names = FALSE
      ),
      
      unlist(
        contenido$resultados,
        use.names = FALSE
      ),
      
      contenido$discusion,
      
      contenido$conclusiones
    ),
    
    collapse = " "
  )
  
  referencias_utilizadas <- names(
    citas_autor_anio_informes
  )[
    
    vapply(
      
      citas_autor_anio_informes,
      
      function(cita) {
        
        grepl(
          cita,
          texto_completo,
          fixed = TRUE
        )
      },
      
      logical(1)
    )
  ]
  
  stopifnot(
    
    length(referencias_utilizadas) > 0L,
    
    all(
      referencias_utilizadas %in%
        names(bibliografia_cientifica_informes)
    )
  )
  
  referencias <- unname(
    bibliografia_cientifica_informes[
      referencias_utilizadas
    ]
  )
  
  referencias <- sort(unique(referencias))
  
  list(
    
    cientificas = referencias,
    
    software = unique(
      unlist(
        bibliografia_software_informes,
        use.names = FALSE
      )
    ),
    
    ids = referencias_utilizadas
  )
}


bibliografia_final_informes_generales <- setNames(
  
  lapply(
    proyectos_informes,
    seleccionar_bibliografia_general_informes
  ),
  
  proyectos_informes
)


referencias_plantilla_general <- c(
  
  salto_pagina_general_informes,
  
  encabezado_general_rmd_informes(
    "Referencias"
  ),
  
  encabezado_general_rmd_informes(
    "Referencias científicas",
    2L
  ),
  
  bloque_texto_general_rmd_informes(
    "bibliografia_final_informes_generales[[proyecto]]$cientificas"
  ),
  
  encabezado_general_rmd_informes(
    "Software",
    2L
  ),
  
  bloque_texto_general_rmd_informes(
    "bibliografia_final_informes_generales[[proyecto]]$software"
  )
)


# ------------------------------------------------------------
# 12.7.10.5.18. Anexos
# ------------------------------------------------------------

anexos_plantilla_general <- c(
  
  salto_pagina_general_informes,
  
  encabezado_general_rmd_informes(
    "Anexo I. Panel de funciones biogeoquímicas"
  ),
  
  paste(
    "Este anexo presenta los resultados detallados del panel",
    "de funciones seleccionadas para los ciclos del carbono,",
    "nitrógeno, fósforo y azufre."
  ),
  
  "",
  
  paste(
    "Las abundancias corresponden a predicciones funcionales",
    "y deben interpretarse dentro de cada tipo de perfil:",
    "rutas metabólicas, enzimas y ortólogos KEGG.",
    "La prevalencia indica el porcentaje de invernaderos",
    "con abundancia predicha positiva."
  ),
  
  "",
  
  paste(
    "Las figuras representan la posición relativa de cada",
    "invernadero respecto a la distribución de su propio",
    "proyecto. Estas posiciones no constituyen categorías",
    "de calidad ni de actividad biológica."
  ),
  
  ""
)


# Configuración de los cuatro ciclos

configuracion_anexos_ciclos <- data.frame(
  
  Codigo = c("C", "N", "P", "S"),
  
  Ciclo = c(
    "Carbono",
    "Nitrógeno",
    "Fósforo",
    "Azufre"
  ),
  
  Figura = c(
    "panel_carbono",
    "panel_nitrogeno",
    "panel_fosforo",
    "panel_azufre"
  ),
  
  stringsAsFactors = FALSE
)


# Incorporar los cuatro ciclos al anexo

for (i in seq_len(nrow(configuracion_anexos_ciclos))) {
  
  codigo <- configuracion_anexos_ciclos$Codigo[i]
  
  ciclo <- configuracion_anexos_ciclos$Ciclo[i]
  
  figura <- configuracion_anexos_ciclos$Figura[i]
  
  anexos_plantilla_general <- c(
    
    anexos_plantilla_general,
    
    salto_pagina_general_informes,
    
    encabezado_general_rmd_informes(
      paste0("I.", i, ". Ciclo del ", tolower(ciclo)),
      2L
    ),
    
    bloque_figura_general_rmd_informes(
      figura,
      paste0(
        "Posición relativa de las funciones del ciclo del ",
        tolower(ciclo),
        "."
      )
    ),
    
    bloque_tabla_general_rmd_informes(
      paste0("panel_biogeoquimico_", codigo),
      paste0(
        "Estadísticos descriptivos de las funciones del ciclo del ",
        tolower(ciclo),
        "."
      ),
      tamano = 8
    )
  )
}


# Anexo de documentación complementaria

anexos_plantilla_general <- c(
  
  anexos_plantilla_general,
  
  salto_pagina_general_informes,
  
  encabezado_general_rmd_informes(
    "Anexo II. Documentación complementaria"
  ),
  
  paste(
    "El informe general se complementa con las tablas",
    "de resultados exportadas en formato CSV y las fichas",
    "individualizadas de los invernaderos del proyecto."
  ),
  
  "",
  
  "## II.1. Catálogos funcionales completos",
  
  "",
  
  paste(
    "Los catálogos completos de rutas MetaCyc y gremios",
    "funcionales FUNGuild se facilitan como archivos",
    "complementarios, evitando reproducir en el cuerpo",
    "del informe tablas de gran extensión."
  ),
  
  "",
  
  "- `metacyc_general.csv`: estadísticos descriptivos del catálogo completo de rutas MetaCyc.",
  
  "- `funguild_gremios_general.csv`: estadísticos descriptivos del catálogo completo de gremios funcionales.",
  
  "",
  
  "## II.2. Fichas individualizadas",
  
  "",
  
  paste(
    "Cada invernadero dispone de una ficha técnica",
    "individualizada que recoge sus principales resultados",
    "edáficos, microbiológicos y funcionales, contextualizados",
    "respecto al conjunto de invernaderos del proyecto."
  ),
  
  "",
  
  bloque_rmd_informes(
    
    codigo = c(
      
      "cat(paste0(",
      
      "  'Número de fichas individualizadas: ',",
      
      "  identificacion$N_invernaderos,",
      
      "  '\\n\\n'",
      
      "))"
    ),
    
    opciones = "results='asis'"
  )
)


# ------------------------------------------------------------
# 12.7.10.5.19. Recopilación de la plantilla completa
# ------------------------------------------------------------

bloques_plantilla_general_informes <- list(
  
  cabecera = cabecera_plantilla_general_informes,
  
  configuracion = configuracion_rmd_general_informes,
  
  portada = portada_plantilla_general_informes,
  
  indice = indice_plantilla_general_informes,
  
  introduccion_objetivos =
    introduccion_objetivos_plantilla_general,
  
  metodologia = metodos_plantilla_general_informes,
  
  muestreo_manejo = muestreo_manejo_plantilla_general,
  
  edafica = edafica_plantilla_general,
  
  diversidad = diversidad_plantilla_general,
  
  taxonomia = taxonomia_plantilla_general,
  
  arqueas = arqueas_plantilla_general,
  
  picrust2 = picrust2_plantilla_general,
  
  funguild = funguild_plantilla_general,
  
  integracion = integracion_plantilla_general,
  
  discusion_conclusiones =
    discusion_conclusiones_plantilla_general,
  
  referencias = referencias_plantilla_general,
  
  anexos = anexos_plantilla_general
)


plantilla_general_informes <- unlist(
  
  bloques_plantilla_general_informes,
  
  use.names = FALSE
)


# ------------------------------------------------------------
# 12.7.10.5.20. Validación de contenidos de la plantilla
# ------------------------------------------------------------

tablas_excluidas_cuerpo_informes <- c(
  
  "metacyc_catalogo",
  
  "funguild_catalogo"
)


control_plantilla_general_informes <- do.call(
  
  rbind,
  
  lapply(
    
    proyectos_informes,
    
    function(proyecto) {
      
      contenido <- contenidos_documentales_generales[[proyecto]]
      
      tablas_esperadas <- setdiff(
        
        names(contenido$tablas),
        
        tablas_excluidas_cuerpo_informes
      )
      
      figuras_esperadas <- names(contenido$figuras)
      
      data.frame(
        
        Proyecto = proyecto,
        
        Tablas_incorporadas =
          length(tablas_incorporadas_general),
        
        Tablas_correctas = setequal(
          tablas_incorporadas_general,
          tablas_esperadas
        ),
        
        Figuras_incorporadas =
          length(figuras_incorporadas_general),
        
        Figuras_correctas = setequal(
          figuras_incorporadas_general,
          figuras_esperadas
        ),
        
        Referencias_cientificas = length(bibliografia_final_informes_generales[[proyecto]]$cientificas
        ),
        
        stringsAsFactors = FALSE
      )
    }
  )
)


# Validar nombres de los componentes textuales

componentes_metodologicos_esperados <- c(
  
  "introduccion",
  
  "objetivo_general",
  
  "objetivos_especificos",
  
  "muestreo",
  
  "edafica",
  
  "molecular",
  
  "diversidad_alfa",
  
  "diversidad_beta",
  
  "taxonomia",
  
  "arqueas",
  
  "picrust2",
  
  "panel_biogeoquimico",
  
  "metacyc",
  
  "funguild",
  
  "integracion",
  
  "estadistica"
)


componentes_resultados_esperados <- c(
  
  "muestreo_manejo",
  
  "edafica",
  
  "diversidad",
  
  "taxonomia",
  
  "arqueas",
  
  "picrust2_calidad",
  
  "panel_biogeoquimico",
  
  "metacyc",
  
  "funguild_cobertura",
  
  "funguild_gremios",
  
  "integracion"
)


for (proyecto in proyectos_informes) {
  
  contenido <- contenidos_documentales_generales[[proyecto]]
  
  stopifnot(
    
    all(
      componentes_metodologicos_esperados %in%
        names(contenido$metodologia)
    ),
    
    all(
      componentes_resultados_esperados %in%
        names(contenido$resultados)
    )
  )
}


stopifnot(
  
  contador_tablas_general == 27L,
  
  contador_figuras_general == 18L,
  
  !anyDuplicated(tablas_incorporadas_general),
  
  !anyDuplicated(figuras_incorporadas_general),
  
  all(control_plantilla_general_informes$Tablas_correctas),
  
  all(control_plantilla_general_informes$Figuras_correctas)
)


# ------------------------------------------------------------
# 12.7.10.5.21. Escritura y validación de la plantilla Rmd
# ------------------------------------------------------------

dir.create(
  
  directorio_plantillas_informes,
  
  recursive = TRUE,
  
  showWarnings = FALSE
)


writeLines(
  
  enc2utf8(plantilla_general_informes),
  
  con = ruta_plantilla_general_informes,
  
  useBytes = TRUE
)


stopifnot(
  
  file.exists(ruta_plantilla_general_informes),
  
  file.info(ruta_plantilla_general_informes)$size > 0
)


# Validación sintáctica de los bloques R

archivo_codigo_plantilla_general <- tempfile(
  fileext = ".R"
)


knitr::purl(
  
  input = ruta_plantilla_general_informes,
  
  output = archivo_codigo_plantilla_general,
  
  documentation = 0,
  
  quiet = TRUE
)


invisible(
  
  parse(
    
    file = archivo_codigo_plantilla_general,
    
    encoding = "UTF-8"
  )
)


unlink(archivo_codigo_plantilla_general)


print(
  
  control_plantilla_general_informes,
  
  row.names = FALSE
)


cat(
  
  "\n============================================\n",
  
  " PLANTILLA GENERAL COMPLETADA\n",
  
  "============================================\n",
  
  "Bloques documentales: ",
  
  length(bloques_plantilla_general_informes), "\n",
  
  "Tablas por informe: ",
  
  contador_tablas_general, "\n",
  
  "Figuras por informe: ",
  
  contador_figuras_general, "\n",
  
  "Validación sintáctica: correcta.\n",
  
  "Plantilla: ",
  
  ruta_plantilla_general_informes, "\n",
  
  "============================================\n",
  
  sep = ""
)



# ============================================================
# 12.7.11. GENERACIÓN DE LOS INFORMES GENERALES WORD
# ============================================================


# ------------------------------------------------------------
# 12.7.11.1. Función parametrizada de generación documental
# ------------------------------------------------------------

generar_informe_general_word <- function(proyecto) {
  
  stopifnot(
    
    proyecto %in% proyectos_informes,
    
    file.exists(ruta_plantilla_general_informes)
  )
  
  raiz_proyecto <- normalizePath(
    
    getwd(),
    
    winslash = "/",
    
    mustWork = TRUE
  )
  
  plantilla <- normalizePath(
    
    ruta_plantilla_general_informes,
    
    winslash = "/",
    
    mustWork = TRUE
  )
  
  directorio_salida <- normalizePath(
    
    carpetas_informes[[proyecto]][["general"]],
    
    winslash = "/",
    
    mustWork = TRUE
  )
  
  nombre_archivo <- paste0(
    
    "Informe_tecnico_",
    
    proyecto,
    
    ".docx"
  )
  
  archivo_word <- file.path(
    
    directorio_salida,
    
    nombre_archivo
  )
  
  inicio <- Sys.time()
  
  cat(
    
    "\nGenerando informe general de ",
    
    proyecto,
    
    "...\n",
    
    sep = ""
  )
  
  # Generar primero en un directorio temporal para proteger
  # cualquier versión Word existente.
  
  directorio_temporal <- tempfile(
    pattern = paste0("informe_", proyecto, "_")
  )
  
  dir.create(directorio_temporal)
  
  on.exit(
    
    unlink(
      directorio_temporal,
      recursive = TRUE
    ),
    
    add = TRUE
  )
  
  archivo_generado <- rmarkdown::render(
    
    input = plantilla,
    
    output_format = "word_document",
    
    output_file = nombre_archivo,
    
    output_dir = directorio_temporal,
    
    knit_root_dir = raiz_proyecto,
    
    params = list(
      
      proyecto = proyecto,
      
      raiz_proyecto = raiz_proyecto
    ),
    
    envir = new.env(
      
      parent = environment(
        generar_informe_general_word
      )
    ),
    
    clean = TRUE,
    
    quiet = TRUE,
    
    encoding = "UTF-8"
  )
  
  stopifnot(
    
    file.exists(archivo_generado),
    
    file.info(archivo_generado)$size > 0
  )
  
  # Comprobar la integridad del documento Word
  
  documento <- officer::read_docx(
    archivo_generado
  )
  
  resumen_documento <- officer::docx_summary(
    documento
  )
  
  stopifnot(
    
    nrow(resumen_documento) > 0L,
    
    "text" %in% names(resumen_documento)
  )
  
  texto_documento <- paste(
    
    resumen_documento$text,
    
    collapse = "\n"
  )
  
  # Comprobar los principales apartados del documento
  
  apartados_esperados <- c(
    
    "Resumen ejecutivo",
    
    "1. Introducción",
    
    "2. Objetivos",
    
    "3. Materiales y métodos",
    
    "4. Caracterización del muestreo y manejo agrícola",
    
    "5. Caracterización edáfica",
    
    "6. Diversidad microbiológica",
    
    "7. Composición taxonómica",
    
    "8. Caracterización de arqueas",
    
    "9. Potencial funcional procariota",
    
    "10. Potencial funcional fúngico",
    
    "11. Integración multivariante",
    
    "12. Discusión integrada y limitaciones",
    
    "13. Conclusiones",
    
    "Referencias",
    
    "Anexo I. Panel de funciones biogeoquímicas",
    
    "Anexo II. Documentación complementaria"
  )
  
  apartados_presentes <- vapply(
    
    apartados_esperados,
    
    function(apartado) {
      
      grepl(
        
        apartado,
        
        texto_documento,
        
        fixed = TRUE
      )
    },
    
    logical(1)
  )
  
  # Comprobar independencia de los informes
  
  otro_proyecto <- setdiff(
    
    proyectos_informes,
    
    proyecto
  )
  
  informe_independiente <- !any(
    
    vapply(
      
      otro_proyecto,
      
      function(x) {
        
        grepl(
          
          x,
          
          texto_documento,
          
          fixed = TRUE
        )
      },
      
      logical(1)
    )
  )
  
  # Comprobar imágenes incorporadas al archivo DOCX
  
  contenido_zip <- unzip(
    
    archivo_generado,
    
    list = TRUE
  )
  
  imagenes_incorporadas <- sum(
    
    grepl(
      
      "^word/media/[^/]+$",
      
      contenido_zip$Name
    )
  )
  
  # Comprobar las tablas reales del documento XML
  
  conexion_xml <- unz(
    
    archivo_generado,
    
    "word/document.xml"
  )
  
  xml_documento <- tryCatch(
    
    xml2::read_xml(conexion_xml),
    
    finally = close(conexion_xml)
  )
  
  espacios_nombres <- xml2::xml_ns(
    xml_documento
  )
  
  tablas_incorporadas <- length(
    
    xml2::xml_find_all(
      
      xml_documento,
      
      "//w:body//w:tbl",
      
      ns = espacios_nombres
    )
  )
  
  stopifnot(
    
    all(apartados_presentes),
    
    informe_independiente,
    
    imagenes_incorporadas == 18L,
    
    tablas_incorporadas == 27L
  )
  
  # Conservar una versión previa si existe
  
  if (file.exists(archivo_word)) {
    
    archivo_anterior <- file.path(
      
      directorio_salida,
      
      paste0(
        
        "Informe_tecnico_",
        
        proyecto,
        
        "_anterior_",
        
        format(Sys.time(), "%Y%m%d_%H%M%S"),
        
        ".docx"
      )
    )
    
    stopifnot(
      
      file.copy(
        
        archivo_word,
        
        archivo_anterior,
        
        overwrite = FALSE
      )
    )
  }
  
  # Guardar el Word validado en su carpeta definitiva
  
  stopifnot(
    
    file.copy(
      
      archivo_generado,
      
      archivo_word,
      
      overwrite = TRUE
    ),
    
    file.exists(archivo_word),
    
    file.info(archivo_word)$size > 0
  )
  
  tiempo_min <- as.numeric(
    
    difftime(
      
      Sys.time(),
      
      inicio,
      
      units = "mins"
    )
  )
  
  data.frame(
    
    Proyecto = proyecto,
    
    Archivo_Word = archivo_word,
    
    Word_generado = TRUE,
    
    Tamano_MB = round(
      
      file.info(archivo_word)$size / 1024^2,
      
      2
    ),
    
    Apartados = sum(apartados_presentes),
    
    Tablas = tablas_incorporadas,
    
    Figuras = imagenes_incorporadas,
    
    Informe_independiente = informe_independiente,
    
    Tiempo_min = round(tiempo_min, 2),
    
    Error = NA_character_,
    
    stringsAsFactors = FALSE
  )
}


# ------------------------------------------------------------
# 12.7.11.2. Generación de ambos informes Word
# ------------------------------------------------------------

inicio_generacion_informes_generales <- Sys.time()


control_informes_generales_word <- do.call(
  
  rbind,
  
  lapply(
    
    proyectos_informes,
    
    function(proyecto) {
      
      tryCatch(
        
        generar_informe_general_word(proyecto),
        
        error = function(e) {
          
          message(
            
            "Error en ",
            
            proyecto,
            
            ": ",
            
            conditionMessage(e)
          )
          
          data.frame(
            
            Proyecto = proyecto,
            
            Archivo_Word = NA_character_,
            
            Word_generado = FALSE,
            
            Tamano_MB = NA_real_,
            
            Apartados = NA_integer_,
            
            Tablas = NA_integer_,
            
            Figuras = NA_integer_,
            
            Informe_independiente = FALSE,
            
            Tiempo_min = NA_real_,
            
            Error = conditionMessage(e),
            
            stringsAsFactors = FALSE
          )
        }
      )
    }
  )
)


rownames(control_informes_generales_word) <- NULL


# ------------------------------------------------------------
# 12.7.11.3. Exportación del control documental
# ------------------------------------------------------------

for (proyecto in proyectos_informes) {
  
  tabla_control <- control_informes_generales_word[
    
    control_informes_generales_word$Proyecto == proyecto,
    
    ,
    
    drop = FALSE
  ]
  
  write.csv(
    
    tabla_control,
    
    file = file.path(
      
      carpetas_informes[[proyecto]][["tablas"]],
      
      "control_informe_general_word.csv"
    ),
    
    row.names = FALSE,
    
    fileEncoding = "UTF-8"
  )
}


# ------------------------------------------------------------
# 12.7.11.4. Control final
# ------------------------------------------------------------

print(
  
  control_informes_generales_word[
    
    ,
    
    c(
      
      "Proyecto",
      
      "Word_generado",
      
      "Tamano_MB",
      
      "Apartados",
      
      "Tablas",
      
      "Figuras",
      
      "Informe_independiente",
      
      "Tiempo_min",
      
      "Error"
    )
  ],
  
  row.names = FALSE
)


tiempo_total_informes_generales <- as.numeric(
  
  difftime(
    
    Sys.time(),
    
    inicio_generacion_informes_generales,
    
    units = "mins"
  )
)


cat(
  
  "\n============================================\n",
  
  " GENERACIÓN DE INFORMES GENERALES WORD\n",
  
  "============================================\n",
  
  "Proyectos: ",
  
  length(proyectos_informes), "\n",
  
  "Informes Word generados: ",
  
  sum(control_informes_generales_word$Word_generado), "\n",
  
  "Tablas incorporadas: ",
  
  sum(
    
    control_informes_generales_word$Tablas,
    
    na.rm = TRUE
    
  ), "\n",
  
  "Figuras incorporadas: ",
  
  sum(
    
    control_informes_generales_word$Figuras,
    
    na.rm = TRUE
    
  ), "\n",
  
  "Informes independientes: ",
  
  sum(
    
    control_informes_generales_word$Informe_independiente
    
  ), "\n",
  
  "Errores: ",
  
  sum(!control_informes_generales_word$Word_generado),
  
  "\n",
  
  "Tiempo total (min): ",
  
  round(tiempo_total_informes_generales, 2), "\n",
  
  "============================================\n",
  
  sep = ""
)


if (all(control_informes_generales_word$Word_generado)) {
  
  cat("\nDocumentos Word disponibles:\n\n")
  
  cat(
    
    control_informes_generales_word$Archivo_Word,
    
    sep = "\n"
  )
  
  cat(
    
    "\n\nPendiente: revisión visual y actualización del índice.\n",
    
    "La conversión a PDF se realizará después de la revisión.\n",
    
    sep = ""
  )
  
} else {
  
  cat("\nIncidencias durante la generación:\n\n")
  
  print(
    
    control_informes_generales_word[
      
      !control_informes_generales_word$Word_generado,
      
      c("Proyecto", "Error"),
      
      drop = FALSE
    ],
    
    row.names = FALSE
  )
}


stopifnot(
  
  nrow(control_informes_generales_word) == 2L,
  
  all(control_informes_generales_word$Word_generado),
  
  all(control_informes_generales_word$Tablas == 27L),
  
  all(control_informes_generales_word$Figuras == 18L),
  
  all(control_informes_generales_word$Apartados == 17L),
  
  all(control_informes_generales_word$Informe_independiente)
)
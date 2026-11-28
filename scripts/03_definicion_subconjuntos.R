# ============================================================
# 03. DEFINICIÓN DE SUBCONJUNTOS POR PROYECTO
# ============================================================

# Identificación de propietarios por proyecto

propietarios_proyectos <- list(
  PROSUELO = c(
    "ArM", "MA", "AB", "JV", "RA", "JH", "PO"
  ),
  FIGURA = c(
    "FMG", "FLF", "FUN", "FFG", "FJAO",
    "FSO", "FAO", "FAOT", "FRM"
  )
)

# Comprobación de identificadores

lapply(
  propietarios_proyectos,
  function(ids) setdiff(ids, unique(soil$Owner_id))
)

# Creación de los subconjuntos de metadatos de suelo

soil_proyectos <- lapply(
  propietarios_proyectos,
  function(ids) {
    soil[soil$Owner_id %in% ids, , drop = FALSE]
  }
)

# Comprobación de las dimensiones

lapply(soil_proyectos, dim)

# Caracterización de la estructura de muestreo por proyecto

estructura_proyectos <- lapply(
  soil_proyectos,
  function(datos) {
    list(
      muestras = nrow(datos),
      propietarios = length(unique(datos$Owner_id)),
      invernaderos = length(unique(datos$Greenhouse_id)),
      muestras_por_propietario = table(datos$Owner_id),
      muestras_por_invernadero = table(datos$Greenhouse_id)
    )
  }
)

estructura_proyectos

# Identificadores normalizados de muestras por proyecto

ids_proyectos <- lapply(
  soil_proyectos,
  function(datos) {
    sub("-16S$", "", datos$Code)
  }
)

# Comprobación del número de identificadores

lengths(ids_proyectos)

# Comprobación de identificadores duplicados

lapply(ids_proyectos, anyDuplicated)

# Comprobación de solapamiento entre proyectos

intersect(
  ids_proyectos$PROSUELO,
  ids_proyectos$FIGURA
)
# Selección de las tablas de ASV bacterianas por proyecto

asv_16s_proyectos <- lapply(
  ids_proyectos,
  function(ids) {
    
    stopifnot(
      all(ids %in% colnames(asv_16s_soil_filtrado))
    )
    
    asv_16s_soil_filtrado[, ids, drop = FALSE]
  }
)

# Comprobación de las dimensiones

lapply(asv_16s_proyectos, dim)

# Selección de las tablas de ASV fúngicas por proyecto

asv_its_proyectos <- lapply(
  ids_proyectos,
  function(ids) {
    
    stopifnot(
      all(ids %in% colnames(asv_its_soil_filtrado))
    )
    
    asv_its_soil_filtrado[, ids, drop = FALSE]
  }
)

# Comprobación de las dimensiones

lapply(asv_its_proyectos, dim)

# Eliminación de ASV ausentes en cada proyecto

asv_16s_proyectos_filtrado <- lapply(
  asv_16s_proyectos,
  function(tabla) {
    tabla[rowSums(tabla) > 0, , drop = FALSE]
  }
)

asv_its_proyectos_filtrado <- lapply(
  asv_its_proyectos,
  function(tabla) {
    tabla[rowSums(tabla) > 0, , drop = FALSE]
  }
)

# Comprobación de las dimensiones finales

lapply(asv_16s_proyectos_filtrado, dim)

lapply(asv_its_proyectos_filtrado, dim)

# Verificación de la conservación de lecturas tras el filtrado

list(
  "16S" = mapply(
    function(original, filtrada) {
      identical(colSums(original), colSums(filtrada))
    },
    asv_16s_proyectos,
    asv_16s_proyectos_filtrado
  ),
  "ITS" = mapply(
    function(original, filtrada) {
      identical(colSums(original), colSums(filtrada))
    },
    asv_its_proyectos,
    asv_its_proyectos_filtrado
  )
)

# Selección de los datos de diversidad alfa por proyecto

datos_alfa_proyectos <- lapply(
  ids_proyectos,
  function(ids) {
    
    posiciones <- match(
      ids,
      sub("-16S$", "", datos_alfa$Code)
    )
    
    stopifnot(!anyNA(posiciones))
    
    datos_alfa[posiciones, , drop = FALSE]
  }
)

# Comprobación de las dimensiones

lapply(datos_alfa_proyectos, dim)

# Verificación de la correspondencia entre objetos por proyecto

verificacion_proyectos <- lapply(
  names(ids_proyectos),
  function(proyecto) {
    
    ids <- ids_proyectos[[proyecto]]
    
    c(
      metadatos = identical(
        ids,
        sub("-16S$", "", soil_proyectos[[proyecto]]$Code)
      ),
      ASV_16S = identical(
        ids,
        colnames(asv_16s_proyectos_filtrado[[proyecto]])
      ),
      ASV_ITS = identical(
        ids,
        colnames(asv_its_proyectos_filtrado[[proyecto]])
      ),
      diversidad_alfa = identical(
        ids,
        sub("-16S$", "", datos_alfa_proyectos[[proyecto]]$Code)
      )
    )
  }
)

names(verificacion_proyectos) <- names(ids_proyectos)

verificacion_proyectos

# Integración de los datos de cada proyecto

datos_proyectos <- setNames(
  lapply(
    names(ids_proyectos),
    function(proyecto) {
      list(
        propietarios = propietarios_proyectos[[proyecto]],
        ids = ids_proyectos[[proyecto]],
        metadatos = soil_proyectos[[proyecto]],
        estructura = estructura_proyectos[[proyecto]],
        asv_16s = asv_16s_proyectos_filtrado[[proyecto]],
        asv_its = asv_its_proyectos_filtrado[[proyecto]],
        diversidad_alfa = datos_alfa_proyectos[[proyecto]]
      )
    }
  ),
  names(ids_proyectos)
)

# Comprobación de la estructura

lapply(datos_proyectos, names)

# Creación de carpetas de resultados por proyecto

carpetas_proyectos <- setNames(
  file.path("results", names(datos_proyectos)),
  names(datos_proyectos)
)

for (carpeta in carpetas_proyectos) {
  
  dir.create(
    carpeta,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  dir.create(
    file.path(carpeta, "figures"),
    recursive = TRUE,
    showWarnings = FALSE
  )
}

# Comprobación de las carpetas creadas

lapply(
  carpetas_proyectos,
  function(carpeta) {
    c(
      resultados = dir.exists(carpeta),
      figuras = dir.exists(file.path(carpeta, "figures"))
    )
  }
)

# Tabla resumen de caracterización de los proyectos

resumen_proyectos <- do.call(
  rbind,
  lapply(
    names(datos_proyectos),
    function(proyecto) {
      
      datos <- datos_proyectos[[proyecto]]
      
      data.frame(
        Proyecto = proyecto,
        Muestras = nrow(datos$metadatos),
        Propietarios = length(unique(datos$metadatos$Owner_id)),
        Invernaderos = length(unique(datos$metadatos$Greenhouse_id)),
        ASV_16S = nrow(datos$asv_16s),
        ASV_ITS = nrow(datos$asv_its),
        Lecturas_16S = sum(datos$asv_16s),
        Lecturas_ITS = sum(datos$asv_its)
      )
    }
  )
)

resumen_proyectos

# Exportación de la caracterización general de los proyectos

write.csv(
  resumen_proyectos,
  file = "results/resumen_proyectos.csv",
  row.names = FALSE
)

# Exportación individual por proyecto

for (proyecto in names(datos_proyectos)) {
  
  write.csv(
    resumen_proyectos[
      resumen_proyectos$Proyecto == proyecto, ,
      drop = FALSE
    ],
    file = file.path(
      carpetas_proyectos[[proyecto]],
      "resumen_caracterizacion.csv"
    ),
    row.names = FALSE
  )
}

# Comprobación de los archivos exportados

file.exists(
  c(
    "results/resumen_proyectos.csv",
    "results/PROSUELO/resumen_caracterizacion.csv",
    "results/FIGURA/resumen_caracterizacion.csv"
  )
)

# Exportación de las tablas de diversidad alfa por proyecto

for (proyecto in names(datos_proyectos)) {
  
  write.csv(
    datos_proyectos[[proyecto]]$diversidad_alfa,
    file = file.path(
      carpetas_proyectos[[proyecto]],
      "diversidad_alfa_suelo.csv"
    ),
    row.names = FALSE
  )
}

# Comprobación de los archivos exportados

file.exists(
  c(
    "results/PROSUELO/diversidad_alfa_suelo.csv",
    "results/FIGURA/diversidad_alfa_suelo.csv"
  )
)
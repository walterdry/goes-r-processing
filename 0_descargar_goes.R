#############################################################################
# Descarga de datos GOES 16, 17, 18 y 19 (VERSIÓN 2.0)
# Actualizado: 2026
# Autor: Walter Bardales
# mail: bardaleswa@gmail.com
#############################################################################

# Librerias
library(aws.s3)
library(lubridate)
library(stringr)

# Directorio
setwd("F:/RRQPEF/pb")

# Secuencias de fechas para bajar historicos
fecha_inicio <- as.POSIXct("2025-12-11 00:00:00", tz="UTC")
fecha_fin    <- as.POSIXct("2025-12-16 23:00:00", tz="UTC")

# Secuencia cada hora
fechas <- seq(fecha_inicio, fecha_fin, by = "1 hour")

# =====================================
# FILTRAR HORAS CON SOL EN GUATEMALA para banda C02
# =====================================
#fechas <- fechas[hour(fechas) >= 12 & hour(fechas) <= 23]
fechas

# Productos "ABI-L2-CMIPF", "ABI-L2-RRQPEF" "GLM-L2-LCFA"
producto <-"ABI-L2-CMIPF"

# Goes disponibles; "noaa-goes16", "noaa-goes17", "noaa-goes18", "noaa-goes19"
bucket <- "noaa-goes19"


# Banda para descargar ("C13")
bandas <- c("C08","C13")
# ==============================
# LOOP PRINCIPAL
# ==============================

for(i in 5:length(fechas)){
  
  # Establecer fecha
  fecha <- fechas[i]

    # establecer hora UTC (de 00 a 23) 
  hora <- format(fecha, "%H")
  
  # Establecer parametros
  anio <- year(fecha) 
  julianday <- yday(fecha) 

  
  # Descargar productos de bandas, lluvia o rayos
  paths_base <- list(
    "ABI-L2-CMIPF" = "ABI-L2-CMIPF",
    "ABI-L2-RRQPEF" = "ABI-L2-RRQPEF",
    "GLM-L2-LCFA"  = "GLM-L2-LCFA"
  )
  
  if(!producto %in% names(paths_base)){
    stop("Producto no válido")
  }
  
  path <- sprintf("%s/%04d/%03d/%s/",
                  paths_base[[producto]],
                  anio, julianday, hora)
  
  
  
  # Listar archivos en el bucket publico
  files <- files <- tryCatch({
    get_bucket_df(
      bucket = bucket,
      prefix = path,
      max = 100,
      region = "us-east-1"
    )
  }, error = function(e) {
    message(paste("Error al listar:", e$message))
    return(NULL)
  })
  
  if (is.null(files) || nrow(files) == 0) {
    message(paste0("No hay archivos para ", path))
    next  # pasa al siguiente 'i'
  }
  
  # Filtro por bandas
  files <- files[grepl(paste(bandas, collapse="|"), files$Key), ]
  print(files$Key)
  
  # Solo descarga si hay claves
  lapply(files$Key, function(x) {
    go_url <- sprintf("https://%s.s3.amazonaws.com/%s", bucket, x)
    destino <- basename(x)
    
    if (file.exists(destino)) {
      print(paste0("Existe file: ", destino))
    } else {
      download.file(go_url, destino, method = "curl")
    }
  })
  
}

#############################################################################
# PROCESAMIENTO Y VISUALIZACIÓN GOES (VERSIÓN MODERNA)
# Actualizado: 2026
# Autor original: Dante Castro et al.
# Adaptado y optimizado: Walter Bardales
#############################################################################

# =========================
# LIBRERÍAS
# =========================
library(terra)
library(ncdf4)
library(sf)
library(RColorBrewer)
library(fields)
library(png)

# =========================
# DIRECTORIO DE TRABAJO
# =========================

setwd("F:/RRQPEF/pb/C13")


# =========================
# FUNCIONES ORIGINALES
# =========================
#-----------------------------
ruta_base <- "F:/Recuperacion Orden 10412/Documents/Goes_R/goes-r-processing"

# Funciones
source(file.path(ruta_base, "functions", "aux_funcs.r"))
source(file.path(ruta_base, "functions", "goes_func.r"))
source(file.path(ruta_base, "functions", "goes_graphs.r"))

# Logo
logo <- readPNG(file.path(ruta_base, "logo", "Logo.png"))


# Listar archivos
archivos <- list.files(pattern = ".nc")
archivos
# =========================
# SHAPEFILES (MODERNO)
# =========================

# Cargar shapes (ajusta rutas)
shp1 <- st_read("F:/GIS DataBase/Shape_WGS84/departamentos.shp", quiet=TRUE)
shp2 <- st_read("F:/GIS DataBase/Shape_WGS84/Centro_America.shp", quiet=TRUE)

# Unir
shp <- dplyr::bind_rows(shp1, shp2)

# Reproyectar a WGS84
shp <- st_transform(shp, 4326)

# =========================
# PARÁMETROS DE CORTE
# =========================

corte <- c(-93, -87.5, 13, 18.5)

# =========================
# LOOP PRINCIPAL
# =========================
i=1
for (i in 1:length(archivos)){
  
  inp <- archivos[i]
  
  cat("Procesando:", inp, "\n")
  
  # =====================
  # PROCESAMIENTO
  # =====================
  r_crop <- g16_corte_moderno(inp, corte)


  # Convertir a matriz
  # 1 invertir filas (norte-sur)
  r_crop2 <- flip(r_crop, direction = "vertical")
  
  # 2 pasar a matriz
  dat <- t(as.matrix(r_crop2, wide = TRUE))
  
  # Coordenadas
  lon <- xFromCol(r_crop2, 1:ncol(r_crop2))
  lat <- rev(yFromRow(r_crop2, 1:nrow(r_crop2)))

  # =====================
  # BANDA
  # =====================
  
  bnd <- as.integer(substr(inp, 20, 21))

  # Aplicar escala física
  dat <- fact(dat, bnd)

  # =====================
  # NOMBRE SALIDA
  # =====================

  fig <- paste0(
    "F:/RRQPEF/imagenes/",
    "Band", substr(inp,20,21), "_",
    format(as.Date(substr(inp,28,34),"%Y%j"),"%Y%m%d"),
    substr(inp,35,36), substr(inp,37,38), ".png"
  )
  
  # =====================
  # GRAFICAR
  # =====================
  
  png(fig, width = (741*3), height = (638*3), res = 300)
  
  g16.graph(inp, dat, lon, lat, bnd, shp, g=logo)
  
  dev.off()
 
  
}

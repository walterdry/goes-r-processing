#Funciones para el corte de l

g16_corte_moderno <- function(input, corte){
  
  # Leer NetCDF (subdataset automático)
  r <- rast(input)
  
  # Seleccionar banda principal (CMI normalmente es la 1)
  r <- r[[1]]
  
  # Reproyectar a lat/lon
  r_ll <- project(r, "EPSG:4326")
  
  # Recortar
  r_crop <- crop(r_ll, ext(corte))
  
  return(r_crop)
}

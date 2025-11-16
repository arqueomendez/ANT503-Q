# Cargar las librerías necesarias
library(sf)
library(terra)
library(ggplot2)
library(ggspatial)
library(elevatr)

# 1. Configurar el directorio de trabajo
setwd("C:/Users/Victor/Desktop/R")
getwd()  # Confirmar que el directorio está configurado correctamente

# 2. Leer datos vectoriales desde un archivo GeoPackage
archivo_puntos <- "pts.gpkg"
puntos <- st_read(archivo_puntos, quiet = TRUE)

# 3. Verificar y transformar CRS de los puntos a WGS84 UTM 19S (EPSG:32719)
crs_objetivo <- 32719
if (st_crs(puntos)$epsg != crs_objetivo) {
  puntos <- st_transform(puntos, crs = crs_objetivo)
}

# 4. Crear un buffer de 5 metros alrededor de los puntos
buffer_puntos <- st_buffer(puntos, dist = 5)

# 5. Transformar el buffer a WGS84 (EPSG:4326) y obtener los centroides
buffer_wgs84 <- st_transform(buffer_puntos, crs = 4326)
centroides <- st_centroid(buffer_wgs84)

# 6. Descargar datos de elevación para los centroides usando elevatr
elevacion <- get_elev_raster(locations = centroides,
                             z = 10, # Nivel de zoom para mayor resolución
                             prj = "+proj=longlat +datum=WGS84")

# 7. Convertir los datos de elevación a un objeto raster de terra
elevacion_rast <- rast(elevacion)

# 8. Reproyectar la capa de elevación a WGS84 UTM 19S
elevacion_utm <- project(elevacion_rast, crs("EPSG:32719"))

# 9. Recortar los datos de elevación al área del buffer
elevacion_recortada <- crop(elevacion_utm, ext(vect(buffer_puntos)))

# 10. Convertir el raster de elevación a un data frame para ggplot
df_alturas <- as.data.frame(elevacion_recortada, xy = TRUE, na.rm = TRUE)
colnames(df_alturas) <- c("x", "y", "elevacion")

# 11. Crear el mapa usando ggplot2 y ggspatial
mapa <- ggplot() +
  # Agregar la capa raster de elevación
  geom_raster(data = df_alturas, aes(x = x, y = y, fill = elevacion)) +
  scale_fill_viridis_c(name = "Altura (m)") +
  # Agregar el buffer de los puntos
  geom_sf(data = buffer_puntos, fill = "blue", alpha = 0.3, color = "darkblue") +
  # Agregar los puntos originales
  geom_sf(data = puntos, color = "red", size = 2) +
  # Personalizar el diseño del mapa
  theme_minimal() +
  labs(title = "Mapa con Buffer y Capa de Alturas",
       x = "Longitud",
       y = "Latitud") +
  annotation_scale(location = "bl", width_hint = 0.5) +
  annotation_north_arrow(location = "tl", which_north = "true",
                         style = north_arrow_fancy_orienteering())

# 12. Mostrar el mapa
print(mapa)

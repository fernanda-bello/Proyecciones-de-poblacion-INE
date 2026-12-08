
# ==============================================================================
# MAPA DE LAS 16 REGIONES DE CHILE EN FORMATO GEOJSON
# Autora: Fernanda Bello
#
# Que hace este script:
#   1. Toma el mapa de comunas del paquete chilemapas (346 comunas, codigos
#      oficiales SUBDERE).
#   2. "Disuelve" (une) las comunas de cada region para obtener 16 poligonos.
#   3. Verifica que los codigos de region calcen con los datos del INE.
#   4. Exporta el mapa como GeoJSON para usarlo en la pagina web.
#
# Fuente del mapa: paquete chilemapas (Vargas et al.), basado en informacion
# oficial de SUBDERE. Mapas con topologia simplificada: sirven para
# visualizacion, no para mediciones geodesicas precisas.
# ==============================================================================

# 1. PAQUETES --------------------------------------------------------------

install.packages("sf")
install.packages("chilemapas")
library(sf)          # "simple features": trabajar con datos geograficos
library(dplyr)
library(chilemapas)


# 2. CARGAR EL MAPA DE COMUNAS ---------------------------------------------
# mapa_comunas es una tabla donde cada fila es una comuna y la columna
# "geometry" guarda su poligono (la forma de la comuna).
comunas <- mapa_comunas %>%
  st_as_sf()          # convierte la tabla en un objeto geografico (sf)

comunas %>% count(codigo_region)   # deberian aparecer 16 regiones (01 a 16)


# 3. UNIR LAS COMUNAS EN REGIONES ------------------------------------------
# group_by + summarise funcionan igual que con datos normales, pero con un
# objeto sf ademas UNEN los poligonos: las comunas de cada region se
# fusionan en un solo poligono.
# sf_use_s2(FALSE): usa geometria plana para la union; evita errores con
# poligonos que tienen pequenas imperfecciones.
sf_use_s2(FALSE)

regiones_mapa <- comunas %>%
  group_by(codigo_region) %>%
  summarise(.groups = "drop")

nrow(regiones_mapa)   # deberia dar 16
plot(st_geometry(regiones_mapa))   # vista rapida del mapa en RStudio


# 4. VALIDACION: los codigos deben calzar con los datos del INE ------------
# Esta union es la que despues hara la pagina web, asi que tiene que
# funcionar aqui primero.
poblacion <- read.csv("datos/poblacion_regional.csv",
                      colClasses = c(CODIGO_REGION = "character"))

codigos_mapa <- sort(unique(regiones_mapa$codigo_region))
codigos_ine  <- sort(unique(poblacion$CODIGO_REGION))

identical(codigos_mapa, codigos_ine)   # deberia dar TRUE
setdiff(codigos_mapa, codigos_ine)     # codigos en el mapa que no estan en el INE (vacio)
setdiff(codigos_ine, codigos_mapa)     # codigos del INE que no estan en el mapa (vacio)


# 5. EXPORTAR ------------------------------------------------------------------
# Las paginas web (y Leaflet) esperan coordenadas en el sistema WGS84
# (EPSG:4326), el mismo de los GPS. El mapa original viene en SIRGAS 2000
# (EPSG:4674), asi que se transforma antes de exportar.
regiones_mapa <- st_transform(regiones_mapa, 4326)

st_write(regiones_mapa, "datos/regiones.geojson",
         delete_dsn = TRUE)   # delete_dsn: sobrescribe si el archivo ya existe












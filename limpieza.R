# Limpieza de datos: Proyecciones de población INE base 2024, nivel regional
# Autora: Fernanda Bello

library(readxl)
library(dplyr)

# 1. Leer los datos
datos <- read_excel(
  "datos_originales/estimaciones-y-proyecciones-de-población-2002-2050_base-2024_nivel_regional_base-de-datos.xlsx",
  col_types = c("text", "text", "text", "text", "numeric", "numeric"))

# 2. Explorar
glimpse(datos)
datos  %>%  count(SEXO)
datos %>%  count(FECHA) |> head(6)
datos %>%  count(CODIGO_REGION, TERRITORIO)

# 3. Limpiar: población total por región y año
regiones <- datos %>%
  filter(SEXO == "T",
         substr(FECHA, 1, 5) == "30/06",
         CODIGO_REGION != "00") %>%
  mutate(anio = as.integer(substr(FECHA, 7, 10))) %>%
  group_by(CODIGO_REGION, TERRITORIO, anio) %>%
  summarise(poblacion = sum(POBLACION), .groups = "drop")

# Total pais, con la misma logica (sirve para validar y para la pagina)
nacional <- datos %>%
  filter(SEXO == "T",
         substr(FECHA, 1, 5) == "30/06",
         CODIGO_REGION == "00") %>%
  mutate(anio = as.integer(substr(FECHA, 7, 10))) %>%
  group_by(anio) %>%
  summarise(poblacion = sum(POBLACION), .groups = "drop")

# 4. Exportar
dir.create("datos", showWarnings = FALSE)

write.csv(regiones, "datos/poblacion_regional.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(nacional, "datos/poblacion_nacional.csv",
          row.names = FALSE, fileEncoding = "UTF-8")

# ==============================================================================
# POBLACION POR REGION, SEXO Y GRUPO DE EDAD - INE base 2024 (2002-2050)
# Ultima actualizacion: 9 de diciembre de 2026
# Autora: Fernanda Bello
#
# Que hace este script:
#   1. Lee la base regional de EEPP base 2024 del INE (la misma de limpieza.R).
#   2. Se queda con hombres y mujeres por separado (H y M, sin T) y con la
#      poblacion al 30 de junio.
#   3. Agrupa las edades simples (0 a 100+) en 21 grupos quinquenales
#      (0-4, 5-9, ..., 95-99, 100+), como en las piramides del INE.
#   4. Mantiene el total pais (codigo "00") para la opcion "Todo Chile".
#   5. Valida contra el informe de resultados del INE y exporta un CSV para
#      la pagina web.
#
# Fuente: INE (2026). Estimaciones y Proyecciones de Poblacion (EEPP) base
#         2024 nivel regional. Base de datos e Informe de resultados.
# ==============================================================================

# 1. PAQUETES --------------------------------------------------------------
library(readxl)
library(dplyr)


# 2. CARGAR LA BASE ---------------------------------------------------------
datos <- read_excel(
  "datos_originales/estimaciones-y-proyecciones-de-población-2002-2050_base-2024_nivel_regional_base-de-datos.xlsx",
  col_types = c("text", "text", "text", "text", "numeric", "numeric")
)


# 3. GRUPOS DE EDAD ----------------------------------------------------------
# cut() corta una variable numerica en tramos.
# - breaks: los limites de los tramos: 0, 5, 10, ..., 100 e infinito.
# - right = FALSE: el tramo incluye el limite izquierdo y no el derecho,
#   es decir [0, 5) = 0 a 4 anios, [5, 10) = 5 a 9 anios, ..., [100, Inf) = 100+.
cortes_edad    <- c(seq(0, 100, by = 5), Inf)
etiquetas_edad <- c(paste0(seq(0, 95, by = 5), "-", seq(4, 99, by = 5)), "100+")


# 4. DESAGREGAR: region (incluye Chile), anio, sexo y grupo de edad ---------
# Aqui NO se filtra el codigo "00": se conserva el total pais.
# Se usan H y M por separado (no T), porque la pagina mostrara a cada sexo.
sexo_edad <- datos %>%
  filter(SEXO %in% c("H", "M"),
         substr(FECHA, 1, 5) == "30/06") %>%
  mutate(anio       = as.integer(substr(FECHA, 7, 10)),
         grupo_edad = cut(EDAD, breaks = cortes_edad,
                          labels = etiquetas_edad, right = FALSE)) %>%
  group_by(CODIGO_REGION, anio, SEXO, grupo_edad) %>%
  summarise(poblacion = sum(POBLACION), .groups = "drop")

glimpse(sexo_edad)


# 5. VALIDACION ----------------------------------------------------------------
# 5.1 Numero de filas: 17 territorios x 49 anios x 2 sexos x 21 grupos = 34.986
nrow(sexo_edad)

# 5.2 Contraste con el Informe de resultados EEPP base 2024 nivel regional
# (INE, noviembre 2026): Total nacional p. 27 y Arica y Parinacota p. 28.
suma <- function(codigo, anio_x, condicion) {
  sexo_edad %>%
    filter(CODIGO_REGION == codigo, anio == anio_x, {{ condicion }}) %>%
    summarise(total = sum(poblacion)) %>%
    pull(total)
}

grupos_0_14  <- c("0-4", "5-9", "10-14")
grupos_65mas <- etiquetas_edad[14:21]   # 65-69 en adelante

validacion_sexo_edad <- tibble(
  dato = c("Chile 2026, 0 a 14 anios",
           "Chile 2026, 65 anios y mas",
           "Chile 2050, mujeres",
           "Arica y Parinacota 2026, hombres",
           "Arica y Parinacota 2026, 65 anios y mas"),
  oficial = c(3280170, 3034428, 10102647, 131809, 37582),
  calculado = c(
    suma("00", 2026, grupo_edad %in% grupos_0_14),
    suma("00", 2026, grupo_edad %in% grupos_65mas),
    suma("00", 2050, SEXO == "M"),
    suma("15", 2026, SEXO == "H"),
    suma("15", 2026, grupo_edad %in% grupos_65mas)
  )
) %>%
  mutate(coincide = oficial == calculado)

validacion_sexo_edad


# 6. EXPORTAR -----------------------------------------------------------------
write.csv(sexo_edad, "datos/poblacion_sexo_edad.csv",
          row.names = FALSE, fileEncoding = "UTF-8")

# Nota: si abres este CSV en Excel, puede convertir "5-9" o "10-14" en fechas.
# No lo guardes desde Excel: la pagina web lee el archivo tal como lo deja R.
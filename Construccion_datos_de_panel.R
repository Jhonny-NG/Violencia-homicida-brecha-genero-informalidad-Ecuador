
# ============================================================
# PROYECTO: CONSTRUCCION DE BASE DE DATOS DE PANEL
# HOMICIDIOS, POBLACION Y MERCADO LABORAL POR SEXO
# ECUADOR: 2021-2025
# ============================================================

# 0. CONFIGURACION INICIAL
# ============================================================

library(dplyr)
library(tidyr)
library(readr)
library(readxl)
library(stringr)
library(purrr)

options(scipen = 999)

# Directorios
ruta_originales <- "datos/originales"
ruta_procesados <- "datos/Datos_procesados"

if (!dir.exists(ruta_procesados)) {
  dir.create(ruta_procesados, recursive = TRUE)
}

# ============================================================
# 1. PROCESAMIENTO DE HOMICIDIOS
# ============================================================

base_homicidios <- readRDS(
  file.path(ruta_originales, "BASE_DE_MUERTES.rds")
)

homicidios_procesados <- base_homicidios %>%
  mutate(
    anio = as.integer(
      format(as.Date(fecha_infraccion), "%Y")
    ),
    codigo_provincia = str_pad(
      as.character(as.integer(codigo_provincia)),
      width = 2,
      side = "left",
      pad = "0"
    ),
    sexo = toupper(trimws(sexo))
  ) %>%
  filter(
    anio %in% 2021:2025,
    sexo %in% c("HOMBRE", "MUJER", "NO DETERMINADO")
  ) %>%
  count(
    codigo_provincia,
    anio,
    sexo,
    name = "homicidios"
  )

# Completar combinaciones sin homicidios

homicidios_provincia_anio <- expand_grid(
  codigo_provincia = sprintf("%02d", 1:24),
  anio = 2021:2025,
  sexo = c("HOMBRE", "MUJER", "NO DETERMINADO")
) %>%
  left_join(
    homicidios_procesados,
    by = c("codigo_provincia", "anio", "sexo")
  ) %>%
  mutate(
    homicidios = replace_na(homicidios, 0L)
  ) %>%
  pivot_wider(
    names_from = sexo,
    values_from = homicidios,
    names_prefix = "homicidios_",
    values_fill = 0
  ) %>%
  mutate(
    total_homicidios =
      homicidios_HOMBRE +
      homicidios_MUJER +
      homicidios_NO_DETERMINADO
  )

# ============================================================
# 2. PROCESAMIENTO DE POBLACION TOTAL
# ============================================================

poblacion_sexo_original <- read_excel(
  file.path(
    ruta_originales,
    "Tabulados_Estimacion_Proyeccion_v2.xlsx"
  ),
  col_names = FALSE
)

# Identificar totales provinciales

poblacion_sexo_provincia <- poblacion_sexo_original %>%
  filter(
    trimws(as.character(.data[["...4"]])) == "Total",
    !is.na(.data[["...3"]]),
    trimws(as.character(.data[["...3"]])) != "Total Nacional"
  ) %>%
  transmute(
    codigo_provincia = str_pad(
      as.character(as.integer(.data[["...2"]])),
      width = 2,
      side = "left",
      pad = "0"
    ),
    provincia = trimws(as.character(.data[["...3"]])),
    poblacion_hombres_2021 = as.numeric(.data[["...98"]]),
    poblacion_mujeres_2021 = as.numeric(.data[["...99"]]),
    poblacion_hombres_2022 = as.numeric(.data[["...101"]]),
    poblacion_mujeres_2022 = as.numeric(.data[["...102"]]),
    poblacion_hombres_2023 = as.numeric(.data[["...104"]]),
    poblacion_mujeres_2023 = as.numeric(.data[["...105"]]),
    poblacion_hombres_2024 = as.numeric(.data[["...107"]]),
    poblacion_mujeres_2024 = as.numeric(.data[["...108"]]),
    poblacion_hombres_2025 = as.numeric(.data[["...110"]]),
    poblacion_mujeres_2025 = as.numeric(.data[["...111"]])
  )

# Construir panel de población por sexo

poblacion_sexo_panel <- poblacion_sexo_provincia %>%
  pivot_longer(
    cols = starts_with("poblacion_"),
    names_to = c("sexo", "anio"),
    names_pattern = "poblacion_(hombres|mujeres)_(\\d{4})",
    values_to = "poblacion"
  ) %>%
  mutate(
    anio = as.integer(anio)
  ) %>%
  pivot_wider(
    names_from = sexo,
    values_from = poblacion,
    names_prefix = "poblacion_"
  ) %>%
  arrange(codigo_provincia, anio) %>%
  mutate(
    poblacion_total_sexo =
      poblacion_hombres + poblacion_mujeres
  )

# Construir población total

poblacion_panel <- poblacion_sexo_panel %>%
  transmute(
    codigo_provincia,
    provincia,
    anio,
    poblacion = poblacion_total_sexo
  )

# ============================================================
# 3. INTEGRACION DE POBLACION Y HOMICIDIOS
# ============================================================

panel_demografico <- poblacion_panel %>%
  left_join(
    homicidios_provincia_anio,
    by = c("codigo_provincia", "anio")
  ) %>%
  left_join(
    poblacion_sexo_panel %>%
      select(
        codigo_provincia,
        anio,
        poblacion_hombres,
        poblacion_mujeres
      ),
    by = c("codigo_provincia", "anio")
  ) %>%
  mutate(
    across(
      c(
        homicidios_HOMBRE,
        homicidios_MUJER,
        homicidios_NO_DETERMINADO,
        total_homicidios
      ),
      ~ replace_na(.x, 0)
    )
  )

# Tasas de homicidios por cada 100.000 habitantes

panel_demografico <- panel_demografico %>%
  mutate(
    tasa_homicidios =
      total_homicidios / poblacion * 100000,
    
    tasa_homicidios_hombres =
      homicidios_HOMBRE / poblacion_hombres * 100000,
    
    tasa_homicidios_mujeres =
      homicidios_MUJER / poblacion_mujeres * 100000
  )

# ============================================================
# 4. PROCESAMIENTO DE ENEMDU 2021-2025
# ============================================================

# Clasificación utilizada:
# condact 1-6: ocupados
# condact 7-8: desempleados
# condact 9: inactivos
# condact 1-9: PET
#
# secemp 1: formales
# secemp 2: informales
# secemp 3: domésticos
# secemp 4: no clasificados

procesar_enemdu <- function(anio) {
  
  base <- readRDS(
    file.path(
      ruta_originales,
      paste0("Enemdu_", anio, ".rds")
    )
  )
  
  base %>%
    mutate(
      codigo_provincia = str_pad(
        as.character(as.integer(prov)),
        width = 2,
        side = "left",
        pad = "0"
      ),
      
      sexo = case_when(
        p02 == 1 ~ "Hombre",
        p02 == 2 ~ "Mujer",
        TRUE ~ NA_character_
      ),
      
      pet = as.numeric(condact %in% 1:9) * fexp,
      
      pea = as.numeric(condact %in% 1:8) * fexp,
      
      ocupados = as.numeric(condact %in% 1:6) * fexp,
      
      desempleados = as.numeric(condact %in% 7:8) * fexp,
      
      inactivos = as.numeric(condact == 9) * fexp,
      
      formales =
        as.numeric(condact %in% 1:6 & secemp == 1) * fexp,
      
      informales =
        as.numeric(condact %in% 1:6 & secemp == 2) * fexp,
      
      domesticos =
        as.numeric(condact %in% 1:6 & secemp == 3) * fexp,
      
      no_clasificados =
        as.numeric(condact %in% 1:6 & secemp == 4) * fexp
    ) %>%
    filter(
      !is.na(codigo_provincia),
      sexo %in% c("Hombre", "Mujer")
    ) %>%
    group_by(
      codigo_provincia,
      sexo
    ) %>%
    summarise(
      pet = sum(pet, na.rm = TRUE),
      pea = sum(pea, na.rm = TRUE),
      ocupados = sum(ocupados, na.rm = TRUE),
      desempleados = sum(desempleados, na.rm = TRUE),
      inactivos = sum(inactivos, na.rm = TRUE),
      formales = sum(formales, na.rm = TRUE),
      informales = sum(informales, na.rm = TRUE),
      domesticos = sum(domesticos, na.rm = TRUE),
      no_clasificados = sum(no_clasificados, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(anio = anio)
}

# Procesar los cinco años

indicadores_provincia_sexo <- map_dfr(
  2021:2025,
  procesar_enemdu
)

# ============================================================
# 5. CONSTRUIR PANEL LABORAL POR SEXO
# ============================================================

panel_laboral <- indicadores_provincia_sexo %>%
  pivot_wider(
    names_from = sexo,
    values_from = c(
      pet,
      pea,
      ocupados,
      desempleados,
      inactivos,
      formales,
      informales,
      domesticos,
      no_clasificados
    ),
    names_glue = "{.value}_{sexo}"
  ) %>%
  arrange(codigo_provincia, anio)

# ============================================================
# 6. INTEGRAR INDICADORES DEMOGRAFICOS Y LABORALES
# ============================================================

panel_final <- panel_demografico %>%
  left_join(
    panel_laboral,
    by = c("codigo_provincia", "anio")
  )

# ============================================================
# 7. CONSTRUIR TASAS LABORALES
# ============================================================

panel_final <- panel_final %>%
  mutate(
    
    # Tasa de empleo
    
    tasa_empleo_Hombre =
      ocupados_Hombre / pet_Hombre * 100,
    
    tasa_empleo_Mujer =
      ocupados_Mujer / pet_Mujer * 100,
    
    # Tasa de desempleo
    
    tasa_desempleo_Hombre =
      desempleados_Hombre / pea_Hombre * 100,
    
    tasa_desempleo_Mujer =
      desempleados_Mujer / pea_Mujer * 100,
    
    # Tasa de participación
    
    tasa_participacion_Hombre =
      pea_Hombre / pet_Hombre * 100,
    
    tasa_participacion_Mujer =
      pea_Mujer / pet_Mujer * 100,
    
    # Tasa de informalidad
    
    tasa_informalidad_Hombre =
      informales_Hombre / ocupados_Hombre * 100,
    
    tasa_informalidad_Mujer =
      informales_Mujer / ocupados_Mujer * 100,
    
    # Tasa de formalidad
    
    tasa_formalidad_Hombre =
      formales_Hombre / ocupados_Hombre * 100,
    
    tasa_formalidad_Mujer =
      formales_Mujer / ocupados_Mujer * 100
  )

# ============================================================
# 8. CONSTRUIR BRECHAS DE GENERO
# ============================================================

panel_final <- panel_final %>%
  mutate(
    
    # Mujeres menos hombres
    
    brecha_informalidad =
      tasa_informalidad_Mujer -
      tasa_informalidad_Hombre,
    
    # Hombres menos mujeres
    
    brecha_empleo =
      tasa_empleo_Hombre -
      tasa_empleo_Mujer,
    
    # Mujeres menos hombres
    
    brecha_desempleo =
      tasa_desempleo_Mujer -
      tasa_desempleo_Hombre,
    
    # Hombres menos mujeres
    
    brecha_participacion =
      tasa_participacion_Hombre -
      tasa_participacion_Mujer
  )

# ============================================================
# 9. PREPARAR BASE DEFINITIVA
# ============================================================

panel_definitivo <- panel_final %>%
  mutate(
    codigo_provincia = as.character(codigo_provincia),
    anio = as.integer(anio)
  ) %>%
  arrange(
    codigo_provincia,
    anio
  ) %>%
  select(
    codigo_provincia,
    provincia,
    anio,
    poblacion,
    homicidios_HOMBRE,
    homicidios_MUJER,
    homicidios_NO_DETERMINADO,
    total_homicidios,
    tasa_homicidios,
    tasa_homicidios_hombres,
    tasa_homicidios_mujeres,
    poblacion_hombres,
    poblacion_mujeres,
    pet_Hombre,
    pet_Mujer,
    pea_Hombre,
    pea_Mujer,
    ocupados_Hombre,
    ocupados_Mujer,
    desempleados_Hombre,
    desempleados_Mujer,
    inactivos_Hombre,
    inactivos_Mujer,
    formales_Hombre,
    formales_Mujer,
    informales_Hombre,
    informales_Mujer,
    domesticos_Hombre,
    domesticos_Mujer,
    no_clasificados_Hombre,
    no_clasificados_Mujer,
    tasa_empleo_Hombre,
    tasa_empleo_Mujer,
    tasa_desempleo_Hombre,
    tasa_desempleo_Mujer,
    tasa_participacion_Hombre,
    tasa_participacion_Mujer,
    tasa_informalidad_Hombre,
    tasa_informalidad_Mujer,
    tasa_formalidad_Hombre,
    tasa_formalidad_Mujer,
    brecha_informalidad,
    brecha_empleo,
    brecha_desempleo,
    brecha_participacion
  )

# ============================================================
# 10. VALIDACION ESTRUCTURAL
# ============================================================

cat("\nDIMENSIONES DEL PANEL:\n")
print(dim(panel_definitivo))

cat("\nPROVINCIAS:\n")
print(n_distinct(panel_definitivo$codigo_provincia))

cat("\nAÑOS:\n")
print(sort(unique(panel_definitivo$anio)))

cat("\nOBSERVACIONES POR AÑO:\n")
print(count(panel_definitivo, anio))

cat("\nVALORES FALTANTES:\n")
print(colSums(is.na(panel_definitivo)))

# Validación de duplicados

duplicados <- panel_definitivo %>%
  count(codigo_provincia, anio) %>%
  filter(n > 1)

# Validaciones definitivas

stopifnot(
  nrow(panel_definitivo) == 120,
  ncol(panel_definitivo) == 45,
  n_distinct(panel_definitivo$codigo_provincia) == 24,
  n_distinct(panel_definitivo$anio) == 5,
  all(sort(unique(panel_definitivo$anio)) == 2021:2025),
  nrow(duplicados) == 0,
  !anyNA(panel_definitivo),
  all(panel_definitivo$poblacion > 0),
  all(panel_definitivo$total_homicidios >= 0)
)

# ============================================================
# 11. VALIDACION MATEMATICA
# ============================================================

stopifnot(
  
  # Población por sexo
  
  all(
    panel_definitivo$poblacion ==
      panel_definitivo$poblacion_hombres +
      panel_definitivo$poblacion_mujeres
  ),
  
  # Homicidios
  
  all(
    panel_definitivo$total_homicidios ==
      panel_definitivo$homicidios_HOMBRE +
      panel_definitivo$homicidios_MUJER +
      panel_definitivo$homicidios_NO_DETERMINADO
  ),
  
  # PET = PEA + inactivos
  
  all(
    abs(
      panel_definitivo$pet_Hombre -
        panel_definitivo$pea_Hombre -
        panel_definitivo$inactivos_Hombre
    ) < 1e-6
  ),
  
  all(
    abs(
      panel_definitivo$pet_Mujer -
        panel_definitivo$pea_Mujer -
        panel_definitivo$inactivos_Mujer
    ) < 1e-6
  ),
  
  # Ocupados = formal + informal + doméstico + no clasificado
  
  all(
    abs(
      panel_definitivo$ocupados_Hombre -
        panel_definitivo$formales_Hombre -
        panel_definitivo$informales_Hombre -
        panel_definitivo$domesticos_Hombre -
        panel_definitivo$no_clasificados_Hombre
    ) < 1e-6
  ),
  
  all(
    abs(
      panel_definitivo$ocupados_Mujer -
        panel_definitivo$formales_Mujer -
        panel_definitivo$informales_Mujer -
        panel_definitivo$domesticos_Mujer -
        panel_definitivo$no_clasificados_Mujer
    ) < 1e-6
  )
)

# Validar tasas laborales

variables_tasas <- c(
  "tasa_empleo_Hombre",
  "tasa_empleo_Mujer",
  "tasa_desempleo_Hombre",
  "tasa_desempleo_Mujer",
  "tasa_participacion_Hombre",
  "tasa_participacion_Mujer",
  "tasa_informalidad_Hombre",
  "tasa_informalidad_Mujer",
  "tasa_formalidad_Hombre",
  "tasa_formalidad_Mujer"
)

stopifnot(
  all(
    unlist(panel_definitivo[variables_tasas]) >= 0
  ),
  all(
    unlist(panel_definitivo[variables_tasas]) <= 100
  )
)

cat("\nPANEL VALIDADO MATEMATICAMENTE.\n")

# ============================================================
# 12. GUARDAR BASE DEFINITIVA
# ============================================================

write.csv(
  panel_definitivo,
  file.path(ruta_procesados, "panel_final.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

saveRDS(
  panel_definitivo,
  file.path(ruta_procesados, "panel_final.rds")
)

# ============================================================
# 13. COMPROBAR ARCHIVOS GUARDADOS
# ============================================================

panel_csv <- read.csv(
  file.path(ruta_procesados, "panel_final.csv"),
  fileEncoding = "UTF-8"
)

panel_rds <- readRDS(
  file.path(ruta_procesados, "panel_final.rds")
)

stopifnot(
  identical(dim(panel_csv), c(120L, 45L)),
  identical(dim(panel_rds), c(120L, 45L)),
  isTRUE(all.equal(
    as.data.frame(panel_rds),
    as.data.frame(panel_definitivo),
    check.attributes = FALSE
  )),
  identical(panel_rds, panel_definitivo)
)

# ============================================================
# 14. RESULTADO FINAL
# ============================================================

cat("\n============================================\n")
cat("CONSTRUCCION DEL PANEL FINAL COMPLETADA\n")
cat("============================================\n")

cat("Observaciones:", nrow(panel_definitivo), "\n")
cat("Variables:", ncol(panel_definitivo), "\n")

cat(
  "Provincias:",
  n_distinct(panel_definitivo$codigo_provincia),
  "\n"
)

cat(
  "Años:",
  min(panel_definitivo$anio),
  "-",
  max(panel_definitivo$anio),
  "\n"
)

cat("\nARCHIVOS GENERADOS:\n")

print(
  list.files(
    ruta_procesados,
    full.names = TRUE
  )
)

cat("\nBASE CSV Y RDS GUARDADAS Y VERIFICADAS.\n")
cat("============================================\n")

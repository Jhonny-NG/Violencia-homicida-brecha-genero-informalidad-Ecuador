
install.packages("readr")

library(readr)

# Guárdalo optimizado en formato RDS dentro de la carpeta de datos
saveRDS(Enemdu_2016, file = "datos/originales/Enemdu_2016.rds")

# Guárdalo optimizado en formato RDS dentro de la carpeta de datos
saveRDS(Enemdu_2017, file = "datos/originales/Enemdu_2017.rds")

# Guárdalo optimizado en formato RDS dentro de la carpeta de datos
saveRDS(Enemdu_2018, file = "datos/originales/Enemdu_2018.rds")

# Guárdalo optimizado en formato RDS dentro de la carpeta de datos
saveRDS(Enemdu_2019, file = "datos/originales/Enemdu_2019.rds")

# Guárdalo optimizado en formato RDS dentro de la carpeta de datos
saveRDS(Enemdu_2020, file = "datos/originales/Enemdu_2020.rds")

# Guárdalo optimizado en formato RDS dentro de la carpeta de datos
saveRDS(Enemdu_2021, file = "datos/originales/Enemdu_2021.rds")

# Guárdalo optimizado en formato RDS dentro de la carpeta de datos
saveRDS(Enemdu_2022, file = "datos/originales/Enemdu_2022.rds")

# Guárdalo optimizado en formato RDS dentro de la carpeta de datos
saveRDS(Enemdu_2023, file = "datos/originales/Enemdu_2023.rds")

# Guárdalo optimizado en formato RDS dentro de la carpeta de datos
saveRDS(Enemdu_2024, file = "datos/originales/Enemdu_2024.rds")

# Guárdalo optimizado en formato RDS dentro de la carpeta de datos
saveRDS(Enemdu_2025, file = "datos/originales/Enemdu_2025.rds")

# Guárdalo optimizado en formato RDS dentro de la carpeta de datos
saveRDS(BASE_DE_MUERTES, file = "datos/originales/BASE_DE_MUERTES.rds")

#
#
#

# ==============================================================================
# 1. LIMPIEZA DE ENTORNO Y ARCHIVOS SOBRANTES (2016-2020 Y PANEL VIEJO)
# ==============================================================================
archivos_sobrantes <- c(
  "datos/originales/Enemdu_2016.rds",
  "datos/originales/Enemdu_2017.rds",
  "datos/originales/Enemdu_2018.rds",
  "datos/originales/Enemdu_2019.rds",
  "datos/originales/Enemdu_2020.rds",
  "datos/Datos_procesados/panel_prov_anio_2020_2025.rds"
)

archivos_existentes <- archivos_sobrantes[file.exists(archivos_sobrantes)]
if (length(archivos_existentes) > 0) {
  file.remove(archivos_existentes)
}

objetos_conservar <- c(
  "BASE_DE_MUERTES",
  "Enemdu_2021", "Enemdu_2022", "Enemdu_2023", "Enemdu_2024", "Enemdu_2025",
  "colapsar_enemdu_prov"
)
rm(list = setdiff(ls(), objetos_conservar))
gc()


# ==============================================================================
# 2. CONSTRUCCIÓN DEL PANEL BALANCEADO PROVINCIAL-ANUAL (2021-2025)
# ==============================================================================
library(dplyr)
library(purrr)
library(lubridate)
library(tidyr)

enemdus_21_25 <- list(
  "2021" = Enemdu_2021,
  "2022" = Enemdu_2022,
  "2023" = Enemdu_2023,
  "2024" = Enemdu_2024,
  "2025" = Enemdu_2025
)

# Verificar que cada año tenga 12 meses completos
for (yr in names(enemdus_21_25)) {
  meses <- sort(unique(substr(as.character(enemdus_21_25[[yr]]$periodo), 5, 6)))
  cat("Año", yr, "- meses (", length(meses), "):", paste(meses, collapse = ", "), "\n")
}

# Colapsar bases ENEMDU a nivel de provincia y año
panel_enemdu_21_25 <- imap_dfr(
  enemdus_21_25,
  ~ colapsar_enemdu_prov(.x, as.integer(.y), solo_dic = FALSE)
)

# Colapsar base de muertes a nivel de provincia y año (2021-2025)
panel_muertes_21_25 <- BASE_DE_MUERTES %>%
  mutate(
    anio = as.integer(year(as.Date(fecha_infraccion))),
    cod_prov = sprintf("%02d", as.integer(as.character(codigo_provincia))),
    tipo_clean = toupper(trimws(as.character(tipo_muerte))),
    sexo_clean = toupper(trimws(as.character(sexo)))
  ) %>%
  filter(
    anio >= 2021, anio <= 2025,
    tipo_clean %in% c("ASESINATO", "FEMICIDIO", "HOMICIDIO", "SICARIATO"),
    !is.na(cod_prov)
  ) %>%
  group_by(cod_prov, anio) %>%
  summarise(
    total_homicidios = n(),
    asesinatos = sum(tipo_clean == "ASESINATO", na.rm = TRUE),
    femicidios = sum(tipo_clean == "FEMICIDIO", na.rm = TRUE),
    homicidios_tipo = sum(tipo_clean == "HOMICIDIO", na.rm = TRUE),
    sicariatos = sum(tipo_clean == "SICARIATO", na.rm = TRUE),
    homicidios_mujeres = sum(sexo_clean == "MUJER", na.rm = TRUE),
    homicidios_hombres = sum(sexo_clean == "HOMBRE", na.rm = TRUE),
    .groups = "drop"
  )

# Unir ENEMDU y muertes en un panel balanceado (24 provincias x 5 años = 120 filas)
panel_21_25 <- panel_enemdu_21_25 %>%
  left_join(panel_muertes_21_25, by = c("cod_prov", "anio")) %>%
  mutate(
    across(
      c(total_homicidios, asesinatos, femicidios, homicidios_tipo, sicariatos,
        homicidios_mujeres, homicidios_hombres),
      ~ replace_na(.x, 0L)
    )
  ) %>%
  arrange(cod_prov, anio)


# ==============================================================================
# 3. VERIFICACIÓN Y GUARDADO DEL PANEL FINAL
# ==============================================================================
dir.create("datos/Datos_procesados", recursive = TRUE, showWarnings = FALSE)
saveRDS(panel_21_25, "datos/Datos_procesados/panel_prov_anio_2021_2025.rds")

cat("\nDimensiones del panel 2021-2025:", dim(panel_21_25), "\n")
print(table(panel_21_25$anio))
print(colSums(sapply(panel_21_25, function(x) is.na(x) | is.nan(x) | is.infinite(x))))
print(list.files("datos", recursive = TRUE, full.names = TRUE))
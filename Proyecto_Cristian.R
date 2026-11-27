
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


## 

install.packages(c("tidyverse", "haven", "plm"))

library(tidyverse)
library(haven)
library(plm)

# Revisar nombres clave en ENEMDU (probamos un par de años)
names(Enemdu_2016) %>% grep("prov|ciudad|p02|informal|fexp|condact|secemp", ., value = TRUE, ignore.case = TRUE)
names(Enemdu_2025) %>% grep("prov|ciudad|p02|informal|fexp|condact|secemp", ., value = TRUE, ignore.case = TRUE)

# Revisar columnas de BASE_DE_MUERTES
names(BASE_DE_MUERTES)

# Ver valores y etiquetas de informalidad / sector en 2016 y 2025
count(Enemdu_2016, Informal)
count(Enemdu_2016, Secemp)
count(Enemdu_2025, secemp)

# Buscar si en 2025 hay alguna variable parecida a informalidad o condición de actividad
grep("inf|cond|act|empleo|ocup", names(Enemdu_2025), value = TRUE, ignore.case = TRUE)

# Ver ejemplo de fecha_infraccion, codigo_provincia y sexo en BASE_DE_MUERTES
head(BASE_DE_MUERTES$fecha_infraccion, 10)
count(BASE_DE_MUERTES, codigo_provincia)
count(BASE_DE_MUERTES, sexo)

## RUTA PARA LA BASE DE DATOS PROCESADOS
saveRDS(base_panel, "datos/Datos_procesados/base_panel_prov_anio.rds")


##
##

procesar_enemdu <- function(df, anio_num) {
  names(df) <- tolower(names(df))
  
  # Detectar columna de provincia según el año
  candidatas_prov <- c("prov", "dpa_proving", "cod_prov", "codigo_provincia", "provincia")
  col_prov <- intersect(candidatas_prov, names(df))[1]
  
  if (is.na(col_prov)) {
    stop(paste("No se encontró columna de provincia en el año", anio_num))
  }
  
  prov_vec <- str_pad(as.character(as.numeric(zap_labels(df[[col_prov]]))), width = 2, pad = "0")
  sexo_vec <- as.numeric(zap_labels(df$p02))
  peso_vec <- as.numeric(zap_labels(df$fexp))
  
  if ("informal" %in% names(df)) {
    inf_raw <- as.numeric(zap_labels(df$informal))
    es_inf <- ifelse(is.na(inf_raw), NA_real_, as.numeric(inf_raw == 1))
  } else if ("cod_inf" %in% names(df)) {
    inf_raw <- as.numeric(zap_labels(df$cod_inf))
    es_inf <- ifelse(is.na(inf_raw), NA_real_, as.numeric(inf_raw == 1))
  } else if ("secemp" %in% names(df)) {
    sec_raw <- as.numeric(zap_labels(df$secemp))
    es_inf <- ifelse(is.na(sec_raw), NA_real_, as.numeric(sec_raw == 2))
  } else {
    stop(paste("No se encontró variable de informalidad ni secemp en el año", anio_num))
  }
  
  tibble(
    anio = anio_num,
    prov = prov_vec,
    sexo = sexo_vec,
    es_inf = es_inf,
    peso = peso_vec
  ) %>%
    filter(!is.na(prov), !is.na(peso), !is.na(es_inf)) %>%
    group_by(anio, prov) %>%
    summarise(
      ocupados_inf_exp = sum(peso, na.rm = TRUE),
      tasa_inf_total = sum(peso * es_inf, na.rm = TRUE) / sum(peso, na.rm = TRUE),
      tasa_inf_hombres = sum(peso * es_inf * (sexo == 1), na.rm = TRUE) /
        sum(peso * (sexo == 1), na.rm = TRUE),
      tasa_inf_mujeres = sum(peso * es_inf * (sexo == 2), na.rm = TRUE) /
        sum(peso * (sexo == 2), na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      brecha_inf_genero = tasa_inf_mujeres - tasa_inf_hombres
    )
}

##
##

enemdu_panel <- bind_rows(
  procesar_enemdu(Enemdu_2016, 2016),
  procesar_enemdu(Enemdu_2017, 2017),
  procesar_enemdu(Enemdu_2018, 2018),
  procesar_enemdu(Enemdu_2019, 2019),
  procesar_enemdu(Enemdu_2020, 2020),
  procesar_enemdu(Enemdu_2021, 2021),
  procesar_enemdu(Enemdu_2022, 2022),
  procesar_enemdu(Enemdu_2023, 2023),
  procesar_enemdu(Enemdu_2024, 2024),
  procesar_enemdu(Enemdu_2025, 2025)
)

# Revisar cuántos registros por año se generaron y si hay NA en brecha
table(enemdu_panel$anio)
summary(enemdu_panel$brecha_inf_genero)

#
#

enemdu_panel <- bind_rows(
  procesar_enemdu(Enemdu_2016, 2016),
  procesar_enemdu(Enemdu_2017, 2017),
  procesar_enemdu(Enemdu_2018, 2018),
  procesar_enemdu(Enemdu_2019, 2019),
  procesar_enemdu(Enemdu_2020, 2020),
  procesar_enemdu(Enemdu_2021, 2021),
  procesar_enemdu(Enemdu_2022, 2022),
  procesar_enemdu(Enemdu_2023, 2023),
  procesar_enemdu(Enemdu_2024, 2024),
  procesar_enemdu(Enemdu_2025, 2025)
)

enemdu_panel %>%
  group_by(anio) %>%
  summarise(
    n_prov = n_distinct(prov),
    na_brecha = sum(is.na(brecha_inf_genero)),
    min_inf = round(min(tasa_inf_total, na.rm = TRUE), 3),
    max_inf = round(max(tasa_inf_total, na.rm = TRUE), 3),
    suma_fexp_total = sum(suma_fexp_muestra, na.rm = TRUE)
  )
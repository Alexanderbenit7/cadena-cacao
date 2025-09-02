library(rio)
library(dplyr)
library(tidyr)
library(janitor)

# Data:
d16_20 <- import('/Users/alexander/Documents/FAO/data/DATA_PERFIL_PRODUCTIVO/Sisagri_2016_2025.xlsx', sheet = 1)
d21_25 <- import('/Users/alexander/Documents/FAO/data/DATA_PERFIL_PRODUCTIVO/Sisagri_2016_2025.xlsx', sheet = 2)

##### CLEANING
# Stack and filter cacao:
data <- rbind(d16_20, d21_25)
cacao <- data %>% filter(dsc_Cultivo == 'CACAO')

# Clean col names
cacao <- cacao |>
  clean_names() |> 
  # aseguremos nombres clave
  rename(
    anio = anho,                  # si tu columna es `anho`
    produccion_t = produccion_t,  # de "PRODUCCION(t)"
    cosecha_ha   = cosecha_ha     # de "COSECHA (ha)"
  )

# Creating ubigeos for DEP and PROV
cacao <- cacao |>
  mutate(
    cod_prov = paste0(substr(cod_ubigeo, 1, 4), "00"),
    cod_dept = paste0(substr(cod_ubigeo, 1, 2), "0000")
  )

# Aggregating:
agg_dist_year <- cacao |>
  group_by(anio, cod_ubigeo, dist) |>
  summarise(
    produccion_t = sum(produccion_t, na.rm = TRUE),
    cosecha_ha   = sum(cosecha_ha,   na.rm = TRUE),
    .groups = "drop"
  )

agg_prov_year <- cacao |>
  group_by(anio, cod_dept, dpto, cod_prov, prov) |>
  summarise(
    produccion_t = sum(produccion_t, na.rm = TRUE),
    cosecha_ha   = sum(cosecha_ha,   na.rm = TRUE),
    n_distritos  = n_distinct(dist),  
    .groups = "drop"
  )

agg_dept_year <- cacao |>
  group_by(anio, cod_dept, dpto) |>
  summarise(
    produccion_t = sum(produccion_t, na.rm = TRUE),
    cosecha_ha   = sum(cosecha_ha,   na.rm = TRUE),
    n_provincias = n_distinct(prov),
    n_distritos  = n_distinct(dist),
    .groups = "drop"
  )


### Wide format for districts:
# Producción en toneladas
dist_prod_wide <- agg_dist_year |>
  select(cod_ubigeo, dist, anio, produccion_t) |>
  pivot_wider(
    names_from = anio,
    values_from = produccion_t,
    names_prefix = "prod_"
  )

# Drop 2025
dist_prod_wide <- dist_prod_wide[,-c(12)]

# Cosecha en hectáreas
dist_cosecha_wide <- agg_dist_year |>
  select(cod_ubigeo, dist, anio, cosecha_ha) |>
  pivot_wider(
    names_from = anio,
    values_from = cosecha_ha,
    names_prefix = "cosecha_"
  )

# Drop 2025:
dist_cosecha_wide <- dist_cosecha_wide [,-c(12)]


### Wide format for provinces:
# Producción en toneladas
prov_prod_wide <- agg_prov_year |>
  select(cod_prov, prov, anio, produccion_t) |>
  pivot_wider(
    names_from = anio,
    values_from = produccion_t,
    names_prefix = "prod_"
  )

# Drop 2025
prov_prod_wide <- prov_prod_wide[,-c(12)]

# Cosecha en hectáreas
prov_cosecha_wide <- agg_prov_year |>
  select(cod_prov, prov, anio, cosecha_ha) |>
  pivot_wider(
    names_from = anio,
    values_from = cosecha_ha,
    names_prefix = "cosecha_"
  )

# Drop 2025
prov_cosecha_wide <- prov_cosecha_wide[,-c(12)]


### Wide format for dep:
# Producción en toneladas
dep_prod_wide <- agg_dept_year |>
  select(cod_dept, dpto, anio, produccion_t) |>
  pivot_wider(
    names_from = anio,
    values_from = produccion_t,
    names_prefix = "prod_"
  )
# Drop 2025
dep_prod_wide <- dep_prod_wide[,-c(12)]

# Cosecha en hectáreas
dep_cosecha_wide <- agg_dept_year |>
  select(cod_dept, dpto, anio, cosecha_ha) |>
  pivot_wider(
    names_from = anio,
    values_from = cosecha_ha,
    names_prefix = "cosecha_"
  )
# Drop 2025
dep_cosecha_wide <- dep_cosecha_wide[,-c(12)]


# Export
export(dist_prod_wide, '/Users/alexander/Documents/FAO/data/final/dist_produccion.csv')
export(dist_cosecha_wide, '/Users/alexander/Documents/FAO/data/final/dist_cosecha.csv')

export(prov_prod_wide, '/Users/alexander/Documents/FAO/data/final/prov_produccion.csv')
export(prov_cosecha_wide, '/Users/alexander/Documents/FAO/data/final/prov_cosecha.csv')

export(dep_prod_wide, '/Users/alexander/Documents/FAO/data/final/dep_produccion.csv')
export(dep_cosecha_wide, '/Users/alexander/Documents/FAO/data/final/dep_cosecha.csv')


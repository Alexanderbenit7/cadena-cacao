library(rio)
library(dplyr)
library(sf)
library(ggplot2)
library(GGally)
library(stringr)
library(patchwork)

# PRODUCCIÓN EN TONELADAS DE CULTIVO
dep_prod <- import('/Users/alexander/Documents/FAO/data/final/dep_produccion.csv')
prov_prod <- import('/Users/alexander/Documents/FAO/data/final/prov_produccion.csv')
dist_prod <- import('/Users/alexander/Documents/FAO/data/final/dist_produccion.csv')

# SUPERFICIES COSECHADAS EN HECTAREAS
dep_cosecha <- import('/Users/alexander/Documents/FAO/data/final/dep_cosecha.csv')
prov_cosecha <- import('/Users/alexander/Documents/FAO/data/final/prov_cosecha.csv')
dist_cosecha <- import('/Users/alexander/Documents/FAO/data/final/dist_cosecha.csv')


## ANÁLISIS DE PRODUCCIÓN
g1dp <- dep_prod %>%
  tibble::column_to_rownames("dpto") %>%  # Set UBIGEO as row names
  filter(if_all(everything(), ~ is.finite(.))) %>%
  select(2,4,6,8,10)

g1pp <- prov_prod %>%
  tibble::column_to_rownames("prov") %>%  # Set UBIGEO as row names
  filter(if_all(everything(), ~ is.finite(.))) %>%
  select(2,4,6,8,10)

g1distp <- dist_prod %>%
  tibble::column_to_rownames("cod_ubigeo") %>%  
  select(2,4,6,8,10)

# Custom function to show correlation coefficients
my_cor <- function(data, mapping, method = "pearson", digits = 2, ...) {
  x <- eval_data_col(data, mapping$x)
  y <- eval_data_col(data, mapping$y)
  corr <- cor(x, y, method = method, use = "complete.obs")
  ggally_text(
    label = format(corr, digits = digits),
    mapping = aes(),
    ...
  ) +
    theme_void()
}

# Create the plot
f1 <- ggpairs(
  data = g1dp,
  lower = list(continuous = wrap("points", alpha = 0.5, size = 1)),
  diag = list(continuous = wrap("barDiag", bins = 20)),
  upper = list(continuous = wrap(my_cor, method = "pearson"))
)

# Create the plot
f2 <- ggpairs(
  data = g1pp,
  lower = list(continuous = wrap("points", alpha = 0.5, size = 1)),
  diag = list(continuous = wrap("barDiag", bins = 20)),
  upper = list(continuous = wrap(my_cor, method = "pearson"))
)

# Create the plot
f3 <- ggpairs(
  data = g1distp,
  lower = list(continuous = wrap("points", alpha = 0.5, size = 1)),
  diag = list(continuous = wrap("barDiag", bins = 20)),
  upper = list(continuous = wrap(my_cor, method = "pearson"))
)

ggsave("/Users/alexander/Documents/FAO/figs/prodDEP.png", f1, dpi = 600, width = 8, height = 6)
ggsave("/Users/alexander/Documents/FAO/figs/prodPROV.png", f2, dpi = 600, width = 8, height = 6)
ggsave("/Users/alexander/Documents/FAO/figs/prodDIST.png", f3, dpi = 600, width = 8, height = 6)



# ANÁLISIS DE COSECHA
g1dc <- dep_cosecha %>%
  tibble::column_to_rownames("dpto") %>%  # Set UBIGEO as row names
  filter(if_all(everything(), ~ is.finite(.))) %>%
  select(2,4,6,8,10)

g1pc <- prov_cosecha %>%
  tibble::column_to_rownames("prov") %>%  # Set UBIGEO as row names
  filter(if_all(everything(), ~ is.finite(.))) %>%
  select(2,4,6,8,10)

g1distc <- dist_cosecha %>%
  tibble::column_to_rownames("cod_ubigeo") %>%  
  select(2,4,6,8,10)

# Create the plot
f4 <- ggpairs(
  data = g1dc,
  lower = list(continuous = wrap("points", alpha = 0.5, size = 1)),
  diag = list(continuous = wrap("barDiag", bins = 20)),
  upper = list(continuous = wrap(my_cor, method = "pearson"))
)

# Create the plot
f5 <- ggpairs(
  data = g1pc,
  lower = list(continuous = wrap("points", alpha = 0.5, size = 1)),
  diag = list(continuous = wrap("barDiag", bins = 20)),
  upper = list(continuous = wrap(my_cor, method = "pearson"))
)

# Create the plot
f6 <- ggpairs(
  data = g1distc,
  lower = list(continuous = wrap("points", alpha = 0.5, size = 1)),
  diag = list(continuous = wrap("barDiag", bins = 20)),
  upper = list(continuous = wrap(my_cor, method = "pearson"))
)

ggsave("/Users/alexander/Documents/FAO/figs/cosDEP.png", f4, dpi = 600, width = 8, height = 6)
ggsave("/Users/alexander/Documents/FAO/figs/cosPROV.png", f5, dpi = 600, width = 8, height = 6)
ggsave("/Users/alexander/Documents/FAO/figs/cosDIST.png", f6, dpi = 600, width = 8, height = 6)


#### ANÁLISIS ESPACIAL
shpDIST <- st_read("/Users/alexander/Documents/boyco-benites/shp/2022/PERU_DISTRITOS_2022.shp")
shpPROV <- st_read("/Users/alexander/Documents/boyco-benites/shp/2022/PERU_PROVINCIAS_2022.shp")
shpDEP <- st_read("/Users/alexander/Documents/boyco-benites/shp/2022/PERU_DEPARTAMENTOS_2022.shp")


# Add a zero. DEP
dep_cosecha <- dep_cosecha |>
  mutate(cod_dept = str_pad(as.character(cod_dept), width = 6, side = "left", pad = "0"))
dep_cosecha$cod_dept <- substr(dep_cosecha$cod_dept, 1, 2)
dep_cosecha <- dep_cosecha %>% select(1,11)

dep_prod <- dep_prod |>
  mutate(cod_dept = str_pad(as.character(cod_dept), width = 6, side = "left", pad = "0"))
dep_prod$cod_dept <- substr(dep_prod$cod_dept, 1, 2)
dep_prod <- dep_prod %>% select(1,11)

# Merge
depData <- merge(dep_cosecha, dep_prod, by = "cod_dept", all = TRUE)


# Add a zero. PROV
prov_cosecha <- prov_cosecha |>
  mutate(cod_prov = str_pad(as.character(cod_prov), width = 6, side = "left", pad = "0"))
prov_cosecha$cod_prov <- substr(prov_cosecha$cod_prov, 1, 4)
prov_cosecha <- prov_cosecha %>% select(1,11)

prov_prod <- prov_prod |>
  mutate(cod_prov = str_pad(as.character(cod_prov), width = 6, side = "left", pad = "0"))
prov_prod$cod_prov <- substr(prov_prod$cod_prov, 1, 4)
prov_prod <- prov_prod %>% select(1,11)

# Merge
provData <- merge(prov_cosecha, prov_prod, by = "cod_prov", all = TRUE)
shpPROV$ubi_prov <- paste0(shpPROV$CODDEP, shpPROV$CODPROV) # Shapefile

# Add a zero. DIST
dist_cosecha <- dist_cosecha |>
  mutate(cod_ubigeo = str_pad(as.character(cod_ubigeo), width = 6, side = "left", pad = "0"))
dist_cosecha <- dist_cosecha %>% select(1,11)

dist_prod <- dist_prod |>
  mutate(cod_ubigeo = str_pad(as.character(cod_ubigeo), width = 6, side = "left", pad = "0"))
dist_prod <- dist_prod %>% select(1,11)

# Merge
distData <- merge(dist_cosecha, dist_prod, by = "cod_ubigeo", all = TRUE)

# Merge with shapefiles
shpDEP <- merge(shpDEP, depData, by.x = "CODDEP", by.y = "cod_dept", all.x = TRUE)
shpPROV <- merge(shpPROV, provData, by.x = "ubi_prov", by.y = "cod_prov", all.x = TRUE)
shpDIST <- merge(shpDIST, distData, by.x = "UBIGEO", by.y = "cod_ubigeo", all.x = TRUE)

base_theme <- theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.title = element_blank(),
    legend.position = "right"
  )


### PRODUCCIÓN
dep_prod_map <- ggplot(shpDEP) +
  geom_sf(aes(fill = prod_2024), colour = "gray") +
  scale_fill_distiller(palette = "Greens", direction = 1, na.value = "grey90") +
  labs(fill = "Producción (t)") +
  base_theme

prov_prod_map <- ggplot(shpPROV) +
  geom_sf(aes(fill = prod_2024), colour = "gray") +
  scale_fill_distiller(palette = "Greens", direction = 1, na.value = "grey90") +
  labs(fill = "Producción (t)") +
  base_theme

dist_prod_map <- ggplot(shpDIST) +
  geom_sf(aes(fill = prod_2024), colour = "gray") +
  scale_fill_distiller(palette = "Greens", direction = 1, na.value = "grey90") +
  labs(caption = "MIDAGRI (2025)", fill = "Producción (t)") +
  base_theme

row_3maps <- dep_prod_map + prov_prod_map + dist_prod_map +
  plot_layout(ncol = 3) + 
  plot_annotation()

ggsave(
  filename = "produccion2024_dep-prov-dist_row.png",
  plot = row_3maps,
  path = "/Users/alexander/Documents/FAO/figs",
  width = 16, height = 9, dpi = 600
)


### COSECHA
dep_cos_map <- ggplot(shpDEP) +
  geom_sf(aes(fill = cosecha_2024), colour = "gray") +
  scale_fill_distiller(palette = "YlOrBr", direction = 1, na.value = "grey90") +
  labs(fill = "Hectáreas") +
  base_theme

prov_cos_map <- ggplot(shpPROV) +
  geom_sf(aes(fill = cosecha_2024), colour = "gray") +
  scale_fill_distiller(palette = "YlOrBr", direction = 1, na.value = "grey90") +
  labs(fill = "Hectáreas") +
  base_theme

dist_cos_map <- ggplot(shpDIST) +
  geom_sf(aes(fill = cosecha_2024), colour = "gray") +
  scale_fill_distiller(palette = "YlOrBr", direction = 1, na.value = "grey90") +
  labs(caption = "MIDAGRI (2025)", fill = "Hectáreas") +
  base_theme

row_3maps_cos <- dep_cos_map + prov_cos_map + dist_cos_map +
  plot_layout(ncol = 3) + 
  plot_annotation()

ggsave(
  filename = "cosecha2024_dep-prov-dist_row.png",
  plot = row_3maps_cos,
  path = "/Users/alexander/Documents/FAO/figs",
  width = 16, height = 9, dpi = 600
)


#### Bars
barCosecha <- shpDEP %>% select(3,4,5)
barCosecha <- as.data.frame(barCosecha)
barCosecha <- barCosecha[,c(1:3)]
barCosecha <- barCosecha[complete.cases(barCosecha),]

# Calcula totales nacionales
tot_cosecha <- sum(barCosecha$cosecha_2024, na.rm = TRUE)
tot_prod    <- sum(barCosecha$prod_2024,    na.rm = TRUE)

# Agrega porcentajes (0–100)
barCosecha$total_cosecha <- tot_cosecha
barCosecha$total_prod <- tot_prod

# Frequencies
barCosecha$freq_cosecha <- round(barCosecha$cosecha_2024 / barCosecha$total_cosecha,2)
barCosecha$freq_prod <- round(barCosecha$prod_2024/ barCosecha$total_prod,2)








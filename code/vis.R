library(rio)
library(dplyr)
library(sf)
library(ggplot2)
library(GGally)
library(stringr)
library(patchwork)
library(scales)
library(osmdata)
library(viridis)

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



#### Análisis para Amazonas, Cajamarca y Piura
shp_amazonas <- shpDIST[shpDIST$NOMBDEP == "AMAZONAS",]
shp_cajamarca <- shpDIST[shpDIST$NOMBDEP == "CAJAMARCA",]
shp_piura <- shpDIST[shpDIST$NOMBDEP == "PIURA",]


# Helper: descarga y recorta carreteras OSM al contorno del 'sf' que le pases
get_roads <- function(shp, highway = c("motorway","trunk","primary","secondary","tertiary")) {
  # OSM trabaja en lon/lat WGS84
  bbox_ll <- st_bbox(st_transform(shp, 4326))
  q <- opq(bbox_ll) |>
    add_osm_feature(key = "highway", value = highway)
  
  osm <- osmdata_sf(q)
  roads <- osm$osm_lines
  if (is.null(roads) || nrow(roads) == 0) return(st_sf(geometry = st_sfc(), crs = 4326))
  
  # Recorte al contorno del depto
  region_ll <- st_union(st_transform(st_geometry(shp), st_crs(roads)))
  roads_clipped <- suppressWarnings(st_intersection(roads, region_ll))
  
  # Devolver en el CRS del shapefile original
  st_transform(roads_clipped, st_crs(shp))
}

roads_amz  <- get_roads(shp_amazonas)
roads_caj  <- get_roads(shp_cajamarca)
roads_piur <- get_roads(shp_piura)


### CIUDADES A RESALTAR
bagua <- st_read('/Users/alexander/Documents/FAO/cid/doc.kml')
bellavista <- st_read('/Users/alexander/Documents/FAO/cid/doc.kml 2')
chillipico <- st_read('/Users/alexander/Documents/FAO/cid/doc.kml 3')
imaza <- st_read('/Users/alexander/Documents/FAO/cid/doc.kml 4')
serran <- st_read('/Users/alexander/Documents/FAO/cid/doc.kml 5')
yapatera <- st_read('/Users/alexander/Documents/FAO/cid/doc.kml 6')




### PRODUCCIÓN con carreteras
### AMAZONAS
# Calcular total y preparar etiquetas
total_prod <- sum(shp_amazonas$prod_2024, na.rm = TRUE)

shp_labels <- shp_amazonas %>%
  mutate(
    pct = if (total_prod > 0) prod_2024 / total_prod else NA_real_,
    label = paste0(NOMBDIST, "\n", percent(pct, accuracy = 0.1))
  ) %>%
  filter(!is.na(pct) & pct >= 0) %>%  # solo >= 5%
  st_point_on_surface()

# Asegurar que Bagua e Imaza tengan el mismo CRS que Amazonas
bagua <- st_transform(bagua, st_crs(shp_amazonas))
imaza <- st_transform(imaza, st_crs(shp_amazonas))

# Combinar shapes
amazonas_cities <- rbind(bagua, imaza)

# Si son polígonos → crear puntos representativos para las etiquetas
if (any(st_geometry_type(amazonas_cities) %in% c("POLYGON","MULTIPOLYGON"))) {
  amazonas_labels <- st_point_on_surface(amazonas_cities)
} else {
  amazonas_labels <- amazonas_cities
}

# 4) Mapa con contornos + nombres
a_prod_map <- ggplot() +
  geom_sf(data = shp_amazonas, aes(fill = prod_2024), colour = "gray70", linewidth = 0.2) +
  geom_sf(data = roads_amz, inherit.aes = FALSE,
          color = "skyblue", size = 0.25, alpha = 0.9, show.legend = FALSE) +
  # contornos resaltados
  geom_sf(data = amazonas_cities, fill = NA, colour = "white",  linewidth = 2.2) +
  geom_sf(data = amazonas_cities, fill = NA, colour = "orange", linewidth = 1.2) +
  # nombres de las ciudades
  geom_sf_text(data = amazonas_labels, aes(label = Name),
               size = 3, colour = "black", check_overlap = TRUE) +
  scale_fill_distiller(palette = "Greens", direction = 1, na.value = "grey90") +
  labs(fill = "Producción (t)", title = "AMAZONAS") +
  base_theme


### CAJAMARCA
total_prod <- sum(shp_cajamarca$prod_2024, na.rm = TRUE)

# Etiquetas
shp_labels <- shp_cajamarca %>%
  mutate(
    pct = if (total_prod > 0) prod_2024 / total_prod else NA_real_,
    label = paste0(NOMBDIST, "\n", percent(pct, accuracy = 0.1))
  ) %>%
  filter(!is.na(pct) & pct >= 0) %>%  # solo >= 5%
  st_point_on_surface()    

# Asegurar que Bellavista tenga el mismo CRS que Cajamarca
bellavista <- st_transform(bellavista, st_crs(shp_cajamarca))

# Si es polígono → crear punto representativo para la etiqueta
if (any(st_geometry_type(bellavista) %in% c("POLYGON","MULTIPOLYGON"))) {
  bellavista_labels <- st_point_on_surface(bellavista)
} else {
  bellavista_labels <- bellavista
}

# 4) Mapa con contornos + nombres
c_prod_map <- ggplot() +
  geom_sf(data = shp_cajamarca, aes(fill = prod_2024), colour = "gray70", linewidth = 0.2) +
  geom_sf(data = roads_caj, inherit.aes = FALSE,
          color = "skyblue", size = 0.25, alpha = 0.9, show.legend = FALSE) +
  # contornos resaltados
  geom_sf(data = bellavista, fill = NA, colour = "white",  linewidth = 2.2) +
  geom_sf(data = bellavista, fill = NA, colour = "orange", linewidth = 1.2) +
  # nombres de la ciudad
  geom_sf_text(data = bellavista_labels, aes(label = Name),
               size = 3, colour = "black", check_overlap = TRUE) +
  scale_fill_distiller(palette = "Greens", direction = 1, na.value = "grey90") +
  labs(fill = "Producción (t)", title = "CAJAMARCA") +
  base_theme


### PIURA
total_prod <- sum(shp_piura$prod_2024, na.rm = TRUE)

# Etiquetas
shp_labels <- shp_piura %>%
  mutate(
    pct = if (total_prod > 0) prod_2024 / total_prod else NA_real_,
    label = paste0(NOMBDIST, "\n", percent(pct, accuracy = 0.1))
  ) %>%
  filter(!is.na(pct) & pct >= 0) %>%  # solo >= 5%
  st_point_on_surface()                  # posiciones de texto

# Map
# 1) Asegurar CRS
chillipico <- st_transform(chillipico, st_crs(shp_piura))
serran     <- st_transform(serran,     st_crs(shp_piura))
yapatera   <- st_transform(yapatera,   st_crs(shp_piura))

# 2) Combinar en un solo objeto sf
piura_cities <- bind_rows(chillipico, serran, yapatera)

# 3) Si son polígonos → obtener puntos para etiquetas
if (any(st_geometry_type(piura_cities) %in% c("POLYGON","MULTIPOLYGON"))) {
  piura_labels <- st_point_on_surface(piura_cities)
} else {
  piura_labels <- piura_cities
}

# 4) Mapa con contornos + nombres
p_prod_map <- ggplot() +
  geom_sf(data = shp_piura, aes(fill = prod_2024), colour = "gray70", linewidth = 0.2) +
  geom_sf(data = roads_piur, inherit.aes = FALSE,
          color = "skyblue", size = 0.25, alpha = 0.9, show.legend = FALSE) +
  # contornos resaltados
  geom_sf(data = piura_cities, fill = NA, colour = "white",  linewidth = 2.2) +
  geom_sf(data = piura_cities, fill = NA, colour = "orange", linewidth = 1.2) +
  # nombres de las ciudades
  geom_sf_text(data = piura_labels, aes(label = Name),
               size = 3, colour = "black",
               check_overlap = TRUE) +
  scale_fill_distiller(palette = "Greens", direction = 1, na.value = "grey90") +
  labs(fill = "Producción (t)", title = "PIURA") +
  base_theme

# Exporting
row_3maps <- p_prod_map + c_prod_map + a_prod_map +
  plot_layout(ncol = 3) + 
  plot_annotation()

ggsave(
  filename = "produccion2024_selected.png",
  plot = row_3maps,
  path = "/Users/alexander/Documents/FAO/figs",
  width = 16, height = 9, dpi = 600
)

## SIN CARRETERAS
# =========================
# Helpers reutilizables
# =========================

# 1) Puntos de ciudad desde OSM dentro del polígono del depto
get_city_points <- function(shp_region, names_vec) {
  shp_ll  <- st_transform(shp_region, 4326)
  bbox_ll <- st_bbox(shp_ll)
  q <- opq(bbox_ll) |>
    add_osm_feature(key = "place", value = c("city","town","village","hamlet","locality")) |>
    add_osm_feature(key = "name",  value = names_vec)
  
  osm <- tryCatch(osmdata_sf(q), error = function(e) NULL)
  if (is.null(osm) || is.null(osm$osm_points) || nrow(osm$osm_points) == 0)
    return(st_sf(geometry = st_sfc(crs = st_crs(shp_region))))
  
  pts <- st_transform(osm$osm_points, st_crs(shp_region))
  pts <- suppressWarnings(st_intersection(pts, st_geometry(shp_region)))
  
  # Mantener solo los nombres solicitados (case-insensitive)
  pattern <- paste0("(?i)^(", paste(names_vec, collapse="|"), ")$")
  dplyr::filter(pts, grepl(pattern, name))
}

# 2) Aro de radio fijo alrededor de puntos de ciudad
make_circle <- function(pts_sf, radius_m = 2000, utm_epsg = 32718) {
  if (nrow(pts_sf) == 0) return(st_sf(geometry = st_sfc(crs = st_crs(pts_sf))))
  pts_utm  <- st_transform(pts_sf, utm_epsg)
  circ_utm <- st_buffer(pts_utm, dist = radius_m)
  st_transform(circ_utm, st_crs(pts_sf))
}

# 3) Etiqueta “segura” para polígonos o puntos
label_points <- function(x) {
  if (any(st_geometry_type(x) %in% c("POLYGON","MULTIPOLYGON"))) st_point_on_surface(x) else x
}

# 4) Elige la columna de etiqueta disponible
choose_label_col <- function(sfobj, preferred, fallback = NULL) {
  if (!is.null(preferred) && preferred %in% names(sfobj)) return(preferred)
  if (!is.null(fallback)  && fallback  %in% names(sfobj)) return(fallback)
  # si ninguna existe, toma la primera columna de caracteres que encuentre
  cand <- names(sfobj)[vapply(sfobj, is.character, logical(1))]
  if (length(cand)) return(cand[1])
  stop("No se encontró una columna de texto para etiquetas.")
}

# 5) Constructor genérico de mapa de PRODUCCIÓN (sin carreteras)
make_prod_map <- function(depto_shp,
                          fill_var      = "prod_2024",
                          title        = "",
                          highlight_sf = NULL,            # sf con polígonos a resaltar (opcional)
                          highlight_names = NULL,         # o vector de nombres para filtrar en depto_shp
                          highlight_name_col = "NOMBDIST",# columna para comparar nombres en depto_shp
                          label_col_highlight = NULL,     # columna a usar en las etiquetas de los resaltados
                          city_names   = character(0))    # nombres de ciudades para OSM
{
  # 5.1 Obtener polígonos a resaltar
  if (is.null(highlight_sf)) {
    if (!is.null(highlight_names)) {
      highlight_sf <- depto_shp |>
        dplyr::filter(.data[[highlight_name_col]] %in% highlight_names) |>
        sf::st_make_valid()
    } else {
      highlight_sf <- sf::st_sf(geometry = sf::st_sfc(crs = sf::st_crs(depto_shp)))
    }
  } else {
    highlight_sf <- sf::st_transform(highlight_sf, sf::st_crs(depto_shp)) |> sf::st_make_valid()
  }
  
  # 5.2 Puntos de etiqueta para los resaltados (por si luego decides etiquetarlos)
  hl_labels <- label_points(highlight_sf)
  
  # 5.3 Determinar columna de etiqueta
  lbl_col <- choose_label_col(hl_labels,
                              preferred = label_col_highlight,
                              fallback  = highlight_name_col)
  
  # 5.4 Ciudades desde OSM
  city_pts  <- if (length(city_names)) get_city_points(depto_shp, city_names) else
    sf::st_sf(geometry = sf::st_sfc(crs = sf::st_crs(depto_shp)))
  city_ring <- make_circle(city_pts, 2000)
  
  # 5.5 Construir mapa
  ggplot2::ggplot() +
    ggplot2::geom_sf(data = depto_shp, ggplot2::aes(fill = .data[[fill_var]]), colour = "gray70", linewidth = 0.2) +
    # contornos (halo + trazo)
    ggplot2::geom_sf(data = highlight_sf, fill = NA, colour = "white",  linewidth = 2.2) +
    ggplot2::geom_sf(data = highlight_sf, fill = NA, colour = "orange", linewidth = 1.2) +
    # ciudades: aro + nombre con fondo (SIN punto)
    ggplot2::geom_sf(data = city_ring, fill = NA, colour = "white",  linewidth = 1.6, alpha = 0.9) +
    ggplot2::geom_sf(data = city_ring, fill = NA, colour = "pink",   linewidth = 0.9, alpha = 0.9) +
    ggplot2::geom_sf_label(data = city_pts, ggplot2::aes(label = name),
                           size = 3, fontface = "bold",
                           label.size = 0.25, fill = "white", alpha = 0.95,
                           label.padding = grid::unit(0.15, "lines")) +
    ggplot2::scale_fill_distiller(palette = "Greens", direction = 1, na.value = "grey90") +
    ggplot2::labs(fill = "Producción (t)", title = title) +
    base_theme
}

# ==========================
# ====== AMAZONAS ==========
# ==========================
# KMZ: usar estos polígonos como resaltados (etiqueta esperada "Name")
bagua <- st_transform(bagua, st_crs(shp_amazonas))
imaza <- st_transform(imaza, st_crs(shp_amazonas))
amazonas_hl <- rbind(bagua, imaza)

a_prod_map <- make_prod_map(
  depto_shp            = shp_amazonas,
  fill_var             = "prod_2024",
  title                = "AMAZONAS",
  highlight_sf         = amazonas_hl,
  label_col_highlight  = "Name",               # en KML/KMZ suele ser "Name"
  highlight_name_col   = "NOMBDIST",           # fallback por si no existe "Name"
  city_names           = c("Bagua","Chiriaco")
)

# ==========================
# ========= PIURA ==========
# ==========================

chillipico <- st_transform(chillipico, st_crs(shp_piura))
serran     <- st_transform(serran,     st_crs(shp_piura))
yapatera   <- st_transform(yapatera,   st_crs(shp_piura))
piura_hl <- rbind(chillipico, serran, yapatera)

p_prod_map <- make_prod_map(
  depto_shp            = shp_piura,
  fill_var             = "prod_2024",
  title                = "PIURA",
  highlight_sf         =  piura_hl,
  label_col_highlight  = "Name",               
  highlight_name_col   = "NOMBDIST",           
  city_names           = c("Piura","Tambogrande","Chulucanas")
)

# ==========================
# ===== CAJAMARCA ==========
# ==========================
bellavista <- st_transform(bellavista, st_crs(shp_cajamarca))
c_prod_map <- make_prod_map(
  depto_shp            = shp_cajamarca,
  fill_var             = "prod_2024",
  title                = "CAJAMARCA",
  highlight_sf         =  bellavista,
  label_col_highlight  = "Name",               
  highlight_name_col   = "NOMBDIST",       
  city_names           = c("Jaén","Jaen","San Ignacio") # incluyo ambas variantes de "Jaén"
)

# ==========================
# ==== Composición & Save ==
# ==========================
row_3maps <- p_prod_map + c_prod_map + a_prod_map +
  plot_layout(ncol = 3) +
  plot_annotation()

ggsave(
  filename = "produccion2024_selected_noc.png",
  plot = row_3maps,
  path = "/Users/alexander/Documents/FAO/figs",
  width = 16, height = 9, dpi = 600
)



#### TODO CONECTADO
#### Análisis para Amazonas, Cajamarca y Piura
shp_selected <- shpDIST[ shpDIST$NOMBDEP %in% c("AMAZONAS","CAJAMARCA","PIURA"), ]

# Asegurar que Bagua e Imaza tengan el mismo CRS que Amazonas
bagua <- st_transform(bagua, st_crs(shp_selected))
imaza <- st_transform(imaza, st_crs(shp_selected))
bellavista <- st_transform(bellavista, st_crs(shp_selected))
chillipico <- st_transform(chillipico, st_crs(shp_selected))
serran     <- st_transform(serran,     st_crs(shp_selected))
yapatera   <- st_transform(yapatera,   st_crs(shp_selected))

# Combinar shapes
cities <- rbind(bagua, imaza)
cities <- rbind(cities, bellavista)
cities <- rbind(cities, chillipico)
cities <- rbind(cities, serran)
cities <- rbind(cities, yapatera)

# Si son polígonos → crear puntos representativos para las etiquetas
if (any(st_geometry_type(cities) %in% c("POLYGON","MULTIPOLYGON"))) {
  cities_labels <- st_point_on_surface(cities)
} else {
  cities_labels <- cities
}

# 1) Ciudades a marcar (incluye ambas variantes de Jaén)
ciudades_vec <- c("Piura","Tambogrande","Chulucanas",
                  "Jaén","Jaen","San Ignacio",
                  "Bagua","Chiriaco")

# 2) Puntos OSM dentro del área seleccionada y aro de 2 km
city_pts  <- get_city_points(shp_selected, ciudades_vec)
city_ring <- make_circle(city_pts, radius_m = 2000)  # puedes subir/bajar el radio

# 3) Tu mapa, añadiendo las capas de ciudades (aro + punto + etiqueta)
prod_map <- ggplot() +
  geom_sf(data = shp_selected, aes(fill = prod_2024), colour = "gray70", linewidth = 0.2) +
  geom_sf(data = cities, fill = NA, colour = "white",  linewidth = 2.2) +
  geom_sf(data = cities, fill = NA, colour = "orange", linewidth = 1.2) +
  scale_fill_gradientn(colours = hcl.colors(11, "Spectral", rev = TRUE), na.value = "grey90") +
  # --- ciudades ---
  geom_sf(data = city_ring, fill = NA, colour = "white", linewidth = 1.6, alpha = 0.9) +
  geom_sf(data = city_ring, fill = NA, colour = "pink",  linewidth = 0.9, alpha = 0.9) +
  geom_sf(data = city_pts,  shape = 21, fill = "pink", colour = "white", size = 2.8, stroke = 0.6) +
  geom_sf_label(data = city_pts, aes(label = name),
                size = 3, fontface = "bold",
                label.size = 0.25, fill = "white", alpha = 0.95,
                label.padding = unit(0.15, "lines")) +
  labs(fill = "Producción (t)") +
  base_theme


ggsave(
  filename = "produccion2024_prod_map.png",
  plot = prod_map,
  path = "/Users/alexander/Documents/FAO/figs",
  width = 14, height = 10, dpi = 600
)

# ============================================================
# MAPA DE CEC - SOILGRIDS 2.0 / ISRIC
# Capacidad de Intercambio Catiónico en Sudamérica
# ============================================================

rm(list = ls())

# Paquetes
library(terra)
library(sf)
library(ggplot2)
library(rnaturalearth)
library(rnaturalearthdata)
library(ggspatial)
library(dplyr)
library(grid)

# ============================================================
# 1. LÍMITE DE SUDAMÉRICA
# ============================================================

sudamerica <- ne_countries(
  continent = "South America",
  returnclass = "sf",
  scale = "medium"
)

sudamerica <- st_make_valid(sudamerica)

sudamerica_union <- sudamerica %>%
  st_union() %>%
  st_as_sf()

# ============================================================
# 2. LEER CEC DESDE SOILGRIDS
# ============================================================

cec_url <- "/vsicurl/https://files.isric.org/soilgrids/latest/data/cec/cec_0-5cm_mean.vrt"

cec <- terra::rast(cec_url)

# Ver CRS del raster
terra::crs(cec)

# ============================================================
# 3. PROYECTAR SUDAMÉRICA AL CRS DEL RASTER
# ============================================================

sudamerica_cec <- st_transform(
  sudamerica_union,
  terra::crs(cec)
)

sud_v <- terra::vect(sudamerica_cec)

# ============================================================
# 4. RECORTAR Y ENMASCARAR CEC
# ============================================================

cec_sa <- terra::crop(cec, sud_v)
cec_sa <- terra::mask(cec_sa, sud_v)

# SoilGrids viene escalado, por eso se divide entre 10
cec_sa <- cec_sa / 10

# Reducir resolución para graficar más rápido
cec_sa <- terra::aggregate(
  cec_sa,
  fact = 8,
  fun = mean,
  na.rm = TRUE
)

# Proyectar nuevamente a WGS84 para graficar
cec_sa_ll <- terra::project(
  cec_sa,
  "EPSG:4326"
)

# ============================================================
# 5. CONVERTIR RASTER A DATAFRAME
# ============================================================

cec_df <- as.data.frame(
  cec_sa_ll,
  xy = TRUE,
  na.rm = TRUE
)

names(cec_df) <- c("x", "y", "CEC")

# Verificar datos
summary(cec_df$CEC)
nrow(cec_df)

# ============================================================
# 6. SITIOS DE ESTUDIO
# Cambia estas coordenadas por tus puntos reales
# ============================================================

sitios <- data.frame(
  sitio = c("Sitio 1", "Sitio 2", "Sitio 3", "Sitio 4", "Sitio 5", "Sitio 6"),
  lon = c(-73.60, -63.50, -69.20, -58.00, -48.50, -56.00),
  lat = c(-12.70, -3.20, -13.10, -25.00, -22.50, -15.00),
  grupo = c("triangulo", "circulo", "cuadrado", "triangulo", "circulo", "cuadrado")
)

sitios_sf <- st_as_sf(
  sitios,
  coords = c("lon", "lat"),
  crs = 4326
)

# ============================================================
# 7. MAPA CEC
# ============================================================
cec_df$CEC = cec_df$CEC*10
summary(cec_df$CEC)




mapa_cec <- ggplot() +
  
  geom_raster(
    data = cec_df,
    aes(x = x, y = y, fill = CEC)
  ) +
  
  scale_fill_gradientn(
    colours = c(
      "#EAF4F8",
      "#C7DDEC",
      "#9DBFDD",
      "#7B92C8",
      "#9359B8",
      "#C03AA4"
    ),
    name = "CEC",
    limits = c(0, 580),
    breaks = c(0, 50, 100, 200, 300, 400, 580),
    na.value = "white"
  ) +
  
  geom_sf(
    data = sudamerica,
    fill = NA,
    color = "gray70",
    linewidth = 0.25
  ) +
  
  scale_shape_manual(
    values = c(
      "circulo" = 21,
      "cuadrado" = 22,
      "triangulo" = 24
    )
  ) +
  
  coord_sf(
    xlim = c(-82, -34),
    ylim = c(-56, 14),
    expand = FALSE
  ) +
  
  ggspatial::annotation_north_arrow(
    location = "tr",
    which_north = "true",
    height = unit(1.0, "cm"),
    width = unit(1.0, "cm"),
    pad_x = unit(1.1, "cm"),
    pad_y = unit(1.5, "cm"),
    style = north_arrow_fancy_orienteering()
  ) +
  
  ggspatial::annotation_scale(
    location = "br",
    width_hint = 0.25,
    pad_x = unit(1.4, "cm"),
    pad_y = unit(0.5, "cm")
  ) +
  
  labs(
    x = NULL,
    y = NULL,
    caption = "Gradiente de fertilidad del suelo: expresado en términos de Capacidad de Intercambio Catiónico \nCEC: SoilGrids 2.0 / ISRIC World Soil Information"
  ) +
  
  theme_classic(base_size = 12) +
  
  theme(
    legend.position = "bottom",
    legend.background = element_rect(fill = "white", color = NA),
    legend.title = element_text(face = "bold", size = 11),
    legend.text = element_text(size = 9),
    
    axis.title = element_blank(),
    axis.text = element_text(color = "black", size = 10),
    
    panel.border = element_rect(
      color = "black",
      fill = NA,
      linewidth = 0.8
    ),
    
    plot.caption = element_text(
      size = 9,
      hjust = 0.5
    )
  ) +
  

  guides(fill = guide_legend( 
    direction = 'horizontal',
    keyheight = unit(5, units = "mm"),
    keywidth = unit(15, units = "mm"),
    title.position = 'top',
    title.hjust = 0.5,
    label.hjust = .5,
    nrow = 1,
    byrow = T,
    reverse = F,
    label.position = "bottom"
  ))

mapa_cec

# ============================================================
# 8. EXPORTAR MAPA
# ============================================================

ggsave(
  "Mapa_CEC_SoilGrids_Sudamerica.png",
  mapa_cec,
  width = 21,
  height = 29,
  units = "cm",
  dpi = 600,
  bg = "white"
)

# ============================================================
# 9. EXPORTAR RASTER CEC RECORTADO
# ============================================================

dir.create("raster", showWarnings = FALSE)

terra::writeRaster(
  cec_sa_ll,
  "raster/CEC_SoilGrids_Sudamerica.tif",
  overwrite = TRUE
)
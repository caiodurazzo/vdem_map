#################################################
## MAPA MUNDIAL - V-DEM DEMOCRACY INDEX
#################################################

# Pacotes -------------------------------------------------------------

pacman::p_load(
  tidyverse,
  sf,
  rnaturalearth,
  rnaturalearthdata,
  countrycode,
  vdemdata,
  scales,
  grid
)

# Dados V-Dem ---------------------------------------------------------

vdem_2025 <- vdem %>%
  filter(year == 2025) %>%
  select(
    country_name,
    year,
    v2x_polyarchy
  ) %>%
  mutate(
    iso3c = countrycode(
      sourcevar = country_name,
      origin = "country.name",
      destination = "iso3c"
    )
  ) %>%
  mutate(
    iso3c = case_when(
      country_name == "United States of America" ~ "USA",
      country_name == "Russia" ~ "RUS",
      country_name == "Venezuela" ~ "VEN",
      country_name == "Bolivia" ~ "BOL",
      country_name == "Iran" ~ "IRN",
      country_name == "Vietnam" ~ "VNM",
      TRUE ~ iso3c
    )
  ) %>%
  distinct(iso3c, .keep_all = TRUE)

# Base cartográfica ---------------------------------------------------

world <- ne_countries(
  scale = "medium",
  returnclass = "sf"
) %>%
  select(
    admin,
    iso_a3,
    geometry
  ) %>%
  mutate(
    iso_a3 = if_else(
      iso_a3 == "-99",
      countrycode(
        sourcevar = admin,
        origin = "country.name",
        destination = "iso3c"
      ),
      iso_a3
    )
  )

# Merge ---------------------------------------------------------------

map_data <- world %>%
  left_join(
    vdem_2025,
    by = c("iso_a3" = "iso3c")
  )

# Mapa ----------------------------------------------------------------

mapa <- ggplot(map_data) +
  
  geom_sf(
    aes(fill = v2x_polyarchy),
    color = "grey97",
    linewidth = 0.06
  ) +
  
  scale_fill_gradientn(
    colours = c(
      "#67001f",
      "#d6604d",
      "#f7f7f7",
      "#4393c3",
      "#053061"
    ),
    values = scales::rescale(
      c(0, 0.25, 0.50, 0.75, 1)
    ),
    limits = c(0, 1),
    breaks = seq(0, 1, 0.25),
    labels = scales::number_format(
      accuracy = 0.01
    ),
    na.value = "#f0f0f0",
    name = "Índice de Democracia"
  ) +
  
  coord_sf(
    crs = "+proj=robin",
    expand = FALSE,
    clip = "off"
  ) +
  
  labs(
    title = "Índice de Democracia no Mundo (2025)",
    caption = "Fonte: V-Dem Institute (2025). Elaboração própria."
  ) +
  
  guides(
    fill = guide_colorbar(
      direction = "vertical",
      title.position = "right",
      
      title.theme = element_text(
        angle = 270,
        face = "bold",
        size = 10,
        colour = "black",
        hjust = 0.5,
        vjust = 0.5
      ),
      
      ticks = TRUE,
      ticks.colour = "black",
      
      frame.colour = "black",
      frame.linewidth = 0.3,
      
      barheight = unit(11, "cm"),
      barwidth = unit(0.5, "cm")
    )
  ) +
  
  theme_void(base_family = "sans") +
  
  theme(
    
    legend.ticks = element_line(
      colour = "black",
      linewidth = 0.5
    ),
    
    plot.title = element_text(
      size = 20,
      face = "bold",
      colour = "black",
      hjust = 0.5,
      margin = margin(b = 15)
    ),
    
    plot.subtitle = element_text(
      size = 12,
      colour = "grey35",
      hjust = 0.5,
      margin = margin(b = 20)
    ),
    
    plot.caption = element_text(
      size = 9,
      colour = "black",
      hjust = 0,
      margin = margin(t = 15)
    ),
    
    legend.position = "right",
    
    legend.title = element_text(
      size = 10,
      face = "bold",
      colour = "black",
      margin = margin(l = 15)
    ),
    
    legend.text = element_text(
      size = 9,
      colour = "black"
    ),
    
    legend.background = element_blank(),
    
    legend.box.margin = margin(
      l = 20,
      r = 5
    ),
    
    panel.background = element_rect(
      fill = "white",
      colour = NA
    ),
    
    plot.background = element_rect(
      fill = "white",
      colour = NA
    ),
    
    plot.margin = margin(
      t = 15,
      r = 30,
      b = 15,
      l = 30
    )
  )

# Visualizar ----------------------------------------------------------

mapa

# Exportação ----------------------------------------------------------

ggsave(
  filename = "mapa_democracia_vdem_2025.png",
  plot = mapa,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)
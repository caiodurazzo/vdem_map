## Mapa mundial do V-Dem ##

# Pacotes #

pacman::p_load(tidyverse,
               sf,
               rnaturalearth,
               rnaturalearthdata,
               countrycode,
               plotly,
               ggrepel,
               vdemdata)

# Dados #

vdem_data <- 
  vdem


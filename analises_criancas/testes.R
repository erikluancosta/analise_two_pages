library(sf)
source('conectar/conectar.R')
con <- conectar('aws2')

df <- sf::st_read(con, query = '
          select 
            lv.*, rlgp.*, rsv.*, es.nome_fantasia, esg.geometria as geo_cnes, rl.id_estabelecimento_saude from linha_vida lv
          left join registro_linkage_geo_pessoa rlgp using (id_registro_linkage)
          left join rotas_sinan_viol rsv using (id_registro_linkage)
          left join registro_linkage rl using (id_registro_linkage)
          left join estabelecimento_saude_geo esg using (id_estabelecimento_saude)
          left join estabelecimento_saude es using (id_estabelecimento_saude)
          where rsv.geometry is not null;
                  ')


df <- df |> filter(nu_idade_anos <20)
# Mapa de linha conectando os pontos
library(leaflet)
library(sf)

# garanta que tudo está no mesmo CRS (WGS84 = EPSG:4326)
df <- st_transform(df, 4326)

# objetos separados
linhas_sf <- df  # já vem como LINESTRING
cnes_sf   <- st_sf(id = df$id_estabelecimento_saude,
                   geometry = st_transform(df$geo_cnes, 4326))
geo_sf    <- st_sf(nome_fantasia = df$nome_fantasia,
                   geometry = st_transform(df$geometria, 4326))

# mapa
leaflet() %>%
  addTiles() %>%
  addPolylines(data = linhas_sf, color = 'blue', weight = 2, opacity = 0.5) %>%
  addCircleMarkers(data = cnes_sf,
                   color = 'red', radius = 3, fillOpacity = 0.8) %>%
  addCircleMarkers(data = geo_sf,
                   color = 'green', radius = 5, fillOpacity = 0.8,
                   label = ~nome_fantasia)
  




linhas_sf <- df %>% st_transform(4326)  # já são LINESTRING

cnes_sf <- st_as_sf(df, 
                    coords = c("geo_cnes"), 
                    crs = 4326)  # garante POINT válido

geo_sf <- st_sf(nome_fantasia = df$nome_fantasia,
                geometry = df$geometria,
                texto_final = df$texto_final,
                crs = st_crs(df)) %>%
  st_transform(4326)


cnes_sf <- st_sf(id = df$id_estabelecimento_saude,
                 geometry = st_transform(df$geo_cnes, 4326),
                 nome_fantasia = df$nome_fantasia)


library(htmltools)

leaflet() %>%
  addProviderTiles("CartoDB.Positron") %>%
  
  # pontos com HTML no texto_final
  addCircleMarkers(
    data = geo_sf,
    color = '#FFC73B', radius = 0.5, fillOpacity = 1,
    label = ~lapply(texto_final, HTML),  # interpreta HTML no label
    labelOptions = labelOptions(
      style = list("background-color" = "white",
                   "border" = "1px solid grey",
                   "padding" = "4px"),
      direction = "auto"
    )
  ) %>%
  
  addPolylines(
    data = linhas_sf$geometry,
    color = '#121E87', weight = 0.9, opacity = 0.3
  ) %>%
  
  addCircleMarkers(
    data = cnes_sf,
    color = '#FF5054', radius = 1, fillOpacity = 1,
    label = ~nome_fantasia
  )


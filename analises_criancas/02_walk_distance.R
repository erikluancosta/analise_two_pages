library(sf)
library(osrm)
library(dplyr)
source('conectar/conectar.R')

con <- conectar('aws2')
rm(conectar)

# --- 1. Carregar dados do banco ---
dados <- dbGetQuery(con, "
SELECT rl.id_registro_linkage,
       rl.id_unico,
       rl.id_pareamento,
       rl.id_pessoa,
       rl.banco,
       st_distance(rlg.geometria::geography, esg.geometria::geography) AS distancia_reta,
       ST_AsBinary(rlg.geometria) as geometria_residencia,
       ST_AsBinary(esg.geometria) as geometria_cnes
FROM registro_linkage rl
JOIN registro_linkage_geo_pessoa rlg USING (id_registro_linkage)
JOIN estabelecimento_saude es USING (id_estabelecimento_saude)
JOIN estabelecimento_saude_geo esg USING (id_estabelecimento_saude)
LEFT JOIN rotas_sinan_viol rsv on rsv.id_registro_linkage = rl.id_registro_linkage 
--JOIN pessoa_publica pp USING (id_pessoa)
WHERE rl.banco = 'SINAN_VIOL' and rsv.geometry IS NULL;
")

# --- 2. Converter geometrias para lon/lat ---
resid_sf <- st_as_sfc(dados$geometria_residencia, crs = 4326)
cnes_sf  <- st_as_sfc(dados$geometria_cnes, crs = 4326)

dados <- dados %>%
  mutate(
    lon_resid = st_coordinates(resid_sf)[,1],
    lat_resid = st_coordinates(resid_sf)[,2],
    lon_cnes  = st_coordinates(cnes_sf)[,1],
    lat_cnes  = st_coordinates(cnes_sf)[,2],
    distancia_car = NA_real_
  )

# --- Função OSRM que retorna distância, tempo e geometria ---
calc_osrm <- function(lon1, lat1, lon2, lat2) {
  rota <- tryCatch({
    osrmRoute(
      src = c(lon1, lat1),
      dst = c(lon2, lat2),
      overview = "full",       # precisa do shape
      osrm.profile = "car"     # use "foot" se disponível
    )
  }, error = function(e) NULL)
  
  if (!is.null(rota) && all(c("distance", "duration") %in% names(rota))) {
    return(list(
      distancia_m = rota$distance * 1000,     # km -> metros
      tempo_min   = rota$duration,            # já vem em minutos
      geometria   = st_geometry(rota)         # linha da rota
    ))
  } else {
    return(list(distancia_m = NA_real_,
                tempo_min = NA_real_,
                geometria = st_sfc(st_linestring())))  # vazio
  }
}

# --- Exemplo aplicando no seu data.frame ---
# Inicializar as colunas
dados$distancia_car <- NA_real_
dados$tempo_car     <- NA_real_
dados$geom_rota         <- st_sfc(lapply(1:nrow(dados), function(x) st_linestring()), crs = 4326)

# Loop em blocos
batch_size <- 50
n <- nrow(dados)

for (i in seq(1, n, by = batch_size)) {
  idx <- i:min(i + batch_size - 1, n)
  cat("Processando linhas", i, "até", max(idx), "...\n")
  
  res_list <- mapply(
    calc_osrm,
    dados$lon_resid[idx],
    dados$lat_resid[idx],
    dados$lon_cnes[idx],
    dados$lat_cnes[idx],
    SIMPLIFY = FALSE
  )
  
  dist_car  <- sapply(res_list, `[[`, "distancia_m")
  tempo_car <- sapply(res_list, `[[`, "tempo_min")
  geom_rota <- do.call(c, lapply(res_list, `[[`, "geometria"))
  st_crs(geom_rota) <- 4326
  
  df_lote <- data.frame(
    id_registro_linkage = dados$id_registro_linkage[idx],
    distancia_reta = dados$distancia_reta[idx],
    distancia_car  = dist_car,
    tempo_car      = tempo_car
  )
  df_lote <- st_as_sf(df_lote, geometry = geom_rota)
  
  st_write(df_lote, con, "rotas_sinan_viol", append = TRUE)
  
  Sys.sleep(1)
}
# --- Agora seu data.frame tem:
# dados$distancia_car -> distância em metros
# dados$tempo_car     -> duração em minutos
# dados$geom_rota         -> geometria da rota (linha)
# --- 3. Salvar resultados ---


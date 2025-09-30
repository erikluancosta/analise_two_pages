source('global.R')

# Linha da vida filtrada para crianças e adolescentes
linha_vida_criancas <- dbGetQuery(
  con,
  '
    select lv.id_pessoa
  	 , lv.texto_final
  	 , lv.id_registro_linkage
  	 , lv.id_unico
  	 , lv.id_pareamento
  	 , lv.nu_idade_anos
  	 , lv.banco
  	 , lv.ano 
  	 , lv.les_autop
  	 , lv."FL_SIH" 
  	 , lv."FL_SINAN_IEXO"
  	 , lv."FL_SINAN_VIOL" 
  	 , lv."FL_SIM" 
  	 , lv.ds_bairro_res 
  	 , lv.fl_viol_fisic 
  	 , lv.fl_viol_psico 
  	 , lv.fl_viol_tort 
  	 , lv.fl_viol_sexu 
  	 , lv.fl_viol_traf 
  	 , lv.fl_viol_finan 
  	 , lv.fl_viol_negli 
  	 , lv.fl_viol_infan 
  	 , lv.fl_viol_legal 
  	 , lv.fl_viol_outr 
  	 , lv.dt_evento_inicio 
  	 , lv.dt_evento_fim 
  	 , lv.dt_registro 
  	 , lv.dt_comum 
  	 , lv.fl_les_autop
  	 , p.raca_cor as ds_raca_padronizada 
  	 , p.sexo as sg_sexo 
  	 , p.orientacao_sexual 
  	 , p.identidade_genero 
	 , ST_Y(rlgp.geometria)::float as lat_pessoa
     , ST_X(rlgp.geometria)::float as long_pessoa
     , rl.id_estabelecimento_saude 
     , ST_Y(esg.geometria)::float as lat_estab
     , ST_X(esg.geometria)::float as long_estab
from linha_vida lv 
left join pessoa p on p.id_pessoa = lv.id_pessoa 
left join registro_linkage rl on lv.id_registro_linkage = rl.id_registro_linkage 
left join estabelecimento_saude_geo esg on esg.id_estabelecimento_saude = rl.id_estabelecimento_saude 
left join registro_linkage_geo_pessoa rlgp on lv.id_registro_linkage = rlgp.id_registro_linkage 
where ano::numeric between 2016 and 2022
  	and nu_idade_anos::numeric < 20
  '
)

# Meninas com violência e hospitalização por parto
load("linha_da_vida/bases_temp/linha_da_vida_meninas.RData")

# Adicionando marcadores
linha_vida_criancas <- linha_vida_criancas |> 
  mutate(
    viol_parto = ifelse(id_unico %in% linha_vida_meninas$id_unico, 1, 0)
  )


linha_vida_meninas<-linha_vida_criancas


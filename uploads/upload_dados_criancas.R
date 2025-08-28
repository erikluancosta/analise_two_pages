source('global.R')

load('dados/linkage_rn_0a9_10a19.Rdata')
load('dados/linkage_recife_16_22.RData')
load('dados/icd_map_ufmg.RData')

cid10 <- dbGetQuery(
  con,
  'SELECT "SUBCAT" as cd_diag_pri, "CAPITULO" as ds_cap_diag_pri FROM cid10'
)


# Dados de CID 10 da UFMG
icd_map <- icd_map |> 
  rename(
    'ds_diag_pri'= CIDBR_RESUMIDO_EXTERNAS
  ) |> 
  select(icd_code_4, ds_diag_pri) 


linkage_recife_16_22 <- linkage_recife_16_22 |> 
  mutate(cd_diag_pri = str_trim(cd_diag_pri)) |>
  left_join(icd_map, by = c('cd_diag_pri' = 'icd_code_4')) |> 
  left_join(cid10, by = 'cd_diag_pri')


# Analise de hospitalizações de crianças e adolescentes
analise_hosp_crianças <- linkage_recife_16_22 |>
  select(banco, cd_diag_pri, ds_diag_pri, ds_cap_diag_pri,nu_idade_anos, FL_SINAN_VIOL, FL_SIM, FL_SIH) |> 
  mutate(nu_idade_anos = as.numeric(nu_idade_anos)) |>  
  filter(banco == 'SIH',nu_idade_anos <=19) |> 
  mutate(
    faixa_etaria_nova = case_when(
      is.na(nu_idade_anos)              ~ "Ignorado",
      nu_idade_anos < 1                 ~ "Menores de 1 ano",
      nu_idade_anos >= 1 & nu_idade_anos <= 4  ~ "01 a 4 anos",
      nu_idade_anos >= 5 & nu_idade_anos <= 9  ~ "05 a 9 anos",
      nu_idade_anos >= 10 & nu_idade_anos <= 14 ~ "10 a 14 anos",
      nu_idade_anos >= 15 & nu_idade_anos <= 19 ~ "15 a 19 anos",
      TRUE ~ "Ignorado"
    )
  ) 


hosp_14 <- analise_hosp_crianças |> 
  filter(nu_idade_anos<=14) |> 
  tab_2(ds_cap_diag_pri, FL_SINAN_VIOL, pct=T) 


hosp_19 <- analise_hosp_crianças |> 
  filter(nu_idade_anos>14, nu_idade_anos <20) |> 
  tab_2(ds_cap_diag_pri, FL_SINAN_VIOL, pct=T) 







# Testes para faixa etária
linkage_recife_16_22 |>
  mutate(nu_idade_anos = as.numeric(nu_idade_anos)) |>
  filter(nu_idade_anos <20 | is.na(nu_idade_anos), FL_SINAN_VIOL==1) |>
  select(id_pessoa,faixa_etaria) |>
  distinct() |> 
  tab_1(faixa_etaria) |> 
  arrange(faixa_etaria)


# Causas de óbito
linkage_recife_16_22 |> 
  mutate(nu_idade_anos = as.numeric(nu_idade_anos)) |>
  filter(nu_idade_anos <20, banco == 'SIM', FL_SINAN_VIOL==1) |>
  select(id_pessoa, cd_causabas) |> tab_1(cd_causabas)
  



# Testes de faixa etária nova
linkage_recife_16_22 |> 
  mutate(nu_idade_anos = as.numeric(nu_idade_anos),
         ano = as.character(ano)) |> 
  filter(banco == 'SINAN_VIOL', nu_idade_anos <=19) |> 
  mutate(
    faixa_etaria_nova = case_when(
      is.na(nu_idade_anos)              ~ "Ignorado",
      nu_idade_anos < 1                 ~ "Menores de 1 ano",
      nu_idade_anos >= 1 & nu_idade_anos <= 4  ~ "01 a 4 anos",
      nu_idade_anos >= 5 & nu_idade_anos <= 9  ~ "05 a 9 anos",
      nu_idade_anos >= 10 & nu_idade_anos <= 14 ~ "10 a 14 anos",
      nu_idade_anos >= 15 & nu_idade_anos <= 19 ~ "15 a 19 anos",
      TRUE ~ "Ignorado"
    )
  ) |> 
  tab_2(faixa_etaria_nova, sg_sexo) |> 
    arrange(faixa_etaria_nova)








# Faixa etária certa
linkage_recife_16_22 |>
  mutate(nu_idade_anos = as.numeric(nu_idade_anos)) |>
  group_by(id_pessoa) |> 
  mutate(primeira_idade = suppressWarnings(min(nu_idade_anos, na.rm = TRUE))) |>
  mutate(primeira_idade = ifelse(is.infinite(primeira_idade), NA, primeira_idade)) |>
  ungroup() |> 
  mutate(
    faixa_etaria_nova = case_when(
      is.na(primeira_idade)              ~ "Ignorado",
      primeira_idade < 1                 ~ "Menores de 1 ano",
      primeira_idade >= 1 & primeira_idade <= 4  ~ "01 a 4 anos",
      primeira_idade >= 5 & primeira_idade <= 9  ~ "05 a 9 anos",
      primeira_idade >= 10 & primeira_idade <= 14 ~ "10 a 14 anos",
      primeira_idade >= 15 & primeira_idade <= 19 ~ "15 a 19 anos",
      TRUE ~ "Ignorado"
    )
  ) |>
  filter(nu_idade_anos < 20, banco=='SINAN_VIOL') |>
  select(id_pessoa, faixa_etaria_nova) |>
  distinct() |> 
  tab_1(faixa_etaria_nova)


# Violência sexual: 3522 pessoas (todas as pessoas do banco com viol_sexu ==1 )
linkage_recife_16_22 |>
  mutate(nu_idade_anos = as.numeric(nu_idade_anos)) |>
  filter(FL_VIOL_SEXU==1) |>
  select(id_pessoa,faixa_etaria) |>
  distinct() |> 
  tab_1(faixa_etaria) |> 
  arrange(faixa_etaria)


linkage_recife_16_22 |> 
  select(cd_diag_pri, nu_idade_anos, id_pessoa) 
  
# Subir todas as linhas
# 

linkage_recife_16_22 |> 
  filter(nu_idade_anos < 20,
         banco == 'SINAN_VIOL') |>
  tab_1(sg_sexo)

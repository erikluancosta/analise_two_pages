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

upload <- linkage_recife_16_22 |> 
  select(id_pessoa, id_pareamento, id_pessoa, ds_raca, nu_idade_anos, sg_sexo,
         nu_idade_mae_anos, banco, cd_diag_pri, ds_diag_pri,  ds_cap_diag_pri,
         cd_causabas, starts_with('viol_'),FL_SINAN_VIOL, FL_SIM, FL_SIH, FL_SINAN_IEXO, FL_VIOL_SEXU)


# colocando no banco de dados
dbWriteTable(
  con,
  'two_pages',
  upload,
  overwrite = TRUE,
  row.names = FALSE
)



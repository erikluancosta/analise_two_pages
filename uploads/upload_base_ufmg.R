source('global.R')
load('dados/icd_map_ufmg.RData')


dbWriteTable(
  con,
  "cid10_ufmg",
  icd_map,
  overwrite= TRUE
)

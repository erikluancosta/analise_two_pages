source('analises_criancas/00_criacao_base.R')
rm(viol, sim, sih, iexo, df, registro_linkage)

# Base para criar a flag de violências interpessoal
fl_viol <- df2 |> 
  filter(banco == 'SINAN_VIOL', les_autop==2, viol_sexu==1) |>
  distinct(id_pessoa)

sih_parto <- df2 |> 
  filter(banco == 'SIH', str_starts(cd_diag_pri, "O")) |>
  distinct(id_pessoa)

df3 <- df2 %>%
  arrange(id_pessoa, dt_registro)  |>    # garante a ordem temporal
  group_by(id_pessoa) |> 
  mutate(
    data_evento_anterior = lag(dt_registro, 1),
    diff_evento_anterior = dt_registro - data_evento_anterior
  ) |> 
  ungroup() |> 
  mutate(fl_violencia_interp_sexu = ifelse(id_pessoa %in% fl_viol$id_pessoa, 1, 0),
         sih_partos = ifelse(id_pessoa %in% sih_parto$id_pessoa, 1, 0)) |> 
  select(id_unico, id_pessoa, dt_registro, data_evento_anterior, diff_evento_anterior, banco, dt_evento_inicio,
         les_autop, ds_circunstan, cd_causabas, ds_causabas, fl_violencia_interp_sexu,
         cd_diag_pri, ds_cap_diag_pri, recem_nasc.y, id_pessoa_filho, 
         id_pessoa_mae, ag_espec, nu_idade_anos, ds_procedimento,
         starts_with('viol_'), starts_with('rel_'), starts_with('proc_'), starts_with('enc_'),
         rede_enc_sau, assit_soc_creas, atend_enc_mulh, cons_enc_tutela, mpu_enc_mpu, deleg_enc_cria,
         deleg_enc_mulh, deleg_enc_deleg, infan_enc_juv, rede_educa, dir_human, defen_publ         
  )


df4 <- df3 |>
  mutate(sih_partos = ifelse(id_pessoa %in% sih_parto$id_pessoa, 1, 0)) |>
  filter(fl_violencia_interp_sexu==1, sih_partos==1) |> 
  select(id_unico, id_pessoa, nu_idade_anos, everything()) |> 
  mutate(diff_evento_anterior = ifelse(is.na(diff_evento_anterior), -1, diff_evento_anterior))


#source('analises_criancas/linha_da_vida_base.R')

load('linha_da_vida/bases_temp/linha_vida.RData')

linha_vida_meninas <- df_linha_vida |> 
  filter(id_pessoa %in% df4$id_pessoa)

save(linha_vida_meninas, file="linha_da_vida/bases_temp/linha_da_vida_meninas.RData")

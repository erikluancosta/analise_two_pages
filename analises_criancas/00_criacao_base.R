source('global.R')


# DADOS DE VIOLêNCIAS
viol <- dbGetQuery(
  con,
  "
  SELECT
      id_unico, id_registro_linkage, banco, local_ocor, ds_raca, dt_nasc, sg_sexo,
      ano::NUMERIC, nu_idade_anos, cd_cnes_unid_not::NUMERIC as cd_cnes, ds_bairro_res, out_vezes, les_autop,
      viol_fisic, viol_psico, viol_tort, viol_sexu, viol_traf, viol_finan
      viol_negli, viol_infan, viol_legal, viol_outr, viol_espec, viol_motiv, 
      ag_forca, ag_enfor, ag_objeto, ag_corte, ag_quente, ag_enven, ag_fogo,
      ag_ameaca, ag_outros, ag_espec, sex_assedi, sex_estupr, sex_pudor, sex_porno,
      sex_explo, sex_outro, pen_oral, pen_anal, pen_vagina, proc_dst, 
      proc_hiv, proc_hepb, proc_sang, proc_semen, proc_vagin, proc_contr, proc_abort,
      rel_sexual, rel_pai, rel_mae, rel_pad, rel_conj, rel_excon, rel_namo, rel_exnam,
      rel_filho, rel_desco, rel_irmao, rel_conhec,  rel_cuida, rel_patrao, rel_inst, 
      rel_pol, rel_propri, rel_outros, rel_espec, rel_trab, rel_cat, rel_mad, enc_saude,
      enc_tutela, enc_vara, enc_abrigo, enc_sentin, enc_deam, enc_dpca, enc_deleg,
      enc_mpu, enc_mulher, enc_creas, enc_iml, enc_outr, enc_espec, autor_sexo,
      autor_alco,	classi_fin, evolucao,	dt_obito,	recem_nasc,
      rede_sau, assist_soc, rede_educa, atend_mulh, deleg_idos, dir_human, mpu, 
      deleg_cria, deleg_mulh, deleg, infan_juv, defen_publ
	FROM tratado_sinan_viol
  "
)

sim <- dbGetQuery(
  con,
  '
  SELECT sim.id_unico, sim.id_registro_linkage,	sim.banco,
  	sim.ds_raca, sim.sg_sexo,	sim.dt_nasc, sim.nu_idade_anos,
  	sim.ano::NUMERIC, sim.ds_bairro_res, sim.dt_obito,	sim.dt_atestado,
  	sim.cd_cnes_unid_not::NUMERIC as cd_cnes, sim.cd_causabas, cid."CIDBR_RESUMIDO_EXTERNAS" as ds_causabas
	FROM tratado_sim sim
	LEFT JOIN cid10_ufmg cid ON sim.cd_causabas = cid.icd_code_4
  '
)

iexo <- dbGetQuery(
  con,
  "
  SELECT
    id_unico, id_registro_linkage, banco, ds_raca, dt_nasc,
    sg_sexo, nu_idade_anos, ano::NUMERIC, cd_cnes_unid_not::NUMERIC, dt_sin_pri, ds_bairro_res,
    cd_cnes::NUMERIC, dt_internacao, uf_hosp, cd_hospitalizacao, ds_hospital, cd_diag_conf,
    dt_obito, dt_encerra, ds_agente_tox, ds_loc_expo, ds_cd_via1, ds_via_2,
    ds_circunstan, ds_tpexp, ds_tpatend, ds_classi_fin, ds_evolucao, recem_nasc	
  FROM tratado_sinan_iexo
  "
)


sih <- dbGetQuery(
  con,
  '
  SELECT
    sih.id_unico, sih.id_registro_linkage, sih.banco, sih.ds_raca, sih.sg_sexo, sih.dt_nasc,
    sih.nu_idade_anos, sih.ano::NUMERIC, sih.cd_cnes::NUMERIC, sih.dt_internacao, sih.dt_saida, sih.cd_proc_solicitado,
    sih.cd_procedimento, sih.cd_mot_saida, sih.ds_bairro_res, sih.cd_complexidade, sih.cd_financiamento,
    sih.cd_diag_pri, sih.cd_diag_sec, sih.cd_diag_sec_1, sih.cd_diag_comp, sih.diag_obito, sih.recem_nasc,
    cid."CIDBR_RESUMIDO_EXTERNAS" as ds_cap_diag_pri
  FROM tratado_sih sih
  LEFT JOIN cid10_ufmg cid ON sih.cd_diag_pri = cid.icd_code_4
  '
)

df <- bind_rows(iexo, viol, sim, sih)


registro_linkage <- dbGetQuery(
  con,
  "
  SELECT 
      id_unico, id_pessoa, dt_evento_inicio,
      dt_evento_fim, dt_registro, recem_nasc,
      id_pessoa_mae, id_pessoa_filho
  FROM registro_linkage_sinasc
  WHERE banco <> 'ESUS_APS'
  "
)

# Recorte temporal
df2 <- df |> 
  left_join(registro_linkage, by='id_unico') |> 
  filter(ano>=2016, ano<=2022) |> 
  select(id_pessoa, everything())




fl_viol <- df2 |> 
  filter(banco == 'SINAN_VIOL', les_autop==2) |>
  distinct(id_pessoa) # Tratar les_autop pela categoria de rel_*


df3 <- df2 |> 
  mutate(fl_sinan_viol = ifelse(id_pessoa %in% fl_viol$id_pessoa, 1, 0)) |> 
  group_by(id_pessoa, dt_registro) |> 
  mutate(mesmo_dia = ifelse(n() > 1, TRUE, FALSE)) |> 
  ungroup() |> 
  select(id_unico, id_pessoa, banco, dt_nasc, dt_registro, 
         mesmo_dia, les_autop, ds_circunstan, cd_causabas, ds_causabas,
         cd_diag_pri, ds_cap_diag_pri, recem_nasc.y, id_pessoa_filho, id_pessoa_mae, fl_sinan_viol) |> 
  filter(fl_sinan_viol==1)



a <- df2 |> 
  filter(id_pessoa%in%c(77347))

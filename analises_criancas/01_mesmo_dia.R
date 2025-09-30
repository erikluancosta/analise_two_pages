source('analises_criancas/00_criacao_base.R')
# df2 gerado é o recorte de idade 0 a 19, anos de 2016 a 2022
rm(viol, sim, sih, iexo, registro_linkage)

# Base para criar a flag de violências interpessoal
fl_viol <- df2 |> 
  filter(banco == 'SINAN_VIOL', les_autop==2) |>
  distinct(id_pessoa) # Tratar les_autop pela categoria de rel_*

# Base para criar a flag de intoxicações por circunstâncias especiais
fl_iexo <- df2 |> 
  filter(banco == 'SINAN_IEXO', ds_circunstan %in% c('Violência / homicídio', 'Tentativa de aborto')) |> 
  distinct(id_pessoa, id_unico)


# Tentativa com as mesmas datas
df3 <- df2 |>
  mutate(
    fl_sinan_viol = if_else(id_pessoa %in% fl_viol$id_pessoa, 1L, 0L),
    fl_iexo_inter = if_else(id_pessoa %in% fl_iexo$id_pessoa, 1L, 0L),
    les_autop = suppressWarnings(as.integer(les_autop))  # força numérico
  ) |>
  dplyr::add_count(id_pessoa, dt_evento_inicio, name = "n_evento") |>
  dplyr::add_count(id_pessoa, dt_registro,       name = "n_registro") |>
  
  # mínimo por pessoa e data de evento
  group_by(id_pessoa, dt_evento_inicio) |> 
  mutate(les_autop = if (all(is.na(les_autop))) NA_integer_ else min(les_autop, na.rm = TRUE)) |> 
  ungroup() |> 
  
  # mínimo por pessoa e data de registro
  group_by(id_pessoa, dt_registro) |> 
  mutate(les_autop = if (all(is.na(les_autop))) NA_integer_ else min(les_autop, na.rm = TRUE)) |> 
  ungroup() |>
  
  mutate(
    mesmo_dia_evento   = n_evento   > 1,
    mesmo_dia_registro = n_registro > 1,
    mesmo_dia = mesmo_dia_evento | mesmo_dia_registro
  ) |>
  select(
    id_unico, id_pessoa, banco, dt_nasc, dt_registro, dt_evento_inicio,
    mesmo_dia, les_autop, ds_circunstan, cd_causabas, ds_causabas,
    cd_diag_pri, ds_cap_diag_pri, recem_nasc.y, id_pessoa_filho, 
    id_pessoa_mae, fl_sinan_viol, ag_espec, nu_idade_anos, ds_procedimento,
    starts_with('viol_'), starts_with('rel_'), starts_with('proc_'), starts_with('enc_'),
    rede_enc_sau, assit_soc_creas, atend_enc_mulh, cons_enc_tutela, mpu_enc_mpu, deleg_enc_cria,
    deleg_enc_mulh, deleg_enc_deleg, infan_enc_juv, rede_educa, dir_human, defen_publ
  ) |>
  filter(fl_sinan_viol == 1, mesmo_dia == TRUE, les_autop != 1)

# Registros por banco
reg_banco <- df3 |> 
  tab_1(banco)
rm(reg_banco)

# Resultado da observação. Coletando as causas de de hospitalização e óbito
causas <- df3 |> 
  filter(!(banco%in%c("SINAN_VIOL",'SINAN_IEXO'))) |> 
  mutate(causa_final = coalesce(ds_causabas,ds_cap_diag_pri, ds_circunstan)) |> 
  tab_2(causa_final, banco)
rm(causas)

causas_idade_sim <- df3 |> 
  filter(!(banco%in%c("SINAN_VIOL",'SINAN_IEXO', 'SIM'))) |> 
  mutate(causa_final = coalesce(ds_causabas,ds_cap_diag_pri, ds_circunstan)) |> 
  tab_2(causa_final, nu_idade_anos)


## SIH E SINAN VIOLENCIAS
# pega todos os id_pessoa que possuem algum registro de violência e diagnóstico de hosp
ids_respiratorio <- df3 |> 
  filter(!is.na(ds_cap_diag_pri),
         #str_detect(ds_cap_diag_pri, "J00-J99 Aparelho respiratório")
  ) |> 
  distinct(id_pessoa)

# mantém todos os registros dessas pessoas
hospitalizacoes_viol <- df3 |> 
  filter(id_pessoa %in% ids_respiratorio$id_pessoa)


# Detecção de violências de negligência na hospitalização - campos abertos
sih_viol <- hospitalizacoes_viol |>
  group_by(id_pessoa, dt_registro) |> 
  tidyr::fill(ds_cap_diag_pri, .direction = "downup") |>
  tidyr::fill(cd_diag_pri, .direction = "downup") |>
  tidyr::fill(ds_procedimento, .direction = "downup") |>
  
  ungroup() |> 
  
  group_by(id_pessoa, dt_evento_inicio) |> 
  tidyr::fill(ds_cap_diag_pri, .direction = "downup") |>
  tidyr::fill(cd_diag_pri, .direction = "downup") |>
  tidyr::fill(ds_procedimento, .direction = "downup") |>
  
  ungroup() |>  
  
  # manter só o que tem algo escrito
  # filter(!is.na(ag_espec)) |>
  # normaliza: maiúsculas e sem acentos (fica mais fácil lidar com typos)
  mutate(ag_espec_norm = str_to_upper(stri_trans_general(ag_espec, "Latin-ASCII"))) |>
  mutate(
    ag_espec_ajustado = case_when(
      # 1) Documentação civil ausente (certidão/registro)
      str_detect(ag_espec_norm, "(CERTIDAO|REGISTRO)\\s*DE\\s*NASC") ~ "Documentação civil ausente",
      
      # 2) Vacinação em atraso (vacinas/vacinacao/vaci)
      str_detect(ag_espec_norm, "VACIN|VACI") ~ "Vacinação em atraso",
      
      # 3) Negligência / Omissão / Negação de cuidados/direitos
      str_detect(ag_espec_norm, "NEGLIG|NEGLIC|OMISSA?O\\s*DE\\s*CUIDAD|NEGACAO\\s*DE\\s*(CUIDAD|DIREIT)") ~ 
        "Negligência / omissão / negação de cuidados/direitos",
      
      # 4) Não matriculada / evasão
      str_detect(ag_espec_norm, "MATRICUL|EVASAO") ~ "Não matriculada / evasão",
      
      # fallback
      TRUE ~ "Outro/Indefinido"
    )
  ) |>
  select(-ag_espec_norm) |>
  mutate(banco=ifelse(banco=='SINAN_VIOL', "SINAN", banco), cons_ido = NA, deleg_idos= NA) |> 
  # tabela
  # tab_2(ag_espec_ajustado, ds_cap_diag_pri) # RELACAO DE NEGLIGENCIA E HOSPITALIZACAO
  # vitaltable::tab_cat_sinan(vitaltable::viol, "ds_cap_diag_pri") #SIH E TIPO DE VIOLENCIA
  # vitaltable::tab_cat_sinan(rel, "ds_cap_diag_pri") #SIH E TIPO DE RELACAO COM O AGRESSOR
  #vitaltable::tab_cat_sinan(enc, "ds_cap_diag_pri") #SIH E TIPO DE ENCAMINHAMENTO
  vitaltable::tab_cat_sinan(viol, "ds_procedimento") #SIH E TIPO DE PROCEDIMENTO




# pega todos os id_pessoa que possuem algum registro respiratório
ids_obito <- df3 |> 
  filter(!is.na(ds_causabas),
         #str_detect(ds_cap_diag_pri, "J00-J99 Aparelho respiratório")
  ) |> 
  distinct(id_pessoa)

# mantém todos os registros dessas pessoas
obitos_viol <- df3 |> 
  filter(id_pessoa %in% ids_obito$id_pessoa)


# Detecção de violências de negligência na hospitalização - campos abertos
ob_sinan <- obitos_viol |>
  group_by(id_pessoa, dt_registro) |> 
  tidyr::fill(ds_causabas, .direction = "downup") |>
  ungroup() |>
  group_by(id_pessoa, dt_evento_inicio) |> 
  tidyr::fill(ds_causabas, .direction = "downup") |>
  ungroup() |> 
  # manter só o que tem algo escrito
  #filter(!is.na(ag_espec)) |>
  # normaliza: maiúsculas e sem acentos (fica mais fácil lidar com typos)
  mutate(ag_espec_norm = str_to_upper(stri_trans_general(ag_espec, "Latin-ASCII"))) |>
  mutate(
    ag_espec_ajustado = case_when(
      # 1) Documentação civil ausente (certidão/registro)
      str_detect(ag_espec_norm, "(CERTIDAO|REGISTRO)\\s*DE\\s*NASC") ~ "Documentação civil ausente",
      
      # 2) Vacinação em atraso (vacinas/vacinacao/vaci)
      str_detect(ag_espec_norm, "VACIN|VACI") ~ "Vacinação em atraso",
      
      # 3) Negligência / Omissão / Negação de cuidados/direitos
      str_detect(ag_espec_norm, "NEGLIG|NEGLIC|OMISSA?O\\s*DE\\s*CUIDAD|NEGACAO\\s*DE\\s*(CUIDAD|DIREIT)") ~ 
        "Negligência / omissão / negação de cuidados/direitos",
      
      # 4) Não matriculada / evasão
      str_detect(ag_espec_norm, "MATRICUL|EVASAO") ~ "Não matriculada / evasão",
      
      # fallback
      TRUE ~ "Outro/Indefinido"
    )
  ) |>
  select(-ag_espec_norm) |>
  mutate(banco=ifelse(banco=='SINAN_VIOL', "SINAN", banco)) |> 
  # tabela
  #tab_2(ag_espec_ajustado, ds_causabas)
  vitaltable::tab_cat_sinan(viol, "ds_causabas")



idade_ob <- df3 |>
  mutate(
    faixa_etaria = case_when(
      nu_idade_anos == 0         ~ "<1",
      nu_idade_anos %in% 1:4   ~ "1-4 anos",
      nu_idade_anos %in% 5:9   ~ "5-9 anos",
      nu_idade_anos %in% 10:14 ~ "10-14 anos",
      nu_idade_anos %in% 15:19 ~ "15-19 anos",
      TRUE ~ NA_character_
    )
  ) |> 
  #distinct(id_pessoa, nu_idade_anos, banco) |>
  mutate(nu_idade_anos = as.character(nu_idade_anos)) |> 
  tab_2(faixa_etaria, banco)














idade_ob <- df2 |>
  mutate(
    faixa_etaria = case_when(
      nu_idade_anos == 0         ~ "<1",
      nu_idade_anos %in% 1:4   ~ "1-4 anos",
      nu_idade_anos %in% 5:9   ~ "5-9 anos",
      nu_idade_anos %in% 10:14 ~ "10-14 anos",
      nu_idade_anos %in% 15:19 ~ "15-19 anos",
      TRUE ~ 'Ignorado'
    )
  ) |> 
  #distinct(id_pessoa, nu_idade_anos, banco) |>
  mutate(nu_idade_anos = as.character(nu_idade_anos)) |> 
  tab_2(faixa_etaria, banco)






so_sinan_viol_fem <- df2 |>
  mutate(
    faixa_etaria = case_when(
      nu_idade_anos == 0         ~ "F_<1",
      nu_idade_anos %in% 1:4   ~ "F_1-4 anos",
      nu_idade_anos %in% 5:9   ~ "F_5-9 anos",
      nu_idade_anos %in% 10:14 ~ "F_10-14 anos",
      nu_idade_anos %in% 15:19 ~ "F_15-19 anos",
      TRUE ~ 'F_Ignorado'
    ),
    banco = case_when(banco == 'SINAN_VIOL' ~ 'SINAN', TRUE ~ banco)
  ) |>
  filter(
    les_autop ==2,
    sg_sexo=='F'
  ) |> 
  #distinct(id_pessoa, nu_idade_anos, banco) |>
  #mutate(nu_idade_anos = as.character(nu_idade_anos)) |> 
  vitaltable::tab_cat_sinan(viol, "faixa_etaria", pct_reg = T) |> select(-Total) 
#select(tipo_rel, `<1`, `1-4 anos`, `5-9 anos`, `10-14 anos`, `15-19 anos`,Total)

so_sinan_viol_masc <- df2 |>
  mutate(
    faixa_etaria = case_when(
      nu_idade_anos == 0         ~ "M_<1",
      nu_idade_anos %in% 1:4   ~ "M_1-4 anos",
      nu_idade_anos %in% 5:9   ~ "M_5-9 anos",
      nu_idade_anos %in% 10:14 ~ "M_10-14 anos",
      nu_idade_anos %in% 15:19 ~ "M_15-19 anos",
      TRUE ~ 'M_Ignorado'
    ),
    banco = case_when(banco == 'SINAN_VIOL' ~ 'SINAN', TRUE ~ banco)
  ) |>
  filter(
    les_autop ==2,
    sg_sexo=='M'
  ) |> 
  #distinct(id_pessoa, nu_idade_anos, banco) |>
  #mutate(nu_idade_anos = as.character(nu_idade_anos)) |> 
  vitaltable::tab_cat_sinan(viol, "faixa_etaria", pct_reg = T) |> select(-Total) 
  #select(tipo_rel, `<1`, `1-4 anos`, `5-9 anos`, `10-14 anos`, `15-19 anos`,Total)


so_sinan_viol <- full_join(so_sinan_viol_fem, so_sinan_viol_masc) |> 
  arrange(tipo_viol) |> 
  mutate(
    tipo_viol = case_when(
      tipo_viol == 'Ignorado' ~ 'Não informado',
      TRUE ~ tipo_viol
    )
  ) |>
  select(tipo_viol, starts_with('F_'), starts_with('M_')) |> 
  pivot_longer(-tipo_viol, names_to = 'faixa_etaria', values_to = 'n') |> 
  mutate(sexo = str_sub(faixa_etaria, 1,1),
         faixa_etaria = str_remove(faixa_etaria, '^[FM]_'))

  



library(ggplot2)
library(dplyr)
library(forcats)
# Ordenação das faixas etárias e (opcional) do eixo Y
ord_faixa <- c("<1", "1-4 anos", "5-9 anos", "10-14 anos", "15-19 anos")

df_plot <- so_sinan_viol %>% 
  mutate(
    faixa_etaria = factor(faixa_etaria, levels = ord_faixa, ordered = TRUE),
    # Opcional: ordenar o eixo Y pelos maiores valores dentro de cada tipo_rel
    tipo_viol = fct_reorder(tipo_viol, n, .fun = max, .desc = FALSE)
  )

# ---------- Gráfico de bolhas ----------
# As bolhas F e M ficam lado a lado dentro de cada faixa etária,
# sem duplicar a categoria no eixo X. O deslocamento é feito com position_dodge().
a <- ggplot(
  df_plot %>%
    filter(n > 0) ,
  aes(x = faixa_etaria, y = tipo_viol, size = n, fill = sexo, color = sexo, group = sexo)
) +
  geom_point(
    shape = 21, alpha = 0.75,
    position = position_dodge(width = 0.55), stroke = 0.4
  ) +
  scale_size(range = c(3, 18), name = "Valor (n)") +
  labs(
    x = "Faixa etária",
    y = "Tipo de violência",
    title = "Violência interpessoal: faixa etária × tipo de relação, por sexo",
    subtitle = "Bolhas lado a lado para F e M; tamanho proporcional a n"
  ) +
  guides(fill = guide_legend(title = "Sexo"), color = "none") +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "right"
  ) 

a |> 
  plotly::ggplotly()

df2 |>  mutate(banco=ifelse(banco=='SINAN_VIOL', 'SINAN', banco)) |> 
  filter(banco=='SINAN') |>
  mutate(rede_enc_sau = case_when((rede_sau == "1" | enc_saude == "1") ~ 1,
                                  TRUE ~ 0),
         assit_soc_creas = case_when((assist_soc == "1" | enc_creas == "1") ~ 1,
                                     TRUE ~ 0),
         atend_enc_mulh = case_when((atend_mulh == "1" | enc_mulher == "1") ~ 1,
                                    TRUE ~ 0),
         cons_enc_tutela = case_when((cons_tutel == "1" | enc_tutela == "1") ~ 1,
                                     TRUE ~ 0),
         mpu_enc_mpu = case_when((mpu == "1" | enc_mpu == "1") ~ 1,
                                 TRUE ~ 0),
         deleg_enc_cria = case_when((deleg_cria == "1" | enc_dpca == "1") ~ 1,
                                    TRUE ~ 0),
         deleg_enc_mulh = case_when((deleg_mulh == "1" | enc_deam == "1") ~ 1,
                                    TRUE ~ 0),
         deleg_enc_deleg = case_when((deleg == "1" | enc_deleg == "1") ~ 1,
                                     TRUE ~ 0),
         infan_enc_juv = case_when((infan_juv == "1" | enc_vara == "1") ~ 1)) |>
  tab_cat_sinan(enc, 'ano')
library(dplyr)
library(ggplot2)
library(forcats)
library(stringr)
library(tidyr)
library(rlang)

gera_graf <- function(df, var = c("viol","rel","enc","proc")) {
  
  df <- df |> mutate(banco = ifelse(banco == 'SINAN_VIOL', 'SINAN', banco))
  
  var <- match.arg(var)
  
  # qual coluna de categoria sai do tab_cat_sinan
  var_col <- switch(var,
                    viol = "tipo_viol",
                    rel  = "tipo_rel",
                    enc  = "enc",
                    proc = "proc")
  
  y_lab <- switch(var,
                  viol = "Tipo de violência",
                  rel  = "Relação com o agressor",
                  enc  = "Encaminhamento",
                  proc = "Procedimento")
  
  # símbolo da coluna a ser passada ao tab_cat_sinan
  col_sym <- rlang::sym(var)
  
  # -------- F --------
  so_sinan_viol_fem <- df |>
    mutate(
      faixa_etaria = case_when(
        nu_idade_anos == 0       ~ "F_<1",
        nu_idade_anos %in% 1:4   ~ "F_1-4 anos",
        nu_idade_anos %in% 5:9   ~ "F_5-9 anos",
        nu_idade_anos %in% 10:14 ~ "F_10-14 anos",
        nu_idade_anos %in% 15:19 ~ "F_15-19 anos",
        TRUE ~ "F_Ignorado"
      ),
      banco = if_else(banco == "SINAN_VIOL", "SINAN", banco)
    ) |>
    filter(les_autop == 2, sg_sexo == "F") |>
    # >>> unquote via inject()
    rlang::inject(vitaltable::tab_cat_sinan(!!col_sym, "faixa_etaria", pct_reg = TRUE)) |>
    select(-Total)
  
  # -------- M --------
  so_sinan_viol_masc <- df |>
    mutate(
      faixa_etaria = case_when(
        nu_idade_anos == 0       ~ "M_<1",
        nu_idade_anos %in% 1:4   ~ "M_1-4 anos",
        nu_idade_anos %in% 5:9   ~ "M_5-9 anos",
        nu_idade_anos %in% 10:14 ~ "M_10-14 anos",
        nu_idade_anos %in% 15:19 ~ "M_15-19 anos",
        TRUE ~ "M_Ignorado"
      ),
      banco = if_else(banco == "SINAN_VIOL", "SINAN", banco)
    ) |>
    filter(les_autop == 2, sg_sexo == "M") |>
    rlang::inject(vitaltable::tab_cat_sinan(!!col_sym, "faixa_etaria", pct_reg = TRUE)) |>
    select(-Total)
  
  # -------- Unifica e arruma --------
  so_sinan_viol <- full_join(so_sinan_viol_fem, so_sinan_viol_masc) |>
    mutate(across(any_of(c("tipo_viol","tipo_rel","enc","proc")),
                  ~ if_else(. %in% c("Ignorado","Ignorada"), "Não informado", .))) |>
    select(any_of(c("tipo_viol","tipo_rel","enc","proc")),
           starts_with("F_"), starts_with("M_")) |>
    pivot_longer(-all_of(c("tipo_viol","tipo_rel","enc","proc")),
                 names_to = "faixa_etaria",
                 values_to = "n") |>
    mutate(
      sexo = str_sub(faixa_etaria, 1, 1),
      faixa_etaria = str_remove(faixa_etaria, "^[FM]_")
    )
  
  # -------- Ordenações --------
  ord_faixa <- c("<1", "1-4 anos", "5-9 anos", "10-14 anos", "15-19 anos")
  
  df_plot <- so_sinan_viol |>
    rename(y = .data[[var_col]]) |>
    mutate(
      faixa_etaria = factor(faixa_etaria, levels = ord_faixa, ordered = TRUE),
      y = fct_reorder(y, n, .fun = max, .desc = FALSE)
    )
  
  # -------- Gráfico --------
  p <- ggplot(
    df_plot |> filter(n > 0),
    aes(x = faixa_etaria, y = y, size = n, fill = sexo, color = sexo, group = sexo)
  ) +
    geom_point(shape = 21, alpha = 0.75,
               position = position_dodge(width = 0.55), stroke = 0.4) +
    scale_size(range = c(3, 18), name = "Valor (n)") +
    labs(
      x = "Faixa etária",
      y = y_lab,
      title = "Violência interpessoal por faixa etária e sexo",
      subtitle = "Bolhas lado a lado (F e M); tamanho proporcional a n"
    ) +
    guides(fill = guide_legend(title = "Sexo"), color = "none") +
    theme_minimal(base_size = 12) +
    theme(panel.grid.minor = element_blank(),
          legend.position = "right")
  
  return(p)
}

# Exemplo:
# gera_graf(df2, var = "viol")
# gera_graf(df2, var = "rel")
# gera_graf(df2, var = "enc")
# gera_graf(df2, var = "proc")

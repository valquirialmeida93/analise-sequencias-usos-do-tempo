# ============================================================
# TESE — USOS DO TEMPO
# Script 06: distribuição temporal das atividades
# ============================================================

rm(list = ls())

options(
  scipen = 999,
  dplyr.summarise.inform = FALSE
)

pacotes <- c(
  "dplyr",
  "tidyr",
  "stringr",
  "ggplot2"
)

invisible(
  lapply(
    pacotes,
    library,
    character.only = TRUE
  )
)

base <- readRDS(
  "dados/base_analitica_sociodemografica.rds"
)

colunas_seq <- paste0(
  "s",
  stringr::str_pad(
    1:336,
    width = 3,
    pad = "0"
  )
)


# ============================================================
# 1. BASE LONGA DOS INTERVALOS
# ============================================================

rotulos_atividades <- c(
  `1` = "Emprego ou busca por emprego",
  `2` = "Trabalho doméstico não remunerado",
  `3` = "Trabalho de cuidados não remunerado",
  `4` = "Educação ou qualificação",
  `5` = "Atividades físicas ou esportes",
  `6` = "Lazer ou socialização",
  `7` = "Religiosidade",
  `8` = "Sono",
  `9` = "Alimentação",
  `10` = "Deslocamentos em geral",
  `11` = "Cuidados pessoais, saúde ou descanso",
  `12` = "Outras"
)

base_intervalos <- base |>
  select(
    id_casal,
    id_pessoa,
    nacionalidade,
    sexo,
    grupo_nac_sexo,
    idade,
    faixa_idade,
    all_of(colunas_seq)
  ) |>
  pivot_longer(
    cols = all_of(colunas_seq),
    names_to = "slot",
    values_to = "codigo"
  ) |>
  mutate(
    posicao_semana = as.integer(
      str_remove(slot, "s")
    ),
    
    ordem_dia = ceiling(
      posicao_semana / 48
    ),
    
    slot_dia = (
      (posicao_semana - 1) %% 48
    ) + 1,
    
    dia_semana = factor(
      ordem_dia,
      levels = 1:7,
      labels = c(
        "Segunda-feira",
        "Terça-feira",
        "Quarta-feira",
        "Quinta-feira",
        "Sexta-feira",
        "Sábado",
        "Domingo"
      )
    ),
    
    hora_decimal = (slot_dia - 1) / 2,
    
    atividade = recode(
      as.character(codigo),
      !!!rotulos_atividades
    ),
    
    atividade = factor(
      atividade,
      levels = unname(rotulos_atividades)
    )
  )


dim(base_intervalos)

base_intervalos |>
  count(grupo_nac_sexo)

base_intervalos |>
  count(dia_semana)


# ============================================================
# 2. PROPORÇÃO DE PESSOAS EM CADA ATIVIDADE POR INTERVALO
# ============================================================

distribuicao_semanal <- base_intervalos |>
  count(
    grupo_nac_sexo,
    posicao_semana,
    atividade,
    name = "n"
  ) |>
  complete(
    grupo_nac_sexo,
    posicao_semana = 1:336,
    atividade,
    fill = list(n = 0)
  ) |>
  group_by(
    grupo_nac_sexo,
    posicao_semana
  ) |>
  mutate(
    proporcao = n / sum(n)
  ) |>
  ungroup()

distribuicao_semanal |>
  group_by(
    grupo_nac_sexo,
    posicao_semana
  ) |>
  summarise(
    soma = sum(proporcao),
    .groups = "drop"
  ) |>
  summarise(
    minimo = min(soma),
    maximo = max(soma)
  )


# ============================================================
# 3. PALETA DEFINITIVA DAS ATIVIDADES
# ============================================================

cores_atividades <- c(
  "Emprego ou busca por emprego" =
    "#0072B2",
  
  "Trabalho doméstico não remunerado" =
    "#8B1E3F",
  
  "Trabalho de cuidados não remunerado" =
    "#E7298A",
  
  "Educação ou qualificação" =
    "#6A3D9A",
  
  "Atividades físicas ou esportes" =
    "#009E73",
  
  "Lazer ou socialização" =
    "#F0E442",
  
  "Religiosidade" =
    "#8C6D31",
  
  "Sono" =
    "#1B1B3A",
  
  "Alimentação" =
    "#E66101",
  
  "Deslocamentos em geral" =
    "#56B4E9",
  
  "Cuidados pessoais, saúde ou descanso" =
    "#66A61E",
  
  "Outras" =
    "#999999"
)

# ============================================================
# 4. EIXO TEMPORAL DA SEMANA
# ============================================================

rotulos_x <- c(
  "Seg",
  "Ter",
  "Qua",
  "Qui",
  "Sex",
  "Sáb",
  "Dom"
)

quebras_x <- c(1, 49, 97, 145, 193, 241, 289)

# ============================================================
# 5. FIGURA OFICIAL — DISTRIBUIÇÃO TEMPORAL SEMANAL
# ============================================================

grafico_distribuicao_semanal <- ggplot(
  distribuicao_semanal,
  aes(
    x = posicao_semana,
    y = proporcao,
    fill = atividade
  )
) +
  geom_area(
    position = "stack",
    color = "white",
    linewidth = 0.08
  ) +
  facet_wrap(
    ~ grupo_nac_sexo,
    ncol = 1
  ) +
  scale_fill_manual(
    values = cores_atividades,
    drop = FALSE
  ) +
  scale_x_continuous(
    breaks = quebras_x,
    labels = rotulos_x,
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    labels = function(x) paste0(round(x * 100), "%"),
    expand = c(0, 0)
  ) +
  labs(
    title = "Distribuição temporal das atividades ao longo da semana",
    subtitle = "Proporção de pessoas em cada atividade, segundo nacionalidade e sexo",
    x = "Dias da semana",
    y = "Proporção",
    fill = "Atividade",
    caption = "Fonte: elaboração própria com base nos diários de uso do tempo."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),
    strip.text = element_text(face = "bold", size = 11),
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(color = "grey80", linewidth = 0.25),
    panel.grid.major.y = element_line(color = "grey88", linewidth = 0.25)
  )

grafico_distribuicao_semanal

ggsave(
  filename = "resultados/graficos/distribuicao_temporal_semanal.png",
  plot = grafico_distribuicao_semanal,
  width = 12,
  height = 10,
  dpi = 300
)

saveRDS(
  grafico_distribuicao_semanal,
  "dados/grafico_distribuicao_temporal_semanal.rds"
)


# ============================================================
# 6. SALVAMENTO DA FIGURA OFICIAL
# ============================================================

ggsave(
  filename = "resultados/graficos/figura_distribuicao_temporal_semanal.png",
  plot = grafico_distribuicao_semanal,
  width = 13,
  height = 9,
  units = "in",
  dpi = 300,
  bg = "white"
)

saveRDS(
  cores_atividades,
  "dados/cores_atividades.rds"
)

saveRDS(
  base_intervalos,
  "dados/base_intervalos.rds"
)

saveRDS(
  distribuicao_semanal,
  "dados/distribuicao_semanal.rds"
)

# ============================================================
# TESE — USOS DO TEMPO
# Script 04: duração semanal das atividades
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
  "TraMineR",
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

seq_semana <- readRDS(
  "dados/seq_semana.rds"
)

if (!requireNamespace("openxlsx", quietly = TRUE)) {
  install.packages("openxlsx")
}

library(openxlsx)

# ============================================================
# 1. DURAÇÕES SEMANAIS POR ATIVIDADE
# ============================================================

duracoes_intervalos <- seqistatd(
  seq_semana
)

dim(duracoes_intervalos)

head(duracoes_intervalos)

# CONVERSÃO EM HORAS

duracoes_horas <- as.data.frame(
  duracoes_intervalos * 0.5
)

names(duracoes_horas) <- c(
  "horas_emprego",
  "horas_domestico",
  "horas_cuidado",
  "horas_educacao",
  "horas_atividade_fisica",
  "horas_lazer",
  "horas_religiosidade",
  "horas_sono",
  "horas_alimentacao",
  "horas_deslocamento",
  "horas_cuidados_pessoais",
  "horas_outras"
)

# JUNTAR A BASE INDIVIDUAL

base_duracoes <- bind_cols(
  base |>
    select(
      id_casal,
      id_pessoa,
      nacionalidade,
      sexo,
      grupo_nac_sexo,
      idade,
      faixa_idade,
      raca_cor,
      escolaridade_agrupada,
      situacao_trabalho,
      ocupado,
      renda_ord,
      tem_filhos,
      n_filhos,
      ciclo_cuidado,
      status_migra,
      ano_brasil
    ),
  duracoes_horas
)

base_duracoes <- base_duracoes |>
  mutate(
    total_horas_semana =
      horas_emprego +
      horas_domestico +
      horas_cuidado +
      horas_educacao +
      horas_atividade_fisica +
      horas_lazer +
      horas_religiosidade +
      horas_sono +
      horas_alimentacao +
      horas_deslocamento +
      horas_cuidados_pessoais +
      horas_outras
  )

base_duracoes |>
  count(total_horas_semana)

saveRDS(
  base_duracoes,
  "dados/base_duracoes_semanais.rds"
)

# ============================================================
# 2. BASE LONGA DAS DURAÇÕES
# ============================================================

rotulos_horas <- c(
  horas_emprego = "Emprego ou busca por emprego",
  horas_domestico = "Trabalho doméstico não remunerado",
  horas_cuidado = "Trabalho de cuidados não remunerado",
  horas_educacao = "Educação ou qualificação",
  horas_atividade_fisica = "Atividades físicas ou esportes",
  horas_lazer = "Lazer ou socialização",
  horas_religiosidade = "Religiosidade",
  horas_sono = "Sono",
  horas_alimentacao = "Alimentação",
  horas_deslocamento = "Deslocamentos em geral",
  horas_cuidados_pessoais = "Cuidados pessoais, saúde ou descanso",
  horas_outras = "Outras"
)

base_duracoes_long <- base_duracoes |>
  pivot_longer(
    cols = starts_with("horas_"),
    names_to = "atividade",
    values_to = "horas_semanais"
  ) |>
  filter(atividade != "total_horas_semana") |>
  mutate(
    atividade = recode(
      atividade,
      !!!rotulos_horas
    ),
    atividade = factor(
      atividade,
      levels = unname(rotulos_horas)
    )
  )

dim(base_duracoes_long)

base_duracoes_long |>
  count(atividade)

# ============================================================
# 3. DURAÇÕES SEMANAIS POR NACIONALIDADE E SEXO
# ============================================================

tabela_duracoes_grupos <- base_duracoes_long |>
  group_by(
    atividade,
    grupo_nac_sexo
  ) |>
  summarise(
    n = n(),
    media = mean(horas_semanais),
    desvio_padrao = sd(horas_semanais),
    mediana = median(horas_semanais),
    minimo = min(horas_semanais),
    maximo = max(horas_semanais),
    .groups = "drop"
  ) |>
  mutate(
    across(
      c(
        media,
        desvio_padrao,
        mediana,
        minimo,
        maximo
      ),
      ~ round(.x, 1)
    )
  )

print(
  tabela_duracoes_grupos,
  n = Inf
)

tabela_duracoes_tese <- tabela_duracoes_grupos |>
  mutate(
    valor = paste0(
      format(
        media,
        decimal.mark = ",",
        nsmall = 1
      ),
      " (",
      format(
        desvio_padrao,
        decimal.mark = ",",
        nsmall = 1
      ),
      ")"
    )
  ) |>
  select(
    atividade,
    grupo_nac_sexo,
    valor
  ) |>
  pivot_wider(
    names_from = grupo_nac_sexo,
    values_from = valor
  )

tabela_duracoes_tese

saveRDS(
  base_duracoes_long,
  "dados/base_duracoes_long.rds"
)

saveRDS(
  tabela_duracoes_grupos,
  "resultados/tabelas/tabela_duracoes_grupos.rds"
)

# ============================================================
# 4. ESTATÍSTICAS DO TOTAL DA AMOSTRA
# ============================================================

tabela_duracoes_total <- base_duracoes_long |>
  group_by(atividade) |>
  summarise(
    grupo_nac_sexo = "Total da amostra",
    n = n(),
    media = mean(horas_semanais),
    desvio_padrao = sd(horas_semanais),
    mediana = median(horas_semanais),
    minimo = min(horas_semanais),
    maximo = max(horas_semanais),
    .groups = "drop"
  ) |>
  mutate(
    across(
      c(media, desvio_padrao, mediana, minimo, maximo),
      ~ round(.x, 1)
    )
  )

tabela_duracoes_completa <- bind_rows(
  tabela_duracoes_total,
  tabela_duracoes_grupos |>
    mutate(
      grupo_nac_sexo = as.character(grupo_nac_sexo)
    )
)

# GERAR TABELA

formatar_numero <- function(x) {
  stringr::str_replace(
    sprintf("%.1f", x),
    fixed("."),
    ","
  )
}

tabela_duracoes_excel <- tabela_duracoes_completa |>
  mutate(
    valor = paste0(
      formatar_numero(media),
      " (",
      formatar_numero(desvio_padrao),
      ")"
    ),
    grupo_nac_sexo = factor(
      grupo_nac_sexo,
      levels = c(
        "Total da amostra",
        "Mulheres brasileiras",
        "Homens brasileiros",
        "Mulheres venezuelanas",
        "Homens venezuelanos"
      )
    )
  ) |>
  select(
    atividade,
    grupo_nac_sexo,
    valor
  ) |>
  pivot_wider(
    names_from = grupo_nac_sexo,
    values_from = valor
  ) |>
  rename(
    `Atividade` = atividade,
    `Total (n = 120)` = `Total da amostra`,
    `Mulheres brasileiras (n = 40)` = `Mulheres brasileiras`,
    `Homens brasileiros (n = 40)` = `Homens brasileiros`,
    `Mulheres venezuelanas (n = 20)` = `Mulheres venezuelanas`,
    `Homens venezuelanos (n = 20)` = `Homens venezuelanos`
  )

tabela_duracoes_excel

# ESTATISTICAS

tabela_estatisticas_completas <- tabela_duracoes_completa |>
  mutate(
    grupo_nac_sexo = factor(
      grupo_nac_sexo,
      levels = c(
        "Total da amostra",
        "Mulheres brasileiras",
        "Homens brasileiros",
        "Mulheres venezuelanas",
        "Homens venezuelanos"
      )
    )
  ) |>
  arrange(
    atividade,
    grupo_nac_sexo
  ) |>
  rename(
    `Atividade` = atividade,
    `Grupo` = grupo_nac_sexo,
    `N` = n,
    `Média` = media,
    `Desvio-padrão` = desvio_padrao,
    `Mediana` = mediana,
    `Mínimo` = minimo,
    `Máximo` = maximo
  )

# ============================================================
# 5. EXPORTAÇÃO DA TABELA OFICIAL
# ============================================================

dir.create(
  "resultados/tabelas",
  recursive = TRUE,
  showWarnings = FALSE
)

arquivo_excel <- paste0(
  "resultados/tabelas/",
  "tabela_horas_semanais_por_nacionalidade_sexo.xlsx"
)

wb <- createWorkbook()

addWorksheet(
  wb,
  "Tabela principal",
  gridLines = FALSE
)

addWorksheet(
  wb,
  "Estatísticas completas",
  gridLines = FALSE
)

addWorksheet(
  wb,
  "Notas",
  gridLines = FALSE
)


writeData(
  wb,
  sheet = "Tabela principal",
  x = "Tabela — Duração semanal das atividades segundo nacionalidade e sexo",
  startRow = 1,
  startCol = 1
)

writeData(
  wb,
  sheet = "Tabela principal",
  x = tabela_duracoes_excel,
  startRow = 3,
  startCol = 1
)

writeData(
  wb,
  sheet = "Estatísticas completas",
  x = "Estatísticas descritivas das horas semanais",
  startRow = 1,
  startCol = 1
)

writeData(
  wb,
  sheet = "Estatísticas completas",
  x = tabela_estatisticas_completas,
  startRow = 3,
  startCol = 1
)

notas <- data.frame(
  Informação = c(
    "Unidade",
    "Formato da tabela principal",
    "Período observado",
    "Número de intervalos",
    "Fonte"
  ),
  Descrição = c(
    "Horas semanais",
    "Média (desvio-padrão)",
    "Sete dias consecutivos, de segunda-feira a domingo",
    "336 intervalos de 30 minutos por participante",
    "Elaboração própria a partir dos diários de uso do tempo"
  )
)

writeData(
  wb,
  sheet = "Notas",
  x = notas,
  startRow = 1,
  startCol = 1
)

estilo_titulo <- createStyle(
  fontSize = 14,
  textDecoration = "bold",
  halign = "left"
)

estilo_cabecalho <- createStyle(
  textDecoration = "bold",
  halign = "center",
  valign = "center",
  wrapText = TRUE,
  border = "Bottom"
)

estilo_corpo <- createStyle(
  valign = "center",
  wrapText = TRUE
)

addStyle(
  wb,
  "Tabela principal",
  estilo_titulo,
  rows = 1,
  cols = 1,
  gridExpand = TRUE
)

addStyle(
  wb,
  "Tabela principal",
  estilo_cabecalho,
  rows = 3,
  cols = 1:ncol(tabela_duracoes_excel),
  gridExpand = TRUE
)

addStyle(
  wb,
  "Tabela principal",
  estilo_corpo,
  rows = 4:(nrow(tabela_duracoes_excel) + 3),
  cols = 1:ncol(tabela_duracoes_excel),
  gridExpand = TRUE
)

addStyle(
  wb,
  "Estatísticas completas",
  estilo_titulo,
  rows = 1,
  cols = 1,
  gridExpand = TRUE
)

addStyle(
  wb,
  "Estatísticas completas",
  estilo_cabecalho,
  rows = 3,
  cols = 1:ncol(tabela_estatisticas_completas),
  gridExpand = TRUE
)

setColWidths(
  wb,
  "Tabela principal",
  cols = 1,
  widths = 42
)

setColWidths(
  wb,
  "Tabela principal",
  cols = 2:6,
  widths = 23
)

setColWidths(
  wb,
  "Estatísticas completas",
  cols = 1,
  widths = 42
)

setColWidths(
  wb,
  "Estatísticas completas",
  cols = 2,
  widths = 28
)

setColWidths(
  wb,
  "Estatísticas completas",
  cols = 3:8,
  widths = 15
)

setColWidths(
  wb,
  "Notas",
  cols = 1,
  widths = 28
)

setColWidths(
  wb,
  "Notas",
  cols = 2,
  widths = 65
)

freezePane(
  wb,
  "Tabela principal",
  firstActiveRow = 4,
  firstActiveCol = 2
)

freezePane(
  wb,
  "Estatísticas completas",
  firstActiveRow = 4
)

saveWorkbook(
  wb,
  arquivo_excel,
  overwrite = TRUE
)

file.exists(arquivo_excel)


# ============================================================
# 6. FIGURA OFICIAL: HORAS SEMANAIS POR ATIVIDADE E GRUPO
# ============================================================

cores_grupos <- c(
  "Mulheres brasileiras"  = "#F4C300",  # amarelo forte
  "Homens brasileiros"    = "#009C3B",  # verde Brasil
  "Mulheres venezuelanas" = "#CF142B",  # vermelho Venezuela
  "Homens venezuelanos"   = "#0033A0"   # azul Venezuela
)

dados_figura_duracoes <- tabela_duracoes_grupos |>
  mutate(
    grupo_nac_sexo = factor(
      grupo_nac_sexo,
      levels = c(
        "Mulheres brasileiras",
        "Homens brasileiros",
        "Mulheres venezuelanas",
        "Homens venezuelanos"
      )
    ),
    atividade = factor(
      atividade,
      levels = rev(unname(rotulos_horas))
    )
  )

figura_duracoes <- ggplot(
  dados_figura_duracoes,
  aes(
    x = media,
    y = atividade,
    color = grupo_nac_sexo,
    shape = grupo_nac_sexo
  )
) +
  geom_point(
    size = 3,
    position = position_dodge(width = 0.6)
  ) +
  geom_errorbar(
    aes(
      xmin = pmax(media - desvio_padrao, 0),
      xmax = media + desvio_padrao
    ),
    width = 0,
    position = position_dodge(width = 0.6),
    linewidth = 0.6
  ) +
  labs(
    title = "Duração semanal das atividades segundo nacionalidade e sexo",
    subtitle = "Média e desvio-padrão das horas semanais",
    x = "Horas semanais",
    y = NULL,
    color = NULL,
    shape = NULL,
    caption = paste0(
      "Nota: barras representam um desvio-padrão em torno da média. ",
      "Fonte: elaboração própria com base nos diários de uso do tempo."
    )
  ) +
  scale_color_manual(
    values = cores_grupos
  ) +
  scale_shape_manual(
    values = c(16, 17, 15, 3)
  ) +
  scale_x_continuous(
    breaks = seq(0, 80, by = 10),
    limits = c(0, 80),
    expand = expansion(mult = c(0, 0.02))
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 13
    ),
    plot.subtitle = element_text(
      size = 10
    ),
    axis.text.y = element_text(
      size = 9
    ),
    legend.position = "bottom",
    legend.box = "vertical",
    panel.grid.minor = element_blank(),
    plot.caption = element_text(
      hjust = 0,
      size = 8
    ),
    plot.margin = margin(10, 15, 10, 10)
  )

figura_duracoes


# ============================================================
# 7. SALVAMENTO DA FIGURA OFICIAL EM PNG
# ============================================================

dir.create(
  "resultados/graficos",
  recursive = TRUE,
  showWarnings = FALSE
)

ggsave(
  filename = "resultados/graficos/figura_duracao_semanal_por_nacionalidade_sexo.png",
  plot = figura_duracoes,
  width = 13,
  height = 9,
  units = "in",
  dpi = 300,
  bg = "white"
)

file.exists(
  "resultados/graficos/figura_duracao_semanal_por_nacionalidade_sexo.png"
)


###############################################

# ============================================================
# TESE — USOS DO TEMPO
# Script 07: indicadores de complexidade temporal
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
  "ggplot2",
  "openxlsx"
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

dim(base)
dim(seq_semana)


# ============================================================
# 1. INDICADORES INDIVIDUAIS DAS SEQUÊNCIAS
# ============================================================

numero_transicoes <- as.numeric(
  seqtransn(seq_semana)
)

numero_episodios <- numero_transicoes + 1

duracao_media_episodios <- 336 / numero_episodios

entropia <- as.numeric(
  seqient(seq_semana)
)

turbulencia <- as.numeric(
  seqST(seq_semana)
)

duracoes_estados <- seqistatd(
  seq_semana
)

numero_atividades_distintas <- rowSums(
  duracoes_estados > 0
)

base_indicadores <- base |>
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
  ) |>
  mutate(
    numero_transicoes = numero_transicoes,
    numero_episodios = numero_episodios,
    duracao_media_episodios_intervalos =
      duracao_media_episodios,
    duracao_media_episodios_horas =
      duracao_media_episodios * 0.5,
    numero_atividades_distintas =
      numero_atividades_distintas,
    entropia = entropia,
    turbulencia = turbulencia
  )

dim(base_indicadores)

summary(
  base_indicadores |>
    select(
      numero_transicoes,
      numero_episodios,
      duracao_media_episodios_horas,
      numero_atividades_distintas,
      entropia,
      turbulencia
    )
)

base_indicadores |>
  summarise(
    ausentes_transicoes =
      sum(is.na(numero_transicoes)),
    
    ausentes_episodios =
      sum(is.na(numero_episodios)),
    
    ausentes_duracao =
      sum(is.na(duracao_media_episodios_horas)),
    
    ausentes_estados =
      sum(is.na(numero_atividades_distintas)),
    
    ausentes_entropia =
      sum(is.na(entropia)),
    
    ausentes_turbulencia =
      sum(is.na(turbulencia)),
    
    inconsistencias_episodios =
      sum(numero_episodios != numero_transicoes + 1)
  )

saveRDS(
  base_indicadores,
  "dados/base_indicadores_temporais.rds"
)

base_indicadores |>
  summarise(
    ausentes_turbulencia =
      sum(is.na(turbulencia)),
    
    inconsistencias_episodios =
      sum(numero_episodios != numero_transicoes + 1)
  )

file.exists(
  "dados/base_indicadores_temporais.rds"
)


# ============================================================
# 2. TABELA DOS INDICADORES POR NACIONALIDADE E SEXO
# ============================================================

variaveis_indicadores <- c(
  "numero_transicoes",
  "numero_episodios",
  "duracao_media_episodios_horas",
  "numero_atividades_distintas",
  "entropia",
  "turbulencia"
)

rotulos_indicadores <- c(
  numero_transicoes =
    "Número de transições",
  
  numero_episodios =
    "Número de episódios",
  
  duracao_media_episodios_horas =
    "Duração média dos episódios (horas)",
  
  numero_atividades_distintas =
    "Número de atividades distintas",
  
  entropia =
    "Entropia",
  
  turbulencia =
    "Turbulência"
)

base_indicadores_long <- base_indicadores |>
  pivot_longer(
    cols = all_of(variaveis_indicadores),
    names_to = "indicador",
    values_to = "valor"
  ) |>
  mutate(
    indicador = recode(
      indicador,
      !!!rotulos_indicadores
    ),
    indicador = factor(
      indicador,
      levels = unname(rotulos_indicadores)
    )
  )

dim(base_indicadores_long)

base_indicadores_long |>
  count(indicador)

tabela_indicadores_grupos <- base_indicadores_long |>
  group_by(
    indicador,
    grupo_nac_sexo
  ) |>
  summarise(
    n = n(),
    media = mean(valor),
    desvio_padrao = sd(valor),
    mediana = median(valor),
    minimo = min(valor),
    maximo = max(valor),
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
      ~ round(.x, 2)
    )
  )

tabela_indicadores_total <- base_indicadores_long |>
  group_by(indicador) |>
  summarise(
    grupo_nac_sexo = "Total da amostra",
    n = n(),
    media = mean(valor),
    desvio_padrao = sd(valor),
    mediana = median(valor),
    minimo = min(valor),
    maximo = max(valor),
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
      ~ round(.x, 2)
    )
  )

tabela_indicadores_completa <- bind_rows(
  tabela_indicadores_total,
  tabela_indicadores_grupos |>
    mutate(
      grupo_nac_sexo =
        as.character(grupo_nac_sexo)
    )
)

# versão resumida

formatar_numero_2 <- function(x) {
  stringr::str_replace(
    sprintf("%.2f", x),
    fixed("."),
    ","
  )
}

# ============================================================
# 3. FORMATAÇÃO DA TABELA PRINCIPAL
# ============================================================

formatar_pt <- function(x, casas) {
  stringr::str_replace(
    sprintf(paste0("%.", casas, "f"), x),
    fixed("."),
    ","
  )
}

tabela_indicadores_excel <- tabela_indicadores_completa |>
  mutate(
    casas_decimais = case_when(
      indicador %in% c(
        "Número de transições",
        "Número de episódios",
        "Número de atividades distintas",
        "Turbulência"
      ) ~ 1L,
      
      indicador ==
        "Duração média dos episódios (horas)" ~ 2L,
      
      indicador == "Entropia" ~ 3L
    ),
    
    valor_formatado = purrr::map2_chr(
      media,
      casas_decimais,
      ~ formatar_pt(.x, .y)
    ),
    
    dp_formatado = purrr::map2_chr(
      desvio_padrao,
      casas_decimais,
      ~ formatar_pt(.x, .y)
    ),
    
    valor_formatado = paste0(
      valor_formatado,
      " (",
      dp_formatado,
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
    indicador,
    grupo_nac_sexo,
    valor_formatado
  ) |>
  pivot_wider(
    names_from = grupo_nac_sexo,
    values_from = valor_formatado
  ) |>
  rename(
    `Indicador` = indicador,
    `Total (n = 120)` = `Total da amostra`,
    `Mulheres brasileiras (n = 40)` =
      `Mulheres brasileiras`,
    `Homens brasileiros (n = 40)` =
      `Homens brasileiros`,
    `Mulheres venezuelanas (n = 20)` =
      `Mulheres venezuelanas`,
    `Homens venezuelanos (n = 20)` =
      `Homens venezuelanos`
  )

tabela_indicadores_excel

library(purrr)


# ============================================================
# 4. TABELA OFICIAL EM EXCEL
# ============================================================

arquivo_excel_indicadores <- paste0(
  "resultados/tabelas/",
  "tabela_indicadores_temporais_por_nacionalidade_sexo.xlsx"
)

tabela_indicadores_estatisticas <- tabela_indicadores_completa |>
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
    indicador,
    grupo_nac_sexo
  ) |>
  rename(
    `Indicador` = indicador,
    `Grupo` = grupo_nac_sexo,
    `N` = n,
    `Média` = media,
    `Desvio-padrão` = desvio_padrao,
    `Mediana` = mediana,
    `Mínimo` = minimo,
    `Máximo` = maximo
  )
wb_indicadores <- createWorkbook()

addWorksheet(
  wb_indicadores,
  "Tabela principal",
  gridLines = FALSE
)

addWorksheet(
  wb_indicadores,
  "Estatísticas completas",
  gridLines = FALSE
)

addWorksheet(
  wb_indicadores,
  "Notas",
  gridLines = FALSE
)
writeData(
  wb_indicadores,
  sheet = "Tabela principal",
  x = paste0(
    "Tabela — Indicadores de organização temporal ",
    "segundo nacionalidade e sexo"
  ),
  startRow = 1,
  startCol = 1
)

writeData(
  wb_indicadores,
  sheet = "Tabela principal",
  x = tabela_indicadores_excel,
  startRow = 3,
  startCol = 1
)

writeData(
  wb_indicadores,
  sheet = "Estatísticas completas",
  x = "Estatísticas descritivas dos indicadores temporais",
  startRow = 1,
  startCol = 1
)

writeData(
  wb_indicadores,
  sheet = "Estatísticas completas",
  x = tabela_indicadores_estatisticas,
  startRow = 3,
  startCol = 1
)
notas_indicadores <- data.frame(
  Informação = c(
    "Número de transições",
    "Número de episódios",
    "Duração média dos episódios",
    "Número de atividades distintas",
    "Entropia",
    "Turbulência",
    "Formato da tabela principal",
    "Fonte"
  ),
  Descrição = c(
    "Quantidade de mudanças entre estados consecutivos ao longo da semana",
    "Número de blocos contínuos de atividades; corresponde ao número de transições acrescido de um",
    "Duração média dos episódios em horas",
    "Quantidade de estados distintos registrados ao longo da semana",
    "Medida de diversidade da distribuição do tempo entre os estados",
    "Medida de complexidade que combina variedade de estados e duração dos episódios",
    "Média (desvio-padrão)",
    "Elaboração própria a partir dos diários de uso do tempo"
  )
)

writeData(
  wb_indicadores,
  sheet = "Notas",
  x = notas_indicadores,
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
  wb_indicadores,
  "Tabela principal",
  estilo_titulo,
  rows = 1,
  cols = 1,
  gridExpand = TRUE
)

addStyle(
  wb_indicadores,
  "Tabela principal",
  estilo_cabecalho,
  rows = 3,
  cols = 1:ncol(tabela_indicadores_excel),
  gridExpand = TRUE
)

addStyle(
  wb_indicadores,
  "Tabela principal",
  estilo_corpo,
  rows = 4:(nrow(tabela_indicadores_excel) + 3),
  cols = 1:ncol(tabela_indicadores_excel),
  gridExpand = TRUE
)

addStyle(
  wb_indicadores,
  "Estatísticas completas",
  estilo_titulo,
  rows = 1,
  cols = 1,
  gridExpand = TRUE
)

addStyle(
  wb_indicadores,
  "Estatísticas completas",
  estilo_cabecalho,
  rows = 3,
  cols = 1:ncol(tabela_indicadores_estatisticas),
  gridExpand = TRUE
)

setColWidths(
  wb_indicadores,
  "Tabela principal",
  cols = 1,
  widths = 42
)

setColWidths(
  wb_indicadores,
  "Tabela principal",
  cols = 2:6,
  widths = 23
)

setColWidths(
  wb_indicadores,
  "Estatísticas completas",
  cols = 1,
  widths = 38
)

setColWidths(
  wb_indicadores,
  "Estatísticas completas",
  cols = 2,
  widths = 28
)

setColWidths(
  wb_indicadores,
  "Estatísticas completas",
  cols = 3:8,
  widths = 15
)

setColWidths(
  wb_indicadores,
  "Notas",
  cols = 1,
  widths = 34
)

setColWidths(
  wb_indicadores,
  "Notas",
  cols = 2,
  widths = 80
)

freezePane(
  wb_indicadores,
  "Tabela principal",
  firstActiveRow = 4,
  firstActiveCol = 2
)
saveWorkbook(
  wb_indicadores,
  arquivo_excel_indicadores,
  overwrite = TRUE
)

file.exists(arquivo_excel_indicadores)

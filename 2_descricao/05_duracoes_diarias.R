# ============================================================
# TESE — USOS DO TEMPO
# Script 05: duração diária das atividades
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

base_dias <- readRDS(
  "dados/base_dias.rds"
)

seq_dia <- readRDS(
  "dados/seq_dia.rds"
)

dim(base_dias)
dim(seq_dia)

# ============================================================
# 1. DURAÇÕES DIÁRIAS POR ATIVIDADE
# ============================================================

duracoes_dia_intervalos <- seqistatd(
  seq_dia
)

dim(duracoes_dia_intervalos)


duracoes_dia_horas <- as.data.frame(
  duracoes_dia_intervalos * 0.5
)

names(duracoes_dia_horas) <- c(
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

base_duracoes_dia <- bind_cols(
  base_dias |>
    select(
      id_casal,
      id_pessoa,
      nacionalidade,
      sexo,
      grupo_nac_sexo,
      idade,
      faixa_idade,
      dia_semana,
      ordem_dia,
      tipo_dia
    ),
  duracoes_dia_horas
)

base_duracoes_dia <- base_duracoes_dia |>
  mutate(
    total_horas_dia =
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

base_duracoes_dia |>
  count(total_horas_dia)

base_duracoes_dia |>
  count(tipo_dia)

base_duracoes_dia |>
  count(dia_semana, ordem_dia) |>
  arrange(ordem_dia)

saveRDS(
  base_duracoes_dia,
  "dados/base_duracoes_diarias.rds"
)


# ============================================================
# 2. MÉDIAS DIÁRIAS POR PESSOA E TIPO DE DIA
# ============================================================

variaveis_horas <- c(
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

base_media_tipo_dia <- base_duracoes_dia |>
  group_by(
    id_casal,
    id_pessoa,
    nacionalidade,
    sexo,
    grupo_nac_sexo,
    idade,
    faixa_idade,
    tipo_dia
  ) |>
  summarise(
    across(
      all_of(variaveis_horas),
      ~ mean(.x)
    ),
    n_dias = n(),
    .groups = "drop"
  )

dim(base_media_tipo_dia)

base_media_tipo_dia |>
  count(tipo_dia, n_dias)

base_media_tipo_dia |>
  mutate(
    total_horas =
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
      horas_outras,
    
    total_horas = round(total_horas, 6)
  ) |>
  count(tipo_dia, total_horas)

saveRDS(
  base_media_tipo_dia,
  "dados/base_media_por_tipo_dia.rds"
)

# ============================================================
# 3. BASE LONGA DAS MÉDIAS POR TIPO DE DIA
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

base_media_tipo_long <- base_media_tipo_dia |>
  pivot_longer(
    cols = all_of(variaveis_horas),
    names_to = "atividade",
    values_to = "horas_diarias"
  ) |>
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

dim(base_media_tipo_long)

base_media_tipo_long |>
  count(tipo_dia, atividade)

# ============================================================
# 4. ESTATÍSTICAS POR TIPO DE DIA, ATIVIDADE E GRUPO
# ============================================================

tabela_tipo_dia_grupos <- base_media_tipo_long |>
  group_by(
    tipo_dia,
    atividade,
    grupo_nac_sexo
  ) |>
  summarise(
    n = n(),
    media = mean(horas_diarias),
    desvio_padrao = sd(horas_diarias),
    mediana = median(horas_diarias),
    minimo = min(horas_diarias),
    maximo = max(horas_diarias),
    .groups = "drop"
  ) |>
  mutate(
    across(
      c(media, desvio_padrao, mediana, minimo, maximo),
      ~ round(.x, 1)
    )
  )

tabela_tipo_dia_total <- base_media_tipo_long |>
  group_by(
    tipo_dia,
    atividade
  ) |>
  summarise(
    grupo_nac_sexo = "Total da amostra",
    n = n(),
    media = mean(horas_diarias),
    desvio_padrao = sd(horas_diarias),
    mediana = median(horas_diarias),
    minimo = min(horas_diarias),
    maximo = max(horas_diarias),
    .groups = "drop"
  ) |>
  mutate(
    across(
      c(media, desvio_padrao, mediana, minimo, maximo),
      ~ round(.x, 1)
    )
  )

tabela_tipo_dia_completa <- bind_rows(
  tabela_tipo_dia_total,
  tabela_tipo_dia_grupos |>
    mutate(
      grupo_nac_sexo = as.character(grupo_nac_sexo)
    )
)

# FORMATAÇÃO DAS TABELAS

formatar_numero <- function(x) {
  stringr::str_replace(
    sprintf("%.1f", x),
    fixed("."),
    ","
  )
}

tabela_tipo_dia_excel <- tabela_tipo_dia_completa |>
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
    tipo_dia,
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

tabela_dias_uteis <- tabela_tipo_dia_excel |>
  filter(tipo_dia == "Dia útil") |>
  select(-tipo_dia)

tabela_fim_semana <- tabela_tipo_dia_excel |>
  filter(tipo_dia == "Fim de semana") |>
  select(-tipo_dia)


tabela_dias_uteis
tabela_fim_semana


# ============================================================
# 5. TABELA OFICIAL EM EXCEL
# ============================================================

arquivo_excel_tipo_dia <- paste0(
  "resultados/tabelas/",
  "tabela_horas_diarias_dias_uteis_fim_semana.xlsx"
)

tabela_estatisticas_tipo_dia <- tabela_tipo_dia_completa |>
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
    ),
    tipo_dia = factor(
      tipo_dia,
      levels = c(
        "Dia útil",
        "Fim de semana"
      )
    )
  ) |>
  arrange(
    tipo_dia,
    atividade,
    grupo_nac_sexo
  ) |>
  rename(
    `Tipo de dia` = tipo_dia,
    `Atividade` = atividade,
    `Grupo` = grupo_nac_sexo,
    `N` = n,
    `Média` = media,
    `Desvio-padrão` = desvio_padrao,
    `Mediana` = mediana,
    `Mínimo` = minimo,
    `Máximo` = maximo
  )

wb_tipo_dia <- createWorkbook()

addWorksheet(
  wb_tipo_dia,
  "Dias úteis",
  gridLines = FALSE
)

addWorksheet(
  wb_tipo_dia,
  "Fim de semana",
  gridLines = FALSE
)

addWorksheet(
  wb_tipo_dia,
  "Estatísticas completas",
  gridLines = FALSE
)

addWorksheet(
  wb_tipo_dia,
  "Notas",
  gridLines = FALSE
)

writeData(
  wb_tipo_dia,
  sheet = "Dias úteis",
  x = paste0(
    "Tabela — Duração média diária das atividades em dias úteis ",
    "segundo nacionalidade e sexo"
  ),
  startRow = 1,
  startCol = 1
)

writeData(
  wb_tipo_dia,
  sheet = "Dias úteis",
  x = tabela_dias_uteis,
  startRow = 3,
  startCol = 1
)

writeData(
  wb_tipo_dia,
  sheet = "Fim de semana",
  x = paste0(
    "Tabela — Duração média diária das atividades no fim de semana ",
    "segundo nacionalidade e sexo"
  ),
  startRow = 1,
  startCol = 1
)

writeData(
  wb_tipo_dia,
  sheet = "Fim de semana",
  x = tabela_fim_semana,
  startRow = 3,
  startCol = 1
)

writeData(
  wb_tipo_dia,
  sheet = "Estatísticas completas",
  x = "Estatísticas descritivas das horas médias diárias",
  startRow = 1,
  startCol = 1
)

writeData(
  wb_tipo_dia,
  sheet = "Estatísticas completas",
  x = tabela_estatisticas_tipo_dia,
  startRow = 3,
  startCol = 1
)

notas_tipo_dia <- data.frame(
  Informação = c(
    "Unidade",
    "Dias úteis",
    "Fim de semana",
    "Formato das tabelas principais",
    "Cálculo",
    "Fonte"
  ),
  Descrição = c(
    "Horas médias por dia",
    "Média individual dos cinco dias, de segunda a sexta-feira",
    "Média individual do sábado e do domingo",
    "Média (desvio-padrão)",
    paste0(
      "Cada participante contribui com uma observação em cada tipo de dia, ",
      "evitando tratar os dias da mesma pessoa como observações independentes"
    ),
    "Elaboração própria a partir dos diários de uso do tempo"
  )
)

writeData(
  wb_tipo_dia,
  sheet = "Notas",
  x = notas_tipo_dia,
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

for (aba in c("Dias úteis", "Fim de semana")) {
  
  addStyle(
    wb_tipo_dia,
    sheet = aba,
    style = estilo_titulo,
    rows = 1,
    cols = 1,
    gridExpand = TRUE
  )
  
  addStyle(
    wb_tipo_dia,
    sheet = aba,
    style = estilo_cabecalho,
    rows = 3,
    cols = 1:6,
    gridExpand = TRUE
  )
  
  addStyle(
    wb_tipo_dia,
    sheet = aba,
    style = estilo_corpo,
    rows = 4:15,
    cols = 1:6,
    gridExpand = TRUE
  )
  
  setColWidths(
    wb_tipo_dia,
    sheet = aba,
    cols = 1,
    widths = 42
  )
  
  setColWidths(
    wb_tipo_dia,
    sheet = aba,
    cols = 2:6,
    widths = 23
  )
  
  freezePane(
    wb_tipo_dia,
    sheet = aba,
    firstActiveRow = 4,
    firstActiveCol = 2
  )
}

addStyle(
  wb_tipo_dia,
  sheet = "Estatísticas completas",
  style = estilo_titulo,
  rows = 1,
  cols = 1,
  gridExpand = TRUE
)

addStyle(
  wb_tipo_dia,
  sheet = "Estatísticas completas",
  style = estilo_cabecalho,
  rows = 3,
  cols = 1:ncol(tabela_estatisticas_tipo_dia),
  gridExpand = TRUE
)

setColWidths(
  wb_tipo_dia,
  sheet = "Estatísticas completas",
  cols = 1:3,
  widths = c(18, 42, 28)
)

setColWidths(
  wb_tipo_dia,
  sheet = "Estatísticas completas",
  cols = 4:9,
  widths = 15
)

setColWidths(
  wb_tipo_dia,
  sheet = "Notas",
  cols = 1,
  widths = 28
)

setColWidths(
  wb_tipo_dia,
  sheet = "Notas",
  cols = 2,
  widths = 75
)

saveWorkbook(
  wb_tipo_dia,
  arquivo_excel_tipo_dia,
  overwrite = TRUE
)

file.exists(arquivo_excel_tipo_dia)

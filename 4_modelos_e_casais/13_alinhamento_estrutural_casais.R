# ============================================================
# TESE — USOS DO TEMPO
# Script 13: alinhamento estrutural das semanas nos casais
# ============================================================

options(
  scipen = 999,
  dplyr.summarise.inform = FALSE
)

pacotes <- c(
  "dplyr",
  "tidyr",
  "stringr",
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

dist_semana_hamming <- readRDS(
  "dados/distancias_semanas_hamming.rds"
)

seq_semana <- readRDS(
  "dados/seq_semana.rds"
)

base_socio <- readRDS(
  "dados/base_analitica_sociodemografica.rds"
)

class(dist_semana_hamming)

attr(
  dist_semana_hamming,
  "Size"
)

dim(seq_semana)

dim(base_socio)

attr(
  dist_semana_hamming,
  "Labels"
)

head(
  rownames(seq_semana)
)

tail(
  rownames(seq_semana)
)

head(
  base_socio |>
    select(
      id_casal,
      id_pessoa,
      sexo,
      nacionalidade
    )
)


tibble(
  objeto = c(
    "Distância",
    "Sequências",
    "Base sociodemográfica"
  ),
  
  numero_identificadores = c(
    length(
      attr(
        dist_semana_hamming,
        "Labels"
      )
    ),
    
    length(
      rownames(seq_semana)
    ),
    
    n_distinct(
      base_socio$id_pessoa
    )
  )
)


# ============================================================
# 4. MATRIZ DE DISTÂNCIAS SEMANAIS
# ============================================================

matriz_dist_semana <- as.matrix(
  dist_semana_hamming
)

dim(matriz_dist_semana)

head(
  rownames(matriz_dist_semana)
)

head(
  colnames(matriz_dist_semana)
)

all.equal(
  matriz_dist_semana,
  t(matriz_dist_semana)
)

sum(
  diag(matriz_dist_semana) != 0
)


# ============================================================
# 5. IDENTIFICAÇÃO DOS CASAIS
# ============================================================

identificacao_casais <- base_socio |>
  select(
    id_casal,
    id_pessoa,
    nacionalidade,
    sexo
  ) |>
  mutate(
    parceiro = case_when(
      sexo == "Feminino" ~ "mulher",
      sexo == "Masculino" ~ "homem",
      TRUE ~ NA_character_
    )
  ) |>
  select(
    id_casal,
    nacionalidade,
    parceiro,
    id_pessoa
  ) |>
  pivot_wider(
    names_from = parceiro,
    values_from = id_pessoa,
    names_prefix = "id_"
  )

dim(identificacao_casais)

identificacao_casais |>
  count(nacionalidade)

identificacao_casais |>
  summarise(
    mulher_ausente = sum(is.na(id_mulher)),
    homem_ausente = sum(is.na(id_homem))
  )

identificacao_casais |>
  summarise(
    mulheres_fora_da_matriz = sum(
      !id_mulher %in% rownames(matriz_dist_semana)
    ),
    
    homens_fora_da_matriz = sum(
      !id_homem %in% rownames(matriz_dist_semana)
    )
  )

# ============================================================
# 7. DISTÂNCIA ESTRUTURAL INTRACONJUGAL
# ============================================================

base_alinhamento_casais <- identificacao_casais |>
  rowwise() |>
  mutate(
    distancia_estrutural = matriz_dist_semana[
      id_mulher,
      id_homem
    ]
  ) |>
  ungroup()

dim(base_alinhamento_casais)

base_alinhamento_casais |>
  summarise(
    casais = n(),
    distancia_ausente = sum(
      is.na(distancia_estrutural)
    ),
    minimo = min(distancia_estrutural),
    media = mean(distancia_estrutural),
    mediana = median(distancia_estrutural),
    maximo = max(distancia_estrutural)
  )


# ============================================================
# 8. DISTÂNCIA ESTRUTURAL SEGUNDO NACIONALIDADE
# ============================================================

tabela_distancia_nacionalidade <- base_alinhamento_casais |>
  group_by(nacionalidade) |>
  summarise(
    n_casais = n(),
    media = mean(distancia_estrutural),
    desvio_padrao = sd(distancia_estrutural),
    mediana = median(distancia_estrutural),
    minimo = min(distancia_estrutural),
    maximo = max(distancia_estrutural),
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
      ~ round(.x, 3)
    )
  )

print(
  tabela_distancia_nacionalidade,
  n = Inf,
  width = Inf
)


# ============================================================
# 9. DISTRIBUIÇÃO DAS DISTÂNCIAS CONJUGAIS
# ============================================================

base_alinhamento_casais <- base_alinhamento_casais |>
  mutate(
    grupo_casal = factor(
      nacionalidade,
      levels = c(
        "Brasileira",
        "Venezuelana"
      ),
      labels = c(
        "Casais brasileiros",
        "Casais venezuelanos"
      )
    )
  )

cores_nacionalidade_casais <- c(
  "Casais brasileiros" = "#009C3B",
  "Casais venezuelanos" = "#CF142B"
)

figura_distancia_conjugal <- ggplot(
  base_alinhamento_casais,
  aes(
    x = grupo_casal,
    y = distancia_estrutural,
    fill = grupo_casal
  )
) +
  geom_boxplot(
    width = 0.55,
    alpha = 0.85,
    linewidth = 0.5,
    outlier.shape = NA
  ) +
  geom_jitter(
    width = 0.10,
    height = 0,
    size = 2,
    alpha = 0.7
  ) +
  scale_fill_manual(
    values = cores_nacionalidade_casais
  ) +
  labs(
    title = "Distância estrutural entre as sequências semanais dos parceiros",
    subtitle = "Comparação segundo nacionalidade do casal",
    x = NULL,
    y = "Distância de Hamming normalizada",
    fill = NULL,
    caption = paste0(
      "Nota: valores mais baixos indicam maior semelhança estrutural ",
      "entre as sequências semanais dos parceiros; valores mais altos ",
      "indicam maior diferença. A medida não representa simultaneidade ",
      "observada das atividades. Fonte: elaboração própria com base nos ",
      "diários de uso do tempo."
    )
  ) +
  theme_minimal(
    base_size = 11
  ) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 14
    ),
    legend.position = "none",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    plot.caption = element_text(
      hjust = 0,
      size = 8
    )
  )

figura_distancia_conjugal

ggsave(
  filename = paste0(
    "resultados/graficos/",
    "figura_distancia_estrutural_casais.png"
  ),
  plot = figura_distancia_conjugal,
  width = 8,
  height = 6.5,
  units = "in",
  dpi = 300,
  bg = "white"
)

# ============================================================
# 10. TESTE ENTRE NACIONALIDADES
# ============================================================

teste_distancia_nacionalidade <- wilcox.test(
  distancia_estrutural ~ nacionalidade,
  data = base_alinhamento_casais,
  alternative = "two.sided",
  exact = FALSE,
  conf.int = FALSE
)

teste_distancia_nacionalidade

resultado_teste_distancia <- tibble(
  estatistica_W = unname(
    teste_distancia_nacionalidade$statistic
  ),
  
  p_valor = unname(
    teste_distancia_nacionalidade$p.value
  ),
  
  p_valor_formatado = case_when(
    p_valor < 0.001 ~ "< 0,001",
    
    TRUE ~ stringr::str_replace(
      sprintf(
        "%.4f",
        p_valor
      ),
      fixed("."),
      ","
    )
  )
)

resultado_teste_distancia


# ============================================================
# 11. REGIMES SEMANAIS DOS PARCEIROS
# ============================================================

base_conjugal <- readRDS(
  "dados/base_analise_conjugal.rds"
)

base_alinhamento_casais <- base_alinhamento_casais |>
  left_join(
    base_conjugal |>
      select(
        id_casal,
        regime_semanal_mulher,
        regime_semanal_homem,
        mesmo_regime,
        combinacao_regimes
      ),
    by = "id_casal"
  )

base_alinhamento_casais |>
  summarise(
    casais = n(),
    regime_mulher_ausente =
      sum(is.na(regime_semanal_mulher)),
    regime_homem_ausente =
      sum(is.na(regime_semanal_homem)),
    correspondencia_ausente =
      sum(is.na(mesmo_regime))
  )


# ============================================================
# 12. DISTÂNCIA E CORRESPONDÊNCIA DOS REGIMES
# ============================================================

tabela_distancia_regimes <- base_alinhamento_casais |>
  mutate(
    correspondencia_regime = if_else(
      mesmo_regime,
      "Mesmo regime semanal",
      "Regimes semanais diferentes"
    )
  ) |>
  group_by(
    correspondencia_regime
  ) |>
  summarise(
    n_casais = n(),
    media = mean(distancia_estrutural),
    desvio_padrao = sd(distancia_estrutural),
    mediana = median(distancia_estrutural),
    minimo = min(distancia_estrutural),
    maximo = max(distancia_estrutural),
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
      ~ round(.x, 3)
    )
  )

print(
  tabela_distancia_regimes,
  n = Inf,
  width = Inf
)

teste_distancia_regimes <- wilcox.test(
  distancia_estrutural ~ mesmo_regime,
  data = base_alinhamento_casais,
  alternative = "two.sided",
  exact = FALSE
)

resultado_teste_regimes <- tibble(
  estatistica_W =
    unname(teste_distancia_regimes$statistic),
  
  p_valor =
    unname(teste_distancia_regimes$p.value),
  
  p_valor_formatado = case_when(
    p_valor < 0.001 ~ "< 0,001",
    
    TRUE ~ stringr::str_replace(
      sprintf("%.4f", p_valor),
      fixed("."),
      ","
    )
  )
)

resultado_teste_regimes


# ============================================================
# 13. CASOS DE MAIOR E MENOR ALINHAMENTO
# ============================================================

casais_maior_alinhamento <- base_alinhamento_casais |>
  arrange(
    distancia_estrutural
  ) |>
  slice_head(
    n = 10
  ) |>
  select(
    id_casal,
    nacionalidade,
    id_mulher,
    id_homem,
    distancia_estrutural,
    regime_semanal_mulher,
    regime_semanal_homem,
    mesmo_regime
  )

casais_menor_alinhamento <- base_alinhamento_casais |>
  arrange(
    desc(distancia_estrutural)
  ) |>
  slice_head(
    n = 10
  ) |>
  select(
    id_casal,
    nacionalidade,
    id_mulher,
    id_homem,
    distancia_estrutural,
    regime_semanal_mulher,
    regime_semanal_homem,
    mesmo_regime
  )

print(
  casais_maior_alinhamento,
  n = Inf,
  width = Inf
)

print(
  casais_menor_alinhamento,
  n = Inf,
  width = Inf
)

saveRDS(
  base_alinhamento_casais,
  "dados/base_alinhamento_estrutural_casais.rds"
)

# ============================================================
# 15. TABELAS OFICIAIS DO ALINHAMENTO ESTRUTURAL
# ============================================================

tabela_distancia_nacionalidade_excel <-
  tabela_distancia_nacionalidade |>
  rename(
    `Nacionalidade` = nacionalidade,
    `Número de casais` = n_casais,
    `Média` = media,
    `Desvio-padrão` = desvio_padrao,
    `Mediana` = mediana,
    `Mínimo` = minimo,
    `Máximo` = maximo
  )

tabela_distancia_regimes_excel <-
  tabela_distancia_regimes |>
  rename(
    `Correspondência dos regimes` = correspondencia_regime,
    `Número de casais` = n_casais,
    `Média` = media,
    `Desvio-padrão` = desvio_padrao,
    `Mediana` = mediana,
    `Mínimo` = minimo,
    `Máximo` = maximo
  )

tabela_testes_alinhamento <- tibble(
  `Comparação` = c(
    "Casais brasileiros versus venezuelanos",
    "Mesmo regime versus regimes diferentes"
  ),
  
  `Teste` = c(
    "Wilcoxon–Mann–Whitney",
    "Wilcoxon–Mann–Whitney"
  ),
  
  `Estatística W` = c(
    resultado_teste_distancia$estatistica_W,
    resultado_teste_regimes$estatistica_W
  ),
  
  `p-valor` = c(
    resultado_teste_distancia$p_valor_formatado,
    resultado_teste_regimes$p_valor_formatado
  ),
  
  `Interpretação` = c(
    "Sem evidência de diferença segundo nacionalidade",
    "Menor distância entre casais classificados no mesmo regime"
  )
)

casais_maior_alinhamento_excel <-
  casais_maior_alinhamento |>
  mutate(
    distancia_estrutural = round(
      distancia_estrutural,
      3
    ),
    
    mesmo_regime = if_else(
      mesmo_regime,
      "Sim",
      "Não"
    )
  ) |>
  rename(
    `Casal` = id_casal,
    `Nacionalidade` = nacionalidade,
    `Mulher` = id_mulher,
    `Homem` = id_homem,
    `Distância estrutural` = distancia_estrutural,
    `Regime da mulher` = regime_semanal_mulher,
    `Regime do homem` = regime_semanal_homem,
    `Mesmo regime` = mesmo_regime
  )

casais_menor_alinhamento_excel <-
  casais_menor_alinhamento |>
  mutate(
    distancia_estrutural = round(
      distancia_estrutural,
      3
    ),
    
    mesmo_regime = if_else(
      mesmo_regime,
      "Sim",
      "Não"
    )
  ) |>
  rename(
    `Casal` = id_casal,
    `Nacionalidade` = nacionalidade,
    `Mulher` = id_mulher,
    `Homem` = id_homem,
    `Distância estrutural` = distancia_estrutural,
    `Regime da mulher` = regime_semanal_mulher,
    `Regime do homem` = regime_semanal_homem,
    `Mesmo regime` = mesmo_regime
  )

# ============================================================
# 16. EXCEL OFICIAL
# ============================================================

arquivo_excel_alinhamento <- paste0(
  "resultados/tabelas/",
  "tabela_alinhamento_estrutural_casais.xlsx"
)

wb_alinhamento <- openxlsx::createWorkbook()

openxlsx::addWorksheet(
  wb_alinhamento,
  "Por nacionalidade",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_alinhamento,
  "Correspondência regimes",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_alinhamento,
  "Testes",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_alinhamento,
  "Maior alinhamento",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_alinhamento,
  "Menor alinhamento",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_alinhamento,
  "Notas",
  gridLines = FALSE
)

openxlsx::writeData(
  wb_alinhamento,
  "Por nacionalidade",
  "Distância estrutural entre as sequências semanais dos parceiros segundo nacionalidade",
  startRow = 1
)

openxlsx::writeData(
  wb_alinhamento,
  "Por nacionalidade",
  tabela_distancia_nacionalidade_excel,
  startRow = 3
)

openxlsx::writeData(
  wb_alinhamento,
  "Correspondência regimes",
  "Distância estrutural segundo a correspondência dos regimes semanais",
  startRow = 1
)

openxlsx::writeData(
  wb_alinhamento,
  "Correspondência regimes",
  tabela_distancia_regimes_excel,
  startRow = 3
)

openxlsx::writeData(
  wb_alinhamento,
  "Testes",
  "Testes de comparação da distância estrutural",
  startRow = 1
)

openxlsx::writeData(
  wb_alinhamento,
  "Testes",
  tabela_testes_alinhamento,
  startRow = 3
)

openxlsx::writeData(
  wb_alinhamento,
  "Maior alinhamento",
  "Dez casais com maior semelhança estrutural",
  startRow = 1
)

openxlsx::writeData(
  wb_alinhamento,
  "Maior alinhamento",
  casais_maior_alinhamento_excel,
  startRow = 3
)

openxlsx::writeData(
  wb_alinhamento,
  "Menor alinhamento",
  "Dez casais com menor semelhança estrutural",
  startRow = 1
)

openxlsx::writeData(
  wb_alinhamento,
  "Menor alinhamento",
  casais_menor_alinhamento_excel,
  startRow = 3
)

notas_alinhamento <- data.frame(
  Informação = c(
    "Unidade de análise",
    "Número de casais",
    "Medida",
    "Interpretação",
    "Sentido da medida",
    "Calendário",
    "Simultaneidade",
    "Comparação por regime",
    "Fonte"
  ),
  
  Descrição = c(
    "Casal",
    "60 casais: 40 brasileiros e 20 venezuelanos",
    "Distância de Hamming normalizada entre as sequências semanais dos parceiros",
    "A medida representa a diferença estrutural entre os horários semanais",
    "Valores menores indicam maior semelhança; valores maiores indicam maior diferença",
    "As sequências foram padronizadas de segunda-feira a domingo",
    paste0(
      "A medida não representa simultaneidade cronológica observada, ",
      "pois não há datas de preenchimento individual"
    ),
    paste0(
      "A associação entre distância e correspondência dos regimes é ",
      "apresentada como verificação de coerência interna, pois ambas as ",
      "medidas derivam das mesmas sequências"
    ),
    "Elaboração própria com base nos diários de uso do tempo"
  ),
  
  stringsAsFactors = FALSE
)

openxlsx::writeData(
  wb_alinhamento,
  "Notas",
  notas_alinhamento,
  startRow = 1
)

estilo_titulo <- openxlsx::createStyle(
  fontSize = 14,
  textDecoration = "bold"
)

estilo_cabecalho <- openxlsx::createStyle(
  textDecoration = "bold",
  halign = "center",
  valign = "center",
  wrapText = TRUE,
  border = "Bottom"
)

tabelas_alinhamento <- list(
  "Por nacionalidade" =
    tabela_distancia_nacionalidade_excel,
  
  "Correspondência regimes" =
    tabela_distancia_regimes_excel,
  
  "Testes" =
    tabela_testes_alinhamento,
  
  "Maior alinhamento" =
    casais_maior_alinhamento_excel,
  
  "Menor alinhamento" =
    casais_menor_alinhamento_excel
)

for (aba in names(tabelas_alinhamento)) {
  
  openxlsx::addStyle(
    wb_alinhamento,
    aba,
    estilo_titulo,
    rows = 1,
    cols = 1
  )
  
  openxlsx::addStyle(
    wb_alinhamento,
    aba,
    estilo_cabecalho,
    rows = 3,
    cols = 1:ncol(tabelas_alinhamento[[aba]]),
    gridExpand = TRUE
  )
  
  openxlsx::setColWidths(
    wb_alinhamento,
    aba,
    cols = 1:ncol(tabelas_alinhamento[[aba]]),
    widths = "auto"
  )
  
  openxlsx::freezePane(
    wb_alinhamento,
    aba,
    firstActiveRow = 4
  )
}

openxlsx::setColWidths(
  wb_alinhamento,
  "Notas",
  cols = 1,
  widths = 32
)

openxlsx::setColWidths(
  wb_alinhamento,
  "Notas",
  cols = 2,
  widths = 90
)

openxlsx::saveWorkbook(
  wb_alinhamento,
  arquivo_excel_alinhamento,
  overwrite = TRUE
)

file.exists(
  arquivo_excel_alinhamento
)

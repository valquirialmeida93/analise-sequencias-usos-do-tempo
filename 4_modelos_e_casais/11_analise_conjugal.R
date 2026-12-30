# ============================================================
# TESE — USOS DO TEMPO
# Script 11: preparação da análise conjugal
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

base_duracoes <- readRDS(
  "dados/base_duracoes_semanais.rds"
)

base_regimes <- readRDS(
  "dados/base_regimes_semanais_final_com_socio.rds"
)

base_tipos_dia <- readRDS(
  "dados/base_dias_com_tipos.rds"
)

dim(base_duracoes)
dim(base_regimes)
dim(base_tipos_dia)

# ============================================================
# 2. JUNTAR APENAS A CLASSIFICAÇÃO DO REGIME SEMANAL
# ============================================================

base_individual_conjugal <- base_duracoes |>
  left_join(
    base_regimes |>
      select(
        id_casal,
        id_pessoa,
        regime_semanal
      ),
    by = c(
      "id_casal",
      "id_pessoa"
    )
  )

names(base_individual_conjugal)[
  stringr::str_detect(
    names(base_individual_conjugal),
    "\\.x$|\\.y$"
  )
]

c(
  "sexo",
  "nacionalidade",
  "idade",
  "faixa_idade",
  "raca_cor",
  "escolaridade_agrupada",
  "situacao_trabalho",
  "ocupado",
  "renda_ord",
  "tem_filhos",
  "n_filhos",
  "ciclo_cuidado",
  "regime_semanal"
) %in% names(base_individual_conjugal)

dim(base_individual_conjugal)

base_individual_conjugal |>
  summarise(
    pessoas = n(),
    casais = n_distinct(id_casal),
    sexo_ausente = sum(is.na(sexo)),
    regime_ausente = sum(is.na(regime_semanal))
  )


# ============================================================
# 3. VERIFICAÇÃO DA COMPOSIÇÃO DOS CASAIS
# ============================================================

composicao_casais <- base_individual_conjugal |>
  count(
    id_casal,
    nacionalidade,
    sexo
  ) |>
  group_by(
    id_casal,
    nacionalidade
  ) |>
  summarise(
    n_pessoas = sum(n),
    
    n_mulheres = sum(
      n[sexo == "Feminino"]
    ),
    
    n_homens = sum(
      n[sexo == "Masculino"]
    ),
    
    .groups = "drop"
  )

composicao_casais |>
  filter(
    n_pessoas != 2 |
      n_mulheres != 1 |
      n_homens != 1
  )

composicao_casais |>
  summarise(
    numero_de_casais = n(),
    casais_brasileiros = sum(
      nacionalidade == "Brasileira"
    ),
    casais_venezuelanos = sum(
      nacionalidade == "Venezuelana"
    )
  )


# ============================================================
# 4. VARIÁVEIS DE DURAÇÃO
# ============================================================

variaveis_conjugais <- c(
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

setdiff(
  variaveis_conjugais,
  names(base_individual_conjugal)
)

# ============================================================
# 5. BASE COM UMA LINHA POR CASAL
# ============================================================

base_casais <- base_individual_conjugal |>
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
    id_pessoa,
    idade,
    faixa_idade,
    escolaridade_agrupada,
    situacao_trabalho,
    ocupado,
    renda_ord,
    tem_filhos,
    n_filhos,
    ciclo_cuidado,
    regime_semanal,
    all_of(variaveis_conjugais)
  ) |>
  pivot_wider(
    names_from = parceiro,
    values_from = c(
      id_pessoa,
      idade,
      faixa_idade,
      escolaridade_agrupada,
      situacao_trabalho,
      ocupado,
      renda_ord,
      tem_filhos,
      n_filhos,
      ciclo_cuidado,
      regime_semanal,
      all_of(variaveis_conjugais)
    ),
    names_sep = "_"
  )

dim(base_casais)

base_casais |>
  count(nacionalidade)


# ============================================================
# 6. DIFERENÇAS CONJUGAIS NAS DURAÇÕES
# ============================================================

base_casais <- base_casais |>
  mutate(
    dif_emprego =
      horas_emprego_mulher -
      horas_emprego_homem,
    
    dif_domestico =
      horas_domestico_mulher -
      horas_domestico_homem,
    
    dif_cuidado =
      horas_cuidado_mulher -
      horas_cuidado_homem,
    
    dif_educacao =
      horas_educacao_mulher -
      horas_educacao_homem,
    
    dif_atividade_fisica =
      horas_atividade_fisica_mulher -
      horas_atividade_fisica_homem,
    
    dif_lazer =
      horas_lazer_mulher -
      horas_lazer_homem,
    
    dif_religiosidade =
      horas_religiosidade_mulher -
      horas_religiosidade_homem,
    
    dif_sono =
      horas_sono_mulher -
      horas_sono_homem,
    
    dif_alimentacao =
      horas_alimentacao_mulher -
      horas_alimentacao_homem,
    
    dif_deslocamento =
      horas_deslocamento_mulher -
      horas_deslocamento_homem,
    
    dif_cuidados_pessoais =
      horas_cuidados_pessoais_mulher -
      horas_cuidados_pessoais_homem,
    
    dif_outras =
      horas_outras_mulher -
      horas_outras_homem
  )

names(base_casais)[
  stringr::str_starts(
    names(base_casais),
    "dif_"
  )
]

base_casais |>
  summarise(
    across(
      starts_with("dif_"),
      ~ sum(is.na(.x))
    )
  )

# ============================================================
# 7. INDICADORES SINTÉTICOS DE TRABALHO
# ============================================================

base_casais <- base_casais |>
  mutate(
    horas_trabalho_nao_remunerado_mulher =
      horas_domestico_mulher +
      horas_cuidado_mulher,
    
    horas_trabalho_nao_remunerado_homem =
      horas_domestico_homem +
      horas_cuidado_homem,
    
    dif_trabalho_nao_remunerado =
      horas_trabalho_nao_remunerado_mulher -
      horas_trabalho_nao_remunerado_homem,
    
    horas_trabalho_total_mulher =
      horas_emprego_mulher +
      horas_domestico_mulher +
      horas_cuidado_mulher,
    
    horas_trabalho_total_homem =
      horas_emprego_homem +
      horas_domestico_homem +
      horas_cuidado_homem,
    
    dif_trabalho_total =
      horas_trabalho_total_mulher -
      horas_trabalho_total_homem
  )

base_casais |>
  summarise(
    ausentes_trabalho_nao_remunerado =
      sum(is.na(dif_trabalho_nao_remunerado)),
    
    ausentes_trabalho_total =
      sum(is.na(dif_trabalho_total)),
    
    erros_trabalho_nao_remunerado =
      sum(
        dif_trabalho_nao_remunerado !=
          dif_domestico + dif_cuidado
      ),
    
    erros_trabalho_total =
      sum(
        dif_trabalho_total !=
          dif_emprego +
          dif_domestico +
          dif_cuidado
      )
  )


# ============================================================
# 8. CORRESPONDÊNCIA DOS REGIMES SEMANAIS
# ============================================================

base_casais <- base_casais |>
  mutate(
    mesmo_regime =
      regime_semanal_mulher ==
      regime_semanal_homem,
    
    combinacao_regimes = paste(
      as.character(regime_semanal_mulher),
      as.character(regime_semanal_homem),
      sep = " | "
    )
  )

base_casais |>
  summarise(
    regimes_mulher_ausentes =
      sum(is.na(regime_semanal_mulher)),
    
    regimes_homem_ausentes =
      sum(is.na(regime_semanal_homem)),
    
    mesmo_regime_ausente =
      sum(is.na(mesmo_regime)),
    
    combinacao_ausente =
      sum(is.na(combinacao_regimes))
  )

base_casais |>
  count(
    nacionalidade,
    mesmo_regime
  )

base_casais |>
  count(
    nacionalidade,
    combinacao_regimes,
    sort = TRUE
  ) |>
  print(
    n = Inf
  )


# ============================================================
# 9. SALVAMENTO DA BASE CONJUGAL
# ============================================================

saveRDS(
  base_casais,
  "dados/base_analise_conjugal.rds"
)

file.exists(
  "dados/base_analise_conjugal.rds"
)

# ============================================================
# 10. DESCRIÇÃO DAS DIFERENÇAS CONJUGAIS
# ============================================================

variaveis_diferencas_centrais <- c(
  "dif_emprego",
  "dif_domestico",
  "dif_cuidado",
  "dif_trabalho_nao_remunerado",
  "dif_trabalho_total"
)

rotulos_diferencas_centrais <- c(
  dif_emprego =
    "Emprego ou busca por emprego",
  
  dif_domestico =
    "Trabalho doméstico não remunerado",
  
  dif_cuidado =
    "Trabalho de cuidados não remunerado",
  
  dif_trabalho_nao_remunerado =
    "Trabalho não remunerado total",
  
  dif_trabalho_total =
    "Carga total de trabalho"
)


tabela_diferencas_conjugais <- base_casais |>
  select(
    id_casal,
    nacionalidade,
    all_of(variaveis_diferencas_centrais)
  ) |>
  pivot_longer(
    cols = all_of(variaveis_diferencas_centrais),
    names_to = "indicador",
    values_to = "diferenca_horas"
  ) |>
  group_by(
    indicador
  ) |>
  summarise(
    n_casais = n(),
    media = mean(diferenca_horas),
    desvio_padrao = sd(diferenca_horas),
    mediana = median(diferenca_horas),
    minimo = min(diferenca_horas),
    maximo = max(diferenca_horas),
    
    percentual_maior_mulher =
      100 * mean(diferenca_horas > 0),
    
    percentual_igual =
      100 * mean(diferenca_horas == 0),
    
    percentual_maior_homem =
      100 * mean(diferenca_horas < 0),
    
    .groups = "drop"
  ) |>
  mutate(
    indicador = recode(
      indicador,
      !!!rotulos_diferencas_centrais
    ),
    
    across(
      c(
        media,
        desvio_padrao,
        mediana,
        minimo,
        maximo,
        percentual_maior_mulher,
        percentual_igual,
        percentual_maior_homem
      ),
      ~ round(.x, 1)
    )
  )

print(
  tabela_diferencas_conjugais,
  n = Inf,
  width = Inf
)

tabela_diferencas_nacionalidade <- base_casais |>
  select(
    id_casal,
    nacionalidade,
    all_of(variaveis_diferencas_centrais)
  ) |>
  pivot_longer(
    cols = all_of(variaveis_diferencas_centrais),
    names_to = "indicador",
    values_to = "diferenca_horas"
  ) |>
  group_by(
    nacionalidade,
    indicador
  ) |>
  summarise(
    n_casais = n(),
    media = mean(diferenca_horas),
    desvio_padrao = sd(diferenca_horas),
    mediana = median(diferenca_horas),
    
    percentual_maior_mulher =
      100 * mean(diferenca_horas > 0),
    
    percentual_igual =
      100 * mean(diferenca_horas == 0),
    
    percentual_maior_homem =
      100 * mean(diferenca_horas < 0),
    
    .groups = "drop"
  ) |>
  mutate(
    indicador = recode(
      indicador,
      !!!rotulos_diferencas_centrais
    ),
    
    across(
      c(
        media,
        desvio_padrao,
        mediana,
        percentual_maior_mulher,
        percentual_igual,
        percentual_maior_homem
      ),
      ~ round(.x, 1)
    )
  )

print(
  tabela_diferencas_nacionalidade,
  n = Inf,
  width = Inf
)

# ============================================================
# 12. TESTES PAREADOS DAS DIFERENÇAS CONJUGAIS
# ============================================================

testar_diferenca_zero <- function(dados, variavel) {
  
  valores <- dados[[variavel]]
  
  valores <- valores[
    !is.na(valores)
  ]
  
  teste <- wilcox.test(
    valores,
    mu = 0,
    alternative = "two.sided",
    exact = FALSE,
    conf.int = FALSE
  )
  
  tibble(
    indicador = variavel,
    n_casais = length(valores),
    media = mean(valores),
    mediana = median(valores),
    estatistica_V = unname(teste$statistic),
    p_valor = unname(teste$p.value)
  )
}

resultados_wilcoxon_geral <- lapply(
  variaveis_diferencas_centrais,
  function(var) {
    
    testar_diferenca_zero(
      dados = base_casais,
      variavel = var
    )
  }
) |>
  bind_rows() |>
  mutate(
    indicador = recode(
      indicador,
      !!!rotulos_diferencas_centrais
    ),
    
    media = round(media, 1),
    mediana = round(mediana, 1),
    
    p_valor_formatado = case_when(
      p_valor < 0.001 ~ "< 0,001",
      TRUE ~ stringr::str_replace(
        sprintf("%.4f", p_valor),
        fixed("."),
        ","
      )
    )
  )

print(
  resultados_wilcoxon_geral,
  n = Inf,
  width = Inf
)

resultados_wilcoxon_nacionalidade <- lapply(
  unique(base_casais$nacionalidade),
  function(nac) {
    
    dados_nac <- base_casais |>
      filter(
        nacionalidade == nac
      )
    
    lapply(
      variaveis_diferencas_centrais,
      function(var) {
        
        testar_diferenca_zero(
          dados = dados_nac,
          variavel = var
        ) |>
          mutate(
            nacionalidade = nac
          )
      }
    ) |>
      bind_rows()
  }
) |>
  bind_rows() |>
  mutate(
    indicador = recode(
      indicador,
      !!!rotulos_diferencas_centrais
    ),
    
    media = round(media, 1),
    mediana = round(mediana, 1),
    
    p_valor_formatado = case_when(
      p_valor < 0.001 ~ "< 0,001",
      TRUE ~ stringr::str_replace(
        sprintf("%.4f", p_valor),
        fixed("."),
        ","
      )
    )
  ) |>
  select(
    nacionalidade,
    indicador,
    n_casais,
    media,
    mediana,
    estatistica_V,
    p_valor,
    p_valor_formatado
  )

print(
  resultados_wilcoxon_nacionalidade,
  n = Inf,
  width = Inf
)


# ============================================================
# 14. CORREÇÃO PARA MÚLTIPLOS TESTES
# ============================================================

resultados_wilcoxon_geral <- resultados_wilcoxon_geral |>
  mutate(
    p_ajustado_bh = p.adjust(
      p_valor,
      method = "BH"
    ),
    
    p_ajustado_formatado = case_when(
      p_ajustado_bh < 0.001 ~ "< 0,001",
      TRUE ~ stringr::str_replace(
        sprintf("%.4f", p_ajustado_bh),
        fixed("."),
        ","
      )
    ),
    
    resultado_ajustado = case_when(
      p_ajustado_bh < 0.05 ~
        "Diferença distinta de zero",
      
      TRUE ~
        "Sem evidência após correção"
    )
  )

resultados_wilcoxon_nacionalidade <-
  resultados_wilcoxon_nacionalidade |>
  group_by(nacionalidade) |>
  mutate(
    p_ajustado_bh = p.adjust(
      p_valor,
      method = "BH"
    ),
    
    p_ajustado_formatado = case_when(
      p_ajustado_bh < 0.001 ~ "< 0,001",
      TRUE ~ stringr::str_replace(
        sprintf("%.4f", p_ajustado_bh),
        fixed("."),
        ","
      )
    ),
    
    resultado_ajustado = case_when(
      p_ajustado_bh < 0.05 ~
        "Diferença distinta de zero",
      
      TRUE ~
        "Sem evidência após correção"
    )
  ) |>
  ungroup()

resultados_wilcoxon_geral |>
  select(
    indicador,
    media,
    mediana,
    p_valor_formatado,
    p_ajustado_formatado,
    resultado_ajustado
  ) |>
  print(
    n = Inf,
    width = Inf
  )

# ============================================================
# 15. COMPARAÇÃO DAS DIFERENÇAS ENTRE NACIONALIDADES
# ============================================================

comparar_nacionalidades <- function(dados, variavel) {
  
  formula_teste <- as.formula(
    paste(
      variavel,
      "~ nacionalidade"
    )
  )
  
  teste <- wilcox.test(
    formula_teste,
    data = dados,
    alternative = "two.sided",
    exact = FALSE
  )
  
  resumo <- dados |>
    group_by(nacionalidade) |>
    summarise(
      n_casais = n(),
      media = mean(.data[[variavel]]),
      mediana = median(.data[[variavel]]),
      .groups = "drop"
    )
  
  tibble(
    indicador = variavel,
    
    media_brasileira =
      resumo$media[
        resumo$nacionalidade == "Brasileira"
      ],
    
    mediana_brasileira =
      resumo$mediana[
        resumo$nacionalidade == "Brasileira"
      ],
    
    media_venezuelana =
      resumo$media[
        resumo$nacionalidade == "Venezuelana"
      ],
    
    mediana_venezuelana =
      resumo$mediana[
        resumo$nacionalidade == "Venezuelana"
      ],
    
    estatistica_W =
      unname(teste$statistic),
    
    p_valor =
      unname(teste$p.value)
  )
}

resultados_comparacao_nacionalidades <- lapply(
  variaveis_diferencas_centrais,
  function(var) {
    
    comparar_nacionalidades(
      dados = base_casais,
      variavel = var
    )
  }
) |>
  bind_rows() |>
  mutate(
    indicador = recode(
      indicador,
      !!!rotulos_diferencas_centrais
    ),
    
    p_ajustado_bh = p.adjust(
      p_valor,
      method = "BH"
    ),
    
    across(
      c(
        media_brasileira,
        mediana_brasileira,
        media_venezuelana,
        mediana_venezuelana
      ),
      ~ round(.x, 1)
    ),
    
    p_valor_formatado = case_when(
      p_valor < 0.001 ~ "< 0,001",
      TRUE ~ stringr::str_replace(
        sprintf("%.4f", p_valor),
        fixed("."),
        ","
      )
    ),
    
    p_ajustado_formatado = case_when(
      p_ajustado_bh < 0.001 ~ "< 0,001",
      TRUE ~ stringr::str_replace(
        sprintf("%.4f", p_ajustado_bh),
        fixed("."),
        ","
      )
    )
  )

print(
  resultados_comparacao_nacionalidades,
  n = Inf,
  width = Inf
)

saveRDS(
  resultados_wilcoxon_geral,
  "dados/resultados_wilcoxon_conjugal_geral.rds"
)

saveRDS(
  resultados_wilcoxon_nacionalidade,
  "dados/resultados_wilcoxon_conjugal_nacionalidade.rds"
)

saveRDS(
  resultados_comparacao_nacionalidades,
  "dados/resultados_comparacao_conjugal_nacionalidades.rds"
)


# ============================================================
# 16. BASE LONGA PARA A FIGURA DAS DIFERENÇAS CONJUGAIS
# ============================================================

dados_figura_diferencas <- base_casais |>
  select(
    id_casal,
    nacionalidade,
    all_of(variaveis_diferencas_centrais)
  ) |>
  pivot_longer(
    cols = all_of(variaveis_diferencas_centrais),
    names_to = "indicador",
    values_to = "diferenca_horas"
  ) |>
  mutate(
    indicador = recode(
      indicador,
      !!!rotulos_diferencas_centrais
    ),
    
    indicador = factor(
      indicador,
      levels = c(
        "Emprego ou busca por emprego",
        "Trabalho doméstico não remunerado",
        "Trabalho de cuidados não remunerado",
        "Trabalho não remunerado total",
        "Carga total de trabalho"
      )
    ),
    
    nacionalidade = factor(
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


# ============================================================
# 17. FIGURA OFICIAL DAS DIFERENÇAS CONJUGAIS
# ============================================================

figura_diferencas_conjugais <- ggplot(
  dados_figura_diferencas,
  aes(
    x = indicador,
    y = diferenca_horas,
    fill = nacionalidade
  )
) +
  geom_hline(
    yintercept = 0,
    linewidth = 0.6,
    linetype = "dashed",
    color = "gray35"
  ) +
  geom_boxplot(
    position = position_dodge(
      width = 0.75
    ),
    width = 0.62,
    outlier.shape = 21,
    outlier.size = 1.8,
    linewidth = 0.45,
    alpha = 0.85
  ) +
  scale_fill_manual(
    values = cores_nacionalidade_casais
  ) +
  coord_flip() +
  labs(
    title = "Diferenças conjugais na duração semanal das atividades",
    subtitle = paste0(
      "Diferença calculada como horas da mulher menos horas do homem, ",
      "segundo nacionalidade"
    ),
    x = NULL,
    y = "Diferença semanal em horas",
    fill = NULL,
    caption = paste0(
      "Nota: valores positivos indicam maior duração feminina; ",
      "valores negativos indicam maior duração masculina. ",
      "A linha tracejada representa igualdade entre os parceiros. ",
      "Fonte: elaboração própria com base nos diários de uso do tempo."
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
    plot.subtitle = element_text(
      size = 10.5
    ),
    axis.text.y = element_text(
      size = 9.5
    ),
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    plot.caption = element_text(
      hjust = 0,
      size = 8
    )
  )

figura_diferencas_conjugais

ggsave(
  filename = "resultados/graficos/figura_diferencas_conjugais.png",
  plot = figura_diferencas_conjugais,
  width = 12,
  height = 7.5,
  units = "in",
  dpi = 300,
  bg = "white"
)


# ============================================================
# 18. PREPARAÇÃO DAS TABELAS OFICIAIS DA ANÁLISE CONJUGAL
# ============================================================

tabela_diferencas_geral_excel <- tabela_diferencas_conjugais |>
  rename(
    `Indicador` = indicador,
    `Número de casais` = n_casais,
    `Média da diferença` = media,
    `Desvio-padrão` = desvio_padrao,
    `Mediana` = mediana,
    `Mínimo` = minimo,
    `Máximo` = maximo,
    `% com maior duração feminina` = percentual_maior_mulher,
    `% com igualdade` = percentual_igual,
    `% com maior duração masculina` = percentual_maior_homem
  )

tabela_diferencas_nacionalidade_excel <-
  tabela_diferencas_nacionalidade |>
  rename(
    `Nacionalidade` = nacionalidade,
    `Indicador` = indicador,
    `Número de casais` = n_casais,
    `Média da diferença` = media,
    `Desvio-padrão` = desvio_padrao,
    `Mediana` = mediana,
    `% com maior duração feminina` = percentual_maior_mulher,
    `% com igualdade` = percentual_igual,
    `% com maior duração masculina` = percentual_maior_homem
  )

tabela_wilcoxon_geral_excel <-
  resultados_wilcoxon_geral |>
  select(
    indicador,
    n_casais,
    media,
    mediana,
    p_valor_formatado,
    p_ajustado_formatado,
    resultado_ajustado
  ) |>
  rename(
    `Indicador` = indicador,
    `Número de casais` = n_casais,
    `Média da diferença` = media,
    `Mediana` = mediana,
    `p-valor` = p_valor_formatado,
    `p-valor ajustado (BH)` = p_ajustado_formatado,
    `Resultado após correção` = resultado_ajustado
  )

tabela_wilcoxon_nacionalidade_excel <-
  resultados_wilcoxon_nacionalidade |>
  select(
    nacionalidade,
    indicador,
    n_casais,
    media,
    mediana,
    p_valor_formatado,
    p_ajustado_formatado,
    resultado_ajustado
  ) |>
  rename(
    `Nacionalidade` = nacionalidade,
    `Indicador` = indicador,
    `Número de casais` = n_casais,
    `Média da diferença` = media,
    `Mediana` = mediana,
    `p-valor` = p_valor_formatado,
    `p-valor ajustado (BH)` = p_ajustado_formatado,
    `Resultado após correção` = resultado_ajustado
  )

tabela_comparacao_nacionalidades_excel <-
  resultados_comparacao_nacionalidades |>
  select(
    indicador,
    media_brasileira,
    mediana_brasileira,
    media_venezuelana,
    mediana_venezuelana,
    p_valor_formatado,
    p_ajustado_formatado
  ) |>
  rename(
    `Indicador` = indicador,
    `Média — casais brasileiros` = media_brasileira,
    `Mediana — casais brasileiros` = mediana_brasileira,
    `Média — casais venezuelanos` = media_venezuelana,
    `Mediana — casais venezuelanos` = mediana_venezuelana,
    `p-valor` = p_valor_formatado,
    `p-valor ajustado (BH)` = p_ajustado_formatado
  )

tabela_correspondencia_regimes_excel <- base_casais |>
  count(
    nacionalidade,
    mesmo_regime,
    name = "numero_de_casais"
  ) |>
  group_by(nacionalidade) |>
  mutate(
    percentual = round(
      100 * numero_de_casais / sum(numero_de_casais),
      1
    )
  ) |>
  ungroup() |>
  mutate(
    mesmo_regime = if_else(
      mesmo_regime,
      "Mesmo regime",
      "Regimes diferentes"
    )
  ) |>
  rename(
    `Nacionalidade` = nacionalidade,
    `Correspondência dos regimes` = mesmo_regime,
    `Número de casais` = numero_de_casais,
    `Percentual` = percentual
  )


# ============================================================
# 19. EXPORTAÇÃO DO EXCEL OFICIAL
# ============================================================

arquivo_excel_conjugal <- paste0(
  "resultados/tabelas/",
  "tabela_analise_conjugal.xlsx"
)

wb_conjugal <- openxlsx::createWorkbook()

openxlsx::addWorksheet(
  wb_conjugal,
  "Diferenças gerais",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_conjugal,
  "Por nacionalidade",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_conjugal,
  "Wilcoxon geral",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_conjugal,
  "Wilcoxon por nacionalidade",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_conjugal,
  "Comparação nacionalidades",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_conjugal,
  "Regimes conjugais",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_conjugal,
  "Notas",
  gridLines = FALSE
)

openxlsx::writeData(
  wb_conjugal,
  "Diferenças gerais",
  "Tabela — Diferenças conjugais nas durações semanais",
  startRow = 1
)

openxlsx::writeData(
  wb_conjugal,
  "Diferenças gerais",
  tabela_diferencas_geral_excel,
  startRow = 3
)

openxlsx::writeData(
  wb_conjugal,
  "Por nacionalidade",
  "Diferenças conjugais segundo nacionalidade",
  startRow = 1
)

openxlsx::writeData(
  wb_conjugal,
  "Por nacionalidade",
  tabela_diferencas_nacionalidade_excel,
  startRow = 3
)

openxlsx::writeData(
  wb_conjugal,
  "Wilcoxon geral",
  "Teste de Wilcoxon das diferenças conjugais em relação a zero",
  startRow = 1
)

openxlsx::writeData(
  wb_conjugal,
  "Wilcoxon geral",
  tabela_wilcoxon_geral_excel,
  startRow = 3
)

openxlsx::writeData(
  wb_conjugal,
  "Wilcoxon por nacionalidade",
  "Teste de Wilcoxon segundo nacionalidade",
  startRow = 1
)

openxlsx::writeData(
  wb_conjugal,
  "Wilcoxon por nacionalidade",
  tabela_wilcoxon_nacionalidade_excel,
  startRow = 3
)

openxlsx::writeData(
  wb_conjugal,
  "Comparação nacionalidades",
  "Comparação das diferenças conjugais entre nacionalidades",
  startRow = 1
)

openxlsx::writeData(
  wb_conjugal,
  "Comparação nacionalidades",
  tabela_comparacao_nacionalidades_excel,
  startRow = 3
)

openxlsx::writeData(
  wb_conjugal,
  "Regimes conjugais",
  "Correspondência dos regimes semanais dentro dos casais",
  startRow = 1
)

openxlsx::writeData(
  wb_conjugal,
  "Regimes conjugais",
  tabela_correspondencia_regimes_excel,
  startRow = 3
)

notas_conjugais <- data.frame(
  Informação = c(
    "Unidade de análise",
    "Número de casais",
    "Sentido da diferença",
    "Trabalho não remunerado total",
    "Carga total de trabalho",
    "Teste intraconjugal",
    "Comparação entre nacionalidades",
    "Correção para múltiplos testes",
    "Regimes semanais",
    "Fonte"
  ),
  
  Descrição = c(
    "Casal",
    "60 casais: 40 brasileiros e 20 venezuelanos",
    paste0(
      "Diferença calculada como duração semanal da mulher ",
      "menos duração semanal do homem"
    ),
    "Soma de trabalho doméstico e trabalho de cuidados",
    paste0(
      "Soma de emprego, trabalho doméstico e trabalho ",
      "de cuidados"
    ),
    "Teste de postos sinalizados de Wilcoxon",
    "Teste de Wilcoxon-Mann–Whitney",
    "Procedimento de Benjamini–Hochberg",
    paste0(
      "A correspondência de regimes indica classificação ",
      "no mesmo regime, não simultaneidade das atividades"
    ),
    "Elaboração própria com base nos diários de uso do tempo"
  )
)

openxlsx::writeData(
  wb_conjugal,
  "Notas",
  notas_conjugais,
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

tabelas_conjugais <- list(
  "Diferenças gerais" =
    tabela_diferencas_geral_excel,
  
  "Por nacionalidade" =
    tabela_diferencas_nacionalidade_excel,
  
  "Wilcoxon geral" =
    tabela_wilcoxon_geral_excel,
  
  "Wilcoxon por nacionalidade" =
    tabela_wilcoxon_nacionalidade_excel,
  
  "Comparação nacionalidades" =
    tabela_comparacao_nacionalidades_excel,
  
  "Regimes conjugais" =
    tabela_correspondencia_regimes_excel
)

for (aba in names(tabelas_conjugais)) {
  
  openxlsx::addStyle(
    wb_conjugal,
    aba,
    estilo_titulo,
    rows = 1,
    cols = 1
  )
  
  openxlsx::addStyle(
    wb_conjugal,
    aba,
    estilo_cabecalho,
    rows = 3,
    cols = 1:ncol(tabelas_conjugais[[aba]]),
    gridExpand = TRUE
  )
  
  openxlsx::setColWidths(
    wb_conjugal,
    aba,
    cols = 1:ncol(tabelas_conjugais[[aba]]),
    widths = "auto"
  )
  
  openxlsx::freezePane(
    wb_conjugal,
    aba,
    firstActiveRow = 4
  )
}

openxlsx::setColWidths(
  wb_conjugal,
  "Notas",
  cols = 1,
  widths = 34
)

openxlsx::setColWidths(
  wb_conjugal,
  "Notas",
  cols = 2,
  widths = 85
)


openxlsx::saveWorkbook(
  wb_conjugal,
  arquivo_excel_conjugal,
  overwrite = TRUE
)

file.exists(arquivo_excel_conjugal)

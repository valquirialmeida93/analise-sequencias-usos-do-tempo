# ============================================================
# TESE — USOS DO TEMPO
# Script 02: caracterização sociodemográfica da amostra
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
  "janitor",
  "ggplot2"
)

invisible(
  lapply(
    pacotes,
    library,
    character.only = TRUE
  )
)

base <- readRDS("dados/base_analitica_validada.rds")

dim(base)

# ============================================================
# 1. CONFERÊNCIA DAS VARIÁVEIS SOCIODEMOGRÁFICAS
# ============================================================

variaveis_categoricas <- c(
  "nacionalidade",
  "sexo",
  "raca_cor",
  "escolaridade",
  "trabalho",
  "renda",
  "filhos",
  "idade_filhos",
  "religiao",
  "status_migra"
)

for (var in variaveis_categoricas) {
  
  cat("\n\n==============================\n")
  cat("VARIÁVEL:", var, "\n")
  cat("==============================\n")
  
  print(
    base |>
      count(.data[[var]], sort = TRUE)
  )
}

# ============================================================
# 2. VARIÁVEIS NUMÉRICAS
# ============================================================

base |>
  summarise(
    n = n(),
    idade_media = mean(idade, na.rm = TRUE),
    idade_dp = sd(idade, na.rm = TRUE),
    idade_mediana = median(idade, na.rm = TRUE),
    idade_minima = min(idade, na.rm = TRUE),
    idade_maxima = max(idade, na.rm = TRUE)
  )

base |>
  group_by(grupo_nac_sexo) |>
  summarise(
    n = n(),
    idade_media = mean(idade, na.rm = TRUE),
    idade_dp = sd(idade, na.rm = TRUE),
    idade_mediana = median(idade, na.rm = TRUE),
    idade_minima = min(idade, na.rm = TRUE),
    idade_maxima = max(idade, na.rm = TRUE)
  )

base |>
  filter(nacionalidade == "Venezuelana") |>
  summarise(
    ano_chegada_medio = mean(ano_brasil, na.rm = TRUE),
    ano_chegada_mediano = median(ano_brasil, na.rm = TRUE),
    ano_chegada_minimo = min(ano_brasil, na.rm = TRUE),
    ano_chegada_maximo = max(ano_brasil, na.rm = TRUE)
  )


# ============================================================
# 3. CRIAÇÃO DAS VARIÁVEIS SOCIODEMOGRÁFICAS ANALÍTICAS
# ============================================================

base <- base |>
  mutate(
    
    # --------------------------------------------------------
    # 3.1 Escolaridade
    # --------------------------------------------------------
    
    escolaridade = case_when(
      str_to_lower(escolaridade) == "ensino médio completo" ~
        "Ensino médio completo",
      
      str_to_lower(escolaridade) == "superior incompleto" ~
        "Superior incompleto",
      
      TRUE ~ escolaridade
    ),
    
    escolaridade_agrupada = case_when(
      escolaridade == "Ensino médio completo" ~
        "Ensino médio completo",
      
      escolaridade == "Superior incompleto" ~
        "Superior incompleto",
      
      escolaridade == "Superior completo" ~
        "Superior completo",
      
      escolaridade == "Pós-graduação completa" ~
        "Pós-graduação completa",
      
      TRUE ~ NA_character_
    ),
    
    escolaridade_agrupada = factor(
      escolaridade_agrupada,
      levels = c(
        "Ensino médio completo",
        "Superior incompleto",
        "Superior completo",
        "Pós-graduação completa"
      ),
      ordered = TRUE
    ),
    
    # --------------------------------------------------------
    # 3.2 Situação de trabalho
    # --------------------------------------------------------
    
    situacao_trabalho = case_when(
      trabalho %in% c(
        "CLT",
        "Sim, formalmente (CLT, servidor público ou contrato formal equivalente)"
      ) ~ "Trabalho formal",
      
      str_detect(
        str_to_lower(trabalho),
        "autônom"
      ) ~ "Trabalho autônomo",
      
      trabalho ==
        "Sim, informalmente (sem carteira assinada ou contrato formal - inclui bolsistas)" ~
        "Trabalho informal",
      
      trabalho ==
        "Não, estou desempregado(a) e procurando trabalho" ~
        "Desempregado e procurando trabalho",
      
      str_starts(
        trabalho,
        "Não, "
      ) ~ "Fora da ocupação",
      
      TRUE ~ NA_character_
    ),
    
    ocupado = case_when(
      situacao_trabalho %in% c(
        "Trabalho formal",
        "Trabalho autônomo",
        "Trabalho informal"
      ) ~ "Ocupado",
      
      !is.na(situacao_trabalho) ~ "Não ocupado",
      
      TRUE ~ NA_character_
    ),
    
    # --------------------------------------------------------
    # 3.3 Renda individual
    # --------------------------------------------------------
    
    renda_ord = factor(
      renda,
      levels = c(
        "Sem rendimento",
        "Menos que 1 salário mínimo",
        "Entre 1 e 2 salários",
        "Entre 2 e 3 salários",
        "Entre 3 e 4 salários",
        "Entre 4 e 5 salários",
        "Mais de 5 salários mínimos"
      ),
      ordered = TRUE
    ),
    
    # --------------------------------------------------------
    # 3.4 Filhos
    # --------------------------------------------------------
    
    n_filhos = case_when(
      filhos == "Não possuo filhos" ~ 0,
      filhos == "1 filho(a)" ~ 1,
      filhos == "2 filhos(as)" ~ 2,
      filhos == "3 filhos(as)" ~ 3,
      filhos == "4 filhos(as)" ~ 4,
      TRUE ~ NA_real_
    ),
    
    tem_filhos = case_when(
      n_filhos == 0 ~ "Sem filhos",
      n_filhos > 0 ~ "Com filhos",
      TRUE ~ NA_character_
    ),
    
    # --------------------------------------------------------
    # 3.5 Ciclo de cuidado
    # Classificação segundo a idade do filho mais novo
    # --------------------------------------------------------
    
    ciclo_cuidado = case_when(
      n_filhos == 0 ~ "Sem filhos",
      
      str_detect(idade_filhos, "0 a 2|1 a 2") ~
        "Filho de 0 a 2 anos",
      
      str_detect(idade_filhos, "3 a 5|4 a 5") ~
        "Filho de 3 a 5 anos",
      
      str_detect(idade_filhos, "6 a 12|7 a 12") ~
        "Filho de 6 a 12 anos",
      
      str_detect(idade_filhos, "13 a 17") ~
        "Filho de 13 a 17 anos",
      
      str_detect(idade_filhos, "18 a 24|18 anos ou mais|25 anos ou mais") ~
        "Apenas filhos adultos",
      
      TRUE ~ NA_character_
    ),
    
    ciclo_cuidado = factor(
      ciclo_cuidado,
      levels = c(
        "Sem filhos",
        "Filho de 0 a 2 anos",
        "Filho de 3 a 5 anos",
        "Filho de 6 a 12 anos",
        "Filho de 13 a 17 anos",
        "Apenas filhos adultos"
      ),
      ordered = TRUE
    ),
    
    # --------------------------------------------------------
    # 3.6 Faixa etária
    # --------------------------------------------------------
    
    faixa_idade = cut(
      idade,
      breaks = c(20, 29, 39, 49, Inf),
      labels = c(
        "20 a 29 anos",
        "30 a 39 anos",
        "40 a 49 anos",
        "50 anos ou mais"
      ),
      right = TRUE,
      include.lowest = TRUE
    )
  )

# ============================================================
# 4. CONFERÊNCIA DAS VARIÁVEIS CRIADAS
# ============================================================

base |>
  count(escolaridade_agrupada)

base |>
  count(situacao_trabalho)

base |>
  count(ocupado)

base |>
  count(renda_ord)

base |>
  count(n_filhos)

base |>
  count(tem_filhos)

base |>
  count(ciclo_cuidado)

base |>
  count(faixa_idade)

base |>
  summarise(
    escolaridade_ausente = sum(is.na(escolaridade_agrupada)),
    trabalho_ausente = sum(is.na(situacao_trabalho)),
    renda_ausente = sum(is.na(renda_ord)),
    filhos_ausente = sum(is.na(n_filhos)),
    ciclo_cuidado_ausente = sum(is.na(ciclo_cuidado)),
    faixa_idade_ausente = sum(is.na(faixa_idade))
  )

# ============================================================
# 5. SALVAMENTO DA BASE SOCIODEMOGRÁFICA ANALÍTICA
# ============================================================

saveRDS(
  base,
  "dados/base_analitica_sociodemografica.rds"
)

file.exists("dados/base_analitica_sociodemografica.rds")

base_teste <- readRDS(
  "dados/base_analitica_sociodemografica.rds"
)

dim(base_teste)

# ============================================================
# 6. DISTRIBUIÇÃO DAS VARIÁVEIS POR NACIONALIDADE E SEXO
# ============================================================

variaveis_analiticas <- c(
  "raca_cor",
  "escolaridade_agrupada",
  "situacao_trabalho",
  "ocupado",
  "renda_ord",
  "tem_filhos",
  "ciclo_cuidado",
  "faixa_idade"
)

for (var in variaveis_analiticas) {
  
  cat("\n\n========================================\n")
  cat("VARIÁVEL:", var, "\n")
  cat("========================================\n")
  
  resultado <- base |>
    count(
      grupo_nac_sexo,
      categoria = .data[[var]]
    ) |>
    group_by(grupo_nac_sexo) |>
    mutate(
      percentual = round(
        100 * n / sum(n),
        1
      )
    ) |>
    ungroup()
  
  print(resultado)
}

base |>
  summarise(
    raca_cor_ausente = sum(is.na(raca_cor)),
    escolaridade_ausente = sum(is.na(escolaridade_agrupada)),
    trabalho_ausente = sum(is.na(situacao_trabalho)),
    ocupado_ausente = sum(is.na(ocupado)),
    renda_ausente = sum(is.na(renda_ord)),
    filhos_ausente = sum(is.na(tem_filhos)),
    ciclo_ausente = sum(is.na(ciclo_cuidado)),
    faixa_idade_ausente = sum(is.na(faixa_idade))
  )


# ============================================================
# 7. CONFERÊNCIA DETALHADA: RENDA
# ============================================================

tabela_renda_grupos <- base |>
  count(
    grupo_nac_sexo,
    renda_ord
  ) |>
  group_by(grupo_nac_sexo) |>
  mutate(
    percentual = round(
      100 * n / sum(n),
      1
    )
  ) |>
  ungroup()

print(
  tabela_renda_grupos,
  n = Inf
)

# ============================================================
# 8. CONFERÊNCIA DETALHADA: CICLO DE CUIDADO
# ============================================================

tabela_ciclo_grupos <- base |>
  count(
    grupo_nac_sexo,
    ciclo_cuidado
  ) |>
  group_by(grupo_nac_sexo) |>
  mutate(
    percentual = round(
      100 * n / sum(n),
      1
    )
  ) |>
  ungroup()

print(
  tabela_ciclo_grupos,
  n = Inf
)

base |>
  summarise(
    ciclo_ausente = sum(is.na(ciclo_cuidado)),
    faixa_idade_ausente = sum(is.na(faixa_idade))
  )

saveRDS(
  base,
  "dados/base_analitica_sociodemografica.rds"
)
base_salva <- readRDS(
  "dados/base_analitica_sociodemografica.rds"
)

base_salva |>
  count(faixa_idade)

# ============================================================
# 9. CARACTERIZAÇÃO DA IDADE POR NACIONALIDADE E SEXO
# ============================================================

tabela_idade <- base |>
  group_by(grupo_nac_sexo) |>
  summarise(
    n = n(),
    media = mean(idade, na.rm = TRUE),
    desvio_padrao = sd(idade, na.rm = TRUE),
    mediana = median(idade, na.rm = TRUE),
    minimo = min(idade, na.rm = TRUE),
    maximo = max(idade, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    media = round(media, 1),
    desvio_padrao = round(desvio_padrao, 1),
    mediana = round(mediana, 1)
  )

tabela_idade

tabela_idade_total <- base |>
  summarise(
    grupo_nac_sexo = "Total da amostra",
    n = n(),
    media = round(mean(idade, na.rm = TRUE), 1),
    desvio_padrao = round(sd(idade, na.rm = TRUE), 1),
    mediana = round(median(idade, na.rm = TRUE), 1),
    minimo = min(idade, na.rm = TRUE),
    maximo = max(idade, na.rm = TRUE)
  )

tabela_idade_final <- bind_rows(
  tabela_idade |>
    mutate(
      grupo_nac_sexo = as.character(grupo_nac_sexo)
    ),
  tabela_idade_total
)

tabela_idade_final

write.csv(
  tabela_idade_final,
  "resultados/tabelas/tabela_idade_por_grupo.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

file.exists(
  "resultados/tabelas/tabela_idade_por_grupo.csv"
)

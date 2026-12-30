# ============================================================
# TESE — USOS DO TEMPO
# Script 14: análise específica da subamostra venezuelana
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

base_duracoes <- readRDS(
  "dados/base_duracoes_semanais.rds"
)

base_indicadores <- readRDS(
  "dados/base_indicadores_temporais.rds"
)

base_regimes <- readRDS(
  "dados/base_regimes_semanais_final_com_socio.rds"
)

dim(base_duracoes)
dim(base_indicadores)
dim(base_regimes)

variaveis_migratorias <- c(
  "status_migra",
  "ano_brasil"
)

setdiff(
  variaveis_migratorias,
  names(base_indicadores)
)

setdiff(
  variaveis_migratorias,
  names(base_duracoes)
)

setdiff(
  variaveis_migratorias,
  names(base_regimes)
)


class(
  base_indicadores$status_migra
)

class(
  base_indicadores$ano_brasil
)

sort(
  unique(
    base_indicadores$status_migra
  )
)

sort(
  unique(
    base_indicadores$ano_brasil
  )
)

base_venezuelanos_inicial <- base_indicadores |>
  filter(
    nacionalidade == "Venezuelana"
  )

base_venezuelanos_inicial <- base_indicadores |>
  filter(
    nacionalidade == "Venezuelana"
  )


dim(base_venezuelanos_inicial)

base_venezuelanos_inicial |>
  summarise(
    pessoas = n(),
    pessoas_distintas = n_distinct(id_pessoa),
    casais = n_distinct(id_casal),
    mulheres = sum(sexo == "Feminino"),
    homens = sum(sexo == "Masculino"),
    status_ausente = sum(is.na(status_migra)),
    ano_brasil_ausente = sum(is.na(ano_brasil))
  )


base_venezuelanos_inicial |>
  count(
    status_migra,
    sort = TRUE,
    .drop = FALSE
  )

base_venezuelanos_inicial |>
  count(
    ano_brasil,
    sort = FALSE,
    .drop = FALSE
  ) |>
  arrange(ano_brasil)

base_venezuelanos_inicial |>
  count(
    sexo,
    status_migra,
    .drop = FALSE
  )


# ============================================================
# 6. TEMPO DE RESIDÊNCIA NO BRASIL
# ============================================================

base_venezuelanos <- base_venezuelanos_inicial |>
  mutate(
    tempo_brasil_anos =
      2026 - ano_brasil,
    
    faixa_tempo_brasil = case_when(
      tempo_brasil_anos >= 4 &
        tempo_brasil_anos <= 6 ~
        "4 a 6 anos",
      
      tempo_brasil_anos == 7 ~
        "7 anos",
      
      tempo_brasil_anos >= 8 &
        tempo_brasil_anos <= 10 ~
        "8 a 10 anos",
      
      TRUE ~ NA_character_
    ),
    
    faixa_tempo_brasil = factor(
      faixa_tempo_brasil,
      levels = c(
        "4 a 6 anos",
        "7 anos",
        "8 a 10 anos"
      ),
      ordered = TRUE
    )
  )

base_venezuelanos |>
  count(
    ano_brasil,
    tempo_brasil_anos
  ) |>
  arrange(ano_brasil)


base_venezuelanos |>
  count(
    faixa_tempo_brasil,
    .drop = FALSE
  )

base_venezuelanos |>
  summarise(
    pessoas = n(),
    tempo_ausente =
      sum(is.na(tempo_brasil_anos)),
    faixa_ausente =
      sum(is.na(faixa_tempo_brasil)),
    media_anos =
      mean(tempo_brasil_anos),
    desvio_padrao =
      sd(tempo_brasil_anos),
    mediana_anos =
      median(tempo_brasil_anos),
    minimo_anos =
      min(tempo_brasil_anos),
    maximo_anos =
      max(tempo_brasil_anos)
  )

base_venezuelanos |>
  count(
    status_migra,
    faixa_tempo_brasil,
    .drop = FALSE
  ) |>
  group_by(status_migra) |>
  mutate(
    percentual_no_status = round(
      100 * n / sum(n),
      1
    )
  ) |>
  ungroup() |>
  print(
    n = Inf
  )

base_venezuelanos |>
  group_by(status_migra) |>
  summarise(
    n = n(),
    media_tempo_brasil =
      round(mean(tempo_brasil_anos), 1),
    mediana_tempo_brasil =
      median(tempo_brasil_anos),
    minimo =
      min(tempo_brasil_anos),
    maximo =
      max(tempo_brasil_anos),
    .groups = "drop"
  )

# ============================================================
# 9. VARIÁVEIS DE DURAÇÃO SEMANAL
# ============================================================

variaveis_duracao_ven <- c(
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
  variaveis_duracao_ven,
  names(base_duracoes)
)

# ============================================================
# 10. BASE VENEZUELANA INTEGRADA
# ============================================================

base_venezuelanos_analise <- base_venezuelanos |>
  left_join(
    base_duracoes |>
      select(
        id_casal,
        id_pessoa,
        all_of(variaveis_duracao_ven)
      ),
    by = c(
      "id_casal",
      "id_pessoa"
    )
  ) |>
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

dim(base_venezuelanos_analise)

names(base_venezuelanos_analise)[
  stringr::str_detect(
    names(base_venezuelanos_analise),
    "\\.x$|\\.y$"
  )
]

base_venezuelanos_analise |>
  summarise(
    pessoas = n(),
    pessoas_distintas = n_distinct(id_pessoa),
    casais = n_distinct(id_casal),
    
    across(
      all_of(variaveis_duracao_ven),
      ~ sum(is.na(.x)),
      .names = "ausentes_{.col}"
    ),
    
    regime_ausente =
      sum(is.na(regime_semanal)),
    
    tempo_ausente =
      sum(is.na(tempo_brasil_anos)),
    
    status_ausente =
      sum(is.na(status_migra))
  )

base_venezuelanos_analise |>
  count(
    regime_semanal,
    sort = TRUE
  )

# sexo

base_venezuelanos_analise |>
  count(
    sexo,
    regime_semanal
  )

saveRDS(
  base_venezuelanos_analise,
  "dados/base_analise_venezuelanos.rds"
)

file.exists(
  "dados/base_analise_venezuelanos.rds"
)


# ============================================================
# 14. DURAÇÕES SEMANAIS SEGUNDO O TEMPO NO BRASIL
# ============================================================

rotulos_duracao_ven <- c(
  horas_emprego =
    "Emprego ou busca por emprego",
  
  horas_domestico =
    "Trabalho doméstico não remunerado",
  
  horas_cuidado =
    "Trabalho de cuidados não remunerado",
  
  horas_educacao =
    "Educação ou qualificação",
  
  horas_atividade_fisica =
    "Atividades físicas ou esportes",
  
  horas_lazer =
    "Lazer ou socialização",
  
  horas_religiosidade =
    "Religiosidade",
  
  horas_sono =
    "Sono",
  
  horas_alimentacao =
    "Alimentação",
  
  horas_deslocamento =
    "Deslocamentos em geral",
  
  horas_cuidados_pessoais =
    "Cuidados pessoais, saúde ou descanso",
  
  horas_outras =
    "Outras"
)

tabela_duracoes_tempo_brasil <-
  base_venezuelanos_analise |>
  select(
    faixa_tempo_brasil,
    all_of(variaveis_duracao_ven)
  ) |>
  pivot_longer(
    cols = all_of(variaveis_duracao_ven),
    names_to = "atividade",
    values_to = "horas_semanais"
  ) |>
  group_by(
    faixa_tempo_brasil,
    atividade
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
    atividade = dplyr::recode(
      atividade,
      !!!rotulos_duracao_ven
    ),
    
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
  tabela_duracoes_tempo_brasil,
  n = Inf,
  width = Inf
)

# ============================================================
# 15. INDICADORES TEMPORAIS SEGUNDO O TEMPO NO BRASIL
# ============================================================

variaveis_indicadores_ven <- c(
  "numero_transicoes",
  "duracao_media_episodios_horas",
  "numero_atividades_distintas",
  "entropia",
  "turbulencia"
)

rotulos_indicadores_ven <- c(
  numero_transicoes =
    "Número de transições",
  
  duracao_media_episodios_horas =
    "Duração média dos episódios, em horas",
  
  numero_atividades_distintas =
    "Número de atividades distintas",
  
  entropia =
    "Entropia",
  
  turbulencia =
    "Turbulência"
)

tabela_indicadores_tempo_brasil <-
  base_venezuelanos_analise |>
  select(
    faixa_tempo_brasil,
    all_of(variaveis_indicadores_ven)
  ) |>
  pivot_longer(
    cols = all_of(variaveis_indicadores_ven),
    names_to = "indicador",
    values_to = "valor"
  ) |>
  group_by(
    faixa_tempo_brasil,
    indicador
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
    indicador = dplyr::recode(
      indicador,
      !!!rotulos_indicadores_ven
    ),
    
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

print(
  tabela_indicadores_tempo_brasil,
  n = Inf,
  width = Inf
)

# ============================================================
# 16. REGIMES SEMANAIS SEGUNDO O TEMPO NO BRASIL
# ============================================================

tabela_regimes_tempo_brasil <-
  base_venezuelanos_analise |>
  count(
    faixa_tempo_brasil,
    regime_semanal,
    name = "numero_de_pessoas"
  ) |>
  group_by(
    faixa_tempo_brasil
  ) |>
  mutate(
    total_na_faixa =
      sum(numero_de_pessoas),

    percentual_na_faixa = round(
      100 * numero_de_pessoas /
        total_na_faixa,
      1
    )
  ) |>
  ungroup()

print(
  tabela_regimes_tempo_brasil,
  n = Inf,
  width = Inf
)


# ============================================================
# 17. COMPOSIÇÃO DAS FAIXAS POR SEXO
# ============================================================

tabela_sexo_tempo_brasil <-
  base_venezuelanos_analise |>
  count(
    faixa_tempo_brasil,
    sexo,
    name = "numero_de_pessoas"
  ) |>
  group_by(
    faixa_tempo_brasil
  ) |>
  mutate(
    percentual_na_faixa = round(
      100 * numero_de_pessoas /
        sum(numero_de_pessoas),
      1
    )
  ) |>
  ungroup()

print(
  tabela_sexo_tempo_brasil,
  n = Inf,
  width = Inf
)


# ============================================================
# 18. PACOTES PARA MODELOS COM ERROS ROBUSTOS
# ============================================================

pacotes_modelos_ven <- c(
  "sandwich",
  "lmtest",
  "broom"
)

pacotes_nao_instalados <- pacotes_modelos_ven[
  !pacotes_modelos_ven %in%
    rownames(installed.packages())
]

if (length(pacotes_nao_instalados) > 0) {
  install.packages(
    pacotes_nao_instalados
  )
}

invisible(
  lapply(
    pacotes_modelos_ven,
    library,
    character.only = TRUE
  )
)

# ============================================================
# 19. BASE PARA OS MODELOS
# ============================================================

base_modelos_ven <- base_venezuelanos_analise |>
  mutate(
    sexo = factor(
      sexo,
      levels = c(
        "Masculino",
        "Feminino"
      )
    ),
    
    tempo_brasil_centrado =
      tempo_brasil_anos -
      mean(tempo_brasil_anos)
  )

base_modelos_ven |>
  summarise(
    pessoas = n(),
    casais = n_distinct(id_casal),
    media_tempo = mean(tempo_brasil_anos),
    media_tempo_centrado =
      mean(tempo_brasil_centrado),
    minimo = min(tempo_brasil_anos),
    maximo = max(tempo_brasil_anos)
  )


# ============================================================
# 20. FUNÇÃO DOS MODELOS LINEARES — CORRIGIDA
# ============================================================

estimar_modelo_tempo_ven <- function(
    dados,
    desfecho
) {
  
  dados_modelo <- dados |>
    select(
      id_casal,
      sexo,
      tempo_brasil_centrado,
      all_of(desfecho)
    ) |>
    drop_na()
  
  formula_modelo <- as.formula(
    paste(
      desfecho,
      "~ tempo_brasil_centrado + sexo"
    )
  )
  
  modelo <- lm(
    formula_modelo,
    data = dados_modelo
  )
  
  matriz_robusta <- sandwich::vcovCL(
    modelo,
    cluster = dados_modelo$id_casal,
    type = "HC1"
  )
  
  tabela_coeficientes <- lmtest::coeftest(
    modelo,
    vcov. = matriz_robusta
  ) |>
    broom::tidy()
  
  linha_tempo <- tabela_coeficientes |>
    filter(
      term == "tempo_brasil_centrado"
    )
  
  tibble(
    desfecho = desfecho,
    n = nrow(dados_modelo),
    
    coeficiente_tempo =
      linha_tempo$estimate,
    
    erro_padrao_robusto =
      linha_tempo$std.error,
    
    estatistica_t =
      linha_tempo$statistic,
    
    p_valor =
      linha_tempo$p.value,
    
    r_quadrado =
      summary(modelo)$r.squared,
    
    r_quadrado_ajustado =
      summary(modelo)$adj.r.squared,
    
    modelo = list(modelo),
    
    coeficientes = list(
      tabela_coeficientes
    )
  )
}

teste_funcao_tempo <- estimar_modelo_tempo_ven(
  dados = base_modelos_ven,
  desfecho = "horas_emprego"
)

teste_funcao_tempo

# ============================================================
# 21. TEMPO NO BRASIL E DURAÇÕES SEMANAIS
# ============================================================

resultados_modelos_duracoes_ven <- lapply(
  variaveis_duracao_ven,
  function(var) {
    
    estimar_modelo_tempo_ven(
      dados = base_modelos_ven,
      desfecho = var
    )
  }
) |>
  bind_rows() |>
  mutate(
    atividade = dplyr::recode(
      desfecho,
      !!!rotulos_duracao_ven
    ),
    
    p_ajustado_bh = p.adjust(
      p_valor,
      method = "BH"
    ),
    
    across(
      c(
        coeficiente_tempo,
        erro_padrao_robusto,
        estatistica_t,
        r_quadrado,
        r_quadrado_ajustado
      ),
      ~ round(.x, 3)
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
    ),
    
    p_ajustado_formatado = case_when(
      p_ajustado_bh < 0.001 ~ "< 0,001",
      
      TRUE ~ stringr::str_replace(
        sprintf(
          "%.4f",
          p_ajustado_bh
        ),
        fixed("."),
        ","
      )
    )
  ) |>
  select(
    desfecho,
    atividade,
    n,
    coeficiente_tempo,
    erro_padrao_robusto,
    estatistica_t,
    p_valor,
    p_valor_formatado,
    p_ajustado_bh,
    p_ajustado_formatado,
    r_quadrado,
    r_quadrado_ajustado,
    modelo,
    coeficientes
  )

print(
  resultados_modelos_duracoes_ven |>
    select(
      atividade,
      n,
      coeficiente_tempo,
      erro_padrao_robusto,
      p_valor_formatado,
      p_ajustado_formatado,
      r_quadrado_ajustado
    ),
  n = Inf,
  width = Inf
)

# ============================================================
# 22. TEMPO NO BRASIL E INDICADORES TEMPORAIS
# ============================================================

resultados_modelos_indicadores_ven <- lapply(
  variaveis_indicadores_ven,
  function(var) {
    
    estimar_modelo_tempo_ven(
      dados = base_modelos_ven,
      desfecho = var
    )
  }
) |>
  bind_rows() |>
  mutate(
    indicador = dplyr::recode(
      desfecho,
      !!!rotulos_indicadores_ven
    ),
    
    p_ajustado_bh = p.adjust(
      p_valor,
      method = "BH"
    ),
    
    across(
      c(
        coeficiente_tempo,
        erro_padrao_robusto,
        estatistica_t,
        r_quadrado,
        r_quadrado_ajustado
      ),
      ~ round(.x, 3)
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
    ),
    
    p_ajustado_formatado = case_when(
      p_ajustado_bh < 0.001 ~ "< 0,001",
      
      TRUE ~ stringr::str_replace(
        sprintf(
          "%.4f",
          p_ajustado_bh
        ),
        fixed("."),
        ","
      )
    )
  ) |>
  select(
    desfecho,
    indicador,
    n,
    coeficiente_tempo,
    erro_padrao_robusto,
    estatistica_t,
    p_valor,
    p_valor_formatado,
    p_ajustado_bh,
    p_ajustado_formatado,
    r_quadrado,
    r_quadrado_ajustado,
    modelo,
    coeficientes
  )

print(
  resultados_modelos_indicadores_ven |>
    select(
      indicador,
      n,
      coeficiente_tempo,
      erro_padrao_robusto,
      p_valor_formatado,
      p_ajustado_formatado,
      r_quadrado_ajustado
    ),
  n = Inf,
  width = Inf
)

# ============================================================
# 23. SALVAMENTO DOS RESULTADOS
# ============================================================

saveRDS(
  resultados_modelos_duracoes_ven,
  "dados/resultados_tempo_brasil_duracoes.rds"
)

saveRDS(
  resultados_modelos_indicadores_ven,
  "dados/resultados_tempo_brasil_indicadores.rds"
)

file.exists(
  "dados/resultados_tempo_brasil_duracoes.rds"
)

file.exists(
  "dados/resultados_tempo_brasil_indicadores.rds"
)


# ============================================================
# 24. FAIXA DE TEMPO COMO VARIÁVEL NOMINAL
# ============================================================

base_modelos_ven <- base_modelos_ven |>
  mutate(
    faixa_tempo_brasil_modelo = factor(
      as.character(faixa_tempo_brasil),
      levels = c(
        "4 a 6 anos",
        "7 anos",
        "8 a 10 anos"
      ),
      ordered = FALSE
    )
  )

is.ordered(
  base_modelos_ven$faixa_tempo_brasil_modelo
)

levels(
  base_modelos_ven$faixa_tempo_brasil_modelo
)

# ============================================================
# 25. FUNÇÃO PARA MODELOS COM FAIXA DE TEMPO
# ============================================================

estimar_modelo_faixa_ven <- function(
    dados,
    desfecho
) {
  
  dados_modelo <- dados |>
    select(
      id_casal,
      sexo,
      faixa_tempo_brasil_modelo,
      all_of(desfecho)
    ) |>
    drop_na()
  
  formula_modelo <- as.formula(
    paste(
      desfecho,
      "~ faixa_tempo_brasil_modelo + sexo"
    )
  )
  
  modelo <- lm(
    formula_modelo,
    data = dados_modelo
  )
  
  matriz_robusta <- sandwich::vcovCL(
    modelo,
    cluster = dados_modelo$id_casal,
    type = "HC1"
  )
  
  tabela_coeficientes <- lmtest::coeftest(
    modelo,
    vcov. = matriz_robusta
  ) |>
    broom::tidy()
  
  termos_faixa <- grep(
    "^faixa_tempo_brasil_modelo",
    names(coef(modelo)),
    value = TRUE
  )
  
  teste_global <- car::linearHypothesis(
    modelo,
    termos_faixa,
    vcov. = matriz_robusta,
    test = "F"
  )
  
  linha_teste <- nrow(teste_global)
  
  tibble(
    desfecho = desfecho,
    n = nrow(dados_modelo),
    
    estatistica_F =
      teste_global$F[linha_teste],
    
    graus_liberdade_numerador =
      teste_global$Df[linha_teste],
    
    graus_liberdade_denominador =
      df.residual(modelo),
    
    p_valor_global =
      teste_global$`Pr(>F)`[linha_teste],
    
    r_quadrado =
      summary(modelo)$r.squared,
    
    r_quadrado_ajustado =
      summary(modelo)$adj.r.squared,
    
    modelo = list(modelo),
    
    coeficientes = list(
      tabela_coeficientes
    )
  )
}

# ============================================================
# 26. FAIXAS DE TEMPO E DURAÇÕES SEMANAIS
# ============================================================

resultados_faixas_duracoes_ven <- lapply(
  variaveis_duracao_ven,
  function(var) {
    
    estimar_modelo_faixa_ven(
      dados = base_modelos_ven,
      desfecho = var
    )
  }
) |>
  bind_rows() |>
  mutate(
    atividade = dplyr::recode(
      desfecho,
      !!!rotulos_duracao_ven
    ),
    
    p_ajustado_bh = p.adjust(
      p_valor_global,
      method = "BH"
    ),
    
    across(
      c(
        estatistica_F,
        r_quadrado,
        r_quadrado_ajustado
      ),
      ~ round(.x, 3)
    ),
    
    p_valor_formatado = case_when(
      p_valor_global < 0.001 ~ "< 0,001",
      
      TRUE ~ stringr::str_replace(
        sprintf("%.4f", p_valor_global),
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
  resultados_faixas_duracoes_ven |>
    select(
      atividade,
      n,
      estatistica_F,
      graus_liberdade_numerador,
      p_valor_formatado,
      p_ajustado_formatado,
      r_quadrado_ajustado
    ),
  n = Inf,
  width = Inf
)

# ============================================================
# 27. FAIXAS DE TEMPO E INDICADORES TEMPORAIS
# ============================================================

resultados_faixas_indicadores_ven <- lapply(
  variaveis_indicadores_ven,
  function(var) {
    
    estimar_modelo_faixa_ven(
      dados = base_modelos_ven,
      desfecho = var
    )
  }
) |>
  bind_rows() |>
  mutate(
    indicador = dplyr::recode(
      desfecho,
      !!!rotulos_indicadores_ven
    ),
    
    p_ajustado_bh = p.adjust(
      p_valor_global,
      method = "BH"
    ),
    
    across(
      c(
        estatistica_F,
        r_quadrado,
        r_quadrado_ajustado
      ),
      ~ round(.x, 3)
    ),
    
    p_valor_formatado = case_when(
      p_valor_global < 0.001 ~ "< 0,001",
      
      TRUE ~ stringr::str_replace(
        sprintf("%.4f", p_valor_global),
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
  resultados_faixas_indicadores_ven |>
    select(
      indicador,
      n,
      estatistica_F,
      graus_liberdade_numerador,
      p_valor_formatado,
      p_ajustado_formatado,
      r_quadrado_ajustado
    ),
  n = Inf,
  width = Inf
)


# ============================================================
# 28. SALVAMENTO
# ============================================================

saveRDS(
  resultados_faixas_duracoes_ven,
  "dados/resultados_faixas_tempo_brasil_duracoes.rds"
)

saveRDS(
  resultados_faixas_indicadores_ven,
  "dados/resultados_faixas_tempo_brasil_indicadores.rds"
)

file.exists(
  "dados/resultados_faixas_tempo_brasil_duracoes.rds"
)

file.exists(
  "dados/resultados_faixas_tempo_brasil_indicadores.rds"
)


# ============================================================
# 29. DESFECHOS COM DIFERENÇA GLOBAL ENTRE AS FAIXAS
# ============================================================

desfechos_faixas_selecionados <- c(
  "horas_cuidados_pessoais",
  "numero_transicoes",
  "duracao_media_episodios_horas",
  "entropia",
  "turbulencia"
)

resultados_faixas_selecionados <- bind_rows(
  resultados_faixas_duracoes_ven |>
    filter(
      desfecho %in% desfechos_faixas_selecionados
    ) |>
    select(
      desfecho,
      modelo,
      coeficientes
    ),
  
  resultados_faixas_indicadores_ven |>
    filter(
      desfecho %in% desfechos_faixas_selecionados
    ) |>
    select(
      desfecho,
      modelo,
      coeficientes
    )
)

coeficientes_faixas_selecionados <-
  resultados_faixas_selecionados |>
  select(
    desfecho,
    coeficientes
  ) |>
  tidyr::unnest(
    cols = coeficientes
  ) |>
  filter(
    stringr::str_detect(
      term,
      "^faixa_tempo_brasil_modelo"
    )
  ) |>
  mutate(
    desfecho_rotulo = case_when(
      desfecho == "horas_cuidados_pessoais" ~
        "Cuidados pessoais, saúde ou descanso",
      
      desfecho == "numero_transicoes" ~
        "Número de transições",
      
      desfecho == "duracao_media_episodios_horas" ~
        "Duração média dos episódios, em horas",
      
      desfecho == "entropia" ~
        "Entropia",
      
      desfecho == "turbulencia" ~
        "Turbulência",
      
      TRUE ~ desfecho
    ),
    
    comparacao = case_when(
      term == "faixa_tempo_brasil_modelo7 anos" ~
        "7 anos versus 4 a 6 anos",
      
      term == "faixa_tempo_brasil_modelo8 a 10 anos" ~
        "8 a 10 anos versus 4 a 6 anos",
      
      TRUE ~ term
    ),
    
    estimativa = round(
      estimate,
      3
    ),
    
    erro_padrao_robusto = round(
      std.error,
      3
    ),
    
    estatistica_t = round(
      statistic,
      3
    ),
    
    p_valor_formatado = case_when(
      p.value < 0.001 ~ "< 0,001",
      
      TRUE ~ stringr::str_replace(
        sprintf(
          "%.4f",
          p.value
        ),
        fixed("."),
        ","
      )
    )
  ) |>
  select(
    desfecho,
    desfecho_rotulo,
    comparacao,
    estimativa,
    erro_padrao_robusto,
    estatistica_t,
    p.value,
    p_valor_formatado
  )

print(
  coeficientes_faixas_selecionados,
  n = Inf,
  width = Inf
)


# ============================================================
# 30. COMPARAÇÕES ENTRE TODAS AS FAIXAS — CORRIGIDO
# ============================================================

comparar_faixas_tempo <- function(
    dados,
    desfecho
) {
  
  dados_modelo <- dados |>
    select(
      id_casal,
      sexo,
      faixa_tempo_brasil_modelo,
      all_of(desfecho)
    ) |>
    drop_na()
  
  modelo <- lm(
    as.formula(
      paste(
        desfecho,
        "~ faixa_tempo_brasil_modelo + sexo"
      )
    ),
    data = dados_modelo
  )
  
  matriz_robusta <- sandwich::vcovCL(
    modelo,
    cluster = dados_modelo$id_casal,
    type = "HC1"
  )
  
  coeficientes_modelo <- coef(modelo)
  
  nomes_coeficientes <- names(
    coeficientes_modelo
  )
  
  termo_7 <- nomes_coeficientes[
    stringr::str_detect(
      nomes_coeficientes,
      "^faixa_tempo_brasil_modelo7 anos$"
    )
  ]
  
  termo_8_10 <- nomes_coeficientes[
    stringr::str_detect(
      nomes_coeficientes,
      "^faixa_tempo_brasil_modelo8 a 10 anos$"
    )
  ]
  
  # Verificação de segurança
  if (
    length(termo_7) != 1 |
    length(termo_8_10) != 1
  ) {
    stop(
      paste0(
        "Não foi possível localizar os coeficientes das faixas ",
        "para o desfecho: ",
        desfecho
      )
    )
  }
  
  # Contraste 1: 7 anos versus 4 a 6 anos
  contraste_7_vs_4_6 <- rep(
    0,
    length(coeficientes_modelo)
  )
  
  names(contraste_7_vs_4_6) <-
    nomes_coeficientes
  
  contraste_7_vs_4_6[
    termo_7
  ] <- 1
  
  # Contraste 2: 8 a 10 anos versus 4 a 6 anos
  contraste_8_10_vs_4_6 <- rep(
    0,
    length(coeficientes_modelo)
  )
  
  names(contraste_8_10_vs_4_6) <-
    nomes_coeficientes
  
  contraste_8_10_vs_4_6[
    termo_8_10
  ] <- 1
  
  # Contraste 3: 7 anos versus 8 a 10 anos
  contraste_7_vs_8_10 <-
    contraste_7_vs_4_6 -
    contraste_8_10_vs_4_6
  
  calcular_contraste <- function(
    vetor_contraste
  ) {
    
    estimativa <- sum(
      vetor_contraste *
        coeficientes_modelo
    )
    
    variancia <- as.numeric(
      t(vetor_contraste) %*%
        matriz_robusta %*%
        vetor_contraste
    )
    
    erro_padrao <- sqrt(
      variancia
    )
    
    estatistica_t <-
      estimativa /
      erro_padrao
    
    graus_liberdade <-
      df.residual(modelo)
    
    p_valor <- 2 * pt(
      abs(estatistica_t),
      df = graus_liberdade,
      lower.tail = FALSE
    )
    
    tibble(
      diferenca_estimada = estimativa,
      erro_padrao_robusto = erro_padrao,
      estatistica_t = estatistica_t,
      estatistica_F = estatistica_t^2,
      graus_liberdade = graus_liberdade,
      p_valor = p_valor
    )
  }
  
  resultado_7_vs_4_6 <-
    calcular_contraste(
      contraste_7_vs_4_6
    )
  
  resultado_8_10_vs_4_6 <-
    calcular_contraste(
      contraste_8_10_vs_4_6
    )
  
  resultado_7_vs_8_10 <-
    calcular_contraste(
      contraste_7_vs_8_10
    )
  
  bind_rows(
    resultado_7_vs_4_6,
    resultado_8_10_vs_4_6,
    resultado_7_vs_8_10
  ) |>
    mutate(
      desfecho = desfecho,
      
      comparacao = c(
        "7 anos versus 4 a 6 anos",
        "8 a 10 anos versus 4 a 6 anos",
        "7 anos versus 8 a 10 anos"
      ),
      .before = 1
    )
}

# ============================================================
# 31. EXECUÇÃO DAS COMPARAÇÕES
# ============================================================

resultados_comparacoes_faixas <- bind_rows(
  lapply(
    desfechos_faixas_selecionados,
    function(var) {
      
      comparar_faixas_tempo(
        dados = base_modelos_ven,
        desfecho = var
      )
    }
  )
)

resultados_comparacoes_faixas <-
  resultados_comparacoes_faixas |>
  group_by(
    desfecho
  ) |>
  mutate(
    p_ajustado_holm = p.adjust(
      p_valor,
      method = "holm"
    )
  ) |>
  ungroup() |>
  mutate(
    desfecho_rotulo = case_when(
      desfecho == "horas_cuidados_pessoais" ~
        "Cuidados pessoais, saúde ou descanso",
      
      desfecho == "numero_transicoes" ~
        "Número de transições",
      
      desfecho ==
        "duracao_media_episodios_horas" ~
        "Duração média dos episódios, em horas",
      
      desfecho == "entropia" ~
        "Entropia",
      
      desfecho == "turbulencia" ~
        "Turbulência",
      
      TRUE ~ desfecho
    ),
    
    diferenca_estimada = round(
      diferenca_estimada,
      3
    ),
    
    erro_padrao_robusto = round(
      erro_padrao_robusto,
      3
    ),
    
    estatistica_t = round(
      estatistica_t,
      3
    ),
    
    estatistica_F = round(
      estatistica_F,
      3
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
    ),
    
    p_ajustado_formatado = case_when(
      p_ajustado_holm < 0.001 ~
        "< 0,001",
      
      TRUE ~ stringr::str_replace(
        sprintf(
          "%.4f",
          p_ajustado_holm
        ),
        fixed("."),
        ","
      )
    )
  ) |>
  select(
    desfecho,
    desfecho_rotulo,
    comparacao,
    diferenca_estimada,
    erro_padrao_robusto,
    estatistica_t,
    estatistica_F,
    graus_liberdade,
    p_valor,
    p_valor_formatado,
    p_ajustado_holm,
    p_ajustado_formatado
  )

print(
  resultados_comparacoes_faixas,
  n = Inf,
  width = Inf
)

# ============================================================
# 32. SALVAMENTO
# ============================================================

saveRDS(
  coeficientes_faixas_selecionados,
  paste0(
    "dados/",
    "coeficientes_faixas_tempo_brasil.rds"
  )
)

saveRDS(
  resultados_comparacoes_faixas,
  paste0(
    "dados/",
    "resultados_comparacoes_faixas_tempo_brasil.rds"
  )
)

file.exists(
  paste0(
    "dados/",
    "coeficientes_faixas_tempo_brasil.rds"
  )
)

file.exists(
  paste0(
    "dados/",
    "resultados_comparacoes_faixas_tempo_brasil.rds"
  )
)


# ============================================================
# 33. BASE DA FIGURA DOS INDICADORES TEMPORAIS
# ============================================================

dados_figura_tempo_indicadores <-
  base_modelos_ven |>
  select(
    id_pessoa,
    faixa_tempo_brasil_modelo,
    numero_transicoes,
    duracao_media_episodios_horas,
    entropia,
    turbulencia
  ) |>
  pivot_longer(
    cols = c(
      numero_transicoes,
      duracao_media_episodios_horas,
      entropia,
      turbulencia
    ),
    names_to = "indicador",
    values_to = "valor"
  ) |>
  mutate(
    indicador = case_when(
      indicador == "numero_transicoes" ~
        "Número de transições",
      
      indicador == "duracao_media_episodios_horas" ~
        "Duração média dos episódios, em horas",
      
      indicador == "entropia" ~
        "Entropia",
      
      indicador == "turbulencia" ~
        "Turbulência",
      
      TRUE ~ indicador
    ),
    
    indicador = factor(
      indicador,
      levels = c(
        "Número de transições",
        "Duração média dos episódios, em horas",
        "Entropia",
        "Turbulência"
      )
    )
  )

cores_tempo_brasil <- c(
  "4 a 6 anos" = "#9ECAE1",
  "7 anos" = "#4292C6",
  "8 a 10 anos" = "#08519C"
)


# ============================================================
# 35. FIGURA OFICIAL
# ============================================================

figura_tempo_indicadores <- ggplot(
  dados_figura_tempo_indicadores,
  aes(
    x = faixa_tempo_brasil_modelo,
    y = valor,
    fill = faixa_tempo_brasil_modelo
  )
) +
  geom_boxplot(
    width = 0.58,
    linewidth = 0.45,
    alpha = 0.85,
    outlier.shape = NA
  ) +
  geom_jitter(
    width = 0.10,
    height = 0,
    size = 1.7,
    alpha = 0.65
  ) +
  facet_wrap(
    ~ indicador,
    scales = "free_y",
    ncol = 2
  ) +
  scale_fill_manual(
    values = cores_tempo_brasil
  ) +
  labs(
    title = "Organização temporal das semanas segundo o tempo de residência no Brasil",
    subtitle = paste0(
      "Indicadores das sequências semanais entre participantes ",
      "venezuelanos"
    ),
    x = "Tempo de residência no Brasil",
    y = NULL,
    fill = "Tempo no Brasil",
    caption = paste0(
      "Nota: as comparações foram ajustadas por sexo, com erros-padrão ",
      "robustos agrupados por casal. As faixas representam 4 a 6 anos, ",
      "7 anos e 8 a 10 anos de residência. Fonte: elaboração própria ",
      "com base nos diários de uso do tempo."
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
    strip.text = element_text(
      face = "bold",
      size = 10
    ),
    axis.text.x = element_text(
      angle = 0,
      hjust = 0.5
    ),
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    plot.caption = element_text(
      hjust = 0,
      size = 8
    )
  )

figura_tempo_indicadores

ggsave(
  filename = paste0(
    "resultados/graficos/",
    "figura_indicadores_tempo_brasil_venezuelanos.png"
  ),
  plot = figura_tempo_indicadores,
  width = 11,
  height = 8,
  units = "in",
  dpi = 300,
  bg = "white"
)

# Figura de cuidados pessoais, saúde ou descanso

figura_tempo_cuidados_pessoais <- ggplot(
  base_modelos_ven,
  aes(
    x = faixa_tempo_brasil_modelo,
    y = horas_cuidados_pessoais,
    fill = faixa_tempo_brasil_modelo
  )
) +
  geom_boxplot(
    width = 0.58,
    linewidth = 0.5,
    alpha = 0.85,
    outlier.shape = NA
  ) +
  geom_jitter(
    width = 0.10,
    height = 0,
    size = 2,
    alpha = 0.7
  ) +
  scale_fill_manual(
    values = cores_tempo_brasil
  ) +
  labs(
    title = "Cuidados pessoais, saúde ou descanso segundo o tempo no Brasil",
    subtitle = "Duração semanal entre participantes venezuelanos",
    x = "Tempo de residência no Brasil",
    y = "Horas semanais",
    fill = "Tempo no Brasil",
    caption = paste0(
      "Nota: o grupo com sete anos apresentou duração significativamente ",
      "menor do que o grupo com 4 a 6 anos, após controle por sexo e ",
      "correção de Holm. Fonte: elaboração própria com base nos diários ",
      "de uso do tempo."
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
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    plot.caption = element_text(
      hjust = 0,
      size = 8
    )
  )

figura_tempo_cuidados_pessoais

ggsave(
  filename = paste0(
    "resultados/graficos/",
    "figura_cuidados_pessoais_tempo_brasil_venezuelanos.png"
  ),
  plot = figura_tempo_cuidados_pessoais,
  width = 8,
  height = 6.5,
  units = "in",
  dpi = 300,
  bg = "white"
)


# ============================================================
# 38. DURAÇÕES SEMANAIS SEGUNDO O STATUS MIGRATÓRIO
# ============================================================

tabela_duracoes_status_migratorio <-
  base_venezuelanos_analise |>
  select(
    status_migra,
    all_of(variaveis_duracao_ven)
  ) |>
  pivot_longer(
    cols = all_of(variaveis_duracao_ven),
    names_to = "atividade",
    values_to = "horas_semanais"
  ) |>
  group_by(
    status_migra,
    atividade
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
    atividade = dplyr::recode(
      atividade,
      !!!rotulos_duracao_ven
    ),
    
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
  tabela_duracoes_status_migratorio,
  n = Inf,
  width = Inf
)

# ============================================================
# 39. INDICADORES TEMPORAIS SEGUNDO O STATUS MIGRATÓRIO
# ============================================================

tabela_indicadores_status_migratorio <-
  base_venezuelanos_analise |>
  select(
    status_migra,
    all_of(variaveis_indicadores_ven)
  ) |>
  pivot_longer(
    cols = all_of(variaveis_indicadores_ven),
    names_to = "indicador",
    values_to = "valor"
  ) |>
  group_by(
    status_migra,
    indicador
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
    indicador = dplyr::recode(
      indicador,
      !!!rotulos_indicadores_ven
    ),
    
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

print(
  tabela_indicadores_status_migratorio,
  n = Inf,
  width = Inf
)

# ============================================================
# 40. REGIMES SEMANAIS SEGUNDO O STATUS MIGRATÓRIO
# ============================================================

tabela_regimes_status_migratorio <-
  base_venezuelanos_analise |>
  count(
    status_migra,
    regime_semanal,
    name = "numero_de_pessoas"
  ) |>
  group_by(
    status_migra
  ) |>
  mutate(
    total_status = sum(numero_de_pessoas),
    
    percentual_no_status = round(
      100 * numero_de_pessoas /
        total_status,
      1
    )
  ) |>
  ungroup()

print(
  tabela_regimes_status_migratorio,
  n = Inf,
  width = Inf
)

# ============================================================
# 41. COMPOSIÇÃO DOS STATUS
# ============================================================

tabela_status_sexo <-
  base_venezuelanos_analise |>
  count(
    status_migra,
    sexo,
    name = "numero_de_pessoas"
  ) |>
  group_by(
    status_migra
  ) |>
  mutate(
    percentual_no_status = round(
      100 * numero_de_pessoas /
        sum(numero_de_pessoas),
      1
    )
  ) |>
  ungroup()

print(
  tabela_status_sexo,
  n = Inf,
  width = Inf
)


tabela_status_tempo <- base_venezuelanos_analise |>
  group_by(
    status_migra
  ) |>
  summarise(
    n = n(),
    media_tempo_brasil = round(
      mean(tempo_brasil_anos),
      1
    ),
    desvio_padrao = round(
      sd(tempo_brasil_anos),
      1
    ),
    mediana_tempo_brasil = median(
      tempo_brasil_anos
    ),
    minimo = min(
      tempo_brasil_anos
    ),
    maximo = max(
      tempo_brasil_anos
    ),
    .groups = "drop"
  )

print(
  tabela_status_tempo,
  n = Inf,
  width = Inf
)


# ============================================================
# 42. BASE PARA COMPARAÇÃO ENTRE RESIDENTES E REFUGIADOS
# ============================================================

base_status_modelos <- base_venezuelanos_analise |>
  filter(
    status_migra %in% c(
      "Residente",
      "Refugiado"
    )
  ) |>
  mutate(
    status_modelo = factor(
      status_migra,
      levels = c(
        "Residente",
        "Refugiado"
      )
    ),
    
    sexo = factor(
      sexo,
      levels = c(
        "Masculino",
        "Feminino"
      )
    ),
    
    tempo_brasil_centrado =
      tempo_brasil_anos -
      mean(tempo_brasil_anos)
  )

base_status_modelos |>
  count(
    status_modelo
  )

base_status_modelos |>
  summarise(
    pessoas = n(),
    casais = n_distinct(id_casal),
    mulheres = sum(sexo == "Feminino"),
    homens = sum(sexo == "Masculino")
  )

# ============================================================
# 43. FUNÇÃO DOS MODELOS POR STATUS
# ============================================================

estimar_modelo_status_ven <- function(
    dados,
    desfecho
) {
  
  dados_modelo <- dados |>
    select(
      id_casal,
      status_modelo,
      sexo,
      tempo_brasil_centrado,
      all_of(desfecho)
    ) |>
    drop_na()
  
  modelo <- lm(
    as.formula(
      paste(
        desfecho,
        "~ status_modelo + sexo + tempo_brasil_centrado"
      )
    ),
    data = dados_modelo
  )
  
  matriz_robusta <- sandwich::vcovCL(
    modelo,
    cluster = dados_modelo$id_casal,
    type = "HC1"
  )
  
  tabela_coeficientes <- lmtest::coeftest(
    modelo,
    vcov. = matriz_robusta
  ) |>
    broom::tidy()
  
  linha_status <- tabela_coeficientes |>
    filter(
      term == "status_modeloRefugiado"
    )
  
  tibble(
    desfecho = desfecho,
    n = nrow(dados_modelo),
    
    diferenca_refugiado =
      linha_status$estimate,
    
    erro_padrao_robusto =
      linha_status$std.error,
    
    estatistica_t =
      linha_status$statistic,
    
    p_valor =
      linha_status$p.value,
    
    r_quadrado =
      summary(modelo)$r.squared,
    
    r_quadrado_ajustado =
      summary(modelo)$adj.r.squared,
    
    modelo = list(modelo),
    
    coeficientes = list(
      tabela_coeficientes
    )
  )
}

# ============================================================
# 44. STATUS MIGRATÓRIO E DURAÇÕES SEMANAIS
# ============================================================

resultados_status_duracoes_ven <- lapply(
  variaveis_duracao_ven,
  function(var) {
    
    estimar_modelo_status_ven(
      dados = base_status_modelos,
      desfecho = var
    )
  }
) |>
  bind_rows() |>
  mutate(
    atividade = dplyr::recode(
      desfecho,
      !!!rotulos_duracao_ven
    ),
    
    p_ajustado_bh = p.adjust(
      p_valor,
      method = "BH"
    ),
    
    across(
      c(
        diferenca_refugiado,
        erro_padrao_robusto,
        estatistica_t,
        r_quadrado,
        r_quadrado_ajustado
      ),
      ~ round(.x, 3)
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
  resultados_status_duracoes_ven |>
    select(
      atividade,
      n,
      diferenca_refugiado,
      erro_padrao_robusto,
      p_valor_formatado,
      p_ajustado_formatado,
      r_quadrado_ajustado
    ),
  n = Inf,
  width = Inf
)


# ============================================================
# 45. STATUS MIGRATÓRIO E INDICADORES TEMPORAIS
# ============================================================

resultados_status_indicadores_ven <- lapply(
  variaveis_indicadores_ven,
  function(var) {
    
    estimar_modelo_status_ven(
      dados = base_status_modelos,
      desfecho = var
    )
  }
) |>
  bind_rows() |>
  mutate(
    indicador = dplyr::recode(
      desfecho,
      !!!rotulos_indicadores_ven
    ),
    
    p_ajustado_bh = p.adjust(
      p_valor,
      method = "BH"
    ),
    
    across(
      c(
        diferenca_refugiado,
        erro_padrao_robusto,
        estatistica_t,
        r_quadrado,
        r_quadrado_ajustado
      ),
      ~ round(.x, 3)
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
  resultados_status_indicadores_ven |>
    select(
      indicador,
      n,
      diferenca_refugiado,
      erro_padrao_robusto,
      p_valor_formatado,
      p_ajustado_formatado,
      r_quadrado_ajustado
    ),
  n = Inf,
  width = Inf
)

# ============================================================
# 46. SALVAMENTO
# ============================================================

saveRDS(
  resultados_status_duracoes_ven,
  "dados/resultados_status_migratorio_duracoes.rds"
)

saveRDS(
  resultados_status_indicadores_ven,
  "dados/resultados_status_migratorio_indicadores.rds"
)

file.exists(
  "dados/resultados_status_migratorio_duracoes.rds"
)

file.exists(
  "dados/resultados_status_migratorio_indicadores.rds"
)


# ============================================================
# 47. TABELAS OFICIAIS — TEMPO DE RESIDÊNCIA
# ============================================================

tabela_duracoes_tempo_excel <-
  tabela_duracoes_tempo_brasil |>
  rename(
    `Tempo no Brasil` = faixa_tempo_brasil,
    `Atividade` = atividade,
    `N` = n,
    `Média` = media,
    `Desvio-padrão` = desvio_padrao,
    `Mediana` = mediana,
    `Mínimo` = minimo,
    `Máximo` = maximo
  )

tabela_indicadores_tempo_excel <-
  tabela_indicadores_tempo_brasil |>
  rename(
    `Tempo no Brasil` = faixa_tempo_brasil,
    `Indicador` = indicador,
    `N` = n,
    `Média` = media,
    `Desvio-padrão` = desvio_padrao,
    `Mediana` = mediana,
    `Mínimo` = minimo,
    `Máximo` = maximo
  )

tabela_regimes_tempo_excel <-
  tabela_regimes_tempo_brasil |>
  rename(
    `Tempo no Brasil` = faixa_tempo_brasil,
    `Regime semanal` = regime_semanal,
    `Número de pessoas` = numero_de_pessoas,
    `Total da faixa` = total_na_faixa,
    `Percentual na faixa` = percentual_na_faixa
  )

tabela_modelos_tempo_continuo <- bind_rows(
  resultados_modelos_duracoes_ven |>
    transmute(
      `Grupo de desfechos` = "Durações semanais",
      `Desfecho` = atividade,
      `N` = n,
      `Coeficiente por ano adicional` =
        coeficiente_tempo,
      `Erro-padrão robusto` =
        erro_padrao_robusto,
      `p-valor` =
        p_valor_formatado,
      `p-valor ajustado` =
        p_ajustado_formatado,
      `R² ajustado` =
        r_quadrado_ajustado
    ),
  
  resultados_modelos_indicadores_ven |>
    transmute(
      `Grupo de desfechos` = "Indicadores temporais",
      `Desfecho` = indicador,
      `N` = n,
      `Coeficiente por ano adicional` =
        coeficiente_tempo,
      `Erro-padrão robusto` =
        erro_padrao_robusto,
      `p-valor` =
        p_valor_formatado,
      `p-valor ajustado` =
        p_ajustado_formatado,
      `R² ajustado` =
        r_quadrado_ajustado
    )
)

tabela_testes_faixas_tempo <- bind_rows(
  resultados_faixas_duracoes_ven |>
    transmute(
      `Grupo de desfechos` = "Durações semanais",
      `Desfecho` = atividade,
      `N` = n,
      `Estatística F` = estatistica_F,
      `Graus de liberdade` =
        graus_liberdade_numerador,
      `p-valor` =
        p_valor_formatado,
      `p-valor ajustado` =
        p_ajustado_formatado,
      `R² ajustado` =
        r_quadrado_ajustado
    ),
  
  resultados_faixas_indicadores_ven |>
    transmute(
      `Grupo de desfechos` = "Indicadores temporais",
      `Desfecho` = indicador,
      `N` = n,
      `Estatística F` = estatistica_F,
      `Graus de liberdade` =
        graus_liberdade_numerador,
      `p-valor` =
        p_valor_formatado,
      `p-valor ajustado` =
        p_ajustado_formatado,
      `R² ajustado` =
        r_quadrado_ajustado
    )
)

tabela_contrastes_tempo <-
  resultados_comparacoes_faixas |>
  transmute(
    `Desfecho` = desfecho_rotulo,
    `Comparação` = comparacao,
    `Diferença estimada` =
      diferenca_estimada,
    `Erro-padrão robusto` =
      erro_padrao_robusto,
    `Estatística t` =
      estatistica_t,
    `p-valor` =
      p_valor_formatado,
    `p-valor ajustado por Holm` =
      p_ajustado_formatado
  )


# ============================================================
# 48. TABELAS OFICIAIS — STATUS MIGRATÓRIO
# ============================================================

tabela_duracoes_status_excel <-
  tabela_duracoes_status_migratorio |>
  rename(
    `Status migratório` = status_migra,
    `Atividade` = atividade,
    `N` = n,
    `Média` = media,
    `Desvio-padrão` = desvio_padrao,
    `Mediana` = mediana,
    `Mínimo` = minimo,
    `Máximo` = maximo
  )

tabela_indicadores_status_excel <-
  tabela_indicadores_status_migratorio |>
  rename(
    `Status migratório` = status_migra,
    `Indicador` = indicador,
    `N` = n,
    `Média` = media,
    `Desvio-padrão` = desvio_padrao,
    `Mediana` = mediana,
    `Mínimo` = minimo,
    `Máximo` = maximo
  )

tabela_regimes_status_excel <-
  tabela_regimes_status_migratorio |>
  rename(
    `Status migratório` = status_migra,
    `Regime semanal` = regime_semanal,
    `Número de pessoas` = numero_de_pessoas,
    `Total do status` = total_status,
    `Percentual no status` = percentual_no_status
  )

tabela_modelos_status <- bind_rows(
  resultados_status_duracoes_ven |>
    transmute(
      `Grupo de desfechos` = "Durações semanais",
      `Desfecho` = atividade,
      `N` = n,
      `Diferença refugiado − residente` =
        diferenca_refugiado,
      `Erro-padrão robusto` =
        erro_padrao_robusto,
      `p-valor` =
        p_valor_formatado,
      `p-valor ajustado` =
        p_ajustado_formatado,
      `R² ajustado` =
        r_quadrado_ajustado
    ),
  
  resultados_status_indicadores_ven |>
    transmute(
      `Grupo de desfechos` = "Indicadores temporais",
      `Desfecho` = indicador,
      `N` = n,
      `Diferença refugiado − residente` =
        diferenca_refugiado,
      `Erro-padrão robusto` =
        erro_padrao_robusto,
      `p-valor` =
        p_valor_formatado,
      `p-valor ajustado` =
        p_ajustado_formatado,
      `R² ajustado` =
        r_quadrado_ajustado
    )
)

# ============================================================
# 49. EXCEL OFICIAL DA ANÁLISE VENEZUELANA
# ============================================================

arquivo_excel_venezuelanos <- paste0(
  "resultados/tabelas/",
  "analise_especifica_venezuelanos.xlsx"
)

wb_ven <- openxlsx::createWorkbook()

abas_ven <- c(
  "Durações por tempo",
  "Indicadores por tempo",
  "Regimes por tempo",
  "Tempo contínuo",
  "Testes das faixas",
  "Contrastes das faixas",
  "Durações por status",
  "Indicadores por status",
  "Regimes por status",
  "Modelos por status",
  "Notas"
)

for (aba in abas_ven) {
  openxlsx::addWorksheet(
    wb_ven,
    aba,
    gridLines = FALSE
  )
}

objetos_abas_ven <- list(
  "Durações por tempo" =
    tabela_duracoes_tempo_excel,
  
  "Indicadores por tempo" =
    tabela_indicadores_tempo_excel,
  
  "Regimes por tempo" =
    tabela_regimes_tempo_excel,
  
  "Tempo contínuo" =
    tabela_modelos_tempo_continuo,
  
  "Testes das faixas" =
    tabela_testes_faixas_tempo,
  
  "Contrastes das faixas" =
    tabela_contrastes_tempo,
  
  "Durações por status" =
    tabela_duracoes_status_excel,
  
  "Indicadores por status" =
    tabela_indicadores_status_excel,
  
  "Regimes por status" =
    tabela_regimes_status_excel,
  
  "Modelos por status" =
    tabela_modelos_status
)

titulos_abas_ven <- c(
  "Durações semanais segundo o tempo de residência no Brasil",
  "Indicadores temporais segundo o tempo de residência no Brasil",
  "Regimes semanais segundo o tempo de residência no Brasil",
  "Modelos com tempo de residência contínuo, ajustados por sexo",
  "Testes globais entre as faixas de tempo de residência",
  "Comparações par a par entre as faixas de tempo",
  "Durações semanais segundo o status migratório",
  "Indicadores temporais segundo o status migratório",
  "Regimes semanais segundo o status migratório",
  "Comparação ajustada entre refugiados e residentes"
)

for (i in seq_along(objetos_abas_ven)) {
  
  aba <- names(objetos_abas_ven)[i]
  
  openxlsx::writeData(
    wb_ven,
    aba,
    titulos_abas_ven[i],
    startRow = 1
  )
  
  openxlsx::writeData(
    wb_ven,
    aba,
    objetos_abas_ven[[i]],
    startRow = 3
  )
}

# ============================================================
# 50. NOTAS METODOLÓGICAS
# ============================================================

notas_analise_venezuelanos <- data.frame(
  Informação = c(
    "Subamostra",
    "Tempo de residência",
    "Faixas de tempo",
    "Ano de referência",
    "Modelos contínuos",
    "Modelos por faixa",
    "Status migratório",
    "Naturalizados",
    "Erros-padrão",
    "Ajuste por sexo",
    "Correções múltiplas",
    "Interpretação temporal",
    "Fonte"
  ),
  
  Descrição = c(
    "40 participantes venezuelanos pertencentes a 20 casais",
    "Calculado como 2026 menos o ano de chegada ao Brasil",
    "4 a 6 anos; 7 anos; 8 a 10 anos",
    "O grupo de sete anos corresponde aos participantes chegados em 2019",
    "Estimam a associação de cada ano adicional no Brasil com os desfechos",
    "Tratam as três faixas como categorias nominais, sem pressupor linearidade",
    "Categorias originais: residente, refugiado e naturalizado",
    "Os naturalizados foram mantidos apenas nas análises descritivas",
    "Erros-padrão robustos HC1 agrupados por casal",
    "Os modelos de tempo e status foram ajustados por sexo",
    "Benjamini–Hochberg nos conjuntos de desfechos e Holm nos contrastes par a par",
    paste0(
      "As diferenças observadas no grupo de sete anos não devem ser ",
      "interpretadas como estágio universal da trajetória migratória"
    ),
    "Elaboração própria com base nos diários de uso do tempo"
  ),
  
  stringsAsFactors = FALSE
)

openxlsx::writeData(
  wb_ven,
  "Notas",
  notas_analise_venezuelanos,
  startRow = 1
)

# ============================================================
# 51. FORMATAÇÃO E SALVAMENTO
# ============================================================

estilo_titulo_ven <- openxlsx::createStyle(
  fontSize = 14,
  textDecoration = "bold"
)

estilo_cabecalho_ven <- openxlsx::createStyle(
  textDecoration = "bold",
  halign = "center",
  valign = "center",
  wrapText = TRUE,
  border = "Bottom"
)

for (aba in names(objetos_abas_ven)) {
  
  openxlsx::addStyle(
    wb_ven,
    aba,
    estilo_titulo_ven,
    rows = 1,
    cols = 1
  )
  
  openxlsx::addStyle(
    wb_ven,
    aba,
    estilo_cabecalho_ven,
    rows = 3,
    cols = 1:ncol(objetos_abas_ven[[aba]]),
    gridExpand = TRUE
  )
  
  openxlsx::setColWidths(
    wb_ven,
    aba,
    cols = 1:ncol(objetos_abas_ven[[aba]]),
    widths = "auto"
  )
  
  openxlsx::freezePane(
    wb_ven,
    aba,
    firstActiveRow = 4
  )
}

openxlsx::setColWidths(
  wb_ven,
  "Notas",
  cols = 1,
  widths = 32
)

openxlsx::setColWidths(
  wb_ven,
  "Notas",
  cols = 2,
  widths = 90
)

openxlsx::saveWorkbook(
  wb_ven,
  arquivo_excel_venezuelanos,
  overwrite = TRUE
)

file.exists(
  arquivo_excel_venezuelanos
)

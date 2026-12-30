# ============================================================
# TESE — USOS DO TEMPO
# Script 12: indicadores sequenciais e turbulência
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

base_indicadores <- readRDS(
  "dados/base_indicadores_temporais.rds"
)

base_socio <- readRDS(
  "dados/base_analitica_sociodemografica.rds"
)

dim(base_indicadores)
dim(base_socio)
names(base_indicadores)

variaveis_indicadores <- c(
  "numero_transicoes",
  "numero_episodios",
  "duracao_media_episodios_horas",
  "numero_atividades_distintas",
  "entropia",
  "turbulencia"
)

setdiff(
  variaveis_indicadores,
  names(base_indicadores)
)


# ============================================================
# 2. DESCRIÇÃO DOS INDICADORES SEQUENCIAIS
# ============================================================

rotulos_indicadores <- c(
  numero_transicoes =
    "Número de transições",
  
  numero_episodios =
    "Número de episódios",
  
  duracao_media_episodios_horas =
    "Duração média dos episódios, em horas",
  
  numero_atividades_distintas =
    "Número de atividades distintas",
  
  entropia =
    "Entropia",
  
  turbulencia =
    "Turbulência"
)

# nacionalidade e sexo

tabela_indicadores_grupos <- base_indicadores |>
  select(
    grupo_nac_sexo,
    all_of(variaveis_indicadores)
  ) |>
  pivot_longer(
    cols = all_of(variaveis_indicadores),
    names_to = "indicador",
    values_to = "valor"
  ) |>
  group_by(
    grupo_nac_sexo,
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
    indicador = recode(
      indicador,
      !!!rotulos_indicadores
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
  tabela_indicadores_grupos,
  n = Inf,
  width = Inf
)

# total da amostra

tabela_indicadores_total <- base_indicadores |>
  select(
    all_of(variaveis_indicadores)
  ) |>
  pivot_longer(
    cols = everything(),
    names_to = "indicador",
    values_to = "valor"
  ) |>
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
    indicador = recode(
      indicador,
      !!!rotulos_indicadores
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
  ) |>
  select(
    grupo_nac_sexo,
    indicador,
    n,
    media,
    desvio_padrao,
    mediana,
    minimo,
    maximo
  )

# reunir total e grupos

tabela_indicadores_descritiva <- bind_rows(
  tabela_indicadores_total,
  tabela_indicadores_grupos |>
    select(
      grupo_nac_sexo,
      indicador,
      n,
      media,
      desvio_padrao,
      mediana,
      minimo,
      maximo
    )
)

print(
  tabela_indicadores_descritiva,
  n = Inf,
  width = Inf
)

dim(tabela_indicadores_descritiva)

tabela_indicadores_descritiva |>
  count(indicador)


# ============================================================
# 3. COMPARAÇÃO DOS INDICADORES POR NACIONALIDADE E SEXO
# ============================================================

variaveis_teste_indicadores <- c(
  "numero_transicoes",
  "duracao_media_episodios_horas",
  "numero_atividades_distintas",
  "entropia",
  "turbulencia"
)

resultados_kruskal_indicadores <- lapply(
  variaveis_teste_indicadores,
  function(var) {
    
    formula_teste <- as.formula(
      paste(
        var,
        "~ grupo_nac_sexo"
      )
    )
    
    teste <- kruskal.test(
      formula_teste,
      data = base_indicadores
    )
    
    tibble(
      variavel = var,
      estatistica = unname(teste$statistic),
      graus_liberdade = unname(teste$parameter),
      p_valor = unname(teste$p.value)
    )
  }
) |>
  bind_rows() |>
  mutate(
    indicador = recode(
      variavel,
      !!!rotulos_indicadores
    ),
    
    p_ajustado_bh = p.adjust(
      p_valor,
      method = "BH"
    ),
    
    estatistica = round(
      estatistica,
      3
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
    ),
    
    resultado_ajustado = case_when(
      p_ajustado_bh < 0.05 ~
        "Diferença entre os grupos",
      
      TRUE ~
        "Sem evidência de diferença"
    )
  ) |>
  select(
    variavel,
    indicador,
    estatistica,
    graus_liberdade,
    p_valor,
    p_valor_formatado,
    p_ajustado_bh,
    p_ajustado_formatado,
    resultado_ajustado
  )

print(
  resultados_kruskal_indicadores,
  n = Inf,
  width = Inf
)

saveRDS(
  resultados_kruskal_indicadores,
  "dados/resultados_kruskal_indicadores_sequenciais.rds"
)


# ============================================================
# 4. PREPARAÇÃO PARA OS MODELOS DE TURBULÊNCIA
# ============================================================

base_modelos_turbulencia <- base_indicadores |>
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
    ano_brasil,
    turbulencia
  )


dim(base_modelos_turbulencia)

base_modelos_turbulencia |>
  summarise(
    pessoas = n(),
    casais = n_distinct(id_casal),
    turbulencia_ausente = sum(is.na(turbulencia)),
    media = mean(turbulencia),
    desvio_padrao = sd(turbulencia),
    mediana = median(turbulencia),
    minimo = min(turbulencia),
    maximo = max(turbulencia),
    assimetria_aproximada =
      3 * (mean(turbulencia) - median(turbulencia)) /
      sd(turbulencia)
  )


# DISTRIBUIÇÃO DA TURBULÊNCIA

grafico_distribuicao_turbulencia <- ggplot(
  base_modelos_turbulencia,
  aes(x = turbulencia)
) +
  geom_histogram(
    bins = 15,
    color = "white",
    linewidth = 0.4
  ) +
  geom_vline(
    xintercept = mean(
      base_modelos_turbulencia$turbulencia
    ),
    linetype = "dashed",
    linewidth = 0.6
  ) +
  labs(
    title = "Distribuição da turbulência das sequências semanais",
    subtitle = "A linha tracejada representa a média da amostra",
    x = "Turbulência",
    y = "Número de participantes"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(
      face = "bold"
    ),
    panel.grid.minor = element_blank()
  )

grafico_distribuicao_turbulencia

# modelo nulo

modelo_turbulencia_nulo <- lm(
  turbulencia ~ 1,
  data = base_modelos_turbulencia
)

par(
  mfrow = c(1, 2)
)

hist(
  residuals(modelo_turbulencia_nulo),
  breaks = 15,
  main = "Distribuição dos resíduos",
  xlab = "Resíduos"
)

qqnorm(
  residuals(modelo_turbulencia_nulo),
  main = "Gráfico quantil–quantil"
)

qqline(
  residuals(modelo_turbulencia_nulo)
)

par(
  mfrow = c(1, 1)
)

# valores extremos

limite_inferior_turbulencia <-
  quantile(
    base_modelos_turbulencia$turbulencia,
    0.25
  ) -
  1.5 * IQR(
    base_modelos_turbulencia$turbulencia
  )

limite_superior_turbulencia <-
  quantile(
    base_modelos_turbulencia$turbulencia,
    0.75
  ) +
  1.5 * IQR(
    base_modelos_turbulencia$turbulencia
  )

casos_extremos_turbulencia <- base_modelos_turbulencia |>
  filter(
    turbulencia < limite_inferior_turbulencia |
      turbulencia > limite_superior_turbulencia
  ) |>
  arrange(desc(turbulencia)) |>
  select(
    id_casal,
    id_pessoa,
    grupo_nac_sexo,
    idade,
    situacao_trabalho,
    ciclo_cuidado,
    turbulencia
  )

print(
  casos_extremos_turbulencia,
  n = Inf
)


# ============================================================
# 5. PREPARAÇÃO DAS VARIÁVEIS DOS MODELOS
# ============================================================

base_modelos_turbulencia <- base_modelos_turbulencia |>
  mutate(
    nacionalidade = factor(
      nacionalidade,
      levels = c(
        "Brasileira",
        "Venezuelana"
      )
    ),
    
    sexo = factor(
      sexo,
      levels = c(
        "Masculino",
        "Feminino"
      )
    ),
    
    grupo_nac_sexo = factor(
      grupo_nac_sexo,
      levels = c(
        "Homens brasileiros",
        "Mulheres brasileiras",
        "Homens venezuelanos",
        "Mulheres venezuelanas"
      )
    ),
    
    ocupado = factor(
      ocupado,
      levels = c(
        "Não ocupado",
        "Ocupado"
      )
    ),
    
    tem_filhos = factor(
      tem_filhos,
      levels = c(
        "Sem filhos",
        "Com filhos"
      )
    )
  )


base_modelos_turbulencia |>
  count(grupo_nac_sexo)

base_modelos_turbulencia |>
  count(situacao_trabalho)

base_modelos_turbulencia |>
  count(ciclo_cuidado)


pacotes_modelos <- c(
  "sandwich",
  "lmtest",
  "broom"
)

pacotes_nao_instalados <- pacotes_modelos[
  !pacotes_modelos %in%
    rownames(installed.packages())
]

if (length(pacotes_nao_instalados) > 0) {
  install.packages(
    pacotes_nao_instalados
  )
}

invisible(
  lapply(
    pacotes_modelos,
    library,
    character.only = TRUE
  )
)

if (!"car" %in% rownames(installed.packages())) {
  install.packages("car")
}

library(car)

# ============================================================
# 7. FUNÇÃO CORRIGIDA PARA MODELOS BIVARIADOS
# ============================================================

estimar_modelo_bivariado <- function(
    dados,
    variavel
) {
  
  dados_modelo <- dados |>
    select(
      turbulencia,
      id_casal,
      all_of(variavel)
    ) |>
    drop_na()
  
  formula_modelo <- as.formula(
    paste(
      "turbulencia ~",
      variavel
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
  
  coeficientes <- lmtest::coeftest(
    modelo,
    vcov. = matriz_robusta
  ) |>
    broom::tidy() |>
    mutate(
      variavel = variavel
    )
  
  termos_testados <- names(
    coef(modelo)
  )[-1]
  
  teste_global <- car::linearHypothesis(
    modelo,
    termos_testados,
    vcov. = matriz_robusta,
    test = "F"
  )
  
  linha_teste <- nrow(teste_global)
  
  tibble(
    variavel = variavel,
    n = nrow(dados_modelo),
    estatistica_F = teste_global$F[linha_teste],
    graus_liberdade_numerador =
      teste_global$Df[linha_teste],
    graus_liberdade_denominador =
      df.residual(modelo),
    p_valor_global =
      teste_global$`Pr(>F)`[linha_teste],
    r_quadrado =
      summary(modelo)$r.squared,
    modelo = list(modelo),
    coeficientes = list(coeficientes)
  )
}


# ============================================================
# 7.1 VARIÁVEIS DOS MODELOS BIVARIADOS
# ============================================================

variaveis_modelos_bivariados <- c(
  "grupo_nac_sexo",
  "idade",
  "raca_cor",
  "escolaridade_agrupada",
  "situacao_trabalho",
  "renda_ord",
  "tem_filhos",
  "ciclo_cuidado"
)

variaveis_modelos_bivariados


exists("base_modelos_turbulencia")
exists("estimar_modelo_bivariado")


exists("base_modelos_turbulencia")
exists("estimar_modelo_bivariado")


resultados_modelos_bivariados <- lapply(
  variaveis_modelos_bivariados,
  function(var) {
    
    estimar_modelo_bivariado(
      dados = base_modelos_turbulencia,
      variavel = var
    )
  }
) |>
  bind_rows()

tabela_modelos_bivariados <- resultados_modelos_bivariados |>
  mutate(
    estatistica_F = round(
      estatistica_F,
      3
    ),
    
    r_quadrado = round(
      r_quadrado,
      3
    ),
    
    p_ajustado_bh = p.adjust(
      p_valor_global,
      method = "BH"
    ),
    
    p_valor_formatado = case_when(
      p_valor_global < 0.001 ~ "< 0,001",
      
      TRUE ~ stringr::str_replace(
        sprintf(
          "%.4f",
          p_valor_global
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
    variavel,
    n,
    estatistica_F,
    graus_liberdade_numerador,
    graus_liberdade_denominador,
    p_valor_global,
    p_valor_formatado,
    p_ajustado_bh,
    p_ajustado_formatado,
    r_quadrado
  )

tabela_modelos_bivariados |>
  select(
    variavel,
    n,
    estatistica_F,
    graus_liberdade_numerador,
    graus_liberdade_denominador,
    p_valor_formatado,
    p_ajustado_formatado,
    r_quadrado
  ) |>
  print(
    n = Inf,
    width = Inf
  )

p_finais_bivariados <- c(
  grupo_nac_sexo = 0.5167,
  idade = 0.5896,
  raca_cor = 0.4076,
  escolaridade = 0.9521,
  situacao_trabalho = 0.0013,
  renda = 0.3660,
  tem_filhos = 0.2221,
  ciclo_cuidado = 0.5537
)

p.adjust(
  p_finais_bivariados,
  method = "BH"
)

# ============================================================
# 9. TABELA-RESUMO DOS MODELOS BIVARIADOS
# ============================================================

tabela_modelos_bivariados <- resultados_modelos_bivariados |>
  mutate(
    estatistica_F = round(
      estatistica_F,
      3
    ),
    
    r_quadrado = round(
      r_quadrado,
      3
    ),
    
    p_ajustado_bh = p.adjust(
      p_valor_global,
      method = "BH"
    ),
    
    p_valor_formatado = case_when(
      p_valor_global < 0.001 ~ "< 0,001",
      
      TRUE ~ stringr::str_replace(
        sprintf(
          "%.4f",
          p_valor_global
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
    variavel,
    n,
    estatistica_F,
    graus_liberdade_numerador,
    graus_liberdade_denominador,
    p_valor_global,
    p_valor_formatado,
    p_ajustado_bh,
    p_ajustado_formatado,
    r_quadrado
  )

print(
  tabela_modelos_bivariados,
  n = Inf,
  width = Inf
)

dim(tabela_modelos_bivariados)

tabela_modelos_bivariados |>
  select(
    variavel,
    n,
    estatistica_F,
    p_valor_formatado,
    p_ajustado_formatado,
    r_quadrado
  ) |>
  print(
    n = Inf,
    width = Inf
  )


# ============================================================
# 10. CATEGORIAS E REFERÊNCIAS DOS MODELOS
# ============================================================

class(base_modelos_turbulencia$raca_cor)
class(base_modelos_turbulencia$situacao_trabalho)
class(base_modelos_turbulencia$renda_ord)

sort(
  unique(
    base_modelos_turbulencia$raca_cor
  )
)

sort(
  unique(
    base_modelos_turbulencia$situacao_trabalho
  )
)

levels(
  base_modelos_turbulencia$renda_ord
)

contrasts(
  factor(
    base_modelos_turbulencia$raca_cor
  )
)

contrasts(
  factor(
    base_modelos_turbulencia$situacao_trabalho
  )
)

contrasts(
  base_modelos_turbulencia$renda_ord
)


# ============================================================
# 11. COEFICIENTES DOS MODELOS BIVARIADOS SELECIONADOS
# ============================================================

variaveis_bivariadas_selecionadas <- c(
  "raca_cor",
  "situacao_trabalho",
  "renda_ord"
)

coeficientes_bivariados_selecionados <-
  resultados_modelos_bivariados |>
  filter(
    variavel %in%
      variaveis_bivariadas_selecionadas
  ) |>
  select(
    variavel,
    coeficientes
  ) |>
  mutate(
    coeficientes = lapply(
      coeficientes,
      function(tabela) {
        tabela |>
          select(
            -any_of("variavel")
          )
      }
    )
  ) |>
  tidyr::unnest(
    cols = coeficientes
  ) |>
  mutate(
    estimativa = round(
      estimate,
      2
    ),
    
    erro_padrao_robusto = round(
      std.error,
      2
    ),
    
    estatistica_t = round(
      statistic,
      2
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
    variavel,
    term,
    estimativa,
    erro_padrao_robusto,
    estatistica_t,
    p.value,
    p_valor_formatado
  )

print(
  coeficientes_bivariados_selecionados,
  n = Inf,
  width = Inf
)

# ============================================================
# 12. TAMANHO DAS CATEGORIAS
# ============================================================

base_modelos_turbulencia |>
  count(
    raca_cor,
    sort = TRUE
  )

base_modelos_turbulencia |>
  count(
    situacao_trabalho,
    sort = TRUE
  )

base_modelos_turbulencia |>
  count(
    renda_ord,
    sort = TRUE
  )

# ============================================================
# 13. TURBULÊNCIA SEGUNDO AS CATEGORIAS
# ============================================================

resumir_turbulencia_categoria <- function(
    dados,
    variavel
) {
  
  dados |>
    filter(
      !is.na(.data[[variavel]])
    ) |>
    group_by(
      categoria = .data[[variavel]]
    ) |>
    summarise(
      n = n(),
      
      media = round(
        mean(turbulencia),
        1
      ),
      
      desvio_padrao = round(
        sd(turbulencia),
        1
      ),
      
      mediana = round(
        median(turbulencia),
        1
      ),
      
      minimo = round(
        min(turbulencia),
        1
      ),
      
      maximo = round(
        max(turbulencia),
        1
      ),
      
      .groups = "drop"
    ) |>
    mutate(
      variavel = variavel,
      .before = 1
    )
}

tabela_turbulencia_categorias <- bind_rows(
  lapply(
    variaveis_bivariadas_selecionadas,
    function(var) {
      
      resumir_turbulencia_categoria(
        dados = base_modelos_turbulencia,
        variavel = var
      )
    }
  )
)

print(
  tabela_turbulencia_categorias,
  n = Inf,
  width = Inf
)

# ============================================================
# 14. RECODIFICAÇÃO PARA OS MODELOS AJUSTADOS
# ============================================================

base_modelos_turbulencia <- base_modelos_turbulencia |>
  mutate(
    # Raça/cor: manter branca, parda e preta separadamente.
    # Categorias com frequência muito baixa ficam como ausentes apenas
    # neste modelo específico.
    raca_cor_modelo = case_when(
      raca_cor == "Branca" ~ "Branca",
      raca_cor == "Parda"  ~ "Parda",
      raca_cor == "Preta"  ~ "Preta",
      TRUE ~ NA_character_
    ),
    
    raca_cor_modelo = factor(
      raca_cor_modelo,
      levels = c(
        "Branca",
        "Parda",
        "Preta"
      )
    ),
    
    # Situação de trabalho:
    # juntar somente as duas categorias de não ocupação,
    # porque ambas têm poucos casos e representam ausência
    # de ocupação no momento da pesquisa.
    situacao_trabalho_modelo = case_when(
      situacao_trabalho %in% c(
        "Desempregado e procurando trabalho",
        "Fora da ocupação"
      ) ~ "Não ocupado",
      
      situacao_trabalho == "Trabalho formal" ~
        "Trabalho formal",
      
      situacao_trabalho == "Trabalho autônomo" ~
        "Trabalho autônomo",
      
      situacao_trabalho == "Trabalho informal" ~
        "Trabalho informal",
      
      TRUE ~ NA_character_
    ),
    
    situacao_trabalho_modelo = factor(
      situacao_trabalho_modelo,
      levels = c(
        "Trabalho formal",
        "Trabalho autônomo",
        "Trabalho informal",
        "Não ocupado"
      )
    ),
    
    # Renda nominal agrupada para evitar categorias com
    # apenas uma ou poucas observações.
    renda_modelo = case_when(
      renda_ord %in% c(
        "Sem rendimento",
        "Menos que 1 salário mínimo",
        "Entre 1 e 2 salários"
      ) ~ "Até 2 salários mínimos",
      
      renda_ord == "Entre 2 e 3 salários" ~
        "Entre 2 e 3 salários",
      
      renda_ord %in% c(
        "Entre 3 e 4 salários",
        "Entre 4 e 5 salários"
      ) ~ "Entre 3 e 5 salários",
      
      renda_ord == "Mais de 5 salários mínimos" ~
        "Mais de 5 salários mínimos",
      
      TRUE ~ NA_character_
    ),
    
    renda_modelo = factor(
      renda_modelo,
      levels = c(
        "Até 2 salários mínimos",
        "Entre 2 e 3 salários",
        "Entre 3 e 5 salários",
        "Mais de 5 salários mínimos"
      )
    )
  )


# ============================================================
# 15. CONFERÊNCIA DAS CATEGORIAS RECODIFICADAS
# ============================================================

base_modelos_turbulencia |>
  count(
    raca_cor_modelo,
    .drop = FALSE
  )

base_modelos_turbulencia |>
  count(
    situacao_trabalho_modelo,
    .drop = FALSE
  )

base_modelos_turbulencia |>
  count(
    renda_modelo,
    .drop = FALSE
  )

# ============================================================
# 16. TURBULÊNCIA SEGUNDO AS CATEGORIAS RECODIFICADAS
# ============================================================

variaveis_recodificadas <- c(
  "raca_cor_modelo",
  "situacao_trabalho_modelo",
  "renda_modelo"
)

tabela_turbulencia_recodificada <- bind_rows(
  lapply(
    variaveis_recodificadas,
    function(var) {
      
      resumir_turbulencia_categoria(
        dados = base_modelos_turbulencia,
        variavel = var
      )
    }
  )
)

print(
  tabela_turbulencia_recodificada,
  n = Inf,
  width = Inf
)

# ============================================================
# 17. MODELOS BIVARIADOS COM CATEGORIAS RECODIFICADAS
# ============================================================

resultados_modelos_bivariados_recodificados <- lapply(
  variaveis_recodificadas,
  function(var) {
    
    estimar_modelo_bivariado(
      dados = base_modelos_turbulencia,
      variavel = var
    )
  }
) |>
  bind_rows()

# ============================================================
# 18. TABELA-RESUMO DOS MODELOS RECODIFICADOS
# ============================================================

tabela_modelos_bivariados_recodificados <-
  resultados_modelos_bivariados_recodificados |>
  mutate(
    estatistica_F = round(
      estatistica_F,
      3
    ),
    
    r_quadrado = round(
      r_quadrado,
      3
    ),
    
    p_ajustado_bh = p.adjust(
      p_valor_global,
      method = "BH"
    ),
    
    p_valor_formatado = case_when(
      p_valor_global < 0.001 ~ "< 0,001",
      
      TRUE ~ stringr::str_replace(
        sprintf(
          "%.4f",
          p_valor_global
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
    variavel,
    n,
    estatistica_F,
    graus_liberdade_numerador,
    graus_liberdade_denominador,
    p_valor_global,
    p_valor_formatado,
    p_ajustado_bh,
    p_ajustado_formatado,
    r_quadrado
  )

print(
  tabela_modelos_bivariados_recodificados,
  n = Inf,
  width = Inf
)


# ============================================================
# 19. BASE COMPLETA PARA O MODELO PRINCIPAL
# ============================================================

base_modelo_principal <- base_modelos_turbulencia |>
  select(
    turbulencia,
    id_casal,
    grupo_nac_sexo,
    idade,
    raca_cor_modelo,
    escolaridade_agrupada,
    situacao_trabalho_modelo,
    ciclo_cuidado
  ) |>
  tidyr::drop_na()

dim(base_modelo_principal)

base_modelo_principal |>
  summarise(
    pessoas = n(),
    casais = n_distinct(id_casal)
  )

# ============================================================
# 20. CATEGORIAS DE REFERÊNCIA
# ============================================================

base_modelo_principal <- base_modelo_principal |>
  mutate(
    grupo_nac_sexo = factor(
      grupo_nac_sexo,
      levels = c(
        "Homens brasileiros",
        "Mulheres brasileiras",
        "Homens venezuelanos",
        "Mulheres venezuelanas"
      )
    ),
    
    raca_cor_modelo = factor(
      raca_cor_modelo,
      levels = c(
        "Branca",
        "Parda",
        "Preta"
      )
    ),
    
    escolaridade_agrupada = factor(
      escolaridade_agrupada,
      levels = c(
        "Ensino médio completo",
        "Superior incompleto",
        "Superior completo",
        "Pós-graduação completa"
      )
    ),
    
    situacao_trabalho_modelo = factor(
      situacao_trabalho_modelo,
      levels = c(
        "Trabalho formal",
        "Trabalho autônomo",
        "Trabalho informal",
        "Não ocupado"
      )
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
      )
    )
  )

levels(base_modelo_principal$grupo_nac_sexo)
levels(base_modelo_principal$raca_cor_modelo)
levels(base_modelo_principal$escolaridade_agrupada)
levels(base_modelo_principal$situacao_trabalho_modelo)
levels(base_modelo_principal$ciclo_cuidado)

# ============================================================
# 21. MODELO LINEAR AJUSTADO
# ============================================================

modelo_turbulencia_principal <- lm(
  turbulencia ~
    grupo_nac_sexo +
    idade +
    raca_cor_modelo +
    escolaridade_agrupada +
    situacao_trabalho_modelo +
    ciclo_cuidado,
  data = base_modelo_principal
)


vcov_modelo_principal <- sandwich::vcovCL(
  modelo_turbulencia_principal,
  cluster = base_modelo_principal$id_casal,
  type = "HC1"
)


coeficientes_modelo_principal <- lmtest::coeftest(
  modelo_turbulencia_principal,
  vcov. = vcov_modelo_principal
) |>
  broom::tidy() |>
  mutate(
    estimativa = round(estimate, 2),
    erro_padrao_robusto = round(std.error, 2),
    estatistica_t = round(statistic, 2),
    
    p_valor_formatado = case_when(
      p.value < 0.001 ~ "< 0,001",
      
      TRUE ~ stringr::str_replace(
        sprintf("%.4f", p.value),
        fixed("."),
        ","
      )
    )
  ) |>
  select(
    term,
    estimativa,
    erro_padrao_robusto,
    estatistica_t,
    p.value,
    p_valor_formatado
  )

print(
  coeficientes_modelo_principal,
  n = Inf,
  width = Inf
)


# ============================================================
# 22. TESTES GLOBAIS ROBUSTOS
# ============================================================

teste_global_grupo <- car::linearHypothesis(
  modelo_turbulencia_principal,
  grep(
    "^grupo_nac_sexo",
    names(coef(modelo_turbulencia_principal)),
    value = TRUE
  ),
  vcov. = vcov_modelo_principal,
  test = "F"
)

teste_global_raca <- car::linearHypothesis(
  modelo_turbulencia_principal,
  grep(
    "^raca_cor_modelo",
    names(coef(modelo_turbulencia_principal)),
    value = TRUE
  ),
  vcov. = vcov_modelo_principal,
  test = "F"
)

teste_global_escolaridade <- car::linearHypothesis(
  modelo_turbulencia_principal,
  grep(
    "^escolaridade_agrupada",
    names(coef(modelo_turbulencia_principal)),
    value = TRUE
  ),
  vcov. = vcov_modelo_principal,
  test = "F"
)

teste_global_trabalho <- car::linearHypothesis(
  modelo_turbulencia_principal,
  grep(
    "^situacao_trabalho_modelo",
    names(coef(modelo_turbulencia_principal)),
    value = TRUE
  ),
  vcov. = vcov_modelo_principal,
  test = "F"
)

teste_global_ciclo <- car::linearHypothesis(
  modelo_turbulencia_principal,
  grep(
    "^ciclo_cuidado",
    names(coef(modelo_turbulencia_principal)),
    value = TRUE
  ),
  vcov. = vcov_modelo_principal,
  test = "F"
)

teste_global_grupo
teste_global_raca
teste_global_escolaridade
teste_global_trabalho
teste_global_ciclo


summary(modelo_turbulencia_principal)$r.squared

summary(modelo_turbulencia_principal)$adj.r.squared

nobs(modelo_turbulencia_principal)


vif_modelo_principal <- car::vif(
  modelo_turbulencia_principal
)

vif_modelo_principal


# ============================================================
# 25. FATORES NOMINAIS PARA INTERPRETAÇÃO DOS COEFICIENTES
# ============================================================

base_modelo_principal <- base_modelo_principal |>
  mutate(
    escolaridade_agrupada = factor(
      as.character(escolaridade_agrupada),
      levels = c(
        "Ensino médio completo",
        "Superior incompleto",
        "Superior completo",
        "Pós-graduação completa"
      ),
      ordered = FALSE
    ),
    
    ciclo_cuidado = factor(
      as.character(ciclo_cuidado),
      levels = c(
        "Sem filhos",
        "Filho de 0 a 2 anos",
        "Filho de 3 a 5 anos",
        "Filho de 6 a 12 anos",
        "Filho de 13 a 17 anos",
        "Apenas filhos adultos"
      ),
      ordered = FALSE
    )
  )

is.ordered(
  base_modelo_principal$escolaridade_agrupada
)

is.ordered(
  base_modelo_principal$ciclo_cuidado
)

contrasts(
  base_modelo_principal$escolaridade_agrupada
)

contrasts(
  base_modelo_principal$ciclo_cuidado
)


# ============================================================
# 26. MODELO PRINCIPAL COM CONTRASTES NOMINAIS
# ============================================================

modelo_turbulencia_principal <- lm(
  turbulencia ~
    grupo_nac_sexo +
    idade +
    raca_cor_modelo +
    escolaridade_agrupada +
    situacao_trabalho_modelo +
    ciclo_cuidado,
  data = base_modelo_principal
)

vcov_modelo_principal <- sandwich::vcovCL(
  modelo_turbulencia_principal,
  cluster = base_modelo_principal$id_casal,
  type = "HC1"
)

coeficientes_modelo_principal <- lmtest::coeftest(
  modelo_turbulencia_principal,
  vcov. = vcov_modelo_principal
) |>
  broom::tidy() |>
  mutate(
    estimativa = round(estimate, 2),
    erro_padrao_robusto = round(std.error, 2),
    estatistica_t = round(statistic, 2),
    
    p_valor_formatado = case_when(
      p.value < 0.001 ~ "< 0,001",
      
      TRUE ~ stringr::str_replace(
        sprintf("%.4f", p.value),
        fixed("."),
        ","
      )
    )
  ) |>
  select(
    term,
    estimativa,
    erro_padrao_robusto,
    estatistica_t,
    p.value,
    p_valor_formatado
  )

print(
  coeficientes_modelo_principal,
  n = Inf,
  width = Inf
)

teste_global_trabalho <- car::linearHypothesis(
  modelo_turbulencia_principal,
  grep(
    "^situacao_trabalho_modelo",
    names(coef(modelo_turbulencia_principal)),
    value = TRUE
  ),
  vcov. = vcov_modelo_principal,
  test = "F"
)

teste_global_trabalho


base_modelo_sensibilidade <- base_modelos_turbulencia |>
  select(
    turbulencia,
    id_casal,
    grupo_nac_sexo,
    idade,
    raca_cor_modelo,
    escolaridade_agrupada,
    situacao_trabalho_modelo,
    ciclo_cuidado,
    renda_modelo
  ) |>
  drop_na() |>
  mutate(
    escolaridade_agrupada = factor(
      as.character(escolaridade_agrupada),
      levels = c(
        "Ensino médio completo",
        "Superior incompleto",
        "Superior completo",
        "Pós-graduação completa"
      ),
      ordered = FALSE
    ),
    
    ciclo_cuidado = factor(
      as.character(ciclo_cuidado),
      levels = c(
        "Sem filhos",
        "Filho de 0 a 2 anos",
        "Filho de 3 a 5 anos",
        "Filho de 6 a 12 anos",
        "Filho de 13 a 17 anos",
        "Apenas filhos adultos"
      ),
      ordered = FALSE
    )
  )


modelo_turbulencia_renda <- lm(
  turbulencia ~
    grupo_nac_sexo +
    idade +
    raca_cor_modelo +
    escolaridade_agrupada +
    situacao_trabalho_modelo +
    ciclo_cuidado +
    renda_modelo,
  data = base_modelo_sensibilidade
)

vcov_modelo_renda <- sandwich::vcovCL(
  modelo_turbulencia_renda,
  cluster = base_modelo_sensibilidade$id_casal,
  type = "HC1"
)

coeficientes_modelo_renda <- lmtest::coeftest(
  modelo_turbulencia_renda,
  vcov. = vcov_modelo_renda
) |>
  broom::tidy() |>
  mutate(
    estimativa = round(estimate, 2),
    erro_padrao_robusto = round(std.error, 2),
    
    p_valor_formatado = case_when(
      p.value < 0.001 ~ "< 0,001",
      TRUE ~ stringr::str_replace(
        sprintf("%.4f", p.value),
        fixed("."),
        ","
      )
    )
  ) |>
  select(
    term,
    estimativa,
    erro_padrao_robusto,
    p.value,
    p_valor_formatado
  )

print(
  coeficientes_modelo_renda,
  n = Inf,
  width = Inf
)


teste_trabalho_modelo_renda <- car::linearHypothesis(
  modelo_turbulencia_renda,
  grep(
    "^situacao_trabalho_modelo",
    names(coef(modelo_turbulencia_renda)),
    value = TRUE
  ),
  vcov. = vcov_modelo_renda,
  test = "F"
)

teste_renda_modelo_renda <- car::linearHypothesis(
  modelo_turbulencia_renda,
  grep(
    "^renda_modelo",
    names(coef(modelo_turbulencia_renda)),
    value = TRUE
  ),
  vcov. = vcov_modelo_renda,
  test = "F"
)

teste_trabalho_modelo_renda
teste_renda_modelo_renda


tibble(
  modelo = c(
    "Modelo principal",
    "Modelo com renda"
  ),
  
  n = c(
    nobs(modelo_turbulencia_principal),
    nobs(modelo_turbulencia_renda)
  ),
  
  r_quadrado = c(
    summary(modelo_turbulencia_principal)$r.squared,
    summary(modelo_turbulencia_renda)$r.squared
  ),
  
  r_quadrado_ajustado = c(
    summary(modelo_turbulencia_principal)$adj.r.squared,
    summary(modelo_turbulencia_renda)$adj.r.squared
  )
) |>
  mutate(
    across(
      c(r_quadrado, r_quadrado_ajustado),
      ~ round(.x, 3)
    )
  )

# ============================================================
# 29. RÓTULOS DOS COEFICIENTES DOS MODELOS
# ============================================================

rotulos_coeficientes_turbulencia <- c(
  "(Intercept)" =
    "Constante",
  
  "grupo_nac_sexoMulheres brasileiras" =
    "Mulheres brasileiras",
  
  "grupo_nac_sexoHomens venezuelanos" =
    "Homens venezuelanos",
  
  "grupo_nac_sexoMulheres venezuelanas" =
    "Mulheres venezuelanas",
  
  "idade" =
    "Idade, em anos",
  
  "raca_cor_modeloParda" =
    "Parda",
  
  "raca_cor_modeloPreta" =
    "Preta",
  
  "escolaridade_agrupadaSuperior incompleto" =
    "Superior incompleto",
  
  "escolaridade_agrupadaSuperior completo" =
    "Superior completo",
  
  "escolaridade_agrupadaPós-graduação completa" =
    "Pós-graduação completa",
  
  "situacao_trabalho_modeloTrabalho autônomo" =
    "Trabalho autônomo",
  
  "situacao_trabalho_modeloTrabalho informal" =
    "Trabalho informal",
  
  "situacao_trabalho_modeloNão ocupado" =
    "Não ocupado",
  
  "ciclo_cuidadoFilho de 0 a 2 anos" =
    "Filho de 0 a 2 anos",
  
  "ciclo_cuidadoFilho de 3 a 5 anos" =
    "Filho de 3 a 5 anos",
  
  "ciclo_cuidadoFilho de 6 a 12 anos" =
    "Filho de 6 a 12 anos",
  
  "ciclo_cuidadoFilho de 13 a 17 anos" =
    "Filho de 13 a 17 anos",
  
  "ciclo_cuidadoApenas filhos adultos" =
    "Apenas filhos adultos",
  
  "renda_modeloEntre 2 e 3 salários" =
    "Entre 2 e 3 salários mínimos",
  
  "renda_modeloEntre 3 e 5 salários" =
    "Entre 3 e 5 salários mínimos",
  
  "renda_modeloMais de 5 salários mínimos" =
    "Mais de 5 salários mínimos"
)

# ============================================================
# 30. TABELA DO MODELO PRINCIPAL
# ============================================================

tabela_modelo_principal_excel <-
  coeficientes_modelo_principal |>
  mutate(
    Variável = dplyr::recode(
      term,
      !!!rotulos_coeficientes_turbulencia,
      .default = term
    )
  ) |>
  select(
    Variável,
    estimativa,
    erro_padrao_robusto,
    estatistica_t,
    p_valor_formatado
  ) |>
  rename(
    `Coeficiente` = estimativa,
    `Erro-padrão robusto` = erro_padrao_robusto,
    `Estatística t` = estatistica_t,
    `p-valor` = p_valor_formatado
  )

print(
  tabela_modelo_principal_excel,
  n = Inf,
  width = Inf
)


# ============================================================
# 31. TABELA DO MODELO DE SENSIBILIDADE
# ============================================================

tabela_modelo_renda_excel <-
  coeficientes_modelo_renda |>
  mutate(
    Variável = dplyr::recode(
      term,
      !!!rotulos_coeficientes_turbulencia,
      .default = term
    )
  ) |>
  select(
    Variável,
    estimativa,
    erro_padrao_robusto,
    p_valor_formatado
  ) |>
  rename(
    `Coeficiente` = estimativa,
    `Erro-padrão robusto` = erro_padrao_robusto,
    `p-valor` = p_valor_formatado
  )

print(
  tabela_modelo_renda_excel,
  n = Inf,
  width = Inf
)


# ============================================================
# 32. AJUSTE E TESTES GLOBAIS
# ============================================================

tabela_ajuste_modelos <- tibble(
  `Indicador` = c(
    "Número de participantes",
    "R²",
    "R² ajustado",
    "Situação de trabalho — F",
    "Situação de trabalho — p-valor",
    "Renda — F",
    "Renda — p-valor"
  ),
  
  `Modelo principal` = c(
    as.character(
      nobs(modelo_turbulencia_principal)
    ),
    sprintf(
      "%.3f",
      summary(modelo_turbulencia_principal)$r.squared
    ),
    sprintf(
      "%.3f",
      summary(modelo_turbulencia_principal)$adj.r.squared
    ),
    "5,187",
    "0,0023",
    "—",
    "—"
  ),
  
  `Modelo com renda` = c(
    as.character(
      nobs(modelo_turbulencia_renda)
    ),
    sprintf(
      "%.3f",
      summary(modelo_turbulencia_renda)$r.squared
    ),
    sprintf(
      "%.3f",
      summary(modelo_turbulencia_renda)$adj.r.squared
    ),
    "3,789",
    "0,0128",
    "0,338",
    "0,7982"
  )
) |>
  mutate(
    across(
      c(
        `Modelo principal`,
        `Modelo com renda`
      ),
      ~ stringr::str_replace_all(
        .x,
        fixed("."),
        ","
      )
    )
  )

tabela_ajuste_modelos


# ============================================================
# 33. EXCEL OFICIAL DOS MODELOS DE TURBULÊNCIA
# ============================================================

arquivo_excel_turbulencia <- paste0(
  "resultados/tabelas/",
  "tabela_modelos_turbulencia.xlsx"
)

wb_turbulencia <- openxlsx::createWorkbook()

openxlsx::addWorksheet(
  wb_turbulencia,
  "Modelo principal",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_turbulencia,
  "Modelo com renda",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_turbulencia,
  "Ajuste dos modelos",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_turbulencia,
  "Bivariados",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_turbulencia,
  "Notas",
  gridLines = FALSE
)


openxlsx::writeData(
  wb_turbulencia,
  "Modelo principal",
  "Modelo linear ajustado para a turbulência das sequências semanais",
  startRow = 1
)

openxlsx::writeData(
  wb_turbulencia,
  "Modelo principal",
  tabela_modelo_principal_excel,
  startRow = 3
)

openxlsx::writeData(
  wb_turbulencia,
  "Modelo com renda",
  "Modelo de sensibilidade com inclusão da renda individual",
  startRow = 1
)

openxlsx::writeData(
  wb_turbulencia,
  "Modelo com renda",
  tabela_modelo_renda_excel,
  startRow = 3
)

openxlsx::writeData(
  wb_turbulencia,
  "Ajuste dos modelos",
  "Comparação do ajuste e dos testes globais",
  startRow = 1
)

openxlsx::writeData(
  wb_turbulencia,
  "Ajuste dos modelos",
  tabela_ajuste_modelos,
  startRow = 3
)

openxlsx::writeData(
  wb_turbulencia,
  "Bivariados",
  "Modelos bivariados recodificados para a turbulência das sequências semanais",
  startRow = 1
)

openxlsx::writeData(
  wb_turbulencia,
  "Bivariados",
  tabela_modelos_bivariados_recodificados,
  startRow = 3
)

# ============================================================
# 34. NOTAS METODOLÓGICAS
# ============================================================

notas_modelos_turbulencia <- data.frame(
  Informação = c(
    "Variável dependente",
    "Unidade de análise",
    "Número de participantes",
    "Método",
    "Erros-padrão",
    "Agrupamento",
    "Categorias de referência",
    "Raça/cor",
    "Modelo principal",
    "Modelo de sensibilidade",
    "Interpretação dos coeficientes",
    "Fonte"
  ),
  
  Descrição = c(
    "Turbulência da sequência semanal de atividades",
    "Pessoa-semana",
    paste0(
      "119 participantes no modelo, após a exclusão analítica ",
      "de categoria de raça/cor sem casos suficientes"
    ),
    "Regressão linear por mínimos quadrados ordinários",
    "Erros-padrão robustos HC1",
    "Erros-padrão agrupados por casal",
    paste0(
      "Homens brasileiros; pessoas brancas; ensino médio completo; ",
      "trabalho formal; sem filhos; até dois salários mínimos no ",
      "modelo de sensibilidade"
    ),
    paste0(
      "Pessoas brancas, pardas e pretas foram mantidas como categorias ",
      "distintas. Categorias com número insuficiente de observações ",
      "não foram estimadas"
    ),
    paste0(
      "Inclui nacionalidade e sexo, idade, raça/cor, escolaridade, ",
      "situação de trabalho e ciclo de cuidado"
    ),
    "Acrescenta a renda individual agrupada ao modelo principal",
    paste0(
      "Os coeficientes representam a diferença média estimada na ",
      "turbulência em relação à categoria de referência, mantendo ",
      "constantes as demais variáveis"
    ),
    "Elaboração própria com base nos diários de uso do tempo"
  ),
  stringsAsFactors = FALSE
)

openxlsx::writeData(
  wb_turbulencia,
  "Notas",
  notas_modelos_turbulencia,
  startRow = 1
)

# ============================================================
# 35. FORMATAÇÃO E SALVAMENTO
# ============================================================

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

tabelas_turbulencia <- list(
  "Modelo principal" =
    tabela_modelo_principal_excel,
  
  "Modelo com renda" =
    tabela_modelo_renda_excel,
  
  "Ajuste dos modelos" =
    tabela_ajuste_modelos,
  
  "Bivariados" =
    tabela_modelos_bivariados_recodificados
)

for (aba in names(tabelas_turbulencia)) {
  
  openxlsx::addStyle(
    wb_turbulencia,
    aba,
    estilo_titulo,
    rows = 1,
    cols = 1
  )
  
  openxlsx::addStyle(
    wb_turbulencia,
    aba,
    estilo_cabecalho,
    rows = 3,
    cols = 1:ncol(tabelas_turbulencia[[aba]]),
    gridExpand = TRUE
  )
  
  openxlsx::setColWidths(
    wb_turbulencia,
    aba,
    cols = 1:ncol(tabelas_turbulencia[[aba]]),
    widths = "auto"
  )
  
  openxlsx::freezePane(
    wb_turbulencia,
    aba,
    firstActiveRow = 4
  )
}

openxlsx::setColWidths(
  wb_turbulencia,
  "Notas",
  cols = 1,
  widths = 34
)

openxlsx::setColWidths(
  wb_turbulencia,
  "Notas",
  cols = 2,
  widths = 90
)

openxlsx::saveWorkbook(
  wb_turbulencia,
  arquivo_excel_turbulencia,
  overwrite = TRUE
)

file.exists(
  arquivo_excel_turbulencia
)


#######################################################

exists("modelo_turbulencia_principal")
exists("vcov_modelo_principal")


base_modelos_turbulencia <- base_modelos_turbulencia |>
  mutate(
    raca_cor_modelo = case_when(
      raca_cor == "Branca" ~ "Branca",
      raca_cor == "Parda"  ~ "Parda",
      raca_cor == "Preta"  ~ "Preta",
      TRUE ~ NA_character_
    ),
    
    raca_cor_modelo = factor(
      raca_cor_modelo,
      levels = c(
        "Branca",
        "Parda",
        "Preta"
      )
    ),
    
    situacao_trabalho_modelo = case_when(
      situacao_trabalho %in% c(
        "Desempregado e procurando trabalho",
        "Fora da ocupação"
      ) ~ "Não ocupado",
      
      situacao_trabalho == "Trabalho formal" ~
        "Trabalho formal",
      
      situacao_trabalho == "Trabalho autônomo" ~
        "Trabalho autônomo",
      
      situacao_trabalho == "Trabalho informal" ~
        "Trabalho informal",
      
      TRUE ~ NA_character_
    ),
    
    situacao_trabalho_modelo = factor(
      situacao_trabalho_modelo,
      levels = c(
        "Trabalho formal",
        "Trabalho autônomo",
        "Trabalho informal",
        "Não ocupado"
      )
    )
  )
base_modelo_principal <- base_modelos_turbulencia |>
  select(
    turbulencia,
    id_casal,
    grupo_nac_sexo,
    idade,
    raca_cor_modelo,
    escolaridade_agrupada,
    situacao_trabalho_modelo,
    ciclo_cuidado
  ) |>
  drop_na() |>
  mutate(
    grupo_nac_sexo = factor(
      grupo_nac_sexo,
      levels = c(
        "Homens brasileiros",
        "Mulheres brasileiras",
        "Homens venezuelanos",
        "Mulheres venezuelanas"
      )
    ),
    
    escolaridade_agrupada = factor(
      as.character(escolaridade_agrupada),
      levels = c(
        "Ensino médio completo",
        "Superior incompleto",
        "Superior completo",
        "Pós-graduação completa"
      ),
      ordered = FALSE
    ),
    
    ciclo_cuidado = factor(
      as.character(ciclo_cuidado),
      levels = c(
        "Sem filhos",
        "Filho de 0 a 2 anos",
        "Filho de 3 a 5 anos",
        "Filho de 6 a 12 anos",
        "Filho de 13 a 17 anos",
        "Apenas filhos adultos"
      ),
      ordered = FALSE
    )
  )

modelo_turbulencia_principal <- lm(
  turbulencia ~
    grupo_nac_sexo +
    idade +
    raca_cor_modelo +
    escolaridade_agrupada +
    situacao_trabalho_modelo +
    ciclo_cuidado,
  data = base_modelo_principal
)

vcov_modelo_principal <- sandwich::vcovCL(
  modelo_turbulencia_principal,
  cluster = base_modelo_principal$id_casal,
  type = "HC1"
)

nobs(modelo_turbulencia_principal)

summary(modelo_turbulencia_principal)$r.squared

summary(modelo_turbulencia_principal)$adj.r.squared

exists("modelo_turbulencia_principal")
exists("vcov_modelo_principal")


# ============================================================
# TESTES GLOBAIS COMPLETOS DO MODELO PRINCIPAL
# ============================================================

teste_global_grupo <- car::linearHypothesis(
  modelo_turbulencia_principal,
  grep(
    "^grupo_nac_sexo",
    names(coef(modelo_turbulencia_principal)),
    value = TRUE
  ),
  vcov. = vcov_modelo_principal,
  test = "F"
)

teste_global_idade <- car::linearHypothesis(
  modelo_turbulencia_principal,
  "idade = 0",
  vcov. = vcov_modelo_principal,
  test = "F"
)

teste_global_raca <- car::linearHypothesis(
  modelo_turbulencia_principal,
  grep(
    "^raca_cor_modelo",
    names(coef(modelo_turbulencia_principal)),
    value = TRUE
  ),
  vcov. = vcov_modelo_principal,
  test = "F"
)

teste_global_escolaridade <- car::linearHypothesis(
  modelo_turbulencia_principal,
  grep(
    "^escolaridade_agrupada",
    names(coef(modelo_turbulencia_principal)),
    value = TRUE
  ),
  vcov. = vcov_modelo_principal,
  test = "F"
)

teste_global_trabalho <- car::linearHypothesis(
  modelo_turbulencia_principal,
  grep(
    "^situacao_trabalho_modelo",
    names(coef(modelo_turbulencia_principal)),
    value = TRUE
  ),
  vcov. = vcov_modelo_principal,
  test = "F"
)

teste_global_ciclo <- car::linearHypothesis(
  modelo_turbulencia_principal,
  grep(
    "^ciclo_cuidado",
    names(coef(modelo_turbulencia_principal)),
    value = TRUE
  ),
  vcov. = vcov_modelo_principal,
  test = "F"
)

extrair_teste_global <- function(teste, nome_variavel) {
  
  linha <- nrow(teste)
  
  tibble(
    variavel = nome_variavel,
    F = teste$F[linha],
    gl_num = teste$Df[linha],
    p = teste$`Pr(>F)`[linha]
  )
}

tabela_testes_globais <- bind_rows(
  extrair_teste_global(
    teste_global_grupo,
    "Nacionalidade e sexo"
  ),
  extrair_teste_global(
    teste_global_idade,
    "Idade"
  ),
  extrair_teste_global(
    teste_global_raca,
    "Raça/cor"
  ),
  extrair_teste_global(
    teste_global_escolaridade,
    "Escolaridade"
  ),
  extrair_teste_global(
    teste_global_trabalho,
    "Situação de trabalho"
  ),
  extrair_teste_global(
    teste_global_ciclo,
    "Ciclo de cuidado"
  )
) |>
  mutate(
    F = round(F, 3),
    p_formatado = case_when(
      p < 0.001 ~ "< 0,001",
      TRUE ~ stringr::str_replace(
        sprintf("%.4f", p),
        fixed("."),
        ","
      )
    )
  )

print(
  tabela_testes_globais,
  n = Inf,
  width = Inf
)


base_modelos_turbulencia <- base_modelos_turbulencia |>
  mutate(
    renda_modelo = case_when(
      renda_ord %in% c(
        "Sem rendimento",
        "Menos que 1 salário mínimo",
        "Entre 1 e 2 salários"
      ) ~ "Até 2 salários mínimos",
      
      renda_ord == "Entre 2 e 3 salários" ~
        "Entre 2 e 3 salários",
      
      renda_ord %in% c(
        "Entre 3 e 4 salários",
        "Entre 4 e 5 salários"
      ) ~ "Entre 3 e 5 salários",
      
      renda_ord == "Mais de 5 salários mínimos" ~
        "Mais de 5 salários mínimos",
      
      TRUE ~ NA_character_
    ),
    
    renda_modelo = factor(
      renda_modelo,
      levels = c(
        "Até 2 salários mínimos",
        "Entre 2 e 3 salários",
        "Entre 3 e 5 salários",
        "Mais de 5 salários mínimos"
      )
    )
  )

base_modelos_turbulencia |>
  count(renda_modelo, .drop = FALSE)


################

base_modelo_sensibilidade <- base_modelos_turbulencia |>
  select(
    turbulencia,
    id_casal,
    grupo_nac_sexo,
    idade,
    raca_cor_modelo,
    escolaridade_agrupada,
    situacao_trabalho_modelo,
    ciclo_cuidado,
    renda_modelo
  ) |>
  drop_na() |>
  mutate(
    escolaridade_agrupada = factor(
      as.character(escolaridade_agrupada),
      levels = c(
        "Ensino médio completo",
        "Superior incompleto",
        "Superior completo",
        "Pós-graduação completa"
      ),
      ordered = FALSE
    ),
    
    ciclo_cuidado = factor(
      as.character(ciclo_cuidado),
      levels = c(
        "Sem filhos",
        "Filho de 0 a 2 anos",
        "Filho de 3 a 5 anos",
        "Filho de 6 a 12 anos",
        "Filho de 13 a 17 anos",
        "Apenas filhos adultos"
      ),
      ordered = FALSE
    )
  )

modelo_turbulencia_renda <- lm(
  turbulencia ~
    grupo_nac_sexo +
    idade +
    raca_cor_modelo +
    escolaridade_agrupada +
    situacao_trabalho_modelo +
    ciclo_cuidado +
    renda_modelo,
  data = base_modelo_sensibilidade
)

vcov_modelo_renda <- sandwich::vcovCL(
  modelo_turbulencia_renda,
  cluster = base_modelo_sensibilidade$id_casal,
  type = "HC1"
)
nobs(modelo_turbulencia_renda)

summary(modelo_turbulencia_renda)$r.squared

summary(modelo_turbulencia_renda)$adj.r.squared


teste_renda_grupo <- car::linearHypothesis(
  modelo_turbulencia_renda,
  grep("^grupo_nac_sexo", names(coef(modelo_turbulencia_renda)), value = TRUE),
  vcov. = vcov_modelo_renda,
  test = "F"
)

teste_renda_idade <- car::linearHypothesis(
  modelo_turbulencia_renda,
  "idade = 0",
  vcov. = vcov_modelo_renda,
  test = "F"
)

teste_renda_raca <- car::linearHypothesis(
  modelo_turbulencia_renda,
  grep("^raca_cor_modelo", names(coef(modelo_turbulencia_renda)), value = TRUE),
  vcov. = vcov_modelo_renda,
  test = "F"
)

teste_renda_escolaridade <- car::linearHypothesis(
  modelo_turbulencia_renda,
  grep("^escolaridade_agrupada", names(coef(modelo_turbulencia_renda)), value = TRUE),
  vcov. = vcov_modelo_renda,
  test = "F"
)

teste_renda_trabalho <- car::linearHypothesis(
  modelo_turbulencia_renda,
  grep("^situacao_trabalho_modelo", names(coef(modelo_turbulencia_renda)), value = TRUE),
  vcov. = vcov_modelo_renda,
  test = "F"
)

teste_renda_ciclo <- car::linearHypothesis(
  modelo_turbulencia_renda,
  grep("^ciclo_cuidado", names(coef(modelo_turbulencia_renda)), value = TRUE),
  vcov. = vcov_modelo_renda,
  test = "F"
)

teste_renda_rendimento <- car::linearHypothesis(
  modelo_turbulencia_renda,
  grep("^renda_modelo", names(coef(modelo_turbulencia_renda)), value = TRUE),
  vcov. = vcov_modelo_renda,
  test = "F"
)

extrair <- function(teste, nome) {
  linha <- nrow(teste)
  tibble(
    variavel = nome,
    F = round(teste$F[linha], 3),
    p = teste$`Pr(>F)`[linha],
    p_formatado = ifelse(
      teste$`Pr(>F)`[linha] < 0.001,
      "< 0,001",
      sub("\\.", ",", sprintf("%.4f", teste$`Pr(>F)`[linha]))
    )
  )
}

tabela_testes_renda <- bind_rows(
  extrair(teste_renda_grupo, "Nacionalidade e sexo"),
  extrair(teste_renda_idade, "Idade"),
  extrair(teste_renda_raca, "Raça/cor"),
  extrair(teste_renda_escolaridade, "Escolaridade"),
  extrair(teste_renda_trabalho, "Situação de trabalho"),
  extrair(teste_renda_ciclo, "Ciclo de cuidado"),
  extrair(teste_renda_rendimento, "Rendimento individual")
)

print(tabela_testes_renda, n = Inf, width = Inf)


# ============================================================
# GVIF DOS DOIS MODELOS
# ============================================================

gvif_principal <- car::vif(modelo_turbulencia_principal)
gvif_renda <- car::vif(modelo_turbulencia_renda)

cat("\n--- GVIF MODELO PRINCIPAL ---\n")
print(gvif_principal)

cat("\n--- GVIF MODELO COM RENDA ---\n")
print(gvif_renda)


# ============================================================
# DIAGNÓSTICOS DO MODELO PRINCIPAL
# ============================================================

par(mfrow = c(1, 2))

hist(
  residuals(modelo_turbulencia_principal),
  breaks = 15,
  main = "Distribuição dos resíduos",
  xlab = "Resíduos"
)

qqnorm(
  residuals(modelo_turbulencia_principal),
  main = "Gráfico quantil–quantil"
)

qqline(
  residuals(modelo_turbulencia_principal)
)

par(mfrow = c(1, 1))


# ============================================================
# CASOS POTENCIALMENTE INFLUENTES
# ============================================================

influencia <- data.frame(
  id_casal = base_modelo_principal$id_casal,
  residuo_padronizado = rstandard(modelo_turbulencia_principal),
  leverage = hatvalues(modelo_turbulencia_principal),
  cooks_distance = cooks.distance(modelo_turbulencia_principal)
)

summary(influencia$residuo_padronizado)
max(influencia$leverage)
max(influencia$cooks_distance)

which(abs(influencia$residuo_padronizado) > 3)
which(influencia$cooks_distance > 4/nrow(base_modelo_principal))

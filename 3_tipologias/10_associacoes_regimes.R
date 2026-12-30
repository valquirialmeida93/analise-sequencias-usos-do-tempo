# ============================================================
# TESE — USOS DO TEMPO
# Script 10: associações dos regimes semanais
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
  "purrr",
  "janitor",
  "openxlsx"
)

invisible(
  lapply(
    pacotes,
    library,
    character.only = TRUE
  )
)

base_regimes <- readRDS(
  "dados/base_regimes_semanais_final.rds"
)

dim(base_regimes)


base_regimes |>
  count(regime_semanal)

base_regimes |>
  count(grupo_nac_sexo)


base_socio <- readRDS(
  "dados/base_analitica_sociodemografica.rds"
)

dim(base_regimes)
dim(base_socio)

variaveis_associacao <- c(
  "grupo_nac_sexo",
  "situacao_trabalho",
  "ocupado",
  "escolaridade_agrupada",
  "renda_ord",
  "tem_filhos",
  "ciclo_cuidado",
  "faixa_idade"
)

setdiff(
  variaveis_associacao,
  names(base_regimes)
)

base_regimes <- base_regimes |>
  select(
    id_casal,
    id_pessoa,
    nacionalidade,
    sexo,
    grupo_nac_sexo,
    idade,
    faixa_idade,
    regime_semanal,
    everything()
  ) |>
  left_join(
    base_socio |>
      select(
        id_casal,
        id_pessoa,
        nacionalidade,
        sexo,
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
    by = c(
      "id_casal",
      "id_pessoa",
      "nacionalidade",
      "sexo"
    )
  )

dim(base_regimes)

base_regimes |>
  summarise(
    pessoas = n(),
    pessoas_distintas = n_distinct(id_pessoa),
    regimes_ausentes = sum(is.na(regime_semanal))
  )

setdiff(
  variaveis_associacao,
  names(base_regimes)
)

base_regimes |>
  summarise(
    across(
      all_of(variaveis_associacao),
      ~ sum(is.na(.x))
    )
  )

saveRDS(
  base_regimes,
  "dados/base_regimes_semanais_final_com_socio.rds"
)

# ============================================================
# 2. TESTES DE ASSOCIAÇÃO ENTRE REGIMES E CARACTERÍSTICAS
# ============================================================

set.seed(2026)

resultados_associacoes_regimes <- lapply(
  variaveis_associacao,
  function(var) {
    
    base_teste <- base_regimes |>
      filter(
        !is.na(.data[[var]]),
        !is.na(regime_semanal)
      )
    
    tabela_cruzada <- table(
      base_teste[[var]],
      base_teste$regime_semanal,
      useNA = "no"
    )
    
    teste <- fisher.test(
      tabela_cruzada,
      simulate.p.value = TRUE,
      B = 100000
    )
    
    tabela_contagem <- base_teste |>
      count(
        categoria = .data[[var]],
        regime_semanal,
        name = "n"
      ) |>
      group_by(categoria) |>
      mutate(
        total_categoria = sum(n),
        
        percentual_linha = round(
          100 * n / total_categoria,
          1
        )
      ) |>
      ungroup()
    
    list(
      variavel = var,
      tabela = tabela_contagem,
      tabela_cruzada = tabela_cruzada,
      p_valor = unname(teste$p.value)
    )
  }
)

names(resultados_associacoes_regimes) <-
  variaveis_associacao


# ============================================================
# 3. RESUMO DOS TESTES EXATOS DE FISHER
# ============================================================

rotulos_variaveis_associacao <- c(
  grupo_nac_sexo =
    "Nacionalidade e sexo",
  
  situacao_trabalho =
    "Situação de trabalho",
  
  ocupado =
    "Condição de ocupação",
  
  escolaridade_agrupada =
    "Escolaridade",
  
  renda_ord =
    "Renda individual",
  
  tem_filhos =
    "Presença de filhos",
  
  ciclo_cuidado =
    "Ciclo de cuidado",
  
  faixa_idade =
    "Faixa etária"
)

tabela_testes_regimes <- tibble(
  variavel = sapply(
    resultados_associacoes_regimes,
    function(x) x$variavel
  ),
  
  p_valor = sapply(
    resultados_associacoes_regimes,
    function(x) x$p_valor
  )
) |>
  mutate(
    descricao = recode(
      variavel,
      !!!rotulos_variaveis_associacao
    ),
    
    p_valor_formatado = case_when(
      p_valor < 0.001 ~ "< 0,001",
      
      TRUE ~ stringr::str_replace(
        sprintf("%.4f", p_valor),
        fixed("."),
        ","
      )
    ),
    
    interpretacao = case_when(
      p_valor < 0.001 ~ "Evidência de associação",
      p_valor < 0.01  ~ "Evidência de associação",
      p_valor < 0.05  ~ "Evidência de associação",
      TRUE            ~ "Sem evidência de associação a 5%"
    )
  ) |>
  select(
    variavel,
    descricao,
    p_valor,
    p_valor_formatado,
    interpretacao
  )

print(
  tabela_testes_regimes,
  n = Inf
)


# ============================================================
# 4. NACIONALIDADE E SEXO
# ============================================================

tabela_grupo_regime <-
  resultados_associacoes_regimes[["grupo_nac_sexo"]]$tabela

print(
  tabela_grupo_regime,
  n = Inf
)

tabela_grupo_regime |>
  group_by(categoria) |>
  summarise(
    total_pessoas = sum(n),
    soma_percentual = sum(percentual_linha),
    .groups = "drop"
  )


# ============================================================
# 5. VISUALIZAÇÃO DAS TABELAS COMPLETAS
# ============================================================

for (var in variaveis_associacao) {
  
  cat(
    "\n\n========================================\n"
  )
  
  cat(
    "VARIÁVEL:",
    rotulos_variaveis_associacao[[var]],
    "\n"
  )
  
  cat(
    "========================================\n"
  )
  
  print(
    resultados_associacoes_regimes[[var]]$tabela,
    n = Inf
  )
  
  cat(
    "\nP-valor de Fisher:",
    resultados_associacoes_regimes[[var]]$p_valor,
    "\n"
  )
}

# ============================================================
# 6. SALVAMENTO DOS RESULTADOS
# ============================================================

saveRDS(
  resultados_associacoes_regimes,
  "dados/resultados_associacoes_regimes.rds"
)

saveRDS(
  tabela_testes_regimes,
  "dados/tabela_testes_associacoes_regimes.rds"
)

file.exists(
  "dados/resultados_associacoes_regimes.rds"
)

file.exists(
  "dados/tabela_testes_associacoes_regimes.rds"
)


# ============================================================
# 7. MAGNITUDE DAS ASSOCIAÇÕES — V DE CRAMÉR
# ============================================================

calcular_v_cramer <- function(tabela) {
  
  teste_chi <- suppressWarnings(
    chisq.test(
      tabela,
      correct = FALSE
    )
  )
  
  n_total <- sum(tabela)
  numero_linhas <- nrow(tabela)
  numero_colunas <- ncol(tabela)
  
  denominador <- min(
    numero_linhas - 1,
    numero_colunas - 1
  )
  
  sqrt(
    unname(teste_chi$statistic) /
      (
        n_total *
          denominador
      )
  )
}

v_cramer_regimes <- sapply(
  resultados_associacoes_regimes,
  function(resultado) {
    
    calcular_v_cramer(
      resultado$tabela_cruzada
    )
  }
)

tabela_testes_regimes_final <- tabela_testes_regimes |>
  mutate(
    v_cramer = round(
      v_cramer_regimes[variavel],
      3
    ),
    
    magnitude = case_when(
      v_cramer < 0.10 ~ "Muito fraca",
      v_cramer < 0.20 ~ "Fraca",
      v_cramer < 0.30 ~ "Moderada",
      v_cramer < 0.50 ~ "Forte",
      TRUE ~ "Muito forte"
    ),
    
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
    descricao,
    p_valor_formatado,
    v_cramer,
    magnitude,
    interpretacao
  ) |>
  rename(
    `Variável` = descricao,
    `p-valor` = p_valor_formatado,
    `V de Cramér` = v_cramer,
    `Magnitude` = magnitude,
    `Interpretação` = interpretacao
  )

print(
  tabela_testes_regimes_final,
  n = Inf
)

saveRDS(
  tabela_testes_regimes_final,
  "dados/tabela_testes_associacoes_regimes_final.rds"
)


# ============================================================
# 8. CORREÇÃO PARA MÚLTIPLOS TESTES
# ============================================================

variaveis_inferencia_principal <- c(
  "grupo_nac_sexo",
  "situacao_trabalho",
  "escolaridade_agrupada",
  "renda_ord",
  "tem_filhos",
  "ciclo_cuidado",
  "faixa_idade"
)

tabela_testes_principal <- tabela_testes_regimes |>
  filter(
    variavel %in% variaveis_inferencia_principal
  ) |>
  mutate(
    p_ajustado_bh = p.adjust(
      p_valor,
      method = "BH"
    ),
    
    v_cramer = round(
      v_cramer_regimes[variavel],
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
        "Evidência de associação após correção",
      
      TRUE ~
        "Sem evidência após correção"
    )
  ) |>
  select(
    descricao,
    p_valor,
    p_valor_formatado,
    p_ajustado_bh,
    p_ajustado_formatado,
    v_cramer,
    resultado_ajustado
  ) |>
  arrange(p_ajustado_bh)

print(
  tabela_testes_principal,
  n = Inf
)

tabela_teste_ocupado <- tabela_testes_regimes |>
  filter(
    variavel == "ocupado"
  ) |>
  mutate(
    v_cramer = round(
      v_cramer_regimes[variavel],
      3
    )
  ) |>
  select(
    descricao,
    p_valor,
    v_cramer
  )

tabela_teste_ocupado

saveRDS(
  tabela_testes_principal,
  "dados/tabela_associacoes_regimes_corrigida.rds"
)

saveRDS(
  tabela_teste_ocupado,
  "dados/tabela_associacao_ocupacao_complementar.rds"
)

# ============================================================
# 9. PREPARAÇÃO DAS TABELAS OFICIAIS
# ============================================================

tabela_testes_excel <- tabela_testes_principal |>
  select(
    descricao,
    p_valor_formatado,
    p_ajustado_formatado,
    v_cramer,
    resultado_ajustado
  ) |>
  rename(
    `Variável` = descricao,
    `p-valor` = p_valor_formatado,
    `p-valor ajustado (BH)` = p_ajustado_formatado,
    `V de Cramér` = v_cramer,
    `Resultado após correção` = resultado_ajustado
  )

tabela_nacionalidade_sexo_excel <-
  resultados_associacoes_regimes[["grupo_nac_sexo"]]$tabela |>
  rename(
    `Nacionalidade e sexo` = categoria,
    `Regime semanal` = regime_semanal,
    `Número de pessoas` = n,
    `Total do grupo` = total_categoria,
    `Percentual no grupo` = percentual_linha
  )

tabela_situacao_trabalho_excel <-
  resultados_associacoes_regimes[["situacao_trabalho"]]$tabela |>
  rename(
    `Situação de trabalho` = categoria,
    `Regime semanal` = regime_semanal,
    `Número de pessoas` = n,
    `Total da categoria` = total_categoria,
    `Percentual na categoria` = percentual_linha
  )

tabela_ocupacao_excel <-
  resultados_associacoes_regimes[["ocupado"]]$tabela |>
  rename(
    `Condição de ocupação` = categoria,
    `Regime semanal` = regime_semanal,
    `Número de pessoas` = n,
    `Total da categoria` = total_categoria,
    `Percentual na categoria` = percentual_linha
  )


# ============================================================
# 10. EXPORTAÇÃO DO EXCEL OFICIAL
# ============================================================

arquivo_excel_associacoes <- paste0(
  "resultados/tabelas/",
  "tabela_associacoes_regimes_semanais.xlsx"
)

wb_associacoes <- openxlsx::createWorkbook()

openxlsx::addWorksheet(
  wb_associacoes,
  "Resumo dos testes",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_associacoes,
  "Nacionalidade e sexo",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_associacoes,
  "Situação de trabalho",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_associacoes,
  "Ocupação complementar",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_associacoes,
  "Notas",
  gridLines = FALSE
)

openxlsx::writeData(
  wb_associacoes,
  "Resumo dos testes",
  "Tabela — Associações entre características sociodemográficas e regimes semanais",
  startRow = 1
)

openxlsx::writeData(
  wb_associacoes,
  "Resumo dos testes",
  tabela_testes_excel,
  startRow = 3
)

openxlsx::writeData(
  wb_associacoes,
  "Nacionalidade e sexo",
  "Distribuição dos regimes semanais segundo nacionalidade e sexo",
  startRow = 1
)

openxlsx::writeData(
  wb_associacoes,
  "Nacionalidade e sexo",
  tabela_nacionalidade_sexo_excel,
  startRow = 3
)

openxlsx::writeData(
  wb_associacoes,
  "Situação de trabalho",
  "Distribuição dos regimes semanais segundo situação de trabalho",
  startRow = 1
)

openxlsx::writeData(
  wb_associacoes,
  "Situação de trabalho",
  tabela_situacao_trabalho_excel,
  startRow = 3
)

openxlsx::writeData(
  wb_associacoes,
  "Ocupação complementar",
  "Análise complementar segundo condição de ocupação",
  startRow = 1
)

openxlsx::writeData(
  wb_associacoes,
  "Ocupação complementar",
  tabela_ocupacao_excel,
  startRow = 3
)

notas_associacoes <- data.frame(
  Informação = c(
    "Teste utilizado",
    "Cálculo do p-valor",
    "Correção para múltiplos testes",
    "Medida de associação",
    "Variáveis principais associadas",
    "Condição de ocupação",
    "Unidade de análise",
    "Ressalva",
    "Fonte"
  ),
  
  Descrição = c(
    "Teste exato de Fisher",
    "Simulação de Monte Carlo com 100.000 repetições",
    "Procedimento de Benjamini–Hochberg",
    "V de Cramér",
    "Nacionalidade e sexo; situação de trabalho",
    paste0(
      "Apresentada como análise complementar, pois é parcialmente ",
      "redundante com a variável situação de trabalho"
    ),
    "Pessoa-semana",
    paste0(
      "Os testes são exploratórios, pois os integrantes dos casais ",
      "não constituem observações completamente independentes"
    ),
    "Elaboração própria com base nos diários de uso do tempo"
  )
)

openxlsx::writeData(
  wb_associacoes,
  "Notas",
  notas_associacoes,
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

tabelas_associacoes <- list(
  "Resumo dos testes" = tabela_testes_excel,
  "Nacionalidade e sexo" = tabela_nacionalidade_sexo_excel,
  "Situação de trabalho" = tabela_situacao_trabalho_excel,
  "Ocupação complementar" = tabela_ocupacao_excel
)

for (aba in names(tabelas_associacoes)) {
  
  openxlsx::addStyle(
    wb_associacoes,
    aba,
    estilo_titulo,
    rows = 1,
    cols = 1
  )
  
  openxlsx::addStyle(
    wb_associacoes,
    aba,
    estilo_cabecalho,
    rows = 3,
    cols = 1:ncol(tabelas_associacoes[[aba]]),
    gridExpand = TRUE
  )
  
  openxlsx::setColWidths(
    wb_associacoes,
    aba,
    cols = 1:ncol(tabelas_associacoes[[aba]]),
    widths = "auto"
  )
  
  openxlsx::freezePane(
    wb_associacoes,
    aba,
    firstActiveRow = 4
  )
}

openxlsx::setColWidths(
  wb_associacoes,
  "Notas",
  cols = 1,
  widths = 34
)

openxlsx::setColWidths(
  wb_associacoes,
  "Notas",
  cols = 2,
  widths = 85
)

openxlsx::saveWorkbook(
  wb_associacoes,
  arquivo_excel_associacoes,
  overwrite = TRUE
)

file.exists(arquivo_excel_associacoes)


############################################

levels(base_regimes$regime_semanal)

levels(base_regimes$escolaridade_agrupada)

levels(base_regimes$renda_ord)

levels(base_regimes$faixa_idade)

unique(base_regimes$tem_filhos)

levels(base_regimes$ciclo_cuidado)

colSums(
  is.na(
    base_regimes |>
      dplyr::select(
        regime_semanal,
        escolaridade_agrupada,
        renda_ord,
        faixa_idade,
        tem_filhos,
        ciclo_cuidado
      )
  )
)


# ============================================================
# TABELAS COMPLEMENTARES PARA O APÊNDICE F.3
# Regimes semanais segundo características sociodemográficas
# ============================================================

# Função para produzir tabela de contingência com n e %
gera_tabela_regime <- function(base, variavel) {
  
  base |>
    count(
      categoria = {{ variavel }},
      regime_semanal,
      name = "n"
    ) |>
    group_by(categoria) |>
    mutate(
      total_categoria = sum(n),
      percentual = 100 * n / total_categoria,
      `n (%)` = paste0(
        n,
        " (",
        formatC(
          percentual,
          format = "f",
          digits = 1,
          decimal.mark = ","
        ),
        ")"
      )
    ) |>
    ungroup() |>
    select(
      categoria,
      regime_semanal,
      `n (%)`
    ) |>
    pivot_wider(
      names_from = regime_semanal,
      values_from = `n (%)`
    )
}


# ------------------------------------------------------------
# F.3.1 Escolaridade
# ------------------------------------------------------------

tab_f3_escolaridade <- gera_tabela_regime(
  base_regimes,
  escolaridade_agrupada
)

tab_f3_escolaridade


# ------------------------------------------------------------
# F.3.2 Rendimento individual
# ------------------------------------------------------------

tab_f3_renda <- gera_tabela_regime(
  base_regimes,
  renda_ord
)

tab_f3_renda


# ------------------------------------------------------------
# F.3.3 Faixa etária
# ------------------------------------------------------------

tab_f3_idade <- gera_tabela_regime(
  base_regimes,
  faixa_idade
)

tab_f3_idade


# ------------------------------------------------------------
# F.3.4 Presença de filhos
# ------------------------------------------------------------

tab_f3_filhos <- gera_tabela_regime(
  base_regimes,
  factor(
    tem_filhos,
    levels = c("Sem filhos", "Com filhos")
  )
)

tab_f3_filhos


# ------------------------------------------------------------
# F.3.5 Ciclo de cuidado
# ------------------------------------------------------------

tab_f3_cuidado <- gera_tabela_regime(
  base_regimes,
  ciclo_cuidado
)

tab_f3_cuidado

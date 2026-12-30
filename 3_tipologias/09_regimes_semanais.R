# ============================================================
# TESE — USOS DO TEMPO
# Script 09: identificação dos regimes semanais
# ============================================================

rm(list = ls())

options(
  scipen = 999,
  dplyr.summarise.inform = FALSE
)

pacotes <- c(
  "dplyr",
  "tidyr",
  "TraMineR",
  "cluster",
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

cores_atividades <- readRDS(
  "dados/cores_atividades.rds"
)

dim(base)
dim(seq_semana)

# ============================================================
# 1. MATRIZ DE DISTÂNCIAS SEMANAIS — HAMMING
# ============================================================

dist_semana_hamming <- seqdist(
  seq_semana,
  method = "HAM",
  norm = "auto"
)

dist_semana_hamming_dist <- as.dist(
  dist_semana_hamming
)

class(dist_semana_hamming_dist)

attr(
  dist_semana_hamming_dist,
  "Size"
)

summary(
  as.vector(dist_semana_hamming_dist)
)

sum(
  is.na(
    as.vector(dist_semana_hamming_dist)
  )
)

saveRDS(
  dist_semana_hamming_dist,
  "dados/distancias_semanas_hamming.rds"
)

# ============================================================
# 2. TESTE DE DIFERENTES NÚMEROS DE REGIMES SEMANAIS — PAM
# ============================================================

set.seed(2026)

valores_k_semana <- 2:8

solucoes_pam_semana <- lapply(
  valores_k_semana,
  function(k) {
    
    cluster::pam(
      x = dist_semana_hamming_dist,
      k = k,
      diss = TRUE
    )
  }
)

names(solucoes_pam_semana) <- paste0(
  "k",
  valores_k_semana
)

# ============================================================
# 3. AVALIAÇÃO DAS SOLUÇÕES
# ============================================================

avaliacao_pam_semana <- tibble(
  k = valores_k_semana,
  
  silhouette_media = sapply(
    solucoes_pam_semana,
    function(modelo) {
      modelo$silinfo$avg.width
    }
  ),
  
  menor_cluster = sapply(
    solucoes_pam_semana,
    function(modelo) {
      min(
        table(modelo$clustering)
      )
    }
  ),
  
  maior_cluster = sapply(
    solucoes_pam_semana,
    function(modelo) {
      max(
        table(modelo$clustering)
      )
    }
  ),
  
  numero_clusters_menores_5 = sapply(
    solucoes_pam_semana,
    function(modelo) {
      sum(
        table(modelo$clustering) < 5
      )
    }
  ),
  
  numero_clusters_menores_10 = sapply(
    solucoes_pam_semana,
    function(modelo) {
      sum(
        table(modelo$clustering) < 10
      )
    }
  )
) |>
  mutate(
    silhouette_media = round(
      silhouette_media,
      3
    )
  )

avaliacao_pam_semana

# ============================================================
# 4. TAMANHO DOS CLUSTERS EM CADA SOLUÇÃO
# ============================================================

tamanhos_clusters_semana <- bind_rows(
  lapply(
    seq_along(solucoes_pam_semana),
    function(i) {
      
      frequencias <- table(
        solucoes_pam_semana[[i]]$clustering
      )
      
      tibble(
        k = valores_k_semana[i],
        cluster = as.integer(
          names(frequencias)
        ),
        n = as.integer(
          frequencias
        ),
        percentual = round(
          100 * n / sum(n),
          1
        )
      )
    }
  )
)

print(
  tamanhos_clusters_semana,
  n = Inf
)

saveRDS(
  solucoes_pam_semana,
  "dados/solucoes_pam_regimes_semanais.rds"
)

saveRDS(
  avaliacao_pam_semana,
  "dados/avaliacao_pam_regimes_semanais.rds"
)

saveRDS(
  tamanhos_clusters_semana,
  "dados/tamanhos_clusters_regimes_semanais.rds"
)

# ============================================================
# 5. SOLUÇÃO CANDIDATA COM DOIS REGIMES SEMANAIS
# ============================================================

pam_semana_k2 <- solucoes_pam_semana[["k2"]]

cluster_semana_k2 <- factor(
  pam_semana_k2$clustering,
  levels = 1:2,
  labels = c(
    "Cluster 1",
    "Cluster 2"
  )
)

table(cluster_semana_k2)

# ============================================================
# 5.1 INSERIR O REGIME SEMANAL NA BASE INDIVIDUAL
# ============================================================

base_regimes_semanais <- base |>
  mutate(
    cluster_semana_k2 = cluster_semana_k2
  )
dim(base_regimes_semanais)

base_regimes_semanais |>
  count(cluster_semana_k2)

base_regimes_semanais |>
  summarise(
    pessoas = n(),
    clusters_ausentes = sum(is.na(cluster_semana_k2))
  )

# ============================================================
# 5.2 DISTRIBUIÇÃO DOS REGIMES POR NACIONALIDADE E SEXO
# ============================================================

distribuicao_grupos_regimes <- base_regimes_semanais |>
  count(
    cluster_semana_k2,
    grupo_nac_sexo,
    name = "numero_de_pessoas"
  ) |>
  group_by(grupo_nac_sexo) |>
  mutate(
    percentual_no_grupo = round(
      100 * numero_de_pessoas / sum(numero_de_pessoas),
      1
    )
  ) |>
  ungroup()

print(
  distribuicao_grupos_regimes,
  n = Inf
)

distribuicao_grupos_regimes |>
  group_by(grupo_nac_sexo) |>
  summarise(
    total_pessoas = sum(numero_de_pessoas),
    soma_percentual = sum(percentual_no_grupo),
    .groups = "drop"
  )

# ============================================================
# 5.3 MEDÓIDES DOS REGIMES SEMANAIS
# ============================================================

indices_medoides_semana_k2 <- pam_semana_k2$id.med

medoides_semana_k2 <- base_regimes_semanais |>
  slice(indices_medoides_semana_k2) |>
  mutate(
    cluster = c(
      "Cluster 1",
      "Cluster 2"
    )
  ) |>
  select(
    cluster,
    id_casal,
    id_pessoa,
    grupo_nac_sexo,
    idade,
    faixa_idade,
    situacao_trabalho,
    tem_filhos,
    ciclo_cuidado
  )

medoides_semana_k2

# ============================================================
# 5.4 DURAÇÕES SEMANAIS SEGUNDO O REGIME
# ============================================================

duracoes_semanais <- readRDS(
  "dados/base_duracoes_semanais.rds"
)

dim(duracoes_semanais)

duracoes_regimes <- duracoes_semanais |>
  mutate(
    cluster_semana_k2 = cluster_semana_k2
  )
duracoes_regimes |>
  count(cluster_semana_k2)

# composição média dos regimes

composicao_regimes_k2 <- duracoes_regimes |>
  group_by(cluster_semana_k2) |>
  summarise(
    n_pessoas = n(),
    
    emprego = mean(
      horas_emprego
    ),
    
    domestico = mean(
      horas_domestico
    ),
    
    cuidado = mean(
      horas_cuidado
    ),
    
    educacao = mean(
      horas_educacao
    ),
    
    atividade_fisica = mean(
      horas_atividade_fisica
    ),
    
    lazer = mean(
      horas_lazer
    ),
    
    religiosidade = mean(
      horas_religiosidade
    ),
    
    sono = mean(
      horas_sono
    ),
    
    alimentacao = mean(
      horas_alimentacao
    ),
    
    deslocamento = mean(
      horas_deslocamento
    ),
    
    cuidados_pessoais = mean(
      horas_cuidados_pessoais
    ),
    
    outras = mean(
      horas_outras
    ),
    
    .groups = "drop"
  ) |>
  mutate(
    across(
      where(is.numeric),
      ~ round(.x, 2)
    )
  )

print(
  composicao_regimes_k2,
  n = Inf,
  width = Inf
)


composicao_regimes_k2 |>
  mutate(
    total_horas =
      emprego +
      domestico +
      cuidado +
      educacao +
      atividade_fisica +
      lazer +
      religiosidade +
      sono +
      alimentacao +
      deslocamento +
      cuidados_pessoais +
      outras
  ) |>
  select(
    cluster_semana_k2,
    n_pessoas,
    total_horas
  )


# ============================================================
# 5.5 GRÁFICO DIAGNÓSTICO DOS REGIMES
# ============================================================

cores_seq_semana <- unname(
  cores_atividades[
    attr(seq_semana, "labels")
  ]
)

cores_seq_semana

seqdplot(
  seq_semana,
  group = cluster_semana_k2,
  cpal = cores_seq_semana,
  border = NA,
  with.legend = "right",
  main = paste0(
    "Distribuição das atividades nos regimes semanais — ",
    "solução com dois grupos"
  ),
  xlab = "Intervalos de 30 minutos",
  ylab = "Proporção"
)

# ============================================================
# 5.6 QUALIDADE INTERNA DOS DOIS REGIMES
# ============================================================

silhueta_semana_k2 <- cluster::silhouette(
  pam_semana_k2$clustering,
  dist_semana_hamming_dist
)

silhueta_semana_k2_df <- as.data.frame(
  silhueta_semana_k2
) |>
  tibble::as_tibble() |>
  mutate(
    cluster = factor(
      cluster,
      levels = 1:2,
      labels = c(
        "Cluster 1",
        "Cluster 2"
      )
    ),
    
    id_casal =
      base_regimes_semanais$id_casal,
    
    id_pessoa =
      base_regimes_semanais$id_pessoa,
    
    grupo_nac_sexo =
      base_regimes_semanais$grupo_nac_sexo
  )

resumo_silhueta_semana_k2 <- silhueta_semana_k2_df |>
  group_by(cluster) |>
  summarise(
    n_pessoas = n(),
    
    silhueta_media =
      mean(sil_width),
    
    silhueta_mediana =
      median(sil_width),
    
    silhueta_minima =
      min(sil_width),
    
    silhueta_maxima =
      max(sil_width),
    
    pessoas_silhueta_negativa =
      sum(sil_width < 0),
    
    percentual_negativo =
      100 * mean(sil_width < 0),
    
    .groups = "drop"
  ) |>
  mutate(
    across(
      c(
        silhueta_media,
        silhueta_mediana,
        silhueta_minima,
        silhueta_maxima,
        percentual_negativo
      ),
      ~ round(.x, 3)
    )
  )

resumo_silhueta_semana_k2

saveRDS(
  base_regimes_semanais,
  "dados/base_regimes_semanais_k2.rds"
)

saveRDS(
  pam_semana_k2,
  "dados/pam_regimes_semanais_k2.rds"
)

saveRDS(
  composicao_regimes_k2,
  "dados/composicao_regimes_semanais_k2.rds"
)

saveRDS(
  resumo_silhueta_semana_k2,
  "dados/resumo_silhueta_regimes_semanais_k2.rds"
)

resumo_silhueta_semana_k2 |>
  select(
    cluster,
    n_pessoas,
    pessoas_silhueta_negativa,
    percentual_negativo
  )

casos_negativos_cluster2 <- silhueta_semana_k2_df |>
  filter(
    cluster == "Cluster 2",
    sil_width < 0
  ) |>
  select(
    id_casal,
    id_pessoa,
    grupo_nac_sexo,
    sil_width,
    neighbor
  ) |>
  arrange(sil_width)

print(
  casos_negativos_cluster2,
  n = Inf
)

silhueta_semana_k2_df |>
  filter(cluster == "Cluster 2") |>
  summarise(
    n = n(),
    abaixo_de_menos_0_10 = sum(sil_width < -0.10),
    entre_menos_0_10_e_0 = sum(
      sil_width >= -0.10 & sil_width < 0
    ),
    entre_0_e_0_05 = sum(
      sil_width >= 0 & sil_width < 0.05
    ),
    acima_de_0_05 = sum(sil_width >= 0.05)
  )

# ============================================================
# 6. SALVAMENTO DO DIAGNÓSTICO COM AS 336 ATIVIDADES
# ============================================================

saveRDS(
  distribuicao_grupos_regimes,
  "dados/diagnostico_regimes_336_distribuicao_grupos.rds"
)

saveRDS(
  composicao_regimes_k2,
  "dados/diagnostico_regimes_336_composicao.rds"
)

saveRDS(
  resumo_silhueta_semana_k2,
  "dados/diagnostico_regimes_336_silhueta.rds"
)

# ============================================================
# 7. CONSTRUÇÃO DAS SEQUÊNCIAS SEMANAIS DE TIPOS DE DIA
# ============================================================

base_dias_tipos <- readRDS(
  "dados/base_dias_com_tipos.rds"
)

dim(base_dias_tipos)

base_dias_tipos |>
  count(tipo_dia_cluster)

verificacao_sete_dias <- base_dias_tipos |>
  count(
    id_casal,
    id_pessoa,
    name = "numero_de_dias"
  )

verificacao_sete_dias |>
  count(numero_de_dias)

base_dias_tipos <- base_dias_tipos |>
  mutate(
    codigo_tipo_dia = case_when(
      tipo_dia_cluster ==
        "Dia centrado no emprego diurno" ~ 1L,
      
      tipo_dia_cluster ==
        "Dia de reprodução cotidiana e lazer" ~ 2L,
      
      tipo_dia_cluster ==
        "Dia de emprego ampliado ou deslocado" ~ 3L,
      
      tipo_dia_cluster ==
        "Dia de jornada noturna ou invertida" ~ 4L,
      
      TRUE ~ NA_integer_
    )
  )

base_dias_tipos |>
  count(
    tipo_dia_cluster,
    codigo_tipo_dia
  )

base_sequencias_tipos_semana <- base_dias_tipos |>
  select(
    id_casal,
    id_pessoa,
    nacionalidade,
    sexo,
    grupo_nac_sexo,
    idade,
    faixa_idade,
    ordem_dia,
    codigo_tipo_dia
  ) |>
  arrange(
    id_pessoa,
    ordem_dia
  ) |>
  pivot_wider(
    names_from = ordem_dia,
    values_from = codigo_tipo_dia,
    names_prefix = "t"
  ) |>
  rename(
    t_segunda = t1,
    t_terca = t2,
    t_quarta = t3,
    t_quinta = t4,
    t_sexta = t5,
    t_sabado = t6,
    t_domingo = t7
  )

dim(base_sequencias_tipos_semana)

base_sequencias_tipos_semana |>
  summarise(
    across(
      starts_with("t_"),
      ~ sum(is.na(.x))
    )
  )


# ============================================================
# 8. OBJETO DE SEQUÊNCIA SEMANAL DOS TIPOS DE DIA
# ============================================================

colunas_tipos_semana <- c(
  "t_segunda",
  "t_terca",
  "t_quarta",
  "t_quinta",
  "t_sexta",
  "t_sabado",
  "t_domingo"
)

dados_seq_tipos_semana <- as.data.frame(
  base_sequencias_tipos_semana[
    ,
    colunas_tipos_semana
  ]
)

rownames(dados_seq_tipos_semana) <-
  base_sequencias_tipos_semana$id_pessoa

codigos_tipos_dia <- 1:4

abreviacoes_tipos_dia <- c(
  "EMP",
  "REP",
  "AMP",
  "NOT"
)

rotulos_tipos_dia <- c(
  "Dia centrado no emprego diurno",
  "Dia de reprodução cotidiana e lazer",
  "Dia de emprego ampliado ou deslocado",
  "Dia de jornada noturna ou invertida"
)

seq_tipos_semana <- TraMineR::seqdef(
  dados_seq_tipos_semana,
  alphabet = codigos_tipos_dia,
  states = abreviacoes_tipos_dia,
  labels = rotulos_tipos_dia,
  xtstep = 1
)

dim(seq_tipos_semana)

summary(seq_tipos_semana)

attr(
  seq_tipos_semana,
  "alphabet"
)

attr(
  seq_tipos_semana,
  "labels"
)


# ============================================================
# 9. DISTÂNCIA ENTRE AS SEQUÊNCIAS DE TIPOS DE DIA
# ============================================================

dist_tipos_semana <- TraMineR::seqdist(
  seq_tipos_semana,
  method = "HAM",
  norm = "auto"
)

dist_tipos_semana_dist <- as.dist(
  dist_tipos_semana
)

class(dist_tipos_semana_dist)

attr(
  dist_tipos_semana_dist,
  "Size"
)

summary(
  as.vector(
    dist_tipos_semana_dist
  )
)

sum(
  is.na(
    as.vector(
      dist_tipos_semana_dist
    )
  )
)
saveRDS(
  seq_tipos_semana,
  "dados/seq_tipos_dia_semana.rds"
)

saveRDS(
  dist_tipos_semana_dist,
  "dados/distancias_tipos_dia_semana_hamming.rds"
)

saveRDS(
  base_sequencias_tipos_semana,
  "dados/base_sequencias_tipos_dia_semana.rds"
)

# ============================================================
# 10. TESTE DOS REGIMES BASEADOS NOS SETE TIPOS DE DIA
# ============================================================

set.seed(2026)

valores_k_tipos_semana <- 2:8

solucoes_pam_tipos_semana <- lapply(
  valores_k_tipos_semana,
  function(k) {
    cluster::pam(
      x = dist_tipos_semana_dist,
      k = k,
      diss = TRUE
    )
  }
)

names(solucoes_pam_tipos_semana) <- paste0(
  "k",
  valores_k_tipos_semana
)

# ============================================================
# 11. AVALIAÇÃO DAS SOLUÇÕES
# ============================================================

avaliacao_pam_tipos_semana <- tibble(
  k = valores_k_tipos_semana,
  
  silhouette_media = sapply(
    solucoes_pam_tipos_semana,
    function(modelo) {
      modelo$silinfo$avg.width
    }
  ),
  
  menor_cluster = sapply(
    solucoes_pam_tipos_semana,
    function(modelo) {
      min(table(modelo$clustering))
    }
  ),
  
  maior_cluster = sapply(
    solucoes_pam_tipos_semana,
    function(modelo) {
      max(table(modelo$clustering))
    }
  ),
  
  numero_clusters_menores_5 = sapply(
    solucoes_pam_tipos_semana,
    function(modelo) {
      sum(table(modelo$clustering) < 5)
    }
  ),
  
  numero_clusters_menores_10 = sapply(
    solucoes_pam_tipos_semana,
    function(modelo) {
      sum(table(modelo$clustering) < 10)
    }
  )
) |>
  mutate(
    silhouette_media = round(
      silhouette_media,
      3
    )
  )

avaliacao_pam_tipos_semana

# ============================================================
# 12. TAMANHO DOS CLUSTERS
# ============================================================

tamanhos_clusters_tipos_semana <- bind_rows(
  lapply(
    seq_along(solucoes_pam_tipos_semana),
    function(i) {
      
      frequencias <- table(
        solucoes_pam_tipos_semana[[i]]$clustering
      )
      
      tibble(
        k = valores_k_tipos_semana[i],
        cluster = as.integer(
          names(frequencias)
        ),
        n = as.integer(
          frequencias
        ),
        percentual = round(
          100 * n / sum(n),
          1
        )
      )
    }
  )
)

print(
  tamanhos_clusters_tipos_semana,
  n = Inf
)

saveRDS(
  solucoes_pam_tipos_semana,
  "dados/solucoes_pam_regimes_tipos_dia.rds"
)

saveRDS(
  avaliacao_pam_tipos_semana,
  "dados/avaliacao_pam_regimes_tipos_dia.rds"
)

saveRDS(
  tamanhos_clusters_tipos_semana,
  "dados/tamanhos_clusters_regimes_tipos_dia.rds"
)

# ============================================================
# 13. SOLUÇÕES CANDIDATAS: K = 3 E K = 4
# ============================================================

pam_tipos_semana_k3 <- solucoes_pam_tipos_semana[["k3"]]
pam_tipos_semana_k4 <- solucoes_pam_tipos_semana[["k4"]]

cluster_tipos_semana_k3 <- factor(
  pam_tipos_semana_k3$clustering,
  levels = 1:3,
  labels = paste0("Cluster ", 1:3)
)

cluster_tipos_semana_k4 <- factor(
  pam_tipos_semana_k4$clustering,
  levels = 1:4,
  labels = paste0("Cluster ", 1:4)
)

table(cluster_tipos_semana_k3)

table(cluster_tipos_semana_k4)

base_regimes_tipos <- base_sequencias_tipos_semana |>
  mutate(
    cluster_k3 = cluster_tipos_semana_k3,
    cluster_k4 = cluster_tipos_semana_k4
  )

# nacionalidade e sexo

distribuicao_regimes_k3 <- base_regimes_tipos |>
  count(
    cluster_k3,
    grupo_nac_sexo,
    name = "numero_de_pessoas"
  ) |>
  group_by(grupo_nac_sexo) |>
  mutate(
    percentual_no_grupo = round(
      100 * numero_de_pessoas / sum(numero_de_pessoas),
      1
    )
  ) |>
  ungroup()

print(
  distribuicao_regimes_k3,
  n = Inf
)

distribuicao_regimes_k4 <- base_regimes_tipos |>
  count(
    cluster_k4,
    grupo_nac_sexo,
    name = "numero_de_pessoas"
  ) |>
  group_by(grupo_nac_sexo) |>
  mutate(
    percentual_no_grupo = round(
      100 * numero_de_pessoas / sum(numero_de_pessoas),
      1
    )
  ) |>
  ungroup()

print(
  distribuicao_regimes_k4,
  n = Inf
)

# sequencias medóides

indices_medoides_k3 <- pam_tipos_semana_k3$id.med
indices_medoides_k4 <- pam_tipos_semana_k4$id.med

medoides_regimes_k3 <- base_regimes_tipos |>
  slice(indices_medoides_k3) |>
  mutate(
    cluster = paste0(
      "Cluster ",
      seq_along(indices_medoides_k3)
    )
  ) |>
  select(
    cluster,
    id_casal,
    id_pessoa,
    grupo_nac_sexo,
    t_segunda,
    t_terca,
    t_quarta,
    t_quinta,
    t_sexta,
    t_sabado,
    t_domingo
  )

medoides_regimes_k4 <- base_regimes_tipos |>
  slice(indices_medoides_k4) |>
  mutate(
    cluster = paste0(
      "Cluster ",
      seq_along(indices_medoides_k4)
    )
  ) |>
  select(
    cluster,
    id_casal,
    id_pessoa,
    grupo_nac_sexo,
    t_segunda,
    t_terca,
    t_quarta,
    t_quinta,
    t_sexta,
    t_sabado,
    t_domingo
  )

medoides_regimes_k3
medoides_regimes_k4


# GRÁFICOS DIAGNÓSTICOS

cores_tipos_dia <- c(
  "Dia centrado no emprego diurno" =
    "#0072B2",
  
  "Dia de reprodução cotidiana e lazer" =
    "#F0E442",
  
  "Dia de emprego ampliado ou deslocado" =
    "#8B1E3F",
  
  "Dia de jornada noturna ou invertida" =
    "#1B1B3A"
)

cores_seq_tipos <- unname(
  cores_tipos_dia[
    attr(seq_tipos_semana, "labels")
  ]
)

# K = 3

seqiplot(
  seq_tipos_semana,
  group = cluster_tipos_semana_k3,
  sortv = "from.start",
  cpal = cores_seq_tipos,
  border = "white",
  with.legend = "right",
  main = paste0(
    "Sequências semanais de tipos de dia — ",
    "solução com três regimes"
  ),
  xlab = "Dias da semana",
  ylab = "Participantes"
)

# K = 4

seqiplot(
  seq_tipos_semana,
  group = cluster_tipos_semana_k4,
  sortv = "from.start",
  cpal = cores_seq_tipos,
  border = "white",
  with.legend = "right",
  main = paste0(
    "Sequências semanais de tipos de dia — ",
    "solução com quatro regimes"
  ),
  xlab = "Dias da semana",
  ylab = "Participantes"
)


casos_cluster_pequeno_k4 <- base_regimes_tipos |>
  filter(cluster_k4 == "Cluster 4") |>
  select(
    id_casal,
    id_pessoa,
    nacionalidade,
    sexo,
    grupo_nac_sexo,
    idade,
    faixa_idade,
    t_segunda,
    t_terca,
    t_quarta,
    t_quinta,
    t_sexta,
    t_sabado,
    t_domingo
  )

print(
  casos_cluster_pequeno_k4,
  n = Inf,
  width = Inf
)

# ============================================================
# 14. QUALIDADE INTERNA DA SOLUÇÃO COM TRÊS REGIMES
# ============================================================

silhueta_regimes_k3 <- cluster::silhouette(
  pam_tipos_semana_k3$clustering,
  dist_tipos_semana_dist
)

silhueta_regimes_k3_df <- as.data.frame(
  silhueta_regimes_k3
) |>
  tibble::as_tibble() |>
  mutate(
    cluster = factor(
      cluster,
      levels = 1:3,
      labels = paste0("Cluster ", 1:3)
    ),
    id_casal = base_regimes_tipos$id_casal,
    id_pessoa = base_regimes_tipos$id_pessoa,
    grupo_nac_sexo = base_regimes_tipos$grupo_nac_sexo
  )

resumo_silhueta_regimes_k3 <- silhueta_regimes_k3_df |>
  group_by(cluster) |>
  summarise(
    n_pessoas = n(),
    silhueta_media = mean(sil_width),
    silhueta_mediana = median(sil_width),
    silhueta_minima = min(sil_width),
    silhueta_maxima = max(sil_width),
    pessoas_silhueta_negativa = sum(sil_width < 0),
    percentual_negativo = 100 * mean(sil_width < 0),
    .groups = "drop"
  ) |>
  mutate(
    across(
      c(
        silhueta_media,
        silhueta_mediana,
        silhueta_minima,
        silhueta_maxima,
        percentual_negativo
      ),
      ~ round(.x, 3)
    )
  )

print(
  resumo_silhueta_regimes_k3,
  n = Inf,
  width = Inf
)

# ============================================================
# 15. COMPOSIÇÃO DOS REGIMES PELOS TIPOS DE DIA
# ============================================================

composicao_tipos_regimes_k3 <- base_regimes_tipos |>
  select(
    cluster_k3,
    all_of(colunas_tipos_semana)
  ) |>
  pivot_longer(
    cols = all_of(colunas_tipos_semana),
    names_to = "dia_semana",
    values_to = "codigo_tipo_dia"
  ) |>
  mutate(
    tipo_dia = factor(
      codigo_tipo_dia,
      levels = 1:4,
      labels = rotulos_tipos_dia
    )
  ) |>
  count(
    cluster_k3,
    tipo_dia,
    name = "numero_de_dias"
  ) |>
  group_by(cluster_k3) |>
  mutate(
    percentual_no_regime = round(
      100 * numero_de_dias / sum(numero_de_dias),
      1
    )
  ) |>
  ungroup()

print(
  composicao_tipos_regimes_k3,
  n = Inf
)


# ============================================================
# 16. MÉDIA DE DIAS DE CADA TIPO POR PESSOA E REGIME
# ============================================================

media_tipos_por_regime_k3 <- base_regimes_tipos |>
  select(
    id_casal,
    id_pessoa,
    cluster_k3,
    all_of(colunas_tipos_semana)
  ) |>
  pivot_longer(
    cols = all_of(colunas_tipos_semana),
    names_to = "dia_semana",
    values_to = "codigo_tipo_dia"
  ) |>
  count(
    id_casal,
    id_pessoa,
    cluster_k3,
    codigo_tipo_dia,
    name = "numero_de_dias"
  ) |>
  group_by(
    id_casal,
    id_pessoa,
    cluster_k3
  ) |>
  tidyr::complete(
    codigo_tipo_dia = 1:4,
    fill = list(
      numero_de_dias = 0
    )
  ) |>
  ungroup() |>
  group_by(
    cluster_k3,
    codigo_tipo_dia
  ) |>
  summarise(
    media_dias = mean(numero_de_dias),
    desvio_padrao = sd(numero_de_dias),
    mediana_dias = median(numero_de_dias),
    minimo = min(numero_de_dias),
    maximo = max(numero_de_dias),
    .groups = "drop"
  ) |>
  mutate(
    tipo_dia = factor(
      codigo_tipo_dia,
      levels = 1:4,
      labels = rotulos_tipos_dia
    ),
    across(
      c(
        media_dias,
        desvio_padrao,
        mediana_dias
      ),
      ~ round(.x, 2)
    )
  ) |>
  select(
    cluster_k3,
    tipo_dia,
    media_dias,
    desvio_padrao,
    mediana_dias,
    minimo,
    maximo
  )

print(
  media_tipos_por_regime_k3,
  n = Inf
)

media_tipos_por_regime_k3 |>
  count(cluster_k3)

media_tipos_por_regime_k3 |>
  group_by(cluster_k3) |>
  summarise(
    soma_media_dias = sum(media_dias),
    .groups = "drop"
  )


# ============================================================
# 17. CONSOLIDAÇÃO DA SOLUÇÃO FINAL COM TRÊS REGIMES
# ============================================================

nomes_regimes_semanais <- c(
  "Cluster 1" =
    "Regime de reprodução cotidiana e lazer",
  
  "Cluster 2" =
    "Regime centrado no emprego diurno",
  
  "Cluster 3" =
    "Regime de emprego ampliado ou temporalmente atípico"
)

base_regimes_final <- base_regimes_tipos |>
  mutate(
    regime_semanal = recode(
      as.character(cluster_k3),
      !!!nomes_regimes_semanais
    ),
    
    regime_semanal = factor(
      regime_semanal,
      levels = unname(nomes_regimes_semanais)
    )
  )

base_regimes_final |>
  count(regime_semanal)

# atualização

tabela_composicao_regimes <- media_tipos_por_regime_k3 |>
  mutate(
    regime_semanal = recode(
      as.character(cluster_k3),
      !!!nomes_regimes_semanais
    ),
    
    regime_semanal = factor(
      regime_semanal,
      levels = unname(nomes_regimes_semanais)
    )
  ) |>
  select(
    regime_semanal,
    tipo_dia,
    media_dias,
    desvio_padrao,
    mediana_dias,
    minimo,
    maximo
  ) |>
  rename(
    `Regime semanal` = regime_semanal,
    `Tipo de dia` = tipo_dia,
    `Média de dias` = media_dias,
    `Desvio-padrão` = desvio_padrao,
    `Mediana` = mediana_dias,
    `Mínimo` = minimo,
    `Máximo` = maximo
  )

print(
  tabela_composicao_regimes,
  n = Inf
)

# ============================================================
# 18. FIGURA OFICIAL DOS REGIMES SEMANAIS
# ============================================================

dados_figura_regimes <- media_tipos_por_regime_k3 |>
  mutate(
    regime_semanal = recode(
      as.character(cluster_k3),
      !!!nomes_regimes_semanais
    ),
    
    regime_semanal = factor(
      regime_semanal,
      levels = unname(nomes_regimes_semanais)
    ),
    
    tipo_dia = factor(
      tipo_dia,
      levels = rotulos_tipos_dia
    )
  )

figura_regimes_semanais <- ggplot(
  dados_figura_regimes,
  aes(
    x = regime_semanal,
    y = media_dias,
    fill = tipo_dia
  )
) +
  geom_col(
    width = 0.7,
    color = "white",
    linewidth = 0.3
  ) +
  scale_fill_manual(
    values = cores_tipos_dia,
    drop = FALSE
  ) +
  scale_y_continuous(
    breaks = 0:7,
    limits = c(0, 7),
    expand = c(0, 0)
  ) +
  labs(
    title = "Composição dos regimes semanais segundo os tipos de dia",
    subtitle = "Número médio de dias de cada tipo por participante",
    x = NULL,
    y = "Número médio de dias na semana",
    fill = "Tipo de dia",
    caption = paste0(
      "Nota: regimes obtidos por Hamming Distance e PAM a partir ",
      "das sequências semanais dos tipos de dia. ",
      "Fonte: elaboração própria com base nos diários de uso do tempo."
    )
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 14
    ),
    plot.subtitle = element_text(
      size = 10.5
    ),
    axis.text.x = element_text(
      size = 10,
      face = "bold",
      margin = margin(t = 8),
      lineheight = 0.9
    ),
    legend.position = "bottom",
    legend.title = element_text(
      face = "bold"
    ),
    legend.text = element_text(
      size = 9
    ),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    plot.caption = element_text(
      hjust = 0,
      size = 8
    )
  ) +
  guides(
    fill = guide_legend(
      ncol = 2,
      byrow = TRUE
    )
  )

figura_regimes_semanais

ggsave(
  filename = "resultados/graficos/figura_regimes_semanais.png",
  plot = figura_regimes_semanais,
  width = 12,
  height = 8,
  units = "in",
  dpi = 300,
  bg = "white"
)

saveRDS(
  base_regimes_final,
  "dados/base_regimes_semanais_final.rds"
)

saveRDS(
  pam_tipos_semana_k3,
  "dados/pam_regimes_semanais_final.rds"
)

saveRDS(
  tabela_composicao_regimes,
  "resultados/tabelas/tabela_composicao_regimes_semanais.rds"
)


# ============================================================
# 19. DISTRIBUIÇÃO DOS REGIMES POR NACIONALIDADE E SEXO
# ============================================================

tabela_regimes_por_grupo <- base_regimes_final |>
  count(
    regime_semanal,
    grupo_nac_sexo,
    name = "numero_de_pessoas"
  ) |>
  group_by(grupo_nac_sexo) |>
  mutate(
    percentual_no_grupo = round(
      100 * numero_de_pessoas / sum(numero_de_pessoas),
      1
    )
  ) |>
  ungroup()

# ============================================================
# 20. DISTRIBUIÇÃO GERAL DOS REGIMES
# ============================================================

tabela_distribuicao_regimes <- base_regimes_final |>
  count(
    regime_semanal,
    name = "numero_de_pessoas"
  ) |>
  mutate(
    percentual_amostra = round(
      100 * numero_de_pessoas / sum(numero_de_pessoas),
      1
    )
  )

# ============================================================
# 21. DIAGNÓSTICO DA SOLUÇÃO FINAL
# ============================================================

tabela_diagnostico_regimes <- resumo_silhueta_regimes_k3 |>
  mutate(
    regime_semanal = recode(
      as.character(cluster),
      !!!nomes_regimes_semanais
    ),
    
    regime_semanal = factor(
      regime_semanal,
      levels = unname(nomes_regimes_semanais)
    )
  ) |>
  select(
    regime_semanal,
    n_pessoas,
    silhueta_media,
    silhueta_mediana,
    silhueta_minima,
    silhueta_maxima,
    pessoas_silhueta_negativa,
    percentual_negativo
  ) |>
  rename(
    `Regime semanal` = regime_semanal,
    `Número de pessoas` = n_pessoas,
    `Silhueta média` = silhueta_media,
    `Silhueta mediana` = silhueta_mediana,
    `Silhueta mínima` = silhueta_minima,
    `Silhueta máxima` = silhueta_maxima,
    `Pessoas com silhueta negativa` =
      pessoas_silhueta_negativa,
    `Percentual negativo` = percentual_negativo
  )

# ============================================================
# 22. EXPORTAÇÃO DO EXCEL OFICIAL
# ============================================================

arquivo_excel_regimes <- paste0(
  "resultados/tabelas/",
  "tabela_regimes_semanais.xlsx"
)

wb_regimes <- openxlsx::createWorkbook()

openxlsx::addWorksheet(
  wb_regimes,
  "Distribuição geral",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_regimes,
  "Composição dos regimes",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_regimes,
  "Nacionalidade e sexo",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_regimes,
  "Diagnóstico",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_regimes,
  "Notas",
  gridLines = FALSE
)

openxlsx::writeData(
  wb_regimes,
  "Distribuição geral",
  "Tabela — Distribuição dos regimes semanais",
  startRow = 1
)

openxlsx::writeData(
  wb_regimes,
  "Distribuição geral",
  tabela_distribuicao_regimes,
  startRow = 3
)

openxlsx::writeData(
  wb_regimes,
  "Composição dos regimes",
  paste0(
    "Tabela — Composição dos regimes semanais ",
    "segundo os tipos de dia"
  ),
  startRow = 1
)

openxlsx::writeData(
  wb_regimes,
  "Composição dos regimes",
  tabela_composicao_regimes,
  startRow = 3
)

openxlsx::writeData(
  wb_regimes,
  "Nacionalidade e sexo",
  paste0(
    "Tabela — Distribuição dos regimes semanais ",
    "segundo nacionalidade e sexo"
  ),
  startRow = 1
)

openxlsx::writeData(
  wb_regimes,
  "Nacionalidade e sexo",
  tabela_regimes_por_grupo,
  startRow = 3
)

openxlsx::writeData(
  wb_regimes,
  "Diagnóstico",
  "Diagnóstico da solução PAM com três regimes semanais",
  startRow = 1
)

openxlsx::writeData(
  wb_regimes,
  "Diagnóstico",
  tabela_diagnostico_regimes,
  startRow = 3
)

notas_regimes <- data.frame(
  Informação = c(
    "Unidade de análise",
    "Número de sequências",
    "Comprimento das sequências",
    "Estados",
    "Distância",
    "Agrupamento",
    "Solução selecionada",
    "Silhueta média global",
    "Critérios de seleção",
    "Fonte"
  ),
  
  Descrição = c(
    "Pessoa-semana",
    "120 participantes",
    "Sete posições, de segunda-feira a domingo",
    "Quatro tipos de dia previamente identificados",
    "Hamming Distance",
    "Partitioning Around Medoids — PAM",
    "Três regimes semanais",
    "0,643",
    paste0(
      "Largura média da silhueta, tamanho dos grupos, ",
      "qualidade interna, medóides e interpretação substantiva"
    ),
    "Elaboração própria a partir dos diários de uso do tempo"
  )
)

openxlsx::writeData(
  wb_regimes,
  "Notas",
  notas_regimes,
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

abas_regimes <- c(
  "Distribuição geral",
  "Composição dos regimes",
  "Nacionalidade e sexo",
  "Diagnóstico"
)

tabelas_regimes <- list(
  "Distribuição geral" =
    tabela_distribuicao_regimes,
  
  "Composição dos regimes" =
    tabela_composicao_regimes,
  
  "Nacionalidade e sexo" =
    tabela_regimes_por_grupo,
  
  "Diagnóstico" =
    tabela_diagnostico_regimes
)

for (aba in abas_regimes) {
  
  openxlsx::addStyle(
    wb_regimes,
    aba,
    estilo_titulo,
    rows = 1,
    cols = 1
  )
  
  openxlsx::addStyle(
    wb_regimes,
    aba,
    estilo_cabecalho,
    rows = 3,
    cols = 1:ncol(tabelas_regimes[[aba]]),
    gridExpand = TRUE
  )
  
  openxlsx::setColWidths(
    wb_regimes,
    aba,
    cols = 1:ncol(tabelas_regimes[[aba]]),
    widths = "auto"
  )
  
  openxlsx::freezePane(
    wb_regimes,
    aba,
    firstActiveRow = 4
  )
}

openxlsx::setColWidths(
  wb_regimes,
  "Notas",
  cols = 1,
  widths = 34
)

openxlsx::setColWidths(
  wb_regimes,
  "Notas",
  cols = 2,
  widths = 80
)

openxlsx::saveWorkbook(
  wb_regimes,
  arquivo_excel_regimes,
  overwrite = TRUE
)

file.exists(arquivo_excel_regimes)

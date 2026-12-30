# ============================================================
# TESE — USOS DO TEMPO
# Script 08: identificação dos tipos de dia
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

base_dias <- readRDS(
  "dados/base_dias.rds"
)

seq_dia <- readRDS(
  "dados/seq_dia.rds"
)

cores_atividades <- readRDS(
  "dados/cores_atividades.rds"
)

dim(base_dias)
dim(seq_dia)

# ============================================================
# 1. MATRIZ DE DISTÂNCIAS ENTRE AS SEQUÊNCIAS DIÁRIAS
# ============================================================

dist_dia_dhd <- seqdist(
  seq_dia,
  method = "DHD",
  norm = "auto"
)

class(dist_dia_dhd)

attr(
  dist_dia_dhd,
  "Size"
)

summary(
  as.vector(dist_dia_dhd)
)


# Converter a matriz completa para objeto de dissimilaridades

dist_dia_dhd_dist <- as.dist(
  dist_dia_dhd
)
class(dist_dia_dhd_dist)

attr(
  dist_dia_dhd_dist,
  "Size"
)

summary(
  as.vector(dist_dia_dhd_dist)
)

sum(
  is.na(
    as.vector(dist_dia_dhd_dist)
  )
)


sum(
  is.na(
    as.vector(dist_dia_dhd)
  )
)

saveRDS(
  dist_dia_dhd_dist,
  "dados/distancias_dias_dhd.rds"
)

attr(dist_dia_dhd_dist, "Size")


# ============================================================
# 2. TESTE DE DIFERENTES NÚMEROS DE CLUSTERS — PAM
# ============================================================

set.seed(2026)

valores_k <- 2:10

solucoes_pam_dia <- lapply(
  valores_k,
  function(k) {
    
    cluster::pam(
      x = dist_dia_dhd_dist,
      k = k,
      diss = TRUE
    )
  }
)

names(solucoes_pam_dia) <- paste0(
  "k",
  valores_k
)

# extrair largura média

avaliacao_pam_dia <- tibble(
  k = valores_k,
  
  silhouette_media = sapply(
    solucoes_pam_dia,
    function(modelo) {
      modelo$silinfo$avg.width
    }
  ),
  
  menor_cluster = sapply(
    solucoes_pam_dia,
    function(modelo) {
      min(table(modelo$clustering))
    }
  ),
  
  maior_cluster = sapply(
    solucoes_pam_dia,
    function(modelo) {
      max(table(modelo$clustering))
    }
  )
)

avaliacao_pam_dia <- avaliacao_pam_dia |>
  mutate(
    silhouette_media = round(
      silhouette_media,
      3
    )
  )

avaliacao_pam_dia

# conferir o tamanho de cada cluster

tamanhos_clusters_dia <- bind_rows(
  lapply(
    seq_along(solucoes_pam_dia),
    function(i) {
      
      tibble(
        k = valores_k[i],
        cluster = as.integer(
          names(
            table(
              solucoes_pam_dia[[i]]$clustering
            )
          )
        ),
        n = as.integer(
          table(
            solucoes_pam_dia[[i]]$clustering
          )
        )
      )
    }
  )
)

print(
  tamanhos_clusters_dia,
  n = Inf
)

saveRDS(
  solucoes_pam_dia,
  "dados/solucoes_pam_tipos_dia.rds"
)

saveRDS(
  avaliacao_pam_dia,
  "dados/avaliacao_pam_tipos_dia.rds"
)


# ============================================================
# 3. SOLUÇÕES CANDIDATAS: K = 3 E K = 4
# ============================================================

pam_dia_k3 <- solucoes_pam_dia[["k3"]]
pam_dia_k4 <- solucoes_pam_dia[["k4"]]

cluster_dia_k3 <- factor(
  pam_dia_k3$clustering,
  levels = 1:3,
  labels = paste0("Cluster ", 1:3)
)

cluster_dia_k4 <- factor(
  pam_dia_k4$clustering,
  levels = 1:4,
  labels = paste0("Cluster ", 1:4)
)

table(cluster_dia_k3)

table(cluster_dia_k4)

base_dias_clusters <- base_dias |>
  mutate(
    cluster_k3 = cluster_dia_k3,
    cluster_k4 = cluster_dia_k4
  )

# distribuição por dia da semana

distribuicao_dia_k3 <- base_dias_clusters |>
  count(
    cluster_k3,
    dia_semana
  ) |>
  group_by(cluster_k3) |>
  mutate(
    percentual = round(
      100 * n / sum(n),
      1
    )
  ) |>
  ungroup()

print(
  distribuicao_dia_k3,
  n = Inf
)

distribuicao_dia_k4 <- base_dias_clusters |>
  count(
    cluster_k4,
    dia_semana
  ) |>
  group_by(cluster_k4) |>
  mutate(
    percentual = round(
      100 * n / sum(n),
      1
    )
  ) |>
  ungroup()

print(
  distribuicao_dia_k4,
  n = Inf
)

# composição por nacionalidade e sexo

distribuicao_grupo_k3 <- base_dias_clusters |>
  count(
    cluster_k3,
    grupo_nac_sexo
  ) |>
  group_by(cluster_k3) |>
  mutate(
    percentual = round(
      100 * n / sum(n),
      1
    )
  ) |>
  ungroup()

print(
  distribuicao_grupo_k3,
  n = Inf
)

distribuicao_grupo_k4 <- base_dias_clusters |>
  count(
    cluster_k4,
    grupo_nac_sexo
  ) |>
  group_by(cluster_k4) |>
  mutate(
    percentual = round(
      100 * n / sum(n),
      1
    )
  ) |>
  ungroup()

print(
  distribuicao_grupo_k4,
  n = Inf
)

# gráficos diagnósticos da k = 3

cores_atividades <- readRDS(
  "dados/cores_atividades.rds"
)

cores_seq <- unname(
  cores_atividades[
    attr(seq_dia, "labels")
  ]
)

seqdplot(
  seq_dia,
  group = cluster_dia_k3,
  cpal = cores_seq,
  border = NA,
  with.legend = "right",
  main = "Distribuição das atividades nos clusters diários — solução com 3 grupos",
  xlab = "Intervalos de 30 minutos",
  ylab = "Proporção"
)

# gráficos diagnósticos da k = 4

seqdplot(
  seq_dia,
  group = cluster_dia_k4,
  cpal = cores_seq,
  border = NA,
  with.legend = "right",
  main = "Distribuição das atividades nos clusters diários — solução com 4 grupos",
  xlab = "Intervalos de 30 minutos",
  ylab = "Proporção"
)

# ============================================================
# 4. INSPEÇÃO SUBSTANTIVA DO CLUSTER 4
# ============================================================

casos_cluster4 <- base_dias_clusters |>
  filter(cluster_k4 == "Cluster 4") |>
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
  ) |>
  arrange(
    grupo_nac_sexo,
    id_pessoa,
    ordem_dia
  )

print(
  casos_cluster4,
  n = Inf
)

casos_cluster4 |>
  summarise(
    numero_de_dias = n(),
    numero_de_pessoas = n_distinct(id_pessoa),
    numero_de_casais = n_distinct(id_casal)
  )

frequencia_pessoas_cluster4 <- casos_cluster4 |>
  count(
    id_casal,
    id_pessoa,
    grupo_nac_sexo,
    sort = TRUE,
    name = "numero_de_dias"
  )

print(
  frequencia_pessoas_cluster4,
  n = Inf
)

casos_cluster4 |>
  count(
    dia_semana,
    ordem_dia
  ) |>
  arrange(ordem_dia)

# Identificar os medóides das soluções

indices_medoides_k3 <- pam_dia_k3$id.med
indices_medoides_k4 <- pam_dia_k4$id.med

medoides_k3 <- base_dias_clusters |>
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
    dia_semana,
    ordem_dia,
    tipo_dia
  )

medoides_k4 <- base_dias_clusters |>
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
    dia_semana,
    ordem_dia,
    tipo_dia
  )

medoides_k3
medoides_k4

# composição média do tempo em cada cluster

duracoes_dia <- readRDS(
  "dados/base_duracoes_diarias.rds"
)

duracoes_dia_clusters <- duracoes_dia |>
  mutate(
    cluster_k3 = cluster_dia_k3,
    cluster_k4 = cluster_dia_k4
  )

composicao_clusters_k4 <- duracoes_dia_clusters |>
  group_by(cluster_k4) |>
  summarise(
    n_dias = n(),
    emprego = mean(horas_emprego),
    domestico = mean(horas_domestico),
    cuidado = mean(horas_cuidado),
    educacao = mean(horas_educacao),
    atividade_fisica = mean(horas_atividade_fisica),
    lazer = mean(horas_lazer),
    religiosidade = mean(horas_religiosidade),
    sono = mean(horas_sono),
    alimentacao = mean(horas_alimentacao),
    deslocamento = mean(horas_deslocamento),
    cuidados_pessoais = mean(horas_cuidados_pessoais),
    outras = mean(horas_outras),
    .groups = "drop"
  ) |>
  mutate(
    across(
      where(is.numeric),
      ~ round(.x, 2)
    )
  )

composicao_clusters_k4


# ============================================================
# 5. QUALIDADE INTERNA DA SOLUÇÃO COM QUATRO CLUSTERS
# ============================================================

silhueta_k4 <- cluster::silhouette(
  pam_dia_k4$clustering,
  dist_dia_dhd_dist
)

silhueta_k4_df <- as.data.frame(
  silhueta_k4
) |>
  mutate(
    cluster = factor(
      cluster,
      levels = 1:4,
      labels = paste0("Cluster ", 1:4)
    ),
    id_pessoa = base_dias_clusters$id_pessoa,
    id_casal = base_dias_clusters$id_casal,
    dia_semana = base_dias_clusters$dia_semana,
    grupo_nac_sexo = base_dias_clusters$grupo_nac_sexo
  )

resumo_silhueta_k4 <- silhueta_k4_df |>
  group_by(cluster) |>
  summarise(
    n_dias = n(),
    silhueta_media = mean(sil_width),
    silhueta_mediana = median(sil_width),
    silhueta_minima = min(sil_width),
    silhueta_maxima = max(sil_width),
    dias_silhueta_negativa = sum(sil_width < 0),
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

resumo_silhueta_k4

silhueta_cluster4 <- silhueta_k4_df |>
  filter(cluster == "Cluster 4") |>
  select(
    id_casal,
    id_pessoa,
    grupo_nac_sexo,
    dia_semana,
    sil_width,
    neighbor
  ) |>
  arrange(sil_width)


print(
  composicao_clusters_k4,
  n = Inf,
  width = Inf
)

indices_cluster4 <- which(
  cluster_dia_k4 == "Cluster 4"
)

seqiplot(
  seq_dia[indices_cluster4, ],
  cpal = cores_seq,
  border = NA,
  with.legend = "right",
  main = paste0(
    "Sequências individuais do Cluster 4 — ",
    "solução com quatro tipos de dia"
  ),
  xlab = "Intervalos de 30 minutos",
  ylab = "Dias"
)

silhueta_cluster4 <- silhueta_cluster4 |>
  tibble::as_tibble()

print(
  silhueta_cluster4,
  n = Inf,
  width = Inf
)


# ============================================================
# 6. ABRANGÊNCIA DOS QUATRO TIPOS DE DIA
# ============================================================

abrangencia_clusters_k4 <- base_dias_clusters |>
  group_by(cluster_k4) |>
  summarise(
    numero_de_dias = n(),
    numero_de_pessoas = n_distinct(id_pessoa),
    numero_de_casais = n_distinct(id_casal),
    media_dias_por_pessoa = numero_de_dias / numero_de_pessoas,
    .groups = "drop"
  ) |>
  mutate(
    media_dias_por_pessoa = round(
      media_dias_por_pessoa,
      2
    )
  )

abrangencia_clusters_k4

frequencia_individual_clusters_k4 <- base_dias_clusters |>
  count(
    cluster_k4,
    id_casal,
    id_pessoa,
    grupo_nac_sexo,
    name = "numero_de_dias"
  ) |>
  arrange(
    cluster_k4,
    desc(numero_de_dias)
  )

print(
  frequencia_individual_clusters_k4,
  n = Inf
)


# ============================================================
# 7. CONSOLIDAÇÃO DA SOLUÇÃO FINAL COM QUATRO TIPOS DE DIA
# ============================================================

nomes_tipos_dia <- c(
  "1" = "Dia centrado no emprego diurno",
  "2" = "Dia de reprodução cotidiana e lazer",
  "3" = "Dia de emprego ampliado ou deslocado",
  "4" = "Dia de jornada noturna ou invertida"
)

base_dias_clusters <- base_dias_clusters |>
  mutate(
    tipo_dia_cluster = recode(
      as.character(pam_dia_k4$clustering),
      !!!nomes_tipos_dia
    ),
    
    tipo_dia_cluster = factor(
      tipo_dia_cluster,
      levels = unname(nomes_tipos_dia)
    )
  )

base_dias_clusters |>
  count(tipo_dia_cluster)

# ============================================================
# 8. TABELA-SÍNTESE DOS TIPOS DE DIA
# ============================================================

tabela_sintese_tipos_dia <- composicao_clusters_k4 |>
  mutate(
    tipo_dia = factor(
      nomes_tipos_dia[as.character(1:4)],
      levels = unname(nomes_tipos_dia)
    ),
    
    percentual_dias = round(
      100 * n_dias / sum(n_dias),
      1
    )
  ) |>
  select(
    tipo_dia,
    n_dias,
    percentual_dias,
    emprego,
    domestico,
    cuidado,
    educacao,
    atividade_fisica,
    lazer,
    religiosidade,
    sono,
    alimentacao,
    deslocamento,
    cuidados_pessoais,
    outras
  ) |>
  rename(
    `Tipo de dia` = tipo_dia,
    `Número de dias` = n_dias,
    `Percentual dos dias` = percentual_dias,
    `Emprego` = emprego,
    `Trabalho doméstico` = domestico,
    `Cuidado` = cuidado,
    `Educação` = educacao,
    `Atividade física` = atividade_fisica,
    `Lazer` = lazer,
    `Religiosidade` = religiosidade,
    `Sono` = sono,
    `Alimentação` = alimentacao,
    `Deslocamento` = deslocamento,
    `Cuidados pessoais, saúde ou descanso` = cuidados_pessoais,
    `Outras` = outras
  )

tabela_sintese_tipos_dia

saveRDS(
  base_dias_clusters,
  "dados/base_dias_com_tipos.rds"
)

saveRDS(
  pam_dia_k4,
  "dados/pam_tipos_dia_final.rds"
)

saveRDS(
  tabela_sintese_tipos_dia,
  "resultados/tabelas/tabela_sintese_tipos_dia.rds"
)

# ============================================================
# 9. BASE LONGA PARA A FIGURA OFICIAL DOS TIPOS DE DIA
# ============================================================

colunas_dia <- paste0(
  "d",
  stringr::str_pad(
    1:48,
    width = 3,
    pad = "0"
  )
)

rotulos_atividades <- c(
  `1` = "Emprego ou busca por emprego",
  `2` = "Trabalho doméstico não remunerado",
  `3` = "Trabalho de cuidados não remunerado",
  `4` = "Educação ou qualificação",
  `5` = "Atividades físicas ou esportes",
  `6` = "Lazer ou socialização",
  `7` = "Religiosidade",
  `8` = "Sono",
  `9` = "Alimentação",
  `10` = "Deslocamentos em geral",
  `11` = "Cuidados pessoais, saúde ou descanso",
  `12` = "Outras"
)

base_tipos_dia_long <- base_dias_clusters |>
  select(
    id_pessoa,
    tipo_dia_cluster,
    all_of(colunas_dia)
  ) |>
  pivot_longer(
    cols = all_of(colunas_dia),
    names_to = "slot",
    values_to = "codigo"
  ) |>
  mutate(
    posicao_dia = as.integer(
      stringr::str_remove(slot, "d")
    ),
    
    atividade = recode(
      as.character(codigo),
      !!!rotulos_atividades
    ),
    
    atividade = factor(
      atividade,
      levels = unname(rotulos_atividades)
    )
  )

# ============================================================
# 10. DISTRIBUIÇÃO TEMPORAL DENTRO DOS TIPOS DE DIA
# ============================================================

distribuicao_tipos_dia <- base_tipos_dia_long |>
  count(
    tipo_dia_cluster,
    posicao_dia,
    atividade,
    name = "n"
  ) |>
  tidyr::complete(
    tipo_dia_cluster,
    posicao_dia = 1:48,
    atividade,
    fill = list(n = 0)
  ) |>
  group_by(
    tipo_dia_cluster,
    posicao_dia
  ) |>
  mutate(
    proporcao = n / sum(n)
  ) |>
  ungroup()

distribuicao_tipos_dia |>
  group_by(
    tipo_dia_cluster,
    posicao_dia
  ) |>
  summarise(
    soma = sum(proporcao),
    .groups = "drop"
  ) |>
  summarise(
    minimo = min(soma),
    maximo = max(soma)
  )

# ============================================================
# 11. FIGURA OFICIAL DOS QUATRO TIPOS DE DIA
# ============================================================

figura_tipos_dia <- ggplot(
  distribuicao_tipos_dia,
  aes(
    x = posicao_dia,
    y = proporcao,
    fill = atividade
  )
) +
  geom_area(
    position = "stack",
    color = "white",
    linewidth = 0.12
  ) +
  facet_wrap(
    ~ tipo_dia_cluster,
    ncol = 2
  ) +
  scale_fill_manual(
    values = cores_atividades,
    drop = FALSE
  ) +
  scale_x_continuous(
    breaks = c(
      1, 7, 13, 19, 25,
      31, 37, 43, 49
    ),
    labels = c(
      "0h", "3h", "6h", "9h", "12h",
      "15h", "18h", "21h", "24h"
    ),
    limits = c(1, 49),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    labels = function(x) {
      paste0(round(x * 100), "%")
    },
    expand = c(0, 0)
  ) +
  labs(
    title = "Tipos de dia segundo a organização temporal das atividades",
    subtitle = paste0(
      "Distribuição das atividades ao longo do dia; ",
      "solução PAM com quatro agrupamentos"
    ),
    x = "Horário do dia",
    y = "Proporção",
    fill = "Atividade",
    caption = paste0(
      "Nota: classificação obtida por Dynamic Hamming Distance e PAM. ",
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
    strip.text = element_text(
      face = "bold",
      size = 10.5,
      margin = margin(5, 0, 5, 0)
    ),
    legend.position = "bottom",
    legend.title = element_text(
      face = "bold"
    ),
    legend.text = element_text(
      size = 8.5
    ),
    legend.key.height = unit(
      0.45,
      "cm"
    ),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(
      linewidth = 0.25
    ),
    panel.grid.major.y = element_line(
      linewidth = 0.25
    ),
    plot.caption = element_text(
      hjust = 0,
      size = 8
    )
  ) +
  guides(
    fill = guide_legend(
      ncol = 3,
      byrow = TRUE
    )
  )

figura_tipos_dia

ggsave(
  filename = "resultados/graficos/figura_tipos_de_dia.png",
  plot = figura_tipos_dia,
  width = 14,
  height = 9,
  units = "in",
  dpi = 300,
  bg = "white"
)

saveRDS(
  distribuicao_tipos_dia,
  "dados/distribuicao_tipos_dia.rds"
)

saveRDS(
  figura_tipos_dia,
  "dados/figura_tipos_dia.rds"
)

# ============================================================
# 12. DISTRIBUIÇÃO DOS TIPOS POR NACIONALIDADE E SEXO
# ============================================================

tabela_tipos_por_grupo <- base_dias_clusters |>
  count(
    tipo_dia_cluster,
    grupo_nac_sexo,
    name = "numero_de_dias"
  ) |>
  group_by(grupo_nac_sexo) |>
  mutate(
    percentual_no_grupo = round(
      100 * numero_de_dias / sum(numero_de_dias),
      1
    )
  ) |>
  ungroup()

# ============================================================
# 13. DISTRIBUIÇÃO DOS TIPOS POR DIA DA SEMANA
# ============================================================

tabela_tipos_por_dia_semana <- base_dias_clusters |>
  count(
    tipo_dia_cluster,
    ordem_dia,
    dia_semana,
    name = "numero_de_dias"
  ) |>
  group_by(dia_semana) |>
  mutate(
    percentual_no_dia = round(
      100 * numero_de_dias / sum(numero_de_dias),
      1
    )
  ) |>
  ungroup() |>
  arrange(
    ordem_dia,
    tipo_dia_cluster
  )

# ============================================================
# 14. DIAGNÓSTICO DA SOLUÇÃO FINAL
# ============================================================

tabela_diagnostico_tipos <- resumo_silhueta_k4 |>
  left_join(
    abrangencia_clusters_k4,
    by = c("cluster" = "cluster_k4")
  ) |>
  mutate(
    tipo_dia = factor(
      nomes_tipos_dia[
        as.character(as.integer(cluster))
      ],
      levels = unname(nomes_tipos_dia)
    )
  ) |>
  select(
    tipo_dia,
    numero_de_dias,
    numero_de_pessoas,
    numero_de_casais,
    media_dias_por_pessoa,
    silhueta_media,
    silhueta_mediana,
    silhueta_minima,
    silhueta_maxima,
    dias_silhueta_negativa,
    percentual_negativo
  ) |>
  rename(
    `Tipo de dia` = tipo_dia,
    `Número de dias` = numero_de_dias,
    `Número de pessoas` = numero_de_pessoas,
    `Número de casais` = numero_de_casais,
    `Média de dias por pessoa` = media_dias_por_pessoa,
    `Silhueta média` = silhueta_media,
    `Silhueta mediana` = silhueta_mediana,
    `Silhueta mínima` = silhueta_minima,
    `Silhueta máxima` = silhueta_maxima,
    `Dias com silhueta negativa` = dias_silhueta_negativa,
    `Percentual negativo` = percentual_negativo
  )

# ============================================================
# 15. EXPORTAÇÃO DO EXCEL OFICIAL
# ============================================================

arquivo_excel_tipos <- paste0(
  "resultados/tabelas/",
  "tabela_tipos_de_dia.xlsx"
)

wb_tipos <- openxlsx::createWorkbook()

openxlsx::addWorksheet(
  wb_tipos,
  "Síntese dos tipos",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_tipos,
  "Nacionalidade e sexo",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_tipos,
  "Dias da semana",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_tipos,
  "Diagnóstico",
  gridLines = FALSE
)

openxlsx::addWorksheet(
  wb_tipos,
  "Notas",
  gridLines = FALSE
)

openxlsx::writeData(
  wb_tipos,
  "Síntese dos tipos",
  "Tabela — Caracterização dos tipos de dia",
  startRow = 1
)

openxlsx::writeData(
  wb_tipos,
  "Síntese dos tipos",
  tabela_sintese_tipos_dia,
  startRow = 3
)

openxlsx::writeData(
  wb_tipos,
  "Nacionalidade e sexo",
  "Distribuição dos tipos de dia segundo nacionalidade e sexo",
  startRow = 1
)

openxlsx::writeData(
  wb_tipos,
  "Nacionalidade e sexo",
  tabela_tipos_por_grupo,
  startRow = 3
)

openxlsx::writeData(
  wb_tipos,
  "Dias da semana",
  "Distribuição dos tipos de dia ao longo da semana",
  startRow = 1
)

openxlsx::writeData(
  wb_tipos,
  "Dias da semana",
  tabela_tipos_por_dia_semana,
  startRow = 3
)

openxlsx::writeData(
  wb_tipos,
  "Diagnóstico",
  "Diagnóstico da solução PAM com quatro tipos de dia",
  startRow = 1
)

openxlsx::writeData(
  wb_tipos,
  "Diagnóstico",
  tabela_diagnostico_tipos,
  startRow = 3
)

notas_tipos <- data.frame(
  Informação = c(
    "Unidade de análise",
    "Número de sequências",
    "Comprimento",
    "Distância",
    "Agrupamento",
    "Solução selecionada",
    "Critérios",
    "Ressalva sobre o quarto tipo",
    "Fonte"
  ),
  Descrição = c(
    "Dia-pessoa",
    "840 dias",
    "48 intervalos de 30 minutos",
    "Dynamic Hamming Distance",
    "Partitioning Around Medoids — PAM",
    "Quatro tipos de dia",
    paste0(
      "Largura média da silhueta, tamanho dos grupos, ",
      "coesão interna, medóides e interpretação substantiva"
    ),
    paste0(
      "O tipo de jornada noturna ou invertida reúne 21 dias ",
      "de quatro participantes e deve ser interpretado como ",
      "configuração minoritária"
    ),
    "Elaboração própria a partir dos diários de uso do tempo"
  )
)

openxlsx::writeData(
  wb_tipos,
  "Notas",
  notas_tipos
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

abas_tabelas <- c(
  "Síntese dos tipos",
  "Nacionalidade e sexo",
  "Dias da semana",
  "Diagnóstico"
)


openxlsx::setColWidths(
  wb_tipos,
  "Notas",
  cols = 1,
  widths = 34
)

openxlsx::setColWidths(
  wb_tipos,
  "Notas",
  cols = 2,
  widths = 80
)

openxlsx::addStyle(
  wb_tipos,
  "Síntese dos tipos",
  estilo_cabecalho,
  rows = 3,
  cols = 1:ncol(tabela_sintese_tipos_dia),
  gridExpand = TRUE
)

openxlsx::addStyle(
  wb_tipos,
  "Nacionalidade e sexo",
  estilo_cabecalho,
  rows = 3,
  cols = 1:ncol(tabela_tipos_por_grupo),
  gridExpand = TRUE
)

openxlsx::addStyle(
  wb_tipos,
  "Dias da semana",
  estilo_cabecalho,
  rows = 3,
  cols = 1:ncol(tabela_tipos_por_dia_semana),
  gridExpand = TRUE
)

openxlsx::addStyle(
  wb_tipos,
  "Diagnóstico",
  estilo_cabecalho,
  rows = 3,
  cols = 1:ncol(tabela_diagnostico_tipos),
  gridExpand = TRUE
)

for (aba in abas_tabelas) {
  openxlsx::addStyle(
    wb_tipos,
    aba,
    estilo_titulo,
    rows = 1,
    cols = 1
  )
  
  openxlsx::setColWidths(
    wb_tipos,
    aba,
    cols = 1:20,
    widths = "auto"
  )
  
  openxlsx::freezePane(
    wb_tipos,
    aba,
    firstActiveRow = 4
  )
}

openxlsx::saveWorkbook(
  wb_tipos,
  arquivo_excel_tipos,
  overwrite = TRUE
)

file.exists(arquivo_excel_tipos)

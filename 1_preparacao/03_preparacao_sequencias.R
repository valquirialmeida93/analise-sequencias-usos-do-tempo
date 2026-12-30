# ============================================================
# TESE — USOS DO TEMPO
# Script 03: preparação das sequências semanais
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
  "cluster"
)

pacotes_nao_instalados <- pacotes[
  !pacotes %in% rownames(installed.packages())
]

if (length(pacotes_nao_instalados) > 0) {
  install.packages(pacotes_nao_instalados)
}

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

dim(base)

# DEFININDO COLUNAS TEMPORAIS

colunas_seq <- paste0(
  "s",
  stringr::str_pad(
    1:336,
    width = 3,
    pad = "0"
  )
)

length(colunas_seq)

head(colunas_seq)
tail(colunas_seq)

sort(
  unique(
    unlist(
      base[colunas_seq],
      use.names = FALSE
    )
  )
)

# ============================================================
# 4. DEFINIÇÃO DO ALFABETO DAS ATIVIDADES
# ============================================================

codigos_atividades <- 1:12

abreviacoes_atividades <- c(
  "EMP",
  "DOM",
  "CUI",
  "EDU",
  "FIS",
  "LAZ",
  "REL",
  "SON",
  "ALI",
  "DES",
  "PES",
  "OUT"
)

rotulos_atividades <- c(
  "Emprego ou busca por emprego",
  "Trabalho doméstico não remunerado",
  "Trabalho de cuidados não remunerado",
  "Educação ou qualificação",
  "Atividades físicas ou esportes",
  "Lazer ou socialização",
  "Religiosidade",
  "Sono",
  "Alimentação",
  "Deslocamentos em geral",
  "Cuidados pessoais, saúde ou descanso",
  "Outras"
)

# ============================================================
# 5. CRIAÇÃO DO OBJETO DE SEQUÊNCIA SEMANAL
# ============================================================

dados_seq_semana <- as.data.frame(
  base[, colunas_seq]
)

rownames(dados_seq_semana) <- base$id_pessoa

seq_semana <- seqdef(
  dados_seq_semana,
  alphabet = codigos_atividades,
  states = abreviacoes_atividades,
  labels = rotulos_atividades,
  xtstep = 48
)

#CONFERENCIAS

seq_semana
summary(seq_semana)
dim(seq_semana)
attr(seq_semana, "alphabet")
attr(seq_semana, "labels")


saveRDS(
  seq_semana,
  "dados/seq_semana.rds"
)

# ============================================================
# 6. CRIAÇÃO DA BASE DE SEQUÊNCIAS DIÁRIAS
# ============================================================

nomes_dias <- c(
  "Segunda-feira",
  "Terça-feira",
  "Quarta-feira",
  "Quinta-feira",
  "Sexta-feira",
  "Sábado",
  "Domingo"
)

# ============================================================
# 6. CRIAÇÃO CORRETA DA BASE DE SEQUÊNCIAS DIÁRIAS
# ============================================================

colunas_dia <- paste0(
  "d",
  stringr::str_pad(
    1:48,
    width = 3,
    pad = "0"
  )
)

lista_dias <- lapply(
  1:7,
  function(dia) {
    
    inicio <- ((dia - 1) * 48) + 1
    fim <- dia * 48
    
    dados_dia <- base |>
      select(
        id_casal,
        id_pessoa,
        nacionalidade,
        sexo,
        grupo_nac_sexo,
        idade,
        faixa_idade,
        all_of(colunas_seq[inicio:fim])
      )
    
    names(dados_dia)[
      (ncol(dados_dia) - 47):ncol(dados_dia)
    ] <- colunas_dia
    
    dados_dia |>
      mutate(
        dia_semana = nomes_dias[dia],
        ordem_dia = dia,
        tipo_dia = if_else(
          dia <= 5,
          "Dia útil",
          "Fim de semana"
        )
      )
  }
)

base_dias <- bind_rows(lista_dias)

dim(base_dias)

base_dias |>
  count(dia_semana, ordem_dia)

length(colunas_dia)

sum(
  is.na(
    as.matrix(
      base_dias[, colunas_dia]
    )
  )
)

sort(
  unique(
    unlist(
      base_dias[colunas_dia],
      use.names = FALSE
    )
  )
)


# ============================================================
# 7. OBJETO DE SEQUÊNCIA DIÁRIA
# ============================================================

dados_seq_dia <- as.data.frame(
  base_dias[, colunas_dia]
)

rownames(dados_seq_dia) <- paste0(
  base_dias$id_pessoa,
  "_",
  base_dias$ordem_dia
)

seq_dia <- seqdef(
  dados_seq_dia,
  alphabet = codigos_atividades,
  states = abreviacoes_atividades,
  labels = rotulos_atividades,
  xtstep = 4
)

dim(seq_dia)

summary(seq_dia)

saveRDS(
  base_dias,
  "dados/base_dias.rds"
)

saveRDS(
  seq_dia,
  "dados/seq_dia.rds"
)

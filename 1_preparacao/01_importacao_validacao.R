dir.create("dados", showWarnings = FALSE)
dir.create("scripts", showWarnings = FALSE)
dir.create("resultados", showWarnings = FALSE)
dir.create("resultados/tabelas", recursive = TRUE, showWarnings = FALSE)
dir.create("resultados/graficos", recursive = TRUE, showWarnings = FALSE)

# ============================================================
# TESE — USOS DO TEMPO
# Script 01: importação e validação inicial das bases
# ============================================================

rm(list = ls())

options(
  scipen = 999,
  dplyr.summarise.inform = FALSE
)


# ============================================================
# 1. PACOTES
# ============================================================

pacotes <- c(
  "readxl",
  "dplyr",
  "tidyr",
  "stringr",
  "janitor"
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

# ============================================================
# 2. IMPORTAÇÃO DAS BASES
# ============================================================

arquivo_socio <- "dados/base_sociodemografica.xlsx"
arquivo_seq   <- "dados/base_sequencias.xlsx"

base_socio <- read_excel(
  arquivo_socio,
  na = c("", "NA")
) |>
  clean_names()

base_seq <- read_excel(
  arquivo_seq,
  na = c("", "NA")
) |>
  clean_names()

# Conferência inicial

dim(base_socio)
dim(base_seq)

names(base_socio)
names(base_seq)[1:10]

head(base_socio)
head(base_seq[, 1:10])


# ============================================================
# 3. VALIDAÇÃO DA ESTRUTURA DAS BASES
# ============================================================

# Colunas das sequências
colunas_seq <- paste0("s", stringr::str_pad(1:336, width = 3, pad = "0"))

# 3.1 Número esperado de linhas e colunas
stopifnot(nrow(base_socio) == 120)
stopifnot(nrow(base_seq) == 120)
stopifnot(ncol(base_seq) == 339)

# 3.2 Verificar se todas as posições s001 a s336 existem
setdiff(colunas_seq, names(base_seq))

# 3.3 Identificadores ausentes
base_socio |>
  summarise(
    id_casal_ausente = sum(is.na(id_casal)),
    id_pessoa_ausente = sum(is.na(id_pessoa)),
    nacionalidade_ausente = sum(is.na(nacionalidade)),
    sexo_ausente = sum(is.na(sexo))
  )

base_seq |>
  summarise(
    id_casal_ausente = sum(is.na(id_casal)),
    id_pessoa_ausente = sum(is.na(id_pessoa)),
    nacionalidade_ausente = sum(is.na(nacionalidade))
  )

# 3.4 Verificar duplicações de pessoas
duplicados_socio <- base_socio |>
  count(id_casal, id_pessoa, nacionalidade) |>
  filter(n > 1)

duplicados_seq <- base_seq |>
  count(id_casal, id_pessoa, nacionalidade) |>
  filter(n > 1)

duplicados_socio
duplicados_seq

# 3.5 Verificar correspondência entre as duas bases
pessoas_apenas_socio <- base_socio |>
  anti_join(
    base_seq,
    by = c("id_casal", "id_pessoa", "nacionalidade")
  )

pessoas_apenas_seq <- base_seq |>
  anti_join(
    base_socio,
    by = c("id_casal", "id_pessoa", "nacionalidade")
  )

pessoas_apenas_socio
pessoas_apenas_seq


# ============================================================
# 4. VALIDAÇÃO DAS SEQUÊNCIAS
# ============================================================

# 4.1 Quantidade de valores ausentes nas 336 posições
total_ausentes_seq <- base_seq |>
  select(all_of(colunas_seq)) |>
  summarise(across(everything(), ~ sum(is.na(.x)))) |>
  unlist() |>
  sum()

total_ausentes_seq

# 4.2 Valores existentes nas sequências
valores_encontrados <- base_seq |>
  select(all_of(colunas_seq)) |>
  unlist(use.names = FALSE) |>
  unique() |>
  sort()

valores_encontrados

# 4.3 Identificar códigos fora do alfabeto de 1 a 12
codigos_invalidos <- base_seq |>
  pivot_longer(
    cols = all_of(colunas_seq),
    names_to = "posicao",
    values_to = "codigo"
  ) |>
  filter(is.na(codigo) | !codigo %in% 1:12) |>
  select(
    id_casal,
    id_pessoa,
    nacionalidade,
    posicao,
    codigo
  )

codigos_invalidos


# ============================================================
# 5. COMPOSIÇÃO DA AMOSTRA
# ============================================================

base_socio |>
  count(nacionalidade, sexo)

base_socio |>
  summarise(
    pessoas = n(),
    casais = n_distinct(id_casal)
  )

base_socio |>
  count(id_casal) |>
  count(n, name = "numero_de_casais")


# ============================================================
# 6. JUNÇÃO DAS BASES
# ============================================================

base_analitica <- base_seq |>
  left_join(
    base_socio,
    by = c("id_casal", "id_pessoa", "nacionalidade")
  )

# Conferir dimensões
dim(base_analitica)

# Conferir se a junção preservou as 120 pessoas
stopifnot(nrow(base_analitica) == 120)

# Conferir se sexo e idade foram associados a todas as pessoas
base_analitica |>
  summarise(
    sexo_ausente = sum(is.na(sexo)),
    idade_ausente = sum(is.na(idade))
  )

# ============================================================
# 7. VARIÁVEIS CENTRAIS DE COMPARAÇÃO
# ============================================================

base_analitica <- base_analitica |>
  mutate(
    grupo_nac_sexo = case_when(
      nacionalidade == "Brasileira" & sexo == "Feminino" ~
        "Mulheres brasileiras",
      
      nacionalidade == "Brasileira" & sexo == "Masculino" ~
        "Homens brasileiros",
      
      nacionalidade == "Venezuelana" & sexo == "Feminino" ~
        "Mulheres venezuelanas",
      
      nacionalidade == "Venezuelana" & sexo == "Masculino" ~
        "Homens venezuelanos",
      
      TRUE ~ NA_character_
    ),
    
    grupo_nac_sexo = factor(
      grupo_nac_sexo,
      levels = c(
        "Mulheres brasileiras",
        "Homens brasileiros",
        "Mulheres venezuelanas",
        "Homens venezuelanos"
      )
    )
  )

# Conferência
base_analitica |>
  count(grupo_nac_sexo)


# Verificar composição por casal

composicao_casais <- base_analitica |>
  group_by(id_casal, nacionalidade) |>
  summarise(
    n_pessoas = n(),
    n_mulheres = sum(sexo == "Feminino"),
    n_homens = sum(sexo == "Masculino"),
    .groups = "drop"
  )

composicao_casais |>
  filter(
    n_pessoas != 2 |
      n_mulheres != 1 |
      n_homens != 1
  )

# ============================================================
# 8. SALVAMENTO DA BASE VALIDADA
# ============================================================

saveRDS(
  base_analitica,
  "dados/base_analitica_validada.rds"
)

saveRDS(
  base_socio,
  "dados/base_sociodemografica_validada.rds"
)

saveRDS(
  base_seq,
  "dados/base_sequencias_validada.rds"
)

list.files("dados")

# ============================================================
# TESE — USOS DO TEMPO
# Script 15: dados quantitativos para a integração com as entrevistas
# Gera planilhas com uma linha por pessoa: NÃO publicar as saídas
# ============================================================

rm(list = ls())

library(dplyr)
library(writexl)

duracoes <- readRDS("dados/base_duracoes_semanais.rds")

dim(duracoes)
names(duracoes)


duracoes_ven <- duracoes %>%
  filter(nacionalidade == "Venezuelana") %>%
  select(
    id_pessoa,
    horas_emprego,
    horas_domestico,
    horas_cuidado,
    horas_sono,
    horas_lazer
  )
nrow(duracoes_ven)


write_xlsx(
  duracoes_ven,
  "resultados/duracoes_semanais_venezuelanos.xlsx"
)
file.exists("resultados/duracoes_semanais_venezuelanos.xlsx")


regimes <- readRDS("dados/base_regimes_semanais_final_com_socio.rds")

indicadores <- readRDS("dados/base_indicadores_temporais.rds")
names(regimes)
names(indicadores)


regimes_ven <- regimes %>%
  filter(nacionalidade == "Venezuelana") %>%
  transmute(
    id_pessoa,
    Regime_semanal = as.character(regime_semanal)
  )

turbulencia_ven <- indicadores %>%
  filter(nacionalidade == "Venezuelana") %>%
  transmute(
    id_pessoa,
    Turbulencia = turbulencia
  )

dados_quali_quant <- duracoes_ven %>%
  left_join(regimes_ven, by = "id_pessoa") %>%
  left_join(turbulencia_ven, by = "id_pessoa") %>%
  rename(
    Horas_emprego = horas_emprego,
    Horas_domestico = horas_domestico,
    Horas_cuidado = horas_cuidado,
    Horas_sono = horas_sono,
    Horas_lazer = horas_lazer
  ) %>%
  select(
    id_pessoa,
    Regime_semanal,
    Horas_emprego,
    Horas_domestico,
    Horas_cuidado,
    Horas_sono,
    Horas_lazer,
    Turbulencia
  )

nrow(dados_quali_quant)
colSums(is.na(dados_quali_quant))


write_xlsx(
  dados_quali_quant,
  "resultados/dados_quantitativos_para_qualitativa.xlsx"
)
file.exists("resultados/dados_quantitativos_para_qualitativa.xlsx")

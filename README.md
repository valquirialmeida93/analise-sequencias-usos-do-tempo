# Análise de sequências dos usos do tempo: scripts em R

Scripts da análise dos diários de uso do tempo da tese de doutorado de Valquiria Almeida, "Carregar, todo dia, uma mala cheia de medos, sonhos e coragem": migrações forçadas, usos do tempo e interseccionalidades na Região Metropolitana de Belo Horizonte (Programa de Pós-Graduação em Demografia, Cedeplar/UFMG).

A base reúne 120 participantes, 60 casais (40 brasileiros e 20 venezuelanos), sete dias consecutivos, intervalos de 30 minutos. Os scripts vão da preparação das bases à análise de sequências (TraMineR), às tipologias (PAM) e aos modelos.

## Dados

Os dados **não** estão neste repositório, porque trazem informações por pessoa e por casal. Os scripts esperam dois arquivos na pasta `dados/`:

- `base_sociodemografica.xlsx`: uma linha por pessoa, com as características sociodemográficas;
- `base_sequencias.xlsx`: uma linha por pessoa, com `id_casal`, `id_pessoa`, `nacionalidade` e 336 colunas (`s001` a `s336`) com o código da atividade, de 1 a 12.

Sem esses arquivos os scripts não rodam, mas podem ser lidos e adaptados a outras pesquisas com diários de uso do tempo. As pastas `dados/` e `resultados/` ficam fora do GitHub pelo arquivo `.gitignore`.

## Ordem dos scripts

| Script | O que faz | Seção da tese |
|---|---|---|
| `1_preparacao/01` | Importa e valida as duas bases | 3.2 |
| `1_preparacao/02` | Cria as variáveis sociodemográficas e descreve a amostra | 4.1 |
| `1_preparacao/03` | Monta as sequências semanais e diárias | 3.2 |
| `2_descricao/04` | Horas semanais por atividade | 4.2 |
| `2_descricao/05` | Horas diárias, em dias úteis e fins de semana | 4.2 |
| `2_descricao/06` | Distribuição das atividades ao longo da semana | 4.2 |
| `2_descricao/07` | Transições, episódios, entropia e turbulência | 4.3.3 |
| `3_tipologias/08` | Tipos de dia (Dynamic Hamming Distance e PAM) | 4.3.1 |
| `3_tipologias/09` | Regimes semanais (Hamming e PAM) | 4.3.2 |
| `3_tipologias/10` | Associação entre regimes e características (Fisher e V de Cramér) | 4.3.2 |
| `4_modelos_e_casais/11` | Diferenças entre os parceiros (testes de Wilcoxon) | 4.4 |
| `4_modelos_e_casais/12` | Comparação dos indicadores e modelos de turbulência | 4.3.3 |
| `4_modelos_e_casais/13` | Distância entre as semanas dos parceiros | 4.4 |
| `4_modelos_e_casais/14` | Tempo de residência e status migratório | 4.5 |
| `5_integracao_quali/15` | Planilha por pessoa para a integração com as entrevistas | 4.6 e 4.7 |

Cada script usa arquivos criados pelos anteriores. Para rodar, abra o `.Rproj` no RStudio e execute os scripts em ordem, ou use `source("executar_tudo.R")`.

## Versões

R 4.2.2; TraMineR 2.2-9; cluster 2.1.6; sandwich 3.1-2; lmtest 0.9-40; car 3.1-3.
Outros pacotes: broom, dplyr, ggplot2, janitor, openxlsx, purrr, readxl, stringr, tidyr e writexl.
As simulações do teste exato de Fisher usam semente fixa (2026).

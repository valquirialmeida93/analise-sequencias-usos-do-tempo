# Análise de sequências dos usos do tempo: scripts em R

![Análise de sequências dos usos do tempo: scripts em R](docs/capa.png)

**Primeira vez aqui? [Visite o site do projeto](https://valquirialmeida93.github.io/analise-sequencias-usos-do-tempo/)**, que explica o método com exemplos fictícios, sem exigir conhecimento de programação.

## Sobre a pesquisa

Este repositório reúne os scripts da análise dos diários de uso do tempo da tese de doutorado de Valquiria Almeida, "Carregar, todo dia, uma mala cheia de medos, sonhos e coragem": migrações forçadas, usos do tempo e interseccionalidades na Região Metropolitana de Belo Horizonte (Programa de Pós-Graduação em Demografia, Cedeplar/UFMG).

A tese analisa como as trajetórias de migração forçada e suas interseções com gênero, raça/cor, classe e curso de vida configuram a organização semanal do tempo, as relações conjugais e a reconstrução da vida de casais venezuelanos, em comparação com casais brasileiros. A base reúne 120 participantes, em 60 casais (40 brasileiros e 20 venezuelanos), que registraram suas atividades durante sete dias consecutivos, em intervalos de 30 minutos.

Os scripts estão aqui por dois motivos: permitir que as escolhas da análise sejam conferidas e oferecer um exemplo completo, da base ao gráfico, a quem queira usar a análise de sequências em outras pesquisas.

## Dados

Os dados **não** estão neste repositório, porque trazem informações por pessoa e por casal. Os scripts esperam dois arquivos na pasta `dados/`:

- `base_sociodemografica.xlsx`: uma linha por pessoa, com as características sociodemográficas;
- `base_sequencias.xlsx`: uma linha por pessoa, com `id_casal`, `id_pessoa`, `nacionalidade` e 336 colunas (`s001` a `s336`) com o código da atividade, de 1 a 12.

Sem esses arquivos os scripts não rodam, mas podem ser lidos e adaptados a outras pesquisas com diários de uso do tempo. As pastas `dados/` e `resultados/` ficam fora do GitHub pelo arquivo `.gitignore`.

## Ordem dos scripts

| Script | O que faz | Seção da tese |
|---|---|---|
| [01_importacao_validacao](1_preparacao/01_importacao_validacao.R) | Importa e valida as duas bases | 3.2 |
| [02_caracterizacao_amostra](1_preparacao/02_caracterizacao_amostra.R) | Cria as variáveis sociodemográficas e descreve a amostra | 4.1 |
| [03_preparacao_sequencias](1_preparacao/03_preparacao_sequencias.R) | Monta as sequências semanais e diárias | 3.2 |
| [04_duracoes_uso_tempo](2_descricao/04_duracoes_uso_tempo.R) | Horas semanais por atividade | 4.2 |
| [05_duracoes_diarias](2_descricao/05_duracoes_diarias.R) | Horas diárias, em dias úteis e fins de semana | 4.2 |
| [06_distribuicao_temporal](2_descricao/06_distribuicao_temporal.R) | Distribuição das atividades ao longo da semana | 4.2 |
| [07_indicadores_temporais](2_descricao/07_indicadores_temporais.R) | Transições, episódios, entropia e turbulência | 4.3.3 |
| [08_tipos_de_dia](3_tipologias/08_tipos_de_dia.R) | Tipos de dia (Dynamic Hamming Distance e PAM) | 4.3.1 |
| [09_regimes_semanais](3_tipologias/09_regimes_semanais.R) | Regimes semanais (Hamming e PAM) | 4.3.2 |
| [10_associacoes_regimes](3_tipologias/10_associacoes_regimes.R) | Associação entre regimes e características (Fisher e V de Cramér) | 4.3.2 |
| [11_analise_conjugal](4_modelos_e_casais/11_analise_conjugal.R) | Diferenças entre os parceiros (testes de Wilcoxon) | 4.4 |
| [12_indicadores_sequenciais](4_modelos_e_casais/12_indicadores_sequenciais.R) | Comparação dos indicadores e modelos de turbulência | 4.3.3 |
| [13_alinhamento_estrutural_casais](4_modelos_e_casais/13_alinhamento_estrutural_casais.R) | Distância entre as semanas dos parceiros | 4.4 |
| [14_analise_venezuelanos](4_modelos_e_casais/14_analise_venezuelanos.R) | Tempo de residência e status migratório | 4.5 |
| [15_dados_para_integracao_quali](5_integracao_quali/15_dados_para_integracao_quali.R) | Planilha por pessoa para a integração com as entrevistas | 4.6 e 4.7 |

Cada script usa arquivos criados pelos anteriores. Para rodar, abra o `.Rproj` no RStudio e execute os scripts em ordem, ou use `source("executar_tudo.R")`.

## Figuras da tese

| Figura | O que apresenta | Script |
|---|---|---|
| Gráfico 4 | Duração semanal média das atividades | [04](2_descricao/04_duracoes_uso_tempo.R) |
| Figura 2 | Distribuição das atividades ao longo da semana | [06](2_descricao/06_distribuicao_temporal.R) |
| Figura 3 | Tipos de dia | [08](3_tipologias/08_tipos_de_dia.R) |
| Figura 4 | Composição dos regimes semanais | [09](3_tipologias/09_regimes_semanais.R) |
| Figura 5 | Diferenças intraconjugais na duração das atividades | [11](4_modelos_e_casais/11_analise_conjugal.R) |
| Figura 6 | Distância estrutural entre as semanas dos parceiros | [13](4_modelos_e_casais/13_alinhamento_estrutural_casais.R) |
| Figura 7 | Organização temporal segundo o tempo de residência | [14](4_modelos_e_casais/14_analise_venezuelanos.R) |
| Figura 8 | Cuidados pessoais, saúde ou descanso segundo o tempo de residência | [14](4_modelos_e_casais/14_analise_venezuelanos.R) |
| Figura 9 | Diagnósticos dos resíduos do modelo de turbulência | [12](4_modelos_e_casais/12_indicadores_sequenciais.R) |

## Versões

R 4.2.2; TraMineR 2.2-9; cluster 2.1.6; sandwich 3.1-2; lmtest 0.9-40; car 3.1-3.
Outros pacotes: broom, dplyr, ggplot2, janitor, openxlsx, purrr, readxl, stringr, tidyr e writexl.
As simulações do teste exato de Fisher usam semente fixa (2026).

## Uso e citação

Os scripts podem ser usados e adaptados, desde que a autoria seja citada, conforme a licença [Creative Commons Atribuição 4.0](LICENSE). As imagens do site e os logotipos não fazem parte dessa licença. Ilustração do relógio: [Marta Sher, Vecteezy](https://www.vecteezy.com/vector-art/23517900).

> ALMEIDA, Valquiria. **Análise de sequências dos usos do tempo: scripts em R**. Belo Horizonte, 2026. Repositório do GitHub. Disponível em: https://github.com/valquirialmeida93/analise-sequencias-usos-do-tempo.

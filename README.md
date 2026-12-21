# Modelagem da inflação mensal brasileira via modelos SARIMA

Este projeto investiga a dinâmica da inflação brasileira por meio da análise de séries temporais univariadas, com ênfase na identificação da persistência inflacionária, da sazonalidade anual e na obtenção de previsões de curto prazo. Para tanto, emprega-se a metodologia de Box-Jenkins com modelos autorregressivos integrados de médias móveis sazonais (SARIMA).

**Autores:** Romulo Barros de Freitas e Daniel Castelo Branco López — Departamento de Estatística, Universidade Federal de Pernambuco (UFPE).

**Artigo completo:** [Modelagem da inflação mensal brasileira via modelos SARIMA (PDF)](Modelagem_Inflacao_sarima.pdf)

## Dados

A série analisada corresponde à variação percentual mensal do Índice Nacional de Preços ao Consumidor Amplo (IPCA), calculado pelo IBGE, de janeiro de 1999 a outubro de 2026, totalizando 334 observações. As fontes de dados do projeto incluem o Sistema Gerenciador de Séries Temporais (SGS) do Banco Central do Brasil, acessado via pacote `rbcb` do R.

![Evolução mensal do IPCA de 1999 a 2026](figuras/serie_ipca.png)

*Figura 1 — Variação mensal do IPCA (%). Fonte: IBGE; elaboração própria.*

## Metodologia

A análise foi realizada no software R, seguindo as etapas da metodologia de Box-Jenkins:

1. **Análise exploratória:** estatísticas descritivas, decomposição da série e análise das funções de autocorrelação (ACF) e autocorrelação parcial (PACF).
2. **Identificação:** testes ADF e OCSB para investigar raízes unitárias regulares e sazonais, respectivamente.
3. **Estimação e seleção:** ajuste de nove especificações SARIMA, comparação pelos critérios AIC, AICc e BIC e utilização complementar da função `auto.arima()`. Também foi ajustado um modelo ETS.
4. **Diagnóstico:** análise gráfica dos resíduos e teste de Ljung–Box para avaliar a autocorrelação residual.
5. **Previsão:** reestimação dos modelos selecionados com as primeiras 328 observações (jan/1999–abr/2026), previsão dos seis meses finais (mai–out/2026) e construção de intervalos de previsão de 95% via bootstrap.

![Funções de autocorrelação e autocorrelação parcial do IPCA](figuras/ipca_acf_pacf.png)

*Figura 2 — ACF e PACF amostrais, com 48 defasagens.*

## Principais resultados

A análise indicou persistência inflacionária de curto prazo e dependência sazonal de periodicidade anual, sem evidências de necessidade de diferenciação regular ou sazonal ($d = D = 0$).

Entre os nove modelos considerados, o **SARIMA(1,0,0)(1,0,1)[12]** apresentou os menores valores dos três critérios de informação, superando a especificação selecionada pelo procedimento automático, SARIMA(1,0,0)(2,0,0)[12].

| Modelo | AIC | AICc | BIC |
|:---|---:|---:|---:|
| **SARIMA(1,0,0)(1,0,1)[12]** | **173,22** | **173,40** | **192,27** |
| SARIMA(1,0,0)(2,0,0)[12] | 179,81 | 179,99 | 198,86 |

O modelo selecionado apresentou média incondicional estimada de 0,5055% ao mês. O teste de Ljung–Box, com 24 defasagens, não indicou autocorrelação residual significativa (valor-p = 0,8343), embora os gráficos tenham evidenciado possíveis mudanças na variância das inovações e desvios em relação à normalidade.

![Diagnóstico dos resíduos do modelo SARIMA selecionado](figuras/residuos_m4.png)

*Figura 3 — Série dos resíduos, ACF residual e histograma.*

## Previsões

A figura abaixo compara as previsões pontuais dos dois modelos SARIMA com os valores observados do IPCA entre maio e outubro de 2026. Os seis valores observados ficaram dentro dos intervalos bootstrap de previsão de 95% do modelo principal.

![Valores observados e previsões dos modelos SARIMA](figuras/previsoes.png)

*Figura 4 — Previsões pontuais na amostra de teste; a linha vertical delimita o início do período de previsão.*

Os resultados favorecem o uso de modelos SARIMA para representar a estrutura de dependência temporal da inflação. Contudo, modelos univariados são particularmente sensíveis a choques econômicos exógenos. A avaliação das previsões é ilustrativa, uma vez que a seleção das especificações utilizou a série completa, incluindo os meses reservados para teste.

## Estrutura do repositório

| Diretório ou arquivo | Conteúdo |
|:---|:---|
| `dados/` | Bases de dados brutas e processadas |
| `scripts/` | Códigos em R para pré-processamento, análise descritiva e modelagem |
| `figuras/` | Visualizações da série, diagnósticos e previsões |
| `tabelas/` | Tabelas de resultados |
| `saidas/` | Diretório destinado às saídas computacionais |
| `projeto.Rproj` | Arquivo de projeto do RStudio |
| `Modelagem_Inflacao_sarima.pdf` | Artigo na íntegra |

## Reprodução da análise

A análise utiliza R, com destaque para os pacotes `forecast`, `tseries`, `tidyverse`, `FinTS` e `rbcb`. Abra o arquivo `projeto.Rproj` no RStudio e execute, a partir da raiz do projeto, os scripts de pré-processamento, análise descritiva e modelagem, nessa ordem, conforme a configuração em `scripts/00_config.R`.

**Palavras-chave:** séries temporais; inflação; IPCA; SARIMA; sazonalidade; Box-Jenkins.

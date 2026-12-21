# ==============================================================================
# 03_modelagem.R
# Modelagem da taxa mensal do IPCA: ETS e SARIMA.
# Modelos: ETS (ZZZ), busca do auto.arima e os candidatos SARIMA m1 a m9.
#
# Entrada : dados/processados/DadosIPCAInflacao.rds   (gerado pelo 01_)
# Figuras : decomposicao_serie, residuos_*, previsao_futura, previsoes
# Tabela  : tab_teste (.tex e .csv)
#
# Estrutura
#   0. Parâmetros e funções
#   1. Série
#   2. Sazonalidade e decomposição
#   3. ETS
#   4. Busca do auto.arima
#   5. Candidatos SARIMA (m1 a m9)
#   6. Diagnóstico dos resíduos
#   7. Previsão para os próximos meses
#   8. Validação nos últimos H_TESTE meses (holdout)
# ==============================================================================

source("scripts/00_config.R")
usar_pacotes(c("tseries", "forecast", "tidyverse", "FinTS"))


# 0. PARÂMETROS E FUNÇÕES ------------------------------------------------------

PRINCIPAL = "m4"       # SARIMA(1,0,0)(1,0,1)[12]: modelo escolhido
ALTERNATIVO = "m3"       # SARIMA(1,0,0)(2,0,0)[12]: o que o auto.arima selecionou
H_TESTE = 6          # meses finais reservados no holdout
N_GRAF = 60         # meses observados mostrados no gráfico do holdout
NIVEIS_IC = c(80, 95)  # níveis dos intervalos de previsão (%)
NPATHS = 10000      # trajetórias do bootstrap
SEMENTE_BOOT = 1918

# Candidatos SARIMA (p, d, q)(P, D, Q)[12]
ESPEC = data.frame(
  p = c(1, 1, 1, 1, 2, 1, 1, 1, 1),
  d = 0,
  q = c(0, 0, 0, 0, 0, 1, 1, 1, 1),
  P = c(1, 0, 2, 1, 1, 1, 0, 2, 1),
  D = 0,
  Q = c(0, 1, 0, 1, 0, 0, 1, 0, 1),
  row.names = paste0("m", 1:9)
)

ROTULOS = setNames(
  sprintf("SARIMA(%d,%d,%d)(%d,%d,%d)[12]", ESPEC$p, ESPEC$d, ESPEC$q,
          ESPEC$P, ESPEC$D, ESPEC$Q),
  rownames(ESPEC))

# Ajusta um SARIMA por máxima verossimilhança; 'e' é uma linha de ESPEC
ajusta = function(y, e) {
  Arima(y, order = c(e$p, e$d, e$q), seasonal = c(e$P, e$D, e$Q), method = "ML")
}

# Previsão com intervalos por bootstrap (a semente é fixada a cada chamada)
prever_boot = function(m, h) {
  set.seed(SEMENTE_BOOT)
  forecast(m, h = h, level = NIVEIS_IC, bootstrap = TRUE, npaths = NPATHS)
}

# Diagnóstico dos resíduos: imprime os testes e salva duas figuras
#   residuos_<arq>      : série, ACF e histograma (checkresiduals)
#   residuos_<arq>_diag : ACF, PACF, gráfico quantil-quantil e ACF dos resíduos^2
diagnostico = function(m, arq, lag_lb = 24) {
  r = as.numeric(residuals(m))
  
  checkresiduals(m, lag = lag_lb, plot = FALSE)             # Ljung-Box
  cat("\nShapiro-Wilk:\n");  print(shapiro.test(r))
  cat("\nARCH-LM (12 defasagens):\n"); print(FinTS::ArchTest(r, lags = 12))
  
  salvar_figura(paste0("residuos_", arq),
                checkresiduals(m, lag = lag_lb, test = FALSE), altura = 6)
  
  salvar_figura(paste0("residuos_", arq, "_diag"), {
    par(mfrow = c(2, 2))
    acf(r,  lag.max = 48, las = 1, main = "ACF dos resíduos")
    pacf(r, lag.max = 48, las = 1, main = "PACF dos resíduos")
    qqnorm(r, las = 1, main = "Gráfico quantil-quantil"); qqline(r, col = "red")
    acf(r^2, lag.max = 48, las = 1, main = "ACF dos resíduos ao quadrado")
  }, altura = 6)
}


# 1. SÉRIE ---------------------------------------------------------------------

s = monta_serie("taxa")
base = s$base                  
ipca_ts = s$y               

stopifnot(length(ipca_ts) == nrow(base), !anyNA(ipca_ts))
n = length(ipca_ts)
cat("Série: taxa mensal do IPCA (%) | início:", start(ipca_ts), "| fim:", end(ipca_ts),
    "| observações:", n, "\n")


# 2. SAZONALIDADE E DECOMPOSIÇÃO -----------------------------------------------
# OCSB: H0 = raiz unitária sazonal.

print(ocsb.test(ipca_ts))
cat("nsdiffs (OCSB):", nsdiffs(ipca_ts, test = "ocsb", max.D = 1), "\n")

salvar_figura("decomposicao_serie", {
  plot(decompose(ipca_ts))
}, altura = 6)


# 3. ETS -----------------------------------------------------------------------

m_ets = ets(ipca_ts, model = "ZZZ")
print(m_ets)


# 4. BUSCA DO AUTO.ARIMA -------------------------------------------------------

m_busca = auto.arima(ipca_ts, trace = TRUE, allowdrift = FALSE, stepwise = FALSE,
                      test = "adf", seasonal = TRUE, parallel = TRUE,
                      num.cores = max(1, parallel::detectCores() - 1))
cat("\nauto.arima escolheu:", as.character(m_busca), "\n")


# 5. CANDIDATOS SARIMA (m1 a m9) -----------------------------------------------

fits = setNames(lapply(seq_len(nrow(ESPEC)), function(i) ajusta(ipca_ts, ESPEC[i, ])),
                 rownames(ESPEC))

tab_modelos = data.frame(
  Modelo = ROTULOS,
  AIC    = sapply(fits, AIC),
  AICc   = sapply(fits, function(m) m$aicc),
  BIC    = sapply(fits, BIC))
cat("\nComparação dos candidatos (série completa), por AICc:\n")
print(tab_modelos[order(tab_modelos$AICc), ], digits = 5)

m4 = fits[[PRINCIPAL]]
m3 = fits[[ALTERNATIVO]]
cat("\n--- Modelo principal:", ROTULOS[PRINCIPAL], "---\n");   print(m4)
cat("\n--- Modelo alternativo:", ROTULOS[ALTERNATIVO], "---\n"); print(m3)


# 6. DIAGNÓSTICO DOS RESÍDUOS --------------------------------------------------

cat("\n===== ETS =====\n");                   diagnostico(m_ets, "ets")
cat("\n=====", ROTULOS[PRINCIPAL], "=====\n"); diagnostico(m4, "m4")
cat("\n=====", ROTULOS[ALTERNATIVO], "=====\n"); diagnostico(m3, "auto_arima")


# 7. PREVISÃO PARA OS PRÓXIMOS MESES -------------------------------------------

prev_fut = prever_boot(m4, H_FUTURO)
print(prev_fut)

g_prev_fut = autoplot(prev_fut, include = 36) +
  labs(title = NULL, x = "Ano", y = "Inflação mensal (%)") +
  theme_bw() +
  theme(legend.position = "bottom", text = element_text(size = 12))

salvar_figura("previsao_futura", { print(g_prev_fut) }, altura = 4.2)


# 8. VALIDAÇÃO NOS ÚLTIMOS H_TESTE MESES (HOLDOUT) -----------------------------
# Atenção: a escolha entre os candidatos usou a série completa, inclusive estes
# meses finais. Trate o holdout como ilustração do comportamento das previsões.

y_tr = window(ipca_ts, end   = time(ipca_ts)[n - H_TESTE])
y_te = window(ipca_ts, start = time(ipca_ts)[n - H_TESTE + 1])
datas_te = tail(base$Tempo, H_TESTE)

cat("\nTreino:", start(y_tr), "a", end(y_tr), "(", length(y_tr), "obs )\n")
cat("Teste: ", start(y_te), "a", end(y_te), "(", length(y_te), "obs )\n")

m4_tr = ajusta(y_tr, ESPEC[PRINCIPAL, ])
m3_tr = ajusta(y_tr, ESPEC[ALTERNATIVO, ])
summary(m4_tr)
checkresiduals(m4_tr, lag = 24)

prev_p = prever_boot(m4_tr, H_TESTE)
prev_a = prever_boot(m3_tr, H_TESTE)

## 8.1 Previsões do modelo principal, mês a mês
tab_teste = data.frame(
  Periodo   = format(datas_te, "%m/%Y"),
  Observado = as.numeric(y_te),
  Previsto  = as.numeric(prev_p$mean),
  LI_95 = prev_p$lower[, "95%"],
  LS_95 = prev_p$upper[, "95%"],
  row.names = NULL)
tab_teste$Erro = tab_teste$Observado - tab_teste$Previsto
tab_teste$Cobertura = with(tab_teste, Observado >= LI_95 & Observado <= LS_95)

print(tab_teste, digits = 4, row.names = FALSE)

t_teste = tab_teste
t_teste$Cobertura = ifelse(t_teste$Cobertura, "Sim", "Não")
names(t_teste) = c("Período", "Observado", "Previsto", "LI 95%", "LS 95%",
                    "Erro", "Dentro do IC")
escreve_tabela(
  t_teste, "tab_teste",
  legenda = paste0("Valores observados e previstos da variação mensal do IPCA (\\%) nos últimos ",
                   H_TESTE, " meses, modelo ", ROTULOS[PRINCIPAL], "."),
  rotulo = "tab:teste", digitos = c(NA, rep(2, 5), NA),
  nota = "Previsões do modelo reestimado com os dados anteriores ao período; intervalos por bootstrap.")

## 8.2 Gráfico: observado (últimos N_GRAF meses) e previsões nos meses de teste
rot_p = unname(ROTULOS[PRINCIPAL]); rot_a <- unname(ROTULOS[ALTERNATIVO])

dados_previsao = rbind(
  data.frame(Data = tail(base$Tempo, N_GRAF), Modelo = "Observado",
             IPCA = tail(as.numeric(ipca_ts), N_GRAF)),
  data.frame(Data = datas_te, Modelo = rot_p, IPCA = as.numeric(prev_p$mean)),
  data.frame(Data = datas_te, Modelo = rot_a, IPCA = as.numeric(prev_a$mean)))
niveis = c("Observado", rot_p, rot_a)
dados_previsao$Modelo <- factor(dados_previsao$Modelo, levels = niveis)

grafico_teste = ggplot(dados_previsao, aes(x = Data, y = IPCA, colour = Modelo)) +
  geom_line(linewidth = 0.7) +
  geom_vline(xintercept = datas_te[1], linetype = "dashed", colour = "grey50") +
  scale_colour_manual(values = setNames(c("black", "#2c5282", "#d95f02"), niveis)) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(x = "Ano", y = "IPCA mensal (%)", colour = NULL) +
  theme_bw() +
  theme(legend.position = "bottom", text = element_text(size = 12))

salvar_figura("previsoes", { print(grafico_teste) }, altura = 4.2)
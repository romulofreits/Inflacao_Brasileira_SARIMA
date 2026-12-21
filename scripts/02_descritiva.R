# ==============================================================================
# 02_descritivas.R
# Análise descritiva do IPCA: gráficos da série, ACF/PACF, estacionariedade,
# tabelas (LaTeX e CSV) e figuras de apoio ao texto.
#
# Entrada : dados/processados/DadosIPCAInflacao.rds   (gerado pelo 01_)
# Figuras : figuras/serie_ipca, serie_indice, ipca_acf_pacf,
#           ipca_media_dp_anual, ipca_boxplot_mes
# Tabelas : tabelas/tab_raiz, tab_periodos, tab_mes, tab_ano, tab_testes
#           (.tex e .csv)
#
# No preâmbulo do LaTeX:  \usepackage{booktabs}  \usepackage{longtable}
# No texto:               \input{tabelas/tab_periodos.tex}
#
# A análise descritiva é feita sobre a TAXA mensal de inflação (%),
# independentemente do valor de SERIE no 00_config.R.
# ==============================================================================

source("scripts/00_config.R")
usar_pacotes(c("tseries", "forecast"))


# 0. PARÂMETROS E FUNÇÕES DESTE SCRIPT -----------------------------------------

# Períodos para comparar níveis e dispersão (definidos a priori; ajuste conforme
# o seu critério e justifique no texto). Cada elemento: c(ano_inicial, ano_final).
REGIMES = list(c(1999, 2003), c(2004, 2014), c(2015, 2019),
                c(2020, 2022), c(2023, 2026))

meses_nome = c("jan", "fev", "mar", "abr", "mai", "jun",
                "jul", "ago", "set", "out", "nov", "dez")
cor_s = "#1F4E79"

estatisticas = function(x) {
  m = mean(x); m2 <- mean((x - m)^2)
  c(N = length(x), Media = m, Mediana = median(x), DP = sd(x),
    Min = min(x), Q1 = unname(quantile(x, 0.25)), Q3 = unname(quantile(x, 0.75)),
    Max = max(x),
    Assimetria = mean((x - m)^3) / m2^1.5,
    Curtose = mean((x - m)^4) / m2^2 - 3)          # curtose em excesso
}

# Prepara texto para LaTeX (caracteres especiais, travessão e comparações)
escapa = function(s) {
  s = gsub("%", "\\\\%", s)
  s = gsub("_", "\\\\_", s)
  s = gsub("&", "\\\\&", s)
  s = gsub("\u2013", "--", s)
  s = gsub("<=", "$\\\\leq$", s)
  s = gsub(">=", "$\\\\geq$", s)
  s = gsub("<", "$<$", s)
  s = gsub(">", "$>$", s)
  s
}

fmt_num = function(x, dig) {
  ifelse(is.na(x), "", formatC(x, format = "f", digits = dig, decimal.mark = ","))
}

# Valor-p e estatística em texto, com vírgula decimal. 'inf'/'sup' indicam que a
# função trunca o p-valor em 0,01 (ADF, PP) ou em 0,10 (KPSS).
fmt_p = function(p, inf = FALSE, sup = FALSE) {
  if (inf && p <= 0.01 + 1e-9) return("<= 0,01")
  if (sup && p >= 0.10 - 1e-9) return(">= 0,10")
  if (p < 0.001) return("< 0,001")
  formatC(p, format = "f", digits = 3, decimal.mark = ",")
}
fmt_s = function(s) formatC(as.numeric(s), format = "f", digits = 3, decimal.mark = ",")

# Escreve a tabela em .tex (booktabs; longtable se longa = TRUE) e em .csv.
# 'legenda' e 'nota' são LaTeX (use \\% para porcentagem).
escreve_tabela <- function(df, nome, legenda, rotulo, digitos,
                           longa = FALSE, nota = NULL, alinhar = NULL,
                           fonte = "IBGE. Elaboração própria.") {
  num = vapply(df, is.numeric, logical(1))
  corpo = sapply(seq_along(df), function(j) {
    if (num[j]) fmt_num(df[[j]], digitos[j]) else escapa(as.character(df[[j]]))
  })
  if (is.null(dim(corpo))) corpo <- matrix(corpo, nrow = 1)
  linhas = paste0(apply(corpo, 1, paste, collapse = " & "), " \\\\")
  cab = paste0(paste(escapa(names(df)), collapse = " & "), " \\\\")
  al = if (is.null(alinhar)) ifelse(num, "r", "l") else alinhar
  rodape = paste0("Fonte: ", fonte, if (!is.null(nota)) paste0(" ", nota) else "")
  
  if (!longa) {
    tex = c("\\begin{table}[htbp]", "\\centering", "\\small",
             paste0("\\caption{", legenda, "}"), paste0("\\label{", rotulo, "}"),
             paste0("\\begin{tabular}{", paste(al, collapse = ""), "}"),
             "\\toprule", cab, "\\midrule", linhas, "\\bottomrule",
             "\\end{tabular}",
             paste0("\\par\\smallskip{\\footnotesize ", rodape, "}"),
             "\\end{table}")
  } else {
    tex = c("{\\small",
             paste0("\\begin{longtable}{", paste(al, collapse = ""), "}"),
             paste0("\\caption{", legenda, "}\\label{", rotulo, "}\\\\"),
             "\\toprule", cab, "\\midrule", "\\endfirsthead",
             "\\toprule", cab, "\\midrule", "\\endhead",
             "\\bottomrule", "\\endfoot",
             linhas, "\\end{longtable}",
             paste0("\\par{\\footnotesize ", rodape, "}"), "}")
  }
  con = file(file.path(DIR_TAB, paste0(nome, ".tex")), "w", encoding = "UTF-8")
  writeLines(tex, con); close(con)
  write.csv2(df, file.path(DIR_TAB, paste0(nome, ".csv")),
             row.names = FALSE, fileEncoding = "UTF-8")
  invisible(df)
}


# 1. DADOS E SÉRIE TEMPORAL ----------------------------------------------------

s_taxa = monta_serie("taxa")
s_logi = monta_serie("log_indice")

dados = s_taxa$dados
base = s_taxa$base
ipca_ts = s_taxa$y                     # taxa mensal (%), objeto ts
logi_ts = s_logi$y                     # log-índice, objeto ts

# Verificação da indexação temporal
stopifnot(length(ipca_ts) == nrow(base), !anyNA(ipca_ts))
cat("Série descrita: taxa mensal de inflação (%)\n")
cat("Início:", start(ipca_ts), "| Fim:", end(ipca_ts),
    "| Frequência:", frequency(ipca_ts), "| Observações:", length(ipca_ts), "\n")

# Data frame auxiliar para as estatísticas por grupo
d = data.frame(Tempo = base$Tempo, taxa = base$y)
d$ano = as.integer(format(d$Tempo, "%Y"))
d$mes = as.integer(format(d$Tempo, "%m"))

rot_periodo = vapply(REGIMES, function(r) sprintf("%d\u2013%d", r[1], r[2]), "")
d$periodo = NA_character_
for (i in seq_along(REGIMES))
  d$periodo[d$ano >= REGIMES[[i]][1] & d$ano <= REGIMES[[i]][2]] <- rot_periodo[i]
stopifnot(!anyNA(d$periodo))             # todo ano deve pertencer a um período
d$periodo = factor(d$periodo, levels = rot_periodo)

periodo_txt = sprintf("%s a %s", format(min(d$Tempo), "%m/%Y"),
                       format(max(d$Tempo), "%m/%Y"))
rot_base = sprintf("%s/%s = 100", meses_nome[as.integer(format(DATA_BASE, "%m"))],
                    format(DATA_BASE, "%Y"))


# 2. GRÁFICOS DA SÉRIE ---------------------------------------------------------

anos_marcas <- seq(ceiling(tsp(ipca_ts)[1] / 5) * 5,
                   floor(tsp(ipca_ts)[2] / 5) * 5, by = 5)

## 2.1 Taxa mensal
salvar_figura("serie_ipca", {
  plot(ipca_ts, type = "n", xaxt = "n", las = 1, xlab = "Ano",
       ylab = "Variação mensal (%)",
       main = "")
  grid(nx = NA, ny = NULL, col = "grey85", lty = 1)
  abline(h = 0, lty = 3, col = "grey40")
  lines(ipca_ts, lwd = 1.3, col = cor_s)
  axis(1, at = anos_marcas)
})


# 3. AUTOCORRELAÇÃO ------------------------------------------------------------
# as.numeric() faz o eixo sair em MESES (e não em anos); as linhas pontilhadas
# marcam as defasagens sazonais 12, 24, 36 e 48.

salvar_figura("ipca_acf_pacf", {
  par(mfrow = c(2, 1))
  acf(as.numeric(ipca_ts), lag.max = 48, las = 1,
      xlab = "Defasagem (meses)", ylab = "ACF",
      main = "")
  abline(v = c(12, 24, 36, 48), lty = 3, col = "grey70")
  pacf(as.numeric(ipca_ts), lag.max = 48, las = 1,
       xlab = "Defasagem (meses)", ylab = "PACF",
       main = "")
  abline(v = c(12, 24, 36, 48), lty = 3, col = "grey70")
}, altura = 6)


# 4. ESTACIONARIEDADE ----------------------------------------------------------
# ADF e PP: H0 = raiz unitária. KPSS: H0 = estacionária.
# As funções truncam o p-valor (ADF/PP em 0,01; KPSS em 0,10).
# ndiffs (teste KPSS) e nsdiffs: número de diferenças (comum e sazonal) sugerido.

raiz = function(x, nome) {
  data.frame(
    Serie   = nome,
    ADF     = fmt_p(suppressWarnings(adf.test(as.numeric(x)))$p.value, inf = TRUE),
    PP      = fmt_p(suppressWarnings(pp.test(as.numeric(x)))$p.value,  inf = TRUE),
    KPSS    = fmt_p(suppressWarnings(kpss.test(as.numeric(x)))$p.value, sup = TRUE),
    ndiffs  = ndiffs(x, test = "kpss"),
    nsdiffs = nsdiffs(x),
    stringsAsFactors = FALSE)
}

tab_raiz = rbind(raiz(ipca_ts, "Taxa mensal (%)"),
                  raiz(logi_ts, "Log-índice"))
names(tab_raiz) = c("Série", "ADF", "PP", "KPSS", "ndiffs", "nsdiffs")

cat("\nTestes de raiz unitária (valores-p):\n"); print(tab_raiz, row.names = FALSE)

escreve_tabela(
  tab_raiz, "tab_raiz",
  legenda = paste0("Testes de raiz unitária e número de diferenças sugerido, ", periodo_txt, "."),
  rotulo = "tab:raiz", digitos = c(NA, NA, NA, NA, 0, 0),
  nota = paste("Valores-p do ADF e do PP truncados em 0,01 e do KPSS em 0,10.",
               "H0 do ADF e do PP: raiz unitária; H0 do KPSS: estacionariedade em nível."))


# 5. TABELAS DESCRITIVAS -------------------------------------------------------

## 5.1 Total e por período
lista_p <- c(list(Total = d$taxa), split(d$taxa, d$periodo))
est_p   <- do.call(rbind, lapply(lista_p, estatisticas))
tab_periodos <- data.frame(
  Periodo = c("Total", rot_periodo),
  est_p[, c("N", "Media", "Mediana", "DP", "Min", "Max", "Assimetria", "Curtose")],
  row.names = NULL, check.names = FALSE)
names(tab_periodos) <- c("Período", "N", "Média", "Mediana", "Desv. pad.",
                         "Mín.", "Máx.", "Assimetria", "Curtose")

escreve_tabela(
  tab_periodos, "tab_periodos",
  legenda = paste0("Medidas descritivas da variação mensal do IPCA (\\%), total e por período, ",
                   periodo_txt, "."),
  rotulo = "tab:periodos", digitos = c(NA, 0, rep(2, 7)),
  nota = paste("Períodos definidos a priori. Assimetria e curtose (em excesso) calculadas",
               "pelos momentos amostrais."))

## 5.2 Por mês do ano
est_m <- do.call(rbind, lapply(split(d$taxa, d$mes), estatisticas))
tab_mes <- data.frame(Mes = meses_nome,
                      est_m[, c("N", "Media", "Mediana", "DP", "Min", "Max")],
                      row.names = NULL, check.names = FALSE)
names(tab_mes) <- c("Mês", "N", "Média", "Mediana", "Desv. pad.", "Mín.", "Máx.")

escreve_tabela(
  tab_mes, "tab_mes",
  legenda = paste0("Medidas descritivas da variação mensal do IPCA (\\%) por mês do ano, ",
                   periodo_txt, "."),
  rotulo = "tab:mes", digitos = c(NA, 0, rep(2, 5)))

## 5.3 Por ano (tabela longa; sugerida para o apêndice)
est_a <- do.call(rbind, lapply(split(d$taxa, d$ano), estatisticas))
tab_ano <- data.frame(Ano = rownames(est_a),
                      est_a[, c("N", "Media", "Mediana", "DP", "Min", "Max")],
                      row.names = NULL, check.names = FALSE)
names(tab_ano) <- c("Ano", "N", "Média", "Mediana", "Desv. pad.", "Mín.", "Máx.")

escreve_tabela(
  tab_ano, "tab_ano", longa = TRUE,
  legenda = paste0("Medidas descritivas da variação mensal do IPCA (\\%) por ano, ",
                   periodo_txt, "."),
  rotulo = "tab:ano", digitos = c(NA, 0, rep(2, 5)),
  nota = "O último ano pode conter menos de 12 observações (coluna N).")

## 5.4 Normalidade, autocorrelação, sazonalidade e variância por período
lb12 = Box.test(d$taxa, lag = 12, type = "Ljung-Box")
lb24 <- Box.test(d$taxa, lag = 24, type = "Ljung-Box")
kw   <- kruskal.test(taxa ~ factor(mes), data = d)
fk   <- fligner.test(taxa ~ periodo, data = d)

tab_testes = data.frame(
  Teste = c("Shapiro-Wilk", "Ljung-Box (12 defasagens)", "Ljung-Box (24 defasagens)",
            "Kruskal-Wallis (meses)", "Fligner-Killeen (períodos)"),
  H0 = c("Normalidade", "Ausência de autocorrelação", "Ausência de autocorrelação",
         "Distribuição igual entre os meses do ano",
         "Variância igual entre os períodos"),
  Estat = c(fmt_s(sw$statistic), fmt_s(lb12$statistic), fmt_s(lb24$statistic),
            fmt_s(kw$statistic), fmt_s(fk$statistic)),
  p = c(fmt_p(sw$p.value), fmt_p(lb12$p.value), fmt_p(lb24$p.value),
        fmt_p(kw$p.value), fmt_p(fk$p.value)),
  stringsAsFactors = FALSE)
names(tab_testes) <- c("Teste", "Hipótese nula", "Estatística", "Valor-p")

escreve_tabela(
  tab_testes, "tab_testes",
  legenda = paste0("Testes preliminares sobre a variação mensal do IPCA, ", periodo_txt, "."),
  rotulo = "tab:testes", digitos = rep(NA, 4),
  alinhar = c("l", "p{5.6cm}", "r", "r"),
  nota = paste("Os testes de Kruskal-Wallis e Fligner-Killeen supõem observações",
               "independentes; com autocorrelação, seus valores-p são aproximados."))

cat("\n--- Por período ---\n"); print(tab_periodos, row.names = FALSE, digits = 3)
cat("\n--- Por mês ---\n");     print(tab_mes, row.names = FALSE, digits = 3)
cat("\n--- Por ano ---\n");     print(tab_ano, row.names = FALSE, digits = 3)
cat("\n--- Testes preliminares ---\n"); print(tab_testes, row.names = FALSE)





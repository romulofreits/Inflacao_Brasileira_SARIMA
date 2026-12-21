# ==============================================================================
# 01_preprocessamento.R
# Importa o número-índice do IPCA (IBGE), valida, calcula a inflação mensal,
# reexpressa o índice com base no mês DATA_BASE e grava os dados processados.
#
# Entrada : dados/brutos/<ARQ_ENTRADA>   (coluna IPCA, de dez/1994 a out/2026)
# Saída   : dados/processados/DadosIPCAInflacao.csv  (leitura humana)
#           dados/processados/DadosIPCAInflacao.rds  (usado pelos outros scripts)
#           Período gravado: mês seguinte a DATA_BASE até DATA_FIM
#           (com a configuração atual, jan/1999 a out/2026)
#
# Usa apenas o R base.
# ==============================================================================

source("scripts/00_config.R")

# Confere se o 00_config.R tem as constantes de período desta versão
necessarias = c("DATA_ARQ_INICIO", "DATA_FIM", "DATA_BASE", "DATA_INICIO_AMOSTRA")
ausentes = necessarias[!vapply(necessarias, exists, logical(1))]
if (length(ausentes))
  stop("00_config.R desatualizado: faltam ", paste(ausentes, collapse = ", "),
       ". Substitua o bloco '# --- Período' pelo da versão mais recente.")


# 1. IMPORTAÇÃO E VALIDAÇÃO ----------------------------------------------------

arq_entrada = file.path(DIR_BRUTOS, ARQ_ENTRADA)

if (!file.exists(arq_entrada)) {
  achados = list.files(pattern = "sem_datas", recursive = TRUE, ignore.case = TRUE)
  stop("Arquivo não encontrado: ", arq_entrada,
       "\nDiretório de trabalho atual: ", getwd(),
       if (length(achados)) paste0("\nArquivos parecidos encontrados em: ",
                                   paste(achados, collapse = "; "))
       else "\nNenhum arquivo parecido foi encontrado a partir daqui.",
       "\nMova o CSV para ", DIR_BRUTOS, " ou ajuste DIR_BRUTOS/ARQ_ENTRADA no 00_config.R.")
}

ipca0 = read.csv2(arq_entrada, header = TRUE)

stopifnot("IPCA" %in% names(ipca0))
stopifnot(is.numeric(ipca0$IPCA))     # se vier texto, o separador decimal está errado
stopifnot(!anyNA(ipca0$IPCA), all(ipca0$IPCA > 0))

# As datas são geradas a partir do número de linhas (sem número fixo no código)
# e conferidas com o período esperado
datas = seq(DATA_ARQ_INICIO, by = "month", length.out = nrow(ipca0))
if (datas[length(datas)] != DATA_FIM)
  stop("O arquivo tem ", nrow(ipca0), " linhas; a partir de ", format(DATA_ARQ_INICIO),
       " elas terminam em ", format(datas[length(datas)]),
       ", mas DATA_FIM é ", format(DATA_FIM), ".",
       "\nDATA_ARQ_INICIO deve ser o PRIMEIRO mês do arquivo bruto (dez/1994), ",
       "e não o início da amostra modelada.")

cat("Observações importadas:", nrow(ipca0),
    "| de", format(datas[1]), "a", format(datas[length(datas)]), "\n")


# 2. PRÉ-PROCESSAMENTO ---------------------------------------------------------
# Observações:
#  - A inflação mensal é a razão entre o índice de um mês e o do mês anterior,
#    então NÃO depende da base do índice.
#  - O índice é reexpresso com DATA_BASE = 100 por conveniência (gráficos e
#    log-índice); isso não afeta a taxa. A coluna IPCA mantém o índice original.
#  - A taxa é calculada com o arquivo bruto completo e só depois os meses até
#    DATA_BASE são descartados: a taxa do primeiro mês gravado usa o índice do
#    próprio mês-base.

dados = data.frame(Tempo = datas, IPCA = ipca0$IPCA)

i_base = which(dados$Tempo == DATA_BASE)
stopifnot("DATA_BASE precisa ser um mês do arquivo bruto" = length(i_base) == 1)

dados$IPCABase = 100 * dados$IPCA / dados$IPCA[i_base]        # DATA_BASE = 100
dados$Inflacao = c(NA, diff(dados$IPCA) / head(dados$IPCA, -1))
dados$InflacaoPct = 100 * dados$Inflacao
dados$LogIndice = 100 * log(dados$IPCABase / 100)

# Conferências no arquivo bruto completo
stopifnot(isTRUE(all.equal(dados$IPCABase[i_base], 100)))
stopifnot(sum(is.na(dados$Inflacao)) == 1, is.na(dados$Inflacao[1]))
stopifnot(all(abs(dados$InflacaoPct[-1]) < 10))   # barreira contra erro de digitação

# Descarta os meses até DATA_BASE (inclusive)
n_desc = sum(dados$Tempo <= DATA_BASE)
dados = dados[dados$Tempo > DATA_BASE, ]
rownames(dados) = NULL

# Conferências nos dados gravados
primeiro_mes = seq(DATA_BASE, by = "month", length.out = 2)[2]
stopifnot(dados$Tempo[1] == primeiro_mes, dados$Tempo[nrow(dados)] == DATA_FIM)
stopifnot(!anyNA(dados$InflacaoPct), !anyNA(dados$LogIndice))
stopifnot(all(diff(dados$Tempo) > 0))                         # datas crescentes
# Coerência com a base: índice do 1º mês gravado = 100 * (1 + taxa do mês)
stopifnot(isTRUE(all.equal(dados$IPCABase[1], 100 * (1 + dados$Inflacao[1]))))

if (DATA_INICIO_AMOSTRA < dados$Tempo[1])
  warning("DATA_INICIO_AMOSTRA é anterior ao primeiro mês processado; ",
          "para incluir meses anteriores, mude DATA_BASE no 00_config.R.")

cat("\nMês-base:", format(DATA_BASE, "%m/%Y"), "(índice = 100) |",
    n_desc, "linhas anteriores ou iguais à base foram descartadas.\n")
cat("\nPrimeiras linhas:\n"); print(head(dados, 4))
cat("\nÚltimas linhas:\n");   print(tail(dados, 4))
cat("\nResumo da inflação mensal (%):\n"); print(summary(dados$InflacaoPct))


# 3. GRAVAÇÃO ------------------------------------------------------------------

arq_csv = file.path(DIR_PROC, ARQ_CSV_PROC)
arq_rds = file.path(DIR_PROC, ARQ_RDS_PROC)

write.csv2(dados, file = arq_csv, row.names = FALSE)
saveRDS(dados, file = arq_rds)

cat(sprintf("\nGravados %d registros (%s a %s):\n  %s\n  %s\n",
            nrow(dados), format(dados$Tempo[1], "%m/%Y"),
            format(dados$Tempo[nrow(dados)], "%m/%Y"), arq_csv, arq_rds))

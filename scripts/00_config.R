# ==============================================================================
# 00_config.R: configuração comum a todos os scripts do projeto
#
# Uso: na primeira linha de cada script,   source("00_config.R")
# Estrutura sugerida (trabalhe dentro de um Projeto do RStudio, para que os
# caminhos abaixo sejam sempre relativos à raiz do projeto):
#
#   projeto/
#   ├── 00_config.R
#   ├── 01_preprocessamento.R      lê dados/brutos, grava dados/processados
#   ├── 02_descritivas.R           tabelas e figuras descritivas
#   ├── 03_modelagem.R             ETS e ARIMA (treino/teste, origem móvel)
#   ├── dados/brutos/              arquivos originais (nunca editar à mão)
#   ├── dados/processados/         saídas do pré-processamento
#   ├── figuras/  tabelas/  saidas/
# ==============================================================================

# --- Pastas -------------------------------------------------------------------
DIR_BRUTOS = file.path("dados", "brutos")
DIR_PROC = file.path("dados", "processados")
DIR_FIG = "figuras"
DIR_TAB = "tabelas"
DIR_SAIDA = "saidas"

for (p in c(DIR_PROC, DIR_FIG, DIR_TAB, DIR_SAIDA))
  dir.create(p, showWarnings = FALSE, recursive = TRUE)

# --- Arquivos -----------------------------------------------------------------
ARQ_ENTRADA  = "IPCA_DEZ_1994_a_OUT_2026_sem_datas.csv"   # coluna: IPCA (número-índice)
ARQ_CSV_PROC = "DadosIPCAInflacao.csv"
ARQ_RDS_PROC = "DadosIPCAInflacao.rds"    # mantém as classes (Date, numeric)

# --- Período ------------------------------------------------------------------
# O arquivo bruto vai de dez/1994 a out/2026. O pré-processamento reexpressa o
# índice com DATA_BASE = 100 e grava apenas os meses POSTERIORES à base: a taxa
# do primeiro mês gravado usa o índice do mês-base, e tudo o que vem antes é
# descartado. Aqui: base dez/1998, dados processados de jan/1999 a out/2026
# (câmbio flutuante desde jan/1999 e metas de inflação desde jun/1999).
DATA_ARQ_INICIO = as.Date("1994-12-01")   # primeiro mês do arquivo bruto
DATA_FIM = as.Date("2026-10-01")   # último mês do arquivo bruto
DATA_BASE = as.Date("1998-12-01")   # mês-base do índice (= 100)

# Primeiro mês modelado: por padrão, o primeiro mês processado (jan/1999).
# Pode ser POSTERIOR a ele para uma análise de sensibilidade, nunca anterior.
DATA_INICIO_AMOSTRA = seq(DATA_BASE, by = "month", length.out = 2)[2]   # jan/1999

# --- Figuras ------------------------------------------------------------------
FORMATOS_FIG = c("pdf")   # "pdf" (vetorial) e/ou "png" (300 dpi)
LARG_FIG = 6.5        # largura em polegadas (≈ largura do texto)
ALT_FIG = 3.8        # altura padrão em polegadas
TITULO_NA_FIG = TRUE       # FALSE: sem título (use \caption no LaTeX)

set.seed(2026)


# --- Funções auxiliares -------------------------------------------------------

# Instala (se faltar) e carrega pacotes
usar_pacotes = function(pacotes) {
  faltam = setdiff(pacotes, rownames(installed.packages()))
  if (length(faltam)) install.packages(faltam)
  invisible(lapply(pacotes, library, character.only = TRUE))
}

# Vetor + datas mensais -> objeto ts (frequência 12)
para_ts = function(datas, valores) {
  ts(valores,
     start = c(as.integer(format(datas[1], "%Y")),
               as.integer(format(datas[1], "%m"))),
     frequency = 12)
}

# Lê o arquivo processado e monta a série a ser modelada.
# Devolve list(dados = data.frame completo, base = Tempo/y, y = objeto ts)
monta_serie = function(serie = SERIE, inicio = DATA_INICIO_AMOSTRA) {
  arq = file.path(DIR_PROC, ARQ_RDS_PROC)
  if (!file.exists(arq))
    stop("Arquivo processado não encontrado: ", arq,
         "\nRode antes o 01_pre_preprocessamento.R.")
  dados = readRDS(arq)
  base = switch(
    serie,
    taxa = data.frame(Tempo = dados$Tempo, y = dados$InflacaoPct),
    log_indice = data.frame(Tempo = dados$Tempo, y = dados$LogIndice),
    stop("SERIE deve ser 'taxa' ou 'log_indice'")
  )
  base = base[base$Tempo >= inicio, ]
  list(dados = dados, base = base, y = para_ts(base$Tempo, base$y))
}

# Executa o código de plotagem na tela e o salva em DIR_FIG nos formatos pedidos
salvar_figura = function(nome, expr, largura = LARG_FIG, altura = ALT_FIG,
                          formatos = FORMATOS_FIG, mostrar = TRUE) {
  expr = substitute(expr)
  if (mostrar) {                                   # visualização no RStudio
    eval(expr, parent.frame())
    par(mfrow = c(1, 1))
  }
  for (fmt in formatos) {
    arq = file.path(DIR_FIG, paste0(nome, ".", fmt))
    if (fmt == "pdf") {
      if (capabilities("cairo")) cairo_pdf(arq, width = largura, height = altura, pointsize = 10)
      else pdf(arq, width = largura, height = altura, pointsize = 10)
    } else if (fmt == "png") {
      png(arq, width = largura, height = altura, units = "in", res = 300, pointsize = 10)
    } else stop("Formato não suportado: ", fmt)
    tryCatch({
      par(mar = c(4.2, 4.5, if (TITULO_NA_FIG) 3 else 1, 1))
      eval(expr, parent.frame())
    }, finally = dev.off())                        # fecha o arquivo mesmo com erro
  }
  invisible(file.path(DIR_FIG, paste0(nome, ".", formatos)))
}

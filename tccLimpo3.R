library(mcdabench)
library(DescTools)

# Define a pasta dos arquivos
setwd("~/Documentos/ArquivosR/")

# ---- Arquivos de entrada (dados do Janderson, LEIAME de 2026-11-04) -------------
pasta_dados <- "dados_topsis_avaliacao_2026-11-04"   # subpasta dentro de ArquivosR

# Orientação do professor (2026-11-05): usar só as métricas BRUTAS (filtradas descartadas)
arquivo_avaliacoes <- file.path(pasta_dados, "avaliacoes_especialistas.csv")
arquivo_por_dia    <- file.path(pasta_dados, "metricas_topsis_brutas_199.csv")  # m1..m8 por dia
arquivo_amostra    <- file.path(pasta_dados, "ativos_amostra_199.csv")          # totais dos 3 dias (plataforma)
arquivo_portas     <- file.path(pasta_dados, "portas_por_ativo_199.csv")        # detalhe por porta, 3 dias

arquivos <- c(arquivo_avaliacoes, arquivo_por_dia, arquivo_amostra, arquivo_portas)

# confere antes de ler: mostra qual arquivo está faltando, se for o caso
faltando <- arquivos[!file.exists(arquivos)]
if (length(faltando) > 0) {
  stop("Arquivo(s) não encontrado(s): ", paste(faltando, collapse = ", "),
       "\nConteúdo da pasta: ", paste(list.files(pasta_dados), collapse = ", "))
}

# ---- Consenso dos especialistas (lido do CSV) ------------------------------------
avaliacoes <- read.csv(arquivo_avaliacoes)

head(avaliacoes)   # primeiras linhas
dim(avaliacoes)    # deve ser 350 linhas (7 especialistas x 50 ativos)

# matriz: linhas = especialistas, colunas = ativos (em ordem alfabética)
rankings_especialistas <- tapply(
  avaliacoes$Posicao,
  list(avaliacoes$Especialista, avaliacoes$Dispositivo),
  sum
)

# E01 ranqueou em ordem alfabética (ver analise-rankings): fica de fora.
# A análise de sensibilidade sem o E02 roda AUTOMATICAMENTE no fim do script (seção
# "ANÁLISE DE SENSIBILIDADE"). Só use SEM_E02 <- TRUE antes do source() se quiser refazer
# a análise INTEIRA sem o E02 (resultados em pastas com o sufixo "_sem_E02").
SEM_E02    <- isTRUE(get0("SEM_E02"))
excluidos  <- c("E01", if (SEM_E02) "E02")
sufixo_e02 <- if (SEM_E02) "_sem_E02" else ""
rankings_especialistas <- rankings_especialistas[!rownames(rankings_especialistas) %in% excluidos, ]
cat("Especialistas no consenso:", paste(rownames(rankings_especialistas), collapse = ", "), "\n")

# soma de rankings; empate -> ordem alfabética (as colunas já estão ordenadas)
consenso <- rank(colSums(rankings_especialistas), ties.method = "first")
ativos_avaliados <- names(consenso)

# ---- Leitura das métricas (janela de 3 dias) ---------------------------------------
# Contagens (m1, m2, m4, m6): soma dos dias.
# REVISÃO 07/11 (professor + Janderson): a antiga m7 (portas de alto risco) foi unificada
# com m5 (as portas dela já estão na lista de críticas) e deixou de existir. Ficam 7 métricas:
#   m1..m6 iguais; a antiga m8 (portas distintas) foi RENUMERADA para m7.
#   (nos CSVs do Janderson a coluna continua se chamando m8)
# Itens distintos (m3, m5, m7): não podem ser somados; valor dos 3 dias:
#   m5 -> Portas_importantes da plataforma (valor exato dos 3 dias; já inclui a antiga m7)
#   m7 -> (antiga m8) máximo diário da coluna m8 do arquivo por dia; conferido:
#         Spearman 0,996 com o valor calculado do detalhe por porta
#   m3 -> não há valor exato dos 3 dias nos arquivos:
#         fonte_m3 = "plataforma" usa Hosts_internos (definição pode diferir: VScanner/externos)
#         fonte_m3 = "maximo"     usa o máximo diário
ler_metricas <- function(ativos_avaliados, fonte_m3 = c("plataforma", "maximo")) {
  fonte_m3 <- match.arg(fonte_m3)
  
  # 1. Métricas por dia: só os ativos avaliados
  por_dia <- read.csv(arquivo_por_dia, colClasses = c(Dia = "character"))
  por_dia <- por_dia[por_dia$Dispositivo %in% ativos_avaliados, ]
  
  agrupar <- function(colunas, funcao) {
    resultado <- aggregate(por_dia[colunas],
                           by  = list(Dispositivo = por_dia$Dispositivo),
                           FUN = funcao)
    resultado[match(ativos_avaliados, resultado$Dispositivo), colunas, drop = FALSE]
  }
  soma   <- agrupar(c("m1", "m2", "m4", "m6"), sum)
  maximo <- agrupar(c("m3", "m8"), max)
  
  # 2. Totais da plataforma (3 dias)
  amostra <- read.csv(arquivo_amostra, fileEncoding = "UTF-8-BOM")
  amostra <- amostra[match(ativos_avaliados, amostra$Dispositivo), ]
  
  matriz <- cbind(
    m1 = soma$m1,
    m2 = soma$m2,
    m3 = if (fonte_m3 == "plataforma") amostra$Hosts_internos else maximo$m3,
    m4 = soma$m4,
    m5 = amostra$Portas_importantes,
    m6 = soma$m6,
    m7 = maximo$m8          # antiga m8 (portas distintas), renumerada
  )
  rownames(matriz) <- ativos_avaliados
  
  # order: returns a permutation wich rearranges its first argument into an ascending or descending order.
  # linhas em ordem alfabética: o desempate "first" fica alfabético, igual a regra usada no ranking do consenso
  matriz <- matriz[order(rownames(matriz)), , drop = FALSE]
  
  stopifnot(
    "Faltam ativos avaliados nas métricas" = setequal(rownames(matriz), ativos_avaliados),
    "A matriz tem valores ausentes (NA)"   = !anyNA(matriz),
    # conferência do LEIAME: soma diária de m4 e m6 = totais brutos da plataforma
    "m4 somado não bate com a plataforma"  = all(soma$m4 == amostra$Fluxos_portas_importantes),
    "m6 somado não bate com a plataforma"  = all(soma$m6 == amostra$Trafego_portas_importantes_bytes)
  )
  
  # zeros: com o WPM fora, os demais métodos aceitam zero; só avisa
  zeros <- colSums(matriz <= 0)
  if (any(zeros > 0)) {
    warning("Critérios com zeros -> ",
            paste(names(zeros)[zeros > 0], "(", zeros[zeros > 0], "ativos)", collapse = ", "))
  }
  
  matriz
}

# ---- AHP ---------------------------------------------------------------------------
# O ahp() do mcdabench calcula o autovetor principal de UMA matriz de comparações par a par
# (pesos/prioridades); ele não recebe a matriz de decisão. O AHP completo é montado aqui:
#   Etapa 1 (critérios): todos igualmente importantes -> matriz de comparações toda 1;
#                        o ahp() devolve pesos iguais (1/n), com consistência perfeita.
#   Etapa 2 (alternativas, em cada critério): comparação = razão entre os valores medidos,
#                        a_ik = x_i / x_k. Essa matriz é perfeitamente consistente, e seu
#                        autovetor principal é x / sum(x) (Saaty).
#   Prioridade global = soma das prioridades por critério, ponderada pelos pesos da etapa 1.

# Prioridades das alternativas num critério.
# Usa o ahp() da biblioteca; se o critério tiver zero (a razão não é definida) ou se o ahp()
# falhar, usa a forma fechada x / sum(x), que é o autovetor dessa matriz consistente.
prioridades_criterio <- function(x, nome = "") {
  forma_fechada <- x / sum(x)
  if (any(x <= 0)) {
    message(sprintf("  AHP %s: há zero no critério -> forma fechada x/sum(x)", nome))
    return(forma_fechada)
  }
  pela_biblioteca <- tryCatch(
    as.numeric(Re(ahp(outer(x, x, "/"), method = "maxeig")$weights)),
    error = function(e) {
      message(sprintf("  AHP %s: ahp() falhou (%s) -> forma fechada", nome, conditionMessage(e)))
      NULL
    }
  )
  if (is.null(pela_biblioteca)) return(forma_fechada)
  
  # conferência: o autovetor da biblioteca deve coincidir com a forma fechada
  diferenca <- max(abs(pela_biblioteca - forma_fechada))
  if (diferenca > 1e-6) {
    warning(sprintf("AHP %s: ahp() difere da forma fechada (dif. máx. %.2g); usando a forma fechada",
                    nome, diferenca))
    return(forma_fechada)
  }
  pela_biblioteca
}

# AHP completo (mesma assinatura dos outros métodos chamados direto)
ahp_alternativas <- function(dmatrix, bcvec, weights, ...) {
  n_criterios <- ncol(dmatrix)
  
  # Etapa 1: pesos dos critérios pelo ahp() (todas as comparações = 1)
  pesos_ahp <- as.numeric(Re(ahp(matrix(1, n_criterios, n_criterios), method = "maxeig")$weights))
  
  # Etapa 2: prioridades das alternativas em cada critério (linhas = ativos, colunas = critérios)
  prioridades <- sapply(seq_len(n_criterios), function(j)
    prioridades_criterio(dmatrix[, j], colnames(dmatrix)[j]))
  
  global <- as.numeric(prioridades %*% pesos_ahp)
  list(pesos = pesos_ahp, prioridades = prioridades, global = global,
       rank = rank(-global, ties.method = "average"))
}

# define os metodos (orientação do professor, 05/11): os métodos do texto (Seção 2.4.2)
# mais o FUCA.
#   nome   = nome(s) do método no methodbench()
#   funcao = função chamada direto (para métodos que o methodbench não roda ou não repassa
#            os parâmetros: AHP, PROMETHEE II e ELECTRE III)
#   params = parâmetros fixos; os que dependem da matriz são definidos na execução
metodos <- list(
  TOPSIS     = list(nome = "topsis", params = list(normethod = "vector")),
  SAW        = list(nome = "wsm",    params = list(normethod = "maxmin")),   # SAW = WSM
  AHP        = list(nome = "ahp",    funcao = ahp_alternativas, params = list()),
  VIKOR      = list(nome = "vikor",  params = list(normethod = "maxmin", v = 0.5)),
  PROMETHEE2 = list(nome = "promethee2", funcao = promethee2, params = list()),
  ELECTRE3   = list(nome = "electre3",   funcao = electre3,   params = list()),
  FUCA       = list(nome = "fuca",   params = list())
)

# PROMETHEE II: função de preferência do Tipo I (critério usual, Brans & Vincke, 1985).
# Os limiares de indiferença e de preferência devem ser definidos pelo decisor; como não há
# limiares definidos para estas métricas, usa-se o único tipo sem parâmetro: qualquer diferença
# positiva gera preferência estrita. O 'thr' é passado só para o pacote não aplicar o seu
# limiar padrão (global); com prefuncs = "usual" ele não é usado no cálculo.
parametros_promethee2 <- function(matriz) {
  list(prefuncs = "usual",
       thr      = lapply(seq_len(ncol(matriz)), function(j) list(p = diff(range(matriz[, j])))))
}

# ELECTRE III: mesmo princípio (Roy): sem limiares definidos pelo decisor,
#   q (indiferença) = 0, p (preferência) = valor desprezível (evita divisão por zero em p - q),
#   v (veto) maior que qualquer diferença possível -> sem veto.
# Formato exigido pelo electre3(): uma lista por critério, cada uma com o valor nomeado,
# ex.: q = list(list(q = 0), list(q = 0), ...)   (o código do pacote lê q[[k]]$q)
parametros_electre3 <- function(matriz) {
  amplitude <- apply(matriz, 2, function(x) diff(range(x)))
  list(q = lapply(seq_len(ncol(matriz)), function(j) list(q = 0)),
       p = lapply(seq_len(ncol(matriz)), function(j) list(p = 1e-6)),
       v = lapply(seq_len(ncol(matriz)), function(j) list(v = 2 * amplitude[j] + 1)))
}

# tenta rodas um métodos testando cada escrita possivel do nome
# devolve o ranking (com o nome de cada ativo) ou NULL se todos falharem
rodar_metodo <- function(nomes_possiveis, params, matriz_decisao, pesos, funcao = NULL){
  todos_beneficio <- rep(1, ncol(matriz_decisao))
  
  tentar <- function(nome){
    # métodos com 'funcao' (PROMETHEE II, ELECTRE III) são chamados direto
    if (!is.null(funcao)) {
      resultado <- do.call(funcao, c(list(dmatrix = matriz_decisao,
                                          bcvec   = todos_beneficio,
                                          weights = pesos),
                                     params))
      return(setNames(as.numeric(resultado$rank), rownames(matriz_decisao)))
    }
    
    resultado <- methodbench(
      dmatrix = matriz_decisao,
      bcvec = todos_beneficio,
      weights = pesos,
      mcdm = nome,
      params = setNames(list(params), nome)
    )
    linha <- as.matrix(resultado$rankmat)[1, ]
    setNames(as.numeric(linha), names(linha))
  }
  
  for (nome in nomes_possiveis) {
    ranking <- tryCatch(
      tentar(nome),
      error = function(e) {
        message(sprintf("  '%s' falhou: %s", nome, conditionMessage(e)))
        NULL
      }
    )
    if (!is.null(ranking)) return(ranking)
  }
  NULL
}

# toda todos os metodos e retorna a matriz de rankings
# uma linha por metodo, uma coluna por ativo (empate -> ordem alfabética).
gerar_rankings <- function(matriz_decisao, pesos, metodos) {
  rankings <- list()
  
  for (metodo in names(metodos)) {
    config  <- metodos[[metodo]]
    ranking <- rodar_metodo(config$nome, config$params, matriz_decisao, pesos, config$funcao)
    
    if (!is.null(ranking)) {
      rankings[[metodo]] <- rank(ranking, ties.method = "first")
    }
  }
  
  falharam <- setdiff(names(metodos), names(rankings))
  if (length(falharam) > 0) {
    warning("Métodos ignorados (falharam): ", paste(falharam, collapse = ", "))
  }
  if (length(rankings) == 0) {
    stop("Nenhum método rodou: confira a matriz de decisão e os parâmetros.")
  }
  
  matriz_rankings <- do.call(rbind, rankings)
  colnames(matriz_rankings) <- rownames(matriz_decisao)
  matriz_rankings
}

# para rodar testes:
# teste <- rodar_metodo("topsis", list(normethod = "vector"), matriz_decisao, pesos)
# head(teste)

# WS (Sałabun & Urbaniak, 2020) removido (orientação do professor): com 50 alternativas e
# peso 2^-posição, ele mede quase só o topo e fica saturado. Medida única: Spearman.

# interpretacao dos coeficientes
# funcao generica: recebe os limites das faixas e os rotulos de cada uma
classificar <- function(valor, limites, rotulos) {
  as.character(
    cut(valor, c(-Inf, limites, Inf), labels = rotulos, right = FALSE)
  )
}

# w de Kendal: Landis & Koch (1977), mesma tabela do pacote effectsize
interpretar_w <- function(w){
  classificar(
    w,
    limites = c(0.20, 0.40, 0.60, 0.80),
    rotulos = paste(
      "concordância",
      c(
        "leve",
        "razoável",
        "moderada",
        "substancial",
        "quase perfeita"
      )
    )
  )
}

# spearman:  Wicklin (2023), convertido de Schober, Boer & Schwarte (2018)
interpretar_spearman <- function(rho) {
  rotulo <- classificar(abs(rho),
                        limites = c(0.10, 0.38, 0.68, 0.89),
                        rotulos = paste(
                          "correlação",
                          c(
                            "desprezível",
                            "fraca",
                            "moderada",
                            "forte",
                            "muito forte")
                        )
  )
  
  invertido <- rho < 0 & abs(rho) >= 0.10
  ifelse(invertido, paste(rotulo, "(NEGATIVA: ranking invertido)"), rotulo)
}

# formatacao
# 3 casas decimais com virgula, para as frases do relatorio
fmt <- function(x) formatC(x, format = "f", digits = 3, decimal.mark = ",")

# rankspearman() e rankwssim() podem devolver uma matriz, um data frame ou uma lista de tabelas (algumas como texto arredondado)
# funcao extrai a linha 'linha' nas colunas 'colunas', preferindo tabelas numericas (precisão completa)
extrair_linha <- function(resultado, linha, colunas) {
  eh_tabela   <- function(x) is.matrix(x) || is.data.frame(x)
  eh_numerica <- function(tabela) all(sapply(as.data.frame(tabela), is.numeric))
  tem_posicao <- function(tabela) {
    linha %in% rownames(tabela) && all(colunas %in% colnames(tabela))
  }
  
  # sempre trabalhar com uma lista de tabelas
  tabelas <- if (eh_tabela(resultado)) list(resultado) else resultado
  tabelas <- Filter(eh_tabela, tabelas)
  
  # tabelas numéricas primeiro, as de texto depois
  numericas <- sapply(tabelas, eh_numerica)
  tabelas   <- c(tabelas[numericas], tabelas[!numericas])
  
  # devolve a primeira tabela que tem a linha e as colunas, sem NA
  for (tabela in tabelas) {
    tabela <- as.matrix(tabela)
    if (!tem_posicao(tabela)) next
    
    valores <- suppressWarnings(as.numeric(tabela[linha, colunas]))
    if (!anyNA(valores)) return(setNames(valores, colunas))
  }
  
  stop("Linha '", linha, "' não encontrada em nenhuma tabela do resultado.")
}


### Mecher aqui <--------------------
# O pacote arredonda para 2 casas: o erro máximo de arredondamento é 0,005.
TOLERANCIA_ARREDONDAMENTO <- 0.0051

# Lê a linha CONSENSO do resultado do pacote; devolve NA se não conseguir.
tentar_extrair <- function(resultado_pacote, metodos) {
  tryCatch(
    extrair_linha(resultado_pacote, "CONSENSO", metodos),
    error = function(e) rep(NA_real_, length(metodos))
  )
}

# Avisa se o valor calculado diferir do pacote além do arredondamento.
avisar_se_diferente <- function(calculado, pacote, nome, dica) {
  if (all(is.na(pacote))) {
    warning(nome, ": não foi possível ler o resultado do pacote para conferência.")
  } else if (any(abs(calculado - pacote) > TOLERANCIA_ARREDONDAMENTO, na.rm = TRUE)) {
    warning(nome, " calculado difere do pacote: ", dica, ".")
  }
}

# Compara cada ranking (uma linha por método) com o consenso.
# Devolve uma tabela com o Spearman, ordenada do mais ao menos parecido.
comparar_com_consenso <- function(rankings, consenso) {
  rankings   <- rankings[, names(consenso), drop = FALSE]   # mesma ordem de ativos
  referencia <- as.numeric(consenso)
  metodos    <- rownames(rankings)
  
  # --- Valor principal (precisão completa) ---
  spearman <- apply(rankings, 1, cor, y = referencia, method = "spearman")
  
  # --- Conferência com o mcdabench ---
  todos           <- rbind(rankings, CONSENSO = referencia)
  spearman_pacote <- tentar_extrair(rankspearman(todos), metodos)
  avisar_se_diferente(spearman, spearman_pacote, "Spearman",
                      "confira a saída de rankspearman()")
  
  # --- Tabela final ---
  tabela <- data.frame(
    metodo          = metodos,
    spearman        = round(spearman, 3),
    interp_spearman = interpretar_spearman(spearman),
    spearman_pacote = round(spearman_pacote, 3),   # só para conferência
    row.names       = NULL
  )
  tabela[order(tabela$spearman, decreasing = TRUE), ]
}


# ---- Funções de relatório -------------------------------------------------------

titulo <- function(texto) cat("\n----", texto, "----\n")

# Uma frase por linha da tabela (sprintf já funciona com vetores: não precisa de laço)
relatar <- function(tabela, prefixo = "do") {
  frases <- sprintf(
    paste("O coeficiente de Spearman entre o ranking %s %s e o ranking de consenso",
          "é %s, o que sugere %s."),
    prefixo, tabela$metodo,
    fmt(tabela$spearman), tabela$interp_spearman
  )
  writeLines(frases)
}

# W de Kendall entre os métodos (KendallW espera avaliadores nas colunas)
relatar_kendall <- function(rk_metodos) {
  w <- KendallW(t(rk_metodos), correct = FALSE)
  cat(sprintf("\nO coeficiente W de Kendall entre os rankings dos %d MCDMs é %s, o que sugere %s.\n",
              nrow(rk_metodos), fmt(w), interpretar_w(w)))
  w
}


# Desenha o heatmap na tela e salva uma cópia em PNG
salvar_heatmap <- function(rk_metodos, arquivo) {
  desenhar <- function() rankheatmap(rk_metodos, colpal = 1, cellnotes = TRUE, tcol = "black")
  desenhar()
  png(arquivo, width = 2400, height = 1400, res = 150)
  on.exit(dev.off())
  desenhar()
}

# Agrega os rankings dos métodos, sem empates (posições inteiras de 1 a n)
agregar_rankings <- function(rk_metodos) {
  agregado     <- rankaggregate(rk_metodos, topk = 3, tiesmethod = "first")
  preferencias <- agregado$preference_ranking
  rk_agregado  <- t(apply(preferencias, 1, rank, ties.method = "first"))
  colnames(rk_agregado) <- colnames(preferencias)
  rk_agregado
}

# Destaca a agregação por Borda (procura pelo nome, sem depender da grafia exata)
relatar_borda <- function(tabela_agreg) {
  titulo("Agregação por Borda vs consenso")
  linha_borda <- grep("borda", tabela_agreg$metodo, ignore.case = TRUE)
  
  if (length(linha_borda) == 0) {
    cat("Linha do Borda não encontrada. Agregações disponíveis:",
        paste(tabela_agreg$metodo, collapse = ", "), "\n")
  } else {
    relatar(tabela_agreg[linha_borda, ], prefixo = "da agregação")
  }
}

salvar_resultados <- function(pasta, rk_metodos, rk_agregado, tabela_mcdm, tabela_agreg) {
  caminho <- function(arquivo) file.path(pasta, arquivo)
  write.csv(t(rk_metodos), caminho("rankings_mcdm.csv"))
  write.csv(rk_agregado,   caminho("rankings_agregados.csv"))
  write.csv(tabela_mcdm,   caminho("mcdm_vs_consenso.csv"),      row.names = FALSE)
  write.csv(tabela_agreg,  caminho("agregacao_vs_consenso.csv"), row.names = FALSE)
}

# ---- Análises complementares ------------------------------------------------------

# Especialistas: cada um comparado ao consenso dos OUTROS (sem ele próprio).
# Dá o "teto humano": quanto um especialista típico concorda com os demais.
comparar_especialistas <- function(rankings_especialistas) {
  especialistas <- rownames(rankings_especialistas)
  
  spearman_loo <- sapply(seq_along(especialistas), function(i) {
    outros          <- colSums(rankings_especialistas[-i, , drop = FALSE])
    consenso_outros <- rank(outros, ties.method = "first")
    cor(rankings_especialistas[i, ], consenso_outros, method = "spearman")
  })
  
  correlacoes <- cor(t(rankings_especialistas), method = "spearman")
  w_esp       <- KendallW(t(rankings_especialistas), correct = FALSE)   # avaliadores nas colunas
  
  titulo("Especialistas: cada um vs consenso dos outros")
  tabela <- data.frame(especialista    = especialistas,
                       spearman        = round(spearman_loo, 3),
                       interp_spearman = interpretar_spearman(spearman_loo),
                       row.names       = NULL)
  print(tabela, row.names = FALSE)
  cat(sprintf("\nW de Kendall entre os %d especialistas: %s (%s)\n",
              length(especialistas), fmt(w_esp), interpretar_w(w_esp)))
  cat(sprintf("Spearman médio entre pares de especialistas: %s\n",
              fmt(mean(correlacoes[upper.tri(correlacoes)]))))
  
  list(tabela = tabela, w = w_esp, correlacoes = correlacoes)
}

# Quantos dos k primeiros do consenso cada ranking também colocou entre os k primeiros.
acertos_topo <- function(rankings, consenso, ks = c(10, 25)) {   # top 10 e 25 (professor)
  rankings <- rankings[, names(consenso), drop = FALSE]   # mesma ordem de ativos
  acertos  <- sapply(ks, function(k)
    apply(rankings, 1, function(r) sum(r <= k & consenso <= k)))
  acertos  <- matrix(acertos, nrow = nrow(rankings),
                     dimnames = list(rownames(rankings), paste0("top", ks)))
  data.frame(metodo = rownames(acertos), acertos, row.names = NULL)
}

# Linha de base: ranquear por UM critério só (maior valor = mais crítico).
rankings_por_criterio <- function(matriz_decisao) {
  rk <- t(apply(matriz_decisao, 2, function(x) rank(-x, ties.method = "first")))
  colnames(rk) <- rownames(matriz_decisao)
  rk
}

# Ativos com maior diferença entre o método e o consenso (positivo = método pôs mais abaixo).
maiores_erros <- function(rankings, consenso, metodos, n = 6) {
  metodos <- intersect(metodos, rownames(rankings))
  do.call(rbind, lapply(metodos, function(m) {
    posicao <- rankings[m, names(consenso)]
    erro    <- posicao - consenso
    ordem   <- order(abs(erro), decreasing = TRUE)[seq_len(n)]
    data.frame(metodo   = m,
               ativo    = names(consenso)[ordem],
               consenso = as.numeric(consenso[ordem]),
               posicao  = as.numeric(posicao[ordem]),
               erro     = as.numeric(erro[ordem]),
               row.names = NULL)
  }))
}

analisar_extras <- function(matriz_decisao, rk_metodos, rk_agregado, consenso, pasta_saida) {
  # Acerto do topo: métodos, agregações e critérios isolados
  rk_criterios <- rankings_por_criterio(matriz_decisao)
  topo <- rbind(
    cbind(tipo = "metodo",   acertos_topo(rk_metodos,   consenso)),
    cbind(tipo = "agregacao", acertos_topo(rk_agregado,  consenso)),
    cbind(tipo = "criterio", acertos_topo(rk_criterios, consenso))
  )
  titulo("Acertos no topo (quantos do top-k do consenso o ranking também pôs no top-k)")
  print(topo, row.names = FALSE)
  
  # Linha de base: cada critério sozinho vs consenso
  tabela_criterios <- comparar_com_consenso(rk_criterios, consenso)
  titulo("Linha de base: cada critério sozinho vs consenso")
  print(tabela_criterios[, c("metodo", "spearman", "interp_spearman")], row.names = FALSE)
  
  # Onde os métodos mais erram (representantes de cada família)
  erros <- maiores_erros(rk_metodos, consenso, metodos = c("FUCA", "SAW", "TOPSIS"))
  metricas_erros <- matriz_decisao[erros$ativo, , drop = FALSE]   # métricas de cada ativo,
  rownames(metricas_erros) <- NULL                                 # para interpretar o erro
  erros <- cbind(erros, metricas_erros)
  titulo("Maiores erros (erro = posição do método - posição do consenso)")
  print(erros, row.names = FALSE)
  
  write.csv(topo,             file.path(pasta_saida, "acertos_topo.csv"),        row.names = FALSE)
  write.csv(tabela_criterios, file.path(pasta_saida, "criterios_vs_consenso.csv"), row.names = FALSE)
  write.csv(erros,            file.path(pasta_saida, "maiores_erros.csv"),       row.names = FALSE)
  
  list(topo = topo, tabela_criterios = tabela_criterios, erros = erros)
}

# ---- Análise completa -----------------------------------------------------------
analisar <- function(matriz_decisao, pesos, metodos, consenso, pasta_saida) {
  dir.create(pasta_saida, showWarnings = FALSE)
  
  # 1. Um ranking por método
  rk_metodos <- gerar_rankings(matriz_decisao, pesos, metodos)
  
  # 2. Os métodos concordam entre si?
  w <- relatar_kendall(rk_metodos)
  
  # 3. Cada método vs consenso dos especialistas
  tabela_mcdm <- comparar_com_consenso(rk_metodos, consenso)
  titulo("Cada MCDM vs consenso")
  relatar(tabela_mcdm)
  cat("\nTabela auxiliar (ordenada por Spearman):\n")
  print(tabela_mcdm, row.names = FALSE)
  
  # 4. Heatmap dos rankings
  salvar_heatmap(rk_metodos, file.path(pasta_saida, "heatmap_rankings.png"))
  
  # 5. Spearman entre os métodos (complementar)
  comparacao <- rankcompare(rk_metodos, nperms = 100, nboot = 100,
                            entropyopt = "jsd", alpha = 0.05,
                            padjmethod = "fdr", biplot = FALSE)
  titulo("Matriz de correlação de Spearman entre os MCDMs (complementar)")
  print(comparacao$src)
  
  # 6. Agregação dos métodos vs consenso
  rk_agregado  <- agregar_rankings(rk_metodos)
  tabela_agreg <- comparar_com_consenso(rk_agregado, consenso)
  relatar_borda(tabela_agreg)
  titulo("Todas as agregações vs consenso (auxiliar)")
  cat("(TOPK3 só é informativo no topo: abaixo da posição 3 o desempate é alfabético)\n")
  print(tabela_agreg, row.names = FALSE)
  
  # 7. Salva os resultados
  salvar_resultados(pasta_saida, rk_metodos, rk_agregado, tabela_mcdm, tabela_agreg)
  
  # 8. Análises complementares: topo, linha de base por critério e maiores erros
  extras <- analisar_extras(matriz_decisao, rk_metodos, rk_agregado, consenso, pasta_saida)
  
  invisible(c(list(rankings = rk_metodos, rk_agregado = rk_agregado, tabela_mcdm = tabela_mcdm,
                   tabela_agreg = tabela_agreg, w = w), extras))
}

# ---- Análise de sensibilidade -------------------------------------------------------
# Testa se a conclusão se mantém quando muda uma escolha que poderia ter sido outra.

# Consenso = soma das posições; empate -> ordem alfabética (colunas já em ordem alfabética)
montar_consenso <- function(rankings_esp) {
  rank(colSums(rankings_esp), ties.method = "first")
}

# Compara os mesmos rankings com dois consensos: Spearman e acertos no topo, lado a lado
comparar_dois_consensos <- function(rankings, consenso_a, consenso_b, rotulos = c("com", "sem")) {
  sp_a <- comparar_com_consenso(rankings, consenso_a)
  sp_b <- comparar_com_consenso(rankings, consenso_b)
  tp_a <- acertos_topo(rankings, consenso_a)
  tp_b <- acertos_topo(rankings, consenso_b)
  
  metodos <- rownames(rankings)
  pegar   <- function(tabela, coluna) tabela[[coluna]][match(metodos, tabela$metodo)]
  
  tabela <- data.frame(metodo = metodos)
  tabela[[paste0("spearman_", rotulos[1])]] <- pegar(sp_a, "spearman")
  tabela[[paste0("spearman_", rotulos[2])]] <- pegar(sp_b, "spearman")
  tabela$diferenca <- round(tabela[[3]] - tabela[[2]], 3)
  tabela[[paste0("top10_", rotulos[1])]] <- pegar(tp_a, "top10")
  tabela[[paste0("top10_", rotulos[2])]] <- pegar(tp_b, "top10")
  tabela[[paste0("top25_", rotulos[1])]] <- pegar(tp_a, "top25")
  tabela[[paste0("top25_", rotulos[2])]] <- pegar(tp_b, "top25")
  tabela[order(tabela[[3]], decreasing = TRUE), ]
}

# Sensibilidade 1: o consenso muda se um especialista sair?
sensibilidade_sem_especialista <- function(especialista, rankings_esp, rk_metodos,
                                           rk_agregado, consenso, pasta) {
  rk_esp_sem   <- rankings_esp[rownames(rankings_esp) != especialista, , drop = FALSE]
  consenso_sem <- montar_consenso(rk_esp_sem)[names(consenso)]
  
  titulo(sprintf("SENSIBILIDADE: consenso sem o %s", especialista))
  cat(sprintf("Especialistas no consenso alternativo: %s\n",
              paste(rownames(rk_esp_sem), collapse = ", ")))
  cat(sprintf("Spearman entre o consenso com e sem o %s: %s\n", especialista,
              fmt(cor(consenso, consenso_sem, method = "spearman"))))
  for (k in c(10, 25)) {
    cat(sprintf("Ativos em comum no top %d dos dois consensos: %d\n",
                k, sum(consenso <= k & consenso_sem <= k)))
  }
  
  # concordância entre os especialistas restantes (teto humano sem esse especialista)
  especialistas_sem <- comparar_especialistas(rk_esp_sem)
  
  rotulos <- c("com", paste0("sem_", especialista))
  tab_metodos <- comparar_dois_consensos(rk_metodos,  consenso, consenso_sem, rotulos)
  tab_agreg   <- comparar_dois_consensos(rk_agregado, consenso, consenso_sem, rotulos)
  
  titulo(sprintf("Métodos vs consenso, com e sem o %s", especialista))
  print(tab_metodos, row.names = FALSE)
  titulo(sprintf("Agregações vs consenso, com e sem o %s", especialista))
  print(tab_agreg, row.names = FALSE)
  
  sufixo <- paste0("_sem_", especialista)
  write.csv(tab_metodos, file.path(pasta, paste0("sensibilidade", sufixo, "_metodos.csv")),
            row.names = FALSE)
  write.csv(tab_agreg, file.path(pasta, paste0("sensibilidade", sufixo, "_agregacoes.csv")),
            row.names = FALSE)
  write.csv(especialistas_sem$tabela,
            file.path(pasta, paste0("sensibilidade", sufixo, "_especialistas.csv")),
            row.names = FALSE)
  
  invisible(list(consenso = consenso_sem, metodos = tab_metodos, agregacoes = tab_agreg,
                 especialistas = especialistas_sem))
}

# Sensibilidade 2: a fonte do m3 (plataforma x máximo diário) muda a conclusão?
sensibilidade_fonte_m3 <- function(resultados, pasta) {
  rk_p    <- resultados$plataforma$rankings
  rk_m    <- resultados$maximo$rankings
  metodos <- intersect(rownames(rk_p), rownames(rk_m))
  
  sp_p <- resultados$plataforma$tabela_mcdm
  sp_m <- resultados$maximo$tabela_mcdm
  
  tabela <- data.frame(
    metodo                 = metodos,
    spearman_m3_plataforma = sp_p$spearman[match(metodos, sp_p$metodo)],
    spearman_m3_maximo     = sp_m$spearman[match(metodos, sp_m$metodo)],
    rankings_entre_si      = round(sapply(metodos, function(m)
      cor(rk_p[m, ], rk_m[m, colnames(rk_p)], method = "spearman")), 3),
    row.names = NULL
  )
  titulo("SENSIBILIDADE: fonte do m3 (plataforma x máximo diário)")
  cat("rankings_entre_si = Spearman entre o ranking do método nas duas versões\n")
  print(tabela[order(tabela$spearman_m3_plataforma, decreasing = TRUE), ], row.names = FALSE)
  
  write.csv(tabela, file.path(pasta, "sensibilidade_fonte_m3.csv"), row.names = FALSE)
  invisible(tabela)
}

# ---- Execução -------------------------------------------------------------------
# Para carregar só as funções, defina SO_FUNCOES <- TRUE antes do source().
# Roda duas vezes, uma para cada fonte do m3, para ver se a escolha muda o resultado.
if (!isTRUE(get0("SO_FUNCOES"))) {
  resultados <- list()
  
  # Teto humano: concordância dos especialistas entre si (independe das métricas)
  especialistas <- comparar_especialistas(rankings_especialistas)
  write.csv(especialistas$tabela, paste0("especialistas_vs_consenso", sufixo_e02, ".csv"),
            row.names = FALSE)
  
  for (fonte_m3 in c("plataforma", "maximo")) {
    cat("\n\n======== Métricas BRUTAS - m3 pela fonte:", toupper(fonte_m3), "========\n")
    
    # matriz de decisão: linhas = ativos, colunas = m1..m7 (janela de 3 dias)
    matriz_decisao <- ler_metricas(ativos_avaliados, fonte_m3)
    titulo("Matriz de decisão (primeiras linhas)")
    print(head(matriz_decisao))
    
    # pesos iguals, todos os critérios são de beneficio (maior = mais criticp)
    n_criterios <- ncol(matriz_decisao)
    pesos       <- rep(1 / n_criterios, n_criterios)
    
    # parâmetros que dependem da matriz (ver parametros_promethee2 e parametros_electre3)
    metodos$PROMETHEE2$params <- parametros_promethee2(matriz_decisao)
    metodos$ELECTRE3$params   <- parametros_electre3(matriz_decisao)
    
    pasta_saida <- paste0("resultados_7metricas_m3_", fonte_m3, sufixo_e02)
    resultados[[fonte_m3]] <- analisar(matriz_decisao, pesos, metodos, consenso, pasta_saida)
    write.csv(matriz_decisao, file.path(pasta_saida, "matriz_decisao.csv"))
    cat("\nArquivos salvos em ./", pasta_saida, "/\n", sep = "")
  }
  
  # ======== ANÁLISE DE SENSIBILIDADE ========
  cat("\n\n======== ANÁLISE DE SENSIBILIDADE ========\n")
  pasta_principal <- paste0("resultados_7metricas_m3_plataforma", sufixo_e02)
  
  # 1. Fonte do m3
  sensibilidade_m3 <- sensibilidade_fonte_m3(resultados, pasta_principal)
  
  # 2. Consenso sem o E02 (o especialista que menos concorda com os demais).
  #    Os rankings dos métodos não dependem do consenso: só o consenso é recalculado.
  if ("E02" %in% rownames(rankings_especialistas)) {
    sensibilidade_e02 <- sensibilidade_sem_especialista(
      especialista = "E02",
      rankings_esp = rankings_especialistas,
      rk_metodos   = resultados$plataforma$rankings,
      rk_agregado  = resultados$plataforma$rk_agregado,
      consenso     = consenso,
      pasta        = pasta_principal
    )
  }
  
  warnings()   # métodos que falharam e critérios com zeros
}

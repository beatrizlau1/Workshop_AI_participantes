# Criar função

#source("../../funcoes.R", local=TRUE)

library(ellmer)

get_stats <- function(x) {
  # 1. Se for um data.frame, aplica get_stats a cada coluna e devolve uma lista
  if (is.data.frame(x)) {
    return(lapply(x, get_stats))
  }

  # 2. Variáveis numéricas
  if (is.numeric(x)) {

    media <- mean(x, na.rm = TRUE)
    dp <- sd(x, na.rm = TRUE)
    mediana <- median(x, na.rm = TRUE)
    quartil_1 <- unname(quantile(x, 0.25, na.rm = TRUE))
    quantil_3 <- unname(quantile(x, 0.75, na.rm = TRUE))
    aiq <- IQR(x, na.rm = TRUE)
    min_val <- min(x, na.rm = TRUE)
    max_val <- max(x, na.rm = TRUE)
    normalidade <- shapiro.test(x)$p.value
    interpretacao <- if (normalidade <= 0.05) "Não é normal" else "É normal"

    df <- data.frame(

      "Média" = media,
      "Desvio-padrão" = dp,
      "Quartil 25%" = quartil_1,
      "Mediana" = mediana,
      "Quartil 75%" = quantil_3,
      "Amplitude Interquartil" = aiq,
      "Mínimo" = min_val,
      "Máximo" = max_val,
      "Normalidade" = normalidade,
      "Interpretação" = interpretacao,
      row.names = NULL,
      check.names = FALSE
    )
    return(df)

    # 3. Variáveis categóricas (character ou factor)
  } else if (is.character(x) || is.factor(x)) {
    x_chr <- as.character(x) # garantir o formato
    tabela <- table(x_chr)
    relativas <- prop.table(tabela) * 100
    moda <- names(tabela)[which.max(tabela)]

    nomes <- names(tabela)
    tamanho <- length(nomes)
    linhas <- vector("list", tamanho)

    for (i in seq_len(tamanho)) {
      linhas[[i]] <- data.frame(

        Moda = moda,
        Categoria = nomes[i],
        Valor_Absoluto = as.integer(tabela[[i]]),
        Valor_Relativo = paste0(round(relativas[[i]], 2), "%"),
        stringsAsFactors = FALSE
      )
    }

    df <- do.call(rbind, linhas)
    rownames(df) <- NULL
    return(df)

    # 4. Outros tipos não suportados
  } else {
    warning("Tipo de dado não suportado: ", paste(class(x), collapse = ", "))
    return(NULL)
  }
}


get_dataset_stats <- function(dataset, coluna = NULL) {
  
  df <- get(dataset, envir = .GlobalEnv) # com este código vamos buscar o dataset que deve estar guardado nas nossas variáveis ambiente
  
  res = if (!is.null(coluna)) {
    
    get_stats(df[[coluna]]) # se a coluna não é nula, então apenas queremos analisar a coluna daquele dataset especifico : dataset$coluna
  }
  else {
    get_stats(df) # se não, analisamos o dataset total
  }
  
  #return(res)
  jsonlite::toJSON(res, pretty = TRUE, auto_unbox = TRUE, na = "null")
}


# Criar tool

get_dataset_stats_tool = ellmer::tool(
  fun= get_dataset_stats,
  name = "get_dataset_stats",
  description = "Calcula estatísticas descritivas de um data.frame carregado no ambiente R ou de uma coluna específica desse data.frame.",
  arguments = list(
    dataset = type_string("Nome do data.frame em R, por exemplo 'iris'."),
    coluna = type_string("Nome opcional de uma coluna específica. Se omitido, analisa todas as colunas do data.frame.", required = FALSE)
  )
)



# ========================================================================================================
# COISAS QUE DEPOIS VÃO PARA O MCP
# ========================================================================================================

#Função de filtrar os dados

avaliar_condicao <- function(df, coluna, operador, valor) {
  x <- df[[coluna]]

  if (is.numeric(x)) {
    valor <- as.numeric(valor)
  }

  if (operador == "==") {
    resultado <- x == valor
  } else if (operador == "!=") {
    resultado <- x != valor
  } else if (operador == ">") {
    resultado <- x > valor
  } else if (operador == ">=") {
    resultado <- x >= valor
  } else if (operador == "<") {
    resultado <- x < valor
  } else if (operador == "<=") {
    resultado <- x <= valor
  } else {
    stop("Operador inválido")
  }

  return(resultado) #devolve uma base de dados com TRUE e FALSE
}

#vamos usar esta função dentro de outra que nos vai permitir verificar se
# queremos fazer uma ligação com E : quero ver espécie setosa e petal.length > 2
# OU queremos utilizar a ligação OU: quero ver a espécie setoda OU virginica

# Junta VÁRIAS condições com E ou OU
filtrar_dados <- function(df, condicoes, ligacao = "E") {

  # A ligação é definida pelo LLM com base na pergunta que fizemos
  # o que queremos fazer é no caso de a ligação ser E, do tipo: "Ser do sexo feminino E ter mais de 18 anos" então 
  # apenas queremos manter na base de dados onde ambas as condições se verifiquem: TRUE e TRUE segunda a lógica
  # Segundo a lógica:
  # True E True = True
  # True E False = False
  # False E True = False
  # False E False = False 
  
  
  
  # Por outro lado, se a ligação é OU: Ser do sexo feminino OU ter mais de 18 anos. Nós queremos ver raparigas Ou queremos
  # ver pessoas com mais de 18 anos.. Por isso se uma das confições for falsa e a outra verdadeira, queremos ver à mesma!
  # Segundo a lógica: ´
  #True V True = True; 
  # True V False = True;
  # False V True = True
  # False V False = False (que neste caso seriam rapazes com menos de 18 anos)
  
  
  
  
    
  # Começa com todas as linhas a TRUE (E) ou a FALSE (OU)
  if (ligacao == "OU") {
    manter <- rep(FALSE, nrow(df))
  } else {
    manter <- rep(TRUE, nrow(df))
  }

  # Percorre as condições uma a uma
  for (i in 1:nrow(condicoes)) { # aqui a condições é quase uma base de dados que contem a info de avalicar_condicao
    cond <- avaliar_condicao(
      df,
      condicoes$coluna[i], # Vai buscar a coluna que o LLM definiu com base na nossa pergunta
      condicoes$operador[i],  # vai buscar o operador que o LLm definiu com base na nossa pergunta
      condicoes$valor[i] # Vai buscar o valor que o LLm definiu com base na nossa pergunta
    )

    if (ligacao == "OU") {
      manter <- manter | cond # AQUI se for FALSE e TRUE, mantem-se
    } else {
      manter <- manter & cond # AQUI a condição e base de dados tem que ser TRUE
    }
  }

  manter[is.na(manter)] <- FALSE
  return(df[manter, ])
}


# AGORA nós não queremos passar ao AI a base de dados
# vamos apenas querer que ele sabia que as coisas já foram filtradas, uma vez que o filtro vai ocorrer dentro do nosso PC

filtro_final = function(dataset, condicoes, ligacao = "E"){
  df = get(dataset, envir = .GlobalEnv) 
  novo = filtrar_dados(df, condicoes, ligacao)
  contagem = table(novo$Species)
  #Agora vamos nos lembrar que colocamos os dados a ser um reactive value ou seja, ele vai mudando consoante a base de dados que lhe dermos
  # logo agora vamos lhe passar uma nova base de dados filtrada:
  dados(novo)
  # agora vamos só mandar ao LLM que o filtro já está feito, apenas para ele enviar um feedback ao utilizador:
  paste("Filtro aplicado! Ficaram", nrow(novo), "linhas.",
        "Por espécie:", paste(names(contagem), contagem, sep = " = ", collapse = ", "))
}



#Definir a tool 

tool_filtrar <- tool(
  filtro_final,
  
  name= "tool_Filtrar", #função final que liga tud - avaliar condição e avaliar ligação das condições
  
  description = "Filtra os dados da dashboard com uma ou mais condições. Usa ligacao = 'E' para todas as 
  condições serem verdadeiras, ou 'OU' para bastar uma. Os filtros acumulam-se com os anteriores.",
  
  arguments = list(
    dataset = type_string("Nome do dataset que estamos a usar"),
    condicoes = type_array(
      items = type_object(
        coluna   = type_enum(values = names(iris), description = "Coluna"),
        operador = type_enum(values = c("==", "!=", ">", ">=", "<", "<="), description = "Operador"),
        valor    = type_string(description = "Valor a comparar")
      ),
      description = "Lista de condições"
    ),
    
    ligacao = type_enum(values = c("E", "OU"), description = "Como juntar as condições", required = FALSE)
  )
)


# Agora queremos repor o filtro que fizeos 
tool_repor <- tool(
  #criar uma nova função ue volta a atribuir ao dados() o valor da iris :)
  function() {
    dados(iris)
    "Dados repostos: 150 linhas."
  },
  name = "tool_repor",
  description = "Remove todos os filtros e repõe os dados originais."
)





##################################################################################

# PROXIMA TOOL - FAZER UMA REGRESSÃO


extrair_vif <- function(modelo) {

  # Com menos de 2 preditores não há colinearidade (e o car dá erro)
  if (length(attr(terms(modelo), "term.labels")) < 2) {
    return(NA)
  }

  vifs <- car::vif(modelo)

  # Se houver preditores categóricos, o car devolve uma tabela:
  # ficamos só com a coluna ajustada
  if (is.matrix(vifs)) {
    vifs <- vifs[, "GVIF^(1/(2*Df))"]^2
  }

  return(max(vifs))   # o pior VIF
}








regressao <- function(df, coluna_y, colunas_x = NULL) {

  # 1. Preditores: se não forem indicados, usa todas as outras colunas
  if (is.null(colunas_x)) {
    colunas_x <- setdiff(names(df), coluna_y)
  }
  formula <- as.formula(paste(coluna_y, "~", paste(colunas_x, collapse = " + ")))



  # 2. Escolher o tipo de regressão

  if (is.numeric(df[[coluna_y]])) {
    tipo <- "Linear"
  } else {
    df[[coluna_y]] <- factor(df[[coluna_y]])   # remove categorias vazias
    n_cat <- length(levels(df[[coluna_y]]))
    if (n_cat == 2) {
      tipo <- "Logística"
    } else if (n_cat > 2) {
      tipo <- "Multinomial"
    } else {
      stop("A variável y só tem uma categoria.")
    }
  }


  # 3. AJUSTAR O MODELO

  if (tipo == "Linear") {
    modelo <- lm(formula, data = df)
    vif = extrair_vif(modelo)
    pressupostos <- data.frame(
      Pressuposto = c("Normalidade dos resíduos", "Homocedasticidade", "Independência", "Multicolinearidade"),
      Teste       = c("Shapiro-Wilk (p)", "Breusch-Pagan (p)", "Durbin-Watson (p)", "VIF máximo"),
      Valor       = c(shapiro.test(residuals(modelo))$p.value,
                      lmtest::bptest(modelo)$p.value,
                      lmtest::dwtest(modelo)$p.value,
                      vif)
    )

    pressupostos$Cumpre <- c(
      ifelse(pressupostos$Valor[1:3] > 0.05, "Sim", "Não"),
      ifelse(is.na(vif) | vif < 5, "Sim", "Não")
    )

  } else {
    if (tipo == "Logística") {
      modelo <- glm(formula, data = df, family = binomial)
      vif = extrair_vif(modelo)

      obs_por_preditor <- min(table(df[[coluna_y]])) / length(colunas_x)

      pressupostos <- data.frame(
        Pressuposto = c("Multicolinearidade", "Tamanho da amostra"),
        Teste       = c("VIF máximo", "Obs. por preditor (categoria menor)"),
        Valor       = c(vif, obs_por_preditor)
      )
      pressupostos$Cumpre <- c(
        ifelse(is.na(vif) | vif < 5, "Sim", "Não"),
        ifelse(obs_por_preditor >= 10, "Sim", "Não")
      )


    } else {
      modelo <- nnet::multinom(formula, data = df, trace = FALSE)

      # car::vif não funciona com multinom -> usamos um lm com os mesmos x
      f_num <- as.formula(paste("as.numeric(", coluna_y, ") ~", paste(colunas_x, collapse = " + ")))
      vif <- extrair_vif(lm(f_num, data = df))

      obs_por_preditor <- min(table(df[[coluna_y]])) / length(colunas_x)

      pressupostos <- data.frame(
        Pressuposto = c("Multicolinearidade", "Tamanho da amostra"),
        Teste       = c("VIF máximo", "Obs. por preditor (categoria menor)"),
        Valor       = c(vif, obs_por_preditor)
      )
      pressupostos$Cumpre <- c(
        ifelse(is.na(vif) | vif < 5, "Sim", "Não"),
        ifelse(obs_por_preditor >= 10, "Sim", "Não")
      )
    }


  }

  pressupostos$Valor <- round(pressupostos$Valor, 4)

  # 4. Performance do modelo
  performance <- avaliar_performance(modelo, df, coluna_y, tipo)

  # 5. Devolver tudo
  return(list(
    tipo = tipo,
    modelo = modelo,
    pressupostos = pressupostos,
    performance = performance,
    dados = df,
    y = coluna_y
  ))
}



avaliar_performance <- function(modelo, df, coluna_y, tipo) {

  # Modelo nulo: só o intercepto (y ~ 1)
  formula_nula <- as.formula(paste(coluna_y, "~ 1"))

  if (tipo == "Linear") {
    modelo_nulo <- lm(formula_nula, data = df)
    tabela_anova <- anova(modelo_nulo, modelo)

    performance <- data.frame(
      Metrica = c("R²", "R² ajustado", "ANOVA vs modelo nulo (p)", "AIC", "BIC"),
      Valor   = c(summary(modelo)$r.squared,
                  summary(modelo)$adj.r.squared,
                  tabela_anova[2, "Pr(>F)"],
                  AIC(modelo),
                  BIC(modelo))
    )

  } else {
    if (tipo == "Logística") {
      modelo_nulo <- glm(formula_nula, data = df, family = binomial)
    } else {
      modelo_nulo <- nnet::multinom(formula_nula, data = df, trace = FALSE)
    }

    tabela_anova <- anova(modelo_nulo, modelo, test = "Chisq")

    performance <- data.frame(
      Metrica = c("Deviance do modelo", "Deviance do modelo nulo",
                  "Pseudo-R² (McFadden)", "Teste vs modelo nulo (p)", "AIC", "BIC"),
      Valor   = c(deviance(modelo),
                  deviance(modelo_nulo),
                  1 - deviance(modelo) / deviance(modelo_nulo),
                  tabela_anova[2, ncol(tabela_anova)],
                  AIC(modelo),
                  BIC(modelo))
    )
  }

  performance$Valor <- round(performance$Valor, 4)
  return(performance)
}

tool_regressao <- tool(
  function(dataset, coluna_y, colunas_x = NULL) {
    df <- get(dataset, envir = .GlobalEnv)
    res <- regressao(df, coluna_y, colunas_x)
    
    resultado_regressao(res)
    
    
    paste(
      "Tipo:", res$tipo,
      "\n\nResumo:\n",       paste(capture.output(summary(res$modelo)), collapse = "\n"),
      "\n\nPressupostos:\n", paste(capture.output(print(res$pressupostos)), collapse = "\n"),
      "\n\nPerformance:\n",  paste(capture.output(print(res$performance)), collapse = "\n")
    )
  },
  name = "tool_regressao",
  description = "Faz uma regressão (linear, logística ou multinomial) e mostra os resultados na página Outcome.",
  arguments = list(
    dataset   = type_string("Nome do dataset"),
    coluna_y  = type_enum(values = names(iris), description = "Variável a prever (y)"),
    colunas_x = type_array(
      items = type_enum(values = names(iris)),
      description = "Variáveis explicativas (x). Vazio = todas.",
      required = FALSE
    )
  )
)

tool_relatorio <- tool(
  name="tool_escrever_relatorio",
  function(texto) {
    relatorio_texto(texto)
    "Relatório escrito na página Outcome."
  },
  description = "Escreve um relatório em markdown na página Outcome. Usa SEMPRE depois de uma regressão, para interpretar os resultados.",
  arguments = list(
    texto = type_string(description = "Relatório em markdown, em português de Portugal")
  )
)

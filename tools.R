###########################################################################
###########################################################################
#
#                         PRIMEIRA ETAPA
#                     
###########################################################################
###########################################################################


library(ellmer)

## Criar uma função que devolve estatísticas descritivas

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
    
    # Vou criar uma linha com a informação de cada nível das variáveis categóricas
    for (i in seq_len(tamanho)) {
      linhas[[i]] <- data.frame(
        
        Moda = moda,
        Categoria = nomes[i],
        Valor_Absoluto = as.integer(tabela[[i]]),
        Valor_Relativo = paste0(round(relativas[[i]], 2), "%"),
        stringsAsFactors = FALSE
      )
    }
    
    df <- do.call(rbind, linhas) # vou fazer rbind a cada uma das linhas 
    rownames(df) <- NULL # não quero que as linhas tenham nomes
    return(df)
    
    # 4. Outros tipos não suportados
  } else {
    warning("Tipo de dado não suportado: ", paste(class(x), collapse = ", "))
    return(NULL)
  }
}


# Para garantir que não passamos a informação da base de dados para o LLM e que isto se mantem local

get_dataset_stats <- function(dataset, coluna = NULL) {
  
  df <- get(dataset, envir = .GlobalEnv) # com este código vamos buscar o dataset que deve estar guardado nas nossas variáveis ambiente
  # No caso da iris é um dataframe que mesmo não esteja 'oficialmente' guardado nas nossas variáveis ambiente, ele existe no R
  
  res = if (!is.null(coluna)) {
    
    return(get_stats(df[[coluna]])) 
    # se o argumento 'coluna' não é nula, então apenas queremos analisar a coluna daquele dataset especifico: o mesmo que escrever dataset$coluna
  }
  else {
    get_stats(df) # se o argumento 'coluna' for NULL (tal como está pré-definido), analisamos o dataset total
  }
  
  #return(res)
  jsonlite::toJSON(res, pretty = TRUE, auto_unbox = TRUE, na = "null") #o LLm lê em Json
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



###########################################################################
###########################################################################
#
#                         SEGUNDA ETAPA
#                     
###########################################################################
###########################################################################



## Constuir uma função que consegue filtrar os dados e devolver uma base de dados apenas com os dados filtrado

## Vamos separar esta tarefa em 2 funções: 
### Primeira função: Vai fazer o filtro do que é ==, !=, >,>=, <,<=
### Segunda função: Vai fazer o filtro E (&) / OU (|)



# Primeira função: 
#argumento:
# df - base de dados
# coluna  - coluna que queremos filtrar
# operador - ==/!=/>/>=/</<=
# valor - o que estamos a filtrar (Exemplo: Sexo == "Feminino" - "Feminino" é o valor!)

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
  
  
  return(resultado)
}

# O resultado será um vetor com uma posição por cada linha da base de dados (df): TRUE se a linha cumprir a condição ou FALSE se NÃO cumprir a condição

# Segunda função: 
# Argumentos:
#df - base de dados
# condicoes - uma base de dados criada pelo LLM com a informação sobre coluna, operador e valor. Cada linha corresponde a uma condição que lhe demos
# ligacao - "E" ou "OU": como juntar as condições
# Exemplo - "User: Quero ver apenas pessoas do sexo feminino e com idade superior a 18 anos"
# LLM: Condições:
# Linha 1: coluna - Sexo; operador - ==, valor - "Feminino";
# Linha 2: coluna - Idade; operador - > , valor - 18;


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
  #True OU True = True; 
  # True OU False = True;
  # False OU True = True
  # False OU False = False (que neste caso seriam rapazes com menos de 18 anos)
  
  
  
  
  # Começa por criar um vetor com as linhas que queremos manter: colocamos todas as linhas a TRUE ( se ligação for E) ou a FALSE ( se ligação for OU)
  
  if (ligacao == "OU") {
    manter <- rep(FALSE, nrow(df))
  } else {
    manter <- rep(TRUE, nrow(df))
  }
  
  
  

  
  # Percorre as condições uma a uma - LEMBRAR que podemos ter várias condições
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
  
  manter[is.na(manter)] <- FALSE # coloca a FALSE qualquer valor nulo (NA)
  return(df[manter, ]) # retorna apenas as linhas que queremos manter

}


#################################################################################
################################################################################
#
#             TERCEIRA ETAPA
#
################################################################################
################################################################################

# Tal como na Primeira Etapa, não queremos introduzir no LLM a nossa base de dados,
# por isso cria uma função intercalar que resolva esse problema
# LEMBRA-TE: esta será a função que iremos registar como tool!

filtro_final = function(dataset, condicoes, ligacao = "E"){
  # 1. Queremos que o dataset seja apenas um nome para depois o código ir buscá-lo às variáveis ambiente
  # DICA: usa a função get()
  
  # 2. Queremos correr o nosso filtro e obter a base de dados final
  
  # 3. Queremos atualizar os dados para estes novos que acabámos de filtrar
  # DICA: Usa dados(df_filtrado)
  
  # 4. Queremos devolver ao LLM uma pequena mensagem a dizer que o filtro foi aplicado (por exemplo, quantas linhas ficaram)
}


## Cria a tua tool usando a função tool do pacote ellmer

# DICA: o argumento 'condicoes' é uma lista de condições, em que cada condição tem coluna, operador e valor.
# Para isso usa type_array() com type_object() lá dentro:
# condicoes = type_array(
#   items = type_object(
#     coluna   = ...,
#     operador = ...,
#     valor    = ...
#   ),
#   description = "..."
# )














#################################################################################
################################################################################
#
#             QUARTA ETAPA
#
################################################################################
################################################################################

# Queremos criar uma tool que elimine o filtro que criámos anteriormente e que mostre
# a base de dados normal, outra vez

tool_repor <- tool(
  #criar uma nova função que volta a atribuir ao dados() o valor da iris :)
  fun = function() {
    dados(iris)
    "Dados repostos: 150 linhas."
  },
  
  
  name = "tool_repor",
  description = "Remove todos os filtros e repõe os dados originais."
)







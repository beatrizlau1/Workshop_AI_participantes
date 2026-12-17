# ==================================================
# FIRST CHAT AND TOOLS - ESQUELETO
# ==================================================

library(ellmer)

# Primeiro Chat ####

#link do Google Ai Studio: https://aistudio.google.com/api-keys

# Modelos disponíveis:
# gemini-2.5-flash
# gemini-3.5-flash
# gemini-3.5-flash-lite
# gemini-3.6-flash
# gemini-3.1-flash-lite
# gemini-3.8-flash


chat = chat_google_gemini(
  model = ,
  credentials = function() {list("x-goog-api-key"= Sys.getenv("GEMINI_API_KEY") )},
)



# Tools ####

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


get_dataset_stats <- function(dataset_name, coluna = NULL) {
  
  df <- get(dataset, envir = .GlobalEnv) # com este código vamos buscar o dataset que deve estar guardado nas nossas variáveis ambiente
  
  res = if (!is.null(coluna)) {
    
    return(get_stats(df[[coluna]])) # se a coluna não é nula, então apenas queremos analisar a coluna daquele dataset especifico : dataset$coluna
  }
  else {
    get_stats(df) # se não, analisamos o dataset total
  }
  
  #return(res)
  jsonlite::toJSON(res, pretty = TRUE, auto_unbox = TRUE, na = "null")
}


# Criar tools ####

get_dataset_stats_tool = ellmer::tool(
  fun= get_dataset_stats,
  name = "",
  description = "",
  arguments = list(
    dataset_name = ,
    coluna = 
  )
)


# Registar tool no chat

chat$register_tool(get_dataset_stats_tool)



# MCP ####

library(mcptools)
ferramentas = mcptools::mcp_tools(config = here::here("config.json"))

for(ferramenta in ferramentas){
  chat$register_tool(ferramenta)
}

chat$chat("Que horas são?")

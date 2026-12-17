#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(shinychat)
library(bslib)
library(ggplot2)
library(reactable)
library(plotly)
library(DT)
library(dplyr)
library(shinyjs)

# importar tools
source("tools.R", local=TRUE)

ferramentas_mcp <- mcptools::mcp_tools(
  config = "C:/Users/beatriz.duarte/Documents/ProjetosR/workshop_ai/mcp/test_config.json"
)

# para tornara base de dados reativa ;)
dados = reactiveVal(iris)
resultado_regressao <- reactiveVal(NULL)
relatorio_texto     <- reactiveVal(NULL)


# ============================================================
# CORES
# ============================================================

cor_primaria         <- "#89c575"
cor_secundaria       <- "#e8bd81"
cor_primaria_escura  <- "#6FAE5B"   # hover dos botões
cor_primaria_forte   <- "#5E9A4B"   # botão carregado / ícones
cor_secundaria_clara <- "#FBF1E3"   # fundo das mensagens do utilizador

# ============================================================
# TEMA
# ============================================================

tema <- bs_theme(
  version = 5,
  primary = cor_primaria,
  secondary = cor_secundaria,
  bg = "#FFFFFF",
  fg = "#2D3436",
  "border-radius" = "0.75rem"
)

# ============================================================
# CSS EXTRA
# ============================================================

css_extra <- sprintf("
  .btn-primary {
    --bs-btn-bg: %1$s; --bs-btn-border-color: %1$s; --bs-btn-color: #fff;
    --bs-btn-hover-bg: %2$s; --bs-btn-hover-border-color: %2$s; --bs-btn-hover-color: #fff;
    --bs-btn-active-bg: %3$s; --bs-btn-active-border-color: %3$s;
  }
  .btn-outline-primary {
    --bs-btn-color: %3$s; --bs-btn-border-color: %1$s;
    --bs-btn-hover-bg: %1$s; --bs-btn-hover-border-color: %1$s; --bs-btn-hover-color: #fff;
    --bs-btn-active-bg: %3$s; --bs-btn-active-border-color: %3$s;
  }
  .btn { font-weight: 500; transition: all .2s; }
  .btn:hover { transform: translateY(-2px); box-shadow: 0 4px 12px rgba(137,197,117,.35); }

  .card { border: none; box-shadow: 0 2px 10px rgba(0,0,0,.06); }
  .sidebar-titulo { color: %3$s; }

  shiny-chat-message .message-icon {
    color: %3$s !important;
    border-color: %1$s !important;
    background-color: #fff !important;
  }
  shiny-chat-message .message-content {
    background-color: #fff;
    border: 1px solid %1$s;
    border-radius: 0.75rem;
    padding: 0.6rem 0.9rem;
    box-shadow: 0 1px 4px rgba(0,0,0,.05);
  }
  shiny-user-message .message-content {
    background-color: %4$s !important;
    border: 1px solid %5$s;
    color: #2D3436;
  }
  shiny-chat-input textarea {
    background-color: #fff !important;
    border: 2px solid %1$s !important;
    border-radius: 0.75rem !important;
    box-shadow: 0 2px 8px rgba(0,0,0,.08);
  }
  shiny-chat-input textarea:focus {
    border-color: %3$s !important;
    box-shadow: 0 0 0 3px rgba(137,197,117,.25) !important;
  }
  .suggestion { color: %3$s !important; font-weight: 500; }
", cor_primaria, cor_primaria_escura, cor_primaria_forte,
                     cor_secundaria_clara, cor_secundaria)

# =================================================
# APLICAçÃO
# =================================================



# Define UI for application that draws a histogram
ui <- page_navbar(
  title = "Workshop AI & Shiny",
  theme = tema,
  fillable = TRUE,
  header = tags$head(tags$style(HTML(css_extra))),
  
  nav_panel(
    "Iris",
    
    layout_sidebar(
      
      # ================= SIDEBAR ESQUERDA: NAVEGAÇÃO =================
      sidebar = sidebar(

        width = 250,
        bg = "#f7fdf7",
        
        useShinyjs(),
        
        div(
          class = "text-center mb-2",
          h4(icon("seedling"), "Iris Explorer", class = "fw-bold sidebar-titulo mb-0"),
          p("Workshop AI & Shiny", class = "text-muted small mb-0")
        ),
        
        actionButton("page_dash", "Dashboard", icon = icon("chart-line"),
                     class = "btn-primary w-100 mb-2"),
        actionButton("page_out", "Outcome", icon = icon("flag-checkered"),
                     class = "btn-outline-primary w-100")      
      ),
      
      # ============ LAYOUT INTERIOR (DENTRO do primeiro) ============
      layout_sidebar(
        border = FALSE,
        fillable = TRUE,
        
        # ================= SIDEBAR DIREITA: CHAT =================
        sidebar = sidebar(
          position = "right",
          width = 400,
          bg = "#f7fdf7",
          
          h5(icon("robot"), "Assistente Virtual",
             class = "fw-semibold mb-0 sidebar-titulo"),
          
          chat_ui(
            id = "chat_iris",
            placeholder = "Pergunta algo sobre os dados...",
            greeting = paste(
              "👋 **Olá!** Sou o teu assistente de análise de dados.",
              "",
              "Experimenta perguntar:",
              "",
              "- <span class='suggestion'>Resume as estatísticas do dataset iris</span>",
              "- <span class='suggestion'>Qual a espécie com pétalas maiores?</span>",
              "- <span class='suggestion'>As variáveis seguem distribuição normal?</span>",
              sep = "\n"
            ),
            icon_assistant = TRUE,
            enable_cancel = TRUE
          )
        ),
        
        # ================= CONTEÚDO PRINCIPAL =================
        uiOutput("conteudos_pagina")
      )
    )
  )
)
  




server <- function(input, output, session) {
  
  # ===========================================================
  # DEFINIR PÁGINA ACTIVA - CONFORME o ActionButton CARREGADO
  # ===========================================================
  
  pagina_ativa <- reactiveVal("dashboard")
  
  observeEvent(input$page_dash, {
    pagina_ativa("dashboard") # Atualiza a página ativa para "dashboard" - que está por defeito
  })
  
  observeEvent(input$page_out, {
    pagina_ativa("outcome") # Atualiza a pafina_ativa para "outcome"
  })
  
  # Botão da página ativa fica preenchido; o outro só com contorno
  observe({
    dash <- pagina_ativa() == "dashboard"
    toggleClass("page_dash", "btn-primary",         condition = dash)
    toggleClass("page_dash", "btn-outline-primary", condition = !dash)
    toggleClass("page_out",  "btn-primary",         condition = !dash)
    toggleClass("page_out",  "btn-outline-primary", condition = dash)
  })
  
  
  # ====================================================
  # DEFENIR CONTEUDO QUANDO PÁGINA dashboard ESTÁ ATIVA
  # ====================================================
  
  output$conteudos_pagina <- renderUI({
    if (pagina_ativa() == "dashboard") {
      tagList(
        layout_columns(
          col_widths = c(6, 6),
          navset_card_pill(
            nav_panel("Sepal Length", plotlyOutput(outputId = "plot_SL")),
            nav_panel("Sepal Width",  plotlyOutput(outputId = "plot_SW")),
            nav_panel("Petal Length", plotlyOutput(outputId = "plot_PL")),
            nav_panel("Petal Width",  plotlyOutput(outputId = "plot_PW"))
          ),
          card(
            card_header("Distribuição por espécie"),
            plotlyOutput(outputId = "plot_species")
          )
        ),
        layout_columns(
          col_widths = c(12),
          card(
            card_header("Dados Iris"),
            dataTableOutput("table")
          )
        )
      )
    } 
    
    # =========================================================
    # DEFINIR O QUE APARECE QUANDO A PÁGINA outcome ESTÁ ATIVA
    # =========================================================
    
    else {
      if (is.null(resultado_regressao())) {
        card(
          card_header("Outcome"),
          p("Ainda não há resultados. Pede uma regressão no chat!")
        )
      } else {
        tagList(
          layout_columns(
            col_widths = c(12),
            
            card(
              card_header(paste("Descrição - Regressão", resultado_regressao()$tipo)),
              uiOutput("relatorio")
            )
          ),
          
          layout_columns(
            col_widths = 12,
            navset_card_pill(
              title = "Resultados",
              nav_panel("Coeficientes", gt::gt_output("tabela_coef")),
              nav_panel("Pressupostos", gt::gt_output("tabela_press")),
              nav_panel("Performance",  gt::gt_output("tabela_perf"))
            )
          )
        )
      }
    }
  })
  
  
  
  
  
  
  
  # ==============================================
  # PARTE DAS DASHBOARDS
  # ==============================================
  
  # PLOT SEPAR LENGTH
  output$plot_SL <- renderPlotly({
    
    p = ggplot(dados(), aes(y = Sepal.Length, x = Species ,fill = Species))+
      geom_boxplot() +
      theme_classic()
    
    ggplotly(p)
    
  })
  
  # PLOT SEPAL WIDTH
  
  output$plot_SW = renderPlotly({
    
    p_sw = ggplot(dados(), aes(y = Sepal.Width, x = Species ,fill = Species))+
      geom_boxplot() +
      theme_classic()
    
    ggplotly(p_sw)
    
  })
  
  # PLOT PETAL Length
  
  output$plot_PL = renderPlotly({
    
    p_pl = ggplot(dados(), aes(y = Petal.Length, x = Species ,fill = Species))+
      geom_boxplot() +
      theme_classic()
    
    ggplotly(p_pl)
    
  })
  
  # PLOT PETAL WIDTH
  
  output$plot_PW = renderPlotly({
    
    p_pw = ggplot(dados(), aes(y = Petal.Width, x = Species ,fill = Species))+
      geom_boxplot() +
      theme_classic()
    
    ggplotly(p_pw)
    
  })
  
  # Espécie
  output$plot_species = renderPlotly({
    
    p_espe = ggplot(dados(), aes(x = Species, fill = Species)) +
      geom_bar() +
      geom_text(
        stat = "count",
        aes(label = after_stat(count)),
        vjust = -0.4
      ) +
      theme_classic()
    
    ggplotly(p_espe)
    
  })

  
  # TABELA
  
  output$table <- renderDataTable({datatable(dados())}) 
  
  # ==============================================
  # PARTE DO OUTCOME
  # ==============================================
  
  # Relatório escrito pelo modelo
  output$relatorio <- renderUI({
    if (is.null(relatorio_texto())) {
      p("O relatório vai aparecer aqui...", class = "text-muted")
    } else {
      markdown(relatorio_texto())
    }
  })
  
  # Tabela dos coeficientes (betas / odds ratios)
  output$tabela_coef <- gt::render_gt({
    res <- resultado_regressao()
    req(res)
    tabela <- gtsummary::tbl_regression(res$modelo, exponentiate = res$tipo != "Linear")
    gtsummary::as_gt(tabela)
  })
  
  # Tabela dos pressupostos
  output$tabela_press <- gt::render_gt({
    req(resultado_regressao())
    gt::gt(resultado_regressao()$pressupostos)
  })
  
  # Tabela da performance
  output$tabela_perf <- gt::render_gt({
    req(resultado_regressao())
    gt::gt(resultado_regressao()$performance)
  })
  
  
  
  
  # ============================================
  # PARTE DO CHAT
  # ============================================
  
  
  #definir o chat
  chat = ellmer::chat_google_gemini(
    system_prompt = "És um especialista em aálise de dados. Dás resultados concisos e de fácil interpretação. Depois de fazeres
    uma regressão usa sempre a tool de relatório para escreveres um relatório em markdown sobre a regressão.",
    credentials = function() { list("x-goog-api-key" = Sys.getenv("GEMINI_API_KEY"))},
    model = "gemini-3.5-flash-lite",
    params = params(temperature = 0.5, max_tokens= 10000)
    
  )
  
  #registar as tools 
  chat$register_tool(get_dataset_stats_tool)
  chat$register_tool(tool_filtrar)
  chat$register_tool(tool_repor)
  chat$register_tool(tool_regressao)
  chat$register_tool(tool_relatorio)
  for (ferramenta in ferramentas_mcp) {
    chat$register_tool(ferramenta)
  }
  
  # chamar chat
  chat_server("chat_iris", chat)
  
}

shinyApp(ui = ui, server = server)

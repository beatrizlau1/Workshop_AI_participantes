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
      border = FALSE,
      fillable = TRUE,
      
      # ================= SIDEBAR ESQUERDA: NAVEGAÇÃO =================
      sidebar = sidebar(
        
        width = 400,
        bg = "#f7fdf7",
        
        useShinyjs(),
        
        div(
          class = "text-center mb-2",
          h4(icon("seedling"), "Iris Explorer", class = "fw-bold sidebar-titulo mb-0"),
          p("Workshop AI & Shiny", class = "text-muted small mb-0")
        ),
        
        h5(icon("robot"), "Assistente Virtual",
           class = "fw-semibold mb-0 sidebar-titulo"),
        
        # 1) TODO: Escreve o código da interface (UI) do chatbot aqui:
        
        # chat_ui(
        #   id = ,
        #   placeholder = ,
        #   greeting = , 
        #   icon_assistant = TRUE,
        #   enable_cancel = TRUE
        # )
        
        
      ),
        
        # ================= CONTEÚDO PRINCIPAL =================
        uiOutput("conteudos_pagina")
      )
    )
)





server <- function(input, output, session) {
  #Definir base de dados
  dados = iris
  
  output$conteudos_pagina <- renderUI({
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
  })
  
  
  
  

  
  # ==============================================
  # PARTE DAS DASHBOARDS
  # ==============================================
  
  # PLOT SEPAR LENGTH
  output$plot_SL <- renderPlotly({
    
    p = ggplot(dados, aes(y = Sepal.Length, x = Species ,fill = Species))+
      geom_boxplot() +
      theme_classic()
    
    ggplotly(p)
    
  })
  
  # PLOT SEPAL WIDTH
  
  output$plot_SW = renderPlotly({
    
    p_sw = ggplot(dados, aes(y = Sepal.Width, x = Species ,fill = Species))+
      geom_boxplot() +
      theme_classic()
    
    ggplotly(p_sw)
    
  })
  
  # PLOT PETAL Length
  
  output$plot_PL = renderPlotly({
    
    p_pl = ggplot(dados, aes(y = Petal.Length, x = Species ,fill = Species))+
      geom_boxplot() +
      theme_classic()
    
    ggplotly(p_pl)
    
  })
  
  # PLOT PETAL WIDTH
  
  output$plot_PW = renderPlotly({
    
    p_pw = ggplot(dados, aes(y = Petal.Width, x = Species ,fill = Species))+
      geom_boxplot() +
      theme_classic()
    
    ggplotly(p_pw)
    
  })
  
  # Espécie
  
  output$plot_species = renderPlotly({
    
    p_espe = ggplot(dados, aes(x = Species, fill = Species)) +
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
  
  output$table <- renderDataTable({datatable(dados)}) 
  
  
  # ============================================
  # PARTE DO CHAT
  # ============================================
  
  #TODO: Escreve o server do chat
  
  # chat = chat_google_gemini(
  #   model = ,
  #   credentials = function() {list("x-goog-api-key"= Sys.getenv("GEMINI_API_KEY") )},
  # )
  
  # chamar chat
  
  #chat_server("<id do chat>", chat)
  
  
}

shinyApp(ui = ui, server = server)


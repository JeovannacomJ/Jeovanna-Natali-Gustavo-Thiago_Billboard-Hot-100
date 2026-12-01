library(bs4Dash)
library(shiny)
library(plotly)
#Ui melhorado

ui <- dashboardPage(
  help = NULL,        # tira o botão help padrão
  dark = NULL,        # tira o botão de modo escuro
  title = "O mapa dos Hits da Billboard",
  
  # cabeçalho
  #__________________________________________________________
  header = dashboardHeader(
    title = dashboardBrand(title = "UFPR-2025")
  ),
  
  
  #barra lateral (menu e filtro para os anos)
  #__________________________________________________________________
  sidebar = dashboardSidebar(
    skin = "dark",
    status = "primary",
    elevation = 3,
    minified = TRUE,
    expandOnHover = TRUE,
    sidebarMenu(
      id = "menu",
      menuItem("Início", tabName = "inicio", icon = icon("home")),
      menuItem("Escritores", tabName = "escritores", icon = icon("pen")),
      menuItem("Labels", tabName = "labels", icon = icon("compact-disc")),
      menuItem("Instrumentos", tabName = "instrumentos", icon = icon("guitar"))
    ),
    div(class = "sidebar-titulo",
        style = "color: #f2f2f2; font-size: 11px; letter-spacing: 1px; padding: 15px 15px 0 15px;",
        "FILTRO DE PERÍODO"),
    div(class = "sidebar-filtro", style = "padding: 0 15px;",
        sliderInput("anos", NULL, min = 1958, max = 2025, value = c(1958, 2025),
                    step = 1, sep = ""))
  ),
  
  
  # rodape
  #__________________________________________________________________
  footer = dashboardFooter(left = "UFPR - 2025"),
  
  
  # corpo
  # ________________________________________________________
  body = dashboardBody(
    
    tabItems(
      
      
      # INICIO
      # ___________________________
      tabItem(
        tabName = "inicio",
        fluidRow(
          infoBox(
            title = "O MAPA DOS HITS DA BILLBOARD",
            subtitle = "Explore nas abas laterais a composição e as tendências das músicas que chegaram ao 1º lugar do Billboard Hot 100 (dados de 1958 até 2025)",
            icon = icon("music"),
            color = "primary",
            gradient = TRUE,
            fill = TRUE,
            width = 12
          )
        ),
        fluidRow(
          valueBox(value = textOutput("kpi_total"), subtitle = "Entradas no nº 1",
                   icon = icon("trophy"), color = "primary", width = 4),
          valueBox(value = textOutput("kpi_artistas"), subtitle = "Artistas diferentes",
                   icon = icon("microphone"), color = "danger", width = 4),
          valueBox(value = textOutput("kpi_anos"), subtitle = "Anos de história",
                   icon = icon("calendar"), color = "warning", width = 4)
        ),
        fluidRow(
          #O grafico da Jeovana vai aqui. 
          box(
            title = "Aparições Semanais de Músicas por ano (Com Repetições)",
            status = "primary", width = 12,
            collapsible = TRUE, maximizable = TRUE,
            plotOutput("grafico_entradas_por_ano", height = "320px")
          )
        )
      ),
      
      
      # ESCRITORES
      # _____________________________________
      tabItem(
        tabName = "escritores",
        fluidRow(
          box(title = "Gênero", status = "primary", width = 3,
              selectInput("genero_escritores", NULL, choices = "Todos"),
              p(class = "nota", "Filtra a evolução e o ranking. No gráfico de gêneros, o escolhido fica em vermelho.")),
          valueBox(value = textOutput("kpi_esc_media"), subtitle = "Escritores por música (média)",
                   icon = icon("users"), color = "primary", width = 3),
          valueBox(value = textOutput("kpi_esc_artista"), subtitle = "Hits em que o artista escreve",
                   icon = icon("pen"), color = "danger", width = 3),
          valueBox(value = textOutput("kpi_esc_max"), subtitle = "Máx. de escritores em uma música",
                   icon = icon("user-plus"), color = "warning", width = 3)
        ),
        fluidRow(
          tabBox(
            title = "Evolução ao longo do tempo", id = "tab_esc_tempo",
            status = "primary", width = 8, maximizable = TRUE,
            tabPanel("Média por período", plotlyOutput("esc_media_tempo", height = "340px")),
            tabPanel("Distribuição por década", plotlyOutput("esc_distribuicao", height = "340px")),
            tabPanel("Artista escreve (%)", plotlyOutput("esc_artista_tempo", height = "340px"))
          ),
          box(title = "Músicas com mais escritores", status = "primary", width = 4,
              maximizable = TRUE, plotlyOutput("esc_top_musicas", height = "380px"))
        ),
        fluidRow(
          box(title = "Gêneros com mais gente escrevendo cada música", status = "primary",
              width = 6, maximizable = TRUE, plotlyOutput("esc_media_genero", height = "340px")),
          box(title = "Gêneros em que o próprio artista escreve (%)", status = "primary",
              width = 6, maximizable = TRUE, plotlyOutput("esc_artista_genero", height = "340px"))
        )
      ),
      
      
      # LABELS
      # ___________________________________________
      tabItem(
        tabName = "labels",
        fluidRow(
          box(title = "Tamanho do ranking", status = "primary", width = 3,
              sliderInput("top_n", NULL, min = 3, max = 12, value = 6, step = 1),
              p(class = "nota", "Define quantas parent labels aparecem nos rankings.")),
          valueBox(value = textOutput("kpi_lab_parent"), subtitle = "Parent labels com hits",
                   icon = icon("building"), color = "primary", width = 3),
          valueBox(value = textOutput("kpi_lab_labels"), subtitle = "Labels com hits",
                   icon = icon("tags"), color = "danger", width = 3),
          valueBox(value = textOutput("kpi_lab_lider"), subtitle = "Parent label líder em hits",
                   icon = icon("crown"), color = "warning", width = 3)
        ),
        fluidRow(
          tabBox(
            title = "Rankings de parent labels", id = "tab_lab_rank",
            status = "primary", width = 7, maximizable = TRUE,
            tabPanel("Mais hits", plotlyOutput("lab_hits", height = "340px")),
            tabPanel("Mais labels", plotlyOutput("lab_qtd_labels", height = "340px")),
            tabPanel("Hits mais diversos", plotlyOutput("lab_diversidade", height = "340px"))
          ),
          box(title = "Hits × diversidade de gêneros", status = "primary", width = 5,
              maximizable = TRUE, plotlyOutput("lab_dispersao", height = "380px"),
              p(class = "nota", "Cada bolha é uma parent label (5+ hits). Tamanho = nº de labels."))
        ),
        fluidRow(
          box(title = "Evolução dos hits por década (4 maiores parent labels)", status = "primary", width = 7,
              maximizable = TRUE,
              radioButtons("lab_metrica", NULL, inline = TRUE,
                           choices = c("Nº de hits", "% dos hits da década")),
              plotlyOutput("lab_evolucao", height = "320px")),
          box(title = "Quantas labels emplacam hits por década", status = "primary", width = 5,
              maximizable = TRUE, plotlyOutput("lab_qtd_decada", height = "380px"))
        )
      ),
      
      
      # INSTRUMENTOS
      # _________________
      tabItem(
        tabName = "instrumentos",
        fluidRow(
          valueBox(value = textOutput("kpi_inst_top"), subtitle = "Instrumento mais presente",
                   icon = icon("guitar"), color = "primary", width = 4),
          valueBox(value = textOutput("kpi_inst_n"), subtitle = "Instrumentos usados no período",
                   icon = icon("music"), color = "danger", width = 4),
          valueBox(value = textOutput("kpi_inst_moda"), subtitle = "Maior modinha (uso concentrado)",
                   icon = icon("fire"), color = "warning", width = 4)
        ),
        fluidRow(
          box(title = "Eras de dominância: % dos hits que usam cada instrumento",
              status = "primary", width = 12, maximizable = TRUE,
              plotlyOutput("inst_heatmap", height = "560px"))
        ),
        fluidRow(
          box(title = "Evolução do uso (% dos hits)", status = "primary", width = 8,
              maximizable = TRUE,
              selectizeInput("inst_escolhidos", "Instrumentos (até 4):", choices = NULL,
                             multiple = TRUE, width = "100%",
                             options = list(maxItems = 4)),
              plotlyOutput("inst_linhas", height = "300px")),
          tabBox(
            title = "Modinhas x clássicos", id = "tab_inst_perfil",
            status = "primary", width = 4, maximizable = TRUE,
            tabPanel("Modinhas", plotlyOutput("inst_modinhas", height = "400px")),
            tabPanel("Nunca saem de moda", plotlyOutput("inst_classicos", height = "400px"))
          )
        ),
        fluidRow(
          box(title = "instrumentos mais usados pelos gêneros mais populares (% dos hits)",
              status = "primary", width = 12, maximizable = TRUE,
              plotlyOutput("inst_genero", height = "520px"))
        )
      )
      
    ) 
  )   
)
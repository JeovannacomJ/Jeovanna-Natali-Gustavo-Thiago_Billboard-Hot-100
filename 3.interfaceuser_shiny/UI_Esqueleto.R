


#### Interface do usuário

#biblioteca de pacotes
library(bs4Dash)
library(shiny)


#linkar a pasta de referencias com essa interface
#     shiny::addResourcePath("ref", "4.referencias")


#cabeçalho
ui <- dashboardPage(
  help = NULL,  #tira o botão help padrão
  title = "O mapa dos Hits da Billboard",
  header = dashboardHeader(
    title = dashboardBrand(
      title = "UFPR-2025" 
    )
  ),
  
  #barra lateral    
  sidebar = dashboardSidebar(
    status = "primary",  #cor 
    sidebarMenu(
      menuItem( #menu 1
        "Início",
        tabName = "analise0",
        icon = icon("home")
      ),
      menuItem( #menu 2
        "Análise 1",
        tabName = "analise1",
        icon = icon("bar-chart")
      ),
      menuItem(#menu 3
        "Análise 2",
        tabName = "analise2",
        icon = icon("bar-chart")
      ),
      menuItem( #menu 4
        "Análise 3",
        tabName = "analise3",
        icon = icon("bar-chart")
      ),
      menuItem( #menu 5
        "Análise 4",
        tabName = "analise4",
        icon = icon("bar-chart")
      ),
      menuItem( #menu 6
        "Análise 5",
        tabName = "analise5",
        icon = icon("bar-chart")
      ),
      menuItem( #menu 7
        "Análise 6",
        tabName = "analise6",
        icon = icon("bar-chart"))
    )
  ),
  
  #rodapé  
  footer = dashboardFooter(
    left = ""
  ), 
  
  
  #corpo: identifica em qual aba aparece cada conteudo  
  body = dashboardBody(
    tabItems(
      
      #tabinicial  
      tabItem(
         tabName = "analise0",
         fluidRow(
           infoBox(
             title = "O MAPA DOS HITS DA BILLBOARD",
             subtitle = "Explore nas abas laterais a composição e tendências do ranking da billboard hot 100 - (dados de 1958 até 2024)", 
             icon = icon("music"),
             color = "info",      
             fill = TRUE,         # Tinha feito inicialmente com jumbotron, utilizado IA porque não consegui mexer no tamanho do jumbotron
             width = 12
           )
         ),
      
        
        fluidRow( 
          #espaço para o grafico
          box(
            status = "secondary",
            title = "Aparições Semanais de Músicas por ano (Com Repetições)",
            width = 12,
            collapsible = TRUE,
            plotOutput("grafico_entradas_por_ano", height = "320px")
            )
          )
        ),
          
         
       # tab analise 1
      tabItem(
        tabName = "analise1",
        fluidRow(
          box(
            width = 12,
            title = "Estreias de musicas, cantores,compositores e produtores por ano"
          )                         
        )
      ),
        
      
      #tab analise 2
      tabItem(
        tabName = "analise2",
        fluidRow(
          box(
            width = 12,
            title = "Músicas que permaneceram no top 10 por mais tempo"
          )                         
        )
      ),
      
      #tab analise 3
      tabItem(
        tabName = "analise3",
        fluidRow(
          box(
            width = 12,
            title = "Cantores que permaneceram no top 10 por mais tempo"
          )
        )
      ),
      #tab analise 4
      tabItem(
        tabName = "analise4",
        fluidRow(
          box(
            width = 12,
            title = "Cantores que compuseram suas proprias musicas(%)"
          )
        )
      ),
      #tab analise 5
      tabItem(
        tabName = "analise5",
        fluidRow(
          box(
            width = 12,
            title = "Relação entre Gênero dos Compositores e dos Cantores que interpretam suas musicas"
          )
        )
      ),
      #tab analise 6
      tabItem(
        tabName = "analise6",
        fluidRow(
          box(
            width = 12,
            title = "Palavras que mais aparecem nos nomes das musicas"
          )
        )
      )
      
      
    ) #body
  ) #tab
) #fuid


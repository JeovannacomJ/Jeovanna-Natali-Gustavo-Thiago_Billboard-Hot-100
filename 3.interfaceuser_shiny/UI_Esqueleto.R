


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
      )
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
        
        jumbotron( #uma caixa para fazer a introdução
          title = "O mapa dos hits da Billboard",
          status = "info", #usar lead se quiser um subtítulo
          "ideia inicial"
        ),
        
        fluidRow( 
          #colocando a primeira caixa 
          box(
           
            status = "secondary",
            title = "Quantidade de estreias de músicas no ranking",
            subtitle = "divisão em décadas"
          
          ),
          #segunda caixa
          box(
            status = "secondary",
            title = "quantidade de estreias de artistas no ranking",
            subtitle = "divisão em décadas"
          )
          
          ##inserir grafico direito  aqui          
        )
        ),
        
      
      #tab analise 1
      tabItem(
        tabName = "analise1",
        fluidRow(
          box(
            width = 12,
            title = "Músicas que permaneceram no top 10 por mais tempo"
          )                         
        )
      ),
      
      #tab analise 2
      tabItem(
        tabName = "analise2",
        fluidRow(
          box(
            width = 12,
            title = "Cantores que permaneceram no top 10 por mais tempo"
          )
        )
      ),
      #tab analise 3
      tabItem(
        tabName = "analise3",
        fluidRow(
          box(
            width = 12,
            title = "Cantores que compuseram suas proprias musicas(%)"
          )
        )
      ),
      #tab analise 4
      tabItem(
        tabName = "analise4",
        fluidRow(
          box(
            width = 12,
            title = "Relação entre Gênero dos Compositores e dos Cantores que interpretam suas musicas"
          )
        )
      ),
      #tab analise 5
      tabItem(
        tabName = "analise5",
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


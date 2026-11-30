

#chamando as abas que contem gráficos
source("2.server_shiny/Aba_inicio.R", local = TRUE)


## server com os outputs!

server <- function(input, output,session) {
  
  output$grafico_entradas_por_ano <- renderPlot({
    grafico_entradas_por_ano 
  })
  
  # output$grafico_estreias_artistas <- renderPlot({
  #   grafico_estreias_artistas
  # })
  
  
}

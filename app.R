


library(shiny)

#Chamando cod. da interface que esta dentro da pasta:
source("3.interfaceuser_shiny/UI_Esqueleto.R",local = TRUE)




# o server vai ficar em pasta separada! isso é só pra teste
server <- function(input, output) {
   
}

# Run the application 
shinyApp(ui = ui, server = server)

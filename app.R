


library(shiny)

#Chamando cod. da interface que esta dentro da pasta:
source("3.interfaceuser_shiny/UI_Esqueleto.R",local = TRUE)




# o server vai ficar em pasta separada!
#server <- function(input, output) {
   #}

source("2.server_shiny/output_todos_os_graficos.R",local = TRUE)






# Run the application 
shinyApp(ui = ui, server = server)

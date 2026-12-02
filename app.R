
#----

library(shiny)

#Chamando cod. da interface que esta dentro da pasta:
source("3.interfaceuser_shiny/ui.R",local = TRUE)




# server em pasta separada!
source("2.server_shiny/output_todos_os_graficos.R",local = TRUE)



# Run the application 
shinyApp(ui = ui, server = server)


#                          
# library(rsconnect)
# rsconnect::deployApp()

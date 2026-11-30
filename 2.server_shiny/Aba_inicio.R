
##grafico  1- página inicial

  #biblioteca pacotes
library(readr)
library(lubridate)
library(dplyr)
library (ggplot2)


billboard <- read.csv("4.referencias/billboard.csv")
#head(billboard)
#glimpse(billboard)



#Total de Aparições Semanais de Músicas (Com Repetições)

  entradas_por_ano <- bd %>%
    mutate(year = lubridate::year(data)) %>%
    count(year, name = "total_aparicoes")
  
  entradas_por_ano <- filter(entradas_por_ano, !year %in% 2025)
  entradas_por_ano
  
  
  total <- sum(entradas_por_ano$total_aparicoes)
  total

  
#grafico de linhas
  
  grafico_entradas_por_ano <- 
   ggplot(entradas_por_ano, aes(x = year, y = total_aparicoes)) +
   geom_line(color = "#3c8dbc", linewidth = 1) + 
   scale_x_continuous(breaks = seq(1958,2024,by= 11)) +
   scale_y_continuous( limits = c(0,40),
                       breaks = seq(0,40, by=5)) +  
   labs(
     x = "Ano",
     y = "Aparições semanais de músicas",
     caption = "Total acumulado no período: 1.176 aparições semanais"
   ) 
  grafico_entradas_por_ano


#grafico aba 1 - Estreias de musicas, cantores,compositores e produtores por ano.

#biblioteca pacotes
library(readr)
library(lubridate)
library(dplyr)
library (ggplot2)


billboard <- read.csv("4.referencias/billboard.csv")
#head(billboard)
#glimpse(billboard)


#ajustar data
bd <- billboard |>
  mutate(data = as.Date(date))

## Quantidade de estreias de musicas no ranking (ano)
 
  
  #  Estreias de MÚSICAS 
  grupo <-group_by(bd,song, artist) #musica e artista pq tem musicas de mesmo nome
  estreias_musicas <- summarise(grupo, data_estreia_m = min(data,na.rm = TRUE), .groups = "drop")
  
  #ano de cada estreia    
  estreias_musicas$ano <-  year(estreias_musicas$data_estreia_m)
  estreias_mcontagem <- count(estreias_musicas,ano,name = "qnt_estreias_musicas")
  
  #em 1958 começou no mes 8, tenho que deixar claro mas vou manter para não gearar analises erradas de tempo de permanencia das musicas
  #2025 só tem mes 1, vou desconsiderar para comparar anos completos
  
  estreias_mcontagem <- filter(estreias_mcontagem, !ano %in% 2025)
  estreias_mcontagem
  



## Quantidade de estreias de artistas no ranking(ano)

  #estreia do artista
  grupoa <- group_by(bd, artist)
  estreias_artistas <- summarise(grupoa,data_estreia_a = min(data,na.rm = TRUE), .groups = "drop")
  
  #ano de cada estreia
  estreias_artistas$ano <- year(estreias_artistas$data_estreia_a)
  estreias_acontagem <- count(estreias_artistas,ano,name = "qnt_estreias_artistas")
  
  estreias_acontagem <- filter(estreias_acontagem, !ano %in% 2025)
  estreias_acontagem

  
  
  
##Quantidade de estreias de compositores no ranking(ano)
  
  #estreia compositores
  grupoc <- group_by(bd,songwriters)
  estreias_compositores <- summarise(grupoc,data_estreia_c = min(data,na.rm = TRUE), .groups = "drop")
  
  #ano de cada estreia
  estreias_compositores$ano <- year(estreias_compositores$data_estreia_c)
  estreias_ccontagem <- count(estreias_compositores,ano,name = "qnt_estreias_compositores")
  
  estreias_ccontagem <- filter(estreias_ccontagem, !ano %in% 2025)
  estreias_ccontagem
  

-------------
  
  
  
  
# Gráfico 1: Estreias de músicas por ano
grafico_estreias_musicas <- 
  ggplot(estreias_mcontagem , aes(x = ano, y = qnt_estreias_musicas)) +
  geom_line(color = "#3c8dbc", linewidth = 1) +
  scale_x_continuous(breaks = seq(1958, 2024, by = 11)) +
  scale_y_continuous( limits = c(0,35),
                      breaks = seq(0, 35, by = 5)) +
  labs(
    x = "Ano",
    y = "Estreias de músicas"
  ) +
  theme_minimal(base_size = 13)

grafico_estreias_musicas 


#Gráfico 2: Estreias artistas
grafico_estreias_artistas <- 
  ggplot(estreias_acontagem, aes(x = ano, y= qnt_estreias_artistas)) +
  geom_line(color = "#3c8dbc", linewidth = 1) + #grafico de linha
  scale_x_continuous(breaks = seq(1958,2024,by= 11)) +
  scale_y_continuous( limits = c(0,35),
                      breaks = seq(0,40, by=5)) +   #ia denovo porque nunca tinha deixado limite fixo 
  labs(
    x = "Ano",
    y = "Estreias de artistas"
  ) +
  theme_minimal(base_size = 13)

grafico_estreias_artistas



#grafico aba 1 - Estreias de musicas, cantores,compositores e produtores por ano.

#biblioteca pacotes
library(readr)
library(lubridate)
library(dplyr)
library (ggplot2)
library(stringr)
library(tidyr)

billboard <- read.csv("4.referencias/billboard.csv")
#head(billboard)
#glimpse(billboard)


#ajustar data
bd <- billboard |>
  mutate(data = as.Date(date))

## Quantidade de estreias de musicas no ranking (decada)
 
  
  #  Estreias de MÚSICAS  ok
  grupo <-group_by(bd,song, artist) #musica e artista pq tem musicas de mesmo nome
  estreias_musicas <- summarise(grupo, data_estreia_m = min(data,na.rm = TRUE), .groups = "drop")
  
  #ano de cada estreia    
  estreias_musicas$ano <-  year(estreias_musicas$data_estreia_m)
  estreias_musicas$decada <- paste0(floor(estreias_musicas$ano / 10) * 10, "s")
  estreias_mcontagem <- count(estreias_musicas,decada,name = "total")
  estreias_mcontagem$categoria <- "musicas"
  
  


##Filtro dos nomes de artistas compositores e produtores, separados em ;
  #usei ajuda da ia porque meus filtros não estavam funcionando
  
  bd_sem_na <- filter(
    bd,
    !is.na(data)
  )
  
 #-------------------------------------------------------------------
##estreias de compositores no ranking(decada)
  
  # 2. Separa cada nome separado por ";" em uma linha própria
  bd_separado <- separate_longer_delim(
    bd_sem_na,
    songwriters_w_o_interpolation_sample_credits,
    delim = ";"
  )
  # 3. Limpa espaços extras e cria uma coluna com nome simples ("compositor")
  bd_limpo <- mutate(
    bd_separado,
    compositor = str_squish(songwriters_w_o_interpolation_sample_credits)
  )
  bd_limpo <- filter(bd_limpo, compositor != "" & !is.na(compositor) )
  
  # 4. Agrupa por cada compositor individual e pega a menor data (estreia)
  grupoc <- group_by(bd_limpo, compositor)
  estreias_compositores <- summarise(
    grupoc,
    data_estreia_c = min(data, na.rm = TRUE),
    .groups = "drop"
  )
  
  #ano de cada estreia
  estreias_compositores$ano <- year(estreias_compositores$data_estreia_c)
  estreias_compositores$decada <- paste0(floor(estreias_compositores$ano / 10) * 10, "s")
  estreias_ccontagem <- count(estreias_compositores,decada,name = "total")
  estreias_ccontagem$categoria <- "compositores"
 

#------------------------------------------------------------
## Quantidade de estreias/cantores de artistas no ranking(decadas)  
  
  # 2. Separa cada nome separado por ";" em uma linha própria
  bd_separadoa <- separate_longer_delim(
    bd_sem_na,
    artist,
    delim = ";"
  )
  # 3. Limpa espaços extras e cria uma coluna com nome simples ("artista")
  bd_limpoa <- mutate(
    bd_separadoa,
    artista = str_squish(artist)
  )
  bd_limpoa <- filter(bd_limpoa, artista != "", !is.na(artista))
  
  # 4. Agrupa por cada artista individual e pega a menor data (estreia)
  grupoa <- group_by(bd_limpoa, artista)
  estreias_artistas <- summarise(
    grupoa,
    data_estreia_a = min(data, na.rm = TRUE),
    .groups = "drop"
  )
  
  #ano de cada estreia
  estreias_artistas$ano <- year(estreias_artistas$data_estreia_a)
  estreias_artistas$decada <- paste0(floor(estreias_artistas$ano / 10) * 10, "s")
  estreias_acontagem <- count(estreias_artistas,decada,name = "total")
  estreias_acontagem$categoria <- "cantores"
  

  
##Quantidade de estreias produtores  
  # 2. Separa cada nome separado por ";" em uma linha própria
  # bd_separadop <- separate_longer_delim(
  #   bd_sem_na,
  #   producers,
  #   delim = ";"
  # )
  # # 3. Limpa espaços extras e cria uma coluna com nome simples ("produtor")
  # bd_limpop <- mutate(
  #   bd_separadop,
  #   produtor = str_squish(producer)
  # )
  # bd_limpop <- filter(bd_limpop, artista != "")
  # 
  # # 4. Agrupa por cada produtor individual e pega a menor data (estreia)
  # grupop <- group_by(bd_limpop, produtor)
  # estreias_produtores <- summarise(
  #   grupop,
  #   data_estreia_p = min(data, na.rm = TRUE),
  #   .groups = "drop"
  # )
  # 
  # 
  # 
  # #ano de cada estreia
  # estreias_produtores$ano <- year(estreias_produtores$data_estreia_a)
  # estreias_pcontagem <- count(estreias_artistas,ano,name = "qnt_estreias_artistas")
  # 
  # estreias_pcontagem <- filter(estreias_acontagem, !ano %in% 2025)
  # estreias_pcontagem
  # 
  

  
 
  
  
 

  # Juntar 3 variáveis desejadas
 
  
  niveis_decada <- c("1950s", "1960s", "1970s", "1980s", "1990s", "2000s", "2010s", "2020s")
  estreias_mcontagem$categoria <- "musicas"
  estreias_acontagem$categoria <- "cantores"
  estreias_ccontagem$categoria <- "compositores"
  
  base_decadas <- bind_rows(estreias_mcontagem, estreias_acontagem, estreias_ccontagem)
  base_decadas$decada <- factor(base_decadas$decada, levels = niveis_decada)
  base_decadas$categoria <- factor(
    base_decadas$categoria,
    levels = c("musicas", "cantores", "compositores"),
  )
  
  
  
  
    
    ### 2. Gráfico com barras finas lado a lado por década
    
  grafico_estreias_decada <- ggplot(
    base_decadas,
    aes(x = decada, y = total, fill = categoria)
  ) +
    geom_col(
      position = position_dodge(width = 0.65, preserve = "single"),
      width = 0.55
    ) +
    scale_fill_manual(
      values = c(
        "musicas" = "#3c8dbc",
        "cantores" = "#7a9a5b",
        "compositores" = "#9b5968"
      )
    ) +
    labs(
      title = "Estreias por Década: Músicas, Cantores e Compositores",
      x = "Década",
      y = "Quantidade de estreias",
      fill = "Variável",
      caption = "Barras agrupadas por década; selecione ou remova categorias para comparar."
    ) +
    theme_minimal() +
    theme(
      legend.position = "top",
      panel.grid.minor = element_blank()
    )
  
  
    

  

  
  

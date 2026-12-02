library(shiny)
library(bs4Dash)
library(plotly)
library(dplyr)
library(tidyr)
library(stringr)     # busca de palavras nas letras
library(tidytext)    # separa as letras em palavras e traz a lista de stop words
library(wordcloud)   # nuvem de palavras



dados <- read.csv("4.referencias/billboard.csv",
                  stringsAsFactors = FALSE, na.strings = c("NA", ""),
                  fileEncoding = "UTF-8")

dados$ano     <- as.integer(substr(dados$date, 1, 4))   #pega so os 4 primeiros digitos da data
dados <- dados[dados$ano <= 2024, ]   #2025 fica de fora do dashboard inteiro (ano incompleto, so 1 hit)
dados$decada  <- floor(dados$ano / 10) * 10   #1987 vira 1980
dados$periodo <- floor(dados$ano / 5) * 5     #1987 vira 1985 (grupos de 5 anos)

#genero principal (pop; rock vira apenas pop)
dados$genero <- sub(";.*", "", dados$cdr_genre)   #apaga tudo a partir do primeiro ";"
dados$genero[is.na(dados$genero)] <- "Desconhecido"

# Separa "Folk/Country" em dois gêneros usando o estilo (cdr_style):
# se o estilo menciona "Country" vira Country, senão vira Folk
eh_folk_country <- dados$genero == "Folk/Country"
dados$genero[eh_folk_country] <- ifelse(grepl("Country", dados$cdr_style[eh_folk_country]),
                                        "Country", "Folk")

#numero de escritores por musica
#strsplit separa os nomes pelo ";" e lengths conta quantos nomes ficaram em cada musica
dados$n_escritores <- lengths(strsplit(dados$songwriters, ";"))

#artista principal: tira o "ft. ..." do nome (ex: "Rihanna ft. Drake" vira "Rihanna"),
#senao o mesmo cantor apareceria separado em cada dueto
dados$artista_principal <- trimws(sub("\\s+ft\\..*$", "", dados$artist))

#participacoes (ft.): TRUE se o hit tem convidado; "convidado" = texto que vem depois do "ft."
#(ex: "Rihanna ft. Drake" -> tem_ft = TRUE e convidado = "Drake")
dados$tem_ft    <- grepl("\\s+ft\\.", dados$artist)
dados$convidado <- ifelse(dados$tem_ft,
                          trimws(sub("^.*?\\s+ft\\.\\s*", "", dados$artist, perl = TRUE)),
                          NA_character_)

#generos com pelo menos 10 hits (do mais para o menos frequente)
contagem_generos   <- sort(table(dados$genero[dados$genero != "Desconhecido"]),
                           decreasing = TRUE)
todos_generos      <- names(contagem_generos)                       #lista usada no filtro de genero
generos_principais <- names(contagem_generos[contagem_generos >= 10])
generos_populares  <- head(generos_principais, 6)                   #so os 6 mais frequentes (usado no mapa de calor)

#instrumentos = nomes das colunas 
instrumentos <- c(
  "guitar_based", "piano_keyboard_based", "bass_based", "orchestral_strings",
  "horns_winds", "handclaps_snaps", "accordion", "banjo", "bongos", "clarinet",
  "cowbell", "flute_piccolo", "harmonica", "human_whistling", "kazoo", "mandolin",
  "pedal_lap_steel", "ocarina", "saxophone", "sitar", "trumpet", "ukulele", "violin"
)

#retira os instrumentos que foram usado em menos de 10 hits (ordenados do mais ao menos usado)
#as colunas sao 0 ou 1, entao colSums soma quantos hits usaram cada instrumento
uso_total <- colSums(dados[, instrumentos])
instr_ok  <- names(sort(uso_total[uso_total >= 10], decreasing = TRUE))

#grandes grupos de gravadoras (o csv nao marca quem e independente, entao independente = parent label fora desta lista)
#para mudar o que conta como independente, e so mexer nesta lista
grupos_grandes <- c("Warner Bros.", "TimeWarner", "Sony", "CBS", "Vivendi", "Universal",
                    "Polygram", "MCA", "EMI", "BMG", "RCA")


#temas das letras (a coluna lyrical_topic pode ter varios temas separados por ";")
dados$id <- seq_len(nrow(dados))   #numero de cada musica (para nao contar a mesma musica duas vezes)
dados$topico <- ifelse(dados$lyrical_topic == "Unclear", NA, dados$lyrical_topic)   #"Unclear" = tema nao definido, entao nao conta
dados$tema_principal <- sub(";.*", "", dados$topico)   #so o primeiro tema da lista (usado na diversidade)

#uma linha por musica x tema (separate_rows quebra os temas separados por ";" em linhas)
temas_musica <- dados %>%
  filter(!is.na(topico)) %>%
  select(id, topico) %>%
  separate_rows(topico, sep = ";") %>%
  rename(tema = topico) %>%
  distinct()

#temas citados em pelo menos 15 hits (do mais para o menos frequente)
contagem_temas <- sort(table(temas_musica$tema), decreasing = TRUE)
temas_ok       <- names(contagem_temas[contagem_temas >= 15])

#caracteristicas sonoras usadas na diversidade
#scale() coloca todas na mesma escala (z-score), senao o bpm (ate 200) pesaria mais que a danceability
car_som <- c("bpm", "energy", "danceability", "happiness", "loudness_d_b", "acousticness")
z_som   <- as.data.frame(scale(dados[, car_som]))
names(z_som) <- paste0("z_", car_som)
dados   <- cbind(dados, z_som)



#paleta de cores
#________________________________________________________
preto <- "#111111"; vermelho <- "#E53935"; cinza <- "#7A7A7A"
azul  <- "#1E88E5"; amarelo  <- "#FFC107"; verde <- "#43A047"; laranja <- "#FB8C00"
cor_texto <- "#111111"; cor_grade <- "#E3E3E3"; cor_fundo <- "#F5F5F5"

#paleta para graficos com varias categorias (as cores se repetem se tiver mais de 12)
pal_cat <- c(preto, vermelho, azul, amarelo, verde, laranja,
             cinza, "#B71C1C", "#0D47A1", "#1B5E20", "#E65100", "#B8B8B8")
pal_faixa <- c("1" = "#D9D9D9", "2" = "#8C8C8C", "3" = "#111111", "4+" = vermelho)   #uma cor para cada faixa de escritores
cor_instr <- setNames(rep(pal_cat, length.out = length(instr_ok)), instr_ok)         #uma cor fixa para cada instrumento

tipo_escreve  <- "Artista é um dos autores"
tipo_sozinho  <- "Artista é o único autor"
cor_tipos     <- setNames(c(preto, vermelho), c(tipo_escreve, tipo_sozinho))

#uma cor fixa para cada genero (usada nos graficos de genero; cores bem diferentes entre si)
pal_genero <- c(preto, vermelho, azul, amarelo, verde, "#8E24AA", "#00ACC1", "#EC407A",
                laranja, "#795548", cinza, "#B8B8B8")
cor_genero <- setNames(rep(pal_genero, length.out = length(todos_generos)), todos_generos)

#minimo de hits para um ano entrar na diversidade (automatico: 30% da mediana de hits por ano, ~5)
#anos com poucos hits ficam de fora, pois o indice nao e confiavel com amostras pequenas
min_hits_ano <- round(median(table(dados$ano)) * 0.3)

#nomes e cores das 4 dimensoes da diversidade
rotulo_dim <- c(genero_i = "Gêneros", tema_i = "Temas", som_i = "Sonoridade", instrumentos_i = "Instrumentos")
cor_dim    <- setNames(c(preto, vermelho, azul, amarelo), unname(rotulo_dim))

#tamanho fixo dos rankings da aba Cantores (antes era controlado por um slider)
n_rank_art <- 10

#palavras que ficam fora da nuvem (alem das stop words em ingles do tidytext)
#interjeicoes e abreviacoes que aparecem muito nas letras mas nao carregam sentido
palavras_ignoradas <- c("oh", "ooh", "yeah", "yea", "uh", "huh", "hey", "ah", "whoa", "woah", "mmm", "hmm",
                        "la", "na", "da", "doo", "ha", "yo", "ya", "em", "gonna", "wanna", "gotta",
                        "ll", "ve", "re", "don", "ain", "cause", "till")

#uma linha por musica x palavra (so palavras com sentido), calculada uma unica vez
#o "." vira espaco antes de separar, senao "hearts.That" viraria uma palavra so
palavras_musica <- dados %>%
  filter(!is.na(lyrics)) %>%
  transmute(id, lyrics = str_replace_all(lyrics, "[.]", " ")) %>%
  unnest_tokens(palavra, lyrics) %>%                 #uma linha por palavra de cada letra
  distinct(id, palavra) %>%                          #cada musica conta uma vez so
  anti_join(tidytext::stop_words, by = c("palavra" = "word")) %>%   #tira "the", "and", "you"...
  filter(!palavra %in% palavras_ignoradas, nchar(palavra) > 2, !str_detect(palavra, "[0-9]"))

# Aplica o visual padrão em qualquer gráfico plotly
# ZOOM: arraste sobre o gráfico para dar zoom na região; duplo clique volta ao tamanho original.
# Ao passar o mouse aparece uma barra pequena com mover (pan), + , - e reiniciar.
# zoom = FALSE trava tudo (usado só no gráfico slope, que tem rótulos nas margens)
#yextra serve para mandar configuracoes extras so do eixo y (ex: a ordem das categorias)
estilo <- function(p, xtitulo = "", ytitulo = "", yextra = list(), zoom = TRUE) {
  p %>%
    layout(
      font = list(family = "Poppins, Segoe UI, sans-serif", color = cor_texto),
      paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",   #fundo transparente
      dragmode = if (zoom) "zoom" else FALSE,   #arrastar = desenhar a caixa de zoom
      xaxis = list(title = xtitulo, gridcolor = cor_grade, zeroline = FALSE,
                   fixedrange = !zoom),   #fixedrange = TRUE impede o zoom no eixo
      yaxis = c(list(title = ytitulo, gridcolor = cor_grade, zeroline = FALSE,
                     automargin = TRUE, fixedrange = !zoom), yextra),   #automargin evita cortar nomes grandes
      legend = list(orientation = "h", y = -0.25),   #legenda na horizontal, abaixo do grafico
      margin = list(t = 10, r = 10),
      hoverlabel = list(font = list(family = "Poppins, sans-serif"))
    ) %>%
    config(displaylogo = FALSE,
           displayModeBar = if (zoom) "hover" else FALSE,   #barra so aparece ao passar o mouse
           modeBarButtons = list(list("pan2d", "zoomIn2d", "zoomOut2d", "resetScale2d")),
           scrollZoom = FALSE,                   #a rodinha continua rolando a pagina (nao da zoom)
           doubleClick = "reset+autosize")       #duplo clique volta ao zoom original
}

# Fixa a ordem das categorias do eixo y (a 1ª fica embaixo)
#fixedrange = TRUE: nos eixos de categorias o zoom funciona so na horizontal
ordem_y <- function(v) list(categoryorder = "array", categoryarray = v, fixedrange = TRUE)

# Gráfico de pontos (estilo pirulito): d[[y]] = categorias, d[[valor]] = valores
#o "palito" e uma barra de erro que vai de 0 ate o ponto (arrayminus = o proprio valor)
ponto_ranking <- function(d, valor, y, titulo_x, cor, dica) {
  plot_ly(d, x = d[[valor]], y = d[[y]], type = "scatter", mode = "markers",
          text = dica, hoverinfo = "text", marker = list(color = cor, size = 13),
          error_x = list(type = "data", symmetric = FALSE, array = rep(0, nrow(d)),
                         arrayminus = d[[valor]], color = cor_grade, thickness = 2, width = 0)) %>%
    estilo(titulo_x, "", yextra = ordem_y(d[[y]]))
}

# Mapa de calor: d tem colunas x, y, pct
mapa_calor <- function(d, xs, ys, cor_final) {
  #monta a matriz de valores: cada linha e um instrumento (y) e cada coluna uma decada/genero (x)
  z <- matrix(0, nrow = length(ys), ncol = length(xs))
  z[cbind(match(d$y, ys), match(d$x, xs))] <- d$pct   #coloca cada pct na posicao certa
  #matriz de textos que aparece ao passar o mouse (mesmo formato da matriz z)
  texto <- matrix(paste0(rep(ys, times = length(xs)), "<br>",
                         rep(xs, each = length(ys)), ": ", round(z, 1), "% dos hits"),
                  nrow = length(ys))
  #sqrt(z) so muda a cor (nao o texto): deixa valores pequenos mais visiveis
  plot_ly(x = xs, y = ys, z = sqrt(z), text = texto, hoverinfo = "text",
          type = "heatmap", showscale = FALSE, xgap = 3, ygap = 3,
          colorscale = list(c(0, cor_fundo), c(1, cor_final))) %>%
    estilo(yextra = ordem_y(ys)) %>%
    layout(xaxis = list(categoryorder = "array", categoryarray = xs, side = "top",
                        fixedrange = FALSE))   #side = "top" coloca os rotulos do eixo x em cima
}

#mostra a mensagem no lugar do grafico quando o filtro nao deixa nenhum dado
precisa <- function(d, msg = "Sem dados para este filtro") validate(need(nrow(d) > 0, msg))
#arredonda e coloca sufixo (ex: "%"); se nao tiver valor mostra "-"
fmt <- function(x, sufixo = "") {
  if (length(x) == 0 || is.na(x) || is.nan(x) || is.infinite(x)) "-" else paste0(round(x, 1), sufixo)
}

# Indice de Simpson (sem vies): chance de duas musicas sorteadas terem categorias diferentes
#0 = todas iguais (homogeneo); perto de 1 = muita variedade
simpson <- function(x) {
  x <- x[!is.na(x)]   #ignora musicas sem a informacao
  n <- length(x)
  if (n < 2) return(NA_real_)   #com menos de 2 musicas nao da para comparar
  contagem <- as.numeric(table(x))   #quantas musicas tem em cada categoria
  1 - sum(contagem * (contagem - 1)) / (n * (n - 1))
}

# Dispersao media das colunas de d (f = sd ou var): perto de 0 = musicas parecidas entre si
dispersao <- function(d, f) {
  d <- d[complete.cases(d), , drop = FALSE]   #tira as linhas com algum NA
  if (nrow(d) < 2) return(NA_real_)
  mean(apply(d, 2, f))   #aplica f em cada coluna e tira a media
}

# Coloca os valores na escala 0-100 (0 = menor valor, 100 = maior valor)
rescala <- function(v) {
  if (all(is.na(v)) || max(v, na.rm = TRUE) == min(v, na.rm = TRUE)) return(rep(50, length(v)))   #sem variacao: tudo no meio
  (v - min(v, na.rm = TRUE)) / (max(v, na.rm = TRUE) - min(v, na.rm = TRUE)) * 100
}

# Afasta rotulos que ficariam um em cima do outro (usado no grafico slope)
# y = posicao original de cada rotulo; folga = distancia minima entre dois rotulos
# empurra cada par que esta apertado, meio a meio, ate ninguem se sobrepor; devolve as novas posicoes
espalhar <- function(y, folga) {
  o   <- order(y)
  pos <- y[o]
  if (length(pos) > 1) {
    for (volta in 1:500) {
      moveu <- FALSE
      for (i in 2:length(pos)) {
        falta <- folga - (pos[i] - pos[i - 1])
        if (falta > folga * 0.01) {
          pos[i]     <- pos[i] + falta / 2
          pos[i - 1] <- pos[i - 1] - falta / 2
          moveu <- TRUE
        }
      }
      if (!moveu) break
    }
  }
  res <- numeric(length(y))
  res[o] <- pos   #volta para a ordem original
  res
}


# ESTREIAS (preparo)
#________________________________________________________
#estreia = primeira vez que uma musica, um cantor ou um compositor aparece no nº 1
#e calculada UMA vez com todo o historico: se fosse calculada depois do filtro de periodo,
#quem estreou em 1965 pareceria estreante em 1990 ao filtrar de 1990 em diante

#o csv pode ter a coluna de compositores sem creditos de interpolacao/sample; se nao tiver, usa "songwriters"
col_compositores <- if ("songwriters_w_o_interpolation_sample_credits" %in% names(dados)) {
  "songwriters_w_o_interpolation_sample_credits"
} else "songwriters"

#separa os nomes por ";" (um por linha) e guarda, para cada nome, o hit (id) e o ano da primeira aparicao
estreia_por_nome <- function(d, coluna) {
  d %>%
    select(id, ano, date, nome = all_of(coluna)) %>%
    separate_rows(nome, sep = ";") %>%
    mutate(nome = str_squish(nome)) %>%
    filter(!is.na(nome), nome != "") %>%
    arrange(date, id) %>%
    group_by(nome) %>%
    slice(1) %>%                      #fica so com a linha mais antiga de cada nome
    ungroup() %>%
    select(nome, id_estreia = id, ano)
}

estreia_cantores      <- estreia_por_nome(dados, "artist")
estreia_compositores  <- estreia_por_nome(dados, col_compositores)

#uma linha por estreia (ano + categoria). Musica = song + artist, pois ha musicas com o mesmo nome
base_estreias <- bind_rows(
  dados %>% group_by(song, artist) %>% summarise(ano = min(ano), .groups = "drop") %>%
    transmute(ano, categoria = "musicas"),
  estreia_cantores     %>% transmute(ano, categoria = "cantores"),
  estreia_compositores %>% transmute(ano, categoria = "compositores")
) %>%
  mutate(decada = floor(ano / 10) * 10)

#uma linha por hit: tem cantor estreante? tem compositor estreante?
hits_estreia <- dados %>%
  transmute(id, ano, decada, periodo,
            novo_cantor     = id %in% estreia_cantores$id_estreia,
            novo_compositor = id %in% estreia_compositores$id_estreia)

#os dados comecam em 1958, entao nos primeiros anos TODO nome parece novo (nao ha historico anterior)
#os graficos de renovacao comecam depois desse periodo inicial (1958-59)
ano_base_renovacao <- min(dados$periodo) + 5

#nº acumulado de cantores e compositores diferentes que ja chegaram ao nº 1, ano a ano (desde o inicio)
acum_estreias <- base_estreias %>%
  filter(categoria != "musicas") %>%
  count(ano, categoria) %>%
  complete(ano = min(dados$ano):max(dados$ano), categoria = c("cantores", "compositores"),
           fill = list(n = 0)) %>%
  group_by(categoria) %>%
  arrange(ano) %>%
  mutate(acumulado = cumsum(n)) %>%
  ungroup()

#nome de cada categoria na legenda e cor (mesma paleta do resto do dashboard)
rotulo_estreia <- c(musicas = "Músicas", cantores = "Cantores", compositores = "Compositores")
cor_estreia    <- c("Músicas" = azul, "Cantores" = verde, "Compositores" = vermelho)


# Server
#______________________________________________________________________
function(input, output, session) {
  
  #ajusta os controles com base nos dados
  updateSliderInput(session, "anos", min = min(dados$ano), max = max(dados$ano),
                    value = range(dados$ano))
  updateSelectInput(session, "genero_escritores", choices = c("Todos", todos_generos))
  updateSelectInput(session, "inst_escolhidos", choices = instr_ok,
                    selected = head(instr_ok, 4))   #ja comeca com os 4 mais usados marcados
  updateSelectInput(session, "tema_escolhidos", choices = temas_ok,
                    selected = head(temas_ok, 4))   #ja comeca com os 4 temas mais comuns marcados
  
  #dados filtrados pelo periodo da barra lateral
  #reactive = refaz o calculo sozinho sempre que o slider de anos mexe
  d_f <- reactive({
    req(input$anos)   #espera o slider existir antes de calcular
    dados %>% filter(ano >= input$anos[1], ano <= input$anos[2])
  })
  
  
  # INICIO
  #_______________________________________________________________
  #numeros das caixinhas (nao respondem ao filtro de periodo)
  output$kpi_total    <- renderText(nrow(dados))
  output$kpi_artistas <- renderText(n_distinct(dados$artist))
  output$kpi_anos     <- renderText(max(dados$ano) - min(dados$ano) + 1)
  
  #grafico de linhas: nº de aparicoes semanais (musicas que chegaram ao nº 1) em cada ano
  #cada linha do csv e uma musica no nº 1, entao contar as linhas de cada ano da o total de aparicoes
  #(nao responde ao filtro de periodo, como as caixinhas do Inicio)
  entradas_por_ano <- dados %>%
    count(ano, name = "total_aparicoes")
  
  output$grafico_entradas_por_ano <- renderPlotly({
    total <- sum(entradas_por_ano$total_aparicoes)
    d <- entradas_por_ano %>%
      mutate(dica = paste0(ano, "<br>", total_aparicoes, " aparições semanais"))   #texto ao passar o mouse
    plot_ly(d, x = ~ano, y = ~total_aparicoes, type = "scatter", mode = "lines+markers",
            text = ~dica, hoverinfo = "text",
            line = list(color = "#3c8dbc", width = 3),
            marker = list(color = "#3c8dbc", size = 6)) %>%
      estilo("Ano", "Aparições semanais de músicas") %>%
      layout(xaxis = list(tickvals = seq(1958, 2024, by = 11)),   #marcacoes de 11 em 11 anos, como no grafico original
             yaxis = list(range = c(0, 40), dtick = 5),
             margin = list(b = 60),
             annotations = list(list(   #legenda (caption) no canto inferior direito
               text = paste0("Total acumulado no período: ",
                             format(total, big.mark = ".", decimal.mark = ","), " aparições semanais"),
               x = 1, y = -0.28, xref = "paper", yref = "paper", xanchor = "right",
               showarrow = FALSE, font = list(size = 11, color = cinza))))
  })
  
  
  # CANTORES
  #________________________________________________________
  #uma linha por artista (principal), com os hits e as semanas no nº 1 dentro do periodo filtrado
  art_res <- reactive({
    d_f() %>%
      group_by(artista = artista_principal) %>%
      summarise(hits = n(),
                semanas = sum(weeks_at_number_one),
                media_sem = mean(weeks_at_number_one),
                primeiro = min(ano), ultimo = max(ano), .groups = "drop") %>%
      mutate(carreira = ultimo - primeiro,   #anos entre o primeiro e o ultimo nº 1
             dica = paste0(artista, "<br>", hits, " hits no nº 1<br>", semanas, " semanas no topo<br>",
                           primeiro, "–", ultimo))
  })
  
  #artista com mais hits (empate: o que ficou mais semanas)
  output$kpi_art_hits <- renderText({
    d <- art_res() %>% arrange(desc(hits), desc(semanas))
    if (nrow(d) == 0) "-" else paste0(d$artista[1], " (", d$hits[1], ")")
  })
  #artista com mais semanas somadas no nº 1
  output$kpi_art_semanas <- renderText({
    d <- art_res() %>% arrange(desc(semanas), desc(hits))
    if (nrow(d) == 0) "-" else paste0(d$artista[1], " (", d$semanas[1], ")")
  })
  #% de artistas que chegaram ao nº 1 uma unica vez
  output$kpi_art_unico <- renderText({
    d <- art_res()
    if (nrow(d) == 0) "-" else fmt(mean(d$hits == 1) * 100, "%")
  })
  #% dos hits do periodo que tem participacao (ft.)
  output$kpi_art_ft <- renderText({
    d <- d_f()
    if (nrow(d) == 0) "-" else fmt(mean(d$tem_ft) * 100, "%")
  })
  
  #ranking: artistas com mais hits no nº 1 (verde)
  output$art_rank_hits <- renderPlotly({
    d <- art_res() %>% arrange(desc(hits), desc(semanas)) %>% head(n_rank_art) %>% arrange(hits, semanas)
    precisa(d)
    ponto_ranking(d, "hits", "artista", "Nº de hits no nº 1", verde, d$dica)
  })
  
  #ranking: artistas com mais semanas somadas no nº 1
  output$art_rank_semanas <- renderPlotly({
    d <- art_res() %>% arrange(desc(semanas), desc(hits)) %>% head(n_rank_art) %>% arrange(semanas, hits)
    precisa(d)
    ponto_ranking(d, "semanas", "artista", "Semanas somadas no nº 1", vermelho, d$dica)
  })
  
  #ranking: maior intervalo entre o primeiro e o ultimo nº 1 (so artistas com 2+ hits)
  output$art_rank_carreira <- renderPlotly({
    d <- art_res() %>% filter(hits >= 2) %>%
      arrange(desc(carreira), desc(hits)) %>% head(n_rank_art) %>% arrange(carreira, hits) %>%
      mutate(dica = paste0(artista, "<br>", primeiro, " → ", ultimo, " (", carreira, " anos)<br>",
                           hits, " hits no nº 1"))
    precisa(d, "Nenhum artista com 2+ hits neste período")
    ponto_ranking(d, "carreira", "artista", "Anos entre o 1º e o último nº 1", azul, d$dica)
  })
  
  #bolhas: x = hits, y = semanas no topo, tamanho = media de semanas por hit (so artistas com 2+ hits) (azul)
  output$art_dispersao <- renderPlotly({
    d <- art_res() %>% filter(hits >= 2)
    precisa(d, "Nenhum artista com 2+ hits neste período")
    top <- d %>% arrange(desc(semanas), desc(hits)) %>% head(5)   #so os 5 maiores ganham nome no grafico
    plot_ly(d, x = ~hits, y = ~semanas, size = ~media_sem, sizes = c(8, 30),
            type = "scatter", mode = "markers", text = ~dica, hoverinfo = "text",
            marker = list(color = azul, opacity = 0.55, line = list(color = "white", width = 1))) %>%
      add_text(data = top, x = ~hits, y = ~semanas, text = ~artista, inherit = FALSE,
               textposition = "top center", textfont = list(size = 10, color = vermelho),
               hoverinfo = "skip", showlegend = FALSE) %>%
      estilo("Nº de hits no nº 1", "Semanas somadas no nº 1") %>%
      layout(showlegend = FALSE)
  })
  
  #barras agrupadas: % de artistas x % dos hits em cada faixa de quantidade de hits
  output$art_distribuicao <- renderPlotly({
    precisa(art_res())
    niveis <- c("1 hit", "2 hits", "3 hits", "4–5 hits", "6+ hits")
    d <- art_res() %>%
      mutate(faixa = cut(hits, c(0, 1, 2, 3, 5, Inf), labels = niveis)) %>%
      group_by(faixa, .drop = FALSE) %>%   #.drop = FALSE mantem faixas vazias (barra com 0)
      summarise(artistas = n(), qtd_hits = sum(hits), .groups = "drop") %>%
      mutate(`% dos artistas` = artistas / sum(artistas) * 100,
             `% dos hits`     = qtd_hits / sum(qtd_hits) * 100,
             faixa = as.character(faixa)) %>%
      pivot_longer(c(`% dos artistas`, `% dos hits`), names_to = "medida", values_to = "pct") %>%
      mutate(dica = ifelse(medida == "% dos artistas",
                           paste0(faixa, "<br>", artistas, " artistas (", round(pct), "% dos artistas)"),
                           paste0(faixa, "<br>", qtd_hits, " hits (", round(pct), "% dos hits)")))
    plot_ly(d, x = ~faixa, y = ~pct, color = ~medida,
            colors = c("% dos artistas" = preto, "% dos hits" = vermelho),
            type = "bar", text = ~dica, hoverinfo = "text", textposition = "none") %>%
      estilo("Hits no nº 1 por artista", "% do total") %>%
      layout(barmode = "group", xaxis = list(categoryorder = "array", categoryarray = niveis))
  })
  
  #barras: artista(s) com mais hits em cada decada (o nome vai ao lado da barra) (laranja)
  output$art_decada <- renderPlotly({
    d <- d_f() %>%
      count(decada, artista_principal, name = "n_hits") %>%
      group_by(decada) %>%
      filter(n_hits == max(n_hits)) %>%   #fica so com quem empatou no topo da decada
      summarise(n_hits = max(n_hits), n_art = n(),
                nomes = paste(sort(artista_principal), collapse = ", "), .groups = "drop") %>%
      mutate(decada_txt = paste0(decada, "s"),
             rotulo = ifelse(n_art > 2, paste0(n_art, " artistas empatados"), nomes),   #muitos nomes nao cabem ao lado da barra
             dica = paste0(decada_txt, "<br>", nomes, "<br>", n_hits, " hits no nº 1"))
    precisa(d)
    plot_ly(d, x = ~n_hits, y = ~decada_txt, type = "bar", orientation = "h",
            text = ~rotulo, textposition = "outside", cliponaxis = FALSE,
            textfont = list(size = 11), hovertext = ~dica, hoverinfo = "text",
            marker = list(color = laranja)) %>%
      estilo("Nº de hits no nº 1 na década", "", yextra = ordem_y(rev(d$decada_txt))) %>%   #rev(): 1ª decada no topo
      layout(xaxis = list(range = c(0, max(d$n_hits) * 2)))   #folga a direita para o nome caber
  })
  
  #NOVO - linha: % dos hits de cada periodo de 5 anos que tem participacao (ft.)
  output$ft_evolucao <- renderPlotly({
    d <- d_f() %>%
      group_by(periodo) %>%
      summarise(pct = mean(tem_ft) * 100, n_ft = sum(tem_ft), n = n(), .groups = "drop") %>%
      mutate(dica = paste0(periodo, "–", periodo + 4, "<br>", round(pct), "% dos hits com ft.<br>",
                           n_ft, " de ", n, " hits"))
    precisa(d)
    plot_ly(d, x = ~periodo, y = ~pct, type = "scatter", mode = "lines+markers",
            text = ~dica, hoverinfo = "text",
            line = list(color = vermelho, width = 3), marker = list(color = vermelho, size = 9)) %>%
      estilo("Período (5 anos)", "% dos hits com ft.")
  })
  
  #NOVO - ranking: convidados (texto depois do "ft.") que mais apareceram, so com 2+ participacoes
  output$ft_convidados <- renderPlotly({
    d <- d_f() %>%
      filter(tem_ft) %>%
      group_by(convidado) %>%
      summarise(n = n(),
                com = paste(unique(artista_principal), collapse = ", "), .groups = "drop") %>%
      filter(n >= 2) %>%
      arrange(desc(n)) %>% head(n_rank_art) %>% arrange(n) %>%
      mutate(dica = paste0(convidado, "<br>", n, " participações<br>Com: ", com))
    precisa(d, "Nenhum convidado com 2+ participações neste período")
    ponto_ranking(d, "n", "convidado", "Nº de hits no nº 1 como convidado", azul, d$dica)
  })
  
  #NOVO - ranking: artistas principais com mais hits que tem ft.
  output$ft_artistas <- renderPlotly({
    d <- d_f() %>%
      filter(tem_ft) %>%
      group_by(artista_principal) %>%
      summarise(n_ft = n(),
                com = paste(unique(convidado), collapse = ", "), .groups = "drop") %>%
      filter(n_ft >= 2) %>%
      arrange(desc(n_ft)) %>% head(n_rank_art) %>% arrange(n_ft) %>%
      mutate(dica = paste0(artista_principal, "<br>", n_ft, " hits com ft.<br>Convidados: ", com))
    precisa(d, "Nenhum artista com 2+ hits com ft. neste período")
    ponto_ranking(d, "n_ft", "artista_principal", "Nº de hits com ft. no nº 1", amarelo, d$dica)
  })
  
  
  # ESCRITORES
  #________________________________________________________
  #dados ja filtrados por periodo e tambem pelo genero escolhido na caixa
  dados_genero <- reactive({
    d <- d_f()
    if (input$genero_escritores != "Todos") d <- d[d$genero == input$genero_escritores, ]
    d
  })
  
  #media de escritores, % de hits em que o artista escreve e maximo de escritores
  output$kpi_esc_media   <- renderText(fmt(mean(dados_genero()$n_escritores), ""))
  output$kpi_esc_artista <- renderText(fmt(mean(dados_genero()$artist_is_a_songwriter) * 100, "%"))
  output$kpi_esc_max     <- renderText({
    d <- dados_genero()
    if (nrow(d) == 0) "-" else max(d$n_escritores)
  })
  
  #grafico de linha: media de escritores por periodo de 5 anos
  output$esc_media_tempo <- renderPlotly({
    d <- dados_genero() %>%
      group_by(periodo) %>%
      summarise(media = mean(n_escritores), n = n(), .groups = "drop") %>%
      mutate(dica = paste0(periodo, "–", periodo + 4, "<br>Média: ", round(media, 2),
                           " escritores<br>", n, " hits"))   #dica = texto que aparece ao passar o mouse
    precisa(d)
    plot_ly(d, x = ~periodo, y = ~media, type = "scatter", mode = "lines+markers",
            text = ~dica, hoverinfo = "text",
            line = list(color = preto, width = 3), marker = list(color = preto, size = 9)) %>%
      estilo("Período (5 anos)", "Média de escritores por música")
  })
  
  #barras empilhadas: % de hits com 1, 2, 3 ou 4+ escritores em cada decada
  output$esc_distribuicao <- renderPlotly({
    d <- dados_genero() %>%
      mutate(faixa = cut(n_escritores, c(0, 1, 2, 3, Inf), labels = c("1", "2", "3", "4+"))) %>%   #agrupa o numero de escritores em faixas
      count(decada, faixa) %>%
      group_by(decada) %>%
      mutate(pct = n / sum(n) * 100,   #% dentro de cada decada (cada bara soma 100)
             decada_txt = paste0(decada, "s"),
             dica = paste0(decada_txt, "<br>", faixa, " escritor(es): ",
                           round(pct), "% (", n, " hits)")) %>%
      ungroup()
    precisa(d)
    plot_ly(d, x = ~decada_txt, y = ~pct, color = ~faixa, colors = pal_faixa,
            type = "bar", text = ~dica, hoverinfo = "text", textposition = "none") %>%
      estilo("Década", "% dos hits") %>%
      layout(barmode = "stack", legend = list(title = list(text = "Nº de escritores")))
  })
  
  #duas linhas: % de hits em que o artista escreve e % em que ele e o unico autor
  output$esc_artista_tempo <- renderPlotly({
    d <- dados_genero() %>%
      group_by(periodo) %>%
      summarise(escreve = mean(artist_is_a_songwriter) * 100,
                sozinho = mean(artist_is_only_songwriter) * 100, .groups = "drop") %>%
      pivot_longer(-periodo, names_to = "tipo", values_to = "pct") %>%   #1 linha por periodo e tipo
      mutate(tipo = ifelse(tipo == "escreve", tipo_escreve, tipo_sozinho),
             dica = paste0(periodo, "–", periodo + 4, "<br>", tipo, ": ", round(pct), "%"))
    precisa(d)
    plot_ly(d, x = ~periodo, y = ~pct, color = ~tipo, colors = cor_tipos,
            type = "scatter", mode = "lines+markers", text = ~dica, hoverinfo = "text",
            line = list(width = 3)) %>%
      estilo("Período (5 anos)", "% dos hits")
  })
  
  #ranking das 10 musicas com mais escritores
  output$esc_top_musicas <- renderPlotly({
    d <- dados_genero() %>%
      arrange(desc(n_escritores)) %>%
      head(10) %>%                 #pega as 10 com mais escritores
      arrange(n_escritores) %>%    #reordena de novo para a maior ficar no topo do grafico
      mutate(rotulo = paste0(substr(song, 1, 28), " (", ano, ")"),   #corta nomes grandes em 28 letras
             dica = paste0(song, " - ", artist, " (", ano, ")<br>",
                           n_escritores, " escritores"))
    precisa(d)
    ponto_ranking(d, "n_escritores", "rotulo", "Nº de escritores", amarelo, d$dica)
  })
  
  #ranking de generos pela media de escritores (o genero escolhido na caixa fica em vermelho)
  output$esc_media_genero <- renderPlotly({
    d <- d_f() %>%
      filter(genero %in% generos_principais) %>%
      group_by(genero) %>%
      summarise(media = mean(n_escritores), n = n(), .groups = "drop") %>%
      arrange(media) %>%
      mutate(cor = ifelse(genero == input$genero_escritores, vermelho, preto),
             dica = paste0(genero, "<br>Média: ", round(media, 2),
                           " escritores<br>", n, " hits"))
    precisa(d)
    ponto_ranking(d, "media", "genero", "Média de escritores por música", d$cor, d$dica)
  })
  
  #dois pontos por genero: % em que o artista escreve e % em que e o unico autor
  output$esc_artista_genero <- renderPlotly({
    #"ordem" guarda a tabela ja ordenada e tambem define a ordem dos generos no eixo y
    ordem <- d_f() %>%
      filter(genero %in% generos_principais) %>%
      group_by(genero) %>%
      summarise(escreve = mean(artist_is_a_songwriter) * 100,
                sozinho = mean(artist_is_only_songwriter) * 100, .groups = "drop") %>%
      arrange(escreve)
    precisa(ordem)
    d <- ordem %>%
      pivot_longer(-genero, names_to = "tipo", values_to = "pct") %>%
      mutate(tipo = ifelse(tipo == "escreve", tipo_escreve, tipo_sozinho),
             dica = paste0(genero, "<br>", tipo, ": ", round(pct), "%"))
    plot_ly(d, x = ~pct, y = ~genero, color = ~tipo, colors = cor_tipos,
            type = "scatter", mode = "markers", text = ~dica, hoverinfo = "text",
            marker = list(size = 13)) %>%
      estilo("% dos hits", "", yextra = ordem_y(ordem$genero))
  })
  
  # ESTREIAS
  #_____________________________________
  #estreias que caem dentro do periodo escolhido na barra lateral
  estreias_periodo <- reactive({
    req(input$anos)
    base_estreias %>% filter(ano >= input$anos[1], ano <= input$anos[2])
  })
  
  #hits do periodo escolhido (sem os anos iniciais, em que todo nome parece novo)
  hits_estr_periodo <- reactive({
    req(input$anos)
    hits_estreia %>% filter(ano >= input$anos[1], ano <= input$anos[2], ano >= ano_base_renovacao)
  })
  
  output$kpi_estr_musicas      <- renderText(sum(estreias_periodo()$categoria == "musicas"))
  output$kpi_estr_cantores     <- renderText(sum(estreias_periodo()$categoria == "cantores"))
  output$kpi_estr_compositores <- renderText(sum(estreias_periodo()$categoria == "compositores"))
  output$kpi_estr_pct_novos    <- renderText(fmt(mean(hits_estr_periodo()$novo_cantor) * 100, "%"))
  
  #barras agrupadas: nº de estreias por decada (musicas, cantores e compositores)
  output$grafico_estreias_decada <- renderPlotly({
    req(input$filtro_estreias_decada)
    decadas <- seq(floor(input$anos[1] / 10) * 10, floor(input$anos[2] / 10) * 10, by = 10)
    d <- estreias_periodo() %>%
      count(decada, categoria, name = "total") %>%
      complete(decada = decadas, categoria = names(rotulo_estreia), fill = list(total = 0)) %>%   #decada sem estreia = barra com 0
      filter(categoria %in% input$filtro_estreias_decada) %>%
      mutate(nome = unname(rotulo_estreia[categoria]),
             decada_txt = paste0(decada, "s"),
             dica = paste0(decada_txt, "<br>", nome, ": ", total, " estreias"))
    precisa(d)
    plot_ly(d, x = ~decada_txt, y = ~total, color = ~nome, colors = cor_estreia,
            type = "bar", text = ~dica, hoverinfo = "text", textposition = "none") %>%
      estilo("Década", "Quantidade de estreias") %>%
      layout(barmode = "group",
             xaxis = list(categoryorder = "array", categoryarray = unique(d$decada_txt)))
  })
  
  #linhas: % dos hits de cada periodo de 5 anos com cantor novo e com compositor novo
  output$estr_renovacao <- renderPlotly({
    d <- hits_estr_periodo() %>%
      group_by(periodo) %>%
      summarise(`Cantores novos` = mean(novo_cantor) * 100,
                `Compositores novos` = mean(novo_compositor) * 100,
                n = n(), .groups = "drop") %>%
      pivot_longer(c(`Cantores novos`, `Compositores novos`), names_to = "tipo", values_to = "pct") %>%
      mutate(dica = paste0(periodo, "–", periodo + 4, "<br>", tipo, ": ", round(pct), "% dos hits<br>", n, " hits"))
    precisa(d, "Sem dados para este período")
    plot_ly(d, x = ~periodo, y = ~pct, color = ~tipo,
            colors = c("Cantores novos" = verde, "Compositores novos" = vermelho),
            type = "scatter", mode = "lines+markers", text = ~dica, hoverinfo = "text",
            line = list(width = 3)) %>%
      estilo("Período (5 anos)", "% dos hits") %>%
      layout(yaxis = list(range = c(0, 100)))
  })
  
  #barras empilhadas: % dos hits de cada decada feitos por cantor estreante x cantor veterano
  output$estr_veteranos <- renderPlotly({
    d <- hits_estr_periodo() %>%
      mutate(tipo = ifelse(novo_cantor, "Cantor estreante", "Cantor veterano")) %>%
      count(decada, tipo) %>%
      group_by(decada) %>%
      mutate(pct = n / sum(n) * 100,   #% dentro de cada decada (cada barra soma 100)
             decada_txt = paste0(decada, "s"),
             dica = paste0(decada_txt, "<br>", tipo, ": ", round(pct), "% (", n, " hits)")) %>%
      ungroup()
    precisa(d, "Sem dados para este período")
    plot_ly(d, x = ~decada_txt, y = ~pct, color = ~tipo,
            colors = c("Cantor estreante" = verde, "Cantor veterano" = "#D9D9D9"),
            type = "bar", text = ~dica, hoverinfo = "text", textposition = "none") %>%
      estilo("Década", "% dos hits") %>%
      layout(barmode = "stack", legend = list(title = list(text = "Quem canta")))
  })
  
  #ranking: anos em que mais cantores chegaram ao nº 1 pela primeira vez
  output$estr_top_anos <- renderPlotly({
    d <- estreias_periodo() %>%
      filter(categoria == "cantores", ano >= ano_base_renovacao) %>%
      count(ano, name = "n") %>%
      arrange(desc(n), ano) %>% head(10) %>% arrange(n, desc(ano)) %>%
      mutate(rotulo = as.character(ano),
             dica = paste0(ano, "<br>", n, " cantores estrearam no nº 1"))
    precisa(d, "Sem dados para este período")
    ponto_ranking(d, "n", "rotulo", "Cantores estreando no nº 1", verde, d$dica)
  })
  
  #linhas: nº acumulado de cantores e compositores diferentes que ja chegaram ao nº 1
  output$estr_acumulado <- renderPlotly({
    req(input$anos)
    d <- acum_estreias %>%
      filter(ano >= input$anos[1], ano <= input$anos[2]) %>%
      mutate(nome = unname(rotulo_estreia[categoria]),
             dica = paste0(ano, "<br>", nome, ": ", acumulado, " nomes diferentes até aqui<br>",
                           n, " novos em ", ano))
    precisa(d, "Sem dados para este período")
    plot_ly(d, x = ~ano, y = ~acumulado, color = ~nome, colors = cor_estreia,
            type = "scatter", mode = "lines", text = ~dica, hoverinfo = "text",
            line = list(width = 3)) %>%
      estilo("Ano", "Nomes diferentes (acumulado)")
  })
  
  
  # LABELS
  #________________________________________________________________
  #so as linhas que tem label e parent label preenchidos
  d_lab <- reactive(d_f() %>% filter(!is.na(parent_label), !is.na(label)))
  
  # Uma linha por parent label: hits, nº de labels e nº de gêneros
  res_parent <- reactive({
    d_lab() %>%
      group_by(parent_label) %>%
      summarise(hits = n(),
                n_labels = n_distinct(label),   #n_distinct conta valores diferentes (sem repetir)
                n_generos = n_distinct(genero[genero != "Desconhecido"]),
                .groups = "drop")
  })
  
  output$kpi_lab_parent <- renderText(n_distinct(d_lab()$parent_label))
  output$kpi_lab_labels <- renderText(n_distinct(d_lab()$label))
  output$kpi_lab_lider  <- renderText({
    d <- res_parent() %>% arrange(desc(hits))
    if (nrow(d) == 0) "-" else d$parent_label[1]   #a primeira linha e a que tem mais hits
  })
  
  #grafico de barras para os rankings
  barra_ranking <- function(d, valor, titulo_x, cor, dica) {
    plot_ly(d, x = d[[valor]], y = ~parent_label, type = "bar", orientation = "h",
            text = dica, hoverinfo = "text", textposition = "none", marker = list(color = cor)) %>%
      estilo(titulo_x, "", yextra = ordem_y(d$parent_label))
  }
  
  #parent labels com mais hits (o tamanho do ranking vem do slider top_n)
  output$lab_hits <- renderPlotly({
    d <- res_parent() %>% arrange(desc(hits)) %>% head(input$top_n) %>% arrange(hits)
    precisa(d)
    barra_ranking(d, "hits", "Nº de hits", preto,
                  paste0(d$parent_label, "<br>", d$hits, " hits"))
  })
  
  #rankin parent labels com mais labels diferentes
  output$lab_qtd_labels <- renderPlotly({
    d <- res_parent() %>% arrange(desc(n_labels), desc(hits)) %>% head(input$top_n) %>% arrange(n_labels)
    precisa(d)
    barra_ranking(d, "n_labels", "Nº de labels diferentes", vermelho,
                  paste0(d$parent_label, "<br>", d$n_labels, " labels (", d$hits, " hits)"))
  })
  
  #ranking parent labels com hits em mais generos diferentes (so as que tem 10+ hits)
  output$lab_diversidade <- renderPlotly({
    d <- res_parent() %>%
      filter(hits >= 10) %>%   #evita que uma label com 1 ou 2 hits apareca no topo por sorte
      arrange(desc(n_generos), desc(hits)) %>%
      head(input$top_n) %>%
      arrange(n_generos)
    precisa(d, "Nenhuma parent label com 10+ hits neste período")
    ponto_ranking(d, "n_generos", "parent_label",
                  "Nº de gêneros diferentes (parent labels com 10+ hits)", azul,
                  paste0(d$parent_label, "<br>", d$n_generos, " gêneros (", d$hits, " hits)"))
  })
  
  #bolhas: x = hits, y = generos diferentes, tamanho da bolha = nº de labels
  output$lab_dispersao <- renderPlotly({
    d <- res_parent() %>%
      filter(hits >= 5) %>%
      mutate(dica = paste0(parent_label, "<br>", hits, " hits<br>",
                           n_generos, " gêneros<br>", n_labels, " labels"))
    precisa(d, "Nenhuma parent label com 5+ hits neste período")
    plot_ly(d, x = ~hits, y = ~n_generos, size = ~n_labels, sizes = c(10, 40),   #sizes = tamanho minimo e maximo da bolha
            type = "scatter", mode = "markers", text = ~dica, hoverinfo = "text",
            marker = list(color = preto, opacity = 0.6, line = list(color = "white", width = 1))) %>%
      estilo("Nº de hits", "Nº de gêneros diferentes")
  })
  
  #linhas: evolucao das 4 maiores parent labels por decada (em nº de hits ou em % da decada)
  output$lab_evolucao <- renderPlotly({
    top <- res_parent() %>% arrange(desc(hits)) %>% head(4) %>% pull(parent_label)   #nomes das 4 maiores
    precisa(data.frame(top))
    total <- d_lab() %>% count(decada, name = "total")   #total de hits de cada decada (para calcular a %)
    d <- d_lab() %>%
      filter(parent_label %in% top) %>%
      count(decada, parent_label) %>%
      complete(decada = total$decada, parent_label = top, fill = list(n = 0)) %>%   #se a label nao teve hit na decada, coloca 0 (senao a linha some)
      left_join(total, by = "decada") %>%
      mutate(valor = if (input$lab_metrica == "Nº de hits") n else n / total * 100,   #escolha do botao de radio
             decada_txt = paste0(decada, "s"),
             dica = paste0(parent_label, " (", decada_txt, ")<br>", n, " hits (",
                           round(n / total * 100, 1), "% da década)"))
    plot_ly(d, x = ~decada_txt, y = ~valor, color = ~parent_label, colors = pal_cat,
            type = "scatter", mode = "lines+markers", text = ~dica, hoverinfo = "text",
            line = list(width = 3)) %>%
      estilo("Década", input$lab_metrica)
  })
  
  #linhas: labels e parent labels dos grandes grupos x artistas independentes, por decada
  #independente = hit de parent label que nao esta na lista grupos_grandes (ver o comeco do codigo)
  #as 3 linhas contam nomes diferentes, por isso da para comparar na mesma escala
  output$lab_qtd_decada <- renderPlotly({
    d <- d_lab() %>%
      mutate(indep = !parent_label %in% grupos_grandes) %>%   #TRUE = hit fora dos grandes grupos
      group_by(decada) %>%
      summarise(Labels = n_distinct(label[!indep]),   #[!indep] conta so os hits dos grandes grupos
                `Parent labels` = n_distinct(parent_label[!indep]),
                `Artistas independentes` = n_distinct(artist[indep]), .groups = "drop") %>%
      pivot_longer(-decada, names_to = "tipo", values_to = "n") %>%
      mutate(decada_txt = paste0(decada, "s"),
             dica = paste0(decada_txt, "<br>", n, " ", tipo))
    precisa(d)
    plot_ly(d, x = ~decada_txt, y = ~n, color = ~tipo,
            colors = c("Labels" = preto, "Parent labels" = vermelho, "Artistas independentes" = azul),
            type = "scatter", mode = "lines+markers", text = ~dica, hoverinfo = "text",
            line = list(width = 3)) %>%
      estilo("Década", "Nº de nomes diferentes com hits")
  })
  
  
  # INSTRUMENTOS
  #_____________________________________
  # Tabela longa: uma linha por música x instrumento (usou = 0 ou 1)
  
  instr_long <- reactive({
    d_f() %>%
      select(decada, genero, all_of(instr_ok)) %>%
      pivot_longer(-c(decada, genero), names_to = "instrumento", values_to = "usou")
  })
  
  # % de hits que usam cada instrumento em cada decada
  instr_decada <- reactive({
    instr_long() %>%
      group_by(decada, instrumento) %>%
      summarise(pct = mean(usou) * 100, .groups = "drop")   #proporcao de hits que usaram
  })
  
  # Pico, pior decada e concentraçao do uso numa unica decada
  #(perto de 100% = modinha de uma decada so; baixo = uso espalhado por todas)
  instr_resumo <- reactive({
    instr_decada() %>%
      group_by(instrumento) %>%
      summarise(decada_pico = decada[which.max(pct)],   #acha a posicao do maior valor
                pico = max(pct),
                minimo = min(pct),
                concentracao = max(pct) / sum(pct) * 100, .groups = "drop") %>%
      filter(!is.na(concentracao))
  })
  
  #instrumento mais presente = o que tem a maior proporcao de hits usando
  output$kpi_inst_top <- renderText({
    d <- instr_long() %>% group_by(instrumento) %>% summarise(p = mean(usou)) %>% arrange(desc(p))
    if (nrow(d) == 0) "-" else d$instrumento[1]
  })
  #quantos instrumentos diferentes aparecem pelo menos uma vez no periodo
  output$kpi_inst_n <- renderText(n_distinct(instr_long()$instrumento[instr_long()$usou == 1]))
  #maior modinha = instrumento com maior concentracao em uma decada
  output$kpi_inst_moda <- renderText({
    d <- instr_resumo() %>% arrange(desc(concentracao))
    if (nrow(d) == 0) "-" else d$instrumento[1]
  })
  
  #mapa de calor: instrumento x decada (quanto mais escuro, mais hits usaram)
  output$inst_heatmap <- renderPlotly({
    d <- instr_decada() %>% mutate(x = paste0(decada, "s"), y = instrumento)
    precisa(d)
    mapa_calor(d, xs = sort(unique(d$x)), ys = rev(instr_ok), cor_final = preto)   #rev() para o mais usado ficar no topo
  })
  
  #linhas dos instrumentos escolhidos na caixa (ate 4)
  output$inst_linhas <- renderPlotly({
    d <- instr_decada() %>%
      filter(instrumento %in% input$inst_escolhidos) %>%
      mutate(x = paste0(decada, "s"),
             dica = paste0(instrumento, " (", x, ")<br>", round(pct, 1), "% dos hits"))
    precisa(d, "Escolha ao menos um instrumento")
    plot_ly(d, x = ~x, y = ~pct, color = ~instrumento, colors = pal_cat,
            type = "scatter", mode = "lines+markers", text = ~dica, hoverinfo = "text",
            line = list(width = 3)) %>%
      estilo("Década", "% dos hits")
  })
  
  #ranking das 8 maiores modinhas (uso mais concentrado em uma decada so)
  output$inst_modinhas <- renderPlotly({
    d <- instr_resumo() %>%
      arrange(desc(concentracao)) %>% head(8) %>% arrange(concentracao) %>%
      mutate(dica = paste0(instrumento, "<br>Pico: ", decada_pico, "s (",
                           round(pico, 1), "% dos hits)<br>",
                           round(concentracao), "% do uso concentrado nessa década"))
    precisa(d)
    ponto_ranking(d, "concentracao", "instrumento", "% do uso total na década de pico", vermelho, d$dica)
  })
  
  #ranking dos 8 instrumentos classicos, os que mais resistem na decada em que foram menos usados
  output$inst_classicos <- renderPlotly({
    d <- instr_resumo() %>%
      arrange(desc(minimo)) %>% head(8) %>% arrange(minimo) %>%
      mutate(dica = paste0(instrumento, "<br>Pior década: ", round(minimo, 1),
                           "% dos hits<br>Melhor década: ", round(pico, 1), "%"))
    precisa(d)
    ponto_ranking(d, "minimo", "instrumento", "% dos hits na década em que foi menos usado", preto, d$dica)
  })
  
  #mapa de calor, instrumento x genero (so os 6 generos mais populares)
  output$inst_genero <- renderPlotly({
    d <- instr_long() %>%
      filter(genero %in% generos_populares) %>%
      group_by(genero, instrumento) %>%
      summarise(pct = mean(usou) * 100, .groups = "drop") %>%
      mutate(x = genero, y = instrumento)   #mapa_calor espera as colunas com nome x e y
    precisa(d)
    mapa_calor(d, xs = generos_populares, ys = rev(instr_ok), cor_final = vermelho)
  })
  
  
  # DIVERSIDADE
  #_____________________________________
  # Uma linha por ano com 4 medidas de diversidade (so anos com hits suficientes):
  div_ano <- reactive({
    d <- d_f()
    anos <- sort(unique(d$ano))
    res <- lapply(anos, function(a) {
      x <- d[d$ano == a, ]   #so as musicas daquele ano
      data.frame(ano = a, hits = nrow(x),
                 genero = simpson(x$genero[x$genero != "Desconhecido"]),
                 tema = simpson(x$tema_principal),
                 som = dispersao(x[, paste0("z_", car_som)], sd),   #desvio-padrao medio das caracteristicas sonoras
                 instrumentos = dispersao(x[, instr_ok], var))      #variancia media do uso dos instrumentos (0 ou 1)
    })
    d <- bind_rows(res) %>% filter(hits >= min_hits_ano)
    d$genero_i       <- rescala(d$genero)
    d$tema_i         <- rescala(d$tema)
    d$som_i          <- rescala(d$som)
    d$instrumentos_i <- rescala(d$instrumentos)
    d$indice <- rowMeans(d[, c("genero_i", "tema_i", "som_i", "instrumentos_i")], na.rm = TRUE)
    d
  })
  
  #ano mais diverso = maior indice geral
  output$kpi_div_diverso <- renderText({
    d <- div_ano() %>% arrange(desc(indice))
    if (nrow(d) == 0) "-" else d$ano[1]
  })
  #ano mais homogeneo = menor indice geral
  output$kpi_div_homog <- renderText({
    d <- div_ano() %>% arrange(indice)
    if (nrow(d) == 0) "-" else d$ano[1]
  })
  #genero com mais hits no ano mais homogeneo
  output$kpi_div_dom <- renderText({
    d <- div_ano() %>% arrange(indice)
    if (nrow(d) == 0) return("-")
    g <- d_f() %>% filter(ano == d$ano[1], genero != "Desconhecido") %>% count(genero) %>% arrange(desc(n))
    if (nrow(g) == 0) "-" else g$genero[1]
  })
  
  #linha: indice geral de diversidade de cada ano
  output$div_indice <- renderPlotly({
    d <- div_ano() %>%
      mutate(dica = paste0(ano, "<br>Índice: ", round(indice), "/100<br>", hits, " hits"))
    precisa(d, "Nenhum ano com hits suficientes neste período")
    plot_ly(d, x = ~ano, y = ~indice, type = "scatter", mode = "lines+markers",
            text = ~dica, hoverinfo = "text",
            line = list(color = preto, width = 3), marker = list(color = preto, size = 8)) %>%
      estilo("Ano", "Índice de diversidade (0 a 100)")
  })
  
  #linhas: as 4 dimensoes separadas (0 = menos diverso, 100 = mais diverso dentro de cada dimensao)
  output$div_dimensoes <- renderPlotly({
    d <- div_ano() %>%
      select(ano, hits, all_of(names(rotulo_dim))) %>%
      pivot_longer(-c(ano, hits), names_to = "dimensao", values_to = "valor") %>%   #1 linha por ano e dimensao
      mutate(dimensao = unname(rotulo_dim[dimensao]),
             dica = paste0(ano, "<br>", dimensao, ": ", round(valor), "/100<br>", hits, " hits"))
    precisa(d, "Nenhum ano com hits suficientes neste período")
    plot_ly(d, x = ~ano, y = ~valor, color = ~dimensao, colors = cor_dim,
            type = "scatter", mode = "lines+markers", text = ~dica, hoverinfo = "text",
            line = list(width = 3)) %>%
      estilo("Ano", "Diversidade na dimensão (0 a 100)")
  })
  
  #barras: os 5 anos mais diversos (azul) e os 5 mais homogeneos (vermelho), na mesma escala do indice geral
  output$div_extremos <- renderPlotly({
    dv <- div_ano() %>% arrange(desc(indice)) %>% head(5) %>% mutate(grupo = "Mais diversos")
    ho <- div_ano() %>% filter(!ano %in% dv$ano) %>%   #evita repetir um ano quando o periodo e curto
      arrange(indice) %>% head(5) %>% mutate(grupo = "Mais homogêneos")
    d <- bind_rows(dv, ho) %>%
      mutate(rotulo = as.character(ano),
             dica = paste0(ano, "<br>Índice: ", round(indice), "/100<br>", hits, " hits"))
    precisa(d, "Nenhum ano com hits suficientes neste período")
    plot_ly(d, x = ~indice, y = ~rotulo, color = ~grupo,
            colors = c("Mais diversos" = azul, "Mais homogêneos" = vermelho),
            type = "bar", orientation = "h",
            text = ~round(indice), textposition = "outside",   #numero no fim da barra
            hovertext = ~dica, hoverinfo = "text") %>%
      estilo("Índice de diversidade (0 a 100)", "", yextra = ordem_y(rev(d$rotulo))) %>%   #rev(): o 1º da lista fica no topo
      layout(xaxis = list(range = c(0, 110)))
  })
  
  #barras: % dos hits de cada ano que pertencem ao genero dominante (cor = qual genero domina)
  output$div_dominante <- renderPlotly({
    d <- d_f() %>%
      filter(genero != "Desconhecido", ano %in% div_ano()$ano) %>%
      count(ano, genero, name = "qtd") %>%
      group_by(ano) %>%
      mutate(total = sum(qtd), pct = qtd / total * 100) %>%
      slice_max(qtd, n = 1, with_ties = FALSE) %>%   #fica so com o genero que tem mais hits no ano
      ungroup() %>%
      mutate(dica = paste0(ano, "<br>", genero, ": ", round(pct), "% (", qtd, " de ", total, " hits)"))
    precisa(d, "Nenhum ano com hits suficientes neste período")
    plot_ly(d, x = ~ano, y = ~pct, color = ~genero, colors = cor_genero,
            type = "bar", text = ~dica, hoverinfo = "text", textposition = "none") %>%
      estilo("Ano", "% de hits do gênero dominante") %>%
      layout(legend = list(title = list(text = "Gênero dominante")))
  })
  
  #barras empilhadas: % de hits de cada genero em cada decada (cada barra soma 100)
  output$div_composicao <- renderPlotly({
    d <- d_f() %>%
      filter(genero %in% generos_principais) %>%
      count(decada, genero, name = "qtd") %>%
      group_by(decada) %>%
      mutate(pct = qtd / sum(qtd) * 100,   #% dentro de cada decada
             decada_txt = paste0(decada, "s"),
             dica = paste0(decada_txt, "<br>", genero, ": ", round(pct), "% (", qtd, " hits)")) %>%
      ungroup()
    precisa(d)
    plot_ly(d, x = ~decada_txt, y = ~pct, color = ~genero, colors = cor_genero,
            type = "bar", text = ~dica, hoverinfo = "text", textposition = "none",
            marker = list(line = list(color = "white", width = 1))) %>%   #linha branca separa os generos
      estilo("Década", "% dos hits") %>%
      layout(barmode = "stack", legend = list(title = list(text = "Gênero")))
  })  
  
  # TEMAS
  #_____________________________________
  #so as musicas com tema definido (dentro do periodo escolhido)
  d_tema <- reactive(d_f() %>% filter(!is.na(topico)))
  
  # Tabela longa: uma linha por musica x tema (junta com a tabela temas_musica pelo id)
  tema_long <- reactive({
    d_tema() %>%
      select(id, decada, genero) %>%
      inner_join(temas_musica, by = "id")
  })
  
  # % dos hits de cada decada que abordam cada tema
  tema_decada <- reactive({
    total <- d_tema() %>% count(decada, name = "total")   #total de hits de cada decada (para calcular a %)
    tema_long() %>%
      filter(tema %in% temas_ok) %>%
      count(decada, tema) %>%
      complete(decada = total$decada, tema = temas_ok, fill = list(n = 0)) %>%   #se o tema nao apareceu na decada, coloca 0
      left_join(total, by = "decada") %>%
      mutate(pct = n / total * 100)
  })
  
  # Variacao de cada tema entre a primeira e a ultima decada do periodo (em pontos percentuais)
  tema_variacao <- reactive({
    d <- tema_decada()
    decs <- sort(unique(d$decada))
    if (length(decs) < 2) return(data.frame())   #precisa de pelo menos 2 decadas para comparar
    ini <- d %>% filter(decada == min(decs)) %>% select(tema, ini = pct)
    fim <- d %>% filter(decada == max(decs)) %>% select(tema, fim = pct)
    inner_join(ini, fim, by = "tema") %>%
      mutate(variacao = fim - ini, dec_ini = min(decs), dec_fim = max(decs))
  })
  
  #tema mais comum = o que aparece em mais hits
  output$kpi_tema_top <- renderText({
    d <- tema_long() %>% count(tema) %>% arrange(desc(n))
    if (nrow(d) == 0) "-" else d$tema[1]
  })
  #quantos temas diferentes aparecem pelo menos uma vez no periodo
  output$kpi_tema_n <- renderText(n_distinct(tema_long()$tema))
  #tema que mais cresceu entre a primeira e a ultima decada
  output$kpi_tema_alta <- renderText({
    d <- tema_variacao()
    if (nrow(d) == 0) "-" else d$tema[which.max(d$variacao)]
  })
  
  #mapa de calor: tema x decada (quanto mais escuro, mais hits abordam o tema)
  output$tema_heatmap <- renderPlotly({
    d <- tema_decada() %>% mutate(x = paste0(decada, "s"), y = tema)
    precisa(d)
    mapa_calor(d, xs = sort(unique(d$x)), ys = rev(temas_ok), cor_final = preto)   #rev() para o mais comum ficar no topo
  })
  
  #linhas dos temas escolhidos na caixa (ate 4)
  output$tema_linhas <- renderPlotly({
    d <- tema_decada() %>%
      filter(tema %in% input$tema_escolhidos) %>%
      mutate(x = paste0(decada, "s"),
             dica = paste0(tema, " (", x, ")<br>", round(pct, 1), "% dos hits"))
    precisa(d, "Escolha ao menos um tema")
    plot_ly(d, x = ~x, y = ~pct, color = ~tema, colors = pal_cat,
            type = "scatter", mode = "lines+markers", text = ~dica, hoverinfo = "text",
            line = list(width = 3)) %>%
      estilo("Década", "% dos hits")
  })
  
  #grafico slope: cada tema e uma linha da primeira decada do periodo (esquerda) para a ultima (direita)
  #os nomes ficam fora do grafico (nas margens), ligados ao ponto por uma linha fina, e espalhar() afasta os que ficariam colados
  output$tema_slope <- renderPlotly({
    v <- tema_variacao()
    precisa(v, "Escolha um período com 2 ou mais décadas")
    n <- 4   #quantidade fixa de temas em alta e em queda
    alta  <- v %>% filter(variacao > 0) %>% arrange(desc(variacao)) %>% head(n) %>% mutate(grupo = "Em alta")
    queda <- v %>% filter(variacao < 0) %>% arrange(variacao) %>% head(n) %>% mutate(grupo = "Em queda")
    d <- bind_rows(alta, queda)
    precisa(d, "Nenhum tema mudou de espaço neste período")
    
    #folga = distancia minima (em % dos hits) entre dois nomes, proporcional a altura do grafico
    folga <- max(diff(range(c(d$ini, d$fim))), 1) * 0.07
    d <- d %>%
      mutate(y_esq = espalhar(ini, folga),   #posicao do nome na esquerda (ja sem sobreposicao)
             y_dir = espalhar(fim, folga),   #posicao do nome na direita
             cor   = ifelse(grupo == "Em alta", verde, vermelho),
             nome  = ifelse(nchar(tema) > 16, paste0(substr(tema, 1, 15), "…"), tema),
             x0 = 0, x1 = 1, x_esq = -0.08, x_dir = 1.08,   #x dos pontos e do fim das linhas que ligam aos nomes
             dica = paste0(tema, " (", grupo, ")<br>", dec_ini, "s: ", round(ini, 1), "% dos hits<br>",
                           dec_fim, "s: ", round(fim, 1), "% dos hits<br>Variação: ",
                           sprintf("%+.1f", variacao), " p.p."))
    
    p <- plot_ly()
    #linhas finas cinza ligando cada ponto ao seu nome
    p <- p %>%
      add_segments(data = d, x = ~x0, xend = ~x_esq, y = ~ini, yend = ~y_esq,
                   line = list(color = "#B8B8B8", width = 1), hoverinfo = "skip", showlegend = FALSE) %>%
      add_segments(data = d, x = ~x1, xend = ~x_dir, y = ~fim, yend = ~y_dir,
                   line = list(color = "#B8B8B8", width = 1), hoverinfo = "skip", showlegend = FALSE)
    #as linhas do slope e os pontos, uma cor por grupo
    for (g in unique(d$grupo)) {
      dg <- d[d$grupo == g, ]
      p <- p %>%
        add_segments(data = dg, x = ~x0, xend = ~x1, y = ~ini, yend = ~fim,
                     line = list(color = dg$cor[1], width = 3), hoverinfo = "skip", showlegend = FALSE) %>%
        add_markers(data = dg, x = ~x0, y = ~ini, text = ~dica, hoverinfo = "text", showlegend = FALSE,
                    marker = list(color = dg$cor[1], size = 11, line = list(color = "white", width = 1.5))) %>%
        add_markers(data = dg, x = ~x1, y = ~fim, text = ~dica, hoverinfo = "text", showlegend = FALSE,
                    marker = list(color = dg$cor[1], size = 11, line = list(color = "white", width = 1.5)))
    }
    
    #nomes + valores: ficam nas margens (fora da area dos pontos), por isso nunca cobrem um ponto
    fonte <- list(size = 10, color = cor_texto)   #fonte pequena: o grafico e estreito
    nomes_esq <- lapply(seq_len(nrow(d)), function(i)
      list(x = d$x_esq[i], y = d$y_esq[i], xref = "x", yref = "y", showarrow = FALSE,
           text = paste0("<b>", d$nome[i], "</b>"),   #so o nome; os valores aparecem ao passar o mouse
           xanchor = "right", yanchor = "middle", xshift = -4, align = "right", font = fonte))
    nomes_dir <- lapply(seq_len(nrow(d)), function(i)
      list(x = d$x_dir[i], y = d$y_dir[i], xref = "x", yref = "y", showarrow = FALSE,
           text = paste0("<b>", d$nome[i], "</b>"),
           xanchor = "left", yanchor = "middle", xshift = 4, align = "left", font = fonte))
    
    ylim <- range(c(d$y_esq, d$y_dir, d$ini, d$fim)) + c(-folga, folga)   #o eixo y cobre tambem os nomes que foram empurrados
    p %>%
      estilo(zoom = FALSE) %>%   #sem zoom: os nomes ficam nas margens e se perderiam
      layout(showlegend = FALSE,
             margin = list(l = 95, r = 95, t = 40, b = 10),   #margens = espaco para os nomes
             xaxis = list(range = c(-0.12, 1.12), tickvals = c(0, 1),
                          ticktext = paste0("<b>", c(d$dec_ini[1], d$dec_fim[1]), "s</b>"),
                          side = "top", showgrid = FALSE, tickfont = list(size = 12), fixedrange = TRUE),
             yaxis = list(visible = FALSE, showgrid = FALSE, range = ylim, fixedrange = TRUE),
             annotations = c(nomes_esq, nomes_dir))
  })
  
  # % dos hits de cada genero (so os 6 mais populares) que abordam cada tema
  tema_genero_d <- reactive({
    total <- d_tema() %>% filter(genero %in% generos_populares) %>% count(genero, name = "total")
    tema_long() %>%
      filter(genero %in% generos_populares, tema %in% temas_ok) %>%
      count(genero, tema) %>%
      complete(genero = total$genero, tema = temas_ok, fill = list(n = 0)) %>%
      left_join(total, by = "genero") %>%
      mutate(pct = n / total * 100)
  })
  
  #mapa de calor, tema x genero (so os 6 generos mais populares)
  output$tema_genero <- renderPlotly({
    d <- tema_genero_d() %>% mutate(x = genero, y = tema)   #mapa_calor espera as colunas com nome x e y
    precisa(d)
    mapa_calor(d, xs = generos_populares[generos_populares %in% d$x], ys = rev(temas_ok), cor_final = vermelho)
  })
  
  #ranking dos temas que aparecem em mais generos 
  output$tema_universais <- renderPlotly({
    d <- tema_genero_d() %>%
      group_by(tema) %>%
      summarise(n_generos = sum(pct >= 10),
                lista = paste(genero[pct >= 10], collapse = ", "),
                media = mean(pct), .groups = "drop") %>%
      arrange(desc(n_generos), desc(media)) %>% head(8) %>% arrange(n_generos, media) %>%
      mutate(dica = paste0(tema, "<br>", n_generos, " gêneros (10%+ dos hits)<br>",
                           ifelse(lista == "", "nenhum", lista)))
    precisa(d)
    ponto_ranking(d, "n_generos", "tema", "Nº de gêneros em que o tema aparece em 10%+ dos hits", azul, d$dica)
  })
  
  #o tema mais comum de cada genero (o nome do tema vai no rotulo do eixo)
  output$tema_top_genero <- renderPlotly({
    d <- tema_genero_d() %>%
      group_by(genero) %>%
      slice_max(pct, n = 1, with_ties = FALSE) %>%   #fica so com o tema mais frequente do genero
      ungroup() %>%
      arrange(pct) %>%
      mutate(rotulo = paste0(genero, ": ", tema),
             dica = paste0(genero, "<br>", tema, ": ", round(pct), "% dos hits (", n, " de ", total, ")"))
    precisa(d)
    ponto_ranking(d, "pct", "rotulo", "% dos hits do gênero", preto, d$dica)
  })
  
  
  # PALAVRAS
  #_____________________________________
  updateSelectInput(session, "genero_nuvem", choices = c("Todos", generos_principais))
  
  #musicas com letra dentro do periodo escolhido
  d_letra <- reactive(d_f() %>% filter(!is.na(lyrics)))
  
  #palavra digitada (sem espacos sobrando) e a regex que a procura na letra
  #\\b = limite de palavra, entao "love" nao pega "glove"; str_escape evita que simbolos digitados virem regex
  termo <- reactive({
    p <- str_squish(input$palavra)
    if (length(p) == 0) "" else p
  })
  regex_termo <- function(p) regex(paste0("\\b", str_escape(p), "\\b"), ignore_case = TRUE)
  exige_termo <- function() validate(need(nchar(termo()) > 0, "Digite uma palavra para buscar"))
  
  #musicas cuja letra contem a palavra digitada
  musicas_palavra <- reactive({
    d <- d_letra()
    if (nchar(termo()) == 0) return(d[0, ])   #caixa vazia: nenhuma musica
    d %>% filter(str_detect(lyrics, regex_termo(termo())))
  })
  
  #palavras (sem stop words) das musicas do periodo, com decada e genero de cada musica
  tokens_f <- reactive({
    palavras_musica %>% inner_join(d_letra() %>% select(id, decada, genero), by = "id")
  })
  
  #as 15 palavras que aparecem em mais musicas do periodo
  top15 <- reactive(tokens_f() %>% count(palavra, sort = TRUE) %>% head(15))
  
  #caixinhas
  output$kpi_pal_total <- renderText({
    if (nchar(termo()) == 0) "-" else nrow(musicas_palavra())
  })
  output$kpi_pal_pct <- renderText({
    total <- nrow(d_letra())
    if (nchar(termo()) == 0 || total == 0) "-" else fmt(nrow(musicas_palavra()) / total * 100, "%")
  })
  output$kpi_pal_top <- renderText({
    d <- top15()
    if (nrow(d) == 0) "-" else d$palavra[1]
  })
  
  #barras: nº de musicas com a palavra em cada ano do periodo
  output$contagem_palavras <- renderPlotly({
    exige_termo()
    d <- tibble(ano = seq(input$anos[1], input$anos[2])) %>%   #todos os anos do periodo (os sem ocorrencia ficam com 0)
      left_join(count(musicas_palavra(), ano), by = "ano") %>%
      mutate(n = replace_na(n, 0),
             dica = paste0(ano, "<br>", n, " música(s) com \"", termo(), "\""))
    plot_ly(d, x = ~ano, y = ~n, type = "bar", text = ~dica, hoverinfo = "text",
            textposition = "none", marker = list(color = "#8E24AA")) %>%
      estilo("Ano", "Nº de músicas") %>%
      layout(yaxis = list(tickformat = "d", rangemode = "tozero"))   #so numeros inteiros no eixo y
  })
  
  #linha: % dos hits de cada decada que tem a palavra
  output$pal_decada <- renderPlotly({
    exige_termo()
    total <- d_letra() %>% count(decada, name = "total")
    d <- musicas_palavra() %>% count(decada, name = "n") %>%
      right_join(total, by = "decada") %>%
      arrange(decada) %>%
      mutate(n = replace_na(n, 0), pct = n / total * 100,
             decada_txt = paste0(decada, "s"),
             dica = paste0(decada_txt, "<br>", round(pct, 1), "% dos hits com \"", termo(),
                           "\"<br>", n, " de ", total, " músicas"))
    precisa(d)
    plot_ly(d, x = ~decada_txt, y = ~pct, type = "scatter", mode = "lines+markers",
            text = ~dica, hoverinfo = "text",
            line = list(color = "#8E24AA", width = 3), marker = list(color = "#8E24AA", size = 9)) %>%
      estilo("Década", "% dos hits")
  })
  
  #ranking: musicas que mais repetem a palavra dentro da letra
  output$pal_repetem <- renderPlotly({
    exige_termo()
    d <- musicas_palavra() %>%
      mutate(vezes = str_count(lyrics, regex_termo(termo()))) %>%
      arrange(desc(vezes), ano) %>% head(10) %>% arrange(vezes) %>%
      mutate(rotulo = paste0(substr(song, 1, 28), " (", ano, ")"),
             dica = paste0(song, " - ", artist, " (", ano, ")<br>", vezes, " vezes na letra"))
    precisa(d, "Nenhuma música com essa palavra neste período")
    ponto_ranking(d, "vezes", "rotulo", "Vezes que a palavra aparece na letra", laranja, d$dica)
  })
  
  #linhas: ate 4 palavras comparadas, % dos hits de cada decada que usam cada uma
  output$pal_comparar <- renderPlotly({
    termos <- unique(str_squish(input$palavras_comp))
    termos <- termos[nchar(termos) > 0]
    validate(need(length(termos) > 0, "Escolha ao menos uma palavra"))
    d_l <- d_letra()
    precisa(d_l)
    d <- bind_rows(lapply(termos, function(t) {
      d_l %>%
        group_by(decada) %>%
        summarise(palavra = t, n = sum(str_detect(lyrics, regex_termo(t))),
                  total = length(lyrics), .groups = "drop")
    })) %>%
      mutate(pct = n / total * 100, decada_txt = paste0(decada, "s"),
             dica = paste0(palavra, " (", decada_txt, ")<br>", round(pct, 1), "% dos hits (", n, " de ", total, ")"))
    plot_ly(d, x = ~decada_txt, y = ~pct, color = ~palavra, colors = pal_cat,
            type = "scatter", mode = "lines+markers", text = ~dica, hoverinfo = "text",
            line = list(width = 3)) %>%
      estilo("Década", "% dos hits")
  })
  
  #ranking: palavras que aparecem em mais musicas
  output$pal_top <- renderPlotly({
    d <- top15() %>%
      mutate(pct = n / nrow(d_letra()) * 100) %>%
      arrange(n) %>%
      mutate(dica = paste0(palavra, "<br>", n, " músicas (", round(pct), "% dos hits)"))
    precisa(d)
    ponto_ranking(d, "n", "palavra", "Nº de músicas com a palavra", azul, d$dica)
  })
  
  #nuvem de palavras: as 80 palavras que aparecem em mais musicas (do genero escolhido)
  output$nuvem_palavras <- renderPlot({
    d <- tokens_f()
    if (!is.null(input$genero_nuvem) && input$genero_nuvem != "Todos") d <- d %>% filter(genero == input$genero_nuvem)
    freq <- d %>% count(palavra, sort = TRUE) %>% head(80)
    validate(need(nrow(freq) > 0, "Sem dados para este filtro"))
    set.seed(42)   #mesma posicao das palavras a cada atualizacao
    par(mar = c(0, 0, 0, 0))
    suppressWarnings(
      wordcloud(freq$palavra, freq$n, scale = c(5, 0.8), max.words = 80, random.order = FALSE,
                rot.per = 0.15, colors = c(preto, vermelho, azul, laranja, verde))
    )
  }, bg = "transparent")
  
  # TEMPO NO TOPO
  #_____________________________________
  #o csv so tem musicas que chegaram ao nº 1, entao o tempo medido e a coluna weeks_at_number_one
  #(semanas que a musica ficou no topo). "cair rapido" aqui = ficar so 1 semana no nº 1
  
  #cores das faixas de duracao (a faixa mais longa fica em vermelho)
  pal_duracao <- c("1 semana" = "#D9D9D9", "2–3 semanas" = "#8C8C8C",
                   "4–7 semanas" = "#111111", "8+ semanas" = vermelho)
  
  #media de semanas no topo de todas as musicas do periodo
  output$kpi_tempo_media <- renderText(fmt(mean(d_f()$weeks_at_number_one), " semanas"))
  
  #genero que mais dura = maior media de semanas (so generos com 10+ hits)
  output$kpi_tempo_genero <- renderText({
    d <- d_f() %>%
      filter(genero %in% generos_principais) %>%
      group_by(genero) %>%
      summarise(media = mean(weeks_at_number_one), .groups = "drop") %>%
      arrange(desc(media))
    if (nrow(d) == 0) "-" else d$genero[1]
  })
  
  #decada com a maior media de semanas no topo
  output$kpi_tempo_era <- renderText({
    d <- d_f() %>%
      group_by(decada) %>%
      summarise(media = mean(weeks_at_number_one), .groups = "drop") %>%
      arrange(desc(media))
    if (nrow(d) == 0) "-" else paste0(d$decada[1], "s")
  })
  
  #duas linhas: media e mediana de semanas no topo por periodo de 5 anos
  output$tempo_periodo <- renderPlotly({
    d <- d_f() %>%
      group_by(periodo) %>%
      summarise(Média = mean(weeks_at_number_one),
                Mediana = median(weeks_at_number_one),
                n = n(), .groups = "drop") %>%
      pivot_longer(c(Média, Mediana), names_to = "tipo", values_to = "semanas") %>%   #1 linha por periodo e tipo
      mutate(dica = paste0(periodo, "–", periodo + 4, "<br>", tipo, ": ", round(semanas, 1),
                           " semanas<br>", n, " hits"))
    precisa(d)
    plot_ly(d, x = ~periodo, y = ~semanas, color = ~tipo,
            colors = c("Média" = preto, "Mediana" = vermelho),
            type = "scatter", mode = "lines+markers", text = ~dica, hoverinfo = "text",
            line = list(width = 3)) %>%
      estilo("Período (5 anos)", "Semanas no nº 1")
  })
  
  #barras empilhadas: % de hits de cada decada por faixa de duracao no topo
  output$tempo_faixas <- renderPlotly({
    d <- d_f() %>%
      mutate(faixa = cut(weeks_at_number_one, c(0, 1, 3, 7, Inf),
                         labels = names(pal_duracao))) %>%   #agrupa as semanas em 4 faixas
      count(decada, faixa) %>%
      group_by(decada) %>%
      mutate(pct = n / sum(n) * 100,   #% dentro de cada decada (cada barra soma 100)
             decada_txt = paste0(decada, "s"),
             dica = paste0(decada_txt, "<br>", faixa, ": ", round(pct), "% (", n, " hits)")) %>%
      ungroup()
    precisa(d)
    plot_ly(d, x = ~decada_txt, y = ~pct, color = ~faixa, colors = pal_duracao,
            type = "bar", text = ~dica, hoverinfo = "text", textposition = "none") %>%
      estilo("Década", "% dos hits") %>%
      layout(barmode = "stack", legend = list(title = list(text = "Tempo no nº 1")))
  })
  
  #ranking das 10 musicas que ficaram mais semanas no topo
  output$tempo_top_musicas <- renderPlotly({
    d <- d_f() %>%
      arrange(desc(weeks_at_number_one), ano) %>%   #empate: a mais antiga primeiro
      head(10) %>%
      arrange(weeks_at_number_one) %>%    #reordena de novo para a maior ficar no topo do grafico
      mutate(rotulo = paste0(substr(song, 1, 28), " (", ano, ")"),   #corta nomes grandes em 28 letras
             dica = paste0(song, " - ", artist, " (", ano, ")<br>",
                           weeks_at_number_one, " semanas no nº 1"))
    precisa(d)
    ponto_ranking(d, "weeks_at_number_one", "rotulo", "Semanas no nº 1", amarelo, d$dica)
  })
  
  #ranking de generos pela media de semanas no topo: o que esta em cima dura mais e o de baixo sai mais rapido
  output$tempo_genero_media <- renderPlotly({
    d <- d_f() %>%
      filter(genero %in% generos_principais) %>%
      group_by(genero) %>%
      summarise(media = mean(weeks_at_number_one),
                pct_1 = mean(weeks_at_number_one == 1) * 100,   #mean de TRUE/FALSE = proporcao
                n = n(), .groups = "drop") %>%
      arrange(media) %>%
      mutate(dica = paste0(genero, "<br>Média: ", round(media, 2), " semanas<br>",
                           round(pct_1), "% ficaram só 1 semana<br>", n, " hits"))
    precisa(d)
    ponto_ranking(d, "media", "genero", "Média de semanas no nº 1", preto, d$dica)
  })
  
  #linhas: media de semanas no topo por decada, uma linha para cada um dos 6 generos mais populares
  output$tempo_genero_era <- renderPlotly({
    d <- d_f() %>%
      filter(genero %in% generos_populares) %>%
      group_by(decada, genero) %>%
      summarise(media = mean(weeks_at_number_one), n = n(), .groups = "drop") %>%
      filter(n >= 3) %>%   #com 1 ou 2 hits a media nao quer dizer nada, entao o ponto some
      mutate(decada_txt = paste0(decada, "s"),
             dica = paste0(genero, " (", decada_txt, ")<br>Média: ", round(media, 2),
                           " semanas<br>", n, " hits"))
    precisa(d, "Nenhum gênero com 3+ hits em uma década neste período")
    plot_ly(d, x = ~decada_txt, y = ~media, color = ~genero, colors = cor_genero,
            type = "scatter", mode = "lines+markers", text = ~dica, hoverinfo = "text",
            line = list(width = 3)) %>%
      estilo("Década", "Média de semanas no nº 1")
  })
}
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

#tabela interativa padrao (busca, ordenacao e paginacao) usada nas abas
tabela_dt <- function(d, ...) {
  DT::datatable(d, rownames = FALSE, filter = "top", ...,
                options = list(pageLength = 10, lengthMenu = c(10, 25, 50), scrollX = TRUE,
                               language = list(search = "Buscar:", lengthMenu = "Mostrar _MENU_ linhas",
                                               info = "_START_ a _END_ de _TOTAL_",
                                               paginate = list(`next` = "Próxima", previous = "Anterior"),
                                               zeroRecords = "Nada encontrado")))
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



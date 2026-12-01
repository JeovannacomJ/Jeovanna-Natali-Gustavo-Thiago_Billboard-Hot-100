library(shiny)
library(bs4Dash)
library(plotly)
library(dplyr)
library(tidyr)


dados <- read.csv("4.referencias/billboard.csv",
                  stringsAsFactors = FALSE, na.strings = c("NA", ""),
                  fileEncoding = "UTF-8")

dados$ano     <- as.integer(substr(dados$date, 1, 4))   #pega so os 4 primeiros digitos da data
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

# Aplica o visual padrão em qualquer gráfico plotly
# (sem zoom: eixos travados, arraste desligado e barra de ferramentas oculta)
#yextra serve para mandar configuracoes extras so do eixo y (ex: a ordem das categorias)
estilo <- function(p, xtitulo = "", ytitulo = "", yextra = list()) {
  p %>%
    layout(
      font = list(family = "Poppins, Segoe UI, sans-serif", color = cor_texto),
      paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",   #fundo transparente
      dragmode = FALSE,
      xaxis = list(title = xtitulo, gridcolor = cor_grade, zeroline = FALSE,
                   fixedrange = TRUE),   #fixedrange = TRUE impede o zoom no eixo
      yaxis = c(list(title = ytitulo, gridcolor = cor_grade, zeroline = FALSE,
                     automargin = TRUE, fixedrange = TRUE), yextra),   #automargin evita cortar nomes grandes
      legend = list(orientation = "h", y = -0.25),   #legenda na horizontal, abaixo do grafico
      margin = list(t = 10, r = 10),
      hoverlabel = list(font = list(family = "Poppins, sans-serif"))
    ) %>%
    config(displaylogo = FALSE, displayModeBar = FALSE,
           scrollZoom = FALSE, doubleClick = FALSE)
}

# Fixa a ordem das categorias do eixo y (a 1ª fica embaixo)
ordem_y <- function(v) list(categoryorder = "array", categoryarray = v)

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
                        fixedrange = TRUE))   #side = "top" coloca os rotulos do eixo x em cima
}

#mostra a mensagem no lugar do grafico quando o filtro nao deixa nenhum dado
precisa <- function(d, msg = "Sem dados para este filtro") validate(need(nrow(d) > 0, msg))
#arredonda e coloca sufixo (ex: "%"); se nao tiver valor mostra "-"
fmt <- function(x, sufixo = "") {
  if (length(x) == 0 || is.na(x) || is.nan(x) || is.infinite(x)) "-" else paste0(round(x, 1), sufixo)
}


# Server:   MOVIDO PARA O ARQUIVO OUTPUT_TODOS_OS_GRAFICOS
#______________________________________________________________________
# function(input, output, session) {
#   
#   #ajusta os controles com base nos dados
#   updateSliderInput(session, "anos", min = min(dados$ano), max = max(dados$ano),
#                     value = range(dados$ano))
#   updateSelectInput(session, "genero_escritores", choices = c("Todos", todos_generos))
#   updateSelectInput(session, "inst_escolhidos", choices = instr_ok,
#                     selected = head(instr_ok, 4))   #ja comeca com os 4 mais usados marcados
#   
#   #dados filtrados pelo periodo da barra lateral
#   #reactive = refaz o calculo sozinho sempre que o slider de anos mexe
#   d_f <- reactive({
#     req(input$anos)   #espera o slider existir antes de calcular
#     dados %>% filter(ano >= input$anos[1], ano <= input$anos[2])
#   })
#   
#   
#   # INICIO
#   #_______________________________________________________________
#   #numeros das caixinhas (nao respondem ao filtro de periodo)
#   output$kpi_total    <- renderText(nrow(dados))
#   output$kpi_artistas <- renderText(n_distinct(dados$artist))
#   output$kpi_anos     <- renderText(max(dados$ano) - min(dados$ano) + 1)
#   
#   #O grafico da jeovana ficaria aqui
#   output$grafico_entradas_por_ano <- renderPlot({
#     par(bg = cor_fundo)
#     plot.new()
#     text(0.5, 0.5, "Placeholder: gráfico de entradas por ano", cex = 1.5, col = preto)
#   })
#   
#  
#   # ESCRITORES
#   #________________________________________________________
#   #dados ja filtrados por periodo e tambem pelo genero escolhido na caixa
#   dados_genero <- reactive({
#     d <- d_f()
#     if (input$genero_escritores != "Todos") d <- d[d$genero == input$genero_escritores, ]
#     d
#   })
#   
#   #media de escritores, % de hits em que o artista escreve e maximo de escritores
#   output$kpi_esc_media   <- renderText(fmt(mean(dados_genero()$n_escritores), ""))
#   output$kpi_esc_artista <- renderText(fmt(mean(dados_genero()$artist_is_a_songwriter) * 100, "%"))
#   output$kpi_esc_max     <- renderText({
#     d <- dados_genero()
#     if (nrow(d) == 0) "-" else max(d$n_escritores)
#   })
#   
#   #grafico de linha: media de escritores por periodo de 5 anos
#   output$esc_media_tempo <- renderPlotly({
#     d <- dados_genero() %>%
#       group_by(periodo) %>%
#       summarise(media = mean(n_escritores), n = n(), .groups = "drop") %>%
#       mutate(dica = paste0(periodo, "–", periodo + 4, "<br>Média: ", round(media, 2),
#                            " escritores<br>", n, " hits"))   #dica = texto que aparece ao passar o mouse
#     precisa(d)
#     plot_ly(d, x = ~periodo, y = ~media, type = "scatter", mode = "lines+markers",
#             text = ~dica, hoverinfo = "text",
#             line = list(color = preto, width = 3), marker = list(color = preto, size = 9)) %>%
#       estilo("Período (5 anos)", "Média de escritores por música")
#   })
#   
#   #barras empilhadas: % de hits com 1, 2, 3 ou 4+ escritores em cada decada
#   output$esc_distribuicao <- renderPlotly({
#     d <- dados_genero() %>%
#       mutate(faixa = cut(n_escritores, c(0, 1, 2, 3, Inf), labels = c("1", "2", "3", "4+"))) %>%   #agrupa o numero de escritores em faixas
#       count(decada, faixa) %>%
#       group_by(decada) %>%
#       mutate(pct = n / sum(n) * 100,   #% dentro de cada decada (cada bara soma 100)
#              decada_txt = paste0(decada, "s"),
#              dica = paste0(decada_txt, "<br>", faixa, " escritor(es): ",
#                            round(pct), "% (", n, " hits)")) %>%
#       ungroup()
#     precisa(d)
#     plot_ly(d, x = ~decada_txt, y = ~pct, color = ~faixa, colors = pal_faixa,
#             type = "bar", text = ~dica, hoverinfo = "text", textposition = "none") %>%
#       estilo("Década", "% dos hits") %>%
#       layout(barmode = "stack", legend = list(title = list(text = "Nº de escritores")))
#   })
#   
#   #duas linhas: % de hits em que o artista escreve e % em que ele e o unico autor
#   output$esc_artista_tempo <- renderPlotly({
#     d <- dados_genero() %>%
#       group_by(periodo) %>%
#       summarise(escreve = mean(artist_is_a_songwriter) * 100,
#                 sozinho = mean(artist_is_only_songwriter) * 100, .groups = "drop") %>%
#       pivot_longer(-periodo, names_to = "tipo", values_to = "pct") %>%   #1 linha por periodo e tipo
#       mutate(tipo = ifelse(tipo == "escreve", tipo_escreve, tipo_sozinho),
#              dica = paste0(periodo, "–", periodo + 4, "<br>", tipo, ": ", round(pct), "%"))
#     precisa(d)
#     plot_ly(d, x = ~periodo, y = ~pct, color = ~tipo, colors = cor_tipos,
#             type = "scatter", mode = "lines+markers", text = ~dica, hoverinfo = "text",
#             line = list(width = 3)) %>%
#       estilo("Período (5 anos)", "% dos hits")
#   })
#   
#   #ranking das 10 musicas com mais escritores
#   output$esc_top_musicas <- renderPlotly({
#     d <- dados_genero() %>%
#       arrange(desc(n_escritores)) %>%
#       head(10) %>%                 #pega as 10 com mais escritores
#       arrange(n_escritores) %>%    #reordena de novo para a maior ficar no topo do grafico
#       mutate(rotulo = paste0(substr(song, 1, 28), " (", ano, ")"),   #corta nomes grandes em 28 letras
#              dica = paste0(song, " - ", artist, " (", ano, ")<br>",
#                            n_escritores, " escritores"))
#     precisa(d)
#     ponto_ranking(d, "n_escritores", "rotulo", "Nº de escritores", amarelo, d$dica)
#   })
#   
#   #ranking de generos pela media de escritores (o genero escolhido na caixa fica em vermelho)
#   output$esc_media_genero <- renderPlotly({
#     d <- d_f() %>%
#       filter(genero %in% generos_principais) %>%
#       group_by(genero) %>%
#       summarise(media = mean(n_escritores), n = n(), .groups = "drop") %>%
#       arrange(media) %>%
#       mutate(cor = ifelse(genero == input$genero_escritores, vermelho, preto),
#              dica = paste0(genero, "<br>Média: ", round(media, 2),
#                            " escritores<br>", n, " hits"))
#     precisa(d)
#     ponto_ranking(d, "media", "genero", "Média de escritores por música", d$cor, d$dica)
#   })
#   
#   #dois pontos por genero: % em que o artista escreve e % em que e o unico autor
#   output$esc_artista_genero <- renderPlotly({
#     #"ordem" guarda a tabela ja ordenada e tambem define a ordem dos generos no eixo y
#     ordem <- d_f() %>%
#       filter(genero %in% generos_principais) %>%
#       group_by(genero) %>%
#       summarise(escreve = mean(artist_is_a_songwriter) * 100,
#                 sozinho = mean(artist_is_only_songwriter) * 100, .groups = "drop") %>%
#       arrange(escreve)
#     precisa(ordem)
#     d <- ordem %>%
#       pivot_longer(-genero, names_to = "tipo", values_to = "pct") %>%
#       mutate(tipo = ifelse(tipo == "escreve", tipo_escreve, tipo_sozinho),
#              dica = paste0(genero, "<br>", tipo, ": ", round(pct), "%"))
#     plot_ly(d, x = ~pct, y = ~genero, color = ~tipo, colors = cor_tipos,
#             type = "scatter", mode = "markers", text = ~dica, hoverinfo = "text",
#             marker = list(size = 13)) %>%
#       estilo("% dos hits", "", yextra = ordem_y(ordem$genero))
#   })
#   
#   # LABELS
#   #________________________________________________________________
#   #so as linhas que tem label e parent label preenchidos
#   d_lab <- reactive(d_f() %>% filter(!is.na(parent_label), !is.na(label)))
#   
#   # Uma linha por parent label: hits, nº de labels e nº de gêneros
#   res_parent <- reactive({
#     d_lab() %>%
#       group_by(parent_label) %>%
#       summarise(hits = n(),
#                 n_labels = n_distinct(label),   #n_distinct conta valores diferentes (sem repetir)
#                 n_generos = n_distinct(genero[genero != "Desconhecido"]),
#                 .groups = "drop")
#   })
#   
#   output$kpi_lab_parent <- renderText(n_distinct(d_lab()$parent_label))
#   output$kpi_lab_labels <- renderText(n_distinct(d_lab()$label))
#   output$kpi_lab_lider  <- renderText({
#     d <- res_parent() %>% arrange(desc(hits))
#     if (nrow(d) == 0) "-" else d$parent_label[1]   #a primeira linha e a que tem mais hits
#   })
#   
#   #grafico de barras para os rankings
#   barra_ranking <- function(d, valor, titulo_x, cor, dica) {
#     plot_ly(d, x = d[[valor]], y = ~parent_label, type = "bar", orientation = "h",
#             text = dica, hoverinfo = "text", textposition = "none", marker = list(color = cor)) %>%
#       estilo(titulo_x, "", yextra = ordem_y(d$parent_label))
#   }
#   
#   #parent labels com mais hits (o tamanho do ranking vem do slider top_n)
#   output$lab_hits <- renderPlotly({
#     d <- res_parent() %>% arrange(desc(hits)) %>% head(input$top_n) %>% arrange(hits)
#     precisa(d)
#     barra_ranking(d, "hits", "Nº de hits", preto,
#                   paste0(d$parent_label, "<br>", d$hits, " hits"))
#   })
#   
#   #rankin parent labels com mais labels diferentes
#   output$lab_qtd_labels <- renderPlotly({
#     d <- res_parent() %>% arrange(desc(n_labels), desc(hits)) %>% head(input$top_n) %>% arrange(n_labels)
#     precisa(d)
#     barra_ranking(d, "n_labels", "Nº de labels diferentes", vermelho,
#                   paste0(d$parent_label, "<br>", d$n_labels, " labels (", d$hits, " hits)"))
#   })
#   
#   #ranking parent labels com hits em mais generos diferentes (so as que tem 10+ hits)
#   output$lab_diversidade <- renderPlotly({
#     d <- res_parent() %>%
#       filter(hits >= 10) %>%   #evita que uma label com 1 ou 2 hits apareca no topo por sorte
#       arrange(desc(n_generos), desc(hits)) %>%
#       head(input$top_n) %>%
#       arrange(n_generos)
#     precisa(d, "Nenhuma parent label com 10+ hits neste período")
#     ponto_ranking(d, "n_generos", "parent_label",
#                   "Nº de gêneros diferentes (parent labels com 10+ hits)", azul,
#                   paste0(d$parent_label, "<br>", d$n_generos, " gêneros (", d$hits, " hits)"))
#   })
#   
#   #bolhas: x = hits, y = generos diferentes, tamanho da bolha = nº de labels
#   output$lab_dispersao <- renderPlotly({
#     d <- res_parent() %>%
#       filter(hits >= 5) %>%
#       mutate(dica = paste0(parent_label, "<br>", hits, " hits<br>",
#                            n_generos, " gêneros<br>", n_labels, " labels"))
#     precisa(d, "Nenhuma parent label com 5+ hits neste período")
#     plot_ly(d, x = ~hits, y = ~n_generos, size = ~n_labels, sizes = c(10, 40),   #sizes = tamanho minimo e maximo da bolha
#             type = "scatter", mode = "markers", text = ~dica, hoverinfo = "text",
#             marker = list(color = preto, opacity = 0.6, line = list(color = "white", width = 1))) %>%
#       estilo("Nº de hits", "Nº de gêneros diferentes")
#   })
#   
#   #linhas: evolucao das 4 maiores parent labels por decada (em nº de hits ou em % da decada)
#   output$lab_evolucao <- renderPlotly({
#     top <- res_parent() %>% arrange(desc(hits)) %>% head(4) %>% pull(parent_label)   #nomes das 4 maiores
#     precisa(data.frame(top))
#     total <- d_lab() %>% count(decada, name = "total")   #total de hits de cada decada (para calcular a %)
#     d <- d_lab() %>%
#       filter(parent_label %in% top) %>%
#       count(decada, parent_label) %>%
#       complete(decada = total$decada, parent_label = top, fill = list(n = 0)) %>%   #se a label nao teve hit na decada, coloca 0 (senao a linha some)
#       left_join(total, by = "decada") %>%
#       mutate(valor = if (input$lab_metrica == "Nº de hits") n else n / total * 100,   #escolha do botao de radio
#              decada_txt = paste0(decada, "s"),
#              dica = paste0(parent_label, " (", decada_txt, ")<br>", n, " hits (",
#                            round(n / total * 100, 1), "% da década)"))
#     plot_ly(d, x = ~decada_txt, y = ~valor, color = ~parent_label, colors = pal_cat,
#             type = "scatter", mode = "lines+markers", text = ~dica, hoverinfo = "text",
#             line = list(width = 3)) %>%
#       estilo("Década", input$lab_metrica)
#   })
#   
#   #linhas: quantas labels e parent labels diferentes tiveram hits em cada decada
#   output$lab_qtd_decada <- renderPlotly({
#     d <- d_lab() %>%
#       group_by(decada) %>%
#       summarise(Labels = n_distinct(label),
#                 `Parent labels` = n_distinct(parent_label), .groups = "drop") %>%
#       pivot_longer(-decada, names_to = "tipo", values_to = "n") %>%
#       mutate(decada_txt = paste0(decada, "s"),
#              dica = paste0(decada_txt, "<br>", n, " ", tipo))
#     precisa(d)
#     plot_ly(d, x = ~decada_txt, y = ~n, color = ~tipo,
#             colors = c("Labels" = preto, "Parent labels" = vermelho),
#             type = "scatter", mode = "lines+markers", text = ~dica, hoverinfo = "text",
#             line = list(width = 3)) %>%
#       estilo("Década", "Nº de labels diferentes com hits")
#   })
#   
#  
#   # INSTRUMENTOS
#   #_____________________________________
#   # Tabela longa: uma linha por música x instrumento (usou = 0 ou 1)
#   
#   instr_long <- reactive({
#     d_f() %>%
#       select(decada, genero, all_of(instr_ok)) %>%
#       pivot_longer(-c(decada, genero), names_to = "instrumento", values_to = "usou")
#   })
#   
#   # % de hits que usam cada instrumento em cada decada
#   instr_decada <- reactive({
#     instr_long() %>%
#       group_by(decada, instrumento) %>%
#       summarise(pct = mean(usou) * 100, .groups = "drop")   #proporcao de hits que usaram
#   })
#   
#   # Pico, pior decada e concentraçao do uso numa unica decada
#   #(perto de 100% = modinha de uma decada so; baixo = uso espalhado por todas)
#   instr_resumo <- reactive({
#     instr_decada() %>%
#       group_by(instrumento) %>%
#       summarise(decada_pico = decada[which.max(pct)],   #acha a posicao do maior valor
#                 pico = max(pct),
#                 minimo = min(pct),
#                 concentracao = max(pct) / sum(pct) * 100, .groups = "drop") %>%
#       filter(!is.na(concentracao))
#   })
#   
#   #instrumento mais presente = o que tem a maior proporcao de hits usando
#   output$kpi_inst_top <- renderText({
#     d <- instr_long() %>% group_by(instrumento) %>% summarise(p = mean(usou)) %>% arrange(desc(p))
#     if (nrow(d) == 0) "-" else d$instrumento[1]
#   })
#   #quantos instrumentos diferentes aparecem pelo menos uma vez no periodo
#   output$kpi_inst_n <- renderText(n_distinct(instr_long()$instrumento[instr_long()$usou == 1]))
#   #maior modinha = instrumento com maior concentracao em uma decada
#   output$kpi_inst_moda <- renderText({
#     d <- instr_resumo() %>% arrange(desc(concentracao))
#     if (nrow(d) == 0) "-" else d$instrumento[1]
#   })
#   
#   #mapa de calor: instrumento x decada (quanto mais escuro, mais hits usaram)
#   output$inst_heatmap <- renderPlotly({
#     d <- instr_decada() %>% mutate(x = paste0(decada, "s"), y = instrumento)
#     precisa(d)
#     mapa_calor(d, xs = sort(unique(d$x)), ys = rev(instr_ok), cor_final = preto)   #rev() para o mais usado ficar no topo
#   })
#   
#   #linhas dos instrumentos escolhidos na caixa (ate 4)
#   output$inst_linhas <- renderPlotly({
#     d <- instr_decada() %>%
#       filter(instrumento %in% input$inst_escolhidos) %>%
#       mutate(x = paste0(decada, "s"),
#              dica = paste0(instrumento, " (", x, ")<br>", round(pct, 1), "% dos hits"))
#     precisa(d, "Escolha ao menos um instrumento")
#     plot_ly(d, x = ~x, y = ~pct, color = ~instrumento, colors = pal_cat,
#             type = "scatter", mode = "lines+markers", text = ~dica, hoverinfo = "text",
#             line = list(width = 3)) %>%
#       estilo("Década", "% dos hits")
#   })
#   
#   #ranking das 8 maiores modinhas (uso mais concentrado em uma decada so)
#   output$inst_modinhas <- renderPlotly({
#     d <- instr_resumo() %>%
#       arrange(desc(concentracao)) %>% head(8) %>% arrange(concentracao) %>%
#       mutate(dica = paste0(instrumento, "<br>Pico: ", decada_pico, "s (",
#                            round(pico, 1), "% dos hits)<br>",
#                            round(concentracao), "% do uso concentrado nessa década"))
#     precisa(d)
#     ponto_ranking(d, "concentracao", "instrumento", "% do uso total na década de pico", vermelho, d$dica)
#   })
#   
#   #ranking dos 8 instrumentos classicos, os que mais resistem na decada em que foram menos usados
#   output$inst_classicos <- renderPlotly({
#     d <- instr_resumo() %>%
#       arrange(desc(minimo)) %>% head(8) %>% arrange(minimo) %>%
#       mutate(dica = paste0(instrumento, "<br>Pior década: ", round(minimo, 1),
#                            "% dos hits<br>Melhor década: ", round(pico, 1), "%"))
#     precisa(d)
#     ponto_ranking(d, "minimo", "instrumento", "% dos hits na década em que foi menos usado", preto, d$dica)
#   })
#   
#   #mapa de calor, instrumento x genero (so os 6 generos mais populares)
#   output$inst_genero <- renderPlotly({
#     d <- instr_long() %>%
#       filter(genero %in% generos_populares) %>%
#       group_by(genero, instrumento) %>%
#       summarise(pct = mean(usou) * 100, .groups = "drop") %>%
#       mutate(x = genero, y = instrumento)   #mapa_calor espera as colunas com nome x e y
#     precisa(d)
#     mapa_calor(d, xs = generos_populares, ys = rev(instr_ok), cor_final = vermelho)
#   })
# }
library(bs4Dash)
library(shiny)
library(plotly)


ui <- dashboardPage(
  help = NULL,        # tira o botão help padrão
  dark = NULL,        # tira o botão de modo escuro
  title = "O mapa dos Hits da Billboard",
  
  # cabeçalho
  #__________________________________________________________
  header = dashboardHeader(
    title = dashboardBrand(title = "UFPR-2025")
  ),
  
  
  #barra lateral (menu e filtro para os anos)
  #__________________________________________________________________
  sidebar = dashboardSidebar(
    skin = "dark",
    status = "primary",
    elevation = 3,
    minified = TRUE,
    expandOnHover = TRUE,
    sidebarMenu(
      id = "menu",
      menuItem("Início", tabName = "inicio", icon = icon("home")),
      menuItem("Cantores", tabName = "cantores", icon = icon("star")),
      menuItem("Escritores", tabName = "escritores", icon = icon("pen")),
      menuItem("Estreias", tabName = "estreias", icon = icon("door-open")),
      menuItem("Labels", tabName = "labels", icon = icon("compact-disc")),
      menuItem("Temas", tabName = "temas", icon = icon("heart")),
      menuItem("Palavras", tabName = "palavras", icon = icon("quote-left")),
      menuItem("Instrumentos", tabName = "instrumentos", icon = icon("guitar")),
      menuItem("Tempo no topo", tabName = "tempo", icon = icon("hourglass-half")),
      menuItem("Diversidade", tabName = "diversidade", icon = icon("chart-pie"))
    ),
    div(class = "sidebar-titulo",
        style = "color: #f2f2f2; font-size: 11px; letter-spacing: 1px; padding: 15px 15px 0 15px;",
        "FILTRO DE PERÍODO"),
    div(class = "sidebar-filtro", style = "padding: 0 15px;",
        sliderInput("anos", NULL, min = 1958, max = 2024, value = c(1958, 2024),
                    step = 1, sep = ""))
  ),
  
  
  # rodape
  #__________________________________________________________________
  footer = dashboardFooter(left = "UFPR - 2025"),
  
  
  # corpo
  # ________________________________________________________
  body = dashboardBody(
    
    tabItems(
      
      
      # INICIO
      # ___________________________
      tabItem(
        tabName = "inicio",
        fluidRow(
          infoBox(
            title = "O MAPA DOS HITS DA BILLBOARD",
            subtitle = "Explore nas abas laterais a composição e as tendências das músicas que chegaram ao 1º lugar do Billboard Hot 100 (dados de 1958 até 2024)",
            icon = icon("music"),
            color = "primary",
            gradient = TRUE,
            fill = TRUE,
            width = 12
          )
        ),
        fluidRow(
          valueBox(value = textOutput("kpi_total"), subtitle = "Entradas no nº 1",
                   icon = icon("trophy"), color = "primary", width = 4),
          valueBox(value = textOutput("kpi_artistas"), subtitle = "Artistas diferentes",
                   icon = icon("microphone"), color = "danger", width = 4),
          valueBox(value = textOutput("kpi_anos"), subtitle = "Anos de história",
                   icon = icon("calendar"), color = "warning", width = 4)
        ),
        fluidRow(
          box(
            title = "Aparições Semanais de Músicas por ano (Com Repetições)",
            status = "primary", width = 12,
            collapsible = TRUE, maximizable = TRUE,
            plotlyOutput("grafico_entradas_por_ano", height = "320px")
          )
        )
      ),
      
      
      # CANTORES
      # _____________________________________
      # (o slider "Tamanho do ranking" foi removido: os rankings agora mostram sempre o top 10)
      tabItem(
        tabName = "cantores",
        fluidRow(
          valueBox(value = textOutput("kpi_art_hits"), subtitle = "Artista com mais hits no nº 1",
                   icon = icon("trophy"), color = "primary", width = 3),
          valueBox(value = textOutput("kpi_art_semanas"), subtitle = "Artista com mais semanas no nº 1",
                   icon = icon("hourglass-half"), color = "danger", width = 3),
          valueBox(value = textOutput("kpi_art_unico"), subtitle = "Artistas com um único hit no nº 1",
                   icon = icon("bolt"), color = "warning", width = 3),
          valueBox(value = textOutput("kpi_art_ft"), subtitle = "Hits com participação (ft.)",
                   icon = icon("user-friends"), color = "success", width = 3)
        ),
        fluidRow(
          tabBox(
            title = "Rankings de artistas (top 10)", id = "tab_art_rank",
            status = "primary", width = 7, maximizable = TRUE,
            tabPanel("Mais hits", plotlyOutput("art_rank_hits", height = "380px")),
            tabPanel("Mais semanas no topo", plotlyOutput("art_rank_semanas", height = "380px")),
            tabPanel("Carreira mais longa", plotlyOutput("art_rank_carreira", height = "380px"))
          ),
          box(title = "Hits × semanas no nº 1", status = "primary", width = 5,
              maximizable = TRUE, plotlyOutput("art_dispersao", height = "380px"),
              p(class = "nota", "Cada bolha é um artista com 2+ hits. Tamanho = média de semanas por hit. Quem está no alto da direita emplacou muitos hits e ficou muito tempo no topo."))
        ),
        fluidRow(
          box(title = "Quantos hits cada artista teve", status = "primary", width = 5,
              maximizable = TRUE, plotlyOutput("art_distribuicao", height = "340px"),
              p(class = "nota", "Compara a % de artistas com a % dos hits em cada faixa: a maioria dos artistas só chega uma vez ao nº 1, mas os campeões concentram boa parte dos hits.")),
          box(title = "Quem mais emplacou hits em cada década", status = "primary", width = 7,
              maximizable = TRUE, plotlyOutput("art_decada", height = "340px"),
              p(class = "nota", "Em caso de empate, passe o mouse para ver todos os nomes. A carreira mais longa conta os anos entre o primeiro e o último nº 1 (artistas com 2+ hits). Em duetos com \"ft.\", o hit conta para o primeiro artista da lista."))
        ),
        # NOVO: participações (ft.)
        fluidRow(
          tabBox(
            title = "Participações (ft.)", id = "tab_art_ft",
            status = "primary", width = 7, maximizable = TRUE,
            tabPanel("Evolução (% dos hits)", plotlyOutput("ft_evolucao", height = "340px")),
            tabPanel("Convidados mais frequentes", plotlyOutput("ft_convidados", height = "340px"))
          ),
          box(title = "Quem mais lança hits com ft.", status = "primary", width = 5,
              maximizable = TRUE, plotlyOutput("ft_artistas", height = "380px"),
              p(class = "nota", "Artistas principais com 2+ hits com participação no nº 1. Os convidados são contados pelo texto que vem depois de \"ft.\" no nome do hit."))
        ),
        fluidRow(
          box(title = "Tabela completa de artistas (período filtrado)", status = "primary", width = 12,
              collapsible = TRUE, maximizable = TRUE,
              DT::DTOutput("tab_artistas"))
        )
      ),
      
      
      # ESCRITORES
      # _____________________________________
      tabItem(
        tabName = "escritores",
        fluidRow(
          box(title = "Gênero", status = "primary", width = 3,
              selectInput("genero_escritores", NULL, choices = "Todos"),
              p(class = "nota", "Filtra a evolução e o ranking. No gráfico de gêneros, o escolhido fica em vermelho.")),
          valueBox(value = textOutput("kpi_esc_media"), subtitle = "Escritores por música (média)",
                   icon = icon("users"), color = "primary", width = 3),
          valueBox(value = textOutput("kpi_esc_artista"), subtitle = "Hits em que o artista escreve",
                   icon = icon("pen"), color = "danger", width = 3),
          valueBox(value = textOutput("kpi_esc_max"), subtitle = "Máx. de escritores em uma música",
                   icon = icon("user-plus"), color = "warning", width = 3)
        ),
        fluidRow(
          tabBox(
            title = "Evolução ao longo do tempo", id = "tab_esc_tempo",
            status = "primary", width = 8, maximizable = TRUE,
            tabPanel("Média por período", plotlyOutput("esc_media_tempo", height = "340px")),
            tabPanel("Distribuição por década", plotlyOutput("esc_distribuicao", height = "340px")),
            tabPanel("Artista escreve (%)", plotlyOutput("esc_artista_tempo", height = "340px"))
          ),
          box(title = "Músicas com mais escritores", status = "primary", width = 4,
              maximizable = TRUE, plotlyOutput("esc_top_musicas", height = "380px"))
        ),
        fluidRow(
          box(title = "Gêneros com mais gente escrevendo cada música", status = "primary",
              width = 6, maximizable = TRUE, plotlyOutput("esc_media_genero", height = "340px")),
          box(title = "Gêneros em que o próprio artista escreve (%)", status = "primary",
              width = 6, maximizable = TRUE, plotlyOutput("esc_artista_genero", height = "340px"))
        )
      ),
      
      
      # ESTREIAS
      # ________________________________
      tabItem(
        tabName = "estreias",
        fluidRow(
          valueBox(value = textOutput("kpi_estr_musicas"), subtitle = "Músicas que estrearam no nº 1",
                   icon = icon("music"), color = "primary", width = 3),
          valueBox(value = textOutput("kpi_estr_cantores"), subtitle = "Cantores que estrearam no nº 1",
                   icon = icon("microphone"), color = "danger", width = 3),
          valueBox(value = textOutput("kpi_estr_compositores"), subtitle = "Compositores que estrearam no nº 1",
                   icon = icon("pen"), color = "warning", width = 3),
          valueBox(value = textOutput("kpi_estr_pct_novos"), subtitle = "Hits com cantor estreante",
                   icon = icon("seedling"), color = "success", width = 3)
        ),
        fluidRow(
          box(title = "Estreias por década", status = "primary", width = 12, maximizable = TRUE,
              checkboxGroupInput("filtro_estreias_decada", "Selecionar variáveis de estreia:",
                                 choices = c("Músicas" = "musicas", "Cantores" = "cantores",
                                             "Compositores" = "compositores"),
                                 selected = c("musicas", "cantores", "compositores"),
                                 inline = TRUE),
              plotlyOutput("grafico_estreias_decada", height = "420px"),
              p(class = "nota", "Estreia = primeira vez que a música, o cantor ou o compositor aparece no nº 1 (considerando todo o histórico, não só o período filtrado). Selecione ou remova categorias para comparar."))
        ),
        fluidRow(
          tabBox(
            title = "Renovação dos hits", id = "tab_estr_renov",
            status = "primary", width = 7, maximizable = TRUE,
            tabPanel("Cantores e compositores novos (%)",
                     plotlyOutput("estr_renovacao", height = "340px"),
                     p(class = "nota", "% dos hits de cada período de 5 anos que têm pelo menos um cantor (ou compositor) aparecendo no nº 1 pela primeira vez. Os anos de 1958–59 ficam de fora: como os dados começam neles, todo nome pareceria novo.")),
            tabPanel("Estreantes x veteranos por década",
                     plotlyOutput("estr_veteranos", height = "340px"),
                     p(class = "nota", "Veterano = cantor que já tinha chegado ao nº 1 antes desse hit. Os anos de 1958–59 ficam de fora, pelo mesmo motivo."))
          ),
          box(title = "Anos com mais cantores estreantes", status = "primary", width = 5,
              maximizable = TRUE, plotlyOutput("estr_top_anos", height = "380px"),
              p(class = "nota", "Top 10 anos em quantidade de cantores que chegaram ao nº 1 pela primeira vez (1958–59 ficam de fora)."))
        ),
        fluidRow(
          box(title = "Quantos nomes diferentes já chegaram ao nº 1 (acumulado)", status = "primary",
              width = 12, maximizable = TRUE,
              plotlyOutput("estr_acumulado", height = "340px"),
              p(class = "nota", "A contagem é acumulada desde 1958, mesmo com o filtro de período. Quando a curva fica mais plana, o nº 1 passa a ser ocupado mais por nomes que já estavam no clube do que por novatos."))
        )
      ),
      
      
      # LABELS
      # ___________________________________________
      tabItem(
        tabName = "labels",
        fluidRow(
          box(title = "Tamanho do ranking", status = "primary", width = 3,
              sliderInput("top_n", NULL, min = 3, max = 12, value = 6, step = 1),
              p(class = "nota", "Define quantas parent labels aparecem nos rankings.")),
          valueBox(value = textOutput("kpi_lab_parent"), subtitle = "Parent labels com hits",
                   icon = icon("building"), color = "primary", width = 3),
          valueBox(value = textOutput("kpi_lab_labels"), subtitle = "Labels com hits",
                   icon = icon("tags"), color = "danger", width = 3),
          valueBox(value = textOutput("kpi_lab_lider"), subtitle = "Parent label líder em hits",
                   icon = icon("crown"), color = "warning", width = 3)
        ),
        fluidRow(
          tabBox(
            title = "Rankings de parent labels", id = "tab_lab_rank",
            status = "primary", width = 7, maximizable = TRUE,
            tabPanel("Mais hits", plotlyOutput("lab_hits", height = "340px")),
            tabPanel("Mais labels", plotlyOutput("lab_qtd_labels", height = "340px")),
            tabPanel("Hits mais diversos", plotlyOutput("lab_diversidade", height = "340px"))
          ),
          box(title = "Hits × diversidade de gêneros", status = "primary", width = 5,
              maximizable = TRUE, plotlyOutput("lab_dispersao", height = "380px"),
              p(class = "nota", "Cada bolha é uma parent label (5+ hits). Tamanho = nº de labels."))
        ),
        fluidRow(
          box(title = "Evolução dos hits por década (4 maiores parent labels)", status = "primary", width = 7,
              maximizable = TRUE,
              radioButtons("lab_metrica", NULL, inline = TRUE,
                           choices = c("Nº de hits", "% dos hits da década")),
              plotlyOutput("lab_evolucao", height = "320px")),
          box(title = "Labels e parent labels x artistas independentes por década", status = "primary", width = 5,
              maximizable = TRUE, plotlyOutput("lab_qtd_decada", height = "380px"),
              p(class = "nota", "Independente = hit de parent label fora dos grandes grupos (Warner, Sony, Universal, EMI, BMG e seus antecessores). Labels e parent labels contam só os grandes grupos."))
        )
      ),
      
      
      # TEMAS
      # _____________
      tabItem(
        tabName = "temas",
        fluidRow(
          valueBox(value = textOutput("kpi_tema_top"), subtitle = "Tema mais comum",
                   icon = icon("heart"), color = "primary", width = 4),
          valueBox(value = textOutput("kpi_tema_n"), subtitle = "Temas diferentes no período",
                   icon = icon("comments"), color = "danger", width = 4),
          valueBox(value = textOutput("kpi_tema_alta"), subtitle = "Tema que mais cresceu",
                   icon = icon("arrow-trend-up"), color = "warning", width = 4)
        ),
        fluidRow(
          box(title = "Temas por década: % dos hits que abordam cada tema",
              status = "primary", width = 12, maximizable = TRUE,
              plotlyOutput("tema_heatmap", height = "560px"),
              p(class = "nota", "Uma música pode ter mais de um tema, então as colunas somam mais de 100%. Só temas citados em 15+ hits."))
        ),
        fluidRow(
          box(title = "Evolução dos temas (% dos hits)", status = "primary", width = 8,
              maximizable = TRUE,
              selectizeInput("tema_escolhidos", "Temas (até 4):", choices = NULL,
                             multiple = TRUE, width = "100%",
                             options = list(maxItems = 4)),
              plotlyOutput("tema_linhas", height = "300px")),
          # (trocou de lugar com "Temas em alta e em queda")
          box(title = "Temas universais (presentes em mais gêneros)", status = "primary", width = 4,
              maximizable = TRUE, plotlyOutput("tema_universais", height = "340px"),
              p(class = "nota", "Conta em quantos dos 6 gêneros mais populares o tema aparece em 10%+ dos hits."))
        ),
        fluidRow(
          box(title = "Temas mais comuns em cada gênero (% dos hits do gênero)",
              status = "primary", width = 12, maximizable = TRUE,
              plotlyOutput("tema_genero", height = "560px"))
        ),
        fluidRow(
          # (trocou de lugar com "Temas universais")
          box(title = "Temas em alta e em queda", status = "primary", width = 6,
              maximizable = TRUE,
              plotlyOutput("tema_slope", height = "340px"),
              p(class = "nota", "Verde = ganhou espaço; vermelho = perdeu. Altura = % dos hits. Passe o mouse para ver os valores.")),
          box(title = "Tema nº 1 de cada gênero", status = "primary", width = 6,
              maximizable = TRUE, plotlyOutput("tema_top_genero", height = "340px"))
        )
      ),
      
      
      # PALAVRAS
      # ____________________________________
      tabItem(
        tabName = "palavras",
        fluidRow(
          box(title = "Buscar palavra", status = "primary", width = 3,
              textInput("palavra", NULL, value = "love", placeholder = "ex: love, money, dance"),
              p(class = "nota", "Digite uma palavra ou expressão (em inglês).")),
          valueBox(value = textOutput("kpi_pal_total"), subtitle = "Músicas com essa palavra",
                   icon = icon("music"), color = "primary", width = 3),
          valueBox(value = textOutput("kpi_pal_pct"), subtitle = "% das músicas com letra",
                   icon = icon("percent"), color = "danger", width = 3),
          valueBox(value = textOutput("kpi_pal_top"), subtitle = "Palavra mais usada nas letras",
                   icon = icon("crown"), color = "warning", width = 3)
        ),
        fluidRow(
          tabBox(
            title = "Evolução da palavra buscada", id = "tab_pal_tempo",
            status = "primary", width = 8, maximizable = TRUE,
            tabPanel("Por ano (nº de músicas)", plotlyOutput("contagem_palavras", height = "340px")),
            tabPanel("Por década (% dos hits)", plotlyOutput("pal_decada", height = "340px"))
          ),
          box(title = "Músicas que mais repetem a palavra", status = "primary", width = 4,
              maximizable = TRUE, plotlyOutput("pal_repetem", height = "380px"),
              p(class = "nota", "Quantas vezes a palavra aparece dentro da letra (top 10)."))
        ),
        fluidRow(
          box(title = "Comparar palavras por década (% dos hits)", status = "primary", width = 6,
              maximizable = TRUE,
              selectizeInput("palavras_comp", "Palavras (até 4, pode digitar outras):",
                             choices = c("love", "baby", "money", "dance", "night", "heart", "girl", "time"),
                             selected = c("love", "baby", "money"), multiple = TRUE, width = "100%",
                             options = list(maxItems = 4, create = TRUE)),
              plotlyOutput("pal_comparar", height = "300px")),
          box(title = "Palavras mais usadas nas letras", status = "primary", width = 6,
              maximizable = TRUE, plotlyOutput("pal_top", height = "400px"),
              p(class = "nota", "Nº de músicas que usam a palavra (cada música conta uma vez). Palavras comuns como \"the\" e \"and\" e interjeições como \"oh\" e \"yeah\" ficam de fora."))
        ),
        fluidRow(
          box(title = "Nuvem de palavras", status = "primary", width = 12, maximizable = TRUE,
              selectInput("genero_nuvem", "Gênero:", choices = "Todos", width = "100%"),
              plotOutput("nuvem_palavras", height = "460px"),
              p(class = "nota", "As 80 palavras mais frequentes do período (tamanho = nº de músicas que usam a palavra).")) 
        )
      ),
      
      
      # INSTRUMENTOS
      # _______________________________________________________
      tabItem(
        tabName = "instrumentos",
        fluidRow(
          valueBox(value = textOutput("kpi_inst_top"), subtitle = "Instrumento mais presente",
                   icon = icon("guitar"), color = "primary", width = 4),
          valueBox(value = textOutput("kpi_inst_n"), subtitle = "Instrumentos usados no período",
                   icon = icon("music"), color = "danger", width = 4),
          valueBox(value = textOutput("kpi_inst_moda"), subtitle = "Maior modinha (uso concentrado)",
                   icon = icon("fire"), color = "warning", width = 4)
        ),
        fluidRow(
          box(title = "Eras de dominância: % dos hits que usam cada instrumento",
              status = "primary", width = 12, maximizable = TRUE,
              plotlyOutput("inst_heatmap", height = "560px"))
        ),
        fluidRow(
          box(title = "Evolução do uso (% dos hits)", status = "primary", width = 8,
              maximizable = TRUE,
              selectizeInput("inst_escolhidos", "Instrumentos (até 4):", choices = NULL,
                             multiple = TRUE, width = "100%",
                             options = list(maxItems = 4)),
              plotlyOutput("inst_linhas", height = "300px")),
          tabBox(
            title = "Modinhas x clássicos", id = "tab_inst_perfil",
            status = "primary", width = 4, maximizable = TRUE,
            tabPanel("Modinhas", plotlyOutput("inst_modinhas", height = "400px")),
            tabPanel("Nunca saem de moda", plotlyOutput("inst_classicos", height = "400px"))
          )
        ),
        fluidRow(
          box(title = "instrumentos mais usados pelos gêneros mais populares (% dos hits)",
              status = "primary", width = 12, maximizable = TRUE,
              plotlyOutput("inst_genero", height = "520px"))
        )
      ),
      
      
      # TEMPO NOT OPO
      # ________________________________
      tabItem(
        tabName = "tempo",
        fluidRow(
          valueBox(value = textOutput("kpi_tempo_media"), subtitle = "Semanas no nº 1 (média por música)",
                   icon = icon("hourglass-half"), color = "primary", width = 4),
          valueBox(value = textOutput("kpi_tempo_genero"), subtitle = "Gênero que mais dura no topo",
                   icon = icon("crown"), color = "danger", width = 4),
          valueBox(value = textOutput("kpi_tempo_era"), subtitle = "Década com reinados mais longos",
                   icon = icon("calendar"), color = "warning", width = 4)
        ),
        fluidRow(
          tabBox(
            title = "Quanto tempo as músicas ficam no topo", id = "tab_tempo_evol",
            status = "primary", width = 8, maximizable = TRUE,
            tabPanel("Média e mediana por período", plotlyOutput("tempo_periodo", height = "340px")),
            tabPanel("Duração por década", plotlyOutput("tempo_faixas", height = "340px"))
          ),
          box(title = "Os maiores reinados no nº 1", status = "primary", width = 4,
              maximizable = TRUE, plotlyOutput("tempo_top_musicas", height = "380px"))
        ),
        fluidRow(
          box(title = "Gêneros: do que mais dura ao que sai mais rápido", status = "primary", width = 6,
              maximizable = TRUE, plotlyOutput("tempo_genero_media", height = "340px"),
              p(class = "nota", "Média de semanas no nº 1. Quanto mais para cima, mais o gênero dura; quanto mais para baixo, mais rápido ele sai. Passe o mouse para ver também a % de hits que ficaram só 1 semana.")),
          box(title = "Em que era cada gênero durou mais", status = "primary", width = 6,
              maximizable = TRUE, plotlyOutput("tempo_genero_era", height = "380px"),
              p(class = "nota", "Média de semanas no nº 1 por década. Só aparece o ponto onde o gênero tem 3+ hits na década."))
        ),
        fluidRow(
          box(title = "Tabela de todas as músicas e semanas no nº 1", status = "primary", width = 12,
              collapsible = TRUE, maximizable = TRUE,
              DT::DTOutput("tab_tempo_musicas"))
        )
      ),
      
      
      # DIVERSIDADE
      # _________________
      tabItem(
        tabName = "diversidade",
        fluidRow(
          valueBox(value = textOutput("kpi_div_diverso"), subtitle = "Ano com hits mais diversos",
                   icon = icon("layer-group"), color = "primary", width = 4),
          valueBox(value = textOutput("kpi_div_homog"), subtitle = "Ano com hits mais homogêneos",
                   icon = icon("equals"), color = "danger", width = 4),
          valueBox(value = textOutput("kpi_div_dom"), subtitle = "Gênero dominante no ano mais homogêneo",
                   icon = icon("fire"), color = "warning", width = 4)
        ),
        fluidRow(
          tabBox(
            title = "Evolução da diversidade", id = "tab_div_tempo",
            status = "primary", width = 8, maximizable = TRUE,
            tabPanel("Índice geral",
                     plotlyOutput("div_indice", height = "320px"),
                     p(class = "nota", "Média de 4 dimensões (gêneros, temas, sonoridade e instrumentos). 0 = ano mais homogêneo do período, 100 = ano mais diverso. Anos com poucos hits ficam de fora, pois o índice não é confiável com amostras pequenas.")),
            tabPanel("Por dimensão", plotlyOutput("div_dimensoes", height = "340px"))
          ),
          box(title = "Anos mais diversos e mais homogêneos", status = "primary", width = 4,
              maximizable = TRUE, plotlyOutput("div_extremos", height = "340px"),
              p(class = "nota", "Azul = os 5 anos mais diversos; vermelho = os 5 mais homogêneos. O número é o índice geral (0 a 100)."))
        ),
        fluidRow(
          box(title = "Gênero dominante em cada ano (% dos hits do ano)", status = "primary", width = 7,
              maximizable = TRUE, plotlyOutput("div_dominante", height = "340px"),
              p(class = "nota", "Barras altas = um único gênero domina o ano (hits homogêneos).")),
          box(title = "Composição de gêneros por década (% dos hits)", status = "primary", width = 5,
              maximizable = TRUE, plotlyOutput("div_composicao", height = "340px"),
              p(class = "nota", "Quanto mais uma única cor ocupa a barra, mais homogênea é a década."))
        ),
        fluidRow(
          box(title = "Tabela de diversidade por ano", status = "primary", width = 12,
              collapsible = TRUE, maximizable = TRUE,
              DT::DTOutput("tab_diversidade"))
        )
      )
      
    ) 
  )   
)
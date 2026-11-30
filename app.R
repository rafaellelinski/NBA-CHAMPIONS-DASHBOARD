# ============================================================
# NBA DASHBOARD - A HISTORIA DO DOMINIO NA NBA 
# Campeoes, dinastias e os protagonistas das finais
#
# Usa as bases campeoes_limpa, mvp_limpo e nba ja carregadas no RStudio.
# As bases originais NAO sao alteradas: o script cria copias internas
# (campeoes_df e mvp_df) com as colunas auxiliares.
#
# REGRAS HISTORICAS ADOTADAS
#  - BAA (1946-49) e NBA formam a MESMA linhagem: titulos da BAA contam
#    como titulos da NBA.
#  - ABA (1967-76) foi uma liga rival e permanece EXCLUIDA deste dashboard.
#    BAA e NBA são tratadas como uma única linhagem histórica.
#  - Titulo = uma linha de campeoes_limpa (uma liga, uma temporada).
#    Por isso NAO usamos n_distinct(year): com a ABA incluida, existem
#    dois campeoes no mesmo ano.
#  - Decadas incompletas (inicio da liga, fim do periodo escolhido ou
#    decada ainda em andamento) sao marcadas com "*" e em cinza.
# ============================================================
# 1. PACOTES
# ============================================================

library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(stringr)
library(plotly)


# 2. CONFERIR E PREPARAR AS BASES
# ============================================================

# Lê o arquivo da raiz do projeto
dados_champions <- read.csv("aidb-nba-champions.csv", stringsAsFactors = FALSE)
dados_mvp <- read.csv("aidb-nba-finals-mvp.csv", stringsAsFactors = FALSE)
# Exemplo: se você não tiver um bloco separado de limpeza, garanta que o objeto exista:
campeoes_limpa <- dados_champions
mvp_limpo <- dados_mvp
# 2.1 Conferir se as bases e as colunas necessarias existem
stopifnot(exists("campeoes_limpa"), exists("mvp_limpo"))
if (!exists("nba")) {
  warning("O objeto `nba` nao foi encontrado. Ele nao e usado neste dashboard, entao o app segue normalmente.")
}

conferir_colunas <- function(df, obrigatorias, nome) {
  faltando <- setdiff(obrigatorias, names(df))
  if (length(faltando) > 0) {
    stop("A base ", nome, " nao tem as colunas: ", paste(faltando, collapse = ", "))
  }
}

conferir_colunas(
  campeoes_limpa,
  c("year", "season", "league", "champion", "champion_entity", "runner_up",
    "champion_wins", "runner_up_wins", "finals_mvp"),
  "campeoes_limpa"
)
conferir_colunas(
  mvp_limpo,
  c("year", "player", "player_entity", "position", "team",
    "points_per_game", "rebounds_per_game", "assists_per_game"),
  "mvp_limpo"
)

# 2.2 Copia interna dos campeoes
# liga_grupo: "NBA" (BAA + NBA) ou "ABA"; este dashboard mantém ABA excluída.
# runner_up_entity é usado quando disponível. Em bases antigas sem essa coluna,
# o nome do vice é usado como identificador provisório e isso é avisado no console.
usa_id_historico_vice <- "runner_up_entity" %in% names(campeoes_limpa)
if (!usa_id_historico_vice) {
  warning(
    "A coluna `runner_up_entity` não existe em campeoes_limpa. ",
    "Os vice-campeões serão agrupados pelo texto de `runner_up`; ",
    "mudanças históricas de nome/cidade podem não ser unificadas."
  )
}

campeoes_df <- campeoes_limpa %>%
  mutate(
    across(any_of(c("season", "league", "champion", "champion_entity",
                    "runner_up", "runner_up_entity", "finals_mvp")), as.character),
    runner_up_entity = if (usa_id_historico_vice) {
      na_if(trimws(as.character(runner_up_entity)), "")
    } else {
      na_if(trimws(as.character(runner_up)), "")
    },
    across(any_of(c("year", "champion_wins", "runner_up_wins")), as.numeric),
    league_txt      = toupper(trimws(coalesce(league, ""))),
    liga_grupo      = if_else(str_detect(league_txt, "ABA"), "ABA", "NBA"),
    liga_exib       = if_else(league_txt == "", "NBA", league_txt),
    champion_entity = coalesce(na_if(trimws(champion_entity), ""), champion),
    finals_mvp      = na_if(trimws(finals_mvp), ""),
    Decada          = floor(year / 10) * 10,
    jogos_serie     = champion_wins + runner_up_wins,
    chave           = paste(year, liga_grupo, sep = "|")   # id unico da temporada
  ) %>%
  filter(!is.na(year), !is.na(champion_entity))

# Remove duplicacoes (mesmo ano + mesma liga + mesma franquia)
n_antes <- nrow(campeoes_df)
campeoes_df <- campeoes_df %>%
  distinct(year, liga_grupo, champion_entity, .keep_all = TRUE)
if (nrow(campeoes_df) < n_antes) {
  message("Aviso: ", n_antes - nrow(campeoes_df), " linha(s) duplicada(s) removida(s) da copia interna de campeoes.")
}
if (any(campeoes_df$league_txt == "")) {
  message("Aviso: ha linhas sem `league`; foram tratadas como NBA.")
}

# Nome de exibicao CONSISTENTE por franquia: nome mais recente da entidade
nomes_franquias <- campeoes_df %>%
  arrange(year) %>%
  group_by(champion_entity) %>%
  summarise(nome_exibicao = last(champion), .groups = "drop")
# 2.2.1 BASE AUXILIAR DE PARTICIPACOES NAS FINAIS
# Uma linha por franquia e temporada.
# BAA + NBA; ABA excluída nos filtros reativos.
# Temporadas sem identificador de vice não recebem participação presumida.

participacoes_finais_df <- bind_rows(
  
  campeoes_df %>%
    transmute(
      year,
      season,
      liga_grupo,
      entidade = champion_entity,
      nome_original = champion,
      resultado = "Campeã"
    ),
  
  campeoes_df %>%
    filter(
      !is.na(runner_up_entity),
      trimws(runner_up_entity) != ""
    ) %>%
    transmute(
      year,
      season,
      liga_grupo,
      entidade = runner_up_entity,
      nome_original = runner_up,
      resultado = "Vice-campeã"
    )
  
) %>%
  filter(
    !is.na(entidade),
    trimws(entidade) != ""
  ) %>%
  arrange(year, desc(resultado == "Campeã")) %>%
  distinct(year, liga_grupo, entidade, .keep_all = TRUE) %>%
  mutate(Decada = floor(year / 10) * 10)

# Nomes de exibicao considerando campeas E vice-campeas.
nomes_finais <- participacoes_finais_df %>%
  arrange(year) %>%
  group_by(entidade) %>%
  summarise(
    nome_exibicao = last(nome_original),
    .groups = "drop"
  )

# Associar os nomes historicos consistentes.
participacoes_finais_df <- participacoes_finais_df %>%
  select(-nome_original) %>%
  left_join(nomes_finais, by = "entidade")

cat(
  "\nParticipacoes historicas preparadas:",
  nrow(participacoes_finais_df),
  "\nFranquias finalistas:",
  n_distinct(participacoes_finais_df$entidade),
  "\n"
)

# Verificacao de duplicacoes residuais.
stopifnot(
  nrow(participacoes_finais_df) ==
    nrow(distinct(
      participacoes_finais_df,
      year, liga_grupo, entidade
    ))
)

# 2.3 Copia interna dos Finals MVP (o premio so existe a partir de 1969)
mvp_df <- mvp_limpo %>%
  mutate(
    across(any_of(c("player", "player_entity", "position", "team")), as.character),
    across(any_of(c("year", "games", "minutes_per_game", "points_per_game",
                    "rebounds_per_game", "assists_per_game",
                    "steals_per_game", "blocks_per_game")), as.numeric),
    # player_entity unifica grafias diferentes do mesmo jogador
    player_entity = coalesce(na_if(trimws(player_entity), ""), player),
    position      = coalesce(na_if(trimws(position), ""), "N/D"),
    Decada        = floor(year / 10) * 10
  ) %>%
  filter(!is.na(year), year >= 1969)

# mvp_limpo nao tem coluna de liga. Descobrimos a liga cruzando com
# campeoes (mesmo ano + mesmo nome em finals_mvp). Se nao casar e o ano
# so tiver uma liga, usamos essa; no caso ambiguo, assume-se NBA (o Finals
# MVP e um premio da NBA).
liga_por_mvp <- campeoes_df %>%
  filter(!is.na(finals_mvp)) %>%
  transmute(year, player = finals_mvp, liga_mvp = liga_grupo) %>%
  distinct(year, player, .keep_all = TRUE)

ligas_por_ano <- campeoes_df %>%
  group_by(year) %>%
  summarise(n_ligas = n_distinct(liga_grupo), liga_ano = first(liga_grupo), .groups = "drop")

mvp_df <- mvp_df %>%
  left_join(liga_por_mvp, by = c("year", "player")) %>%
  left_join(ligas_por_ano, by = "year") %>%
  mutate(liga_grupo = case_when(
    !is.na(liga_mvp) ~ liga_mvp,
    n_ligas == 1     ~ liga_ano,
    TRUE             ~ "NBA"
  )) %>%
  select(-liga_mvp, -n_ligas, -liga_ano)

# Nome de exibicao por jogador (nome mais recente da entidade)
nomes_jogadores <- mvp_df %>%
  arrange(year) %>%
  group_by(player_entity) %>%
  summarise(nome_jogador = last(player), .groups = "drop")

mvp_df <- mvp_df %>% left_join(nomes_jogadores, by = "player_entity")

# Opcoes dos seletores (estaticas: valor = entidade, rotulo = nome)
ord_j <- order(nomes_jogadores$nome_jogador)
choices_jogadores <- c(
  "Todos os jogadores" = "",
  setNames(nomes_jogadores$player_entity[ord_j], nomes_jogadores$nome_jogador[ord_j])
)
choices_equipes <- c("Todas as equipes" = "", sort(unique(na.omit(mvp_df$team))))

cat("\n--- Conferencia das bases ---\n")
cat("campeoes (copia interna):", nrow(campeoes_df), "titulos |",
    n_distinct(campeoes_df$champion_entity), "franquias (champion_entity)\n")
print(table(campeoes_df$liga_exib, campeoes_df$liga_grupo, dnn = c("league", "grupo")))
cat("mvp (>=1969):", nrow(mvp_df), "linhas |",
    n_distinct(mvp_df$player_entity), "jogadores (player_entity)\n")


# 3. PALETA E FUNCOES AUXILIARES
# ============================================================

navy    <- "#17263C"
laranja <- "#E88724"
azul    <- "#2878B5"
cinza   <- "#9AA8BA"   # usado para decadas parciais
# Paleta de cores dos gráficos
paleta_graficos <- c(
  "#365C8D", # Azul
  "#E07A3F", # Terracota
  "#3A8D75", # Verde
  "#8A6BBE", # Roxo
  "#D4A72C", # Dourado
  "#C45B70", # Rosa
  "#4D9AA8", # Azul-petróleo
  "#829447", # Verde-oliva
  "#A66B45", # Marrom
  "#777777"  # Cinza
)

paleta_variada <- function(n) {
  if (n <= 0) return(character(0))
  rep(paleta_graficos, length.out = n)
}

msg_sem_dados <- "Sem dados para os filtros selecionados."

paleta_sequencial <- function(n) {
  if (n <= 0) return(character(0))
  if (n == 1) return(paleta_graficos[1])
  rep(paleta_graficos, length.out = n)
}

# Layout padrao dos graficos. Os titulos dos eixos entram por argumento
# (evita sobrescrever configuracoes quando chamamos layout() duas vezes).
layout_padrao <- function(p, xtitulo = "", ytitulo = "", legenda = TRUE,
                          xaxis = list(), yaxis = list()) {
  p %>%
    layout(
      paper_bgcolor = "white",
      plot_bgcolor  = "white",
      font   = list(family = "Arial", color = "#526174", size = 12),
      margin = list(l = 55, r = 25, t = 35, b = if (legenda) 80 else 55),
      showlegend = legenda,
      legend = list(orientation = "h", x = 0, y = -0.3),
      xaxis = modifyList(list(title = xtitulo, showgrid = FALSE, zeroline = FALSE,
                              linecolor = "#E3E8EF"), xaxis),
      yaxis = modifyList(list(title = ytitulo, showgrid = TRUE, gridcolor = "#EDF0F4",
                              zeroline = FALSE), yaxis)
    ) %>%
    config(displaylogo = FALSE)
}

card_kpi <- function(label, output_id) {
  div(
    class = "kpi-card",
    div(class = "kpi-label", label),
    div(class = "kpi-value", textOutput(output_id))
  )
}

# Marca decadas COMPLETAS x PARCIAIS.
# Uma decada so e completa se os 10 anos (d ... d+9) estao dentro do
# intervalo [ini, fim] realmente coberto pelos dados e pelo filtro.
# Ex.: 1940s (a liga comecou em 1946-47) e 2020s (em andamento) sao parciais.
marcar_decadas <- function(df, ini, fim, mostrar_parciais = TRUE) {
  df <- df %>%
    mutate(
      completa = Decada >= ini & Decada + 9 <= fim,
      rotulo   = paste0(Decada, "s", if_else(completa, "", "*")),
      cor      = if_else(completa, navy, cinza)
    )
  if (!isTRUE(mostrar_parciais)) df <- df %>% filter(completa)
  df %>%
    arrange(Decada) %>%
    mutate(rotulo = factor(rotulo, levels = unique(rotulo)))
}

# Texto para KPIs com possivel empate no topo
texto_lideres <- function(nomes, n) {
  txt <- if (length(nomes) <= 2) paste(nomes, collapse = " / ") else paste0(length(nomes), " empatados")
  paste0(txt, " (", n, ")")
}

rotulo_metrica <- function(col) {
  switch(col,
         points_per_game   = "Pontos por jogo",
         rebounds_per_game = "Rebotes por jogo",
         assists_per_game  = "Assistências por jogo",
         col)
}

fmt1 <- function(x) ifelse(is.finite(x), sprintf("%.1f", x), "–")

kpi_explorer <- function(label, valor, pequeno = FALSE) {
  div(
    class = "kpi-card",
    div(class = "explorer-label", label),
    div(class = "explorer-value",
        style = if (pequeno) "font-size:14px;font-weight:600;" else NULL,
        valor)
  )
}


# 4. INTERFACE
# ============================================================

ui <- fluidPage(
  
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    bg = "#F3F5F8",
    fg = "#26364A",
    primary = "#E88724",
    secondary = "#64748B",
    base_font = "Arial"
  ),
  
  tags$head(
    tags$style(HTML("

      body { background: #F3F5F8; color: #26364A; }

      .top-header {
        background: #17263C; color: white;
        padding: 27px 32px; margin-bottom: 22px;
        border-radius: 0 0 13px 13px;
      }
      .top-header h2 { color: white; font-size: 26px; font-weight: 800; margin: 0; }
      .top-header p { color: #B9C5D4; margin-top: 8px; margin-bottom: 0; font-size: 13px; }
      .header-tag { color: #F2A64A; font-size: 11px; font-weight: bold; letter-spacing: 2px; margin-bottom: 9px; }

      .well {
        background: white; border: 1px solid #E3E8EF; border-radius: 12px;
        box-shadow: 0 3px 12px rgba(25, 42, 62, 0.04);
      }

      .sidebar-title { font-size: 15px; font-weight: 800; color: #26364A; margin-bottom: 18px; }

      .kpi-card {
        background: white; border: 1px solid #E3E8EF; border-radius: 12px;
        padding: 19px 20px; min-height: 112px; margin-bottom: 16px;
        box-shadow: 0 3px 12px rgba(25, 42, 62, 0.04);
      }
      .kpi-label { color: #718096; font-size: 12px; font-weight: 700; text-transform: uppercase; letter-spacing: 0.6px; }
      .kpi-value { color: #17263C; font-size: 22px; font-weight: 800; margin-top: 8px; }

      .section-title { font-size: 18px; font-weight: 800; color: #17263C; margin-top: 10px; margin-bottom: 5px; }
      .section-description { color: #718096; font-size: 13px; line-height: 1.6; margin-bottom: 19px; }

      .chart-card {
        background: white; border: 1px solid #E3E8EF; border-radius: 12px;
        padding: 15px; margin-bottom: 19px;
        box-shadow: 0 3px 12px rgba(25, 42, 62, 0.03);
      }
      .chart-heading { color: #26364A; font-size: 15px; font-weight: 750; margin: 5px 5px 10px 5px; }

      .nav-tabs { border-bottom: 1px solid #DDE4EC; margin-bottom: 0; }
      .nav-tabs .nav-link { color: #718096; font-weight: 700; font-size: 12px; border: none; padding: 13px 12px; }
      .nav-tabs .nav-link.active {
        color: #E88724 !important; background: white !important;
        border: none !important; border-bottom: 3px solid #E88724 !important;
      }
      .tab-content {
        background: white; border: 1px solid #E3E8EF; border-top: none;
        border-radius: 0 0 12px 12px; padding: 23px;
      }

      .form-control, .selectize-input { border-radius: 7px !important; border-color: #DDE4EC !important; }
      .btn { border-radius: 7px; }
      hr { border-color: #E7EBF0; margin-top: 22px; margin-bottom: 22px; }

      .analysis-note {
        background: #F3F5F8; border-left: 4px solid #E88724; border-radius: 5px;
        padding: 13px 16px; color: #526174; font-size: 13px; line-height: 1.6;
        margin: 15px 0 20px 0;
      }

      .status-line { color: #526174; font-size: 12px; margin-bottom: 12px; }

      .footer-note { color: #8793A3; font-size: 11px; text-align: center; padding: 20px; }

      .temporada-badge {
        display: inline-block; background: #F3F5F8; border: 1px solid #E3E8EF;
        border-radius: 20px; padding: 4px 12px; font-size: 12px; color: #26364A;
        margin: 3px;
      }
      .temporada-badge.atual { background: #E88724; color: white; border-color: #E88724; font-weight: 700; }

      .explorer-label { color: #718096; font-size: 11px; font-weight: 700; text-transform: uppercase; letter-spacing: 0.6px; }
      .explorer-value { color: #17263C; font-size: 18px; font-weight: 700; margin-bottom: 14px; }
    /* =================================
         SIDEBAR - PAINEL LATERAL
      ================================= */

      .sidebar {
        background: #17263C !important;
        color: #FFFFFF !important;
        padding: 22px 18px !important;
        border-right: none !important;
      }

      .sidebar-title {
        color: #FFFFFF !important;
        font-size: 17px;
        font-weight: 800;
        letter-spacing: 1px;
        padding-bottom: 14px;
        border-bottom: 2px solid #E88724;
        margin-bottom: 22px;
      }

      .sidebar label {
        color: #FFFFFF !important;
        font-size: 12px;
        font-weight: 600;
      }

      .sidebar .form-control,
      .sidebar .selectize-input {
        background: #FFFFFF !important;
        color: #17263C !important;
        border-radius: 8px !important;
      }

      .sidebar .irs-bar,
      .sidebar .irs-bar-edge,
      .sidebar .irs-single {
        background: #E88724 !important;
        border-color: #E88724 !important;
      }

      .sidebar .irs-from,
      .sidebar .irs-to {
        background: #E88724 !important;
      }

      .sidebar hr {
        border-color: #40516A !important;
      }

      .sidebar .checkbox {
        margin-top: 12px;
        margin-bottom: 20px;
      }

      .sidebar .checkbox label {
        line-height: 1.6;
      }

      .sidebar-info {
        background: #243750;
        border: 1px solid #40516A;
        border-radius: 10px;
        padding: 13px;
        color: #C5D0DF;
        font-size: 11px;
        line-height: 1.7;
      }
       /* CABEÇALHO DA SIDEBAR */
      .sidebar-brand {
        display: flex;
        align-items: center;
        gap: 12px;
        padding: 10px 4px 18px;
      }

      .sidebar-brand-icon {
        background: #E88724;
        color: white;
        width: 42px;
        height: 42px;
        border-radius: 11px;
        display: flex;
        align-items: center;
        justify-content: center;
        font-size: 20px;
      }

      .sidebar-brand-title {
        font-size: 18px;
        font-weight: 800;
        letter-spacing: 1px;
        color: white;
      }

      .sidebar-brand-subtitle {
        font-size: 10px;
        letter-spacing: 2px;
        color: #B9C5D4;
        margin-top: 4px;
      }

      .sidebar {
        background: #17263C !important;
        color: white !important;
        padding: 22px 18px !important;
      }

      .sidebar label {
        color: white !important;
      }
    "))
  ),
  
  # CABECALHO
  div(
    class = "top-header",
    div(class = "header-tag", " HISTÓRIA DOS CAMPEÕES DA NBA"),
    h2("A história do domínio na NBA"),
    p("Campeões, Vice-Campeões, dinastias e os protagonistas das finais.")
  ),
  
  sidebarLayout(
    
    # ---------------- FILTROS LATERAIS (valem para TODAS as abas) ----------------
    sidebarPanel(
      width = 3,
      
      # CABEÇALHO
      div(
        class = "sidebar-brand",
        div(class = "sidebar-brand-icon", icon("trophy")),
        div(
          div(class = "sidebar-brand-title", "NBA HISTORY"),
          div(class = "sidebar-brand-subtitle", "PAINEL DE CONTROLE")
        )
      ),
      
      hr(),
      
      # FILTROS
      div(class = "sidebar-section-title", "01  |  PERÍODO HISTÓRICO"),
      
      sliderInput(
        "periodo",
        "Temporadas analisadas",
        min = min(campeoes_df$year, na.rm = TRUE),
        max = max(campeoes_df$year, na.rm = TRUE),
        value = range(campeoes_df$year, na.rm = TRUE),
        sep = ""
      ),
      
      div(class = "sidebar-section-title", "02  |  VISUALIZAÇÃO"),
      
      checkboxInput(
        "mostrar_parciais",
        "Mostrar décadas incompletas",
        value = TRUE
      ),
      
      numericInput(
        "top_n",
        "Franquias nos rankings",
        value = 8,
        min = 3,
        max = 15
      ),
      
      hr(),
      
      # INFORMAÇÕES
      div(
        class = "sidebar-info",
        div(class = "sidebar-info-title", icon("info-circle"), " SOBRE OS DADOS"),
        p(
          "Campeões, vice-campeões e vencedores do Finals MVP, prêmio criado em 1969."
        ),
        p(
          "A BAA é considerada antecessora histórica da NBA e seus títulos entram na contagem. A ABA está excluída."
        ),
        p(
          "Franquias e jogadores são agrupados por suas identificações históricas, preservando mudanças de nome e cidade."
        )
      )
    ),
    
    
    mainPanel(
      width = 9,
      
      div(class = "status-line", textOutput("status_filtros")),
      
      tabsetPanel(
        
        # ==================================================
        # ABA 1 - VISAO GERAL DOS CAMPEOES
        # ==================================================
        
        tabPanel(
          "Visão geral",
          
          br(),
          
          div(class = "section-title", "Panorama histórico da NBA"),
          div(
            class = "section-description",
            "Indicadores gerais sobre os títulos conquistados ao longo da história da liga, dentro do período e das ligas selecionados."
          ),
          
          fluidRow(
            column(2, card_kpi("Títulos contabilizados", "kpi_total_titulos")),
            column(2, card_kpi("Franquias campeãs", "kpi_franquias_campeas")),
            column(3, card_kpi("Maior campeã", "kpi_maior_campea")),
            column(2, card_kpi("Temporada mais recente", "kpi_temporada_recente")),
            column(3, card_kpi("Finais disputadas", "kpi_finais_disputadas"))
          ),
          
          div(
            class = "chart-card",
            div(class = "chart-heading", "Ranking histórico de títulos por franquia"),
            plotlyOutput("grafico_ranking_titulos", height = "380px")
          ),
          
          div(
            class = "chart-card",
            div(class = "chart-heading", "Evolução dos títulos acumulados no período, por franquia"),
            plotlyOutput("grafico_evolucao_titulos", height = "380px")
          ),
          
          fluidRow(
            column(
              6,
              div(
                class = "chart-card",
                div(class = "chart-heading", "Franquias diferentes campeãs por década"),
                plotlyOutput("grafico_franquias_decada", height = "330px")
              )
            ),
            column(
              6,
              div(
                class = "chart-card",
                div(class = "chart-heading", "Distribuição das finais por número de jogos"),
                plotlyOutput("grafico_jogos_serie", height = "330px")
              )
            )
          ),
          
          div(
            class = "analysis-note",
            strong("Décadas com *: "),
            "são parciais (a liga começou no meio da década, o período filtrado cortou parte dela ou ela ainda está em andamento) e aparecem em cinza. Compare-as com cautela com décadas completas."
          )
        ),
        
        # ==================================================
        #  ABA 2 - AS FINAIS: VENCEDORES E DERROTADOS
        # ==================================================
        
        tabPanel(
          "As finais: vencedores e derrotados",
          
          br(),
          
          div(
            class = "section-title",
            "A história das decisões da NBA"
          ),
          
          div(
            class = "section-description",
            "Uma análise da presença histórica das franquias nas finais, "
            ,"comparando títulos, vice-campeonatos e eficiência nas decisões."
          ),
          
          fluidRow(
            column(3, card_kpi("Participações nas finais", "kpi_total_participacoes")),
            column(3, card_kpi("Franquias finalistas", "kpi_franquias_finalistas")),
            column(3, card_kpi("Maior vice-campeã", "kpi_maior_vice")),
            column(3, card_kpi("Maior aproveitamento", "kpi_melhor_aproveitamento"))
          ),
          
          div(
            class = "analysis-note",
            uiOutput("interpretacao_finais")
          ),
          
          # A - RANKING DE VICES
          
          div(
            class = "section-title",
            "01 | Ranking histórico de vice-campeonatos"
          ),
          
          div(
            class = "section-description",
            "Identificação das franquias que mais chegaram às finais "
            ,"sem conquistar o título, considerando sua continuidade histórica."
          ),
          
          div(
            class = "chart-card",
            div(
              class = "chart-heading",
              "Vice-campeonatos e total de participações nas finais"
            ),
            plotlyOutput("grafico_ranking_vices", height = "430px")
          ),
          
          hr(),
          
          # B - APROVEITAMENTO
          
          div(
            class = "section-title",
            "02 | Aproveitamento nas finais"
          ),
          
          div(
            class = "section-description",
            "Comparação entre títulos conquistados e derrotas nas finais. "
            ,"O aproveitamento considera a proporção de títulos sobre "
            ,"o total de decisões disputadas."
          ),
          
          fluidRow(
            column(
              4,
              selectInput(
                "min_finais_aproveitamento",
                "Mínimo de finais disputadas",
                choices = c(
                  "1 final" = 1,
                  "3 finais" = 3,
                  "5 finais" = 5,
                  "10 finais" = 10
                ),
                selected = 3
              )
            )
          ),
          
          div(
            class = "chart-card",
            div(
              class = "chart-heading",
              "Títulos e vice-campeonatos por franquia"
            ),
            plotlyOutput("grafico_aproveitamento", height = "470px")
          ),
          
          div(
            class = "chart-card",
            div(
              class = "chart-heading",
              "Eficiência histórica nas decisões"
            ),
            plotlyOutput("grafico_percentual_aproveitamento", height = "400px")
          ),
          
          hr(),
          
          # C - HISTORICO
          
          div(
            class = "section-title",
            "03 | Histórico dos vice-campeões"
          ),
          
          div(
            class = "section-description",
            "Explore a presença das franquias nas finais ao longo do tempo. "
            ,"Cada ponto representa uma participação como vice-campeã."
          ),
          
          fluidRow(
            column(
              6,
              selectizeInput(
                "franquias_timeline",
                "Franquias para visualizar",
                choices = NULL,
                multiple = TRUE,
                options = list(
                  placeholder = "Todas as franquias"
                )
              )
            ),
            column(
              6,
              selectInput(
                "periodo_timeline",
                "Agrupamento temporal",
                choices = c(
                  "Temporadas" = "ano",
                  "Décadas" = "decada"
                ),
                selected = "ano"
              )
            )
          ),
          
          div(
            class = "chart-card",
            div(
              class = "chart-heading",
              "Linha do tempo dos vice-campeonatos"
            ),
            plotlyOutput("grafico_timeline_vices", height = "470px")
          ),
          
          div(
            class = "chart-card",
            div(
              class = "chart-heading",
              "Frequência de vice-campeonatos por década"
            ),
            plotlyOutput("grafico_frequencia_vices", height = "390px")
          ),
          
          uiOutput("interpretacao_timeline"),
          
          div(
            class = "analysis-note",
            strong("Nota metodológica: "),
            "Cada franquia é identificada por sua entidade histórica. "
            ,"BAA e NBA são consideradas uma única linhagem. "
            ,"A ABA permanece excluída. Participações são contadas "
            ,"uma única vez por franquia e temporada."
          )
        ),
        
        # ==================================================
        # ABA 3 - DINASTIAS E DOMINIO
        # ==================================================
        
        tabPanel(
          "Dinastias e domínio",
          
          br(),
          
          div(class = "section-title", "Dinastias e domínio histórico"),
          div(
            class = "section-description",
            "Esta seção não repete o ranking geral de títulos: o foco aqui é identificar sequências de domínio, concentração de poder e equilíbrio competitivo ao longo do tempo."
          ),
          
          div(
            class = "chart-card",
            div(class = "chart-heading", "Maiores sequências de títulos consecutivos"),
            plotlyOutput("grafico_sequencias", height = "360px")
          ),
          
          div(
            class = "analysis-note",
            strong("Como interpretar: "),
            "cada barra é um período em que a MESMA franquia (agrupada por ", code("champion_entity"),
            ") venceu em temporadas seguidas, mesmo que tenha mudado de nome ou cidade. Sequências de 1 título não entram. ",
            "Se o período filtrado corta uma sequência, ela aparece truncada."
          ),
          
          div(
            class = "chart-card",
            div(class = "chart-heading", "Linha do tempo de domínio das principais franquias"),
            plotlyOutput("grafico_timeline_dominio", height = "380px")
          ),
          
          fluidRow(
            column(
              6,
              div(
                class = "chart-card",
                div(class = "chart-heading", "Concentração dos títulos por década (índice HHI)"),
                plotlyOutput("grafico_concentracao", height = "330px")
              )
            ),
            column(
              6,
              div(
                class = "chart-card",
                div(class = "chart-heading", "Participação das 3 maiores campeãs, por década"),
                plotlyOutput("grafico_top3_decada", height = "330px")
              )
            )
          ),
          
          div(
            class = "analysis-note",
            strong("Índice HHI: "),
            "soma dos quadrados da participação de cada franquia nos títulos da década. O mínimo possível é 1 dividido pelo número de títulos da década (ex.: 0,10 com 10 títulos todos de franquias diferentes) e o máximo é 1 (uma única franquia venceu tudo). Valores altos indicam domínio concentrado. ",
            "Quando uma década tem 3 franquias campeãs ou menos, a participação das 3 maiores é 100% por definição. Décadas com * são parciais."
          )
          
        ),
        
        
        # ==================================================
        # ABA 4 - FINALS MVP
        # ==================================================
        
        tabPanel(
          "Finals MVP",
          
          br(),
          
          div(class = "section-title", "Os protagonistas das finais"),
          div(
            class = "section-description",
            "O prêmio de Finals MVP existe desde 1969. Os indicadores e gráficos consideram apenas temporadas a partir dessa data."
          ),
          
          fluidRow(
            column(4, card_kpi("Mais Finals MVPs", "kpi_jogador_mais_mvp")),
            column(4, card_kpi("Vencedores diferentes", "kpi_vencedores_diferentes")),
            column(4, card_kpi("Médias nas finais (PTS / REB / AST)", "kpi_medias_finais"))
          ),
          
          hr(),
          
          fluidRow(
            column(
              3,
              selectizeInput("jogador_mvp", "Jogador",
                             choices = choices_jogadores, selected = "")
            ),
            column(
              3,
              selectizeInput("equipe_mvp", "Equipe",
                             choices = choices_equipes, selected = "")
            ),
            column(
              3,
              sliderInput(
                "periodo_mvp", "Período dos Finals MVP",
                min = min(mvp_df$year, na.rm = TRUE),
                max = max(mvp_df$year, na.rm = TRUE),
                value = range(mvp_df$year, na.rm = TRUE),
                sep = ""
              )
            ),
            column(
              3,
              selectInput(
                "metrica_mvp", "Métrica analisada",
                choices = c("Pontos por jogo"       = "points_per_game",
                            "Rebotes por jogo"      = "rebounds_per_game",
                            "Assistências por jogo" = "assists_per_game")
              )
            )
          ),
          
          div(
            class = "chart-card",
            div(class = "chart-heading", "Ranking de jogadores com mais Finals MVPs"),
            plotlyOutput("grafico_ranking_mvp", height = "340px")
          ),
          
          div(
            class = "chart-card",
            uiOutput("titulo_medias_mvp"),
            plotlyOutput("grafico_medias_decada_mvp", height = "360px")
          ),
          
          fluidRow(
            column(
              7,
              div(
                class = "chart-card",
                uiOutput("titulo_comparacao_mvp"),
                plotlyOutput("grafico_comparacao_vencedores", height = "360px")
              )
            ),
            column(
              5,
              div(
                class = "chart-card",
                div(class = "chart-heading", "Pontos x outra estatística"),
                radioButtons(
                  "eixo_dispersao_mvp", NULL,
                  choices = c("Pontos x Rebotes" = "rebounds_per_game",
                              "Pontos x Assistências" = "assists_per_game"),
                  inline = TRUE
                ),
                plotlyOutput("grafico_dispersao_mvp", height = "300px")
              )
            )
          ),
          
          div(
            class = "analysis-note",
            "As médias são calculadas sobre as séries de Finals MVP (uma linha por temporada) e não sobre todos os jogos da carreira. Décadas com * são parciais."
          )
        ),
        
        
        # ==================================================
        # ABA 5 - EXPLORADOR DE TEMPORADAS
        # ==================================================
        
        tabPanel(
          "Explorador de temporadas",
          
          br(),
          
          div(class = "section-title", "Explore uma temporada"),
          div(
            class = "section-description",
            "Selecione uma temporada para ver o campeão, o vice, o resultado da série e o Finals MVP daquele ano."
          ),
          
          selectInput(
            "temporada_explorador",
            "Temporada",
            choices = NULL
          ),
          
          uiOutput("painel_temporada"),
          
          div(
            class = "chart-card",
            div(class = "chart-heading", "Histórico de títulos da franquia campeã (até a temporada selecionada)"),
            plotlyOutput("grafico_historico_franquia", height = "300px")
          ),
          
          uiOutput("lista_titulos_franquia")
        )
      ),
      
      div(class = "footer-note", "Painel histórico da NBA | Finais, dinastias e Finals MVP")
    )
  )
)


# 5. SERVIDOR
# ============================================================

server <- function(input, output, session) {
  
  # --------------------------------------------------------
  # REATIVOS COMUNS (valem para todas as abas)
  # --------------------------------------------------------
  
  # Quantidade de franquias nos rankings, protegida contra valores invalidos
  top_n <- reactive({
    n <- suppressWarnings(as.integer(input$top_n))
    if (length(n) == 0 || is.na(n)) 8L else max(3L, min(15L, n))
  })
  
  # BASE PRINCIPAL: aplica periodo. Todos os graficos
  # de campeoes e o explorador partem daqui.
  campeoes_base <- reactive({
    req(input$periodo)
    
    campeoes_df %>%
      filter(
        year >= input$periodo[1],
        year <= input$periodo[2],
        liga_grupo == "NBA"
      )
  })
  # --------------------------------------------------------
  # PARTICIPACOES NAS FINAIS
  # --------------------------------------------------------
  
  participacoes_base <- reactive({
    
    req(input$periodo)
    
    participacoes_finais_df %>%
      filter(
        year >= input$periodo[1],
        year <= input$periodo[2],
        liga_grupo == "NBA"
      )
  })
  
  # Resumo historico por franquia.
  
  resumo_finais <- reactive({
    
    participacoes_base() %>%
      group_by(entidade, nome_exibicao) %>%
      summarise(
        finais = n(),
        titulos = sum(resultado == "Campeã"),
        vices = sum(resultado == "Vice-campeã"),
        aproveitamento = 100 * titulos / finais,
        .groups = "drop"
      ) %>%
      arrange(desc(vices), desc(finais))
  })
  
  # Resumo exclusivo dos vice-campeonatos.
  
  resumo_vices <- reactive({
    
    participacoes_base() %>%
      filter(resultado == "Vice-campeã") %>%
      count(entidade, nome_exibicao, name = "vices") %>%
      left_join(
        resumo_finais() %>%
          select(entidade, finais, titulos, aproveitamento),
        by = "entidade"
      ) %>%
      arrange(desc(vices), desc(finais))
  })
  
  # Ranking de titulos: contamos LINHAS (1 linha = 1 titulo) por franquia
  ranking_franquias <- reactive({
    campeoes_base() %>%
      count(champion_entity, name = "titulos") %>%
      left_join(nomes_franquias, by = "champion_entity") %>%
      arrange(desc(titulos), nome_exibicao)
  })
  
  # Intervalo de anos realmente coberto (para decidir quais decadas sao completas)
  faixa_campeoes <- reactive({
    list(ini = max(input$periodo[1], min(campeoes_df$year)),
         fim = min(input$periodo[2], max(campeoes_df$year)))
  })
  
  # Resumo por decada: franquias, HHI e participacao das 3 maiores
  resumo_decadas <- reactive({
    base <- campeoes_base()
    validate(need(nrow(base) > 0, msg_sem_dados))
    
    resumo <- base %>%
      count(Decada, champion_entity, name = "titulos") %>%
      group_by(Decada) %>%
      summarise(
        total_titulos = sum(titulos),
        franquias     = n(),
        # HHI = soma dos quadrados das participacoes
        HHI           = sum((titulos / total_titulos)^2),
        # participacao das 3 maiores = titulos das 3 primeiras / total
        top3          = sum(head(sort(titulos, decreasing = TRUE), 3)) / total_titulos,
        .groups = "drop"
      )
    
    f <- faixa_campeoes()
    out <- marcar_decadas(resumo, f$ini, f$fim, input$mostrar_parciais)
    validate(need(nrow(out) > 0, "Nenhuma década completa no período selecionado. Marque 'Mostrar décadas incompletas'."))
    out
  })
  
  output$status_filtros <- renderText({
    paste0(
      "Período: ", input$periodo[1], "–", input$periodo[2],
      " | Linhagem: NBA + BAA (ABA excluída)",
      " | Títulos no recorte: ", nrow(campeoes_base())
    )
  })
  
  
  # --------------------------------------------------------
  # ABA 1 - KPIs
  # --------------------------------------------------------
  
  # Total de títulos
  output$kpi_total_titulos <- renderText({
    nrow(campeoes_base())
  })
  
  # Número de franquias campeãs
  output$kpi_franquias_campeas <- renderText({
    d <- campeoes_base()
    
    d %>%
      filter(
        !is.na(champion_entity),
        trimws(champion_entity) != ""
      ) %>%
      summarise(total = n_distinct(champion_entity)) %>%
      pull(total)
  })
  
  # Maior campeã
  output$kpi_maior_campea <- renderText({
    r <- ranking_franquias()
    
    validate(need(nrow(r) > 0, "-"))
    
    lideres <- r %>%
      filter(titulos == max(titulos)) %>%
      pull(nome_exibicao)
    
    texto_lideres(lideres, max(r$titulos))
  })
  
  # Participações de franquias nas finais: campeão + vice em cada temporada,
  # contando apenas os registros efetivamente disponíveis na base.
  output$kpi_finais_disputadas <- renderText({
    nrow(participacoes_base())
  })
  
  # Temporada mais recente
  output$kpi_temporada_recente <- renderText({
    d <- campeoes_base()
    
    validate(need(nrow(d) > 0, "-"))
    
    d %>%
      filter(year == max(year, na.rm = TRUE)) %>%
      pull(season) %>%
      unique() %>%
      paste(collapse = " / ")
  })
  
  # --------------------------------------------------------
  # ABA 1 - GRAFICOS
  # --------------------------------------------------------
  
  output$grafico_ranking_titulos <- renderPlotly({
    
    dados <- ranking_franquias() %>%
      slice_head(n = top_n()) %>%
      arrange(titulos, desc(nome_exibicao))
    
    validate(need(nrow(dados) > 0, msg_sem_dados))
    
    dados$nome_exibicao <- factor(dados$nome_exibicao, levels = dados$nome_exibicao)
    
    # Gradiente baseado nos valores únicos de títulos (mesmo valor = mesma cor)
    niveis_titulos <- sort(unique(dados$titulos))
    paleta_por_valor <- colorRampPalette(c("#FFEDD5", "#FB923C", "#C2410C"))(length(niveis_titulos))
    cores_titulos <- paleta_por_valor[match(dados$titulos, niveis_titulos)]
    
    plot_ly(
      data = dados,
      x = ~titulos,
      y = ~nome_exibicao,
      type = "bar",
      orientation = "h",
      marker = list(color = cores_titulos),
      text = ~titulos,
      textposition = "outside",
      cliponaxis = FALSE,
      hovertemplate = "%{y}<br>Títulos: %{x}<extra></extra>"
    ) %>%
      layout_padrao("Títulos", "", legenda = FALSE, yaxis = list(automargin = TRUE, showgrid = FALSE))
  })
  # Titulos ACUMULADOS ano a ano (linha em degraus), a partir do inicio do periodo
  output$grafico_evolucao_titulos <- renderPlotly({
    
    base <- campeoes_base()
    validate(need(nrow(base) > 0, msg_sem_dados))
    
    rk <- ranking_franquias() %>% slice_head(n = top_n())
    
    dados <- expand_grid(
      year = seq(min(base$year), max(base$year)),
      champion_entity = rk$champion_entity
    ) %>%
      left_join(count(base, year, champion_entity, name = "n"),
                by = c("year", "champion_entity")) %>%
      mutate(n = coalesce(n, 0L)) %>%
      group_by(champion_entity) %>%
      arrange(year, .by_group = TRUE) %>%
      mutate(titulos_acumulados = cumsum(n)) %>%
      ungroup() %>%
      left_join(nomes_franquias, by = "champion_entity")
    
    dados$nome_exibicao <- factor(dados$nome_exibicao, levels = rk$nome_exibicao)
    
    plot_ly(
      data = dados,
      x = ~year,
      y = ~titulos_acumulados,
      color = ~nome_exibicao,
      colors = paleta_sequencial(nrow(rk)),
      type = "scatter",
      mode = "lines",
      line = list(width = 2.5, shape = "hv"),
      hovertemplate = "%{fullData.name}<br>Ano: %{x}<br>Títulos acumulados: %{y}<extra></extra>"
    ) %>%
      layout_padrao("Ano", "Títulos acumulados no período")
  })
  
  output$grafico_franquias_decada <- renderPlotly({
    
    dados <- resumo_decadas()
    
    plot_ly(
      data = dados,
      x = ~rotulo,
      y = ~franquias,
      type = "bar",
      marker = list(color = ~cor),
      text = ~franquias,
      textposition = "outside",
      cliponaxis = FALSE,
      hoverinfo = "text",
      hovertext = ~paste0(rotulo, "<br>Franquias campeãs: ", franquias,
                          "<br>Títulos na década: ", total_titulos)
    ) %>%
      layout_padrao("Década", "Franquias diferentes", legenda = FALSE,
                    xaxis = list(type = "category"), yaxis = list(rangemode = "tozero"))
  })
  
  # Distribuicao de jogos: os niveis vem dos DADOS (nao fixamos 4:7)
  output$grafico_jogos_serie <- renderPlotly({
    
    d <- campeoes_base() %>% filter(!is.na(jogos_serie))
    validate(need(nrow(d) > 0, msg_sem_dados))
    
    niveis <- seq(min(d$jogos_serie), max(d$jogos_serie))
    
    dados <- tibble(jogos_serie = niveis) %>%
      left_join(count(d, jogos_serie, name = "quantidade"), by = "jogos_serie") %>%
      mutate(
        quantidade = coalesce(quantidade, 0L),
        pct        = quantidade / sum(quantidade),
        jogos_serie = factor(jogos_serie, levels = niveis)
      )
    
    plot_ly(
      data = dados,
      x = ~jogos_serie,
      y = ~quantidade,
      type = "bar",
      marker = list(color = "#EA580C"), # laranja queimado (mais encorpado)
      text = ~paste0(quantidade, " (", round(pct * 100), "%)"),
      textposition = "outside",
      cliponaxis = FALSE,
      hovertemplate = "Série de %{x} jogos<br>Finais: %{y}<extra></extra>"
    ) %>%
      layout_padrao("Jogos na série", "Número de finais", legenda = FALSE,
                    xaxis = list(type = "category"), yaxis = list(rangemode = "tozero"))
  })
  
  
  
  # --------------------------------------------------------
  # NOVA ABA - AS FINAIS: VENCEDORES E DERROTADOS
  # --------------------------------------------------------
  
  # KPI: total de participações (não número de temporadas).
  output$kpi_total_participacoes <- renderText({
    nrow(participacoes_base())
  })
  
  output$kpi_franquias_finalistas <- renderText({
    d <- participacoes_base()
    if (nrow(d) == 0) return("0")
    d %>% summarise(n = n_distinct(entidade)) %>% pull(n)
  })
  
  output$kpi_maior_vice <- renderText({
    r <- resumo_vices()
    validate(need(nrow(r) > 0, "-"))
    lideres <- r %>% filter(vices == max(vices)) %>% pull(nome_exibicao)
    texto_lideres(lideres, max(r$vices))
  })
  
  output$kpi_melhor_aproveitamento <- renderText({
    r <- resumo_finais()
    minimo <- suppressWarnings(as.integer(input$min_finais_aproveitamento))
    if (length(minimo) == 0 || is.na(minimo)) minimo <- 3L
    r <- r %>% filter(finais >= minimo)
    validate(need(nrow(r) > 0, "-"))
    melhor <- max(r$aproveitamento, na.rm = TRUE)
    lideres <- r %>% filter(abs(aproveitamento - melhor) < 1e-9) %>% pull(nome_exibicao)
    paste0(texto_lideres(lideres, round(melhor, 1)), "%")
  })
  
  output$interpretacao_finais <- renderUI({
    d <- participacoes_base()
    r <- resumo_finais()
    rv <- resumo_vices()
    
    if (nrow(d) == 0 || nrow(r) == 0) {
      return(div("Não há participações nas finais para o período selecionado."))
    }
    
    maior_vice_txt <- if (nrow(rv) > 0) {
      topo <- rv %>% filter(vices == max(vices)) %>% pull(nome_exibicao)
      paste0(paste(topo, collapse = " / "), " lidera em vice-campeonatos, com ",
             max(rv$vices), ".")
    } else {
      "Não há vice-campeonatos identificados na base para este recorte."
    }
    
    minimo <- suppressWarnings(as.integer(input$min_finais_aproveitamento))
    if (length(minimo) == 0 || is.na(minimo)) minimo <- 3L
    elegiveis <- r %>% filter(finais >= minimo)
    eficiencia_txt <- if (nrow(elegiveis) > 0) {
      melhor <- max(elegiveis$aproveitamento, na.rm = TRUE)
      nomes <- elegiveis %>%
        filter(abs(aproveitamento - melhor) < 1e-9) %>%
        pull(nome_exibicao)
      paste0("Entre as franquias com pelo menos ", minimo,
             " finais, maior aproveitamento: ", paste(nomes, collapse = " / "),
             " (", sprintf("%.1f", melhor), "%).")
    } else {
      paste0("Nenhuma franquia atingiu o mínimo de ", minimo, " finais.")
    }
    
    temporadas_sem_vice <- participacoes_base() %>%
      filter(resultado == "Campeã") %>%
      distinct(year, liga_grupo) %>%
      anti_join(
        participacoes_base() %>%
          filter(resultado == "Vice-campeã") %>%
          distinct(year, liga_grupo),
        by = c("year", "liga_grupo")
      ) %>%
      nrow()
    
    cobertura_txt <- if (temporadas_sem_vice > 0) {
      paste0(" Atenção: ", temporadas_sem_vice,
             " temporada(s) do recorte não têm vice-campeão identificado; ",
             "essas participações não foram estimadas.")
    } else {
      ""
    }
    
    div(
      strong("Leitura do recorte: "),
      paste0("foram contabilizadas ", nrow(d),
             " participações de franquias nas finais, distribuídas entre ",
             n_distinct(d$entidade), " franquias. "),
      maior_vice_txt, " ", eficiencia_txt, cobertura_txt
    )
  })
  
  output$grafico_ranking_vices <- renderPlotly({
    dados <- resumo_vices() %>%
      slice_head(n = top_n()) %>%
      arrange(vices, desc(nome_exibicao))
    
    validate(need(nrow(dados) > 0, msg_sem_dados))
    dados$nome_exibicao <- factor(dados$nome_exibicao, levels = dados$nome_exibicao)
    
    # Gradiente azul por valor único de vice-campeonatos: maior = escuro, menor = claro
    niveis_vices <- sort(unique(dados$vices), decreasing = TRUE)
    paleta_vices <- colorRampPalette(c("#1E3A8A", "#3B82F6", "#BFDBFE"))(length(niveis_vices))
    cores_vices <- paleta_vices[match(dados$vices, niveis_vices)]
    
    plot_ly(
      data = dados,
      x = ~vices,
      y = ~nome_exibicao,
      type = "bar",
      orientation = "h",
      marker = list(color = cores_vices),
      text = ~paste0(vices, " vice(s) · ", finais, " final(is)"),
      textposition = "outside",
      cliponaxis = FALSE,
      customdata = ~finais,
      hovertemplate = paste0(
        "%{y}<br>Vice-campeonatos: %{x}",
        "<br>Finais disputadas: %{customdata}<extra></extra>"
      )
    ) %>%
      layout_padrao(
        "Vice-campeonatos", "", legenda = FALSE,
        yaxis = list(automargin = TRUE, showgrid = FALSE)
      )
  })
  output$grafico_aproveitamento <- renderPlotly({
    minimo <- suppressWarnings(as.integer(input$min_finais_aproveitamento))
    if (length(minimo) == 0 || is.na(minimo)) minimo <- 3L
    
    dados <- resumo_finais() %>%
      filter(finais >= minimo) %>%
      arrange(desc(finais), nome_exibicao) %>%
      slice_head(n = top_n()) %>%
      select(nome_exibicao, titulos, vices) %>%
      pivot_longer(
        cols = c(titulos, vices),
        names_to = "resultado",
        values_to = "quantidade"
      ) %>%
      mutate(
        resultado = recode(resultado,
                           titulos = "Títulos",
                           vices = "Vice-campeonatos")
      )
    
    validate(need(nrow(dados) > 0, msg_sem_dados))
    
    ordem <- resumo_finais() %>%
      filter(finais >= minimo) %>%
      arrange(finais) %>%
      pull(nome_exibicao)
    dados$nome_exibicao <- factor(dados$nome_exibicao, levels = ordem)
    
    plot_ly(
      data = dados,
      x = ~nome_exibicao,
      y = ~quantidade,
      color = ~resultado,
      colors = c("Títulos" = laranja, "Vice-campeonatos" = azul),
      type = "bar",
      hovertemplate = "%{x}<br>%{fullData.name}: %{y}<extra></extra>"
    ) %>%
      layout(
        barmode = "group",
        paper_bgcolor = "white",
        plot_bgcolor = "white",
        font = list(family = "Arial", color = "#526174", size = 12),
        margin = list(l = 55, r = 25, t = 35, b = 115),
        legend = list(orientation = "h", x = 0, y = -0.32),
        xaxis = list(title = "", showgrid = FALSE, tickangle = -35,
                     linecolor = "#E3E8EF"),
        yaxis = list(title = "Participações", showgrid = TRUE,
                     gridcolor = "#EDF0F4", rangemode = "tozero")
      ) %>%
      config(displaylogo = FALSE)
  })
  
  output$grafico_percentual_aproveitamento <- renderPlotly({
    minimo <- suppressWarnings(as.integer(input$min_finais_aproveitamento))
    if (length(minimo) == 0 || is.na(minimo)) minimo <- 3L
    
    dados <- resumo_finais() %>%
      filter(finais >= minimo) %>%
      arrange(desc(aproveitamento), desc(finais)) %>%
      slice_head(n = top_n()) %>%
      arrange(aproveitamento, nome_exibicao)
    
    validate(need(nrow(dados) > 0, msg_sem_dados))
    dados$nome_exibicao <- factor(dados$nome_exibicao, levels = dados$nome_exibicao)
    
    grad_laranja_desc <- colorRampPalette(c("#C2410C", "#F97316", "#FFEDD5"))(nrow(dados))
    cores_aproveitamento <- rev(grad_laranja_desc)
    
    plot_ly(
      data = dados,
      x = ~aproveitamento,
      y = ~nome_exibicao,
      type = "bar",
      orientation = "h",
      marker = list(color = cores_aproveitamento),
      text = ~paste0(sprintf("%.1f", aproveitamento), "% · ",
                     titulos, "/", finais),
      textposition = "outside",
      cliponaxis = FALSE,
      hovertemplate = paste0(
        "%{y}<br>Aproveitamento: %{x:.1f}%",
        "<br>Títulos: %{customdata[0]}",
        "<br>Finais disputadas: %{customdata[1]}<extra></extra>"
      ),
      customdata = cbind(dados$titulos, dados$finais)
    ) %>%
      layout_padrao(
        "Aproveitamento (%)", "", legenda = FALSE,
        xaxis = list(range = c(0, 110), ticksuffix = "%"),
        yaxis = list(automargin = TRUE, showgrid = FALSE)
      )
  })
  
  # Atualiza as opções do seletor com as franquias que foram vice no recorte.
  observe({
    d <- participacoes_base() %>%
      filter(resultado == "Vice-campeã") %>%
      distinct(entidade, nome_exibicao) %>%
      arrange(nome_exibicao)
    
    escolhas <- setNames(d$entidade, d$nome_exibicao)
    selecionadas <- isolate(input$franquias_timeline)
    selecionadas <- intersect(selecionadas, d$entidade)
    
    updateSelectizeInput(
      session, "franquias_timeline",
      choices = escolhas,
      selected = selecionadas,
      server = TRUE
    )
  })
  
  vices_timeline <- reactive({
    d <- participacoes_base() %>%
      filter(resultado == "Vice-campeã")
    
    selecionadas <- input$franquias_timeline
    if (!is.null(selecionadas) && length(selecionadas) > 0) {
      d <- d %>% filter(entidade %in% selecionadas)
    }
    d
  })
  
  output$grafico_timeline_vices <- renderPlotly({
    dados <- vices_timeline()
    validate(need(nrow(dados) > 0, msg_sem_dados))
    
    if (identical(input$periodo_timeline, "decada")) {
      dados <- dados %>%
        count(Decada, entidade, nome_exibicao, name = "vices")
      
      f <- faixa_campeoes()
      dados <- marcar_decadas(dados, f$ini, f$fim, input$mostrar_parciais)
      validate(need(nrow(dados) > 0,
                    "Não há décadas completas no recorte. Ative a exibição de décadas incompletas."))
      
      ordem <- dados %>%
        group_by(nome_exibicao) %>%
        summarise(total = sum(vices), .groups = "drop") %>%
        arrange(total) %>%
        pull(nome_exibicao)
      dados$nome_exibicao <- factor(dados$nome_exibicao, levels = ordem)
      
      plot_ly(
        data = dados,
        x = ~rotulo,
        y = ~nome_exibicao,
        size = ~vices,
        color = ~nome_exibicao,
        type = "scatter",
        mode = "markers",
        sizes = c(8, 24),
        marker = list(opacity = 0.82, line = list(color = navy, width = 0.7)),
        text = ~paste0(nome_exibicao, "<br>", rotulo,
                       "<br>Vice-campeonatos na década: ", vices),
        hovertemplate = "%{text}<extra></extra>"
      ) %>%
        layout_padrao(
          "Década", "", legenda = TRUE,
          xaxis = list(type = "category"),
          yaxis = list(automargin = TRUE, showgrid = TRUE)
        )
    } else {
      dados <- dados %>%
        count(year, entidade, nome_exibicao, name = "vices") %>%
        arrange(year)
      
      ordem <- dados %>%
        group_by(nome_exibicao) %>%
        summarise(total = sum(vices), .groups = "drop") %>%
        arrange(total) %>%
        pull(nome_exibicao)
      dados$nome_exibicao <- factor(dados$nome_exibicao, levels = ordem)
      
      plot_ly(
        data = dados,
        x = ~year,
        y = ~nome_exibicao,
        color = ~nome_exibicao,
        type = "scatter",
        mode = "markers",
        marker = list(size = 10, opacity = 0.85,
                      line = list(color = navy, width = 0.7)),
        text = ~paste0(nome_exibicao, "<br>Temporada: ", year,
                       "<br>Vice-campeonatos: ", vices),
        hovertemplate = "%{text}<extra></extra>"
      ) %>%
        layout_padrao(
          "Ano", "", legenda = TRUE,
          xaxis = list(dtick = 2),
          yaxis = list(automargin = TRUE, showgrid = TRUE)
        )
    }
  })
  
  output$grafico_frequencia_vices <- renderPlotly({
    dados <- vices_timeline()
    validate(need(nrow(dados) > 0, msg_sem_dados))
    
    dados <- dados %>%
      count(Decada, entidade, nome_exibicao, name = "vices")
    
    f <- faixa_campeoes()
    dados <- marcar_decadas(dados, f$ini, f$fim, input$mostrar_parciais)
    validate(need(nrow(dados) > 0,
                  "Não há décadas completas no recorte. Ative a exibição de décadas incompletas."))
    
    plot_ly(
      data = dados,
      x = ~rotulo,
      y = ~vices,
      color = ~nome_exibicao,
      type = "bar",
      hovertemplate = "%{fullData.name}<br>%{x}<br>Vice-campeonatos: %{y}<extra></extra>"
    ) %>%
      layout(
        barmode = "stack",
        paper_bgcolor = "white",
        plot_bgcolor = "white",
        font = list(family = "Arial", color = "#526174", size = 12),
        margin = list(l = 55, r = 25, t = 35, b = 70),
        legend = list(orientation = "h", x = 0, y = -0.3),
        xaxis = list(title = "Década", type = "category",
                     showgrid = FALSE, linecolor = "#E3E8EF"),
        yaxis = list(title = "Vice-campeonatos", showgrid = TRUE,
                     gridcolor = "#EDF0F4", rangemode = "tozero")
      ) %>%
      config(displaylogo = FALSE)
  })
  
  output$interpretacao_timeline <- renderUI({
    dados <- vices_timeline()
    if (nrow(dados) == 0) {
      return(div(class = "analysis-note",
                 "Selecione uma ou mais franquias com vice-campeonatos no período."))
    }
    
    lider <- dados %>%
      count(nome_exibicao, sort = TRUE) %>%
      slice_head(n = 1)
    
    decada_lider <- dados %>%
      count(Decada, sort = TRUE) %>%
      slice_head(n = 1)
    
    div(
      class = "analysis-note",
      strong("Leitura histórica: "),
      paste0(lider$nome_exibicao, " concentra o maior número de vice-campeonatos ",
             "entre as franquias exibidas (", lider$n, "). "),
      paste0("A década com maior frequência no recorte é ", decada_lider$Decada,
             " (", decada_lider$n, " vice-campeonatos).")
    )
  })
  
  
  # --------------------------------------------------------
  # ABA 2 - DINASTIAS E DOMINIO
  # --------------------------------------------------------
  
  # Sequencias calculadas SEPARADAMENTE por franquia (champion_entity):
  # dentro de cada franquia, uma nova sequencia comeca quando o ano nao
  # e o seguinte ao titulo anterior.
  sequencias_titulos <- reactive({
    
    base <- campeoes_base()
    validate(need(nrow(base) > 0, msg_sem_dados))
    
    base %>%
      arrange(champion_entity, year) %>%
      group_by(champion_entity) %>%
      mutate(
        nova_seq = is.na(lag(year)) | (year - lag(year)) != 1,
        id_seq   = cumsum(nova_seq)
      ) %>%
      group_by(champion_entity, id_seq) %>%
      summarise(inicio = min(year), fim = max(year), duracao = n(), .groups = "drop") %>%
      filter(duracao >= 2) %>%
      left_join(nomes_franquias, by = "champion_entity") %>%
      mutate(rotulo = paste0(nome_exibicao, " (", inicio, "-", fim, ")")) %>%
      arrange(desc(duracao), inicio)
  })
  
  output$grafico_sequencias <- renderPlotly({
    
    dados <- sequencias_titulos() %>%
      slice_head(n = 12) %>%
      arrange(duracao, desc(inicio))
    
    validate(need(nrow(dados) > 0,
                  "Nenhuma sequência de 2 ou mais títulos consecutivos no período selecionado."))
    
    dados$rotulo <- factor(dados$rotulo, levels = dados$rotulo)
    
    plot_ly(
      data = dados,
      x = ~duracao,
      y = ~rotulo,
      type = "bar",
      orientation = "h",
      marker = list(color = rev(paleta_sequencial(nrow(dados)))),
      text = ~paste0(duracao, " títulos seguidos"),
      textposition = "outside",
      cliponaxis = FALSE,
      hovertemplate = "%{y}<br>Títulos seguidos: %{x}<extra></extra>"
    ) %>%
      layout_padrao("Títulos consecutivos", "", legenda = FALSE,
                    yaxis = list(automargin = TRUE, showgrid = FALSE))
  })
  
  output$grafico_timeline_dominio <- renderPlotly({
    
    rk <- ranking_franquias() %>% slice_head(n = top_n())
    
    dados <- campeoes_base() %>%
      filter(champion_entity %in% rk$champion_entity) %>%
      left_join(nomes_franquias, by = "champion_entity")
    
    validate(need(nrow(dados) > 0, msg_sem_dados))
    
    # a franquia com mais titulos fica no topo
    dados$nome_exibicao <- factor(dados$nome_exibicao, levels = rev(rk$nome_exibicao))
    varias_ligas <- n_distinct(dados$liga_grupo) > 1
    
    plot_ly(
      data = dados,
      x = ~year,
      y = ~nome_exibicao,
      color = ~liga_grupo,
      colors = c("NBA" = laranja, "ABA" = azul),
      type = "scatter",
      mode = "markers",
      marker = list(size = 11, line = list(color = navy, width = 1)),
      text = ~paste0(season, " (", liga_exib, ")"),
      hovertemplate = "%{y}<br>Temporada: %{text}<extra></extra>"
    ) %>%
      layout_padrao("Ano", "", legenda = varias_ligas,
                    yaxis = list(automargin = TRUE, showgrid = TRUE))
  })
  
  output$grafico_concentracao <- renderPlotly({
    
    dados <- resumo_decadas()
    
    plot_ly(
      data = dados,
      x = ~rotulo,
      y = ~HHI,
      type = "scatter",
      mode = "lines+markers",
      line = list(width = 3, color = navy),
      marker = list(size = 9, color = ~cor, line = list(color = navy, width = 1)),
      hoverinfo = "text",
      text = ~paste0(rotulo, "<br>HHI: ", sprintf("%.3f", HHI),
                     "<br>Títulos na década: ", total_titulos,
                     "<br>Franquias: ", franquias)
    ) %>%
      layout_padrao("Década", "Índice HHI", legenda = FALSE,
                    xaxis = list(type = "category"), yaxis = list(range = c(0, 1)))
  })
  
  output$grafico_top3_decada <- renderPlotly({
    
    dados <- resumo_decadas()
    
    plot_ly(
      data = dados,
      x = ~rotulo,
      y = ~top3 * 100,
      type = "bar",
      marker = list(color = ~cor),
      hoverinfo = "text",
      text = ~paste0(rotulo, "<br>3 maiores concentram: ", round(top3 * 100), "%",
                     "<br>Franquias campeãs na década: ", franquias)
    ) %>%
      layout_padrao("Década", "% dos títulos", legenda = FALSE,
                    xaxis = list(type = "category"),
                    yaxis = list(ticksuffix = "%", range = c(0, 100)))
  })
  
 
  # --------------------------------------------------------
  # ABA 3 - FINALS MVP
  # --------------------------------------------------------
  
  # Cadeia de filtros (cada etapa parte da anterior):
  #  mvp_global              -> periodo e ABA da sidebar
  #  mvp_sem_filtro_jogador  -> + periodo local e equipe
  #  mvp_base                -> + jogador
  
  mvp_global <- reactive({
    req(input$periodo)
    
    mvp_df %>%
      filter(
        year >= input$periodo[1],
        year <= input$periodo[2],
        liga_grupo == "NBA"
      )
  })
  
  # Mantem o slider local dentro do que existe de fato apos o filtro global
  observeEvent(input$periodo, {
    d <- mvp_global()
    if (nrow(d) > 0) {
      rng <- range(d$year)
      updateSliderInput(session, "periodo_mvp", min = rng[1], max = rng[2], value = rng)
    }
  })
  
  equipe_sel <- reactive({
    e <- input$equipe_mvp
    if (is.null(e) || length(e) == 0 || is.na(e) || e == "") NULL else e
  })
  
  jogador_sel <- reactive({
    j <- input$jogador_mvp
    if (is.null(j) || length(j) == 0 || is.na(j) || j == "") NULL else j
  })
  
  mvp_sem_filtro_jogador <- reactive({
    req(input$periodo_mvp)
    d <- mvp_global() %>%
      filter(year >= input$periodo_mvp[1], year <= input$periodo_mvp[2])
    if (!is.null(equipe_sel())) d <- d %>% filter(team == equipe_sel())
    d
  })
  
  mvp_base <- reactive({
    d <- mvp_sem_filtro_jogador()
    if (!is.null(jogador_sel())) d <- d %>% filter(player_entity == jogador_sel())
    d
  })
  
  metrica <- reactive({
    req(input$metrica_mvp)
    input$metrica_mvp
  })
  
  output$kpi_jogador_mais_mvp <- renderText({
    r <- mvp_sem_filtro_jogador() %>% count(player_entity, nome_jogador, name = "n")
    validate(need(nrow(r) > 0, "-"))
    lideres <- r %>% filter(n == max(n)) %>% pull(nome_jogador)
    texto_lideres(lideres, max(r$n))
  })
  
  output$kpi_vencedores_diferentes <- renderText({
    n_distinct(mvp_sem_filtro_jogador()$player_entity)
  })
  
  output$kpi_medias_finais <- renderText({
    d <- mvp_base()
    validate(need(nrow(d) > 0, "-"))
    paste(
      fmt1(mean(d$points_per_game, na.rm = TRUE)),
      fmt1(mean(d$rebounds_per_game, na.rm = TRUE)),
      fmt1(mean(d$assists_per_game, na.rm = TRUE)),
      sep = " / "
    )
  })
  
  output$grafico_ranking_mvp <- renderPlotly({
    
    dados <- mvp_sem_filtro_jogador() %>%
      count(player_entity, nome_jogador, name = "titulos") %>%
      arrange(desc(titulos), nome_jogador) %>%
      slice_head(n = 10) %>%
      arrange(titulos, desc(nome_jogador))
    
    validate(need(nrow(dados) > 0, msg_sem_dados))
    
    dados$nome_jogador <- factor(dados$nome_jogador, levels = dados$nome_jogador)
    
    plot_ly(
      data = dados,
      x = ~titulos,
      y = ~nome_jogador,
      type = "bar",
      orientation = "h",
      marker = list(color = rev(paleta_sequencial(nrow(dados)))),
      text = ~titulos,
      textposition = "outside",
      cliponaxis = FALSE,
      hovertemplate = "%{y}<br>Finals MVPs: %{x}<extra></extra>"
    ) %>%
      layout_padrao("Finals MVPs", "", legenda = FALSE,
                    yaxis = list(automargin = TRUE, showgrid = FALSE))
  })
  
  # Titulo dinamico do grafico de evolucao
  output$titulo_medias_mvp <- renderUI({
    met <- rotulo_metrica(metrica())
    txt <- if (!is.null(jogador_sel())) {
      nome <- nomes_jogadores$nome_jogador[match(jogador_sel(), nomes_jogadores$player_entity)]
      paste0(met, " nas finais - trajetória de ", nome)
    } else {
      paste0(met, " dos Finals MVPs - média por década")
    }
    div(class = "chart-heading", txt)
  })
  
  output$grafico_medias_decada_mvp <- renderPlotly({
    
    met <- metrica()
    rot <- rotulo_metrica(met)
    
    if (!is.null(jogador_sel())) {
      
      # Trajetoria individual: uma metrica, temporada a temporada
      dados <- mvp_base() %>%
        mutate(valor = .data[[met]]) %>%
        filter(is.finite(valor)) %>%
        arrange(year)
      
      validate(need(nrow(dados) > 0, "Sem dados dessa métrica para esse jogador nos filtros selecionados."))
      
      plot_ly(
        data = dados,
        x = ~year,
        y = ~valor,
        type = "scatter",
        mode = "lines+markers",
        line = list(width = 3, color = navy),
        marker = list(size = 10, color = laranja, line = list(color = navy, width = 1)),
        hoverinfo = "text",
        text = ~paste0(year, " - ", team, "<br>", rot, ": ", sprintf("%.1f", valor))
      ) %>%
        layout_padrao("Temporada", rot, legenda = FALSE, xaxis = list(dtick = 1))
      
    } else {
      
      # Media por decada (decadas parciais marcadas com *)
      resumo <- mvp_sem_filtro_jogador() %>%
        group_by(Decada) %>%
        summarise(media = mean(.data[[met]], na.rm = TRUE),
                  n_series = n(), .groups = "drop") %>%
        filter(is.finite(media))
      
      validate(need(nrow(resumo) > 0, msg_sem_dados))
      
      ini <- max(input$periodo_mvp[1], min(mvp_df$year))
      fim <- min(input$periodo_mvp[2], max(mvp_df$year))
      dados <- marcar_decadas(resumo, ini, fim, input$mostrar_parciais)
      
      validate(need(nrow(dados) > 0, "Nenhuma década completa no período selecionado."))
      
      plot_ly(
        data = dados,
        x = ~rotulo,
        y = ~media,
        type = "scatter",
        mode = "lines+markers",
        line = list(width = 3, color = navy),
        marker = list(size = 10, color = ~cor, line = list(color = navy, width = 1)),
        hoverinfo = "text",
        text = ~paste0(rotulo, "<br>", rot, " (média): ", sprintf("%.1f", media),
                       "<br>Séries consideradas: ", n_series)
      ) %>%
        layout_padrao("Década", paste(rot, "(média)"), legenda = FALSE,
                      xaxis = list(type = "category"), yaxis = list(rangemode = "tozero"))
    }
  })
  
  output$titulo_comparacao_mvp <- renderUI({
    div(class = "chart-heading",
        paste0("Maiores vencedores - ", tolower(rotulo_metrica(metrica())), " (média nas finais)"))
  })
  
  output$grafico_comparacao_vencedores <- renderPlotly({
    
    met <- metrica()
    rot <- rotulo_metrica(met)
    
    base <- mvp_sem_filtro_jogador()
    
    top <- base %>%
      count(player_entity, name = "n_mvp") %>%
      arrange(desc(n_mvp)) %>%
      slice_head(n = 6)
    
    dados <- base %>%
      filter(player_entity %in% top$player_entity) %>%
      group_by(player_entity, nome_jogador) %>%
      summarise(media = mean(.data[[met]], na.rm = TRUE), .groups = "drop") %>%
      left_join(top, by = "player_entity") %>%
      filter(is.finite(media)) %>%
      mutate(rotulo = paste0(nome_jogador, " (", n_mvp, "x)")) %>%
      arrange(media)
    
    validate(need(nrow(dados) > 0, msg_sem_dados))
    
    dados$rotulo <- factor(dados$rotulo, levels = dados$rotulo)
    
    # Gradiente laranja por valor único (arredondado em 1 casa): maior = escuro, menor = claro
    valores_unicos <- sort(unique(round(dados$media, 1)), decreasing = TRUE)
    paleta_laranja <- colorRampPalette(c("#C2410C", "#F97316", "#FFEDD5"))(length(valores_unicos))
    cores_media <- paleta_laranja[match(round(dados$media, 1), valores_unicos)]
    
    plot_ly(
      data = dados,
      x = ~media,
      y = ~rotulo,
      type = "bar",
      orientation = "h",
      marker = list(color = cores_media),
      text = ~sprintf("%.1f", media),
      textposition = "outside",
      cliponaxis = FALSE,
      hovertemplate = "%{y}<br>Média: %{x:.1f}<extra></extra>"
    ) %>%
      layout_padrao(rot, "", legenda = FALSE,
                    xaxis = list(rangemode = "tozero"),
                    yaxis = list(automargin = TRUE, showgrid = FALSE))
  })
  output$grafico_dispersao_mvp <- renderPlotly({
    
    col_y <- input$eixo_dispersao_mvp
    req(col_y)
    rotulo_y <- rotulo_metrica(col_y)
    
    dados <- mvp_base() %>%
      mutate(valor_y = .data[[col_y]]) %>%
      filter(is.finite(points_per_game), is.finite(valor_y))
    
    validate(need(nrow(dados) > 0, msg_sem_dados))
    
    plot_ly(
      data = dados,
      x = ~points_per_game,
      y = ~valor_y,
      color = ~position,
      type = "scatter",
      mode = "markers",
      marker = list(size = 9, opacity = 0.8),
      hoverinfo = "text",
      text = ~paste0(nome_jogador, " (", year, ")",
                     "<br>Pontos: ", sprintf("%.1f", points_per_game),
                     "<br>", rotulo_y, ": ", sprintf("%.1f", valor_y))
    ) %>%
      layout_padrao("Pontos por jogo", rotulo_y)
  })
  
  
  # --------------------------------------------------------
  # ABA 4 - EXPLORADOR DE TEMPORADAS
  # --------------------------------------------------------
  
  # A lista de temporadas vem de campeoes_base(), entao respeita
  # periodo e ABA. O valor de cada opcao e a `chave` ("ano|liga"),
  # que identifica a temporada sem ambiguidade quando a ABA esta incluida.
  observe({
    d <- campeoes_base() %>% arrange(desc(year), desc(liga_grupo))
    atual <- isolate(input$temporada_explorador)
    
    if (nrow(d) == 0) {
      updateSelectInput(session, "temporada_explorador", choices = character(0))
    } else {
      escolhas <- setNames(d$chave, paste0(d$season, " · ", d$liga_exib))
      sel <- if (!is.null(atual) && atual %in% d$chave) atual else d$chave[1]
      updateSelectInput(session, "temporada_explorador", choices = escolhas, selected = sel)
    }
  })
  
  dados_temporada <- reactive({
    req(input$temporada_explorador)
    d <- campeoes_base() %>% filter(chave == input$temporada_explorador)
    req(nrow(d) >= 1)
    d[1, ]
  })
  
  # Historico da franquia: SOMENTE titulos ate a temporada selecionada
  # (mesma franquia, mesma liga). O numero do titulo vem daqui, para
  # ficar coerente com o grafico.
  historico_franquia <- reactive({
    d <- dados_temporada()
    campeoes_df %>%
      filter(champion_entity == d$champion_entity,
             liga_grupo == d$liga_grupo,
             year <= d$year) %>%
      arrange(year) %>%
      mutate(titulos_acumulados = row_number())
  })
  
  # Estatisticas do Finals MVP da temporada selecionada
  mvp_temporada <- reactive({
    d <- dados_temporada()
    m <- mvp_df %>% filter(year == d$year, liga_grupo == d$liga_grupo)
    if (!is.na(d$finals_mvp) && any(m$player == d$finals_mvp)) {
      m <- m %>% filter(player == d$finals_mvp)
    }
    m
  })
  
  output$painel_temporada <- renderUI({
    
    d <- dados_temporada()
    mvp <- mvp_temporada()
    tem_mvp <- nrow(mvp) >= 1
    n_titulo <- nrow(historico_franquia())
    
    texto_mvp <- if (!is.na(d$finals_mvp)) {
      d$finals_mvp
    } else if (d$year < 1969) {
      "Prêmio não existia nesta temporada (criado em 1969)"
    } else {
      "Não informado na base"
    }
    
    texto_stats <- if (tem_mvp) {
      sprintf("%s PTS / %s REB / %s AST",
              fmt1(mvp$points_per_game[1]), fmt1(mvp$rebounds_per_game[1]), fmt1(mvp$assists_per_game[1]))
    } else {
      "Não disponível para esta temporada"
    }
    
    resultado <- if (is.finite(d$champion_wins) && is.finite(d$runner_up_wins)) {
      paste0(d$champion_wins, " x ", d$runner_up_wins)
    } else "-"
    
    tagList(
      fluidRow(
        column(3, kpi_explorer("Campeão", d$champion)),
        column(3, kpi_explorer("Vice-campeão", if (is.na(d$runner_up)) "-" else d$runner_up)),
        column(3, kpi_explorer("Resultado da série", resultado)),
        column(3, kpi_explorer("Título da franquia", paste0("nº ", n_titulo)))
      ),
      fluidRow(
        column(4, kpi_explorer("Finals MVP", texto_mvp, pequeno = nchar(texto_mvp) > 30)),
        column(5, kpi_explorer("Estatísticas do Finals MVP na série", texto_stats,
                               pequeno = !tem_mvp)),
        column(3, kpi_explorer("Liga", d$liga_exib))
      )
    )
  })
  
  output$grafico_historico_franquia <- renderPlotly({
    
    dados <- historico_franquia()
    validate(need(nrow(dados) > 0, "Sem histórico de títulos para esta franquia até esta temporada."))
    
    ano_sel <- dados_temporada()$year
    dados <- dados %>% mutate(cor = if_else(year == ano_sel, laranja, navy))
    
    plot_ly(
      data = dados,
      x = ~year,
      y = ~titulos_acumulados,
      type = "scatter",
      mode = "lines+markers",
      line = list(width = 3, color = navy, shape = "hv"),
      marker = list(size = 11, color = ~cor),
      hoverinfo = "text",
      text = ~paste0("Temporada ", season, "<br>Título nº ", titulos_acumulados)
    ) %>%
      layout_padrao("Ano", "Títulos acumulados", legenda = FALSE,
                    yaxis = list(dtick = 1, rangemode = "tozero"))
  })
  
  output$lista_titulos_franquia <- renderUI({
    
    h <- historico_franquia()
    ano_sel <- dados_temporada()$year
    
    tagList(
      div(class = "chart-heading", "Temporadas em que esta franquia foi campeã (até a selecionada):"),
      div(
        lapply(seq_len(nrow(h)), function(i) {
          classe <- if (h$year[i] == ano_sel) "temporada-badge atual" else "temporada-badge"
          span(class = classe, h$season[i])
        })
      )
    )
  })
  
}


# 6. EXECUTAR
# ============================================================

shinyApp(ui = ui, server = server)
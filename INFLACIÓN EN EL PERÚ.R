# CARGA DE PAQUETES ──────────────────

library(shiny)
library(shinydashboard)
library(shinyWidgets)
library(plotly)
library(leaflet)
library(leaflet.extras)
library(dplyr)
library(tidyr)
library(ggplot2)
library(DT)
library(scales)
library(RColorBrewer)
library(forecast)
library(broom)
library(gapminder)
library(rsconnect)


data("gapminder")

latam <- c(
  "Peru",
  "Argentina",
  "Brazil",
  "Chile",
  "Colombia",
  "Bolivia",
  "Ecuador",
  "Uruguay",
  "Venezuela",
  "Mexico"
)

gap_latam <- gapminder %>%
  filter(country %in% latam)

# 2b. Serie histórica inflación Perú (% anual, Banco Central)
inflacion_peru <- data.frame(
  year = 1970:2023,
  inflacion = c(
    5.0, 6.8, 7.2, 9.5, 16.9, 23.6, 33.5, 38.0, 57.8, 66.7,
    59.7, 72.7, 64.5, 111.2, 110.2, 163.4, 77.9, 85.8, 667.0,1722.3,
    7649.6, 139.2, 56.7, 39.5, 31.6, 23.7, 11.8, 6.5, 6.0, 3.5,
    3.8, 2.0, 0.2, 2.5, 3.5, 1.5, 2.0, 1.8, 5.8, 2.9,
    2.5, 0.2, 3.6, 2.9, 3.2, 3.5, 1.4, 2.8, 1.9, 2.1,
    1.8, 6.4, 8.5, 6.3
  )
)

# 2c. PIB per cápita Perú (USD corrientes)
pib_peru <- data.frame(
  year = 1970:2023,
  pib_percapita = c(
    380,410,430,520,700,820,950,1050,780,760,
    760,810,840,870,1020,1050,870,810,600,530,
    450,420,450,520,540,590,660,750,810,860,
    890,1040,1190,1280,1360,1540,1720,1950,2200,2600,
    3050,3450,3700,3900,4200,4400,4800,5100,5400,5500,
    5600,5000,5400,5800
  )
)

# 2d. Tasa desempleo Perú (%)
desempleo_peru <- data.frame(
  year = 1991:2023,
  desempleo = c(
    5.9,9.4,9.9,8.8,8.2,8.0,8.4,8.5,8.0,7.7,
    7.2,9.4,9.4,8.9,8.5,8.5,8.4,8.5,8.0,7.9,
    7.7,7.9,6.0,5.9,6.7,7.0,6.5,6.6,6.6,7.2,
    6.5,4.5,7.8
  )
)

# 2e. Reservas internacionales (miles de millones USD)
reservas_peru <- data.frame(
  year = 1990:2023,
  reservas = c(
    0.6,1.0,2.2,2.7,3.5,6.6,8.6,10.2,9.6,8.4,
    8.2,8.6,9.7,10.2,12.6,14.1,17.3,27.7,31.2,33.1,
    44.1,48.8,63.6,65.7,62.3,60.8,61.5,63.6,60.7,68.3,
    74.7,72.7,73.5,71.3
  )
)

# 2f. Datos comparativos inflación Latinoamérica (2000-2023)
set.seed(42)
years_comp <- 2000:2023
inflacion_latam <- data.frame(
  year = rep(years_comp, length(latam)),
  country = rep(latam, each = length(years_comp)),
  inflacion = c(
    # Peru
    3.8,2.0,0.2,2.5,3.5,1.5,2.0,1.8,5.8,2.9,2.5,0.2,3.6,2.9,3.2,3.5,1.4,2.8,1.9,2.1,1.8,6.4,8.5,6.3,
    # Argentina
    -0.9,-1.1,25.9,13.4,4.4,9.6,10.9,8.8,8.6,7.7,10.9,9.8,10.0,10.6,23.9,26.9,41.0,47.6,53.8,42.0,36.1,50.9,94.8,211.4,
    # Brazil
    7.0,6.8,8.5,14.7,6.6,5.7,3.1,4.5,5.9,4.3,5.9,6.5,5.4,6.2,6.3,9.0,8.7,3.4,3.7,4.3,4.5,10.1,5.8,4.6,
    # Chile
    4.5,2.6,2.8,2.8,1.1,3.1,3.4,4.4,8.7,1.5,1.4,3.3,3.0,1.9,4.7,4.3,3.8,2.2,2.7,3.0,3.0,4.5,11.6,12.8,
    # Colombia
    9.0,8.0,7.0,6.5,5.9,5.0,4.3,5.5,7.0,4.2,2.3,3.4,3.2,2.0,3.7,5.0,7.5,4.3,3.2,3.5,3.5,5.6,13.1,12.0,
    # Bolivia
    4.6,1.6,0.9,3.3,4.4,4.9,4.3,8.7,14.0,3.3,2.5,9.9,4.5,6.5,5.2,2.9,4.0,2.8,2.3,1.8,0.9,0.9,1.8,2.6,
    # Ecuador
    96.1,37.7,12.5,7.9,2.7,2.1,3.3,2.3,8.4,5.2,3.6,4.5,5.1,2.7,3.6,3.9,1.7,0.4,-0.2,0.3,-0.9,1.9,3.5,2.2,
    # Uruguay
    4.8,4.4,14.0,19.4,9.2,4.7,6.4,8.1,7.9,7.1,6.7,8.6,8.1,8.5,8.9,8.7,9.4,6.2,7.9,7.9,9.8,7.9,8.8,5.1,
    # Venezuela
    16.2,12.5,22.4,31.1,21.7,16.0,13.7,18.7,30.9,27.1,28.2,26.1,21.1,40.6,62.2,121.7,254.9,438.1,65374.1,19906.0,2355.1,686.4,234.0,337.0,
    # Mexico
    9.5,6.4,5.0,4.5,4.7,4.0,3.6,4.0,5.1,5.3,4.2,3.4,4.1,3.8,4.0,2.7,2.8,6.8,4.9,3.6,3.2,7.4,8.0,4.7
  )
)

# 2g. Coordenadas capitales LATAM para mapa
coords_latam <- data.frame(
  country = latam,
  lat = c(-12.0,-34.6,-15.8,-33.4,4.7,-16.5,-0.2,-34.9,10.5,19.4),
  lng = c(-77.0,-58.4,-47.9,-70.6,-74.1,-68.1,-78.5,-56.2,-66.9,-99.1),
  capital = c("Lima","Buenos Aires","Brasilia","Santiago","Bogotá",
              "La Paz","Quito","Montevideo","Caracas","Ciudad de México")
)

# 2h. Proyección inflación Perú (modelo ARIMA simple)
ts_inf <- ts(inflacion_peru$inflacion[inflacion_peru$year >= 2000],
             start = 2000, frequency = 1)
modelo_arima <- tryCatch(
  auto.arima(ts_inf, seasonal = FALSE, stepwise = TRUE),
  error = function(e) auto.arima(ts_inf)
)
proyeccion <- forecast(modelo_arima, h = 7)
proyeccion_df <- data.frame(
  year        = 2024:2030,
  media       = as.numeric(proyeccion$mean),
  lo80        = as.numeric(proyeccion$lower[, 1]),
  hi80        = as.numeric(proyeccion$upper[, 1]),
  lo95        = as.numeric(proyeccion$lower[, 2]),
  hi95        = as.numeric(proyeccion$upper[, 2])
)


# ── 3. PALETA Y HELPERS ─────────────────────────────────────
col_primario  <- "#E63946"   # rojo Perú
col_secundario <- "#6B8E23"  # azul oscuro
col_acento    <- "#F4A261"   # naranja
col_verde     <- "#2A9D8F"
col_fondo     <- "#F8F9F4"
col_panel     <- "#DDE5D0"
col_texto     <- "#1B4332"

pal_paises <- colorRampPalette(
  c("#E63946","#F4A261","#2A9D8F","#457B9D","#A8DADC","#9B5DE5","#F15BB5","#FEE440","#00BBF9","#00F5D4")
)(10)
names(pal_paises) <- latam


# ── 4. UI ────────────────────────────────────────────────────
ui <- dashboardPage(
  skin = "black",
  
  # ── Header ──
  dashboardHeader(
    title = tags$div(
      style = "display:flex; align-items:center; gap:10px;",
      tags$img(src = "https://upload.wikimedia.org/wikipedia/commons/thumb/c/cf/Flag_of_Peru.svg/40px-Flag_of_Peru.svg.png",
               height = "28px"),
      tags$span("INFLACIÓN PERÚ", style = "font-weight:800; font-size:16px; letter-spacing:2px; color:#E63946;"),
      tags$span("Dashboard Macroeconómico", style = "font-size:11px; color:#8899aa; margin-left:4px;")
    ),
    titleWidth = 380
  ),
  
  # ── Sidebar ──
  dashboardSidebar(
    width = 240,
    tags$style(HTML("
      .main-sidebar { background-color: #0D1B2A !important; }
      .sidebar-menu > li > a { color: #A0B4C8 !important; font-size:13px; }
      .sidebar-menu > li.active > a { background:#E63946 !important; color:#fff !important; }
      .sidebar-menu > li > a:hover { background:#1D3557 !important; color:#fff !important; }
      .treeview-menu > li > a { color:#8899aa !important; font-size:12px; }
      .treeview-menu > li > a:hover { color:#E63946 !important; }
    ")),
    sidebarMenu(
      id = "tabs",
      menuItem("🏠 Resumen Ejecutivo",  tabName = "resumen",   icon = icon("chart-pie")),
      menuItem("📈 Serie Histórica",    tabName = "historico",  icon = icon("chart-line")),
      menuItem("🔭 Proyecciones",       tabName = "proyeccion", icon = icon("binoculars")),
      menuItem("🌍 Mapa Regional",      tabName = "mapa",       icon = icon("globe-americas")),
      menuItem("🔗 Correlaciones",      tabName = "correlacion",icon = icon("project-diagram")),
      menuItem("📊 Gapminder",          tabName = "gapminder",  icon = icon("database")),
      menuItem("📋 Datos",              tabName = "datos",      icon = icon("table"))
    ),
    tags$hr(style = "border-color:#1D3557; margin:10px 15px;"),
    tags$div(style = "padding:0 15px;",
             tags$p("FILTROS GLOBALES", style = "color:#E63946; font-size:11px; font-weight:700; letter-spacing:1.5px; margin-bottom:8px;"),
             sliderInput("rango_years", "Rango de Años:",
                         min = 1970, max = 2023, value = c(1990, 2023),
                         step = 1, sep = ""),
             pickerInput("paises_sel", "Países Comparación:",
                         choices = latam, selected = c("Peru","Chile","Colombia","Argentina"),
                         multiple = TRUE,
                         options = list(style = "btn-sm btn-default",
                                        `actions-box` = TRUE,
                                        `selected-text-format` = "count > 2")),
             switchInput("log_scale", "Escala Logarítmica", value = FALSE,
                         onLabel = "LOG", offLabel = "LIN",
                         onStatus = "danger", offStatus = "default", size = "small")
    )
  ),
  
  # ── Body ──
  dashboardBody(
    tags$head(tags$style(HTML(paste0("
      body, .content-wrapper, .right-side {
        background-color: ", col_fondo, " !important;
        font-family: 'Segoe UI', sans-serif;
      }
      .box { background:", col_panel, " !important; border-top:3px solid ", col_primario, "; }
      .box-title { color:", col_texto, " !important; font-weight:700; letter-spacing:0.5px; }
      .small-box { border-radius:8px; }
      h3.box-title { font-size:14px; }
      .nav-tabs-custom { background:", col_panel, "; }
      .nav-tabs-custom > .nav-tabs > li.active > a { border-top-color:", col_primario, "; color:#fff; }
      .dataTables_wrapper { color:", col_texto, "; }
      table.dataTable { color:", col_texto, "; background:", col_panel, "; }
      .dataTables_filter input { background:#1D3557 !important; color:", col_texto, " !important; border:1px solid #2d4a6a; }
      .selectize-input { background:#1D3557 !important; color:", col_texto, " !important; border-color:#2d4a6a !important; }
      .irs-bar, .irs-bar-edge, .irs-single { background:", col_primario, " !important; border-color:", col_primario, " !important; }
      .irs-line { background:#1D3557 !important; }
      .irs-from, .irs-to, .irs-grid-text { color:", col_texto, " !important; }
    ")))),
    
    tabItems(
      
      # ── TAB 1: RESUMEN EJECUTIVO ──
      tabItem(tabName = "resumen",
              fluidRow(
                valueBoxOutput("vbox_actual",   width = 3),
                valueBoxOutput("vbox_maximo",   width = 3),
                valueBoxOutput("vbox_minimo",   width = 3),
                valueBoxOutput("vbox_promedio", width = 3)
              ),
              fluidRow(
                box(title = "📈 Inflación Anual Perú (1970–2023)",
                    width = 8, solidHeader = TRUE,
                    plotlyOutput("grafico_overview", height = "340px")),
                box(title = "🧭 Distribución por Décadas",
                    width = 4, solidHeader = TRUE,
                    plotlyOutput("grafico_decadas", height = "340px"))
              ),
              fluidRow(
                box(title = "🌡️ Mapa de Calor — Inflación Latinoamérica (2000–2023)",
                    width = 12, solidHeader = TRUE,
                    plotlyOutput("heatmap_latam", height = "320px"))
              )
      ),
      
      # ── TAB 2: SERIE HISTÓRICA ──
      tabItem(tabName = "historico",
              fluidRow(
                box(title = "📉 Evolución Histórica con Anotaciones de Eventos Clave",
                    width = 12, solidHeader = TRUE,
                    plotlyOutput("grafico_historico", height = "420px"))
              ),
              fluidRow(
                box(title = "📊 Variación Interanual (puntos porcentuales)",
                    width = 6, solidHeader = TRUE,
                    plotlyOutput("grafico_variacion", height = "280px")),
                box(title = "📦 Boxplot por Décadas",
                    width = 6, solidHeader = TRUE,
                    plotlyOutput("grafico_boxplot", height = "280px"))
              )
      ),
      
      # ── TAB 3: PROYECCIONES ──
      tabItem(tabName = "proyeccion",
              fluidRow(
                box(title = "🔭 Proyección ARIMA (2024–2030) con Bandas de Confianza",
                    width = 8, solidHeader = TRUE,
                    plotlyOutput("grafico_proyeccion", height = "400px")),
                box(title = "📐 Regresión Lineal por Períodos",
                    width = 4, solidHeader = TRUE,
                    selectInput("periodo_reg", "Período para Regresión:",
                                choices = c("1970–2023","1990–2023","2000–2023","2010–2023"),
                                selected = "2000–2023"),
                    plotlyOutput("grafico_regresion", height = "300px"))
              ),
              fluidRow(
                box(title = "📋 Tabla de Proyecciones 2024–2030",
                    width = 12, solidHeader = TRUE,
                    DTOutput("tabla_proyeccion"))
              )
      ),
      
      # ── TAB 4: MAPA REGIONAL ──
      tabItem(tabName = "mapa",
              fluidRow(
                box(title = "🌍 Mapa Interactivo — Inflación en Latinoamérica",
                    width = 8, solidHeader = TRUE,
                    sliderInput("year_mapa", "Año:",
                                min = 2000, max = 2023, value = 2023,
                                step = 1, sep = "", width = "100%",
                                animate = animationOptions(interval = 800, loop = FALSE)),
                    leafletOutput("mapa_latam", height = "420px")),
                box(title = "📊 Ranking Inflación — Año Seleccionado",
                    width = 4, solidHeader = TRUE,
                    plotlyOutput("ranking_paises", height = "480px"))
              )
      ),
      
      # ── TAB 5: CORRELACIONES ──
      tabItem(tabName = "correlacion",
              fluidRow(
                box(title = "🔗 Inflación vs PIB per Cápita",
                    width = 6, solidHeader = TRUE,
                    plotlyOutput("scatter_pib", height = "320px")),
                box(title = "🔗 Inflación vs Desempleo (Curva de Phillips)",
                    width = 6, solidHeader = TRUE,
                    plotlyOutput("scatter_phillips", height = "320px"))
              ),
              fluidRow(
                box(title = "📈 Evolución Multivariable Normalizada (Z-score)",
                    width = 8, solidHeader = TRUE,
                    plotlyOutput("multi_variable", height = "300px")),
                box(title = "🧮 Matriz de Correlación",
                    width = 4, solidHeader = TRUE,
                    plotlyOutput("matriz_corr", height = "300px"))
              )
      ),
      
      # ── TAB 6: GAPMINDER ──
      tabItem(tabName = "gapminder",
              fluidRow(
                box(title = "💹 PIB per Cápita vs Esperanza de Vida — Latinoamérica (Gapminder)",
                    width = 8, solidHeader = TRUE,
                    sliderInput("year_gap", "Año:",
                                min = 1952, max = 2007, value = 2007, step = 5,
                                sep = "", width = "100%",
                                animate = animationOptions(interval = 1200)),
                    plotlyOutput("gapminder_bubble", height = "380px")),
                box(title = "📊 Tendencia PIB per Cápita LATAM",
                    width = 4, solidHeader = TRUE,
                    plotlyOutput("gapminder_trend", height = "420px"))
              ),
              fluidRow(
                box(title = "🌍 Comparativo Regional: PIB per Cápita, Población y Esperanza de Vida",
                    width = 12, solidHeader = TRUE,
                    plotlyOutput("gapminder_facet", height = "280px"))
              )
      ),
      
      # ── TAB 7: DATOS ──
      tabItem(tabName = "datos",
              fluidRow(
                box(title = "📋 Serie Histórica Inflación Perú",
                    width = 6, solidHeader = TRUE,
                    DTOutput("tabla_inflacion")),
                box(title = "📋 Inflación Latinoamérica",
                    width = 6, solidHeader = TRUE,
                    DTOutput("tabla_latam_datos"))
              )
      )
    )
  )
)


# ── 5. SERVER ────────────────────────────────────────────────
server <- function(input, output, session) {
  
  # ── Datos reactivos filtrados ──
  inf_filt <- reactive({
    inflacion_peru %>%
      filter(year >= input$rango_years[1], year <= input$rango_years[2])
  })
  
  latam_filt <- reactive({
    inflacion_latam %>%
      filter(country %in% input$paises_sel,
             year >= max(2000, input$rango_years[1]),
             year <= min(2023, input$rango_years[2]))
  })
  
  # ── VALUE BOXES ──
  output$vbox_actual <- renderValueBox({
    ult <- tail(inf_filt(), 1)
    valueBox(paste0(round(ult$inflacion, 1), "%"),
             paste("Inflación en", ult$year),
             icon = icon("percent"), color = "red")
  })
  output$vbox_maximo <- renderValueBox({
    mx <- inf_filt()[which.max(inf_filt()$inflacion), ]
    valueBox(paste0(format(round(mx$inflacion, 0), big.mark = ","), "%"),
             paste("Máximo en", mx$year),
             icon = icon("arrow-up"), color = "yellow")
  })
  output$vbox_minimo <- renderValueBox({
    mn <- inf_filt()[which.min(inf_filt()$inflacion), ]
    valueBox(paste0(round(mn$inflacion, 1), "%"),
             paste("Mínimo en", mn$year),
             icon = icon("arrow-down"), color = "green")
  })
  output$vbox_promedio <- renderValueBox({
    prom <- mean(inf_filt()$inflacion, na.rm = TRUE)
    valueBox(paste0(round(prom, 1), "%"),
             "Promedio del período",
             icon = icon("balance-scale"), color = "blue")
  })
  
  # ── Función helper para layout oscuro en plotly ──
  dark_layout <- function(p, title = NULL, xlab = NULL, ylab = NULL) {
    p %>% layout(
      title = list(text = title, font = list(color = col_texto, size = 13)),
      paper_bgcolor = col_panel,
      plot_bgcolor  = col_fondo,
      font          = list(color = col_texto, size = 11),
      xaxis = list(title = xlab, gridcolor = "#1D3557", zerolinecolor = "#1D3557",
                   tickfont = list(color = col_texto)),
      yaxis = list(title = ylab, gridcolor = "#1D3557", zerolinecolor = "#1D3557",
                   tickfont = list(color = col_texto)),
      legend = list(bgcolor = "rgba(0,0,0,0)", font = list(color = col_texto)),
      margin = list(l = 55, r = 20, t = 40, b = 50)
    )
  }
  
  # ── TAB 1: OVERVIEW ──
  output$grafico_overview <- renderPlotly({
    df <- inf_filt()
    yax <- if (input$log_scale) list(type = "log", title = "Inflación % (log)") else list(title = "Inflación %")
    p <- plot_ly(df, x = ~year, y = ~inflacion, type = "scatter", mode = "lines+markers",
                 line = list(color = col_primario, width = 2),
                 marker = list(color = col_primario, size = 5),
                 text = ~paste0("<b>", year, "</b><br>Inflación: ", round(inflacion, 1), "%"),
                 hoverinfo = "text") %>%
      add_ribbons(ymin = 0, ymax = ~inflacion,
                  fillcolor = "rgba(230,57,70,0.15)", line = list(color = "transparent")) %>%
      layout(paper_bgcolor = col_panel, plot_bgcolor = col_fondo,
             font = list(color = col_texto),
             xaxis = list(title = "Año", gridcolor = "#1D3557", tickfont = list(color = col_texto)),
             yaxis = c(yax, list(gridcolor = "#1D3557", tickfont = list(color = col_texto))),
             legend = list(bgcolor = "rgba(0,0,0,0)"),
             margin = list(l = 60, r = 20, t = 10, b = 50),
             shapes = list(
               list(type="line", x0=1990, x1=1990, y0=0, y1=max(df$inflacion),
                    line=list(color="#F4A261", dash="dot", width=1))
             )) %>%
      config(displayModeBar = FALSE)
    p
  })
  
  output$grafico_decadas <- renderPlotly({
    df <- inflacion_peru %>%
      mutate(decada = paste0(floor(year/10)*10, "s")) %>%
      group_by(decada) %>%
      summarise(prom = mean(inflacion), .groups = "drop")
    cols_dec <- colorRampPalette(c("#E63946","#F4A261","#2A9D8F","#457B9D","#9B5DE5","#00BBF9"))(nrow(df))
    plot_ly(df, labels = ~decada, values = ~prom, type = "pie",
            marker = list(colors = cols_dec, line = list(color = col_fondo, width = 2)),
            textinfo = "label+percent",
            hovertext = ~paste0(decada, ": ", round(prom, 1), "% promedio"),
            hoverinfo = "text") %>%
      dark_layout() %>%
      config(displayModeBar = FALSE)
  })
  
  output$heatmap_latam <- renderPlotly({
    df <- inflacion_latam %>%
      filter(country %in% input$paises_sel) %>%
      mutate(inf_cap = pmin(inflacion, 100))  # capear para visualización
    mat <- df %>% select(year, country, inf_cap) %>%
      pivot_wider(names_from = country, values_from = inf_cap)
    paises <- setdiff(names(mat), "year")
    z_mat <- as.matrix(mat[, paises])
    plot_ly(x = paises, y = mat$year, z = z_mat, type = "heatmap",
            colorscale = list(c(0,"#0D1B2A"), c(0.3,"#1D3557"),
                              c(0.6,"#F4A261"), c(1,"#E63946")),
            hovertemplate = "<b>%{x}</b> — %{y}<br>Inflación: %{z:.1f}%<extra></extra>") %>%
      dark_layout(xlab = "País", ylab = "Año") %>%
      config(displayModeBar = FALSE)
  })
  
  # ── TAB 2: HISTÓRICO ──
  output$grafico_historico <- renderPlotly({
    df <- inf_filt()
    eventos <- data.frame(
      year = c(1975, 1988, 1990, 1992, 2001, 2008, 2020),
      label = c("Reforma Velasco", "Hiperinflación", "Fujishock", "Estabilización",
                "Crisis 9/11", "Crisis Global", "COVID-19"),
      y_pos = c(50, 2000, 3000, 100, 3.0, 6.5, 2.0)
    ) %>% filter(year >= input$rango_years[1], year <= input$rango_years[2])
    
    p <- plot_ly() %>%
      add_trace(data = df, x = ~year, y = ~inflacion,
                type = "scatter", mode = "lines",
                line = list(color = col_primario, width = 2.5),
                fill = "tozeroy", fillcolor = "rgba(230,57,70,0.1)",
                name = "Inflación %",
                hovertemplate = "<b>%{x}</b>: %{y:.1f}%<extra></extra>")
    
    if (nrow(eventos) > 0) {
      p <- p %>%
        add_trace(data = eventos, x = ~year, y = ~y_pos,
                  type = "scatter", mode = "markers+text",
                  marker = list(color = col_acento, size = 10, symbol = "star"),
                  text = ~label, textposition = "top center",
                  textfont = list(color = col_acento, size = 9),
                  name = "Eventos Clave",
                  hovertemplate = "<b>%{text}</b> (%{x})<extra></extra>")
    }
    
    p %>% dark_layout(ylab = "Inflación (%)") %>%
      layout(yaxis = list(type = if (input$log_scale) "log" else "linear")) %>%
      config(displayModeBar = FALSE)
  })
  
  output$grafico_variacion <- renderPlotly({
    df <- inf_filt() %>%
      arrange(year) %>%
      mutate(var = inflacion - lag(inflacion)) %>%
      filter(!is.na(var))
    cols <- ifelse(df$var > 0, col_primario, col_verde)
    plot_ly(df, x = ~year, y = ~var, type = "bar",
            marker = list(color = cols),
            hovertemplate = "<b>%{x}</b>: %{y:+.1f} pp<extra></extra>") %>%
      dark_layout(xlab = "Año", ylab = "Δ Puntos porcentuales") %>%
      layout(shapes = list(
        list(type="line", x0=min(df$year), x1=max(df$year), y0=0, y1=0,
             line=list(color="#8899aa", width=1))
      )) %>%
      config(displayModeBar = FALSE)
  })
  
  output$grafico_boxplot <- renderPlotly({
    df <- inf_filt() %>%
      mutate(decada = paste0(floor(year/10)*10, "s"))
    plot_ly(df, x = ~decada, y = ~inflacion, type = "box",
            color = ~decada, colors = "RdYlGn",
            line = list(color = col_texto),
            hovertemplate = "Mediana: %{median:.1f}%<extra></extra>") %>%
      dark_layout(xlab = "Década", ylab = "Inflación (%)") %>%
      layout(yaxis = list(type = if (input$log_scale) "log" else "linear"),
             showlegend = FALSE) %>%
      config(displayModeBar = FALSE)
  })
  
  # ── TAB 3: PROYECCIONES ──
  output$grafico_proyeccion <- renderPlotly({
    hist_df <- inflacion_peru %>% filter(year >= 2000)
    plot_ly() %>%
      add_trace(data = hist_df, x = ~year, y = ~inflacion,
                type = "scatter", mode = "lines+markers",
                line = list(color = col_primario, width = 2),
                marker = list(color = col_primario, size = 5),
                name = "Histórico",
                hovertemplate = "<b>%{x}</b>: %{y:.1f}%<extra></extra>") %>%
      add_ribbons(data = proyeccion_df, x = ~year,
                  ymin = ~lo95, ymax = ~hi95,
                  fillcolor = "rgba(244,162,97,0.15)",
                  line = list(color = "transparent"),
                  name = "IC 95%") %>%
      add_ribbons(data = proyeccion_df, x = ~year,
                  ymin = ~lo80, ymax = ~hi80,
                  fillcolor = "rgba(244,162,97,0.3)",
                  line = list(color = "transparent"),
                  name = "IC 80%") %>%
      add_trace(data = proyeccion_df, x = ~year, y = ~media,
                type = "scatter", mode = "lines+markers",
                line = list(color = col_acento, width = 2.5, dash = "dash"),
                marker = list(color = col_acento, size = 7, symbol = "diamond"),
                name = "Proyección",
                hovertemplate = "<b>%{x}</b>: %{y:.1f}%<extra></extra>") %>%
      dark_layout(xlab = "Año", ylab = "Inflación (%)") %>%
      layout(shapes = list(
        list(type="line", x0=2023.5, x1=2023.5, y0=0, y1=15,
             line=list(color="#8899aa", dash="dot", width=1.5))
      ),
      annotations = list(
        list(x=2023.5, y=12, text="▶ Proyección", showarrow=FALSE,
             font=list(color="#8899aa", size=11), xanchor="left")
      )) %>%
      config(displayModeBar = FALSE)
  })
  
  output$grafico_regresion <- renderPlotly({
    yr_range <- switch(input$periodo_reg,
                       "1970–2023" = c(1970, 2023),
                       "1990–2023" = c(1990, 2023),
                       "2000–2023" = c(2000, 2023),
                       "2010–2023" = c(2010, 2023))
    df <- inflacion_peru %>% filter(year >= yr_range[1], year <= yr_range[2])
    modelo <- lm(inflacion ~ year, data = df)
    df$fitted <- fitted(modelo)
    r2 <- round(summary(modelo)$r.squared, 3)
    plot_ly(df, x = ~year) %>%
      add_trace(y = ~inflacion, type = "scatter", mode = "markers",
                marker = list(color = col_primario, size = 6, opacity = 0.8),
                name = "Real") %>%
      add_trace(y = ~fitted, type = "scatter", mode = "lines",
                line = list(color = col_verde, width = 2.5),
                name = paste0("Regresión (R²=", r2, ")")) %>%
      dark_layout(xlab = "Año", ylab = "Inflación (%)") %>%
      layout(yaxis = list(type = if (input$log_scale) "log" else "linear")) %>%
      config(displayModeBar = FALSE)
  })
  
  output$tabla_proyeccion <- renderDT({
    
    tabla_proj <- proyeccion_df %>%
      mutate(across(-year, ~paste0(round(.x, 2), "%"))) %>%
      rename(
        Año = year,
        Proyección = media,
        `Lo 80%` = lo80,
        `Hi 80%` = hi80,
        `Lo 95%` = lo95,
        `Hi 95%` = hi95
      )
    
    datatable(
      tabla_proj,
      options = list(dom = "t", pageLength = 10),
      rownames = FALSE,
      class = "table-dark table-bordered"
    ) %>%
      formatStyle(
        columns = colnames(tabla_proj),
        color = col_texto,
        backgroundColor = col_panel
      )
  })
  
  
  # ── TAB 4: MAPA ──
  output$mapa_latam <- renderLeaflet({
    leaflet() %>%
      addProviderTiles("CartoDB.DarkMatter") %>%
      setView(lng = -70, lat = -15, zoom = 3)
  })
  
  observeEvent(input$year_mapa, {
    yr <- input$year_mapa
    df_map <- inflacion_latam %>%
      filter(year == yr) %>%
      left_join(coords_latam, by = "country")
    
    max_inf <- max(abs(df_map$inflacion), na.rm = TRUE)
    pal <- colorNumeric(c("#2A9D8F","#F4A261","#E63946"),
                        domain = c(0, min(max_inf, 100)))
    radios <- scales::rescale(log1p(pmax(df_map$inflacion, 0)), to = c(8, 40))
    
    leafletProxy("mapa_latam") %>%
      clearMarkers() %>% clearControls() %>%
      addCircleMarkers(
        data = df_map,
        lat = ~lat, lng = ~lng,
        radius = radios,
        color = ~pal(pmin(inflacion, 100)),
        fillColor = ~pal(pmin(inflacion, 100)),
        fillOpacity = 0.75, weight = 2,
        popup = ~paste0("<b style='color:#E63946'>", country, "</b><br>",
                        "<b>Capital:</b> ", capital, "<br>",
                        "<b>Año:</b> ", yr, "<br>",
                        "<b>Inflación:</b> ", round(inflacion, 1), "%"),
        label = ~paste0(country, ": ", round(inflacion, 1), "%")
      ) %>%
      addLegend("bottomright", pal = pal,
                values = c(0, 100),
                title = paste("Inflación %", yr),
                labFormat = labelFormat(suffix = "%"),
                opacity = 0.8)
  })
  
  output$ranking_paises <- renderPlotly({
    yr <- input$year_mapa
    df_r <- inflacion_latam %>%
      filter(year == yr, country %in% input$paises_sel) %>%
      arrange(inflacion) %>%
      mutate(country = factor(country, levels = country))
    col_bars <- ifelse(df_r$country == "Peru", col_primario, col_secundario)
    plot_ly(df_r, x = ~inflacion, y = ~country, type = "bar",
            orientation = "h",
            marker = list(color = col_bars),
            hovertemplate = "<b>%{y}</b>: %{x:.1f}%<extra></extra>") %>%
      dark_layout(xlab = "Inflación (%)", ylab = NULL) %>%
      layout(yaxis = list(tickfont = list(color = col_texto))) %>%
      config(displayModeBar = FALSE)
  })
  
  # ── TAB 5: CORRELACIONES ──
  output$scatter_pib <- renderPlotly({
    df <- inflacion_peru %>%
      filter(year >= input$rango_years[1], year <= input$rango_years[2]) %>%
      inner_join(pib_peru, by = "year")
    modelo <- lm(pib_percapita ~ inflacion, data = df)
    r2 <- round(summary(modelo)$r.squared, 3)
    plot_ly(df, x = ~inflacion, y = ~pib_percapita,
            type = "scatter", mode = "markers",
            marker = list(color = col_primario, size = 7, opacity = 0.8),
            text = ~year,
            hovertemplate = "<b>%{text}</b><br>Inflación: %{x:.1f}%<br>PIB/cap: $%{y:,.0f}<extra></extra>") %>%
      add_lines(x = ~inflacion, y = ~fitted(modelo),
                line = list(color = col_acento, width = 2),
                name = paste0("Regresión R²=", r2)) %>%
      dark_layout(xlab = "Inflación (%)", ylab = "PIB per cápita (USD)") %>%
      layout(xaxis = list(type = if (input$log_scale) "log" else "linear")) %>%
      config(displayModeBar = FALSE)
  })
  
  output$scatter_phillips <- renderPlotly({
    df <- inflacion_peru %>%
      inner_join(desempleo_peru, by = "year") %>%
      filter(year >= input$rango_years[1], year <= input$rango_years[2])
    modelo <- lm(inflacion ~ desempleo, data = df)
    r2 <- round(summary(modelo)$r.squared, 3)
    plot_ly(df, x = ~desempleo, y = ~inflacion,
            type = "scatter", mode = "markers",
            marker = list(color = col_verde, size = 8,
                          line = list(color = "#fff", width = 1)),
            text = ~year,
            hovertemplate = "<b>%{text}</b><br>Desempleo: %{x:.1f}%<br>Inflación: %{y:.1f}%<extra></extra>") %>%
      add_lines(x = ~desempleo, y = ~fitted(modelo),
                line = list(color = col_acento, width = 2, dash = "dot"),
                name = paste0("R²=", r2)) %>%
      dark_layout(xlab = "Tasa Desempleo (%)", ylab = "Inflación (%)") %>%
      layout(yaxis = list(type = if (input$log_scale) "log" else "linear")) %>%
      config(displayModeBar = FALSE)
  })
  
  output$multi_variable <- renderPlotly({
    df <- inflacion_peru %>%
      inner_join(pib_peru, by = "year") %>%
      inner_join(desempleo_peru, by = "year") %>%
      filter(year >= input$rango_years[1], year <= input$rango_years[2]) %>%
      mutate(across(c(inflacion, pib_percapita, desempleo),
                    ~ (. - mean(., na.rm = TRUE)) / sd(., na.rm = TRUE),
                    .names = "z_{.col}"))
    plot_ly() %>%
      add_trace(data = df, x = ~year, y = ~z_inflacion,
                type = "scatter", mode = "lines",
                line = list(color = col_primario, width = 2),
                name = "Inflación (z)") %>%
      add_trace(data = df, x = ~year, y = ~z_pib_percapita,
                type = "scatter", mode = "lines",
                line = list(color = col_verde, width = 2),
                name = "PIB/cap (z)") %>%
      add_trace(data = df, x = ~year, y = ~z_desempleo,
                type = "scatter", mode = "lines",
                line = list(color = col_acento, width = 2),
                name = "Desempleo (z)") %>%
      dark_layout(xlab = "Año", ylab = "Z-score") %>%
      config(displayModeBar = FALSE)
  })
  
  output$matriz_corr <- renderPlotly({
    df <- inflacion_peru %>%
      inner_join(pib_peru, by = "year") %>%
      inner_join(desempleo_peru, by = "year") %>%
      filter(year >= input$rango_years[1], year <= input$rango_years[2]) %>%
      select(Inflacion = inflacion, PIB_cap = pib_percapita, Desempleo = desempleo)
    mat_cor <- cor(df, use = "complete.obs")
    plot_ly(x = colnames(mat_cor), y = rownames(mat_cor), z = mat_cor,
            type = "heatmap",
            colorscale = list(c(0,"#E63946"), c(0.5,"#1D3557"), c(1,"#2A9D8F")),
            zmin = -1, zmax = 1,
            hovertemplate = "%{x} vs %{y}: %{z:.2f}<extra></extra>") %>%
      add_annotations(x = rep(colnames(mat_cor), each = 3),
                      y = rep(rownames(mat_cor), 3),
                      text = round(c(mat_cor), 2),
                      font = list(color = col_texto, size = 12),
                      showarrow = FALSE) %>%
      dark_layout() %>%
      layout(xaxis = list(title = NULL), yaxis = list(title = NULL)) %>%
      config(displayModeBar = FALSE)
  })
  
  # ── TAB 6: GAPMINDER ──
  output$gapminder_bubble <- renderPlotly({
    yr <- input$year_gap
    df <- gap_latam %>% filter(year == yr)
    plot_ly(df, x = ~gdpPercap, y = ~lifeExp,
            size = ~pop, color = ~country,
            colors = pal_paises[df$country],
            type = "scatter", mode = "markers",
            sizes = c(10, 60),
            marker = list(opacity = 0.85, sizemode = "diameter",
                          line = list(color = "#fff", width = 1)),
            text = ~paste0("<b>", country, "</b><br>",
                           "PIB/cap: $", format(round(gdpPercap), big.mark = ","), "<br>",
                           "Esp. vida: ", round(lifeExp, 1), " años<br>",
                           "Población: ", format(pop, big.mark = ",")),
            hoverinfo = "text") %>%
      dark_layout(
        xlab = "PIB per Cápita (USD)",
        ylab = "Esperanza de Vida (años)"
      ) %>%
      layout(
        plot_bgcolor = "#0A3D62"
      ) %>%
      layout(xaxis = list(type = "log")) %>%
      config(displayModeBar = FALSE)
  })
  
  output$gapminder_trend <- renderPlotly({
    df <- gap_latam %>% filter(country %in% input$paises_sel)
    p <- plot_ly()
    for (pais in unique(df$country)) {
      d <- df %>% filter(country == pais)
      p <- p %>%
        add_trace(data = d, x = ~year, y = ~gdpPercap,
                  type = "scatter", mode = "lines+markers",
                  line = list(color = pal_paises[pais], width = 2),
                  marker = list(color = pal_paises[pais], size = 5),
                  name = pais,
                  hovertemplate = paste0("<b>", pais, "</b> %{x}: $%{y:,.0f}<extra></extra>"))
    }
    p %>% dark_layout(xlab = "Año", ylab = "PIB per Cápita (USD)") %>%
      config(displayModeBar = FALSE)
  })
  
  output$gapminder_facet <- renderPlotly({
    df <- gap_latam %>% filter(country %in% input$paises_sel, year == 2007) %>%
      arrange(desc(gdpPercap))
    plot_ly(df, x = ~reorder(country, gdpPercap), y = ~gdpPercap,
            type = "bar",
            marker = list(color = pal_paises[df$country],
                          line = list(color = col_fondo, width = 1)),
            hovertemplate = "<b>%{x}</b><br>PIB/cap: $%{y:,.0f}<extra></extra>") %>%
      dark_layout(xlab = NULL, ylab = "PIB per Cápita 2007 (USD)") %>%
      config(displayModeBar = FALSE)
  })
  
  # ── TAB 7: DATOS ──
  output$tabla_inflacion <- renderDT({
    inflacion_peru %>%
      filter(year >= input$rango_years[1], year <= input$rango_years[2]) %>%
      rename(Año = year, `Inflación (%)` = inflacion) %>%
      datatable(options = list(pageLength = 15, dom = "ftp"),
                rownames = FALSE) %>%
      formatRound("Inflación (%)", 2) %>%
      formatStyle("Inflación (%)",
                  background = styleColorBar(range(inflacion_peru$inflacion), col_primario),
                  backgroundSize = "100% 70%",
                  backgroundRepeat = "no-repeat",
                  backgroundPosition = "center")
  })
  
  output$tabla_latam_datos <- renderDT({
    latam_filt() %>%
      rename(Año = year, País = country, `Inflación (%)` = inflacion) %>%
      arrange(Año, País) %>%
      datatable(options = list(pageLength = 15, dom = "ftp"),
                rownames = FALSE) %>%
      formatRound("Inflación (%)", 2)
  })
}


# ── 6. EJECUTAR ──────────────────────────────────────────────
shinyApp(ui = ui, server = server)





  
  
  

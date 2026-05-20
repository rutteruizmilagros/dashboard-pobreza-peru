install.packages(c("shiny","shinydashboard","shinydashboardPlus",
                   "shinyWidgets","gapminder","ggplot2","plotly","leaflet",
                   "dplyr","tidyr","scales","viridis","RColorBrewer","DT",
                   "forecast","broom","ggrepel","fresh","htmltools","leaflet.extras"))
library(shiny)
library(shinydashboard)
library(shinyWidgets)
library(gapminder)
library(ggplot2)
library(plotly)
library(leaflet)
library(dplyr)
library(tidyr)
library(scales)
library(viridis)
library(RColorBrewer)
library(DT)
library(broom)
library(ggrepel)
library(htmltools)
library(magrittr)
# ──────────────────────────────────────────────────────────────
# 1. INSTALAR Y CARGAR PAQUETES
# ──────────────────────────────────────────────────────────────

if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")

pacman::p_load(
  shiny, shinydashboard, shinyWidgets,
  gapminder, ggplot2, plotly, leaflet,
  dplyr, tidyr, scales, viridis, RColorBrewer,
  DT, broom, ggrepel, htmltools, magrittr,
  leaflet.extras
)

# ──────────────────────────────────────────────────────────────
# 2. DATOS
# ──────────────────────────────────────────────────────────────

latam_countries <- c("Peru","Bolivia","Brazil","Chile","Colombia",
                     "Ecuador","Argentina","Paraguay","Uruguay","Venezuela")

gapminder_latam <- gapminder %>%
  filter(country %in% latam_countries) %>%
  mutate(
    pobreza_est  = 100 - (lifeExp - 40) * 1.8,
    pobreza_est  = pmax(pmin(pobreza_est, 80), 3),
    pib_percapita = gdpPercap
  )

gapminder_peru <- gapminder %>%
  filter(country == "Peru")

regiones_peru <- c(
  "Amazonas","Áncash","Apurímac","Arequipa","Ayacucho",
  "Cajamarca","Callao","Cusco","Huancavelica","Huánuco",
  "Ica","Junín","La Libertad","Lambayeque","Lima",
  "Loreto","Madre de Dios","Moquegua","Pasco","Piura",
  "Puno","San Martín","Tacna","Tumbes","Ucayali"
)

coords_regiones <- data.frame(
  region = regiones_peru,
  lat = c(-6.23,-9.53,-13.63,-16.40,-13.16,-7.16,-12.06,-13.52,
          -12.78,-9.93,-14.07,-11.99,-8.11,-6.70,-12.04,-3.75,
          -12.59,-17.19,-10.69,-5.20,-15.84,-6.59,-18.01,-3.57,-8.39),
  lng = c(-77.87,-77.53,-72.88,-71.54,-74.22,-78.50,-77.14,-71.96,
          -74.97,-76.24,-75.73,-75.24,-79.03,-79.90,-77.04,-73.25,
          -69.19,-70.93,-76.25,-80.63,-70.02,-76.98,-70.25,-80.45,-74.55)
)

anios <- c(2004,2007,2010,2013,2016,2019,2022)

pobreza_base <- list(
  "Amazonas"=c(70,62,55,46,42,40,37),
  "Áncash"=c(58,48,40,30,25,23,20),
  "Apurímac"=c(75,70,63,52,38,30,26),
  "Arequipa"=c(30,22,16,11,8,7,6),
  "Ayacucho"=c(78,68,62,52,44,38,32),
  "Cajamarca"=c(72,65,55,52,47,44,40),
  "Callao"=c(18,14,10,8,6,5,4),
  "Cusco"=c(58,52,38,28,22,18,15),
  "Huancavelica"=c(85,82,72,52,45,40,36),
  "Huánuco"=c(75,68,58,48,40,34,30),
  "Ica"=c(28,18,12,8,6,5,4),
  "Junín"=c(48,42,32,22,18,16,14),
  "La Libertad"=c(46,38,32,28,26,22,18),
  "Lambayeque"=c(38,32,26,22,19,16,14),
  "Lima"=c(22,16,12,9,7,6,5),
  "Loreto"=c(68,60,52,44,40,38,36),
  "Madre de Dios"=c(26,20,14,10,8,7,6),
  "Moquegua"=c(22,18,12,8,6,5,4),
  "Pasco"=c(65,58,48,40,38,34,30),
  "Piura"=c(58,50,42,34,28,24,20),
  "Puno"=c(68,60,56,48,38,30,26),
  "San Martín"=c(52,44,36,28,24,20,18),
  "Tacna"=c(20,16,10,7,5,4,4),
  "Tumbes"=c(28,22,18,14,12,10,9),
  "Ucayali"=c(52,46,40,34,30,28,26)
)

regional_df <- do.call(rbind, lapply(names(pobreza_base), function(r) {
  data.frame(
    region   = r,
    anio     = anios,
    pobreza  = pobreza_base[[r]],
    stringsAsFactors = FALSE
  )
})) %>%
  left_join(coords_regiones, by = "region") %>%
  mutate(
    zona = case_when(
      region %in% c("Lima","Callao","Ica","Arequipa","Moquegua","Tacna") ~ "Costa Sur/Centro",
      region %in% c("Piura","Tumbes","Lambayeque","La Libertad") ~ "Costa Norte",
      region %in% c("Cajamarca","Áncash","Huánuco","Pasco","Junín","Huancavelica","Ayacucho","Apurímac","Cusco","Puno") ~ "Sierra",
      TRUE ~ "Selva"
    )
  )

regional_2022 <- regional_df %>% filter(anio == 2022)

proyecciones <- regional_df %>%
  group_by(region) %>%
  do({
    mod <- lm(pobreza ~ anio, data = .)
    anios_proj <- data.frame(anio = c(2025, 2028, 2031))
    pred <- predict(mod, newdata = anios_proj, interval = "confidence")
    data.frame(anio = anios_proj$anio,
               pobreza = pmax(pred[,"fit"], 1),
               lwr = pmax(pred[,"lwr"], 0),
               upr = pmin(pred[,"upr"], 100),
               tipo = "Proyección")
  }) %>%
  ungroup()

regional_con_proj <- regional_df %>%
  mutate(lwr = pobreza * 0.95, upr = pobreza * 1.05, tipo = "Histórico") %>%
  bind_rows(proyecciones) %>%
  left_join(coords_regiones, by = "region") %>%
  mutate(zona = case_when(
    region %in% c("Lima","Callao","Ica","Arequipa","Moquegua","Tacna") ~ "Costa Sur/Centro",
    region %in% c("Piura","Tumbes","Lambayeque","La Libertad") ~ "Costa Norte",
    region %in% c("Cajamarca","Áncash","Huánuco","Pasco","Junín","Huancavelica","Ayacucho","Apurímac","Cusco","Puno") ~ "Sierra",
    TRUE ~ "Selva"
  ))

colores_zona <- c(
  "Costa Sur/Centro" = "#2196F3",
  "Costa Norte"      = "#00BCD4",
  "Sierra"           = "#FF5722",
  "Selva"            = "#4CAF50"
)

tema_dashboard <- theme_minimal(base_size = 13) +
  theme(
    plot.background   = element_rect(fill = "#1a1a2e", color = NA),
    panel.background  = element_rect(fill = "#16213e", color = NA),
    panel.grid.major  = element_line(color = "#2a2a4a", linewidth = 0.4),
    panel.grid.minor  = element_blank(),
    text              = element_text(color = "#e0e0e0"),
    axis.text         = element_text(color = "#b0b0c0"),
    plot.title        = element_text(color = "#ffffff", face = "bold", size = 15),
    plot.subtitle     = element_text(color = "#a0a0c0", size = 11),
    legend.background = element_rect(fill = "#1a1a2e", color = NA),
    legend.text       = element_text(color = "#e0e0e0"),
    strip.text        = element_text(color = "#ffffff", face = "bold")
  )

# ──────────────────────────────────────────────────────────────
# 3. UI
# ──────────────────────────────────────────────────────────────

ui <- dashboardPage(
  skin = "black",
  
  dashboardHeader(
    title = tags$span(
      tags$b("🇵🇪 Pobreza en Perú", style = "color:#FFD700; font-size:16px")
    ),
    titleWidth = 320
  ),
  
  dashboardSidebar(
    width = 260,
    tags$style(HTML("
      .sidebar { background-color: #0f0f23 !important; }
      .sidebar-menu > li > a { color: #b0b0d0 !important; }
      .sidebar-menu > li.active > a {
        background-color: #2a2a5a !important;
        color: #FFD700 !important;
        border-left: 4px solid #FFD700 !important;
      }
      .content-wrapper, .main-footer { background-color: #1a1a2e !important; }
      .box { background-color: #16213e !important; border-top-color: #FFD700 !important; }
      .box-header .box-title { color: #FFD700 !important; }
      .info-box { background-color: #16213e !important; }
      .info-box-text, .info-box-number { color: #e0e0e0 !important; }
      label { color: #c0c0d8 !important; }
      .selectize-input { background: #2a2a4a !important; color: #e0e0e0 !important; border-color: #4a4a6a !important; }
      .selectize-dropdown { background: #2a2a4a !important; color: #e0e0e0 !important; }
      .irs-bar, .irs-bar-edge { background: #FFD700 !important; border-color: #FFD700 !important; }
      .irs-slider { background: #FFD700 !important; }
      .irs-from, .irs-to, .irs-single { background: #FFD700 !important; color: #000 !important; }
    ")),
    
    sidebarMenu(
      menuItem("🗺️  Mapa Regional",     tabName = "mapa",       icon = icon("map")),
      menuItem("📈  Tendencias",          tabName = "tendencias", icon = icon("chart-line")),
      menuItem("🔮  Proyecciones",        tabName = "proyecc",    icon = icon("chart-line")),
      menuItem("🌍  Contexto Gapminder",  tabName = "gapminder",  icon = icon("globe")),
      menuItem("🔗  Correlaciones",       tabName = "correl",     icon = icon("project-diagram")),
      menuItem("📊  Datos & Tabla",       tabName = "datos",      icon = icon("table"))
    ),
    
    hr(style = "border-color: #3a3a5a;"),
    
    tags$div(style = "padding: 10px 15px;",
             tags$p("⚙️ FILTROS GLOBALES", style = "color:#FFD700; font-weight:bold; font-size:12px; margin-bottom:10px;"),
             
             pickerInput("sel_regiones", "Regiones:",
                         choices   = regiones_peru,
                         selected  = regiones_peru,
                         multiple  = TRUE,
                         options   = list(`actions-box` = TRUE,
                                          `selected-text-format` = "count > 3",
                                          `count-selected-text` = "{0} regiones",
                                          style = "btn-outline-warning btn-sm")),
             
             pickerInput("sel_zonas", "Zona geográfica:",
                         choices  = c("Costa Sur/Centro","Costa Norte","Sierra","Selva"),
                         selected = c("Costa Sur/Centro","Costa Norte","Sierra","Selva"),
                         multiple = TRUE,
                         options  = list(`actions-box` = TRUE, style = "btn-outline-info btn-sm")),
             
             sliderInput("sel_anio", "Rango de años:",
                         min = 2004, max = 2031, value = c(2004, 2022), step = 1, sep = ""),
             
             awesomeCheckbox("mostrar_proj", "Incluir proyecciones", value = TRUE, status = "warning")
    )
  ),
  
  dashboardBody(
    tabItems(
      
      # TAB 1: MAPA
      tabItem(tabName = "mapa",
              fluidRow(
                valueBoxOutput("vbox_nacional",  width = 3),
                valueBoxOutput("vbox_max_pob",   width = 3),
                valueBoxOutput("vbox_min_pob",   width = 3),
                valueBoxOutput("vbox_reduccion", width = 3)
              ),
              fluidRow(
                box(title = "🗺️ Mapa de Pobreza Regional – Perú", width = 8, height = 560,
                    sliderInput("mapa_anio", "Año del mapa:",
                                min = 2004, max = 2022, value = 2022, step = 3,
                                animate = animationOptions(interval = 1500),
                                width = "100%", sep = ""),
                    leafletOutput("mapa_peru", height = 440)),
                box(title = "🏆 Ranking Regiones", width = 4, height = 560,
                    plotlyOutput("ranking_barras", height = 490))
              )
      ),
      
      # TAB 2: TENDENCIAS
      tabItem(tabName = "tendencias",
              fluidRow(
                box(title = "📈 Evolución histórica de la pobreza por región",
                    width = 12, height = 520,
                    plotlyOutput("lineas_tendencia", height = 460))
              ),
              fluidRow(
                box(title = "🔥 Heatmap: Pobreza por región y año",
                    width = 7, height = 440,
                    plotlyOutput("heatmap_pobreza", height = 380)),
                box(title = "📦 Distribución por zona geográfica",
                    width = 5, height = 440,
                    plotlyOutput("boxplot_zonas", height = 380))
              )
      ),
      
      # TAB 3: PROYECCIONES
      tabItem(tabName = "proyecc",
              fluidRow(
                box(title = "🔮 Proyecciones 2025–2031", width = 12, height = 500,
                    pickerInput("proj_regiones", "Regiones a proyectar:",
                                choices  = regiones_peru,
                                selected = c("Lima","Cajamarca","Huancavelica","Loreto","Arequipa"),
                                multiple = TRUE,
                                options  = list(`actions-box` = TRUE,
                                                style = "btn-outline-warning btn-sm",
                                                `selected-text-format` = "count > 4",
                                                `count-selected-text` = "{0} regiones"),
                                inline = TRUE),
                    plotlyOutput("grafico_proyecc", height = 400))
              ),
              fluidRow(
                box(title = "📐 Velocidad de reducción", width = 6, height = 420,
                    plotlyOutput("regresion_vel", height = 360)),
                box(title = "🎯 Metas ODS 2030", width = 6, height = 420,
                    plotlyOutput("ods_distancia", height = 360))
              )
      ),
      
      # TAB 4: GAPMINDER
      tabItem(tabName = "gapminder",
              fluidRow(
                box(title = "🫧 Burbuja Gapminder – PIB vs Esperanza de Vida (Latam)",
                    width = 12, height = 560,
                    sliderInput("gap_anio", "Año:",
                                min = 1952, max = 2007, value = 2007, step = 5,
                                animate = animationOptions(interval = 800), width = "60%", sep = ""),
                    plotlyOutput("burbuja_gapminder", height = 440))
              ),
              fluidRow(
                box(title = "📉 Perú: Trayectoria histórica Gapminder",
                    width = 6, height = 400,
                    plotlyOutput("peru_trayectoria", height = 340)),
                box(title = "🌎 Comparativa Latam", width = 6, height = 400,
                    plotlyOutput("latam_comparativa", height = 340))
              )
      ),
      
      # TAB 5: CORRELACIONES
      tabItem(tabName = "correl",
              fluidRow(
                box(title = "🔗 PIB per cápita vs Pobreza", width = 6, height = 460,
                    plotlyOutput("scatter_pib_pob", height = 400)),
                box(title = "📊 Esperanza de vida vs Pobreza", width = 6, height = 460,
                    plotlyOutput("scatter_lifeexp", height = 400))
              ),
              fluidRow(
                box(title = "🗺️ Reducción acumulada 2004–2022", width = 7, height = 420,
                    plotlyOutput("lollipop_reduccion", height = 360)),
                box(title = "📌 Estadísticos de regresión", width = 5, height = 420,
                    DTOutput("tabla_regresion"))
              )
      ),
      
      # TAB 6: DATOS
      tabItem(tabName = "datos",
              fluidRow(
                box(title = "📊 Datos regionales completos", width = 12,
                    DTOutput("tabla_datos"))
              )
      )
    )
  )
)

# ──────────────────────────────────────────────────────────────
# 4. SERVER
# ──────────────────────────────────────────────────────────────

server <- function(input, output, session) {
  
  datos_filtrados <- reactive({
    regional_df %>%
      filter(region %in% input$sel_regiones,
             zona   %in% input$sel_zonas,
             anio   >= input$sel_anio[1],
             anio   <= input$sel_anio[2])
  })
  
  datos_proj_filtrados <- reactive({
    regional_con_proj %>%
      filter(region %in% input$sel_regiones,
             zona   %in% input$sel_zonas,
             anio   >= input$sel_anio[1],
             anio   <= input$sel_anio[2])
  })
  
  datos_mapa <- reactive({
    regional_df %>%
      filter(anio == input$mapa_anio,
             region %in% input$sel_regiones)
  })
  
  output$vbox_nacional <- renderValueBox({
    prom <- regional_df %>% filter(anio == 2022) %>% pull(pobreza) %>% mean()
    valueBox(paste0(round(prom,1), "%"), "Pobreza promedio 2022",
             icon = icon("percent"), color = "yellow")
  })
  
  output$vbox_max_pob <- renderValueBox({
    d <- regional_df %>% filter(anio == 2022) %>% slice_max(pobreza, n=1)
    valueBox(paste0(d$region, ": ", d$pobreza, "%"), "Mayor pobreza",
             icon = icon("arrow-up"), color = "red")
  })
  
  output$vbox_min_pob <- renderValueBox({
    d <- regional_df %>% filter(anio == 2022) %>% slice_min(pobreza, n=1)
    valueBox(paste0(d$region, ": ", d$pobreza, "%"), "Menor pobreza",
             icon = icon("arrow-down"), color = "green")
  })
  
  output$vbox_reduccion <- renderValueBox({
    red <- regional_df %>%
      filter(anio %in% c(2004,2022)) %>%
      group_by(anio) %>% summarise(m = mean(pobreza)) %>%
      summarise(r = diff(rev(m))) %>% pull(r)
    valueBox(paste0(round(abs(red),1), " pp"), "Reducción 2004–2022",
             icon = icon("chart-line"), color = "blue")
  })
  
  output$mapa_peru <- renderLeaflet({
    d <- datos_mapa()
    pal <- colorNumeric(palette = c("#00ff88","#ffdd00","#ff4444"),
                        domain = c(0,85), reverse = FALSE)
    leaflet(d) %>%
      addProviderTiles("CartoDB.DarkMatter") %>%
      addCircleMarkers(
        lng = ~lng, lat = ~lat,
        radius = ~sqrt(pobreza) * 2.5,
        color  = ~pal(pobreza),
        fillColor = ~pal(pobreza),
        fillOpacity = 0.85, weight = 2, opacity = 1,
        popup = ~paste0(
          "<div style='background:#1a1a2e;color:#fff;padding:10px;border-radius:8px;'>",
          "<b style='color:#FFD700;font-size:14px;'>", region, "</b><br/>",
          "<span style='color:#aaa;'>Zona: ", zona, "</span><br/>",
          "<b>", pobreza, "%</b> de pobreza<br/>",
          "<span style='color:#aaa;font-size:11px;'>Año: ", anio, "</span>",
          "</div>"
        ),
        label = ~paste0(region, ": ", pobreza, "%")
      ) %>%
      addLegend("bottomright", pal = pal, values = ~pobreza,
                title = "Tasa pobreza (%)", opacity = 0.8) %>%
      setView(lng = -75.5, lat = -9.5, zoom = 5)
  })
  
  output$ranking_barras <- renderPlotly({
    d <- regional_df %>% filter(anio == 2022) %>%
      filter(region %in% input$sel_regiones) %>%
      arrange(desc(pobreza)) %>%
      mutate(region = factor(region, levels = rev(region)))
    p <- ggplot(d, aes(x = pobreza, y = region, fill = pobreza,
                       text = paste0(region, ": ", pobreza, "%"))) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = paste0(pobreza, "%")), hjust = -0.1, color = "white", size = 3) +
      scale_fill_gradient(low = "#00e676", high = "#f44336") +
      scale_x_continuous(limits = c(0, 55)) +
      labs(x = "Tasa de pobreza (%)", y = NULL, title = "Pobreza por región (2022)") +
      tema_dashboard
    ggplotly(p, tooltip = "text") %>%
      layout(paper_bgcolor = "#16213e", plot_bgcolor = "#16213e", font = list(color = "#e0e0e0"))
  })
  
  output$lineas_tendencia <- renderPlotly({
    d <- datos_filtrados()
    dproj <- if (input$mostrar_proj) {
      regional_con_proj %>%
        filter(region %in% input$sel_regiones, zona %in% input$sel_zonas,
               tipo == "Proyección", anio <= input$sel_anio[2])
    } else NULL
    p <- ggplot(d, aes(x = anio, y = pobreza, color = region, group = region,
                       text = paste0(region, " (", anio, "): ", pobreza, "%"))) +
      geom_line(linewidth = 1.2, alpha = 0.85) +
      geom_point(size = 2.5) +
      scale_color_manual(values = colorRampPalette(
        c("#FFD700","#FF6B6B","#4ECDC4","#45B7D1","#96CEB4","#FFEAA7","#DDA0DD",
          "#98D8C8","#F7DC6F","#BB8FCE","#85C1E9","#82E0AA","#F0B27A","#EC7063",
          "#AED6F1","#A9DFBF","#FAD7A0","#D2B4DE","#A3E4D7","#F9E79F",
          "#ABB2B9","#EDBB99","#A8D8EA","#AA96DA","#FCBAD3"))(25)) +
      scale_y_continuous(labels = function(x) paste0(x, "%")) +
      labs(x = "Año", y = "Tasa de pobreza", title = "Evolución de la pobreza 2004–2022", color = "Región") +
      tema_dashboard
    if (!is.null(dproj) && nrow(dproj) > 0) {
      p <- p + geom_line(data = dproj, aes(x = anio, y = pobreza, group = region),
                         linetype = "dashed", linewidth = 0.9, alpha = 0.6)
    }
    ggplotly(p, tooltip = "text") %>%
      layout(paper_bgcolor = "#16213e", plot_bgcolor = "#16213e",
             font = list(color = "#e0e0e0"), legend = list(font = list(size = 9)))
  })
  
  output$heatmap_pobreza <- renderPlotly({
    d <- regional_df %>% filter(region %in% input$sel_regiones, zona %in% input$sel_zonas)
    p <- ggplot(d, aes(x = factor(anio), y = region, fill = pobreza,
                       text = paste0(region, " (", anio, "): ", pobreza, "%"))) +
      geom_tile(color = "#1a1a2e", linewidth = 0.3) +
      scale_fill_gradient2(low = "#00e676", mid = "#ffdd00", high = "#f44336",
                           midpoint = 40, name = "Pobreza %") +
      labs(x = "Año", y = NULL, title = "Heatmap de pobreza") +
      tema_dashboard + theme(axis.text.y = element_text(size = 9))
    ggplotly(p, tooltip = "text") %>%
      layout(paper_bgcolor = "#16213e", plot_bgcolor = "#16213e", font = list(color = "#e0e0e0"))
  })
  
  output$boxplot_zonas <- renderPlotly({
    d <- datos_filtrados()
    p <- ggplot(d, aes(x = zona, y = pobreza, fill = zona,
                       text = paste0(zona, ": ", round(pobreza,1), "%"))) +
      geom_boxplot(alpha = 0.8, outlier.color = "#FFD700", outlier.size = 2) +
      geom_jitter(width = 0.15, alpha = 0.4, color = "white", size = 1) +
      scale_fill_manual(values = colores_zona) +
      scale_y_continuous(labels = function(x) paste0(x, "%")) +
      labs(x = NULL, y = "Tasa de pobreza", title = "Distribución por zona") +
      tema_dashboard + theme(legend.position = "none", axis.text.x = element_text(size = 9, angle = 20, hjust = 1))
    ggplotly(p, tooltip = "text") %>%
      layout(paper_bgcolor = "#16213e", plot_bgcolor = "#16213e", font = list(color = "#e0e0e0"))
  })
  
  output$grafico_proyecc <- renderPlotly({
    regs <- input$proj_regiones
    hist_d <- regional_df %>% filter(region %in% regs)
    proj_d <- regional_con_proj %>% filter(region %in% regs, tipo == "Proyección")
    paleta <- setNames(
      colorRampPalette(c("#FFD700","#FF6B6B","#4ECDC4","#45B7D1","#96CEB4",
                         "#DDA0DD","#98D8C8","#F7DC6F","#BB8FCE","#85C1E9"))(length(regs)), regs)
    p <- ggplot() +
      geom_ribbon(data = proj_d, aes(x = anio, ymin = lwr, ymax = upr, fill = region), alpha = 0.15) +
      geom_line(data = hist_d, aes(x = anio, y = pobreza, color = region, group = region,
                                   text = paste0(region, " (", anio, "): ", pobreza, "%")), linewidth = 1.3) +
      geom_point(data = hist_d, aes(x = anio, y = pobreza, color = region), size = 2) +
      geom_line(data = proj_d, aes(x = anio, y = pobreza, color = region, group = region),
                linetype = "dashed", linewidth = 1.1, alpha = 0.85) +
      geom_vline(xintercept = 2022, linetype = "dotted", color = "#FFD700", linewidth = 0.8) +
      annotate("text", x = 2022.5, y = 75, label = "▶ Proyección", color = "#FFD700", size = 3.5, hjust = 0) +
      scale_color_manual(values = paleta) + scale_fill_manual(values = paleta) +
      scale_y_continuous(labels = function(x) paste0(x, "%")) +
      labs(x = "Año", y = "Tasa de pobreza", title = "Proyección 2025–2031", color = "Región", fill = "Región") +
      tema_dashboard
    ggplotly(p, tooltip = "text") %>%
      layout(paper_bgcolor = "#16213e", plot_bgcolor = "#16213e", font = list(color = "#e0e0e0"))
  })
  
  output$regresion_vel <- renderPlotly({
    modelos <- regional_df %>%
      filter(region %in% input$sel_regiones) %>%
      group_by(region, zona) %>%
      summarise(pendiente = coef(lm(pobreza ~ anio))[2],
                r2 = summary(lm(pobreza ~ anio))$r.squared, .groups = "drop") %>%
      arrange(pendiente)
    p <- ggplot(modelos, aes(x = reorder(region, pendiente), y = pendiente, fill = zona, color = zona,
                             text = paste0(region, "<br>Reducción: ", round(pendiente,2), " pp/año<br>R²: ", round(r2,3)))) +
      geom_col(alpha = 0.85) +
      geom_hline(yintercept = 0, color = "white", linewidth = 0.5) +
      scale_fill_manual(values = colores_zona) + scale_color_manual(values = colores_zona) +
      coord_flip() +
      labs(x = NULL, y = "pp por año", title = "Velocidad de reducción de pobreza", fill = "Zona", color = "Zona") +
      tema_dashboard + theme(axis.text.y = element_text(size = 9))
    ggplotly(p, tooltip = "text") %>%
      layout(paper_bgcolor = "#16213e", plot_bgcolor = "#16213e", font = list(color = "#e0e0e0"))
  })
  
  output$ods_distancia <- renderPlotly({
    meta_ods <- 10
    d <- regional_df %>%
      filter(region %in% input$sel_regiones, anio == 2022) %>%
      mutate(distancia = pobreza - meta_ods, cumple = pobreza <= meta_ods) %>%
      arrange(desc(distancia))
    p <- ggplot(d, aes(x = reorder(region, distancia), y = distancia, fill = cumple,
                       text = paste0(region, "<br>Pobreza 2022: ", pobreza, "%<br>Distancia: +", round(distancia,1), " pp"))) +
      geom_col(alpha = 0.85) +
      geom_hline(yintercept = 0, color = "#FFD700", linewidth = 1, linetype = "dashed") +
      scale_fill_manual(values = c("TRUE"="#00e676","FALSE"="#f44336"), labels = c("TRUE"="✓ Cumple","FALSE"="✗ No cumple")) +
      coord_flip() +
      labs(x = NULL, y = "pp sobre la meta (10%)", title = "Distancia a la Meta ODS 2030", fill = NULL) +
      tema_dashboard + theme(axis.text.y = element_text(size = 9))
    ggplotly(p, tooltip = "text") %>%
      layout(paper_bgcolor = "#16213e", plot_bgcolor = "#16213e", font = list(color = "#e0e0e0"))
  })
  
  output$burbuja_gapminder <- renderPlotly({
    d <- gapminder_latam %>% filter(year == input$gap_anio)
    p <- ggplot(d, aes(x = gdpPercap, y = lifeExp, size = pop, color = country,
                       text = paste0("<b>", country, "</b><br>PIB/cápita: $", round(gdpPercap),
                                     "<br>Esp. vida: ", round(lifeExp,1), " años<br>Población: ", scales::comma(pop)))) +
      geom_point(alpha = 0.8) +
      geom_text(aes(label = country), vjust = -1.2, size = 3.5, color = "white") +
      scale_x_log10(labels = scales::dollar_format()) +
      scale_size(range = c(4, 25)) +
      scale_color_manual(values = colorRampPalette(
        c("#FFD700","#FF6B6B","#4ECDC4","#45B7D1","#96CEB4","#DDA0DD",
          "#98D8C8","#F7DC6F","#BB8FCE","#85C1E9"))(10)) +
      labs(x = "PIB per cápita (escala log)", y = "Esperanza de vida",
           title = paste("Gapminder –", input$gap_anio), size = "Población") +
      tema_dashboard + theme(legend.position = "none")
    ggplotly(p, tooltip = "text") %>%
      layout(paper_bgcolor = "#16213e", plot_bgcolor = "#16213e", font = list(color = "#e0e0e0"))
  })
  
  output$peru_trayectoria <- renderPlotly({
    p <- ggplot(gapminder_peru, aes(x = gdpPercap, y = lifeExp,
                                    text = paste0("Año: ", year, "<br>PIB: $", round(gdpPercap),
                                                  "<br>Esp. vida: ", round(lifeExp,1)))) +
      geom_path(arrow = arrow(length = unit(0.3,"cm"), type = "closed"), color = "#FFD700", linewidth = 1.5) +
      geom_point(aes(color = year), size = 4) +
      geom_text(aes(label = year), vjust = -1, color = "white", size = 3) +
      scale_color_viridis_c(option = "plasma") +
      scale_x_continuous(labels = scales::dollar_format()) +
      labs(x = "PIB per cápita (USD)", y = "Esperanza de vida",
           title = "Trayectoria histórica – Perú (Gapminder)", color = "Año") +
      tema_dashboard
    ggplotly(p, tooltip = "text") %>%
      layout(paper_bgcolor = "#16213e", plot_bgcolor = "#16213e", font = list(color = "#e0e0e0"))
  })
  
  output$latam_comparativa <- renderPlotly({
    d <- gapminder_latam %>% filter(year == 2007) %>%
      mutate(pob_est = round(100 - (lifeExp - 40) * 1.8, 1))
    p <- ggplot(d, aes(x = reorder(country, -gdpPercap), y = gdpPercap, fill = pob_est,
                       text = paste0(country, "<br>PIB: $", round(gdpPercap), "<br>Pobreza est: ", pob_est, "%"))) +
      geom_col(alpha = 0.85) +
      scale_fill_gradient(low = "#00e676", high = "#f44336", name = "Pobreza est. %") +
      scale_y_continuous(labels = scales::dollar_format()) +
      labs(x = NULL, y = "PIB per cápita (USD)", title = "PIB per cápita Latam (2007)") +
      tema_dashboard + theme(axis.text.x = element_text(angle = 35, hjust = 1, size = 9))
    ggplotly(p, tooltip = "text") %>%
      layout(paper_bgcolor = "#16213e", plot_bgcolor = "#16213e", font = list(color = "#e0e0e0"))
  })
  
  output$scatter_pib_pob <- renderPlotly({
    d <- gapminder_latam %>% mutate(pobreza = 100 - (lifeExp - 40) * 1.8)
    p <- ggplot(d, aes(x = log10(gdpPercap), y = pobreza, color = country,
                       text = paste0(country, " (", year, ")<br>PIB: $", round(gdpPercap),
                                     "<br>Pobreza: ", round(pobreza,1), "%"))) +
      geom_point(aes(size = pop), alpha = 0.7) +
      geom_smooth(method = "lm", se = TRUE, color = "#FFD700", fill = "#FFD700", alpha = 0.15, linewidth = 1.2) +
      scale_color_manual(values = colorRampPalette(
        c("#FFD700","#FF6B6B","#4ECDC4","#45B7D1","#96CEB4","#DDA0DD",
          "#98D8C8","#F7DC6F","#BB8FCE","#85C1E9"))(10)) +
      scale_size(range = c(2, 12)) +
      labs(x = "log10(PIB per cápita)", y = "Pobreza estimada (%)", title = "PIB per cápita vs Pobreza (Latam)") +
      tema_dashboard + theme(legend.position = "none")
    ggplotly(p, tooltip = "text") %>%
      layout(paper_bgcolor = "#16213e", plot_bgcolor = "#16213e", font = list(color = "#e0e0e0"))
  })
  
  output$scatter_lifeexp <- renderPlotly({
    d <- gapminder_latam %>% mutate(pobreza = 100 - (lifeExp - 40) * 1.8)
    p <- ggplot(d, aes(x = lifeExp, y = pobreza, color = country,
                       text = paste0(country, " (", year, ")<br>Esp. vida: ", round(lifeExp,1),
                                     "<br>Pobreza: ", round(pobreza,1), "%"))) +
      geom_point(aes(size = pop), alpha = 0.7) +
      geom_smooth(method = "lm", se = TRUE, color = "#4ECDC4", fill = "#4ECDC4", alpha = 0.15, linewidth = 1.2) +
      scale_color_manual(values = colorRampPalette(
        c("#FFD700","#FF6B6B","#4ECDC4","#45B7D1","#96CEB4","#DDA0DD",
          "#98D8C8","#F7DC6F","#BB8FCE","#85C1E9"))(10)) +
      scale_size(range = c(2, 12)) +
      labs(x = "Esperanza de vida (años)", y = "Pobreza estimada (%)", title = "Esperanza de vida vs Pobreza") +
      tema_dashboard + theme(legend.position = "none")
    ggplotly(p, tooltip = "text") %>%
      layout(paper_bgcolor = "#16213e", plot_bgcolor = "#16213e", font = list(color = "#e0e0e0"))
  })
  
  output$lollipop_reduccion <- renderPlotly({
    d <- regional_df %>%
      filter(region %in% input$sel_regiones, anio %in% c(2004, 2022)) %>%
      pivot_wider(id_cols = c(region, zona), names_from = anio, values_from = pobreza, names_prefix = "y") %>%
      mutate(reduccion = y2004 - y2022) %>%
      arrange(reduccion)
    p <- ggplot(d, aes(x = reduccion, y = reorder(region, reduccion), color = zona,
                       text = paste0(region, "<br>2004: ", y2004, "%<br>2022: ", y2022,
                                     "%<br>Reducción: ", round(reduccion,1), " pp"))) +
      geom_segment(aes(x = 0, xend = reduccion, y = reorder(region, reduccion),
                       yend = reorder(region, reduccion)), color = "#3a3a5a", linewidth = 1) +
      geom_point(size = 4, alpha = 0.9) +
      geom_vline(xintercept = 0, color = "white", linewidth = 0.5) +
      scale_color_manual(values = colores_zona) +
      labs(x = "Reducción de pobreza (pp)", y = NULL, title = "Reducción acumulada 2004–2022", color = "Zona") +
      tema_dashboard + theme(axis.text.y = element_text(size = 9))
    ggplotly(p, tooltip = "text") %>%
      layout(paper_bgcolor = "#16213e", plot_bgcolor = "#16213e", font = list(color = "#e0e0e0"))
  })
  
  output$tabla_regresion <- renderDT({
    modelos <- regional_df %>%
      filter(region %in% input$sel_regiones) %>%
      group_by(region) %>%
      summarise(Pendiente = round(coef(lm(pobreza ~ anio))[2], 3),
                Intercepto = round(coef(lm(pobreza ~ anio))[1], 1),
                R2 = round(summary(lm(pobreza ~ anio))$r.squared, 3), .groups = "drop") %>%
      arrange(Pendiente)
    datatable(modelos,
              options = list(pageLength = 10, dom = "tp", scrollY = "250px",
                             columnDefs = list(list(className = "dt-center", targets = "_all"))),
              rownames = FALSE, style = "bootstrap4") %>%
      formatStyle(columns = "Pendiente",
                  backgroundColor = styleInterval(c(-3, -1.5, 0), c("#1b4d3e","#2d6a4f","#74c69d","#d62828")),
                  color = "white") %>%
      formatStyle(columns = "R2",
                  background = styleColorBar(c(0,1), "#FFD700"),
                  backgroundSize = "100% 80%", backgroundRepeat = "no-repeat", backgroundPosition = "center")
  })
  
  output$tabla_datos <- renderDT({
    d <- datos_filtrados() %>%
      select(Región = region, Zona = zona, Año = anio, `Tasa Pobreza (%)` = pobreza)
    datatable(d, filter = "top",
              options = list(pageLength = 15, scrollY = "400px", dom = "Bfrtip", buttons = c("csv","excel")),
              extensions = "Buttons", rownames = FALSE, style = "bootstrap4") %>%
      formatStyle("Tasa Pobreza (%)",
                  backgroundColor = styleInterval(c(20, 40, 60), c("#1b4d3e","#74c69d","#f4a261","#d62828")),
                  color = "white")
  })
}

# ──────────────────────────────────────────────────────────────
# 5. LANZAR APP
# ──────────────────────────────────────────────────────────────

shinyApp(ui = ui, server = server)
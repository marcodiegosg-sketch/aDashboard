# =============================================================================
# GAPMINDER: GLOBAL DATA ENGINE
# Aplicación Shiny completa que replica y extiende los paneles de Gapminder
# presentados en los archivos HTML. Utiliza datos reales del paquete 'gapminder'
# y visualizaciones interactivas con plotly y ggplot2.
# =============================================================================

# ----------------------------- Cargar librerías -----------------------------
library(shiny)         # Framework de aplicaciones web
library(gapminder)     # Datos de Gapminder (esperanza de vida, PIB, población)
library(dplyr)         # Manipulación de datos
library(ggplot2)       # Gráficos base
library(plotly)        # Gráficos interactivos
library(bslib)         # Temas y componentes de Bootstrap para Shiny
library(DT)            # Tablas interactivas (opcional para reports)

# ----------------------------- Preparación de datos -------------------------
# Los datos 'gapminder' contienen: country, continent, year, lifeExp, pop, gdpPercap
# Creamos algunas variables adicionales útiles para los paneles.
data("gapminder")

# Resumen global para las métricas de la barra superior (último año disponible)
latest_year <- max(gapminder$year)
global_latest <- gapminder %>% filter(year == latest_year)

total_population <- sum(global_latest$pop) / 1e9  # en miles de millones
avg_life_exp <- mean(global_latest$lifeExp)
avg_gdp_per_cap <- mean(global_latest$gdpPercap)

# Datos para el gráfico de correlación (Health vs Wealth) en todos los años
correlation_data <- gapminder %>%
  mutate(gdp_log = log10(gdpPercap))  # escala logarítmica para el eje X

# Datos para tendencias regionales (child mortality no está en gapminder, 
# pero usaremos lifeExp como proxy de salud y calcularemos una métrica inversa)
# Creamos una columna 'child_mortality_approx' simulada (inversa de lifeExp)
# para fines demostrativos. En un caso real se usarían datos reales.
trend_data <- gapminder %>%
  mutate(child_mortality_approx = 100 - lifeExp + rnorm(n(), sd = 2)) %>%
  filter(child_mortality_approx >= 0)  # valores positivos

# Datos para el panel de país específico: usaremos Brasil como ejemplo,
# pero el usuario podrá seleccionar cualquier país.
country_data <- gapminder %>% filter(country == "Brazil")

# ----------------------------- Funciones auxiliares -------------------------
# Función para generar el gráfico de burbujas (correlación salud-riqueza)
# con interactividad plotly.
create_bubble_chart <- function(data, year_selected, selected_regions = NULL) {
  df <- data %>% filter(year == year_selected)
  
  # Filtrar por regiones (continentes) si se seleccionaron
  if (!is.null(selected_regions) && length(selected_regions) > 0) {
    df <- df %>% filter(continent %in% selected_regions)
  }
  
  # Asignar colores por continente
  continent_colors <- c(
    "Africa" = "#ffb869",      # terciario
    "Americas" = "#4cd7f6",    # secundario
    "Asia" = "#ffb869",        # terciario (ajustable)
    "Europe" = "#d0bcff",      # primario
    "Oceania" = "#d0bcff"      # primario
  )
  
  p <- plot_ly(
    df, x = ~gdpPercap, y = ~lifeExp, size = ~pop,
    color = ~continent, colors = continent_colors,
    text = ~paste("País:", country,
                  "<br>PIB per cápita:", round(gdpPercap, 0),
                  "<br>Esperanza de vida:", round(lifeExp, 1),
                  "<br>Población:", format(pop, big.mark = ",")),
    hoverinfo = "text",
    type = 'scatter', mode = 'markers',
    marker = list(opacity = 0.7, sizeref = 2.*max(df$pop)/1e7, sizemin = 5)
  ) %>%
    layout(
      xaxis = list(title = "Ingreso per cápita (GDP, USD)", type = "log"),
      yaxis = list(title = "Esperanza de vida (años)", range = c(30, 90)),
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)",
      font = list(color = "#e7e0ed", family = "Hanken Grotesk"),
      title = list(text = paste("Salud vs Riqueza -", year_selected),
                   font = list(color = "#d0bcff"))
    ) %>%
    config(displayModeBar = TRUE, displaylogo = FALSE)
  
  return(p)
}

# Función para gráfico de tendencias regionales (líneas múltiples)
create_trend_chart <- function(data, indicator = "lifeExp", regions = NULL) {
  if (indicator == "lifeExp") {
    y_label <- "Esperanza de vida (años)"
    y_col <- "lifeExp"
  } else if (indicator == "child_mortality_approx") {
    y_label <- "Mortalidad infantil (por 1000 nacimientos, aprox.)"
    y_col <- "child_mortality_approx"
  } else {
    y_label <- "PIB per cápita (USD)"
    y_col <- "gdpPercap"
  }
  
  df <- data %>%
    group_by(continent, year) %>%
    summarise(value = mean(!!sym(y_col), na.rm = TRUE), .groups = "drop")
  
  if (!is.null(regions) && length(regions) > 0) {
    df <- df %>% filter(continent %in% regions)
  }
  
  p <- ggplot(df, aes(x = year, y = value, color = continent)) +
    geom_line(size = 1.2) +
    geom_point(size = 2) +
    scale_color_manual(values = c(
      "Africa" = "#ffb869",
      "Americas" = "#4cd7f6",
      "Asia" = "#ffb869",
      "Europe" = "#d0bcff",
      "Oceania" = "#d0bcff"
    )) +
    labs(x = "Año", y = y_label, color = "Región") +
    theme_minimal(base_family = "Hanken Grotesk") +
    theme(
      plot.background = element_rect(fill = "transparent", color = NA),
      panel.background = element_rect(fill = "transparent", color = NA),
      panel.grid.major = element_line(color = "rgba(255,255,255,0.05)"),
      panel.grid.minor = element_blank(),
      axis.text = element_text(color = "#e7e0ed"),
      axis.title = element_text(color = "#e7e0ed"),
      legend.text = element_text(color = "#e7e0ed"),
      legend.title = element_text(color = "#e7e0ed"),
      plot.title = element_text(color = "#d0bcff", face = "bold")
    )
  
  ggplotly(p, tooltip = c("x", "y", "colour")) %>%
    layout(paper_bgcolor = "rgba(0,0,0,0)",
           plot_bgcolor = "rgba(0,0,0,0)",
           font = list(color = "#e7e0ed"))
}

# Función para generar el gráfico de evolución de un país específico
country_evolution_chart <- function(data, country_name, metric = "lifeExp") {
  df <- data %>% filter(country == country_name)
  
  if (metric == "lifeExp") {
    y_lab <- "Esperanza de vida (años)"
    y_col <- "lifeExp"
  } else if (metric == "gdpPercap") {
    y_lab <- "PIB per cápita (USD)"
    y_col <- "gdpPercap"
  } else {
    y_lab <- "Población"
    y_col <- "pop"
  }
  
  p <- ggplot(df, aes(x = year, y = !!sym(y_col))) +
    geom_line(color = "#4cd7f6", size = 1.5) +
    geom_point(color = "#d0bcff", size = 2) +
    labs(x = "Año", y = y_lab, title = paste(country_name)) +
    theme_minimal(base_family = "Hanken Grotesk") +
    theme(
      plot.background = element_rect(fill = "transparent", color = NA),
      panel.background = element_rect(fill = "transparent", color = NA),
      panel.grid.major = element_line(color = "rgba(255,255,255,0.05)"),
      panel.grid.minor = element_blank(),
      axis.text = element_text(color = "#e7e0ed"),
      axis.title = element_text(color = "#e7e0ed"),
      plot.title = element_text(color = "#d0bcff", face = "bold")
    )
  
  ggplotly(p, tooltip = c("x", "y")) %>%
    layout(paper_bgcolor = "rgba(0,0,0,0)",
           plot_bgcolor = "rgba(0,0,0,0)",
           font = list(color = "#e7e0ed"))
}

# ----------------------------- Definición de UI (Interfaz) ------------------
# Usamos bslib para un tema oscuro personalizado que emula los colores del HTML.
custom_theme <- bs_theme(
  version = 5,
  bg = "#15121b",           # fondo principal
  fg = "#e7e0ed",          # texto principal
  primary = "#d0bcff",     # primario (púrpura)
  secondary = "#4cd7f6",   # secundario (cian)
  success = "#28a745",
  info = "#03b5d3",
  warning = "#ffb869",
  danger = "#ffb4ab",
  base_font = font_google("Hanken Grotesk"),
  heading_font = font_google("Syne"),
  code_font = font_google("JetBrains Mono")
)

# Añadimos CSS personalizado para replicar el glassmorphism y otros detalles
custom_css <- "
@import url('https://fonts.googleapis.com/css2?family=Material+Symbols+Outlined:wght,FILL@100..700,0..1');
.material-symbols-outlined {
  font-variation-settings: 'FILL' 0, 'wght' 400, 'GRAD' 0, 'opsz' 24;
  vertical-align: middle;
}
.glass-panel {
  background: rgba(33, 30, 39, 0.6);
  backdrop-filter: blur(24px);
  border: 1px solid rgba(255, 255, 255, 0.1);
  border-radius: 0.75rem;
  padding: 1.5rem;
}
.neon-glow-primary {
  text-shadow: 0 0 10px rgba(208, 188, 255, 0.4);
}
.neon-glow-secondary {
  text-shadow: 0 0 15px rgba(76, 215, 246, 0.5);
}
.custom-slider::-webkit-slider-thumb {
  -webkit-appearance: none;
  appearance: none;
  width: 12px;
  height: 24px;
  background: #4cd7f6;
  cursor: pointer;
  box-shadow: 0 0 10px #4cd7f6;
  border-radius: 2px;
}
body {
  overflow-x: hidden;
}
"

ui <- navbarPage(
  title = div(
    span("GLOBAL ANALYTICS", style = "font-family: 'Syne'; font-weight: 800; letter-spacing: -0.02em; color: #d0bcff;"),
    tags$small(" V3.0", style = "color: #958ea0; margin-left: 8px;")
  ),
  theme = custom_theme,
  id = "navbar",
  header = tags$head(
    tags$style(HTML(custom_css)),
    tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Material+Symbols+Outlined:wght,FILL@100..700,0..1"),
    tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Syne:wght@700;800&family=JetBrains+Mono:wght@500;600&family=Hanken+Grotesk:wght@400;500;600&display=swap")
  ),
  # ----------------------- Panel: Global Overview ---------------------------
  tabPanel(
    "Overview",
    icon = icon("globe"),
    # Barra de métricas globales (estilo dashboard)
    fluidRow(
      column(12,
             div(class = "glass-panel", style = "margin-bottom: 24px; display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap;",
                 div(
                   tags$small(class = "text-muted", "Población total"),
                   h3(class = "neon-glow-primary", paste0(round(total_population, 1), "B"))
                 ),
                 div(
                   tags$small(class = "text-muted", "Esperanza de vida media"),
                   h3(class = "neon-glow-secondary", paste0(round(avg_life_exp, 1), " años"))
                 ),
                 div(
                   tags$small(class = "text-muted", "GDP per cápita global"),
                   h3(class = "neon-glow-primary", paste0("$", round(avg_gdp_per_cap / 1000, 1), "k"))
                 ),
                 actionButton("export_btn", "EXPORT DATASET", 
                              class = "btn-primary", 
                              style = "background-color: #d0bcff; color: #3c0091; font-weight: bold;")
             )
      )
    ),
    # Sidebar de filtros + visualización principal
    fluidRow(
      column(3,
             div(class = "glass-panel",
                 h4("Filtros", class = "text-secondary"),
                 checkboxGroupInput("overview_regions", "Regiones",
                                    choices = unique(gapminder$continent),
                                    selected = unique(gapminder$continent)),
                 sliderInput("overview_year", "Año", 
                             min = min(gapminder$year), max = max(gapminder$year),
                             value = max(gapminder$year), step = 5, sep = ""),
                 br(),
                 div(class = "p-3 bg-primary/10 rounded", 
                     HTML('<span class="material-symbols-outlined">insight</span> 
                   <small>"Los datos muestran un progreso real en salud y riqueza."</small>'),
                     tags$br(),
                     tags$small("— GAPMINDER INSIGHT", class = "text-muted")
                 )
             )
      ),
      column(9,
             div(class = "glass-panel", style = "height: 600px;",
                 plotlyOutput("bubble_chart", height = "100%")
             )
      )
    )
  ),
  # -------------------- Panel: Correlation Analysis -------------------------
  tabPanel(
    "Análisis de Correlación",
    icon = icon("chart-line"),
    fluidRow(
      column(3,
             div(class = "glass-panel",
                 h4("Controles", class = "text-secondary"),
                 selectInput("corr_y", "Eje Y (Salud)", 
                             choices = c("Esperanza de vida" = "lifeExp",
                                         "Mortalidad infantil (aprox.)" = "child_mortality_approx"),
                             selected = "lifeExp"),
                 selectInput("corr_x", "Eje X (Economía)", 
                             choices = c("GDP per cápita (log)" = "gdp_log"),
                             selected = "gdp_log"),
                 selectInput("corr_size", "Tamaño de burbuja", 
                             choices = c("Población" = "pop"),
                             selected = "pop"),
                 checkboxGroupInput("corr_regions", "Regiones",
                                    choices = unique(gapminder$continent),
                                    selected = unique(gapminder$continent)),
                 actionButton("corr_export", "EXPORT DATA", class = "btn-primary w-100")
             )
      ),
      column(9,
             div(class = "glass-panel", style = "height: 700px;",
                 plotlyOutput("correlation_plot", height = "100%")
             )
      )
    )
  ),
  # ----------------------- Panel: Country Spotlight -------------------------
  tabPanel(
    "País Destacado",
    icon = icon("flag"),
    fluidRow(
      column(12,
             div(class = "glass-panel", style = "margin-bottom: 24px;",
                 h2("Brasil: Potencia continental", class = "neon-glow-primary"),
                 p("Un análisis profundo de la evolución demográfica, económica y de salud de Brasil a lo largo del tiempo.")
             )
      )
    ),
    fluidRow(
      column(6,
             div(class = "glass-panel",
                 selectInput("country_metric", "Métrica a visualizar",
                             choices = c("Esperanza de vida" = "lifeExp",
                                         "PIB per cápita" = "gdpPercap",
                                         "Población" = "pop"),
                             selected = "lifeExp"),
                 plotlyOutput("country_chart", height = "400px")
             )
      ),
      column(6,
             div(class = "glass-panel",
                 h4("Datos históricos", class = "text-secondary"),
                 DTOutput("country_table")
             )
      )
    ),
    fluidRow(
      column(12,
             div(class = "glass-panel",
                 h4("Comparativa regional", class = "text-secondary"),
                 plotlyOutput("region_comparison", height = "300px")
             )
      )
    )
  ),
  # ----------------------- Panel: Regional Trends ---------------------------
  tabPanel(
    "Tendencias Regionales",
    icon = icon("chart-line"),
    fluidRow(
      column(3,
             div(class = "glass-panel",
                 h4("Configuración", class = "text-secondary"),
                 selectInput("trend_indicator", "Indicador",
                             choices = c("Esperanza de vida" = "lifeExp",
                                         "Mortalidad infantil (aprox.)" = "child_mortality_approx",
                                         "PIB per cápita" = "gdpPercap"),
                             selected = "lifeExp"),
                 checkboxGroupInput("trend_regions", "Regiones",
                                    choices = unique(gapminder$continent),
                                    selected = c("Europe", "Asia", "Americas")),
                 p(class = "small text-muted", "Fuente: Gapminder (datos reales)")
             )
      ),
      column(9,
             div(class = "glass-panel", style = "height: 600px;",
                 plotlyOutput("trend_chart", height = "100%")
             )
      )
    )
  ),
  # Footer común (timeline y controles)
  footer = div(
    class = "fixed-bottom bg-surface-dim/90 backdrop-blur-xl border-top border-white/5 p-3",
    style = "left: 0; right: 0; bottom: 0; z-index: 100;",
    fluidRow(
      column(12,
             div(style = "display: flex; align-items: center; justify-content: center; gap: 20px;",
                 span(class = "material-symbols-outlined text-secondary", "history_toggle_off"),
                 div(style = "flex-grow: 1; max-width: 500px;",
                     sliderInput("global_year_slider", NULL,
                                 min = min(gapminder$year), max = max(gapminder$year),
                                 value = max(gapminder$year), step = 5,
                                 width = "100%", ticks = FALSE)
                 ),
                 span(class = "material-symbols-outlined text-secondary", "play_arrow", id = "play_pause_btn", style = "cursor: pointer;")
             )
      )
    )
  )
)

# ----------------------------- Lógica del Servidor -------------------------
server <- function(input, output, session) {
  
  # Variable reactiva para el año global (sincronizada entre paneles)
  global_year <- reactiveVal(max(gapminder$year))
  
  # Observadores para sincronizar el slider global con otros inputs
  observeEvent(input$global_year_slider, {
    global_year(input$global_year_slider)
    updateSliderInput(session, "overview_year", value = input$global_year_slider)
  })
  
  observeEvent(input$overview_year, {
    global_year(input$overview_year)
    updateSliderInput(session, "global_year_slider", value = input$overview_year)
  })
  
  # Animación del timeline (Play/Pause)
  auto_invalidate <- reactiveVal(NULL)
  playing <- reactiveVal(FALSE)
  
  observeEvent(input$play_pause_btn, {
    playing(!playing())
    if (playing()) {
      # Crear un bucle de actualización cada 1 segundo
      auto_invalidate(invalidateLater(1000, session))
    } else {
      auto_invalidate(NULL)
    }
  })
  
  observe({
    if (playing()) {
      req(auto_invalidate())
      current_year <- global_year()
      next_year <- current_year + 5
      if (next_year <= max(gapminder$year)) {
        global_year(next_year)
        updateSliderInput(session, "global_year_slider", value = next_year)
        updateSliderInput(session, "overview_year", value = next_year)
      } else {
        playing(FALSE)
        auto_invalidate(NULL)
      }
    }
  })
  
  # ========== Gráfico de burbujas (Overview) ==========
  output$bubble_chart <- renderPlotly({
    create_bubble_chart(correlation_data, global_year(), input$overview_regions)
  })
  
  # ========== Gráfico de correlación (Análisis) ==========
  output$correlation_plot <- renderPlotly({
    # Para el panel de correlación usamos el mismo conjunto pero con controles propios
    df <- correlation_data %>% filter(year == global_year())
    if (!is.null(input$corr_regions) && length(input$corr_regions) > 0) {
      df <- df %>% filter(continent %in% input$corr_regions)
    }
    
    p <- plot_ly(df, x = ~gdpPercap, y = ~lifeExp, size = ~pop,
                 color = ~continent, 
                 colors = c("Africa"="#ffb869","Americas"="#4cd7f6","Asia"="#ffb869","Europe"="#d0bcff","Oceania"="#d0bcff"),
                 text = ~paste("País:", country, "<br>GDP:", round(gdpPercap,0), "<br>LifeExp:", round(lifeExp,1)),
                 hoverinfo = "text",
                 type = 'scatter', mode = 'markers') %>%
      layout(xaxis = list(title = "GDP per cápita (USD, escala log)", type = "log"),
             yaxis = list(title = "Esperanza de vida (años)"),
             paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
             font = list(color = "#e7e0ed"))
    p
  })
  
  # ========== Gráfico de país destacado (Brasil) ==========
  output$country_chart <- renderPlotly({
    country_evolution_chart(country_data, "Brazil", input$country_metric)
  })
  
  output$country_table <- renderDT({
    datatable(country_data %>% select(year, lifeExp, gdpPercap, pop) %>%
                mutate(pop = round(pop / 1e6, 1)),
              colnames = c("Año", "Esperanza vida", "PIB per cápita", "Población (M)"),
              options = list(pageLength = 10, dom = 'tp'),
              class = 'compact stripe hover row-border',
              rownames = FALSE) %>%
      formatRound(columns = "gdpPercap", digits = 0) %>%
      formatStyle(columns = 1:4, color = "#e7e0ed", backgroundColor = "transparent")
  })
  
  output$region_comparison <- renderPlotly({
    # Comparación de Brasil con el promedio de Sudamérica (filtro manual)
    south_america <- c("Argentina", "Bolivia", "Brazil", "Chile", "Colombia", 
                       "Ecuador", "Guyana", "Paraguay", "Peru", "Suriname", 
                       "Uruguay", "Venezuela")
    sa_data <- gapminder %>% filter(country %in% south_america) %>%
      group_by(year) %>% summarise(avg_lifeExp = mean(lifeExp), .groups = "drop")
    brazil_data <- gapminder %>% filter(country == "Brazil") %>%
      select(year, lifeExp)
    
    df_comp <- merge(sa_data, brazil_data, by = "year")
    p <- plot_ly(df_comp, x = ~year) %>%
      add_lines(y = ~avg_lifeExp, name = "Promedio Sudamérica", line = list(color = "#4cd7f6")) %>%
      add_lines(y = ~lifeExp, name = "Brasil", line = list(color = "#d0bcff")) %>%
      layout(yaxis = list(title = "Esperanza de vida (años)"),
             xaxis = list(title = "Año"),
             paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
             font = list(color = "#e7e0ed"))
    p
  })
  
  # ========== Gráfico de tendencias regionales ==========
  output$trend_chart <- renderPlotly({
    create_trend_chart(trend_data, input$trend_indicator, input$trend_regions)
  })
  
  # Exportación simulada (mensaje de consola o alerta)
  observeEvent(input$export_btn, {
    showNotification("Exportación de dataset iniciada (simulación).", type = "message")
  })
  observeEvent(input$corr_export, {
    showNotification("Datos de correlación exportados (simulación).", type = "message")
  })
  
  # Mostrar año actual en la consola para depuración (opcional)
  observe({
    message("Año actual: ", global_year())
  })
}

# ----------------------------- Ejecutar la aplicación -----------------------
shinyApp(ui = ui, server = server)
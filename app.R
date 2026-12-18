
library(shiny)
library(bslib)
library(here)
library(ggplot2)   
library(plotly) 
library(DT)        
library(leaflet)   


## ZONA DE PRUEBAS
TITULO <- "Campo natural y mejoramientos · Uruguay"

# COLORES
COLOR_PRINCIPAL  <- "#149637"   
COLOR_SECUNDARIO <- "#1ce652"    
COLOR_FONDO      <- "#FFFFFF"   
COLOR_TEXTO      <- "#1B4332"   
COLOR_NAVEGACION <- "#1B4332"


FUENTE_TEXTO   <- "Inter"
FUENTE_TITULOS <- "Oswald"

# Lado de la barra lateral, "left" (izquierda) o "right" (derecha)
LADO_BARRA <- "left"


DEPARTAMENTOS_MULTIPLES <- TRUE


ALTO_GRAFICO <- "500px"
USAR_BOTON <- TRUE
TEMA_GRAFICO <- theme_classic(base_size = 13)


PALETA_DEPARTAMENTOS <- "Set1"

FILAS_POR_PAGINA <- 10

FONDO_MAPA <- "Esri.WorldImagery"

TAMANO_PUNTOS <- 4
PALETA_MAPAS <- "greens"



  
tema_curso <- bs_theme(
  version = 5, bootswatch = "minty",
  bg = COLOR_FONDO, fg = COLOR_TEXTO,
  primary = COLOR_PRINCIPAL, secondary = COLOR_SECUNDARIO,
  base_font    = font_google(FUENTE_TEXTO,   local = FALSE),
  heading_font = font_google(FUENTE_TITULOS, local = FALSE),
  "navbar-bg"  = COLOR_NAVEGACION
)

################################################################################

# CODIGO ESTATICO

pastoreo <- read.csv(here("datos", "superficie_pastoreo_long.csv"), encoding = "UTF-8")
total <- ave(pastoreo$superficie_ha, pastoreo$departamento, pastoreo$anio_agricola, FUN = sum)
pastoreo$porcentaje <- round(pastoreo$superficie_ha / total * 100, 1)

departamentos <- sort(unique(pastoreo$departamento))  
tipos    <- unique(pastoreo$tipo_superficie)
anios    <- sort(unique(pastoreo$anio))



OPCIONES_TABLAS <- list(
  pageLength = FILAS_POR_PAGINA,
  language   = list(url = "https://cdn.datatables.net/plug-ins/1.13.6/i18n/es-ES.json")
)

options(scipen = 999)

options(shiny.sanitize.errors = FALSE)




################################################################################
# INTERFAZ (UI)


barra <- sidebar(
  title    = "Filtros",
  position = LADO_BARRA,
  
  selectInput("depto", "Departamentos:",
              choices = departamentos, selected = departamentos,
              multiple = TRUE),
  
  radioButtons("tipo", "Tipo de superficie:", choices = tipos),
  
  sliderInput("anios", "Años:", min = min(anios), max = max(anios),
              value = c(min(anios), max(anios)), step = 1, sep = ""),
  
  tags$style(".irs-min, .irs-max { visibility: hidden !important; }"),
  
  textInput("titulo", "Título del gráfico:", value = "Superficie de pastoreo"),
  
  if (USAR_BOTON) actionButton("aplicar", "Aplicar filtros", class = "btn-primary"),
  
  p("Fuente: DIEA-MGAP, Anuario Estadístico")
)


numeros <- layout_columns(
  value_box("Departamentos", textOutput("n_deptos"),
            showcase = icon("map"), theme = "primary"),
  value_box("Hectáreas (último año)", textOutput("hectareas"),
            showcase = icon("seedling"), theme = "primary"),
  value_box("Porcentaje promedio", textOutput("pct_promedio"),
            showcase = icon("percent"), theme = "primary")
)

# La página
ui <- page_navbar(
  title    = TITULO,
  theme    = tema_curso,
  sidebar  = barra,
  fillable = FALSE,
  navbar_options = navbar_options(theme = "dark"),
  
  nav_panel("Resumen",
            numeros,
            card(card_header("Porcentaje por departamento (último año)"),
                 plotOutput("grafico", height = ALTO_GRAFICO))),
  
  nav_panel("Evolución",
            card(card_header("Evolución del porcentaje por año"),
                 plotlyOutput("evolucion", height = ALTO_GRAFICO))),
  
  nav_panel("Mapa",
            card(card_header("Porcentaje en cada departamento (último año)"),
                 leafletOutput("mapa", height = ALTO_GRAFICO))),
  
  nav_panel("Tabla",
            card(card_header("Datos filtrados"),
                 DTOutput("tabla", fill = FALSE))),
  
  nav_panel("Ayuda",
            card(card_header("Cómo leer estos datos"),
                 p(strong("Campo natural"), "es la superficie de pastoreo sin mejorar."),
                 p(strong("Mejoramientos forrajeros"), "son praderas, verdeos y campo mejorado."),
                 p(strong("Porcentaje"), "es la parte de cada tipo sobre el total de pastoreo",
                   "(campo natural + mejoramientos) del departamento en ese año.")))
)




################################################################################
# SERVIDOR (SERVER)


server <- function(input, output, session) {
  
  # ---- Los datos filtrados (Clase 5) ----------------------------------------
  
  datos_filtrados <- reactive({
    req(input$region)
    d <- elecciones[elecciones$region %in% input$region &
                      elecciones$participacion_pct >= input$participacion, ]
    req(nrow(d) > 0)
    d
  })
  
  datos_con_boton <- eventReactive(input$aplicar, {
    datos_filtrados()
  }, ignoreNULL = FALSE)
  
  if (USAR_BOTON) {
    datos <- datos_con_boton
  } else {
    datos <- datos_filtrados
  }
  
  # Los locales y el censo de los departamentos que quedaron en datos().
  # Así los filtros de la barra también mueven las tablas y los mapas.
  locales_filtrados <- reactive({
    locales[locales$DepartamentoNombre %in% datos()$departamento, ]
  })
  
  censo_filtrado <- reactive({
    censo[censo$departamento %in% datos()$departamento, ]
  })
  
  # ---- Resumen ------------------------------------------------------------------
  
  output$n_deptos <- renderText({
    nrow(datos())
  })
  
  output$habilitados <- renderText({
    format(sum(datos()$habilitados), big.mark = ".", decimal.mark = ",")
  })
  
  output$emitidos <- renderText({
    format(sum(datos()$emitidos), big.mark = ".", decimal.mark = ",")
  })
  
  output$grafico <- renderPlot({
    ggplot(datos(), aes(x = emitidos, y = reorder(departamento, emitidos))) +
      geom_col(fill = COLOR_PRINCIPAL) +
      labs(title = input$titulo, x = "Votos emitidos", y = NULL) +
      TEMA_GRAFICO
  })
  
  # ---- Panel de gráficos -----------------------------------------------------
  
  # 1) Dispersión con plotly (Clase 6).
  output$dispersion <- renderPlotly({
    g <- ggplot(datos(), aes(x = participacion_pct, y = pct_frente_amplio,
                             colour = region, text = departamento)) +
      geom_point(size = 3) +
      scale_colour_brewer(palette = PALETA_REGIONES) +
      labs(x = "Participación (%)", y = "Votos al Frente Amplio (%)", colour = "Región") +
      TEMA_GRAFICO
    ggplotly(g, tooltip = "text")
  })
  
  # 2) Barras coloreadas por el lema que ganó en cada departamento.
  output$g_ganador <- renderPlot({
    ggplot(datos(), aes(x = pct_ganador, y = reorder(departamento, pct_ganador),
                        fill = lema_ganador)) +
      geom_col() +
      scale_fill_manual(values = COLORES_LEMAS) +
      labs(x = "% del lema ganador", y = NULL, fill = NULL) +
      TEMA_GRAFICO
  })
  
  # 3) Un punto por departamento con el SÍ a cada plebiscito.
  output$g_plebiscitos <- renderPlot({
    ggplot(datos(), aes(x = pct_si_art11, y = pct_si_art67, colour = region)) +
      geom_point(size = 3) +
      scale_colour_brewer(palette = PALETA_REGIONES) +
      labs(x = "SÍ al Art. 11 (%)", y = "SÍ al Art. 67 (%)", colour = "Región") +
      TEMA_GRAFICO
  })
  
  # 4) Barras de participación.
  output$g_participacion <- renderPlot({
    ggplot(datos(), aes(x = participacion_pct, y = reorder(departamento, participacion_pct))) +
      geom_col(fill = COLOR_SECUNDARIO) +
      coord_cartesian(xlim = c(85, 93)) +   # empieza en 85 para que se vean las diferencias
      labs(x = "Participación (%)", y = NULL) +
      TEMA_GRAFICO
  })
  
  # ---- Panel de tablas (DT, nuevo) ---------------------------------------------
  # En la app se puede buscar, ordenar haciendo clic en una columna y pasar
  # de página. rownames = FALSE saca la columna de números de fila.
  
  # 1) Por departamento.
  output$tabla <- renderDT({
    d <- datos()[, c("departamento", "region", "habilitados", "emitidos", "participacion_pct")]
    datatable(d, rownames = FALSE, options = OPCIONES_TABLAS)
  })
  
  # 2) Por región. aggregate() suma las columnas para cada región.
  output$t_regiones <- renderDT({
    r <- aggregate(cbind(habilitados, emitidos) ~ region, data = datos(), FUN = sum)
    datatable(r, rownames = FALSE, options = OPCIONES_TABLAS)
  })
  
  # 3) Locales de votación.
  output$t_locales <- renderDT({
    l <- locales_filtrados()[, c("DepartamentoNombre", "Localidad", "NombreLocal",
                                 "TotalHabilitados", "LemaGanador")]
    datatable(l, rownames = FALSE, options = OPCIONES_TABLAS)
  })
  
  # 4) Censo.
  output$t_censo <- renderDT({
    p <- censo_filtrado()[, c("departamento", "poblacion_2011", "poblacion_2023", "variacion_pct")]
    datatable(p, rownames = FALSE, options = OPCIONES_TABLAS)
  })
  
  # ---- Panel de mapas (leaflet, nuevo) ---------------------------------------
  # Un mapa de leaflet también se arma por partes, unidas con |>
  #   leaflet(datos)              los datos
  #   leafletOptions(scrollWheelZoom = FALSE)  la rueda del mouse no hace zoom,
  #                               así la página baja sin mover el mapa. El zoom
  #                               queda en los botones + y -.
  #   addProviderTiles()          el fondo (calles, satélite...)
  #   addCircleMarkers()          un círculo por local, en Longitud y Latitud
  #   addLegend()                 la leyenda
  # El ~ delante de un nombre (~Latitud) quiere decir "la columna Latitud".
  # colorFactor() y colorNumeric() arman la escala de colores.
  
  # 1) Lema ganador. colorFactor() da un color a cada categoría.
  output$m_ganador <- renderLeaflet({
    l <- locales_filtrados()
    colores <- colorFactor(COLORES_LEMAS, levels = names(COLORES_LEMAS))
    leaflet(l, options = leafletOptions(scrollWheelZoom = FALSE)) |>
      addProviderTiles(FONDO_MAPA) |>
      addCircleMarkers(lng = ~Longitud, lat = ~Latitud, label = ~NombreLocal,
                       color = ~colores(LemaGanador), radius = TAMANO_PUNTOS,
                       stroke = FALSE, fillOpacity = 0.8) |>
      addLegend(pal = colores, values = names(COLORES_LEMAS), title = "Lema ganador")
  })
  
  # 2) % Frente Amplio. colorNumeric() va de claro (poco) a oscuro (mucho).
  # domain son los valores que cubre la escala, del mínimo al máximo de la columna.
  output$m_fa <- renderLeaflet({
    l <- locales_filtrados()
    colores <- colorNumeric(PALETA_MAPAS, domain = l$Pct_Frente_Amplio)
    leaflet(l, options = leafletOptions(scrollWheelZoom = FALSE)) |>
      addProviderTiles(FONDO_MAPA) |>
      addCircleMarkers(lng = ~Longitud, lat = ~Latitud, label = ~NombreLocal,
                       color = ~colores(Pct_Frente_Amplio), radius = TAMANO_PUNTOS,
                       stroke = FALSE, fillOpacity = 0.8) |>
      addLegend(pal = colores, values = ~Pct_Frente_Amplio, title = "% FA")
  })
  
  # 3) % Partido Nacional. Igual que el anterior, cambia la columna.
  output$m_pn <- renderLeaflet({
    l <- locales_filtrados()
    colores <- colorNumeric(PALETA_MAPAS, domain = l$Pct_Partido_Nacional)
    leaflet(l, options = leafletOptions(scrollWheelZoom = FALSE)) |>
      addProviderTiles(FONDO_MAPA) |>
      addCircleMarkers(lng = ~Longitud, lat = ~Latitud, label = ~NombreLocal,
                       color = ~colores(Pct_Partido_Nacional), radius = TAMANO_PUNTOS,
                       stroke = FALSE, fillOpacity = 0.8) |>
      addLegend(pal = colores, values = ~Pct_Partido_Nacional, title = "% PN")
  })
  
  # 4) SÍ al Art. 11. Igual, cambia la columna.
  output$m_art11 <- renderLeaflet({
    l <- locales_filtrados()
    colores <- colorNumeric(PALETA_MAPAS, domain = l$PctSiArt11)
    leaflet(l, options = leafletOptions(scrollWheelZoom = FALSE)) |>
      addProviderTiles(FONDO_MAPA) |>
      addCircleMarkers(lng = ~Longitud, lat = ~Latitud, label = ~NombreLocal,
                       color = ~colores(PctSiArt11), radius = TAMANO_PUNTOS,
                       stroke = FALSE, fillOpacity = 0.8) |>
      addLegend(pal = colores, values = ~PctSiArt11, title = "% SÍ")
  })
  
}

################################################################################
# ARRANCAR LA APP
shinyApp(ui = ui, server = server)

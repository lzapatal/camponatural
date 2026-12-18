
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
USAR_BOTON <- FALSE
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

options(shiny.sanitize.errors = TRUE)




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
  
  datos <- reactive({
    req(input$depto)
    pastoreo[pastoreo$departamento %in% input$depto &
               pastoreo$tipo_superficie == input$tipo &
               pastoreo$anio >= input$anios[1] &
               pastoreo$anio <= input$anios[2], ]
  })
  
  output$n_deptos <- renderText({
    length(unique(datos()$departamento))
  })
  ultimo <- reactive({
    d <- datos()
    d[d$anio == max(d$anio), ]
  })
  
  output$hectareas <- renderText({
    format(sum(ultimo()$superficie_ha), big.mark = ".", decimal.mark = ",")
  })
  
  output$pct_promedio <- renderText({
    paste0(round(mean(ultimo()$porcentaje), 1), " %")
  })
    output$grafico <- renderPlot({
    ggplot(ultimo(), aes(x = porcentaje,
                         y = reorder(departamento, porcentaje))) +
      geom_col(fill = COLOR_PRINCIPAL) +
      labs(title = input$titulo, x = paste("%", input$tipo), y = NULL) +
      TEMA_GRAFICO
  })
    output$evolucion <- renderPlotly({
      plot_ly(datos(), x = ~anio, y = ~porcentaje, color = ~departamento,
              type = "scatter", mode = "lines+markers",
              text = ~departamento,
              hovertemplate = "%{text}<br>Año: %{x}<br>%{y} %<extra></extra>") |>
        layout(xaxis = list(title = "Año"),
               yaxis = list(title = paste("%", input$tipo)))
    })
    output$mapa <- renderLeaflet({
      d <- ultimo()
      colores <- colorNumeric(PALETA_MAPAS, domain = d$porcentaje)
      
      leaflet(d) |>
        addProviderTiles(FONDO_MAPA) |>
        addCircleMarkers(lng = ~longitud, lat = ~latitud,
                         radius = 12, color = ~colores(porcentaje),
                         fillOpacity = 0.9, stroke = FALSE,
                         label = ~paste0(departamento, ": ", porcentaje, " %")) |>
        addLegend(pal = colores, values = ~porcentaje, title = "%")
    })
    output$tabla <- renderDT({
      d <- datos()
      d <- d[order(d$anio, d$departamento),
             c("departamento", "anio_agricola", "tipo_superficie",
               "superficie_ha", "porcentaje")]
      
      datatable(d, options = OPCIONES_TABLAS, rownames = FALSE,
                colnames = c("Departamento", "Año agrícola", "Tipo",
                             "Hectáreas", "%"))
    })
  }


################################################################################
# ARRANCAR LA APP
shinyApp(ui = ui, server = server)




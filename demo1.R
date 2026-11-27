library(shiny)
library(leaflet)
library(shinyWidgets)
library(DT)
library(dplyr)
library(echarts4r)
library(writexl)
library(shinyBS)
library(readxl)
library(janitor)

# Definir carpeta directorio
setwd("C:/Users/Andre/Documents/MINTIC/2025/Geoportal/Geoportal V1")

# Definir la lista de capas: Cada vez que creemos un mapa, se añade a la lista
lista1 <- c("Seleccionar capa",
            "Centros Digitales"
            )

# Cargar listas, ejemplo lista de departamentos a seleccionar
deptos <- read_excel("./data/DIVIPOLA_Deptos_ Mpios.xlsx", sheet = "Departamentos")%>%
  clean_names()%>%
  select(-codigo_3) %>%
  mutate(nombre = ifelse(nombre == "ARCHIPIÉLAGO DE SAN ANDRÉS, PROVIDENCIA Y SANTA CATALINA",
                         "SAN ANDRÉS ISLAS", nombre))

colnames(deptos)

###########################################
#CARGAR DATOS##############################
###########################################

# Cargar datos: CENTROS DIGITALES
centrosd <- read_excel("./data/Centros Digitales CD.xlsx")%>%
  clean_names()%>%               # Convertir nombres a minúsculas con _
  rename(                        # Renombrar columnas
    latitud = coordenadas_de_referencia_latitud,
    longitud = coordenadas_de_referencia_longitud
  )%>%
  left_join(deptos %>% select(codigo_1, nombre), 
            by = c("codigo_departamento" = "codigo_1")) %>%
  select(-nombre_departamento)

# Organizar la tabla a como se va a mostrar en el Geoportal para su descarga
# Se pueden seleccionar las columnas a mostrar y borrar las que no se desean mostrar
# Se pueden tambien cambiar los nombres de las columnas para su personalización
colnames(centrosd)

centrosd<- centrosd %>%
  select(
    operador,
    id_beneficiario,                  
    codigo_departamento,
    nombre_departamento = nombre,
    codigo_municipio,                 
    nombre_municipio,
    codigo_centro_poblado,            
    centro_poblado,
    codigo_dane_institucion_educativa,
    nombre_institucion_educativa,
    codigo_dane_sede_educativa,       
    nombre_sede_educativa,
    tipo_de_sitio,                    
    detalle_de_sitio,
    tipo_de_conectividad,             
    tipo_de_energia,
    fecha_instalacion,                
    fecha_inicio_de_operacion,
    fin_de_operacion_inicial,         
    velocidad_subida_mbps,
    velocidad_bajada_mbps,
    latitud,
    longitud,                         
    estado,
    demanda = dda,                              
    pdet,
    zomac
  )
# Definir los colores del mapa y el gráfico
pal_centrosd <- colorFactor(
  palette = c("#FB4141", "green", "#836FFF"), # Ajustar Colores
  domain = centrosd$estado
)

#################################################################
#################################################################
# Programación de la interfaz del Geoportal

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body, .tab-content {
        background-color: #f7f7f7; 
      }
      .sidebar {
        background: rgba(255, 255, 255, 0.7); 
        padding: 15px;
        border-radius: 10px;
      }
      .leaflet-container {
        height: 100vh !important;
      }
      .big-number { font-size: 24px; font-weight: bold; color: #154360; text-align: center; }
      .panel-header { font-size: 18px; font-weight: bold; color: #1C2833; text-align: center; }
      .card { padding: 10px; border-radius: 10px; box-shadow: 2px 2px 10px rgba(0,0,0,0.1); background-color: #F8F9F9; }
      .title {font-size: 30px; font-weight: bold; color: #154360; text-align: center;}
      h2 { color: #295F98 !important; font-weight: bold; text-align: center; }
      h3, h4, h5, label { color: #295F98 !important; }
    "))
  ),
  
  navbarPage(div(class = "title",textOutput("titulo")),
             tabPanel("🌎️ Mapa Interactivo",
                      div(style = "position: absolute; top: 80px; left: 1000px; width: 300px; z-index: 500;",
                          div(class = "sidebar",
                              selectInput("datos", "🔎 Seleccione un dato de cobertura:", 
                                          choices = lista1, selected = "Seleccionar capa"),
                              div(class = "card",
                                  div(class = "big-number", textOutput("total_CD")),
                                  div(class = "panel-header", textOutput("unidad_CD"))
                                  ),
                              br(),
                              selectInput("depto", "📌 Filtrar por Departamento:",
                                         choices = c("Todos", unique(deptos$nombre)), selected = "Todos"),
                              
                              echarts4rOutput("grafico_CD", height = "280px"),  # 🔥 EL GRÁFICO AHORA ESTÁ AQUÍ 🔥
                              textOutput("fechaCD")
                              # br(),
                              # sliderInput('gen',
                              #             'Selecciona un número:', 
                              #             min = 0, 
                              #             max = 100, 
                              #             value = 1, 
                              #             step = 1)
                          )
                      ),
                      conditionalPanel(
                        condition = "input.datos == 'Seleccionar capa'",
                        leafletOutput("mapa",  height = "900px")
                      ),
                      
                      conditionalPanel(
                        condition = "input.datos == 'Centros Digitales'",
                        leafletOutput("mapaCD",  height = "900px")
                      )
             ),
             tabPanel("📋 Tabla de datos",
                      downloadButton("descargar_CD", "Descargar CSV", class = "btn-primary"),
                      DTOutput("tablaCD")
              ),
             )
)


server <- function(input, output, session) {
  
  output$titulo <- renderText({
    if (input$datos == "Seleccionar capa"){
      "📊 Bienvenido al Geoportal ONTIC"
    } else {
    paste("📊",input$datos)
  }})
  
  # Mapa Vacio
  output$mapa<- renderLeaflet({
    
    leaflet() %>%
      addTiles(urlTemplate = "https://mt1.google.com/vt/lyrs=s,h&x={x}&y={y}&z={z}")%>%
      #addProviderTiles(providers$Esri.WorldGrayCanvas) %>% # Fondo mapa gris
      #addProviderTiles(providers$CartoDB.DarkMatter) %>% # Fondo mapa oscuro
      #addProviderTiles(providers$Esri.WorldImagery) %>% # Fondo satelital oscuro
      setView(lng = -74.2973, lat = 4.5709, zoom = 5)
  })
  
  
  
  #  Por cada mapa nuevo se debe generar un bloque adicional
  #######################################################################
  #######################################################################
  ## A continuación se configuran todos los elementos asociados a la capa
  ## CENTROS DIGITALES
  
  centrosd_filtrado <- reactive({
    if (input$depto == "Todos") {
      centrosd
    } else {
      #ajustar el campo donde esta el nombre del departamento
      centrosd %>% filter(nombre_departamento == input$depto) 
    }
  })

  output$fechaCD <- renderText({  
    paste("Fecha de actualización:", "Febrero de 2025") #configurar la fecha de actualización de los datos
  })
  
  output$unidad_CD <- renderText({
    "Centros Digitales"
  })
  output$total_CD <- renderText({
    nrow(centrosd_filtrado())
  })
  
  # Mapa interactivo: CENTROS DIGITALES
  output$mapaCD <- renderLeaflet({
     # pal_centrosd <- colorFactor(
     #   palette = c("#FB4141", "green", "#836FFF"), # Ajustar Colores
     #   domain = centrosd$estado
     # )
     
    leaflet(centrosd_filtrado()) %>%
      addTiles(urlTemplate = "https://mt1.google.com/vt/lyrs=s,h&x={x}&y={y}&z={z}") %>%
      #addProviderTiles(providers$Esri.WorldGrayCanvas) %>% # Fondo mapa gris
      #addProviderTiles(providers$CartoDB.DarkMatter) %>% # Fondo mapa oscuro
      #addProviderTiles(providers$Esri.WorldImagery) %>% # Fondo satelital oscuro
      
      addCircleMarkers(
        lng = ~longitud, lat = ~latitud,
        color = ~pal_centrosd(estado), 
        fillColor = ~pal_centrosd(estado), fillOpacity = 1, stroke = FALSE,
        radius = 1.5, 
        popup = ~paste("<b>IE:</b>", nombre_institucion_educativa, "<br><b>Estado:</b>", estado),
        clusterOptions = markerClusterOptions(
          disableClusteringAtZoom = 7, # 🔍 A partir de zoom x se desagrupan
          maxClusterRadius = 50 )  # menor valor = menos puntos por grupo visual
      ) %>%
      addLegend(
        position = "topleft",
        pal = pal_centrosd, values = ~estado,
        title = "Estado de los Centros Digitales",
        opacity = 0.8
      )
  })
   
  
  # Tabla interactiva
  output$tablaCD <- renderDT({
    nombre_archivo <- input$datos
    
    datatable(
      centrosd_filtrado(),  # o centrosd() si es reactivo
      options = list(
        dom = 'Blfrtip',
        pageLength = 10,
        lengthMenu = c(10, 15, 25, 50, 100)
        ),
      filter = "top",rownames = FALSE
    )
  })
  
  output$descargar_CD <- downloadHandler(
    filename = function() {
      paste0(gsub(" ", "_", input$datos),"_", input$depto, ".csv")
    },
    content = function(file) {
      write.csv2(centrosd_filtrado(), file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )
  
  # Gráfico dentro de la barra lateral
  output$grafico_CD <- renderEcharts4r({
    centrosd_filtrado() %>%
      count(nombre_departamento, estado) %>%
      group_by(estado)%>%
      e_charts(nombre_departamento) %>%
      e_bar(n, stack = TRUE, name = ~estado) %>%
      e_color(c("#FB4141", "#4CAF50", "#836FFF"))%>%
      e_labels(show = TRUE, position = "top") %>%
      e_title("C.D. según estado") %>%
      e_tooltip(trigger = "item") %>%
      e_legend(bottom=0)%>%
      e_axis_labels(x = "Departamento", y = "Cantidad") %>%
      e_x_axis(axisLabel = list(rotate = 45))
  })
    
}

# Ejecutar app
shinyApp(ui, server)

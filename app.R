# ==============================================================================
# APLICACIÓN DE SHINY: ANALISIS DE SALARIOS EN CIENCIA DE DATOS
# ==============================================================================

# 1. CARGA DE LIBRERÍAS
# ------------------------------------------------------------------------------
library(shiny)     # Carga el paquete principal para construir la aplicación web interactiva.
library(ggplot2)   # Carga el paquete para crear los gráficos estadísticos avanzados.
library(DT)        # Carga el paquete para renderizar tablas web interactivas y profesionales.


# 2. PREPARACIÓN DE LA BASE DE DATOS
# ------------------------------------------------------------------------------
set.seed(42) # Fija una semilla aleatoria para que la simulación de datos siempre sea idéntica.

datos_salarios <- data.frame(
  # sample() elige 200 elementos al azar de la lista de puestos con reemplazo.
  puesto = sample(c("Data Analyst", "Data Scientist", "Data Engineer", "ML Engineer"), 200, replace = TRUE),
  
  # sample() elige 200 elementos al azar para los niveles de experiencia de los profesionales.
  experiencia = sample(c("Junior", "Mid-level", "Senior", "Lead"), 200, replace = TRUE),
  
  # rnorm() genera 200 salarios simulados siguiendo una distribución normal con media $85,000 y desv. estándar $25,000.
  # round() se encarga de redondear los resultados para eliminar los decimales en los salarios.
  salario = round(rnorm(200, mean = 85000, sd = 25000))
)


# ==============================================================================
# 3. INTERFAZ DE USUARIO (UI) - Define el diseño visual y lo que ve el usuario
# ==============================================================================
ui <- fluidPage(
  
  # titlePanel(): Coloca la franja del título principal en la parte superior de la página.
  titlePanel("Dashboard de Salarios en Ciencia de Datos"),
  
  # sidebarLayout(): Divide el diseño de la pantalla en dos: una barra lateral y un panel principal.
  sidebarLayout(
    
    # sidebarPanel(): Abre el contenedor para los controles, filtros y botones del lado izquierdo.
    sidebarPanel(
      h4("Filtros de Búsqueda"), # h4() añade un subtítulo con formato de encabezado de tamaño 4.
      
      # selectInput(): Crea un menú desplegable interactivo.
      # inputId: Es el ID único ("cable") que usará el servidor para saber qué puesto se eligió.
      # choices: Lista de opciones. Usamos unique() para extraer los puestos reales de la base de datos sin repetir.
      selectInput(inputId = "filtro_puesto", 
                  label = "Selecciona el Puesto:", 
                  choices = c("Todos", unique(datos_salarios$puesto)), 
                  selected = "Todos"),
      
      # checkboxGroupInput(): Crea un grupo de casillas de selección múltiple.
      # inputId: ID único para que el servidor detecte cuáles casillas están marcadas.
      # selected: Configura la app para que, al arrancar, todas las casillas inicien seleccionadas por defecto.
      checkboxGroupInput(inputId = "filtro_experiencia",
                         label = "Nivel de Experiencia:",
                         choices = unique(datos_salarios$experiencia),
                         selected = unique(datos_salarios$experiencia))
    ), # Aquí termina el panel lateral izquierdo
    
    # mainPanel(): Abre el contenedor grande del lado derecho donde se muestran las salidas (outputs).
    mainPanel(
      # tabsetPanel(): Permite estructurar el contenido en múltiples pestañas navegables.
      tabsetPanel(
        
        # tabPanel(): Crea la primera pestaña llamada "Análisis Visual".
        tabPanel("Análisis Visual",
                 br(), # br() inserta un salto de línea en blanco (un espacio) para que no se vea amontonado.
                 
                 # textOutput(): Conector que reserva el espacio para mostrar el texto dinámico del servidor.
                 textOutput(outputId = "contador_empleados"),
                 br(),
                 
                 # plotOutput(): Conector que reserva el espacio donde se dibujará el gráfico estadístico.
                 plotOutput(outputId = "grafico_salarios")),
        
        # tabPanel(): Crea la segunda pestaña llamada "Tabla de Datos".
        tabPanel("Tabla de Datos",
                 br(),
                 
                 # DT::dataTableOutput(): Conector especial de la librería DT para tablas interactivas de JavaScript.
                 DT::dataTableOutput(outputId = "tabla_interactiva"))
      ) # Aquí termina el conjunto de pestañas
    ) # Aquí termina el panel principal derecho
  ) # Aquí termina la distribución general de la página
) # Aquí termina la definición de la UI


# ==============================================================================
# 4. EL SERVIDOR (SERVER) - Contiene la lógica, los cálculos y la reactividad
# ==============================================================================
server <- function(input, output) {
  
  # datos_filtrados <- reactive({ ... }): CREA UN OBJETO REACTIVO.
  # Es una "mini-cocina" que filtra los datos en tiempo real cada vez que el usuario mueve un control en la UI.
  datos_filtrados <- reactive({
    df <- datos_salarios # Crea una copia temporal de nuestra base de datos completa.
    
    # Filtra las filas: conserva solo los registros cuya experiencia coincida con los checks marcados en la UI.
    # %in% sirve para verificar si un valor pertenece a un grupo de elementos (los seleccionados en input$filtro_experiencia).
    df <- df[df$experiencia %in% input$filtro_experiencia, ]
    
    # Condición: Si el usuario eligió un puesto específico en el menú desplegable (es decir, algo diferente a "Todos")...
    if (input$filtro_puesto != "Todos") {
      # ...entonces vuelve a filtrar la base de datos para dejar únicamente las filas de ese puesto exacto.
      df <- df[df$puesto == input$filtro_puesto, ]
    }
    
    return(df) # Devuelve la base de datos ya filtrada y limpia.
  })
  
  # output$contador_empleados <- renderText({ ... }): PROCESA EL TEXTO DINÁMICO.
  # Escucha los datos filtrados y calcula cuántas filas sobrevivieron para armar una frase.
  output$contador_empleados <- renderText({
    # nrow() cuenta las filas de los datos reactivos. NOTA: Se usan paréntesis () al llamarlo: datos_filtrados()
    total <- nrow(datos_filtrados()) 
    
    # paste() une fragmentos de texto fijo con nuestra variable calculada.
    paste("Mostrando información de", total, "profesionales según los filtros seleccionados.")
  })
  
  # output$grafico_salarios <- renderPlot({ ... }): GENERA EL GRÁFICO ESTADÍSTICO.
  # Redibuja el gráfico de cajas automáticamente cada vez que cambian los filtros.
  output$grafico_salarios <- renderPlot({
    # Construye el gráfico usando los datos filtrados reactivos: datos_filtrados()
    ggplot(datos_filtrados(), aes(x = experiencia, y = salario, fill = experiencia)) +
      geom_boxplot(alpha = 0.7) + # Dibuja un diagrama de cajas (boxplot) con 70% de opacidad.
      theme_minimal() +            # Aplica un diseño estético limpio con fondo blanco y cuadrículas tenues.
      labs(title = "Distribución de Salarios por Nivel de Experiencia", # Agrega el título y etiquetas de los ejes.
           x = "Nivel de Experiencia", y = "Salario Anual (USD)") +
      theme(legend.position = "none") # Elimina la leyenda lateral porque los colores ya representan los ejes de abajo.
  })
  
  # output$tabla_interactiva <- DT::renderDataTable({ ... }): CONSTRUYE LA TABLA INTERACTIVA.
  output$tabla_interactiva <- DT::renderDataTable({
    datos_filtrados() # Simplemente toma los datos que pasaron por el filtro reactivo y se los entrega a DT.
  }, options = list(pageLength = 10)) # Opción técnica para que la tabla muestre los datos en bloques de 10 en 10 filas.
  
} # Aquí termina la lógica del servidor


# ==============================================================================
# 5. EJECUCIÓN DE LA APLICACIÓN
# ==============================================================================
# Enlaza la interfaz visual (ui) y las funciones de la cocina (server) para poner a correr la aplicación web.
shinyApp(ui = ui, server = server)
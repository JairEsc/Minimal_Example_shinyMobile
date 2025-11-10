#install.packages("shinyMobile")

library(shiny)
library(leaflet)
library(shinybusy)
library(shinyMobile)

app_opts <-   list(
  theme = "auto",
  dark = "auto",
  skeletonsOnLoad = FALSE,
  preloader = FALSE,
  filled = FALSE,
  color = "#007aff",
  touch = list(
    touchClicksDistanceThreshold = 5,
    tapHold = TRUE,
    tapHoldDelay = 750,
    tapHoldPreventClicks = TRUE,
    iosTouchRipple = FALSE,
    mdTouchRipple = TRUE
  ),
  iosTranslucentBars = FALSE,
  navbar = list(
    iosCenterTitle = TRUE,
    hideOnPageScroll = TRUE
  ),
  toolbar = list(
    hideOnPageScroll = FALSE
  ),
  pullToRefresh = FALSE
)


###Datos de prueba.
set.seed(0)
rutas_unicas <- data.frame(
  ID = 1:10,
  Name = paste("Ruta", 1:10),
  Tipo = rep(c("Alimentadoras", "Convencional"), 5),
  DERROTERO = paste("blabla", 1:10),
  link_imagenes_original = "",
  stringsAsFactors = FALSE
)
rutas_unicas$ID=rutas_unicas$ID[sample(1:10,size = 10,replace = F)]

tipos_d_transporte_unicos <- rutas_unicas |> 
  dplyr::select(Tipo) |> 
  dplyr::distinct()

shinyApp(
  ui = f7Page(
    options = app_opts,
    title = "shinyMobile Sandbox",
    f7TabLayout(
      panels = tagList(
        f7Panel(
          id = "mypanel1",
          side = "left",
          effect = "push",
          title = "Left panel",
          f7Block("A panel with push effect"),
          f7PanelMenu(
            id = "menu",
            f7PanelItem(
              tabName = "Tab1",
              title = "Tab 1",
              icon = f7Icon("folder"),
              active = TRUE
            ),
            f7PanelItem(
              tabName = "Tab2",
              title = "Tab 2",
              icon = f7Icon("keyboard")
            ),
            f7PanelItem(
              tabName = "Tab3",
              title = "Tab 3",
              icon = f7Icon("layers_alt")
            )
          )
        ),
      ),
      navbar = f7Navbar(
        title = "shinyMobile Sandbox",
        hairline = TRUE,
        leftPanel = TRUE,
        rightPanel = FALSE
      ),
      f7Tabs(
        id = "tabs",
        animated = TRUE,
        #swipeable = TRUE,
        f7Tab(
          title = "Tab 1",
          tabName = "Tab1",
          icon = f7Icon("folder"),
          active = TRUE,
              leafletOutput("result_map", height = "80vh"),
              ##Loading state cuando se de click a actualizar
              #add_busy_spinner(spin = "cube-grid")
        ),
        f7Tab(
          title = "Rutas",
          tabName = "Tab2",
          icon = f7Icon("keyboard"),
          div(
            #Input de filtro
            selectInput(
              inputId = "prueba_filtro",
              label = "Seleccione el Filtro (A: Impares, B: Pares)",
              choices = c("A", "B"),
              selected = "A"
            ),
            uiOutput("rutas_accordion_ui")###
          )
        ),
        f7Tab(
          title = "Tab 3",
          tabName = "Tab3",
          icon = f7Icon("layers_alt"),
          f7Card(
            title = "Card header",
            f7SmartSelect(
              inputId = "variable",
              label = "Variables to show:",
              choices = c("Cylinders" = "cyl",
                          "Transmission" = "am",
                          "Gears" = "gear"),
              openIn = "sheet",
              multiple = TRUE
            ),
            tableOutput("data")
          )
        )
      )
    )
  ),
  server = function(input, output, session) {
    rutas_filtradas <- reactive({
      filtro_seleccionado <- input$prueba_filtro
      if (filtro_seleccionado == "A") {
        rutas_unicas %>%
          dplyr::filter(ID %% 2 != 0)
      } else {
        rutas_unicas %>%
          dplyr::filter(ID %% 2 == 0)
      }
    })
    output$rutas_accordion_ui <- renderUI({
      
      data_filtrada <- rutas_filtradas()
      
      tipos_presentes <- data_filtrada  |> ##Podría ser que solo haya de un tipo
        dplyr::select(Tipo) |> 
        dplyr::distinct()
      
      f7Accordion(
          apply(
            X = tipos_presentes,
            MARGIN = 1,
            FUN = function(row) {
              tipo_actual <- row['Tipo']
              rutas_unicas_filtro <- data_filtrada |> 
                dplyr::filter(Tipo == tipo_actual)
              
              f7AccordionItem(
                title = paste("Tipo de Transporte:", tipo_actual),
                
                #Iteramos sobre los nombres de las rutas usando lapply
                rutas_unicas_filtro$Name |> lapply(\(ruta_name){
                  ruta_especifica = rutas_unicas_filtro |>
                    dplyr::filter(Name == ruta_name)
                  derrotero <- ruta_especifica$DERROTERO[1]
                  link_imagen <- ruta_especifica$link_imagenes_original[1]
                  
                  f7Card(
                    title = NULL,
                    div(
                      class = "custom-card-content",
                      style = "display: flex; gap: 10px; align-items: center;",
                      div(
                        class = "left-column",
                        style = "flex: 2;",
                        h3(paste0("Clave de ruta: ", ruta_name)),
                        p(derrotero),
                        f7Button(
                          inputId = paste0("ver_detalles_", ruta_name),
                          label = "Ver Ruta",
                          color = "blue"
                        )
                      ),
                      div(
                        class = "right-column",
                        style = "flex: 1;",
                        tags$a(###Lightbox
                          href = link_imagen,
                          `data-lightbox` = paste0("rutas-", tipo_actual),
                          `data-title` = paste0("Clave de ruta: ", ruta_name),
                          img(src = link_imagen, class = "card-image", style = "width: 100px; height: 100px; object-fit: cover; border-radius: 8px;")
                        )
                      )
                    )
                  )
                })
              )
            }
          )
        
      )
    })
    # update tabs depending on side panel
    observeEvent(input$menu, {
      updateF7Tabs(id = "tabs",
                   selected = input$menu,
                   session = session)
    })
    output$result_map <- renderLeaflet({

      leaflet() |>
        addTiles() 
    })
    # datatable
    output$data <- renderTable({
      mtcars[, c("mpg", input$variable), drop = FALSE]
    }, rownames = TRUE)
  }
)

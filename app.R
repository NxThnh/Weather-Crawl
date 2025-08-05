# Tải các thư viện
library(shiny)
library(bs4Dash)
library(leaflet)
library(httr)
library(jsonlite)
library(dplyr)
library(lubridate)
library(ggplot2)
library(plotly)
library(tidyr)
library(rlang)
library(purrr)

# API Key của bạn
api_key <- "5334237e83d0c74ca6e516dde6732238"

# UI
ui <- bs4DashPage(
  title = "Weather Dashboard",
  dark = TRUE,
  header = dashboardHeader(title = "🌤️ Weather Dashboard"),
  sidebar = bs4DashSidebar(
    skin = "dark", status = "primary", title = "Weather App",
    div(
      style = "padding: 15px 15px 0 15px;",
      bs4Card(
        title = "Tìm kiếm thành phố", width = 12, status = "secondary",
        solidHeader = TRUE, collapsible = FALSE,
        div(
          style = "display: flex; flex-direction: column; gap: 10px;",
          textInput("city_sidebar_textinput", label = NULL, placeholder = "  "),
          actionButton("city_sidebar_search_button", "Tìm kiếm", icon = icon("search"),
                       class = "btn-primary btn-block")
        )
      )
    ),
    div(
      style = "padding: 0 15px 15px 15px; color: white; font-size: 0.9em; text-align: center;",
      textOutput("current_loc_sidebar")
    ),
    bs4SidebarMenu(
      id = "sidebarMenu",
      bs4SidebarMenuItem("Forecast", tabName = "forecast", icon = icon("cloud-sun")),
      bs4SidebarMenuItem("Weather Analytics", tabName = "analytics", icon = icon("chart-line"))
    )
  ),
  body = bs4DashBody(
    tags$head(
      tags$style(HTML("
        .forecast-box-container { transition: transform 0.2s ease-in-out; }
        .forecast-box-container:hover { transform: scale(1.05); }
        .main-sidebar .bs4-card .form-control {
          background-color: #34495e; border: 1px solid #4a6480; color: white;
          border-radius: 4px;
        }
        .main-sidebar .bs4-card .btn-primary {
          background-color: #007bff; border-color: #007bff; color: white; width: 100%;
        }
        .main-sidebar .bs4-card .btn-primary:hover {
          background-color: #0056b3; border-color: #0056b3;
        }
        .sidebar-collapse .main-sidebar .bs4-card { display: none !important; }
        .sidebar-collapse .main-sidebar > div:nth-child(2) { display: none !important; }
      ")),
      tags$script(HTML("
        $(document).on('keypress', function(e) {
          if(e.which == 13 && $('#city_sidebar_textinput').is(':focus')) {
            $('#city_sidebar_search_button').click();
          }
        });
      "))
    ),
    bs4TabItems(
      bs4TabItem(
        tabName = "forecast",
        fluidRow(column(width = 12, box(title = "Bản đồ thời tiết hiện tại", width = NULL, leafletOutput("map", height = 400)))),
        fluidRow(
          valueBoxOutput("temp_box", width = 4),
          valueBoxOutput("feels_box", width = 4),
          valueBoxOutput("humidity_box", width = 4)
        ),
        fluidRow(
          valueBoxOutput("wind_box", width = 4),
          valueBoxOutput("pressure_box", width = 4),
          valueBoxOutput("visibility_box", width = 4)
        ),
        fluidRow(column(width = 12, box(title = "Dự báo 5 ngày (Bao gồm hôm nay)", width = NULL, uiOutput("forecast"))))
      ),
      bs4TabItem(
        tabName = "analytics",
        fluidRow(
          box(title = "Nhiệt độ (°C)", width = 6, solidHeader = TRUE, status = "primary", plotlyOutput("plot_temp")),
          box(title = "Cảm giác như (°C)", width = 6, solidHeader = TRUE, status = "info", plotlyOutput("plot_feels"))
        ),
        fluidRow(
          box(title = "Độ ẩm (%)", width = 6, solidHeader = TRUE, status = "success", plotlyOutput("plot_humidity")),
          box(title = "Tốc độ gió (km/h)", width = 6, solidHeader = TRUE, status = "warning", plotlyOutput("plot_wind"))
        )
      )
    )
  )
)

# Server
server <- function(input, output, session) {
  get_coords <- function(location) {
    url <- sprintf("https://nominatim.openstreetmap.org/search?q=%s&format=json&limit=1", URLencode(location))
    resp <- tryCatch(GET(url, user_agent("R Shiny App")), error = function(e) return(NULL))
    if (is.null(resp) || status_code(resp) != 200) return(data.frame(lat = 14.0583, lon = 108.2772))
    data <- fromJSON(content(resp, as = "text", encoding = "UTF-8"))
    if (length(data) == 0) return(data.frame(lat = 14.0583, lon = 108.2772))
    data.frame(lat = as.numeric(data$lat[[1]]), lon = as.numeric(data$lon[[1]]))
  }
  
  coords <- reactiveVal(get_coords("Sơn Tây, Hanoi"))
  lat <- reactive({ coords()$lat })
  lon <- reactive({ coords()$lon })
  
  get_weather <- function(lat, lon) {
    url <- sprintf("https://api.openweathermap.org/data/2.5/weather?lat=%f&lon=%f&units=metric&appid=%s", lat, lon, api_key)
    resp <- GET(url)
    if (status_code(resp) == 200) return(fromJSON(content(resp, "text", encoding = "UTF-8"))) else return(NULL)
  }
  
  get_forecast_raw <- function(lat, lon) {
    url <- sprintf("https://api.openweathermap.org/data/2.5/forecast?lat=%f&lon=%f&units=metric&appid=%s", lat, lon, api_key)
    resp <- GET(url)
    if (status_code(resp) != 200) return(NULL)
    data <- fromJSON(content(resp, "text", encoding = "UTF-8"))
    df <- as.data.frame(data$list)
    df <- df %>%
      unnest_wider(main, names_sep = "_") %>%
      unnest_wider(wind, names_sep = "_") %>%
      unnest_wider(weather, names_sep = "_") %>%
      rename(temp = main_temp, feels_like = main_feels_like, humidity = main_humidity, pressure = main_pressure,
             speed = wind_speed, deg = wind_deg, weather_icon = weather_icon) %>%
      mutate(dt_txt = as.POSIXct(dt_txt, tz = "UTC")) %>%
      filter(!is.na(dt_txt))
    df
  }
  
  get_forecast <- function(lat, lon) {
    df <- get_forecast_raw(lat, lon)
    if (is.null(df)) return(data.frame())
    df %>% mutate(date = as.Date(dt_txt)) %>%
      group_by(date) %>%
      summarise(temp = mean(temp, na.rm = TRUE), icon = first(weather_icon), .groups = "drop")
  }
  
  weather_data <- reactive({ get_weather(lat(), lon()) })
  forecast_data <- reactive({ get_forecast(lat(), lon()) })
  forecast_raw <- reactive({ get_forecast_raw(lat(), lon()) })
  
  observeEvent(input$city_sidebar_search_button, {
    if (nzchar(input$city_sidebar_textinput)) {
      new_coords <- get_coords(input$city_sidebar_textinput)
      coords(new_coords)
      leafletProxy("map", session) %>%
        setView(lng = new_coords$lon, lat = new_coords$lat, zoom = 10) %>%
        clearMarkers() %>%
        addMarkers(lng = new_coords$lon, lat = new_coords$lat)
    }
  })
  
  observeEvent(input$map_click, {
    click <- input$map_click
    if (!is.null(click$lat) && !is.null(click$lng)) {
      new_coords <- data.frame(lat = click$lat, lon = click$lng)
      coords(new_coords)
      leafletProxy("map", session) %>% clearMarkers() %>% addMarkers(lng = click$lng, lat = click$lat)
    }
  })
  
  output$map <- renderLeaflet({
    leaflet() %>%
      addTiles() %>%
      setView(lng = lon(), lat = lat(), zoom = 10) %>%
      addMarkers(lng = lon(), lat = lat())
  })
  
  output$current_loc_sidebar <- renderText({
    req(weather_data())
    paste("Vị trí hiện tại:", weather_data()$name)
  })
  
  output$temp_box <- renderValueBox({
    req(weather_data())
    valueBox(
      value = paste0(weather_data()$main$temp, "°C"),
      subtitle = paste(weather_data()$weather$description),
      icon = icon("thermometer-half"),
      color = "info"
    )
  })
  
  output$feels_box <- renderValueBox({
    req(weather_data())
    valueBox(paste0(weather_data()$main$feels_like, "°C"), "Cảm giác như", icon = icon("thermometer"), color = "primary")
  })
  
  output$humidity_box <- renderValueBox({
    req(weather_data())
    valueBox(paste0(weather_data()$main$humidity, "%"), "Độ ẩm", icon = icon("tint"), color = "success")
  })
  
  output$wind_box <- renderValueBox({
    req(weather_data())
    valueBox(paste0(round(weather_data()$wind$speed * 3.6, 1), " Km/h"), "Tốc độ gió", icon = icon("wind"), color = "warning")
  })
  
  output$pressure_box <- renderValueBox({
    req(weather_data())
    valueBox(paste0(weather_data()$main$pressure, " hPa"), "Áp suất", icon = icon("tachometer-alt"), color = "danger")
  })
  
  output$visibility_box <- renderValueBox({
    req(weather_data())
    valueBox(paste0(round(weather_data()$visibility / 1000, 1), " Km"), "Tầm nhìn", icon = icon("eye"), color = "secondary")
  })
  
  output$forecast <- renderUI({
    req(forecast_data(), weather_data())
    forecast <- forecast_data()
    current <- weather_data()
    today_date <- Sys.Date()
    icon_today <- current$weather$icon[[1]]
    today_card <- div(
      class = "forecast-box-container",
      style = "flex: 1; margin: 5px;",
      bs4Dash::box(
        title = format(today_date, "%a, %d %b"),
        width = NULL, status = "info", solidHeader = TRUE,
        div(style = "text-align: center;",
            img(src = paste0("http://openweathermap.org/img/wn/", icon_today, "@2x.png"),
                style = "width: 50px; height: 50px;"),
            p(paste0(round(current$main$temp, 1), "°C"))
        )
      )
    )
    forecast_cards <- lapply(1:min(5, nrow(forecast %>% filter(date != today_date))), function(i) {
      row <- forecast %>% filter(date != today_date) %>% slice(i)
      div(class = "forecast-box-container", style = "flex: 1; margin: 5px;",
          bs4Dash::box(title = format(row$date, "%a, %d %b"), width = NULL, status = "primary", solidHeader = TRUE,
                       div(style = "text-align: center;",
                           img(src = paste0("http://openweathermap.org/img/wn/", row$icon, "@2x.png"),
                               style = "width: 50px; height: 50px;"),
                           p(paste0(round(row$temp, 1), "°C"))
                       )
          )
      )
    })
    tagList(div(style = "display: flex; justify-content: space-between;", today_card, forecast_cards))
  })
  
  # === Biểu đồ đường với tooltip ===
  renderForecastPlot <- function(y_col, title, color) {
    renderPlotly({
      df <- forecast_raw()
      req(df, "dt_txt" %in% names(df), y_col %in% names(df))
      df_plot <- df %>%
        select(dt_txt, !!sym(y_col)) %>%
        rename(Date = dt_txt, Value = !!sym(y_col)) %>%
        na.omit() %>%
        arrange(Date)
      df_plot <- df_plot %>% filter(!is.infinite(Value))
      p <- ggplot(df_plot, aes(x = Date, y = Value)) +
        geom_line(color = color, size = 1.2) +
        geom_point(aes(text = paste0(
          "🕒 Thời gian: ", format(Date, "%d-%m-%Y %H:%M"), "<br>",
          title, ": ", round(Value, 1)
        )), color = color, size = 2.5) +
        labs(x = NULL, y = NULL, title = title) +
        theme_minimal(base_size = 12) +
        theme(
          plot.background = element_rect(fill = "#2c3e50", color = NA),
          panel.background = element_rect(fill = "#2c3e50", color = NA),
          panel.grid.major = element_line(color = "grey60", linetype = "dotted"),
          panel.grid.minor = element_blank(),
          axis.text = element_text(color = "white"),
          axis.title = element_text(color = "white"),
          plot.title = element_text(color = "white", face = "bold"),
          axis.text.x = element_text(angle = 45, hjust = 1)
        )
      ggplotly(p, tooltip = "text") %>% config(displayModeBar = FALSE)
    })
  }
  
  output$plot_temp <- renderForecastPlot("temp", "Nhiệt độ (°C)", "#FFA500")
  output$plot_feels <- renderForecastPlot("feels_like", "Cảm giác như (°C)", "#ADD8E6")
  output$plot_humidity <- renderForecastPlot("humidity", "Độ ẩm (%)", "#3CB371")
  output$plot_wind <- renderForecastPlot("speed", "Tốc độ gió (km/h)", "#FFD700")
}

# Khởi chạy app
shinyApp(ui, server)
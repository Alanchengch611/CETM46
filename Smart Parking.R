options(sass.cache = FALSE)

library(shiny)
library(leaflet)
library(tidyverse)
library(bslib)
library(jsonlite)
library(DT)
library(httr)

# ==============================================================================
# 1. STATIC LOCATION DICTIONARY 
# ==============================================================================

get_static_locations <- function() {
  data.frame(
    park_id = c(
      # --- HONG KONG ISLAND ---
      "tdc12p1", "tdc8p1", "tdc1p1", "tdc4p1", "tdc33p1", 
      "tdc5p1", "tdc14p1030", "tdc14p1031", "tdc268p1", 
      "tdc10p1", "tdc28p1", "tdc48p1", "tdc48p2", 
      "IFC-01", "PP-01", 
      
      # --- KOWLOON ---
      "tdc6p1", "tdc15p1", "tdc6p11", "tdc6p15", 
      "LP-01", "EL-01", "K-11", 
      "tdc21p1", "tdc20p1", "tdc43p1", 
      "tdc34p1", "tdc11p1", "tdc39p1", 
      "APM-01", "MB-01", "tdc14p6601",
      
      # --- NEW TERRITORIES EAST ---
      "tdc26p1", "ST-01", "tdc35p1", 
      "tdc14p6602", "tdc14p6603", "tdc14p6604", 
      
      # --- NEW TERRITORIES WEST ---
      "tdc32p1", "tdc31p1", "tdc40p1", 
      "TM-01", "tdc14p5128", "tdc14p5132", 
      
      # --- SAI KUNG / TKO ---
      "tdc37p1", "PC-01",
      
      # --- ISLANDS ---
      "tdc41p1", "tdc14p3512",
      
      # --- EXTENDED ---
      "tdc239p1", "tdc53p1", "tdc53p2", "tdc53p3", 
      "tdc74p1", "tdc74p2", "tdc74p6", 
      "tdc92p1", "tdc92p4", "tdc93p1", 
      "tdc113p1", "tdc113p2", 
      "tdc244p1", "tdc245p1", 
      "tdc103p1", "tdc103p2", 
      "tdc81p1", "tdc81p2", "tdc81p3", 
      "tdc121p1", "tdc147p1"
    ),
    name = c(
      "City Hall (Central)", "Star Ferry (Central)", "Admiralty CP", "Rumsey Street (Sheung Wan)", "Kennedy Town CP",
      "Times Square (CWB)", "Repulse Bay Beach", "Deep Water Bay", "The Peak Galleria",
      "Tin Hau CP", "Shau Kei Wan CP", "Stanley Plaza", "Stanley Village",
      "IFC (Central)", "Pacific Place",
      "Middle Road (TST)", "Yau Ma Tei CP", "Kowloon Park", "China Hong Kong City",
      "Langham Place", "Elements", "K11 Musea",
      "Cheung Sha Wan Gov CP", "Shek Kip Mei CP", "Yen Chow Street (SSP)",
      "Sheung Fung St (WTS)", "Shung Yan St (Kwun Tong)", "Kwai Fong CP",
      "APM", "MegaBox", "Choi Hung P&R",
      "Sha Tin Station", "New Town Plaza", "Tai Po Market",
      "Sheung Shui (Choi Yuen)", "Fanling (Cheung Wah)", "Fanling South",
      "Tsuen Wan Transport", "Kwai Fong (Container Port)", "Tsuen Wan West",
      "Tuen Mun Town Plaza", "Tin Shui Wai (Tin Yan)", "Yuen Long Transport",
      "Sai Kung Public CP", "PopCorn (TKO)",
      "Citygate (Tung Chung)", "Tung Chung North",
      "Tsing Yi North", "Tuen Mun Central", "Tuen Mun South", "Tuen Mun East",
      "Kam Tin Road A", "Kam Tin Road B", "Kam Tin Bypass",
      "Tai Po Industrial A", "Tai Po Industrial B", "Tai Po Market Ext",
      "Tung Chung West", "Airport Cargo Area",
      "TKO Industrial A", "TKO Industrial B",
      "Kowloon City Plaza", "Kowloon City South",
      "Kwun Tong Harbour A", "Kwun Tong Harbour B", "Kwun Tong Harbour C",
      "Chai Wan Industrial", "Kennedy Town Praya"
    ),
    district = c(
      "Central & Western", "Central & Western", "Central & Western", "Central & Western", "Central & Western",
      "Wan Chai", "Southern", "Southern", "Central & Western",
      "Eastern", "Eastern", "Southern", "Southern",
      "Central & Western", "Central & Western",
      "Yau Tsim Mong", "Yau Tsim Mong", "Yau Tsim Mong", "Yau Tsim Mong",
      "Yau Tsim Mong", "Yau Tsim Mong", "Yau Tsim Mong",
      "Sham Shui Po", "Sham Shui Po", "Sham Shui Po",
      "Wong Tai Sin", "Kwun Tong", "Kwai Tsing",
      "Kwun Tong", "Kwun Tong", "Wong Tai Sin",
      "Sha Tin", "Sha Tin", "Tai Po",
      "North", "North", "North",
      "Tsuen Wan", "Kwai Tsing", "Tsuen Wan",
      "Tuen Mun", "Yuen Long", "Yuen Long",
      "Sai Kung", "Sai Kung",
      "Islands", "Islands",
      "Kwai Tsing", "Tuen Mun", "Tuen Mun", "Tuen Mun",
      "Yuen Long", "Yuen Long", "Yuen Long",
      "Tai Po", "Tai Po", "Tai Po",
      "Islands", "Islands",
      "Sai Kung", "Sai Kung",
      "Kowloon City", "Kowloon City",
      "Kwun Tong", "Kwun Tong", "Kwun Tong",
      "Eastern", "Central & Western"
    ),
    latitude = c(
      22.2825, 22.2850, 22.2790, 22.2870, 22.2815,
      22.2783, 22.2375, 22.2458, 22.2730,
      22.2820, 22.2795, 22.2190, 22.2130,
      22.2840, 22.2775,
      22.2960, 22.3090, 22.3010, 22.3005,
      22.3190, 22.3040, 22.2933,
      22.3360, 22.3320, 22.3300,
      22.3430, 22.3160, 22.3580,
      22.3120, 22.3200, 22.3340,
      22.3830, 22.3815, 22.4460,
      22.5010, 22.4930, 22.4880,
      22.3710, 22.3580, 22.3680,
      22.3925, 22.4630, 22.4450,
      22.3820, 22.3070,
      22.2890, 22.2950,
      22.3600, 22.3950, 22.3850, 22.3900,
      22.4350, 22.4380, 22.4400,
      22.4550, 22.4580, 22.4500,
      22.2850, 22.3000,
      22.2900, 22.2950,
      22.3280, 22.3250,
      22.3100, 22.3080, 22.3050,
      22.2650, 22.2830
    ),
    longitude = c(
      114.1620, 114.1600, 114.1650, 114.1530, 114.1280,
      114.1822, 114.1960, 114.1870, 114.1500,
      114.1920, 114.2280, 114.2140, 114.2120,
      114.1580, 114.1640,
      114.1740, 114.1680, 114.1690, 114.1670,
      114.1690, 114.1610, 114.1735,
      114.1560, 114.1680, 114.1600,
      114.2000, 114.2230, 114.1280,
      114.2250, 114.2080, 114.2100,
      114.1880, 114.1880, 114.1690,
      114.1280, 114.1390, 114.1450,
      114.1140, 114.1280, 114.1100,
      113.9760, 114.0010, 114.0350,
      114.2720, 114.2600,
      113.9410, 113.9450,
      114.1050, 113.9700, 113.9800, 113.9900,
      114.0600, 114.0650, 114.0700,
      114.1700, 114.1750, 114.1650,
      113.9300, 113.9200,
      114.2500, 114.2550,
      114.1900, 114.1920,
      114.2200, 114.2220, 114.2240,
      114.2380, 114.1200
    ),
    stringsAsFactors = FALSE
  )
}

# ==============================================================================
# 2. DATA FETCHING 
# ==============================================================================

get_live_parking_data <- function() {
  static_df <- get_static_locations()
  
  tryCatch({
    url_vacancy <- "https://resource.data.one.gov.hk/td/carpark/vacancy_all.json"
    
    # Download
    resp <- GET(url_vacancy, config(ssl_verifypeer = 0), timeout(15))
    if (status_code(resp) != 200) stop("API Error")
    
    # Parse
    txt_content <- content(resp, "text", encoding = "UTF-8")
    clean_content <- sub("^\ufeff", "", txt_content)
    json_data <- fromJSON(clean_content)
    
    vac_raw <- json_data$car_park
    
    # --- UPDATED: Extraction logic to include 'lastupdate' ---
    vac_clean <- vac_raw %>%
      as_tibble() %>%
      unnest(vehicle_type) %>%
      filter(type %in% c("P", "privateCar")) %>%
      unnest(service_category) %>%
      select(park_id, vacancy, lastupdate) %>% # Added lastupdate
      mutate(vacancy = as.numeric(vacancy)) %>%
      mutate(vacancy = ifelse(vacancy < 0, 0, vacancy)) %>%
      group_by(park_id) %>%
      # We sum vacancy, but take the MAX time (latest update) for that park
      summarise(
        vacancy = sum(vacancy, na.rm = TRUE),
        lastupdate = max(lastupdate, na.rm = TRUE) 
      )
    
    # Join
    final_df <- inner_join(static_df, vac_clean, by = "park_id")
    
    if (nrow(final_df) == 0) stop("ID Mismatch")
    
    return(list(data = final_df, status = "live"))
    
  }, error = function(e) {
    message("❌ Fetch Error: ", e$message)
    # Simulate data for fallback
    static_df$vacancy <- sample(0:30, nrow(static_df), replace = TRUE)
    # Add fake timestamp for consistency
    static_df$lastupdate <- format(Sys.time(), "%Y-%m-%d %H:%M:%S") 
    return(list(data = static_df, status = "offline", error_msg = e$message))
  })
}

# ==============================================================================
# 3. UI DESIGN 
# ==============================================================================

ui <- page_sidebar(
  title = "Smart Parking (Real-Time)",
  theme = bs_theme(bootswatch = "flatly"),
  
  sidebar = sidebar(
    h4("Control Panel"),
    selectInput("district_select", "Filter by District:", choices = c("Loading..."), selected = "Loading..."),
    sliderInput("vacancy_filter", "Min Vacancy:", min = 0, max = 50, value = 0),
    hr(),
    h5("⭐ Favorites"),
    selectInput("fav_select", "Saved Locations:", choices = c("No favorites yet" = "")),
    hr(),
    actionButton("refresh_btn", "Refresh Data", icon = icon("sync"), class = "btn-primary"),
    
    # --- NEW: System Refresh Time ---
    div(style = "margin-top: 15px; font-size: 0.8em; color: grey;", 
        textOutput("sys_refresh_time")),
    
    br(),
    uiOutput("status_badge"),
    div(style="font-size: 0.8em; margin-top: 5px; color: grey;", textOutput("count_msg"))
  ),
  
  layout_columns(
    col_widths = c(8, 4),
    
    card(
      full_screen = TRUE,
      card_header("Real-time Parking Map"),
      leafletOutput("map_plot", height = "650px")
    ),
    
    card(
      card_header("Location Details"),
      div(style = "color: grey;", "Click map marker to view info."),
      br(),
      h4(textOutput("selected_park_name")),
      h5(textOutput("selected_park_vac"), style = "color: #18bc9c; font-weight: bold;"),
      p(textOutput("selected_park_address")),
      
      # --- NEW: Specific Park Update Time ---
      div(style = "margin-bottom: 15px; font-size: 0.9em; color: #555;",
          icon("clock"), " Last Update: ",
          textOutput("selected_park_time", inline = TRUE)
      ),
      
      hr(),
      uiOutput("fav_button_ui") 
    )
  ),
  
  card(
    card_header("Overview Table"),
    DTOutput("parking_table")
  )
)

# ==============================================================================
# 4. SERVER LOGIC
# ==============================================================================

server <- function(input, output, session) {
  
  rv <- reactiveValues(data = NULL, selected_id = NULL, favorites = c(), status_mode = "", refresh_time = "")
  
  observeEvent(input$refresh_btn, {
    showNotification("Syncing...", type = "message", duration = 1)
    
    result <- get_live_parking_data()
    rv$data <- result$data
    rv$status_mode <- result$status
    rv$refresh_time <- format(Sys.time(), "%H:%M:%S") # Record click time
    
    if(result$status == "live") {
      showNotification("✅ Live Data Connected!", type = "message", duration = 3)
    } else {
      showNotification("⚠️ Offline Mode Active", type = "warning", duration = 5)
    }
  }, ignoreNULL = FALSE)
  
  # Output System Refresh Time
  output$sys_refresh_time <- renderText({
    if(rv$refresh_time == "") return("")
    paste("System Refreshed: ", rv$refresh_time)
  })
  
  output$status_badge <- renderUI({
    if(rv$status_mode == "live") span(class = "badge bg-success", "🟢 Live Online")
    else span(class = "badge bg-warning text-dark", "🟠 Offline Backup")
  })
  
  output$count_msg <- renderText({
    req(rv$data)
    paste("Monitoring", nrow(rv$data), "car parks.")
  })
  
  observeEvent(rv$data, {
    req(rv$data)
    districts <- sort(unique(rv$data$district))
    updateSelectInput(session, "district_select", choices = c("All Districts", districts), selected = "All Districts")
  })
  
  filtered_data <- reactive({
    req(rv$data)
    df <- rv$data
    if (input$district_select != "All Districts" && input$district_select != "Loading...") {
      if(input$district_select %in% df$district) df <- df %>% filter(district == input$district_select)
    }
    df <- df %>% filter(vacancy >= input$vacancy_filter)
    return(df)
  })
  
  output$map_plot <- renderLeaflet({
    req(rv$data)
    df <- filtered_data()
    m <- leaflet() %>% addTiles() %>% setView(114.16, 22.32, 11)
    
    if (nrow(df) > 0) {
      getColor <- function(vac) { sapply(vac, function(v) { if(v < 5) "red" else "green" }) }
      m <- m %>%
        addAwesomeMarkers(
          data = df, ~longitude, ~latitude,
          icon = awesomeIcons(icon = 'car', iconColor = 'white', library = 'fa', markerColor = getColor(df$vacancy)),
          popup = ~paste0("<b>", name, "</b><br>Vacancy: ", vacancy, "<br><span style='font-size:0.8em'>Updated: ", lastupdate, "</span>"),
          layerId = ~park_id
        )
    }
    return(m)
  })
  
  observeEvent(input$map_plot_marker_click, { rv$selected_id <- input$map_plot_marker_click$id })
  
  output$selected_park_name <- renderText({
    req(rv$selected_id, rv$data)
    sel <- rv$data %>% filter(park_id == rv$selected_id)
    if(nrow(sel)>0) paste0("📍 ", sel$name) else ""
  })
  
  output$selected_park_vac <- renderText({
    req(rv$selected_id, rv$data)
    sel <- rv$data %>% filter(park_id == rv$selected_id)
    if(nrow(sel)>0) paste0("🚗 Vacancy: ", sel$vacancy) else ""
  })
  
  output$selected_park_address <- renderText({
    req(rv$selected_id, rv$data)
    sel <- rv$data %>% filter(park_id == rv$selected_id)
    if(nrow(sel)>0) paste(sel$district, "- Hong Kong") else ""
  })
  
  output$selected_park_time <- renderText({
    req(rv$selected_id, rv$data)
    sel <- rv$data %>% filter(park_id == rv$selected_id)
    if(nrow(sel)>0) sel$lastupdate else "N/A"
  })
  
  output$fav_button_ui <- renderUI({
    req(rv$selected_id)
    if (rv$selected_id %in% rv$favorites) actionButton("toggle_fav", "Remove", icon = icon("trash"), class = "btn-danger", width = "100%")
    else actionButton("toggle_fav", "Save", icon = icon("star"), class = "btn-success", width = "100%")
  })
  
  observeEvent(input$toggle_fav, {
    req(rv$selected_id)
    if (rv$selected_id %in% rv$favorites) rv$favorites <- setdiff(rv$favorites, rv$selected_id)
    else rv$favorites <- c(rv$favorites, rv$selected_id)
  })
  
  observe({
    req(rv$data)
    if(length(rv$favorites) > 0) {
      fav <- rv$data %>% filter(park_id %in% rv$favorites)
      updateSelectInput(session, "fav_select", choices = c("Select..."="", setNames(fav$park_id, fav$name)))
    }
  })
  
  observeEvent(input$fav_select, {
    req(input$fav_select)
    rv$selected_id <- input$fav_select
    sel <- rv$data %>% filter(park_id == input$fav_select)
    if(nrow(sel) > 0) {
      leafletProxy("map_plot") %>% setView(sel$longitude, sel$latitude, 15) %>%
        clearPopups() %>% addPopups(sel$longitude, sel$latitude, paste0(sel$name, "<br>Vacancy: ", sel$vacancy))
    }
  })
  
  output$parking_table <- renderDT({
    req(filtered_data())
    datatable(filtered_data() %>% select(name, district, vacancy, lastupdate), options = list(pageLength = 5), selection = 'single')
  })
}

shinyApp(ui, server)
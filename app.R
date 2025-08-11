# app.R

library(shiny)
library(leaflet)
library(dplyr) # For data manipulation
library(DT)    # For interactive tables (though reactable is used for the main table)
library(reactable)
library(shinyMobile)

# --- Data Storage ---
fruit_file <- "data/fruit.csv"

# --- User Interface (UI) ---
ui <- f7Page(
  tags$head(
    tags$style(HTML("
      .fruit-card {
        border: 1px solid #ddd;
        border-radius: 8px;
        padding: 15px;
        margin-bottom: 15px;
        box-shadow: 2px 2px 8px rgba(0,0,0,0.1);
        display: flex;
        flex-direction: column;
        position: relative; /* Needed for absolute positioning of the actionButton */
        overflow: hidden; /* Ensures button doesn't spill out if padding is small */
      }
      .card-header {
        display: flex;
        justify-content: space-between;
        margin-bottom: 10px;
        font-size: 0.9em;
        color: #555;
      }
      .card-body {
        display: flex;
        justify-content: space-between;
        align-items: center;
        margin-bottom: 10px;
      }
      .fruit-name {
        font-size: 1.2em;
        font-weight: bold;
      }
      .fruit-rating {
        font-size: 1.2em;
        color: #28a745; /* Green for ratings */
      }
      .card-footer {
        display: flex;
        justify-content: space-between;
        font-size: 0.8em;
        color: #777;
      }
      .fruit-note {
        flex-grow: 1;
        margin-right: 10px;
      }

      /* Style for the invisible action button covering the card */
      .card-action-button {
        position: absolute;
        top: 0;
        left: 0;
        width: 100%;
        height: 100%;
        background: transparent;
        border: none;
        padding: 0;
        margin: 0;
        cursor: pointer;
        z-index: 1; /* Ensure it's above other card content for clicking */
      }
      /* Ensure other content is clickable by putting it on top of the button */
      .card-content {
        position: relative;
        z-index: 2; /* Content should be above the button */
        width: 100%;
        height: 100%;
        display: flex;
        flex-direction: column;
        justify-content: space-between;
      }
      /* Remove default button hover/focus styles if desired */
      .card-action-button:hover, .card-action-button:focus {
        background-color: rgba(0,0,0,0.03); /* Subtle hover effect */
        outline: none;
      }
    "))
  ),
  title = "Fruit Finder",
  # Set theme and color (optional)
  options = list(dark = FALSE, color = "#007aff"), # iOS blue, can change
  
  # Main Content Area (replaces mainPanel)
  f7SingleLayout(
    navbar = f7Navbar(
      title = "Fruit Finder",
      left_panel = F, # Add a button to open the left panel
      hairline = FALSE, # Remove thin border line
      shadow = TRUE # Add shadow
    ),
    
    # Your map goes here (it's the 'content' of the layout)
    f7Block(
      leafletOutput("fruit_map", height = 300) # Adjust height for mobile
    ),
    
    # Tabs at the bottom (also content of the layout)
    f7Tabs(
      animated = TRUE, # Smooth transition between tabs
      id = "main_tabs",
      f7Tab(
        tabName = "socialFeed",
        title = "Social Feed",
        icon = f7Icon("person_2_fill"), # Icon for social feed
        active = TRUE, # Make this the default active tab
        f7Block(
          uiOutput("fruit_cards")
        )
      ),
      f7Tab(
        tabName = "fruitExplorer",
        title = "Explorer",
        icon = f7Icon("map_fill"), # Icon for explorer
        f7Block(
          selectizeInput(
            "exp_fruit", "Fruit Type:",
            choices = NULL,
            multiple = FALSE,
            options = list(create = FALSE)
          ),
          br(),
          uiOutput("fruit_explorer")
        )
      ),
      f7Tab(
        tabName = "addRemove",
        title = "Add/Remove",
        icon = f7Icon("minus_slash_plus"), # Icon for explorer
        f7Block(
            f7Radio(
              inputId = "map_mode",
              label = "Map Mode:",
              choices = c(
                "visit" = "Log New Visit",
                "newfruit" = "Add New Fruit"
              ),
              selected = "Log New Visit"
            )
          ),
          
          # Conditional panel for adding a new fruit
          conditionalPanel(
            condition = "input.map_mode == 'Add New Fruit'",
            f7Block(
              h4("Drop a Pin to Add a New Fruit"),
              f7Text("fruit_name", "Fruit Name:"),
              f7Block( # Wrap selectizeInput in f7Block for consistent styling
                selectizeInput(
                  "user_a", "Your Name:",
                  choices = NULL,
                  multiple = FALSE,
                  options = list(create = TRUE)
                )
              ),
              br(),
              f7Text("note", "Note:"),
              f7Stepper("rating_new", "Rating:", min = 1, max = 5, value = 3, step = 1),
              f7Select(
                "difficulty_level", "Difficulty Level:",
                choices = c("Very Low", "Low", "Medium", "High", "Very High")
              ),
              f7Button("submit_new_fruit", "Add Fruit")
            )
          ),
          
          # Conditional panel for checking visited fruit
          conditionalPanel(
            condition = "input.map_mode == 'Log New Visit'",
            f7Block(
              h4("Mark a Fruit as Visited"),
              textOutput("selected_visit_label"),
              f7Block( # Wrap selectizeInput in f7Block
                selectizeInput(
                  "user_b", "Your Name:",
                  choices = NULL,
                  multiple = FALSE,
                  options = list(create = TRUE)
                )
              ),
              br(),
              f7Text("visitor_note", "Note:"),
              f7Stepper("rating_ext", "Rating:", min = 1, max = 5, value = 3, step = 1),
              br(),
              f7Button("mark_visited", "Mark as Visited")
            )
          )
      ),
      f7Tab(
        tabName = "userRankings",
        title = "User Rankings",
        icon = f7Icon("star_fill"), # Icon for rankings
        f7Block(
          tableOutput("user_rankings_table")
          # Add your user ranking plot/table here
        )
      )
    ) # End f7Tabs
  ) # End f7SingleLayout
) # End f7Page

# ... (rest of your server logic remains the same) ...

# --- Server Logic (remains largely the same) ---
server <- function(input, output, session) {
  
  # Reactive value to store and update fruit data
  fruit <- reactiveVal(NULL)
  observe({
    if (!file.exists(fruit_file)) {
      fruit_data <- data.frame(
        id = character(),
        name = character(),
        note = character(),
        difficulty = character(),
        latitude = numeric(),
        longitude = numeric(),
        added_date = as.POSIXct(character()),
        visited_by = character(),
        rating = numeric(),
        type = as.character(),
        creator = as.character(),
        stringsAsFactors = FALSE
      )
      write.csv(fruit_data, fruit_file, row.names = FALSE)
    } else {
      fruit_data <- read.csv(fruit_file, stringsAsFactors = FALSE)
      fruit_data$added_date <- as.POSIXct(fruit_data$added_date)
      print(fruit_data)
    }
    fruit(fruit_data) # This will be the initial value of your reactiveVal
  })
  
  # user and fruit database  
  userbase <- reactive({
    req(fruit())
    fruit_data <- fruit()
  userbase <- sort(unique(fruit_data$visited_by))
  # Ensure the userbase is initialized if fruit_data is empty
  if (length(userbase) == 0) {
    userbase <- c("Guest") # Provide a default if no users exist yet
  }
  print(userbase)
  userbase
  })
  observeEvent(userbase(), {
    updateSelectizeInput(
      session = session,
      inputId = "user_a", # The ID of your selectizeInput in the UI
      choices = userbase(),
      server = TRUE # Recommended for large datasets or dynamic choices
    )
    updateSelectizeInput(
      session = session,
      inputId = "user_b", # The ID of your selectizeInput in the UI
      choices = userbase(),
      server = TRUE # Recommended for large datasets or dynamic choices
    )
  })
  fruitbase <- reactive({
    req(fruit())
    fruit_data <- fruit()
    fruitbase <- sort(unique(fruit_data$name))
    # Ensure the fruitbase is initialized if fruit_data is empty
    if (length(fruitbase) == 0) {
      fruitbase <- c("Guest") # Provide a default if no users exist yet
    }
    fruitbase
  })
  observeEvent(fruitbase(), {
    updateSelectizeInput(
      session = session,
      inputId = "exp_fruit", # The ID of your selectizeInput in the UI
      choices = fruitbase(),
      server = TRUE # Recommended for large datasets or dynamic choices
    )
  })
  
  selectedFruit <- reactiveVal(NULL)
  
  # --- Map Rendering ---
  output$fruit_map <- renderLeaflet({
    leaflet() %>%
      addTiles() %>% # Add default OpenStreetMap tiles
      setView(lng = -121.4944, lat = 38.5781, zoom = 12) # Default to Sacramento, CA
  })
  
  # --- Observe map clicks for adding new fruit ---
  observeEvent(input$fruit_map_click, {
    if (input$map_mode == "Add New Fruit") {
      click <- input$fruit_map_click
      leafletProxy("fruit_map") %>%
        clearMarkers() %>%
        addMarkers(
          lng = click$lng, lat = click$lat,
          popup = "New Fruit Location (click 'Add Fruit' to save)"
        )
    }
  })
  observeEvent(input$fruit_map_marker_click,{
    fruit_data <- fruit()
    selectedFruit(input$fruit_map_marker_click$id)
    showNotification(paste("Selected:", input$fruit_map_marker_click$id), type = "message")
    
 
    if(is.null(input$fruit_map_marker_click$id)){
      output$selected_visit_label <- renderText({"No Fruit Selected!"})
    } else {
      req(selectedFruit())
      output$selected_visit_label <- renderText({paste(fruit_data$name[match(selectedFruit(),fruit_data$id)]," created by ",fruit_data$visited_by[match(selectedFruit(),fruit_data$id)],sep = "")})
    }
    
  })
  
  # --- Submit New Fruit ---
  observeEvent(input$submit_new_fruit, {
    req(input$fruit_name, input$user_a, input$note,
        input$difficulty_level, input$fruit_map_click)
    
    click <- input$fruit_map_click
    print(click)
    new_id <- paste0("new_", Sys.time() %>% as.integer())
    
    new_fruit <- data.frame(
      id = new_id,
      name = input$fruit_name,
      note = input$note,
      difficulty = input$difficulty_level,
      latitude = click$lat,
      longitude = click$lng,
      visited_by = input$user_a,
      added_date = Sys.time(),
      rating = input$rating_new,
      type = "new",
      creator = input$user_a,
      stringsAsFactors = FALSE
    )
    
    current_fruit <- fruit()
    updated_fruit <- rbind(current_fruit, new_fruit)
    write.csv(updated_fruit, fruit_file, row.names = FALSE)
    fruit(updated_fruit)
    
    userbase_new <- c(updated_fruit$visited_by,updated_fruit$name)
    
    # Update userbase for new users added via selectizeInput
    current_userbase <- sort(unique(userbase_new))
    updateSelectizeInput(session, "user_a", choices = current_userbase, selected = input$user_a)
    updateSelectizeInput(session, "user_b", choices = current_userbase, selected = input$user_a) # Update for user_b as well
    showNotification(paste("Fruit Added!"), type = "message")
    leafletProxy("fruit_map") %>% clearMarkers()
  })
  
  # --- Update map markers based on current fruit and map mode ---
  observe({
    current_fruit <- fruit()
    
    leafletProxy("fruit_map") %>%
      clearMarkers()
    
    if (input$map_mode == "Log New Visit" && nrow(current_fruit) > 0) {
      # Filter to only show actual fruit locations (where lat/lng are present)
      mappable_fruit <- current_fruit %>%
        filter(!is.na(latitude) & !is.na(longitude))
      
      if (nrow(mappable_fruit) > 0) {
        leafletProxy("fruit_map") %>%
          addMarkers(
            data = mappable_fruit,
            lng = ~longitude,
            lat = ~latitude,
            layerId = ~id,
            popup = ~paste0("<b>", name, "</b><br>",
                            "Note: ", note, "<br>",
                            "Difficulty: ", difficulty, "<br>",
                            "Added by: ", visited_by, "<br>", # Changed to reflect who added it
                            "Rating: ", rating, "<br>",
                            "Added Date: ", format(added_date, "%Y-%m-%d %H:%M"))
          )
      }
    }
  })
  
  # --- Mark as Visited ---
  observeEvent(input$mark_visited, {
    req(selectedFruit(), input$user_b)
    
    current_fruit <- fruit()
    selected_id <- selectedFruit()
    visitor_name <- input$user_b
    
    # Retrieve the details of the *original* fruit being "visited"
    # We need its name, note, difficulty to replicate the entry
    original_fruit_details <- current_fruit %>%
      filter(id == selected_id) %>%
      slice(1) # Take the first if duplicates exist (shouldn't for IDs)
    
    if (nrow(original_fruit_details) == 0) {
      
      showNotification(paste("No Fruit Selected"), type = "error")
      return()
    }
    
    # Create a new entry for the visit
    new_id_visit <- paste0("visit_", Sys.time() %>% as.integer())
    
    new_visit_entry <- data.frame(
      id = new_id_visit,
      name = original_fruit_details$name, # Use the name of the fruit being visited
      note = input$visitor_note, 
      difficulty = original_fruit_details$difficulty, # Keep original difficulty
      latitude = original_fruit_details$latitude, # This is a visit entry, no new location
      longitude = original_fruit_details$longitude, # This is a visit entry, no new location
      visited_by = visitor_name,
      added_date = Sys.time(), # This is the visit date
      rating = input$rating_ext,
      type = "visit",
      creator = original_fruit_details$creator,
      stringsAsFactors = FALSE
    )
    
    updated_fruit <- rbind(current_fruit, new_visit_entry)
    write.csv(updated_fruit, fruit_file, row.names = FALSE)
    fruit(updated_fruit)
    
    userbase_new <- c(updated_fruit$visited_by,updated_fruit$name)
    
    # Update userbase for new users added via selectizeInput
    current_userbase <- sort(unique(userbase_new))
    updateSelectizeInput(session, "user_a", choices = current_userbase, selected = input$user_b)
    updateSelectizeInput(session, "user_b", choices = current_userbase, selected = input$user_b)
    showNotification(paste("Visit Logged!"), type = "message")
    # Clear form inputs after submission
  })
  
  # --- (Social Feed) ---
  output$fruit_cards <- renderUI({
    fruit_data <- fruit()

    if (nrow(fruit_data) == 0) {
      return(p("No fruit entries to display yet."))
    }
    
    # Create a list of card elements
    card_list <- lapply(1:nrow(fruit_data), function(i) {
      row <- fruit_data[i, ]
      card_id <- paste0("fruit_card_", row$id)
      div(class = "fruit-card",
          actionButton(
            inputId = card_id,
            label = "", # No label, as it's hidden
            class = "card-action-button"
          ),
          div(class = "card-header",
              div(class = "visited-by", paste("Visited by:", row$visited_by)),
              div(class = "visited-date", format(row$added_date, "%Y-%m-%d %H:%M"))
          ),
          div(class = "card-body",
              div(class = "fruit-name", row$name),
              div(class = "fruit-rating", paste("Rating:", row$rating, "/ 5"))
          ),
          div(class = "card-footer",
              div(class = "fruit-note", paste("Note:", row$note)),
              div(class = "fruit-difficulty", paste("Difficulty:", row$difficulty))
          )
      )
    })
    
    # Return all cards wrapped in a div
    do.call(div, card_list)
  })
  observe({
    fruit_data <- fruit()
    if (nrow(fruit_data) == 0) return()
    
    lapply(fruit_data$id, function(id) {
      button_id <- paste0("fruit_card_", id)
      
      observeEvent(input[[button_id]], {
        showNotification(paste("Clicked View Details for Fruit ID:", id), type = "message")
        target_lon <- fruit_data$longitude[match(id,fruit_data$id)]
        target_lat <- fruit_data$latitude[match(id,fruit_data$id)]
        target_zoom <- 17  # Adjust as needed
        map_proxy <- leafletProxy("fruit_map",session)
        map_proxy %>% setView(lng = target_lon, lat = target_lat, zoom = target_zoom)
      })
    })
  }) 
  
  # --- (Explorer Feed) ---
  output$fruit_explorer <- renderUI({
    req(input$exp_fruit)
    fruit_data <- fruit()
    fruit_data <- fruit_data %>% filter(name == input$exp_fruit & type == "new")
    
    if (nrow(fruit_data) == 0) {
      return(p("No fruit entries to display yet."))
    }
    
    # Create a list of card elements
    card_list <- lapply(1:nrow(fruit_data), function(i) {
      row <- fruit_data[i, ]
      card_id <- paste0("exp_card_", row$id)
      div(class = "fruit-card",
          actionButton(
            inputId = card_id,
            label = "", # No label, as it's hidden
            class = "card-action-button"
          ),
          div(class = "card-header",
              div(class = "visited-by", paste("Created by:", row$visited_by)),
              div(class = "visited-date",  format(row$added_date, "%Y-%m-%d %H:%M"))
          ),
          div(class = "card-body",
              div(class = "fruit-name", row$name),
              div(class = "fruit-rating", paste("Rating:", row$rating, "/ 5"))
          ),
          div(class = "card-footer",
              div(class = "fruit-note", paste("Note:", row$note)),
              div(class = "fruit-difficulty", paste("Difficulty:", row$difficulty))
          )
      )
    })
    
    # Return all cards wrapped in a div
    do.call(div, card_list)
  })
  observe({
    fruit_data <- fruit()
    if (nrow(fruit_data) == 0) return()
    
    lapply(fruit_data$id, function(id) {
      button_id <- paste0("exp_card_", id)
      
      observeEvent(input[[button_id]], {
        showNotification(paste("Clicked View Details for Fruit ID:", id), type = "message")
        target_lon <- fruit_data$longitude[match(id,fruit_data$id)]
        target_lat <- fruit_data$latitude[match(id,fruit_data$id)]
        target_zoom <- 17  # Adjust as needed
        map_proxy <- leafletProxy("fruit_map",session)
        map_proxy %>% setView(lng = target_lon, lat = target_lat, zoom = target_zoom)
      })
    })
  }) 
  
  # output$user_rankings_plot <- renderPlot({...})
  output$user_rankings_table <- renderTable({
    fruit_data <- fruit()
    user_scores <- data.frame("Name" = userbase())
    
    creations <- fruit_data %>% filter(type == "new") %>% group_by(creator) %>% summarise(Count = n())
    fnds <- fruit_data %>% filter(type == "visit") %>% group_by(creator) %>% summarise(Count = n())
    vsts <- fruit_data %>% filter(type == "visit") %>% group_by(visited_by) %>% summarise(Count = n())
    
    user_scores$Creates <- creations$Count[match(user_scores$Name,creations$creator)]
    user_scores$Finds <- fnds$Count[match(user_scores$Name,fnds$creator)]
    user_scores$Visits <- vsts$Count[match(user_scores$Name,vsts$visited_by)]
    user_scores <- user_scores %>% rowwise() %>% mutate(Total = sum(Creates*2,Finds,Visits,na.rm = T))
    user_scores <- user_scores %>% arrange(Total)
    user_scores$Rank <- 1:nrow(user_scores)
    
    user_scores <- user_scores %>% select(Rank,Name,Creates,Finds,Visits,Total)
    user_scores
    
    
  })

}

shinyApp(ui = ui, server = server)

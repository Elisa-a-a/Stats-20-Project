#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#
#---------------------------------------------------------------------------
#1.LOAD PACKAGES AND IMAGES
#---------------------------------------------------------------------------
library(shiny)
library(png)
map_image <- readPNG("www/UCLA_Campus_Map.png.png") #load in map image
image_height <- dim(map_image)[1] #setting map image height
image_width <- dim(map_image)[2]  #setting map width


#---------------------------------------------------------------------------
#2.CREATING DATAFRAMES
#---------------------------------------------------------------------------if (file.exists("map_data.rds")) {
#Creating Map Dataframe  
if (file.exists("map_data.rds")) {
  map_df <- readRDS("map_data.rds")
} else {
  map_df <- data.frame(
    loc_id = integer(), #location id, for internal use
    x_coord = numeric(), #location's x-coordinate on map
    y_coord = numeric(), #location's y-coordinate on map
    loc_name = character(), #location's name
    loc_area = character(), #located in Hill/Central/North/South Campus
    loc_type = character(), #Library/Cafe/etc.
    numof_reviews = integer(), #total number of reviews for each location
    avg_ratings = I(list()), #list of average ratings of categories
    all_reviews = I(list()) #list of all the reviews (just the reviews_df)
  )
}

# Creating empty reviews dataframe (initialize every location with one)
empty_reviews_df <- data.frame(
  reviewer_name = character(), #establishing as character variable
  stars_wifi = numeric(),      #establishing as numeric variable
  stars_outlet = numeric(),    #establishing as numeric variable
  stars_traffic = numeric(),   #establishing as numeric variable
  stars_noise = numeric(),     #establishing as numeric variable
  stars_seating = numeric(),   #establishing as numeric variable
  stars_overall = numeric(),   #establishing as numeric variable
  write_up = character()       #establishing as character variable
)

# -----------------------------------------------------------------------------
# 3. FUNCTIONS
# -----------------------------------------------------------------------------
#function to create a new location entry
add_location <- function (map_df, id, x, y, name, area, type, reviews=empty_reviews_df) {
  new_location <- data.frame(
    #same variables as map_df
    loc_id = id,
    x_coord = x,
    y_coord = y, 
    loc_name = name, 
    loc_area = area,
    loc_type = type,
    numof_reviews = 0,
    #setting variables that go into calculating avg_ratings. Currently empty
    avg_ratings = I(list(c(
      overall = NA,
      wifi = NA,
      outlet = NA,
      traffic = NA,
      noise = NA,
      seating = NA
    ))), 
    all_reviews = I(list(reviews))#parameterizing dataframe as empty for default
  )
  map_df <- rbind(map_df, new_location) #adds the new location as a row in map_df
  map_df
}

#sample reviews
sample_reviews_df <- data.frame(
  reviewer_name = c("Emily", "Daniel", "Sophia", "Michael", "Olivia",
                    "James", "Isabella", "Ethan", "Ava", "Noah"),
  stars_wifi    = c(5, 4, 4, 4, 4, 5, 4, 4, 3, 4),
  stars_outlet  = c(4, 3, 2, 3, 4, 4, 3, 3, 3, 4),
  stars_traffic = c(4, 2, 3, 4, 4, 3, 3, 2, 1, 4),
  stars_noise   = c(5, 4, 5, 4, 5, 4, 4, 2, 3, 3),
  stars_seating = c(4, 4, 5, 5, 4, 5, 4, 4, 2, 4),
  stars_overall = c(4, 3, 4, 4, 4, 4, 4, 3, 2, 4),
  write_up      = c("Beautiful building and a quiet atmosphere. Great for midterms.",
                    "Easy to focus here, but it gets crowded at night.",
                    "Love the reading rooms. Outlets are limited so come early.",
                    "Historic and inspiring. The study areas are comfortable.",
                    "Lots of floors so you can always find a quiet corner.",
                    "Great for long study sessions and the wifi is solid.",
                    "My go-to spot for finals. Bring a sweater!",
                    "Good for group work and coffee, but loud at lunch.",
                    "Okay for a quick session but hard to find seats at noon.",
                    "Cozy and central. Nice background energy.")
)

#SAMPLE MAP that includes example locations
if (nrow(map_df) == 0) {
  map_df <- add_location(map_df, 1, 1760, 1190, "Powell Library", "Central Campus", "Library", reviews=sample_reviews_df)
  map_df <- add_location(map_df, 2, 1860, 1685, "Young Research Library", "North Campus", "Library")
  map_df <- add_location(map_df, 3, 1580, 1020, "Kerckhoff Hall", "Central Campus", "Student Union")
  map_df <- add_location(map_df, 4, 1750, 680, "Court of Sciences Student Center", "South Campus", "Student Center")
}

#function that calcuates the average ratings in a review dataframe
calc_avg_ratings <- function(reviews_df) {
  average <- function(x) {
    if (length(x) == 0 || all(is.na(x))) {
      NA
    } else {
      round(mean(x, na.rm = TRUE), 1)
    }
  }
  c(
    #applies average to each measuring metric, including the overall rating
    overall = average(reviews_df$stars_overall),
    wifi = average(reviews_df$stars_wifi),
    outlet = average(reviews_df$stars_outlet),
    traffic = average(reviews_df$stars_traffic),
    noise = average(reviews_df$stars_noise),
    seating = average(reviews_df$stars_seating)
  )
}

# Turn a number of stars into text, like 4 -> "★★★★☆"
star_text <- function(n) {
  paste0(strrep("\u2605", n), strrep("\u2606", 5 - n))
}

# Send the full review (with category ratings) somewhere else
send_review_elsewhere <- function(review) {
  # Example: my_reviews <<- rbind(my_reviews, review)
  message("Detailed review submitted by: ", review$reviewer_name)  # placeholder
}

# A row of 5 clickable star buttons
# AI assistance: [AI-5], Styling the app and making the star-rating buttons interactive
star_input <- function(id, label) {
  div(class = "star-group",
      radioButtons(
        id, label,
        choices = setNames(as.character(1:5), rep("\u2605", 5)),
        selected = character(0),
        inline = TRUE
      ))
}

#Titles Star IDs
star_ids <- c("star_wifi", "star_outlet", "star_traffic", "star_noise", "star_seating")

# Base-R helper that builds CSS text
# AI assistance: [AI-7], Building the app's CSS with R helper functions
css <- function(...) {
  args <- list(...)
  paste0(gsub("_", "-", names(args)), ":", unlist(args), ";", collapse = " ")
}
# Base-R helper that builds one CSS rule: rule(".name", color = "red") -> ".name { color:red; }"
rule <- function(selector, ...) paste0(selector, " { ", css(...), " }")

# -----------------------------------------------------------------------------
# 4. STYLING
# -----------------------------------------------------------------------------
# AI assistance: [AI-4] Connecting the slider to map zoom.
# AI assistance: [AI-5], Styling the app and making the star-rating buttons interactive

app_css <- paste(
  rule("body", background = "#F4F2ED", color = "#222",
       font_family = "Helvetica, Arial, sans-serif"),
  rule(".side", width = "400px", max_width = "100%", height = "100vh",
       padding = "20px", overflow_y = "auto"),
  
  rule(".spot-card", display = "flex", gap = "16px", background = "white",
       border = "1px solid #E6E3DA", border_radius = "18px", padding = "14px",
       margin_bottom = "12px"),
  rule(".spot-card:hover", border_color = "#2F6B57"),
  rule(".spot-link", text_decoration = "none", color = "inherit",
       display = "block", cursor = "pointer"),
  rule(".info", flex = "1", display = "flex", flex_direction = "column",
       justify_content = "space-between"),
  rule(".name", font_weight = "bold", font_size = "17px"),
  rule(".meta", color = "#777", font_size = "14px"),
  rule(".bottom", display = "flex", justify_content = "space-between",
       align_items = "center"),
  rule(".green-btn", background = "white", color = "#2F6B57",
       border = "1.5px solid #2F6B57", border_radius = "12px",
       padding = "8px 14px", font_weight = "bold"),
  rule(".solid-btn", background = "#2F6B57", color = "white", border = "none",
       border_radius = "12px", padding = "10px 18px", font_weight = "bold"),
  
  rule(".bar-row", display = "flex", align_items = "center", gap = "8px",
       margin = "4px 0"),
  rule(".bar-track", flex = "1", height = "10px", background = "#E6E3DA",
       border_radius = "6px"),
  rule(".bar-fill", height = "10px", background = "#F4C242",
       border_radius = "6px"),
  rule(".big-number", font_size = "48px", text_align = "center"),
  rule(".stars", color = "#F4C242"),
  rule(".review", padding = "12px 0", border_bottom = "1px solid #E6E3DA"),
  
  # Full-screen review page: covers the whole viewport on any device
  rule(".review-fullscreen", position = "fixed", top = "0", left = "0",
       right = "0", bottom = "0", z_index = "1000", background = "#F4F2ED",
       color = "#222", overflow_y = "auto", padding = "24px 40px",
       box_sizing = "border-box"),
  rule(".review-fullscreen .form-group", max_width = "700px"),
  rule(".review-fullscreen textarea", min_height = "150px"),
  
  # Star rating: hide the radio circles, show each choice as a star.
  # A star turns gold if it is checked, hovered, or comes before a checked/hovered star.
  rule(".star-group", margin_bottom = "12px"),
  rule(".star-group .radio-inline", padding_left = "0", margin = "0", cursor = "pointer"),
  rule(".star-group .radio-inline input", display = "none"),
  rule(".star-group .radio-inline span", font_size = "30px", color = "#ccc", padding = "0 2px"),
  rule(".star-group .radio-inline:has(input:checked) span, .star-group .radio-inline:has(~ .radio-inline input:checked) span, .star-group .radio-inline:hover span, .star-group .radio-inline:has(~ .radio-inline:hover) span",
       color = "#f5b301"),
  paste0("@media (max-width: 600px) { ",
         rule(".review-fullscreen", padding = "16px"), " }"),
  sep = "\n"
)

# -----------------------------------------------------------------------------
# 5. UI
# -----------------------------------------------------------------------------
#creates UI variable for the final app output
ui <- fluidPage(
  #creates the left panel for reviews and map zoom slider
  sidebarLayout(
    sidebarPanel(
      #establishes width of the sidebar
      width = 5,
      #adapting the slider initially given by the shiny app into a scaler for the map
      sliderInput(
        "map_zoom",
        "Map zoom:",
        min = 100, #sets full map to 100%
        max = 400, #maximizes zoom to 400%
        value = 100,
        step = 10, #set the steps on the slider to 10
        post = "%"
      ),
      #load in colors, spacing, fonts, layout, and the star-rating buttons to respond to clicks
      tags$head(tags$style(HTML(app_css))),
      #tells shiny to treat these strings as outputs, not strings
      div(class = "side", uiOutput("sidebar")),
      
      #outputs the x and y coordinates of where on the map the cursor clicks
      textOutput("x"),
      textOutput("y")
      
    ),
    #creates the right panel for the map
    mainPanel(
      #establishes width of the the map container
      width = 7,
      div(
        style = "height: 625px; overflow: auto;", #determines the cropping of the map
        uiOutput("map_container") #outputs map
      )
    )
  )
)

# -----------------------------------------------------------------------------
# 6. SERVER
# -----------------------------------------------------------------------------
#creates server variable for the final app output
server <- function(input, output, session) {
  
  map_data   <- reactiveVal(map_df)
  selected_spot <- reactiveVal(0)   # 0 = not looking at a spot's reviews
  rating_spot   <- reactiveVal(0)   # 0 = not on the rating form
  new_loc_coords <- reactiveVal(NULL)
  creating_loc <- reactiveVal(FALSE)
  
  # Open the full-screen form for a spot
  # (the form is re-rendered each time it opens, so its star inputs start empty)
  open_form <- function(spot_id) {
    rating_spot(spot_id)
  }  
  
  # Button clicks
  observeEvent(input$back,      { selected_spot(0) })
  
  # "Rate this spot" and "open spot" on each card -> one pair of observers per spot,
  # created once for every location id 
  registered_ids <- c()
  observe({
    ids <- map_data()$loc_id
    for (id in setdiff(ids, registered_ids)) {
      local({
        i <- id
        observeEvent(input[[paste0("open_", i)]], { selected_spot(i) })
        observeEvent(input[[paste0("rate_", i)]], { open_form(i) })
      })
    }
    registered_ids <<- union(registered_ids, ids)
  })
  
  # "Write a review" on the reviews page -> open the form
  observeEvent(input$write_review, { open_form(selected_spot()) })
  
  # Back button on the form -> all the way back to the landing page
  observeEvent(input$cancel_rating, {
    rating_spot(0)
    selected_spot(0)
  })
  
  # Submit on the form -> save the review
  observeEvent(input$submit_review, {
    
    ratings <- c(input$star_wifi, input$star_outlet, input$star_traffic,
                 input$star_noise, input$star_seating)
    
    if (length(ratings) < 5) {
      showNotification("Please rate all 5 categories.", type = "warning")
      
    } else if (trimws(input$review_text) == "") {
      showNotification("Please write a short review first.", type = "error")
      
    } else {
      who <- if (trimws(input$review_name) == "") "Anonymous Bruin" else input$review_name
      
      # radio buttons return text, so turn the ratings into numbers
      ratings <- as.numeric(ratings)
      
      # Overall stars = average of the 5 categories, rounded to a whole star
      overall <- round(mean(as.numeric(ratings)))
      
      # Row for the app's own reviews (same columns as `reviews`)
      new_review <- data.frame(
        reviewer_name = who,
        stars_wifi = ratings[1],
        stars_outlet = ratings[2],
        stars_traffic = ratings[3],
        stars_noise = ratings[4],
        stars_seating = ratings[5],
        stars_overall = overall,
        write_up = input$review_text
      )
      #updating procedure
      data <- map_data()
      i <- which(data$loc_id == rating_spot())
      data$all_reviews[[i]] <- rbind(new_review, data$all_reviews[[i]])
      data$numof_reviews[i] <- nrow(data$all_reviews[[i]])
      data$avg_ratings[[i]] <- calc_avg_ratings(data$all_reviews[[i]])
      map_data(data)
      saveRDS(data, "map_data.rds")
      # Show the spot's reviews page so they can see their new review
      selected_spot(rating_spot())
      rating_spot(0)
      showNotification("Thanks for your review!")
    }
    
  })
  
  # Map Click
  # AI assistance: [AI-2], Rendering the image as a clickable R plot
  observeEvent(input$map_click, {
    x <- input$map_click$x
    y <- input$map_click$y
    data <- map_data()
    distances <- sqrt((data$x_coord - x)^2 + (data$y_coord - y)^2)
    closest <- which.min(distances)
    #creating pixel radius of each location  
    #if old location-> does not create a new location
    if(distances[closest] <= 100) {
      selected_spot(data$loc_id[closest])
      creating_loc(F)
    } else {
      #if new location-> creates a new location
      new_loc_coords(list(x=x, y=y))
      creating_loc(T)
    }
  })
  
  # Save new location
  observeEvent(input$save_new_location, {
    req(new_loc_coords())
    
    if (trimws(input$new_loc_name) == "") {
      showNotification("Please enter a location name.", type = "warning")
      return()
    }
    
    data <- map_data()
    coords <- new_loc_coords()
    
    new_id <- if (nrow(data) == 0) {
      1
    } else {
      max(data$loc_id, na.rm = TRUE) + 1
    }
    
    data <- add_location(
      data,
      new_id,
      coords$x,
      coords$y,
      trimws(input$new_loc_name),
      input$new_loc_area,
      input$new_loc_type
    )
    
    map_data(data)
    saveRDS(data, "map_data.rds")
    
    creating_loc(F)
    new_loc_coords(NULL)
    selected_spot(new_id)
    showNotification("Location added successfully!")
  })
  #if cancelled
  observeEvent(input$cancel_new_location, {
    creating_loc(F)
    new_loc_coords(NULL)
  })
  
  # The sidebar: rating form OR reviews OR list
  output$sidebar <- renderUI({
    if (creating_loc()) {
      #new location form
      tagList(
        h2("Add a new study spot"),
        textInput("new_loc_name", "Location name"),
        selectInput(
          "new_loc_area",
          "Campus area",
          choices = c(
            "Central Campus",
            "North Campus",
            "South Campus",
            "Hill"
          )
        ),
        selectInput(
          "new_loc_type",
          "Location type",
          choices = c(
            "Library",
            "Cafe",
            "Student Union",
            "Student Center",
            "Other"
          )
        ),
        actionButton("save_new_location", "Save location"),
        actionButton("cancel_new_location", "Cancel")
      )
      
    } else if (rating_spot() != 0) {
      
      # FULL-SCREEN RATING FORM
      data <- map_data()
      spot <- data[data$loc_id == rating_spot(), ]
      
      div(class = "review-fullscreen",
          actionButton("cancel_rating", "\u2190 Back"),
          h2(paste("Review", spot$loc_name)),
          textInput("review_name", "Reviewer name (optional)"),
          star_input("star_wifi",    "Wi-Fi quality"),
          star_input("star_outlet",  "Outlet access"),
          star_input("star_traffic", "Busyness"),
          star_input("star_noise",   "Noise level"),
          star_input("star_seating", "Seating availability"),
          textAreaInput("review_text", "Overall thoughts", width = "100%"),
          actionButton("submit_review", "Submit", class = "solid-btn")
      )
      
    } else if (selected_spot() == 0) {
      
      # LANDING PAGE: list of study spots 
      tagList(
        h5("Search UCLA study spots"),
        textInput("search", label = NULL, placeholder = "Search by name or area of campus"),
        uiOutput("spot_list")
      )
      
    } else {
      
      # REVIEWS VIEW
      req(selected_spot() > 0)
      data <- map_data()
      idx <- which(data$loc_id == selected_spot())
      req(length(idx) == 1)
      spot <- data[idx, ]
      these_reviews <- data$all_reviews[[idx]]
      n <- nrow(these_reviews)
      avg <- calc_avg_ratings(these_reviews)["overall"]
      
      bars <- lapply(5:1, function(k) {
        count <- sum(these_reviews$stars_overall == k, na.rm=T)
        percent <- ifelse(n==0, 0, 100 * count / n)
        div(class = "bar-row",
            span(k),
            div(class = "bar-track",
                div(class = "bar-fill", style = paste0("width:", percent, "%;"))))
      })
      
      review_list <- if (n==0) {
        p("No reviews yet. Be the first to review this spot!")
      }
      
      else {
        lapply(1:n, function(i) {
          r <- these_reviews[i, ]
          div(class = "review",
              strong(r$reviewer_name),
              div(class = "stars", star_text(r$stars_overall)),
              p(r$write_up))
        })
      }
      
      tagList(
        actionButton("back", "\u2190 Back"),
        h3(spot$loc_name),
        p(class = "meta", paste(spot$loc_area, "-", spot$loc_type)),
        
        fluidRow(
          column(7, bars),
          column(5,
                 div(class = "big-number", format(avg, nsmall = 1)),
                 div(class = "stars", style = "text-align:center;", star_text(round(avg))),
                 div(class = "meta", style = "text-align:center;", paste(n, "reviews")))
        ),
        
        br(),
        actionButton("write_review", "Write a review", class = "green-btn"),
        hr(),
        review_list
      )
    }
  })
  
  
  # The list of spot cards
  # AI assistance: [AI-6], Making cards and buttons clickable on Landing Page
  
  output$spot_list <- renderUI({
    
    data <- map_data()
    
    q <- tolower(input$search)
    if (is.null(q) || q == "") {
      shown <- data
    } else {
      shown <- data[grepl(q, tolower(data$loc_name)) | grepl(q, tolower(data$loc_area)), ]
    }
    
    if (nrow(shown) == 0) {
      return(p("No study spots found."))
    }
    
    lapply(1:nrow(shown), function(i) {
      s <- shown[i, ]
      
      avg <- calc_avg_ratings(s$all_reviews[[1]])["overall"]
      
      # the name is an actionLink (opens reviews) and the rate button is an actionButton
      div(class = "spot-card",
          div(class = "info",
              actionLink(
                paste0("open_", s$loc_id),
                label = tagList(
                  div(class = "name", s$loc_name),
                  div(class = "meta", paste(s$loc_area, "-", s$loc_type))
                ),
                class = "spot-link"
              ),
              div(class = "bottom",
                  strong(paste("\u2605", format(calc_avg_ratings(s$all_reviews[[1]])["overall"], nsmall = 1))),
                  actionButton(paste0("rate_", s$loc_id), "Rate this spot", class = "green-btn"))
          ))      
    })
  })
  
  # Map zoom feature
  # AI assistance: [AI-1] Connecting the slider to map zoom.
  output$map_container <- renderUI({
    zoom <- input$map_zoom / 100
    display_width <- round(720 * zoom) #adjusted for UI display
    display_height <- round(display_width * image_height / image_width)
    #plotting image
    plotOutput(
      "campus_map",
      width = paste0(display_width, "px"),
      height = paste0(display_height, "px"),
      click = clickOpts("map_click", clip = TRUE)
    )
  })
  
  output$campus_map <- renderPlot({
    par(mar = c(0, 0, 0, 0))
    
    plot(
      NA,
      xlim = c(0, image_width),
      ylim = c(0, image_height),
      xaxs = "i",
      yaxs = "i",
      asp = 1,
      axes = FALSE,
      xlab = "",
      ylab = ""
    )
    
    rasterImage(
      map_image,
      0, 0,
      image_width, image_height
    )
    # Retrieve location data
    data <- map_data()
    
    # Identify locations with valid coordinate
    # Draw pins for existing locations
    points(
      data$x_coord,
      data$y_coord,
      pch = 21,
      bg = "#FF0000",
      col = "#222222",
      cex = 1.5,
      lwd = 1.5
    )
  })
  #Creating "x" and "y" for cooridnate text outputs
  #AI assistance: [AI-3] Accessing and displaying clicked coordinates.
  output$x <- renderText({
    req(input$map_click)
    
    sprintf(
      "X: %.1f",
      input$map_click$x #calls x coord of the click value
    )
  })
  output$y <- renderText({
    req(input$map_click)
    
    sprintf(
      "Y: %.1f",
      input$map_click$y #calls y coord of the click value
    )
  })
}


# -----------------------------------------------------------------------------
# 7. RUN
# -----------------------------------------------------------------------------
shinyApp(ui, server)

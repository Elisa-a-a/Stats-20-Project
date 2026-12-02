#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(png)
#Parameterizing map image
map_image <- readPNG("~/Downloads/UCLA_Campus_Map.png.png")
image_height <- dim(map_image)[1]
image_width <- dim(map_image)[2]

#DATA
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

# Empty reviews (initialize every location with one)
empty_reviews_df <- data.frame(
  reviewer_name = character(),
  stars_wifi = numeric(),
  stars_outlet = numeric(),
  stars_traffic = numeric(),
  stars_noise = numeric(),
  stars_seating = numeric(),
  stars_overall = numeric(),
  write_up = character()
)

# -----------------------------------------------------------------------------
# 2. FUNCTIONS
# -----------------------------------------------------------------------------
add_location <- function (map_df, id, x, y, name, area, type) {
  new_location <- data.frame(
    loc_id = id,
    x_coord = x,
    y_coord = y, 
    loc_name = name, 
    loc_area = area,
    loc_type = type,
    numof_reviews = 0,
    avg_ratings = I(list(c(
      overall = NA,
      wifi = NA,
      outlet = NA,
      traffic = NA,
      noise = NA,
      seating = NA
    ))), 
    all_reviews = I(list(empty_reviews_df))
  )
  map_df <- rbind(map_df, new_location)
  map_df
}
#SAMPLE MAP
if (nrow(map_df) == 0) {
  map_df <- add_location(map_df, 1, 1760, 1190, "Powell Library", "Central Campus", "Library")
  map_df <- add_location(map_df, 2, 1860, 1685, "Young Research Library", "North Campus", "Library")
  map_df <- add_location(map_df, 3, 1580, 1020, "Kerckhoff Hall", "Central Campus", "Student Union")
  map_df <- add_location(map_df, 4, 1750, 680, "Court of Sciences Student Center", "South Campus", "Student Center")
}
calc_avg_ratings <- function(reviews_df) {
  average <- function(x) {
    if (length(x) == 0 || all(is.na(x))) {
      NA
    } else {
      round(mean(x, na.rm = TRUE), 1)
    }
  }
  c(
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

# ---- Send the full review (with category ratings) somewhere else ----
send_review_elsewhere <- function(review) {
  # Example: my_reviews <<- rbind(my_reviews, review)
  message("Detailed review submitted by: ", review$reviewer_name)  # placeholder
}

# A row of 5 clickable star buttons
star_input <- function(id, label) {
  tags$div(
    class = "star-group", `data-input` = id,
    tags$label(label),
    tags$div(
      lapply(1:5, function(i) {
        tags$button(type = "button", class = "star-btn",
                    `data-value` = i, HTML("&#9733;"))
      })
    )
  )
}

star_ids <- c("star_wifi", "star_outlet", "star_traffic", "star_noise", "star_seating")


# -----------------------------------------------------------------------------
# 3. STYLING
# -----------------------------------------------------------------------------
app_css <- "
  body { background: #F4F2ED; color: #222; font-family: Helvetica, Arial, sans-serif; }
  .side { width: 400px; max-width: 100%; height: 100vh; padding: 20px; overflow-y: auto; }

  .spot-card { display: flex; gap: 16px; background: white; border: 1px solid #E6E3DA;
               border-radius: 18px; padding: 14px; margin-bottom: 12px; cursor: pointer; }
  .spot-card:hover { border-color: #2F6B57; }
  .photo { width: 110px; height: 110px; background: #D9D6CA; border-radius: 14px;
           display: flex; align-items: center; justify-content: center; flex-shrink: 0; }
  .info { flex: 1; display: flex; flex-direction: column; justify-content: space-between; }
  .name { font-weight: bold; font-size: 17px; }
  .meta { color: #777; font-size: 14px; }
  .bottom { display: flex; justify-content: space-between; align-items: center; }
  .green-btn { background: white; color: #2F6B57; border: 1.5px solid #2F6B57;
               border-radius: 12px; padding: 8px 14px; font-weight: bold; }
  .solid-btn { background: #2F6B57; color: white; border: none;
               border-radius: 12px; padding: 10px 18px; font-weight: bold; }

  .bar-row { display: flex; align-items: center; gap: 8px; margin: 4px 0; }
  .bar-track { flex: 1; height: 10px; background: #E6E3DA; border-radius: 6px; }
  .bar-fill { height: 10px; background: #F4C242; border-radius: 6px; }
  .big-number { font-size: 48px; text-align: center; }
  .stars { color: #F4C242; }
  .review { padding: 12px 0; border-bottom: 1px solid #E6E3DA; }

  /* Full-screen review page: covers the whole viewport on any device */
  .review-fullscreen { position: fixed; top: 0; left: 0; right: 0; bottom: 0;
                       z-index: 1000; background: #F4F2ED; color: #222;
                       overflow-y: auto; padding: 24px 40px; box-sizing: border-box; }
  .review-fullscreen .form-group { max-width: 700px; }
  .review-fullscreen textarea { min-height: 150px; }
  .star-group { margin-bottom: 12px; }
  .star-btn { background: none; border: none; font-size: 30px;
              color: #ccc; cursor: pointer; padding: 0 2px; }
  .star-btn.active, .star-btn:hover { color: #f5b301; }
  @media (max-width: 600px) { .review-fullscreen { padding: 16px; } }
"

star_js <- "
  // Clicking a star lights up all stars up to it and sends the value to Shiny
  $(document).on('click', '.star-btn', function() {
    var group = $(this).closest('.star-group');
    var val = $(this).data('value');
    group.find('.star-btn').each(function() {
      $(this).toggleClass('active', $(this).data('value') <= val);
    });
    Shiny.setInputValue(group.data('input'), val);
  });

  // Clear stored ratings each time the form opens
  Shiny.addCustomMessageHandler('reset_stars', function(ids) {
    ids.forEach(function(id) { Shiny.setInputValue(id, null); });
  });
"


# -----------------------------------------------------------------------------
# 4. UI
# -----------------------------------------------------------------------------
ui <- fluidPage(
  sidebarLayout(
    sidebarPanel(
      width = 5,
      
      sliderInput(
        "map_zoom",
        "Map zoom:",
        min = 100,
        max = 400,
        value = 100,
        step = 10,
        post = "%"
      ),
      tags$head(tags$style(HTML(app_css)), tags$script(HTML(star_js))),
      div(class = "side", uiOutput("sidebar")),
      
      textOutput("x"),
      textOutput("y")
      
    ),
    
    mainPanel(
      width = 7,
      div(
        style = "height: 625px; overflow: auto;",
        uiOutput("map_container")
      )
    )
  )
)


# -----------------------------------------------------------------------------
# 5. SERVER
# -----------------------------------------------------------------------------
server <- function(input, output, session) {
  
  map_data   <- reactiveVal(map_df)
  selected_spot <- reactiveVal(0)   # 0 = not looking at a spot's reviews
  rating_spot   <- reactiveVal(0)   # 0 = not on the rating form
  new_loc_coords <- reactiveVal(NULL)
  creating_loc <- reactiveVal(FALSE)
  
  # Open the full-screen form for a spot (and clear any old star ratings)
  open_form <- function(spot_id) {
    session$sendCustomMessage("reset_stars", as.list(star_ids))
    rating_spot(spot_id)
  }
  
  # ---- Button clicks ----
  observeEvent(input$open_spot, { selected_spot(input$open_spot) })
  observeEvent(input$back,      { selected_spot(0) })
  
  # "Rate this spot" on a card -> open the form
  observeEvent(input$rate_spot, { open_form(input$rate_spot) })
  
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
  
  #---- Map Click----
  observeEvent(input$map_click, {
    x <- input$map_click$x
    y <- input$map_click$y
    data <- map_data()
    distances <- sqrt((data$x_coord - x)^2 + (data$y_coord - y)^2)
    closest <- which.min(distances)
    
    if(distances[closest] <= 100) {
      selected_spot(data$loc_id[closest])
      creating_loc(F)
    } else {
      new_loc_coords(list(x=x, y=y))
      creating_loc(T)
    }
  })
  
  # ---- Save new location ----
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
  
  # ---- The sidebar: rating form OR reviews OR list ----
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
      
      # ===== FULL-SCREEN RATING FORM =====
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
      
      # ===== LANDING PAGE: list of study spots =====
      tagList(
        h5("Search UCLA study spots"),
        textInput("search", label = NULL, placeholder = "Search by name or area of campus"),
        uiOutput("spot_list")
      )
      
    } else {
      
      # ===== REVIEWS VIEW =====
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
  
  
  # ---- The list of spot cards ----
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
      
      open_js <- paste0("Shiny.setInputValue('open_spot', ", s$loc_id, ", {priority: 'event'})")
      rate_js <- paste0("event.stopPropagation(); Shiny.setInputValue('rate_spot', ", s$loc_id, ", {priority: 'event'})")
      
      div(class = "spot-card", onclick = open_js,
          div(class = "info",
              div(
                div(class = "name", s$loc_name),
                div(class = "meta", paste(s$loc_area, "-", s$loc_type))
              ),
              div(class = "bottom",
                  strong(paste("\u2605", format(calc_avg_ratings(s$all_reviews[[1]])["overall"], nsmall = 1))),
                  tags$button(class = "green-btn", onclick = rate_js, "Rate this spot"))
          ))
    })
  })
 # ---- Map zoom feature ----
  output$map_container <- renderUI({
    zoom <- input$map_zoom / 100
    display_width <- round(720 * zoom)
    display_height <- round(display_width * image_height / image_width)
    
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
  
  output$x <- renderText({
    req(input$map_click)
    
    sprintf(
      "X: %.1f",
      input$map_click$x
    )
  })
  output$y <- renderText({
    req(input$map_click)
    
    sprintf(
      "Y: %.1f",
      input$map_click$y
    )
  })
}


# -----------------------------------------------------------------------------
# 6. RUN
# -----------------------------------------------------------------------------
shinyApp(ui, server)

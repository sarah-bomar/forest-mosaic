# Ground cover classification shiny app
# 2026-06-03 Sarah Bomar (with gemini)

library(shiny)
library(ggplot2)
library(dplyr)
library(png)
library(tools)
library(here)

# --- 1. System Setup ---
warped_images_dir <- here("02_Data/processed/ch1_warped_quadrat_images")
quadrat_data_dir <- here("02_Data/processed/ch1_quadrat_data")

if (!dir.exists(quadrat_data_dir)) {
  dir.create(quadrat_data_dir, recursive = TRUE)
}

# Tells Shiny to serve images instantly without R processing lag
addResourcePath("quadrat_images", warped_images_dir)

# --- 2. Categories & Colors ---
class_colors <- c(
  "Native Grasses" = "#1b9e77",
  "Native Forbs" = "#1f78b4",
  "Ferns" = "#b2df8a",
  "Woody Mesic" = "#33a02c",
  "Woody Pyrophytic" = "#e31a1c",
  "Invasive" = "#ff7f00",
  "Bare Soil" = "#cab2d6",
  "Leaf Litter" = "#6a3d9a",
  "UNCLASSIFIED" = "white",
  "Moss and Lichen" = "#de14d7",
  "Woody Coniferous" = "#e0f542",
  "Live Tree" = "#228b22",
  "Not Identifiable" = "black",
  "Rock" = "#808080"
)

# --- 3. User Interface ---
ui <- fluidPage(
  titlePanel("Quadrat Point-Intercept Digitizer"),
  sidebarLayout(
    sidebarPanel(
      h4("1. Select Target Image"),
      selectInput(
        "image_select",
        "Queue (Untouched & In-Progress):",
        choices = NULL
      ),
      actionButton("refresh_btn", "Refresh Queue", class = "btn-info btn-sm"),
      hr(),

      h4("4. Classify Active Point"),
      p(em(
        "Progress is silently auto-saved after every single click.",
        style = "color:gray; font-size: 12px;"
      )),
      fluidRow(
        column(
          6,
          actionButton(
            "btn_grass",
            "Native Grasses",
            style = "background:#1b9e77; color:white; width:100%; margin-bottom:5px;"
          ),
          actionButton(
            "btn_forbs",
            "Native Forbs",
            style = "background:#1f78b4; color:white; width:100%; margin-bottom:5px;"
          ),
          actionButton(
            "btn_ferns",
            "Ferns",
            style = "background:#b2df8a; color:white; width:100%; margin-bottom:5px;"
          ),
          actionButton(
            "btn_mesic",
            "Woody Mesic",
            style = "background:#33a02c; color:white; width:100%; margin-bottom:5px;"
          ),
          actionButton(
            "btn_mossandlichen",
            "Moss and Lichen",
            style = "background:#de14d7; color:white; width:100%; margin-bottom:5px;"
          ),
          actionButton(
            "btn_not_identifiable",
            "Not Identifiable",
            style = "background:#000000; color:white; width:100%; margin-bottom:5px;"
          )
        ),
        column(
          6,
          actionButton(
            "btn_pyric",
            "Woody Pyrophytic",
            style = "background:#e31a1c; color:white; width:100%; margin-bottom:5px;"
          ),
          actionButton(
            "btn_inv",
            "Invasive",
            style = "background:#ff7f00; color:white; width:100%; margin-bottom:5px;"
          ),
          actionButton(
            "btn_soil",
            "Bare Soil",
            style = "background:#cab2d6; color:white; width:100%; margin-bottom:5px;"
          ),
          actionButton(
            "btn_litter",
            "Leaf Litter",
            style = "background:#6a3d9a; color:white; width:100%; margin-bottom:5px;"
          ),
          actionButton(
            "btn_Conifer",
            "Woody Coniferous",
            style = "background:#e0f542; color:white; width:100%; margin-bottom:5px;"
          ),
          actionButton(
            "btn_live_tree",
            "Live Tree",
            style = "background:#228b22; color:white; width:100%; margin-bottom:5px;"
          ),
          actionButton(
            "btn_rock",
            "Rock",
            style = "background:#808080; color:white; width:100%; margin-bottom:5px;"
          )
        ),
        # The new full-width Unclassify button
        actionButton(
          "btn_unclass",
          "Reset Point to UNCLASSIFIED / Flag",
          width = "100%",
          style = "background-color: #e67e22; color: white; font-weight: bold; margin-top: 5px;"
        ),
        hr(),

        h4("2. Image Adjustments"),
        sliderInput(
          "brightness",
          "Image Brightness:",
          min = 0.5,
          max = 3.0,
          value = 1.0,
          step = 0.1
        ),
        sliderInput(
          "zoom",
          "Image Magnification (Zoom):",
          min = 1,
          max = 5,
          value = 1,
          step = 0.5
        ),
        hr(),

        h4("3. Current Point Navigator"),
        h3(
          textOutput("active_node_text"),
          style = "color: #d9534f; font-weight: bold; text-align: center;"
        ),
        fluidRow(
          column(6, actionButton("prev_pt", "<< Previous", width = "100%")),
          column(6, actionButton("next_pt", "Next >>", width = "100%"))
        ),
        br(),
        checkboxInput(
          "show_markers",
          "Show Point Markers (X-Ray)",
          value = TRUE
        ),
        hr(),

        h4("5. Progress"),
        textOutput("progress_text"),
        hr(),
        uiOutput("dynamic_finish_btn")
      )
    ),

    mainPanel(
      div(
        style = "width: 800px; height: 800px; overflow: auto; border: 2px solid #555; background-color: #222;",
        uiOutput("dynamic_plot_container")
      )
    )
  )
)

# --- 4. Server Logic ---
server <- function(input, output, session) {
  active_node_id <- reactiveVal(1)
  nodes <- reactiveVal(NULL)

  save_nodes <- function(current_nodes, save_path) {
    if (requireNamespace("data.table", quietly = TRUE)) {
      data.table::fwrite(current_nodes, save_path)
    } else {
      write.csv(current_nodes, save_path, row.names = FALSE)
    }
  }

  output$dynamic_plot_container <- renderUI({
    req(input$image_select)
    plot_size <- 800 * input$zoom

    plotOutput(
      "quadrat_plot",
      click = "plot_click",
      width = plot_size,
      height = plot_size
    )
  })

  generate_grid <- function() {
    cell_breaks <- seq(0.02, 0.98, length.out = 11)
    grid_framework <- expand.grid(row = 1:10, col = 1:10)
    set.seed(42)
    grid_framework %>%
      rowwise() %>%
      mutate(
        x = runif(1, min = cell_breaks[col], max = cell_breaks[col + 1]),
        y = runif(1, min = cell_breaks[row], max = cell_breaks[row + 1])
      ) %>%
      ungroup() %>%
      mutate(id = 1:100, classification = "UNCLASSIFIED") %>%
      select(id, x, y, classification)
  }

  update_queue <- function() {
    all_warped <- list.files(
      warped_images_dir,
      pattern = "_warped\\.png$"
    )
    all_csvs <- list.files(quadrat_data_dir, pattern = "_data\\.csv$")

    finished_bases <- c()
    for (csv in all_csvs) {
      tmp_data <- read.csv(file.path(quadrat_data_dir, csv))
      if (!("UNCLASSIFIED" %in% tmp_data$classification)) {
        finished_bases <- c(finished_bases, gsub("_data\\.csv$", "", csv))
      }
    }

    bare_soil_bases <- character(0)
    for (csv in all_csvs) {
      tmp_data <- read.csv(file.path(quadrat_data_dir, csv))
      if ("Bare Soil" %in% tmp_data$classification) {
        bare_soil_bases <- c(bare_soil_bases, gsub("_data\\.csv$", "", csv))
      }
    }

    warped_bases <- file_path_sans_ext(all_warped)
    remaining_images <- all_warped[!(warped_bases %in% finished_bases)]
    bare_soil_images <- all_warped[warped_bases %in% bare_soil_bases]

    updateSelectInput(
      session,
      "image_select",
      choices = unique(c(bare_soil_images, remaining_images))
    )
  }

  # --- 5. Bare Soil Requeue Helper ---
  # Images with bare soil are kept in the queue even when they are otherwise complete, so they can be reviewed and reclassified after the soil/rock split.

  observe({
    update_queue()
  })

  observeEvent(input$refresh_btn, {
    update_queue()
  })

  observeEvent(input$image_select, {
    req(input$image_select)
    base_name <- file_path_sans_ext(input$image_select)
    csv_path <- file.path(quadrat_data_dir, paste0(base_name, "_data.csv"))

    if (file.exists(csv_path)) {
      saved_data <- read.csv(csv_path)
      nodes(saved_data)

      first_unclassified <- saved_data$id[
        saved_data$classification == "UNCLASSIFIED"
      ][1]
      if (is.na(first_unclassified)) {
        active_node_id(1)
      } else {
        active_node_id(first_unclassified)
      }
    } else {
      nodes(generate_grid())
      active_node_id(1)
    }
  })

  observeEvent(input$prev_pt, {
    if (active_node_id() > 1) active_node_id(active_node_id() - 1)
  })
  observeEvent(input$next_pt, {
    if (active_node_id() < 100) active_node_id(active_node_id() + 1)
  })

  observeEvent(input$plot_click, {
    req(nodes())
    click_x <- input$plot_click$x
    click_y <- input$plot_click$y
    current_nodes <- nodes()

    current_nodes <- current_nodes %>%
      mutate(distance = sqrt((x - click_x)^2 + (y - click_y)^2))
    active_node_id(current_nodes$id[which.min(current_nodes$distance)])
  })

  assign_class <- function(class_name) {
    req(nodes())
    current_nodes <- nodes()
    current_id <- active_node_id()

    current_nodes$classification[current_nodes$id == current_id] <- class_name
    nodes(current_nodes)

    base_name <- file_path_sans_ext(input$image_select)
    save_path <- file.path(quadrat_data_dir, paste0(base_name, "_data.csv"))
    save_nodes(current_nodes, save_path)

    if (current_id < 100) {
      active_node_id(current_id + 1)
    }
  }

  observeEvent(input$btn_grass, {
    assign_class("Native Grasses")
  })
  observeEvent(input$btn_forbs, {
    assign_class("Native Forbs")
  })
  observeEvent(input$btn_ferns, {
    assign_class("Ferns")
  })
  observeEvent(input$btn_mesic, {
    assign_class("Woody Mesic")
  })
  observeEvent(input$btn_pyric, {
    assign_class("Woody Pyrophytic")
  })
  observeEvent(input$btn_inv, {
    assign_class("Invasive")
  })
  observeEvent(input$btn_soil, {
    assign_class("Bare Soil")
  })
  observeEvent(input$btn_litter, {
    assign_class("Leaf Litter")
  })
  observeEvent(input$btn_unclass, {
    assign_class("UNCLASSIFIED")
  })
  observeEvent(input$btn_mossandlichen, {
    assign_class("Moss and Lichen")
  })
  observeEvent(input$btn_Conifer, {
    assign_class("Woody Coniferous")
  })
  observeEvent(input$btn_live_tree, {
    assign_class("Live Tree")
  })
  observeEvent(input$btn_rock, {
    assign_class("Rock")
  })
  observeEvent(input$btn_not_identifiable, {
    assign_class("Not Identifiable")
  })

  output$quadrat_plot <- renderPlot(
    {
      req(nodes())
      current_nodes <- nodes()
      img_path <- file.path(warped_images_dir, input$image_select)
      img <- png::readPNG(img_path)
      img <- pmin(img * input$brightness, 1)
      active_node <- current_nodes[
        current_nodes$id == active_node_id(),
        ,
        drop = FALSE
      ]

      p <- ggplot(current_nodes, aes(x = x, y = y)) +
        annotation_raster(
          img,
          xmin = 0,
          xmax = 1,
          ymin = 0,
          ymax = 1,
          interpolate = FALSE
        ) +
        theme_void() +
        theme(
          panel.background = element_rect(fill = "transparent", colour = NA),
          plot.background = element_rect(fill = "transparent", colour = NA),
          plot.margin = margin(0, 0, 0, 0)
        ) +
        coord_fixed(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE)

      if (input$show_markers) {
        p <- p +
          geom_point(
            aes(fill = classification),
            shape = 21,
            size = 5,
            color = "black",
            stroke = 1.2
          ) +
          geom_point(
            data = active_node,
            shape = 1,
            size = 12,
            color = "#00FFFF",
            stroke = 3.5
          )
      }
      p + scale_fill_manual(values = class_colors)
    },
    bg = "transparent"
  )

  output$active_node_text <- renderText({
    paste("Targeting Point:", active_node_id(), "/ 100")
  })
  output$progress_text <- renderText({
    if (is.null(nodes())) {
      return("Waiting for image...")
    }
    classified_count <- sum(nodes()$classification != "UNCLASSIFIED")
    paste0(classified_count, " / 100 Nodes Classified")
  })

  output$dynamic_finish_btn <- renderUI({
    req(nodes())

    classified_count <- sum(
      nodes()$classification != "UNCLASSIFIED",
      na.rm = TRUE
    )

    if (classified_count == 100) {
      actionButton(
        "finish_btn",
        "100% Complete: Remove from Queue",
        class = "btn-success",
        width = "100%"
      )
    } else {
      actionButton(
        "pause_btn",
        "Pause Work (Safe to Close App)",
        class = "btn-warning",
        width = "100%"
      )
    }
  })

  observeEvent(input$finish_btn, {
    showNotification(
      "Image Complete! Advancing queue...",
      type = "message",
      duration = 3
    )
    update_queue()
  })

  observeEvent(input$pause_btn, {
    showNotification(
      "Progress safely auto-saved. You can close the window or select a new image.",
      type = "message",
      duration = 5
    )
  })
}

shinyApp(ui, server)

# Exploring Postsecondary Earnings - Shiny application
# Load the dataset from the specified absolute Windows path.
# Open app.R in RStudio and click Run App.

library(shiny)
library(dplyr)
library(ggplot2)
library(ggforce)
library(scales)
library(readr)
library(usmap)

# ---- Data preprocessing ----
all_data <- read_csv("C:/Users/jessi/Downloads/DS 340H/Final Project/shiny_dataset.csv", show_col_types = FALSE) %>%
  mutate(
    state = trimws(as.character(state)),
    state = if_else(state %in% state.name, state.abb[match(state, state.name)], state),
    state = if_else(state == "District of Columbia", "DC", toupper(state)),
    sector = case_when(
      sector == "pub" ~ "Public",
      sector == "pnp" ~ "Private Nonprofit",
      sector == "pfp" ~ "Private For-profit",
      TRUE ~ as.character(sector)
    ),
    degree_type_c = case_when(
      degree_type_c %in% c("u", "undergrad") ~ "Certificate/Diploma",
      degree_type_c %in% c("a", "associates") ~ "Associate's",
      degree_type_c %in% c("b", "bachelors") ~ "Bachelor's",
      TRUE ~ as.character(degree_type_c)
    ),
    degree_type_c = factor(degree_type_c, levels = unique(c(
      "Certificate/Diploma", "Associate's", "Bachelor's",
      sort(na.omit(degree_type_c))
    ))),
    sector = factor(sector, levels = unique(c(
      "Public", "Private Nonprofit", "Private For-profit",
      sort(na.omit(sector))
    )))
  )

# Keep reported institutional data even when program earnings are missing.
app_data <- all_data %>% filter(!is.na(med_earn))
school_data <- all_data %>%
  filter(!is.na(identifier), !is.na(state)) %>%
  distinct(identifier, .keep_all = TRUE)

# usmap supports the 50 states and DC, not US territories.
map_states <- c(state.abb, "DC")
geo_labels <- c(
  earnings = "Median postgraduation earnings",
  public = "Public institutions (%)",
  nonprofit = "Private nonprofit institutions (%)",
  forprofit = "Private for-profit institutions (%)",
  faculty = "Average annualized faculty salary",
  count = "Number of institutions"
)

all_choices <- function(x) sort(unique(as.character(na.omit(x))))

# An empty selection means all categories; multiple choices use OR within a filter.
apply_filter <- function(df, column, selected) {
  if (length(selected) == 0) return(df)
  df %>% filter(.data[[column]] %in% selected)
}

# Separate quartile and median markers, so each can be toggled independently.
quartile_layers <- function() {
  list(
    stat_summary(fun = function(x) unname(quantile(x, 0.25)),
                 geom = "point", shape = 95, size = 7, colour = "red"),
    stat_summary(fun = function(x) unname(quantile(x, 0.75)),
                 geom = "point", shape = 95, size = 7, colour = "red")
  )
}

group_labels <- c(
  degree_type_c = "Degree Type",
  sector = "Institutional Sector",
  gen_field_of_study = "General Field of Study",
  concentration = "Concentration"
)

# Edit these hex codes to change the permanent sector fill colors.
sector_colors <- c("Public" = "lightblue",
                   "Private Nonprofit" = "lightgreen",
                   "Private For-profit" = "lightyellow")

# Fixed categorical fill scheme; concentration colors follow the current selection.
category_fill_scale <- function(variable, data) {
  categories <- all_choices(data[[variable]])
  if (variable == "sector") {
    extra <- setdiff(categories, names(sector_colors))
    colors <- c(sector_colors, setNames(hue_pal()(max(1, length(extra)))[seq_along(extra)], extra))
  } else {
    colors <- setNames(hue_pal()(max(1, length(categories)))[seq_along(categories)], categories)
  }
  scale_fill_manual(values = colors)
}

# Institutional metrics (original reported values, no imputation)
inst_labels <- c(
  faculty = "Annualized faculty salary",
  sat = "Average SAT score",
  spending = "Instructional spending per FTE student",
  ratio = "Student-faculty ratio",
  enrollment = "Undergraduate enrollment"
)
inst_columns <- c(faculty = "average_faculty_salary", sat = "sat_avg",
                  spending = "academic_spend", ratio = "student_faculty_ratio",
                  enrollment = "num_undergrads")

# ---- User interface ----
ui <- navbarPage(
  title = "Exploring Postsecondary Earnings",
  header = tags$head(tags$style(HTML(".geo-table-box thead th, .inst-table-box thead th { position: sticky; top: 0; background: white; z-index: 1; }"))),
  tabPanel(
    title = "Earnings Explorer",
    sidebarLayout(
      sidebarPanel(
        width = 3,
        h4("Filter Programs"),
        selectizeInput("field", "General Field of Study",
                       choices = all_choices(app_data$gen_field_of_study), multiple = TRUE,
                       options = list(placeholder = "All (select one or more)", plugins = list("remove_button"))),
        selectizeInput("concentration", "Concentration",
                       choices = all_choices(app_data$concentration), multiple = TRUE,
                       options = list(placeholder = "All (select one or more)", plugins = list("remove_button"))),
        selectizeInput("degree", "Degree Type",
                       choices = levels(app_data$degree_type_c), multiple = TRUE,
                       options = list(placeholder = "All (select one or more)", plugins = list("remove_button"))),
        selectizeInput("sector", "Institutional Sector",
                       choices = levels(app_data$sector), multiple = TRUE,
                       options = list(placeholder = "All (select one or more)", plugins = list("remove_button"))),
        tags$hr(),
        h4("Plot Settings"),
        selectInput("group_by", "Group Earnings By",
                    choices = setNames(names(group_labels), group_labels),
                    selected = "degree_type_c"),
        selectInput(
          "color_by",
          "Color Dots By",
          choices = c(
            "Degree Type" = "degree_type_c",
            "Institutional Sector" = "sector",
            "General Field of Study" = "gen_field_of_study",
            "Concentration" = "concentration",
            "Single fill color" = "single"
          ),
          selected = "degree_type_c"
        ),
        conditionalPanel(
          condition = "input.color_by == 'single'",
          textInput("fill_color", "Dot fill color (hex code or R color name)", "#08519C")
        ),
        sliderInput("dot_size", "Dot size", min = 0.5, max = 5, value = 2, step = 0.25),
        sliderInput("dot_stroke", "Dot outline thickness", min = 0.1, max = 2, value = 0.8, step = 0.1),
        checkboxInput("show_median", "Show Group Medians", value = TRUE),
        checkboxInput("show_mean", "Show Group Means", value = TRUE),
        checkboxInput("show_quartiles", "Show 25th and 75th percentiles", FALSE),
        actionButton("reset", "Reset Filters")
      ),
      mainPanel(
        width = 9,
        h3("Distribution of Postgraduation Earnings"),
        textOutput("sample_size"),
        plotOutput("earnings_plot", height = "600px"),
        helpText("Each point represents one academic program at an institution. Earnings represent the reported median earnings for that program. Black lines show group medians; shorter gray lines show the 25th and 75th percentiles when enabled.")
      )
    )
  ),
  tabPanel(
    "Geographic Explorer",
    sidebarLayout(
      sidebarPanel(
        width = 3,
        h4("Map Settings"),
        selectInput("geo_metric", "Map Metric",
                    choices = setNames(names(geo_labels), geo_labels)),
        conditionalPanel(
          condition = "input.geo_metric == 'earnings'",
          h4("Filter Programs"),
          selectizeInput("geo_field", "General Field of Study",
                         choices = all_choices(app_data$gen_field_of_study), multiple = TRUE,
                         options = list(placeholder = "All (select one or more)", plugins = list("remove_button"))),
          selectizeInput("geo_degree", "Degree Type",
                         choices = levels(app_data$degree_type_c), multiple = TRUE,
                         options = list(placeholder = "All (select one or more)", plugins = list("remove_button"))),
          selectizeInput("geo_sector", "Institutional Sector",
                         choices = levels(app_data$sector), multiple = TRUE,
                         options = list(placeholder = "All (select one or more)", plugins = list("remove_button")))
        ),
        actionButton("geo_reset", "Reset Map Settings"),
        tags$hr(),
        helpText("Gray states have no usable observations for the selected metric. Institutional metrics count each school once.")
      ),
      mainPanel(
        width = 9,
        h3(textOutput("geo_title", inline = TRUE)),
        textOutput("geo_summary"),
        fluidRow(
          column(7, plotOutput("geo_map", height = "440px")),
          column(5,
                 h4("State-level values"),
                 div(style = "height: 400px; overflow-y: auto; overflow-x: auto; border: 1px solid #ddd; padding: 8px;",
                     class = "geo-table-box", tableOutput("geo_table")))
        ),
        textOutput("geo_note")
      )
    )
  ),
  tabPanel(
    "Institutional Characteristics",
    sidebarLayout(
      sidebarPanel(
        width = 3,
        h4("Compare Institutions"),
        selectInput("inst_metric", "Institutional Metric",
                    choices = setNames(names(inst_labels), inst_labels)),
        selectizeInput("inst_state", "State",
                       choices = all_choices(school_data$state), multiple = TRUE,
                       options = list(placeholder = "All (select one or more)", plugins = list("remove_button"))),
        selectizeInput("inst_sector", "Institutional Sector",
                       choices = levels(school_data$sector), multiple = TRUE,
                       options = list(placeholder = "All (select one or more)", plugins = list("remove_button"))),
        sliderInput("inst_dot_size", "Dot size", min = 0.5, max = 5, value = 2, step = 0.25),
        sliderInput("inst_dot_stroke", "Dot outline thickness", min = 0.1, max = 2, value = 0.8, step = 0.1),
        checkboxInput("inst_median", "Show Sector Medians", TRUE),
        checkboxInput("inst_mean", "Show Sector Means", TRUE),
        checkboxInput("inst_quartiles", "Show 25th and 75th percentiles", FALSE),
        actionButton("inst_reset", "Reset Filters"),
        tags$hr(),
        helpText("Each institution is counted once. Missing reported values are excluded for the selected metric only. Black lines show medians; shorter gray lines show quartiles when enabled.")
      ),
      mainPanel(
        width = 9,
        
        h3(textOutput("inst_title", inline = TRUE)),
        textOutput("inst_count"),
        
        fluidRow(
          column(
            width = 6,
            plotOutput("inst_plot", height = "600px")
          ),
          
          column(
            width = 6,
            h4("Summary by institutional sector"),
            
            div(
              style = "height: 400px;
                 overflow-y: auto;
                 overflow-x: auto;
                 border: 1px solid #ddd;
                 padding: 8px;",
              class = "inst-table-box",
              tableOutput("inst_table")
            )
          )
        ),
        
        textOutput("inst_note"),
        tags$hr()
      )
    )
  )
)

# ---- Server logic ----
server <- function(input, output, session) {
  # Update concentrations when the general field changes
  observeEvent(input$field, {
    available_data <- apply_filter(app_data, "gen_field_of_study", input$field)
    choices <- all_choices(available_data$concentration)
    selected <- intersect(isolate(input$concentration), choices)
    freezeReactiveValue(input, "concentration")
    updateSelectizeInput(session, "concentration", choices = choices,
                         selected = selected, server = TRUE)
  }, ignoreNULL = FALSE)
  
  # Empty filters mean all categories; OR within each filter, AND across filters.
  filtered_data <- reactive({
    app_data %>%
      apply_filter("gen_field_of_study", input$field) %>%
      apply_filter("concentration", input$concentration) %>%
      apply_filter("degree_type_c", input$degree) %>%
      apply_filter("sector", input$sector)
  })
  
  # Use the same observations in the plot and the sample-size display
  plot_data <- reactive({
    req(input$group_by, input$color_by)
    
    df <- filtered_data() %>% filter(!is.na(.data[[input$group_by]]))
    if (input$color_by != "single") {
      df <- df %>% filter(!is.na(.data[[input$color_by]]))
    }
    df
  })
  
  # Display program and institution counts
  output$sample_size <- renderText({
    df <- plot_data()
    paste0(comma(nrow(df)), " programs across ",
           comma(n_distinct(df$identifier, na.rm = TRUE)), " institutions")
  })
  
  # Draw the sina plot
  output$earnings_plot <- renderPlot({
    df <- plot_data()
    validate(
      need(nrow(df) > 0, "No programs match the selected filters."),
      need(n_distinct(df[[input$group_by]]) <= 30,
           "Too many categories to display. Please narrow your filters.")
    )
    
    df <- df %>% group_by(.data[[input$group_by]]) %>% mutate(group_n = n()) %>% ungroup()
    # Keep the sina density and summary statistics grouped by the x-axis.
    # Color is independent of the density grouping.
    # Determine which variable controls the fill colors
    color_variable <- if (length(input$concentration) > 0) {
      "concentration"
    } else if (length(input$field) > 0) {
      "gen_field_of_study"
    } else {
      input$group_by
    }
    
    df$fill_group <- as.character(df[[color_variable]])
    
    # Prevent an excessively large color legend
    validate(
      need(
        n_distinct(df$fill_group) <= 30,
        "Please select fewer categories."
      )
    )
    
    # Define fill colors
    color_scale <- scale_fill_hue(
      h = c(15, 375),
      c = 65,
      l = 75
    )
    p <- ggplot(df, aes(x = .data[[input$group_by]], y = med_earn,
                        group = .data[[input$group_by]])) +
      geom_sina(data = filter(df, group_n > 1), aes(fill = fill_group),
                shape = 21, colour = "black", alpha = 1,
                size = input$dot_size, stroke = input$dot_stroke,
                maxwidth = 0.8, seed = 2027) +
      geom_point(data = filter(df, group_n == 1), aes(fill = fill_group),
                 shape = 21, colour = "black", alpha = 1,
                 size = input$dot_size, stroke = input$dot_stroke) +
      scale_y_continuous(labels = label_dollar()) +
      color_scale +
      labs(x = group_labels[[input$group_by]],
           y = "Median Postgraduation Earnings",
           fill = group_labels[[color_variable]] )+
      guides(
        fill = guide_legend(
          title = group_labels[[color_variable]],
          title.position = "top",
          ncol = 2,
          byrow = TRUE,
          override.aes = list(
            size = 4,
            stroke = 0.8,
            alpha = 1
          )
        )
      ) +
      theme_minimal(base_size = 14) +
      theme(legend.position = if (
        color_variable %in% c("concentration", "gen_field_of_study")
      ) "bottom" else "none",
      panel.background = element_rect(fill = "white", colour = NA),
      plot.background = element_rect(fill = "white", colour = NA),
      legend.background = element_rect(fill = "white", colour = NA),
      legend.key = element_rect(fill = "white", colour = NA),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      axis.text.x = element_text(angle = 25, hjust = 1))
    
    if (input$show_quartiles) p <- p + quartile_layers()
    if(input$show_mean) {
      p <- p +
        stat_summary(
          aes(group = .data[[input$group_by]]),
          fun = mean,
          geom = "point",
          shape = 95,
          size = 10,
          color = "red"
        )
    }
    if (input$show_median) {
      p <- p +
        stat_summary(
          aes(group = .data[[input$group_by]]),
          fun = median,
          geom = "point",
          shape = 95,
          size = 10,
          color = "blue"
        )
    }
    
    if (input$group_by == "concentration") {
      p <- p + coord_flip() +
        theme(axis.text.x = element_text(angle = 0, hjust = 0.5))
    }
    p
  })
  
  # Reset every filter and plot setting
  observeEvent(input$reset, {
    updateSelectInput(session, "color_by", selected = "degree_type_c")
    updateTextInput(session, "fill_color", value = "#08519C")
    updateSelectizeInput(session, "field", selected = character(0))
    updateSelectizeInput(session, "concentration",
                         choices = all_choices(app_data$concentration),
                         selected = character(0), server = TRUE)
    updateSelectizeInput(session, "degree", selected = character(0))
    updateSelectizeInput(session, "sector", selected = character(0))
    updateSelectInput(session, "group_by", selected = "degree_type_c")
    updateCheckboxInput(session, "show_median", value = TRUE)
    updateCheckboxInput(session, "show_mean", value=TRUE)
    updateCheckboxInput(session, "show_quartiles", value = FALSE)
    updateSliderInput(session, "dot_size", value = 2)
    updateSliderInput(session, "dot_stroke", value = 0.8)
  })
  # ---- Geographic Explorer ----
  geo_programs <- reactive({
    app_data %>% filter(state %in% map_states) %>%
      apply_filter("gen_field_of_study", input$geo_field) %>%
      apply_filter("degree_type_c", input$geo_degree) %>%
      apply_filter("sector", input$geo_sector)
  })
  
  # Use only observed values; do not impute for descriptive maps.
  geo_state_data <- reactive({
    req(input$geo_metric)
    metric <- input$geo_metric
    if (metric == "earnings") {
      return(geo_programs() %>%
               group_by(state) %>%
               summarise(value = median(med_earn), n = n(), .groups = "drop"))
    }
    df <- school_data %>% filter(state %in% map_states)
    if (metric == "faculty") {
      return(df %>% filter(is.finite(average_faculty_salary)) %>%
               group_by(state) %>%
               summarise(value = mean(average_faculty_salary) * 12,
                         n = n(), .groups = "drop"))
    }
    if (metric == "count") {
      return(df %>% count(state, name = "n") %>% mutate(value = n))
    }
    target <- switch(metric, public = "Public", nonprofit = "Private Nonprofit",
                     forprofit = "Private For-profit")
    df %>% filter(sector %in% c("Public", "Private Nonprofit", "Private For-profit")) %>%
      group_by(state) %>%
      summarise(value = mean(sector == target), n = n(), .groups = "drop")
  })
  
  geo_formatter <- reactive({
    req(input$geo_metric)
    if (input$geo_metric %in% c("earnings", "faculty")) return(label_dollar(accuracy = 1))
    if (input$geo_metric %in% c("public", "nonprofit", "forprofit")) return(label_percent(accuracy = 1))
    label_comma(accuracy = 1)
  })
  
  output$geo_title <- renderText({ req(input$geo_metric); geo_labels[[input$geo_metric]] })
  output$geo_summary <- renderText({
    df <- geo_state_data()
    paste0(comma(sum(df$n)), if (input$geo_metric == "earnings") " programs" else " institutions",
           " across ", nrow(df), " states/DC with available data")
  })
  output$geo_note <- renderText({
    switch(input$geo_metric,
           earnings = "Each program has equal weight. State values are medians of program-level median earnings, not individual graduate earnings.",
           faculty = "Each institution has equal weight. Annualized estimate = reported monthly faculty salary × 12; not necessarily actual annual compensation.",
           count = "Counts cover institutions represented in the supplied dataset, not necessarily every institution in the state.",
           "Percentages use institutions with one of the three recognized sectors in the supplied dataset as the denominator.")
  })
  output$geo_map <- renderPlot({
    df <- geo_state_data() %>% mutate(state = as.character(state))
    validate(need(nrow(df) > 0, "No observations match the selected map settings."))
    plot_usmap(regions = "states", data = df, values = "value", color = "white") +
      scale_fill_gradient(low = "#E8F2FA", high = "#08519C", na.value = "grey85",
                          labels = geo_formatter(), breaks = scales::breaks_pretty(n = 4), name = geo_labels[[input$geo_metric]],
                          limits = if (input$geo_metric %in% c("public", "nonprofit", "forprofit")) c(0, 1) else NULL) +
      guides(fill = guide_colorbar(title.position = "top", title.hjust = 0.5,
                                   barwidth = grid::unit(max(1.4, min(4.5, if (is.null(session$clientData$output_geo_map_width)) 3 else session$clientData$output_geo_map_width / 96 * 0.72)), "in"),
                                   barheight = grid::unit(0.35, "cm"))) +
      theme(legend.position = "bottom", legend.title = element_text(size = 10),
            legend.text = element_text(size = 9))
  })
  output$geo_table <- renderTable({
    df <- geo_state_data() %>% arrange(desc(value))
    fmt <- geo_formatter()
    data.frame(State = as.character(df$state), Value = fmt(df$value),
               Observations = comma(df$n), check.names = FALSE)
  }, striped = TRUE, hover = TRUE, spacing = "s")
  
  observeEvent(input$geo_reset, {
    updateSelectInput(session, "geo_metric", selected = "earnings")
    updateSelectizeInput(session, "geo_field", selected = character(0))
    updateSelectizeInput(session, "geo_degree", selected = character(0))
    updateSelectizeInput(session, "geo_sector", selected = character(0))
  })
  
  # ---- Institutional Characteristics ----
  inst_data <- reactive({
    req(input$inst_metric)
    col <- inst_columns[[input$inst_metric]]
    validate(need(col %in% names(school_data), "This metric is not available in the dataset."))
    df <- school_data %>% filter(!is.na(sector))
    df <- df %>% apply_filter("state", input$inst_state) %>%
      apply_filter("sector", input$inst_sector)
    df <- df %>% mutate(value = .data[[col]])
    if (input$inst_metric == "faculty") df <- mutate(df, value = value * 12)
    df
  })
  
  inst_observed <- reactive({
    inst_data() %>% filter(is.finite(value))
  })
  
  inst_formatter <- reactive({
    if (input$inst_metric %in% c("faculty", "spending")) return(label_dollar(accuracy = 1))
    if (input$inst_metric == "ratio") return(label_number(accuracy = 0.1))
    label_comma(accuracy = 1)
  })
  
  output$inst_title <- renderText({
    req(input$inst_metric)
    paste(inst_labels[[input$inst_metric]], "by institutional sector")
  })
  
  output$inst_count <- renderText({
    paste0(comma(nrow(inst_observed())), " of ", comma(nrow(inst_data())),
           " institutions have reported values")
  })
  
  output$inst_plot <- renderPlot({
    df <- inst_observed()
    validate(need(nrow(df) > 0, "No reported values match the selected filters."))
    # Sina density requires multiple observations per sector; show singletons as points.
    df <- df %>% group_by(sector) %>% mutate(group_n = n()) %>% ungroup()
    p <- ggplot(df, aes(x = sector, y = value, fill = sector, group = sector)) +
      geom_sina(data = filter(df, group_n > 1), shape = 21, colour = "black",
                alpha = 1, size = input$inst_dot_size, stroke = input$inst_dot_stroke,
                maxwidth = 0.8, seed = 2027) +
      geom_point(data = filter(df, group_n == 1), shape = 21, colour = "black",
                 size = input$inst_dot_size, stroke = input$inst_dot_stroke) +
      scale_y_continuous(labels = inst_formatter()) +
      category_fill_scale("sector", school_data) +
      labs(x = "Institutional sector", y = inst_labels[[input$inst_metric]]) +
      theme_minimal(base_size = 14) +
      theme(legend.position = "none", panel.grid.major.x = element_blank(),
            panel.grid.minor = element_blank())
    if (input$inst_quartiles) p <- p + quartile_layers()
    if (input$inst_median) {
      p <- p + stat_summary(fun = median, geom = "point", shape = 95,
                            size = 10, color = "blue")
    }
    if (input$inst_mean) {
      p <- p + stat_summary(fun = mean, geom = "point", shape = 95,
                            size = 10, color = "red")
    }
    p
  })
  
  output$inst_note <- renderText({
    switch(input$inst_metric,
           faculty = "Annualized estimate = reported monthly faculty salary × 12; not necessarily actual annual compensation.",
           sat = "SAT scores are institution-level reported averages, not scores for individual students or concentrations. Schools without reported scores are excluded.",
           spending = "Reported instructional spending per full-time-equivalent student.",
           ratio = "Reported number of students per faculty member.",
           enrollment = "Reported undergraduate enrollment per institution.")
  })
  
  output$inst_table <- renderTable({
    fmt <- inst_formatter()
    inst_data() %>% group_by(sector) %>%
      summarise(Total = n(), Reported = sum(is.finite(value)),
                Missing = Total - Reported,
                Median = if (Reported > 0) median(value[is.finite(value)]) else NA_real_,
                Mean = if (Reported > 0) mean(value[is.finite(value)]) else NA_real_,
                .groups = "drop") %>%
      mutate(across(c(Median, Mean), ~ ifelse(is.na(.x), "—", fmt(.x)))) %>%
      rename(Sector = sector)
  }, striped = TRUE, hover = TRUE, spacing = "s")
  
  observeEvent(input$inst_reset, {
    updateSelectInput(session, "inst_metric", selected = "faculty")
    updateSelectizeInput(session, "inst_state", selected = character(0))
    updateSelectizeInput(session, "inst_sector", selected = character(0))
    updateCheckboxInput(session, "inst_median", value = TRUE)
    updateCheckboxInput(session, "inst_quartiles", value = FALSE)
    updateSliderInput(session, "inst_dot_size", value = 2)
    updateSliderInput(session, "inst_dot_stroke", value = 0.8)
  })
  
}

# ---- Run the application ----
shinyApp(ui = ui, server = server)

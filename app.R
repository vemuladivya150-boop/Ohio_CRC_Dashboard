
# ============================================================
# OHIO COLORECTAL CANCER PREVENTION ATLAS
# Interactive Shiny Dashboard
# Developed by Divya Vemula
# ============================================================


# ============================================================
# 1. PACKAGES
# ============================================================

library(shiny)
library(shinydashboard)
library(dplyr)
library(ggplot2)
library(plotly)
library(DT)
library(htmltools)
library(writexl)
library(grid)
library(gridExtra)


# ============================================================
# 2. LOAD DATA
# ============================================================

dashboard_data <- readRDS("dashboard_data.rds")

county_data <- dashboard_data$counties
map_data <- dashboard_data$map

county_data$County <- as.character(county_data$County)
map_data$County <- as.character(map_data$County)

county_choices <- sort(
  unique(
    county_data$County[
      !is.na(county_data$County)
    ]
  )
)


# ============================================================
# 3. INDICATOR SETTINGS
# ============================================================

indicator_choices <- c(
  "CRC Mortality" = "CRC_Mortality",
  "CRC Screening" = "CRC_Screening",
  "Obesity" = "Obesity",
  "Diabetes" = "Diabetes",
  "Smoking" = "Smoking",
  "Physical Inactivity" = "Physical_Inactivity",
  "Uninsured" = "Uninsured",
  "Prevention Gap" = "Prevention_Gap"
)


get_label <- function(variable) {
  
  switch(
    variable,
    "CRC_Mortality" = "CRC Mortality",
    "CRC_Screening" = "CRC Screening",
    "Obesity" = "Obesity",
    "Diabetes" = "Diabetes",
    "Smoking" = "Smoking",
    "Physical_Inactivity" = "Physical Inactivity",
    "Uninsured" = "Uninsured",
    "Prevention_Gap" = "Prevention Gap"
  )
}


get_unit <- function(variable) {
  
  if (variable == "CRC_Mortality") {
    
    "per 100,000"
    
  } else if (variable == "Prevention_Gap") {
    
    ""
    
  } else {
    
    "%"
  }
}


# ============================================================
# 4. FORMATTING FUNCTIONS
# ============================================================

format_percent <- function(x) {
  
  if (length(x) == 0 || is.na(x)) {
    
    "Unavailable"
    
  } else {
    
    paste0(
      round(x, 1),
      "%"
    )
  }
}


format_rate <- function(x) {
  
  if (length(x) == 0 || is.na(x)) {
    
    "Unavailable"
    
  } else {
    
    paste0(
      round(x, 1),
      " per 100,000"
    )
  }
}


format_number <- function(x) {
  
  if (length(x) == 0 || is.na(x)) {
    
    "Unavailable"
    
  } else {
    
    round(x, 1)
  }
}


format_population <- function(x) {
  
  if (length(x) == 0 || is.na(x)) {
    
    "Unavailable"
    
  } else {
    
    format(
      round(x),
      big.mark = ",",
      scientific = FALSE
    )
  }
}


format_gap <- function(x) {
  
  if (length(x) == 0 || is.na(x)) {
    
    "Unavailable"
    
  } else if (x > 0) {
    
    paste0(
      "+",
      round(x, 1)
    )
    
  } else {
    
    as.character(
      round(x, 1)
    )
  }
}


# ============================================================
# 5. MAP COLOR SCALES
# ============================================================

get_fill_scale <- function(variable) {
  
  if (variable == "CRC_Mortality") {
    
    scale_fill_gradient(
      low = "#fee5d9",
      high = "#a50f15",
      na.value = "grey85",
      name = "CRC Mortality"
    )
    
  } else if (variable == "CRC_Screening") {
    
    scale_fill_gradient(
      low = "#edf8e9",
      high = "#006d2c",
      na.value = "grey85",
      name = "CRC Screening"
    )
    
  } else if (variable == "Obesity") {
    
    scale_fill_gradient(
      low = "#feedde",
      high = "#a63603",
      na.value = "grey85",
      name = "Obesity"
    )
    
  } else if (variable == "Diabetes") {
    
    scale_fill_gradient(
      low = "#efedf5",
      high = "#54278f",
      na.value = "grey85",
      name = "Diabetes"
    )
    
  } else if (variable == "Smoking") {
    
    scale_fill_gradient(
      low = "#fde0dd",
      high = "#c51b8a",
      na.value = "grey85",
      name = "Smoking"
    )
    
  } else if (variable == "Physical_Inactivity") {
    
    scale_fill_gradient(
      low = "#eff3ff",
      high = "#08519c",
      na.value = "grey85",
      name = "Physical Inactivity"
    )
    
  } else if (variable == "Uninsured") {
    
    scale_fill_gradient(
      low = "#ffffd4",
      high = "#8c2d04",
      na.value = "grey85",
      name = "Uninsured"
    )
    
  } else {
    
    scale_fill_gradient2(
      low = "#2166ac",
      mid = "white",
      high = "#b2182b",
      midpoint = 0,
      na.value = "grey85",
      name = "Prevention Gap"
    )
  }
}


# ============================================================
# 6. MAP HOVER
# ============================================================

make_short_hover <- function(data, variable) {
  
  label <- get_label(variable)
  
  unit <- get_unit(variable)
  
  values <- data[[variable]]
  
  display_value <- ifelse(
    is.na(values),
    
    "Unavailable",
    
    if (unit == "") {
      
      as.character(
        round(values, 1)
      )
      
    } else {
      
      paste0(
        round(values, 1),
        " ",
        unit
      )
    }
  )
  
  
  paste0(
    "<b>",
    data$County,
    " County</b>",
    "<br>",
    label,
    ": ",
    display_value,
    "<br><i>Click county for full profile</i>"
  )
}


# ============================================================
# 7. PDF TABLE FUNCTION
# ============================================================

write_table_pdf <- function(
    df,
    file,
    title,
    subtitle = NULL,
    rows_per_page = 24
) {
  
  df <- as.data.frame(df)
  
  grDevices::pdf(
    file,
    width = 11,
    height = 8.5,
    onefile = TRUE
  )
  
  on.exit(
    grDevices::dev.off(),
    add = TRUE
  )
  
  
  if (nrow(df) == 0) {
    
    grid::grid.newpage()
    
    grid::grid.text(
      title,
      y = 0.93,
      gp = grid::gpar(
        fontsize = 16,
        fontface = "bold"
      )
    )
    
    grid::grid.text(
      "No records available for the current selection.",
      y = 0.83,
      gp = grid::gpar(
        fontsize = 11
      )
    )
    
    return(
      invisible(NULL)
    )
  }
  
  
  starts <- seq(
    1,
    nrow(df),
    by = rows_per_page
  )
  
  
  for (page_index in seq_along(starts)) {
    
    start_row <- starts[page_index]
    
    end_row <- min(
      start_row + rows_per_page - 1,
      nrow(df)
    )
    
    page_df <- df[
      start_row:end_row,
      ,
      drop = FALSE
    ]
    
    
    title_grob <- grid::textGrob(
      title,
      gp = grid::gpar(
        fontsize = 15,
        fontface = "bold"
      )
    )
    
    
    subtitle_text <- paste0(
      
      if (
        !is.null(subtitle) &&
        nzchar(subtitle)
      ) {
        
        paste0(
          subtitle,
          " | "
        )
        
      } else {
        
        ""
      },
      
      "Page ",
      page_index,
      " of ",
      length(starts)
    )
    
    
    subtitle_grob <- grid::textGrob(
      subtitle_text,
      gp = grid::gpar(
        fontsize = 9
      )
    )
    
    
    table_grob <- gridExtra::tableGrob(
      page_df,
      rows = NULL,
      
      theme = gridExtra::ttheme_minimal(
        base_size = 7,
        
        padding = grid::unit(
          c(3, 3),
          "mm"
        )
      )
    )
    
    
    grid::grid.newpage()
    
    
    gridExtra::grid.arrange(
      title_grob,
      subtitle_grob,
      table_grob,
      
      ncol = 1,
      
      heights = c(
        0.08,
        0.05,
        0.87
      )
    )
  }
}


# ============================================================
# 8. REFERENCES TEXT FOR DOWNLOAD
# ============================================================

reference_text <- paste(
  
  "OHIO COLORECTAL CANCER PREVENTION ATLAS",
  
  "Developed by Divya Vemula",
  
  "",
  
  "DATA SOURCES",
  
  "",
  
  "1. Centers for Disease Control and Prevention (CDC).",
  "PLACES: Local Data for Better Health, County Data, 2025 Release.",
  "https://data.cdc.gov/500-Cities-Places/PLACES-Local-Data-for-Better-Health-County-Data-20/swc5-untb",
  
  "",
  
  "2. National Cancer Institute (NCI) and Centers for Disease Control and Prevention (CDC).",
  "State Cancer Profiles: Death Rate Report for Ohio by County.",
  "Colon & Rectum, 2019-2023, All Races, Both Sexes, All Ages.",
  "https://www.statecancerprofiles.cancer.gov/deathrates/index.php?age=001&areatype=county&cancer=020&race=00&sex=0&statefips=39&type=death",
  
  "",
  
  "3. U.S. Census Bureau.",
  "2024 Cartographic Boundary Files — County Geography.",
  "https://www.census.gov/geographies/mapping-files/time-series/geo/cartographic-boundary.html",
  
  "",
  
  "PROJECT-SPECIFIC METHODS",
  
  "Prevention Gap = observed colorectal cancer mortality minus model-predicted colorectal cancer mortality.",
  
  "High mortality = CRC mortality above the Ohio county average.",
  
  "Low screening = CRC screening below the Ohio county average.",
  
  "Positive prevention gap = observed CRC mortality above model-predicted mortality.",
  
  "Priority categories are project-defined analytic classifications and are not clinical or agency-issued risk classifications.",
  
  "",
  
  "SOFTWARE",
  
  "R",
  "Shiny",
  "shinydashboard",
  "dplyr",
  "ggplot2",
  "plotly",
  "DT",
  "htmltools",
  "writexl",
  "grid",
  "gridExtra",
  "sf",
  "tigris",
  
  "",
  
  "AUTHORSHIP",
  
  "Analysis, dashboard design, priority framework, data integration, statistical analysis and visualization by Divya Vemula.",
  
  "",
  
  "CITE THIS DASHBOARD",
  
  "Vemula, D. (2026). Ohio Colorectal Cancer Prevention Atlas: Mapping colorectal cancer prevention gaps in Ohio [Interactive Shiny dashboard].",
  
  sep = "\n"
)


# ============================================================
# 9. USER INTERFACE
# ============================================================

ui <- dashboardPage(
  
  skin = "blue",
  
  
  # ========================================================
  # HEADER
  # ========================================================
  
  dashboardHeader(
    title = "Ohio CRC Prevention Atlas",
    titleWidth = 250
  ),
  
  
  # ========================================================
  # SIDEBAR
  # ========================================================
  
  dashboardSidebar(
    
    width = 250,
    
    sidebarMenu(
      id = "tabs",
      
      menuItem(
        "Atlas Overview",
        tabName = "overview",
        icon = icon("home")
      ),
      
      menuItem(
        "Explore the Map",
        tabName = "gis",
        icon = icon("map")
      ),
      
      menuItem(
        "Prevention Gaps",
        tabName = "gap",
        icon = icon("bullseye")
      ),
      
      menuItem(
        "County Rankings",
        tabName = "rankings",
        icon = icon("list-ol")
      ),
      
      menuItem(
        "Risk Factors",
        tabName = "analysis",
        icon = icon("heartbeat")
      ),
      
      menuItem(
        "County Profile",
        tabName = "county_profile",
        icon = icon("map-marker")
      ),
      
      menuItem(
        "References & Downloads",
        tabName = "references",
        icon = icon("book")
      )
    )
  ),
  
  
  # ========================================================
  # BODY
  # ========================================================
  
  dashboardBody(
    
    tags$head(
      
      tags$style(
        
        HTML(
          "

          /* ================================================
             PAGE
          ================================================ */

          .content-wrapper,
          .right-side {
            background-color: #f5f7fa;
          }

          .content {
            padding: 18px 22px;
          }

          .dashboard-title {
            font-size: 25px;
            font-weight: 700;
            color: #243746;
            margin-bottom: 3px;
          }

          .dashboard-subtitle {
            color: #6b7785;
            font-size: 14px;
            margin-bottom: 15px;
          }


          /* ================================================
             HEADER
          ================================================ */

          .main-header .logo {
            background-color: #3188ad !important;
            font-size: 19px;
            font-weight: 400;
          }

          .main-header .logo:hover {
            background-color: #3188ad !important;
          }

          .main-header .navbar {
            background-color: #3c8dbc !important;
          }


          /* ================================================
             SIDEBAR
          ================================================ */

          .main-sidebar,
          .left-side {
            background-color: #1f2d33 !important;
          }

          .sidebar-menu > li > a {
            color: #c7d2d8 !important;
            font-size: 15px;
            padding: 15px 16px !important;
            border-left: 4px solid transparent !important;
          }

          .sidebar-menu > li > a > .fa,
          .sidebar-menu > li > a > .glyphicon {
            width: 28px !important;
            font-size: 17px !important;
            text-align: center;
            margin-right: 5px;
          }

          .sidebar-menu > li:hover > a {
            background-color: #263942 !important;
            color: #ffffff !important;
          }

          .sidebar-menu > li.active > a {
            background-color: #263942 !important;
            color: #ffffff !important;
            border-left-color: #3c8dbc !important;
            font-weight: 600;
          }


          /* ================================================
             STANDARD BOXES
          ================================================ */

          .box {
            border-radius: 8px;
            border-top: 3px solid #3c8dbc;
            box-shadow: 0 2px 7px rgba(0,0,0,0.07);
            background: #ffffff;
          }

          .box-header .box-title {
            font-size: 16px;
            font-weight: 600;
          }


          /* ================================================
             VALUE BOXES
          ================================================ */

          .small-box {
            min-height: 100px;
            border-radius: 8px;
            margin-bottom: 15px;
            box-shadow: 0 2px 6px rgba(0,0,0,0.08);
          }

          .small-box > .inner {
            padding: 12px 15px;
          }

          .small-box h3 {
            font-size: 28px;
            font-weight: 700;
            margin-bottom: 5px;
          }

          .small-box p {
            font-size: 13px;
          }

          .small-box .icon {
            color: rgba(0,0,0,0.15) !important;
          }


          /* ================================================
             TOP KPI COLORS
          ================================================ */

          .box-mortality .small-box,
          .small-box.box-mortality {
            background-color: #C0392B !important;
            color: white !important;
          }

          .box-screening .small-box,
          .small-box.box-screening {
            background-color: #27AE60 !important;
            color: white !important;
          }

          .box-prediction .small-box,
          .small-box.box-prediction {
            background-color: #F1C40F !important;
            color: white !important;
          }

          .box-counties .small-box,
          .small-box.box-counties {
            background-color: #2980B9 !important;
            color: white !important;
          }


          /* ================================================
             PRIORITY COLORS
          ================================================ */

          .box-high-priority .small-box,
          .small-box.box-high-priority {
            background-color: #E84393 !important;
            color: white !important;
          }

          .box-screening-priority .small-box,
          .small-box.box-screening-priority {
            background-color: #E67E22 !important;
            color: white !important;
          }

          .box-mortality-priority .small-box,
          .small-box.box-mortality-priority {
            background-color: #8E44AD !important;
            color: white !important;
          }

          .box-lower-priority .small-box,
          .small-box.box-lower-priority {
            background-color: #00ACC1 !important;
            color: white !important;
          }


          /* ================================================
             PRIORITY CARDS
          ================================================ */

          .priority-card {
            border-radius: 7px;
            padding: 12px 15px;
            margin-bottom: 10px;
            border-left: 5px solid;
            background: #f8fafc;
          }

          .priority-card h4 {
            font-size: 15px;
            font-weight: 700;
            margin-top: 0;
            margin-bottom: 4px;
          }

          .priority-card p {
            margin-bottom: 0;
            color: #556270;
          }

          .priority-high {
            border-left-color: #E84393 !important;
          }

          .priority-screening {
            border-left-color: #E67E22 !important;
          }

          .priority-mortality {
            border-left-color: #8E44AD !important;
          }

          .priority-low {
            border-left-color: #00ACC1 !important;
          }


          /* ================================================
             COUNTY PANEL
          ================================================ */

          .county-panel {
            background: #ffffff;
            padding: 4px 4px 10px 4px;
          }

          .county-name {
            font-size: 22px;
            font-weight: 700;
            color: #243746;
            margin-bottom: 2px;
          }

          .county-subtitle {
            color: #7b8794;
            font-size: 13px;
            margin-top: 3px;
            margin-bottom: 10px;
          }

          .metric-block {
            padding: 12px 2px;
            border-bottom: 1px solid #edf0f2;
          }

          .metric-label {
            font-size: 11px;
            font-weight: 600;
            color: #82909d;
            text-transform: uppercase;
          }

          .metric-value {
            font-size: 18px;
            font-weight: 600;
            color: #243746;
          }

          .section-heading {
            font-size: 14px;
            font-weight: 700;
            color: #3c8dbc;
            margin-top: 16px;
          }


          /* ================================================
             INTERPRETATION
          ================================================ */

          .interpretation-card {
            background: #f8fafc;
            border-left: 4px solid #3c8dbc;
            padding: 12px;
          }


          /* ================================================
             DOWNLOADS
          ================================================ */

          .download-row {
            margin-top: 8px;
            margin-bottom: 12px;
          }

          .download-row .btn {
            margin-right: 7px;
            margin-bottom: 5px;
          }


          /* ================================================
             REFERENCES
          ================================================ */

          .reference-item {
            background: #f8fafc;
            border-left: 4px solid #3c8dbc;
            padding: 14px 16px;
            margin-bottom: 12px;
          }

          .reference-item h4 {
            margin-top: 0;
          }

          .citation-box {
            background: #fffdf5;
            border-left: 5px solid #f39c12;
            padding: 15px;
            font-family: Georgia, serif;
            font-size: 14px;
          }

          .authorship-note {
            background: #f5f8fa;
            border-left: 4px solid #8E44AD;
            padding: 12px 14px;
            margin-top: 12px;
          }


          /* ================================================
             FOOTER
          ================================================ */

          .app-footer {
            color: #7b8794;
            font-size: 12px;
            text-align: center;
            padding: 16px 10px 24px 10px;
          }

          "
        )
      )
    ),
    
    
    # ========================================================
    # TABS
    # ========================================================
    
    tabItems(
      
      
      # ======================================================
      # ATLAS OVERVIEW
      # ======================================================
      
      tabItem(
        tabName = "overview",
        
        fluidRow(
          
          column(
            width = 12,
            
            div(
              class = "dashboard-title",
              "Ohio Colorectal Cancer Prevention Atlas"
            ),
            
            div(
              class = "dashboard-subtitle",
              "Statewide colorectal cancer prevention priorities based on mortality, screening and model-based prevention gaps"
            )
          )
        ),
        
        
        # ----------------------------------------------------
        # MAIN KPI BOXES
        # ----------------------------------------------------
        
        fluidRow(
          
          valueBoxOutput(
            "mortality_box",
            width = 3
          ),
          
          valueBoxOutput(
            "screening_box",
            width = 3
          ),
          
          valueBoxOutput(
            "high_gap_box",
            width = 3
          ),
          
          valueBoxOutput(
            "county_count_box",
            width = 3
          )
        ),
        
        
        # ----------------------------------------------------
        # PURPOSE + FRAMEWORK
        # ----------------------------------------------------
        
        fluidRow(
          
          box(
            width = 5,
            title = "Project Purpose",
            status = "primary",
            
            h4(
              strong(
                "Mapping Colorectal Cancer Prevention Gaps in Ohio"
              )
            ),
            
            p(
              "This atlas evaluates county-level colorectal cancer mortality,
              colorectal cancer screening, chronic disease risk factors and
              model-based prevention gaps across Ohio."
            ),
            
            p(
              "The priority classification combines mortality burden,
              screening prevalence and the prevention gap to identify
              counties with different patterns of potential public-health need."
            ),
            
            tags$hr(),
            
            p(
              strong("High mortality: "),
              "CRC mortality above the Ohio county average."
            ),
            
            p(
              strong("Low screening: "),
              "CRC screening below the Ohio county average."
            ),
            
            p(
              strong("Positive prevention gap: "),
              "Observed CRC mortality is higher than model-predicted mortality."
            ),
            
            tags$hr(),
            
            p(
              style = "font-size:12px;color:#7b8794;",
              
              "Priority categories are analytic classifications created
              for this dashboard using county-level averages and
              model-based prevention gaps. They are not clinical
              risk categories."
            )
          ),
          
          
          box(
            width = 7,
            title = "County Priority Framework",
            status = "primary",
            
            div(
              class = "priority-card priority-high",
              
              h4(
                "Higher Priority"
              ),
              
              p(
                "High CRC mortality + Low screening + Positive prevention gap"
              )
            ),
            
            div(
              class = "priority-card priority-screening",
              
              h4(
                "Screening Priority"
              ),
              
              p(
                "Low screening, after counties meeting Higher Priority criteria are classified first"
              )
            ),
            
            div(
              class = "priority-card priority-mortality",
              
              h4(
                "Mortality Priority"
              ),
              
              p(
                "High mortality + Positive prevention gap, after Higher Priority counties are classified first"
              )
            ),
            
            div(
              class = "priority-card priority-low",
              
              h4(
                "Lower Immediate Priority"
              ),
              
              p(
                "Lower mortality + Negative prevention gap"
              )
            )
          )
        ),
        
        
        # ----------------------------------------------------
        # PRIORITY COUNT BOXES
        # ----------------------------------------------------
        
        fluidRow(
          
          valueBoxOutput(
            "higher_priority_box",
            width = 3
          ),
          
          valueBoxOutput(
            "screening_priority_box",
            width = 3
          ),
          
          valueBoxOutput(
            "mortality_priority_box",
            width = 3
          ),
          
          valueBoxOutput(
            "lower_priority_box",
            width = 3
          )
        ),
        
        
        # ----------------------------------------------------
        # PRIORITY TABLE
        # ----------------------------------------------------
        
        fluidRow(
          
          box(
            width = 12,
            title = "Ohio County Prevention Priority Table",
            status = "primary",
            
            fluidRow(
              
              column(
                width = 4,
                
                selectInput(
                  "priority_filter",
                  "Show Priority Category",
                  
                  choices = c(
                    "All Priority Categories" = "All",
                    "Higher Priority" = "Higher Priority",
                    "Screening Priority" = "Screening Priority",
                    "Mortality Priority" = "Mortality Priority",
                    "Lower Immediate Priority" = "Lower Immediate Priority",
                    "Mixed Pattern" = "Mixed Pattern"
                  ),
                  
                  selected = "All"
                )
              ),
              
              
              column(
                width = 8,
                
                div(
                  class = "download-row",
                  
                  downloadButton(
                    "priority_csv",
                    "Download CSV"
                  ),
                  
                  downloadButton(
                    "priority_excel",
                    "Download Excel"
                  ),
                  
                  downloadButton(
                    "priority_pdf",
                    "Download PDF"
                  )
                )
              )
            ),
            
            DTOutput(
              "priority_county_table"
            )
          )
        ),
        
        
        # ----------------------------------------------------
        # PRIORITY INTERPRETATION
        # ----------------------------------------------------
        
        fluidRow(
          
          box(
            width = 12,
            title = "How to Interpret the Priority Categories",
            status = "primary",
            
            fluidRow(
              
              column(
                width = 3,
                
                h4(
                  strong(
                    "Higher Priority"
                  )
                ),
                
                p(
                  "These counties simultaneously have above-average CRC mortality,
                  below-average CRC screening and a positive prevention gap.
                  They show the strongest combined prevention signal."
                )
              ),
              
              
              column(
                width = 3,
                
                h4(
                  strong(
                    "Screening Priority"
                  )
                ),
                
                p(
                  "These counties have screening below the Ohio county average
                  but do not meet all three Higher Priority criteria.
                  Screening participation may represent an important
                  prevention opportunity."
                )
              ),
              
              
              column(
                width = 3,
                
                h4(
                  strong(
                    "Mortality Priority"
                  )
                ),
                
                p(
                  "These counties have above-average CRC mortality and a
                  positive prevention gap, but their screening prevalence
                  is not below the statewide county average."
                )
              ),
              
              
              column(
                width = 3,
                
                h4(
                  strong(
                    "Lower Immediate Priority"
                  )
                ),
                
                p(
                  "These counties have lower-than-average CRC mortality and
                  observed mortality below model prediction. This does not
                  mean that prevention needs are absent."
                )
              )
            )
          )
        )
      ),
      
      
      # ======================================================
      # EXPLORE MAP
      # ======================================================
      
      tabItem(
        tabName = "gis",
        
        fluidRow(
          
          box(
            width = 12,
            title = "Explore Ohio County Health Indicators",
            status = "primary",
            
            fluidRow(
              
              column(
                width = 4,
                
                selectInput(
                  "indicator",
                  "Indicator",
                  choices = indicator_choices,
                  selected = "CRC_Mortality"
                )
              ),
              
              
              column(
                width = 8,
                
                div(
                  class = "interpretation-card",
                  
                  strong(
                    "How to use this map"
                  ),
                  
                  br(),
                  
                  span(
                    "Hover over a county for its value. Click a county to update the information panel."
                  )
                )
              )
            )
          )
        ),
        
        
        fluidRow(
          
          box(
            width = 9,
            title = "Interactive Ohio GIS Map",
            status = "primary",
            
            plotlyOutput(
              "health_map",
              height = "600px"
            )
          ),
          
          
          box(
            width = 3,
            title = "County Information",
            status = "primary",
            
            uiOutput(
              "gis_county_panel"
            )
          )
        )
      ),
      
      
      # ======================================================
      # PREVENTION GAPS
      # ======================================================
      
      tabItem(
        tabName = "gap",
        
        fluidRow(
          
          valueBoxOutput(
            "largest_gap_box",
            width = 4
          ),
          
          valueBoxOutput(
            "lowest_gap_box",
            width = 4
          ),
          
          valueBoxOutput(
            "positive_gap_box",
            width = 4
          )
        ),
        
        
        fluidRow(
          
          box(
            width = 9,
            title = "Model-Based Prevention Gap",
            status = "primary",
            
            plotlyOutput(
              "gap_map",
              height = "600px"
            )
          ),
          
          
          box(
            width = 3,
            title = "Interpretation & County",
            status = "primary",
            
            div(
              class = "interpretation-card",
              
              strong(
                "Prevention Gap"
              ),
              
              br(),
              
              span(
                "Observed CRC mortality minus expected CRC mortality."
              ),
              
              br(),
              br(),
              
              span(
                "Positive values indicate mortality above prediction.
                Negative values indicate mortality below prediction."
              )
            ),
            
            hr(),
            
            uiOutput(
              "gap_county_panel"
            )
          )
        )
      ),
      
      
      # ======================================================
      # COUNTY RANKINGS
      # ======================================================
      
      tabItem(
        tabName = "rankings",
        
        fluidRow(
          
          box(
            width = 12,
            title = "Ranking Controls",
            status = "primary",
            
            fluidRow(
              
              column(
                width = 5,
                
                selectInput(
                  "ranking_indicator",
                  "Rank Counties By",
                  choices = indicator_choices,
                  selected = "Prevention_Gap"
                )
              ),
              
              
              column(
                width = 3,
                
                sliderInput(
                  "top_n",
                  "Number of Counties",
                  min = 5,
                  max = 30,
                  value = 10,
                  step = 5
                )
              ),
              
              
              column(
                width = 4,
                
                div(
                  class = "download-row",
                  
                  downloadButton(
                    "rankings_csv",
                    "CSV"
                  ),
                  
                  downloadButton(
                    "rankings_excel",
                    "Excel"
                  ),
                  
                  downloadButton(
                    "rankings_pdf",
                    "PDF"
                  )
                )
              )
            )
          )
        ),
        
        
        fluidRow(
          
          box(
            width = 5,
            title = "Top Counties",
            status = "primary",
            
            plotlyOutput(
              "ranking_plot",
              height = "520px"
            )
          ),
          
          
          box(
            width = 7,
            title = "County Data",
            status = "primary",
            
            DTOutput(
              "ranking_table"
            )
          )
        )
      ),
      
      
      # ======================================================
      # RISK FACTORS
      # ======================================================
      
      tabItem(
        tabName = "analysis",
        
        fluidRow(
          
          box(
            width = 3,
            title = "Analysis Control",
            status = "primary",
            
            selectInput(
              "risk_factor",
              "Risk Factor",
              
              choices = c(
                "Obesity" = "Obesity",
                "Diabetes" = "Diabetes",
                "Smoking" = "Smoking",
                "Physical Inactivity" = "Physical_Inactivity",
                "CRC Screening" = "CRC_Screening",
                "Uninsured" = "Uninsured"
              ),
              
              selected = "Obesity"
            )
          ),
          
          
          box(
            width = 9,
            title = "Risk Factor vs CRC Mortality",
            status = "primary",
            
            plotlyOutput(
              "scatter_plot",
              height = "560px"
            )
          )
        ),
        
        
        fluidRow(
          
          box(
            width = 12,
            title = "Statistical Summary",
            status = "primary",
            
            div(
              class = "download-row",
              
              downloadButton(
                "model_csv",
                "Download CSV"
              ),
              
              downloadButton(
                "model_excel",
                "Download Excel"
              ),
              
              downloadButton(
                "model_pdf",
                "Download PDF"
              )
            ),
            
            tableOutput(
              "model_summary"
            )
          )
        )
      ),
      
      
      # ======================================================
      # COUNTY PROFILE
      # ======================================================
      
      tabItem(
        tabName = "county_profile",
        
        fluidRow(
          
          box(
            width = 12,
            title = "County Report Card",
            status = "primary",
            
            fluidRow(
              
              column(
                width = 5,
                
                selectInput(
                  "selected_county",
                  "Select Ohio County",
                  choices = county_choices,
                  selected = county_choices[1]
                )
              ),
              
              
              column(
                width = 7,
                
                div(
                  class = "download-row",
                  
                  downloadButton(
                    "county_csv",
                    "Download CSV"
                  ),
                  
                  downloadButton(
                    "county_excel",
                    "Download Excel"
                  ),
                  
                  downloadButton(
                    "county_pdf",
                    "Download PDF"
                  )
                )
              )
            )
          )
        ),
        
        
        fluidRow(
          
          valueBoxOutput(
            "county_mortality_box",
            width = 3
          ),
          
          valueBoxOutput(
            "county_screening_box",
            width = 3
          ),
          
          valueBoxOutput(
            "county_gap_box",
            width = 3
          ),
          
          valueBoxOutput(
            "county_population_box",
            width = 3
          )
        ),
        
        
        fluidRow(
          
          box(
            width = 7,
            title = "Health Indicator Profile",
            status = "primary",
            
            plotlyOutput(
              "county_profile_plot",
              height = "500px"
            )
          ),
          
          
          box(
            width = 5,
            title = "County Details",
            status = "primary",
            
            tableOutput(
              "county_profile_table"
            )
          )
        )
      ),
      
      
      # ======================================================
      # REFERENCES & DOWNLOADS
      # ======================================================
      
      tabItem(
        tabName = "references",
        
        fluidRow(
          
          column(
            width = 12,
            
            div(
              class = "dashboard-title",
              "References & Download Center"
            ),
            
            div(
              class = "dashboard-subtitle",
              "Data sources, analytic methods, authorship, citation information and downloadable project data"
            )
          )
        ),
        
        
        # ----------------------------------------------------
        # REFERENCES
        # ----------------------------------------------------
        
        fluidRow(
          
          box(
            width = 12,
            title = "Data Sources",
            status = "primary",
            
            
            div(
              class = "reference-item",
              
              h4(
                strong(
                  "1. CDC PLACES — County Data, 2025 Release"
                )
              ),
              
              p(
                "Used for county-level colorectal cancer screening,
                obesity, diabetes, smoking, physical inactivity,
                uninsured prevalence and population-health indicators."
              ),
              
              tags$a(
                href = "https://data.cdc.gov/500-Cities-Places/PLACES-Local-Data-for-Better-Health-County-Data-20/swc5-untb",
                target = "_blank",
                "Open CDC PLACES dataset"
              ),
              
              br(),
              
              tags$a(
                href = "https://www.cdc.gov/places/methodology/index.html",
                target = "_blank",
                "CDC PLACES methodology"
              )
            ),
            
            
            div(
              class = "reference-item",
              
              h4(
                strong(
                  "2. State Cancer Profiles — Ohio Colorectal Cancer Mortality"
                )
              ),
              
              p(
                "Death Rate Report for Ohio by County: Colon & Rectum,
                2019–2023, All Races, Both Sexes, All Ages.
                Used for county-level age-adjusted colorectal cancer mortality."
              ),
              
              tags$a(
                href = "https://www.statecancerprofiles.cancer.gov/deathrates/index.php?age=001&areatype=county&cancer=020&race=00&sex=0&statefips=39&type=death",
                target = "_blank",
                "Open State Cancer Profiles mortality table"
              ),
              
              br(),
              
              tags$a(
                href = "https://statecancerprofiles.cancer.gov/about/",
                target = "_blank",
                "About State Cancer Profiles"
              )
            ),
            
            
            div(
              class = "reference-item",
              
              h4(
                strong(
                  "3. U.S. Census Bureau — 2024 County Cartographic Boundaries"
                )
              ),
              
              p(
                "County boundary geography used to construct the Ohio
                thematic maps. Geographic preprocessing was completed
                before deployment and the resulting coordinates were
                stored in dashboard_data.rds."
              ),
              
              tags$a(
                href = "https://www.census.gov/geographies/mapping-files/time-series/geo/cartographic-boundary.html",
                target = "_blank",
                "Open U.S. Census Bureau Cartographic Boundary Files"
              )
            )
          )
        ),
        
        
        # ----------------------------------------------------
        # METHODS + AUTHORSHIP
        # ----------------------------------------------------
        
        fluidRow(
          
          box(
            width = 6,
            title = "Methods & Software",
            status = "primary",
            
            h4(
              strong(
                "Project-specific analytic methods"
              )
            ),
            
            tags$ul(
              
              tags$li(
                "Prevention Gap = observed CRC mortality − model-predicted CRC mortality."
              ),
              
              tags$li(
                "High mortality = CRC mortality above the Ohio county average."
              ),
              
              tags$li(
                "Low screening = CRC screening below the Ohio county average."
              ),
              
              tags$li(
                "Positive prevention gap = observed mortality above model prediction."
              ),
              
              tags$li(
                "Priority categories are project-defined analytic classifications, not clinical or agency-issued risk categories."
              )
            ),
            
            tags$hr(),
            
            h4(
              strong(
                "Software"
              )
            ),
            
            p(
              "R, Shiny, shinydashboard, dplyr, ggplot2, plotly,
              DT, htmltools, writexl, grid and gridExtra.
              Geographic preprocessing earlier in the project
              used sf and tigris. The deployed application
              does not require terra."
            )
          ),
          
          
          box(
            width = 6,
            title = "Authorship & Citation",
            status = "primary",
            
            div(
              class = "citation-box",
              
              strong(
                "Cite This Dashboard"
              ),
              
              br(),
              br(),
              
              "Vemula, D. (2026). ",
              
              tags$em(
                "Ohio Colorectal Cancer Prevention Atlas: Mapping colorectal cancer prevention gaps in Ohio"
              ),
              
              " [Interactive Shiny dashboard]."
            ),
            
            
            div(
              class = "authorship-note",
              
              p(
                strong(
                  "Project attribution"
                )
              ),
              
              p(
                "Analysis, dashboard design, priority framework,
                data integration, statistical analysis and
                visualization by Divya Vemula."
              )
            ),
            
            p(
              style = "margin-top:14px;",
              
              "Source datasets are credited to CDC PLACES,
              NCI/CDC State Cancer Profiles and the U.S. Census Bureau."
            ),
            
            downloadButton(
              "references_txt",
              "Download References"
            )
          )
        ),
        
        
        # ----------------------------------------------------
        # FULL DATASET DOWNLOAD
        # ----------------------------------------------------
        
        fluidRow(
          
          box(
            width = 12,
            title = "Download Full County Dataset",
            status = "primary",
            
            p(
              "Download the county-level analytic dataset used by the
              dashboard. Exported files include the project-derived
              Expected Mortality, Prevention Gap and Priority
              classification fields."
            ),
            
            div(
              class = "download-row",
              
              downloadButton(
                "all_data_csv",
                "Full Dataset — CSV"
              ),
              
              downloadButton(
                "all_data_excel",
                "Full Dataset — Excel"
              ),
              
              downloadButton(
                "all_data_pdf",
                "Full Dataset — PDF"
              )
            )
          )
        )
      )
    ),
    
    
    # ========================================================
    # FOOTER
    # ========================================================
    
    tags$div(
      class = "app-footer",
      
      HTML(
        "&copy; 2026 Divya Vemula &nbsp;|&nbsp;
        Ohio Colorectal Cancer Prevention Atlas &nbsp;|&nbsp;
        Analysis and dashboard development by Divya Vemula"
      )
    )
  )
)


# ============================================================
# 10. SERVER
# ============================================================

server <- function(input, output, session) {
  
  
  # ========================================================
  # SELECTED COUNTY
  # ========================================================
  
  selected_county_data <- reactive({
    
    req(
      input$selected_county
    )
    
    county_data %>%
      
      filter(
        County == input$selected_county
      ) %>%
      
      slice(1)
  })
  
  
  # ========================================================
  # PRIORITY CLASSIFICATION
  # ========================================================
  
  priority_data <- reactive({
    
    mean_mortality <- mean(
      county_data$CRC_Mortality,
      na.rm = TRUE
    )
    
    mean_screening <- mean(
      county_data$CRC_Screening,
      na.rm = TRUE
    )
    
    
    county_data %>%
      
      mutate(
        
        Priority = case_when(
          
          CRC_Mortality > mean_mortality &
            CRC_Screening < mean_screening &
            Prevention_Gap > 0 ~
            
            "Higher Priority",
          
          
          CRC_Screening < mean_screening ~
            
            "Screening Priority",
          
          
          CRC_Mortality > mean_mortality &
            Prevention_Gap > 0 ~
            
            "Mortality Priority",
          
          
          CRC_Mortality <= mean_mortality &
            Prevention_Gap < 0 ~
            
            "Lower Immediate Priority",
          
          
          TRUE ~
            
            "Mixed Pattern"
        )
      )
  })
  
  
  # ========================================================
  # PRIORITY TABLE DATA
  # ========================================================
  
  priority_table_data <- reactive({
    
    d <- priority_data()
    
    
    if (
      !is.null(input$priority_filter) &&
      input$priority_filter != "All"
    ) {
      
      d <- d %>%
        
        filter(
          Priority == input$priority_filter
        )
    }
    
    
    d %>%
      
      mutate(
        
        Priority_Order = case_when(
          
          Priority == "Higher Priority" ~ 1,
          
          Priority == "Screening Priority" ~ 2,
          
          Priority == "Mortality Priority" ~ 3,
          
          Priority == "Lower Immediate Priority" ~ 4,
          
          TRUE ~ 5
        )
      ) %>%
      
      arrange(
        Priority_Order,
        desc(Prevention_Gap),
        desc(CRC_Mortality)
      ) %>%
      
      transmute(
        
        County = County,
        
        `CRC Mortality` = round(
          CRC_Mortality,
          1
        ),
        
        `CRC Screening (%)` = round(
          CRC_Screening,
          1
        ),
        
        `Expected Mortality` = round(
          Expected_Mortality,
          1
        ),
        
        `Prevention Gap` = round(
          Prevention_Gap,
          1
        ),
        
        Priority = Priority
      )
  })
  
  
  # ========================================================
  # MAP CLICK EVENTS
  # ========================================================
  
  observeEvent(
    event_data(
      "plotly_click",
      source = "gis"
    ),
    {
      
      click <- event_data(
        "plotly_click",
        source = "gis"
      )
      
      
      if (
        !is.null(click$key) &&
        click$key %in% county_choices
      ) {
        
        updateSelectInput(
          session,
          "selected_county",
          selected = click$key
        )
      }
    }
  )
  
  
  observeEvent(
    event_data(
      "plotly_click",
      source = "gap"
    ),
    {
      
      click <- event_data(
        "plotly_click",
        source = "gap"
      )
      
      
      if (
        !is.null(click$key) &&
        click$key %in% county_choices
      ) {
        
        updateSelectInput(
          session,
          "selected_county",
          selected = click$key
        )
      }
    }
  )
  
  
  # ========================================================
  # OVERVIEW KPI BOXES
  # ========================================================
  
  output$mortality_box <- renderValueBox({
    
    valueBox(
      
      value = round(
        mean(
          county_data$CRC_Mortality,
          na.rm = TRUE
        ),
        1
      ),
      
      subtitle = "Average CRC Mortality",
      
      icon = icon(
        "heartbeat"
      ),
      
      color = "red"
    ) %>%
      
      htmltools::tagAppendAttributes(
        class = "box-mortality"
      )
  })
  
  
  output$screening_box <- renderValueBox({
    
    valueBox(
      
      value = paste0(
        round(
          mean(
            county_data$CRC_Screening,
            na.rm = TRUE
          ),
          1
        ),
        "%"
      ),
      
      subtitle = "Average CRC Screening",
      
      icon = icon(
        "medkit"
      ),
      
      color = "green"
    ) %>%
      
      htmltools::tagAppendAttributes(
        class = "box-screening"
      )
  })
  
  
  output$high_gap_box <- renderValueBox({
    
    valueBox(
      
      value = sum(
        county_data$Prevention_Gap > 0,
        na.rm = TRUE
      ),
      
      subtitle = "Counties Above Prediction",
      
      icon = icon(
        "exclamation-triangle"
      ),
      
      color = "yellow"
    ) %>%
      
      htmltools::tagAppendAttributes(
        class = "box-prediction"
      )
  })
  
  
  output$county_count_box <- renderValueBox({
    
    valueBox(
      
      value = dplyr::n_distinct(
        county_data$County
      ),
      
      subtitle = "Ohio Counties Included",
      
      icon = icon(
        "map"
      ),
      
      color = "blue"
    ) %>%
      
      htmltools::tagAppendAttributes(
        class = "box-counties"
      )
  })
  
  
  # ========================================================
  # PRIORITY KPI BOXES
  # ========================================================
  
  output$higher_priority_box <- renderValueBox({
    
    d <- priority_data()
    
    
    valueBox(
      
      value = sum(
        d$Priority == "Higher Priority",
        na.rm = TRUE
      ),
      
      subtitle = "Higher Priority Counties",
      
      icon = icon(
        "exclamation-triangle"
      ),
      
      color = "fuchsia"
    ) %>%
      
      htmltools::tagAppendAttributes(
        class = "box-high-priority"
      )
  })
  
  
  output$screening_priority_box <- renderValueBox({
    
    d <- priority_data()
    
    
    valueBox(
      
      value = sum(
        d$Priority == "Screening Priority",
        na.rm = TRUE
      ),
      
      subtitle = "Screening Priority Counties",
      
      icon = icon(
        "medkit"
      ),
      
      color = "yellow"
    ) %>%
      
      htmltools::tagAppendAttributes(
        class = "box-screening-priority"
      )
  })
  
  
  output$mortality_priority_box <- renderValueBox({
    
    d <- priority_data()
    
    
    valueBox(
      
      value = sum(
        d$Priority == "Mortality Priority",
        na.rm = TRUE
      ),
      
      subtitle = "Mortality Priority Counties",
      
      icon = icon(
        "heartbeat"
      ),
      
      color = "purple"
    ) %>%
      
      htmltools::tagAppendAttributes(
        class = "box-mortality-priority"
      )
  })
  
  
  output$lower_priority_box <- renderValueBox({
    
    d <- priority_data()
    
    
    valueBox(
      
      value = sum(
        d$Priority == "Lower Immediate Priority",
        na.rm = TRUE
      ),
      
      subtitle = "Lower Immediate Priority",
      
      icon = icon(
        "check-circle"
      ),
      
      color = "aqua"
    ) %>%
      
      htmltools::tagAppendAttributes(
        class = "box-lower-priority"
      )
  })
  
  
  # ========================================================
  # PRIORITY TABLE
  # ========================================================
  
  output$priority_county_table <- renderDT({
    
    datatable(
      
      priority_table_data(),
      
      rownames = FALSE,
      
      filter = "top",
      
      options = list(
        
        pageLength = 10,
        
        lengthMenu = c(
          10,
          20,
          50,
          88
        ),
        
        scrollX = TRUE,
        
        autoWidth = TRUE
      )
    ) %>%
      
      formatStyle(
        
        "Priority",
        
        target = "row",
        
        backgroundColor = styleEqual(
          
          c(
            "Higher Priority",
            "Screening Priority",
            "Mortality Priority",
            "Lower Immediate Priority",
            "Mixed Pattern"
          ),
          
          c(
            "#fde9f3",
            "#fff0df",
            "#f3eaf7",
            "#e3f7fa",
            "#f7f7f7"
          )
        )
      )
  })
  
  
  # ========================================================
  # PRIORITY DOWNLOADS
  # ========================================================
  
  output$priority_csv <- downloadHandler(
    
    filename = function() {
      
      paste0(
        "ohio_crc_priority_table_",
        Sys.Date(),
        ".csv"
      )
    },
    
    content = function(file) {
      
      write.csv(
        priority_table_data(),
        file,
        row.names = FALSE,
        na = ""
      )
    }
  )
  
  
  output$priority_excel <- downloadHandler(
    
    filename = function() {
      
      paste0(
        "ohio_crc_priority_table_",
        Sys.Date(),
        ".xlsx"
      )
    },
    
    content = function(file) {
      
      writexl::write_xlsx(
        
        list(
          `Priority Table` =
            priority_table_data()
        ),
        
        path = file
      )
    }
  )
  
  
  output$priority_pdf <- downloadHandler(
    
    filename = function() {
      
      paste0(
        "ohio_crc_priority_table_",
        Sys.Date(),
        ".pdf"
      )
    },
    
    content = function(file) {
      
      write_table_pdf(
        
        priority_table_data(),
        
        file,
        
        "Ohio County Prevention Priority Table",
        
        "Ohio Colorectal Cancer Prevention Atlas — Divya Vemula"
      )
    }
  )
  
  
  # ========================================================
  # GIS MAP
  # ========================================================
  
  output$health_map <- renderPlotly({
    
    req(
      input$indicator
    )
    
    
    variable <- input$indicator
    
    label <- get_label(
      variable
    )
    
    hover_text <- make_short_hover(
      map_data,
      variable
    )
    
    
    p <- ggplot(
      
      map_data,
      
      aes(
        x = X,
        y = Y,
        group = polygon_group,
        fill = .data[[variable]],
        text = hover_text,
        key = County
      )
      
    ) +
      
      geom_polygon(
        color = "white",
        linewidth = 0.25
      ) +
      
      get_fill_scale(
        variable
      ) +
      
      coord_equal() +
      
      labs(
        
        title = paste(
          label,
          "Across Ohio"
        ),
        
        subtitle =
          "Hover for value • Click county to update information",
        
        caption =
          "Ohio Colorectal Cancer Prevention Atlas"
      ) +
      
      theme_void() +
      
      theme(
        
        plot.title = element_text(
          size = 18,
          face = "bold"
        ),
        
        legend.position = "right"
      )
    
    
    ggplotly(
      p,
      tooltip = "text",
      source = "gis"
    ) %>%
      
      event_register(
        "plotly_click"
      ) %>%
      
      layout(
        hovermode = "closest"
      )
  })
  
  
  # ========================================================
  # COUNTY INFORMATION PANEL
  # ========================================================
  
  county_panel <- reactive({
    
    d <- selected_county_data()
    
    
    gap_color <- if (
      !is.na(
        d$Prevention_Gap
      ) &&
      d$Prevention_Gap > 0
    ) {
      
      "#d9534f"
      
    } else {
      
      "#337ab7"
    }
    
    
    div(
      class = "county-panel",
      
      
      div(
        class = "county-name",
        
        paste0(
          d$County,
          " County"
        )
      ),
      
      
      div(
        class = "county-subtitle",
        
        paste(
          "Population:",
          format_population(
            d$TotalPopulation
          )
        )
      ),
      
      
      div(
        class = "metric-block",
        
        div(
          class = "metric-label",
          "CRC Mortality"
        ),
        
        div(
          class = "metric-value",
          
          format_rate(
            d$CRC_Mortality
          )
        )
      ),
      
      
      div(
        class = "metric-block",
        
        div(
          class = "metric-label",
          "Expected Mortality"
        ),
        
        div(
          class = "metric-value",
          
          format_rate(
            d$Expected_Mortality
          )
        )
      ),
      
      
      div(
        class = "metric-block",
        
        div(
          class = "metric-label",
          "Prevention Gap"
        ),
        
        div(
          class = "metric-value",
          
          style = paste0(
            "color:",
            gap_color,
            ";"
          ),
          
          format_gap(
            d$Prevention_Gap
          )
        )
      ),
      
      
      div(
        class = "metric-block",
        
        div(
          class = "metric-label",
          "CRC Screening"
        ),
        
        div(
          class = "metric-value",
          
          format_percent(
            d$CRC_Screening
          )
        )
      ),
      
      
      div(
        class = "section-heading",
        "Risk Factors"
      ),
      
      
      div(
        class = "metric-block",
        
        div(
          class = "metric-label",
          "Obesity"
        ),
        
        div(
          class = "metric-value",
          
          format_percent(
            d$Obesity
          )
        )
      ),
      
      
      div(
        class = "metric-block",
        
        div(
          class = "metric-label",
          "Diabetes"
        ),
        
        div(
          class = "metric-value",
          
          format_percent(
            d$Diabetes
          )
        )
      ),
      
      
      div(
        class = "metric-block",
        
        div(
          class = "metric-label",
          "Smoking"
        ),
        
        div(
          class = "metric-value",
          
          format_percent(
            d$Smoking
          )
        )
      ),
      
      
      div(
        class = "metric-block",
        
        div(
          class = "metric-label",
          "Physical Inactivity"
        ),
        
        div(
          class = "metric-value",
          
          format_percent(
            d$Physical_Inactivity
          )
        )
      ),
      
      
      div(
        class = "metric-block",
        
        div(
          class = "metric-label",
          "Uninsured"
        ),
        
        div(
          class = "metric-value",
          
          format_percent(
            d$Uninsured
          )
        )
      )
    )
  })
  
  
  output$gis_county_panel <- renderUI({
    
    county_panel()
  })
  
  
  output$gap_county_panel <- renderUI({
    
    county_panel()
  })
  
  
  # ========================================================
  # PREVENTION GAP KPI
  # ========================================================
  
  output$largest_gap_box <- renderValueBox({
    
    d <- county_data %>%
      
      filter(
        !is.na(
          Prevention_Gap
        )
      ) %>%
      
      arrange(
        desc(
          Prevention_Gap
        )
      ) %>%
      
      slice(1)
    
    
    valueBox(
      
      value = format_gap(
        d$Prevention_Gap
      ),
      
      subtitle = paste(
        "Largest Gap:",
        d$County
      ),
      
      icon = icon(
        "arrow-up"
      ),
      
      color = "red"
    )
  })
  
  
  output$lowest_gap_box <- renderValueBox({
    
    d <- county_data %>%
      
      filter(
        !is.na(
          Prevention_Gap
        )
      ) %>%
      
      arrange(
        Prevention_Gap
      ) %>%
      
      slice(1)
    
    
    valueBox(
      
      value = format_gap(
        d$Prevention_Gap
      ),
      
      subtitle = paste(
        "Lowest Gap:",
        d$County
      ),
      
      icon = icon(
        "arrow-down"
      ),
      
      color = "blue"
    )
  })
  
  
  output$positive_gap_box <- renderValueBox({
    
    valueBox(
      
      value = sum(
        county_data$Prevention_Gap > 0,
        na.rm = TRUE
      ),
      
      subtitle =
        "Counties With Positive Gap",
      
      icon = icon(
        "map-marker"
      ),
      
      color = "yellow"
    )
  })
  
  
  # ========================================================
  # PREVENTION GAP MAP
  # ========================================================
  
  output$gap_map <- renderPlotly({
    
    hover_text <- make_short_hover(
      map_data,
      "Prevention_Gap"
    )
    
    
    p <- ggplot(
      
      map_data,
      
      aes(
        x = X,
        y = Y,
        group = polygon_group,
        fill = Prevention_Gap,
        text = hover_text,
        key = County
      )
      
    ) +
      
      geom_polygon(
        color = "white",
        linewidth = 0.25
      ) +
      
      scale_fill_gradient2(
        
        low = "#2166ac",
        
        mid = "white",
        
        high = "#b2182b",
        
        midpoint = 0,
        
        na.value = "grey85",
        
        name = "Prevention Gap"
      ) +
      
      coord_equal() +
      
      labs(
        
        title =
          "Colorectal Cancer Prevention Gap Across Ohio",
        
        subtitle =
          "Observed mortality minus expected mortality",
        
        caption =
          "Hover for gap value • Click county for profile"
      ) +
      
      theme_void() +
      
      theme(
        
        plot.title = element_text(
          size = 18,
          face = "bold"
        ),
        
        legend.position = "right"
      )
    
    
    ggplotly(
      p,
      tooltip = "text",
      source = "gap"
    ) %>%
      
      event_register(
        "plotly_click"
      ) %>%
      
      layout(
        hovermode = "closest"
      )
  })
  
  
  # ========================================================
  # RANKING DATA
  # ========================================================
  
  ranking_data <- reactive({
    
    req(
      input$ranking_indicator,
      input$top_n
    )
    
    
    variable <-
      input$ranking_indicator
    
    
    county_data %>%
      
      filter(
        !is.na(
          .data[[variable]]
        )
      ) %>%
      
      arrange(
        desc(
          .data[[variable]]
        )
      ) %>%
      
      select(
        
        County,
        
        CRC_Mortality,
        
        CRC_Screening,
        
        Obesity,
        
        Diabetes,
        
        Smoking,
        
        Physical_Inactivity,
        
        Uninsured,
        
        Expected_Mortality,
        
        Prevention_Gap
      ) %>%
      
      head(
        input$top_n
      )
  })
  
  
  # ========================================================
  # RANKING TABLE
  # ========================================================
  
  output$ranking_table <- renderDT({
    
    datatable(
      
      ranking_data(),
      
      rownames = FALSE,
      
      options = list(
        
        pageLength = input$top_n,
        
        scrollX = TRUE,
        
        searching = TRUE
      )
    )
  })
  
  
  # ========================================================
  # RANKING PLOT
  # ========================================================
  
  output$ranking_plot <- renderPlotly({
    
    variable <-
      input$ranking_indicator
    
    
    label <-
      get_label(
        variable
      )
    
    
    d <-
      ranking_data()
    
    
    p <- ggplot(
      
      d,
      
      aes(
        
        x = reorder(
          County,
          .data[[variable]]
        ),
        
        y =
          .data[[variable]],
        
        text = paste0(
          
          "<b>",
          County,
          " County</b>",
          
          "<br>",
          label,
          ": ",
          
          round(
            .data[[variable]],
            1
          )
        )
      )
      
    ) +
      
      geom_col() +
      
      coord_flip() +
      
      labs(
        
        title = paste(
          "Top",
          input$top_n,
          "Counties"
        ),
        
        x = NULL,
        
        y = label
      ) +
      
      theme_minimal()
    
    
    ggplotly(
      p,
      tooltip = "text"
    )
  })
  
  
  # ========================================================
  # RANKING DOWNLOADS
  # ========================================================
  
  output$rankings_csv <- downloadHandler(
    
    filename = function() {
      
      paste0(
        "ohio_crc_rankings_",
        input$ranking_indicator,
        "_",
        Sys.Date(),
        ".csv"
      )
    },
    
    content = function(file) {
      
      write.csv(
        ranking_data(),
        file,
        row.names = FALSE,
        na = ""
      )
    }
  )
  
  
  output$rankings_excel <- downloadHandler(
    
    filename = function() {
      
      paste0(
        "ohio_crc_rankings_",
        input$ranking_indicator,
        "_",
        Sys.Date(),
        ".xlsx"
      )
    },
    
    content = function(file) {
      
      writexl::write_xlsx(
        
        list(
          `County Rankings` =
            ranking_data()
        ),
        
        path = file
      )
    }
  )
  
  
  output$rankings_pdf <- downloadHandler(
    
    filename = function() {
      
      paste0(
        "ohio_crc_rankings_",
        input$ranking_indicator,
        "_",
        Sys.Date(),
        ".pdf"
      )
    },
    
    content = function(file) {
      
      write_table_pdf(
        
        ranking_data(),
        
        file,
        
        paste(
          "Ohio County Rankings —",
          get_label(
            input$ranking_indicator
          )
        ),
        
        "Ohio Colorectal Cancer Prevention Atlas — Divya Vemula"
      )
    }
  )
  
  
  # ========================================================
  # MODEL SUMMARY DATA
  # ========================================================
  
  model_summary_data <- reactive({
    
    req(
      input$risk_factor
    )
    
    
    variable <-
      input$risk_factor
    
    
    d <- county_data %>%
      
      filter(
        
        !is.na(
          CRC_Mortality
        ),
        
        !is.na(
          .data[[variable]]
        )
      )
    
    
    x <- d[[variable]]
    
    y <- d$CRC_Mortality
    
    
    model_data <- data.frame(
      x = x,
      y = y
    )
    
    
    model <- lm(
      y ~ x,
      data = model_data
    )
    
    
    s <- summary(
      model
    )
    
    
    data.frame(
      
      Statistic = c(
        
        "Correlation (r)",
        
        "Regression coefficient",
        
        "R-squared",
        
        "P-value"
      ),
      
      Value = c(
        
        round(
          cor(
            x,
            y,
            use = "complete.obs"
          ),
          3
        ),
        
        round(
          coef(model)[2],
          3
        ),
        
        round(
          s$r.squared,
          3
        ),
        
        format.pval(
          coef(s)[2, 4],
          digits = 3,
          eps = 0.001
        )
      ),
      
      check.names = FALSE
    )
  })
  
  
  # ========================================================
  # RISK FACTOR SCATTER
  # ========================================================
  
  output$scatter_plot <- renderPlotly({
    
    req(
      input$risk_factor
    )
    
    
    variable <-
      input$risk_factor
    
    
    label <-
      get_label(
        variable
      )
    
    
    plot_data <- county_data %>%
      
      filter(
        
        !is.na(
          CRC_Mortality
        ),
        
        !is.na(
          .data[[variable]]
        )
      )
    
    
    p <- ggplot(
      
      plot_data,
      
      aes(
        
        x =
          .data[[variable]],
        
        y =
          CRC_Mortality,
        
        text = paste0(
          
          "<b>",
          County,
          " County</b>",
          
          "<br>",
          label,
          ": ",
          
          round(
            .data[[variable]],
            1
          ),
          
          "%",
          
          "<br>CRC Mortality: ",
          
          round(
            CRC_Mortality,
            1
          ),
          
          " per 100,000"
        )
      )
      
    ) +
      
      geom_point(
        alpha = 0.75,
        size = 2.8
      ) +
      
      geom_smooth(
        method = "lm",
        se = TRUE
      ) +
      
      labs(
        
        title = paste(
          label,
          "and CRC Mortality"
        ),
        
        subtitle =
          "County-level ecological association",
        
        x = label,
        
        y =
          "CRC Mortality per 100,000"
      ) +
      
      theme_minimal()
    
    
    ggplotly(
      p,
      tooltip = "text"
    )
  })
  
  
  # ========================================================
  # MODEL SUMMARY TABLE
  # ========================================================
  
  output$model_summary <- renderTable({
    
    model_summary_data()
    
  },
  striped = TRUE
  )
  
  
  # ========================================================
  # MODEL DOWNLOADS
  # ========================================================
  
  output$model_csv <- downloadHandler(
    
    filename = function() {
      
      paste0(
        "ohio_crc_model_summary_",
        input$risk_factor,
        "_",
        Sys.Date(),
        ".csv"
      )
    },
    
    content = function(file) {
      
      write.csv(
        model_summary_data(),
        file,
        row.names = FALSE,
        na = ""
      )
    }
  )
  
  
  output$model_excel <- downloadHandler(
    
    filename = function() {
      
      paste0(
        "ohio_crc_model_summary_",
        input$risk_factor,
        "_",
        Sys.Date(),
        ".xlsx"
      )
    },
    
    content = function(file) {
      
      writexl::write_xlsx(
        
        list(
          `Model Summary` =
            model_summary_data()
        ),
        
        path = file
      )
    }
  )
  
  
  output$model_pdf <- downloadHandler(
    
    filename = function() {
      
      paste0(
        "ohio_crc_model_summary_",
        input$risk_factor,
        "_",
        Sys.Date(),
        ".pdf"
      )
    },
    
    content = function(file) {
      
      write_table_pdf(
        
        model_summary_data(),
        
        file,
        
        paste(
          "Risk Factor Model Summary —",
          get_label(
            input$risk_factor
          )
        ),
        
        "Ohio Colorectal Cancer Prevention Atlas — Divya Vemula"
      )
    }
  )
  
  
  # ========================================================
  # COUNTY PROFILE DATA
  # ========================================================
  
  county_profile_data <- reactive({
    
    d <-
      selected_county_data()
    
    
    data.frame(
      
      Measure = c(
        
        "County",
        
        "Population",
        
        "CRC Mortality",
        
        "Expected Mortality",
        
        "Prevention Gap",
        
        "CRC Screening",
        
        "Obesity",
        
        "Diabetes",
        
        "Smoking",
        
        "Physical Inactivity",
        
        "Uninsured"
      ),
      
      Value = c(
        
        d$County,
        
        format_population(
          d$TotalPopulation
        ),
        
        format_rate(
          d$CRC_Mortality
        ),
        
        format_rate(
          d$Expected_Mortality
        ),
        
        format_gap(
          d$Prevention_Gap
        ),
        
        format_percent(
          d$CRC_Screening
        ),
        
        format_percent(
          d$Obesity
        ),
        
        format_percent(
          d$Diabetes
        ),
        
        format_percent(
          d$Smoking
        ),
        
        format_percent(
          d$Physical_Inactivity
        ),
        
        format_percent(
          d$Uninsured
        )
      ),
      
      check.names = FALSE
    )
  })
  
  
  # ========================================================
  # COUNTY KPI BOXES
  # ========================================================
  
  output$county_mortality_box <- renderValueBox({
    
    d <-
      selected_county_data()
    
    
    valueBox(
      
      value =
        format_number(
          d$CRC_Mortality
        ),
      
      subtitle =
        "CRC Mortality per 100,000",
      
      icon =
        icon(
          "heartbeat"
        ),
      
      color =
        "red"
    )
  })
  
  
  output$county_screening_box <- renderValueBox({
    
    d <-
      selected_county_data()
    
    
    valueBox(
      
      value =
        format_percent(
          d$CRC_Screening
        ),
      
      subtitle =
        "CRC Screening",
      
      icon =
        icon(
          "medkit"
        ),
      
      color =
        "green"
    )
  })
  
  
  output$county_gap_box <- renderValueBox({
    
    d <-
      selected_county_data()
    
    
    valueBox(
      
      value =
        format_gap(
          d$Prevention_Gap
        ),
      
      subtitle =
        "Prevention Gap",
      
      icon =
        icon(
          "bullseye"
        ),
      
      color =
        if (
          !is.na(
            d$Prevention_Gap
          ) &&
          d$Prevention_Gap > 0
        ) {
          
          "red"
          
        } else {
          
          "blue"
        }
    )
  })
  
  
  output$county_population_box <- renderValueBox({
    
    d <-
      selected_county_data()
    
    
    valueBox(
      
      value =
        format_population(
          d$TotalPopulation
        ),
      
      subtitle =
        "Total Population",
      
      icon =
        icon(
          "users"
        ),
      
      color =
        "aqua"
    )
  })
  
  
  # ========================================================
  # COUNTY PROFILE GRAPH
  # ========================================================
  
  output$county_profile_plot <- renderPlotly({
    
    d <-
      selected_county_data()
    
    
    profile_data <- data.frame(
      
      Indicator = c(
        
        "CRC Screening",
        
        "Obesity",
        
        "Diabetes",
        
        "Smoking",
        
        "Physical Inactivity",
        
        "Uninsured"
      ),
      
      Value = c(
        
        d$CRC_Screening,
        
        d$Obesity,
        
        d$Diabetes,
        
        d$Smoking,
        
        d$Physical_Inactivity,
        
        d$Uninsured
      )
    ) %>%
      
      filter(
        !is.na(
          Value
        )
      )
    
    
    p <- ggplot(
      
      profile_data,
      
      aes(
        
        x = reorder(
          Indicator,
          Value
        ),
        
        y =
          Value,
        
        text = paste0(
          
          Indicator,
          
          ": ",
          
          round(
            Value,
            1
          ),
          
          "%"
        )
      )
      
    ) +
      
      geom_col() +
      
      coord_flip() +
      
      labs(
        
        title =
          paste(
            input$selected_county,
            "County Health Profile"
          ),
        
        subtitle =
          "Selected prevention and chronic disease indicators",
        
        x =
          NULL,
        
        y =
          "Prevalence (%)"
      ) +
      
      theme_minimal()
    
    
    ggplotly(
      p,
      tooltip = "text"
    )
  })
  
  
  # ========================================================
  # COUNTY PROFILE TABLE
  # ========================================================
  
  output$county_profile_table <- renderTable({
    
    county_profile_data()
    
  },
  striped = TRUE,
  bordered = TRUE,
  hover = TRUE
  )
  
  
  # ========================================================
  # COUNTY PROFILE DOWNLOADS
  # ========================================================
  
  output$county_csv <- downloadHandler(
    
    filename = function() {
      
      paste0(
        
        gsub(
          " ",
          "_",
          input$selected_county
        ),
        
        "_county_profile_",
        
        Sys.Date(),
        
        ".csv"
      )
    },
    
    content = function(file) {
      
      write.csv(
        county_profile_data(),
        file,
        row.names = FALSE,
        na = ""
      )
    }
  )
  
  
  output$county_excel <- downloadHandler(
    
    filename = function() {
      
      paste0(
        
        gsub(
          " ",
          "_",
          input$selected_county
        ),
        
        "_county_profile_",
        
        Sys.Date(),
        
        ".xlsx"
      )
    },
    
    content = function(file) {
      
      writexl::write_xlsx(
        
        list(
          `County Profile` =
            county_profile_data()
        ),
        
        path =
          file
      )
    }
  )
  
  
  output$county_pdf <- downloadHandler(
    
    filename = function() {
      
      paste0(
        
        gsub(
          " ",
          "_",
          input$selected_county
        ),
        
        "_county_profile_",
        
        Sys.Date(),
        
        ".pdf"
      )
    },
    
    content = function(file) {
      
      write_table_pdf(
        
        county_profile_data(),
        
        file,
        
        paste(
          input$selected_county,
          "County Profile"
        ),
        
        "Ohio Colorectal Cancer Prevention Atlas — Divya Vemula"
      )
    }
  )
  
  
  # ========================================================
  # FULL DOWNLOAD DATA
  # ========================================================
  
  all_download_data <- reactive({
    
    priority_data() %>%
      
      select(
        
        any_of(
          
          c(
            
            "County",
            
            "FIPS",
            
            "TotalPopulation",
            
            "CRC_Mortality",
            
            "Expected_Mortality",
            
            "Prevention_Gap",
            
            "CRC_Screening",
            
            "Obesity",
            
            "Diabetes",
            
            "Smoking",
            
            "Physical_Inactivity",
            
            "Uninsured"
          )
        ),
        
        Priority
      )
  })
  
  
  # ========================================================
  # FULL DATASET CSV
  # ========================================================
  
  output$all_data_csv <- downloadHandler(
    
    filename = function() {
      
      paste0(
        "ohio_crc_full_county_dataset_",
        Sys.Date(),
        ".csv"
      )
    },
    
    content = function(file) {
      
      write.csv(
        all_download_data(),
        file,
        row.names = FALSE,
        na = ""
      )
    }
  )
  
  
  # ========================================================
  # FULL DATASET EXCEL
  # ========================================================
  
  output$all_data_excel <- downloadHandler(
    
    filename = function() {
      
      paste0(
        "ohio_crc_full_county_dataset_",
        Sys.Date(),
        ".xlsx"
      )
    },
    
    content = function(file) {
      
      writexl::write_xlsx(
        
        list(
          
          `All County Data` =
            all_download_data(),
          
          `Priority Table` =
            priority_table_data(),
          
          `Selected County` =
            county_profile_data(),
          
          `Model Summary` =
            model_summary_data()
        ),
        
        path =
          file
      )
    }
  )
  
  
  # ========================================================
  # FULL DATASET PDF
  # ========================================================
  
  output$all_data_pdf <- downloadHandler(
    
    filename = function() {
      
      paste0(
        "ohio_crc_full_county_dataset_",
        Sys.Date(),
        ".pdf"
      )
    },
    
    content = function(file) {
      
      write_table_pdf(
        
        all_download_data(),
        
        file,
        
        "Ohio CRC Full County Dataset",
        
        "Ohio Colorectal Cancer Prevention Atlas — Divya Vemula",
        
        rows_per_page = 18
      )
    }
  )
  
  
  # ========================================================
  # REFERENCES DOWNLOAD
  # ========================================================
  
  output$references_txt <- downloadHandler(
    
    filename = function() {
      
      paste0(
        "ohio_crc_atlas_references_",
        Sys.Date(),
        ".txt"
      )
    },
    
    content = function(file) {
      
      writeLines(
        reference_text,
        con = file
      )
    }
  )
}


# ============================================================
# 11. RUN APPLICATION
# ============================================================

shinyApp(
  ui = ui,
  server = server
)
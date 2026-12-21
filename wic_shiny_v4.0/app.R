### Water-in-Cellar (WIC) Shiny App v4.0.1
### Notes: Removed nested comment rows from the System WIC Status table and the map buffer layer (load-time fixes);
###        consolidated duplicate map code; redesigned Documentation tab.
### Author: Farshad Ebrahimi
### Last Modified: 12/18/2026

# 0.0 Set Up ----
## 0.1 Load libraries ----
# Shiny
library(shiny)
library(shinyjs)
library(shinydashboard)
library(shinyWidgets)
library(shinythemes)
library(reactable)
library(reactablefmtr)
library(shinycssloaders)
# Connection
library(DBI)
library(odbc)
library(RPostgreSQL)
# Data Processing/Mapping
library(tidyverse)
library(sf)
library(leaflet)
library(leaflet.extras)
# Other
library(xlsx)
library(data.table)

# Negation of %in%
`%!in%` <- Negate(`%in%`)

## 0.2 DB connections and helper functions ----
mars_con <- dbConnect(RPostgres::Postgres(),
                      host = "PWDMARSDBS1.pwd.phila.local",
                      port = 5434,
                      dbname = "mars_prod",
                      user = Sys.getenv("shiny_uid"),
                      password = Sys.getenv("shiny_pwd")
)

# Replace special characters with friendlier equivalents
special_char_replace <- function(note) {
  note_fix <- note %>%
    str_replace_all(c("•" = "-", "ï‚§" = "-", "“" = '"', "”" = '"'))
  
  return(note_fix)
}

## 0.3 Load required tables ----
# WICs (fiscal quarter appended)
wic_sys <- dbGetQuery(mars_con, "SELECT *, data.fun_date_to_fiscal_quarter(date) as quarter FROM fieldwork.viw_wics_100ft_dev")
# WIC comments (used by the download and the WIC Investigation tab)
wic_comments <- dbGetQuery(mars_con, "SELECT * FROM fieldwork.tbl_wic_comment")

# Lookup tables for status record keeping
wic_system_status_lookup <- dbGetQuery(mars_con, "SELECT * FROM fieldwork.tbl_wic_system_status_lookup")
wic_wo_status_lookup <- dbGetQuery(mars_con, "SELECT * FROM fieldwork.tbl_wic_wo_status_lookup_dev")

# WIC polygons (CRS 4326 for leaflet)
wic_property_geom <- st_read(dsn = mars_con, Id(schema = "fieldwork", table = "tbl_wic_propertyline_geom")) %>%
  st_transform(crs = 4326) %>%
  filter(address %in% wic_sys$wic_address)

wic_footprint_geom <- st_read(dsn = mars_con, Id(schema = "fieldwork", table = "tbl_wic_footprint_geom")) %>%
  st_transform(crs = 4326) %>%
  filter(address %in% wic_sys$wic_address)

# SMP polygons grouped by system (CRS 4326 for leaflet)
wic_smp_geom <- st_read(dsn = mars_con, Id(schema = "fieldwork", table = "tbl_wic_smp_geom")) %>%
  st_transform(crs = 4326)
wic_smp_geom["system_id"] <- gsub("-\\d+$", "", wic_smp_geom$smp_id)

# Rain gauge data
gauge_event <- dbGetQuery(mars_con, "SELECT distinct tbl_gage_event.gage_uid, tbl_gage_event.eventdatastart::date AS event_startdate FROM data.tbl_gage_event where tbl_gage_event.eventdataend > '2010-01-01'")
gauge_sys <- dbGetQuery(mars_con, "select distinct admin.fun_smp_to_system(smp_id) as system_id, gage_uid from admin.tbl_smp_gage where smp_id like '%-%-%'")

# Deployment history
deployments_list <- dbGetQuery(mars_con, "SELECT distinct admin.fun_smp_to_system(smp_id) as system_id FROM fieldwork.viw_deployment_full_cwl")

## 0.4 Load UI selection options ----
# System IDs
system_id_assets <- dbGetQuery(mars_con, "SELECT DISTINCT system_id FROM external.mat_assets WHERE system_id ~ '^[0-9]+-[0-9]+$' order by system_id;")

system_id_geom <- wic_smp_geom %>%
  st_set_geometry(NULL) %>%
  select(system_id) %>%
  distinct()

system_id_all <- union_all(system_id_assets, system_id_geom) %>%
  distinct() %>%
  arrange(system_id) %>%
  pull()

# Work order IDs
wo_id_all <- wic_sys %>%
  select(workorder_id) %>%
  dplyr::pull()

# Fiscal quarter lookup
fq_lookup <- dbGetQuery(mars_con, "select * from admin.tbl_fiscal_quarter_lookup")
q_list <- fq_lookup %>%
  select(fiscal_quarter) %>%
  pull()

# Construction phase lookup
wic_conphase_lookup <- dbGetQuery(mars_con, "SELECT * FROM fieldwork.tbl_wic_conphase")
conphase_list <- wic_conphase_lookup %>%
  select(phase) %>%
  pull()

# WIC system status list
status_choice <- wic_system_status_lookup %>%
  select(status) %>%
  distinct() %>%
  pull()

# Lifecycle status
lifecycle_status <- dbGetQuery(mars_con, "select distinct system_id, lifecycle_status from external.viw_assets_smp_lifecycle_status")

# CIPIT status
systembdv <- dbGetQuery(mars_con, "select distinct system_id, sys_dataphase, cipit_status from external.tbl_systembdv")

# Active deployments
active_deployments <- dbGetQuery(mars_con, "SELECT *, cast(deployment_dtime AS DATE) as deployment_dtime_cast, admin.fun_smp_to_system(smp_id) as system_id FROM fieldwork.viw_deployment_full where collection_dtime is NULL")

# Most recent successful script execution
last_update <- dbGetQuery(mars_con, "SELECT max(date) as date FROM log.tbl_script_wic where note = 'Execution successful.'") %>%
  dplyr::pull() %>%
  as.Date()

## 0.5 Map, documentation and table-highlight helpers ----
# Build the base map (shared by the initial render and the Re-Draw Map button)
build_basemap <- function() {
  label_style <- labelOptions(style = list("font-weight" = "bold", "font-size" = "14px"))
  
  # preferCanvas draws vector layers on a single canvas instead of one SVG element per polygon
  leaflet(options = leafletOptions(preferCanvas = TRUE)) %>%
    addProviderTiles(providers$OpenStreetMap, group = "OpenStreetMap", options = providerTileOptions(maxZoom = 19)) %>%
    addProviderTiles(providers$Esri.WorldTopoMap, group = "Esri.WorldTopoMap", options = providerTileOptions(maxZoom = 19)) %>%
    addProviderTiles(providers$Esri.WorldImagery, group = "Esri.WorldImagery", options = providerTileOptions(maxZoom = 19)) %>%
    addPolygons(data = wic_smp_geom, color = "#000000", label = paste("System ID: ", wic_smp_geom$system_id), labelOptions = label_style, group = "System", layerId = ~system_id) %>%
    addPolygons(data = wic_property_geom, color = "red", label = paste("Address: ", wic_property_geom$address), labelOptions = label_style, group = "Property Line") %>%
    addPolygons(data = wic_footprint_geom, color = "purple", label = paste("Address: ", wic_footprint_geom$address), labelOptions = label_style, group = "Footprint") %>%
    addLayersControl(
      overlayGroups = c("System", "Property Line", "Footprint"),
      baseGroups = c("OpenStreetMap", "Esri.WorldTopoMap", "Esri.WorldImagery")
    ) %>%
    hideGroup("Footprint") %>%
    addLegend(
      colors = c("#000000", "red", "purple"),
      labels = c("System", "WIC Property Line", "WIC Building Footprint")
    ) %>%
    addDrawToolbar(
      polylineOptions = drawPolylineOptions(metric = FALSE, feet = TRUE),
      polygonOptions = FALSE,
      circleOptions = FALSE,
      rectangleOptions = FALSE,
      markerOptions = FALSE,
      circleMarkerOptions = FALSE,
      editOptions = editToolbarOptions(selectedPathOptions = selectedPathOptions())
    ) %>%
    setView(lng = -75.1652, lat = 39.9526, zoom = 11) # Philadelphia
}

# Build one release-notes card for the Documentation tab
# `groups` is a named list: category name -> character vector of notes
release_card <- function(version, date, summary = NULL, groups) {
  div(
    class = "release-card",
    div(
      class = "release-header",
      span(class = "release-version", version),
      span(class = "release-date", date)
    ),
    if (!is.null(summary)) p(class = "release-summary", summary),
    lapply(names(groups), function(group) {
      tagList(
        h5(class = "release-group", group),
        tags$ul(class = "release-list", lapply(groups[[group]], tags$li))
      )
    })
  )
}

# Cell-level highlighting for reactable columns (colors only the cell, not the row)
# `color_map` is a named character vector: cell value -> background color
highlight_cell_style <- function(color_map, variant = c("solid", "soft")) {
  variant <- match.arg(variant)
  function(value) {
    col <- unname(color_map[as.character(value)])
    if (length(col) == 0 || is.na(col)) {
      return(NULL)
    }
    if (variant == "solid") {
      # Solid fill, bold dark text, centered (System Status, WIC Status)
      list(backgroundColor = col, color = "#111111", fontWeight = "bold", textAlign = "center")
    } else {
      # Soft tint with a thick colored left edge, regular white text, left-aligned (Phase)
      list(backgroundColor = paste0(col, "55"), color = "white", fontWeight = "normal", borderLeft = paste0("6px solid ", col))
    }
  }
}

# Landing page highlight colors (values not listed here are left unhighlighted)
status_colors <- c(
  "Not Suspected" = "#2ca02c", # green
  "Investigation Complete" = "#1f77b4" # blue
)
# Every other system status gets its own color (none repeat green/blue)
other_statuses <- setdiff(status_choice, names(status_colors))
other_status_palette <- c("#6a3d9a", "#008b8b", "#d4a017", "#ff5722", "#7cb342", "#455a64", "#9c27b0", "#00695c")
status_colors <- c(status_colors, setNames(rep_len(other_status_palette, length(other_statuses)), other_statuses))
phase_colors <- c(
  "Post-Construction" = "#d62728", # red
  "Construction" = "#ff7f0e" # orange
)
# Every other construction phase gets its own color (none repeat red/orange)
other_phases <- setdiff(conphase_list, names(phase_colors))
other_phase_palette <- c("#f5c518", "#3f51b5", "#a0522d", "#ff8a65", "#008b8b", "#d4a017", "#8d6e63", "#ff5722")
phase_colors <- c(phase_colors, setNames(rep_len(other_phase_palette, length(other_phases)), other_phases))

# WIC (work order) status colors 
wo_status_colors <- c("Non-issue" = "darkgreen", "Issue" = "red", "Pending Investigation" = "#5dade2")

# 1.0 Define UI ----
ui <- tagList(
  useShinyjs(),
  tags$head(
    tags$style(HTML("
      /* Table header (System WIC Status) */
      .rt-th {
        background-color: #00CC99;
        color: black;
      }

      /* WIC Investigation boxes */
      .custom-box {
        background-color: #2c2c2c;
        color: white;
        border: 1px solid #4d4d4d;
      }
      .custom-box .box-header {
        background-color: #3c3c3c;
        color: white;
      }
      #system_note {
        color: black !important;
        font-weight: bold !important;
      }

      /* Documentation tab */
      .doc-title {
        color: #ffffff;
        font-weight: 600;
        margin-bottom: 4px;
      }
      .doc-subtitle {
        color: #adafae;
        margin-bottom: 28px;
      }
      .doc-subtitle a {
        color: deepskyblue;
      }
      .release-card {
        background-color: #202020;
        border: 1px solid #3a3a3a;
        border-left: 4px solid deepskyblue;
        border-radius: 6px;
        padding: 18px 24px 8px 24px;
        margin-bottom: 22px;
      }
      .release-header {
        display: flex;
        align-items: baseline;
        justify-content: space-between;
        border-bottom: 1px solid #3a3a3a;
        padding-bottom: 8px;
        margin-bottom: 12px;
      }
      .release-version {
        color: deepskyblue;
        font-size: 20px;
        font-weight: 600;
      }
      .release-date {
        color: #adafae;
        font-size: 14px;
      }
      .release-summary {
        color: #d0d0d0;
        font-style: italic;
        margin-bottom: 10px;
      }
      .release-group {
        color: #00CC99;
        text-transform: uppercase;
        letter-spacing: 0.08em;
        font-size: 12px;
        font-weight: 700;
        margin: 14px 0 6px 0;
      }
      .release-list {
        padding-left: 20px;
        margin-bottom: 10px;
      }
      .release-list li {
        color: #e6e6e6;
        margin-bottom: 4px;
        line-height: 1.5;
      }
    "))
  ),
  navbarPage("WIC App",
             id = "TabPanelID", theme = shinytheme("cyborg"),
             ## 1.1 Tab "System WIC Status" ----
             tabPanel("System WIC Status",
                      value = "status",
                      sidebarLayout(
                        sidebarPanel(
                          selectInput("system_id", "System ID", choices = c("All", system_id_all), selected = "All"),
                          selectInput("date_range", "Date Range", choices = c("To-Date", "Fiscal Quarter")),
                          conditionalPanel(
                            condition = "input.date_range == 'Fiscal Quarter'",
                            fluidRow(column(
                              12,
                              selectInput("f_q", "Fiscal Quarter", choices = q_list, selected = "FY24Q2")
                            ))
                          ),
                          selectInput("status", "System Status", choices = c("All", status_choice), selected = "All"),
                          selectInput("conphase", "Construction Phase", choices = c("All", conphase_list), selected = "All"),
                          sliderInput("prop_dist",
                                      "Property Distance (ft):",
                                      min = 0,
                                      max = 100,
                                      value = 25
                          ),
                          checkboxInput("single_wic", "Only Show Most Recent WIC per System ID", value = FALSE, width = NULL),
                          downloadButton("download_table", "Download"), actionButton("clear_main", "Clear All Fields"),
                          width = 3
                        ),
                        mainPanel(
                          strong(span(textOutput("table_name"), style = "color: deepskyblue; font-size:22px")),
                          span(paste("WIC Data Last Updated on: ", last_update), style = "color: deepskyblue; font-size:18px"),
                          reactableOutput("wic_table") %>% withSpinner(color = "#0dc5c1"),
                          width = 9
                        )
                      )
             ),
             ## 1.2 Tab "WIC Investigation" ----
             tabPanel("WIC Investigation",
                      value = "wic_insight",
                      fluidRow(
                        column(
                          7,
                          box(
                            width = NULL, solidHeader = TRUE, status = "primary", class = "custom-box",
                            fluidRow(
                              column(3, selectizeInput("system_id_edit", "System ID", choices = c("", system_id_all), selected = "")),
                              column(3, selectizeInput("workorder_edit", "Work Order ID", choices = c("", wo_id_all), selected = "")),
                              column(3, selectInput("edit_status", "System Status", choices = c("", status_choice), selected = "")),
                              column(3, selectInput("check_woid", "Work Order Status", choices = c("", "Issue", "Non-issue"), selected = ""))
                            ),
                            fluidRow(
                              column(12, conditionalPanel("input.sys_stat_selected != 0", textAreaInput("system_note", "Notes", width = "100%", height = 100)))
                            ),
                            fluidRow(
                              column(12, actionButton("save_edit", "Save/Edit"), actionButton("clear", "Clear All Fields"), actionButton("redraw", "Re-Draw Map"))
                            )
                          ),
                          strong(span(textOutput("sys_stat_table_name"), style = "color: deepskyblue; font-size:22px")),
                          reactableOutput("sys_stat_table") %>% withSpinner(color = "#0dc5c1"),
                          strong(span(textOutput("active_deployment_table_name"), style = "color: deepskyblue; font-size:22px")),
                          reactableOutput("active_deployment_table") %>% withSpinner(color = "#0dc5c1"),
                          strong(span(textOutput("wo_stat_table_name"), style = "color: deepskyblue; font-size:22px")),
                          reactableOutput("wo_stat_table")
                        ),
                        column(5, leafletOutput("map", width = "100%", height = "1000") %>% withSpinner(color = "#0dc5c1"))
                      )
             ),
             ## 1.3 Tab "Documentation" ----
             tabPanel("Documentation",
                      value = "document",
                      fluidRow(
                        column(
                          8,
                          offset = 2,
                          h2(class = "doc-title", "Release Notes"),
                          p(
                            class = "doc-subtitle",
                            "Version history for the Water-in-Cellar (WIC) App. Maintained by ",
                            tags$a(href = "mailto:farshad.ebrahimi@phila.gov", "Farshad Ebrahimi"),
                            "."
                          ),
                          release_card(
                            version = "v4.0.1",
                            date = "December 18, 2026",
                            summary = "Performance release for the System WIC Status landing page.",
                            groups = list(
                              "Changed" = c(
                                "Improved landing page load time by removing the expandable nested comments from the System WIC Status table.",
                                "Improved WIC Investigation tab load time by switching the map to canvas rendering and removing the 100 ft buffer layer.",
                                "Consolidated the duplicated map-building and map-highlighting code into shared functions for easier maintenance."
                              ),
                              "Fixed" = c(
                                "Corrected the font-weight style property on the nested comment tables in the WIC Investigation tab."
                              ),
                              "Unchanged" = c(
                                "System and work order comments remain available in the WIC Investigation tab and in the downloaded workbook."
                              )
                            )
                          ),
                          release_card(
                            version = "v4.0.0",
                            date = "October 1, 2024",
                            summary = "Major overhaul of the app and its maintenance script, with PostGIS added to the MARS database.",
                            groups = list(
                              "Added" = c(
                                "Landing page listing all WICs and their system status, filterable from the sidebar (e.g., Need 2nd Opinion).",
                                "System-specific metadata on the WIC Investigation tab.",
                                "Rain gauge metadata, including the most recent rain date and the number of days between that rain event and each WIC.",
                                "Interactive status management: users can assign a status to each system and flag each WIC as an Issue or Non-issue.",
                                "Clickable systems on the map, which update the adjacent tables with the selected system's data.",
                                "All WICs are now displayed on the map."
                              ),
                              "Changed" = c(
                                "Spatial polygons are now read directly from the MARS database following the addition of the PostGIS extension.",
                                "The map now uses leafletProxy for smoother updates and a better user experience."
                              )
                            )
                          ),
                          release_card(
                            version = "v3.0.0",
                            date = "November 2, 2023",
                            groups = list(
                              "Added" = c(
                                "\u201cEligible for Monitoring\u201d column indicating whether a system appears in the unmonitored SMP list.",
                                "Adjacent GSI systems as an \u201cAll SMP\u201d map layer, available from the layer menu in the top right of the map (hidden by default).",
                                "Keyword highlighting (e.g., RAIN, STORMWATER, GSI) with a \u201cKeywords\u201d column in the nested comment table; an empty column indicates that no keywords were detected.",
                                "Row selection in the table now highlights the corresponding polygon on the map in yellow."
                              ),
                              "Changed" = c(
                                "Comments are now shown in an expandable nested table.",
                                "Column widths were adjusted so that each column has appropriate space (narrow system ID, wider address).",
                                "Layout was optimized so that the totalizer, map, and table are fully visible at 100% browser zoom without scrolling.",
                                "Totalizer and versioning comments were moved to a dedicated \u201cTotalizer\u201d tab."
                              )
                            )
                          )
                        )
                      )
             )
  )
)

# 2.0 Define server logic ----
server <- function(input, output, session) {
  ## 2.1 Server-side data prep ----
  # Table title
  output$table_name <- renderText(ifelse(input$single_wic, return(paste("Most Recent WIC Per System within ", input$prop_dist, " ft from Property Line: ")), return(paste("All WICs within ", input$prop_dist, " ft from Property Line: "))))
  
  # Initialize reactive values
  rv <- reactiveValues()
  
  # Process text field to prevent SQL injection
  rv$reason_step <- reactive(gsub("'", "''", input$system_note))
  rv$input_note <- reactive(special_char_replace(rv$reason_step()))
  
  # Row selections
  rv$row_wic_table <- reactive(getReactableState("wic_table", "selected"))
  rv$row_sys_stat_table <- reactive(getReactableState("sys_stat_table", "selected"))
  rv$row_wo_stat_table <- reactive(getReactableState("wo_stat_table", "selected"))
  
  # Tables with the system IDs and work order IDs for status record keeping
  rv$wic_system_status <- reactive(dbGetQuery(mars_con, "SELECT * FROM fieldwork.tbl_wic_system_status
                                              INNER JOIN fieldwork.tbl_wic_system_status_lookup
                                              USING(wic_system_status_lookup_uid)"))
  
  # Filtering table to show the most recent work order per system
  all_wo <- wic_sys %>%
    select(wic_system_uid) %>%
    pull()
  single_wo <- wic_sys %>%
    arrange(desc(date)) %>%
    group_by(system_id) %>%
    summarise(wic_system_uid = wic_system_uid[1], workorder_id = workorder_id[1]) %>%
    select(wic_system_uid) %>%
    pull()
  
  # Holds WIC statuses so saves on the Investigation tab show up on the landing page
  rv$wo_status_current <- reactiveVal(distinct(select(wic_sys, wic_system_uid, wo_status)))
  
  # Reactive filters
  rv$date_filter <- reactive(ifelse(input$date_range == "To-Date", return(q_list), return(input$f_q)))
  rv$sys_filter <- reactive(ifelse(input$system_id == "All", return(system_id_all), return(input$system_id)))
  rv$conphase_filter <- reactive(ifelse(input$conphase == "All", return(conphase_list), return(input$conphase)))
  rv$status_filter <- reactive(ifelse(input$status == "All", return(status_choice), return(input$status)))
  rv$recent_wic_filter <- reactive(ifelse(input$single_wic, return(single_wo), return(all_wo)))
  
  ## 2.2 Reactive filtering for tab "System WIC Status" ----
  rv$wic_table_filter <- reactive(wic_sys %>%
                                    select(-wo_status) %>%
                                    inner_join(rv$wo_status_current(), by = "wic_system_uid") %>%
                                    inner_join(rv$wic_system_status(), by = "system_id") %>%
                                    filter(wic_system_uid %in% rv$recent_wic_filter() &
                                             quarter %in% rv$date_filter() &
                                             system_id %in% rv$sys_filter() &
                                             status %in% rv$status_filter() &
                                             phase %in% rv$conphase_filter() &
                                             property_dist_ft <= input$prop_dist))
  
  ## 2.3 Output wic_table for tab "System WIC Status" ----
  # Note: nested comment rows (reactable `details`) were removed in v4.0.1 to
  # improve load time. Comments remain available on the WIC Investigation tab.
  output$wic_table <- renderReactable(
    reactable(
      rv$wic_table_filter() %>%
        select(
          `System ID` = system_id,
          `Workorder ID` = workorder_id,
          `Address` = wic_address,
          `WIC Date` = date,
          Phase = phase,
          `Dist. Property (ft)` = property_dist_ft,
          `Dist. Footprint (ft)` = footprint_dist_ft,
          `WIC Status` = wo_status,
          `System Status` = status
        ),
      fullWidth = TRUE,
      selection = "single",
      searchable = TRUE,
      onClick = "select",
      showPageSizeOptions = TRUE,
      pageSizeOptions = c(25, 50, 100),
      defaultPageSize = 25,
      height = 1000,
      theme = darkly(),
      columns = list(
        `System ID` = colDef(width = 100),
        `Workorder ID` = colDef(width = 120),
        `Dist. Property (ft)` = colDef(width = 140, style = list(textAlign = "center")),
        `Dist. Footprint (ft)` = colDef(width = 140, style = list(textAlign = "center")),
        Phase = colDef(width = 150, style = highlight_cell_style(phase_colors, "soft")),
        `WIC Status` = colDef(width = 180, style = highlight_cell_style(wo_status_colors)),
        `System Status` = colDef(style = highlight_cell_style(status_colors))
      )
    )
  )
  
  ## 2.4 Download button ----
  output$download_table <- downloadHandler(
    filename = function() {
      paste("All WICs (100 ft)", "_", Sys.Date(), ".xlsx", sep = "")
    },
    content = function(filename) {
      df_list <- list(wic_sys %>%
                        inner_join(rv$wic_system_status(), by = "system_id") %>%
                        inner_join(wic_comments, by = "workorder_id") %>%
                        select(
                          SystemID = system_id, WorkorderID = workorder_id, Address = wic_address,
                          Date = date, Phase = phase, DistProperty_ft = property_dist_ft,
                          DistFootprint_ft = footprint_dist_ft, SystemStatus = status,
                          CityWorks_Comment = comment
                        ))
      write.xlsx(x = df_list, file = filename)
    }
  )
  
  ## 2.5 Clear button (tab 1) ----
  observeEvent(input$clear_main, {
    showModal(modalDialog(
      title = "Clear All Fields",
      "Are you sure you want to clear all fields on this tab?",
      modalButton("No"),
      actionButton("confirm_clear_main_pcs", "Yes")
    ))
  })
  
  observeEvent(input$confirm_clear_main_pcs, {
    reset("status")
    reset("prop_dist")
    reset("f_q")
    reset("date_range")
    reset("system_id")
    reset("single_wic")
    reset("table_name")
    reset("wic_table")
    updateReactable("wic_table", selected = NA)
    
    removeModal()
  })
  
  ## 2.6 Switch tab to "WIC Investigation" ----
  # Toggle input states
  observe(toggleState(id = "system_id_edit", condition = is.null(rv$row_wo_stat_table())))
  observe(toggleState(id = "workorder_edit", condition = FALSE))
  observe(toggleState(id = "check_woid", condition = !is.null(rv$row_wo_stat_table())))
  observe(toggleState(id = "edit_status", condition = !is.null(rv$row_sys_stat_table())))
  observe(toggleState(id = "save_edit", condition = (!is.null(rv$row_wo_stat_table()) | !is.null(rv$row_sys_stat_table())) & ((input$workorder_edit != "" & input$check_woid != "") | (input$system_id_edit != "" & input$edit_status != ""))))
  observe(toggleState(id = "clear", condition = !is.null(rv$row_wo_stat_table()) | !is.null(rv$row_sys_stat_table()) | input$system_id_edit != ""))
  
  observeEvent(rv$row_wic_table(), {
    if (!is.null(rv$row_wic_table())) {
      updateTabsetPanel(session, "TabPanelID", selected = "wic_insight")
      # Delay so that the basemap renders first; this prevents the map from crashing
      delay(300, updateSelectInput(session, "system_id_edit", selected = rv$wic_table_filter()$system_id[rv$row_wic_table()]))
    }
  })
  
  # Only allow a row selection from one table at a time
  observeEvent(rv$row_sys_stat_table(), {
    if (!is.null(rv$row_sys_stat_table())) {
      updateReactable("wo_stat_table", selected = NA)
      reset("check_woid")
      reset("workorder_edit")
      updateSelectInput(session, "edit_status", selected = rv$sys_stat()$status[rv$row_sys_stat_table()])
      updateTextAreaInput(session, "system_note", value = rv$sys_stat()$notes[rv$row_sys_stat_table()])
    }
  })
  
  observeEvent(rv$row_wo_stat_table(), {
    if (!is.null(rv$row_wo_stat_table())) {
      updateReactable("sys_stat_table", selected = NA)
      reset("edit_status")
      reset("system_note")
      updateSelectInput(session, "check_woid", selected = rv$wo_stat()$wo_status[rv$row_wo_stat_table()])
      updateSelectInput(session, "workorder_edit", selected = rv$wo_stat()$workorder_id[rv$row_wo_stat_table()])
    }
  })
  
  ## 2.7 WIC Investigation server side ----
  output$sys_stat_table_name <- renderText(paste("Status & Notes for System: ", input$system_id_edit))
  output$active_deployment_table_name <- renderText(paste("Active Deployments for System: ", input$system_id_edit))
  output$wo_stat_table_name <- renderText(paste("WIC Details for System: ", input$system_id_edit))
  
  ### 2.7.1 Mapping ----
  output$map <- renderLeaflet(build_basemap())
  
  # Zoom to and highlight the selected system (and selected WIC, if any)
  update_map_selection <- function() {
    label_style <- labelOptions(style = list("font-weight" = "bold", "font-size" = "14px"))
    
    # Bounds of the selected system polygon
    selected_system_geom <- wic_smp_geom %>%
      filter(system_id == input$system_id_edit)
    
    bounds <- st_bbox(selected_system_geom)
    center_lat <- (unname(bounds["ymin"]) + unname(bounds["ymax"])) / 2
    center_lng <- (unname(bounds["xmin"]) + unname(bounds["xmax"])) / 2
    
    # Selected WIC geometry to highlight
    selected_wic_geom <- wic_property_geom %>%
      filter(address == ifelse(!is.null(rv$row_wo_stat_table()), rv$wo_stat()[rv$row_wo_stat_table(), "wic_address"], "Ignore"))
    
    if (nrow(selected_system_geom) == 0) {
      leafletProxy("map") %>%
        clearGroup("selected_wic") %>%
        clearGroup("selected_system") %>%
        setView(lng = -75.1652, lat = 39.9526, zoom = 11)
    } else {
      proxy <- leafletProxy("map") %>%
        clearGroup("selected_wic") %>%
        clearGroup("selected_system") %>%
        addPolygons(
          data = selected_system_geom,
          fillColor = "black",
          color = "yellow",
          weight = 2,
          opacity = 1,
          fillOpacity = 0.5,
          label = paste("Selected System ID:", input$system_id_edit),
          labelOptions = label_style,
          group = "selected_system"
        )
      
      if (nrow(selected_wic_geom) > 0) {
        proxy <- proxy %>%
          addPolygons(
            data = selected_wic_geom,
            fillColor = "yellow",
            color = "#ff9900",
            weight = 2,
            opacity = 1,
            fillOpacity = 0.7,
            label = paste("Selected WIC Address:", selected_wic_geom$address),
            labelOptions = label_style,
            group = "selected_wic"
          )
      }
      
      proxy %>% setView(lng = center_lng, lat = center_lat, zoom = 19)
    }
  }
  
  observeEvent(list(input$system_id_edit, rv$row_wo_stat_table()), {
    update_map_selection()
  })
  
  # Map click selects the system
  observeEvent(input$map_shape_click, {
    click <- input$map_shape_click
    if (!is.null(click)) {
      system_id_clicked <- click$id
      updateSelectInput(session, "system_id_edit", selected = system_id_clicked)
    }
  })
  
  ### 2.7.2 System and work order status tables ----
  # Days from rain calculations
  rv$sys_rains <- reactive(gauge_sys %>%
                             inner_join(gauge_event, by = "gage_uid") %>%
                             filter(system_id == input$system_id_edit) %>%
                             select(event_startdate) %>%
                             arrange(desc(event_startdate)))
  
  # sys_stat table (filtered)
  rv$sys_stat <- reactive(wic_sys %>%
                            filter(system_id == input$system_id_edit) %>%
                            left_join(rv$wic_system_status(), by = "system_id") %>%
                            left_join(gauge_sys, by = "system_id") %>%
                            left_join(systembdv, by = "system_id") %>%
                            left_join(lifecycle_status, by = "system_id") %>%
                            mutate(monitored = ifelse(system_id %in% deployments_list$system_id, "Yes", "No")) %>%
                            select(system_id, status, notes, monitored, gage_uid, sys_dataphase, cipit_status, lifecycle_status) %>%
                            distinct())
  
  output$sys_stat_table <- renderReactable(
    reactable(
      rv$sys_stat() %>%
        select(
          `System ID` = system_id, `Previously Monitored?` = monitored, `System Status` = status,
          `Data Phase` = sys_dataphase, `CIPIT Status` = cipit_status,
          `Lifecycle Status` = lifecycle_status, `Gauge Id` = gage_uid
        ),
      theme = darkly(),
      defaultPageSize = 1,
      fullWidth = TRUE,
      selection = "single",
      onClick = "select",
      selectionId = "sys_stat_selected",
      searchable = FALSE,
      columns = list(
        `Previously Monitored?` = colDef(width = 200)
      ),
      details = function(index) {
        sys_stat_nested_notes <- rv$wic_system_status()[rv$wic_system_status()$system_id == rv$sys_stat()$system_id[index], ] %>%
          select(`MARS Comments on the System:` = notes)
        htmltools::div(
          style = "padding: 1rem",
          reactable(sys_stat_nested_notes,
                    list(`MARS Comments on the System:` = colDef(html = TRUE, style = list(color = "#F5DEB3", fontWeight = "bold"))),
                    theme = darkly(),
                    outlined = TRUE
          )
        )
      }
    )
  )
  
  # Active deployments
  output$active_deployment_table <- renderReactable(
    reactable(
      active_deployments %>%
        dplyr::filter(system_id == input$system_id_edit) %>%
        select(`SMP ID` = smp_id, `Deployment Date` = deployment_dtime_cast, `Collection Date` = collection_dtime, `Location` = ow_suffix, Type = type, Term = term) %>%
        dplyr::distinct(),
      theme = darkly(),
      fullWidth = TRUE,
      searchable = FALSE
    )
  )
  
  # Builds the work order table for the selected system, including rain-event lookups
  build_wo_stat <- function(wic_data) {
    wo_tbl <- wic_data %>%
      filter(system_id == input$system_id_edit) %>%
      mutate(immediate_event = as.Date(NA)) %>%
      mutate(days_from_rain = as.numeric(NA)) %>%
      select(wic_system_uid, workorder_id, wic_address, date, phase, property_dist_ft, footprint_dist_ft, wo_status, immediate_event, days_from_rain) %>%
      distinct()
    # Determine the immediate preceding rain event
    if (nrow(wo_tbl) > 0) {
      for (i in 1:nrow(wo_tbl)) {
        wo_tbl[i, "immediate_event"] <- max(rv$sys_rains()$event_startdate[rv$sys_rains()$event_startdate < wo_tbl$date[i]], na.rm = TRUE)
      }
      wo_tbl <- wo_tbl %>%
        # If no gauge is assigned to a system, return NA for date of rain
        mutate(days_from_rain = data.table::fifelse((date - immediate_event) == Inf | (date - immediate_event) == -Inf, NA, date - immediate_event)) %>%
        mutate(immediate_event = data.table::fifelse(immediate_event == Inf | immediate_event == -Inf, NA, immediate_event))
    }
    return(wo_tbl)
  }
  
  # wo_stat table (filtered)
  rv$wo_stat <- reactive(build_wo_stat(wic_sys))
  
  output$wo_stat_table <- renderReactable(
    reactable(
      rv$wo_stat() %>%
        select(
          `WO ID` = workorder_id, `Address` = wic_address, `WIC Date` = date, Phase = phase,
          `Dist.Prop (ft)` = property_dist_ft, `Dist.Ftp (ft)` = footprint_dist_ft,
          `Rain Date` = immediate_event, `Days from` = days_from_rain, `WIC Status` = wo_status
        ),
      theme = darkly(),
      defaultPageSize = 10,
      fullWidth = TRUE,
      selection = "single",
      onClick = "select",
      selectionId = "wo_stat_selected",
      searchable = FALSE,
      columns = list(
        `WO ID` = colDef(width = 70),
        Address = colDef(width = 190),
        `WIC Date` = colDef(width = 100),
        `Dist.Prop (ft)` = colDef(width = 100, style = list(textAlign = "center")),
        `Dist.Ftp (ft)` = colDef(width = 100, style = list(textAlign = "center")),
        `Days from` = colDef(style = list(textAlign = "center")),
        Phase = colDef(width = 130),
        # Highlight only the WIC Status cell (not the whole row)
        `WIC Status` = colDef(width = 180, style = highlight_cell_style(wo_status_colors))
      ),
      details = function(index) {
        cw_wic_nested_notes <- wic_comments[wic_comments$workorder_id == rv$wo_stat()$workorder_id[index], ]
        # Highlight rain/storm/GSI keywords (case-insensitive, whole words)
        cw_wic_nested_notes$comment <- gsub("\\b(rain|rainfall|rainy|raining|rains|rained|storm|storms|storming|gsi|smp)\\b", "<span style='background-color: red; color: white;'>\\1</span>", cw_wic_nested_notes$comment, ignore.case = TRUE)
        cw_wic_nested_notes <- cw_wic_nested_notes %>%
          arrange(comment_id) %>%
          select(`Cityworks Comments on the Workorder:` = comment)
        htmltools::div(
          style = "padding: 1rem",
          reactable(cw_wic_nested_notes,
                    list(`Cityworks Comments on the Workorder:` = colDef(
                      html = TRUE,
                      style = list(color = "#F5DEB3", fontWeight = "bold"),
                      # No highlight on the nested table title (overrides the global .rt-th green)
                      headerStyle = list(backgroundColor = "transparent", color = "#F5DEB3")
                    )),
                    theme = darkly(),
                    outlined = TRUE
          )
        )
      }
    )
  )
  
  ### 2.7.3 Save/edit ----
  observeEvent(input$save_edit, {
    if (!is.null(rv$row_sys_stat_table())) {
      rv$sys_stat_uid <- reactive(wic_system_status_lookup %>%
                                    filter(status == input$edit_status) %>%
                                    select(wic_system_status_lookup_uid) %>%
                                    pull())
      
      rv$update_sys_status_q <- reactive(paste("Update fieldwork.tbl_wic_system_status SET notes = '", rv$input_note(), "', wic_system_status_lookup_uid = ", ifelse(length(rv$sys_stat_uid()) == 0, 4, rv$sys_stat_uid()), " where system_id = '", input$system_id_edit, "'", sep = ""))
      dbGetQuery(mars_con, rv$update_sys_status_q())
      
      # Refresh data and reset tables
      rv$wic_system_status <- reactive(dbGetQuery(mars_con, "SELECT * FROM fieldwork.tbl_wic_system_status
                                              INNER JOIN fieldwork.tbl_wic_system_status_lookup
                                              USING(wic_system_status_lookup_uid)"))
      
      reset("sys_stat_table")
      reset("wo_stat_table")
      reset("wic_table")
      reset("edit_status")
      reset("system_note")
    } else if (!is.null(rv$row_wo_stat_table())) {
      rv$wo_stat_uid <- reactive(wic_wo_status_lookup %>%
                                   filter(wo_status == input$check_woid) %>%
                                   select(wic_wo_status_lookup_uid) %>%
                                   pull())
      
      rv$update_wo_status_q <- reactive(paste("Update fieldwork.tbl_wic_system SET wic_wo_status_lookup_uid = ", ifelse(length(rv$wo_stat_uid()) == 0, 3, rv$wo_stat_uid()), " where wic_system_uid = ", rv$wo_stat()$wic_system_uid[rv$row_wo_stat_table()], sep = ""))
      dbGetQuery(mars_con, rv$update_wo_status_q())
      
      # Re-query WICs and rebuild the work order table so the new status is displayed
      wic_sys_refreshed <- dbGetQuery(mars_con, "SELECT *, data.fun_date_to_fiscal_quarter(date) as quarter FROM fieldwork.viw_wics_100ft_dev")
      rv$wo_stat <- reactive(build_wo_stat(wic_sys_refreshed))
      rv$wo_status_current(distinct(select(wic_sys_refreshed, wic_system_uid, wo_status)))
      
      reset("sys_stat_table")
      reset("wo_stat_table")
      reset("wic_table")
      reset("workorder_edit")
      reset("check_woid")
    }
  })
  
  ### 2.7.4 Clear button (tab 2) ----
  observeEvent(input$clear, {
    showModal(modalDialog(
      title = "Clear All Fields",
      "Are you sure you want to clear all fields on this tab?",
      modalButton("No"),
      actionButton("confirm_clear_pcs", "Yes")
    ))
  })
  
  observeEvent(input$confirm_clear_pcs, {
    reset("sys_stat_table")
    reset("wo_stat_table")
    reset("wic_table")
    reset("workorder_edit")
    reset("check_woid")
    reset("edit_status")
    reset("system_note")
    reset("system_id_edit")
    reset("map")
    updateReactable("wic_table", selected = NA)
    removeModal()
  })
  
  ### 2.7.5 Re-draw map ----
  observeEvent(input$redraw, {
    output$map <- renderLeaflet(build_basemap())
    update_map_selection()
  })
}

# Run the application
shinyApp(ui = ui, server = server)
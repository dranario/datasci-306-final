# ==============================================================================
# FINAL PROJECT STARTER SHINY APP (3-TAB TEMPLATE - app.R)
# ==============================================================================
# How to run this app:
#   0. Prerequisites: Make sure R (>= 4.1.0, recommended 4.4.x or 4.5.x) and
#      RStudio Desktop are installed on your computer first, along with the
#      required packages (run once inside the R Console):
#        install.packages(c("shiny", "shinydashboard", "tidyverse", "scales", "broom", "ggridges"))
#   1. Download the BLS CSVs into `data/` (run once in Terminal):
#        Rscript fetch_bls_data.R
#   2. Do NOT rename this file - leave it named `app.R` right next to the `data/`
#      folder so RStudio's green "Run App" button and `shiny::runApp()` find it.
#   3. Launch the app using either method:
#      (a) RStudio (easiest): Open `app.R` and click the green "Run App" button
#          at the top-right of the script editor.
#      (b) R Console (the `>` prompt - NOT bash/Terminal!):
#          - In RStudio: click the "Console" tab (bottom-left pane with the `>`
#            prompt), set your working directory (Session -> Set Working
#            Directory -> To Source File Location), then type:
#              shiny::runApp()
#          - From a system Terminal (macOS / Linux / Windows): first `cd` into
#            your project folder, type `R` and press Enter to open the
#            interactive R Console (`>`), then type:
#              shiny::runApp()
#            (Type `q()` to exit the R Console when finished. Do NOT type
#            `shiny::runApp()` directly into bash/Terminal.)
#      To stop the app, click the red Stop icon in RStudio (or press Ctrl+C).
#   4. Fill in your R code at each clearly marked `# TODO (STEP 1..7)` section.
#
# All responsive CSS (side-by-side KPI cards, smooth right-pane scrolling,
# mobile/narrow sidebar overlay, and auto-resizing plots) is ALREADY built in -
# you do NOT need to write any CSS! (You are welcome to customize the styling
# or design a different dashboard layout if you like, but it is not required.)
# ==============================================================================

library(shiny)
library(shinydashboard)
library(tidyverse)
library(lubridate)
library(scales)
library(broom)
library(ggridges)

# Shared colorblind-safe ggplot2 theme (feel free to customize)
theme_bls <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 1.5, margin = margin(b = 4)),
      plot.subtitle    = element_text(color = "#4a5568", size = base_size - 0.8, margin = margin(b = 8)),
      plot.caption     = element_text(color = "#718096", size = base_size - 2.5, hjust = 0, margin = margin(t = 8)),
      panel.grid.minor = element_blank(),
      strip.text       = element_text(face = "bold", size = base_size - 0.8),
      legend.position  = "top",
      plot.margin      = margin(10, 18, 10, 10)
    )
}

# Helper placeholder plot so the starter app runs cleanly before you add charts
placeholder_plot <- function(msg) {
  ggplot() +
    annotate("text", x = 0.5, y = 0.5, label = msg, size = 4.5, color = "#718096", fontface = "italic") +
    theme_void()
}

# Ready-to-use lookup table: 2-digit State FIPS -> postal abbreviation & U.S. Census Region
# Use with QCEW via: mutate(state_fips = str_sub(area_fips, 1, 2)) |> left_join(state_lookup, by = "state_fips")
state_lookup <- tibble(
  state_fips = c(
    "01","02","04","05","06","08","09","10","11","12","13","15","16","17","18",
    "19","20","21","22","23","24","25","26","27","28","29","30","31","32","33",
    "34","35","36","37","38","39","40","41","42","44","45","46","47","48","49",
    "50","51","53","54","55","56"
  ),
  state_abbr = c(
    "AL","AK","AZ","AR","CA","CO","CT","DE","DC","FL","GA","HI","ID","IL","IN",
    "IA","KS","KY","LA","ME","MD","MA","MI","MN","MS","MO","MT","NE","NV","NH",
    "NJ","NM","NY","NC","ND","OH","OK","OR","PA","RI","SC","SD","TN","TX","UT",
    "VT","VA","WA","WV","WI","WY"
  ),
  region = c(
    "South","West","West","South","West","West","Northeast","South","South","South","South","West","West","Midwest","Midwest",
    "Midwest","Midwest","South","South","Northeast","South","Northeast","Midwest","Midwest","South","Midwest","West","Midwest","West","Northeast",
    "Northeast","West","Northeast","South","Midwest","Midwest","South","West","Northeast","Northeast","South","Midwest","South","South","West",
    "Northeast","South","West","South","Midwest","West"
  )
)

# ==============================================================================
# TODO (STEP 1): LOAD & CLEAN YOUR BLS DATASETS (AT THE TOP OF app.R)
# ==============================================================================
# Put your data-loading, auditing, cleaning, and feature-engineering R code
# right here in the TOP section of app.R (above `ui <-` and `server <-`).
# No separate .Rmd or extra script is needed! Code up here runs ONCE when the
# app starts, and every object you create is automatically available inside
# `server()` below.
#
# Choose at least 2 BLS datasets from `data/` that match your Task 1 lens.
# IMPORTANT: Never call install.packages() or live BLS APIs inside app.R!
#
# 1a. Uncomment and load the CSVs you plan to use from `data/`:
# --- YOUR CODE HERE (STEP 1a: Load CSVs from data/) --------------------------
# qcew_raw <- read_csv(
#   "data/bls_qcew_county.csv",
#   col_types = cols(area_fips = col_character(), industry_code = col_character(), .default = col_guess()),
#   show_col_types = FALSE
# )
# ts_raw   <- read_csv("data/bls_timeseries.csv", show_col_types = FALSE)
# oews_nat <- read_csv(
#   "data/bls_oews_national.csv",
#   col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
#   show_col_types = FALSE
# )
# oews_msa <- read_csv(
#   "data/bls_oews_msa.csv",
#   col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
#   show_col_types = FALSE
# )


# --- END STEP 1a -------------------------------------------------------------

# 1b. TODO (Task 2): Write your data audit, cleaning, and feature-engineering code here!
#   - Audit missing values (e.g., 2025-10-01 time-series gaps, OEWS hourly/top-coded NAs)
#   - Filter non-county rows ending in 000/999 and territories (> "56") in QCEW
#   - Filter to ONE o_group level in OEWS (e.g., "detailed" or "major") because OEWS
#     stacks nested summary levels (total/major/minor/broad/detailed) in one table,
#     so summing without filtering o_group double-counts the same workers up to 5x!
#   - Guard against zero/non-positive values and apply employment floors where needed
#   - Engineer derived features for your chosen focus area (e.g., Real_Wage,
#     quits_to_layoffs, workers_per_estab, spread_ratio, pay_skew, Metro Pay Premium)
# --- YOUR CODE HERE (STEP 1b: Clean, Audit & Engineer Features) --------------
# QCEW cleaning lives in clean_data.R during development (Part 1).
# On Thursday, paste its contents here (minus library() and state_lookup).
source("clean_data.R")

# --- END STEP 1b -------------------------------------------------------------

filter_choices <- sort(unique(qcew_clean$industry))

# ==============================================================================
# PART 3: Task 3 weighted vs. unweighted summary (runs once at startup)
# ==============================================================================
# Official BLS national totals (US000, private ownership), saved from the
# BLS QCEW API in the Console, not called live from the app
us000 <- read_csv("data/us000_check.csv",
                  col_types = cols(industry_code = col_character()),
                  show_col_types = FALSE)

task3_summary <- qcew_clean |>
  group_by(industry, industry_code) |>
  summarise(
    counties          = n(),
    total_emp         = sum(annual_avg_emplvl),
    unweighted_median = median(annual_avg_wkly_wage),                            # typical county
    weighted_avg      = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)), # typical worker
    .groups = "drop"
  ) |>
  mutate(gap_pct = 100 * (weighted_avg / unweighted_median - 1)) |>
  left_join(us000, by = "industry_code") |>
  mutate(
    coverage_pct = 100 * total_emp / us000_emp,                # share of U.S. workers in our clean data
    vs_us000_pct = 100 * (weighted_avg / us000_wkly_wage - 1)  # how close our weighted avg is to BLS
  ) |>
  arrange(desc(gap_pct))

# Okabe-Ito colorblind-safe palette
okabe_ito <- c("#0072B2", "#009E73", "#CC79A7", "#E69F00",
               "#56B4E9", "#D55E00", "#F0E442", "#999999")

# ==============================================================================
# TODO (STEP 2): RUN YOUR STATISTICAL HYPOTHESIS TEST (Task 5A)
# ==============================================================================
# Run your Module 18 statistical hypothesis test here (t.test, aov, chisq.test,
# or cor.test). Note: Linear regression model building (lm()) goes LAST in
# STEP 7 at the bottom of server(), after your EDA charts!
#
# Pattern:
#   my_test <- aov(your_outcome ~ your_group, data = your_clean_df)  # or t.test / chisq.test / cor.test
#   my_test_summary <- broom::tidy(my_test)
# --- YOUR CODE HERE (STEP 2: Statistical Hypothesis Test) --------------------


# --- END STEP 2 --------------------------------------------------------------


# ==============================================================================
# 3. USER INTERFACE (UI) - 3-TAB LAYOUT WITH ALL CSS PRE-BUILT
# ==============================================================================
ui <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(title = "BLS Final Project", titleWidth = 260),
  
  dashboardSidebar(
    width = 260,
    div(class = "sidebar-section-label", "Navigation"),
    sidebarMenu(
      id = "tabs",
      menuItem("Overview & Data Audit",  tabName = "overview", icon = icon("info-circle")),
      menuItem("Data Story & Charts",    tabName = "charts",   icon = icon("chart-bar")),
      menuItem("Test, lm() & Predictor", tabName = "model",    icon = icon("calculator"))
    ),
    
    # --- Sidebar Filters for Tab 2 (Charts) ---
    # TODO (STEP 4A): Customize these inputs to match your chosen focus area & charts
    conditionalPanel(
      condition = "input.tabs == 'charts'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("sliders-h"), " Chart Filters"),
        selectInput("selected_industry", "Industry (Charts 4 & 5, KPI cards)", choices = filter_choices),
        sliderInput("min_emp", "Minimum County Employment", min = 0, max = 5000, value = 50, step = 50, ticks = FALSE)
      )
    ),
    
    # --- Sidebar Note for Tab 3 (Model) ---
    conditionalPanel(
      condition = "input.tabs == 'model'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("chart-line"), " Task 5 Model Summary"),
        p("After exploring the EDA charts, inspect your hypothesis test, fit lm() in STEP 7, review diagnostics, and test live predictions on this tab.",
          style = "font-size: 12px; color: #475569; margin-bottom: 0;")
      )
    ),
    
    div(
      class = "sidebar-footer-note",
      "Source: U.S. Bureau of Labor Statistics (BLS)."
    )
  ),
  
  dashboardBody(
    # --------------------------------------------------------------------------
    # PRE-BUILT RESPONSIVE CSS & JS (OPTIONAL TO EDIT)
    # You are welcome to customize or build a different dashboard layout,
    # but it is not required. Fixes: (1) Side-by-side equal-height KPI cards,
    # (2) Smooth scrolling when sidebar opens, (3) Overlay sidebar on narrow
    # screens so plots never clip, and (4) Auto-resize plots on sidebar toggle.
    # --------------------------------------------------------------------------
    tags$head(
      tags$style(HTML("
        /* Modern clean header & light pill-based sidebar navigation */
        .skin-blue .main-header .logo {
          background-color: #1e3a5f;
          font-weight: 700;
          letter-spacing: -0.01em;
          border-right: 1px solid rgba(255, 255, 255, 0.08);
        }
        .skin-blue .main-header .logo:hover { background-color: #172e4d; }
        .skin-blue .main-header .navbar {
          background-color: #1e3a5f;
          box-shadow: 0 1px 4px rgba(15, 23, 42, 0.12);
        }
        .skin-blue .main-header .navbar .sidebar-toggle:hover { background-color: #172e4d; }

        .skin-blue .main-sidebar,
        .skin-blue .left-side {
          background-color: #ffffff !important;
          border-right: 1px solid #e2e8f0;
          color: #334155;
        }
        .sidebar-section-label {
          padding: 16px 18px 6px 18px;
          font-size: 11px;
          font-weight: 700;
          letter-spacing: 0.08em;
          text-transform: uppercase;
          color: #94a3b8;
        }
        .skin-blue .sidebar-menu { padding: 0 10px; }
        .skin-blue .sidebar-menu > li { margin-bottom: 4px; }
        .skin-blue .sidebar-menu > li > a {
          color: #334155;
          font-size: 13.5px;
          font-weight: 500;
          border-left: none !important;
          border-radius: 8px;
          padding: 10px 12px;
          transition: background-color 0.15s ease, color 0.15s ease;
        }
        .skin-blue .sidebar-menu > li > a .fa,
        .skin-blue .sidebar-menu > li > a .fas,
        .skin-blue .sidebar-menu > li > a .far {
          width: 20px;
          color: #64748b;
          margin-right: 6px;
        }
        .skin-blue .sidebar-menu > li:hover > a {
          background-color: #f1f5f9 !important;
          color: #0f172a !important;
        }
        .skin-blue .sidebar-menu > li.active > a {
          background-color: #eff6ff !important;
          color: #1d4ed8 !important;
          font-weight: 600;
          box-shadow: inset 3px 0 0 #2563eb;
        }
        .skin-blue .sidebar-menu > li.active > a .fa,
        .skin-blue .sidebar-menu > li.active > a .fas,
        .skin-blue .sidebar-menu > li.active > a .far {
          color: #2563eb;
        }
        .sidebar-filter-card {
          background-color: #f8fafc;
          border: 1px solid #e2e8f0;
          border-radius: 10px;
          margin: 14px 12px 10px 12px;
          padding: 12px 12px 6px 12px;
          color: #1e293b;
        }
        .sidebar-card-title {
          font-size: 11.5px;
          font-weight: 700;
          text-transform: uppercase;
          letter-spacing: 0.06em;
          color: #475569;
          margin-bottom: 10px;
          padding-bottom: 6px;
          border-bottom: 1px solid #e2e8f0;
        }
        .sidebar-filter-card .shiny-input-container {
          padding: 0 !important;
          margin-bottom: 12px !important;
          width: 100% !important;
        }
        .sidebar-filter-card label,
        .sidebar-filter-card .control-label {
          color: #334155 !important;
          font-size: 12.5px;
          font-weight: 600;
        }
        .sidebar-filter-card .radio label,
        .sidebar-filter-card .checkbox label {
          font-weight: 400;
          color: #334155 !important;
        }
        .sidebar-footer-note {
          margin: 14px 14px 20px 14px;
          padding-top: 12px;
          border-top: 1px solid #e2e8f0;
          font-size: 11.5px;
          line-height: 1.45;
          color: #64748b;
        }

        .kpi-row {
          display: flex;
          flex-wrap: nowrap;
          gap: 14px;
          margin: 0 0 18px 0;
          align-items: stretch;
        }
        .kpi-row > div {
          flex: 1 1 0;
          min-width: 0;
          width: auto !important;
          float: none !important;
          padding: 0 !important;
          display: flex;
        }
        .kpi-row .shiny-html-output > div {
          width: 100% !important;
          float: none !important;
          padding: 0 !important;
        }
        .kpi-row .small-box {
          width: 100%;
          margin-bottom: 0 !important;
          display: flex;
          flex-direction: column;
          justify-content: space-between;
        }
        .kpi-row .small-box .inner { padding: 12px 14px; }
        .kpi-row .small-box h3 {
          font-size: clamp(18px, 2vw, 28px);
          margin: 0 0 6px 0;
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
        }
        .kpi-row .small-box p { font-size: 13px; margin: 0; line-height: 1.3; }
        @media (max-width: 680px) {
          .kpi-row { flex-wrap: wrap; }
          .kpi-row > div { flex: 1 1 46%; }
        }

        html, body {
          height: auto !important;
          min-height: 100%;
          overflow-y: auto !important;
          overflow-x: hidden;
        }
        .wrapper {
          height: auto !important;
          min-height: 100vh;
          overflow: visible !important;
        }
        .main-header { position: fixed; top: 0; left: 0; right: 0; z-index: 1050; }
        .main-sidebar {
          position: fixed !important;
          top: 0; bottom: 0;
          overflow-y: auto !important;
          z-index: 1040;
        }
        .content-wrapper, .right-side {
          padding-top: 50px;
          min-height: 100vh !important;
          height: auto !important;
          overflow-x: auto !important;
          overflow-y: visible !important;
          box-sizing: border-box;
        }
        @media (min-width: 768px) {
          .content-wrapper, .right-side { margin-left: 260px; }
          .sidebar-collapse .content-wrapper,
          .sidebar-collapse .right-side { margin-left: 0 !important; }
        }
        @media (max-width: 767px) {
          body.sidebar-open { overflow-y: auto !important; }
          .sidebar-open .content-wrapper,
          .sidebar-open .right-side {
            -webkit-transform: none !important;
            transform: none !important;
            margin-left: 0 !important;
          }
          .sidebar-open .main-sidebar { box-shadow: 4px 0 18px rgba(0, 0, 0, 0.35); }
          .content-wrapper, .right-side { padding-top: 100px; }
        }

        .box-body {
          overflow-x: auto;
          -webkit-overflow-scrolling: touch;
        }
        .shiny-plot-output {
          width: 100% !important;
          max-width: 100% !important;
          overflow-x: auto !important;
          -webkit-overflow-scrolling: touch;
        }
        .shiny-plot-output img {
          min-width: 480px;
          width: 100%;
          height: auto !important;
          display: block;
        }
      ")),
      tags$script(HTML("
        $(document).on('click', '.sidebar-toggle', function() {
          setTimeout(function() { $(window).trigger('resize'); }, 350);
        });
      "))
    ),
    
    tabItems(
      # =======================================================================
      # TAB 1: OVERVIEW & DATA AUDIT (Task 1 & Task 2)
      # TODO (STEP 3): Replace the title, lens, and research questions below
      # =======================================================================
      tabItem(
        tabName = "overview",
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("TODO: Your Project Title Here (BLS Labor Market Data Story)", style = "margin-top: 0; font-weight: 600;"),
            p("TODO: Briefly state your Task 1 Focus Area (e.g., Wages/Inflation/Turnover, Industry Spotlight, Geographic Divide, or Career Earnings) and which 2+ BLS datasets you are analyzing.",
              style = "color: #4a5568;"),
            tags$ol(
              tags$li("TODO: Research Question 1..."),
              tags$li("TODO: Research Question 2..."),
              tags$li("TODO: Research Question 3...")
            )
          )
        ),
        
        # Side-by-side KPI cards (always use width = NULL inside .kpi-row)
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_overview_1", width = NULL),
          valueBoxOutput("kpi_overview_2", width = NULL),
          valueBoxOutput("kpi_overview_3", width = NULL)
        ),
        
        fluidRow(
          box(
            title = "Data Cleaning & Audit Summary (Task 2)",
            status = "warning", solidHeader = TRUE, width = 12,
            p("All cleaning runs once at app startup. For the county data (QCEW 2024 annual averages), we removed
               industry totals, statewide and unknown-county rows, and U.S. territories, then kept only positive
               employment, establishment, and wage values. Extreme small-county outliers are flagged rather than
               deleted. Healthcare reports fewer counties than Retail because BLS hides data for counties with
               very few businesses to protect their privacy."),
            tableOutput("audit_table")
          )
        ),
        fluidRow(
          box(
            title = "Engineered Features Summary (Task 2)",
            status = "success", solidHeader = TRUE, width = 12,
            p("New columns we calculated from the raw BLS data:"),
            tableOutput("features_table")
          )
        )
      ),
      
      # =======================================================================
      # TAB 2: INTERACTIVE DATA STORY & CHARTS (Task 3 + Task 4: 6+ Chart Types)
      # TODO (STEP 4B): Wire your 6+ distinct ggplot2 charts & written insights
      # =======================================================================
      tabItem(
        tabName = "charts",
        # Task 3 Weighted vs. Unweighted KPIs
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_total_emp", width = NULL),
          valueBoxOutput("kpi_weighted_avg", width = NULL),
          valueBoxOutput("kpi_unweighted_med", width = NULL)
        ),
        
        # Chart 1 + Task 3 Summary Table (Part 3)
        fluidRow(
          box(
            title = "Chart 1: Typical County vs. Typical Worker (Violin + Boxplot + Weighted Average)",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_1", height = 360),
            p(tags$b("Insight: "), "Tech has by far the biggest gap: the typical county pays $1,238 a week, but the typical tech worker earns $3,394, which is 174% more. Tech jobs are packed into a small number of high-paying counties, so most counties look nothing like where most tech workers actually are. Retail (+24%) and Healthcare (+21%) exist in nearly every county, so the typical county and typical worker are much closer.",
              style = "margin-top: 8px; color: #4a5568;")
          )
        ),
        fluidRow(
          box(
            title = "Task 3 Summary: Typical County vs. Typical Worker, Checked Against BLS US000",
            status = "info", solidHeader = TRUE, width = 12,
            tableOutput("task3_table"),
            p(tags$b("BLS check: "), "Our employment-weighted averages land within about 1% of BLS's official national figures (US000): $3,394 vs. $3,355 for Tech, $799 vs. $809 for Retail, and $1,250 vs. $1,243 for Healthcare. They don't match exactly because BLS hides very small counties in the public county file (we cover 87% of U.S. tech workers, 95% of healthcare, and 99% of retail), while its national total still includes them.",
              style = "margin-top: 8px; color: #4a5568;")
          )
        ),
        
        # Charts 2 & 3 (Part 2: time series)
        fluidRow(
          box(
            title = "Chart 2: TODO (e.g., Indexed Line or Histogram + Density)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_2", height = 330),
            p(tags$b("Insight: "), "TODO: Write your plain-English insight for Chart 2.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 3: TODO (e.g., Calendar Heatmap or Faceted Small Multiples)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_3", height = 330),
            p(tags$b("Insight: "), "TODO: Write your plain-English insight for Chart 3.", style = "margin-top: 8px; color: #4a5568;")
          )
        ),
        
        # Charts 4 & 5 (Part 3: county data)
        fluidRow(
          box(
            title = "Chart 4: County Wage Distribution by Region (Ridgeline)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_4", height = 440),
            p(tags$b("Insight: "), "Shown for Healthcare (the default): Northeast counties have the highest median pay, at roughly $1,190 a week, while the Midwest and South sit lowest at about $950 to $975. The Midwest and South curves are also wider, meaning pay varies more from one county to the next. Switch the industry dropdown to compare other sectors.",
              style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 5: Typical County vs. Typical Worker by State (Dumbbell)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_5", height = 440),
            p(tags$b("Insight: "), "Shown for Healthcare: in all 15 states, the orange dot is to the right of the blue one, so the typical worker earns more than the typical county pays. Large-county hospitals employ most of the workforce and pay more. Massachusetts pays the most (about $1,400 a week for the typical worker), while Washington, Georgia, and North Carolina have the widest gaps, showing how concentrated their healthcare pay is.",
              style = "margin-top: 8px; color: #4a5568;")
          )
        ),
        
        # Chart 6 (Part 2: time series)
        fluidRow(
          box(
            title = "Chart 6: TODO (e.g., Choropleth Map, Treemap, or Beeswarm Plot)",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 340),
            p(tags$b("Insight: "), "TODO: Write your plain-English insight for Chart 6.", style = "margin-top: 8px; color: #4a5568;")
          )
        )
      ),
      
      # =======================================================================
      # TAB 3: HYPOTHESIS TEST, LINEAR MODEL (lm) & LIVE PREDICTOR (Task 5)
      # TODO (STEP 5): Update labels & prediction inputs to match your lm()
      # =======================================================================
      tabItem(
        tabName = "model",
        # Task 5A: Statistical Hypothesis Test
        fluidRow(
          box(
            title = "Task 5A: Statistical Hypothesis Test (t.test, aov, chisq.test, or cor.test)",
            status = "warning", solidHeader = TRUE, width = 12,
            p("TODO: State your H0 and H1 in plain English, show your test result, and explain what it means in everyday terms."),
            tableOutput("hypothesis_test_table")
          )
        ),
        
        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Linear Regression Model (lm) & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            p(tags$b("Question: "), "Can a county's number of businesses, its average workplace size, and its industry predict what workers there earn each week?",
              style = "color: #4a5568;"),
            p(tags$b("Model: "), "Target = county average weekly wage (QCEW 2024). Predictors = number of business locations, average workers per business, and industry
               (Healthcare is the baseline that Tech and Retail are compared against). We take the log of the wage, business count, and workplace size
               because all three are heavily right-skewed: a few huge counties sit far above the rest. On a log scale the relationships are close to straight lines
               (see the trend plot), which is what lm() assumes, and the slopes read as percent changes. Each row is one county-industry pair, and the model is fit once when the app starts.",
              style = "color: #4a5568;"),
            uiOutput("lm_equation")
          )
        ),
        
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_r2", width = NULL),
          valueBoxOutput("kpi_n", width = NULL),
          valueBoxOutput("kpi_fstat", width = NULL)
        ),
        
        # Live Prediction Inputs + Benchmark Plot
        fluidRow(
          box(
            title = "Enter Values for Live Prediction (predict())",
            status = "primary", solidHeader = TRUE, width = 4,
            selectInput("pred_industry", "Industry", choices = filter_choices),
            numericInput("pred_estabs", "Number of business locations in the county", value = 100, min = 1, max = 50000),
            sliderInput("pred_wpe", "Average workers per business", min = 1, max = 60, value = 10, step = 1, ticks = FALSE),
            p("Typical county: about 10 workers per business. The slider stops at 60 because very few real counties go higher, so predictions beyond that would be guesses.",
              style = "font-size: 12px; color: #64748b;")
          ),
          box(
            title = "Live Prediction & Benchmark Comparison",
            status = "primary", solidHeader = TRUE, width = 8,
            plotOutput("pred_plot", height = 290),
            tableOutput("pred_table")
          )
        ),
        
        # Coefficient Table + Trend & Residual Diagnostics
        fluidRow(
          box(
            title = "OLS Coefficient Table (broom::tidy)",
            status = "info", solidHeader = TRUE, width = 12,
            tableOutput("lm_coef_table")
          )
        ),
        
        fluidRow(
          box(
            title = "Linear Trend Plot (geom_smooth(method = 'lm'))",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_trend_plot", height = 330),
            p(tags$b("Insight: "), "All three lines slope upward: in every industry, counties with more businesses pay more. Tech's line is both the highest and the steepest, so tech pay climbs fastest as counties get bigger. Together, business count, workplace size, and industry explain about 65% of the differences in county wages (adjusted R² = 0.652). A county with 10% more businesses pays about 1% more per week, and Tech pays about 62% more than Healthcare in a county of the same size while Retail pays about 32% less.",
              style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 330),
            p(tags$b("Diagnostics & Limitations: "), "For most counties, the residuals scatter evenly around zero with similar spread, so a straight line on log scales fits well. At the high end (fitted values above about 7.2, roughly $1,300+ a week), the black trend curve bends upward: the model underpredicts the highest-paying counties, mostly large tech hubs. That's because it uses one shared slope for all industries, while the trend plot shows Tech's slope is steeper. A few outliers sit 1 to 2 log points from zero (pay 2.7 to 7 times different from the prediction), likely one large employer in a small county. The model also leaves out cost of living, education levels, and specific employers.",
              style = "margin-top: 8px; color: #4a5568;")
          )
        )
      )
    )
  )
)

# ==============================================================================
# TODO (STEP 6): FILL IN YOUR SERVER LOGIC (REACTIVES, CHARTS, TABLES, PREDICT)
# ==============================================================================
server <- function(input, output, session) {
  
  # --- TAB 1 OUTPUTS (Overview & Data Audit) ---------------------------------
  output$kpi_overview_1 <- renderValueBox({
    valueBox(comma(nrow(qcew_clean)), "Clean County-Industry Rows (QCEW 2024)",
             color = "light-blue", width = NULL)
  })
  output$kpi_overview_2 <- renderValueBox({
    valueBox(comma(n_distinct(qcew_clean$area_fips)), "U.S. Counties Covered",
             color = "teal", width = NULL)
  })
  output$kpi_overview_3 <- renderValueBox({
    valueBox(n_distinct(qcew_clean$industry), "Industries Compared",
             color = "purple", width = NULL)
  })
  
  output$audit_table <- renderTable({
    audit_qcew |>
      select(Dataset = dataset, Issue = issue, Action = action,
             `Rows Removed` = rows_removed)
  }, striped = TRUE, width = "100%", digits = 0)
  
  output$features_table <- renderTable({
    features_table |>
      select(Feature = feature, Dataset = dataset,
             Formula = formula, Meaning = meaning)
  }, striped = TRUE, width = "100%")
  
  # --- TAB 2 OUTPUTS (Interactive Explorer, Task 3 & 6+ Charts) --------------
  # Counties above the employment slider (all industries)
  filtered_data <- reactive({
    qcew_clean |> filter(annual_avg_emplvl >= input$min_emp)
  })
  
  # Same, but only the industry picked in the dropdown
  selected_data <- reactive({
    filtered_data() |> filter(industry == input$selected_industry)
  })
  
  output$kpi_total_emp <- renderValueBox({
    df <- selected_data()
    valueBox(comma(sum(df$annual_avg_emplvl)),
             paste0(input$selected_industry, " workers in ", comma(nrow(df)), " counties"),
             color = "light-blue", width = NULL)
  })
  output$kpi_weighted_avg <- renderValueBox({
    df <- selected_data()
    valueBox(dollar(sum(df$total_annual_wages) / (52 * sum(df$annual_avg_emplvl)), accuracy = 1),
             "Typical worker: weighted avg weekly wage",
             color = "teal", width = NULL)
  })
  output$kpi_unweighted_med <- renderValueBox({
    df <- selected_data()
    valueBox(dollar(median(df$annual_avg_wkly_wage), accuracy = 1),
             "Typical county: median weekly wage",
             color = "purple", width = NULL)
  })
  
  output$task3_table <- renderTable({
    task3_summary |>
      transmute(
        Industry                    = industry,
        Counties                    = comma(counties),
        `Typical County (median)`   = dollar(unweighted_median),
        `Typical Worker (weighted)` = dollar(weighted_avg, accuracy = 1),
        Gap                         = paste0("+", round(gap_pct), "%"),
        `BLS US000 Weekly Wage`     = dollar(us000_wkly_wage),
        `Workers Covered vs. US000` = paste0(round(coverage_pct, 1), "%")
      )
  }, striped = TRUE, width = "100%")
  
  # ---- Chart 1: Violin + boxplot + weighted-average marker (Part 3) ----
  output$chart_1 <- renderPlot({
    df <- filtered_data()
    validate(need(nrow(df) >= 10, "Too few counties. Lower the minimum employment slider."))
    
    wtd <- df |>
      group_by(industry) |>
      summarise(weighted_avg = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)),
                .groups = "drop")
    
    ggplot(df, aes(x = industry, y = annual_avg_wkly_wage)) +
      geom_violin(aes(fill = industry), alpha = 0.35, color = NA) +
      geom_boxplot(width = 0.12, outlier.shape = NA, fill = "white") +
      geom_point(data = wtd, aes(y = weighted_avg), shape = 23, size = 4,
                 fill = "#D55E00", color = "black") +
      scale_fill_manual(values = okabe_ito, guide = "none") +
      scale_y_log10(labels = label_dollar(accuracy = 1), breaks = c(250, 500, 1000, 2000, 4000, 8000)) +
      labs(
        title    = "Typical county vs. typical worker, by industry",
        subtitle = paste0("Box = county median | Orange diamond = employment-weighted average\n",
                          "Log scale | Counties with ", comma(input$min_emp), "+ workers"),
        x = NULL, y = "Average weekly wage (USD)",
        caption = "Source: U.S. Bureau of Labor Statistics, QCEW 2024 annual averages"
      ) +
      theme_bls()
  }, res = 96)
  
  # ---- Charts 2 & 3: Part 2 (time series) ----
  output$chart_2 <- renderPlot({ placeholder_plot("TODO: Add Chart 2 (e.g., Indexed Line or Histogram + Density)") }, res = 96)
  output$chart_3 <- renderPlot({ placeholder_plot("TODO: Add Chart 3 (e.g., Calendar Heatmap or Faceted Small Multiples)") }, res = 96)
  
  # ---- Chart 4: Ridgeline of county wages by region (Part 3) ----
  output$chart_4 <- renderPlot({
    df <- selected_data()
    validate(need(nrow(df) >= 20, "Too few counties. Lower the minimum employment slider."))
    
    ggplot(df, aes(x = annual_avg_wkly_wage,
                   y = fct_rev(factor(region, levels = c("Northeast", "Midwest", "South", "West"))),
                   fill = region)) +
      geom_density_ridges(alpha = 0.7, scale = 1.1, quantile_lines = TRUE, quantiles = 2) +
      scale_fill_manual(values = okabe_ito, guide = "none") +
      scale_x_continuous(labels = dollar) +
      coord_cartesian(xlim = c(NA, quantile(df$annual_avg_wkly_wage, 0.99))) +
      labs(
        title    = paste0(input$selected_industry, ": county wages by region"),
        subtitle = "Vertical line = regional median (top 1% of counties trimmed from view)",
        x = "Average weekly wage (USD)", y = NULL,
        caption = "Source: U.S. Bureau of Labor Statistics, QCEW 2024"
      ) +
      theme_bls()
  }, res = 96)
  
  # ---- Chart 5: Dumbbell, median vs. weighted avg in 15 largest states (Part 3) ----
  output$chart_5 <- renderPlot({
    df <- selected_data()
    validate(need(nrow(df) >= 20, "Too few counties. Lower the minimum employment slider."))
    
    state_gap <- df |>
      group_by(state_abbr) |>
      summarise(
        typical_county = median(annual_avg_wkly_wage),
        typical_worker = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)),
        emp            = sum(annual_avg_emplvl),
        .groups = "drop"
      ) |>
      slice_max(emp, n = 15) |>
      mutate(state_abbr = fct_reorder(state_abbr, typical_worker))
    
    ggplot(state_gap, aes(y = state_abbr)) +
      geom_segment(aes(x = typical_county, xend = typical_worker, yend = state_abbr),
                   color = "grey65", linewidth = 1.3) +
      geom_point(aes(x = typical_county, color = "Typical county (median)"), size = 3) +
      geom_point(aes(x = typical_worker, color = "Typical worker (weighted)"), size = 3) +
      scale_color_manual(values = c("Typical county (median)"   = "#0072B2",
                                    "Typical worker (weighted)" = "#D55E00"),
                         name = NULL) +
      scale_x_continuous(labels = dollar) +
      labs(
        title    = paste0(input$selected_industry, ": the gap inside each state"),
        subtitle = "15 states with the most workers in this industry",
        x = "Average weekly wage (USD)", y = NULL,
        caption = "Source: U.S. Bureau of Labor Statistics, QCEW 2024"
      ) +
      theme_bls()
  }, res = 96)
  
  # ---- Chart 6: Part 2 (time series) ----
  output$chart_6 <- renderPlot({ placeholder_plot("TODO: Add Chart 6 (e.g., Choropleth Map, Treemap, or Beeswarm Plot)") }, res = 96)
  
  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
  output$hypothesis_test_table <- renderTable({
    # TODO: Replace with your real t.test(), aov(), chisq.test(), or cor.test() results
    tibble(
      Test = "TODO: Your Module 18 Test",
      `H0 vs. H1` = "TODO: State H0 and H1 in plain English",
      `Statistic & p-value` = "TODO",
      `Plain-English Conclusion` = "TODO: Explain what the p-value means in everyday terms"
    )
  }, striped = TRUE, width = "100%")
  
  # ============================================================================
  # TODO (STEP 7 - LAST, AFTER EDA): MODEL BUILDING (lm()), DIAGNOSTICS & PREDICT
  # ============================================================================
  # Fit your linear regression model (lm()) right here OUTSIDE any reactive(),
  # so it runs once per session (after your EDA and hypothesis test) rather than
  # refitting on every slider change. Only put predict() inside a reactive().
  #
  # Pattern:
  #   my_lm        <- lm(your_y ~ your_x1 + your_x2, data = your_clean_df)
  #   my_lm_glance <- broom::glance(my_lm)
  #   my_lm_tidy   <- broom::tidy(my_lm)
  #   my_lm_aug    <- broom::augment(my_lm, data = your_clean_df)
  # --- YOUR CODE HERE (STEP 7: Fit lm() Model) --------------------------------
  # Part 5: fit ONCE per session (outside any reactive)
  # Target: log weekly wage. Predictors: log business count, log workplace size, industry.
  # log(estabs) + log(workers_per_estab) = log(employment), so together they capture
  # both "how big is the county's industry" and "how big are its workplaces".
  # No target leakage: wages are never used to build a predictor.
  wage_lm <- lm(log(annual_avg_wkly_wage) ~ log(annual_avg_estabs) + log(workers_per_estab) + industry,
                data = qcew_clean)
  
  lm_glance <- glance(wage_lm)
  lm_tidy   <- tidy(wage_lm)
  lm_aug    <- augment(wage_lm)
  
  # Plain-English meaning for each coefficient (numbers update automatically)
  lm_coef_display <- lm_tidy |>
    mutate(
      meaning = case_when(
        term == "(Intercept)" ~
          "Starting point of the line (Healthcare, 1 business, 1 worker). Not meaningful by itself.",
        term == "log(annual_avg_estabs)" ~
          paste0("Holding workplace size and industry fixed, a county with 10% more businesses pays about ",
                 sprintf("%+.1f%%", 100 * (1.1^estimate - 1)), " per week."),
        term == "log(workers_per_estab)" ~
          paste0("Holding business count and industry fixed, workplaces that are 10% bigger pay about ",
                 sprintf("%+.1f%%", 100 * (1.1^estimate - 1)), " per week."),
        str_starts(term, "industry") ~
          paste0("Compared with Healthcare in a county of the same size, ", str_remove(term, "^industry"),
                 " pays about ", sprintf("%+.0f%%", 100 * (exp(estimate) - 1)), " per week."),
        TRUE ~ ""
      ),
      term = case_when(
        term == "(Intercept)"            ~ "Intercept",
        term == "log(annual_avg_estabs)" ~ "log(business locations)",
        term == "log(workers_per_estab)" ~ "log(workers per business)",
        TRUE ~ str_replace(term, "^industry", "Industry: ")
      )
    )
  # --- END STEP 7 -------------------------------------------------------------
  
  # Fitted equation with real numbers
  output$lm_equation <- renderUI({
    b <- coef(wage_lm)
    tags$p(
      style = "font-family: monospace; background: #f1f5f9; padding: 10px 12px; border-radius: 6px; color: #1e293b;",
      sprintf("log(weekly wage) = %.3f %+.3f × log(businesses) %+.3f × log(workers per business) %+.3f × [Tech] %+.3f × [Retail]",
              b[["(Intercept)"]], b[["log(annual_avg_estabs)"]], b[["log(workers_per_estab)"]],
              b[["industryInformation Tech Media"]], b[["industryRetail Trade"]])
    )
  })
  
  output$kpi_r2 <- renderValueBox({
    valueBox(sprintf("%.3f", lm_glance$adj.r.squared),
             paste0("Adjusted R² (R² = ", sprintf("%.3f", lm_glance$r.squared), ")"),
             color = "light-blue", width = NULL)
  })
  output$kpi_n <- renderValueBox({
    valueBox(comma(nobs(wage_lm)), "Model sample size (county-industry rows)",
             color = "teal", width = NULL)
  })
  output$kpi_fstat <- renderValueBox({
    valueBox(comma(round(lm_glance$statistic)),
             paste0("F-statistic, p ", ifelse(lm_glance$p.value < 0.001, "< 0.001",
                                              paste0("= ", signif(lm_glance$p.value, 2)))),
             color = "green", width = NULL)
  })
  
  output$lm_coef_table <- renderTable({
    lm_coef_display |>
      transmute(
        Term                    = term,
        Estimate                = sprintf("%.3f", estimate),
        `Std. Error`            = sprintf("%.3f", std.error),
        `t-statistic`           = sprintf("%.1f", statistic),
        `p-value`               = ifelse(p.value < 0.001, "< 0.001", sprintf("%.3f", p.value)),
        `Plain-English Meaning` = meaning
      )
  }, striped = TRUE, width = "100%")
  
  # Live prediction (only predict() is reactive, not lm())
  pred_ci <- reactive({
    req(input$pred_estabs, input$pred_estabs >= 1)
    new_county <- tibble(
      annual_avg_estabs = input$pred_estabs,
      workers_per_estab = input$pred_wpe,
      industry          = input$pred_industry
    )
    # Model is on the log scale, so exp() converts back to dollars
    exp(predict(wage_lm, newdata = new_county, interval = "confidence"))
  })
  
  output$pred_table <- renderTable({
    p     <- pred_ci()
    bench <- task3_summary |> filter(industry == input$pred_industry)
    tibble(
      Metric = c("Predicted weekly wage",
                 "95% confidence interval",
                 "Implied annual pay (× 52 weeks)",
                 "Benchmark: typical county in this industry (median)",
                 "Prediction vs. benchmark"),
      Value  = c(dollar(p[, "fit"], accuracy = 1),
                 paste0(dollar(p[, "lwr"], accuracy = 1), " to ", dollar(p[, "upr"], accuracy = 1)),
                 dollar(52 * p[, "fit"], accuracy = 1),
                 dollar(bench$unweighted_median, accuracy = 1),
                 sprintf("%+.0f%%", 100 * (p[, "fit"] / bench$unweighted_median - 1)))
    )
  }, striped = TRUE, width = "100%")
  
  output$pred_plot <- renderPlot({
    p   <- pred_ci()
    df  <- qcew_clean |> filter(industry == input$pred_industry)
    med <- median(df$annual_avg_wkly_wage)
    
    ggplot(df, aes(x = annual_avg_wkly_wage)) +
      annotate("rect", xmin = p[, "lwr"], xmax = p[, "upr"], ymin = -Inf, ymax = Inf,
               fill = "#D55E00", alpha = 0.2) +
      geom_density(fill = "#0072B2", alpha = 0.25, color = "#0072B2") +
      geom_vline(xintercept = med, linetype = "dashed", color = "grey30") +
      geom_vline(xintercept = p[, "fit"], color = "#D55E00", linewidth = 1.2) +
      scale_x_log10(labels = label_dollar(accuracy = 1)) +
      labs(
        title    = paste0("Your county vs. all ", input$pred_industry, " counties"),
        subtitle = "Orange line = prediction (shaded = 95% CI) | Dashed line = typical county",
        x = "Average weekly wage (USD, log scale)", y = "Density (how common)",
        caption = "Source: U.S. Bureau of Labor Statistics, QCEW 2024"
      ) +
      theme_bls()
  }, res = 96)
  
  output$lm_trend_plot <- renderPlot({
    ggplot(qcew_clean, aes(x = annual_avg_estabs, y = annual_avg_wkly_wage, color = industry)) +
      geom_point(alpha = 0.15, size = 0.8) +
      geom_smooth(method = "lm", formula = y ~ x, se = TRUE, linewidth = 1.1) +
      scale_x_log10(labels = label_comma()) +
      scale_y_log10(labels = label_dollar(accuracy = 1)) +
      scale_color_manual(values = okabe_ito, name = NULL) +
      guides(color = guide_legend(nrow = 2, override.aes = list(alpha = 1, size = 2))) +
      labs(
        title    = "Weekly wage vs. number of businesses",
        subtitle = "Each dot = one county-industry pair | Lines = linear fit (log scales)",
        x = "Business locations in county (log scale)", y = "Average weekly wage (log scale)",
        caption = "Source: U.S. Bureau of Labor Statistics, QCEW 2024"
      ) +
      theme_bls()
  }, res = 96)
  
  output$lm_resid_plot <- renderPlot({
    ggplot(lm_aug, aes(x = .fitted, y = .resid)) +
      geom_point(alpha = 0.2, size = 0.8, color = "#0072B2") +
      geom_hline(yintercept = 0, color = "#D55E00", linewidth = 1) +
      geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = "black", linewidth = 0.8) +
      labs(
        title    = "Residuals vs. fitted values",
        subtitle = "Good fit = points scattered evenly around the orange zero line",
        x = "Fitted value (log weekly wage)", y = "Residual (actual minus fitted, log)",
        caption = "Source: U.S. Bureau of Labor Statistics, QCEW 2024"
      ) +
      theme_bls()
  }, res = 96)
}

# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)
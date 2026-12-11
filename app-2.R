# ==============================================================================
# FINAL PROJECT STARTER SHINY APP (3-TAB TEMPLATE - app.R)
# ==============================================================================
# How to run this app:
#   0. Prerequisites: Make sure R (>= 4.1.0, recommended 4.4.x or 4.5.x) and
#      RStudio Desktop are installed on your computer first, along with the
#      required packages (run once inside the R Console):
#        install.packages(c("shiny", "shinydashboard", "tidyverse", "scales", "broom"))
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
library(usmap)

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
 qcew_raw <- read_csv(
   "data/bls_qcew_county.csv",
   col_types = cols(area_fips = col_character(), industry_code = col_character(), .default = col_guess()),
   show_col_types = FALSE
 )
# ts_raw   <- read_csv("data/bls_timeseries.csv", show_col_types = FALSE)
 oews_nat <- read_csv(
   "data/bls_oews_national.csv",
   col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
   show_col_types = FALSE
 )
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

 my_industries <- c("Manufacturing", "Transportation_Warehousing",
                    "Retail_Trade", "Healthcare_Social_Assistance")
 
 # ---- QCEW: filter step by step, keeping row counts for the audit table ----
 q0 <- qcew_raw |> filter(industry_label %in% my_industries)
 q1 <- q0 |> filter(!str_detect(area_fips, "(000|999)$"))      # unknown / statewide rows
 q2 <- q1 |> filter(str_sub(area_fips, 1, 2) <= "56")          # drop territories (PR 72, VI 78)
 q3 <- q2 |> filter(annual_avg_wkly_wage > 0,
                    annual_avg_emplvl   > 0,
                    annual_avg_estabs   > 0)                   # guard ratios and logs
 
 qcew_clean <- q3 |>
   mutate(
     state_fips        = str_sub(area_fips, 1, 2),
     industry_clean    = recode(industry_label,
                                Manufacturing                = "Manufacturing",
                                Transportation_Warehousing   = "Transportation & Warehousing",
                                Retail_Trade                 = "Retail Trade",
                                Healthcare_Social_Assistance = "Healthcare"),
     workers_per_estab = annual_avg_emplvl / annual_avg_estabs,
     log_wage          = log(annual_avg_wkly_wage),
     log_estabs        = log(annual_avg_estabs)
   ) |>
   left_join(state_lookup, by = "state_fips")
 
 counties_per_industry <- qcew_clean |> count(industry_clean, name = "n_counties")
 
 # ---- OEWS national: ONE o_group level, four occupation families, no NAs ----
 oews0 <- oews_nat |> filter(o_group == "detailed")
 oews_clean <- oews0 |>
   mutate(soc2 = str_sub(occ_code, 1, 2)) |>
   filter(soc2 %in% c("51", "53", "41", "29"),
          !is.na(a_pct10), !is.na(a_pct90), !is.na(a_median), !is.na(tot_emp)) |>
   mutate(
     occ_family   = recode(soc2, "51" = "Production",
                           "53" = "Transportation & Material Moving",
                           "41" = "Sales",
                           "29" = "Healthcare Practitioners"),
     spread_ratio = a_pct90 / a_pct10,
     gap_dollars  = a_pct90 - a_pct10
   )

# --- END STEP 1b -------------------------------------------------------------

# TODO: Replace with real dropdown choices from your cleaned dataset (e.g., sort(unique(qcew_clean$industry_clean)))
 filter_choices <- sort(unique(qcew_clean$industry_clean))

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

 my_test         <- aov(log_wage ~ industry_clean, data = qcew_clean)
 my_test_summary <- broom::tidy(my_test)
 my_tukey        <- broom::tidy(TukeyHSD(my_test))
 my_welch        <- oneway.test(log_wage ~ industry_clean, data = qcew_clean)
 
 ss          <- summary(my_test)[[1]][["Sum Sq"]]
 eta_squared <- ss[1] / sum(ss)    # share of wage variation explained by industry
 

# --- END STEP 2 --------------------------------------------------------------

 us_total_check <- qcew_raw |>
   filter(industry_label == "Total_All_Industries",
          !str_detect(area_fips, "(000|999)$"),
          str_sub(area_fips, 1, 2) <= "56") |>
   summarise(our_emp = sum(annual_avg_emplvl), our_wage = sum(total_annual_wages)) |>
   mutate(bls_emp = 154990441, bls_wage = 11714940541109,
          emp_coverage_pct = 100 * our_emp / bls_emp,
          our_wkly = our_wage / (52 * our_emp),
          bls_wkly = bls_wage / (52 * bls_emp),
          wkly_diff_pct = 100 * (our_wkly / bls_wkly - 1))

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
        selectInput("selected_industry", "Category / Sector Filter", choices = filter_choices),
        sliderInput("min_emp", "Minimum County Employment", min = 0, max = 5000, value = 0, step = 50)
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
      # =======================================================================
      tabItem(
        tabName = "overview",
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Where Work Pays: An Industry Spotlight on County Wages and Occupations (BLS Data Story)", style = "margin-top: 0; font-weight: 600;"),
            p("Focus Area: Industry Spotlight. We examine and compare four industries: Manufacturing, Transportation and Warehousing, Retail Trade, and Healthcare through using two data sets from the Bureau of Labor Statistics (BLS). Our analysis draws on the annual Quarterly Census of Employment and Wages (QCEW) for county-level employment, average weekly wages, and establishment counts together with the May 2024 Occupational Employment and Wage Statistics (OEWS) for national occupational wage data.",
              style = "color: #4a5568;"),
            tags$ol(
              tags$li("Workers in which industries earn far more than the typical county would suggest through weighted average vs. unweighted county median, and what does this reveal about the concentration of each industry’s employment setting?"),
              tags$li("Between Manufacturing, Transportation & Warehousing, Retail Trade, and Healthcare, is there a significant difference between mean county weekly wages?"),
              tags$li("Which industries have the most unequal wages between counties, and are these distributions of wages bimodal or heavy-tailed instead of bell shaped?"),
              tags$li("How much of the variability in wages across counties can be explained by the industry, business count, and workplace size. In terms of the left over variation what does it speak to in terms of local factors such as cost of living?"),
              tags$li("Among the occupational groups associated with these industries: Production (51-), Transportation and Material Moving (53-), Sales (41-), and Healthcare Practitioners (29-), which have the largest disparity between annual wages in the 10th and 90th percentiles?")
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
            status = "warning", solidHeader = TRUE, width = 6,
            p("QCEW: we kept our four industries, dropped unknown-county rows (FIPS ending in 999) and territories (state FIPS above 56), and removed rows with zero or negative wages, employment, or establishments. Counties with suppressed data are not in the file, which is why Healthcare has fewer counties than Retail. The sidebar slider sets an adjustable minimum county size (the Task 3 comparison uses 0), and Chart 5 only shows states with at least 5 counties. OEWS: we kept only the 'detailed' o_group, because OEWS stacks nested levels and summing all rows would count workers about 5 times. We kept four SOC families and dropped rows with suppressed or top-coded NAs (mostly high-paid healthcare practitioners such as dentists and surgeons, so that family's pay ladder skews toward lower-paid jobs). The time series file is not used, so its 2025-10-01 gap does not apply."),
            tableOutput("audit_table")
          ),
          box(
            title = "Engineered Features Summary (Task 2)",
            status = "success", solidHeader = TRUE, width = 6,
            p("Derived features across all visuals:"),
            tableOutput("features_table")
          )
        )
      ),
      
      # =======================================================================
      # TAB 2: INTERACTIVE DATA STORY & CHARTS (Task 3 + Task 4: 6+ Chart Types)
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
        
        # Chart 1 + Task 3 Summary Table
        fluidRow(
          box(
            title = "Chart 1 (Task 3 - Weighted vs. Unweighted): Violin + Boxplot + Weighted Mean",
            status = "primary", solidHeader = TRUE, width = 7,
            plotOutput("chart_1", height = 340),
            p(tags$b("Insight: "), textOutput("insight_1", inline = TRUE), style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Task 3 Summary Table (Typical County vs. Typical Worker)",
            status = "info", solidHeader = TRUE, width = 5,
            tableOutput("task3_table"),
            h5("BLS US000 check (all industries, 2024)", style = "font-weight: 600; margin-top: 14px;"),
            tableOutput("us_total_table")
          )
        ),
        
        # Charts 2 & 3
        fluidRow(
          box(
            title = "Chart 2: Ridgeline - County Wage Distributions by Region (selected industry)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_2", height = 330),
            p(tags$b("Insight: "), textOutput("insight_2", inline = TRUE), style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 3: Dumbbell - Entry-Level vs. Senior Pay in the Matching Occupation Family",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_3", height = 330),
            p(tags$b("Insight: "), textOutput("insight_3", inline = TRUE), style = "margin-top: 8px; color: #4a5568;")
          )
        ),
        
        # Charts 4 & 5
        fluidRow(
          box(
            title = "Chart 4: Scatter / Bubble - Workplace Size vs. Weekly Wage (selected industry)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_4", height = 330),
            p(tags$b("Insight: "), textOutput("insight_4", inline = TRUE), style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 5: Bar Chart - States with the Biggest Typical-Worker vs. Typical-County Gap",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_5", height = 330),
            p(tags$b("Insight: "), textOutput("insight_5", inline = TRUE), style = "margin-top: 8px; color: #4a5568;")
          )
        ),
        
        # Chart 6
        fluidRow(
          box(
            title = "Chart 6: Choropleth Map - Average Weekly Wage by County (selected industry)",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 340),
            p(tags$b("Insight: "), textOutput("insight_6", inline = TRUE), style = "margin-top: 8px; color: #4a5568;")
          )
        )
      ),
      
      # =======================================================================
      # TAB 3: HYPOTHESIS TEST, LINEAR MODEL (lm) & LIVE PREDICTOR (Task 5)
      # =======================================================================
      tabItem(
        tabName = "model",
        # Task 5A: Statistical Hypothesis Test
        fluidRow(
          box(
            title = "Task 5A: One-Way ANOVA - Do Mean County Weekly Wages Differ by Industry?",
            status = "warning", solidHeader = TRUE, width = 12,
            p(tags$b("H0: "), "Mean log county weekly wages are equal across Manufacturing, Transportation & Warehousing, Retail Trade, and Healthcare."),
            p(tags$b("H1: "), "At least one industry's mean log weekly wage differs from the others."),
            tableOutput("hypothesis_test_table"),
            p(tags$b("Limitations: "), "Since counties can appear in more than one industry, the observations are not completely independent. Because of this, we use Welch's ANOVA, which allows for unequal variances, to check for reliability. The raw county wages are also right-skewed, so we use the log of the wages to account for this.",
              style = "margin-top: 8px; color: #4a5568;")
          )
        ),
        
        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Linear Regression Model (lm) & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            uiOutput("lm_rationale")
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
            selectInput("pred_industry", "Category / Sector", choices = filter_choices),
            numericInput("pred_estabs", "Number of Establishments", value = 200, min = 1, max = 50000),
            sliderInput("pred_wpe", "Workers per Establishment", min = 2, max = 250, value = 25)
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
            p(tags$b("Insight: "), textOutput("insight_trend", inline = TRUE), style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 330),
            p(tags$b("Diagnostics & Limitations: "), textOutput("insight_resid", inline = TRUE), style = "margin-top: 8px; color: #4a5568;")
          )
        )
      )
    )
  )
)
 
 # ==============================================================================
 # SERVER LOGIC (REACTIVES, CHARTS, TABLES, PREDICT)
 # ==============================================================================
 server <- function(input, output, session) {
   
   # --- Small helpers used throughout the server --------------------------------
   skew_fn <- function(x) mean((x - mean(x))^3) / sd(x)^3
   occ_family_for <- function(ind) {
     switch(ind,
            "Manufacturing"                = "Production",
            "Transportation & Warehousing" = "Transportation & Material Moving",
            "Retail Trade"                 = "Sales",
            "Healthcare"                   = "Healthcare Practitioners")
   }
   
   # --- TAB 1 OUTPUTS (Overview & Data Audit) ---------------------------------
   output$kpi_overview_1 <- renderValueBox({
     valueBox(comma(nrow(qcew_clean)), "QCEW Clean County-Industry Rows", color = "light-blue", width = NULL)
   })
   output$kpi_overview_2 <- renderValueBox({
     valueBox(comma(nrow(oews_clean)), "OEWS Clean Detailed Occupations", color = "teal", width = NULL)
   })
   output$kpi_overview_3 <- renderValueBox({
     valueBox(comma(n_distinct(qcew_clean$area_fips)), "Distinct Counties (4 Industries)", color = "purple", width = NULL)
   })
   
   output$audit_table <- renderTable({
     n_fam <- sum(str_sub(oews0$occ_code, 1, 2) %in% c("51", "53", "41", "29"))
     n_hc  <- counties_per_industry$n_counties[counties_per_industry$industry_clean == "Healthcare"]
     n_rt  <- counties_per_industry$n_counties[counties_per_industry$industry_clean == "Retail Trade"]
     tibble(
       `Audit Check` = c(
         "QCEW rows for our 4 industries (start)",
         "Dropped: unknown/statewide rows (area_fips ends in 000/999)",
         "Dropped: territories (state FIPS > 56)",
         "Dropped: zero/negative wage, employment, or establishments",
         "QCEW clean rows",
         "Counties reported: Healthcare vs. Retail (suppression)",
         "OEWS national rows (all o_group levels)",
         "OEWS rows after keeping only o_group == 'detailed'",
         "OEWS rows in the 4 SOC families (51, 53, 41, 29)",
         "Dropped: NA (suppressed / top-coded) 10th pct, 90th pct, median, or employment",
         "OEWS clean rows"
       ),
       Result = c(
         comma(nrow(q0)),
         comma(nrow(q0) - nrow(q1)),
         comma(nrow(q1) - nrow(q2)),
         comma(nrow(q2) - nrow(q3)),
         comma(nrow(qcew_clean)),
         paste0(comma(n_hc), " vs. ", comma(n_rt)),
         comma(nrow(oews_nat)),
         comma(nrow(oews0)),
         comma(n_fam),
         comma(n_fam - nrow(oews_clean)),
         comma(nrow(oews_clean))
       )
     )
   }, striped = TRUE, width = "100%")
   
   output$features_table <- renderTable({
     tibble(
       Feature = c("workers_per_estab", "log_wage", "log_estabs", "industry_clean / region",
                   "Weighted average weekly wage", "Weighted-vs-unweighted gap (%)",
                   "spread_ratio", "gap_dollars"),
       Meaning = c(
         "Average workplace size: annual_avg_emplvl / annual_avg_estabs (workers per business location).",
         "Natural log of average weekly wage; used for ANOVA and lm() because raw wages are right-skewed.",
         "Natural log of annual average establishments; used in the lm() model.",
         "Readable industry label and U.S. Census region joined from the state lookup table.",
         "Typical-worker pay: total_annual_wages / (52 x total employment).",
         "100 x (weighted average / unweighted county median - 1): how concentrated high-paying jobs are.",
         "a_pct90 / a_pct10: how many times more the top 10% earn than the bottom 10% in an occupation.",
         "a_pct90 - a_pct10: dollar gap between senior and entry-level annual pay."
       )
     )
   }, striped = TRUE, width = "100%")
   
   # --- TAB 2 OUTPUTS (Interactive Explorer, Task 3 & 6+ Charts) --------------
   filtered_data <- reactive({
     qcew_clean |> filter(annual_avg_emplvl >= input$min_emp)
   })
   sel_data <- reactive({
     filtered_data() |> filter(industry_clean == input$selected_industry)
   })
   task3_df <- reactive({
     filtered_data() |>
       group_by(industry_clean) |>
       summarise(
         n   = n(),
         unw = median(annual_avg_wkly_wage),
         wtd = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)),
         .groups = "drop"
       ) |>
       mutate(gap = 100 * (wtd / unw - 1)) |>
       arrange(desc(gap))
   })
   occ_data <- reactive({
     oews_clean |>
       filter(occ_family == occ_family_for(input$selected_industry)) |>
       slice_max(tot_emp, n = 12, with_ties = FALSE)
   })
   
   output$kpi_total_emp <- renderValueBox({
     d <- sel_data(); req(nrow(d) > 0)
     valueBox(comma(sum(d$annual_avg_emplvl)), "Total Jobs in Selected Industry", color = "light-blue", width = NULL)
   })
   output$kpi_weighted_avg <- renderValueBox({
     d <- sel_data(); req(nrow(d) > 0)
     w <- sum(d$total_annual_wages) / (52 * sum(d$annual_avg_emplvl))
     valueBox(dollar(w, accuracy = 1), "Weighted Avg Weekly Wage (Typical Worker)", color = "teal", width = NULL)
   })
   output$kpi_unweighted_med <- renderValueBox({
     d <- sel_data(); req(nrow(d) > 0)
     valueBox(dollar(median(d$annual_avg_wkly_wage), accuracy = 1), "Unweighted County Median (Typical County)", color = "purple", width = NULL)
   })
   
   output$task3_table <- renderTable({
     task3_df() |>
       transmute(
         Industry = industry_clean,
         Counties = n,
         `Unweighted Median` = dollar(unw, accuracy = 1),
         `Weighted Average`  = dollar(wtd, accuracy = 1),
         `Gap (%)`           = sprintf("%+.1f%%", gap)
       )
   }, striped = TRUE, width = "100%")
   
   output$us_total_table <- renderTable({
     us_total_check |>
       transmute(`Jobs Covered` = sprintf("%.1f%%", emp_coverage_pct),
                 `Our Avg Weekly Wage` = dollar(our_wkly, accuracy = 1),
                 `BLS Avg Weekly Wage` = dollar(bls_wkly, accuracy = 1),
                 `Difference` = sprintf("%+.1f%%", wkly_diff_pct))
   }, striped = TRUE, width = "100%")
   
   # ---- Chart 1: Violin + boxplot + weighted mean (all four industries) -------
   output$chart_1 <- renderPlot({
     d <- filtered_data(); req(nrow(d) > 0)
     wtd <- d |>
       group_by(industry_clean) |>
       summarise(w = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)), .groups = "drop")
     ggplot(d, aes(x = industry_clean, y = annual_avg_wkly_wage)) +
       geom_violin(aes(fill = industry_clean), alpha = 0.45, color = NA, show.legend = FALSE) +
       geom_boxplot(width = 0.12, outlier.alpha = 0.25, outlier.size = 0.8) +
       geom_point(data = wtd, aes(y = w), shape = 23, size = 4, fill = "#d95f02", color = "black") +
       scale_y_log10(labels = dollar) +
       scale_x_discrete(labels = function(x) str_wrap(x, 14)) +
       scale_fill_viridis_d() +
       labs(
         title = "County Weekly Wages by Industry",
         subtitle = "Box = median county (typical county); orange diamond = employment-weighted average (typical worker)",
         x = NULL, y = "Average weekly wage (USD, log scale)",
         caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024 annual)"
       ) +
       theme_bls()
   }, res = 96)
   
   output$insight_1 <- renderText({
     t3 <- task3_df(); req(nrow(t3) > 1)
     hi <- t3[1, ]; lo <- t3[nrow(t3), ]
     sprintf("At the current employment filter, %s shows the biggest gap between the typical worker and the typical county: employment-weighted pay is %s per week versus a county median of %s (%+.0f%%). A positive gap means high-paying jobs are centered in a few large counties, so the average worker earns more money than the average county would indicate. %s has the smallest gap (%+.0f%%), so its jobs and pay are spread more evenly across counties. BLS check: the table beside this chart compares our county totals with the official BLS national total. Our data covers about 96%% of national jobs because suppressed counties and unknown-county rows are excluded.",
             hi$industry_clean, dollar(hi$wtd, accuracy = 1), dollar(hi$unw, accuracy = 1), hi$gap,
             lo$industry_clean, lo$gap)
   })
   
   # ---- Chart 2: Ridgeline by region for the selected industry ----------------
   output$chart_2 <- renderPlot({
     d <- sel_data(); req(nrow(d) > 5)
     ggplot(d, aes(x = annual_avg_wkly_wage,
                   y = reorder(region, annual_avg_wkly_wage, median),
                   fill = region)) +
       geom_density_ridges(alpha = 0.7, scale = 1.1, show.legend = FALSE) +
       scale_x_log10(labels = dollar) +
       scale_fill_viridis_d() +
       labs(
         title = paste0("County Wage Distributions by Region: ", input$selected_industry),
         subtitle = "Each ridge is one U.S. Census region; taller = more counties at that wage",
         x = "Average weekly wage (USD, log scale)", y = NULL,
         caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024 annual)"
       ) +
       theme_bls()
   }, res = 96)
   
   output$insight_2 <- renderText({
     d <- sel_data(); req(nrow(d) > 5)
     m <- d |>
       group_by(region) |>
       summarise(med = median(annual_avg_wkly_wage), .groups = "drop") |>
       arrange(desc(med))
     sk <- skew_fn(d$annual_avg_wkly_wage)
     shape <- if (sk > 1) "strongly right-skewed (heavy-tailed)" else if (sk > 0.5) "moderately right-skewed" else "fairly symmetric"
     sprintf("For %s, county wages are %s (skewness %.2f). The %s region has the highest median county wage (%s per week) and the %s region the lowest (%s). A long right tail means many very high-paying counties are high above the typical county, and two separate humps in a ridge would show two distinct groups of counties.",
             input$selected_industry, shape, sk,
             m$region[1], dollar(m$med[1], accuracy = 1),
             m$region[nrow(m)], dollar(m$med[nrow(m)], accuracy = 1))
   })
   
   # ---- Chart 3: Dumbbell, entry-level (p10) to senior (p90) annual pay -------
   output$chart_3 <- renderPlot({
     d <- occ_data(); req(nrow(d) > 0)
     d <- d |>
       mutate(occ_short = fct_reorder(str_trunc(occ_title, 38), a_pct90))
     ggplot(d, aes(y = occ_short)) +
       geom_segment(aes(x = a_pct10, xend = a_pct90, yend = occ_short), color = "grey60", linewidth = 1.2) +
       geom_point(aes(x = a_pct10, color = "10th percentile (entry-level)"), size = 3) +
       geom_point(aes(x = a_median, color = "Median"), shape = 18, size = 3.5) +
       geom_point(aes(x = a_pct90, color = "90th percentile (senior)"), size = 3) +
       scale_color_manual(values = c("10th percentile (entry-level)" = "#1b9e77",
                                     "Median" = "#7570b3",
                                     "90th percentile (senior)" = "#d95f02"),
                          name = NULL) +
       scale_x_continuous(labels = dollar) +
       labs(
         title = paste0("Pay Ladder: ", occ_family_for(input$selected_industry), " Occupations"),
         subtitle = "12 largest detailed occupations by national employment (family matched to the selected industry)",
         x = "Annual wage (USD)", y = NULL,
         caption = "Source: U.S. Bureau of Labor Statistics (OEWS, May 2024)"
       ) +
       theme_bls()
   }, res = 96)
   
   output$insight_3 <- renderText({
     d <- occ_data(); req(nrow(d) > 0)
     d <- d |> arrange(desc(spread_ratio))
     sprintf("For the %d largest %s occupations, %s has the widest pay ladder. The 90th percentile earns %.1f times the 10th percentile (%s vs. %s per year). %s is the narrowest at %.1fx. Wide gaps mean experience, skill, or location matters a ton for pay in that job, and narrow gaps mean pay is compressed independent of seniority. Occupations with suppressed or top-coded wages were removed before plotting.",
             nrow(d), occ_family_for(input$selected_industry),
             d$occ_title[1], d$spread_ratio[1], dollar(d$a_pct90[1], accuracy = 1), dollar(d$a_pct10[1], accuracy = 1),
             d$occ_title[nrow(d)], d$spread_ratio[nrow(d)])
   })
   
   # ---- Chart 4: Scatter / bubble, workplace size vs. wage --------------------
   output$chart_4 <- renderPlot({
     d <- sel_data(); req(nrow(d) > 5)
     ggplot(d, aes(x = workers_per_estab, y = annual_avg_wkly_wage)) +
       geom_point(aes(size = annual_avg_emplvl), alpha = 0.3, color = "#1b6ca8") +
       geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = "#d95f02") +
       scale_x_log10(labels = comma) +
       scale_y_log10(labels = dollar) +
       scale_size_continuous(range = c(0.5, 6), labels = comma, name = "County jobs") +
       labs(
         title = paste0("Workplace Size vs. Weekly Wage: ", input$selected_industry),
         subtitle = "Each bubble is one county; orange line is a linear fit on the log-log scale",
         x = "Workers per establishment (log scale)", y = "Average weekly wage (USD, log scale)",
         caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024 annual)"
       ) +
       theme_bls()
   }, res = 96)
   
   output$insight_4 <- renderText({
     d <- sel_data(); req(nrow(d) > 5)
     r <- cor(log(d$workers_per_estab), log(d$annual_avg_wkly_wage))
     rel <- if (r > 0.3) "tends to pay higher weekly wages" else if (r < -0.3) "tends to pay lower weekly wages" else "is only weakly related to weekly wages"
     sprintf("In %s, the correlation between workers per establishment and weekly wage (both in logs) is %.2f, so a county with larger workplaces %s. Large bubbles are high-employment counties, and correlation does not prove that bigger workplaces cause higher pay, because city size and industry mix are also different across counties.",
             input$selected_industry, r, rel)
   })
   
   # ---- Chart 5: Bar chart, states with biggest weighted-vs-unweighted gap ----
   state_gap <- reactive({
     sel_data() |>
       group_by(state_abbr) |>
       summarise(
         n   = n(),
         unw = median(annual_avg_wkly_wage),
         wtd = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)),
         .groups = "drop"
       ) |>
       filter(n >= 5) |>
       mutate(gap = 100 * (wtd / unw - 1)) |>
       slice_max(gap, n = 10, with_ties = FALSE)
   })
   
   output$chart_5 <- renderPlot({
     d <- state_gap(); req(nrow(d) > 0)
     ggplot(d, aes(x = reorder(state_abbr, gap), y = gap)) +
       geom_col(fill = "#1b6ca8") +
       geom_text(aes(label = sprintf("%+.0f%%", gap)), hjust = -0.1, size = 3.5) +
       coord_flip() +
       scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
       labs(
         title = paste0("Biggest Typical-Worker vs. Typical-County Gaps: ", input$selected_industry),
         subtitle = "Top 10 states with at least 5 counties; gap = weighted average vs. county median",
         x = NULL, y = "Gap (%)",
         caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024 annual)"
       ) +
       theme_bls()
   }, res = 96)
   
   output$insight_5 <- renderText({
     d <- state_gap(); req(nrow(d) > 0)
     sprintf("In %s, %s has the largest gap (%+.0f%%) between its employment-weighted wage and its typical county wage, followed by %s (%+.0f%%). A big gap inside a state means that the industry's jobs are close to one another in one or a few high-paying counties while most counties pay much less. Only states with at least 5 counties reporting this industry are shown, with the minimum-employment filter in the sidebar.",
             input$selected_industry, d$state_abbr[1], d$gap[1],
             if (nrow(d) > 1) d$state_abbr[2] else d$state_abbr[1],
             if (nrow(d) > 1) d$gap[2] else d$gap[1])
   })
   
   # ---- Chart 6: Choropleth map of county weekly wages ------------------------
   output$chart_6 <- renderPlot({
     d <- sel_data() |> transmute(fips = area_fips, wage = annual_avg_wkly_wage)
     req(nrow(d) > 0)
     cap <- quantile(d$wage, 0.98)
     plot_usmap(regions = "counties", data = d, values = "wage", color = "grey85") +
       scale_fill_viridis_c(name = "Avg weekly wage", labels = dollar,
                            limits = c(min(d$wage), cap), oob = squish, na.value = "grey92") +
       labs(
         title = paste0("Average Weekly Wage by County: ", input$selected_industry),
         subtitle = "Color scale capped at the 98th percentile so extreme counties do not wash out the map; grey = not reported",
         caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024 annual)"
       ) +
       theme(legend.position = "right")
   }, res = 96)
   
   output$insight_6 <- renderText({
     d <- sel_data(); req(nrow(d) >= 5)
     top <- d |> arrange(desc(annual_avg_wkly_wage)) |> head(5)
     sprintf("The five highest-paying %s counties (FIPS code, state) are %s. When switching industries, if the bright counties move from big metro hubs to rural plant, energy, or logistics counties, the geographic pattern of high pay flips between industries. Grey counties don't have a reported value because BLS suppresses small cells to protect confidentiality.",
             input$selected_industry,
             paste(sprintf("%s (%s)", top$area_fips, top$state_abbr), collapse = ", "))
   })
   
   # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
   output$hypothesis_test_table <- renderTable({
     p_txt <- if (my_test_summary$p.value[1] < 0.001) "< 0.001" else sprintf("= %.3f", my_test_summary$p.value[1])
     tibble(
       Test = "One-way ANOVA on log(weekly wage) by industry",
       `Groups & N` = sprintf("4 industries; N = %s county-industry observations", comma(nrow(qcew_clean))),
       `Statistic & p-value` = sprintf("F(%d, %d) = %s, p %s; eta-squared = %.2f; Welch F = %s",
                                       my_test_summary$df[1], my_test_summary$df[2],
                                       comma(round(my_test_summary$statistic[1])), p_txt, eta_squared,
                                       comma(round(unname(my_welch$statistic)))),
       Decision = "Reject H0 at alpha = 0.05",
       `Plain-English Conclusion` = sprintf("Average county wages differ significantly by industry, and the gap is large: industry alone explains about %.0f%% of the variation in county wages.", 100 * eta_squared)
     )
   }, striped = TRUE, width = "100%")
   
   # ============================================================================
   # STEP 7 (LAST, AFTER EDA): MODEL BUILDING (lm()), DIAGNOSTICS & PREDICT
   # ============================================================================
   # --- YOUR CODE HERE (STEP 7: Fit lm() Model) --------------------------------
   my_lm        <- lm(log_wage ~ log_estabs + workers_per_estab + industry_clean, data = qcew_clean)
   my_lm_glance <- broom::glance(my_lm)
   my_lm_tidy   <- broom::tidy(my_lm)
   my_lm_aug    <- broom::augment(my_lm, data = qcew_clean)
   # --- END STEP 7 -------------------------------------------------------------
   
   output$lm_rationale <- renderUI({
     b <- coef(my_lm)
     tagList(
       p(tags$b("Target and predictors: "), "The following model estimates the ln(average weekly county wage) from the ln(number of establishments), workers per establishment, and industry. We use lm(), since the output is continuous, the sample is large (thousands of county-industry rows), and we can avoid the strong right skew by taking the log of the wage.", style = "color: #4a5568;"),
       p(tags$b("Fitted equation: "),
         sprintf("ln(weekly wage) = %.3f %+.3f x ln(establishments) %+.4f x (workers per establishment) + industry adjustment (relative to Healthcare).",
                 b[["(Intercept)"]], b[["log_estabs"]], b[["workers_per_estab"]]),
         style = "color: #4a5568;"),
       p("Predictions are back-transformed with exp(), so they are in dollars per week and describe a typical (median-type) county rather than an average.", style = "color: #4a5568;")
     )
   })
   
   output$kpi_r2 <- renderValueBox({
     valueBox(sprintf("%.3f", my_lm_glance$adj.r.squared), "Adjusted R² (from broom::glance)", color = "light-blue", width = NULL)
   })
   output$kpi_n <- renderValueBox({
     valueBox(comma(nobs(my_lm)), "Model Sample Size (N)", color = "teal", width = NULL)
   })
   output$kpi_fstat <- renderValueBox({
     p_txt <- if (my_lm_glance$p.value < 0.001) "p < 0.001" else sprintf("p = %.3f", my_lm_glance$p.value)
     valueBox(sprintf("F = %s, %s", comma(round(my_lm_glance$statistic)), p_txt), "F-Statistic & p-value", color = "green", width = NULL)
   })
   
   output$lm_coef_table <- renderTable({
     my_lm_tidy |>
       mutate(
         Term = case_when(
           term == "(Intercept)"       ~ "Intercept",
           term == "log_estabs"        ~ "ln(Establishments)",
           term == "workers_per_estab" ~ "Workers per Establishment",
           TRUE                        ~ paste("Industry:", str_remove(term, "industry_clean"))
         ),
         Meaning = case_when(
           term == "(Intercept)" ~ "Baseline ln(weekly wage) for a Healthcare county with 1 establishment and 0 workers per establishment; not meaningful on its own.",
           term == "log_estabs" ~ sprintf("A 1%% increase in establishments is associated with about a %.2f%% change in weekly wage, holding workplace size and industry constant.", estimate),
           term == "workers_per_estab" ~ sprintf("Each additional worker per establishment is associated with about a %.2f%% change in weekly wage, holding establishments and industry constant.", 100 * (exp(estimate) - 1)),
           TRUE ~ sprintf("%s counties pay about %.1f%% %s than Healthcare counties, holding establishments and workplace size constant.",
                          str_remove(term, "industry_clean"), abs(100 * (exp(estimate) - 1)), ifelse(estimate >= 0, "more", "less"))
         )
       ) |>
       transmute(
         Term,
         Estimate = round(estimate, 4),
         `Std. Error` = round(std.error, 4),
         `t-statistic` = round(statistic, 2),
         `p-value` = ifelse(p.value < 0.001, "< 0.001", sprintf("%.3f", p.value)),
         `Plain-English Meaning` = Meaning
       )
   }, striped = TRUE, width = "100%")
   
   # predict() lives inside a reactive(); the model itself was fit once above
   pred_res <- reactive({
     req(input$pred_industry, !is.na(input$pred_estabs), input$pred_estabs >= 1, !is.na(input$pred_wpe))
     nd <- tibble(
       log_estabs        = log(input$pred_estabs),
       workers_per_estab = input$pred_wpe,
       industry_clean    = input$pred_industry
     )
     p <- predict(my_lm, newdata = nd, interval = "confidence", level = 0.95)
     list(fit = exp(p[1, "fit"]), lwr = exp(p[1, "lwr"]), upr = exp(p[1, "upr"]))
   })
   
   output$pred_table <- renderTable({
     pr  <- pred_res()
     med <- median(qcew_clean$annual_avg_wkly_wage[qcew_clean$industry_clean == input$pred_industry])
     pct <- 100 * (pr$fit / med - 1)
     tibble(
       Metric = c("Predicted Wage", "95% Confidence Interval", "Benchmark Comparison"),
       Value  = c(
         paste0(dollar(pr$fit, accuracy = 1), " per week"),
         paste0(dollar(pr$lwr, accuracy = 1), " to ", dollar(pr$upr, accuracy = 1), " per week"),
         sprintf("%.1f%% %s the %s county median of %s per week", abs(pct), ifelse(pct >= 0, "above", "below"),
                 input$pred_industry, dollar(med, accuracy = 1))
       )
     )
   }, striped = TRUE, width = "100%")
   
   output$pred_plot <- renderPlot({
     pr <- pred_res()
     d  <- qcew_clean |> filter(industry_clean == input$pred_industry)
     ggplot(d, aes(x = annual_avg_wkly_wage)) +
       geom_histogram(aes(y = after_stat(density)), bins = 40, fill = "grey75", color = "white") +
       annotate("rect", xmin = pr$lwr, xmax = pr$upr, ymin = -Inf, ymax = Inf, alpha = 0.25, fill = "#d95f02") +
       geom_vline(xintercept = pr$fit, color = "#d95f02", linewidth = 1.1) +
       scale_x_log10(labels = dollar) +
       labs(
         title = paste0("Predicted Wage vs. the ", input$pred_industry, " County Distribution"),
         subtitle = "Orange line = predicted weekly wage; shaded band = 95% confidence interval; bars = actual counties",
         x = "Average weekly wage (USD, log scale)", y = "Share of counties (density)",
         caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024 annual)"
       ) +
       theme_bls()
   }, res = 96)
   
   output$lm_trend_plot <- renderPlot({
     ggplot(qcew_clean, aes(x = annual_avg_estabs, y = annual_avg_wkly_wage, color = industry_clean)) +
       geom_point(alpha = 0.2, size = 1) +
       geom_smooth(method = "lm", formula = y ~ x, se = TRUE) +
       scale_x_log10(labels = comma) +
       scale_y_log10(labels = dollar) +
       scale_color_viridis_d(name = NULL) +
       labs(
         title = "Business Count vs. Weekly Wage by Industry",
         subtitle = "Points = counties; lines = linear fit on the log-log scale",
         x = "Annual average establishments (log scale)", y = "Average weekly wage (USD, log scale)",
         caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024 annual)"
       ) +
       theme_bls()
   }, res = 96)
   
   output$insight_trend <- renderText({
     slope <- coef(my_lm)[["log_estabs"]]
     sprintf("Accounting for workplace size and industry, a 1%% increase in the no. of establishments is associated with approx a %.2f%% change in weekly wage. The lines show that the level of pay is significantly different by industry, while the slope with business count is small within each industry. The model's adjusted R-squared is %.2f, so, industry, business count, and workplace size together explain that share of county pay variation. The rest points to local factors that this model doesn't include.",
             slope, my_lm_glance$adj.r.squared)
   })
   
   output$lm_resid_plot <- renderPlot({
     ggplot(my_lm_aug, aes(x = .fitted, y = .resid)) +
       geom_point(alpha = 0.25, color = "#1b6ca8") +
       geom_hline(yintercept = 0, color = "#d95f02", linewidth = 1) +
       geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = "black", linewidth = 0.8) +
       labs(
         title = "Residuals vs. Fitted Values",
         subtitle = "Points should scatter evenly around zero (orange line); black line = smoothed trend",
         x = "Fitted ln(weekly wage)", y = "Residual (ln dollars)",
         caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024 annual)"
       ) +
       theme_bls()
   }, res = 96)
   
   output$insight_resid <- renderText({
     n_out <- sum(abs(my_lm_aug$.std.resid) > 3)
     sprintf("Residuals center on the horizontal line at 0 with no strong curve, so a linear form is reasonable. The spread is somewhat uneven across fitted values, and %s of %s counties (%.1f%%) fall beyond +/-3 standard deviations, so a small group of counties is paid far above or below what the model expects. Limitations: counties appear in more than one industry, so rows are not fully independent, and the model omits cost of living, population, and hub effects.",
             comma(n_out), comma(nobs(my_lm)), 100 * n_out / nobs(my_lm))
   })
 }
 
 # ==============================================================================
 # 4. LAUNCH THE APP
 # ==============================================================================
 shinyApp(ui, server)
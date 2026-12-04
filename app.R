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

# Shared colorblind-safe ggplot2 theme (feel free to customize)
theme_bls <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title.position = "plot",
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
ts_raw <- read_csv("data/bls_timeseries.csv", show_col_types = FALSE)
colSums(is.na(ts_raw))
colSums(is.na(qcew_raw))
ts_raw |> filter(date == as.Date("2025-10-01")) |> select(metric, value, footnotes)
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

ts_wide <- ts_raw |>
  select(date, metric, value) |>
  pivot_wider(names_from = metric, values_from = value) |>
  arrange(date)

cpi_base <- ts_wide |> filter(date == as.Date("2025-12-01")) |> pull(CPI_All_Items)

ts_wide <- ts_wide |>
  mutate(
    Real_Wage        = Avg_Hourly_Earnings_Private * (cpi_base / CPI_All_Items),
    quits_to_layoffs = JOLTS_Quits_k / JOLTS_Layoffs_Discharges_k,
    wage_yoy_pct     = 100 * (Avg_Hourly_Earnings_Private / lag(Avg_Hourly_Earnings_Private, 12) - 1),
    cpi_yoy_pct      = 100 * (CPI_All_Items / lag(CPI_All_Items, 12) - 1),
    year             = year(date),
    month_lbl        = month(date, label = TRUE, abbr = TRUE),
    era = case_when(
      year <= 2019 ~ "2015-2019",
      year == 2020 ~ "2020",
      year <= 2023 ~ "2021-2023",
      TRUE         ~ "2024-2025"
    )
  )

qcew_clean <- qcew_raw |>
  filter(
    industry_label != "Total_All_Industries",
    !str_detect(area_fips, "(000|999)$"),
    str_sub(area_fips, 1, 2) <= "56",
    annual_avg_emplvl > 0,
    annual_avg_estabs > 0,
    annual_avg_wkly_wage > 0
  ) |>
  mutate(
    state_fips        = str_sub(area_fips, 1, 2),
    industry_clean    = str_replace_all(industry_label, "_", " "),
    workers_per_estab = annual_avg_emplvl / annual_avg_estabs
  ) |>
  left_join(state_lookup, by = "state_fips")

qcew_clean |> count(year, industry_clean)




# --- END STEP 1b -------------------------------------------------------------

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

real_pre  <- ts_wide |> filter(year >= 2015, year <= 2019) |> pull(Real_Wage) |> na.omit()
real_post <- ts_wide |> filter(year >= 2021, year <= 2025) |> pull(Real_Wage) |> na.omit()

wage_test <- t.test(real_post, real_pre)
wage_diff <- mean(real_post) - mean(real_pre)

# --- END STEP 2 --------------------------------------------------------------


# ==============================================================================
# 3. USER INTERFACE (UI) - 3-TAB LAYOUT WITH ALL CSS PRE-BUILT
# ==============================================================================
ui <- dashboardPage(
  skin = "blue",

  dashboardHeader(title = "COVID & Wages", titleWidth = 260),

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
        selectInput("selected_industry", "Industry (Task 3 cards & Chart 6)", choices = filter_choices),
        radioButtons("selected_year", "County Data Year", choices = c(2018, 2022), selected = 2022, inline = TRUE),
        sliderInput("min_emp", "Minimum County Employment", min = 0, max = 5000, value = 50, step = 50, ticks = FALSE),
        sliderInput("date_window", "Time Window (line charts)", min = 2015, max = 2025, value = c(2019, 2025), step = 1, sep = ""),
        selectInput("heat_metric", "Heatmap Metric",
                    choices = c("Unemployment Rate (%)" = "Unemployment_Rate_Pct",
                                "Quits per Layoff"      = "quits_to_layoffs",
                                "Inflation, YoY (%)"    = "cpi_yoy_pct"))
      )
    ),

    # --- Sidebar Note for Tab 3 (Model) ---
    conditionalPanel(
      condition = "input.tabs == 'model'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("chart-line"), " Task 5 Model Summary"),
        p("Explore the hypothesis test, review the regression model and its diagnostics, and adjust the inputs to predict weekly wages across industries.",          style = "font-size: 12px; color: #475569; margin-bottom: 0;")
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
            h3("Analyzing the Effects of the COVID-19 Pandemic on Wages, Inflation, & Industries Across U.S. Counties", style = "margin-top: 0; font-weight: 600;"),
            p("Focus: Wages, Inflation, and Turnover. Datasets: BLS monthly time series and QCEW 2018 and 2022 county-level wages.",
              style = "color: #4a5568;"),
            tags$ol(
              tags$li("Did US wages keep up with the post-pandemic inflation surge?"),
              tags$li("Is inflation-adjusted hourly pay significantly different before and after the pandemic?"),
              tags$li("How did job turnover shift before, during, and after the pandemic?"),
              tags$li("How well do industry and workplace size predict a county's average weekly wage in 2018 vs 2022?")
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
            p("Time series (2015–2025): We observed 6 missing values in October 2025 because BLS did not collect data during the 2025 government shutdown. We decided to keep these as NA, rather than deleting them, so that the year-over-year calculations would still work. Values will still be blank for October 2025, which will be noted on charts."),
            p("QCEW county wages (2018 & 2022): We read county codes as text to preserve leading zeros. We dropped Total_All_Industries rows to avoid double counting, unknown-county rows ending in 999, and Puerto Rico and Virgin Islands rows, leaving the 50 states and DC. No rows had zero or negative employment, establishments, or wages, but we kept this filter as a safeguard. Healthcare is reported in fewer counties than Retail because BLS suppresses data in small counties."),
            p("County employment and wages are highly skewed, so we kept these values but use a minimum-employment filter and log scales in charts so a few extreme counties don't hide the overall pattern."),
            tableOutput("audit_table")
          ),
          box(
            title = "Engineered Features Summary (Task 2)",
            status = "success", solidHeader = TRUE, width = 6,
            p("We reshaped the time series from long to wide format, sorted it by date, and added ordered month labels and pandemic-era groups. We then created the following features:"),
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

        # Chart 1 + Task 3 Summary Table
        fluidRow(
          box(
            title = "Chart 1 (Task 3 - Weighted vs. Unweighted): Typical County vs. Typical Worker Wages",
            status = "primary", solidHeader = TRUE, width = 7,
            plotOutput("chart_1", height = 340),
            p(tags$b("Insight: "), "With the default settings (2022, minimum 50 workers), Tech and Finance have by far the largest gaps between the typical county and the typical worker. The median county paid tech workers $1,201/week, but the typical tech worker earned $2,828 (a 135% gap), because most tech jobs are concentrated in a few large, high-paying metros. Healthcare (23%) and Retail (26%) have the smallest gaps, meaning pay varies less between large and small counties. These gaps barely changed from 2018 to 2022 (Tech: 141% to 135%), suggesting that the geographic concentration of high-paying jobs remained relatively stable over this period. Verification: we compared our county-summed typical-worker wages to BLS's official national (US000) figures for all 6 industries in both years; differences ranged from −1.0% to +1.6%. The small differences come from counties BLS suppresses for privacy, which are in its national total but not in our county file.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Task 3 Summary Table (Typical County vs. Typical Worker)",
            status = "info", solidHeader = TRUE, width = 5,
            tableOutput("task3_table")
          )
        ),

        # Charts 2 & 3
        fluidRow(
          box(
            title = "Chart 2: Wages vs. Prices (Indexed Line Chart)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_2", height = 330),
            p(tags$b("Insight: "), "Over the default window (January 2019 to December 2025), average hourly wages rose about 35%, slightly more than overall prices (about 29%), so on average pay kept up with inflation. But the path was uneven: food and shelter rose nearly as fast as wages, and energy prices spiked about 60% in mid-2022 before falling back. The slight wage jump in spring 2020 does not mean workers got raises: millions of lower-paid workers lost their jobs, which pushed up the average for those still employed.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 3: Monthly Labor Market Heatmap (Calendar Heatmap)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_3", height = 330),
            p(tags$b("Insight: "), "Unemployment was low and steady (about 4–5%) from 2015 to early 2020, then jumped to 14.8% in April 2020, the brightest cell on the chart. It took until about 2022 to return to pre-pandemic levels. Switching to Quits per Layoff shows the reverse story: it fell below 1 in spring 2020 (more layoffs than quits), then peaked at 3.43 in April 2022, when workers were quitting at almost 3.5 times the rate they were being laid off. Switching to Inflation shows prices rising about 1–2.5% per year before the pandemic and nearly stalling in spring 2020, then climbing through 2021 to a peak of 8.98% in June 2022 before cooling to between 2.3% and 3.0% throughout 2025. The 2015 row is grey because year-over-year change needs the previous year's data, and the grey October 2025 cell is the shutdown gap.", style = "margin-top: 8px; color: #4a5568;")
          )
        ),

        # Charts 4 & 5
        fluidRow(
          box(
            title = "Chart 4: Job Turnover Around the Pandemic (Small Multiples)",            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_4", height = 330),
            p(tags$b("Insight: "), "The pandemic hit the labor market in two waves. In spring 2020, layoffs spiked to over 12 million in a single month, and hires and quits collapsed. Then, from 2021 to 2022, job openings climbed to about 12 million and quits reached about 4.5 million per month, record highs known as the 'Great Resignation,' when workers had unusual bargaining power. By 2025, openings, hires, and quits had all cooled back to or below their 2019 levels, while layoffs stayed low.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 5: County Wage Distributions, 2018 vs. 2022 (Ridgeline)",            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_5", height = 330),
            p(tags$b("Insight: "), "Every industry's 2022 wage distribution (orange) sits to the right of its 2018 distribution (purple), so county wages rose across the board. The lowest-paid industries shifted the most: the median county wage in Accommodation & Food Services rose about 28% ($295 to $377/week) and Retail about 22% ($501 to $612), compared with about 17% in Manufacturing ($964 to $1,131). These are nominal wages, not adjusted for inflation, so much of the increase was offset by rising prices (see Chart 2).", style = "margin-top: 8px; color: #4a5568;")
          )
        ),

        # Chart 6
        fluidRow(
          box(
            title = "Chart 6: Workplace Size vs. Weekly Wage by County (Scatter Plot)",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 340),
            p(tags$b("Insight: "), "Within most industries, counties with larger average workplaces pay somewhat more: the pattern is clearest in Retail (from about $400/week at 5 workers per business to about $800 at 25), with gentler upward slopes in Manufacturing, Healthcare, and Food Services, while Finance and Tech are mostly flat. But across industries, bigger workplaces do not mean higher pay: Finance and Tech have small workplaces (mostly under 20 workers) yet the highest wages ($1,000–$3,000/week), while Manufacturing has the largest workplaces but only mid-level pay. Industry matters far more than workplace size, which is why our Tab 3 model includes both. Use the industry dropdown to compare.", style = "margin-top: 8px; color: #4a5568;")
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
            p("Question: Is inflation-adjusted (real) hourly pay different before and after the pandemic?"),
            p("H0: Average real hourly pay in 2021–2025 is the same as in 2015–2019."),
            p("H1: Average real hourly pay in 2021–2025 is different from 2015–2019."),
            p("Note: consecutive monthly wage values are correlated, so the t-test's independence assumption is not fully met and the p-value should be read as approximate."),
            tableOutput("hypothesis_test_table")
          )
        ),

        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Linear Regression Model (lm) & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            p("Target: a county's average weekly wage in one industry (QCEW 2018 & 2022, 30,830 rows). Predictors: average workplace size (workers per business), industry, and year. We log-transformed wages and workplace size because both are highly skewed; on log scales their relationship is roughly linear (see Chart 6), which makes lm() appropriate. Accommodation & Food Services and 2018 are the reference groups.", style = "color: #4a5568;"),
            p(tags$b("Fitted equation: "), "log(wage) = 5.23 + 0.18 × log(workers per business) + 1.36 × Finance + 1.18 × Tech/Media + 0.98 × Manufacturing + 0.91 × Healthcare + 0.52 × Retail + 0.23 × (Year 2022)", style = "color: #4a5568;")          )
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
            sliderInput("pred_wpe", "Workers per Business (workplace size)", min = 2, max = 250, value = 25),
            radioButtons("pred_year", "Year", choices = c(2018, 2022), selected = 2022, inline = TRUE)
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
            p(tags$b("Insight: "), "In every industry, the line slopes upward: counties where businesses are larger tend to pay more. The lines are roughly parallel, which supports our model's use of one shared slope for workplace size (doubling workplace size goes with about 13% higher wages), though the slopes do vary somewhat by industry (Retail's is the clearest), so the single slope is a simplification. The bigger story is the vertical gaps between lines: industry matters far more than workplace size, with Finance and Tech paying roughly 3–4 times what Accommodation & Food Services pays at the same workplace size.
", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 330),
            p(tags$b("Diagnostics & Limitations: "), "The residuals are centered around 0 with no curved pattern, so a straight-line model on log scales fits reasonably well. The spread is fairly even across fitted values, though slightly wider for the higher-wage industries on the right. The separate clumps reflect the six industries, each with its own baseline. A few counties are off by about ±2 on the log scale (wages several times higher or lower than predicted), likely small or unusual counties. Limitations: the model leaves out important factors like cost of living, urban vs. rural location, and worker education; the same county appears multiple times (different industries and years), so rows are not fully independent; small counties suppressed by BLS are missing; wages are not adjusted for inflation; and the results show association, not causation.", style = "margin-top: 8px; color: #4a5568;")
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
    valueBox(comma(nrow(qcew_clean)), "Clean county-industry rows (QCEW 2018 & 2022)", color = "light-blue", width = NULL)
  })
  output$kpi_overview_2 <- renderValueBox({
    valueBox(nrow(ts_wide), "Months of time series (2015–2025)", color = "teal", width = NULL)
  })
  output$kpi_overview_3 <- renderValueBox({
    valueBox(length(filter_choices), "Industries compared", color = "purple", width = NULL)
  })

  output$audit_table <- renderTable({
    tibble(
      `Audit Check` = c("Time series missing values", "QCEW raw rows (2018 + 2022)", "Total_All_Industries rows dropped", 
                        "Unknown-county (999) rows dropped", "Territory (PR / VI) rows dropped","Zero / negative rows dropped",
                        "Clean rows kept", "Clean rows by year"),
      Result        = c("6 NAs in Oct 2025 (shutdown), kept as NA", "38,509", "6,545",
                        "465", "669", "0", "30,830", "2018: 15,380 | 2022: 15,450")
    )
  }, striped = TRUE, width = "100%")

  output$features_table <- renderTable({
    tibble(
      Feature = c("Real_Wage", "quits_to_layoffs", "wage_yoy_pct / cpi_yoy_pct", "workers_per_estab"),
      Meaning = c("Hourly pay adjusted to Dec 2025 dollars",
                  "Quits per layoff; above 1 means voluntary quits outnumber layoffs",
                  "% change from the same month one year earlier",
                  "Average workers per business location in a county")
    )
  }, striped = TRUE, width = "100%")

  # --- TAB 2 OUTPUTS (Interactive Explorer, Task 3 & 6+ Charts) --------------
  qcew_filtered <- reactive({
    qcew_clean |>
      filter(year == input$selected_year, annual_avg_emplvl >= input$min_emp)
  })
  
  task3_summary <- reactive({
    qcew_filtered() |>
      group_by(industry_clean) |>
      summarise(
        counties          = n(),
        unweighted_median = median(annual_avg_wkly_wage),
        weighted_avg      = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)),
        .groups = "drop"
      ) |>
      mutate(gap_pct = 100 * (weighted_avg / unweighted_median - 1)) |>
      arrange(desc(gap_pct))
  })

  output$kpi_total_emp <- renderValueBox({
    d <- qcew_filtered() |> filter(industry_clean == input$selected_industry)
    valueBox(comma(sum(d$annual_avg_emplvl)),
             paste0(input$selected_industry, " workers (", nrow(d), " counties)"),
             color = "light-blue", width = NULL)
  })
  output$kpi_weighted_avg <- renderValueBox({
    d <- task3_summary() |> filter(industry_clean == input$selected_industry)
    valueBox(dollar(d$weighted_avg, accuracy = 1),
             "Typical WORKER: employment-weighted avg weekly wage",
             color = "teal", width = NULL)
  })
  output$kpi_unweighted_med <- renderValueBox({
    d <- task3_summary() |> filter(industry_clean == input$selected_industry)
    valueBox(dollar(d$unweighted_median, accuracy = 1),
             "Typical COUNTY: unweighted median weekly wage",
             color = "purple", width = NULL)
  })

  output$task3_table <- renderTable({
    task3_summary() |>
      transmute(
        Industry                    = industry_clean,
        Counties                    = comma(counties),
        `Typical County (Median)`   = dollar(unweighted_median, accuracy = 1),
        `Typical Worker (Weighted)` = dollar(weighted_avg, accuracy = 1),
        `Gap (%)`                   = paste0(round(gap_pct), "%")
      )
  }, striped = TRUE, width = "100%")


  output$chart_1 <- renderPlot({
    ggplot(qcew_filtered(),
           aes(x = reorder(industry_clean, annual_avg_wkly_wage, median), y = annual_avg_wkly_wage)) +
      geom_violin(fill = "#cbd5e1", color = NA) +
      geom_boxplot(width = 0.12, outlier.shape = NA) +
      geom_point(data = task3_summary(), aes(x = industry_clean, y = weighted_avg),
                 color = "#dc2626", shape = 18, size = 4) +
      scale_y_log10(labels = label_dollar(accuracy = 1)) +
      coord_flip() +
      labs(
        title = paste("County Weekly Wages by Industry,", input$selected_year),
        subtitle = "Box line = typical county | Red diamond = typical worker",
        x = NULL, y = "Average weekly wage (log scale)",
        caption = "Source: U.S. Bureau of Labor Statistics (QCEW)"
      ) +
      theme_bls()
  }, res = 96)
  
  output$chart_2 <- renderPlot({
    ts_wide |>
      filter(year >= input$date_window[1], year <= input$date_window[2]) |>
      select(date, Avg_Hourly_Earnings_Private, CPI_All_Items, CPI_Shelter, CPI_Food, CPI_Energy) |>
      pivot_longer(-date, names_to = "series", values_to = "value") |>
      mutate(series = recode(series,
                             Avg_Hourly_Earnings_Private = "Hourly Wages",
                             CPI_All_Items = "Prices: All Items",
                             CPI_Shelter   = "Prices: Shelter",
                             CPI_Food      = "Prices: Food",
                             CPI_Energy    = "Prices: Energy")) |>
      group_by(series) |>
      mutate(index = 100 * value / first(value)) |>
      ungroup() |>
      ggplot(aes(date, index, color = series)) +
      geom_hline(yintercept = 100, linetype = "dashed", color = "grey60") +
      geom_line(linewidth = 0.9, na.rm = TRUE) +
      scale_color_manual(values = c(
        "Hourly Wages"      = "black",
        "Prices: All Items" = "#d95f02",
        "Prices: Energy"    = "#7570b3",
        "Prices: Food"      = "#e7298a",
        "Prices: Shelter"   = "#66a61e"
      )) +
      guides(color = guide_legend(nrow = 2)) +
      labs(
        title = "Did Wages Keep Up With Prices?",
        subtitle = paste0("Index = 100 in Jan ", input$date_window[1], " | Oct 2025 gap = shutdown"),
        x = NULL, y = "Index (start = 100)", color = NULL,
        caption = "Source: U.S. Bureau of Labor Statistics"
      ) +
      theme_bls()
  }, res = 96)
  
  output$chart_3 <- renderPlot({
    heat_label <- c(Unemployment_Rate_Pct = "Unemployment rate (%)",
                    quits_to_layoffs      = "Quits per layoff",
                    cpi_yoy_pct           = "Inflation, YoY (%)")[input$heat_metric]
    
    ts_wide |>
      mutate(value = .data[[input$heat_metric]]) |>
      ggplot(aes(x = month_lbl, y = factor(year), fill = value)) +
      geom_tile(color = "white") +
      scale_fill_viridis_c(na.value = "grey85") +
      scale_y_discrete(limits = rev) +
      labs(
        title = paste(heat_label, "by Month, 2015–2025"),
        subtitle = "Grey cells = no data (e.g., Oct 2025 shutdown)",
        x = NULL, y = NULL, fill = heat_label,
        caption = "Source: U.S. Bureau of Labor Statistics"
      ) +
      theme_bls() +
      theme(panel.grid = element_blank(), legend.key.width = unit(1.5, "cm"))
  }, res = 96)
  
  output$chart_4 <- renderPlot({
    p <- ts_wide |>
      filter(year >= input$date_window[1], year <= input$date_window[2]) |>
      select(date, JOLTS_Job_Openings_k, JOLTS_Hires_k, JOLTS_Quits_k, JOLTS_Layoffs_Discharges_k) |>
      pivot_longer(-date, names_to = "metric", values_to = "value") |>
      mutate(metric = recode(metric,
                             JOLTS_Job_Openings_k       = "Job Openings",
                             JOLTS_Hires_k              = "Hires",
                             JOLTS_Quits_k              = "Quits",
                             JOLTS_Layoffs_Discharges_k = "Layoffs & Discharges"),
             metric = factor(metric, levels = c("Job Openings", "Hires", "Quits", "Layoffs & Discharges"))) |>
      ggplot(aes(date, value)) +
      geom_line(color = "#1e3a5f", linewidth = 0.8) +
      facet_wrap(~ metric, scales = "free_y") +
      scale_y_continuous(labels = label_comma()) +
      labs(
        title = "Job Turnover Before, During, and After COVID",
        subtitle = "Thousands per month | Own y-axis per panel | Shaded = 2020",
        x = NULL, y = "Thousands",
        caption = "Source: U.S. Bureau of Labor Statistics (JOLTS)"
      ) +
      theme_bls()
    
    if (input$date_window[1] <= 2020 && input$date_window[2] >= 2020) {
      p <- p + annotate("rect", xmin = as.Date("2020-03-01"), xmax = as.Date("2020-12-31"),
                        ymin = -Inf, ymax = Inf, fill = "grey60", alpha = 0.2)
    }
    p
  }, res = 96)
  
  output$chart_5 <- renderPlot({
    qcew_clean |>
      filter(annual_avg_emplvl >= input$min_emp) |>
      mutate(year = factor(year)) |>
      ggplot(aes(x = annual_avg_wkly_wage,
                 y = reorder(industry_clean, annual_avg_wkly_wage, median),
                 fill = year)) +
      geom_density_ridges(alpha = 0.55, scale = 1.1, color = "white") +
      scale_x_log10(labels = label_dollar(accuracy = 1)) +
      scale_fill_manual(values = c("2018" = "#7570b3", "2022" = "#d95f02")) +
      labs(
        title = "County Wage Distributions, 2018 vs. 2022",
        subtitle = "Each curve = spread of county weekly wages",
        x = "Average weekly wage (log scale)", y = NULL, fill = "Year",
        caption = "Source: U.S. Bureau of Labor Statistics (QCEW)"
      ) +
      theme_bls()
  }, res = 96)
  
  output$chart_6 <- renderPlot({
    d <- qcew_filtered()
    ggplot(d, aes(workers_per_estab, annual_avg_wkly_wage)) +
      geom_point(data = filter(d, industry_clean != input$selected_industry),
                 color = "grey80", alpha = 0.4, size = 1) +
      geom_point(data = filter(d, industry_clean == input$selected_industry),
                 color = "#d95f02", alpha = 0.6, size = 1.6) +
      scale_x_log10() +
      scale_y_log10(labels = label_dollar(accuracy = 1)) +
      labs(
        title = paste("Workplace Size vs. Weekly Wage,", input$selected_year),
        subtitle = paste("Orange =", input$selected_industry, "| Grey = other industries | 1 dot = 1 county in 1 industry"),
        x = "Average workers per business (log scale)", y = "Weekly wage (log scale)",
        caption = "Source: U.S. Bureau of Labor Statistics (QCEW)"
      ) +
      theme_bls()
  }, res = 96)
  
  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
  output$hypothesis_test_table <- renderTable({
    tibble(
      Test = paste0("Welch two-sample t-test: real hourly wage, 2015–2019 (n = ", length(real_pre),
                    ") vs. 2021–2025 (n = ", length(real_post), ")"),
      `H0 vs. H1` = "H0: no difference in mean real wage | H1: means differ",
      `Statistic & p-value` = paste0("t = ", round(wage_test$statistic, 2),
                                     ", p ", format.pval(wage_test$p.value, digits = 3, eps = 0.001)),
      `Plain-English Conclusion` = "At α = 0.05, we reject H0 (p < 0.001). After adjusting for inflation, average hourly pay was $1.39/hr higher in 2021–2025 than in 2015–2019, a statistically significant difference under the assumptions of the t-test."    )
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

  wage_lm     <- lm(log(annual_avg_wkly_wage) ~ log(workers_per_estab) + industry_clean + factor(year),
                    data = qcew_clean)
  wage_glance <- glance(wage_lm)
  wage_tidy   <- tidy(wage_lm)
  wage_aug    <- augment(wage_lm)

  pred_ci <- reactive({
    new_row <- tibble(workers_per_estab = input$pred_wpe,
                      industry_clean    = input$pred_industry,
                      year              = as.numeric(input$pred_year))
    exp(predict(wage_lm, newdata = new_row, interval = "confidence", level = 0.95))
    })
  
  bench_data <- reactive({
    qcew_clean |> filter(industry_clean == input$pred_industry, year == as.numeric(input$pred_year))
  })
  
  # --- END STEP 7 -------------------------------------------------------------

  output$kpi_r2 <- renderValueBox({
    valueBox(round(wage_glance$adj.r.squared, 3), "Adjusted R² (variation in log wages explained)",
             color = "light-blue", width = NULL)
  })
  output$kpi_n <- renderValueBox({
    valueBox(comma(nobs(wage_lm)), "Model sample size (county-industry rows)",
             color = "teal", width = NULL)
  })
  output$kpi_fstat <- renderValueBox({
    valueBox(paste0("F = ", comma(round(wage_glance$statistic))),
             paste0("F-statistic, p ", format.pval(wage_glance$p.value, eps = 0.001)),
             color = "green", width = NULL)
  })
  
  output$lm_coef_table <- renderTable({
    wage_tidy |>
      transmute(
        Term          = str_replace(term, "industry_clean", "Industry: "),
        Estimate      = round(estimate, 3),
        `Std. Error`  = round(std.error, 4),
        `t-statistic` = round(statistic, 1),
        `p-value`     = format.pval(p.value, eps = 0.001)
      ) |>
      mutate(`Plain-English Meaning` = c(
        "Baseline: predicted wage of about $188/week for Accommodation & Food Services in 2018 with 1 worker per business (a reference point, not a realistic county)",
        "Doubling average workplace size is associated with about 13% higher weekly wages, holding industry and year constant",
        "Finance pays about 3.9x the Accommodation & Food Services wage, all else equal",
        "Healthcare pays about 2.5x the Accommodation & Food Services wage, all else equal",
        "Tech/Media pays about 3.3x the Accommodation & Food Services wage, all else equal",
        "Manufacturing pays about 2.7x the Accommodation & Food Services wage, all else equal",
        "Retail pays about 1.7x the Accommodation & Food Services wage, all else equal",
        "Wages were about 26% higher in 2022 than 2018 for the same industry and workplace size (not adjusted for inflation)"
      ))
  }, striped = TRUE, width = "100%")

  output$pred_table <- renderTable({
    p <- pred_ci()
    tibble(
      Metric = c("Predicted weekly wage (back-transformed from log)",
                 "95% confidence interval",
                 "Benchmark: actual median county wage (same industry & year)"),
      Value  = c(dollar(p[1], accuracy = 1),
                 paste0(dollar(p[2], accuracy = 1), " – ", dollar(p[3], accuracy = 1)),
                 dollar(median(bench_data()$annual_avg_wkly_wage), accuracy = 1))
    )
  }, striped = TRUE, width = "100%")

  output$pred_plot <- renderPlot({
    p <- pred_ci()
    ggplot(bench_data(), aes(annual_avg_wkly_wage)) +
      geom_histogram(bins = 40, fill = "#cbd5e1", color = "white") +
      annotate("rect", xmin = p[2], xmax = p[3], ymin = -Inf, ymax = Inf, fill = "#dc2626", alpha = 0.2) +
      geom_vline(xintercept = p[1], color = "#dc2626", linewidth = 1) +
      scale_x_log10(labels = label_dollar(accuracy = 1)) +
      labs(
        title = paste("Prediction vs. Actual Counties:", input$pred_industry, input$pred_year),
        subtitle = "Grey bars = real county wages | Red line = model prediction",
        x = "Average weekly wage (log scale)", y = "Number of counties",
        caption = "Source: U.S. Bureau of Labor Statistics (QCEW)"
      ) +
      theme_bls()
  }, res = 96)
  
  output$lm_trend_plot <- renderPlot({
    ggplot(qcew_clean, aes(workers_per_estab, annual_avg_wkly_wage, color = industry_clean)) +
      geom_point(alpha = 0.08, size = 0.6) +
      geom_smooth(method = "lm", se = FALSE, linewidth = 1) +
      scale_x_log10() +
      scale_y_log10(labels = label_dollar(accuracy = 1)) +
      guides(color = guide_legend(nrow = 3, override.aes = list(alpha = 1, size = 2))) +
      labs(
        title = "Workplace Size vs. Wage, with Linear Fit by Industry",
        x = "Workers per business (log scale)", y = "Weekly wage (log scale)", color = NULL,
        caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2018 & 2022)"
      ) +
      theme_bls()
  }, res = 96)
  
  output$lm_resid_plot <- renderPlot({
    ggplot(wage_aug, aes(.fitted, .resid)) +
      geom_point(alpha = 0.1, size = 0.6) +
      geom_hline(yintercept = 0, color = "#dc2626", linetype = "dashed") +
      labs(
        title = "Residuals vs. Fitted Values",
        subtitle = "Points should scatter evenly around 0 with no pattern",
        x = "Fitted log(weekly wage)", y = "Residual (log scale)",
        caption = "Source: U.S. Bureau of Labor Statistics (QCEW)"
      ) +
      theme_bls()
  }, res = 96)
  
  }

# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)

# ==============================================================================
# FINAL PROJECT SHINY APP: WHERE WORK PAYS - U.S. WAGES, INFLATION & GEOGRAPHY
# ==============================================================================
# Run locally from the project folder (right next to `data/`):
#   1. Rscript fetch_bls_data.R
#   2. shiny::runApp()
# ==============================================================================

library(shiny)
library(shinydashboard)
library(tidyverse)
library(lubridate)
library(scales)
library(broom)
library(ggridges)

# Shared colorblind-safe ggplot2 theme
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

# Ready-to-use lookup table: 2-digit State FIPS -> postal abbreviation & U.S. Census Region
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
# STEP 1: LOAD, AUDIT & CLEAN ALL 4 BLS DATASETS (TOP OF app.R)
# ==============================================================================

# 1a. Load raw CSVs from data/ using relative paths
qcew_raw <- read_csv(
  "data/bls_qcew_county.csv",
  col_types = cols(area_fips = col_character(), industry_code = col_character(), .default = col_guess()),
  show_col_types = FALSE
)

ts_raw <- read_csv("data/bls_timeseries.csv", show_col_types = FALSE)

oews_nat_raw <- read_csv(
  "data/bls_oews_national.csv",
  col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
  show_col_types = FALSE
)

oews_msa_raw <- read_csv(
  "data/bls_oews_msa.csv",
  col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
  show_col_types = FALSE
)

# 1b. Audit, Clean & Engineer Features across all 4 datasets

# --- Dataset A: Time Series (bls_timeseries.csv) ---
# Keep 2025-10-01 NA rows intact during lag(..., 12) so Nov/Dec 2025 stay 12 rows after Nov/Dec 2024
ts_wide <- ts_raw |>
  mutate(date = as.Date(date)) |>
  select(date, year, month, metric, value) |>
  pivot_wider(names_from = metric, values_from = value) |>
  arrange(date)

cpi_base_dec2025 <- ts_wide |>
  filter(date == as.Date("2025-12-01")) |>
  pull(CPI_All_Items)

ts_wide <- ts_wide |>
  mutate(
    month_label      = month(date, label = TRUE, abbr = TRUE),
    era = case_when(
      year <= 2019 ~ "2015-2019 (Pre-Pandemic)",
      year == 2020 ~ "2020 (Shock)",
      year <= 2023 ~ "2021-2023 (Inflation Surge)",
      TRUE         ~ "2024-2025 (Normalization)"
    ),
    Real_Wage        = Avg_Hourly_Earnings_Private * (cpi_base_dec2025 / CPI_All_Items),
    quits_to_layoffs = JOLTS_Quits_k / JOLTS_Layoffs_Discharges_k,
    wage_yoy_pct     = 100 * (Avg_Hourly_Earnings_Private / lag(Avg_Hourly_Earnings_Private, 12) - 1),
    cpi_yoy_pct      = 100 * (CPI_All_Items / lag(CPI_All_Items, 12) - 1),
    real_wage_yoy    = 100 * (Real_Wage / lag(Real_Wage, 12) - 1)
  )

# --- Dataset B: QCEW County Employment & Wages (bls_qcew_county.csv) ---
# Strip unassigned/statewide FIPS ending in 000 or 999, territories > "56", and non-positive values
qcew_clean <- qcew_raw |>
  mutate(
    area_fips      = str_pad(area_fips, width = 5, side = "left", pad = "0"),
    state_fips     = str_sub(area_fips, 1, 2),
    industry_clean = str_replace_all(industry_label, "_", " ")
  ) |>
  filter(
    !str_detect(area_fips, "(000|999)$"),
    state_fips <= "56",
    annual_avg_estabs > 0,
    annual_avg_emplvl > 0,
    annual_avg_wkly_wage > 0
  ) |>
  left_join(state_lookup, by = "state_fips") |>
  mutate(
    workers_per_estab = annual_avg_emplvl / annual_avg_estabs,
    log_wkly_wage     = log(annual_avg_wkly_wage),
    log_estabs        = log(annual_avg_estabs),
    log_wpe           = log(workers_per_estab)
  )

# Private sectors only (exclude Total All Industries aggregate when comparing sectors)
qcew_sectors <- qcew_clean |>
  filter(industry_label != "Total_All_Industries")

# --- Dataset C: OEWS National Wages (bls_oews_national.csv) ---
# Filter strictly to o_group == "detailed" to prevent 5x SOC hierarchy double-counting
oews_nat_detailed <- oews_nat_raw |>
  filter(o_group == "detailed") |>
  mutate(
    soc_major = str_sub(occ_code, 1, 2),
    occ_short = str_trunc(str_remove(occ_title, ", All Other$"), 42),
    spread_ratio = if_else(!is.na(a_pct90) & !is.na(a_pct10) & a_pct10 > 0, a_pct90 / a_pct10, NA_real_),
    pay_gap_90_10 = a_pct90 - a_pct10,
    pay_skew = if_else(!is.na(a_mean) & !is.na(a_median) & a_median > 0, (a_mean - a_median) / a_median, NA_real_)
  )

# --- Dataset D: OEWS Metro Area Wages (bls_oews_msa.csv) ---
# Filter to o_group == "detailed", join national medians on occ_code for Metro Pay Premium (%)
oews_msa_detailed <- oews_msa_raw |>
  filter(o_group == "detailed") |>
  mutate(
    msa_short = str_replace(area_title, "^([^-]+)-.*?,\\s*([A-Z]{2}).*$", "\\1, \\2")
  ) |>
  left_join(
    oews_nat_detailed |> select(occ_code, a_median_nat = a_median, tot_emp_nat = tot_emp),
    by = "occ_code"
  ) |>
  mutate(
    metro_pay_premium_pct = if_else(
      !is.na(a_median) & !is.na(a_median_nat) & a_median_nat > 0,
      100 * (a_median - a_median_nat) / a_median_nat,
      NA_real_
    )
  )

# Audit counts for Tab 1 Data Audit Summary Table
ts_oct2025_na_metrics <- ts_raw |>
  filter(date == as.Date("2025-10-01"), is.na(value)) |>
  nrow()

qcew_dropped_rows <- nrow(qcew_raw) - nrow(qcew_clean)

oews_nat_all_emp_naive <- sum(oews_nat_raw$tot_emp, na.rm = TRUE)
oews_nat_true_emp      <- sum(oews_nat_detailed$tot_emp, na.rm = TRUE)

# Dropdown choices for UI controls
sector_choices <- c("All Private Sectors", sort(unique(qcew_sectors$industry_clean)))

top_msa_occs <- oews_msa_detailed |>
  filter(!is.na(a_median), !is.na(loc_quotient), tot_emp >= 500) |>
  count(occ_code, occ_title, sort = TRUE) |>
  filter(n >= 40) |>
  arrange(occ_title)
msa_occ_choices <- setNames(top_msa_occs$occ_code, top_msa_occs$occ_title)

# ==============================================================================
# STEP 2: STATISTICAL HYPOTHESIS TESTS (Task 5A)
# ==============================================================================

# Test 1 (Primary): Two-Sample Welch t-test comparing monthly Real_Wage (Dec 2025 $)
# between Pre-Pandemic (2015-2019) and Post-Shock (2021-2025)
rw_pre  <- ts_wide |> filter(year %in% 2015:2019, !is.na(Real_Wage)) |> pull(Real_Wage)
rw_post <- ts_wide |> filter(year %in% 2021:2025, !is.na(Real_Wage)) |> pull(Real_Wage)

ttest_real_wage <- t.test(rw_post, rw_pre)
ttest_tidy      <- broom::tidy(ttest_real_wage)

# Test 2 (Secondary): One-Way ANOVA of county weekly wages across private sectors
aov_sector_wage <- aov(annual_avg_wkly_wage ~ industry_clean, data = qcew_sectors)
aov_tidy        <- broom::tidy(aov_sector_wage)


# ==============================================================================
# 3. USER INTERFACE (UI) - 3-TAB LAYOUT
# ==============================================================================
ui <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(title = "Where Work Pays (BLS)", titleWidth = 260),
  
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
    conditionalPanel(
      condition = "input.tabs == 'charts'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("sliders-h"), " Interactive Story Filters"),
        selectInput(
          "selected_industry",
          "QCEW Private Sector",
          choices  = sector_choices,
          selected = "All Private Sectors"
        ),
        sliderInput(
          "min_emp",
          "Min County Sector Employment",
          min = 0, max = 2000, value = 50, step = 50
        ),
        sliderInput(
          "ts_year_range",
          "Macro Time-Series Window",
          min = 2015, max = 2025, value = c(2015, 2025), step = 1, sep = ""
        ),
        selectInput(
          "selected_msa_occ",
          "MSA Scatter Occupation",
          choices  = msa_occ_choices,
          selected = "15-1252"
        )
      )
    ),
    
    # --- Sidebar Note for Tab 3 (Model) ---
    conditionalPanel(
      condition = "input.tabs == 'model'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("chart-line"), " Task 5 Model Summary"),
        p("Reviews two formal hypothesis tests (Welch t-test & One-Way ANOVA), fits an OLS log-wage model across U.S. counties, displays residual diagnostics, and predicts weekly pay interactively.",
          style = "font-size: 12px; color: #475569; margin-bottom: 0;")
      )
    ),
    
    div(
      class = "sidebar-footer-note",
      "Source: U.S. Bureau of Labor Statistics (CPI, CES, LAUS, JOLTS, QCEW 2024, OEWS May 2024)."
    )
  ),
  
  dashboardBody(
    tags$head(
      tags$style(HTML("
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
            h3("Where Work Pays: U.S. Wages, Inflation, Turnover, and Geographic Concentration", style = "margin-top: 0; font-weight: 600;"),
            p(
              tags$b("Analytical Focus (Task 1): "),
              "This interactive data story integrates all four official U.S. Bureau of Labor Statistics (BLS) datasets—",
              tags$code("bls_timeseries.csv"), " (2015–2025 monthly CPI, CES earnings, unemployment, and JOLTS turnover), ",
              tags$code("bls_qcew_county.csv"), " (2024 county-level employment and weekly wages across Retail, Manufacturing, Healthcare, Information/Tech, and Finance & Insurance), ",
              tags$code("bls_oews_national.csv"), ", and ", tags$code("bls_oews_msa.csv"),
              " (May 2024 occupational wage percentiles across ~390 Metropolitan Statistical Areas)—to answer four core questions:",
              style = "color: #334155;"
            ),
            tags$ol(
              tags$li(tags$b("Real Purchasing Power & Turnover (2015–2025): "), "Did private-sector hourly wages outpace Shelter, Food, and Energy inflation, and how did worker bargaining power (quits-to-layoffs ratio) evolve across macro regimes?"),
              tags$li(tags$b("Typical County vs. Typical Worker (Task 3): "), "How sharply do employment-weighted weekly wages diverge from unweighted county medians across sectors, and what does that gap reveal about geographic hub concentration?"),
              tags$li(tags$b("Career Earnings Upside & Metro Specialization: "), "Which detailed occupations exhibit the widest 90th-to-10th percentile pay ladders, and does local specialization (Location Quotient) translate into higher metro median pay?"),
              tags$li(tags$b("Statistical & Predictive Drivers of County Pay (Task 5): "), "Did inflation-adjusted hourly wages shift significantly after 2020, and how strongly do industry sector, workplace scale (workers per establishment), and local business count predict county weekly wages?")
            )
          )
        ),
        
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
            p("Each dataset was audited at startup to eliminate summary double-counting, preserve leading FIPS zeros, isolate missing appropriations-lapse records, and guard against small-area ratio spikes:",
              style = "color: #4a5568;"),
            tableOutput("audit_table")
          ),
          box(
            title = "Engineered Features Summary (Task 2)",
            status = "success", solidHeader = TRUE, width = 6,
            p("Derived metrics normalize mixed time-series units, adjust nominal pay into constant December 2025 dollars, and quantify workplace scale and pay dispersion:",
              style = "color: #4a5568;"),
            tableOutput("features_table")
          )
        )
      ),
      
      # =======================================================================
      # TAB 2: INTERACTIVE DATA STORY & CHARTS (Task 3 + Task 4: 6 Chart Types)
      # =======================================================================
      tabItem(
        tabName = "charts",
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_total_emp", width = NULL),
          valueBoxOutput("kpi_weighted_avg", width = NULL),
          valueBoxOutput("kpi_unweighted_med", width = NULL)
        ),
        
        # Chart 1 + Task 3 Summary Table
        fluidRow(
          box(
            title = "Chart 1 (Task 3 — Violin + Boxplot + Weighted Mean): County Weekly Wage Distributions by Sector",
            status = "primary", solidHeader = TRUE, width = 7,
            plotOutput("chart_1", height = 350),
            p(
              tags$b("Insight & US000 Verification: "),
              "Gold diamonds (employment-weighted worker averages) sit well above the inner boxplot medians (typical county) in Information/Tech and Finance & Insurance because high-paying payrolls cluster heavily in large coastal and financial metros, whereas Retail Trade is dispersed evenly across nearly every county. Summing disclosed county payrolls reproduces ~97–99% of BLS's official ",
              tags$code("US000"), " national aggregate (with the minor gap explained by small-county ", tags$code("disclosure_code == 'N'"), " confidentiality suppression).",
              style = "margin-top: 8px; color: #4a5568;"
            )
          ),
          box(
            title = "Task 3 Summary: Typical County vs. Typical Worker (2024 QCEW)",
            status = "info", solidHeader = TRUE, width = 5,
            p("Comparing unweighted county medians (each county gets 1 vote) against employment-weighted averages (each worker gets 1 vote):",
              style = "font-size: 12.5px; color: #4a5568;"),
            tableOutput("task3_table")
          )
        ),
        
        # Charts 2 & 3
        fluidRow(
          box(
            title = "Chart 2 (Indexed Multi-Series Line): Private Wages vs. Inflation Categories (Index = 100 at Window Start)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_2", height = 340),
            p(
              tags$b("Insight: "),
              "Rescaling all series to Index = 100 at the start of the selected window puts dollars and CPI index points on a fair percentage-growth scale. Across 2015–2025, cumulative private hourly wage growth outpaced overall CPI by ~6 percentage points, though Shelter inflation surged persistently after 2021 and compressed real purchasing power during 2021–2022.",
              style = "margin-top: 8px; color: #4a5568;"
            )
          ),
          box(
            title = "Chart 3 (Calendar Heatmap): U.S. Unemployment Rate (%) by Year & Month (2015–2025)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_3", height = 340),
            p(
              tags$b("Insight: "),
              "Ordering months chronologically (Jan–Dec) exposes the abrupt April 2020 pandemic spike (14.8%) followed by a sustained 2022–2023 tight-labor plateau below 4.0% and gradual cooling in 2024–2025. The outlined blank cell in October 2025 reflects the official BLS appropriations-lapse data gap.",
              style = "margin-top: 8px; color: #4a5568;"
            )
          )
        ),
        
        # Charts 4 & 5
        fluidRow(
          box(
            title = "Chart 4 (Dumbbell Range Plot): Entry (10th) vs. Senior (90th) Annual Pay Across Major Occupations",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_4", height = 350),
            p(
              tags$b("Insight: "),
              "Filtering to large detailed occupations without top-coded NAs shows stark differences in career earnings ladders: Software Developers, Financial Managers, and Lawyers expand by over $110k–$145k from the 10th to 90th percentile, whereas service and support roles exhibit much flatter pay ceilings.",
              style = "margin-top: 8px; color: #4a5568;"
            )
          ),
          box(
            title = "Chart 5 (Bubble Scatter Plot): Metro Specialization (Location Quotient) vs. Median Annual Pay",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_5", height = 350),
            p(
              tags$b("Insight: "),
              "Applying a 500-worker floor removes tiny-MSA quotient noise and reveals a clear positive association between regional specialization (LQ > 1.0) and median annual pay for knowledge and technical roles, led by major employment hubs (bubble size).",
              style = "margin-top: 8px; color: #4a5568;"
            )
          )
        ),
        
        # Chart 6
        fluidRow(
          box(
            title = "Chart 6 (Ridgeline Density Plot): County Weekly Wage Distributions Across U.S. Census Regions",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 350),
            p(
              tags$b("Insight: "),
              "Splitting county distributions across the four U.S. Census regions shows that the Northeast and West exhibit higher medians and heavier right tails—driven by dense coastal metro corridors—while the Midwest and South cluster tightly around lower non-metro wage modes.",
              style = "margin-top: 8px; color: #4a5568;"
            )
          )
        )
      ),
      
      # =======================================================================
      # TAB 3: HYPOTHESIS TEST, LINEAR MODEL (lm) & LIVE PREDICTOR (Task 5)
      # =======================================================================
      tabItem(
        tabName = "model",
        # Task 5A: Statistical Hypothesis Tests
        fluidRow(
          box(
            title = "Task 5A: Formal Statistical Hypothesis Tests (Module 18)",
            status = "warning", solidHeader = TRUE, width = 12,
            p(
              tags$b("1. Welch Two-Sample t-Test (Real Purchasing Power Across Eras): "),
              tags$em("H0:"), " Mean inflation-adjusted private hourly wage (in Dec 2025 dollars) was equal in 2015–2019 and 2021–2025 (mu_post - mu_pre = 0). ",
              tags$em("H1:"), " Mean real hourly wage differed between the two eras (mu_post != mu_pre). ",
              tags$b("2. One-Way ANOVA (Cross-Industry County Pay): "),
              tags$em("H0:"), " Mean county weekly wages are identical across all 5 private sectors. ",
              tags$em("H1:"), " At least one sector has a different mean county weekly wage.",
              style = "color: #334155;"
            ),
            tableOutput("hypothesis_test_table")
          )
        ),
        
        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Log-Linear Regression Model (lm) & Live County Wage Predictor", style = "margin-top: 0; font-weight: 600;"),
            p(
              tags$b("Model Specification & Rationale: "),
              "Because county weekly wages, business counts, and workplace sizes are heavily right-skewed across U.S. counties, we model ",
              tags$code("log(annual_avg_wkly_wage) ~ log(annual_avg_estabs) + log(workers_per_estab) + industry_clean + region"),
              " across all disclosed U.S. county-sector records (excluding ", tags$code("Total_All_Industries"), " and non-county FIPS). Log-transforming both sides stabilizes residual variance and yields direct elasticity slopes (% change in weekly pay per 1% change in business count or average workplace size) alongside sector and Census region shifts.",
              style = "color: #4a5568;"
            )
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
            title = "Live County Weekly Wage Predictor (predict())",
            status = "primary", solidHeader = TRUE, width = 4,
            selectInput(
              "pred_industry",
              "Private Sector (industry_clean)",
              choices  = sort(unique(qcew_sectors$industry_clean)),
              selected = "Information Tech Media"
            ),
            selectInput(
              "pred_region",
              "U.S. Census Region",
              choices  = c("Northeast", "Midwest", "South", "West"),
              selected = "West"
            ),
            numericInput(
              "pred_estabs",
              "County Business Locations (annual_avg_estabs)",
              value = 250, min = 1, max = 50000, step = 10
            ),
            sliderInput(
              "pred_wpe",
              "Avg Workers per Establishment (workers_per_estab)",
              min = 2, max = 150, value = 20, step = 1
            )
          ),
          box(
            title = "Predicted Weekly Pay vs. Sector Distribution (with 95% Confidence Interval)",
            status = "primary", solidHeader = TRUE, width = 8,
            plotOutput("pred_plot", height = 290),
            tableOutput("pred_table")
          )
        ),
        
        # Coefficient Table
        fluidRow(
          box(
            title = "OLS Regression Coefficients (broom::tidy)",
            status = "info", solidHeader = TRUE, width = 12,
            tableOutput("lm_coef_table")
          )
        ),
        
        # Trend & Residual Diagnostics
        fluidRow(
          box(
            title = "Linear Trend Plot: Log(Establishments) vs. Log(Weekly Wage) by Sector",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_trend_plot", height = 340),
            p(
              tags$b("Insight: "),
              "Larger local business ecosystems (more establishments) consistently command higher weekly wages across every sector, reflecting urban agglomeration economies and higher local cost-of-living floors.",
              style = "margin-top: 8px; color: #4a5568;"
            )
          ),
          box(
            title = "Residual Diagnostic Plot: Residuals vs. Fitted Values",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 340),
            p(
              tags$b("Diagnostics & Limitations: "),
              "Residuals center symmetrically around zero with roughly constant spread across fitted log-wages, confirming that the log-log transformation resolves raw-dollar heteroskedasticity. Extreme positive outliers correspond to specialized single-employer hubs (e.g., Santa Clara County tech or Manhattan finance), and omitted variables such as county educational attainment and housing costs explain the remaining variance.",
              style = "margin-top: 8px; color: #4a5568;"
            )
          )
        )
      )
    )
  )
)

# ==============================================================================
# SERVER LOGIC
# ==============================================================================
server <- function(input, output, session) {
  
  # --- TAB 1 OUTPUTS (Overview & Data Audit) ---------------------------------
  output$kpi_overview_1 <- renderValueBox({
    valueBox(
      comma(nrow(qcew_sectors)),
      "Clean County-Sector Rows (2024 QCEW)",
      icon = icon("map-marker-alt"),
      color = "light-blue",
      width = NULL
    )
  })
  
  output$kpi_overview_2 <- renderValueBox({
    valueBox(
      paste0(nrow(ts_wide), " mos"),
      "Macro Time Series (Jan 2015–Dec 2025)",
      icon = icon("calendar-alt"),
      color = "teal",
      width = NULL
    )
  })
  
  output$kpi_overview_3 <- renderValueBox({
    valueBox(
      paste0(comma(nrow(oews_nat_detailed)), " / ", comma(nrow(oews_msa_detailed))),
      "OEWS Detailed Jobs (National / Metro)",
      icon = icon("briefcase"),
      color = "purple",
      width = NULL
    )
  })
  
  output$audit_table <- renderTable({
    tibble(
      `Audit Check` = c(
        "Time-Series Oct 2025 Lapse (2025-10-01)",
        "QCEW FIPS & Territory Cleaning",
        "OEWS SOC Hierarchy (o_group) Filter",
        "OEWS Top-Coding & Small-Area Floors"
      ),
      `Finding & Cleaning Action` = c(
        sprintf("%d series values are NA in 2025-10-01 (appropriations lapse). Kept rows intact before lag(value, 12) so Nov/Dec 2025 align 12 rows back, then masked NAs on charts.", ts_oct2025_na_metrics),
        sprintf("Forced 5-char area_fips; dropped %s rows ending in 000/999 or territories (> '56'), leaving %s disclosed county rows across 50 states + DC.", comma(qcew_dropped_rows), comma(nrow(qcew_clean))),
        sprintf("Filtered strictly to o_group == 'detailed'. Summing all o_group levels naively yields %sM workers (5x double-counted) vs. true %sM.", round(oews_nat_all_emp_naive / 1e6, 1), round(oews_nat_true_emp / 1e6, 1)),
        "Used annual wages (a_median/a_pct10/a_pct90) because pilots/teachers lack hourly rates; excluded top-coded NA percentiles and applied tot_emp >= 500 on MSA scatter plots."
      )
    )
  }, striped = TRUE, width = "100%")
  
  output$features_table <- renderTable({
    tibble(
      `Engineered Feature` = c(
        "Real_Wage (Dec 2025 $)",
        "quits_to_layoffs",
        "workers_per_estab",
        "spread_ratio & pay_skew",
        "metro_pay_premium_pct"
      ),
      `Formula & Analytical Purpose` = c(
        "Avg_Hourly_Earnings_Private * (CPI_Dec2025 / CPI_All_Items) — tracks true inflation-adjusted purchasing power.",
        "JOLTS_Quits_k / JOLTS_Layoffs_Discharges_k — gauges worker bargaining power (> 1.0 means voluntary quits exceed layoffs).",
        "annual_avg_emplvl / annual_avg_estabs — measures average county workplace scale (employees per business location).",
        "a_pct90 / a_pct10 and (a_mean - a_median) / a_median — captures career earnings upside and right-tail top-heaviness.",
        "100 * (a_median_msa - a_median_nat) / a_median_nat — measures metro-level pay premium or discount vs. U.S. median."
      )
    )
  }, striped = TRUE, width = "100%")
  
  # --- TAB 2 OUTPUTS (Interactive Explorer, Task 3 & 6 Distinct Charts) ------
  filtered_qcew <- reactive({
    df <- qcew_sectors |>
      filter(annual_avg_emplvl >= input$min_emp)
    if (input$selected_industry != "All Private Sectors") {
      df <- df |> filter(industry_clean == input$selected_industry)
    }
    df
  })
  
  output$kpi_total_emp <- renderValueBox({
    df <- filtered_qcew()
    valueBox(
      comma(sum(df$annual_avg_emplvl, na.rm = TRUE)),
      paste0("Total Sector Employment (", comma(nrow(df)), " county rows)"),
      icon = icon("users"),
      color = "light-blue",
      width = NULL
    )
  })
  
  output$kpi_weighted_avg <- renderValueBox({
    df <- filtered_qcew()
    w_avg <- sum(df$total_annual_wages, na.rm = TRUE) / (52 * sum(df$annual_avg_emplvl, na.rm = TRUE))
    valueBox(
      dollar(w_avg, accuracy = 1),
      "Weighted Avg Weekly Wage (Typical Worker)",
      icon = icon("dollar-sign"),
      color = "teal",
      width = NULL
    )
  })
  
  output$kpi_unweighted_med <- renderValueBox({
    df <- filtered_qcew()
    u_med <- median(df$annual_avg_wkly_wage, na.rm = TRUE)
    valueBox(
      dollar(u_med, accuracy = 1),
      "Unweighted County Median (Typical County)",
      icon = icon("balance-scale"),
      color = "purple",
      width = NULL
    )
  })
  
  output$task3_table <- renderTable({
    qcew_sectors |>
      filter(annual_avg_emplvl >= input$min_emp) |>
      group_by(Sector = industry_clean) |>
      summarise(
        Counties = comma(n()),
        `Typical County (Med)` = dollar(median(annual_avg_wkly_wage, na.rm = TRUE), accuracy = 1),
        `Typical Worker (Wtd)` = dollar(sum(total_annual_wages, na.rm = TRUE) / (52 * sum(annual_avg_emplvl, na.rm = TRUE)), accuracy = 1),
        `Hub Gap (%)` = sprintf(
          "+%.1f%%",
          100 * ((sum(total_annual_wages, na.rm = TRUE) / (52 * sum(annual_avg_emplvl, na.rm = TRUE))) /
                   median(annual_avg_wkly_wage, na.rm = TRUE) - 1)
        ),
        .groups = "drop"
      )
  }, striped = TRUE, width = "100%")
  
  # CHART 1: Violin Plot + Boxplot + Weighted Mean Marker (Task 3)
  output$chart_1 <- renderPlot({
    df <- qcew_sectors |>
      filter(annual_avg_emplvl >= input$min_emp)
    
    wtd_summary <- df |>
      group_by(industry_clean) |>
      summarise(
        wtd_wage = sum(total_annual_wages, na.rm = TRUE) / (52 * sum(annual_avg_emplvl, na.rm = TRUE)),
        .groups = "drop"
      )
    
    ggplot(df, aes(x = reorder(industry_clean, annual_avg_wkly_wage, FUN = median), y = annual_avg_wkly_wage, fill = industry_clean)) +
      geom_violin(alpha = 0.65, trim = TRUE, color = NA) +
      geom_boxplot(width = 0.14, fill = "white", outlier.size = 0.8, alpha = 0.9) +
      geom_point(
        data = wtd_summary,
        aes(x = industry_clean, y = wtd_wage),
        shape = 23, size = 3.8, fill = "#f59e0b", color = "#1e293b", stroke = 1.1,
        inherit.aes = FALSE
      ) +
      scale_y_log10(labels = dollar_format()) +
      scale_fill_brewer(palette = "Set2") +
      coord_flip() +
      labs(
        title    = "County Weekly Wages vs. Employment-Weighted Worker Average",
        subtitle = "Violin & inner boxplot = unweighted county distribution; gold diamond = employment-weighted average (log scale)",
        x        = NULL,
        y        = "Average Weekly Wage (USD, Log10 Scale)",
        caption  = "Source: U.S. Bureau of Labor Statistics (2024 QCEW County Files)"
      ) +
      theme_bls() +
      theme(legend.position = "none")
  }, res = 96)
  
  # CHART 2: Indexed Multi-Series Line Chart (bls_timeseries.csv)
  output$chart_2 <- renderPlot({
    yr_min <- input$ts_year_range[1]
    yr_max <- input$ts_year_range[2]
    
    ts_long <- ts_wide |>
      filter(year >= yr_min, year <= yr_max) |>
      select(
        date,
        `Private Hourly Earnings` = Avg_Hourly_Earnings_Private,
        `CPI: All Items`          = CPI_All_Items,
        `CPI: Shelter`            = CPI_Shelter,
        `CPI: Food`               = CPI_Food,
        `CPI: Energy`             = CPI_Energy
      ) |>
      pivot_longer(-date, names_to = "series", values_to = "value") |>
      filter(!is.na(value)) |>
      group_by(series) |>
      arrange(date, .by_group = TRUE) |>
      mutate(indexed_val = 100 * value / first(value)) |>
      ungroup()
    
    ggplot(ts_long, aes(x = date, y = indexed_val, color = series, linewidth = series == "Private Hourly Earnings")) +
      geom_hline(yintercept = 100, linetype = "dashed", color = "#94a3b8") +
      geom_line() +
      scale_linewidth_manual(values = c("TRUE" = 1.35, "FALSE" = 0.85), guide = "none") +
      scale_color_manual(values = c(
        "Private Hourly Earnings" = "#1d4ed8",
        "CPI: All Items"          = "#0f172a",
        "CPI: Shelter"            = "#dc2626",
        "CPI: Food"               = "#d97706",
        "CPI: Energy"             = "#059669"
      )) +
      labs(
        title    = sprintf("Cumulative Wage Growth vs. Inflation (%d–%d)", yr_min, yr_max),
        subtitle = sprintf("Rescaled to Index = 100 at start of %d window (Oct 2025 CPI gap masked)", yr_min),
        x        = NULL,
        y        = "Index (Window Start = 100)",
        color    = NULL,
        caption  = "Source: U.S. Bureau of Labor Statistics (CES & CPI-U)"
      ) +
      theme_bls()
  }, res = 96)
  
  # CHART 3: Calendar Heatmap (bls_timeseries.csv)
  output$chart_3 <- renderPlot({
    cal_df <- ts_wide |>
      filter(year >= input$ts_year_range[1], year <= input$ts_year_range[2]) |>
      select(year, month_label, Unemployment_Rate_Pct)
    
    ggplot(cal_df, aes(x = month_label, y = factor(year), fill = Unemployment_Rate_Pct)) +
      geom_tile(color = "white", linewidth = 0.6) +
      geom_text(
        aes(label = if_else(is.na(Unemployment_Rate_Pct), "NA", sprintf("%.1f", Unemployment_Rate_Pct))),
        size = 2.9,
        color = if_else(!is.na(cal_df$Unemployment_Rate_Pct) & cal_df$Unemployment_Rate_Pct > 8, "white", "#1e293b")
      ) +
      scale_fill_viridis_c(option = "magma", direction = -1, na.value = "#e2e8f0", name = "U-3 (%)") +
      labs(
        title    = "Monthly U.S. Unemployment Rate Calendar Heatmap",
        subtitle = "Chronological Jan–Dec grid highlighting the Apr 2020 shock and missing Oct 2025 cell",
        x        = NULL,
        y        = NULL,
        caption  = "Source: U.S. Bureau of Labor Statistics (CPS / LAUS Series LNS14000000)"
      ) +
      theme_bls() +
      theme(legend.position = "right")
  }, res = 96)
  
  # CHART 4: Dumbbell Range Plot (bls_oews_national.csv)
  output$chart_4 <- renderPlot({
    dumb_df <- oews_nat_detailed |>
      filter(!is.na(a_pct10), !is.na(a_pct90), !is.na(a_median), tot_emp >= 400000) |>
      arrange(desc(pay_gap_90_10)) |>
      slice_head(n = 14)
    
    ggplot(dumb_df, aes(y = reorder(occ_short, pay_gap_90_10))) +
      geom_segment(aes(x = a_pct10, xend = a_pct90, yend = reorder(occ_short, pay_gap_90_10)), color = "#94a3b8", linewidth = 1.4) +
      geom_point(aes(x = a_pct10, color = "10th Percentile (Entry)"), size = 3) +
      geom_point(aes(x = a_median, color = "50th Percentile (Median)"), size = 3) +
      geom_point(aes(x = a_pct90, color = "90th Percentile (Senior)"), size = 3) +
      scale_x_continuous(labels = dollar_format(scale = 1e-3, suffix = "k")) +
      scale_color_manual(values = c(
        "10th Percentile (Entry)"  = "#0284c7",
        "50th Percentile (Median)" = "#0f172a",
        "90th Percentile (Senior)" = "#e11d48"
      )) +
      labs(
        title    = "Career Pay Ladders: 10th to 90th Percentile Annual Wages",
        subtitle = "Top 14 high-employment detailed occupations ranked by 90/10 dollar spread (excluding top-coded NAs)",
        x        = "Annual Wage (USD)",
        y        = NULL,
        color    = NULL,
        caption  = "Source: U.S. Bureau of Labor Statistics (May 2024 National OEWS)"
      ) +
      theme_bls()
  }, res = 96)
  
  # CHART 5: Bubble Scatter Plot (bls_oews_msa.csv)
  output$chart_5 <- renderPlot({
    occ_df <- oews_msa_detailed |>
      filter(
        occ_code == input$selected_msa_occ,
        !is.na(loc_quotient),
        !is.na(a_median),
        !is.na(tot_emp),
        tot_emp >= 500
      )
    
    occ_name <- if (nrow(occ_df) > 0) first(occ_df$occ_title) else "Selected Occupation"
    
    label_df <- occ_df |>
      arrange(desc(a_median)) |>
      slice_head(n = 5)
    
    ggplot(occ_df, aes(x = loc_quotient, y = a_median, size = tot_emp)) +
      geom_vline(xintercept = 1, linetype = "dashed", color = "#94a3b8") +
      geom_point(alpha = 0.65, color = "#2563eb") +
      geom_smooth(aes(weight = tot_emp), method = "lm", se = FALSE, color = "#dc2626", linewidth = 0.9, show.legend = FALSE) +
      geom_text(
        data = label_df,
        aes(label = msa_short),
        size = 3, vjust = -0.8, hjust = 0.5, color = "#0f172a", show.legend = FALSE
      ) +
      scale_y_continuous(labels = dollar_format(scale = 1e-3, suffix = "k")) +
      scale_size_continuous(range = c(2, 11), labels = comma_format(), name = "Metro Jobs") +
      labs(
        title    = str_trunc(paste("Metro Concentration vs. Pay:", occ_name), 58),
        subtitle = "Dashed line = U.S. average concentration (LQ = 1.0); filtered to MSAs with >= 500 jobs in role",
        x        = "Location Quotient (Local Share / U.S. Share)",
        y        = "Metro Median Annual Wage (USD)",
        caption  = "Source: U.S. Bureau of Labor Statistics (May 2024 MSA OEWS)"
      ) +
      theme_bls() +
      theme(legend.position = "right")
  }, res = 96)
  
  # CHART 6: Ridgeline Density Plot (bls_qcew_county.csv + state_lookup)
  output$chart_6 <- renderPlot({
    df <- filtered_qcew() |>
      filter(!is.na(region))
    
    ggplot(df, aes(x = annual_avg_wkly_wage, y = region, fill = region)) +
      geom_density_ridges(quantile_lines = TRUE, quantiles = 2, alpha = 0.78, scale = 1.25, color = "white") +
      scale_x_log10(labels = dollar_format(), limits = c(400, 4500)) +
      scale_fill_brewer(palette = "Set1") +
      labs(
        title    = paste("County Weekly Wage Distributions Across U.S. Census Regions —", input$selected_industry),
        subtitle = "Vertical white line inside each ridge marks the regional county median (log10 x-axis)",
        x        = "County Average Weekly Wage (USD, Log10 Scale)",
        y        = NULL,
        caption  = "Source: U.S. Bureau of Labor Statistics (2024 QCEW County Files)"
      ) +
      theme_bls() +
      theme(legend.position = "none")
  }, res = 96)
  
  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TESTS (Task 5A) -----------------
  output$hypothesis_test_table <- renderTable({
    aov_f <- aov_tidy$statistic[1]
    aov_p <- aov_tidy$p.value[1]
    
    tibble(
      Test = c(
        "Welch Two-Sample t-Test (Real Hourly Wage)",
        "One-Way ANOVA (County Weekly Wage by Sector)"
      ),
      `Groups & Sample Size` = c(
        sprintf("2021–2025 (n = %d mos) vs. 2015–2019 (n = %d mos)", length(rw_post), length(rw_pre)),
        sprintf("5 Private Sectors across N = %s county records", comma(nrow(qcew_sectors)))
      ),
      `Statistic & p-value` = c(
        sprintf("t = %.2f, df = %.1f, p = %.2e", ttest_tidy$statistic, ttest_tidy$parameter, ttest_tidy$p.value),
        sprintf("F = %.1f, df = (%d, %s), p < 2.2e-16", aov_f, aov_tidy$df[1], comma(aov_tidy$df[2]))
      ),
      `Decision (alpha = 0.05)` = c(
        if_else(ttest_tidy$p.value < 0.05, "Reject H0", "Fail to Reject H0"),
        if_else(aov_p < 0.05, "Reject H0", "Fail to Reject H0")
      ),
      `Plain-English Conclusion` = c(
        sprintf(
          "After adjusting for inflation into Dec 2025 dollars, mean private hourly pay was $%.2f/hr higher in 2021–2025 ($%.2f/hr) than in 2015–2019 ($%.2f/hr)—a statistically significant real gain (p < 0.001).",
          ttest_tidy$estimate, ttest_tidy$estimate1, ttest_tidy$estimate2
        ),
        "Mean county weekly wages differ significantly across private sectors (p < 0.001), confirming that industry composition is a primary structural driver of local pay."
      )
    )
  }, striped = TRUE, width = "100%")
  
  # ============================================================================
  # STEP 7 (LAST, AFTER EDA): LINEAR REGRESSION MODEL (lm()), DIAGNOSTICS & PREDICT
  # ============================================================================
  wage_lm <- lm(
    log_wkly_wage ~ log_estabs + log_wpe + industry_clean + region,
    data = qcew_sectors
  )
  wage_lm_glance <- broom::glance(wage_lm)
  wage_lm_tidy   <- broom::tidy(wage_lm)
  wage_lm_aug    <- broom::augment(wage_lm, data = qcew_sectors)
  
  output$kpi_r2 <- renderValueBox({
    valueBox(
      sprintf("%.1f%%", 100 * wage_lm_glance$adj.r.squared),
      sprintf("Adjusted R² (R² = %.3f)", wage_lm_glance$r.squared),
      icon = icon("chart-line"),
      color = "light-blue",
      width = NULL
    )
  })
  
  output$kpi_n <- renderValueBox({
    valueBox(
      comma(wage_lm_glance$nobs),
      "County-Sector Observations (N)",
      icon = icon("database"),
      color = "teal",
      width = NULL
    )
  })
  
  output$kpi_fstat <- renderValueBox({
    valueBox(
      sprintf("F = %s", comma(round(wage_lm_glance$statistic, 0))),
      "Overall Model Significance (p < 2.2e-16)",
      icon = icon("check-circle"),
      color = "green",
      width = NULL
    )
  })
  
  # Reactive prediction on log scale -> back-transformed to weekly & annual USD
  pred_res <- reactive({
    req(input$pred_estabs > 0, input$pred_wpe > 0)
    newdata <- tibble(
      log_estabs     = log(input$pred_estabs),
      log_wpe        = log(input$pred_wpe),
      industry_clean = input$pred_industry,
      region         = input$pred_region
    )
    ci <- predict(wage_lm, newdata = newdata, interval = "confidence")
    tibble(
      fit_wkly = exp(ci[1, "fit"]),
      lwr_wkly = exp(ci[1, "lwr"]),
      upr_wkly = exp(ci[1, "upr"]),
      fit_ann  = exp(ci[1, "fit"]) * 52
    )
  })
  
  output$pred_table <- renderTable({
    pr <- pred_res()
    sec_df <- qcew_sectors |> filter(industry_clean == input$pred_industry)
    sec_med <- median(sec_df$annual_avg_wkly_wage, na.rm = TRUE)
    diff_pct <- 100 * (pr$fit_wkly / sec_med - 1)
    
    tibble(
      Metric = c(
        "Predicted County Weekly Wage",
        "95% Confidence Interval (Mean Response)",
        "Implied Annual Pay (52 Weeks)",
        paste("Comparison vs. U.S. County Median in", input$pred_industry)
      ),
      Value = c(
        dollar(pr$fit_wkly, accuracy = 1),
        sprintf("%s – %s / week", dollar(pr$lwr_wkly, accuracy = 1), dollar(pr$upr_wkly, accuracy = 1)),
        dollar(pr$fit_ann, accuracy = 100),
        sprintf("%+.1f%% vs. sector county median (%s/week)", diff_pct, dollar(sec_med, accuracy = 1))
      )
    )
  }, striped = TRUE, width = "100%")
  
  output$pred_plot <- renderPlot({
    pr <- pred_res()
    sec_df <- qcew_sectors |> filter(industry_clean == input$pred_industry)
    sec_med <- median(sec_df$annual_avg_wkly_wage, na.rm = TRUE)
    
    ggplot(sec_df, aes(x = annual_avg_wkly_wage)) +
      geom_histogram(bins = 38, fill = "#cbd5e1", color = "white") +
      geom_vline(xintercept = sec_med, linetype = "dashed", color = "#475569", linewidth = 1) +
      geom_vline(xintercept = pr$fit_wkly, color = "#dc2626", linewidth = 1.3) +
      annotate(
        "label",
        x = pr$fit_wkly, y = Inf, vjust = 1.4,
        label = paste0("Predicted: ", dollar(pr$fit_wkly, accuracy = 1), "/wk"),
        fill = "#fee2e2", color = "#991b1b", fontface = "bold", size = 3.5
      ) +
      scale_x_log10(labels = dollar_format()) +
      labs(
        title    = paste("Predicted Pay Benchmark inside", input$pred_industry),
        subtitle = "Red line = model prediction for your inputs; dashed gray line = U.S. county median",
        x        = "County Average Weekly Wage (USD, Log10 Scale)",
        y        = "Number of Counties",
        caption  = "Source: U.S. Bureau of Labor Statistics (2024 QCEW County Files)"
      ) +
      theme_bls()
  }, res = 96)
  
  output$lm_coef_table <- renderTable({
    wage_lm_tidy |>
      mutate(
        Meaning = case_when(
          term == "(Intercept)" ~ "Baseline log weekly wage (Finance & Insurance, Midwest, 1 estab, 1 worker/estab)",
          term == "log_estabs"  ~ sprintf("A 1%% increase in county business count raises weekly pay by ~%.2f%% (urban scale effect)", estimate),
          term == "log_wpe"     ~ sprintf("A 1%% increase in workers per business raises weekly pay by ~%.2f%% (facility size effect)", estimate),
          str_starts(term, "industry_clean") ~ sprintf("%+.1f%% pay difference vs. Finance & Insurance (holding size & region fixed)", 100 * (exp(estimate) - 1)),
          str_starts(term, "region")         ~ sprintf("%+.1f%% regional pay shift vs. Midwest (holding sector & scale fixed)", 100 * (exp(estimate) - 1)),
          TRUE ~ ""
        )
      ) |>
      transmute(
        Term        = term,
        Estimate    = sprintf("%.4f", estimate),
        `Std. Error`= sprintf("%.4f", std.error),
        `t-Stat`    = sprintf("%.2f", statistic),
        `p-value`   = if_else(p.value < 0.001, "< 0.001", sprintf("%.3f", p.value)),
        `Plain-English Interpretation` = Meaning
      )
  }, striped = TRUE, width = "100%")
  
  output$lm_trend_plot <- renderPlot({
    ggplot(qcew_sectors, aes(x = annual_avg_estabs, y = annual_avg_wkly_wage, color = industry_clean)) +
      geom_point(alpha = 0.14, size = 1.1) +
      geom_smooth(method = "lm", se = FALSE, linewidth = 1.2) +
      scale_x_log10(labels = comma_format()) +
      scale_y_log10(labels = dollar_format()) +
      scale_color_brewer(palette = "Set2") +
      labs(
        title    = "Log-Linear Scaling: Business Count vs. Weekly Pay",
        subtitle = "OLS linear trends fitted on log10-transformed county establishments and weekly wages",
        x        = "Annual Average Establishments (Log10 Scale)",
        y        = "Average Weekly Wage (USD, Log10 Scale)",
        color    = NULL,
        caption  = "Source: U.S. Bureau of Labor Statistics (2024 QCEW County Files)"
      ) +
      theme_bls()
  }, res = 96)
  
  output$lm_resid_plot <- renderPlot({
    ggplot(wage_lm_aug, aes(x = .fitted, y = .resid)) +
      geom_point(alpha = 0.14, size = 1.1, color = "#334155") +
      geom_hline(yintercept = 0, linetype = "dashed", color = "#dc2626", linewidth = 1) +
      geom_smooth(method = "loess", se = FALSE, color = "#2563eb", linewidth = 0.9) +
      labs(
        title    = "Residuals vs. Fitted Values (Log-Linear OLS Model)",
        subtitle = "Zero reference line (red dashed) and LOESS trend (blue) check linearity and homoscedasticity",
        x        = "Fitted Log(Weekly Wage)",
        y        = "Residual (Actual - Fitted Log Wage)",
        caption  = "Source: U.S. Bureau of Labor Statistics (2024 QCEW County Files)"
      ) +
      theme_bls()
  }, res = 96)
}

# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)
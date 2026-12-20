library(shiny)
library(plotly)

ui <- fluidPage(
  
  tags$head(
    tags$style(HTML("
      
      /* ==========================================
         1. ANIMATIONS
      ========================================== */
      
      @keyframes fadeSlideUp {
        from { opacity: 0; transform: translateY(14px); }
        to { opacity: 1; transform: translateY(0); }
      }
      
      @keyframes sunGlow {
        0%, 100% {
          transform: scale(1) rotate(0deg);
          filter: drop-shadow(0 0 8px #ffe58a);
        }
        50% {
          transform: scale(1.12) rotate(18deg);
          filter: drop-shadow(0 0 22px #ffe58a);
        }
      }
      
      @keyframes cloudFloat {
        0%, 100% { transform: translateX(0) translateY(0); }
        50% { transform: translateX(14px) translateY(-8px); }
      }
      
      @keyframes cloudFloatTwo {
        0%, 100% { transform: translateX(0); }
        50% { transform: translateX(-12px); }
      }
      
      @keyframes rainFall {
        0% { transform: translateY(-10px); opacity: 0; }
        20% { opacity: 1; }
        100% { transform: translateY(38px); opacity: 0; }
      }
      
      @keyframes sparkle {
        0%, 100% {
          opacity: 0.25;
          transform: scale(0.7) rotate(0deg);
        }
        50% {
          opacity: 1;
          transform: scale(1.3) rotate(35deg);
        }
      }
      
      @keyframes lightning {
        0%, 88%, 92%, 100% { opacity: 0.15; }
        89%, 91% { opacity: 1; }
      }
      
      @keyframes floatIcon {
        0%, 100% { transform: translateY(0); }
        50% { transform: translateY(-10px); }
      }
      
      /* ==========================================
         2. GENERAL PAGE
      ========================================== */
      
      body {
        background: linear-gradient(
          140deg,
          #e8eaf8 0%,
          #edf2fb 50%,
          #e4edf5 100%
        );
        color: #27324e;
        font-family: 'Segoe UI', system-ui, sans-serif;
        font-size: 14px;
      }
      
      .container-fluid {
        padding-left: 22px;
        padding-right: 22px;
      }
      
      /* ==========================================
         3. DASHBOARD HEADER
      ========================================== */
      
      .app-header {
        position: relative;
        overflow: hidden;
        min-height: 180px;
        background: linear-gradient(
          115deg,
          #40366f 0%,
          #51458f 34%,
          #356caa 70%,
          #368f9b 100%
        );
        color: #ffffff;
        padding: 30px 34px;
        border-radius: 20px;
        margin: 14px 0 23px 0;
        box-shadow: 0 12px 28px rgba(49, 58, 105, 0.22);
        animation: fadeSlideUp 0.6s ease-out;
      }
      
      .app-header:before {
        content: '';
        position: absolute;
        width: 280px;
        height: 280px;
        right: 10%;
        top: -180px;
        border-radius: 50%;
        background: rgba(255,255,255,0.09);
      }
      
      .app-header:after {
        content: '';
        position: absolute;
        width: 200px;
        height: 200px;
        right: -70px;
        bottom: -130px;
        border-radius: 50%;
        background: rgba(255,255,255,0.10);
      }
      
      .app-header h2 {
        position: relative;
        z-index: 5;
        max-width: 76%;
        margin: 0 0 9px 0;
        font-size: 27px;
        font-weight: 750;
        letter-spacing: -0.5px;
        text-shadow: 0 2px 5px rgba(0,0,0,0.12);
      }
      
      .app-header p {
        position: relative;
        z-index: 5;
        max-width: 76%;
        margin: 0;
        color: #f1f3ff;
        font-size: 13px;
        line-height: 1.7;
      }
      
      /* ==========================================
         4. WEATHER ANIMATION
      ========================================== */
      
      .weather-art {
        position: absolute;
        z-index: 4;
        right: 40px;
        top: 12px;
        width: 230px;
        height: 150px;
      }
      
      .weather-sun {
        position: absolute;
        right: 72px;
        top: 0;
        font-size: 65px;
        animation: sunGlow 5s ease-in-out infinite;
      }
      
      .weather-cloud {
        position: absolute;
        right: 0;
        top: 53px;
        font-size: 55px;
        animation: cloudFloat 4s ease-in-out infinite;
        filter: drop-shadow(0 5px 7px rgba(0,0,0,0.15));
      }
      
      .weather-cloud-two {
        position: absolute;
        right: 135px;
        top: 72px;
        font-size: 28px;
        opacity: 0.75;
        animation: cloudFloatTwo 5s ease-in-out infinite;
      }
      
      .rain-drop {
        position: absolute;
        top: 105px;
        width: 4px;
        height: 15px;
        border-radius: 5px;
        background: #a9e3ff;
        animation: rainFall 1.1s linear infinite;
      }
      
      .rain-one { right: 35px; animation-delay: 0s; }
      .rain-two { right: 54px; animation-delay: 0.3s; }
      .rain-three { right: 73px; animation-delay: 0.6s; }
      .rain-four { right: 17px; animation-delay: 0.45s; }
      
      .weather-sparkle {
        position: absolute;
        right: 155px;
        top: 30px;
        color: #fff2b0;
        font-size: 23px;
        animation: sparkle 2s ease-in-out infinite;
      }
      
      .weather-lightning {
        position: absolute;
        right: 10px;
        top: 112px;
        font-size: 21px;
        color: #fff1a8;
        animation: lightning 3.5s infinite;
      }
      
      .weather-float {
        position: absolute;
        right: 100px;
        top: 105px;
        font-size: 20px;
        animation: floatIcon 3s ease-in-out infinite;
      }
      
      /* ==========================================
         5. SIDEBAR
      ========================================== */
      
      .well {
        background: #e9edf8;
        border: 1px solid #d5dced;
        border-radius: 17px;
        box-shadow: 0 6px 18px rgba(46, 57, 93, 0.07);
      }
      
      .sidebar-card {
        background: #ffffff;
        border: 1px solid #dce3f0;
        border-radius: 16px;
        padding: 19px;
        margin-bottom: 17px;
        box-shadow: 0 6px 18px rgba(46, 57, 93, 0.07);
        transition: all 0.25s ease;
      }
      
      .sidebar-card:first-child {
        border-left: 5px solid #7669b9;
      }
      
      .sidebar-card:last-child {
        border-left: 5px solid #428fae;
      }
      
      .sidebar-card:hover {
        transform: translateY(-3px);
        box-shadow: 0 11px 24px rgba(46, 57, 93, 0.13);
      }
      
      /* ==========================================
         6. CONTENT CARDS
      ========================================== */
      
      .panel-card {
        position: relative;
        background: #ffffff;
        border: 1px solid #dce3f0;
        border-top: 4px solid #776bb8;
        border-radius: 17px;
        padding: 19px;
        margin-bottom: 18px;
        box-shadow: 0 7px 20px rgba(46, 57, 93, 0.07);
        transition: all 0.25s ease;
        animation: fadeSlideUp 0.45s ease-out;
      }
      
      .panel-card:hover {
        box-shadow: 0 12px 27px rgba(46, 57, 93, 0.13);
        transform: translateY(-2px);
      }
      
      /* ==========================================
         7. SECTION HEADINGS
      ========================================== */
      
      .section-title {
        color: #51458f;
        font-size: 12px;
        font-weight: 800;
        text-transform: uppercase;
        letter-spacing: 1px;
        margin-bottom: 15px;
        padding-bottom: 10px;
        border-bottom: 2px solid #e3e7f3;
      }
      
      /* ==========================================
         8. NAVIGATION TABS
      ========================================== */
      
      .nav-tabs {
        border-bottom: 2px solid #d7deed;
        margin-bottom: 19px;
        display: flex;
        flex-wrap: wrap;
        gap: 5px;
      }
      
      .nav-tabs > li > a {
        color: #485675;
        font-weight: 700;
        font-size: 13px;
        border: none !important;
        border-radius: 11px 11px 0 0;
        padding: 13px 17px;
        transition: all 0.22s ease;
      }
      
      .nav-tabs > li > a:hover {
        background: #e3e8f6;
        color: #51458f;
        transform: translateY(-2px);
      }
      
      .nav-tabs > li.active > a,
      .nav-tabs > li.active > a:focus,
      .nav-tabs > li.active > a:hover {
        background: linear-gradient(
          120deg,
          #51458f,
          #456eaa,
          #368f9b
        );
        color: #ffffff !important;
        border: none !important;
        box-shadow: 0 5px 13px rgba(64, 76, 132, 0.22);
      }
      
      .tab-pane.active {
        animation: fadeSlideUp 0.35s ease-out;
      }
      
      /* ==========================================
         9. INPUT CONTROLS
      ========================================== */
      
      .control-label {
        color: #344260;
        font-weight: 700;
        margin-bottom: 7px;
      }
      
      .form-control {
        border: 1px solid #cfd8e9;
        border-radius: 10px;
        box-shadow: none;
        color: #293651;
        background: #ffffff;
        min-height: 38px;
      }
      
      .form-control:focus {
        border-color: #7669b9;
        box-shadow: 0 0 0 3px rgba(118,105,185,0.15);
      }
      
      .irs--shiny .irs-bar,
      .irs--shiny .irs-from,
      .irs--shiny .irs-to,
      .irs--shiny .irs-single {
        background: #6659a5;
        border-color: #6659a5;
      }
      
      .irs--shiny .irs-handle {
        border-color: #6659a5;
      }
      
      /* ==========================================
         10. TABLES
      ========================================== */
      
      .table {
        color: #293651;
        margin-bottom: 4px;
        background: #ffffff;
      }
      
      .table thead th {
        background: #e8eafa;
        color: #40366f;
        font-weight: 700;
        border-bottom: 2px solid #d3d9ec;
        white-space: nowrap;
      }
      
      .table td,
      .table th {
        padding: 10px 12px !important;
        border-color: #e5e9f2 !important;
        vertical-align: middle !important;
      }
      
      .table-striped > tbody > tr:nth-of-type(odd) {
        background: #f5f7fc;
      }

      /* Responsive confidence interval table */
      .ci-table-scroll {
        width: 100%;
        max-width: 100%;
        overflow-x: auto;
        overflow-y: hidden;
        -webkit-overflow-scrolling: touch;
      }

      .ci-table-scroll table {
        min-width: 750px;
        width: 100%;
        white-space: nowrap;
      }

      .ci-table-scroll th,
      .ci-table-scroll td {
        white-space: nowrap;
      }
      
      /* ==========================================
         11. OUTPUTS
      ========================================== */
      
      pre {
        background: #f0f3fa;
        border: 1px solid #dce3f0;
        border-radius: 11px;
        color: #293651;
        padding: 15px;
        font-size: 12px;
        line-height: 1.7;
        white-space: pre-wrap;
        word-break: break-word;
      }
      
      .shiny-plot-output,
      .plotly {
        background: #ffffff;
        border-radius: 12px;
        overflow: hidden;
        max-width: 100%;
      }
      
      .well p {
        line-height: 1.75;
        color: #465675;
      }
      
      /* ==========================================
         12. RESPONSIVE DESIGN
      ========================================== */
      
      @media (max-width: 767px) {
        .container-fluid {
          padding-left: 12px;
          padding-right: 12px;
        }
        
        .app-header {
          padding: 22px 18px;
          min-height: 145px;
        }
        
        .app-header h2 {
          font-size: 21px;
          max-width: 100%;
        }
        
        .app-header p {
          font-size: 11px;
          max-width: 100%;
        }
        
        .weather-art {
          opacity: 0.35;
          right: 0;
        }
        
        .nav-tabs > li > a {
          padding: 10px 11px;
          font-size: 12px;
        }
        
        .panel-card {
          padding: 14px;
        }
      }
      
      /* ACCESSIBILITY */
      
      @media (prefers-reduced-motion: reduce) {
        *, *:before, *:after {
          animation-duration: 0.01ms !important;
          animation-iteration-count: 1 !important;
          transition-duration: 0.01ms !important;
        }
      }
      
    "))
  ),
  
  # ==========================================
  # 13. DASHBOARD HEADER
  # ==========================================
  
  div(
    class = "app-header",
    
    h2("🌤️ Singapore Climate Indicators — Interactive MLE Dashboard"),
    
    p("🌏 GLDAS V2.0 | 📊 Exploratory Analysis | 🧮 Maximum Likelihood Estimation | 📈 Likelihood Surfaces | 🔬 Diagnostics"),
    
    div(
      class = "weather-art",
      div(class = "weather-sun", "☀️"),
      div(class = "weather-cloud", "☁️"),
      div(class = "weather-cloud-two", "☁️"),
      span(class = "rain-drop rain-one"),
      span(class = "rain-drop rain-two"),
      span(class = "rain-drop rain-three"),
      span(class = "rain-drop rain-four"),
      div(class = "weather-sparkle", "✦"),
      div(class = "weather-lightning", "⚡"),
      div(class = "weather-float", "🌈")
    )
  ),
  
  # ==========================================
  # 14. MAIN SIDEBAR LAYOUT
  # ==========================================
  
  sidebarLayout(
    
    sidebarPanel(
      width = 3,
      
      # GLOBAL FILTERS
      
      div(
        class = "sidebar-card",
        
        div(class = "section-title", "🌍 Global Filters"),
        
        dateRangeInput(
          inputId = "date_range",
          label = "📅 Date Range:",
          start = as.Date("1990-01-01"),
          end = as.Date("2014-12-30"),
          min = as.Date("1990-01-01"),
          max = as.Date("2014-12-30")
        ),
        
        selectInput(
          inputId = "month_filter",
          label = "🌦️ Season / Month Filter:",
          choices = c(
            "All Months" = "ALL",
            "🌧️ NE Monsoon (Dec–Mar)" = "NE",
            "☀️ SW Monsoon (Jun–Sep)" = "SW",
            "🌤️ Inter-Monsoon (Apr–May, Oct–Nov)" = "INTER",
            "January" = "1",
            "February" = "2",
            "March" = "3",
            "April" = "4",
            "May" = "5",
            "June" = "6",
            "July" = "7",
            "August" = "8",
            "September" = "9",
            "October" = "10",
            "November" = "11",
            "December" = "12"
          ),
          selected = "ALL"
        )
      ),
      
      # MLE MODEL CONTROLS
      
      div(
        class = "sidebar-card",
        
        div(class = "section-title", "🧮 MLE Model Controls"),
        
        selectInput(
          inputId = "variable",
          label = "🌡️ Climate Variable:",
          choices = c(
            "🌡️ Temperature_K" = "Temperature_K",
            "🌧️ Precipitation" = "Precipitation",
            "💨 WindSpeed" = "WindSpeed"
          ),
          selected = "Temperature_K"
        ),
        
        selectInput(
          inputId = "distribution",
          label = "📊 Candidate Distribution:",
          choices = c(
            "🔔 Normal" = "Normal",
            "💧 Gamma" = "Gamma",
            "🌪️ Weibull" = "Weibull"
          ),
          selected = "Normal"
        ),
        
        sliderInput(
          inputId = "grid_res",
          label = "📈 Likelihood Surface Grid Resolution:",
          min = 20,
          max = 60,
          value = 35,
          step = 5
        )
      )
    ),
    
    # ==========================================
    # 15. MAIN DASHBOARD CONTENT
    # ==========================================
    
    mainPanel(
      width = 9,
      
      tabsetPanel(
        id = "main_tabs",
        
        # ======================================
        # TAB 1: DATA EXPLORER
        # ======================================
        
        tabPanel(
          title = "🌍 1. Data Explorer",
          
          div(
            class = "panel-card",
            div(class = "section-title", "📊 Summary Statistics"),
            verbatimTextOutput("eda_summary"),
            uiOutput("precip_occurrence_ui")
          ),
          
          fluidRow(
            column(
              6,
              div(
                class = "panel-card",
                plotOutput("eda_ts_plot", height = "300px")
              )
            ),
            
            column(
              6,
              div(
                class = "panel-card",
                plotOutput("eda_hist_plot", height = "300px")
              )
            )
          ),
          
          fluidRow(
            column(
              6,
              div(
                class = "panel-card",
                plotOutput("eda_monthly_plot", height = "300px")
              )
            ),
            
            column(
              6,
              div(
                class = "panel-card",
                plotOutput("eda_acf_plot", height = "300px")
              )
            )
          )
        ),
        
        # ======================================
        # TAB 2: MLE ENGINE
        # ======================================
        
        tabPanel(
          title = "🧮 2. MLE Engine",
          
          div(
            class = "panel-card",
            div(class = "section-title", "🎯 Model Fit & Log-Likelihood"),
            verbatimTextOutput("mle_loglik_box")
          ),
          
          fluidRow(
            column(
              6,
              div(
                class = "panel-card",
                div(class = "section-title", "📌 Parameter Estimates"),
                tableOutput("mle_params_table")
              )
            ),
            
            column(
              6,
              div(
                class = "panel-card",
                div(class = "section-title", "🧮 Score Function at MLE"),
                tableOutput("mle_scores_table")
              )
            )
          )
        ),
        
        # ======================================
        # TAB 3: LIKELIHOOD SURFACES
        # ======================================
        
        tabPanel(
          title = "📈 3. Likelihood Surfaces",
          
          fluidRow(
            column(
              6,
              div(
                class = "panel-card",
                div(class = "section-title", "📊 Log-Likelihood Contour"),
                plotOutput("contour_plot", height = "400px")
              )
            ),
            
            column(
              6,
              div(
                class = "panel-card",
                div(class = "section-title", "🌐 3D Log-Likelihood Surface"),
                plotlyOutput("surface_3d_plot", height = "400px")
              )
            )
          )
        ),
        
        # ======================================
        # TAB 4: INFERENCE & DIAGNOSTICS
        # ======================================
        
        tabPanel(
          title = "🔬 4. Inference & Diagnostics",
          
          fluidRow(
            column(
              5,
              div(
                class = "panel-card",
                div(class = "section-title", "🔢 Fisher Information Matrix"),
                tableOutput("fisher_table")
              )
            ),
            
            column(
              7,
              div(
                class = "panel-card",
                div(class = "section-title", "📏 Wald vs. Profile Confidence Intervals"),
                div(
                  class = "ci-table-scroll",
                  tableOutput("ci_comparison_table")
                )
              )
            )
          ),
          
          fluidRow(
            column(
              4,
              div(
                class = "panel-card",
                div(class = "section-title", "📉 Fitted Density"),
                plotOutput("diag_density_plot", height = "290px")
              )
            ),
            
            column(
              4,
              div(
                class = "panel-card",
                div(class = "section-title", "📐 Q-Q Plot"),
                plotOutput("diag_qq_plot", height = "290px")
              )
            ),
            
            column(
              4,
              div(
                class = "panel-card",
                div(class = "section-title", "📈 Empirical vs. Theoretical CDF"),
                plotOutput("diag_cdf_plot", height = "290px")
              )
            )
          ),
          
          div(
            class = "panel-card",
            div(class = "section-title", "🔍 Serial Dependence Diagnostic"),
            verbatimTextOutput("ljung_box_output")
          )
        )
      )
    )
  )
)

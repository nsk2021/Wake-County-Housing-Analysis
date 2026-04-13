# Wake County Housing Dashboard - R Shiny
# app.R

library(shiny)
library(shinydashboard)
library(ggplot2)
library(dplyr)
library(tidyr)
library(scales)
library(plotly)

# ── THEME ──────────────────────────────────────────────────────────────────────
NAVY   <- "#042C53"
BLUE   <- "#185FA5"
LTBLUE <- "#E6F1FB"
TEAL   <- "#0F6E56"
LTTEAL <- "#E1F5EE"
CORAL  <- "#D85A30"
AMBER  <- "#BA7517"
RED    <- "#A32D2D"
GREEN  <- "#1D9E75"
GRAY   <- "#888780"
LGRAY  <- "#F1EFE8"

theme_wake <- function() {
  theme_minimal(base_size = 12) +
    theme(
      plot.title       = element_text(color = NAVY,  face = "bold", size = 13),
      plot.subtitle    = element_text(color = GRAY,  size = 10),
      axis.title       = element_text(color = GRAY,  size = 10),
      axis.text        = element_text(color = "#5F5E5A", size = 9),
      panel.grid.major = element_line(color = "#D3D1C7", linewidth = 0.4, linetype = "dashed"),
      panel.grid.minor = element_blank(),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background  = element_rect(fill = "white", color = NA),
      legend.title     = element_blank(),
      legend.text      = element_text(color = "#5F5E5A", size = 9),
      legend.position  = "bottom",
      strip.text       = element_text(color = NAVY, face = "bold", size = 10)
    )
}

# ── DATA ───────────────────────────────────────────────────────────────────────

# Demographics
pop_time <- data.frame(
  year = 2015:2025,
  wake = c(1023620,1049825,1073497,1093379,1114114,1130903,1153051,1173034,1200630,1229475,1257235),
  nc_pct  = c(0,1.11,2.11,3.13,4.09,4.90,6.05,7.46,9.13,10.94,12.40),
  wake_pct= c(0,2.56,4.87,6.81,8.84,10.48,12.64,14.60,17.29,20.11,22.82)
)

income_dist <- data.frame(
  band  = c("<$20K","$20-35K","$35-50K","$50-75K","$75-100K","$100-150K","$150K+"),
  y2014 = c(11.9,12.6,12.8,17.9,13.2,16.7,14.8),
  y2024 = c(7.1, 6.9, 8.3,13.5,11.8,19.1,33.3)
)
income_dist$band <- factor(income_dist$band, levels = income_dist$band)

net_hh <- data.frame(
  band = c("<$20K","$20-35K","$35-50K","$50-75K","$75-100K","$100-150K","$150K+"),
  change = c(-9976,-13200,-7177,-1531,7043,28585,100784)
)
net_hh$band <- factor(net_hh$band, levels = net_hh$band)
net_hh$dir  <- ifelse(net_hh$change < 0, "Decline", "Growth")

age_cohorts <- data.frame(
  group  = c("Under 18","18-24","25-35","35-64","65+"),
  y2014  = c(242832,90988,142296,388187,88210),
  y2024  = c(271179,104796,172434,478324,151920)
)
age_cohorts$pct <- (age_cohorts$y2024 - age_cohorts$y2014) / age_cohorts$y2014 * 100
age_cohorts$group <- factor(age_cohorts$group, levels = age_cohorts$group)

hh_size <- data.frame(
  size = c("1 Person","2 People","3 People","4 People","5 People","6 People","7+"),
  y2014= c(95528,114124,60858,54062,20572,6962,3541),
  y2024= c(123818,160321,75184,64691,25460,7632,3069)
)
hh_size$size <- factor(hh_size$size, levels = hh_size$size)

# Housing Supply
permits <- data.frame(
  year = 2014:2024,
  sf   = c(6158,6796,6987,7913,7947,7585,8337,9566,8881,9114,9620),
  mf   = c(3967,3293,4063,3422,4717,2166,4261,7422,9080,8275,5628)
)

vacancy <- data.frame(
  year = 2014:2024,
  wake = c(3.58,3.12,2.83,2.82,2.81,2.74,2.77,2.87,3.77,3.85,3.72),
  nc   = c(4.06,3.81,3.62,3.49,3.36,3.22,3.07,2.99,3.00,2.96,3.01)
)

rental_deficit <- data.frame(
  band    = c("<$20K","<$35K","<$50K","<$75K","<$100K","<$150K"),
  deficit = c(-16774,-26037,-24468,3325,31732,14781)
)
rental_deficit$band <- factor(rental_deficit$band, levels = rental_deficit$band)
rental_deficit$dir  <- ifelse(rental_deficit$deficit < 0, "Deficit", "Surplus")

per100 <- data.frame(
  band = c("<$20K","<$35K","<$50K","<$75K","<$100K","<$150K"),
  val  = c(16,33,60,104,127,110)
)
per100$band <- factor(per100$band, levels = per100$band)
per100$status <- ifelse(per100$val < 100, "Below Parity", "At or Above Parity")

invest <- data.frame(
  year  = 2014:2024,
  rental= c(0,1.9,.525,2.3,3.5,9.1,9.7,24,7.9,19,24),
  own   = c(0,0,.076,.032,.084,.135,.350,.077,.080,1.2,4.4)
)

units_built <- data.frame(
  year  = 2014:2024,
  rental= c(0,136,42,114,192,576,816,908,263,823,1315),
  own   = c(0,0,3,3,6,17,4,5,4,23,90)
)

# Homeownership
homerate <- data.frame(
  year = 2014:2024,
  wake = c(64.88,64.19,63.44,64.09,63.91,63.90,63.88,64.30,64.33,64.43,64.12),
  nc   = c(65.78,65.13,64.78,64.99,65.04,65.21,65.73,65.94,66.21,66.37,66.63)
)

homevals <- data.frame(
  year = 2014:2024,
  wake = c(229200,234000,241600,250700,265800,281700,301600,324500,385700,422800,461300),
  nc   = c(153600,154900,157100,161000,165900,172500,182100,197500,234900,259400,288900)
)

own_by_race <- data.frame(
  race = c("White","Asian","Hispanic/Latino","Other","Black"),
  wake = c(71.4, 72.04, 49.94, 50.98, 45.47),
  nc   = c(74.79, 67.13, 52.07, 54.82, 47.50)
)

own_by_income <- data.frame(
  band = c("<$20K","$20-35K","$35-50K","$50-75K","$75-100K","$100-150K","$150K+"),
  wake = c(38.63,39.56,43.75,48.70,54.63,69.71,86.06),
  nc   = c(43.62,53.02,55.02,62.45,69.35,78.21,88.49)
)
own_by_income$band <- factor(own_by_income$band, levels = own_by_income$band)

owner_burden <- data.frame(
  band = rep(c("<$20K","$20-35K","$35-50K","$50-75K","$75-100K","$100-150K","$150K+"),3),
  year = rep(c("2014","2019","2024"), each=7),
  scb  = c(66.38,29.02,11.18,4.18,1.12,0.36,0.09,
           66.58,27.92,10.64,3.26,0.80,0.38,0.07,
           80.67,39.28,19.61,7.77,1.95,0.97,0.16),
  cb   = c(17.52,30.55,40.33,22.72,9.98,4.21,1.74,
           19.61,30.38,32.95,18.17,11.13,4.03,0.75,
           12.72,22.79,33.71,26.61,17.60,8.67,1.66)
)
owner_burden$band <- factor(owner_burden$band, levels = c("<$20K","$20-35K","$35-50K","$50-75K","$75-100K","$100-150K","$150K+"))

# Rental Affordability
rent_trend <- data.frame(
  year = 2015:2024,
  wake = c(1104,1132,1176,1220,1273,1312,1535,1634,1641,1648),
  nc   = c(797, 816, 844, 877, 907, 932, 988,1093,1162,1228)
)

rent_vs_inc <- data.frame(
  year   = 2015:2024,
  income = c(40068,42431,44819,46981,49439,51200,53128,57972,61376,65172),
  req    = c(44160,45280,47040,48800,50920,52480,61400,65360,65640,65920)
)

burden_by_inc <- data.frame(
  band = rep(c("<$20K","$20-35K","$35-50K","$50-75K","$75-100K","$100K+"),3),
  year = rep(c("2014","2019","2024"), each=6),
  rate = c(93.4,80.4,34.5,9.8,2.7,1.2,
           91.0,89.4,55.5,19.2,3.0,1.0,
           96.0,94.7,88.9,55.8,20.8,4.1)
)
burden_by_inc$band <- factor(burden_by_inc$band, levels = c("<$20K","$20-35K","$35-50K","$50-75K","$75-100K","$100K+"))

evictions <- data.frame(
  year   = 2019:2023,
  orders = c(5774,2489,2839,5263,6580),
  warns  = c(41240,18871,19275,18701,38830)
)

edu_rent <- data.frame(
  cat = c("No HS Diploma","HS Diploma","Median Rent","College Degree","Grad Degree"),
  val = c(771,1015,1652,2014,2321),
  type= c("Below median","Below median","Median Rent","Above median","Above median")
)
edu_rent$cat <- factor(edu_rent$cat, levels = edu_rent$cat)

# ── UI ─────────────────────────────────────────────────────────────────────────
header <- dashboardHeader(
  title = tags$span(
    style = "font-weight:700; font-size:16px; color:white;",
    "Wake County Housing Dashboard"
  ),
  titleWidth = 320
)

sidebar <- dashboardSidebar(
  width = 220,
  sidebarMenu(
    menuItem("Overview",          tabName = "overview",    icon = icon("chart-bar")),
    menuItem("Demographics",      tabName = "demo",        icon = icon("users")),
    menuItem("Housing Supply",    tabName = "supply",      icon = icon("building")),
    menuItem("Homeownership",     tabName = "homeown",     icon = icon("house")),
    menuItem("Rental Affordability", tabName = "rental",  icon = icon("key"))
  ),
  tags$div(
    style = "padding:15px 15px 0; color:#B5D4F4; font-size:11px;",
    tags$p(tags$b("Data Sources")),
    tags$p("U.S. Census Bureau ACS/PEP"),
    tags$p("Wake County HACR"),
    tags$p("Zillow | HMDA | HUD"),
    tags$p(style="margin-top:10px;color:#888780;", "Analysis Period: 2014-2025")
  )
)

# KPI value box helper
kpi <- function(val, label, icon_name, col) {
  valueBox(val, label, icon = icon(icon_name), color = col, width = 3)
}

body <- dashboardBody(
  tags$head(tags$style(HTML(paste0("
    .skin-blue .main-header .logo { background-color:", NAVY, "; }
    .skin-blue .main-header .navbar { background-color:", NAVY, "; }
    .skin-blue .main-sidebar { background-color: #1a2e45; }
    .skin-blue .main-sidebar .sidebar .sidebar-menu .active > a { background-color:", BLUE, "; }
    .skin-blue .main-sidebar .sidebar .sidebar-menu > li > a { color: #B5D4F4; }
    .content-wrapper { background-color: #f7f7f5; }
    .box { border-top: 3px solid ", BLUE, "; }
    .box.box-primary { border-top-color: ", NAVY, "; }
    .small-box { border-radius: 6px; }
    .value-box-insight { background:", LTTEAL, "; border-left: 4px solid ", TEAL, ";
      padding: 12px 14px; border-radius: 4px; margin-bottom: 10px; font-size: 13px; color: #2C2C2A; }
    .insight-label { font-weight: 700; color:", TEAL, "; font-size:12px; }
    h4.section-title { color:", NAVY, "; font-weight:700; border-bottom: 2px solid ", LTBLUE, ";
      padding-bottom:6px; margin-bottom:14px; }
  ")))),

  tabItems(

    # ── OVERVIEW ───────────────────────────────────────────────────────────────
    tabItem(tabName = "overview",
      fluidRow(
        valueBox("1.26M",    "Population (2025)",            icon("users"),          color = "blue"),
        valueBox("$461K",    "Median Home Value (2024)",     icon("house"),          color = "orange"),
        valueBox("$1,648",   "Median Rent (2024)",           icon("key"),            color = "red"),
        valueBox("64.1%",    "Homeownership Rate (2024)",    icon("chart-line"),     color = "teal")
      ),
      fluidRow(
        valueBox("-67K",     "Rental Unit Deficit (<$50K)",  icon("triangle-exclamation"), color = "red"),
        valueBox("7,086",    "Affordable Units Built",       icon("building"),       color = "green"),
        valueBox("26%",      "Renters Cost-Burdened",        icon("warning"),        color = "orange"),
        valueBox("+72%",     "Seniors Pop. Growth 2014-24",  icon("person"),         color = "purple")
      ),
      fluidRow(
        box(width = 12, title = "Key Findings", status = "primary", solidHeader = TRUE,
          tags$div(class = "value-box-insight",
            tags$span(class = "insight-label", "Income Polarization: "),
            "The share of households earning $150K+ doubled from 14.8% to 33.3% between 2014 and 2024. Wake County lost approximately 31,000 households earning below $50K, indicating displacement rather than universal income growth."
          ),
          tags$div(class = "value-box-insight",
            tags$span(class = "insight-label", "Rental Crisis: "),
            "Only 16 affordable units exist per 100 renter households earning under $20K. The aggregate rental deficit totals 67,000 units below $50K income. Cost burden rates for $35-50K renters rose from 34.5% to 88.9% in a decade."
          ),
          tags$div(class = "value-box-insight",
            tags$span(class = "insight-label", "Homeownership Access: "),
            "Median home values rose 101% since 2014 while homeownership rates remained flat near 64%. Black homeownership in Wake County (45%) trails White homeownership (71%) by 26 percentage points."
          ),
          tags$div(class = "value-box-insight",
            tags$span(class = "insight-label", "Affordable Stock at Risk: "),
            "Up to 6,800 deed-restricted affordable homes could lose restrictions by 2040, which would more than erase current production gains. Preservation must be treated as urgently as new unit delivery."
          )
        )
      )
    ),

    # ── DEMOGRAPHICS ───────────────────────────────────────────────────────────
    tabItem(tabName = "demo",
      h4("Demographics Analysis", class = "section-title"),
      fluidRow(
        box(width = 6, title = "Population Growth (Cumulative %)", solidHeader = TRUE, status = "primary",
          plotlyOutput("p_pop_growth", height = "300px")
        ),
        box(width = 6, title = "Age Cohort Growth 2014-2024 (New)", solidHeader = TRUE, status = "primary",
          plotlyOutput("p_age", height = "300px")
        )
      ),
      fluidRow(
        box(width = 6, title = "Household Income Distribution: 2014 vs 2024 (New)", solidHeader = TRUE, status = "primary",
          plotlyOutput("p_income_shift", height = "300px")
        ),
        box(width = 6, title = "Net HH Change by Income Band 2014-2024 (New)", solidHeader = TRUE, status = "primary",
          plotlyOutput("p_net_hh", height = "300px")
        )
      ),
      fluidRow(
        box(width = 12, title = "Household Size Distribution: 2014 vs 2024 (New)", solidHeader = TRUE, status = "primary",
          plotlyOutput("p_hh_size", height = "280px")
        )
      )
    ),

    # ── HOUSING SUPPLY ─────────────────────────────────────────────────────────
    tabItem(tabName = "supply",
      h4("Housing Supply Analysis", class = "section-title"),
      fluidRow(
        box(width = 6, title = "Building Permits Issued (Annual)", solidHeader = TRUE, status = "primary",
          plotlyOutput("p_permits", height = "300px")
        ),
        box(width = 6, title = "Vacant and Available Homes Rate (New)", solidHeader = TRUE, status = "primary",
          plotlyOutput("p_vacancy", height = "300px")
        )
      ),
      fluidRow(
        box(width = 6, title = "Rental Housing Deficit/Surplus by Income (New)", solidHeader = TRUE, status = "primary",
          plotlyOutput("p_deficit", height = "300px")
        ),
        box(width = 6, title = "Affordable Homes per 100 Renter HHs (New)", solidHeader = TRUE, status = "primary",
          plotlyOutput("p_per100", height = "300px")
        )
      ),
      fluidRow(
        box(width = 6, title = "Annual Affordable Housing Investment", solidHeader = TRUE, status = "primary",
          plotlyOutput("p_invest", height = "280px")
        ),
        box(width = 6, title = "New Affordable Units Delivered Annually", solidHeader = TRUE, status = "primary",
          plotlyOutput("p_units", height = "280px")
        )
      )
    ),

    # ── HOMEOWNERSHIP ──────────────────────────────────────────────────────────
    tabItem(tabName = "homeown",
      h4("Homeownership Analysis", class = "section-title"),
      fluidRow(
        box(width = 6, title = "Homeownership Rate 2014-2024", solidHeader = TRUE, status = "primary",
          plotlyOutput("p_homerate", height = "300px")
        ),
        box(width = 6, title = "Median Home Values 2014-2024", solidHeader = TRUE, status = "primary",
          plotlyOutput("p_homevals", height = "300px")
        )
      ),
      fluidRow(
        box(width = 6, title = "Homeownership Rate by Race/Ethnicity (New)", solidHeader = TRUE, status = "primary",
          plotlyOutput("p_own_race", height = "300px")
        ),
        box(width = 6, title = "Homeownership Rate by Income (New)", solidHeader = TRUE, status = "primary",
          plotlyOutput("p_own_inc", height = "300px")
        )
      ),
      fluidRow(
        box(width = 12,
          title = tags$span("Owner Cost Burden by Income Band: 2014 vs 2019 vs 2024 (New)"),
          solidHeader = TRUE, status = "primary",
          selectInput("burden_year", "Select Year:", choices = c("2014","2019","2024"), selected = "2024", width = "200px"),
          plotlyOutput("p_owner_burden", height = "300px")
        )
      )
    ),

    # ── RENTAL AFFORDABILITY ───────────────────────────────────────────────────
    tabItem(tabName = "rental",
      h4("Rental Affordability Analysis", class = "section-title"),
      fluidRow(
        box(width = 6, title = "Median Rent Trend 2015-2024", solidHeader = TRUE, status = "primary",
          plotlyOutput("p_rent_trend", height = "300px")
        ),
        box(width = 6, title = "Income Required vs. Median Renter Income (New)", solidHeader = TRUE, status = "primary",
          plotlyOutput("p_rent_inc", height = "300px")
        )
      ),
      fluidRow(
        box(width = 6, title = "Renter Cost Burden Rate by Income (New)", solidHeader = TRUE, status = "primary",
          plotlyOutput("p_burden_inc", height = "300px")
        ),
        box(width = 6, title = "Eviction Warnings and Orders 2019-2023 (New)", solidHeader = TRUE, status = "primary",
          plotlyOutput("p_evictions", height = "300px")
        )
      ),
      fluidRow(
        box(width = 12, title = "Affordable Rent by Education vs. Median Rent 2023 (New)", solidHeader = TRUE, status = "primary",
          plotlyOutput("p_edu_rent", height = "280px")
        )
      )
    )
  )
)

ui <- dashboardPage(header, sidebar, body, skin = "blue")

# ── SERVER ─────────────────────────────────────────────────────────────────────
server <- function(input, output, session) {

  gg2ly <- function(g) ggplotly(g, tooltip = "text") |> layout(legend = list(orientation="h", y=-0.15))

  # DEMOGRAPHICS
  output$p_pop_growth <- renderPlotly({
    df <- pop_time |> select(year, wake_pct, nc_pct) |>
      pivot_longer(-year, names_to="geo", values_to="pct") |>
      mutate(geo = recode(geo, wake_pct="Wake County", nc_pct="North Carolina"),
             label = paste0(geo,": +",round(pct,1),"%"))
    g <- ggplot(df, aes(year, pct, color=geo, text=label)) +
      geom_line(size=1.1) + geom_point(size=2) +
      scale_color_manual(values=c("Wake County"=BLUE,"North Carolina"=CORAL)) +
      scale_y_continuous(labels=function(x) paste0("+",x,"%")) +
      labs(x=NULL, y="% change since 2015") + theme_wake()
    gg2ly(g)
  })

  output$p_age <- renderPlotly({
    df <- age_cohorts |> mutate(text=paste0(group,": +",round(pct,1),"%"),
                                 fill=ifelse(group=="65+",CORAL,BLUE))
    g <- ggplot(df, aes(group, pct, fill=group, text=text)) +
      geom_col(width=0.6, show.legend=FALSE) +
      scale_fill_manual(values=setNames(df$fill, df$group)) +
      scale_y_continuous(labels=function(x) paste0(x,"%")) +
      labs(x=NULL, y="% change") + theme_wake()
    gg2ly(g)
  })

  output$p_income_shift <- renderPlotly({
    df <- income_dist |> pivot_longer(-band, names_to="year", values_to="pct") |>
      mutate(year=recode(year, y2014="2014", y2024="2024"),
             text=paste0(band," ",year,": ",round(pct,1),"%"))
    g <- ggplot(df, aes(band, pct, fill=year, text=text)) +
      geom_col(position="dodge", width=0.7) +
      scale_fill_manual(values=c("2014"=BLUE,"2024"=GREEN)) +
      scale_y_continuous(labels=function(x) paste0(x,"%")) +
      labs(x=NULL, y="Share of HHs") + theme_wake() +
      theme(axis.text.x=element_text(angle=30, hjust=1))
    gg2ly(g)
  })

  output$p_net_hh <- renderPlotly({
    df <- net_hh |> mutate(text=paste0(band,": ",format(change, big.mark=",")))
    g <- ggplot(df, aes(y=band, x=change, fill=dir, text=text)) +
      geom_col(width=0.6) +
      scale_fill_manual(values=c("Decline"=RED,"Growth"=GREEN)) +
      scale_x_continuous(labels=function(x) paste0(round(x/1000),K="K")) +
      geom_vline(xintercept=0, color=GRAY, linewidth=0.6) +
      labs(x="Net change in households", y=NULL) + theme_wake()
    gg2ly(g)
  })

  output$p_hh_size <- renderPlotly({
    df <- hh_size |> pivot_longer(-size, names_to="year", values_to="count") |>
      mutate(year=recode(year, y2014="2014", y2024="2024"),
             text=paste0(size," ",year,": ",format(count, big.mark=",")))
    g <- ggplot(df, aes(size, count/1000, fill=year, text=text)) +
      geom_col(position="dodge", width=0.7) +
      scale_fill_manual(values=c("2014"=BLUE,"2024"=GREEN)) +
      scale_y_continuous(labels=function(x) paste0(x,"K")) +
      labs(x=NULL, y="Households (thousands)") + theme_wake()
    gg2ly(g)
  })

  # SUPPLY
  output$p_permits <- renderPlotly({
    df <- permits |> pivot_longer(-year, names_to="type", values_to="units") |>
      mutate(type=recode(type, sf="Single-Family", mf="Multifamily"),
             text=paste0(type," ",year,": ",format(units, big.mark=",")))
    g <- ggplot(df, aes(year, units/1000, fill=type, text=text)) +
      geom_col(position="stack", width=0.7) +
      scale_fill_manual(values=c("Single-Family"=BLUE,"Multifamily"=TEAL)) +
      scale_y_continuous(labels=function(x) paste0(x,"K")) +
      labs(x=NULL, y="Permits issued (thousands)") + theme_wake()
    gg2ly(g)
  })

  output$p_vacancy <- renderPlotly({
    df <- vacancy |> pivot_longer(-year, names_to="geo", values_to="pct") |>
      mutate(geo=recode(geo, wake="Wake County", nc="North Carolina"),
             text=paste0(geo," ",year,": ",pct,"%"))
    g <- ggplot(df, aes(year, pct, color=geo, text=text)) +
      geom_line(size=1.1) + geom_point(size=2) +
      geom_hline(yintercept=5, color=AMBER, linetype="dashed", size=0.8) +
      scale_color_manual(values=c("Wake County"=BLUE,"North Carolina"=CORAL)) +
      scale_y_continuous(labels=function(x) paste0(x,"%")) +
      annotate("text", x=2018, y=5.2, label="Healthy rate (5%)", color=AMBER, size=3) +
      labs(x=NULL, y="% of housing stock") + theme_wake()
    gg2ly(g)
  })

  output$p_deficit <- renderPlotly({
    df <- rental_deficit |> mutate(text=paste0(band,": ",format(deficit, big.mark=",")))
    g <- ggplot(df, aes(band, deficit/1000, fill=dir, text=text)) +
      geom_col(width=0.6) +
      scale_fill_manual(values=c("Deficit"=RED,"Surplus"=GREEN)) +
      geom_hline(yintercept=0, color=GRAY, linewidth=0.6) +
      scale_y_continuous(labels=function(x) paste0(x,"K")) +
      labs(x="Income threshold", y="Units (thousands)") + theme_wake()
    gg2ly(g)
  })

  output$p_per100 <- renderPlotly({
    df <- per100 |> mutate(text=paste0(band,": ",val," per 100 HHs"))
    g <- ggplot(df, aes(band, val, fill=status, text=text)) +
      geom_col(width=0.6) +
      scale_fill_manual(values=c("Below Parity"=RED,"At or Above Parity"=GREEN)) +
      geom_hline(yintercept=100, color=AMBER, linetype="dashed", size=0.8) +
      annotate("text", x=2, y=106, label="Parity (100 per 100 HHs)", color=AMBER, size=3) +
      labs(x="Income threshold", y="Affordable homes per 100 renter HHs") + theme_wake()
    gg2ly(g)
  })

  output$p_invest <- renderPlotly({
    df <- invest |> pivot_longer(-year, names_to="type", values_to="amt") |>
      mutate(type=recode(type, rental="Rental", own="Ownership"),
             text=paste0(type," ",year,": $",round(amt,1),"M"))
    g <- ggplot(df, aes(year, amt, fill=type, text=text)) +
      geom_col(position="stack", width=0.7) +
      scale_fill_manual(values=c("Rental"=BLUE,"Ownership"=TEAL)) +
      scale_y_continuous(labels=function(x) paste0("$",x,"M")) +
      labs(x=NULL, y="Investment") + theme_wake()
    gg2ly(g)
  })

  output$p_units <- renderPlotly({
    df <- units_built |> pivot_longer(-year, names_to="type", values_to="units") |>
      mutate(type=recode(type, rental="Rental", own="Ownership"),
             text=paste0(type," ",year,": ",format(units, big.mark=",")))
    g <- ggplot(df, aes(year, units, fill=type, text=text)) +
      geom_col(position="stack", width=0.7) +
      scale_fill_manual(values=c("Rental"=BLUE,"Ownership"=TEAL)) +
      labs(x=NULL, y="Units") + theme_wake()
    gg2ly(g)
  })

  # HOMEOWNERSHIP
  output$p_homerate <- renderPlotly({
    df <- homerate |> pivot_longer(-year, names_to="geo", values_to="rate") |>
      mutate(geo=recode(geo, wake="Wake County", nc="North Carolina"),
             text=paste0(geo," ",year,": ",round(rate,1),"%"))
    g <- ggplot(df, aes(year, rate, color=geo, text=text)) +
      geom_line(size=1.1) + geom_point(size=2) +
      scale_color_manual(values=c("Wake County"=BLUE,"North Carolina"=CORAL)) +
      scale_y_continuous(limits=c(62,68), labels=function(x) paste0(x,"%")) +
      labs(x=NULL, y="% of households") + theme_wake()
    gg2ly(g)
  })

  output$p_homevals <- renderPlotly({
    df <- homevals |> pivot_longer(-year, names_to="geo", values_to="val") |>
      mutate(geo=recode(geo, wake="Wake County", nc="North Carolina"),
             text=paste0(geo," ",year,": $",format(val, big.mark=",")))
    g <- ggplot(df, aes(year, val/1000, color=geo, text=text)) +
      geom_line(size=1.1) + geom_point(size=2) +
      scale_color_manual(values=c("Wake County"=BLUE,"North Carolina"=CORAL)) +
      scale_y_continuous(labels=function(x) paste0("$",x,"K")) +
      labs(x=NULL, y="Median value") + theme_wake()
    gg2ly(g)
  })

  output$p_own_race <- renderPlotly({
    df <- own_by_race |> pivot_longer(-race, names_to="geo", values_to="rate") |>
      mutate(geo=recode(geo, wake="Wake County", nc="North Carolina"),
             text=paste0(race," - ",geo,": ",round(rate,1),"%"))
    g <- ggplot(df, aes(race, rate, fill=geo, text=text)) +
      geom_col(position="dodge", width=0.7) +
      scale_fill_manual(values=c("Wake County"=BLUE,"North Carolina"="#B5D4F4")) +
      scale_y_continuous(labels=function(x) paste0(x,"%")) +
      labs(x=NULL, y="% ownership rate") + theme_wake() +
      theme(axis.text.x=element_text(angle=20, hjust=1))
    gg2ly(g)
  })

  output$p_own_inc <- renderPlotly({
    df <- own_by_income |> pivot_longer(-band, names_to="geo", values_to="rate") |>
      mutate(geo=recode(geo, wake="Wake County", nc="North Carolina"),
             text=paste0(band," - ",geo,": ",round(rate,1),"%"))
    g <- ggplot(df, aes(band, rate, fill=geo, text=text)) +
      geom_col(position="dodge", width=0.7) +
      scale_fill_manual(values=c("Wake County"=BLUE,"North Carolina"="#B5D4F4")) +
      scale_y_continuous(labels=function(x) paste0(x,"%")) +
      labs(x=NULL, y="% ownership rate") + theme_wake() +
      theme(axis.text.x=element_text(angle=30, hjust=1))
    gg2ly(g)
  })

  output$p_owner_burden <- renderPlotly({
    df <- owner_burden |> filter(year == input$burden_year) |>
      pivot_longer(c(scb, cb), names_to="type", values_to="pct") |>
      mutate(type=recode(type, scb="Severely Cost-Burdened", cb="Cost-Burdened"),
             text=paste0(band," ",type,": ",round(pct,1),"%"))
    g <- ggplot(df, aes(band, pct, fill=type, text=text)) +
      geom_col(position="dodge", width=0.7) +
      scale_fill_manual(values=c("Severely Cost-Burdened"=RED,"Cost-Burdened"="#F5C4B3")) +
      scale_y_continuous(labels=function(x) paste0(x,"%")) +
      labs(x=NULL, y="% of owners") + theme_wake() +
      theme(axis.text.x=element_text(angle=30, hjust=1))
    gg2ly(g)
  })

  # RENTAL
  output$p_rent_trend <- renderPlotly({
    df <- rent_trend |> pivot_longer(-year, names_to="geo", values_to="rent") |>
      mutate(geo=recode(geo, wake="Wake County", nc="North Carolina"),
             text=paste0(geo," ",year,": $",format(rent, big.mark=",")))
    g <- ggplot(df, aes(year, rent, color=geo, text=text)) +
      geom_line(size=1.1) + geom_point(size=2) +
      scale_color_manual(values=c("Wake County"=BLUE,"North Carolina"=CORAL)) +
      scale_y_continuous(labels=dollar) +
      labs(x=NULL, y="Monthly rent") + theme_wake()
    gg2ly(g)
  })

  output$p_rent_inc <- renderPlotly({
    df <- rent_vs_inc |> pivot_longer(-year, names_to="series", values_to="val") |>
      mutate(series=recode(series, income="Median Renter Income", req="Income Required to Afford Median Rent"),
             text=paste0(series," ",year,": $",format(val, big.mark=",")))
    g <- ggplot(df, aes(year, val/1000, color=series, text=text)) +
      geom_line(size=1.1) + geom_point(size=2) +
      scale_color_manual(values=c("Median Renter Income"=GREEN,"Income Required to Afford Median Rent"=RED)) +
      scale_y_continuous(labels=function(x) paste0("$",x,"K")) +
      labs(x=NULL, y="Annual income") + theme_wake()
    gg2ly(g)
  })

  output$p_burden_inc <- renderPlotly({
    df <- burden_by_inc |> mutate(text=paste0(band," ",year,": ",round(rate,1),"% burdened"))
    g <- ggplot(df, aes(band, rate, fill=year, text=text)) +
      geom_col(position="dodge", width=0.7) +
      scale_fill_manual(values=c("2014"="#B5D4F4","2019"=BLUE,"2024"=NAVY)) +
      scale_y_continuous(labels=function(x) paste0(x,"%")) +
      labs(x=NULL, y="% cost-burdened") + theme_wake() +
      theme(axis.text.x=element_text(angle=20, hjust=1))
    gg2ly(g)
  })

  output$p_evictions <- renderPlotly({
    df <- evictions |> pivot_longer(-year, names_to="type", values_to="count") |>
      mutate(type=recode(type, orders="Eviction Orders", warns="Eviction Warnings"),
             text=paste0(type," ",year,": ",format(count, big.mark=",")))
    g <- ggplot(df, aes(factor(year), count/1000, fill=type, text=text)) +
      geom_col(position="stack", width=0.6) +
      scale_fill_manual(values=c("Eviction Orders"=RED,"Eviction Warnings"="#F5C4B3")) +
      scale_y_continuous(labels=function(x) paste0(x,"K")) +
      labs(x=NULL, y="Count (thousands)") + theme_wake()
    gg2ly(g)
  })

  output$p_edu_rent <- renderPlotly({
    df <- edu_rent |> mutate(text=paste0(cat,": $",format(val, big.mark=",")))
    g <- ggplot(df, aes(y=cat, x=val, fill=type, text=text)) +
      geom_col(width=0.6) +
      scale_fill_manual(values=c("Below median"=RED,"Median Rent"=GRAY,"Above median"=GREEN)) +
      geom_vline(xintercept=1652, color=GRAY, linetype="dashed", linewidth=0.8) +
      scale_x_continuous(labels=dollar) +
      labs(x="Monthly rent / affordable rent", y=NULL) + theme_wake()
    gg2ly(g)
  })
}

shinyApp(ui = ui, server = server)

# Wake County Housing Dashboard - R Shiny

## Setup

### 1. Install R packages
```r
install.packages(c(
  "shiny",
  "shinydashboard",
  "ggplot2",
  "dplyr",
  "tidyr",
  "scales",
  "plotly"
))
```

### 2. Run the dashboard
```r
# Option A: from R console
shiny::runApp("path/to/wake_county_shiny/")

# Option B: open app.R in RStudio and click "Run App"
```

### 3. Deploy to shinyapps.io (optional)
```r
install.packages("rsconnect")
library(rsconnect)
rsconnect::deployApp("path/to/wake_county_shiny/")
```

## Dashboard Sections

| Tab | Contents |
|-----|----------|
| Overview | KPI scorecard + 4 key findings |
| Demographics | Population growth, age cohorts, income polarization, HH size |
| Housing Supply | Permits, vacancy, rental deficit, affordable production |
| Homeownership | Rates, home values, equity gaps by race/income, owner burden |
| Rental Affordability | Rent trend, income vs. required, cost burden, evictions, education gap |

## Data Sources
- U.S. Census Bureau ACS 1-Year Estimates
- U.S. Census Bureau Population Estimates Program (PEP)
- Building Permits Survey (BPS) via HUD SOCDS
- Zillow Home Value Index and Rent Data
- Home Mortgage Disclosure Act (HMDA) via CFPB
- Wake County HACR Affordable Housing Development Program
- HR&A Advisors Wake County Snapshot View, April 2026

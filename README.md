# Global Institutions & Public Opinion Analysis

An interactive R Shiny app exploring the relationship between institutional confidence and corruption perception across 77 countries, using World Values Survey Wave 7 (2017–2021) data.

**Live app:** [https://aniruddhagupte.shinyapps.io/final/](https://aniruddhagupte.shinyapps.io/final/)

---

## Project Overview

**Research Question:** How does confidence in law enforcement, military, political, and public institutions relate to people's perception of corruption across different countries?

**Hypothesis:** People with higher confidence in institutions are more likely to believe corruption is lower in their country.

**Course:** SDA 100 Final Project  
**Authors:** Ananya Bhatia & Aniruddha Gupte  
**Data:** [World Values Survey Wave 7](https://www.worldvaluessurvey.org/WVSDocumentationWV7.jsp)

## Institutions Analyzed

The app covers 8 institutions from WVS Wave 7:

- Police
- Civil Services
- Armed Forces
- Parliament
- Political Parties
- Elections
- Courts
- Government

## Tech Stack

- **R / Shiny** — app framework
- **tidyverse** — data wrangling
- **plotly** — interactive charts
- **sf / rnaturalearth** — choropleth maps
- **bslib** — UI theming

## Running Locally

1. Clone the repo
2. Place `WVS_Cross-National_Wave_7_Rdata_v6_0.rdata` in the `src/` directory (not included due to file size)
3. Install dependencies:
   ```r
   install.packages(c("shiny", "bslib", "tidyverse", "rio", "plotly", "sf", "rnaturalearth", "rnaturalearthdata"))
   ```
4. Run the app:
   ```r
   shiny::runApp("src/app.R")
   ```

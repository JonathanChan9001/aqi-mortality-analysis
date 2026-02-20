# Air Quality & Respiratory Disease Analytics Dashboard (2023)

> An interactive R Shiny dashboard analysing the impact of air quality on respiratory disease mortality across the **Australian Capital Territory (ACT)** and **New South Wales (NSW)** in 2023.

![Dashboard Demo](demo.gif)

---

## Overview

Air quality directly impacts the health of millions of Australians, yet the relationship between environmental pollution and respiratory disease remains poorly understood by the general public. This project presents a comprehensive interactive visualisation of air quality conditions and respiratory disease mortality across ACT and NSW throughout 2023.

**Key findings surfaced by the dashboard:**
- **Seasonal spikes** — Winter months exhibit significantly higher PM2.5 concentrations, likely driven by domestic heating and reduced atmospheric mixing.
- **Spatial disparities** — Urban and industrial regions show elevated pollution levels compared to rural areas.
- **Mortality contrasts** — Respiratory disease death rates differ sharply between ACT and NSW, influenced by environmental exposures, population density, and healthcare infrastructure.

---

## Dashboard Structure

The dashboard is organised into four panels:

| Panel | Visualisation | Narrative Focus |
|-------|--------------|-----------------|
| 1 — ACT & NSW Air Quality Mapping | Interactive Symbol Map | *Where are pollution hotspots located throughout the year?* |
| 2 — Trend Analysis | Line Chart + Violin Plot | *How does air quality vary over time and by season?* |
| 3 — Disease Comparative Analysis | Interactive Bar Chart | *How do respiratory disease outcomes differ between regions?* |
| 4 — Dataset Sources & Information | — | Data provenance and references |

---

## Features

- **Interactive symbol map** with month slider, pollutant type selector (PM2.5 / PM10), region toggles, zoom/pan, and hover tooltips showing precise station-level values
- **Line chart** displaying month-by-month PM2.5 trends across ACT and NSW
- **Violin plots** revealing full seasonal distributions including extremes, quartiles, and density estimates
- **Horizontal bar chart** comparing absolute respiratory disease mortality counts across regions
- **Custom dark CSS theme** for visual contrast and reduced eye strain
- Fully responsive interactions via sliders, dropdowns, checkboxes, and toggle buttons

---

## Project Structure

```
AQI & Mortality Analysis/
│
├── App.R                    # Main R Shiny application
├── ACT_AQ_Cleaned.csv       # Cleaned ACT air quality data
├── NSW_AQ_Cleaned.csv       # Cleaned NSW air quality data
├── ACT_Deaths_Cleaned.csv   # Cleaned ACT respiratory mortality data
├── NSW_Deaths_Cleaned.csv   # Cleaned NSW respiratory mortality data
└── README.md
```

---

## Getting Started

### Prerequisites

Ensure you have R installed along with the following packages:

```r
install.packages(c(
  "shiny",
  "leaflet",
  "ggplot2",
  "plotly",
  "dplyr",
  "tidyr",
  "readr",
  "lubridate",
  "shinyWidgets"
))
```

### Running the App

1. Clone this repository:
```bash
git clone https://github.com/yourusername/aqi-mortality-analysis.git
cd aqi-mortality-analysis
```

2. Open `App.R` in RStudio and click **Run App**, or run from the terminal:
```r
shiny::runApp("App.R")
```

3. The dashboard will launch automatically in your default web browser.

> ⚠️ Ensure all CSV files are in the **same working directory** as `App.R` before launching.

---

## Data Sources

| Dataset | Source |
|---------|--------|
| ACT Air Quality Monitoring | ACT Government Environment, Planning and Sustainable Development Directorate |
| NSW Air Quality Monitoring | NSW Department of Climate Change, Energy, the Environment and Water |
| Respiratory Disease Mortality | Australian Bureau of Statistics (ABS) — Chapter X: Diseases of the Respiratory System |

---

## Tech Stack

- **R Shiny** — Application framework
- **Leaflet** — Interactive spatial mapping
- **ggplot2 + Plotly** — Static and interactive visualisations
- **dplyr / tidyr / lubridate** — Data wrangling and preprocessing
- **shinyWidgets** — Enhanced UI components
- **Custom CSS** — Dark gradient theme

---

## Academic Context

This project was completed as part of **FIT5147: Data Exploration and Visualisation** at **Monash University**. The design process followed the **Five Design Sheets (5DS) methodology** (Roberts et al., 2015) and was grounded in Munzner's (2014) What-Why-How visualisation framework.

---

## License

This project is intended for educational and portfolio purposes.

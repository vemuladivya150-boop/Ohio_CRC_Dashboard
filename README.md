# Ohio Colorectal Cancer Prevention Atlas

An interactive R Shiny dashboard developed to identify geographic disparities in colorectal cancer prevention across Ohio counties.

## Live Interactive Dashboard

Explore the dashboard here:

**https://divyavemula.shinyapps.io/ohio-crc-prevention-atlas/**

---

## Project Overview

The **Ohio Colorectal Cancer Prevention Atlas** integrates county-level colorectal cancer mortality, colorectal cancer screening prevalence, chronic disease risk factors, and model-based prevention gaps to identify geographic patterns and potential public health prevention needs across Ohio.

The project combines epidemiology, statistical modeling, GIS, and interactive data visualization in an R Shiny application.

## Dashboard Features

- Interactive Ohio county-level GIS maps
- Colorectal cancer mortality mapping
- Colorectal cancer screening prevalence mapping
- Model-based colorectal cancer prevention gap analysis
- County prevention priority classification
- County rankings across multiple health indicators
- Risk-factor analysis and linear regression
- Individual county health profiles
- Interactive hover and county-selection tools
- Downloadable CSV, Excel, and PDF tables
- Data-source references and project citation information

---

## Data Sources

### CDC PLACES

CDC PLACES County Data, 2025 release was used for county-level population-health indicators including:

- Colorectal cancer screening
- Obesity
- Diabetes
- Smoking
- Physical inactivity
- Uninsured prevalence

Source:

https://data.cdc.gov/500-Cities-Places/PLACES-Local-Data-for-Better-Health-County-Data-20/swc5-untb

### State Cancer Profiles

County-level age-adjusted colorectal cancer mortality data for Ohio were obtained from State Cancer Profiles.

**Cancer site:** Colon & Rectum  
**Years:** 2019-2023  
**Geography:** Ohio counties

Source:

https://www.statecancerprofiles.cancer.gov/

### U.S. Census Bureau

U.S. Census Bureau county cartographic boundary data were used to construct the Ohio county maps.

Source:

https://www.census.gov/geographies/mapping-files/time-series/geo/cartographic-boundary.html

---

## Prevention Gap

A project-specific prevention gap measure was calculated as:

**Prevention Gap = Observed CRC Mortality - Model-Predicted CRC Mortality**

A **positive prevention gap** indicates that observed colorectal cancer mortality is higher than the mortality predicted by the statistical model.

A **negative prevention gap** indicates that observed mortality is lower than the model-predicted value.

---

## County Priority Framework

Counties are grouped into analytic priority categories using colorectal cancer mortality, colorectal cancer screening, and the prevention gap.

### Higher Priority

High CRC mortality + Low CRC screening + Positive prevention gap

### Screening Priority

Low CRC screening after Higher Priority counties are classified.

### Mortality Priority

High CRC mortality + Positive prevention gap after Higher Priority counties are classified.

### Lower Immediate Priority

Lower CRC mortality + Negative prevention gap.

### Mixed Pattern

Counties that do not meet the criteria for the four primary categories.

> These categories are project-defined analytic classifications. They are not clinical risk categories or official CDC/NCI classifications.

---

## Risk Factor Analysis

The dashboard examines county-level ecological associations between colorectal cancer mortality and:

- Obesity
- Diabetes
- Smoking
- Physical inactivity
- CRC screening
- Uninsured prevalence

The dashboard reports:

- Pearson correlation
- Linear regression coefficient
- R-squared
- P-value

---

## Technologies Used

- **R**
- **Shiny**
- **shinydashboard**
- **dplyr**
- **ggplot2**
- **plotly**
- **DT**
- **htmltools**
- **GIS / spatial analysis**
- **sf**
- **tigris**
- **writexl**
- **grid / gridExtra**

The deployed dashboard uses preprocessed map coordinates and does not require `terra` at runtime.

---

## Repository Files

```text
Ohio_CRC_Dashboard/
|-- app.R
|-- dashboard_data.rds
|-- cdc_places_crc_indicators_clean.csv
|-- Documents.Rproj
|-- README.md
`-- .gitignore
```

### app.R

Contains the complete R Shiny dashboard interface, server logic, statistical analysis, downloads, references, and interactive visualizations.

### dashboard_data.rds

Contains the processed county-level analytic dataset and map coordinates used by the deployed application.

---

## Author

**Divya Vemula**  
MPH Epidemiology  
Kent State University

Project work includes data integration, epidemiologic analysis, statistical modeling, GIS visualization, dashboard development, and interpretation.

---

## Citation

**Vemula, D. (2026). _Ohio Colorectal Cancer Prevention Atlas: Mapping colorectal cancer prevention gaps in Ohio_ [Interactive Shiny dashboard].**

---

## Disclaimer

This dashboard was developed for public health analysis, education, and portfolio demonstration.

The prevention-gap measure and county priority categories are project-specific analytic measures and should not be interpreted as clinical recommendations or official classifications from CDC, NCI, or other government agencies.

External datasets remain attributable to their respective source agencies.

---

## Live Project

**Interactive dashboard:**

https://divyavemula.shinyapps.io/ohio-crc-prevention-atlas/

**GitHub repository:**

https://github.com/vemuladivya150-boop/Ohio_CRC_Dashboard

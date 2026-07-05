# Ward-Level Incident and Deprivation Analysis

## Overview
Spatial analysis of ward-level incident and socioeconomic deprivation data using R. Completed as assessed coursework for MA22019 Introduction to Data Science at the University of Bath. This project analyses the spatial distribution of incidents across wards in a fictional city, investigating the relationship between incident concentration and underlying socioeconomic factors. The analysis combines geospatial data with ward-level demographic and deprivation metrics to identify the root causes of incident clustering and produce data-backed recommendations for intervention. All datasets used in this project are entirely fictional and were provided as part of the coursework brief. The city, wards, incidents, and demographic data are all synthetic.

## Data
Three fictional datasets are provided in the data/ folder:
- ward_profiles.csv — Ward-level socioeconomic metrics including unemployment rate, deprivation score, rental share, population density, transport access, lighting coverage, distance from police hub, and listed building share
- incident_reports.csv — Individual incident records with coordinates, dates, ward assignments, and free-text descriptions
- city_wards.shp — Boundary shapefile for all city wards

## Key Techniques
- Geospatial data handling and spatial joins using sf
- Kernel density estimation for point process analysis using spatstat
- Choropleth mapping of ward-level metrics
- Principal Component Analysis (PCA) to identify underlying deprivation dimensions
- Data quality correction including ward name reconciliation and coordinate-based incident reassignment
- Structured executive recommendations grounded in analytical findings

## Key Findings
Incidents are concentrated in the north-east of the city, with four wards accounting for 64% of all incidents
PC1, dominated by unemployment rate, deprivation score, and rental share, accounts for 48.2% of total variance between wards
The highest-incident wards sit at the intersection of high socioeconomic deprivation and distance from police infrastructure
Recommendations include establishing a police hub closer to the north-east cluster and longer-term interventions targeting housing and employment

##Structure
coursework_02.qmd — Main analysis file containing all code and written interpretations
coursework_02.md — Rendered markdown output
coursework_02_files/ — Generated plots and figures
data/ — Fictional datasets including ward profiles, incident reports, and boundary shapefiles

## Requirements
The following R packages are required to run the analysis:
- tidyverse
- sf
- spatstat
- lubridate
- knitr

# RDC Epidemiological Surveillance

Advanced Epidemiology & Biostatistics | Health Data Science | R | Python

## Project Overview

This project demonstrates an epidemiological surveillance and public health data analysis workflow using R and synthetic data from the Democratic Republic of the Congo (DRC).

## Objectives

- Assess epidemiological data quality.
- Analyze suspected cases, confirmed cases and deaths.
- Explore weekly epidemic trends.
- Compare disease patterns across provinces.
- Develop epidemiological maps and visualizations.
- Support the identification of potential public health alerts.

## Tools and Technologies

- R and RStudio
- dplyr and tidyr
- ggplot2
- sf
- Epidemiological and statistical analysis

## Project Visualizations

### Weekly Epidemic Curve

![Weekly epidemic curve](outputs/figures/weekly_epidemic_curve.png)

### Cases by Province

![Cases by province](outputs/figures/cases_by_province.png)

### Epidemiological Map of the DRC

![Epidemiological map](carte_epidemiologique_RDC.png)

## Project Structure

```text
RDC_Epidemic_Surveillance/
├── data/synthetic/
├── outputs/figures/
├── 01_environment_setup.R
├── 02_generate_surveillance_data.R
├── 03_data_quality_assessment.R
├── 04_descriptive_analysis.r
├── README.md
└── RDC_Epidemic_Surveillance.Rproj
```

## Data and Limitations

All epidemiological observations are synthetic and intended for demonstration purposes. They do not represent official DRC health statistics.

The current dataset covers six provinces and three diseases. The geographical map displays 26 provinces, but surveillance observations are not available for all of them.

## Author

Moise Kalala

Advanced Epidemiology | Biostatistics | Health Data Science | Public Health Surveillance
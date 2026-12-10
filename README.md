# RDC Epidemiological Surveillance

**Advanced Epidemiology & Biostatistics | Health Data Science | R | Python**

## Project Overview

This project demonstrates an epidemiological surveillance and public health data analysis workflow using R and synthetic data inspired by the Democratic Republic of the Congo (DRC).

It was developed as a practical portfolio project to demonstrate skills in epidemiological data management, data quality assessment, statistical analysis, visualization, and early warning signal detection.

## Objectives

- Assess epidemiological data quality.
- Analyze suspected cases, confirmed cases, and deaths.
- Explore weekly epidemic trends.
- Compare disease patterns across provinces.
- Produce epidemiological maps and visualizations.
- Identify potential epidemiological alert signals.

## Modules

1. Environment setup.
2. Synthetic surveillance data generation.
3. Data quality assessment.
4. Descriptive epidemiological analysis.
5. Epidemiological alert detection using a historical mean and standard deviation threshold.

## Tools and Technologies

- R and RStudio
- dplyr and tidyr
- ggplot2
- sf
- readr
- Git and GitHub

## Project Visualizations

### Weekly Epidemic Curve

![Weekly epidemic curve](outputs/figures/weekly_epidemic_curve.png)

### Cases by Province

![Cases by province](outputs/figures/cases_by_province.png)

### Epidemiological Map of the DRC

![Epidemiological map](carte_epidemiologique_RDC.png)

### Epidemiological Alert Detection

![Epidemiological alert detection](outputs/figures/epidemic_alert_detection.png)

## Project Structure

```text
RDC_Epidemic_Surveillance/
├── data/
│   └── synthetic/
├── outputs/
│   ├── figures/
│   └── tables/
├── 01_environment_setup.R
├── 02_generate_surveillance_data.R
├── 03_data_quality_assessment.R
├── 04_descriptive_analysis.r
├── 05_epidemic_alert_detection.R
├── RDC_Epidemic_Surveillance.Rproj
└── README.md
```

## Alert Detection Method

Potential signals are identified when weekly suspected cases exceed the historical mean plus two standard deviations.

At least four previous observations are required before calculating a reference threshold.

This is an exploratory demonstration method, not an official WHO outbreak detection algorithm.

## Data and Limitations

All epidemiological observations are synthetic and intended for demonstration purposes. They do not represent official DRC health statistics.

The current dataset covers six provinces and three diseases. The geographical map displays the 26 provinces of the DRC, but surveillance observations are not available for all provinces.

## Author

Moise Kalala

Advanced Epidemiology | Biostatistics | Health Data Science | Public Health Surveillance

GitHub:https://github.com/300322MK
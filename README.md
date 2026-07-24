# Real-Time Hazard Monitoring

Interactive Shiny dashboard for real-time visualization of individual patient hazards estimated from Bayesian joint models.

![R](https://img.shields.io/badge/R-%3E%3D4.3-blue)
![Shiny](https://img.shields.io/badge/Shiny-App-blue)
![License](https://img.shields.io/badge/License-GPLv3-green)

---

## Overview

**Real-Time Hazard Monitoring** is an interactive Shiny application developed as part of the PhD thesis of **Felipe Barletta**.

The dashboard allows real-time exploration of patient-specific hazard trajectories estimated from Bayesian joint models for longitudinal and survival outcomes.

The application was designed as a proof-of-concept tool illustrating how dynamic predictions can support hospital monitoring and clinical decision-making.

---

## Features

- Patient-specific hazard trajectories
- Dynamic prediction over time
- Credible intervals
- Hazard density visualization
- Risk alert classification
- Interactive patient selection
- Length-of-stay visualization
- Summary statistics

---

## Data

The dashboard uses outputs generated from Bayesian joint models.

**Important**

The original patient-level hospitalization data are **not distributed** due to confidentiality agreements.

Only processed model outputs required to run the application are included.

---

## Repository structure

```
real-time-hazard-monitoring/
│
├── app.R
├── .gitignore
└── LICENSE
```

---

## Requirements

Required R packages include

```r
shiny
ggplot2
plotly
DT
dplyr
```

---

## Running the application

Clone the repository

```bash
git clone git@github.com:felipebarlettaPhD/real-time-hazard-monitoring.git
```

Run

```r
shiny::runApp()
```

---

## Citation

If you use this software in academic work, please cite:

> Barletta, F. (2026). *Real-Time Hazard Monitoring: Interactive visualization of Bayesian joint-model predictions.* PhD Thesis, Instituto Superior Técnico, University of Lisbon.

---

## Author

**Felipe Barletta**

PhD Candidate in Statistics

Instituto Superior Técnico

University of Lisbon

LinkedIn

https://www.linkedin.com/in/felipe-emanoel-barletta-mendes-b54914b2/

---

## License

This project is licensed under the GNU General Public License v3.0 (GPL-3.0).

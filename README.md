# STS3409 Group Assignment 1
## Statistical Analysis of Singapore Daily Climate Data

### Project Overview
This project focuses on the statistical analysis of Singapore's daily climate data from 1990 to 2014 using Maximum Likelihood Estimation (MLE), Fisher Information, confidence intervals and statistical diagnostics.

The project also includes an interactive Shiny dashboard for exploring the climate data and presenting the statistical analysis.

### Repository Contents

- **Coding/** – R scripts and files required to run the Shiny dashboard.
  - `data/` – Climate datasets used in the project.
  - `1_singapore_data_preparation.R` – Data preparation script.
  - `2_singapore_global.R` – Global settings and functions.
  - `3_singapore_ui.R` – Dashboard user interface.
  - `4_singapore_server.R` – Dashboard server functions.
  - `app.R` – Main application file.
- **Presentation/** – Final group presentation slides in PDF format.
  - `Slide_Group_I_SCL1.pdf` – Slides for STS3409 Group Assignment 1.
-  **Report/** – Final group assignment report in PDF format.
  - **GROUP_I_SCL_CODING/** – LaTeX source code used to prepare the report in Overleaf.
    - `01_introduction.tex` – Introduction section.
    - `02_data_methodology.tex` – Data and Methodology section.
    - `03_results.tex` – Results and Diagnostics section.
    - `04_conclusion.tex` – Discussion and Conclusion section.
    - `05_peer_review.tex` – Peer Review Evaluation section.
    - `main.tex` – Main LaTeX file used to compile the complete report.
    - `upm logo.png` – UPM logo used in the report.
  - `Report_Group_I_SCL 1.pdf` – Compiled final report.

### How to Run the Shiny Dashboard

1. Download the repository by clicking **Code → Download ZIP**.
2. Extract the downloaded ZIP file.
3. Open RStudio.
4. Set the working directory to the `Coding` folder.
5. Run the following command in the RStudio Console:

```r
shiny::runApp()
```

The `app.R` file will automatically load the required R scripts and launch the Shiny dashboard.

Make sure the required R packages are installed before running the application.

### Live Shiny Dashboard

[Click here to access the Singapore Daily Climate Dashboard](https://sts3404groupg.shinyapps.io/sts3409-group-assignment/)

### Data Source

NASA Earthdata – Giovanni  
Dataset: GLDAS_CLSM025_D V2.0

Study Period: 1990–2014  
Total Observations: 9,130 daily observations

### Project Information

Course: STS3409  
Assignment: Group Assignment 1  
University: Universiti Putra Malaysia (UPM)

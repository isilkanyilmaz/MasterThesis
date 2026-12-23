# Master Thesis: "Beyond Screen Time: Use Patterns, Self-Reported and Trace-Based Measures of Compulsive TikTok Use"
This repository is a data processing and analysis repository for my Master's thesis called "Beyond Screen Time: Use Patterns, Self-Reported and Trace-Based Measures of Compulsive TikTok Use".

This thesis investigates how compulsive TikTok use is reflected in users' behavioral patterns, going beyond traditional screen-time measures to examine session duration, time between sessions, and content diversity. By combining self-reported survey responses with anonymized TikTok data donations and enriched metadata, the study reconstructs users'  platform activity and examines how compulsive use moderates relationships between use patterns. As a secondary exploration, this thesis examines whether the gap between self-reported and trace-based daily TikTok use is associated with compulsive TikTok use. This repository includes R and Python scripts for data matching, cleaning, session calculation, metadata enrichment, variable calculation, descriptive analysis and hypothesis testing. 

Please find below all the information necessary to replicate this Master's thesis:

## Research Hypotheses

- **H1:** The negative relationship between session durations and time
  between sessions is stronger among compulsive TikTok users.

- **H2:** The negative relationship between content diversity and session
  durations is stronger among compulsive TikTok users.

- **H3:** Higher compulsive TikTok use is associated with a greater gap
  between self-reported TikTok use and trace-based TikTok use.

## Repository Structure

```text

MasterThesis/
|
|-- 1_matching_data.R
|-- 2_survey_based_variable_calculations.R
|-- 3_trace_based_variable_calculations.R
|-- 4_data_enrichment_with_pyktok.py
|-- 5_calculating_content_diversity.R
|-- 6_preparing_analysis_data.R
|-- 7_descriptive_analysis.R
|-- 8_model_testing.R
|
|-- data_raw/
|   |-- survey/
|   `-- donations/
|
|-- data_processed/
|
|-- results/
|   |-- descriptives_outputs/
|   `-- regression_outputs/
|
`-- README.md
```

### Folder Descriptions

- `data_raw/survey/`is intended to contain the raw Qualtrics survey export.

- `data_raw/donations/`is intended to contain the anonymized TikTok data donations retrieved from the Tilburg University TikTok Data Donation Pipeline.

- `data_processed/`contains intermediate and final datasets generated during data cleaning, transformation, enrichment and variable calculation.

- `results/descriptives_outputs/`contains the descriptive statistics, summary tables and figures generated for reporting.

- `results/regression_outputs/`contains the hypothesis testing results and robustness check results.

### Required R packages:

Install the required R packages by running the following command in R:

```r
install.packages(c(
  "dplyr",
  "tidyr",
  "jsonlite",
  "ggplot2",
  "gt",
  "psych",
  "webshot2",
  "fixest"
))
```

### Required Python packages:

Install the required Python packages by running:

```bash
python3 -m pip install requests beautifulsoup4
```

### Additional Requirements:

- R and Python must be installed.
- Google Chrome or another compatible Chromium browser may be
  required to export formatted gt tables as PNG images.
- An internet connection is required for retrieving TikTok video metadata.

To replicate this study, please clone the repository, install the required packages, maintain the folder structure shown above, and run the R and Python scripts from the project root directory. 

## Data Availability and Reproducibility

The original survey responses, donated TikTok viewing histories and participant-level processed datasets contain potentially sensitive information. To protect participant privacy and confidentiality, the raw datasets are not publicly distributed through this repository.

The availability of publicly accessible TikTok video metadata may change over time. Exact reproduction of the original analyses requires access to the metadata collected during the original research period.

## Author

**ISIL KANYILMAZ**

MSc Marketing Analytics  
Tilburg School of Economics and Management  
Tilburg University  
Fall 2026

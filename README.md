# The Changing Landscape of Multimorbidity Clusters in Low- and Middle-Income Countries (2018-2021): A Study of Geographical Heterogeneity and Temporal Trends in Multimorbidity Clusters Across 12 HDSS Sites

This repository contains the R analysis pipeline for examining chronic disease multimorbidity and mortality patterns across Health and Demographic Surveillance System (HDSS) sites. The analysis compares disease clustering patterns before (2018–2019) and during (2020–2021) the COVID-19 pandemic using Verbal Autopsy (VA) data.

## 📌 Overview

The workflow performs the following key tasks:
1.  **Harmonization:** Ingests and standardizes disparate VA datasets from multiple HDSS sites (cleaning variable names, dates, and data types).
2.  **Feature Engineering:** Derives multimorbidity indices and binarizes chronic disease indicators.
3.  **Visualization:** Generates Upset plots, stacked bar charts, and Sankey diagrams to visualize disease burdens.
4.  **Advanced Modeling:**
    * **Latent Class Analysis (LCA):** Identifies hidden disease profiles across populations.
    * **PAM Clustering:** Uses Partitioning Around Medoids with Gower distance to validate disease clusters.

## 🛠️ Prerequisites

To run this code, you need **R (version 4.0 or higher)**.

### Required R Packages
The script utilizes the following packages. You can install them by running the command below in your R console:

```r
install.packages(c(
  "data.table", "dplyr", "haven", "readxl", "ggplot2", 
  "UpSetR", "ggalluvial", "poLCA", "cluster", "DT", 
  "gridExtra", "networkD3", "circlize"
))

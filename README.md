# TIMSS 2023 South Africa Cluster Analysis

## Project Description
This repository contains the R and Python code used for my research on identifying learner profiles in Grade 9 mathematics using TIMSS 2023 South Africa data.

## Files

| File | Description |
|------|-------------|
| `data_preparation.R` | R code for loading TIMSS .rdata files, merging datasets, cleaning, and exporting to CSV |
| `cluster_analysis.py` | Python code for K-means clustering, silhouette scoring, and cluster visualisation |

## Key Findings
- Weighted mean mathematics score: 396.53 (close to national report figure of 397)
- Three exploratory learner profiles identified
- Silhouette score: 0.068 (weak cluster structure - exploratory only)
- Homework frequency negative predictor (remedial assignment interpretation)
- Independent work positive predictor

## Variables Used
- Mathematics score (average of 5 plausible values)
- Books at home (SES proxy)
- Homework frequency
- Independent work in class

## Author
Emihle Kwababa
Cape Peninsula University of Technology
Supervisor: Mr. Sogoni

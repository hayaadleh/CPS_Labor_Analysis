# NYC Labor Market Analysis
This repository contains a quantitative analysis of New York City labor market outcomes, focusing on the intersection of educational attainment, union membership, and unemployment trends. 
Utilizing large-scale survey data (CPS), the project implements a reproducible workflow to evaluate structural inequalities within the urban economy.

## Project Structure
The analysis is organized into a sequential pipeline to ensure data integrity and ease of replication:

00_download_data.R: Scripts for automated data acquisition and API integration. This stage handles the initial ingestion of raw microdata.

01_unemployment_analysis.R: Exploratory Data Analysis and visualization of unemployment trends across various NYC demographic cohorts.

02_education_premium.R: Econometric modeling to estimate the "education premium" and the returns on degree attainment within the local labor market.

03_Union_Premium.R: Analysis of the wage gap and benefits associated with union membership, controlling for industry and occupation-specific variables.

## Key Methodologies
Data Cleaning: Systematic handling of missing values, outlier detection, and standardization of occupational codes.

Statistical Modeling: Implementation of weighted regressions to ensure results are representative of the NYC population.

## Tech Stack
Language: R

Key Libraries: tidyverse, survey, fixest, ggplot2.

Data Sources: US Census Bureau Current Population Survey (CPS).

# Final-Project
Authors: Justin Hamilton and Josh Rubin

## 1. Objective
This project is Justin and Josh's submission for the Final Data Science Project and Presentation. The purpose of this project is to predict precinct election turnout to help with allocation of resources.

## 2. Repository Contents

### Root Folder
* **README.md**: This file
* **.gitignore**: List the files, including data, to be excluded from version control
* **Overview.qmd**: Contains code for the project overview page
* **index.html**: Rendered output of Overview.qmd
* **DataDescription.qmd**: Contains code for the page on data transformation and merging
* **DataDescription.html**: Rendered output of DataDescription.qmd
* **EDA.qmd**: Contains code for the page on exploratory data analysis
* **EDA.html**: Rendered output of EDA.qmd
* **PredictiveModels.qmd**: Contains code for the page on creating the predictive models
* **PredictiveModels.html**: Rendered output of PredictiveModels.qmd
* **ResultsAndDiscussion.qmd**: Contains code for the page on results and discussion
* **ResultsAndDiscussion.html**: Rendered output of ResultsAndDiscussion.qmd
* **test_data_dashboard.R**: R script for creating and running the R Shiny Dashboard

### R Scripts Folder
* **AGC_and_Election_Data.R**: R script for loading and transforming ACS and Policy Survey data
* **cleanPrecincts.R**: R script for loading and transforming precinct election results and spatial data
* **mergeData.R**: R script for merging all the data sources and transforming for modeling
* **predictive_models.R**: R script for creating and running our models
* **results.R**: R script for the code we use in displaying our results

### Pages
* **Overview**: https://jrubin719.github.io/Final-Project/
* **Data Collection, Cleaning, and Transformation**: https://jrubin719.github.io/Final-Project/DataDescription
* **Exploratory Data Analysis**: https://jrubin719.github.io/Final-Project/EDA
* **Predictive Models**: https://jrubin719.github.io/Final-Project/PredictiveModels
* **Results and Discussion**: https://jrubin719.github.io/Final-Project/ResultsAndDiscussion

### R Shiny Dashboard
* **2021 Predictions versus Actual**: https://jham00.shinyapps.io/VA_2021_Pred_vs_Actual/

## 3. Data
Data instructions.

## 4. Requirements
Packages that must be installed to run all scripts.

`install.packages(c("sf","tidyverse","tidycensus","tigris","readxl","tidymodels","glmnet","shiny","leaflet"))`

## 5. How to Reproduce the Analysis

1. Clone the repository
`git clone https://github.com/jrubin719/Final-Project.git`

2. Obtain the data described in Section 3 and place in the 'Data' subfolder.

3. Install the packages from Section 4.

4. For reproducing all of our analysis without re-generating all of the qmd and html files, run all of the R scripts in the R Scripts folder in the order listed in Section 2.
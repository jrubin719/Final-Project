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
The data used in this analysis is not on GitHub because of file size and privacy 
reasons. To obtain the data for this analysis, go to the following sources and 
save them in subfolders to this directory as instructed below:

* **VEST Precinct Data**: Download the following zip files from the VEST data repository on the [Harvard Dataverse](https://dataverse.harvard.edu/dataverse/electionscience) to a subfolder 'Data/precincts':
  * va_2015_statehouse.zip
  * va_2015_statesenate.zip
  * va_2016.zip
  * va_2017_statehouse.zip
  * va_2017.zip
  * va_2018.zip
  * va_2019_statehouse.zip
  * va_2019_statesenate.zip
  * va_2020.zip
  * va_2021.zip

* **Policy_Survey_Time_Series_2008_2024_Appended_Labels.xlsx**: Download the time-series of state election policies from the [Election Administration and Voting Survey](https://www.eac.gov/sites/default/files/2026-09/EAVS_Time_Series_2004_2024_Appended_Labels.xlsx) site. Save it to the subfolder 'Data'.

## 4. Requirements
Packages that must be installed to run all scripts.

`install.packages(c("sf","tidyverse","tidycensus","tigris","readxl","tidymodels","glmnet","shiny","leaflet"))`

## 5. How to Reproduce the Analysis

1. Clone the repository
`git clone https://github.com/jrubin719/Final-Project.git`

2. Obtain the data described in Section 3 and place in the 'Data' subfolder.

3. Install the packages from Section 4.

4. For reproducing all of our analysis without re-generating all of the qmd and html files, run all of the R scripts in the R Scripts folder in the order listed in Section 2.
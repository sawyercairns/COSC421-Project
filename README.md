# COSC421-Project
### Sawyer Cairns
### Matthew Sellepack

This github repo contains all code associated with our COSC 421 project. Organization and reccommended startup is as follows.  
1. **pre-processing**: contains a copy of the project data, as well as python scripts for fetching and performing pre-processing on the most recent version from Kaggle. This should be the first step, as all subsequent steps rely on this data.
2. **R Scripts/exploartory_analysis.R**: performs basic data analytics, useful for building intuition on the dataset before performing network analysis.
3. **Remaining R scripts**: centrality analysis contains analysis of centrality metrics, community analysis performs community detection and calcualtes relevant statistics, network analysis performs more basic and explroatory network construction and analysis.

**NOTE:** Folder Unprocessed_data_copy contains the raw data, exactly as it comes from kaggle, compessed as a .7z file

If running any R files in the R Scripts folder, make sure the R Scripts folder is set as your working directory
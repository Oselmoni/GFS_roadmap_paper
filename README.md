# Scripts and data to reproduce the analysis of "How Earth Observation can support genetic diversity monitoring from Space"
Contact: oliver.selmoni@gmail.com

This repository includes scripts and data to reproduce the analysis of the **"How Earth Observation can support genetic diversity monitoring from Space"** study.

## DATA

This folder includes the data used in the analysis. Intermediate or processed data are directly available in the repository (typically stored in a rdata object format, .rda). Original data of the ESA CCI Land Cover and the Living Planet Index cannot directly be shared in the repository, but the links to retrieve such data are provided in the respective directories. 

- **1_Proof_of_concept**: This folder includes the intermediate files of the proof of concept analysis, including the processed habitat data (HABITATS.rda) and the data underlying temporal (tDATA.rda, tMOD.rda, tAICs.tda) and spatial models (sDATA.rda, sMOD.rda, sAICs.tda).

- **2_Case_studies**: This folder includes the input shapefile describing the observations of Persea cinerascens in the Mexican case study. 

- **ESACCI_LANDCOVER**: This folder includes the ESA CCI land cover layers. Check the readme.txt file in the folder for more information. 

- **LPDATA**: This folder includes the Living Planet Index data. Check the readme.txt file in the folder for more information. 


## SCRIPTS

This folder includes the script to reproduce the proof of concept and the case studies analyses. 

- **1_Proof_of_concept/1_extract_landcover.R**: extracts land cover data for every population in the Living Planet Index dataset.

- **1_Proof_of_concept/2_pop_habitat_time.R**: evaluates whether population size changes over time can be explained by habitat change. 

- **1_Proof_of_concept/3_pop_habitat_space.R**: evaluates whether differences in size between populations can be explained by habitat differences. 

- **1_Proof_of_concept/4_plot_time.R**: creates the figure summarizing the temporal analysis. 

- **1_Proof_of_concept/5_plot_spaceR**: creates the figure summarizing the spatial analysis. 


- **2_Case_studies/1_Find_case_studies_from_LPI**: filters the LPI dataset to identify suitable species to be used as case study. 


- **2_Case_studies/2_case_study_Ursus_americanus**: evaluates the link between habitat and population changes in the Ursus americanus case study. 


- **2_Case_studies/3_case_study_persea.R**: evaluates the link between habitat and population changes in the Persea cinerascens case study. 


## FIGURES

This folder includes the output of the different analyses. 

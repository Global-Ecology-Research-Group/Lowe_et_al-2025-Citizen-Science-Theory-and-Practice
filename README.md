This repository contains all the code and files used in the analyses reported in "Participation intensity influences motivations for using iNaturalist" article, which is published in Citizen Science: Theory and Practice.

# R Folder

This folder contains four R scripts used throughout the analysis:

**1_Data_Cleaning.R** – cleans the raw survey data exported from Qualtrics.

**2_Survey_Demographics.R** – summarizes survey respondent demographics.

**3_Paper_Figures.R** – generates the figures presented in the main text and supplemental materials.

**4_Statistical_Analyses.R** – performs the statistical analyses reported in the paper.

The raw data files required to run the data cleaning script are not included due to the presence of personally identifiable information. However, the code is provided to document the data cleaning methodology. The cleaned and anonymized data sets are available in the `data` folder and can be used to fully reproduce the figures and analyses presented in the paper.

# Data folder

This folder contains all the data required to reproduce the results and figures presented in the paper:

**ANON_all_cat_survey_results:** All responses, categorical Likert responses ("Not at all important", "Very important", etc.) .

**ANON_all_survey_results:** All responses, numerical Likert responses (1-5) ANON_cat_survey_results: Quota sample responses, categorical Likert responses ("Not at all important", "Very important", etc.).

**ANON_conv_cat_survey_results:** Convenience sample responses, categorical Likert responses ("Not at all important", "Very important", etc.).

**ANON_conv_survey_results:** Convenience sample responses, numerical Likert responses (1-5).

**ANON_survey_results:** Quota sample responses, numerical Likert responses (1-5) clm_model_results: Ordinal regression analysis results for figure 4.

**ANON_cat_survey_results:** Quota sample responses, categorical Likert responses ("Not at all important", "Very important", etc.).

**clm_model_results:** CLM results for each of the 15 motivations generated in the 4th (stats) R script.

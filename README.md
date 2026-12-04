# Mapping Biochar Carbon Removal Projects: survey analysis

R code and shareable survey data for the master's thesis "Mapping Biochar Carbon Removal Projects: How policy and regulatory conditions shape the development pathways of registry-listed biochar carbon removal projects in Europe and the US" (Anna Grether, ETH Zurich).

## Files

- `Survey_analysis.R`: the survey analysis (sample description, barrier ranking, tests of H1 to H4).
- `survey_analysis_shareable.csv`: the survey answers with every detail that could identify a project removed.
- `make_shareable_survey_file.R`: makes the shareable file from the full de-identified survey file.

## Running the analysis

Put `Survey_analysis.R` and `survey_analysis_shareable.csv` in one folder, set the working directory to it, and run the script. It needs the R packages effectsize, coin, ggplot2, tidyr and knitr.

## Data availability

The shareable file keeps all 95 survey columns in their original positions. The 42 columns that could point to a project (country, feedstock, registry, respondent's years of experience, project start year, capital raised, financing sources, motivations as a combined answer, submission time and all free-text answers) are empty and headed "[removed]". Respondents are numbered R01 to R45, and the free-text answer to the stage question is recorded as "Other". Every hypothesis test runs on this file.

Project details (country, registry, start year, capital raised) are withheld because they could identify participating projects. They are available from the author on reasonable request for research purposes, within the terms of participants' consent.

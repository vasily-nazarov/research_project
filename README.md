# research_project
This project was completed as part of the “Méthodes Quantitatives” course. Although it was initially designed as a group project of three students, I carried out the majority of the work: the code was entirely written by me, and approximately 90% of the final written report was produced by me. This distribution of work was balanced by my teammates completing the qualitative component of another group project.

As this was my first project in R, parts of the code could be simplified and better structured. The main file contains the original version of the code as it stood at the conclusion of the project. In the separate scripts (01_import_merge, 02_cleaning_selection, etc.), I have reorganized and refined the code to improve readability and structure. The main remaining limitation concerns the visualization script, which remains lengthy (approximately 500 lines) and could benefit from further optimization.

This project examines how gender influences students’ experiences in middle school, including exposure to cyber and physical harassment, perceived safety, and social relationships. Using quantitative analysis with chi-squared tests and Cramér’s V, the results show that girls report higher levels of cyberbullying and lower perceived safety, while boys report more physical harassment and stronger peer relationships. These findings highlight persistent gendered inequalities and contribute to discussions on promoting a safer and more equitable school environment.

The dataset consists of responses to a questionnaire developed through the synthesis of multiple student group projects during the first semester of the same course. The survey was distributed across approximately 11 schools in different regions of France, including public and private institutions, and covering diverse population areas (large cities, small towns, and rural areas).

# Structure
- `data/` : raw datasets and college descriptions
- `scripts/` : R scripts for data cleaning, analysis, and visualization
- `Visualisations/` : generated figures and tables
- `Text_version_of_the_research/` : The text final of the final project
- *Bianki_Nazarov_Salazar_Projet_de_recherche.R* - the entire code

### How to run
install.packages(c("questionr", "dplyr", "ggplot2", "readxl", "tidyr", "reshape2", "knitr", "kableExtra","gplots"))

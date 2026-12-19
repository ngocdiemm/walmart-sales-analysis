# main.R — run the whole project in order 01 -> 05
# Open Project.Rproj first so the working directory is the Project folder.

pkgs <- c("dplyr", "tidyr", "ggplot2", "lubridate",
          "plm", "randomForest")
missing <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing)

dir.create("outputs", showWarnings = FALSE)   # folder for figures and tables

source("r_scripts/01_load_data.R")
source("r_scripts/02_clean_data.R")
source("r_scripts/03_eda.R")
source("r_scripts/04_model_question1.R")
source("r_scripts/04_model_question2.R")
source("r_scripts/05_evaluation_question1.R")
source("r_scripts/05_evaluation_question2.R")

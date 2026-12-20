# ==============================================================
# main.R  -  Runs the whole project in order
# Run it: open the project in RStudio, then type  source("main.R")
# ==============================================================

source("1_data_preparation.R")   # dataset/hour.csv -> results/bike_cleaned.csv
source("2_eda.R")                # charts 1-6 + EDA results
source("3_hypothesis_test.R")    # H1 and H2 tests
source("4_model.R")              # models + evaluation

cat("Done! Check the results and charts folders.\n")

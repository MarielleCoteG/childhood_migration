options(scipen = 999)

print("ATTENTION: Please set the working directory to the replication directory")

# Create directories
if (!dir.exists("data_raw")) {dir.create("data_raw")}
if (!dir.exists("data_modif")) {dir.create("data_modif")}
if (!dir.exists("register")) {dir.create("register")}
if (!dir.exists("figures")) {dir.create("figures")}
if (!dir.exists("tables")) {dir.create("tables")}

print("ATTENTION: Put all data files obtained from PRDH in folder data_raw")

# 0. Run the file that treats the parish file
# You might need to rename columns or adapt the beginning of the code depending on the file that you are given
source("code/distance_matrix.R")

# 1. Run the file that prepares the original data

source("code/clean_data.R")

# 2. Run the file that establishes temporal bounds to unions (creation to dissolution)
## based on dates of marriage and death but also childbirth, remarriage, etc.
## to compensate for missing dates

source("code/union_bounds.R")

# 3. Run the file that interpolates missing dates of death

source("code/estimate_DOD.R")

# 4. Run the file that estimates missing dates of birth

source("code/estimate_DOB.R")

# 5. Run the file that creates timelines at the union level

source("code/timelines_unions.R")

# 6. Clean union-level timelines

source("code/clean_timelines_unions.R")

# 7. Run the file that creates timelines at the individual level

source("code/timelines_individuals.R")

# 8. Clean individual-level timelines

source("code/clean_timelines_individuals.R")

# 9. Derive migration events

source("code/get_moves.R")

# 10. Get SES indices

source("code/compute_firstname_SES.R")

# 11. Build the sample and make Figure A1

source("code/build_data.R")

# 12. Sample description: summary table, Figure 8 and other statistics

source("code/sample_description.R")

# 13. Make Figures 1 and 7

source("code/geographic.R")

# 14. Make and tables relating to the OLS analyses of age, distance and number of moves

source("code/analysis_descriptive.R")

# 15. Make and tables relating to the FE analyses of age

source("code/analysis_siblings.R")

# 16. Make Figure A3

source("code/proportion_urban.R")

# 17. Make Figure A2

source("code/census_unmarried_youths.R")


# Merge sims results
rm(list = ls())
require(dplyr)
dir.create("outputs", showWarnings = FALSE)

# Merge SSB:
all_sims = list.files(file.path("sims", "SSB"))


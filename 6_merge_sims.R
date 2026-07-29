# Merge sims results
rm(list = ls())
require(dplyr)
require(purrr)
dir.create("outputs", showWarnings = FALSE)

# Merge SSB:
all_sims = list.files(file.path("sims", "SSB"), full.names = TRUE)
merged_df = all_sims %>% map(readRDS) %>% list_rbind()
saveRDS(merged_df, file = file.path("outputs", "SSB_merged.RDS"), compress = "xz")

# Merge R:
all_sims = list.files(file.path("sims", "R"), full.names = TRUE)
merged_df = all_sims %>% map(readRDS) %>% list_rbind()
saveRDS(merged_df, file = file.path("outputs", "R_merged.RDS"), compress = "xz")

# Merge TotB:
all_sims = list.files(file.path("sims", "TotB"), full.names = TRUE)
merged_df = all_sims %>% map(readRDS) %>% list_rbind()
saveRDS(merged_df, file = file.path("outputs", "TotB_merged.RDS"), compress = "xz")

# Merge F:
all_sims = list.files(file.path("sims", "F"), full.names = TRUE)
merged_df = all_sims %>% map(readRDS) %>% list_rbind()
saveRDS(merged_df, file = file.path("outputs", "F_merged.RDS"), compress = "xz")

# Merge FAA:
all_sims = list.files(file.path("sims", "FAA"), full.names = TRUE)
merged_df = all_sims %>% map(readRDS) %>% list_rbind()
saveRDS(merged_df, file = file.path("outputs", "FAA_merged.RDS"), compress = "xz")

# Merge inputC:
all_sims = list.files(file.path("sims", "inputC"), full.names = TRUE)
merged_df = all_sims %>% map(readRDS) %>% list_rbind()
saveRDS(merged_df, file = file.path("outputs", "inputC_merged.RDS"), compress = "xz")

# Merge predC:
all_sims = list.files(file.path("sims", "predC"), full.names = TRUE)
merged_df = all_sims %>% map(readRDS) %>% list_rbind()
saveRDS(merged_df, file = file.path("outputs", "predC_merged.RDS"), compress = "xz")

# Merge MSY:
all_sims = list.files(file.path("sims", "MSY"), full.names = TRUE)
merged_df = all_sims %>% map(readRDS) %>% list_rbind()
saveRDS(merged_df, file = file.path("outputs", "MSY_merged.RDS"), compress = "xz")

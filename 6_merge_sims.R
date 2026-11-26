# Merge sims results
rm(list = ls())
require(dplyr)
require(purrr)
dir.create("outputs", showWarnings = FALSE)

# Merge SSB:
all_sims = c(list.files(file.path("sims", "open", "SSB"), full.names = TRUE),
             list.files(file.path("sims", "closure", "SSB"), full.names = TRUE))
merged_df = all_sims %>% map(readRDS) %>% list_rbind()
saveRDS(merged_df, file = file.path("outputs", "SSB_merged.RDS"), compress = "xz")

# Merge R:
all_sims = c(list.files(file.path("sims", "open", "R"), full.names = TRUE),
             list.files(file.path("sims", "closure", "R"), full.names = TRUE))
merged_df = all_sims %>% map(readRDS) %>% list_rbind()
saveRDS(merged_df, file = file.path("outputs", "R_merged.RDS"), compress = "xz")

# Merge TotB:
all_sims = c(list.files(file.path("sims", "open", "TotB"), full.names = TRUE),
             list.files(file.path("sims", "closure", "TotB"), full.names = TRUE))
merged_df = all_sims %>% map(readRDS) %>% list_rbind()
saveRDS(merged_df, file = file.path("outputs", "TotB_merged.RDS"), compress = "xz")

# Merge F (only available for open scenarios):
all_sims = c(list.files(file.path("sims", "open", "F"), full.names = TRUE))
merged_df = all_sims %>% map(readRDS) %>% list_rbind()
saveRDS(merged_df, file = file.path("outputs", "F_merged.RDS"), compress = "xz")

# Merge predC:
all_sims = c(list.files(file.path("sims", "open", "juvF"), full.names = TRUE),
             list.files(file.path("sims", "closure", "juvF"), full.names = TRUE))
merged_df = all_sims %>% map(readRDS) %>% list_rbind()
saveRDS(merged_df, file = file.path("outputs", "juvF_merged.RDS"), compress = "xz")

# Merge predC:
all_sims = c(list.files(file.path("sims", "open", "predC"), full.names = TRUE),
             list.files(file.path("sims", "closure", "predC"), full.names = TRUE))
merged_df = all_sims %>% map(readRDS) %>% list_rbind()
saveRDS(merged_df, file = file.path("outputs", "predC_merged.RDS"), compress = "xz")

# Merge MSY:
all_sims = c(list.files(file.path("sims", "open", "MSY"), full.names = TRUE),
             list.files(file.path("sims", "closure", "MSY"), full.names = TRUE))
merged_df = all_sims %>% map(readRDS) %>% list_rbind()
saveRDS(merged_df, file = file.path("outputs", "MSY_merged.RDS"), compress = "xz")

# Merge pass (only available for open scenarios):
all_sims = c(list.files(file.path("sims", "open", "pass"), full.names = TRUE))
merged_df = all_sims %>% map(readRDS) %>% list_rbind()
saveRDS(merged_df, file = file.path("outputs", "pass_merged.RDS"), compress = "xz")

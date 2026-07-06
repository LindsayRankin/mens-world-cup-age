# PROJECT: World Cup, player ages 
# START: 2026-06-15; Monday June 15th, 2026
# CURRENT FILE: wcm_01z_finaldata: 

# Just updating most recent joins/iterative adding to the data to be a final file


dfsquads_1930_2026 <- readRDS("data_prepared/dfsquads_1930_2026_f.rds") 


# ============================================================
# WRITE FILES
# ============================================================

# .csv files for documentation/sharing
write_csv(dfsquads_1930_2026, "data_prepared/dfsquads__final_1930_2026.csv")

# .rds files for ease of use in R 
write_rds(dfsquads_1930_2026, "data_prepared/dfsquads__final_1930_2026.rds")


# ============================================================
# END
# ============================================================



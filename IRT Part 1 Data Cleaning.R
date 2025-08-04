

# Packages
library(tidyverse)
library(haven)
library(readxl)
library(mirt)

# Load in Tunisia Data
load("Tunisia data TLS sample with weights.RData")

tun_tls = Tunisia_data 
rm(Tunisia_data)

tun_tls = tun_tls %>% as_factor()

tun_tls = tun_tls %>%
  mutate(respondent_id = paste0("tunisia_tls_", 1:nrow(.)))

## PRIF Indicators

tun_tls = tun_tls %>%
  mutate(R1S = if_else(A1_a_1 == "Yes" | A1_b_1== "Yes" | A1_c_1 == "Yes" |A1_d_1 == "Yes", 1, 0),
         R2S = if_else(A2_a_1 == "Yes" | A2_b_1 == "Yes", 1, 0) %>% replace_na(0),
         EP1S = if_else(B1_A_1 == "Yes" | B1_B_1 == "Yes", 1, 0),
         EP2S = if_else(B2_A_1 == "Yes" | B2_B_1 == "Yes" | B2_C_1 == "Yes" | B2_D_1 == "Yes", 1, 0),
         PL1S = if_else(C2_a_1 == "Yes" | C2_b_1 == "Yes" | C2_c_1 == "Yes" | C2_d_1 == "Yes" | 
                          C2_e_1 == "Yes", 1, 0),
         PL3S = if_else(C2_f_1 == "Yes" , 1, 0),
         DC1S = if_else(D1_1 == "Yes", 1, 0),
         FM3S = if_else(E2_2_1 == "Yes" |E2_3_1 == "Yes", 1, 0),
         FM1S = if_else(E1_A_1 == "Yes" | E1_B_1 == "Yes" , 1, 0),
         DD1S = if_else(F_A_1 == "Yes", 1, 0),
         V3S = if_else(G1_1_1 == "Yes" | G1_3_1 == "Yes", 1, 0),
         V4S = if_else(G1_2_1 == "Yes" | G1_4_1 == "Yes", 1, 0))

table(tun_tls$R1S)
table(tun_tls$R2S)
table(tun_tls$EP1S)
table(tun_tls$EP2S)
table(tun_tls$PL1S)
table(tun_tls$PL3S)
table(tun_tls$DC1S)
table(tun_tls$FM3S)
table(tun_tls$FM1S)
table(tun_tls$DD1S)
table(tun_tls$V3S)
table(tun_tls$V4S)
# Reduce Data 

tun_tls_ind = tun_tls %>%
  select(respondent_id, R1S:V4S)

rm(tun_tls)
#### Tunisia - MR Data ####
load("Tunisia data MR sample with weights.RData")

tun_mr = mr_data %>% as_factor()
rm(mr_data)

tun_mr = tun_mr %>%
  mutate(respondent_id = paste0("tunisia_mr_", 1:nrow(.)))

tun_mr = tun_mr %>%
  mutate(R1S = if_else(A1_a_1 == "Yes" | A1_b_1== "Yes" | A1_c_1 == "Yes" |A1_d_1 == "Yes", 1, 0),
         R2S = if_else(A2_a_1 == "Yes" | A2_b_1 == "Yes", 1, 0) %>% replace_na(0),
         EP1S = if_else(B1_A_1 == "Yes" | B1_B_1 == "Yes", 1, 0),
         EP2S = if_else(B2_A_1 == "Yes" | B2_B_1 == "Yes" | B2_C_1 == "Yes" | B2_D_1 == "Yes", 1, 0),
         PL1S = if_else(C2_a_1 == "Yes" | C2_b_1 == "Yes" | C2_c_1 == "Yes" | C2_d_1 == "Yes" | 
                          C2_e_1 == "Yes", 1, 0),
         PL3S = if_else(C2_f_1 == "Yes" , 1, 0),
         DC1S = if_else(D1_1 == "Yes", 1, 0),
         FM3S = if_else(E2_2_1 == "Yes" |E2_3_1 == "Yes", 1, 0),
         FM1S = if_else(E1_A_1 == "Yes" | E1_B_1 == "Yes" , 1, 0),
         DD1S = if_else(F_A_1 == "Yes", 1, 0),
         V3S = if_else(G1_1_1 == "Yes" | G1_3_1 == "Yes", 1, 0),
         V4S = if_else(G1_2_1 == "Yes" | G1_4_1 == "Yes", 1, 0))

table(tun_mr$R1S)
table(tun_mr$R2S)
table(tun_mr$EP1S)
table(tun_mr$EP2S)
table(tun_mr$PL1S)
table(tun_mr$PL3S)
table(tun_mr$DC1S)
table(tun_mr$FM3S)
table(tun_mr$FM1S)
table(tun_mr$DD1S)
table(tun_mr$V3S)
table(tun_mr$V4S)

# Reduce Data 

tun_mr_ind = tun_mr %>%
  select(respondent_id, R1S:V4S)

rm(tun_mr)

#### Tanzania - Link Tracing Sample ####


tz_lts = read_excel("Tan FINAL LTS data (7).xlsx") %>%
  slice(-1) %>% # remove Excel dropdown row
  mutate(respondent_id = paste0("tanzania_lts_", 1:nrow(.)))

tz_lts = tz_lts %>%
  mutate(R1S = str_detect(Q43, "R1S") %>% as.numeric(),
         R2S = str_detect(Q43, "R2S") %>% as.numeric(),
         EP1S = (Q77 == "Yes") %>% as.numeric(),
         EP2S = (`Q85#2_1` == "Yes" |
                   `Q85#2_2` == "Yes" |
                   `Q85#2_3` == "Yes") %>% as.numeric(),
         PL1S = (`Q99#2_1` == "Yes" |
                   `Q99#2_2` == "Yes" |
                   `Q99#2_3` == "Yes" | 
                   `Q100#2_1` == "Yes" |
                   `Q100#2_2` == "Yes") %>% as.numeric(),
         PL3S = (`Q100#2_3` == "Yes") %>% as.numeric(),
         DC1S = (Q58 == "Yes") %>% as.numeric(),
         FM3S = (`Q96#2_1` == "Yes" |
                   `Q96#2_2` == "Yes" |
                   `Q96#2_3` == "Yes" |
                   `Q96#2_4` == "Yes" |
                   `Q97#2_1` == "Yes" |
                   `Q97#2_2` == "Yes") %>% as.numeric(),
         FM1S = (Q102 == "Yes") %>% as.numeric(),
         DD1S = (Q87 == "Yes") %>% as.numeric() %>% replace_na(0),
         V3S = (`Q111#2_1` == "Yes" |
                  `Q111#2_2` == "Yes" |
                  `Q111#2_3` == "Yes" |
                  `Q111#2_4` == "Yes" |
                  `Q111#2_5` == "Yes" |
                  `Q111#2_6` == "Yes") %>% as.numeric(),
         V4S = (`Q112#2_1` == "Yes" |
                  `Q112#2_2` == "Yes" |
                  `Q112#2_3` == "Yes") %>% as.numeric())

table(tz_lts$R1S)
table(tz_lts$R2S)
table(tz_lts$EP1S)
table(tz_lts$EP2S)
table(tz_lts$PL1S)
table(tz_lts$PL3S)
table(tz_lts$DC1S)
table(tz_lts$FM3S)
table(tz_lts$FM1S)
table(tz_lts$DD1S)
table(tz_lts$V3S)
table(tz_lts$V4S)

tz_lts_ind = tz_lts %>%
  select(respondent_id, R1S:V4S)

rm(tz_lts)

#### Tanzania - Household Survey ####

tz_hh = read_excel("FINAL tanhh_survey (2).xlsm") %>% 
  mutate(respondent_id = paste0("tanzania_hh_", 1:nrow(.)))

tz_hh = tz_hh %>%
  mutate(R1S = str_detect(Q43, "R1S") %>% as.numeric(),
         R2S = str_detect(Q43, "R2S") %>% as.numeric(),
         EP1S = (Q77 == "Yes") %>% as.numeric(),
         EP2S = (`Q85.2_1` == "Yes" |
                   `Q85.2_2` == "Yes" |
                   `Q85.2_3` == "Yes") %>% as.numeric(),
         PL1S = (`Q99.2_1` == "Yes" |
                   `Q99.2_2` == "Yes" |
                   `Q99.2_3` == "Yes" | 
                   `Q100.2_1` == "Yes" |
                   `Q100.2_2` == "Yes") %>% as.numeric(),
         PL3S = (`Q100.2_3` == "Yes") %>% as.numeric(),
         DC1S = (Q58 == "Yes") %>% as.numeric(),
         FM3S = (`Q96.2_1` == "Yes" |
                   `Q96.2_2` == "Yes" |
                   `Q96.2_3` == "Yes" |
                   `Q96.2_4` == "Yes" |
                   `Q97.2_1` == "Yes" |
                   `Q97.2_2` == "Yes") %>% as.numeric(),
         FM1S = (Q102 == "Yes") %>% as.numeric(),
         DD1S = (Q87 == "Yes") %>% as.numeric() %>% replace_na(0),
         V3S = (`Q111.2_1` == "Yes" |
                  `Q111.2_2` == "Yes" |
                  `Q111.2_3` == "Yes" |
                  `Q111.2_4` == "Yes" |
                  `Q111.2_5` == "Yes" |
                  `Q111.2_6` == "Yes") %>% as.numeric(),
         V4S = (`Q112.2_1` == "Yes" |
                  `Q112.2_2` == "Yes" |
                  `Q112.2_3` == "Yes") %>% as.numeric())

table(tz_hh$R1S)
table(tz_hh$R2S)
table(tz_hh$EP1S)
table(tz_hh$EP2S)
table(tz_hh$PL1S)
table(tz_hh$PL3S)
table(tz_hh$DC1S)
table(tz_hh$FM3S)
table(tz_hh$FM1S)
table(tz_hh$DD1S)
table(tz_hh$V3S)
table(tz_hh$V4S)

tz_hh_ind = tz_hh %>%
  select(respondent_id, R1S:V4S)

rm(tz_hh)

#### Costa Rica - Link Tracing Sample ####

cr_lts = read_excel("FINAL CR LTS  (6).xlsx") %>%
  slice(-1) %>% # remove Excel dropdown row
  mutate(respondent_id = paste0("costarica_lts_", 1:nrow(.)))

cr_lts = cr_lts %>%
  mutate(R1S = str_detect(Q40, "R1S") %>% as.numeric(),
         R2S = str_detect(Q40, "R2S") %>% as.numeric(),
         EP1S = (Q64 == "Yes") %>% as.numeric(),
         EP2S = (`Q72#2_1` == "Yes" |
                   `Q72#2_2` == "Yes" |
                   `Q72#2_3` == "Yes") %>% as.numeric(),
         PL1S = (`Q81#2_1` == "Yes" |
                   `Q81#2_2` == "Yes" |
                   `Q81#2_3` == "Yes" | 
                   `Q82#2_1` == "Yes" |
                   `Q82#2_2` == "Yes") %>% as.numeric(),
         PL3S = (`Q82#2_3` == "Yes") %>% as.numeric(),
         DC1S = (Q47 == "Yes") %>% as.numeric(),
         FM3S = (`Q78#2_1` == "Yes" |
                   `Q78#2_2` == "Yes" |
                   `Q78#2_3` == "Yes" |
                   `Q78#2_4` == "Yes" |
                   `Q79#2_1` == "Yes" |
                   `Q79#2_2` == "Yes") %>% as.numeric(),
         FM1S = (Q84 == "Yes") %>% as.numeric(),
         DD1S = (Q75 == "Yes") %>% as.numeric(),
         V3S = (`Q91#2_1` == "Yes" |
                  `Q91#2_2` == "Yes" |
                  `Q91#2_3` == "Yes" |
                  `Q91#2_4` == "Yes" |
                  `Q91#2_5` == "Yes" |
                  `Q91#2_6` == "Yes") %>% as.numeric(),
         V4S = (`Q92#2_1` == "Yes" |
                  `Q92#2_2` == "Yes" |
                  `Q92#2_3` == "Yes") %>% as.numeric())

table(cr_lts$R1S, useNA = "ifany")
table(cr_lts$R2S, useNA = "ifany")
table(cr_lts$EP1S, useNA = "ifany")
table(cr_lts$EP2S, useNA = "ifany")
table(cr_lts$PL1S, useNA = "ifany")
table(cr_lts$PL3S, useNA = "ifany")
table(cr_lts$DC1S, useNA = "ifany")
table(cr_lts$FM3S, useNA = "ifany")
table(cr_lts$FM1S, useNA = "ifany")
table(cr_lts$DD1S, useNA = "ifany")
table(cr_lts$V3S, useNA = "ifany")
table(cr_lts$V4S, useNA = "ifany")

cr_lts_ind = cr_lts %>%
  select(respondent_id, R1S:V4S)

rm(cr_lts)

#### Costa Rica - Household Survey ####

cr_hh = read_excel("FINAL CR_HH_survey (2).xlsm") %>% 
  mutate(respondent_id = paste0("costarica_hh_", 1:nrow(.)))

cr_hh = cr_hh %>%
  mutate(R1S = str_detect(Q40, "R1S") %>% as.numeric(),
         R2S = str_detect(Q40, "R2S") %>% as.numeric(),
         EP1S = (Q64 == "Yes") %>% as.numeric(),
         EP2S = (`Q72.2_1` == "Yes" |
                   `Q72.2_2` == "Yes" |
                   `Q72.2_3` == "Yes") %>% as.numeric(),
         PL1S = (`Q81.2_1` == "Yes" |
                   `Q81.2_2` == "Yes" |
                   `Q81.2_3` == "Yes" | 
                   `Q82.2_1` == "Yes" |
                   `Q82.2_2` == "Yes") %>% as.numeric(),
         PL3S = (`Q82.2_3` == "Yes") %>% as.numeric(),
         DC1S = (Q47 == "Yes") %>% as.numeric(),
         FM3S = (`Q78.2_1` == "Yes" |
                   `Q78.2_2` == "Yes" |
                   `Q78.2_3` == "Yes" |
                   `Q78.2_4` == "Yes" |
                   `Q79.2_1` == "Yes" |
                   `Q79.2_2` == "Yes") %>% as.numeric(),
         FM1S = (Q84 == "Yes") %>% as.numeric(),
         DD1S = (Q75 == "Yes") %>% as.numeric(),
         V3S = (`Q91.2_1` == "Yes" |
                  `Q91.2_2` == "Yes" |
                  `Q91.2_3` == "Yes" |
                  `Q91.2_4` == "Yes" |
                  `Q91.2_5` == "Yes" |
                  `Q91.2_6` == "Yes") %>% as.numeric(),
         V4S = (`Q92.2_1` == "Yes" |
                  `Q92.2_2` == "Yes" |
                  `Q92.2_3` == "Yes") %>% as.numeric())

table(cr_hh$R1S, useNA = "ifany")
table(cr_hh$R2S, useNA = "ifany")
table(cr_hh$EP1S, useNA = "ifany")
table(cr_hh$EP2S, useNA = "ifany")
table(cr_hh$PL1S, useNA = "ifany")
table(cr_hh$PL3S, useNA = "ifany")
table(cr_hh$DC1S, useNA = "ifany")
table(cr_hh$FM3S, useNA = "ifany")
table(cr_hh$FM1S, useNA = "ifany")
table(cr_hh$DD1S, useNA = "ifany")
table(cr_hh$V3S, useNA = "ifany")
table(cr_hh$V4S, useNA = "ifany")

cr_hh_ind = cr_hh %>%
  select(respondent_id, R1S:V4S)

rm(cr_hh)

#### Morocco - Mark Recapture ####

load("Morocco MR clean.RData")

mor_mr = Morocco_data
rm(Morocco_data)

mor_mr = mor_mr %>%
  mutate(respondent_id = paste0("morocco_mr_", 1:nrow(.)))

mor_mr = mor_mr %>%
  mutate(R1S = if_else(q5_1A_current == "1" | q5_1B_current == "1", 1, 0),
         R2S = if_else(q5_1C_current == "1" | q5_1D_current == "1", 1, 0),
         EP1S = if_else(q6_1A_current == "1" | q6_1B_current == "1", 1, 0),
         EP2S = if_else(q6_2A_current == "1" | q6_2B_current == "1" | 
                          q6_2C_current == "1" | q6_2D_current == "1", 1, 0),
         PL1S = if_else(q7_1A_current == "1" | q7_1B_current == "1" |
                          q7_1C_current == "1" | q7_1D_current == "1" |
                          q7_1E_current == "1", 1, 0),
         PL3S = if_else(q7_1F_current == "1", 1, 0),
         DC1S = if_else(q8_1_current == "1", 1, 0),
         FM1S = if_else(q9_1A_current == "1" | q9_1B_current == "1", 1, 0),
         FM3S = if_else(q9_2A_current == "1" | q9_2B_current == "1" |
                          q9_3_current == "1", 1, 0),
         DD1S = if_else(q10_1_current == "1", 1, 0),
         V3S = if_else(q11_1A_current == "1" | q11_1C_current == "1", 1, 0),
         V4S = if_else(q11_1B_current == "1" | q11_1D_current == "1", 1, 0))

mor_mr_ind = mor_mr %>%
  select(respondent_id, R1S:V4S)

rm(mor_mr)

#### Morocco - RDS ####

load("Morocco RDS Clean.RData")
mor_rds = Morocco_data_RDS
rm(adjacency, G, loc, Morocco_data, Morocco_data_RDS,
   Morocco_RDS_weights, Morocco_data_with_resample_weights,
   C, cap, check.valid, j1, j2, j3, k, max.coupons, netdesign,
   names, population.size, R, seeds, vertex.color, vertex.label,
   vertex.size, wave_info, x, y)

mor_rds = mor_rds %>%
  mutate(respondent_id = paste0("morocco_rds_", 1:nrow(.)))

mor_rds = mor_rds %>%
  mutate(R1S = if_else(current_7_a == "1" | current_7_b == "1", 1, 0),
         R2S = if_else(current_7_c == "1" | current_7_d == "1", 1, 0),
         EP1S = if_else(q8_1currenta == "1" | q8_1currentb == "1", 1, 0),
         EP2S = if_else(q8_2currenta == "1" | q8_2currentb == "1" | 
                          q8_2currentc == "1" | q8_2currentd == "1", 1, 0),
         PL1S = if_else(q9_1currenta == "1" | q9_1currentb == "1" |
                          q9_1currentc == "1" | q9_1currentd == "1" |
                          q9_1currente == "1", 1, 0),
         PL3S = if_else(q9_1currentf == "1", 1, 0),
         DC1S = if_else(q10_1current == "1", 1, 0),
         FM1S = if_else(q11_1currenta == "1" | q11_1currentb == "1", 1, 0),
         FM3S = if_else(q11_2currenta == "1" | q11_2currentb == "1" |
                          q11_2currentc == "1", 1, 0),
         DD1S = if_else(q12_current == "1", 1, 0),
         V3S = if_else(q13_1currenta == "1" | q13_1currentc == "1", 1, 0),
         V4S = if_else(q13_1currentb == "1" | q13_1currentd == "1", 1, 0))

mor_rds_ind = mor_rds %>%
  select(respondent_id, R1S:V4S)

rm(mor_rds)

#### Convert to Long ####

# Tunisia

tun_tls_long = tun_tls_ind %>%
  pivot_longer(R1S:V4S,
               names_to = "item",
               values_to = "response") %>%
  mutate(sample = "Tunisia TLS",
         sample_instance = "sample 1",
         country = "Tunisia")

tun_mr_long = tun_mr_ind %>%
  pivot_longer(R1S:V4S,
               names_to = "item",
               values_to = "response") %>%
  mutate(sample = "Tunisia MR",
         sample_instance = "sample 2",
         country = "Tunisia")

# Tanzania

tz_lts_long = tz_lts_ind %>%
  pivot_longer(R1S:V4S,
               names_to = "item",
               values_to = "response") %>%
  mutate(sample = "Tanzania LTS",
         sample_instance = "sample 1",
         country = "Tanzania")

tz_hh_long = tz_hh_ind %>%
  pivot_longer(R1S:V4S,
               names_to = "item",
               values_to = "response") %>%
  mutate(sample = "Tanzania HH",
         sample_instance = "sample 2",
         country = "Tanzania")

# Costa Rica

cr_lts_long = cr_lts_ind %>%
  pivot_longer(R1S:V4S,
               names_to = "item",
               values_to = "response") %>%
  mutate(sample = "Costa Rica LTS",
         sample_instance = "sample 1",
         country = "Costa Rica")

cr_hh_long = cr_hh_ind %>%
  pivot_longer(R1S:V4S,
               names_to = "item",
               values_to = "response") %>%
  mutate(sample = "Costa Rica HH",
         sample_instance = "sample 2",
         country = "Costa Rica")

# Morocco

mor_mr_long = mor_mr_ind %>%
  pivot_longer(R1S:V4S,
               names_to = "item",
               values_to = "response") %>%
  mutate(sample = "Morocco MR",
         sample_instance = "sample 1",
         country = "Morocco")

mor_rds_long = mor_rds_ind %>%
  pivot_longer(R1S:V4S,
               names_to = "item",
               values_to = "response") %>%
  mutate(sample = "Morocco RDS",
         sample_instance = "sample 2",
         country = "Morocco")

# Combined wide-format files

mor_wide = bind_rows(
  mor_mr_ind,
  mor_rds_ind
) %>%
  mutate(country = "Morocco")

tz_wide = bind_rows(
  tz_lts_ind,
  tz_hh_ind
) %>%
  mutate(country = "Tanzania")

tun_wide = bind_rows(
  tun_tls_ind,
  tun_mr_ind
) %>%
  mutate(country = "Tunisia")

combo_wide = bind_rows(
  mor_wide,
  tz_wide,
  tun_wide
)

rm(tun_tls_ind, tun_mr_ind,
   tz_lts_ind, tz_hh_ind,
   cr_lts_ind, cr_hh_ind,
   mor_mr_ind, mor_rds_ind)

combo_long = bind_rows(
  tun_tls_long,
  tun_mr_long,
  tz_lts_long,
  tz_hh_long,
  cr_lts_long,
  cr_hh_long,
  mor_mr_long,
  mor_rds_long
)

rm(tun_tls_long,
   tun_mr_long,
   tz_lts_long,
   tz_hh_long,
   cr_lts_long,
   cr_hh_long,
   mor_mr_long,
   mor_rds_long)
# Remove Costa Rica to focus on domestic workers

combo_long = combo_long %>%
  filter(country != "Costa Rica")

# Summary Checks

combo_long = combo_long %>%
  mutate(item = factor(item, levels = c("R1S", "R2S",
                                        "EP1S", "EP2S",
                                        "PL1S", "PL3S",
                                        "DC1S",
                                        "FM1S", "FM3S",
                                        "DD1S",
                                        "V3S", "V4S")),
         country = factor(country),
         sample_instance = factor(sample_instance))

summary(combo_long)

combo_long %>% 
  select(respondent_id, country, item, response) %>%
  head(15)

combo_long %>%
  summarize(n = n_distinct(respondent_id),
            item_responses = nrow(.))
# Overall
combo_long %>%
  group_by(item) %>%
  summarize(tot = sum(response, na.rm = TRUE),
            prob = mean(response, na.rm = TRUE),
            nmiss = sum(is.na(response))) %>%
  arrange(item) %>%
  print(n = nrow(.))

# By Country

combo_long %>%
  group_by(country) %>%
  summarize(n = n_distinct(respondent_id),
            item_responses = n())

combo_long %>%
  group_by(country, item) %>%
  summarize(tot = sum(response, na.rm = TRUE),
            prob = mean(response, na.rm = TRUE),
            nmiss = sum(is.na(response))) %>%
  arrange(item) %>%
  print(n = nrow(.))


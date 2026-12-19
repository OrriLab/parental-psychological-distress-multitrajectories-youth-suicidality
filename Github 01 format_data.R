################################################################################-----------
# Project   : MCS sweep1-8 parent psychological distress and child suicidality
# Purpose   : create data for analysis project 1
# Version   : 0.1.0
# Author    : Huirong luo, Marilyn Ahun, Goodman Sherryl, Massimiliano Orri
# Created   : 2026-10-20
# Updated   : 2026-10-22
#reference. : https://cls-data.github.io/docs/mcs.html
# Notes     :
###############################################################################
options(stringsAsFactors = FALSE)
set.seed(123) 

## ---- 1) clear session (optional) ------------------------------------------
rm(list = ls(all.names = TRUE))
while (dev.cur() > 1) dev.off()
gc()
R.version.string
rstudioapi::versionInfo()$version
getwd()
cat("\nPlatform:\n")
print(R.version$platform)
## ---- libraries ----------------------------------------------------------
library(haven)
library(dplyr)
library(tidyverse)
library(glue)
library(labelled)
library(purrr)
library(janitor)
library(mice)
library(car)
library(tableone)
library("gt")
library(gtsummary)
library(forestmodel)
## ---- import data ---------------------------------------------------------------
import_dir <- file.path(getwd(), "datasweep1-8")
import_files <- list.files(import_dir, pattern = "\\.dta$", full.names = TRUE)
imported <- tools::file_path_sans_ext(basename(import_files))
invisible(
  lapply(seq_along(import_files), function(i) {
    assign(imported[i], read_dta(import_files[i]), envir = .GlobalEnv)
  })
)

#CM demographics from s1 and s2-----------
#cm_ethnicity
df_ethnicity <- bind_rows(
  mcs1_cm_derived %>%filter(ACNUM00 == 1) %>%
    transmute(MCSID,DC06E00 = as.numeric(ADC06E00), source = 1),
  mcs2_cm_derived %>%
    filter(BCNUM00 == 1) %>%
    transmute(MCSID,DC06E00 = as.numeric(BDC06E00),source = 2
    )
) %>%
  # NA
  mutate(DC06E00 = ifelse(DC06E00 < 0, NA, DC06E00)) %>%
  arrange(MCSID, source) %>% group_by(MCSID) %>%
  summarise(cm_ETH = first(na.omit(DC06E00)),  # first non-NA value
            .groups = "drop"
  ) %>%
  # White / Non-White
  mutate(
    cm_ETH = case_when(cm_ETH == 1~ "White",cm_ETH %in% 2:6 ~ "Non-White",TRUE~ NA_character_
    )
  )
table(df_ethnicity$cm_ETH)
dim(df_ethnicity) #19223
#family_income(quantiles)-----------
mcs1_family_derived%>%count(AOECDUK0)
df_income <- bind_rows(
  mcs1_family_derived %>%transmute(MCSID,OECDUK0 = as.numeric(AOECDUK0),source = 1),
  mcs2_family_derived %>%transmute(MCSID,OECDUK0 = as.numeric(BOECDUK0),source = 2),
) %>%
  mutate(OECDUK0 = replace(OECDUK0, OECDUK0 < 0, NA)) %>%
  arrange(MCSID, source) %>%group_by(MCSID) %>%
  summarise(cm_INC = first(na.omit(OECDUK0)),.groups = "drop"
  ) %>%
  mutate(cm_INC = case_when(
    cm_INC %in% 1:2 ~ "Low",
    cm_INC== 3   ~ "Middle",
    cm_INC %in% 4:5 ~"High",
    TRUE               ~ NA_character_
  ))
dim(df_income) #19221
table(df_income$cm_INC)

mcs1_family_derived %>% count(ADFINH00)
mcs2_family_derived %>% count(BDFINH00)
df_father_coresidence <- bind_rows(
  mcs1_family_derived %>%
    transmute(MCSID,DFINH00_raw = ADFINH00,source = 1),
  mcs2_family_derived %>%
    transmute(MCSID,DFINH00_raw = BDFINH00,source = 2)
) %>%
  arrange(MCSID, source) %>%
  group_by(MCSID) %>%
  summarise(
    DFINH00_raw = {
      val <- na.omit(DFINH00_raw)
      if (length(val) > 0) val[1] else NA_real_
    },
    .groups = "drop"
  ) %>%
  mutate(
    Fa_res = case_when(
      DFINH00_raw %in% c(1) ~ "Yes",         # 1 = Resident in household
      DFINH00_raw %in% c(2,3) ~ "No",  # 2 = not resident in household, 3 = deseased
      TRUE ~ NA_character_                   # -9, -8, -1, NA
    )
  ) %>%
  select(MCSID, Fa_res)
table(df_father_coresidence$Fa_res)
df_mother_coresidence <- bind_rows(
  mcs1_family_derived %>%
    transmute(MCSID,DMINH00_raw = ADMINH00,source = 1),
  mcs2_family_derived %>%
    transmute(MCSID,DMINH00_raw = BDMINH00,source = 2)
) %>%
  arrange(MCSID, source) %>%
  group_by(MCSID) %>%
  summarise(
    DMINH00_raw = {
      val <- na.omit(DMINH00_raw)
      if (length(val) > 0) val[1] else NA_real_
    },
    .groups = "drop"
  ) %>%
  mutate(
    Mo_res = case_when(
      DMINH00_raw %in% c(1) ~ "Yes",         # 1 = Resident in household
      DMINH00_raw %in% c(2,3) ~ "No",  # 2 = not resident in household, 3 = deseased
      TRUE ~ NA_character_                   # -9, -8, -1, NA
    )
  ) %>%
  select(MCSID, Mo_res)
table(df_mother_coresidence$Mo_res)
#cm_sex
mcs1_hhgrid %>% count(AHCSEX00) #1 Male, 2 Female
df_sex <- bind_rows(
  mcs1_hhgrid %>%
    filter(APNUM00 == 100) %>%
    transmute(MCSID,HCSEX00 = as.numeric(AHCSEX00), source = 1),
  mcs2_hhgrid %>%
    filter(BPNUM00 == 100) %>%
    transmute(MCSID,HCSEX00 = as.numeric(BHCSEX00),source = 2)
) %>%
  mutate(HCSEX00 = replace(HCSEX00, HCSEX00 < 0, NA)
  ) %>%
  arrange(MCSID, source) %>%group_by(MCSID) %>%
  summarise(HCSEX00 = first(na.omit(HCSEX00)),.groups = "drop"
  ) %>%
  mutate(HCSEX00 = factor(HCSEX00))
dim(df_sex) #19222

df_cm_dem <- df_ethnicity %>%
  full_join(df_income, by = "MCSID") %>%
  full_join(df_sex, by = "MCSID") %>%
  full_join(df_mother_coresidence, by = "MCSID") %>%
  full_join(df_father_coresidence, by = "MCSID") 
dim(df_cm_dem) #19223

#cm_sa_mcs7+8----
mcs7_cm_interview %>% count(GCSUIC00)#life time
mcs8_23y_cm_survey%>%count(hssuic00) #life time
mcs8_23y_cm_survey%>%count(hssuyr00) #last year, this is asked only when participants reply yes at hssuic00 (life time s8), so i do not use this variable
mcs8_23y_cm_survey %>%
  count(hssuic00, hssuyr00)
mcs8_23y_cm_survey %>%
  filter(hssuyr00 == 1) %>%
  count(hssuic00)
mcs8_23y_cm_survey %>%
  filter(hssuyr00 == 1) %>%
  summarise(
    n_last_year_yes = n(),
    n_lifetime_yes = sum(hssuic00 == 1, na.rm = TRUE),
    all_lifetime_yes = all(hssuic00 == 1)
  )

df_cm_s7_SA <- mcs7_cm_interview %>%
  filter(GCNUM00 == 1) %>%
  transmute(
    MCSID,
    SA = case_when(
      GCSUIC00 == 1 ~ 1,
      GCSUIC00 == 2 ~ 0,
      TRUE ~ NA_real_
    )
  )
df_cm_s8_SA <- mcs8_23y_cm_survey %>%
  filter(hcnum00 == 1) %>%
  transmute(
    MCSID = mcsid,
    SA = case_when(
      hssuic00 == 1 ~ 1,
      hssuic00 == 2 ~ 0,
      TRUE ~ NA_real_
    )
  )

df_cm_s7_s8_SA <- full_join(
  df_cm_s7_SA,
  df_cm_s8_SA,
  by = "MCSID",
  suffix = c("_s7", "_s8")
) %>%
  mutate(
    SA = case_when(
      is.na(SA_s7) & is.na(SA_s8) ~ NA_real_,
      coalesce(SA_s7, 0) + coalesce(SA_s8, 0) >= 1 ~ 1,
      TRUE ~ 0
    )
  ) %>%
  select(MCSID, SA, SA_s7, SA_s8)

table(df_cm_s7_s8_SA$SA, useNA = "ifany")
###parents id-------------
mcs1_hhgrid %>%
  count(AHCREL00) # relationship to a cohort member
mcs1_hhgrid %>%
  count(AHPSEX00) #biological parent sex
hhgrid_list <- list(
  list(df = mcs1_hhgrid, HCREL = "AHCREL00", HPSEX = "AHPSEX00", PNUM = "APNUM00"),
  list(df = mcs2_hhgrid, HCREL = "BHCREL00", HPSEX = "BHPSEX00", PNUM = "BPNUM00"),
  list(df = mcs3_hhgrid, HCREL = "CHCREL00", HPSEX = "CHPSEX00", PNUM = "CPNUM00"),
  list(df = mcs4_hhgrid, HCREL = "DHCREL00", HPSEX = "DHPSEX00", PNUM = "DPNUM00"),
  list(df = mcs5_hhgrid, HCREL = "ECREL0000", HPSEX = "EPSEX0000", PNUM = "EPNUM00"), # not same structure
  list(df = mcs6_hhgrid, HCREL = "FHCREL00", HPSEX = "FHPSEX00", PNUM = "FPNUM00")
)
df_mo_id <- map_df(hhgrid_list, function(x) {
  df <- x$df
  df <- df %>%
    rename(
      HCREL00 = x$HCREL,
      HPSEX00 = x$HPSEX,
      PNUM00 = x$PNUM
    ) %>%
    filter(HCREL00 == 7, HPSEX00 == 2) %>%  #natural mother
    select(MCSID, PNUM00)
})
df_mo_id <- df_mo_id %>%
  distinct(MCSID, PNUM00)
df_fa_id <- map_df(hhgrid_list, function(x) {
  df <- x$df
  df <- df %>%
    rename(
      HCREL00 = x$HCREL,
      HPSEX00 = x$HPSEX,
      PNUM00 = x$PNUM
    ) %>%
    filter(HCREL00 == 7, HPSEX00 == 1) %>%  #natural father
    select(MCSID, PNUM00)
})
df_fa_id <- df_fa_id %>%
  distinct(MCSID, PNUM00)

dim(df_mo_id)
dim(df_fa_id)
head(df_fa_id)
head(df_mo_id)

df_parent_lookup <- bind_rows(
  df_mo_id %>% mutate(parent = "mother"),
  df_fa_id %>% mutate(parent = "father")
) %>%
  select(MCSID, PNUM00, parent) %>%
  mutate(parent = factor(parent, levels = c("mother", "father")))
dim(df_parent_lookup)
#check replicat
df_parent_lookup %>%
  count(MCSID, PNUM00) %>%
  filter(n > 1)

problem_mcsid <- df_parent_lookup %>%
  count(MCSID, PNUM00) %>%
  filter(n > 1) %>%
  distinct(MCSID) %>%
  pull(MCSID)
df_parent_lookup <- df_parent_lookup %>%
  filter(!MCSID %in% problem_mcsid)

df_parent_lookup %>%
  count(MCSID, parent) %>%
  filter(n > 1)
# Manual adjudication of ambiguous biological parent identification across survey waves.
# A total of 18 ambiguous cases were reviewed.
# One biological parent was retained in 16 cases.
# Both candidate parents were excluded in 2 cases.
#
# Individual-level decisions are stored separately
# and are not included in the public repository.
source("CONFIDENTIAL Github confidential exclude id.r")  #exclude 20 parent id manually, 16 id were kept
df_parent_lookup <- df_parent_lookup %>%
  anti_join(exclude_ids, by = c("MCSID", "PNUM00")) #35783
#parents demo-----------
myvars_mcs1_parent_derived <- c("MCSID","APNUM00","ADDAGB00","ADDNVQ00","ADDRLG00","ADD06E00") 
myvars_mcs2_parent_derived <- c("MCSID","BPNUM00","BDDAGB00","BDDNVQ00","BDDRLG00","BDD06E00")
#age at birth, education, religion, ethinicity
mcs1_parent_derived %>% count(ADDRLG00)
mcs1_parent_derived %>% count(ADDNVQ00)
mcs1_parent_derived %>% count(ADD06E00)
df_parent_dem <- bind_rows(
  mcs1_parent_derived %>% select(all_of(myvars_mcs1_parent_derived)) %>% 
    transmute(MCSID, PNUM00 = APNUM00, DDAGB00 = as.numeric(ADDAGB00), DDNVQ00 = as.numeric(ADDNVQ00),
              DDRLG00 = as.numeric(ADDRLG00), DD06E00 = as.numeric(ADD06E00),
              source = 1),
  mcs2_parent_derived %>% select(all_of(myvars_mcs2_parent_derived)) %>% 
    transmute(MCSID, PNUM00 = BPNUM00, DDAGB00 = as.numeric(BDDAGB00), DDNVQ00 = as.numeric(BDDNVQ00),
              DDRLG00 = as.numeric(BDDRLG00),DD06E00 = as.numeric(BDD06E00),
              source = 2)
) %>%
  mutate(
    across(c(DDAGB00, DDNVQ00, DDRLG00, DD06E00),
           ~ ifelse(. < 0, NA_real_, .)),
    DDRLG00 = case_when(
      DDRLG00 == 8        ~ "None",
      DDRLG00 %in% 1:7    ~ "Any Religion",
      TRUE                ~ NA_character_),
    DD06E00 = case_when(
      DD06E00 == 1        ~ "White",
      DD06E00 %in% 2:6    ~ "Non-White",
      TRUE                ~ NA_character_),
    # NVQ 
    DDNVQ00 = case_when(
      DDNVQ00 %in% 1:2            ~ "< O-level",
      DDNVQ00 %in% 3            ~ "= O-level",
      DDNVQ00 %in% 4:5            ~ ">= A-level",
      TRUE                        ~ NA_character_)
  ) %>% arrange(MCSID, PNUM00, source) %>% group_by(MCSID, PNUM00) %>% summarise(
    across(
      c(DDAGB00, DDNVQ00, DDRLG00, DD06E00), 
      ~ {
        val <- .[!is.na(.)]
        if (length(val) > 0) val[1] else NA
      }
    ),
    .groups = "drop"
  ) %>% mutate(DDRLG00 = factor(DDRLG00), DD06E00 = factor(DD06E00), DDNVQ00 = factor(DDNVQ00))
#parent kessler s2-6 derived---------
#baseline sweep 2
df_parent_k6_baseline <- mcs2_parent_derived %>%
  select(
    MCSID,
    PNUM00 = BPNUM00,
    baseline_k6 = BDKESS00
  ) %>%
  mutate(
    baseline_k6 = ifelse(baseline_k6 < 0, NA, baseline_k6)
  ) %>%
  select(MCSID, PNUM00, baseline_k6) 
df_parent_dem <- df_parent_dem %>%
  full_join(df_parent_k6_baseline, by = c("MCSID", "PNUM00"))
#k6>13
sweeps <- list(
  "2" = list(file=mcs2_parent_derived, PNUM00="BPNUM00", KESS00="BDKESS00"),
  "3" = list(file=mcs3_parent_derived, PNUM00="CPNUM00", KESS00="CDKESS00"),
  "4" = list(file=mcs4_parent_derived, PNUM00="DPNUM00", KESS00="DDKESSLER"),
  "5" = list(file=mcs5_parent_derived, PNUM00="EPNUM00", KESS00="EDKESSL"),
  "6" = list(file=mcs6_parent_derived, PNUM00="FPNUM00", KESS00="FDKESSL")
)

df_parent_k6_sweeps <- imap_dfr(sweeps, ~ {
  .x$file %>%
    select(MCSID, all_of(.x$PNUM00), all_of(.x$KESS00)) %>%
    rename(
      PNUM00 = all_of(.x$PNUM00),
      KESS00_raw = all_of(.x$KESS00)
    ) %>%
    mutate(
      KESS00_dep = ifelse(KESS00_raw < 0, NA_real_, KESS00_raw),
      sweep = .y
    ) %>%
    select(MCSID, PNUM00, KESS00_dep, sweep)
})

dim(df_parent_k6_sweeps)

item_sweeps <- list(
  "2" = list(
    file   = mcs2_parent_interview, 
    PNUM00 = "BPNUM00", 
    ITEMS  = c("BPPHDE00", "BPPHHO00", "BPPHRF00", "BPPHEE00", "BPPHWO00", "BPPHNE00")
  ),
  "3" = list(
    file   = mcs3_parent_interview, 
    PNUM00 = "CPNUM00", 
    ITEMS  = c("CPPHDE00", "CPPHHO00", "CPPHRF00", "CPPHEE00", "CPPHWO00", "CPPHNE00")
  ),
  "4" = list(
    file   = mcs4_parent_interview, 
    PNUM00 = "DPNUM00", 
    ITEMS  = c("DPPHDE00", "DPPHHO00", "DPPHRF00", "DPPHEE00", "DPPHWO00", "DPPHNE00")
  ),
  "5" = list(
    file   = mcs5_parent_interview, 
    PNUM00 = "EPNUM00", 
    ITEMS  = c("EPPHDE00", "EPPHHO00", "EPPHRF00", "EPPHEE00", "EPPHWO00", "EPPHNE00")
  ),
  "6" = list(
    file   = mcs6_parent_interview, 
    PNUM00 = "FPNUM00", 
    ITEMS  = c("FPPHDE00", "FPPHHO00", "FPPHRF00", "FPPHEE00", "FPPHWO00", "FPPHNE00")
  )
)

df_parent_k6_items_long <- imap_dfr(item_sweeps, ~ {
  .x$file %>%
    select(MCSID, PNUM00 = all_of(.x$PNUM00), all_of(.x$ITEMS)) %>%
    # reverse score, before, all of the time-1, now -4
    mutate(across(all_of(.x$ITEMS), ~ {
      val <- ifelse(. < 0, NA_real_, as.numeric(.))
      5 - val
    })) %>%
    # depressed k1, hopeless k2, restless k3, effort k4, worthless k5, nervous k6
    rename_with(~ paste0("k", 1:6), all_of(.x$ITEMS)) %>%
    mutate(sweep = .y) %>%
    select(MCSID, PNUM00, sweep, k1, k2, k3, k4, k5, k6)
})

df_parent_kess_sweep_long <- df_parent_lookup %>%
  left_join(df_parent_k6_sweeps, by = c("MCSID", "PNUM00")) #for mplus only
df_parent_long <- df_parent_kess_sweep_long %>%
  left_join(df_parent_k6_items_long, by = c("MCSID", "PNUM00","sweep")) %>%
  left_join(df_cm_s7_s8_SA, by = "MCSID")
df_parent_kess_item <- df_parent_long
df_parent_wave_count <- df_parent_long %>%
  group_by(MCSID, parent) %>%
  summarise(
    n_valid = sum(!is.na(KESS00_dep)),  
    .groups = "drop"
  )

dim(df_parent_long)

df_parent_dep_summary <- df_parent_long %>%
  group_by(MCSID, PNUM00,parent) %>%
  summarise(
    KESS_dep = if (all(is.na(KESS00_dep))) {
      NA_real_
    } else {
      as.numeric(max(KESS00_dep, na.rm = TRUE) > 13)
    },
    .groups = "drop"
  )

#combine----------------
df_parent_wide <- df_parent_dep_summary %>%
  left_join(df_cm_s7_s8_SA, by = "MCSID")%>%
  left_join(df_parent_dem, by = c("MCSID","PNUM00"))%>%
  left_join(df_cm_dem, by = c("MCSID")) %>%
  mutate(across(c(SA,HCSEX00,KESS_dep), as.factor)) %>%
  select(MCSID, PNUM00, parent, KESS_dep, baseline_k6, DDAGB00, DDNVQ00, DDRLG00, DD06E00, Mo_res,Fa_res,
         SA, SA_s7, SA_s8, cm_ETH, cm_INC, HCSEX00) %>%
  rename(
    dep = KESS_dep,
    AGB = DDAGB00,
    EDU = DDNVQ00,
    RLG = DDRLG00,
    ETH = DD06E00
  ) %>%
  pivot_wider(
    id_cols = c(MCSID, SA, SA_s7, SA_s8, cm_INC, cm_ETH, HCSEX00,Mo_res, Fa_res),  
    names_from = parent,
    values_from = c(PNUM00, dep, AGB, baseline_k6, EDU, RLG, ETH),
    names_glue = "{ifelse(.value %in% c('PNUM00'), paste0(ifelse(parent=='mother','mo_','fa_'),'PNUM'), paste0(ifelse(parent=='mother','mo_','fa_'),.value))}"
  ) %>%
  mutate(
    inclusion = if_else(
      !is.na(SA) & ( !is.na(mo_dep) | !is.na(fa_dep) ),
      1,  
      0 ) )
table(df_parent_wide$inclusion)
saveRDS(df_parent_wide, file = "df_clean.rds") #main database

#for mplus------
df_mother_kess_sweep <- df_parent_kess_sweep_long %>%
  filter(parent == "mother") %>%  
  select(MCSID, sweep, KESS00_dep) %>%
  pivot_wider(
    names_from = sweep,
    values_from = KESS00_dep,
    names_prefix = "m"
  )

df_father_kess_sweep <- df_parent_kess_sweep_long %>%
  filter(parent == "father") %>%  
  select(MCSID, sweep, KESS00_dep) %>%
  pivot_wider(
    names_from = sweep,
    values_from = KESS00_dep,
    names_prefix = "p"
  )

df_parent_kess_sweep_wide <- full_join(df_mother_kess_sweep, df_father_kess_sweep, by = "MCSID") %>%
  select(-mNA, -pNA)
df_parent_kess_sweep_wide_inclusion <- df_parent_kess_sweep_wide %>%
  filter(MCSID %in% df_parent_wide$MCSID[df_parent_wide$inclusion == 1])

df_parent_kess_sweep_wide_inclusion$id_num <- as.numeric(
  gsub("^.|.$", "", df_parent_kess_sweep_wide_inclusion$MCSID)
)
any(duplicated(df_parent_kess_sweep_wide_inclusion$id_num))
saveRDS(df_parent_kess_sweep_wide_inclusion, file = "df_mplus_withMCSID.rds")
df_mplus <- df_parent_kess_sweep_wide_inclusion%>%select(-MCSID)
saveRDS(df_mplus, file = "df_mplus.rds")


#sensitivity analysis for 2 parents with at lease 2 evaluations-----
df_mplus_2parent2eva <- df_mplus %>%
  mutate(
    m_count = rowSums(!is.na(select(., m2:m6))),
    p_count = rowSums(!is.na(select(., p2:p6)))
  ) %>%
  filter(m_count >= 2 & p_count >= 2) %>%
  select(-m_count, -p_count) #7366
saveRDS(df_mplus_2parent2eva, file = "df_mplus_2parent2eva.rds")

df_parent_wide_2parent2eva<-df_parent_wide
df_parent_wide_2parent2eva$id_num<- as.numeric(
  gsub("^.|.$", "", df_parent_wide_2parent2eva$MCSID)
)
df_parent_wide_2parent2eva <- df_parent_wide_2parent2eva %>%
  filter(id_num %in% df_mplus_2parent2eva$id_num)
saveRDS(df_parent_wide_2parent2eva, file = "df_clean_2parent2eva.rds") #7366
# sensitivity analysis for 2 evaluations cm SA------
df_cm_s7_s8_SA1 <- full_join(
  df_cm_s7_SA,
  df_cm_s8_SA,
  by = "MCSID",
  suffix = c("_s7", "_s8")
) %>%
  mutate(
    SA = case_when(
      is.na(SA_s7) ~ NA_real_,
      is.na(SA_s8) ~ NA_real_,
      coalesce(SA_s7, 0) + coalesce(SA_s8, 0) >= 1 ~ 1,
      TRUE ~ 0
    )
  ) %>%
  select(MCSID, SA,SA_s7,SA_s8) 
table(df_cm_s7_s8_SA1$SA,useNA = "ifany")
#combine---------------- same as before
df_parent_wide1 <- df_parent_dep_summary %>%
  left_join(df_cm_s7_s8_SA1, by = "MCSID")%>%
  left_join(df_parent_dem, by = c("MCSID","PNUM00"))%>%
  left_join(df_cm_dem, by = c("MCSID")) %>%
  mutate(across(c(SA,HCSEX00,KESS_dep), as.factor)) %>%
  select(MCSID, PNUM00, parent, KESS_dep, baseline_k6, DDAGB00, DDNVQ00, DDRLG00, DD06E00, Mo_res,Fa_res,
         SA, SA_s7, SA_s8, cm_ETH, cm_INC, HCSEX00) %>%
  rename(
    dep = KESS_dep,
    AGB = DDAGB00,
    EDU = DDNVQ00,
    RLG = DDRLG00,
    ETH = DD06E00
  ) %>%
  pivot_wider(
    id_cols = c(MCSID, SA, SA_s7, SA_s8, cm_INC, cm_ETH, HCSEX00,Mo_res, Fa_res),  
    names_from = parent,
    values_from = c(PNUM00, dep, AGB, baseline_k6, EDU, RLG, ETH),
    names_glue = "{ifelse(.value %in% c('PNUM00'), paste0(ifelse(parent=='mother','mo_','fa_'),'PNUM'), paste0(ifelse(parent=='mother','mo_','fa_'),.value))}"
  ) %>%
  mutate(
    inclusion = if_else(
      !is.na(SA) & ( !is.na(mo_dep) | !is.na(fa_dep) ),
      1,  
      0 ) )
table(df_parent_wide1$inclusion)
saveRDS(df_parent_wide1, file = "df_clean_2sa.rds")

df_parent_kess_sweep_wide_inclusion_2sa <- df_parent_kess_sweep_wide %>%
  filter(MCSID %in% df_parent_wide1$MCSID[df_parent_wide1$inclusion == 1])
df_parent_kess_sweep_wide_inclusion_2sa$id_num <- as.numeric(
  gsub("^.|.$", "", df_parent_kess_sweep_wide_inclusion_2sa$MCSID)
)

saveRDS(df_parent_kess_sweep_wide_inclusion_2sa, file = "df_parent_kess_sweep_wide_inclusion_sens_2sa.rds")
any(duplicated(df_parent_kess_sweep_wide_inclusion_2sa$id_num))
df_mplus_2sa <- df_parent_kess_sweep_wide_inclusion_2sa %>%select(-MCSID)
dim(df_mplus_2sa) #7312
saveRDS(df_mplus_2sa, file = "df_mplus_2sa.rds")

#sens_res_valid value in baseline mo_res + fa_res------
df_parent_wide_sens_res <- df_parent_wide %>%
  filter(Mo_res == "Yes" & Fa_res == "Yes")
saveRDS(df_parent_wide_sens_res, file = "df_2res.rds")
df_parent_kess_sweep_wide_inclusion_res <- df_parent_kess_sweep_wide %>%
  filter(MCSID %in% df_parent_wide_sens_res$MCSID[df_parent_wide_sens_res$inclusion == 1])
df_parent_kess_sweep_wide_inclusion_res$id_num <- as.numeric(
  gsub("^.|.$", "", df_parent_kess_sweep_wide_inclusion_res$MCSID)
)

saveRDS(df_parent_kess_sweep_wide_inclusion_res, file = "df_parent_kess_sweep_wide_inclusion_sens_res.rds")
any(duplicated(df_parent_kess_sweep_wide_inclusion_res$id_num))
df_mplus_2res <- df_parent_kess_sweep_wide_inclusion_res %>%select(-MCSID)
saveRDS(df_mplus_2res, file = "df_mplus_2res.rds") 
dim(df_mplus_2res)#9333


#end for mplus--------
df_parent_kess_item_inclusion <- df_parent_kess_item %>%
  filter(MCSID %in% df_parent_wide$MCSID[df_parent_wide$inclusion == 1])
saveRDS(df_parent_kess_item_inclusion, file = "df_parent_kess_item_inclusion.rds")


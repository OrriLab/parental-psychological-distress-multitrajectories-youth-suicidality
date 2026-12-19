library(MplusAutomation)
df_mplus <- readRDS("df_mplus.rds")
df_mplus_2parent2eva <- readRDS ("df_mplus_2parent2eva.rds")
df_mplus_2sa <- readRDS ("df_mplus_2sa.rds")
df_mplus_2res <- readRDS ("df_mplus_2res.rds")
prepareMplusData(df_mplus, filename = "myData_mplus.dat",inpfile = T)
prepareMplusData(df_mplus_2parent2eva, filename = "myData_mplus_2parent2eva.dat",inpfile = T)
prepareMplusData(df_mplus_2sa, filename = "myData_mplus_2sa.dat",inpfile = T)
prepareMplusData(df_mplus_2res, filename = "myData_mplus_2res.dat",inpfile = T)

#then go to mplus, #####change data file for sensitivity analysis-------
# ####mplus script:
#   TITLE: parental depression trajectory_Growth Mixture Model_GMM
# 
# DATA:
#   FILE = "myData_selected_mplus.dat";           
# 
# VARIABLE:
#   NAMES = m2 m3 m4 m5 m6 p2 p3 p4 p5 p6 id_num;
# USEVARIABLES = m2-p6;
# IDVAR = id_num;
# MISSING = .;
# CLASSES = c(4); 
# 
# ANALYSIS:
#   TYPE = MIXTURE;
# ESTIMATOR = MLR;
# STARTS = 100 20; 
# PROCESSORS = 4;
# 
# MODEL:
#   %OVERALL%
#   i1 s1 q1| m2@0 m3@2 m4@4 m5@8 m6@11; 
# i2 s2 q2| p2@0 p3@2 p4@4 p5@8 p6@11; 
# s1@0;i1@0;q1@0;s2@0;i2@0;q2@0;
# 
# OUTPUT:
#   TECH1 TECH4 
# 
# 
# SAVEDATA:
#   FILE = Four_Class_Results_fixall_quadric.dat;
# SAVE = CPROB;
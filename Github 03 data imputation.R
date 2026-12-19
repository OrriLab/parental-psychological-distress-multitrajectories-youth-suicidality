library(mice)
df_clean <- readRDS("df_clean.rds")
df_kess_sum_wide <- readRDS(file = "df_mplus_withMCSID.rds")
df <- df_clean %>% 
  left_join(df_kess_sum_wide, by = "MCSID")
df_toimp <- df[, c("MCSID", "SA", "m2","m3","m4","m5","m6","p2","p3","p4","p5","p6", 
                   "cm_ETH", "cm_INC", "HCSEX00", 
                   "mo_EDU", "fa_EDU", "Mo_res","Fa_res", "mo_AGB", "fa_AGB")]
df_toimp <- df_toimp %>%
  mutate(across(where(is.character), as.factor)) %>%
  mutate(MCSID = as.character(MCSID))
str(df_toimp)
ini <- mice(df_toimp, maxit = 0)
pred <- ini$predictorMatrix
meth <- ini$method
# hide MCSID, not used in imputation
pred[, "MCSID"] <- 0
pred["MCSID", ] <- 0
meth["MCSID"] <- "" 
# use SA, but not impute SA
meth["SA"] <- ""
pred["SA", ] <- 0
# impute
imp <- mice(df_toimp, 
            m = 100, 
            #maxit = 30,
            predictorMatrix = pred, 
            method = meth, 
            seed = 123, 
            printFlag = FALSE)
plot(imp)
saveRDS(imp, file = "imp_maternal_paternal_100_30.rds")


###for ipw, not include sa in imputation, add inclusion for imputation------
imp <- readRDS ("imp_maternal_paternal_100_30")
df_imputed_once <- complete(imp, 1)  
df_ipw <- df_clean %>% select(MCSID, inclusion)
df_ipw <- df_imputed_once %>% right_join(df_ipw, by = "MCSID")

ipw_model_test <- glm(inclusion ~ HCSEX00 + cm_ETH + cm_INC + mo_EDU + mo_AGB + fa_EDU + fa_AGB + Mo_res + Fa_res, 
                      data = df_ipw, family = binomial)
summary(ipw_model_test)
ipw_model_true <- glm(inclusion ~ HCSEX00 + cm_ETH + cm_INC + mo_EDU + fa_EDU + fa_AGB + Fa_res, 
                      data = df_ipw, family = binomial)

ipw_vars <- c(
  "HCSEX00", "cm_ETH", "cm_INC",
  "mo_EDU", "fa_EDU", "fa_AGB", "Fa_res"
)

df_ipw_toimp <- df_clean %>%
  select(MCSID, inclusion, all_of(ipw_vars)) %>%
  mutate(
    MCSID = as.character(MCSID),
    inclusion = as.integer(as.character(inclusion)),
    across(
      c(HCSEX00, cm_ETH, cm_INC, mo_EDU, fa_EDU, Fa_res),
      as.factor
    )
  )

stopifnot(
  !anyDuplicated(df_ipw_toimp$MCSID),
  !anyNA(df_ipw_toimp$inclusion),
  all(df_ipw_toimp$inclusion %in% c(0, 1))
)

table(df_ipw_toimp$inclusion)

ini <- mice(
  df_ipw_toimp,
  maxit = 0,
  printFlag = FALSE
)

pred <- ini$predictorMatrix
meth <- ini$method

meth["MCSID"] <- ""
pred["MCSID", ] <- 0
pred[, "MCSID"] <- 0

meth["inclusion"] <- ""
pred["inclusion", ] <- 0

pred[
  setdiff(rownames(pred), c("MCSID", "inclusion")),
  "inclusion"
] <- 1

imp_ipw <- mice(
  df_ipw_toimp,
  m = 30,
  maxit = 20,
  predictorMatrix = pred,
  method = meth,
  seed = 123,
  printFlag = FALSE
)

plot(imp_ipw)
imp_ipw$loggedEvents
colSums(is.na(complete(imp_ipw, 1)))

saveRDS(imp_ipw, "imp_ipw_30_20.rds")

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
library(ggtext)
library(patchwork)
library(psych)
library(nnet)
library(rstatix)
library(survey)
library(broom)
df_clean <- readRDS(file = "df_clean.rds") 
df_kess_item_long <- readRDS(file = "df_parent_kess_item_inclusion.rds") #for Chronbach
df_kess_sum_wide <- readRDS(file = "df_mplus_withMCSID.rds") #for Mplus
df <- df_clean %>% 
  left_join(df_kess_sum_wide, by = "MCSID")
imp <- readRDS(file = "imp_maternal_paternal_100_30.rds")

#etable 1------------
vars <- c("HCSEX00","SA", "cm_ETH", "cm_INC", "mo_baseline_k6","fa_baseline_k6","mo_EDU","fa_EDU",
          "Mo_res","Fa_res", "mo_AGB", "fa_AGB","mo_dep","fa_dep") 
nrow(df_clean)
df_clean %>%
  select(inclusion, vars) %>%
  tbl_summary(by = inclusion,
              missing = "always",
              digits = list(
                all_continuous() ~ 1,
                all_categorical() ~ c(0, 1) 
              ),
              statistic = list(
                all_continuous() ~ "{mean} ({sd})",#{median} ({p25}, {p75})，{mean} ({sd})
                all_categorical() ~ "{n} ({p}%)"
              )) %>%
  add_p()

#table 1+2------------------
#these dat files come from mplus
four_class <- read_table("Four_Class_Results_fixall_quadric.dat", 
                         col_names = FALSE) #from mplus, change file for sensitivity analysis
colnames(four_class) <- c("m2","m3","m4","m5","m6","p2","p3","p4","p5","p6",
                          "CP1","CP2","CP3","CP4","Parent_class","id_num")
df_class_four <- four_class %>%
  select(id_num, Parent_class) %>%
  left_join(df_kess_sum_wide, by = "id_num")%>%
  mutate(Parent_class = factor(Parent_class, levels = c(1, 2, 3, 4)))

df_clean_four<-df_class_four%>%left_join(df_clean,by = "MCSID")
table(df_clean_four$Parent_class,df_clean_four$Mo_res)

df_clean_four %>%
  select(Parent_class, vars) %>%
  tbl_summary(by =Parent_class,
              missing = "always",
              digits = list(
                all_continuous() ~ 1,
                all_categorical() ~ c(0, 1) 
              ),
              statistic = list(
                all_continuous() ~ "{mean} ({sd})",
                all_categorical() ~ "{n} ({p}%)"
              )) %>%
  add_p()

results_list <- lapply(vars, function(var) {
  formula <- as.formula(paste(var, "~ Parent_class"))
  df_clean_four %>%
    dunn_test(formula, p.adjust.method = "bonferroni") %>%
    select(.y., group1, group2, p.adj)
})

full_results <- bind_rows(results_list)

wide_table <- full_results %>%
  mutate(comparison = paste(group1, "vs", group2)) %>%
  select(.y., comparison, p.adj) %>%
  pivot_wider(names_from = comparison, values_from = p.adj)

print(wide_table)

df_clean_four %>%
  select(SA, HCSEX00) %>%
  tbl_summary(by =HCSEX00,
              missing = "ifany",
              digits = list(
                all_continuous() ~ 1,
                all_categorical() ~ c(0, 1) 
              ),
              statistic = list(
                all_continuous() ~ "{mean} ({sd})",
                all_categorical() ~ "{n} ({p}%)"
              )) %>%
  add_p()

df_clean_four_girls <- df_clean_four %>% filter(HCSEX00 == 2)
df_clean_four_girls %>%
  select(Parent_class, vars) %>%
  tbl_summary(by =Parent_class,
              missing = "ifany",
              digits = list(
                all_continuous() ~ 1,
                all_categorical() ~ c(0, 1) 
              ),
              statistic = list(
                all_continuous() ~ "{mean} ({sd})",
                all_categorical() ~ "{n} ({p}%)"
              )) %>%
  add_p()

df_clean_four_boys <- df_clean_four %>% filter(HCSEX00 == 1)
df_clean_four_boys %>%
  select(Parent_class, vars) %>%
  tbl_summary(by =Parent_class,
              missing = "ifany",
              digits = list(
                all_continuous() ~ 1,
                all_categorical() ~ c(0, 1) 
              ),
              statistic = list(
                all_continuous() ~ "{mean} ({sd})",
                all_categorical() ~ "{n} ({p}%)"
              )) %>%
  add_p()

#figure--------------
age_points <- c(3, 5, 7, 11, 14)
baseline_age <- 3
kessler_threshold <- 13
age_map <- c("2" = 3, "3" = 5, "4" = 7, "5" = 11, "6" = 14)
params <- list(
  "1" = list(name = "**A. Low distress**",      vals = c(1.822, -0.132, 0.020, 1.981, -0.010, 0.008)),
  "4" = list(name = "**B. Paternal distress**", vals = c(3.055, -0.126, 0.024, 6.945, 0.545, -0.033)),
  "2" = list(name = "**C. Maternal distress**", vals = c(5.985, 0.083, 0.010, 2.531, 0.004, 0.007)),
  "3" = list(name = "**D. Dual distress**",     vals = c(11.606, 0.537, -0.039, 5.393, 0.445, -0.018))
) ###retrived from mplus
class_names_vec <- map_chr(params, "name")

fine_age <- seq(3, 14, by = 0.1)
predict_smooth <- map_dfr(names(params), function(id) {
  v <- params[[id]]$vals
  t <- fine_age - baseline_age
  tibble(
    Child_Age = rep(fine_age, 2),
    Parent    = rep(c("Mother", "Father"), each = length(fine_age)),
    Score     = c(v[1] + v[2]*t + v[3]*(t^2), v[4] + v[5]*t + v[6]*(t^2)),
    Class     = class_names_vec[id]
  )
})

obs_plot_data <- df_class_four %>%
  pivot_longer(cols = matches("^[mp][2-6]$"), names_to = "Var", values_to = "Val") %>%
  filter(!is.na(Val)) %>%
  mutate(
    Parent    = if_else(str_starts(Var, "m"), "Mother", "Father"),
    Child_Age = as.numeric(age_map[str_extract(Var, "\\d+")]),
    Class     = class_names_vec[as.character(Parent_class)]
  ) %>%
  group_by(Class, Parent, Child_Age) %>%
  summarise(n = n(), Mean = mean(Val), SD = sd(Val), .groups = "drop") %>%
  mutate(
    SE    = if_else(n > 1, SD / sqrt(n), 0),
    Lower = Mean - 1.96 * SE,
    Upper = Mean + 1.96 * SE
  )

create_single_plot <- function(class_label, show_y_axis = TRUE) {
  ggplot() +
    geom_hline(
      yintercept = 5,color = "gray85",
      linetype = "dotted",
      linewidth = 0.5
    ) +
    geom_hline(
      yintercept = 13,color = "gray85",
      linetype = "dashed",
      linewidth = 0.5
    )+
    geom_point(data = filter(obs_plot_data, Class == class_label), 
               aes(x = Child_Age, y = Mean, color = Parent, shape = Parent), size = 2.4) +
    geom_line(data = filter(predict_smooth, Class == class_label), 
              aes(x = Child_Age, y = Score, color = Parent, group = Parent), size = 1.1) +
    scale_x_continuous(breaks = age_points) +
    scale_y_continuous(breaks = seq(0, 24, 3)) +
    coord_cartesian(ylim = c(0, 24)) +
    scale_color_manual(values = c("Mother" = "#f2aa99", "Father" = "#92bfe1")) +
    scale_shape_manual(values = c("Mother" = 16, "Father" = 16)) +
    theme_bw(base_size = 10, base_family = "serif") +
    theme(
      panel.grid.minor = element_blank(),
      plot.title = element_markdown(size = 10, hjust = 0, lineheight = 1.2), 
      legend.position = "none"
    ) +
    labs(
      title = class_label,
      x = "Age, y", 
      y = if(show_y_axis) "Psychological distress" else ""
    )
}
plot_list <- map(class_names_vec, ~create_single_plot(.x))
combined_plot <- wrap_plots(plot_list, ncol = 2) + 
  plot_layout(guides = "collect") & 
  theme(legend.position = "bottom")
print(combined_plot)
ggsave(
  filename = "Figure.pdf", 
  plot = combined_plot, 
  width = 5,       
  height = 4,       
  device = cairo_pdf 
)
#table 3----------
imp_long <- complete(imp, action = "long", include = TRUE)
label_data <- df_class_four %>% select(MCSID, Class = Parent_class)
imp_long_final <- imp_long %>%
  right_join(label_data, by = "MCSID")
imp_long_final$SA <- as.numeric(as.character(imp_long_final$SA))
imp_long_final$Class <- as.factor(imp_long_final$Class)
imp_final <- as.mids(imp_long_final)
sum(is.na(complete(imp_final, 1)))
table(complete(imp_final, 1)$Class)
imp_final$data$Class <- factor(imp_final$data$Class, levels = c("1", "2", "3", "4"))
imp_final$data$HCSEX00 <- relevel(factor(imp_final$data$HCSEX00), ref = "1")
imp_final$data$cm_INC <- relevel(factor(imp_final$data$cm_INC), ref = "High")
imp_final$data$cm_ETH <- relevel(factor(imp_final$data$cm_ETH), ref = "White")
imp_final$data$mo_EDU <- relevel(factor(imp_final$data$mo_EDU), ref = ">= A-level")
imp_final$data$fa_EDU <- relevel(factor(imp_final$data$fa_EDU), ref = ">= A-level")
imp_final$data$Class <- relevel(factor(imp_final$data$Class), ref = "2")
imp_final$data$Fa_res <- relevel(factor(imp_final$data$Fa_res), ref = "No")
imp_final$data$SA <- as.numeric(as.character(imp_final$data$SA))

get_forest_data <- function(pooled_res, model_name) {
  summary(pooled_res, exponentiate = TRUE, conf.int = TRUE) %>%
    as_tibble()  %>% 
    mutate(Model = model_name)
}

imp_final$data$Class <- factor(imp_final$data$Class, levels = c("2", "1","4", "3"))
# Model 1: Unadjusted
fit_unadj <- with(imp_final, glm(SA ~ Class, family = poisson(link = "log")))
res_unadj <- pool(fit_unadj)
# Model 2: Fully-adjusted
fit_full <- with(imp_final, glm(SA ~ Class + HCSEX00 + cm_ETH + cm_INC + mo_EDU + I(mo_AGB/5) + Fa_res + fa_EDU + I(fa_AGB/5),
                                family = poisson(link = "log")))
#fit_full <- with(imp_final, glm(SA ~ Class * HCSEX00,
#                                family = poisson(link = "log"))) #no interaction found
res_full <- pool(fit_full)

# Model 3: Girls Only unadj
fit_girls_unadj <- with(imp_final, glm(SA ~ Class,
                                       family = poisson(link = "log"),subset = HCSEX00 == 2))
res_girls_unadj <- pool(fit_girls_unadj)
# Model 4: Girls Only full
fit_girls_full <- with(imp_final, glm(SA ~ Class + cm_ETH + cm_INC + mo_EDU + I(mo_AGB/5) + Fa_res + fa_EDU + I(fa_AGB/5),
                                      family = poisson(link = "log"), subset = HCSEX00 == 2))
res_girls_full <- pool(fit_girls_full)

# Model 5: Boys Only unadj
fit_boys_unadj <- with(imp_final, glm(SA ~ Class,
                                      family = poisson(link = "log"), subset = HCSEX00 == 1))
res_boys_unadj <- pool(fit_boys_unadj)
# Model 6: Boys Only ful
fit_boys_full <- with(imp_final, glm(SA ~ Class + cm_ETH + cm_INC + mo_EDU + I(mo_AGB/5) + Fa_res + fa_EDU + I(fa_AGB/5),
                                     family = poisson(link = "log"), subset = HCSEX00 == 1))
res_boys_full <- pool(fit_boys_full)

forest_table <- bind_rows(
  get_forest_data(res_unadj, "Unadjusted"),
  get_forest_data(res_full,  "Fully-adjusted"),
  get_forest_data(res_girls_unadj, "Girls_unadj"),
  get_forest_data(res_girls_full, "Girls_full"),
  get_forest_data(res_boys_unadj,  "Boys_unadj"),
  get_forest_data(res_boys_full, "Boys_full"),
)

print(forest_table, n = 100)
levels(imp_final$data$mo_EDU)
table(imp_final$data$mo_EDU, useNA = "ifany")
write.csv(forest_table,"forest_table.csv")
forest_table<-read.csv("forest_table.csv")
forest_table
#ICC------------
df_mother <- df_kess_sum_wide %>%
  select(m2, m3, m4, m5, m6)
icc_mother <- ICC(df_mother, missing = TRUE)
print(icc_mother)

df_father <- df_kess_sum_wide %>%
  select(p2, p3, p4, p5, p6)
icc_father <- ICC(df_father, missing = TRUE)
print(icc_father)
#etable3--------
df_etable1 <- df_kess_sum_wide %>% 
  select(-MCSID)
summary_table <- df_etable1 %>%
  pivot_longer(
    cols = starts_with(c("m", "p")), 
    names_to = c("Parent", "Wave"), 
    names_pattern = "([mp])(\\d+)", 
    values_to = "Score"
  ) %>%
  filter(!is.na(Score)) %>%
  group_by(Parent, Wave) %>%
  summarise(
    N = n(),                        
    Mean = mean(Score),             
    SD = sd(Score),                 
    .groups = "drop"
  ) %>%
  mutate(Parent = if_else(Parent == "m", "Mother", "Father"))

print(summary_table)


cor_results <- df_clean_four %>%
  group_by(inclusion) %>% #Parent_class
  summarise(
    r_sweep2 = cor(m2, p2, use = "pairwise.complete.obs"),
    r_sweep3 = cor(m3, p3, use = "pairwise.complete.obs"),
    r_sweep4 = cor(m4, p4, use = "pairwise.complete.obs"),
    r_sweep5 = cor(m5, p5, use = "pairwise.complete.obs"),
    r_sweep6 = cor(m6, p6, use = "pairwise.complete.obs")
  )

print(cor_results)
by(df_clean_four$p2,df_clean_four$Fa_res, function(x) mean(x, na.rm=T))


participation_counts <- df_etable1 %>%
  mutate(
    m_count = rowSums(!is.na(select(., starts_with("m")))),
    p_count = rowSums(!is.na(select(., starts_with("p"))))
  )
participation_summary <- tibble(
  Condition = c("At least 1 wave","At least 2 waves","At least 3 waves","At least 4 waves", "At least 5 waves"),
  Mothers = c(
    sum(participation_counts$m_count >= 1),
    sum(participation_counts$m_count >= 2),
    sum(participation_counts$m_count >= 3),
    sum(participation_counts$m_count >= 4),
    sum(participation_counts$m_count >= 5)
  ),
  Fathers = c(
    sum(participation_counts$p_count >= 1),
    sum(participation_counts$p_count >= 2),
    sum(participation_counts$p_count >= 3),
    sum(participation_counts$p_count >= 4),
    sum(participation_counts$p_count >= 5)
  ),
  Either_Parent = c(
    sum(participation_counts$m_count >= 1 | participation_counts$p_count >= 1),
    sum(participation_counts$m_count >= 2 | participation_counts$p_count >= 2),
    sum(participation_counts$m_count >= 3 | participation_counts$p_count >= 3),
    sum(participation_counts$m_count >= 4 | participation_counts$p_count >= 4),
    sum(participation_counts$m_count >= 5 | participation_counts$p_count >= 5)
  )
)

print(participation_summary)


calc_alpha <- function(data) {
  res <- psych::alpha(select(data, k1:k6), check.keys = TRUE)
  return(res$total$raw_alpha)
}
df_clean_for_alpha <- df_kess_item_long %>%
  drop_na(all_of(paste0("k", 1:6)))
alpha_summary <- df_clean_for_alpha %>%
  group_by(sweep, parent) %>%
  nest() %>%
  mutate(alpha = map_dbl(data, calc_alpha)) %>%
  select(sweep, parent, alpha) %>%
  spread(sweep, alpha) 
print(alpha_summary)

#histogram_figure---------
df_hist <- df_etable1 %>%
  tidyr::pivot_longer(
    cols = starts_with(c("m", "p")),
    names_to = c("Parent", "Wave"),
    names_pattern = "([mp])(\\d+)",
    values_to = "Score"
  ) %>%
  dplyr::filter(!is.na(Score)) %>%
  dplyr::mutate(
    Parent = dplyr::case_when(
      Parent == "m" ~ "Mother",
      Parent == "p" ~ "Father"
    ),
    Parent = factor(
      Parent,
      levels = c("Mother", "Father")
    ),
    Wave = factor(
      Wave,
      levels = c("2", "3", "4", "5", "6"),
      labels = c("Age 3", "Age 5", "Age 7", "Age 11", "Age 14")
    )
  )


df_hist_plot <- df_hist %>%
  dplyr::count(
    Parent,
    Wave,
    Score,
    name = "N_score"
  ) %>%
  dplyr::group_by(Parent, Wave) %>%
  dplyr::mutate(
    Percent = N_score / sum(N_score) * 100
  ) %>%
  dplyr::ungroup()


threshold_summary <- df_hist %>%
  dplyr::group_by(Parent, Wave) %>%
  dplyr::summarise(
    N = dplyr::n(),
    Moderate_pct = mean(Score >= 5) * 100,
    High_pct = mean(Score >= 13) * 100,
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    label = paste0(
      "n = ", format(N, big.mark = ","),
      "\nK6 \u22655: ", sprintf("%.1f", Moderate_pct), "%",
      "\nK6 \u226513: ", sprintf("%.1f", High_pct), "%"
    )
  )


cutoffs <- data.frame(
  cutoff = c(4.5, 12.5),
  threshold = factor(
    c(
      "Moderate distress (K6 \u22655)",
      "High distress (K6 \u226513)"
    ),
    levels = c(
      "Moderate distress (K6 \u22655)",
      "High distress (K6 \u226513)"
    )
  )
)

p <- ggplot(
  df_hist_plot,
  aes(x = Score, y = Percent)
) +
  geom_col(
    width = 0.9
  ) +
  geom_segment(
    data = cutoffs,
    aes(
      x = cutoff,
      xend = cutoff,
      y = 0,
      yend = 20,
      linetype = threshold
    ),
    inherit.aes = FALSE,
    linewidth = 0.65
  ) +
  geom_text(
    data = threshold_summary,
    aes(
      x = Inf,
      y = Inf,
      label = label
    ),
    inherit.aes = FALSE,
    hjust = 1.1,
    vjust = 1.1,
    size = 3.2,
    lineheight = 1.1
  ) +
  facet_grid(
    Parent ~ Wave
  ) +
  scale_x_continuous(
    limits = c(-0.5, 24.5),
    breaks = seq(0, 24, 4),
    expand = expansion(mult = c(0, 0))
  ) +
  scale_y_continuous(
    breaks = seq(0, 35, 10),
    expand = expansion(mult = c(0, 0.08))
  ) +
  scale_linetype_manual(
    name = NULL,
    values = c(
      "Moderate distress (K6 \u22655)" = "dashed",
      "High distress (K6 \u226513)" = "dotted"
    )
  ) +
  labs(
    x = "K6 psychological distress score",
    y = "Parents (%)"
  ) +
  theme_classic() +
  theme(
    strip.background = element_blank(),
    
    strip.text = element_text(
      face = "bold",
      size = 11
    ),
    
    axis.title = element_text(
      size = 11
    ),
    
    axis.text = element_text(
      size = 9
    ),
    
    legend.position = "bottom",
    
    legend.text = element_text(
      size = 10
    ),
    
    panel.spacing.x = grid::unit(0.7, "lines"),
    panel.spacing.y = grid::unit(0.9, "lines")
  )

p <- p +
  theme_classic(
    base_family = "Arial",
    base_size = 10
  ) +
  theme(
    strip.background = element_blank(),
    strip.text = element_text(
      family = "Arial",
      face = "bold",
      size = 10
    ),
    axis.title = element_text(
      family = "Arial",
      size = 10
    ),
    axis.text = element_text(
      family = "Arial",
      size = 10
    ),
    legend.text = element_text(
      family = "Arial",
      size = 10
    )
  )
ggsave(
  filename = "eFigure_K6_distribution.pdf",
  plot = p,
  device = cairo_pdf,
  width = 12,
  height = 7.2,
  units = "in"
)

ever_distress <- df_etable1 %>%
  mutate(
    # Number of observed waves
    mother_nwaves = rowSums(!is.na(across(m2:m6))),
    father_nwaves = rowSums(!is.na(across(p2:p6))),
    # At least one OBSERVED score >= 5
    mother_mod = if_else(
      mother_nwaves > 0,
      rowSums(across(m2:m6, ~ !is.na(.x) & .x >= 5)) > 0,
      NA
    ),
    father_mod = if_else(
      father_nwaves > 0,
      rowSums(across(p2:p6, ~ !is.na(.x) & .x >= 5)) > 0,
      NA
    ),
    # At least one OBSERVED score >= 13
    mother_high = if_else(
      mother_nwaves > 0,
      rowSums(across(m2:m6, ~ !is.na(.x) & .x >= 13)) > 0,
      NA
    ),
    father_high = if_else(
      father_nwaves > 0,
      rowSums(across(p2:p6, ~ !is.na(.x) & .x >= 13)) > 0,
      NA
    )
  )
ever_summary <- ever_distress %>%
  summarise(
    Mother_N = sum(mother_nwaves > 0),
    Mother_mod_n = sum(mother_mod, na.rm = TRUE),
    Mother_mod_pct = mean(mother_mod, na.rm = TRUE) * 100,
    Mother_high_n = sum(mother_high, na.rm = TRUE),
    Mother_high_pct = mean(mother_high, na.rm = TRUE) * 100,
    
    Father_N = sum(father_nwaves > 0),
    Father_mod_n = sum(father_mod, na.rm = TRUE),
    Father_mod_pct = mean(father_mod, na.rm = TRUE) * 100,
    Father_high_n = sum(father_high, na.rm = TRUE),
    Father_high_pct = mean(father_high, na.rm = TRUE) * 100
  )

ever_summary_formatted <- ever_summary %>%
  transmute(
    Mother_moderate = sprintf(
      "%s/%s (%.1f%%)",
      format(Mother_mod_n, big.mark = ","),
      format(Mother_N, big.mark = ","),
      Mother_mod_pct
    ),
    
    Mother_high = sprintf(
      "%s/%s (%.1f%%)",
      format(Mother_high_n, big.mark = ","),
      format(Mother_N, big.mark = ","),
      Mother_high_pct
    ),
    
    Father_moderate = sprintf(
      "%s/%s (%.1f%%)",
      format(Father_mod_n, big.mark = ","),
      format(Father_N, big.mark = ","),
      Father_mod_pct
    ),
    
    Father_high = sprintf(
      "%s/%s (%.1f%%)",
      format(Father_high_n, big.mark = ","),
      format(Father_N, big.mark = ","),
      Father_high_pct
    )
  )

ever_summary_formatted
#etable4---------
##A. 2evaluations------------
four_class_sa_1 <- read_table("Four_Class_Results_fixall_quadric_sensi_2eva2par.dat", 
                              col_names = FALSE)
colnames(four_class_sa_1) <- c("m2","m3","m4","m5","m6","p2","p3","p4","p5","p6",
                               "CP1","CP2","CP3","CP4","Parent_class","id_num")
df_class_four_sa_1 <- four_class_sa_1 %>%
  select(id_num, Parent_class) %>%
  mutate(Parent_class = as.numeric(as.character(Parent_class))) %>%
  left_join(df_kess_sum_wide, by = "id_num") %>%
  mutate(Parent_class = factor(Parent_class))
table(df_class_four_sa_1$Parent_class)
#!!!!!!1 maternal, 2 ref, 3 dual, 4paternal distress
dim(four_class_sa_1)
dim(df_class_four_sa_1)
imp_long <- complete(imp, action = "long", include = TRUE)
table(imp_long$SA)
label_data_sa_1 <- df_class_four_sa_1 %>% select(MCSID, Class = Parent_class)
imp_long_final_sa_1 <- imp_long %>%
  left_join(label_data_sa_1, by = "MCSID")
imp_long_final_sa_1$SA <- as.numeric(as.character(imp_long_final_sa_1$SA))
table(imp_long_final_sa_1$SA)
imp_final_sa_1 <- as.mids(imp_long_final_sa_1)

fit_sexadj <- with(imp_final_sa_1, 
                   glm(SA ~ relevel(factor(Class), ref = "2") + HCSEX00, 
                       family = poisson(link = "log")))
res_sexadj <- pool(fit_sexadj)
summary(res_sexadj, exponentiate = TRUE, conf.int = TRUE)

##B.2suicide attempts asked------------
four_class_sa_2 <- read_table("Four_Class_Results_fixall_quadric_sensi_sa.dat", 
                              col_names = FALSE)
colnames(four_class_sa_2) <- c("m2","m3","m4","m5","m6","p2","p3","p4","p5","p6",
                               "CP1","CP2","CP3","CP4","Parent_class","id_num")
df_class_four_sa_2 <- four_class_sa_2 %>%
  select(id_num, Parent_class) %>%
  mutate(Parent_class = as.numeric(as.character(Parent_class))) %>%
  left_join(df_kess_sum_wide, by = "id_num") %>%
  mutate(Parent_class = factor(Parent_class))
#2sa!!!!!:1maternal distress, 2paternal distress,3comparison, 4dual distress

dim(four_class_sa_2)
dim(df_class_four_sa_2)
imp_long <- complete(imp, action = "long", include = TRUE)
label_data_sa_2 <- df_class_four_sa_2 %>% select(MCSID, Class = Parent_class)
imp_long_final_sa_2 <- imp_long %>%
  left_join(label_data_sa_2, by = "MCSID")
imp_long_final_sa_2$SA <- as.numeric(as.character(imp_long_final_sa_2$SA))
imp_final_sa_2 <- as.mids(imp_long_final_sa_2)

fit_sexadj <- with(imp_final_sa_2, 
                   glm(SA ~ relevel(factor(Class), ref = "3") + HCSEX00, 
                       family = poisson(link = "log")))
res_sexadj <- pool(fit_sexadj)
summary(res_sexadj, exponentiate = TRUE, conf.int = TRUE)
##C.living with both parents------------
four_class_res <- read_table("Four_Class_Results_fixall_quadric_sensi_res.dat", 
                             col_names = FALSE)
colnames(four_class_res) <- c("m2","m3","m4","m5","m6","p2","p3","p4","p5","p6",
                              "CP1","CP2","CP3","CP4","Parent_class","id_num")
df_class_four_res <- four_class_res %>%
  select(id_num, Parent_class) %>%
  mutate(Parent_class = as.numeric(as.character(Parent_class))) %>%
  left_join(df_kess_sum_wide, by = "id_num") %>%
  mutate(Parent_class = factor(Parent_class))
#res!!!!!:1dual distress, 2maternal distress, 3 paternal distress,4comparison
dim(four_class_res)
dim(df_class_four_res)
imp_long <- complete(imp, action = "long", include = TRUE)
label_data_res <- df_class_four_res %>% select(MCSID, Class = Parent_class)
imp_long_final_res <- imp_long %>%
  left_join(label_data_res, by = "MCSID")
imp_long_final_res$SA <- as.numeric(as.character(imp_long_final_res$SA))
imp_final_res <- as.mids(imp_long_final_res)

fit_sexadj <- with(imp_final_res, 
                   glm(SA ~ relevel(factor(Class), ref = "4") + HCSEX00, 
                       family = poisson(link = "log")))
res_sexadj <- pool(fit_sexadj)
summary(res_sexadj, exponentiate = TRUE, conf.int = TRUE)
## D. ipw ----------
imp_ipw <- readRDS("imp_ipw_30_20.rds")

ipw_vars <- c(
  "HCSEX00", "cm_ETH", "cm_INC",
  "mo_EDU", "fa_EDU", "fa_AGB", "Fa_res"
)

df_outcome <- complete(imp_final, 1) %>%
  transmute(
    MCSID = as.character(MCSID),
    SA = as.numeric(as.character(SA)),
    Class = as.character(Class)
  )

stopifnot(!anyDuplicated(df_outcome$MCSID))

fit_ipw <- vector("list", imp_ipw$m)
ipw_diagnostics <- vector("list", imp_ipw$m)
ipw_weights <- vector("list", imp_ipw$m)

for (i in seq_len(imp_ipw$m)) {
  
  df_ipw <- complete(imp_ipw, i)
  
  df_ipw$MCSID <- as.character(df_ipw$MCSID)
  
  stopifnot(
    !anyNA(df_ipw[, c("inclusion", ipw_vars)])
  )
  
  ipw_model <- glm(
    inclusion ~ HCSEX00 + cm_ETH + cm_INC +
      mo_EDU + fa_EDU + fa_AGB + Fa_res,
    data = df_ipw,
    family = binomial(link = "logit")
  )
  
  stopifnot(nobs(ipw_model) == nrow(df_ipw))
  
  df_ipw$p_stay <- predict(
    ipw_model,
    newdata = df_ipw,
    type = "response"
  )
  
  stopifnot(
    all(is.finite(df_ipw$p_stay)),
    all(df_ipw$p_stay > 0),
    all(df_ipw$p_stay <= 1)
  )
  
  p_marginal <- mean(df_ipw$inclusion == 1)
  
  df_ipw <- df_ipw %>%
    mutate(
      ipw_weight = if_else(
        inclusion == 1,
        p_marginal / p_stay,
        NA_real_
      )
    )
  
  w_99 <- quantile(
    df_ipw$ipw_weight,
    probs = 0.99,
    na.rm = TRUE
  )
  
  df_ipw <- df_ipw %>%
    mutate(
      ipw_weight_final = pmin(
        ipw_weight,
        as.numeric(w_99)
      )
    )
  
  ipw_weights[[i]] <- df_ipw %>%
    transmute(
      .imp = i,
      MCSID,
      inclusion,
      p_stay,
      ipw_weight,
      ipw_weight_final
    )
  
  df_analysis <- df_ipw %>%
    filter(inclusion == 1) %>%
    select(
      MCSID,
      HCSEX00,
      ipw_weight_final
    ) %>%
    left_join(
      df_outcome,
      by = "MCSID"
    ) %>%
    mutate(
      Class = factor(
        Class,
        levels = c("1", "2", "3", "4")
      ),
      HCSEX00 = factor(HCSEX00)
    )
  
  stopifnot(
    nrow(df_analysis) == 10935,
    !anyNA(df_analysis),
    all(df_analysis$SA %in% c(0, 1)),
    all(df_analysis$ipw_weight_final > 0)
  )
  
  design_ipw <- svydesign(
    ids = ~1,
    weights = ~ipw_weight_final,
    data = df_analysis
  )
  
  fit_ipw[[i]] <- svyglm(
    SA ~ Class + HCSEX00,
    design = design_ipw,
    family = quasipoisson(link = "log")
  )
  
  w <- df_analysis$ipw_weight_final
  
  ipw_diagnostics[[i]] <- data.frame(
    Imputation = i,
    N_selection = nobs(ipw_model),
    N_analysis = nrow(df_analysis),
    Mean_weight = mean(w),
    Min_weight = min(w),
    Max_weight = max(w),
    ESS = sum(w)^2 / sum(w^2)
  )
}

res_ipw <- mice::pool(
  mice::as.mira(fit_ipw)
)

rr_ipw <- summary(
  res_ipw,
  exponentiate = TRUE,
  conf.int = TRUE
) %>%
  transmute(
    term,
    RR = estimate,
    CI_low = conf.low,
    CI_high = conf.high,
    P_value = p.value
  )

print(rr_ipw)

ipw_diagnostics <- bind_rows(ipw_diagnostics)
ipw_weights <- bind_rows(ipw_weights)

summary(ipw_diagnostics$ESS)
summary(ipw_diagnostics$Mean_weight)
summary(ipw_diagnostics$Max_weight)

table(ipw_diagnostics$N_selection)
table(ipw_diagnostics$N_analysis)

balance_vars <- c(
  "HCSEX00", "cm_ETH", "cm_INC",
  "mo_EDU", "fa_EDU", "Fa_res"
)

balance_30 <- map_dfr(seq_len(imp_ipw$m), function(i) {
  
  dat <- complete(imp_ipw, i) %>%
    mutate(MCSID = as.character(MCSID)) %>%
    left_join(
      ipw_weights %>%
        filter(.imp == i) %>%
        select(MCSID, ipw_weight_final),
      by = "MCSID"
    )
  
  map_dfr(balance_vars, function(v) {
    
    dat %>%
      mutate(Level = as.character(.data[[v]])) %>%
      group_by(Level) %>%
      summarise(
        Full = 100 * n() / nrow(dat),
        Unweighted = 100 *
          sum(inclusion == 1) /
          sum(dat$inclusion == 1),
        IPW = 100 *
          sum(ipw_weight_final, na.rm = TRUE) /
          sum(dat$ipw_weight_final, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        Imputation = i,
        Variable = v,
        Difference = abs(IPW - Full)
      )
  })
})

balance_summary <- balance_30 %>%
  group_by(Variable) %>%
  summarise(
    Mean_difference = mean(Difference),
    Max_difference = max(Difference),
    .groups = "drop"
  )

print(balance_summary)
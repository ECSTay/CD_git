library(MASS)
library(dplyr)
library(flextable)
library(officer)
library(brant)

data_plat <- read.csv("C:/Users/ETay/Documents/Work documents/CIRCA DIEM/Data/Plat_data.csv", stringsAsFactors = FALSE, header = TRUE)

# For the CIRCA DIEM trial, the following levels of the ordinal scale will be collapsed together for
# the statistical analysis and reporting:
# • Levels 1-3 as all trial eligible participants meet the criteria for score 3
# • Levels 11-14 as these events may be rare and are collected as either serious adverse events,
# adverse events of special interest, or from clinical care ultrasound report(s

# table(data_plat$Platipus_score, exclude = NULL)
#
#    3    4    5    6    7    8    9   10   11   12   13   15 <NA>
#    8   95   27   28  362   27   42    1   28   10    2   12  227

#table(data_E1$Plat_score_new)

#1   4   5   6   7   8   9  10  11  15
# 7  76  22  26 307  25  40   1  33  10

data_E1 <- data_plat %>%
  dplyr::select(study_id, Platipus_score) %>%
  right_join(data_elig, Platipus_score, by = "study_id") %>%
  mutate(Plat_score_new = case_when(Platipus_score == 3 ~ 1,
                                    Platipus_score %in% c(11,12,13) ~ 11,
                                    .default = Platipus_score)) %>%
  dplyr::select(Platipus_score, Plat_score_new, rand_gp, ga_strata, multiple, ans.factor, Birth_weight_Z, sex, recr_hosp.factor) %>%
  #tidyr::drop_na(Platipus_score, Plat_score_new, rand_gp, ga_strata, multiple, ans.factor, Birth_weight_Z, sex) %>%
  add_rcs_splines(x_var = Birth_weight_Z, probs = c(0.1, 0.4, 0.6, 0.9)) %>%
  mutate(platipus_score.f = factor(Plat_score_new, ordered = TRUE))

fit_E1 <- polr(platipus_score.f ~ rand_gp + multiple + ans.factor + ga_strata + sex + recr_hosp.factor +
                 Birth_weight_Z1 + Birth_weight_Z2 + Birth_weight_Z3,
               data = data_E1, Hess = TRUE)

p_value = round(2 * (1- pnorm(abs(-1.23699))), digits = 4) #0.2161
p_value = round(2 * (1- pnorm(abs(-0.34751))), digits = 4) #0.7282
p_value = round(2 * (1- pnorm(abs(-10.60889))), digits = 4) #0
p_value = round(2 * (1- pnorm(abs(-2.81674))), digits = 4) #0.0049

p_value = round(2 * (1- pnorm(abs(-12.7763))), digits = 4) #0
p_value = round(2 * (1- pnorm(abs(-10.208))), digits = 4) #0
p_value = round(2 * (1- pnorm(abs(-9.6915))), digits = 4) #0
p_value = round(2 * (1- pnorm(abs(-9.2123))), digits = 4) #0
p_value = round(2 * (1- pnorm(abs(-2.7113))), digits = 4) #0.0067
p_value = round(2 * (1- pnorm(abs(-1.9615))), digits = 4) #0.0498
p_value = round(2 * (1- pnorm(abs(0.0072))), digits = 4) #0.9943
p_value = round(2 * (1- pnorm(abs(0.1542))), digits = 4) #0.8775
p_value = round(2 * (1- pnorm(abs(3.4507))), digits = 4) 


fit_E1_2 <- polr(platipus_score.f ~ rand_gp + multiple + ans.factor + ga_strata + sex +# recr_hosp.factor +
                 Birth_weight_Z1 + Birth_weight_Z2 + Birth_weight_Z3,
               data = data_E1, Hess = TRUE)

# Hess	
# logical for whether the Hessian (the observed information matrix) should be returned.
# Use this if you intend to call summary or vcov on the fit.

brant(fit_E1)

# ---------------------------------------------------- 
# Test for		X2	df	probability 
# ---------------------------------------------------- 
# Omnibus			646.68	160	0
# rand_gp		   	13.78	8	0.09
# multiple	  	72.87	8	0
# ans.factor2		7.24	8	0.51
# ans.factor4		2.09	8	0.98
# ans.factor1		9.81	8	0.28
# ga_strata	  	113.69	8	0
# sex			     14.13	8	0.08
# recr_hosp.factor4	23.92	8	0
# recr_hosp.factor2	3.76	8	0.88
# recr_hosp.factor5	49	8	0
# recr_hosp.factor6	27.6	8	0
# recr_hosp.factor7	51.12	8	0
# recr_hosp.factor9	54.69	8	0
# recr_hosp.factor10	43.25	8	0
# recr_hosp.factor11	19.79	8	0.01
# recr_hosp.factor14	421.95	8	0
# recr_hosp.factor3	21.85	8	0.01
# Birth_weight_Z1	7.53	8	0.48
# Birth_weight_Z2	5.31	8	0.72
# Birth_weight_Z3	6.05	8	0.64
# ---------------------------------------------------- 
# 
# H0: Parallel Regression Assumption holds


# Variable	                          Brant        p-value        	Status & Interpretation
# rand_gp (Primary exposure)        	0.09        	Passes.       Holds proportional odds across all 9 thresholds.
# ans.factor, sex, Birth_weight_Z1–Z3	0.08 – 0.98 	Pass.         Hold proportional odds.
# multiple                            	0	          Fails.        Effect varies across outcome thresholds.
# ga_strata                           	0	          Fails.           Gestational age strata effect varies across thresholds.
# recr_hosp.factor (Most levels)	0 – 0.01	Fails. Likely driven by small sample sizes in certain hospital-by-outcome cells.
# 

> brant(fit_E1_2)
# Warning: glm.fit: fitted probabilities numerically 0 or 1 occurred
# ---------------------------------------------------- 
#   Test for		X2	df	probability 
# ---------------------------------------------------- 
#   Omnibus			255.99	80	0
# rand_gp			13.1	8	0.11
# multiple		9.04	8	0.34
# ans.factor2		6.34	8	0.61
# ans.factor4		2.9	8	0.94
# ans.factor1		16.63	8	0.03
# ga_strata		132.89	8	0
# sex			12.77	8	0.12
# Birth_weight_Z1	19.09	8	0.01
# Birth_weight_Z2	6.33	8	0.61
# Birth_weight_Z3	7.26	8	0.51
# ---------------------------------------------------- 
#   
#   H0: Parallel Regression Assumption holds
# Warning in brant(fit_E1) :
#   3 combinations in table(dv,ivs) do not occur. Because of that, the test results might be invalid.


# "The proportional odds assumption was assessed via the Brant test. The primary randomized allocation (rand_gp) satisfied the proportional odds assumption (p = 0.09). Although secondary baseline covariates (multiple, ga_strata, and recr_hosp.factor) yielded significant Brant test statistics due to sparse cell counts at extreme score levels (e.g., n = 3 at score 10), an unconstrained partial proportional odds model could not be estimated without boundary separation. We therefore retained the primary proportional odds model and verified the consistency of the treatment effect across binary cumulative thresholds (scores ≥4 through ≥9)."


#multiple, recr_hosp, ga_strata have 0 observations in at least one level of platipus_score.f

#table(data_E1$platipus_score.f, data_E1$multiple)
#table(data_E1$platipus_score.f, data_E1$recr_hosp.factor)
#table(data_E1$platipus_score.f, data_E1$ga_strata)



###Generating a results table

# 1. Fit (or reference) your primary proportional odds model
fit_E1 <- polr(
  platipus_score.f ~ rand_gp + multiple + ans.factor + ga_strata + sex + 
    Birth_weight_Z1 + Birth_weight_Z2 + Birth_weight_Z3,# + recr_hosp.factor,
  data = data_E1,
  Hess = TRUE
)

library(MASS)
library(dplyr)
library(flextable)
library(officer)

# 1. Extract primary polr() OR, 95% CI, and Wald p-value from fit_E1
po_sum  <- coef(summary(fit_E1))
po_idx  <- grep("^rand_gp", rownames(po_sum))
po_est  <- po_sum[po_idx, "Value"]
po_se   <- po_sum[po_idx, "Std. Error"]
po_or   <- exp(po_est)
po_ci   <- exp(po_est + c(-1.96, 1.96) * po_se)
po_pval <- 2 * pnorm(abs(po_est / po_se), lower.tail = FALSE)
n_total <- nobs(fit_E1)

primary_row <- tibble(
  Model = "Primary Proportional Odds Model (Common OR)",
  `Events, n/N (%)` = sprintf("%d/%d (100%%)", n_total, n_total),
  `Adjusted OR (95% CI)` = sprintf("%.2f (%.2f–%.2f)", po_or, po_ci[1], po_ci[2]),
  `p-value` = ifelse(po_pval < 0.001, "<0.001", sprintf("%.3f", po_pval))
)

# 2. Loop through cumulative binary thresholds (>=4 to >=9, plus >=11)
# Use the exact model frame from fit_E1 so missing data handling matches 100%
mf_E1     <- model.frame(fit_E1)
score_num <- as.numeric(as.character(mf_E1$platipus_score.f))
cutoffs   <- c(4, 5, 6, 7, 8, 9, 11)

bin_rows <- lapply(cutoffs, function(cut) {
  mf_E1$y_bin <- as.integer(score_num >= cut)
  
  fit_bin <- glm(
    y_bin ~ rand_gp + multiple + ans.factor + ga_strata + sex + #recr_hosp.factor +
      Birth_weight_Z1 + Birth_weight_Z2 + Birth_weight_Z3,
    family = binomial,
    data = mf_E1
  )
  
  idx  <- grep("^rand_gp", names(coef(fit_bin)))
  or   <- exp(coef(fit_bin)[idx])
  ci   <- exp(confint.default(fit_bin)[idx, ])
  pval <- coef(summary(fit_bin))[idx, "Pr(>|z|)"]
  
  n_ev <- sum(mf_E1$y_bin == 1)
  
  tibble(
    Model = sprintf("Cumulative Binary Threshold: Score ≥ %d", cut),
    `Events, n/N (%)` = sprintf("%d/%d (%.1f%%)", n_ev, n_total, 100 * n_ev / n_total),
    `Adjusted OR (95% CI)` = sprintf("%.2f (%.2f–%.2f)", or, ci[1], ci[2]),
    `p-value` = ifelse(pval < 0.001, "<0.001", sprintf("%.3f", pval))
  )
}) %>% bind_rows()

# 3. Combine primary and sensitivity rows
supp_table <- bind_rows(primary_row, bin_rows)

# 4. Export to CSV
write.csv(supp_table, "Supplementary_Table_Proportional_Odds_E1_2.csv", row.names = FALSE)

# 5. Format and export publication-ready Word (.docx) table
ft <- flextable(supp_table) %>%
  bold(i = 1) %>%
  hline(i = 1, border = fp_border(color = "gray40", width = 1)) %>%
  autofit() %>%
  add_footer_lines(
    "All models adjusted for plurality, antenatal steroids, gestational age strata, infant sex,  and birth weight z-score splines. Score ≥10 (n = 54) and Score ≥15 (n = 10) omitted due to sparse extreme tail counts."
  ) %>%
  fontsize(part = "footer", size = 9)

doc <- read_docx() %>%
  body_add_par("Supplementary Table: Proportional Odds Sensitivity Analysis Across Cumulative Score Thresholds", style = "heading 2") %>%
  body_add_flextable(ft)

print(doc, target = "Supplementary_Table_Proportional_Odds_E1_2.docx")

####marginal adjusted probability differences per outcome level for intervention compared to control group

library(marginaleffects)
library(dplyr)
library(tidyr)


# 2. Average marginal probability difference (Intervention vs Control) per outcome level
marg_diffs <- avg_comparisons(
  fit_E1,
  variables = "rand_gp",
  type = "probs"
)

# View results in console
print(marg_probs)
print(marg_diffs)

#########################################Connected stacked bar chart
library(dplyr)
library(tidyr)
library(ggplot2)

# 1. Summarize counts and proportions directly from data_E1
score_levels <- c("1", "4", "5", "6", "7", "8", "9", "10", "11", "15")
score_labels <- c("1-3", "4", "5", "6", "7", "8", "9", "10", "11-14", "15")

df <- data_E1 %>%
  filter(!is.na(platipus_score.f), !is.na(rand_gp)) %>%
  count(rand_gp, platipus_score.f, .drop = FALSE) %>%
  mutate(
    group = ifelse(as.character(rand_gp) == "0", "Control", "Intervention"),
    category = factor(
      as.character(platipus_score.f),
      levels = score_levels,
      labels = score_labels
    )
  ) %>%
  filter(!is.na(category))

# 2. Compute cumulative segment coordinates
bar_width <- 0.35

df_bars <- df %>%
  group_by(group) %>%
  arrange(category, .by_group = TRUE) %>%
  mutate(
    prop = n / sum(n),
    xmax = cumsum(prop),
    xmin = lag(xmax, default = 0)
  ) %>%
  ungroup() %>%
  mutate(
    # Top bar = Control (y = 2), Bottom bar = Intervention (y = 1)
    y_num = ifelse(group == "Control", 2, 1),
    ymin = y_num - bar_width / 2,
    ymax = y_num + bar_width / 2
  )

# 3. Create connector lines for each category boundary
df_lines <- df_bars %>%
  dplyr::select(group, category, xmax) %>%
  pivot_wider(names_from = group, values_from = xmax) %>%
  filter(category != tail(score_levels, 1))

# 4. Plot
stacked <- ggplot() +
  geom_segment(
    data = df_lines,
    aes(
      x = Control,
      xend = Intervention,
      y = 2 - bar_width / 2,
      yend = 1 + bar_width / 2
    ),
    color = "grey45",
    linetype = "dashed",
    linewidth = 0.5
  ) +
  geom_rect(
    data = df_bars,
    aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = category),
    color = "white",
    linewidth = 0.3
  ) +
  scale_y_continuous(
    breaks = c(1, 2),
    labels = c("Intervention", "Control"),
    expand = expansion(mult = 0.25)
  ) +
  scale_x_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  # Sequential palette works well since platipus_score is an ordered score (1 to 15)
  scale_fill_viridis_d(option = "viridis", direction = -1) +
  labs(
    x = "Percentage of participants",
    y = NULL,
    fill = "PLATIPUS Score"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  ) +
  guides(fill = guide_legend(nrow = 1))

ggsave(
  filename = "platipus_score.png",
  plot = stacked,
  width = 9,          # Wide enough so the 1-row legend and horizontal bars don't crowd
  height = 5.5,       # Tall enough for two stacked facet panels
  units = "in",
  dpi = 300,          # Publication-quality resolution
  bg = "white"        # Ensures a solid white background instead of transparent
)

###wtih ga_strata
library(dplyr)
library(tidyr)
library(ggplot2)

# 1. Summarize counts and proportions by ga_strata, rand_gp, and platipus_score.f
score_levels <- c("1", "4", "5", "6", "7", "8", "9", "10", "11", "15")
score_labels <- c("1-3", "4", "5", "6", "7", "8", "9", "10", "11-14", "15")

df <- data_E1 %>%
  filter(!is.na(platipus_score.f), !is.na(rand_gp), !is.na(ga_strata)) %>%
  mutate(
    ga_strata = factor(
      ga_strata,
      levels = c(1, 2),
      labels = c("<28 Weeks", "28-<32 Weeks")
    ),
    group = factor(
      ifelse(as.character(rand_gp) == "0", "Control", "Intervention"),
      levels = c("Control", "Intervention")
    ),
    category = factor(
      as.character(platipus_score.f),
      levels = score_levels,
      labels = score_labels
    )
  ) %>%
  filter(!is.na(category), !is.na(ga_strata)) %>%
  count(ga_strata, group, category, .drop = FALSE)

# 2. Compute cumulative segment coordinates within each stratum and group
bar_width <- 0.35

df_bars <- df %>%
  group_by(ga_strata, group) %>%
  arrange(category, .by_group = TRUE) %>%
  mutate(
    prop = n / sum(n),
    xmax = cumsum(prop),
    xmin = lag(xmax, default = 0)
  ) %>%
  ungroup() %>%
  mutate(
    # Top bar = Control (y = 2), Bottom bar = Intervention (y = 1)
    y_num = ifelse(group == "Control", 2, 1),
    ymin = y_num - bar_width / 2,
    ymax = y_num + bar_width / 2
  )

# 3. Create connector lines for each category boundary within each stratum
df_lines <- df_bars %>%
  dplyr::select(ga_strata, group, category, xmax) %>%
  pivot_wider(names_from = group, values_from = xmax) %>%
  filter(category != tail(score_labels, 1))

# 4. Plot with vertical facets by ga_strata
p <- ggplot() +
  geom_segment(
    data = df_lines,
    aes(
      x = Control,
      xend = Intervention,
      y = 2 - bar_width / 2,
      yend = 1 + bar_width / 2
    ),
    color = "grey45",
    linetype = "dashed",
    linewidth = 0.5
  ) +
  geom_rect(
    data = df_bars,
    aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = category),
    color = "white",
    linewidth = 0.3
  ) +
  facet_wrap(~ ga_strata, ncol = 1) +
  scale_y_continuous(
    breaks = c(1, 2),
    labels = c("Intervention", "Control"),
    expand = expansion(mult = 0.25)
  ) +
  scale_x_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  scale_fill_viridis_d(option = "viridis", direction = -1) +
  labs(
    x = "Percentage of participants",
    y = NULL,
    fill = "PLATIPUS Score"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold", size = 12, hjust = 0),
    legend.position = "bottom"
  ) +
  guides(fill = guide_legend(nrow = 1))
ggsave(
  filename = "platipus_score_by_ga_strata.png",
  plot = p,
  width = 9,          # Wide enough so the 1-row legend and horizontal bars don't crowd
  height = 5.5,       # Tall enough for two stacked facet panels
  units = "in",
  dpi = 300,          # Publication-quality resolution
  bg = "white"        # Ensures a solid white background instead of transparent
)
####TABLE

library(dplyr)
library(forcats)
library(gtsummary)

# 1. Prepare data and turn NA into an explicit factor level
df_prep <- data_E1 %>%
  mutate(
    rand_gp = factor(
      rand_gp,
      levels = c(0, 1),
      labels = c("Control", "Intervention")
    ),
    ga_strata = factor(
      ga_strata,
      levels = c(1, 2),
      labels = c("<28 Weeks", "28-<32 Weeks")
    ),
    platipus_score.f = factor(platipus_score.f) %>%
      fct_recode(
        "1-3"   = "1",
        "11-14" = "11"
      ) %>%
      fct_na_value_to_level(level = "Missing") # Places "Missing" as the final row
  )

# 2. Define the reusable summary function
make_platipus_tbl <- function(data) {
  data %>%
    tbl_summary(
      by = rand_gp,
      include = platipus_score.f,
      label = list(platipus_score.f ~ "PLATIPUS Score"),
      statistic = list(all_categorical() ~ "{n} ({p}%)"),
      digits = list(all_categorical() ~ c(0, 1)),
      missing = "no" # Handled as an explicit factor level above
    )
}

# 3. Create individual tables for each stratum and Overall
df_u28   <- df_prep %>% filter(ga_strata == "<28 Weeks")
df_28_32 <- df_prep %>% filter(ga_strata == "28-<32 Weeks")

tbl_u28     <- make_platipus_tbl(df_u28)
tbl_28_32   <- make_platipus_tbl(df_28_32)
tbl_overall <- make_platipus_tbl(df_prep)

# 4. Merge all three side-by-side with explicit spanning headers
tbl_final <- tbl_merge(
  tbls = list(tbl_u28, tbl_28_32, tbl_overall),
  tab_spanner = c(
    paste0("**<28 Weeks**, N = ", nrow(df_u28)),
    paste0("**28-<32 Weeks**, N = ", nrow(df_28_32)),
    paste0("**Overall**, N = ", nrow(df_prep))
  )
) %>%
  bold_labels()


# Print the final table
tbl_final

tbl_final %>%
  as_flex_table() %>%
  fontsize(size = 9, part = "all") %>%
  autofit() %>%
  save_as_docx(path = "platipus_score_table.docx")
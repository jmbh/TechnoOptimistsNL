# jonashaslbeck@protonmail.com; March, 2026

# ---------------------------------------
# ------ What is happening here? --------
# ---------------------------------------

# Analysis for Kieskompas/NL Techno-Optimis Analysis

# ---------------------------------------
# ------ Load Packages ------------------
# ---------------------------------------

# Wrangling
library(haven)
library(tidyverse)
library(corrplot)
library(rlang)
library(data.table)
library(dplyr)

# Marginal Effects
library(marginaleffects)

# Plotting
library(ggplot2)
library(scales)
library(patchwork)

# Tables
library(xtable)

# Load Helpers
source("Helpers.R")

# ---------------------------------------
# ------ Load Data ----------------------
# ---------------------------------------

data <- read_sav("Data/NLTK25-11_Post-election_Contest_klimaat_toshare_251202.sav")
dim(data)
head(data)

# Get full item formulations
var_labels <- sapply(data, attr, which = "label")
# var_labels

# ---------------------------------------
# ------ Construct Techno-Optimism ------
# ---------------------------------------

# # Distribution:
# barplot(table(data$klimaat_stelingen_2_1 )) # social change
# barplot(table(data$klimaat_stelingen_2_2 )) # behavioral change
# barplot(table(data$klimaat_stelingen_2_3 )) # techno change

# Correlations
cors <- cor(data[, c("klimaat_stelingen_2_1", 
                     "klimaat_stelingen_2_2", 
                     "klimaat_stelingen_2_3")], use = "pairwise.complete.obs")
round(cors, 2)

# Construction 1:
tech_opt <- (data$klimaat_stelingen_2_3 > 3) & (data$klimaat_stelingen_2_2 <= 3) & (data$klimaat_stelingen_2_1 <= 3)
table(tech_opt) # 1831 Techno optimists
round(prop.table(table(tech_opt)) * 100, 1)
data$tech_opt <- tech_opt # Add to data frame

# Prep outcome
data$klimaat_1_bin <- ifelse(data$klimaat_1 == 1, 1, 0)

# ---------------------------------------
# ------ Missing Data -------------------
# ---------------------------------------
# We exclude rows with missing values in the variables we include in the log regression model below

df_reg1 <- data[, c("klimaat_1_bin", 
                    "klimaat_stelingen_2_1",
                    "klimaat_stelingen_2_2",
                    "klimaat_stelingen_2_3",
                    "cijfer_zelf_1", 
                    "klimaat_vertrouwen", 
                    "vote_recall_rec", 
                    "age_cont", 
                    "sex_rec", 
                    "tevreden_1", 
                    "edu_clean")]
prop_NA <- apply(df_reg1, 2, function(x) mean(is.na(x)))
round(prop_NA, 3)*100


# ---------------------------------------
# ------ Prep Additional Variables ------
# ---------------------------------------

# ----- Prep Left-Right Variable -----
# This is taken from Maien's code
data <- data %>%
  mutate(politicalRight = case_when(
    vote_recall_rec == 13 ~ 1, # SP
    vote_recall_rec == 4 ~ 1, # GroenLinks-PvdA
    vote_recall_rec == 11 ~ 1, # PvdD
    vote_recall_rec == 9 ~ 2, # DENK
    vote_recall_rec == 15 ~ 1, # Volt
    vote_recall_rec == 1 ~ 2, # D66
    vote_recall_rec == 12 ~ 3, # CU
    vote_recall_rec ==  5 ~ 3, # CDA
    vote_recall_rec == 14 ~ 3, # 50PLUS
    vote_recall_rec == 8 ~ 5, # BBB
    vote_recall_rec == 3 ~ 4, # VDD
    vote_recall_rec == 6 ~ 5, # JA21
    vote_recall_rec == 10 ~ 4, # SGP
    vote_recall_rec == 2 ~ 5, # PVV
    vote_recall_rec == 7 ~ 5, # FvD
    TRUE ~ NA_real_  # Handle any unexpected values
  ))
# data$vote_recall_rec

round(prop.table(table(data$vote_recall_rec)), 3) * 100
table(is.na(data$politicalRight))

# ----- SES -----
# Gender
data$sex_rec2 <- ifelse(data$sex_rec == 1, 1, 0)
# Education
data$edu_clean_rec <- abs(data$edu_clean - 11)

# ----- Satisfaction -----
# data$tevreden_1 # General "in het algemeen"
table(data$tevreden_1)

# ----- Trust in Politics -----
round(prop.table(table(data$klimaat_vertrouwen)), 3)*100
data$klimaat_vertrouwen_recNA <- data$klimaat_vertrouwen
data$klimaat_vertrouwen_recNA[data$klimaat_vertrouwen == 99] <- NA

# ----- External political efficacy -----
table(data$cijfer_zelf_1)

##
# ----- Alternative Outcome: Max Techno Variable -----
data$klimaat_stelingen_2_3_maxcat <- data$klimaat_stelingen_2_3 == 5
table(data$klimaat_stelingen_2_3_maxcat)


# Combine all used variables in one new df
df_reg <- data[, c("klimaat_1_bin", "tech_opt", "cijfer_zelf_1", "klimaat_vertrouwen_recNA", 
                   "politicalRight", "age_cont", "sex_rec2", "tevreden_1", 
                   "edu_clean_rec", "weight_trimmed_0990")]

# Center predictors
df_reg[, c("cijfer_zelf_1", "klimaat_vertrouwen_recNA", 
           "politicalRight", "age_cont", "tevreden_1", 
           "edu_clean_rec")] <- apply(df_reg[, c("cijfer_zelf_1", "klimaat_vertrouwen_recNA", 
                                                 "politicalRight", "age_cont", "tevreden_1", 
                                                 "edu_clean_rec")], 2, function(x) scale(x, center=TRUE, scale=FALSE))
# Back to data.frame
df_reg <- as.data.frame(df_reg)

# ---------------------------------------
# ------ Missing Data: After Constr -----
# ---------------------------------------

# Get missing data
prop_NA <- apply(df_reg, 1, function(x) any(is.na(x)))
round(mean(prop_NA), 3)*100
# table(prop_NA)

# Remove NA
df_reg <- na.omit(df_reg)

# ---------------------------------------
# ------ Additional Numbers for Paper ----
# ---------------------------------------

# ---- Willingness ----
round(weighted_mean(
  data$klimaat_1_bin ,
  w = data$weight_trimmed_0990,
  na.rm = TRUE
)*100, 1)

# Willingness: Most left-wing
round(weighted_mean(df_reg$klimaat_1_bin[df_reg$politicalRight == min(df_reg$politicalRight)], 
                    w = df_reg$weight_trimmed_0990[df_reg$politicalRight == min(df_reg$politicalRight)])
      , 3)

# Willingness: Most-right wing
round(weighted_mean(df_reg$klimaat_1_bin[df_reg$politicalRight == max(df_reg$politicalRight)], 
                    w = df_reg$weight_trimmed_0990[df_reg$politicalRight == max(df_reg$politicalRight)])
      , 3)

# ----------------------------------------------------
# ------ Estimate Causal Effects + Moderation --------
# ----------------------------------------------------
# With adjustment sets from DAG

# Frq reg model
lm_obj_adj_mod <- glm(klimaat_1_bin ~ tech_opt + cijfer_zelf_1 + klimaat_vertrouwen_recNA +
                        politicalRight + age_cont + sex_rec2 + tevreden_1 + edu_clean_rec +
                        # add moderation effects
                        tech_opt*age_cont + tech_opt*sex_rec2 + tech_opt*politicalRight + tech_opt*edu_clean_rec +
                        tech_opt*klimaat_vertrouwen_recNA + tech_opt*cijfer_zelf_1
                      ,
                      family = "binomial",
                      weights = weight_trimmed_0990,
                      data = df_reg)

summary(lm_obj_adj_mod)

# Get ORs + CI
# Extract coefficient table
coefs <- summary(lm_obj_adj_mod)$coefficients
# Build OR table
or_table <- data.frame(
  term      = rownames(coefs),
  OR        = exp(coefs[, "Estimate"]),
  CI_low_95 = exp(coefs[, "Estimate"] - 1.96 * coefs[, "Std. Error"]),
  CI_high_95= exp(coefs[, "Estimate"] + 1.96 * coefs[, "Std. Error"])
)
rownames(or_table) <- NULL

or_table_rnd <- or_table
or_table_rnd[, 2:4] <- round(or_table_rnd[, 2:4], 2)
xtable(or_table_rnd)

# -----------------------------------
# ----- Compute (Avg) Causal Effect -
# -----------------------------------
# This involves:
# - computing prob for both techno_opt = TRUE/FALSE for each person
# - Make contrast for each person
# - Plot + Take average
# - In addition: Get the same, conditioned on political orientation

# Individual Treatment effects
ite_techopt <- comparisons(
  lm_obj_adj_mod,
  variables = "tech_opt",
  type = "response",
  wts  = lm_obj_adj_mod$prior.weights
)
## Same splitting as above 
# Split by techno-optimism & political orientation
ite_i_toPol_split <- split(ite_techopt, list(ite_techopt$politicalRight))
names(ite_i_toPol_split)
weighted_mean(ite_techopt$estimate, w = lm_obj_adj_mod$prior.weights) # Lines up with below

# Average Treatment effect
ate_techopt <- avg_comparisons(
  lm_obj_adj_mod,
  variables = "tech_opt",
  type = "response",
  wts  = lm_obj_adj_mod$prior.weights
)
ate_techopt

# Average Treatment effect, conditional on political orientation
cate_techopt_pol <- avg_comparisons(
  lm_obj_adj_mod,
  variables = "tech_opt",
  by   = "politicalRight",
  type = "response",
  wts  = lm_obj_adj_mod$prior.weights
)


# ---------------------------------------
# ------ Figure: Causal Effect ----------
# ---------------------------------------

# ----- Left Panel: Whole Sample -----
col_pointci <- "tomato"

## 0) ATE df (ensure CI columns exist)
ate_df <- as.data.frame(ate_techopt)

if (!("conf.low"  %in% names(ate_df)) && ("2.5 %"  %in% names(ate_df))) ate_df$conf.low  <- ate_df[["2.5 %"]]
if (!("conf.high" %in% names(ate_df)) && ("97.5 %" %in% names(ate_df))) ate_df$conf.high <- ate_df[["97.5 %"]]
ate_df <- ate_df %>% mutate(x = "Treatment effect")   # single x position


## 1) ITE df (single x position)
ite_df <- as.data.frame(ite_techopt) %>%
  transmute(
    x = "Treatment effect",
    estimate = estimate
  )
## 2) Plot
plot_main_av_ATE <- ggplot() +
  # --- distribution (behind): "raincloud" points ---
  geom_point(
    data = ite_df,
    aes(x = x, y = estimate),
    position = position_jitter(width = 0.18, height = 0, seed = 1),
    alpha = 0.025,
    size  = 1.2,
    color = "grey25"
  ) +
  # --- ATE CI ---
  geom_linerange(
    data = ate_df,
    aes(x = x, ymin = conf.low, ymax = conf.high),
    linewidth = 0.9  , color = col_pointci
  ) +
  # --- ATE mean ---
  geom_point(
    data = ate_df,
    aes(x = x, y = estimate),
    size = 2.8 , color = col_pointci
  ) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(
    title = "Whole Sample",
    x = NULL,
    y = "Reduced % Willingness for Techno-Optimists"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5),
    axis.text.x  = element_blank(),
    axis.ticks.x = element_blank()
  )

plot_main_av_ATE


# ----- Right Panel: Conditional on Political Orientation -----

## 0) CATE df (ensure CI columns exist + x positions)
df_cate <- as.data.frame(cate_techopt_pol)

if (!("conf.low"  %in% names(df_cate)) && ("2.5 %"  %in% names(df_cate))) df_cate$conf.low  <- df_cate[["2.5 %"]]
if (!("conf.high" %in% names(df_cate)) && ("97.5 %" %in% names(df_cate))) df_cate$conf.high <- df_cate[["97.5 %"]]

remap <- function(x) {
  as.numeric(factor(x))
}

df_cate <- df_cate %>%
  mutate(
    pol = remap(as.numeric(politicalRight)),
    x = pol
  )

## 1) ITE df (treatment effects per person, positioned by pol)
ite_df <- as.data.frame(ite_techopt) %>%
  transmute(
    pol = remap(as.numeric(politicalRight)),
    x = pol,
    estimate = estimate
  )

## 2) Plot
plot_main_mod_ATE <- ggplot() +
  # --- rain layer (behind) ---
  geom_point(
    data = ite_df,
    aes(x = x, y = estimate),
    position = position_jitter(width = 0.06, height = 0, seed = 1),
    alpha = 0.025,
    size  = 1.1,
    color = "grey25"
  ) +
  # --- CI + mean (on top) ---
  geom_linerange(
    data = df_cate,
    aes(x = x, ymin = conf.low, ymax = conf.high),
    width = 0.08, linewidth = 0.8, color = col_pointci
  ) +
  geom_point(
    data = df_cate,
    aes(x = x, y = estimate),
    size = 2.8,
    color = col_pointci
  ) +
  scale_x_continuous(
    breaks = 1:5,
    labels = 1:5,
    limits = c(0.5, 5.5)
  ) +
  # Keep the old scaling *only if you truly want it*; it will clip negatives.
  # scale_y_continuous(limits = c(0, 1), labels = percent_format(accuracy = 1)) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(
    x = "Political Orientation (1 = Left, 5 = Right)",
    y = "",
    title = "By Political Orientation"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5),
    legend.position = "none"
  )

plot_main_mod_ATE

# Combine into one figure
sc <- 0.8
pdf("Figures/Fig_Techno_ATE_Cmd.pdf", width = 12*sc, height = 5*sc)

(plot_main_av_ATE | plot_main_mod_ATE) + plot_layout(widths = c(0.15, 1))

dev.off()


# -----------------------------------
# ----- Predicted Probabilities -----
# -----------------------------------
# This involves:
# - Get predicted probability for each person under each condition, keeping empirical covariances fixed
# This is just to get the predicted probabilities separately, on which the above contrast is based; we show a figure of this in the appendix

## Individual Predictions
pred_i_to <- predictions(
  lm_obj_adj_mod,
  type = "response",
  variables = list(tech_opt = c(FALSE, TRUE)),
  wts  = lm_obj_adj_mod$prior.weights)

# Split by techno-optimism
pred_i_to_split <- split(pred_i_to, pred_i_to$tech_opt)
# Split by techno-optimism & political orientation
pred_i_toPol_split <- split(pred_i_to, list(pred_i_to$tech_opt, 
                                            pred_i_to$politicalRight))
names(pred_i_toPol_split)
# Compare to average causal effect
weighted_mean(pred_i_to_split$`FALSE`$estimate, lm_obj_adj_mod$prior.weights)
weighted_mean(pred_i_to_split$`TRUE`$estimate, lm_obj_adj_mod$prior.weights) # Sanity check: consistent with below

# Averages: techno vs. not
avg_to <- avg_predictions(
  lm_obj_adj_mod,
  variable   = "tech_opt",
  type = "response",
  wts  = lm_obj_adj_mod$prior.weights
)
avg_to
# Averages: techno vs. not X political Leaning
avg_to_pol <- avg_predictions(
  lm_obj_adj_mod,
  variable   = c("tech_opt", "politicalRight"),
  type = "response",
  wts  = lm_obj_adj_mod$prior.weights
)


# -----------------------------------------
# ------ Figure: Predicted Probabilities --
# ------------------------------------------

# ----- Left Panel: Whole Sample -----
## 0) Average marginal effects
df2 <- as.data.frame(avg_to)
df2$tech_opt <- factor(
  df2$tech_opt,
  levels = c(FALSE, TRUE),
  labels = c("No Techno-Optimist", "Techno-Optimist")
)
# Handle CI column names if needed
if (!("conf.low" %in% names(df2)) && ("2.5 %" %in% names(df2))) df2$conf.low <- df2[["2.5 %"]]
if (!("conf.high" %in% names(df2)) && ("97.5 %" %in% names(df2))) df2$conf.high <- df2[["97.5 %"]]


## 1) individual predictions df (same labels as df2)
pred_df <- pred_i_to %>%
  transmute(
    tech_opt = factor(
      tech_opt,
      levels = c(FALSE, TRUE),
      labels = c("No Techno-Optimist", "Techno-Optimist")
    ),
    estimate = estimate
  )


## 2) plot: points first (behind), then CI + mean on top
plot_main_av_DMM <- ggplot() +
  # --- distribution (behind) ---
  geom_point(
    data = pred_df,
    aes(x = tech_opt, y = estimate),
    position = position_jitter(width = 0.18, height = 0, seed = 1),
    alpha = 0.025,
    size  = 1.2,
    color = "grey25"
  ) +
  # --- CI ---
  geom_linerange(
    data = df2,
    aes(x = tech_opt, ymin = conf.low, ymax = conf.high, color = tech_opt),
    linewidth = 0.9
  ) +
  # --- mean ---
  geom_point(
    data = df2,
    aes(x = tech_opt, y = estimate, color = tech_opt),
    size = 2.8
  ) +
  scale_color_manual(values = c("#0072B2", "#D55E00")) +
  scale_y_continuous(limits = c(0, 1), labels = percent_format(accuracy = 1)) +
  labs(
    title = "Whole Sample",
    x = NULL,
    y = "Predicted Percentage of Willingness to Contribute",
    color = NULL
  ) +
  guides(color = guide_legend(ncol = 1)) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5),
    legend.position = "none",
    axis.text.x  = element_blank(),
    axis.ticks.x = element_blank()
  )


# ----- Right Panel: Conditioned on Political Orientation -----

df <- as.data.frame(avg_to_pol)

# Labels for the mean/CI df
df$tech_opt <- ifelse(df$tech_opt, "Techno-optimist", "No techno-optimist")
df$tech_opt <- factor(df$tech_opt, levels = c("No techno-optimist", "Techno-optimist"))

df$pol <- remap(as.numeric(df$politicalRight))

offset <- 0.14
df$x <- df$pol + ifelse(df$tech_opt == "Techno-optimist", +offset, -offset)

## --- build individual-predictions df for rain layer ---
pred_df <- as.data.frame(pred_i_to) %>%
  transmute(
    tech_opt = factor(
      ifelse(tech_opt, "Techno-optimist", "No techno-optimist"),
      levels = c("No techno-optimist", "Techno-optimist")
    ),
    pol = remap(as.numeric(politicalRight)),
    estimate = estimate
    # optionally keep weights if you want: w = wts
  ) %>%
  mutate(
    x = pol + ifelse(tech_opt == "Techno-optimist", +offset, -offset)
  )

plot_main_mod_DMM <- ggplot() +
  # --- rain layer (behind) ---
  geom_point(
    data = pred_df,
    aes(x = x, y = estimate),
    position = position_jitter(width = 0.06, height = 0, seed = 1),
    alpha = 0.025,
    size  = 1.1,
    color = "grey25"
  ) +
  # --- CI + mean (on top) ---
  geom_linerange(
    data = df,
    aes(x = x, y = estimate, ymin = conf.low, ymax = conf.high, color = tech_opt),
    width = 0.08, linewidth = 0.8
  ) +
  geom_point(
    data = df,
    aes(x = x, y = estimate, color = tech_opt),
    size = 2.8
  ) +
  scale_color_manual(values = c("#0072B2", "#D55E00")) +
  scale_x_continuous(
    breaks = 1:5,
    labels = 1:5,
    limits = c(0.5, 5.5)
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    labels = percent_format(accuracy = 1)
  ) +
  labs(
    x = "Political Orientation (1 = Left, 5 = Right)",
    y = "",
    color = NULL,
    title = "For Different Political Orientations"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5),
    legend.position = c(0.62, 0.95),
    legend.justification = c(0, 1),
    legend.background = element_rect(fill = alpha("white", 0.8), color = NA),
  )

# Combine into one figure
sc <- 0.8
pdf("Figures/Fig_Techno_DMM_Cmd_WithCF.pdf", width = 12*sc, height = 5*sc)

(plot_main_av_DMM | plot_main_mod_DMM) + plot_layout(widths = c(0.18, 1))

dev.off()


# ---------------------------------------
# ------ Figure: Decsriptive ToC Items --
# ---------------------------------------

labels <- c(
  "Strongly disagree",
  "Disagree",
  "Neither agree nor disagree",
  "Agree",
  "Strongly agree"
)

# Plotting Function
plot_likert_prop <- function(data, var, title, labels, weights, y_max = 0.5) {
  
  levels_n <- length(labels)
  
  var_quo <- rlang::enquo(var)
  w_quo   <- rlang::enquo(weights)
  
  w_eval <- rlang::eval_tidy(w_quo, data = data)
  
  if (length(w_eval) == 1L) {
    w_eval <- rep(w_eval, nrow(data))
  } else if (length(w_eval) != nrow(data)) {
    rlang::abort(
      paste0(
        "`weights` must be length 1 or nrow(data) (", nrow(data), "). ",
        "You supplied length ", length(w_eval), "."
      )
    )
  }
  
  if(levels_n > 5) levels <- 0:(levels_n-1) else levels <- 1:levels_n
  
  df0 <- data %>%
    dplyr::mutate(.w = as.numeric(w_eval)) %>%
    dplyr::filter(!is.na(!!var_quo), !is.na(.w)) %>%
    dplyr::filter(is.finite(.w), .w >= 0) %>%
    dplyr::mutate(
      response = factor(!!var_quo, levels = levels, labels = labels)
    )
  
  # effective sample size (Kish)
  n_eff <- with(df0, (sum(.w)^2) / sum(.w^2))
  
  df_plot <- df0 %>%
    dplyr::group_by(response) %>%
    dplyr::summarise(w_cat = sum(.w), .groups = "drop") %>%
    dplyr::mutate(
      w_total = sum(w_cat),
      prop = w_cat / w_total,
      se = sqrt(prop * (1 - prop) / n_eff),
      ymin = pmax(prop - se*1.96, 0),
      ymax = pmin(prop + se*1.96, 1)
    )
  
  ggplot2::ggplot(df_plot, ggplot2::aes(x = response, y = prop)) +
    ggplot2::geom_col() +
    ggplot2::geom_errorbar(
      ggplot2::aes(ymin = ymin, ymax = ymax),
      width = 0.15
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0, y_max),
      labels = scales::label_percent(accuracy = 1)
    ) +
    ggplot2::labs(title = title, x = NULL, y = NULL) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
    )
} # eoF


pdf("Figures/Fig_Techno_Descriptives_ToC.pdf", width= 12, height = 5)

plot1 <- plot_likert_prop(data, klimaat_stelingen_2_1, 
                          "Social Change", labels = labels, 
                          weights=weight_trimmed_0990)
plot2 <- plot_likert_prop(data, klimaat_stelingen_2_2, 
                          "Behavioral Change", labels = labels, 
                          weights=weight_trimmed_0990)
plot3 <- plot_likert_prop(data, klimaat_stelingen_2_3, 
                          "Technological Innovation", labels = labels, 
                          weights=weight_trimmed_0990)

plot1 + plot2 + plot3

dev.off()


# ---- Correlations -----
# Social vs Behavioral
cor_12 <- weighted_pearson(
  data$klimaat_stelingen_2_1,
  data$klimaat_stelingen_2_2,
  w = data$weight_trimmed_0990
)
# Social vs Technology
cor_13 <- weighted_pearson(
  data$klimaat_stelingen_2_1,
  data$klimaat_stelingen_2_3,
  w = data$weight_trimmed_0990
)
# Behavioral vs Technology
cor_23 <- weighted_pearson(
  data$klimaat_stelingen_2_2,
  data$klimaat_stelingen_2_3,
  w = data$weight_trimmed_0990
)
round(cor_12, 2)
round(cor_13, 2)
round(cor_23, 2)






# ---------------------------------------
# ------ Figure: Remaining Descriptives -
# ---------------------------------------

# Plotting
pdf("Figures/Fig_Techno_Descriptives_Appendix.pdf", width= 8, height = 8)

# Political Orientation
labels2 <- c("Left (1)", "2", "3", "4", "Right (5)")
plot1 <- plot_likert_prop(data = data, 
                          var = politicalRight, 
                          title = "Political Left-Right based on Reported Voting", 
                          labels = labels2, 
                          y_max=0.7, 
                          weights=weight_trimmed_0990)

# Life Satisfaction
labels2 <- c("Not at all satisfied", "Not satisfied", "Neutral", "Satisfied", "Very satisfied")
plot2 <- plot_likert_prop(data = data, 
                          var = tevreden_1, 
                          title = "General Life Satisfaction", 
                          labels = labels2, 
                          y_max = 0.7, 
                          weights=weight_trimmed_0990)

# Trust in Politics
table(data$klimaat_vertrouwen)

labels3 <- c("No trust at all", "Little Trust", "Some trust", "A lot of trust", "A great deal of trust")
plot3 <- plot_likert_prop(data = data, 
                          var = klimaat_vertrouwen_recNA, 
                          title = "Trust in Politics", 
                          labels = labels3, 
                          y_max = 0.7, 
                          weights=weight_trimmed_0990)

# External political efficacy
labels4 <- c("Not at all satisfied", "Not satisfied", "Neutral", "Satisfied", "Very satisfied")
plot4 <- plot_likert_prop(data = data, 
                          var = cijfer_zelf_1, 
                          title = "External Political Efficacy", 
                          labels = c("Not at all (0)", 1:9, "Very much (10)"),
                          y_max = 0.7, 
                          weights=weight_trimmed_0990)


plot1 + plot2 + plot3 + plot4

dev.off()




# ----------------------------------------------------
# ------ Estimate Effect of Techno-Beliefs Alone -----
# ----------------------------------------------------
# With same adjustment sets from DAG as above

df_reg2 <- data[, c("klimaat_1_bin", "klimaat_stelingen_2_3", "cijfer_zelf_1", "klimaat_vertrouwen_recNA", 
                    "politicalRight", "age_cont", "sex_rec2", "tevreden_1", 
                    "edu_clean_rec", "weight_trimmed_0990")]

# Center predictors
df_reg2[, c("cijfer_zelf_1", "klimaat_vertrouwen_recNA", 
           "politicalRight", "age_cont", "tevreden_1", 
           "edu_clean_rec")] <- apply(df_reg2[, c("cijfer_zelf_1", "klimaat_vertrouwen_recNA", 
                                                 "politicalRight", "age_cont", "tevreden_1", 
                                                 "edu_clean_rec")], 2, function(x) scale(x, center=TRUE, scale=FALSE))
# Back to data.frame
df_reg2 <- na.omit(as.data.frame(df_reg2))


# ---- Fit Regression Model -----
lm_obj_adj_mod_TechAlone <- glm(klimaat_1_bin ~ klimaat_stelingen_2_3 + cijfer_zelf_1 + klimaat_vertrouwen_recNA +
                                  politicalRight + age_cont + sex_rec2 + tevreden_1 + edu_clean_rec +
                                  # add moderation effects
                                  klimaat_stelingen_2_3*age_cont + klimaat_stelingen_2_3*sex_rec2 + klimaat_stelingen_2_3*politicalRight + klimaat_stelingen_2_3*edu_clean_rec +
                                  klimaat_stelingen_2_3*klimaat_vertrouwen_recNA + klimaat_stelingen_2_3*cijfer_zelf_1,
                                family = "binomial",
                                weights = weight_trimmed_0990,
                                data = df_reg2)


# Get ORs + CI
# Extract coefficient table
coefs <- summary(lm_obj_adj_mod_TechAlone)$coefficients
# Build OR table
or_table <- data.frame(
  term      = rownames(coefs),
  OR        = exp(coefs[, "Estimate"]),
  CI_low_95 = exp(coefs[, "Estimate"] - 1.96 * coefs[, "Std. Error"]),
  CI_high_95= exp(coefs[, "Estimate"] + 1.96 * coefs[, "Std. Error"])
)
rownames(or_table) <- NULL

or_table_rnd <- or_table
or_table_rnd[, 2:4] <- round(or_table_rnd[, 2:4], 2)
xtable(or_table_rnd)


# Look at estimates
summary(lm_obj_adj_mod_TechAlone)

# ---- Compute Average Causal Effect -----
# get the exact model frame used in the fit (same rows as coefficients)
mf <- model.frame(lm_obj_adj_mod_TechAlone)
# attach the weights that correspond to those rows
mf$w <- lm_obj_adj_mod_TechAlone$prior.weights
ate_tech_alone <- avg_comparisons(
  lm_obj_adj_mod_TechAlone,
  variables = "klimaat_stelingen_2_3",
  type = "response",
  newdata = mf,
  wts = "w"
)
ate_tech_alone

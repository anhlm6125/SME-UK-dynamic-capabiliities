
# STEP 0: LOAD REQUIRED LIBRARIES
## Install packages
install.packages(
  c(
    "haven",             # Import Stata, SPSS, and SAS data files
    "dplyr",             # Data wrangling (select, filter, mutate, etc.)
    "ggplot2",           # Creating professional visualizations
    "psych",             # Descriptive statistics like mean, sd, etc.
    "car",               # Variance Inflation Factor for multicollinearity
    "ResourceSelection", # Hosmer-Lemeshow test for model fit
    "tidyr",             # Reshape data (pivot, separate, unite)
    "skimr",             # Quick data summaries with skim()
    "patchwork",         # Combine multiple ggplot charts
    "pscl",              # Pseudo-R² for logistic regression
    "sandwich",          # Robust variance-covariance estimators
    "lmtest",            # Coefficient test with robust SE
    "boot",              # Bootstrapping
    "margins",           # Average Marginal Effects
    "forcats",           # Factor handling (reordering, etc.)
    "scales",            # Scaling functions for ggplot
    "RColorBrewer",      # Colour palettes
    "corrplot"           # Correlation matrix visualization
  ),
  dependencies = TRUE
)

## Library setup
### Basic library for discovery, cleaning and transformation
library(haven)             # Import Stata, SPSS, and SAS data files
library(dplyr)             # Data wrangling (select, filter, mutate, join, summarize)
library(tidyr)             # Reshape data (pivot, separate, unite)
library(forcats)           # Factor handling (reordering, recoding)

### Visualization
library(ggplot2)           # Creating professional visualizations
library(scales)            # Scaling functions and label helpers
library(RColorBrewer)      # Colour palettes
library(patchwork)         # Combine multiple ggplot charts
library(corrplot)          # Correlation matrix visualization

### Summaries & statistics
library(skimr)             # Quick data summaries with skim()
library(psych)             # Descriptive statistics and correlation tests

### Inference & diagnostics
library(car)               # Variance Inflation Factor (VIF) for multicollinearity
library(pscl)              # Pseudo-R² for logistic regression
library(ResourceSelection) # Hosmer–Lemeshow test for model fit
library(sandwich)          # Robust variance–covariance estimators
library(lmtest)            # Coefficient tests with robust SEs
library(boot)              # Bootstrapping and bootstrap confidence intervals
library(margins)           # Average Marginal Effects (AMEs)



# STEP 1: LOAD AND INSPECT THE DATASET
## Set the working directory to the folder containing the dataset
setwd("~/Documents/Dissertation") 
sme_employers <- read_dta("UKDA-7814-stata11/stata11/sbs_2014_sme_employers_only.dta")

## Initial structure and summary of the dataset
summary(sme_employers)
describe(sme_employers)



# STEP 2: DATA CLEANING & TRANSFORMATION
## 2.1 Tranform outcome variables 
sme_outcome_vars <- sme_employers %>% 
  mutate(
    ### Market-exploration capability (recode into binary)
    mkt_explr = case_when(
      Q53A_4 %in% c(6, 7)       ~ NA_integer_,  # Remove NA
      Q53A_4 %in% c(4, 5)       ~ 1L,      # Strong, Very strong = 1
      Q53A_4 %in% c(1, 2, 3)    ~ 0L),            # Very poor, Poor, Average = 0
    
    
    ### Product innovation  (recode into binary)
    product_innv = case_when(
      INV1A == 1 ~ 1L,       # Yes  = 1
      INV1A == 2 ~ 0L,       # No   = 0
      TRUE       ~ NA_integer_),   # Remove Don’t know / Unwilling (3,4)
    
    ### Process innovation (recode into binary)
    process_innv = case_when(
      INV2A == 1 ~ 1L,       # Yes  = 1
      INV2A == 2 ~ 0L,       # No   = 0
      TRUE       ~ NA_integer_    # Remove Don’t know (3)
    ) 
  ) %>% 
  # Keep the necessary variables
  select(
    BMG_ID,
    mkt_explr,
    product_innv,
    process_innv
  ) 

## 2.2 Transform drivers and obstacles groups of variables into factor
  ### Transform from scale 0-4 to 1-5 by adding 1  (formative indices)

sme_drv_obs <- sme_employers %>%
  mutate(
    Q95_rec = case_when(
      Q95 == 1 ~ 1L,          # Yes = 1
      Q95 == 2 ~ 0L,          # No = 0
      TRUE     ~ NA_integer_  # “Don't know” = NA
    )
  ) %>%
  mutate(
    gov_support           = K0G + K0A + K0D + K0H + 1, 
    business_network      = K20A + K20B + K20C + Q95 + 1, 
    fin_econ_constraint   = G1L + OBS2CA + OBS2CB + OBS2CC + 1, 
    human_cap_constraints = OBS2CE + OBS2CI + OBS2CJ + OBS2CK + 1
  ) %>%
  select(
    BMG_ID,
    gov_support,
    business_network,
    fin_econ_constraint,
    human_cap_constraints
  )

## 2.3 Recode control variables
sme_control_var <- sme_employers %>%         
  ### Remove non available values
  filter(
    !FAM  %in% 3,      # Remove “Unwilling to answer”
    !AGE  %in% 10,     # Remove “Don't know”  
    ) %>%                 
  ### Recode and rename variables
  mutate(
    # Control group
    family_owned         = if_else(FAM  == 1, 1L, 0L),   #Convert value 1 = 1, value 2 = 0

    # Tranform sector 
    is_goods     = factor(
      if_else(A4SIC_N %in% c(2,4), 1L, 0L),
      levels = c(0,1),
      labels = c("No", "Yes")
    ),
    is_services  = factor(
      if_else(!A4SIC_N %in% c(2,4), 1L, 0L),
      levels = c(0,1),
      labels = c("No", "Yes")
    ),
    
    # Age trading, transform into log
    age_trading_1 = case_when(
      AGE == 1 ~ 0.5,
      AGE == 2 ~ 1,
      AGE == 3 ~ 2,
      AGE == 4 ~ 3,
      AGE == 5 ~ 4,
      AGE == 6 ~ 5,
      AGE == 7 ~ 8,
      AGE == 8 ~ 15.5,
      AGE == 9 ~ 25
    ),
    age_trading = log(age_trading_1),
    
    # Legal status 
    legal_type_factor = factor(
      LEGAL,
      levels = 1:14,
      labels = c(
        "Sole proprietorship",
        "Private limited (LTD)",
        "Public Ltd (PLC)",
        "Partnership",
        "Limited liability partnership",
        "Private guarantee company",
        "CIC",
        "Friendly Society",
        "Co-operative",
        "Industrial & Provident",
        "Private Unlimited",
        "Foreign Company",
        "Trust",
        "Unincorporated assoc."
      )
    ),
    legal_type = as.integer(LEGAL)
  ) %>%
  select(
    BMG_ID,
    family_owned,
    age_trading,
    legal_type,
    is_goods, 
    is_services
  )
    

## 2.4 Clean and tranform other control variables
sme_demogr <- sme_employers %>% 
  mutate(
    ## 1. SMEs Turnover group
    turnover_grp = case_when(
      Q148SUM %in% 1:2      ~ 1L,    # Micro
      Q148SUM %in% 3:5      ~ 2L,    # Small
      Q148SUM %in% 6:9      ~ 3L,    # Medium
      Q148SUM %in% 10:11    ~ 4L,    # Large
      Q148SUM == 12         ~ 5L,    # Macro
      TRUE                  ~ NA_integer_
    ),
    
    ## 2. Positions of respondent in the firm
    position = factor(
      case_when(
        R2B %in% c(1, 2) ~ "Owner or Director",
        R2B == 3         ~ "Senior Manager",
        R2B == 95        ~ "Other",
        TRUE             ~ NA_character_
      ),
      levels = c("Owner or Director", "Senior Manager", "Other")
    ),
    
    respondent_position = as.integer(position)  # 1–3
  ) %>%
  
  ### Keep demographic variables into sme_demogr
  select(BMG_ID, turnover_grp, respondent_position)  

## 2.5 Join tables to create final dataset
### Distinctive ID variable for each employer: BMG_ID
sme_research <- sme_outcome_vars %>%
  left_join(sme_drv_obs,     by = "BMG_ID") %>%
  left_join(sme_control_var, by = "BMG_ID") %>%
  left_join(sme_demogr,      by = "BMG_ID") %>%
  drop_na(
    # outcome variables
    mkt_explr, product_innv, process_innv,
    # drivers and obstacles
    gov_support, business_network, fin_econ_constraint, human_cap_constraints,
    # other controls and demographic 
    age_trading, legal_type,
    family_owned, turnover_grp, respondent_position,
    is_services
  )



# STEP 3: DESCRIPTIVE STATISTICS
describe(sme_research)
dim(sme_research)
anyNA(sme_research)
skim(sme_research)



# STEP 4: DATA EXPLORATION
## 4.1 Theme and label Setup

theme_dc <- theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "plain"),
    legend.position = "bottom"
  )

var_labs <- c(
  gov_support           = "Government Support (1–5)",
  business_network      = "Business Networking (1–5)",
  fin_econ_constraint   = "Financial and Economic Pressures (1–5)",
  human_cap_constraints = "Human-Capital Constraints (1–5)"
)

out_labs <- c(
  mkt_explr     = "Market Exploration",
  product_innv  = "Product Innovation",
  process_innv  = "Process Innovation"
)

as_score_factor <- function(x) factor(x, levels = 1:5, labels = paste0(1:5))


# 4.2 Setup Pallete for explanatory variables 
var_levels  <- c("gov_support","business_network","fin_econ_constraint","human_cap_constraints")
var_colors  <- setNames(RColorBrewer::brewer.pal(length(var_levels), "Set3"), var_levels)



# 4.3 Respondent-level covariates
### a. Turnover group of SMEs
turn_levels <- c("Micro","Small","Medium","Large","Macro")
blue_pal    <- brewer.pal(5, "Blues")

ggplot(sme_research, aes(x = factor(turnover_grp), fill = factor(turnover_grp))) +
  geom_bar(color = "white") +
  scale_x_discrete(
    breaks = as.character(1:5),
    labels = turn_levels
  ) +
  scale_fill_manual(
    values = blue_pal,
    labels = turn_levels
  ) +
  labs(
    x     = "Turnover Group",
    y     = "Count of Enterprises",
    fill  = "Turnover Group",
    title = "Distribution of SMEs by Turnover"
  ) +
  theme_minimal()


### b. Position in firm
sme_research <- sme_research %>%
  mutate(
    position = factor(
      respondent_position,
      levels = 1:3,
      labels = c("Owner or Director", "Senior Manager", "Other")
    )
  )
grey_pal <- gray.colors(5, start = 0.6, end = 0.1)
ggplot(sme_research, aes(x = position, fill = position)) +
  geom_bar(color = "white") +
  scale_fill_manual(values = grey_pal[1:3], name = "Position") +
  labs(
    x = "Position in Firm",
    y = "Count of Respondents",
    title = "Distribution of Respondents by Position"
  ) +
  theme_minimal() +
  theme(legend.position = "right")



## 4.4 Explanatory variables distribution
    # a. Distribution of Perceived Drivers and Obstacles Scores among SMEs
drv_obs <- sme_research %>%
  dplyr::select(gov_support, business_network, fin_econ_constraint, human_cap_constraints) %>%
  tidyr::pivot_longer(everything(), names_to = "variable", values_to = "score") %>%
  dplyr::mutate(variable = factor(variable, levels = var_levels))

ggplot(drv_obs, aes(x = score)) +
  geom_histogram(binwidth = 1, color = "white", aes(fill = variable)) +
  facet_wrap(
    ~ variable,
    scales   = "free_x",
    labeller = as_labeller(var_labs)   
  ) +
  scale_fill_manual(values = var_colors, guide = "none") +
  labs(
    x = "Score (1–5)",
    y = "Count",
    title = "Distribution of Drivers & Obstacles Scores"
  ) +
  theme_dc +
  theme(legend.position = "none")


    # b. Proportion of SMEs engaging in 3 dynamic capabilities across explanatory constructs

# Proportion outcome = 1 by scale score (1–5)
prop_by_score <- function(df, outcome, xvar) {
  outcome <- rlang::ensym(outcome); xvar <- rlang::ensym(xvar)
  df %>%
    dplyr::mutate(score = as_score_factor(!!xvar)) %>%
    dplyr::group_by(score) %>%
    dplyr::summarise(prop_yes = mean(!!outcome == 1, na.rm = TRUE),
                     n = dplyr::n(), .groups = "drop")
}

# Plot a chart of proportion for 1 outcome ~ 1 explanatory 
plot_prop <- function(df, outcome, xvar) {
  olab <- out_labs[[as.character(substitute(outcome))]]
  xlab <- var_labs[[as.character(substitute(xvar))]]
  
  # Set explanatory variable for distinct colour
  xvar_chr <- as.character(substitute(xvar))
  fill_col <- if (xvar_chr %in% names(var_colors)) var_colors[[xvar_chr]] else "grey40"
  
  dat  <- prop_by_score(df, {{outcome}}, {{xvar}})
  ggplot(dat, aes(x = score, y = prop_yes)) +
    geom_col(fill = fill_col, color = "white") +
    geom_text(aes(label = scales::percent(prop_yes, accuracy = 1)),
              vjust = -0.2, size = 3.4) +
    scale_y_continuous(labels = scales::percent_format(), limits = c(0, 1)) +
    labs(x = xlab, y = paste0("Proportion of '", olab, "' = Yes"),
         title = paste(olab, "by", xlab)) +
    theme_dc
}


# Market Exploration x 4 explanatory 
p_me_gov  <- plot_prop(sme_research, mkt_explr,  gov_support)
p_me_net  <- plot_prop(sme_research, mkt_explr,  business_network)
p_me_fin  <- plot_prop(sme_research, mkt_explr,  fin_econ_constraint)
p_me_hc   <- plot_prop(sme_research, mkt_explr,  human_cap_constraints)
(p_me_gov | p_me_net) / (p_me_fin | p_me_hc)

# Product Innovation x 4 explanatory 
p_prd_gov <- plot_prop(sme_research, product_innv, gov_support)
p_prd_net <- plot_prop(sme_research, product_innv, business_network)
p_prd_fin <- plot_prop(sme_research, product_innv, fin_econ_constraint)
p_prd_hc  <- plot_prop(sme_research, product_innv, human_cap_constraints)
(p_prd_gov | p_prd_net) / (p_prd_fin | p_prd_hc)

# Process Innovation x 4 explanatory 
p_proc_gov <- plot_prop(sme_research, process_innv, gov_support)
p_proc_net <- plot_prop(sme_research, process_innv, business_network)
p_proc_fin <- plot_prop(sme_research, process_innv, fin_econ_constraint)
p_proc_hc  <- plot_prop(sme_research, process_innv, human_cap_constraints)
(p_proc_gov | p_proc_net) / (p_proc_fin | p_proc_hc)




# STEP 5: LOGISTIC REGRESSION 
set.seed(123)

### 5.0 Pearson Correlation matrix 
# Correlation matrix 
eda_df <- sme_research %>%                    
  mutate(position_num = as.integer(respondent_position)) # 1, 2, 3

numeric_vars <- c(
  "gov_support",
  "business_network",
  "fin_econ_constraint",
  "human_cap_constraints",
  "legal_type",
  "age_trading",
  "family_owned",
  "position_num"
)

label <- c(
  "Government support",
  "Business networking",
  "Financial constraints",
  "Human-capital constraints",
  "Legal type",
  "Age trading",
  "Family owned",
  "Respondent position"
)

eda_df <- sme_research %>%
  mutate(position_num = as.integer(respondent_position))

cor_mat <- eda_df %>%
  dplyr::select(dplyr::all_of(numeric_vars)) %>%
  cor(use = "pairwise.complete.obs")

rownames(cor_mat) <- label
colnames(cor_mat) <- label

# Corrplot 
corrplot::corrplot(
  cor_mat,
  method = "color",
  tl.col = "black",
  tl.cex = 0.85,
  tl.srt = 45
)

psych::corr.test(
  eda_df[numeric_vars],
  use = "pairwise",
  method = "pearson",
  adjust = "none"
)

# Pearson correlation test
res <- corr.test(
  eda_df[numeric_vars],
  use    = "pairwise",
  method = "pearson",
  adjust = "none"
)
print(res, short = FALSE, digits = 2)

## 5.1 MODEL 1 - Market exploration
## 5.1b VIF pre-check with intercept
mkt_explr_model <- glm(mkt_explr ~ gov_support + business_network + fin_econ_constraint +
                    human_cap_constraints + family_owned + turnover_grp +
                    legal_type + age_trading + respondent_position + is_services,
                  data = sme_research, family = binomial)
vif(mkt_explr_model)

## 5.1c Fit the logistic regression model
mkt_explr_logit <- glm(
  mkt_explr ~ gov_support + business_network + fin_econ_constraint +
    human_cap_constraints + family_owned + turnover_grp +
    legal_type + age_trading + respondent_position + 
    0 + is_services,
  data   = sme_research,
  family = binomial(link = "logit")
)

## 5.1d Basic model output
summary(mkt_explr_logit)

## 5.1e Odds ratios & 95% CIs
exp(coef(mkt_explr_logit))
exp(confint(mkt_explr_logit))

## 5.1f Pseudo-R² measures
pR2(mkt_explr_logit)

## 5.1g Goodness-of-fit tests
### Hosmer–Lemeshow
hoslem.test(sme_research$mkt_explr, fitted(mkt_explr_logit), g = 10)

### Pearson Chi-square
pearson_chi2 <- sum(residuals(mkt_explr_logit, type = "pearson")^2)
df           <- df.residual(mkt_explr_logit)
p_val        <- 1 - pchisq(pearson_chi2, df)
cat("Pearson chi-square =", pearson_chi2,
    " df =", df,
    " p-value =", p_val, "\n")

## 5.1h Robust (HC1) standard errors
robust_se <- coeftest(
  mkt_explr_logit,
  vcov. = vcovHC(mkt_explr_logit, type = "HC1")
)
print(robust_se)


## 5.1i Average Marginal Effects (AME)
ame_res <- margins(mkt_explr_logit)
print(summary(ame_res))




# 5.2 MODEL 2 - Product Innovation
set.seed(123)

## 5.2a VIF pre-check with intercept
temp_prod_model <- glm(product_innv ~ gov_support + business_network +
                         fin_econ_constraint + human_cap_constraints +
                         family_owned + turnover_grp + legal_type +
                         age_trading + respondent_position + is_services,
                       data = sme_research, family = binomial)
vif(temp_prod_model)

## 5.2b Fit the logistic regression model
product_innv_logit <- glm(
  product_innv ~ gov_support + business_network + fin_econ_constraint +
    human_cap_constraints + family_owned + turnover_grp +
    legal_type + age_trading + respondent_position +
    0 + is_services,
  data   = sme_research,
  family = binomial(link = "logit")
)

## 5.2c Basic model output
summary(product_innv_logit)

## 5.2d Odds ratios & 95% CIs
exp(coef(product_innv_logit))
exp(confint(product_innv_logit))

## 5.2e Pseudo-R² measures
pR2(product_innv_logit)

##  5.2f Goodness-of-fit tests
### Hosmer–Lemeshow
hoslem.test(sme_research$product_innv, fitted(product_innv_logit), g = 10)

### Pearson Chi-square
pearson_chi2 <- sum(residuals(product_innv_logit, type = "pearson")^2)
df           <- df.residual(product_innv_logit)
p_val        <- 1 - pchisq(pearson_chi2, df)
cat("Pearson chi-square =", pearson_chi2,
    " df =", df,
    " p-value =", p_val, "\n")

## 5.2g Robust (HC1) standard errors
robust_se_prod <- coeftest(
  product_innv_logit,
  vcov. = vcovHC(product_innv_logit, type = "HC1")
)
print(robust_se_prod)

# 5.2h Average Marginal Effects (AME)
ame_prod <- margins(product_innv_logit)
print(summary(ame_prod))





# 5.3 MODEL 3 - PROCESS INNOVATION
set.seed(123)

## 5.3a VIF pre-check with intercept
temp_proc_model <- glm(process_innv ~ gov_support + business_network +
                         fin_econ_constraint + human_cap_constraints +
                         family_owned + turnover_grp + legal_type +
                         age_trading + respondent_position + is_services,
                       data = sme_research, family = binomial)
vif(temp_proc_model)
summary(temp_proc_model)

## 5.3b Fit the logistic regression model
prces_innv_logit <- glm(
  process_innv ~ gov_support + business_network + fin_econ_constraint +
    human_cap_constraints + family_owned + turnover_grp +
    legal_type + age_trading + respondent_position +
    0 + is_services,
  data   = sme_research,
  family = binomial(link = "logit")
)
summary(prces_innv_logit)

## 5.3c Odds ratios & 95% CIs
exp(coef(prces_innv_logit))
exp(confint(prces_innv_logit))

## 5.3d Pseudo-R² measures
pR2(prces_innv_logit)

## 5.3e Goodness-of-fit tests
### Hosmer–Lemeshow 
hoslem.test(sme_research$process_innv, fitted(prces_innv_logit), g = 10)

### Pearson chi-square
pearson_chi2 <- sum(residuals(prces_innv_logit, type = "pearson")^2)
df           <- df.residual(prces_innv_logit)
p_val        <- 1 - pchisq(pearson_chi2, df)
cat("Pearson chi-square =", pearson_chi2,
    " df =", df,
    " p-value =", p_val, "\n")

## 5.3f Robust (HC1) standard errors
robust_se_proc <- coeftest(
  prces_innv_logit,
  vcov. = vcovHC(prces_innv_logit, type = "HC1")
)
print(robust_se_proc)


# 5.3g Average Marginal Effects (AME)
ame_proc <- margins(prces_innv_logit)
print(summary(ame_proc))


# 5.4 Avarage Marginal Effects 
## 5.4a Plot AMEs
    # Reuse theme_dc from section 4.1 and map label
label_map <- c(
  gov_support           = "Government Support",
  business_network      = "Business Networking",
  fin_econ_constraint   = "Financial and Economic Pressures",
  human_cap_constraints = "Human-Capital Constraints",
  family_owned          = "Family-owned",
  turnover_grp          = "Turnover (5-level)",
  legal_type            = "Legal Type",
  age_trading           = "Age (log years)",
  respondent_position   = "Respondent Position",
  is_services           = "Services"
)

plot_ame <- function(model, title_txt = "Average Marginal Effects") {
  ame_raw <- as.data.frame(summary(margins(model)))
  
  # The variable-name column might be "factor" or "variable"
  var_col <- if ("factor" %in% names(ame_raw)) "factor" else "variable"
  names(ame_raw)[names(ame_raw) == var_col] <- "variable"
  
  # The standard-error column may be named "SE", "Std. Error", or "Std.Error"
  se_col <- intersect(c("SE","Std. Error","Std.Error"), names(ame_raw))
  stopifnot(length(se_col) == 1)
  names(ame_raw)[names(ame_raw) == se_col] <- "SE"
  
  # Collapse dummy/level variables (e.g., is_servicesYes) to their base name to map labels
  base_var <- sub("(Yes|No)$", "", ame_raw$variable)
  
  naming_label_map <- ifelse(base_var %in% names(label_map),
                     unname(label_map[base_var]),
                     ame_raw$variable)
  
  ame_tbl <- ame_raw %>%
    mutate(label = naming_label_map)
  
  # Desired ordering for the familiar group
  desired_order <- c("gov_support","business_network","fin_econ_constraint","human_cap_constraints",
                     "family_owned","turnover_grp","legal_type","age_trading","respondent_position","is_services")
  # Keep only variables that are actually present
  present_base <- desired_order[desired_order %in% base_var]
  # Labels of the “familiar” group
  known_labels <- ifelse(present_base %in% names(label_map),
                         unname(label_map[present_base]),
                         present_base)
  # Append any remaining labels in their current order to avoid missing levels
  remaining_labels <- setdiff(unique(ame_tbl$label), known_labels)
  axis_levels <- rev(c(known_labels, remaining_labels))
  
  ggplot(ame_tbl, aes(x = factor(label, levels = axis_levels), y = AME)) +
    geom_point(size = 2) +
    geom_errorbar(aes(ymin = AME - 1.96*SE,
                      ymax = AME + 1.96*SE), width = 0.2) +
    coord_flip() +
    labs(x = NULL, y = "Average Marginal Effect (pp)",
         title = title_txt) +
    theme_dc
}

plot_ame(mkt_explr_logit, "Market Exploration – AME")
plot_ame(product_innv_logit, "Product Innovation – AME")
plot_ame(prces_innv_logit, "Process Innovation – AME")



# 5.4b Bootstrap percentile 95% CIs for AMEs (R = 1000) 

## Declare continuous & binary variables according to the model 
vars_cont <- c("gov_support","business_network","fin_econ_constraint","human_cap_constraints",
               "turnover_grp","legal_type","age_trading","respondent_position")
vars_bin  <- c("family_owned")

## AME for fixed-length output 
compute_ame_fixed <- function(fit, terms, bin_terms) {
  X   <- model.matrix(fit)
  b   <- coef(fit)
  eta <- as.numeric(X %*% b)
  p   <- plogis(eta)
  
  out <- setNames(rep(NA_real_, length(terms)), terms)
  
  cont_terms <- setdiff(terms, bin_terms)
  cont_terms <- cont_terms[cont_terms %in% colnames(X) & cont_terms %in% names(b)]
  for (v in cont_terms) out[v] <- mean(b[v] * p * (1 - p))
  
  bin_terms_ok <- bin_terms[bin_terms %in% colnames(X) & bin_terms %in% names(b)]
  for (v in bin_terms_ok) {
    eta_noj <- eta - X[, v] * b[v]
    p0 <- plogis(eta_noj)
    p1 <- plogis(eta_noj + b[v])
    out[v] <- mean(p1 - p0)
  }
  out
}

## Bootstrap wrapper for AMEs (fixed output)
boot_ame_fixed <- function(formula, data, terms, bin_terms, R = 1000, ncpus = 1) {
  stat_fun <- function(d, idx) {
    dd  <- d[idx, , drop = FALSE]
    fit <- glm(formula, data = dd, family = binomial())
    compute_ame_fixed(fit, terms, bin_terms)
  }
  if (.Platform$OS.type != "windows" && ncpus > 1) {
    boot(data, stat_fun, R = R, parallel = "multicore", ncpus = ncpus)
  } else {
    boot(data, stat_fun, R = R)
  }
}

## “Services: Yes” AME under cell-means (switch Yes <-> No for each observation)
compute_ame_services_cellmeans <- function(fit){
  X <- model.matrix(fit); b <- coef(fit)
  stopifnot(all(c("is_servicesYes","is_servicesNo") %in% colnames(X)))
  by <- b["is_servicesYes"]; bn <- b["is_servicesNo"]
  eta <- as.numeric(X %*% b)
  
  eta_sw <- eta
  idx_yes <- X[, "is_servicesYes"] == 1
  idx_no  <- X[, "is_servicesNo"]  == 1
  eta_sw[idx_yes] <- eta[idx_yes] - by + bn   # switch Yes->No
  eta_sw[idx_no]  <- eta[idx_no]  - bn + by   # switch No->Yes
  
  mean(plogis(eta_sw) - plogis(eta))          # probability units
}

boot_services_cellmeans <- function(formula, data, R = 1000, ncpus = 1){
  stat_fun <- function(d, idx){
    fit <- glm(formula, data = d[idx, , drop = FALSE], family = binomial())
    compute_ame_services_cellmeans(fit)
  }
  if (.Platform$OS.type != "windows" && ncpus > 1) {
    boot(data, stat_fun, R = R, parallel = "multicore", ncpus = ncpus)
  } else {
    boot(data, stat_fun, R = R)
  }
}

## Forms & terms (from full-sample models)
form_me   <- formula(mkt_explr_logit)
form_prd  <- formula(product_innv_logit)
form_proc <- formula(prces_innv_logit)

terms_me   <- intersect(c(vars_cont, vars_bin), colnames(model.matrix(mkt_explr_logit)))
terms_prd  <- intersect(c(vars_cont, vars_bin), colnames(model.matrix(product_innv_logit)))
terms_proc <- intersect(c(vars_cont, vars_bin), colnames(model.matrix(prces_innv_logit)))

## Run bootstrap (R=1000) for AMEs 
set.seed(123)
b_me   <- boot_ame_fixed(form_me,   sme_research, terms_me,   vars_bin, R = 1000, ncpus = max(1, parallel::detectCores()-1))
b_prd  <- boot_ame_fixed(form_prd,  sme_research, terms_prd,  vars_bin, R = 1000, ncpus = max(1, parallel::detectCores()-1))
b_proc <- boot_ame_fixed(form_proc, sme_research, terms_proc, vars_bin, R = 1000, ncpus = max(1, parallel::detectCores()-1))

b_srv_me   <- boot_services_cellmeans(form_me,   sme_research, R = 1000, ncpus = max(1, parallel::detectCores()-1))
b_srv_prd  <- boot_services_cellmeans(form_prd,  sme_research, R = 1000, ncpus = max(1, parallel::detectCores()-1))
b_srv_proc <- boot_services_cellmeans(form_proc, sme_research, R = 1000, ncpus = max(1, parallel::detectCores()-1))

## Point AMEs and Services switch
point_me   <- compute_ame_fixed(mkt_explr_logit,    terms_me,   vars_bin)
point_prd  <- compute_ame_fixed(product_innv_logit, terms_prd,  vars_bin)
point_proc <- compute_ame_fixed(prces_innv_logit,   terms_proc, vars_bin)

ame_srv_me   <- compute_ame_services_cellmeans(mkt_explr_logit)
ame_srv_prd  <- compute_ame_services_cellmeans(product_innv_logit)
ame_srv_proc <- compute_ame_services_cellmeans(prces_innv_logit)

## Percentile 95% CI 
boot_ci_tbl <- function(bobj, terms) {
  if (is.null(colnames(bobj$t))) colnames(bobj$t) <- terms
  cis <- lapply(seq_along(terms), function(j) {
    z <- try(boot.ci(bobj, type = "perc", index = j)$percent[4:5], silent = TRUE)
    if (inherits(z, "try-error") || is.null(z)) c(NA, NA) else z
  })
  cis <- do.call(rbind, cis)
  data.frame(term = terms, L95 = cis[,1], U95 = cis[,2], row.names = NULL)
}

ci_me   <- boot_ci_tbl(b_me,   terms_me)
ci_prd  <- boot_ci_tbl(b_prd,  terms_prd)
ci_proc <- boot_ci_tbl(b_proc, terms_proc)

## Merge point AME + CI
res_me   <- merge(data.frame(term = terms_me,   AME = as.numeric(point_me[terms_me])),   ci_me,   by = "term", all.x = TRUE)
res_prd  <- merge(data.frame(term = terms_prd,  AME = as.numeric(point_prd[terms_prd])), ci_prd,  by = "term", all.x = TRUE)
res_proc <- merge(data.frame(term = terms_proc, AME = as.numeric(point_proc[terms_proc])),ci_proc, by = "term", all.x = TRUE)

## “Services: Yes” (cell-means switch) rows
ci_srv_me   <- boot.ci(b_srv_me,   type = "perc")$percent[4:5]
ci_srv_prd  <- boot.ci(b_srv_prd,  type = "perc")$percent[4:5]
ci_srv_proc <- boot.ci(b_srv_proc, type = "perc")$percent[4:5]

srv_me_row   <- data.frame(term = "Services: Yes", AME = ame_srv_me,   L95 = ci_srv_me[1],   U95 = ci_srv_me[2])
srv_prd_row  <- data.frame(term = "Services: Yes", AME = ame_srv_prd,  L95 = ci_srv_prd[1],  U95 = ci_srv_prd[2])
srv_proc_row <- data.frame(term = "Services: Yes", AME = ame_srv_proc, L95 = ci_srv_proc[1], U95 = ci_srv_proc[2])

res_me   <- rbind(res_me,   srv_me_row)
res_prd  <- rbind(res_prd,  srv_prd_row)
res_proc <- rbind(res_proc, srv_proc_row)

## Convert to percentage points 
res_me$AME   <- 100*res_me$AME;   res_me$L95   <- 100*res_me$L95;   res_me$U95   <- 100*res_me$U95
res_prd$AME  <- 100*res_prd$AME;  res_prd$L95  <- 100*res_prd$L95;  res_prd$U95  <- 100*res_prd$U95
res_proc$AME <- 100*res_proc$AME; res_proc$L95 <- 100*res_proc$L95; res_proc$U95 <- 100*res_proc$U95

desired_order <- c("age_trading","business_network","family_owned","fin_econ_constraint",
                   "gov_support","human_cap_constraints","Services: Yes",
                   "legal_type","respondent_position","turnover_grp")

reorder_df <- function(df, ord) {
  df$term <- factor(df$term, levels = ord)
  df <- df[order(df$term), ]
  rownames(df) <- NULL
  df
}

res_me   <- reorder_df(res_me,   desired_order)
res_prd  <- reorder_df(res_prd,  desired_order)
res_proc <- reorder_df(res_proc, desired_order)

## Round for display
round_df <- function(df, k = 3) {
  transform(df, AME = round(AME, k), L95 = round(L95, k), U95 = round(U95, k))
}
res_me   <- round_df(res_me, 3)
res_prd  <- round_df(res_prd, 3)
res_proc <- round_df(res_proc, 3)

print(res_me); print(res_prd); print(res_proc)


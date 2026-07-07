# ==============================================================================
# PRESENT SHOCKS, FUTURE DEFICITS: MULTILEVEL ANALYSIS OF SOMALI YOUTH
# Full R Analysis Script (Final Version for Submission)
# File Name: Analysis_Code.R
# ==============================================================================

# ---------------------------------------------------------
# 0. SETUP AND PACKAGE INSTALLATION
# ---------------------------------------------------------
# Auto-install and load required packages safely
packages <- c("haven", "tidyverse", "survey", "srvyr", "lme4", "broom.mixed", "gtsummary", "sjPlot", "ggeffects", "writexl")

for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, repos = "http://cran.rstudio.com/")
  }
}

suppressPackageStartupMessages({
  library(haven)
  library(tidyverse)
  library(survey)
  library(srvyr)
  library(lme4)          
  library(broom.mixed)   
  library(gtsummary)     
  library(sjPlot)
  library(ggeffects)
  library(writexl)       # For Excel export
})

# Apply a compact, academic theme to the gtsummary tables
theme_gtsummary_compact()

# ---------------------------------------------------------
# 1. LOAD AND CLEAN DATA
# ---------------------------------------------------------
# Note for reviewers: Data should be placed in the same working directory as this script.
# Local paths have been removed for blind peer review.
df <- read_dta("sihbs.dta")

# Clean data and create analytical variables
df_clean <- df %>%
  # EXPLICIT RESTRICTION: Inclusively filter for school-aged youth (6 to 18 years)
  filter(qsn1_05 >= 6 & qsn1_05 <= 18) %>%
  mutate(
    # DEPENDENT VARIABLE: Current School Enrollment
    in_school = case_when(
      qsn2_08 == 1 ~ 1,                # Yes, currently in school
      qsn2_08 == 2 ~ 0,                # No, dropped out
      qsn2_08 == 0 ~ 0,                # No, dropped out (alternate coding)
      qsn2_05 == 2 ~ 0,                # No, NEVER went to school
      qsn2_05 == 0 ~ 0,                # No, NEVER went to school (alternate coding)
      TRUE ~ NA_real_                  # Anything else is missing
    ),
    
    # Factor version for descriptive tables
    in_school_fct = factor(in_school, levels = c(0, 1), labels = c("Not Enrolled", "Enrolled")),
    
    # INDEPENDENT VARIABLES: FIES Food Insecurity & Displacement
    worried_food = factor(ifelse(foodsec7_02 == 1, "Yes", "No"), levels = c("No", "Yes")),
    skipped_meal = factor(ifelse(foodsec7_05 == 1, "Yes", "No"), levels = c("No", "Yes")),
    idp_status = factor(ifelse(hh1_18 == 1, "IDP", "Non-IDP"), levels = c("Non-IDP", "IDP")),
    
    # COVARIATES
    age = as.numeric(qsn1_05),
    sex = as_factor(qsn1_03),
    ea_type = as_factor(ea_type_n),
    has_electricity = factor(ifelse(hh_electricity == 1, "Yes", "No"), levels = c("No", "Yes")),
    hh_size = as.numeric(hhsize),
    
    # Random Effect Identifiers (Levels 2 and 3)
    household_id = as.character(hid),
    region_id = as.character(region_n)
  ) %>%
  # KEEP ONLY THE VARIABLES USED IN THE ANALYSIS + SURVEY WEIGHTS
  select(
    in_school, in_school_fct, worried_food, skipped_meal, idp_status, 
    age, sex, ea_type, has_electricity, hh_size, 
    household_id, region_id, wgt_pop
  ) %>%
  # Drop missing values across all analytical variables to ensure complete cases
  drop_na()


# ---------------------------------------------------------
# 1.5 EXPORT CLEANED DATA TO EXCEL
# ---------------------------------------------------------
# Create a folder named "cleaned_data" in your working directory if it doesn't exist
if(!dir.exists("cleaned_data")) {
  dir.create("cleaned_data")
}

# Save the exact cleaned analytical dataframe as an Excel file
write_xlsx(df_clean, "cleaned_data/sihbs_analytical_data.xlsx")
message("SUCCESS: The exact analyzed data (only analysis variables) has been saved to the 'cleaned_data' folder as 'sihbs_analytical_data.xlsx'")


# ---------------------------------------------------------
# 2. DESCRIPTIVE STATISTICS (TABLE 1)
# ---------------------------------------------------------
# Set up Survey Design for Table 1
sihbs_design <- df_clean %>%
  as_survey_design(
    ids = household_id,          
    strata = region_id,  
    weights = wgt_pop,  
    nest = TRUE         
  )

# Create Descriptive Statistics Table
table_desc <- sihbs_design %>%
  tbl_svysummary(
    by = idp_status,
    include = c(in_school_fct, worried_food, skipped_meal, sex, age, 
                ea_type, has_electricity, hh_size),
    label = list(
      in_school_fct ~ "School Enrollment Status",
      worried_food ~ "Worried About Food (7 Days)",
      skipped_meal ~ "Skipped a Meal (7 Days)",
      age ~ "Age (Years)",
      sex ~ "Sex",
      ea_type ~ "Enumeration Area Type",
      has_electricity ~ "Household has Electricity",
      hh_size ~ "Household Size"
    ),
    # Keep proportions weighted, but force counts to be unweighted
    statistic = list(all_continuous() ~ "{mean} ({sd})",
                     all_categorical() ~ "{n_unweighted} ({p}%)"),
    missing = "no"
  ) %>%
  add_overall() %>%
  add_p() %>%
  # Force headers to display the UNWEIGHTED N
  modify_header(all_stat_cols() ~ "**{level}**\n(Unweighted N = {n_unweighted})") %>%
  modify_caption("**Table 1**  \n*Descriptive Statistics of School-Aged Youth by Displacement Status (Weighted Proportions, Unweighted N)*")

# Print Table 1 to viewer
table_desc


# ---------------------------------------------------------
# 3. RUN MULTILEVEL MIXED-EFFECTS REGRESSION MODELS
# ---------------------------------------------------------
# Note: nAGQ = 0 is used for rapid convergence on large hierarchical datasets

# Model 1: Main Effects
m1 <- glmer(in_school ~ worried_food + skipped_meal + idp_status + 
              age + sex + ea_type + has_electricity + hh_size + 
              (1 | region_id) + (1 | household_id), 
            data = df_clean, family = binomial, nAGQ = 0)

# Model 2: Interactions (Testing the IDP penalty compounding hypothesis)
m2 <- glmer(in_school ~ worried_food * idp_status + skipped_meal * idp_status + 
              age + sex + ea_type + has_electricity + hh_size + 
              (1 | region_id) + (1 | household_id), 
            data = df_clean, family = binomial, nAGQ = 0)


# ---------------------------------------------------------
# 4. REGRESSION RESULTS (TABLE 2)
# ---------------------------------------------------------
# Create customized labels for the regression tables
custom_labels <- list(
  worried_food ~ "Worried about Food (Yes)",
  skipped_meal ~ "Skipped a Meal (Yes)",
  idp_status ~ "IDP Status (IDP)",
  age ~ "Age (Years)",
  sex ~ "Sex",
  ea_type ~ "Enumeration Area Type",
  has_electricity ~ "Household has Electricity (Yes)",
  hh_size ~ "Household Size"
)

# Merge the tables into an APA format
table_reg <- tbl_merge(
  tbls = list(
    tbl_regression(m1, exponentiate = TRUE, label = custom_labels) %>%
      modify_header(estimate ~ "**aOR**"), 
    
    tbl_regression(m2, exponentiate = TRUE, label = custom_labels) %>%
      modify_header(estimate ~ "**aOR**")  
  ),
  tab_spanner = c("**Model 1: Main Effects**", "**Model 2: Interactions**")
) %>%
  modify_caption("**Table 2**  \n*Multilevel Mixed-Effects Logistic Regression Predicting School Enrollment (Adjusted Odds Ratios)*")

# Print Table 2 to viewer
table_reg


# ---------------------------------------------------------
# 5. INTERACTION PLOT (FIGURE 1)
# ---------------------------------------------------------
# Generate the interaction plot safely using sjPlot (built for lme4)
fig_1 <- plot_model(m2, 
                    type = "pred", 
                    terms = c("skipped_meal", "idp_status"),
                    ci.lvl = 0.95) +
  labs(
    title = "Figure 1",
    subtitle = "Predicted Probability of School Enrollment by Acute Food Rationing and IDP Status",
    x = "Household Skipped a Meal in the Last 7 Days",
    y = "Predicted Probability of Enrollment",
    color = "Household Status",
    fill = "Household Status"
  ) +
  theme_classic() +
  theme(
    text = element_text(size = 12),
    plot.title = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(face = "italic", size = 11, margin = margin(b = 10)),
    legend.position = "bottom"
  ) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1))

# Print Figure 1
print(fig_1)
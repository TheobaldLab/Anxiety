# Load libraries
library(wec)
library(dplyr)
library(lme4)

# Create output directory
if (!dir.exists("model_outputs")) dir.create("model_outputs", recursive = TRUE)

# Read and prepare data
data <- read.csv("../Data/data_final_disagg.csv")

# Create base dataset with outcomes and anxiety
df_base <- data %>%
  filter(!is.na(anxiety), !is.na(Emotions_4), 
         !is.na(z_aveExam), !is.na(z_FinalGrade), !is.na(DFW_binary)) %>%
  mutate(
    anxiety_dummy = relevel(factor(Emotions_4), ref = "1")
  )

# Create demographic-specific datasets
df_race <- df_base %>%
  filter(!is.na(race_category_final),
         !race_category_final %in% c("other", "missing", "Other", "Missing")) %>%
  mutate(race = factor(race_category_final))

df_gender <- df_base %>%
  filter(!is.na(gender_cat)) %>%
  mutate(gender_cat = factor(gender_cat))

df_firstgen <- df_base %>%
  filter(!is.na(FirstGen)) %>%
  mutate(FirstGen = factor(FirstGen))

df_combined <- df_base %>%
  filter(!is.na(race_category_final), !is.na(FirstGen), !is.na(gender_cat),
         !race_category_final %in% c("other", "missing", "Other", "Missing")) %>%
  mutate(
    race = factor(race_category_final),
    FirstGen = factor(FirstGen),
    gender_cat = factor(gender_cat)
  )

# Apply WEC coding for race
race_ref <- names(which.max(table(df_race$race)))
df_race$race_wec <- df_race$race
contrasts(df_race$race_wec) <- contr.wec(df_race$race, omitted = race_ref)
df_combined$race_wec <- df_combined$race
contrasts(df_combined$race_wec) <- contr.wec(df_combined$race, omitted = race_ref)

# Apply WEC coding for FirstGen
firstgen_ref <- names(which.max(table(df_firstgen$FirstGen)))
df_firstgen$FirstGen_wec <- df_firstgen$FirstGen
contrasts(df_firstgen$FirstGen_wec) <- contr.wec(df_firstgen$FirstGen, omitted = firstgen_ref)
df_combined$FirstGen_wec <- df_combined$FirstGen
contrasts(df_combined$FirstGen_wec) <- contr.wec(df_combined$FirstGen, omitted = firstgen_ref)

# Apply WEC coding for gender
gender_ref <- names(which.max(table(df_gender$gender_cat)))
df_gender$gender_wec <- df_gender$gender_cat
contrasts(df_gender$gender_wec) <- contr.wec(df_gender$gender_cat, omitted = gender_ref)
df_combined$gender_wec <- df_combined$gender_cat
contrasts(df_combined$gender_wec) <- contr.wec(df_combined$gender_cat, omitted = gender_ref)

# Define model specifications
outcomes <- c("z_aveExam", "z_FinalGrade", "DFW_binary")

# Define order for demographic approaches (for output sorting)
demo_order <- c("firstgen_only", "gender_only", "race_only", "combined")

demo_approaches <- list(
  race_only = list(
    dataset = "df_race",
    anxiety_only = "anxiety_dummy",
    demographics_only = "race_wec",
    main_effects = "anxiety_dummy + race_wec",
    interactions = "anxiety_dummy * race_wec"
  ),
  gender_only = list(
    dataset = "df_gender",
    anxiety_only = "anxiety_dummy",
    demographics_only = "gender_wec",
    main_effects = "anxiety_dummy + gender_wec",
    interactions = "anxiety_dummy * gender_wec"
  ),
  firstgen_only = list(
    dataset = "df_firstgen",
    anxiety_only = "anxiety_dummy",
    demographics_only = "FirstGen_wec",
    main_effects = "anxiety_dummy + FirstGen_wec",
    interactions = "anxiety_dummy * FirstGen_wec"
  ),
  combined = list(
    dataset = "df_combined",
    anxiety_only = "anxiety_dummy",
    demographics_only = "race_wec + FirstGen_wec + gender_wec",
    main_effects = "anxiety_dummy + race_wec + FirstGen_wec + gender_wec",
    interactions = "anxiety_dummy * (race_wec + FirstGen_wec + gender_wec)"
  )
)

# Set up glmer control
glmer_ctrl <- glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5), calc.derivs = FALSE)

# Store datasets in a list to ensure we use the same object for null and full models
datasets <- list(
  df_race = df_race,
  df_gender = df_gender,
  df_firstgen = df_firstgen,
  df_combined = df_combined
)

# Function to calculate pseudo R-squared
calc_pseudo_r2 <- function(model, null_model) {
  ll_full <- logLik(model)
  ll_null <- logLik(null_model)
  n <- nobs(model)
  as.numeric((1 - exp((2/n) * (ll_null - ll_full))) / (1 - exp((2/n) * ll_null)))
}

# Function to format confidence intervals
format_ci <- function(lower, upper) {
  paste0("[", sprintf("%.3f", lower), ", ", sprintf("%.3f", upper), "]")
}

# Function to add significance stars
add_stars <- function(p_values) {
  sapply(p_values, function(p) {
    if (is.na(p)) return("")
    if (p < 0.001) return("***")
    if (p < 0.01) return("**")
    if (p < 0.05) return("*")
    return("")
  })
}

# Function to format numbers to 3 decimal places
format_num <- function(x, digits = 3) {
  sprintf(paste0("%.", digits, "f"), x)
}

# Function to format p-values
format_pvalue <- function(p) {
  sapply(p, function(x) {
    if (is.na(x)) return("")
    if (x < 0.001) return("< 0.001")
    return(format_num(x, 3))
  })
}

# Function to clean up variable names for publication
clean_variable_names <- function(var_names) {
  sapply(var_names, function(x) {
    # Intercept
    if (x == "(Intercept)") return("(Intercept)")
    
    # Anxiety levels
    if (grepl("anxiety_dummy", x)) {
      level <- gsub("anxiety_dummy", "", x)
      labels <- c("2" = "Very little (2)", 
                  "3" = "Moderate (3)", 
                  "4" = "Strong (4)", 
                  "5" = "Very strong (5)")
      return(labels[level])
    }
    
    # First-generation
    if (grepl("FirstGen_wec", x)) {
      return("First-generation")
    }
    
    # Gender
    if (grepl("gender_wec", x)) {
      gender <- gsub("gender_wec", "", x)
      if (gender == "Men") return("Men")
      if (gender == "Students with Queer genders and/or Intersex") {
        return("Students with Queer genders and/or Intersex")
      }
      return(gender)
    }
    
    # Race/Ethnicity
    if (grepl("race_wec", x)) {
      race <- gsub("race_wec", "", x)
      race_labels <- c(
        "Asian" = "Asian",
        "Asian-White" = "Asian-White",
        "Black" = "Black",
        "Indigenous" = "Indigenous*",
        "Latine" = "Latine",
        "Latine-White" = "Latine-White",
        "Middle Eastern and North African" = "Middle Eastern and North African",
        "Other Multiracial PEER" = "Other Multiracial PEER"
      )
      if (race %in% names(race_labels)) {
        return(race_labels[race])
      }
      return(race)
    }
    
    # Interaction terms
    if (grepl(":", x)) {
      parts <- strsplit(x, ":")[[1]]
      cleaned_parts <- sapply(parts, function(p) clean_variable_names(p))
      return(paste(cleaned_parts, collapse = " × "))
    }
    
    # Default: return as is
    return(x)
  }, USE.NAMES = FALSE)
}

# Initialize storage
all_models <- list()
fit_stats <- data.frame()
dfw_null_models <- list()  # Will store null models as we encounter each dataset

# Run all 48 models (4 demographic approaches × 4 model types × 3 outcomes)
model_counter <- 1
total_models <- length(demo_approaches) * 4 * length(outcomes)

for (outcome in outcomes) {
  for (demo_name in names(demo_approaches)) {
    
    # Get the appropriate dataset for this demographic approach from our stored list
    dataset_name <- demo_approaches[[demo_name]]$dataset
    df_current <- datasets[[dataset_name]]
    
    # Fit null model for DFW if this is the first time we're using this dataset for DFW
    if (outcome == "DFW_binary" && !dataset_name %in% names(dfw_null_models)) {
      cat("\nFitting DFW null model for", dataset_name, "(N =", nrow(df_current), ")\n")
      dfw_null_models[[dataset_name]] <- glmer(DFW_binary ~ 1 + (1|Institution/Class), 
                                               data = df_current, family = binomial, 
                                               control = glmer_ctrl)
    }
    
    # Get model types (excluding 'dataset' entry)
    model_types <- names(demo_approaches[[demo_name]])
    model_types <- model_types[model_types != "dataset"]
    
    for (model_type in model_types) {
      
      cat("\nModel", model_counter, "of", total_models, ":", outcome, "-", demo_name, "-", model_type, "\n")
      cat("  Sample size:", nrow(df_current), "\n")
      
      fixed_effects <- demo_approaches[[demo_name]][[model_type]]
      model_name <- paste0("M", model_counter, "_", outcome, "_", demo_name, "_", model_type)
      
      # Fit model
      if (outcome == "DFW_binary") {
        fmla <- as.formula(paste(outcome, "~", fixed_effects, "+ (1|Institution/Class)"))
        model <- glmer(fmla, data = df_current, family = binomial, control = glmer_ctrl)
        
        # Extract DFW statistics using the appropriate null model for this dataset
        r2_val <- calc_pseudo_r2(model, dfw_null_models[[dataset_name]])
        
        # For model comparison, compare to null model
        lrt <- anova(dfw_null_models[[dataset_name]], model)
        
        row_data <- data.frame(
          Model = model_name, Model_Number = model_counter, Outcome = outcome,
          Demo_Approach = demo_name, Model_Type = model_type,
          R_squared = r2_val, Adj_R_squared = NA, AIC = AIC(model),
          Test_Stat = lrt[2, "Chisq"], Test_df1 = lrt[2, "Df"], Test_df2 = NA,
          Test_p_value = lrt[2, 6], N = nobs(model)
        )
        
        # Save coefficients with CIs and stars
        coefs <- summary(model)$coefficients
        ci <- confint(model, parm = "beta_", method = "Wald")
        
        # Create formatted output
        coef_df_formatted <- data.frame(
          Variable = clean_variable_names(rownames(coefs)),
          Estimate = format_num(coefs[, 1], 3),
          SE = format_num(coefs[, 2], 3),
          `z value` = format_num(coefs[, 3], 3),
          `P-value` = format_pvalue(coefs[, 4]),
          `95% CI` = format_ci(ci[, 1], ci[, 2]),
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
        
        # Unformatted version for further analysis
        coef_df <- data.frame(
          Coefficient = rownames(coefs),
          Estimate = coefs[, 1], 
          Std_Error = coefs[, 2],
          CI_95 = format_ci(ci[, 1], ci[, 2]),
          z_value = coefs[, 3], 
          p_value = coefs[, 4],
          Sig = add_stars(coefs[, 4])
        )
      } else {
        fmla <- as.formula(paste(outcome, "~", fixed_effects))
        model <- lm(fmla, data = df_current)
        summ <- summary(model)
        
        # Extract linear model statistics
        row_data <- data.frame(
          Model = model_name, Model_Number = model_counter, Outcome = outcome,
          Demo_Approach = demo_name, Model_Type = model_type,
          R_squared = summ$r.squared, Adj_R_squared = summ$adj.r.squared, AIC = AIC(model),
          Test_Stat = summ$fstatistic[1], Test_df1 = summ$fstatistic[2], 
          Test_df2 = summ$fstatistic[3],
          Test_p_value = pf(summ$fstatistic[1], summ$fstatistic[2], summ$fstatistic[3], lower.tail = FALSE),
          N = nobs(model)
        )
        
        # Save coefficients with CIs and stars
        coefs <- summ$coefficients
        ci <- confint(model)
        
        # Create formatted output
        coef_df_formatted <- data.frame(
          Variable = clean_variable_names(rownames(coefs)),
          Estimate = format_num(coefs[, 1], 3),
          SE = format_num(coefs[, 2], 3),
          `t value` = format_num(coefs[, 3], 3),
          `P-value` = format_pvalue(coefs[, 4]),
          `95% CI` = format_ci(ci[, 1], ci[, 2]),
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
        
        # Unformatted version for further analysis
        coef_df <- data.frame(
          Coefficient = rownames(coefs),
          Estimate = coefs[, 1], 
          Std_Error = coefs[, 2],
          CI_95 = format_ci(ci[, 1], ci[, 2]),
          t_value = coefs[, 3], 
          p_value = coefs[, 4],
          Sig = add_stars(coefs[, 4])
        )
      }
      
      all_models[[model_name]] <- model
      fit_stats <- rbind(fit_stats, row_data)
      
      # Save both formatted and unformatted versions
      write.csv(coef_df_formatted, paste0("model_outputs/", model_name, "_formatted.csv"), row.names = FALSE)
      write.csv(coef_df, paste0("model_outputs/", model_name, ".csv"), row.names = FALSE)
      
      model_counter <- model_counter + 1
    }
  }
}

# Calculate Delta AIC
fit_stats <- fit_stats %>%
  group_by(Outcome, Demo_Approach) %>%
  mutate(min_AIC = min(AIC), Delta_AIC = AIC - min_AIC,
         Best_Model = ifelse(Delta_AIC == 0, "***", "")) %>%
  ungroup() %>%
  mutate(
    Outcome = factor(Outcome, levels = c("z_aveExam", "z_FinalGrade", "DFW_binary")),
    Demo_Approach = factor(Demo_Approach, levels = demo_order)
  ) %>%
  arrange(Outcome, Demo_Approach, Model_Type)

# Save combined summary (simplified)
fit_stats %>%
  select(Model, Model_Number, Outcome, Demo_Approach, Model_Type, R_squared, 
         AIC, Test_p_value, N, min_AIC, Delta_AIC, Best_Model) %>%
  rename(R_squared_Pseudo_R_squared = R_squared) %>%
  write.csv("model_fit_summary_with_AIC.csv", row.names = FALSE)

# Save outcome-specific files with appropriate column names
fit_stats %>% 
  filter(Outcome == "DFW_binary") %>%
  select(Model, Model_Number, Demo_Approach, Model_Type, R_squared, AIC, 
         Test_Stat, Test_df1, Test_p_value, N, min_AIC, Delta_AIC, Best_Model) %>%
  rename(Pseudo_R_squared = R_squared, Chi_square = Test_Stat, 
         LRT_df = Test_df1, LRT_p_value = Test_p_value) %>%
  write.csv("model_fit_DFW_binary.csv", row.names = FALSE)

fit_stats %>% 
  filter(Outcome == "z_aveExam") %>%
  select(Model, Model_Number, Demo_Approach, Model_Type, R_squared, Adj_R_squared, 
         AIC, Test_Stat, Test_df1, Test_df2, Test_p_value, N, min_AIC, Delta_AIC, Best_Model) %>%
  rename(F_statistic = Test_Stat, df1 = Test_df1, df2 = Test_df2, p_value = Test_p_value) %>%
  write.csv("model_fit_z_aveExam.csv", row.names = FALSE)

fit_stats %>% 
  filter(Outcome == "z_FinalGrade") %>%
  select(Model, Model_Number, Demo_Approach, Model_Type, R_squared, Adj_R_squared, 
         AIC, Test_Stat, Test_df1, Test_df2, Test_p_value, N, min_AIC, Delta_AIC, Best_Model) %>%
  rename(F_statistic = Test_Stat, df1 = Test_df1, df2 = Test_df2, p_value = Test_p_value) %>%
  write.csv("model_fit_z_FinalGrade.csv", row.names = FALSE)

# Best 12 models (now one per outcome per demographic approach)
fit_stats %>%
  filter(Best_Model == "***") %>%
  mutate(
    Outcome = factor(Outcome, levels = c("z_aveExam", "z_FinalGrade", "DFW_binary")),
    Demo_Approach = factor(Demo_Approach, levels = demo_order)
  ) %>%
  arrange(Outcome, Demo_Approach) %>%
  select(Model, Outcome, Demo_Approach, Model_Type, AIC, R_squared, Delta_AIC, N) %>%
  write.csv("best_models.csv", row.names = FALSE)

# Extract all coefficients with CIs
all_coefs <- data.frame()
for (model_name in names(all_models)) {
  model <- all_models[[model_name]]
  coefs <- summary(model)$coefficients
  meta <- fit_stats[fit_stats$Model == model_name, ]
  
  # Get confidence intervals
  if (meta$Outcome[1] == "DFW_binary") {
    ci <- confint(model, parm = "beta_", method = "Wald")
  } else {
    ci <- confint(model)
  }
  
  all_coefs <- rbind(all_coefs, data.frame(
    Model = model_name,
    Outcome = meta$Outcome[1],
    Demo_Approach = meta$Demo_Approach[1],
    Model_Type = meta$Model_Type[1],
    N = meta$N[1],
    Coefficient = rownames(coefs),
    Estimate = coefs[, 1],
    Std_Error = coefs[, 2],
    CI_95 = format_ci(ci[, 1], ci[, 2]),
    test_value = coefs[, 3],
    p_value = coefs[, 4],
    Sig = add_stars(coefs[, 4])
  ))
}

# Sort all_coefs by the new ordering
all_coefs <- all_coefs %>%
  mutate(
    Outcome = factor(Outcome, levels = c("z_aveExam", "z_FinalGrade", "DFW_binary")),
    Demo_Approach = factor(Demo_Approach, levels = demo_order)
  ) %>%
  arrange(Outcome, Demo_Approach, Model_Type, Coefficient)

write.csv(all_coefs, "all_coefficients_summary.csv", row.names = FALSE)

# Create formatted version of all coefficients
all_coefs_formatted <- all_coefs %>%
  mutate(
    Variable = clean_variable_names(Coefficient),
    Estimate_fmt = format_num(Estimate, 3),
    SE_fmt = format_num(Std_Error, 3),
    test_value_fmt = format_num(test_value, 3),
    P_value_fmt = format_pvalue(p_value)
  ) %>%
  select(Model, Outcome, Demo_Approach, Model_Type, N, Variable, 
         Estimate_fmt, SE_fmt, CI_95, test_value_fmt, P_value_fmt, Sig) %>%
  rename(Estimate = Estimate_fmt, SE = SE_fmt, `test value` = test_value_fmt, `P-value` = P_value_fmt)

write.csv(all_coefs_formatted, "all_coefficients_formatted.csv", row.names = FALSE)

# Print sample sizes per demographic approach
cat("\n\nSAMPLE SIZES BY DEMOGRAPHIC APPROACH:\n")
cat("Race only:", nrow(df_race), "\n")
cat("Gender only:", nrow(df_gender), "\n")
cat("First Gen only:", nrow(df_firstgen), "\n")
cat("Combined:", nrow(df_combined), "\n")

# Print summaries
for (model_name in names(all_models)) {
  cat("\n", rep("=", 80), "\n", sep = "")
  cat("MODEL:", model_name, "\n")
  print(summary(all_models[[model_name]]))
}

# Print reference categories
cat("\n\nREFERENCE CATEGORIES:\n")
cat("Race:", race_ref, "\nFirst Gen:", firstgen_ref, "\nGender:", gender_ref, "\n")
cat("Anxiety:", levels(df_base$anxiety_dummy)[1], "\n")

cat("\n\nOUTPUT FILES:\n")
cat("1. model_fit_summary_with_AIC.csv - All 48 models (simplified)\n")
cat("2. model_fit_DFW_binary.csv - 16 DFW models\n")
cat("3. model_fit_z_aveExam.csv - 16 exam models\n")
cat("4. model_fit_z_FinalGrade.csv - 16 grade models\n")
cat("5. best_models.csv - Best model per outcome per demographic approach\n")
cat("6. all_coefficients_summary.csv - All coefficients with CIs (unformatted)\n")
cat("7. all_coefficients_formatted.csv - All coefficients with CIs (formatted with readable names)\n")
cat("8. model_outputs/ - 96 CSV files (48 formatted + 48 unformatted)\n")
cat("   *_formatted.csv files have publication-ready formatting with readable variable names\n")
cat("   *.csv files have raw values for further analysis\n")

cat("\n\nNOTE: DFW models use NESTED random effects structure: (1|Institution/Class)\n")
cat("This represents classes nested within institutions, as determined by model comparison.\n")
cat("\nConfidence intervals are 95% CIs formatted as [lower, upper].\n")
cat("Significance: * p < .05, ** p < .01, *** p < .001\n")
cat("P-values < 0.001 are displayed as '< 0.001'\n")
cat("All numbers formatted to 3 decimal places in *_formatted.csv files\n")
cat("Variable names cleaned for publication readability in formatted files\n")
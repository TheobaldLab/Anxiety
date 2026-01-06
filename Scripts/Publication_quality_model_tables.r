library(tidyverse)

# Read the model fit summary
model_data <- read.csv("model_fit_summary_with_AIC.csv")

# Function to create formatted table
create_formatted_table <- function(data, outcome_name) {
  
  # Filter and format data
  formatted <- data %>%
    filter(Outcome == outcome_name) %>%
    arrange(
      factor(Demo_Approach, levels = c("firstgen_only", "gender_only", "race_only", "combined")),
      factor(Model_Type, levels = c("anxiety_only", "demographics_only", "main_effects", "interactions"))
    ) %>%
    mutate(
      # Create clean approach names
      Approach = case_when(
        Demo_Approach == "firstgen_only" ~ "First-Gen",
        Demo_Approach == "gender_only" ~ "Gender",
        Demo_Approach == "race_only" ~ "Race",
        Demo_Approach == "combined" ~ "Combined"
      ),
      # Create clean model type names  
      `Model Type` = case_when(
        Model_Type == "anxiety_only" ~ "Anxiety Only",
        Model_Type == "demographics_only" ~ "Demog Only",
        Model_Type == "main_effects" ~ "Main Effects",
        Model_Type == "interactions" ~ "Interactions"
      ),
      # Format R-squared
      `R²/Pseudo R²` = sprintf("%.3f", R_squared_Pseudo_R_squared),
      # Format AIC
      AIC = sprintf("%.1f", AIC),
      # Format Delta AIC with *** marker
      `ΔAIC` = ifelse(Best_Model == "***", 
                      paste0(sprintf("%.1f", Delta_AIC), "***"),
                      sprintf("%.1f", Delta_AIC))
    ) %>%
    select(Outcome, Approach, `Model Type`, N, `R²/Pseudo R²`, AIC, `ΔAIC`)
  
  return(formatted)
}

# Generate tables for each outcome
exam_table <- create_formatted_table(model_data, "z_aveExam")
grade_table <- create_formatted_table(model_data, "z_FinalGrade")
dfw_table <- create_formatted_table(model_data, "DFW_binary")

# Write to CSV
write.csv(exam_table, "table_exam_models_formatted.csv", row.names = FALSE)
write.csv(grade_table, "table_grade_models_formatted.csv", row.names = FALSE)
write.csv(dfw_table, "table_dfw_models_formatted.csv", row.names = FALSE)

cat("✓ Created table_exam_models_formatted.csv\n")
cat("✓ Created table_grade_models_formatted.csv\n")
cat("✓ Created table_dfw_models_formatted.csv\n\n")

# Print preview
cat("Preview of exam table:\n")
cat("─────────────────────────────────────────────────────────────────────\n")
print(exam_table %>% select(-Outcome), row.names = FALSE)

cat("\n\nSummary:\n")
cat("==================\n")
for(outcome in c("z_aveExam", "z_FinalGrade", "DFW_binary")) {
  best_count <- model_data %>%
    filter(Outcome == outcome, Best_Model == "***") %>%
    nrow()
  
  cat(sprintf("%s: %d best-fitting models (one per demographic approach)\n", 
              outcome, best_count))
}
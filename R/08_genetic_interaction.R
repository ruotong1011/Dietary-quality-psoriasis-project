# 08_genetic_interaction.R

# Subgroups ----
genetic_data <- dietaryscorewithhealth %>%
  filter(
    complete.cases(
      select(., Ethnic.background, Sex, Age.group, multimorbidity, IMD.quartile, AQI.Category, MET.Quintiles, Alcohol.drinker.status...Instance.0, Smoking.status...Instance.0, BMI.Category, PRS.tertile)
    )
  )
# Define subgroup variables
subgroup_vars <- c("Sex", "Age.group", "MET.Quintiles",
                   "Alcohol.drinker.status...Instance.0",
                   "Smoking.status...Instance.0", "multimorbidity",
                   "IMD.quartile", "AQI.Category", "BMI.Category", "PRS.tertile")

# All covariates used in the model
all_covariates <- c("Ethnic.background", "Sex", "Age.group", "MET.Quintiles",
                    "Alcohol.drinker.status...Instance.0", "Smoking.status...Instance.0",
                    "multimorbidity", "IMD.quartile", "AQI.Category", "BMI.Category")

# Create an empty data frame to store the results
subgroup_results <- data.frame()

# Loop through each subgroup variable
for (var in subgroup_vars) {
  levels_var <- unique(na.omit(genetic_data[[var]]))

  for (level in levels_var) {
    # Subset the data by subgroup level
    subset_data <- genetic_data[genetic_data[[var]] == level, ]

    # Count total participants and events
    n_total <- nrow(subset_data)
    n_event <- sum(subset_data$event == 1, na.rm = TRUE)
    incidence <- n_event / n_total

    # Calculate person-years (sum of survival time in years)
    person_years <- sum(subset_data$survival.time, na.rm = TRUE)

    # Exclude current subgroup variable from the covariates to avoid redundancy
    covariates_for_model <- setdiff(all_covariates, var)

    # Build Cox model formula
    formula_str <- paste("Surv(survival.time, event) ~ general.PDI +",
                         paste(covariates_for_model, collapse = " + "))

    # Fit the Cox model
    model <- coxph(as.formula(formula_str), data = subset_data)
    model_sum <- summary(model)

    # Extract HR and CI for general.PDI
    coef_info <- model_sum$coefficients["general.PDI", ]
    HR <- exp(coef_info["coef"])
    CI_lower <- exp(coef_info["coef"] - 1.96 * coef_info["se(coef)"])
    CI_upper <- exp(coef_info["coef"] + 1.96 * coef_info["se(coef)"])
    p_value <- coef_info["Pr(>|z|)"]
    CI = paste0("(", sprintf("%.3f", CI_lower), "-", sprintf("%.3f", CI_upper), ")")

    # Store results
    subgroup_results <- rbind(subgroup_results, data.frame(
      Subgroup_Variable = var,
      Subgroup_Level = level,
      N_total = n_total,
      N_event = n_event,
      Person_Years = round(person_years, 1),
      Incidence = round(incidence, 4),
      HR = round(HR, 3),
      CI_lower = round(CI_lower, 3),
      CI_upper = round(CI_upper, 3),
      CI = CI,
      p_value = round(p_value, 4)
    ))
  }
}

print(subgroup_results)

# Export to CSV
write.csv(subgroup_results, file.path(table_dir, "coxph_subgroup_with_incidence.csv"), row.names = FALSE)

# Interaction ----
genetic_data$Survival.Obj <- with(genetic_data, Surv(survival.time, event))

model <- coxph(Survival.Obj ~ general.PDI * PRS.tertile  + Ethnic.background + Sex + Age.group + MET.Quintiles +  Alcohol.drinker.status...Instance.0  + Smoking.status...Instance.0 + AQI.Category + multimorbidity + IMD.quartile + BMI.Category + Genotype.measurement.batch + Genetic.principal.components...Array.1 + Genetic.principal.components...Array.2 + Genetic.principal.components...Array.3 + Genetic.principal.components...Array.4 + Genetic.principal.components...Array.5 + Genetic.principal.components...Array.6 + Genetic.principal.components...Array.7 + Genetic.principal.components...Array.8 + Genetic.principal.components...Array.9 + Genetic.principal.components...Array.10,
               data = genetic_data)

model_no_interaction <- coxph(
  Survival.Obj ~ general.PDI + PRS.tertile +
    Ethnic.background + Sex + Age.group + MET.Quintiles +
    Alcohol.drinker.status...Instance.0 + Smoking.status...Instance.0 +
    AQI.Category + multimorbidity + IMD.quartile + BMI.Category +
    Genotype.measurement.batch +
    Genetic.principal.components...Array.1 + Genetic.principal.components...Array.2 +
    Genetic.principal.components...Array.3 + Genetic.principal.components...Array.4 +
    Genetic.principal.components...Array.5 + Genetic.principal.components...Array.6 +
    Genetic.principal.components...Array.7 + Genetic.principal.components...Array.8 +
    Genetic.principal.components...Array.9 + Genetic.principal.components...Array.10,
  data = genetic_data
)

interaction_lrt <- anova(model_no_interaction, model, test = "LRT")
write.csv(as.data.frame(interaction_lrt), file.path(table_dir, "interaction_lrt.csv"))

# 09_mediation_analysis.R

# Mediation input ----
p.lifestyle <- read.csv(file.path(raw_dir, "basic files/healthandlifestyle.csv")) %>% filter(Participant.ID %in% dietaryscorewithhealth$Participant.ID)

mediation_data <- dietaryscorewithhealth
mediation_data$Survival.Obj <- with(mediation_data, Surv(survival.time, event))
dietaryscorewithmediate <- merge(mediation_data, p.lifestyle[, c(1, 39, 40, 36, 38, 27, 43, 52, 53, 54)], by = "Participant.ID")
stopifnot(names(dietaryscorewithmediate)[36] == "general.PDI", names(dietaryscorewithmediate)[108] == "BMI")
# Check the biomarker names against the original export before bootstrapping.
names(dietaryscorewithmediate)[139:147]

# Indirect ----

n_boot <- 1000
set.seed(123)

boot_results <- data.frame()

exposure_name <- "general.PDI"

for (i in 139:147) {
  mediator_name <- names(dietaryscorewithmediate)[i]
  message("Processing: ", exposure_name, " -> ", mediator_name)

  # Store a x b results for this mediator-exposure combination
  indirect_effects <- numeric(n_boot)

  for (j in 1:n_boot) {
    boot_data <- dietaryscorewithmediate[sample(1:nrow(dietaryscorewithmediate), replace = TRUE), ]

    # Fit mediator model
    med_formula <- as.formula(paste0(mediator_name, " ~ ", exposure_name, " + Sex + Age.group + Ethnic.background + ",
                                     "MET.Quintiles + Smoking.status...Instance.0 + Alcohol.drinker.status...Instance.0 + BMI.Category + ",
                                     "IMD.quartile + AQI.Category + multimorbidity"))

    med_model <- glm(med_formula, data = boot_data)
    a <- coef(med_model)[exposure_name]

    # Fit outcome model
    out_formula <- as.formula(paste0("Surv(survival.time, event) ~ ", mediator_name, " + ", exposure_name, " + Sex + Age.group + Ethnic.background + ",
                                     "MET.Quintiles + Smoking.status...Instance.0 + Alcohol.drinker.status...Instance.0 + BMI.Category + ",
                                     "IMD.quartile + AQI.Category + multimorbidity"))

    out_model <- coxph(out_formula, data = boot_data)
    b <- coef(out_model)[mediator_name]

    # Store indirect effect
    indirect_effects[j] <- a * b
  }

  # Summarize bootstrap results
  indirect_mean <- mean(indirect_effects)
  ci_lower <- quantile(indirect_effects, 0.025)
  ci_upper <- quantile(indirect_effects, 0.975)

  # Convert to HR
  HR_indirect <- exp(indirect_mean)
  HR_CI <- exp(c(ci_lower, ci_upper))

  # Two-sided p-value
  p_value <- 2 * min(mean(indirect_effects <= 0), mean(indirect_effects >= 0))

  boot_results <- rbind(boot_results, data.frame(
    Exposure = exposure_name,
    Mediator = mediator_name,
    LogHR_indirect = indirect_mean,
    HR_indirect = HR_indirect,
    HR_CI_lower = HR_CI[1],
    HR_CI_upper = HR_CI[2],
    P_value = round(p_value, 3)
  ))
}

print(boot_results)

# Optional: save to CSV
write.csv(boot_results, file.path(table_dir, "bootstrap_indirect_effects excluding strict.csv"), row.names = FALSE)

# Indirect BMI ----

n_boot <- 1000
set.seed(123)

boot_results <- data.frame()

exposure_name <- "general.PDI"

mediator_name <- "BMI"
message("Processing: ", exposure_name, " -> ", mediator_name)

# Store a x b results for this mediator-exposure combination
indirect_effects <- numeric(n_boot)

for (j in 1:n_boot) {
  boot_data <- dietaryscorewithmediate[sample(1:nrow(dietaryscorewithmediate), replace = TRUE), ]

  # Fit mediator model
  med_formula <- as.formula(paste0(mediator_name, " ~ ", exposure_name, " + Sex + Age.group + Ethnic.background + ",
                                   "MET.Quintiles + Smoking.status...Instance.0 + Alcohol.drinker.status...Instance.0 + ",
                                   "IMD.quartile + AQI.Category + multimorbidity"))

  med_model <- glm(med_formula, data = boot_data)
  a <- coef(med_model)[exposure_name]

  # Fit outcome model
  out_formula <- as.formula(paste0("Surv(survival.time, event) ~ ", mediator_name, " + ", exposure_name, " + Sex + Age.group + Ethnic.background + ",
                                   "MET.Quintiles + Smoking.status...Instance.0 + Alcohol.drinker.status...Instance.0 + ",
                                   "IMD.quartile + AQI.Category + multimorbidity"))

  out_model <- coxph(out_formula, data = boot_data)
  b <- coef(out_model)[mediator_name]

  # Store indirect effect
  indirect_effects[j] <- a * b
}

# Summarize bootstrap results
indirect_mean <- mean(indirect_effects)
ci_lower <- quantile(indirect_effects, 0.025)
ci_upper <- quantile(indirect_effects, 0.975)

# Convert to HR
HR_indirect <- exp(indirect_mean)
HR_CI <- exp(c(ci_lower, ci_upper))

# Two-sided p-value
p_value <- 2 * min(mean(indirect_effects <= 0), mean(indirect_effects >= 0))

boot_results <- rbind(boot_results, data.frame(
  Exposure = exposure_name,
  Mediator = mediator_name,
  LogHR_indirect = indirect_mean,
  HR_indirect = HR_indirect,
  HR_CI_lower = HR_CI[1],
  HR_CI_upper = HR_CI[2],
  P_value = round(p_value, 3)
))

print(boot_results)

# Optional: save to CSV
write.csv(boot_results, file.path(table_dir, "bootstrap_indirect_effects BMI strict.csv"), row.names = FALSE)

# Total ----

mediation_results <- data.frame()

dietaryscorewithmediate$Survival.Obj <- with(dietaryscorewithmediate, Surv(survival.time, event))

for (i in 139:147) {

  # Get the current variable name
  nutrient_var <- names(dietaryscorewithmediate)[i]

  # Filter for complete cases
  data_subset <- dietaryscorewithmediate[complete.cases(dietaryscorewithmediate[, nutrient_var]), ]

  # Skip if too few observations
  if (nrow(data_subset) < 50) next

  # Fit the Cox model
  model.uni <- coxph(Surv(survival.time, event) ~ general.PDI + Ethnic.background + Sex + Age.group + MET.Quintiles +  Alcohol.drinker.status...Instance.0 + Smoking.status...Instance.0 + multimorbidity + IMD.quartile + AQI.Category + BMI.Category,
                     data = data_subset)

  coefficients <- coef(model.uni)[1]
  se <- summary(model.uni)$coefficients[1, "se(coef)"]
  z.value <- summary(model.uni)$coefficients[1, "z"]
  p.value <- summary(model.uni)$coefficients[1, "Pr(>|z|)"]
  ci.lower <- exp(confint(model.uni)[1, 1])
  ci.upper <- exp(confint(model.uni)[1, 2])
  hr <- exp(coefficients)

  # Format HR and CI
  formatted.hr <- sprintf("%.3f", hr)
  formatted.ci.lower <- sprintf("%.3f", ci.lower)
  formatted.ci.upper <- sprintf("%.3f", ci.upper)
  CI <- paste0(formatted.hr, " (", formatted.ci.lower, "-", formatted.ci.upper, ")")
  n <- nrow(data_subset)

  # Store the results
  results <- data.frame(
    Nutrient = nutrient_var,
    n = n,
    coef = coefficients,
    HR.95.CI = CI,
    P.value = signif(p.value, 3)
  )

  # Append to main dataframe
  mediation_results <- rbind(mediation_results, results)
}

write.csv(mediation_results, file.path(table_dir, "mediation_total_results.csv"), row.names = FALSE)

# Direct ----

mediation_results <- data.frame()

dietaryscorewithmediate$Survival.Obj <- with(dietaryscorewithmediate, Surv(survival.time, event))

for (i in 139:147) {

  model.uni <- coxph(Survival.Obj ~ general.PDI + dietaryscorewithmediate[,i] + Ethnic.background + Sex + Age.group + MET.Quintiles +  Alcohol.drinker.status...Instance.0 + Smoking.status...Instance.0 + multimorbidity + IMD.quartile + AQI.Category + BMI.Category, data = dietaryscorewithmediate)

  # Extract variable name
  x <- names(dietaryscorewithmediate)[i]
  y <- "Survival.Obj"

  # Extract model statistics
  coefficients <- coef(model.uni)[1]
  se <- summary(model.uni)$coefficients[1, "se(coef)"]
  z.value <- summary(model.uni)$coefficients[1, "z"]
  p.value <- summary(model.uni)$coefficients[1, "Pr(>|z|)"]
  ci.lower <- exp(confint(model.uni)[1, 1])
  ci.upper <- exp(confint(model.uni)[1, 2])
  hr <- exp(coefficients)

  # Format HR and CI
  formatted.hr <- sprintf("%.3f", hr)
  formatted.ci.lower <- sprintf("%.3f", ci.lower)
  formatted.ci.upper <- sprintf("%.3f", ci.upper)
  CI <- paste0(formatted.hr, " (", formatted.ci.lower, "-", formatted.ci.upper, ")")

  # Number of non-missing observations
  n <- sum(!is.na(dietaryscorewithmediate[, i]))

  # Store the results
  results <- data.frame(
    Nutrient = x,
    n = n,
    coef = coefficients,
    HR.95.CI = CI,
    P.value = signif(p.value, 3)
  )

  # Append to the main results data frame
  mediation_results <- rbind(mediation_results, results)
}

print(mediation_results)

write.csv(mediation_results, file.path(table_dir, "mediation_direct_results.csv"), row.names = FALSE)

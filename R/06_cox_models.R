# 06_cox_models.R
# Run after 04. The sensitivity analyses use the same models.

# Exposures and adjustment sets ----
stopifnot(names(dietaryscorewithhealth)[36] == "general.PDI")
continuous_scores <- names(dietaryscorewithhealth)[c(3:8, 16, 35:95)]
quartile_scores <- names(dietaryscorewithhealth)[c(3:8, 16, 35:38, 62:66)]

model1 <- c("Ethnic.background", "Sex", "Age.group", "multimorbidity",
            "IMD.quartile", "AQI.Category")
model2 <- c(model1, "MET.Quintiles", "Alcohol.drinker.status...Instance.0",
            "Smoking.status...Instance.0")
model3 <- c(model2, "BMI.Category")
adjustments <- list(model1, model2, model3)

# Continuous scores ----
dose_results <- list()

for (m in 1:3) {
  covariates <- adjustments[[m]]
  project <- dietaryscorewithhealth[complete.cases(dietaryscorewithhealth[covariates]), ]
  model_formula <- reformulate(c("score", covariates), response = "Surv(survival.time, event)")

  for (x in continuous_scores) {
    project$score <- project[[x]]
    model.uni <- coxph(model_formula, data = project, na.action = na.omit)
    estimate <- summary(model.uni)
    used <- !is.na(project$score)

    dose_results[[length(dose_results) + 1]] <- data.frame(
      model = m, exposure = x, n = model.uni$n, cases = model.uni$nevent,
      person_years = sum(project$survival.time[used]),
      HR = estimate$conf.int[1, "exp(coef)"],
      lower = estimate$conf.int[1, "lower .95"],
      upper = estimate$conf.int[1, "upper .95"],
      p = estimate$coefficients[1, "Pr(>|z|)"]
    )
  }
}

dietary.score.results <- do.call(rbind, dose_results)
write.csv(dietary.score.results, file.path(table_dir, "continuous_scores.csv"), row.names = FALSE)

# Quartiles based on the full cohort for this analysis ----
dietaryscorewithquartile <- dietaryscorewithhealth
dietaryscorewithquartile$Survival.Obj <- with(dietaryscorewithquartile, Surv(survival.time, event))
quartile_results <- list()

for (x in quartile_scores) {
  score <- dietaryscorewithhealth[[x]]
  breaks <- quantile(score, probs = 0:4 / 4, na.rm = TRUE)
  if (anyDuplicated(breaks)) stop("Check tied quartile boundaries for ", x)
  quartile <- cut(score, breaks = breaks, include.lowest = TRUE, labels = FALSE)
  dietaryscorewithquartile[[paste0("quartile_", x)]] <- quartile
  dietaryscorewithquartile$Q <- factor(quartile, levels = 1:4)
  contrasts(dietaryscorewithquartile$Q) <- contr.treatment(4)

  for (m in 1:3) {
    covariates <- adjustments[[m]]
    model_formula <- reformulate(c("Q", covariates), response = "Survival.Obj")
    used <- complete.cases(dietaryscorewithquartile[c("Q", covariates)])
    if (any(table(dietaryscorewithquartile$Q[used]) == 0)) stop("Empty model quartile for ", x)
    model.uni <- coxph(model_formula, data = dietaryscorewithquartile, na.action = na.omit)
    estimate <- summary(model.uni)

    # Count all four groups directly, including the reference group.
    for (j in 1:4) {
      in_group <- !is.na(quartile) & quartile == j
      in_model <- in_group & used
      quartile_results[[length(quartile_results) + 1]] <- data.frame(
        model = m, exposure = x, quartile = paste0("Q", j),
        n = sum(in_group), cases = sum(dietaryscorewithhealth$event[in_group]),
        person_years = sum(dietaryscorewithhealth$survival.time[in_group]),
        model_n = sum(in_model), model_cases = sum(dietaryscorewithhealth$event[in_model]),
        model_person_years = sum(dietaryscorewithhealth$survival.time[in_model]),
        HR = if (j == 1) 1 else estimate$conf.int[j - 1, "exp(coef)"],
        lower = if (j == 1) NA else estimate$conf.int[j - 1, "lower .95"],
        upper = if (j == 1) NA else estimate$conf.int[j - 1, "upper .95"],
        p = if (j == 1) NA else estimate$coefficients[j - 1, "Pr(>|z|)"]
      )
    }
  }
}

quartile_results <- do.call(rbind, quartile_results)
quartile_results$incidence_pct <- 100 * quartile_results$cases / quartile_results$n
write.csv(quartile_results, file.path(table_dir, "quartile_scores.csv"), row.names = FALSE)
dietaryscorewithquartile$Q <- NULL

# Original partial FDR calculation (full adjustment unavailable) ----
# DQI <- c(
#   "EWS","aMed","aMednonalc","LCDS","animal-LCDS","vegetable-LCDS",
#   "BEWS","GEWS","hPDI","uPDI","HDI","aHEI","aHEInonalc","DASH","DII"
# )
# p_m3 <- c(0.09, 0.39, 0.36, 0.20, 0.37, 0.10, 0.64, 0.38, 0.05, 0.88, 0.71, 0.15, 0.14, 0.61, 0.51)
# q_m3 <- p.adjust(p_m3, method = "BH")

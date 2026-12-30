# 11_visualisation.R

# Run the desired figure section after the main Cox models.
# The forest and heatmap sections use the original plotting files.
# The last two plots use manually entered summary values.

# Survival ----
library(dplyr)
library(survival)
library(survminer)
library(ggplot2)
library(cowplot)

# Ensure binary ethnicity is a factor with White as reference
dietaryscorewithquartile <- dietaryscorewithquartile %>%
  mutate(
    Ethnic.background.binary = factor(if_else(Ethnic.background == "White", "White", "Non-white"),
                                      levels = c("White", "Non-white")),
    PDI = factor(quartile_general.PDI, levels = 1:4, labels = c("Q1","Q2","Q3","Q4"))
  )

# Cox model; keep x/model for predict
model.uni <- coxph(
  Survival.Obj ~ PDI +
    Ethnic.background.binary + Sex + Age.group + MET.Quintiles +
    Alcohol.drinker.status...Instance.0 + Smoking.status...Instance.0 +
    AQI.Category + multimorbidity + IMD.quartile + BMI.Category,
  data  = dietaryscorewithquartile,
  ties  = "efron",
  x = TRUE, model = TRUE
)

# Build a representative covariate profile (mode for factors)
mode_ <- function(x) names(which.max(table(x)))

ref_row <- data.frame(
  Ethnic.background.binary            = mode_(dietaryscorewithquartile$Ethnic.background.binary),
  Sex                                 = mode_(dietaryscorewithquartile$Sex),
  Age.group                           = mode_(dietaryscorewithquartile$Age.group),
  MET.Quintiles                       = mode_(dietaryscorewithquartile$MET.Quintiles),
  Alcohol.drinker.status...Instance.0 = mode_(dietaryscorewithquartile$Alcohol.drinker.status...Instance.0),
  Smoking.status...Instance.0         = mode_(dietaryscorewithquartile$Smoking.status...Instance.0),
  AQI.Category                        = mode_(dietaryscorewithquartile$AQI.Category),
  multimorbidity                      = mode_(dietaryscorewithquartile$multimorbidity),
  IMD.quartile                        = mode_(dietaryscorewithquartile$IMD.quartile),
  BMI.Category                        = mode_(dietaryscorewithquartile$BMI.Category)
)

# Make a newdata row for each PDI level, holding others at reference/mode
newdata <- do.call(rbind, replicate(4, as.data.frame(ref, stringsAsFactors = FALSE), simplify = FALSE))
newdata$PDI <- factor(c("Q1","Q2","Q3","Q4"), levels = c("Q1","Q2","Q3","Q4"))

# Ensure factor levels match the model's xlevels
for(nm in names(model.uni$xlevels)){
  if(nm %in% names(newdata)) {
    newdata[[nm]] <- factor(newdata[[nm]], levels = model.uni$xlevels[[nm]])
  }
}

# Get adjusted survival curves + CI from the Cox model
sf_adj <- survfit(model.uni, newdata = newdata, conf.type = "log")  # CI on by default

# Plot adjusted curves with CI ribbons
p_adj <- ggsurvplot(
  sf_adj,
  data = newdata,
  conf.int = TRUE,
  legend.title = "PDI",
  palette = "Dark2",
  ggtheme = theme_classic(base_size = 12),
  xlab = "Time (years)",
  ylab = "Survival probability",
  ylim = c(0.9955, 1.00)
)

# KM only for the risk table
fit_km <- survfit(Survival.Obj ~ PDI, data = dietaryscorewithquartile)
km_plot <- ggsurvplot(
  fit_km, data = dietaryscorewithquartile,
  risk.table = TRUE,
  risk.table.type = "nrisk_cumevents",
  risk.table.title = "Participants at risk",
  risk.table.height = 0.30,
  risk.table.fontsize = 3.6,
  risk.table.y.text = TRUE,
  risk.table.y.text.col = FALSE,
  break.time.by = 2.5,
  conf.int = FALSE,
  legend = "none",
  xlab = "Time (years)", ylab = NULL,
  ggtheme = theme_classic(base_size = 12),
  tables.theme = theme_cleantable()
)

final_plot <- plot_grid(p_adj$plot, km_plot$table, ncol = 1, rel_heights = c(0.72, 0.28))
print(final_plot)

# Survival alternative ----
library(survival)
library(survminer)
library(dplyr)
library(ggplot2)
library(cowplot)
dietaryscorewithquartile <- dietaryscorewithquartile %>%
  mutate(
    Ethnic.background.binary = factor(if_else(Ethnic.background == "White", "White", "Non-white"),
                                      levels = c("White", "Non-white")),
    PDI = factor(quartile_general.PDI, levels = 1:4, labels = c("Q1","Q2","Q3","Q4"))
  )

model.uni <- coxph(
  Survival.Obj ~ PDI +
    Ethnic.background.binary + Sex + Age.group + MET.Quintiles +
    Alcohol.drinker.status...Instance.0 + Smoking.status...Instance.0 +
    AQI.Category + multimorbidity + IMD.quartile + BMI.Category,
  data = dietaryscorewithquartile
)

p_adj <- ggsurvplot(
  fit      = model.uni,
  data     = dietaryscorewithquartile,
  conf.int = TRUE,
  legend.title = "PDI",
  palette = "Dark2",
  ggtheme = theme_classic(base_size = 12),
  xlab = "Time (years)",
  ylab = "Survival probability",
  ylim = c(0.90, 1.00)
)
# P_adj <- ggadjustedcurves(
#  fit      = model.uni,
#  data     = dietaryscorewithquartile,
#  variable = "PDI",
#  method   = "average",
#  fun      = "surv",
#  conf.int = TRUE,

#) +
#  labs(x = "Time (years)", y = "Survival probability", color = "PDI") +
#  theme_classic(base_size = 12) +
#  theme(legend.position = "right")

fit_km <- survfit(Survival.Obj ~ PDI, data = dietaryscorewithquartile)

km_plot <- ggsurvplot(
  fit_km,
  data = dietaryscorewithquartile,
  risk.table = TRUE,
  risk.table.type = "nrisk_cumevents",
  risk.table.title = "Participants at risk",
  risk.table.height = 0.30,
  risk.table.fontsize = 3.6,
  risk.table.y.text = TRUE,
  risk.table.y.text.col = FALSE,
  break.time.by = 3,
  conf.int = FALSE,
  legend = "none",
  xlab = "Time (years)", ylab = NULL,
  ggtheme = theme_classic(base_size = 12),
  tables.theme = theme_cleantable()
)

final_plot <- plot_grid(p_adj, km_plot$table, ncol = 1, rel_heights = c(0.72, 0.28))
print(final_plot)

ggsave(file.path(figure_dir, "Adjusted_survival_with_pretty_risktable.png"), final_plot,
       width = 7.5, height = 6.8, dpi = 300)

# Forest ----
# Load the data
table3 <- read.csv(file.path(raw_dir, "diet quality output/quartile model 3.2.csv"))
table3$person.years <- round(table3$person.years, 0)
table3$P.trend <- ifelse(is.na(table3$P.trend), "", table3$P.trend)
table3$P.FDR.trend <- ifelse(is.na(table3$P.FDR.trend), "", table3$P.FDR.trend)
table3$person.years <- ifelse(is.na(table3$person.years), "", table3$person.years)
table3$P.trend <- ifelse(
  table3$P.trend == "" | is.na(table3$P.trend),
  "",
  ifelse(
    as.numeric(table3$P.trend) < 0.05,
    formatC(as.numeric(table3$P.trend), format = "f", digits = 3),
    formatC(as.numeric(table3$P.trend), format = "f", digits = 2)
  )
)
table3$P.FDR.trend <- ifelse(
  table3$P.FDR.trend == "" | is.na(table3$P.FDR.trend),
  "",
  ifelse(
    as.numeric(table3$P.FDR.trend) < 0.05,
    formatC(as.numeric(table3$P.FDR.trend), format = "f", digits = 3),
    formatC(as.numeric(table3$P.FDR.trend), format = "f", digits = 2)
  )
)

# Prepare three empty columns for the plot (Model1, Model2, and Model3)
table3 <- table3 %>%
  mutate('Dietary Quality Indices' = Nutrient,
         'Cases/Total' = Case.total,
         'Person years' = person.years,
         'P trend' = P.trend,
         'P FDR trend' = P.FDR.trend,
         'P value' = round(P.value, 3),
    `HR (95% CI)` = HR.95.CI)
# Modify the `p value` column
table3$`P value` <- ifelse(is.na(table3$`P value`), "",
                           ifelse(table3$`P value` < 0.01, "<0.01", table3$`P value`))

parse_ci <- function(ci_vec) {
  strcapture(
    pattern = "^\\s*([0-9.+-eE]+)\\s*\\(\\s*([0-9.+-eE]+)\\s*-\\s*([0-9.+-eE]+)\\s*\\)\\s*$",
    x = ci_vec,
    proto = list(HR = double(), lower = double(), upper = double())
  )
}

table3 <- cbind(table3, parse_ci(table3$HR.95.CI))

table3$`Model` <- paste(rep(" ", 22), collapse = " ")

table3 <- table3 %>%
  mutate(
    HR    = as.numeric(HR),
    lower = as.numeric(lower),
    upper = as.numeric(upper))

library(knitr)
library(forestploter)
library(grid)
# Forest plot
plot3 <- forest(
  table3[, c(12:14, 18, 22, 15:16)],  # Select relevant columns for the plot
  est = table3$HR,  # HR values for Model 1, Model 2, and Model 3
  lower = table3$lower,  # Lower bounds for the confidence intervals
  upper = table3$upper,  # Upper bounds for the confidence intervals
  ci_column = 5,  # Positions for the three models
  ref.line = 1  # Reference line at 1
)

# Customize the plot appearance
tm <- forest_theme(
  base_size = 10,  # Text size
  ci_pch = 15,  # Shape of CI points
  ci_col = "#762a83",  # CI color
  ci_fill = "blue",  # CI fill color
  ci_alpha = 0.8,  # Transparency of CI
  ci_lty = 1,  # Line type for CI
  ci_lwd = 1.5,  # Line width for CI
  ci_Theight = 0.2,  # Height of CI lines
  refline_gp = gpar(col = "grey20", lwd = 1, lty = "dashed")  # Graphical parameters for reference line
)

# Apply theme to the plot and set axis limits
plot3 <- forest(
  table3[, c(12:14, 18, 22, 15:16)],  # Select relevant columns for the plot
  est = table3$HR,  # HR values for Model 1, Model 2, and Model 3
  lower = table3$lower,  # Lower bounds for the confidence intervals
  upper = table3$upper,  # Upper bounds for the confidence intervals
  ci_column = 5,  # Positions for the three models
  ref_line = 1,  # Reference line at 1
  xlim = c(0.64, 1.36),  # X-axis limits
  ticks_at = c(0.64, 0.76, 0.88, 1, 1.12, 1.24, 1.36),  # Tick marks on X-axis
  theme = tm  # Apply the theme
)

plot3

#750 1550

# Heatmap ----

library(ggplot2)
library(reshape2)

data <- read.csv(file.path(raw_dir, "interactions.csv"))
colnames(data) <- c("Coeffect", "Pvalue", "Genetic Risk", "Dietary Quality Indices")

# Format coeffect values: Add '*' if P < 0.05
data$Coeffect_Label <- ifelse(data$Pvalue < 0.05, paste0(round(data$Coeffect, 3), "*"), round(data$Coeffect, 3))

# Reshape data for ggplot2
data_melted <- data[, c("Genetic Risk", "Dietary Quality Indices", "Coeffect", "Coeffect_Label")]
colnames(data_melted) <- c("Genetic Risk", "Dietary Quality Indices", "Coeffect", "Label")

# Plot heatmap
ggplot(data_melted, aes(y = `Dietary Quality Indices`, x = `Genetic Risk`, fill = Coeffect)) +
  geom_tile() +
  geom_text(aes(label = Label), color = "black", size = 4) +  # Increased text size in tiles
  scale_fill_gradient2(low = "#0f86a9", mid = "white", high = "#FC8452", midpoint = 0) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 11, face = "bold"),  # Increase x-axis label size
    axis.text.y = element_text(size = 11, face = "bold"),  # Increase y-axis label size
    axis.title.x = element_text(size = 12, face = "bold"),  # Increase x-axis title size
    axis.title.y = element_text(size = 12, face = "bold")   # Increase y-axis title size
  ) +
  labs(y = "Dietary Quality Indices", x = "Genetic Risk", fill = "Coeffect")

# Save the plot as a PNG file
ggsave(file.path(figure_dir, "heatmap.coeffects.png"), width = 10, height = 8, dpi = 300)

# Indices ----
library(ggplot2)
library(dplyr)

dat <- data.frame(
  index = c(
    rep("EWS", 3),
    rep("aMED", 3),
    rep("PDI", 3),
    rep("hPDI", 3),
    rep("uPDI", 3)
  ),
  quartile = rep(c("Q2", "Q3", "Q4"), 5),
  HR = c(
    1.004, 0.986, 1.127,
    1.036, 0.982, 1.148,
    0.936, 0.912, 0.806,
    1.110, 1.124, 1.123,
    0.940, 0.946, 1.039
  ),
  LCL = c(
    0.837, 0.810, 0.930,
    0.877, 0.787, 0.913,
    0.781, 0.756, 0.651,
    0.921, 0.926, 0.914,
    0.775, 0.779, 0.853
  ),
  UCL = c(
    1.204, 1.199, 1.365,
    1.223, 1.227, 1.443,
    1.123, 1.101, 0.997,
    1.336, 1.365, 1.381,
    1.141, 1.149, 1.267
  )
)

dat <- dat %>%
  mutate(
    label = paste(index, quartile),
    label = factor(label, levels = rev(label)),
    index = factor(index, levels = c("EWS", "aMED", "PDI", "hPDI", "uPDI"))
  )

cols <- c(
  "EWS"  = "#E64B35",
  "aMED" = "#4DBBD5",
  "PDI"  = "#00A087",
  "hPDI" = "#3C5488",
  "uPDI" = "#F39B7F"
)

ggplot(dat, aes(x = HR, y = label, colour = index)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey45") +
  geom_errorbarh(aes(xmin = LCL, xmax = UCL), height = 0.18, linewidth = 0.8) +
  geom_point(size = 3.4) +
  scale_colour_manual(values = cols) +
  scale_x_continuous(
    limits = c(0.55, 1.50),
    breaks = seq(0.6, 1.5, 0.1)
  ) +
  labs(
    x = "Hazard Ratio (95% CI)",
    y = NULL,
    colour = "Dietary index"
  ) +
  theme_classic(base_size = 14) +
  theme(
    axis.title.x = element_text(face = "bold", size = 14),
    axis.text.y = element_text(size = 11),
    legend.position = "right"
  )

# Components ----
library(ggplot2)
library(dplyr)

dat <- data.frame(
  component = c(
    "Less healthy plant components",
    "Meat components",
    "Coffee and tea",
    "Refined grains",
    "Sweets and desserts",
    "Egg"
  ),

  HR = c(
    1.036,
    1.027,
    0.945,
    1.097,
    1.086,
    1.072
  ),

  LCL = c(
    1.015,
    1.002,
    0.893,
    1.032,
    1.030,
    1.012
  ),

  UCL = c(
    1.057,
    1.052,
    1.000,
    1.165,
    1.144,
    1.136
  )
)

dat <- dat %>%
  mutate(
    direction = ifelse(HR < 1,
                       "Protective",
                       "Risk"),

    component = factor(
      component,
      levels = rev(component)
    )
  )

cols <- c(
  "Protective" = "#00A087",
  "Risk" = "#E64B35"
)

ggplot(
  dat,
  aes(
    x = HR,
    y = component,
    colour = direction
  )
) +

  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    colour = "grey50"
  ) +

  geom_errorbarh(
    aes(
      xmin = LCL,
      xmax = UCL
    ),
    height = 0.18,
    linewidth = 1
  ) +

  geom_point(
    size = 4
  ) +

  scale_colour_manual(
    values = cols
  ) +

  scale_x_continuous(
    limits = c(0.85, 1.20),
    breaks = seq(0.85,1.20,0.05)
  ) +

  labs(
    x = "Hazard Ratio (95% CI)",
    y = NULL,
    colour = NULL
  ) +

  theme_classic(base_size = 14) +

  theme(
    axis.title.x = element_text(
      face = "bold",
      size = 14
    ),

    axis.text.y = element_text(
      size = 11,
      face = "bold"
    ),

    legend.position = "top"
  )

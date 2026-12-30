# 04_survival_and_covariates.R

# Use the scoring population from script 03.
# Follow up dates ----
endtime <- read.csv(file.path(raw_dir, "check the name of different sets.csv"))
# Step 1: Convert ISO datetime strings to Date format (keep only the date)
endtime <- endtime %>%
  mutate(across(starts_with("When.diet.questionnaire.completed"),
                ~ as.Date(.x, format = "%Y-%m-%dT%H:%M:%OSZ")))

# Step 2: Calculate the latest (most recent) non-NA date across the 5 time points
endtime$Latest_Diet_Date <- apply(endtime[, c("When.diet.questionnaire.completed...Instance.0",
                                              "When.diet.questionnaire.completed...Instance.1",
                                              "When.diet.questionnaire.completed...Instance.2",
                                              "When.diet.questionnaire.completed...Instance.3",
                                              "When.diet.questionnaire.completed...Instance.4")],
                                   1, function(row) {
                                     if (all(is.na(row) | row == "")) {
                                       return(NA)
                                     } else {
                                       return(max(row, na.rm = TRUE))
                                     }
                                   })
endtime$Date.of.death...Instance.0 <- as.Date(endtime$Date.of.death...Instance.0, format = "%d/%m/%Y")
endtime$Latest_Diet_Date <- as.Date(endtime$Latest_Diet_Date, origin = "1970-01-01")

# Main follow up ----
# Convert the 'group' column to a factor with specified levels
dietaryscore <- dietaryscore.all[!dietaryscore.all$Participant.ID %in% excluded_ids, ]
dietaryscore$group <- factor(dietaryscore$group, levels = c("non-psoriasis", "psoriasis"))

# Add a new column 'event' indicating the presence of psoriasis (1) or not (0)
dietaryscore <- dietaryscore %>%
  mutate(event = ifelse(group == "psoriasis", 1, 0))

# Load data related to psoriasis incidence and format date columns
filtered.incidence <- read.csv(file.path(derived_dir, "basic files/4907incidence.csv"))
filtered.incidence <- merge(filtered.incidence, endtime, by = "Participant.ID")
filtered.incidence$Date.L40.first.reported..psoriasis. <- as.Date(filtered.incidence$Date.L40.first.reported..psoriasis., format = "%Y-%m-%d")

# Calculate survival time from the last WebQ to the first reported psoriasis date
filtered.incidence <- filtered.incidence %>%
  mutate(
    end_time = pmin(Date.L40.first.reported..psoriasis., Date.of.death...Instance.0, na.rm = TRUE),
    survival.time = interval(Latest_Diet_Date, end_time) / years(1)
  ) %>%
  filter(survival.time > 0)

# Load control group data and merge with non-psoriasis baseline characteristics
filtered.control <- read.csv(file.path(derived_dir, "basic files/484895control.csv"))
filtered.control <- merge(filtered.control, endtime, by = "Participant.ID")

# Calculate survival time for control participants from the last WebQ
filtered.control <- filtered.control %>%
  mutate(
    end_time = pmin(as.Date("2023-10-12"), Date.of.death...Instance.0, na.rm = TRUE),
    survival.time = interval(Latest_Diet_Date, end_time) / years(1)
  ) %>%
  filter(survival.time > 0)

# Combine survival times from both incidence and control groups into one dataset
survivaltime <- rbind(filtered.incidence[, c("Participant.ID", "survival.time")], filtered.control[, c("Participant.ID", "survival.time")])

# Merge dietary scores dataset with survival times based on 'Participant.ID'
participants.recall.over2 <- read.csv(file.path(raw_dir, "24hr/participants.recall.over2.csv"))
dietaryscorewithst <- merge(dietaryscore, survivaltime, by = "Participant.ID")
dietaryscorewithst <- dietaryscorewithst %>% filter(Participant.ID %in% participants.recall.over2$Participant.ID)

if (analysis_name == "main") {
  write.csv(dietaryscorewithst, file.path(derived_dir, "24hr/dietaryscorewithst.csv"), row.names = FALSE)
}

# Covariates ----
# Load demographic data for participants with psoriasis
p.baseline <- read.csv(file.path(raw_dir, "basic files/demographics.csv")) %>%
  filter(Participant.ID %in% dietaryscorewithst$Participant.ID)
p.baseline <- p.baseline[, c(1,2,3, 16)]
white <- c("White", "British", "Irish", "Any other white background")
mixed <- c("White and Black Caribbean", "White and Black African", "White and Asian", "Mixed", "Any other mixed background")
south.asian <- c("Indian", "Pakistani", "Bangladeshi", "Asian or Asian British", "Any other Asian background")
east.asian <- "Chinese"
black <- c("Caribbean", "African", "Black or Black British", "Any other Black background")
other.ethnic.group <- "Other ethnic group"
missing <- c("Do not know", "Prefer not to answer", "")

p.baseline <- p.baseline %>%
  mutate(
    Ethnic.background = case_when(
      p.baseline$Ethnic.background...Instance.0 %in% white ~ "White",
      p.baseline$Ethnic.background...Instance.0 %in% mixed ~ "Mixed",
      p.baseline$Ethnic.background...Instance.0 %in% south.asian ~ "South Asian",
      p.baseline$Ethnic.background...Instance.0 %in% east.asian ~ "East Asian",
      p.baseline$Ethnic.background...Instance.0 %in% black ~ "Black",
      p.baseline$Ethnic.background...Instance.0 %in% other.ethnic.group ~ "Other ethnic group",
      TRUE ~ NA
  ))

IMD <- read.csv(file.path(derived_dir, "basic files/IMD.csv")) %>%
  filter(Participant.ID %in% dietaryscorewithst$Participant.ID)

p.baseline <- merge(p.baseline, IMD, by = "Participant.ID")

dietaryscorewithbaseline <- merge(dietaryscorewithst, p.baseline, by = "Participant.ID")

# Load lifestyle data for participants with and without psoriasis
p.lifestyle <- read.csv(file.path(raw_dir, "basic files/healthandlifestyle.csv")) %>%
  filter(Participant.ID %in% dietaryscorewithst$Participant.ID)
p.lifestyle <- p.lifestyle[, c(1, 4,5, 12, 71:72, 85, 87, 88)]

# Rename the BMI column to a simpler name
names(p.lifestyle)[names(p.lifestyle) == "Body.mass.index..BMI....Instance.0.participant...p21001_i0."] <- "BMI"

dietaryscorewithlifestyle <- merge(dietaryscorewithbaseline, p.lifestyle, by = "Participant.ID")

# Load comorbidity data for participants with and without psoriasis
p.comorbid <- read.csv(file.path(derived_dir, "basic files/comorbidity.number.csv"))%>%
  filter(Participant.ID %in% dietaryscorewithst$Participant.ID)
p.comorbid <- p.comorbid[, c(1, 155, 156)]
supplements <- read.csv(file.path(derived_dir, "basic files/supplements.csv"), header = T) %>%
  filter(Participant.ID %in% dietaryscorewithst$Participant.ID)

need <- merge(p.comorbid, supplements[, c(1,6)], by = "Participant.ID")
# Merge lifestyle data with the existing dataset
dietaryscorewithcomorbid <- merge(dietaryscorewithlifestyle, need, by = "Participant.ID")
AQI <- read.csv(file.path(derived_dir, "basic files/AQI.csv"))%>%
  filter(Participant.ID %in% dietaryscorewithst$Participant.ID)
dietaryscorewithaqi <- merge(dietaryscorewithcomorbid, AQI[, c(1,9)], by = "Participant.ID")

PRS <- read.csv(file.path(raw_dir, "basic files/PRS.csv")) %>%
  filter(Participant.ID %in% dietaryscorewithst$Participant.ID)
dietaryscorewithhealth <- merge(dietaryscorewithaqi, PRS, by = "Participant.ID")
dietaryscorewithhealth <- merge(endtime[, c(3,9)], dietaryscorewithhealth, by = "Participant.ID")
dietaryscorewithhealth <- dietaryscorewithhealth %>%
  mutate(
    Number.of.diet.questionnaires.completed = factor(
      if_else(Number.of.diet.questionnaires.completed == 1,
              "level1",
              "level2"),
      levels = c("level1", "level2")
    ),

    multimorbidity = factor(
      case_when(
        multimorbidity == 0 ~ "level0",
        multimorbidity == 1 ~ "level1",
        multimorbidity >= 2 ~ "level2"
      ),
      levels = c("level0", "level1", "level2")
    )
  )

p.24h.nutrients.average <- read.csv(file.path(derived_dir, "24hr/average 24hrecall nutrients.csv"))
dietaryscorewithhealth <- merge(p.24h.nutrients.average[, c(1, 14)], dietaryscorewithhealth, by = "Participant.ID")
dietaryscorewithhealth <- dietaryscorewithhealth[, c(1, 4:100, 2:3, 101:131)]

# Convert IPAQ activity group to a factor with specified levels, excluding blank entries
dietaryscorewithhealth$IPAQ.activity.group...Instance.0 <- factor(dietaryscorewithhealth$IPAQ.activity.group...Instance.0, levels = c("low", "moderate", "high", ""))

# Step 1: Replace "" and "Prefer not to answer" with "Missing"
dietaryscorewithhealth$Smoking.status...Instance.0[
  dietaryscorewithhealth$Smoking.status...Instance.0 %in% c("", "Prefer not to answer")
] <- "Missing"

# Retain the notebook factor levels. Unlisted values become NA.
dietaryscorewithhealth$Smoking.status...Instance.0 <- factor(
  dietaryscorewithhealth$Smoking.status...Instance.0,
  levels = c("Never", "Previous", "Current")
)

# Step 1: Replace "" and "Prefer not to answer" with "Missing"
dietaryscorewithhealth$Alcohol.drinker.status...Instance.0[
  dietaryscorewithhealth$Alcohol.drinker.status...Instance.0 %in% c("", "Prefer not to answer")
] <- "Missing"

# Retain the notebook factor levels. Unlisted values become NA.
dietaryscorewithhealth$Alcohol.drinker.status...Instance.0 <- factor(
  dietaryscorewithhealth$Alcohol.drinker.status...Instance.0,
  levels = c("Never", "Previous", "Current")
)

# Step 1: Replace "" and "Prefer not to answer" with "Missing"
dietaryscorewithhealth$Alcohol.intake.frequency....Instance.0[
  dietaryscorewithhealth$Alcohol.intake.frequency....Instance.0 %in% c("", "Prefer not to answer")
] <- "Missing"

# Retain the notebook factor levels. Unlisted values become NA.
dietaryscorewithhealth$Alcohol.intake.frequency....Instance.0 <- factor(dietaryscorewithhealth$Alcohol.intake.frequency....Instance.0, levels = c("Never", "Special occasions only", "One to three times a month", "Once or twice a week", "Three or four times a week", "Daily or almost daily"))

# Convert MET minutes
dietaryscorewithhealth$Summed.MET.minutes.per.week.for.all.activity...Instance.0 <-
  as.numeric(dietaryscorewithhealth$Summed.MET.minutes.per.week.for.all.activity...Instance.0)

valid_MET <- dietaryscorewithhealth$Summed.MET.minutes.per.week.for.all.activity...Instance.0
quantile_breaks <- unique(quantile(valid_MET, probs = seq(0, 1, 0.2), na.rm = TRUE))

MET_quintiles <- cut(
  valid_MET,
  breaks = quantile_breaks,
  include.lowest = TRUE,
  labels = paste0("Q", 1:5)
)

MET_quintiles <- as.character(MET_quintiles)
MET_quintiles[is.na(MET_quintiles)] <- "Missing"
dietaryscorewithhealth$MET.Quintiles <- factor(MET_quintiles, levels = c(paste0("Q", 1:5)))

# Step 1: Create BMI category for non-missing values
dietaryscorewithhealth$BMI.Category <- cut(
  dietaryscorewithhealth$BMI,
  breaks = c(-Inf, 24.9, 29.9, Inf),
  labels = c("0\u201324.9", "25.0\u201329.9", "\u226530"),
  include.lowest = TRUE
)

# Step 2: Convert to character to allow adding "Missing"
dietaryscorewithhealth$BMI.Category <- as.character(dietaryscorewithhealth$BMI.Category)

# Step 3: Replace NA with "Missing"
dietaryscorewithhealth$BMI.Category[is.na(dietaryscorewithhealth$BMI.Category)] <- "Missing"

# Step 4: Convert back to factor and set desired level order
dietaryscorewithhealth$BMI.Category <- factor(
  dietaryscorewithhealth$BMI.Category,
  levels = c("0\u201324.9", "25.0\u201329.9", "\u226530")
)

prs_cut <- cut(
  dietaryscorewithhealth$Standard.PRS.for.psoriasis..PSO.,
  breaks = quantile(dietaryscorewithhealth$Standard.PRS.for.psoriasis..PSO., probs = c(0, 1/3, 2/3, 1), na.rm = TRUE),
  include.lowest = TRUE,
  labels = c("Low", "Medium", "High")
)

prs_cut <- as.character(prs_cut)
prs_cut[is.na(prs_cut)] <- "Missing"

dietaryscorewithhealth$PRS.tertile <- factor(prs_cut, levels = c("Low", "Medium", "High"))

age_cut <- cut(
  dietaryscorewithhealth$Age.at.recruitment,
  breaks = c(40, 50, 60, 70),  # adjust if needed
  include.lowest = TRUE,
  right = FALSE,
  labels = c("40\u201349", "50\u201359", "60\u201369")
)

age_cut <- as.character(age_cut)
age_cut[is.na(age_cut)] <- "Missing"

dietaryscorewithhealth$Age.group <- factor(age_cut, levels = c("40\u201349", "50\u201359", "60\u201369"))

imd_cut <- cut(
  as.numeric(dietaryscorewithhealth$Z.Combined.IMD),
  breaks = quantile(dietaryscorewithhealth$Z.Combined.IMD, probs = seq(0, 1, 0.25), na.rm = TRUE),
  include.lowest = TRUE,
  labels = c("Q1", "Q2", "Q3", "Q4")
)

imd_cut <- as.character(imd_cut)
imd_cut[is.na(imd_cut)] <- "Missing"

dietaryscorewithhealth$IMD.quartile <- factor(imd_cut, levels = c("Q1", "Q2", "Q3", "Q4"))

# Convert back to factor with desired order
dietaryscorewithhealth$AQI.Category <- factor(dietaryscorewithhealth$AQI, levels = c("1", "2"))

dietaryscorewithhealth[, 98:137][dietaryscorewithhealth[, 98:137] == ""] <- NA

rm(dietaryscorewithbaseline)
rm(dietaryscorewithlifestyle)
rm(dietaryscorewithaqi)
rm(dietaryscorewithcomorbid)
rm(IMD)
rm(need)
rm(p.baseline)
rm(p.comorbid)
rm(p.lifestyle)
rm(AQI)
rm(supplements)
 
# Check the analysis sample ----
stopifnot(!anyDuplicated(dietaryscorewithhealth$Participant.ID),
          !anyNA(dietaryscorewithhealth$event),
          all(dietaryscorewithhealth$survival.time > 0))
table(dietaryscorewithhealth$group, useNA = "ifany")

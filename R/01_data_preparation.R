# 01_data_preparation.R

# Incident cases and controls ----
# Identify incidence
incidence <- read.csv(file.path(raw_dir, "basic files/longitudinal incidence.csv"))
# Convert dates to Date format in R
incidence$Date.of.attending.assessment.centre...Instance.0 <- as.Date(incidence$Date.of.attending.assessment.centre...Instance.0, format = "%Y-%m-%d")
incidence$Date.L40.first.reported..psoriasis. <- as.Date(incidence$Date.L40.first.reported..psoriasis., format = "%Y-%m-%d")
summary(incidence$Date.of.attending.assessment.centre...Instance.0)
summary(incidence$Date.L40.first.reported..psoriasis.)

# Filter ones after first visit without chronic infections + >= 2 24hr recalls
filtered.incidence <- incidence %>%
  filter(Date.L40.first.reported..psoriasis. > Date.of.attending.assessment.centre...Instance.0,
         Source.of.report.of.B20..human.immunodeficiency.virus..hiv..disease.resulting.in.infectious.and.parasitic.diseases. == "",
         Source.of.report.of.B18..chronic.viral.hepatitis. == "",
         is.na(Source.of.report.of.B21..human.immunodeficiency.virus..hiv..disease.resulting.in.malignant.neoplasms.),
         is.na(Source.of.report.of.B22..human.immunodeficiency.virus..hiv..disease.resulting.in.other.specified.diseases.),
         Source.of.report.of.B23..human.immunodeficiency.virus..hiv..disease.resulting.in.other.conditions. == "",
         Source.of.report.of.B24..unspecified.human.immunodeficiency.virus..hiv..disease. == "",
         Number.of.diet.questionnaires.completed >= 2)

# Filter ones after first visit without chronic infections
filtered.incidencewith2dietaryrecall <- incidence %>%
  filter(Date.L40.first.reported..psoriasis. > Date.of.attending.assessment.centre...Instance.0,
         Source.of.report.of.B20..human.immunodeficiency.virus..hiv..disease.resulting.in.infectious.and.parasitic.diseases. == "",
         Source.of.report.of.B18..chronic.viral.hepatitis. == "",
         is.na(Source.of.report.of.B21..human.immunodeficiency.virus..hiv..disease.resulting.in.malignant.neoplasms.),
         is.na(Source.of.report.of.B22..human.immunodeficiency.virus..hiv..disease.resulting.in.other.specified.diseases.),
         Source.of.report.of.B23..human.immunodeficiency.virus..hiv..disease.resulting.in.other.conditions. == "",
         Source.of.report.of.B24..unspecified.human.immunodeficiency.virus..hiv..disease. == "")

write.csv(filtered.incidence, file.path(derived_dir, "basic files/1087incidence.csv"), row.names = FALSE)
write.csv(filtered.incidencewith2dietaryrecall, file.path(derived_dir, "basic files/4907incidence.csv"), row.names = FALSE)

# Identify control
control <- read.csv(file.path(raw_dir, "basic files/longitudinal control.csv"))

# change "" to NA
control[] <- lapply(control[], function(x) {
  x[x == ""] <- NA
  return(x)})

# Filter ones after first visit without chronic infections + >= 2 24hr recalls
filtered.control <- control %>%
  filter(is.na(Source.of.report.of.B20..human.immunodeficiency.virus..hiv..disease.resulting.in.infectious.and.parasitic.diseases.),
         is.na(Source.of.report.of.B18..chronic.viral.hepatitis.),
         is.na(Source.of.report.of.B21..human.immunodeficiency.virus..hiv..disease.resulting.in.malignant.neoplasms.),
         is.na(Source.of.report.of.B22..human.immunodeficiency.virus..hiv..disease.resulting.in.other.specified.diseases.),
         is.na(Source.of.report.of.B23..human.immunodeficiency.virus..hiv..disease.resulting.in.other.conditions.),
         is.na(Source.of.report.of.B24..unspecified.human.immunodeficiency.virus..hiv..disease.),
         Number.of.diet.questionnaires.completed >= 2)

# Filter ones after first visit without chronic infections
filtered.controlwith2dietaryrecall <- control %>%
  filter(is.na(Source.of.report.of.B20..human.immunodeficiency.virus..hiv..disease.resulting.in.infectious.and.parasitic.diseases.),
         is.na(Source.of.report.of.B18..chronic.viral.hepatitis.),
         is.na(Source.of.report.of.B21..human.immunodeficiency.virus..hiv..disease.resulting.in.malignant.neoplasms.),
         is.na(Source.of.report.of.B22..human.immunodeficiency.virus..hiv..disease.resulting.in.other.specified.diseases.),
         is.na(Source.of.report.of.B23..human.immunodeficiency.virus..hiv..disease.resulting.in.other.conditions.),
         is.na(Source.of.report.of.B24..unspecified.human.immunodeficiency.virus..hiv..disease.))

write.csv(filtered.control, file.path(derived_dir, "basic files/122647control.csv"), row.names = FALSE)
write.csv(filtered.controlwith2dietaryrecall, file.path(derived_dir, "basic files/484895control.csv"), row.names = FALSE)

# Demographics ----
touchscreen.signoff <- read.csv(file.path(raw_dir, "basic files/checkFFQ.csv"), header = T)

# Number of invalid ffq:
sum(is.na(touchscreen.signoff$Touchscreen.sign.off.timestamp...Instance.0))

demographics <- read.csv(file.path(raw_dir, "basic files/demographics.csv"))
filtered.incidencewith2dietaryrecall <- read.csv(file.path(derived_dir, "basic files/4907incidence.csv"))
filtered.controlwith2dietaryrecall <- read.csv(file.path(derived_dir, "basic files/484895control.csv"))
included.participants <- rbind(filtered.incidencewith2dietaryrecall[1:2], filtered.controlwith2dietaryrecall[1:2])

# Create new merged employment
demographics$merged.employment <- demographics$Current.employment.status...corrected...Instance.0

# Replace empty with NA
demographics$merged.employment <- str_trim(demographics$Current.employment.status...corrected...Instance.0)
demographics$merged.employment[demographics$merged.employment == ""] <- NA

# If there is NA (empty in the corrected) replace with the original employment
demographics$merged.employment[is.na(demographics$merged.employment)] <-
  demographics$Current.employment.status...Instance.0[is.na(demographics$merged.employment)]

# Split the variables into separate rows in a new dataframe
employment <- demographics[,c(1,27)]

# Use gsub to remove unwanted characters like quotes and brackets
demographics$merged.employment <- gsub("\\[|\\]|\"", "", demographics$merged.employment)

# Separate the merged employment statuses into individual rows
employment <- demographics %>%
  tidyr::separate_rows(merged.employment, sep = ",")

# Separate into long list
employment <- employment %>%
  separate_rows(merged.employment,sep = "\\|")

# Count the number
employment.counts <- employment %>%
  filter(merged.employment != "") %>%
  count(merged.employment) %>%
  mutate(percentage = round(n / nrow(demographics) * 100, 2)) %>% na.omit()

print(employment.counts)

write.csv(employment, file.path(derived_dir, "basic files/employment.csv"), row.names = FALSE)

# Clean the qualifications column from unneeded characters and separate into rows
qualifications <- demographics[,c(1,15)]
qualifications <- qualifications %>%
  # remove unwanted characters
mutate(Qualifications = gsub("\\[|\\]|\"", "", Qualifications...Instance.0)) %>%
  # separate based on '|
separate_rows(Qualifications, sep = "\\|")

# Count each unique qualification and calculate the percentage
category.counts <- qualifications %>%
  filter(Qualifications != "") %>%
  count(Qualifications) %>%
  mutate(percentage = round(n / nrow(demographics) * 100, 2)) %>% na.omit()

print(category.counts)

# Define a hierarchy of qualifications from highest to lowest
qual.hierarchy <- c("College or University degree", "A levels/AS levels or equivalent",
                    "O levels/GCSEs or equivalent", "CSEs or equivalent",
                    "NVQ or HND or HNC or equivalent", "Other professional qualifications eg: nursing, teaching",
                    "Prefer not to answer", "None of the above")

# Factor the elements
qualifications$Qualifications <- factor(qualifications$Qualifications, levels = qual.hierarchy, ordered = TRUE)

# Create a new column for the highest qualification
highest.qualifications <- qualifications %>%
  group_by(Participant.ID) %>%
  slice_min(order_by = Qualifications, with_ties = FALSE)%>%
  ungroup() %>%
  rename(highest.qualifications = Qualifications)

print(head(demographics$Qualifications...Instance.0,20))
print(head(highest.qualifications$highest.qualifications,20))

write.csv(qualifications, file.path(derived_dir, "basic files/education.csv"), row.names = FALSE)

# Split the variables into separate rows and saved in a new dataframe
disability <- demographics[,c(1,17)]
# Rename variable
names(disability) <- c("ID", "disab")

# Splitting the disability entries using regular expressions to handle extra spaces
disability <- disability %>%
  mutate(disab = gsub("\\[|\\]|\"", "", disab)) %>%
  separate_rows(disab, sep = "\\s*,\\s*") %>%
  separate_rows(disab,sep = "\\|")

disability$disab <- str_trim(disability$disab)
disability$disab[disability$disab == ""] <- NA

# Count the number of occurrences of each category
disability.counts <- disability %>%
  count(disab) %>%
  mutate(percentage = round(n / nrow(demographics) * 100, 2)) %>% na.omit()

print(disability.counts)

# Select variables to use
vars <- c("Age.at.recruitment", "Sex", "Ethnic.background...Instance.0",
          "Townsend.deprivation.index.at.recruitment",
          "Average.total.household.income.before.tax...Instance.0",
          "Private.healthcare...Instance.0",
          "Time.spend.outdoors.in.summer...Instance.0",
          "Nitrogen.dioxide.air.pollution..2010",
          "Particulate.matter.air.pollution..pm10...2010",
          "Particulate.matter.air.pollution..pm2.5...2010",
          "Particulate.matter.air.pollution.2.5.10um..2010")

# Replace "" with NA in all columns
demographics[] <- lapply(demographics, function(x) ifelse(x == "", NA, x))

# Define numeric columns to convert
numeric.vars <- c("Age.at.recruitment",
                  "Townsend.deprivation.index.at.recruitment",
                  "Time.spend.outdoors.in.summer...Instance.0",
                  "Nitrogen.dioxide.air.pollution..2010",
                  "Particulate.matter.air.pollution..pm10...2010",
                  "Particulate.matter.air.pollution..pm2.5...2010",
                  "Particulate.matter.air.pollution.2.5.10um..2010")

# Convert only the selected numeric columns to numeric
demographics[numeric.vars] <- lapply(demographics[numeric.vars], as.numeric)
str(demographics)

# Use regular expression to format the Ethnic background
demographics$Ethnic.background...Instance.0 <- gsub("^\\[\"|\"\\]$", "", demographics$Ethnic.background...Instance.0)

# Describe with tableone()
p.description.baseline <- CreateTableOne(data = demographics,
                                         vars = vars,
                                         factorVars = c(
                                           "Sex",
                                           "Ethnic.background...Instance.0",
                                           "Average.total.household.income.before.tax...Instance.0",
                                           "Private.healthcare...Instance.0"))

print(p.description.baseline, catDigits = 2)

# Count missing data in each variables
missing.counts <- colSums(is.na(demographics))

print(missing.counts)

demographics <- demographics %>%
  filter(Participant.ID %in% c(filtered.controlwith2dietaryrecall$Participant.ID,
                               filtered.incidencewith2dietaryrecall$Participant.ID))

# Create the Combined.IMD column
demographics$Combined.IMD <- ifelse(
  !is.na(demographics$Index.of.Multiple.Deprivation..England.), demographics$Index.of.Multiple.Deprivation..England.,
  ifelse(
    !is.na(demographics$Index.of.Multiple.Deprivation..Scotland.), demographics$Index.of.Multiple.Deprivation..Scotland.,
    demographics$Index.of.Multiple.Deprivation..Wales.
  )
)

# Create the Source column
demographics$Source <- ifelse(
  !is.na(demographics$Index.of.Multiple.Deprivation..England.), "England",
  ifelse(
    !is.na(demographics$Index.of.Multiple.Deprivation..Scotland.), "Scotland",
    ifelse(
      !is.na(demographics$Index.of.Multiple.Deprivation..Wales.), "Wales",
      NA
    )
  )
)

demographics <- demographics %>%
  group_by(Source) %>%
  mutate(Z.Combined.IMD = scale(Combined.IMD, center = TRUE, scale = TRUE)[,1]) %>%
  ungroup()

write.csv(demographics[, c(1, 28, 29)], file.path(derived_dir, "basic files/IMD.csv"), row.names = FALSE)

# Air quality ----
AQI <- demographics[, c(1, 23:26)]

# Defining the breakpoints according to UK DAQI standards
DAQI.breakpoints <- list(
  NO2. = data.frame(lower = c(0, 68, 135, 201, 268, 335, 401, 468, 535, 601),
                      upper = c(67, 134, 200, 267, 334, 400, 467, 534, 600, Inf),
                      Index = 1:10),
  PM25 = data.frame(lower = c(0, 12, 24, 36, 42, 48, 54, 59, 65, 71),
                        upper = c(11, 23, 35, 41, 47, 53, 58, 64, 70, Inf),
                        Index = 1:10),
  PM10 = data.frame(lower = c(0, 17, 34, 51, 59, 67, 76, 84, 92, 101),
                        upper = c(16, 33, 50, 58, 66, 75, 83, 91, 100, Inf),
                        Index = 1:10)
)

# Function to calculate DAQI index based on UK breakpoints
calculate.DAQI <- function(concentration, pollutant.breakpoints) {
   if (is.na(concentration)) {
    return(NA)
  }

  for (i in 1:nrow(pollutant.breakpoints)) {
    if (concentration >= pollutant.breakpoints$lower[i] &&
        concentration <= pollutant.breakpoints$upper[i]) {
      return(pollutant.breakpoints$Index[i])
    }
  }
  return(NA)  # Return NA if concentration is out of range
}

# Calculate DAQI index for each pollutant
AQI$DAQI.NO2 <- sapply(AQI$Nitrogen.dioxide.air.pollution..2010, calculate.DAQI, pollutant.breakpoints = DAQI.breakpoints$NO2)
AQI$DAQI.PM25 <- sapply(AQI$Particulate.matter.air.pollution..pm2.5...2010, calculate.DAQI, pollutant.breakpoints = DAQI.breakpoints$PM25)
AQI$DAQI.PM10 <- sapply(AQI$Particulate.matter.air.pollution..pm10...2010, calculate.DAQI, pollutant.breakpoints = DAQI.breakpoints$PM10)

# Convert NA to "missing" in DAQI columns

# Calculate the overall AQI (maximum index among pollutants)
AQI$AQI <- apply(AQI[, c("DAQI.NO2", "DAQI.PM25", "DAQI.PM10")], 1, function(row) {
  val <- max(row, na.rm = TRUE)
  if (all(is.na(row))) {
    return("missing")
  } else {
    return(val)
  }
})
AQI <- AQI[!apply(AQI, 1, function(row) any(is.infinite(row))), ]

write.csv(AQI, file.path(derived_dir, "basic files/AQI.csv"), row.names = FALSE)

# Health ----
health.status <- read.csv(file.path(raw_dir, "basic files/healthandlifestyle.csv"))

# Merge manual and automated readings for pulse, diastolic and systolic blood pressure
# Set up new dataframe to save anthropometry data
health.anthropometry <- data.frame(matrix(ncol = 56, nrow = nrow(health.status)))
health.anthropometry[,1:56] <- health.status[, c(1:55, 68)]
names(health.anthropometry) <- names(health.status[, c(1:55, 68)])

# Merge the reading and save into new dataframe
health.status$Systolic.blood.pressure.a0 <- ifelse(
  is.na(health.status$Systolic.blood.pressure..automated.reading...Instance.0...Array.0),
  health.status$Systolic.blood.pressure..manual.reading...Instance.0...Array.0,
  health.status$Systolic.blood.pressure..automated.reading...Instance.0...Array.0)

health.status$Systolic.blood.pressure.a1 <- ifelse(
  is.na(health.status$Systolic.blood.pressure..automated.reading...Instance.0...Array.1),
  health.status$Systolic.blood.pressure..manual.reading...Instance.0...Array.1,
  health.status$Systolic.blood.pressure..automated.reading...Instance.0...Array.1)

health.status$Diastolic.blood.pressure.a0 <- ifelse(
  is.na(health.status$Diastolic.blood.pressure..automated.reading...Instance.0...Array.0),
  health.status$Diastolic.blood.pressure..manual.reading...Instance.0...Array.0,
  health.status$Diastolic.blood.pressure..automated.reading...Instance.0...Array.0)

health.status$Diastolic.blood.pressure.a1 <- ifelse(
  is.na(health.status$Diastolic.blood.pressure..automated.reading...Instance.0...Array.1),
  health.status$Diastolic.blood.pressure..manual.reading...Instance.0...Array.1,
  health.status$Diastolic.blood.pressure..automated.reading...Instance.0...Array.1)

health.status$Pulse.rate.a0 <- ifelse(
  is.na(health.status$Pulse.rate..automated.reading...Instance.0...Array.0),
  health.status$Pulse.rate..during.blood.pressure.measurement....Instance.0...Array.0,
  health.status$Pulse.rate..automated.reading...Instance.0...Array.0)

health.status$Pulse.rate.a1 <- ifelse(
  is.na(health.status$Pulse.rate..automated.reading...Instance.0...Array.1),
  health.status$Pulse.rate..during.blood.pressure.measurement....Instance.0...Array.1,
  health.status$Pulse.rate..automated.reading...Instance.0...Array.1)

health.anthropometry$Systolic.blood.pressure.av <- (
  health.status$Systolic.blood.pressure.a0 +
    health.status$Systolic.blood.pressure.a1)/2

health.anthropometry$Diastolic.blood.pressure.av <- (
  health.status$Diastolic.blood.pressure.a0 +
    health.status$Diastolic.blood.pressure.a1)/2

health.anthropometry$Pulse.rate.av <- (
  health.status$Pulse.rate.a0 +
    health.status$Pulse.rate.a1)/2

# calculate LMR and NLR
health.anthropometry$LMR <- health.status$Lymphocyte.count...Instance.0/ health.status$Neutrophill.count...Instance.0
health.anthropometry$NLR <- health.status$Neutrophill.count...Instance.0/ health.status$Lymphocyte.count...Instance.0

# Display included names

write.csv(health.anthropometry, file.path(derived_dir, "basic files/health.csv"), row.names = FALSE)

health.anthropometry$LMR <- as.numeric(health.anthropometry$LMR)
health.anthropometry$NLR <- as.numeric(health.anthropometry$NLR)

# describe the health status
table.health.status <- CreateTableOne(data = health.anthropometry[,2:61],
                                      vars = names(health.anthropometry)[2:61],
                                      factorVars =names(health.anthropometry)[c(2:11, 56)])

print(table.health.status, quote = F, noSpaces = T, printToggle = F)
table.health.status

# Count the occurrences of missing values in each numeric column of data
health.blank.counts <- sapply(health.anthropometry[2:61], function(x) table(is.na(x)))

print(health.blank.counts)

# Lifestyle ----
# Supplements as new dataframe
supplements <- health.status[, c(1, 69, 70)]
head(supplements, 10)

# Function to extract items using regular expressions
extract_items <- function(x) {
  x <- as.character(x)
  lapply(x, function(s) {
    if (is.na(s) || s == "") return(character(0))
    items <- str_split(s, "\\|", simplify = FALSE)[[1]]
    items <- items[items != "None of the above"]
    items
  })
}

supplements <- supplements %>%
  mutate(
    Vitamin.and.mineral.supplements =
      extract_items(Vitamin.and.mineral.supplements...Instance.0),
    Mineral.and.other.dietary.supplements =
      extract_items(Mineral.and.other.dietary.supplements...Instance.0)
  )

vitamins <- c("Folic acid or Folate (Vit B9)", "Multivitamins +/- minerals",
              "Vitamin A", "Vitamin B", "Vitamin C", "Vitamin D", "Vitamin E")
minerals <- c("Calcium", "Iron", "Selenium", "Zinc")

supplements <- supplements %>%
  mutate(
    has_vitamins = map_lgl(Vitamin.and.mineral.supplements, ~ any(.x %in% vitamins)),
    has_minerals = map_lgl(Mineral.and.other.dietary.supplements, ~ any(.x %in% minerals)),
    has_fishoil  = map_lgl(Mineral.and.other.dietary.supplements, ~ "Fish oil (including cod liver oil)" %in% .x),
    Supplement.category = case_when(
      (has_vitamins | has_minerals) & has_fishoil ~ "Both",
      (has_vitamins | has_minerals) ~ "vitamins +/- minerals",
      has_fishoil ~ "Fish oil",
      TRUE ~ "None"
    )
  )

summary_table <- summary(supplements$Supplement.category)
print(summary_table)

write.csv(supplements[, c(1,6:9)], file.path(derived_dir, "basic files/supplements.csv"), row.names = FALSE)

lifestyle <- health.status[, c(1, 71:88)]
table.lifestyle <- CreateTableOne(data = lifestyle[,-1] ,
                                  vars = names(lifestyle)[-1],
                                  factorVars =names(lifestyle)[c(2,4:5,10:19)])

# Save the health status results
table.lifestyle.print <- print(table.lifestyle, quote = F, noSpaces = T, printToggle = F)

table.lifestyle.print

# Sleep duration has categories and a non-normal distribution

# Convert non-numeric to NA
sleep.duration <- as.numeric(lifestyle$Sleep.duration...Instance.0)

# Define breaks and labels for categories
# Breaks <- c(1, 4, 6, 9, Inf)
# Labels <- c("1-4", "5-6", "7-9", "10 and over")

breaks <- c(1,6,Inf)
labels <- c("1-6", "7 and over")

# Categorize sleep duration

sleep.categories <- cut(sleep.duration, breaks = breaks, labels = labels, include.lowest = TRUE)

table(sleep.categories)

print(sum(is.na(lifestyle$Summed.MET.minutes.per.week.for.all.activity...Instance.0)))

write.csv(lifestyle, file.path(derived_dir, "basic files/lifestyle.csv"), row.names = FALSE)

# Set sleeplessness to factors
sleeplessness <- as.factor(lifestyle$Sleeplessness...insomnia...Instance.0)

# Set missing data to NA
sleeplessness[sleeplessness== ""] <- NA

# Put into the same dataset
sleep.data <- data.frame(sleep.duration = sleep.duration, sleeplessness = sleeplessness)

#ANOVA
sleep.ANOVA <- aov(sleep.duration ~ sleeplessness, data = sleep.data)

# Calculate average sleep duration for each category
aggregate(sleep.duration ~ sleeplessness, data = sleep.data, FUN = mean)

# Conduct post-hoc analysis using Tukey's HSD
TukeyHSD(sleep.ANOVA)

medications <- read.csv(file.path(raw_dir, "basic files/medications.csv"))

medications <- medications %>%
  mutate(Combined.Medications = apply(dplyr::select(., starts_with("Treatment.medication.code")), 1, function(x) {
    x[x == "Free-text entry, unable to be coded"] <- NA
    unique.vals <- unique(na.omit(x[x != ""]))  # Remove empty strings and NAs, then find unique values
    paste(unique.vals, collapse = ";")          # Combine with ";"
  })) %>%
  mutate(Medication.Count = apply(dplyr::select(., starts_with("Treatment.medication.code")), 1, function(x) {
    length(unique(na.omit(x[x != ""])))          # Count unique medications
  }))

# Display result

medications$Medication.Count <- as.numeric(medications$Medication.Count)
medications$Medication.count.category <- cut(
  medications$Medication.Count,
  breaks = c(-Inf, 0, 3, 6, 9, Inf),
  labels = c("0", "1-3", "4-6", "7-9", ">=10"),
  include.lowest = TRUE
)

write.csv(medications[, c(1, 194:196)], file.path(derived_dir, "basic files/polypharmacy.csv"), row.names = FALSE)

# Comorbidity ----
# Load data
participants.recall.over1 <- read.csv(file.path(raw_dir, "24hr/participants.recall.over1.csv"))
comorbidity <- read.csv(file.path(raw_dir, "basic files/comorbidity.csv"), header = T)

# Convert all relevant columns to Date format
comorbidity[2:55] <- lapply(comorbidity[2:55], as.Date, format = "%Y-%m-%d")

# Apply condition to keep only dates <= Date.of.attending.assessment.centre.0
for (i in 2:50) {
  comorbidity[[i]] <- as.Date(ifelse(
    comorbidity[[i]] <= comorbidity$Date.of.attending.assessment.centre...Instance.0,
    as.character(comorbidity[[i]]),  # Convert to character to avoid coercion to numeric
    NA
  ), format = "%Y-%m-%d")
}

# 1.Cardiometabolic diseases
## hypertension
# For systolic blood pressure:
comorbidity$Systolic.blood.pressure.a0 <- ifelse(
    is.na(comorbidity$Systolic.blood.pressure..automated.reading...Instance.0...Array.0),
    comorbidity$Systolic.blood.pressure..manual.reading...Instance.0...Array.0,
    comorbidity$Systolic.blood.pressure..automated.reading...Instance.0...Array.0
)

comorbidity$Systolic.blood.pressure.a1 <- ifelse(
    is.na(comorbidity$Systolic.blood.pressure..automated.reading...Instance.0...Array.1),
    comorbidity$Systolic.blood.pressure..manual.reading...Instance.0...Array.1,
    comorbidity$Systolic.blood.pressure..automated.reading...Instance.0...Array.1
)

# For diastolic blood pressure:
comorbidity$Diastolic.blood.pressure.a0 <- ifelse(
    is.na(comorbidity$Diastolic.blood.pressure..automated.reading...Instance.0...Array.0),
    comorbidity$Diastolic.blood.pressure..manual.reading...Instance.0...Array.0,
    comorbidity$Diastolic.blood.pressure..automated.reading...Instance.0...Array.0
)

comorbidity$Diastolic.blood.pressure.a1 <- ifelse(
    is.na(comorbidity$Diastolic.blood.pressure..automated.reading...Instance.0...Array.1),
    comorbidity$Diastolic.blood.pressure..manual.reading...Instance.0...Array.1,
    comorbidity$Diastolic.blood.pressure..automated.reading...Instance.0...Array.1
)

# Average blood pressure from the two readings:
comorbidity$Systolic.blood.pressure.av <- (
    comorbidity$Systolic.blood.pressure.a0 +
    comorbidity$Systolic.blood.pressure.a1
) / 2

comorbidity$Diastolic.blood.pressure.av <- (
    comorbidity$Diastolic.blood.pressure.a0 +
    comorbidity$Diastolic.blood.pressure.a1
) / 2

# hypertension criteria
comorbidity$Hypertension <- ifelse(
  replace_na(comorbidity$Systolic.blood.pressure.av, 0) >= 140 |
    replace_na(comorbidity$Diastolic.blood.pressure.av, 0) >= 90 |
    !is.na(comorbidity$Date.I10.first.reported..essential..primary..hypertension.) |
    !is.na(comorbidity$Date.I11.first.reported..hypertensive.heart.disease.) |
    !is.na(comorbidity$Date.I12.first.reported..hypertensive.renal.disease.) |
    !is.na(comorbidity$Date.I13.first.reported..hypertensive.heart.and.renal.disease.),
  1, 0)

# angina pectoris and ischemic heart disease
comorbidity$Ischemic.heart.disease <- ifelse(
  !is.na(comorbidity$Date.I20.first.reported..angina.pectoris.) |
    !is.na(comorbidity$Date.I24.first.reported..other.acute.ischaemic.heart.diseases.) |
    !is.na(comorbidity$Date.I25.first.reported..chronic.ischaemic.heart.disease.),
  1, 0)

# myocardial infarction
comorbidity$Myocardial.infarction <- ifelse(
  !is.na(comorbidity$Date.I21.first.reported..acute.myocardial.infarction.) |
    !is.na(comorbidity$Date.I22.first.reported..subsequent.myocardial.infarction.) |
    !is.na(comorbidity$Date.I23.first.reported..certain.current.complications.following.acute.myocardial.infarction.) |
    !is.na(comorbidity$Date.of.myocardial.infarction),
  1, 0)

# stroke
comorbidity$Stroke <- ifelse(!is.na(comorbidity$Date.of.stroke), 1, 0)

# cardiac arrest
comorbidity$Cardiac.arrest <- ifelse(!is.na(comorbidity$Date.I46.first.reported..cardiac.arrest.), 1, 0)

# Arrhythmias
comorbidity$Arrhythmias <- ifelse(
  !is.na(comorbidity$Date.I47.first.reported..paroxysmal.tachycardia.) |
    !is.na(comorbidity$Date.I48.first.reported..atrial.fibrillation.and.flutter.) |
    !is.na(comorbidity$Date.I49.first.reported..other.cardiac.arrhythmias.),
  1, 0)

# heart failure
comorbidity$Heart.failure <- ifelse(!is.na(comorbidity$Date.I50.first.reported..heart.failure.), 1, 0)

# T2DM
comorbidity$T2DM <- ifelse(
  !is.na(comorbidity$Date.E10.first.reported..insulin.dependent.diabetes.mellitus.),
  1, 0)

# Dyslipidaemia
comorbidity$Dyslipidaemia <- ifelse(
  !is.na(comorbidity$Date.E78.first.reported..disorders.of.lipoprotein.metabolism.and.other.lipidaemias.) |
      replace_na(comorbidity$Cholesterol...Instance.0 / comorbidity$HDL.cholesterol...Instance.0, 0) >= 6 |
      replace_na(comorbidity$Triglycerides...Instance.0, 0) >= 2.3,
  1, 0)

# cardiometabolic disease
comorbidity$Cardiometabolic.disease <- ifelse(
  comorbidity$Hypertension == 1 |
  comorbidity$Ischemic.heart.disease == 1 |
  comorbidity$Myocardial.infarction == 1 |
  comorbidity$Stroke == 1 |
  comorbidity$Cardiac.arrest == 1 |
  comorbidity$Arrhythmias == 1 |
  comorbidity$Heart.failure == 1 |
  comorbidity$T2DM == 1 |
  comorbidity$Dyslipidaemia == 1,
  1,
  0
)

# 2. respiratory disease criteria
# asthma
comorbidity$Asthma <- ifelse(
  !is.na(comorbidity$Date.J45.first.reported..asthma.) |
    !is.na(comorbidity$Date.of.asthma.report),
  1, 0)

# COPD
comorbidity$COPD <- ifelse(
  !is.na(comorbidity$Date.of.chronic.obstructive.pulmonary.disease.report) |
  !is.na(comorbidity$Date.J43.first.reported..emphysema.) |
  !is.na(comorbidity$Date.J44.first.reported..other.chronic.obstructive.pulmonary.disease.),
  1, 0)

# respiratory disease
comorbidity$Respiratory.disease <- ifelse(
  comorbidity$Asthma == 1 |
  comorbidity$COPD == 1,
  1, 0)

# 3. neurological disease criteria
# Dementia
comorbidity$Dementia <- ifelse(
  !is.na(comorbidity$Date.F00.first.reported..dementia.in.alzheimer.s.disease.) |
  !is.na(comorbidity$Date.F01.first.reported..vascular.dementia.) |
  !is.na(comorbidity$Date.F02.first.reported..dementia.in.other.diseases.classified.elsewhere.) |
  !is.na(comorbidity$Date.F03.first.reported..unspecified.dementia.) |
  !is.na(comorbidity$Date.of.all.cause.dementia.report),
  1, 0)

# Multiple sclerosis
comorbidity$Multiple.sclerosis <- ifelse(!is.na(comorbidity$Date.G35.first.reported..multiple.sclerosis.), 1, 0)

# Parkinson's disease
comorbidity$Parkinson <- ifelse(
  !is.na(comorbidity$Date.G20.first.reported..parkinson.s.disease.) |
    !is.na(comorbidity$Date.of.all.cause.parkinsonism.report),
  1, 0)

# Neurological disease
comorbidity$Neurological.disease <- ifelse(
  comorbidity$Dementia == 1 |
  comorbidity$Multiple.sclerosis == 1 |
  comorbidity$Parkinson == 1,
  1, 0)

# 4. Mental disorders
# schizophrenia
comorbidity$Schizophrenia <- ifelse(!is.na(comorbidity$Date.F20.first.reported..schizophrenia.), 1, 0)

# depression
comorbidity$Depression <- ifelse(
  !is.na(comorbidity$Date.F32.first.reported..depressive.episode.) |
  !is.na(comorbidity$Date.F33.first.reported..recurrent.depressive.disorder.),
  1, 0)

# anxiety
comorbidity$Anxiety <- ifelse(!is.na(comorbidity$Date.F41.first.reported..other.anxiety.disorders.), 1, 0)

# Mental disorders
comorbidity$Mental.disorders <- ifelse(
  comorbidity$Schizophrenia == 1 |
  comorbidity$Depression == 1 |
  comorbidity$Anxiety == 1,
  1, 0)

# 5.Musculoskeletal Disorders
# Osteoporosis
comorbidity$Osteoporosis <- ifelse(
  !is.na(comorbidity$Date.M80.first.reported..osteoporosis.with.pathological.fracture.) |
  !is.na(comorbidity$Date.M81.first.reported..osteoporosis.without.pathological.fracture.) |
  !is.na(comorbidity$Date.M82.first.reported..osteoporosis.in.diseases.classified.elsewhere.),
  1, 0)

# arthritis
comorbidity$Arthritis <- ifelse(
  !is.na(comorbidity$Date.M05.first.reported..seropositive.rheumatoid.arthritis.) |
  !is.na(comorbidity$Date.M06.first.reported..other.rheumatoid.arthritis.) |
  !is.na(comorbidity$Date.M07.first.reported..psoriatic.and.enteropathic.arthropathies.),
  1, 0)

# Musculoskeletal Disorders
comorbidity$Musculoskeletal.disorders <- ifelse(
  comorbidity$Osteoporosis == 1 |
  comorbidity$Arthritis == 1,
  1, 0)

# 6.Gastrointestinal.diseases
comorbidity$Gastrointestinal.diseases <- ifelse(
  !is.na(comorbidity$Date.K50.first.reported..crohn.s.disease..regional.enteritis..) |
  !is.na(comorbidity$Date.K51.first.reported..ulcerative.colitis.),
  1, 0)

# 7.Chronic kidney diseases
comorbidity$Chronic.kidney.diseases <- ifelse(!is.na(comorbidity$Date.N18.first.reported..chronic.renal.failure.), 1, 0)

# 8. Cancer
cancer <- read.csv(file.path(raw_dir, "basic files/cancerdiagnosis.csv"))

# Iterate over each row
for (i in 1:nrow(cancer)) {
  # Extract date and type columns for the current row
  clean.data <- data.frame(
    Date = as.character(cancer[i, paste0("Date.of.cancer.diagnosis...Instance.", 0:21)]),
    Type = as.character(cancer[i, paste0("Type.of.cancer..ICD10...Instance.", 0:21)])
  )

  # Convert date columns to Date objects, ensuring character strings are properly handled
  clean.data$Date <- as.Date(clean.data$Date, format = "%Y-%m-%d")

  # Identify duplicates by both date and type
  dup.indices <- duplicated(clean.data) | duplicated(clean.data, fromLast = TRUE)

  # Set duplicates to NA
  if (any(dup.indices)) {
    cancer[i, paste0("Date.of.cancer.diagnosis...Instance.", which(dup.indices) - 1)] <- NA
    cancer[i, paste0("Type.of.cancer..ICD10...Instance.", which(dup.indices) - 1)] <- NA
  }
}

# remove the duplicated data in the arrays
# Iterate over each row in the data frame and modify only Cancer.code..self.reported columns
for (i in 1:nrow(cancer)) {
  # Extract all Type.of.cancer..ICD10 values for the current row
  type.values <- as.character(unlist(cancer[i, paste0("Type.of.cancer..ICD10...Instance.", 0:21)]))
  type.values <- type.values[!is.na(type.values)]  # Remove NA for clean comparison

  # Get all column names for Cancer.code..self.reported
  cancer.code.columns <- grep("Cancer.code..self.reported...Instance.0", names(cancer), value = TRUE)

  # Iterate over each Cancer.code..self.reported column for the current row
  for (cancer.col in cancer.code.columns) {
    # Get the current cancer value
    cancer.value <- as.character(cancer[i, cancer.col])

    # If cancer.value is already in type.values or is empty, set it to NA
    if (is.na(cancer.value) || cancer.value == "" || cancer.value %in% type.values) {
    cancer[i, cancer.col] <- NA
    }
  }
}

# calculate the number of cancer
cancer[, c(2:23, 71)] <- lapply(cancer[, c(2:23, 71)], as.Date, format = "%Y-%m-%d")

# Filter out dates not satisfying the condition and pair with types
for (i in 2:23) {
  cancer[[i]] <- ifelse(
    cancer[[i]] <= cancer$Date.of.attending.assessment.centre...Instance.0,
    cancer[[i]],
    NA)}

# Gather cancer types into unique columns
unique.cancers <- unique(unlist(cancer[, c(24:45, 47:52)]))
unique.cancers <- unique.cancers[!is.na(unique.cancers)]
unique.cancers <- unique.cancers[!grepl("^D", unique.cancers)]

# Initialize new columns for each unique cancer type
for (cancer.type in unique.cancers) {
  cancer[[cancer.type]] <- 0  # Create a column with default value 0
}

# Define the columns for cancer types and result columns
type.columns <- c(24:45, 47:52)
result.columns <- 75:579

# Initialize all result columns to zero
cancer[, result.columns] <- 0

# Loop through each participant and check cancer types
for (i in 1:nrow(cancer)) {
  for (col in type.columns) {
    # Get the cancer code for this cell
    cancer.value <- cancer[i, col]

    # Check if the cancer code matches any column name in result columns
    if (cancer.value %in% names(cancer)[result.columns]) {
      # Set the corresponding column to 1 for this participant
      cancer[i, cancer.value] <- 1
    }
  }
}

cancer <- as.data.frame(cancer)
# Calculate the sum of all cancer-related columns for each row
cancer$total.cancer <- ifelse(rowSums(cancer[, 75:579] > 0, na.rm = TRUE) > 0, 1, 0)

# Select columns with 'melanoma' or 'skin' in their names (case-insensitive) along with 'Participant.ID'
melanoma.skin.dataset <- cancer[, grepl("Participant\\.ID|melanoma|skin", names(cancer), ignore.case = TRUE)]
melanoma.skin.dataset$melanoma <- rowSums(cancer[, grepl("^C43|malignant melanoma", names(cancer), ignore.case = TRUE)], na.rm = TRUE)
melanoma.skin.dataset$non.melanoma <- rowSums(cancer[, grepl("^C44|non-melanoma skin cancer", names(cancer), ignore.case = TRUE)], na.rm = TRUE)
melanoma.skin.dataset$melanoma.1 <- ifelse(melanoma.skin.dataset$melanoma > 0, 1, 0)
melanoma.skin.dataset$non.melanoma.1 <- ifelse(melanoma.skin.dataset$non.melanoma > 0, 1, 0)
melanoma.skin.dataset$SKIN.CANCER <- melanoma.skin.dataset$melanoma.1 + melanoma.skin.dataset$non.melanoma.1
melanoma.skin.dataset$SKIN.CANCER <- ifelse(melanoma.skin.dataset$SKIN.CANCER == 0 & melanoma.skin.dataset$`skin cancer` > 0, 1, 0)
comorbidity <- merge(comorbidity, melanoma.skin.dataset, by = "Participant.ID")

health.data <- read.csv(file.path(derived_dir, "basic files/health.csv"))
health.data <- health.data[, c(1, 6)]

health.data$Number.of.self.reported.cancers...Instance.0[is.na(health.data$Number.of.self.reported.cancers...Instance.0)] <- 0
health.data$Number.of.self.reported.cancers...Instance.0 <- ifelse(health.data$Number.of.self.reported.cancers...Instance.0 > 0, 1, 0)

# cancer
cancer <- merge(cancer, health.data, by = "Participant.ID")
cancer$Cancer <- ifelse(
  cancer$total.cancer |
  # Self reported cancers
  replace_na(cancer$Number.of.self.reported.cancers...Instance.0, 0) > 0,
  1, 0)
comorbidity <- merge(comorbidity, cancer[, c(1,582)], by = "Participant.ID")

# multimorbidity
comorbidity$multimorbidity <- comorbidity$Hypertension + comorbidity$Ischemic.heart.disease + comorbidity$Myocardial.infarction + comorbidity$Stroke + comorbidity$Cardiac.arrest + comorbidity$Arrhythmias + comorbidity$Heart.failure + comorbidity$T2DM + comorbidity$Dyslipidaemia + comorbidity$Asthma + comorbidity$COPD + comorbidity$Dementia + comorbidity$Multiple.sclerosis + comorbidity$Parkinson + comorbidity$Schizophrenia + comorbidity$Depression + comorbidity$Anxiety + comorbidity$Osteoporosis + comorbidity$Arthritis + comorbidity$Gastrointestinal.diseases + comorbidity$Chronic.kidney.diseases + comorbidity$Cancer

comorbidity$comorbidity.number <- comorbidity$Cardiometabolic.disease + comorbidity$Respiratory.disease + comorbidity$Neurological.disease + comorbidity$Mental.disorders + comorbidity$Musculoskeletal.disorders + comorbidity$Gastrointestinal.diseases + comorbidity$Chronic.kidney.diseases + comorbidity$Cancer

write.csv(comorbidity, file.path(derived_dir, "basic files/comorbidity.number.csv"), row.names = FALSE)
print(head(comorbidity))

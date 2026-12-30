# 05_descriptive_statistics.R

# Descriptive ----
descriptive_data <- dietaryscorewithhealth

# Convert "missing" to NA
descriptive_data$AQI[descriptive_data$AQI == "missing"] <- NA

# Convert to numeric (will turn all other values to numeric, NA remains NA)
descriptive_data$AQI <- as.numeric(descriptive_data$AQI)

description.DQI <- CreateTableOne(data = descriptive_data,
                                   vars = c("Ethnic.background", "Sex", "Age.at.recruitment", "Summed.MET.minutes.per.week.for.all.activity...Instance.0", "Smoking.status...Instance.0", "Alcohol.drinker.status...Instance.0", "AQI", "multimorbidity", "Z.Combined.IMD", "BMI", "Standard.PRS.for.psoriasis..PSO."),
                                   factorVars = c("Ethnic.background", "Sex", "Smoking.status...Instance.0", "Alcohol.drinker.status...Instance.0", "multimorbidity"),
                                   strata = "group")

print(description.DQI, quote = FALSE, noSpaces = TRUE, printToggle = FALSE)
description.DQI
write.csv(print(description.DQI), file.path(table_dir, "Table1.csv"))

descriptive_data$PRS.tertile <- cut(
  descriptive_data$Standard.PRS.for.psoriasis..PSO.,
  breaks = quantile(descriptive_data$Standard.PRS.for.psoriasis..PSO., probs = c(0, 1/3, 2/3, 1), na.rm = TRUE),
  include.lowest = TRUE,
  labels = c("Low", "Medium", "High")
)
# Convert "missing" to NA
descriptive_data$AQI[descriptive_data$AQI == "missing"] <- NA

# Convert to numeric (will turn all other values to numeric, NA remains NA)
descriptive_data$AQI <- as.numeric(descriptive_data$AQI)

description.DQI <- CreateTableOne(data = descriptive_data,
                                   vars = c("Ethnic.background", "Sex", "Age.at.recruitment", "Summed.MET.minutes.per.week.for.all.activity...Instance.0", "Smoking.status...Instance.0", "Alcohol.drinker.status...Instance.0", "AQI", "multimorbidity", "Z.Combined.IMD", "BMI", "Standard.PRS.for.psoriasis..PSO."),
                                   factorVars = c("Ethnic.background", "Sex", "Smoking.status...Instance.0", "Alcohol.drinker.status...Instance.0", "multimorbidity"),
                                   strata = "PRS.tertile")

print(description.DQI, quote = FALSE, noSpaces = TRUE, printToggle = FALSE)
description.DQI
write.csv(print(description.DQI), file.path(table_dir, "TableS14.csv"))

descriptive_data$PRS.tertile <- cut(
  descriptive_data$Standard.PRS.for.psoriasis..PSO.,
  breaks = quantile(descriptive_data$Standard.PRS.for.psoriasis..PSO., probs = c(0, 1/3, 2/3, 1), na.rm = TRUE),
  include.lowest = TRUE,
  labels = c("Low", "Medium", "High")
)
# Convert "missing" to NA
descriptive_data$AQI[descriptive_data$AQI == "missing"] <- NA

# Convert to numeric (will turn all other values to numeric, NA remains NA)
descriptive_data$AQI <- as.numeric(descriptive_data$AQI)

descriptive_quartiles <- descriptive_data[, c(1:8, 16, 35:38, 62:66, 96:137)]

descriptive_quartiles <- descriptive_quartiles %>%
  mutate(across(3:18, ~ cut(., breaks = quantile(., probs = 0:4 / 4, na.rm = TRUE),
                             include.lowest = TRUE, labels = FALSE),
                .names = "quartile_{col}"))

descriptive_quartiles <- descriptive_quartiles[, c(1:2, 61:76, 19:60)]

description.DQI <- CreateTableOne(data = descriptive_quartiles,
                                   vars = c("Ethnic.background", "Sex", "Age.at.recruitment", "Summed.MET.minutes.per.week.for.all.activity...Instance.0", "Smoking.status...Instance.0", "Alcohol.drinker.status...Instance.0", "AQI", "multimorbidity", "Z.Combined.IMD", "BMI", "Standard.PRS.for.psoriasis..PSO."),
                                   factorVars = c("Ethnic.background", "Sex", "Smoking.status...Instance.0", "Alcohol.drinker.status...Instance.0", "multimorbidity"),
                                   strata = "quartile_general.PDI")

print(description.DQI, quote = FALSE, noSpaces = TRUE, printToggle = FALSE)
description.DQI
write.csv(print(description.DQI), file.path(table_dir, "TableS13.csv"))

# Alternative covariates ----
# Load demographic data for participants with psoriasis
p.baseline <- read.csv(file.path(raw_dir, "basic files/demographics.csv"))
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
      p.baseline$Ethnic.background...Instance.0 %in% missing ~ "Missing"
  ))

IMD <- read.csv(file.path(derived_dir, "basic files/IMD.csv"))

p.baseline <- merge(p.baseline, IMD, by = "Participant.ID")

# Load lifestyle data for participants with and without psoriasis
p.lifestyle <- read.csv(file.path(raw_dir, "basic files/healthandlifestyle.csv"))
p.lifestyle <- p.lifestyle[, c(1, 4,5, 12, 71:72, 85, 87, 88)]

# Rename the BMI column to a simpler name
names(p.lifestyle)[names(p.lifestyle) == "Body.mass.index..BMI....Instance.0.participant...p21001_i0."] <- "BMI"

p.basic <- merge(p.baseline, p.lifestyle, by = "Participant.ID")

# Load comorbidity data for participants with and without psoriasis
p.comorbid <- read.csv(file.path(derived_dir, "basic files/comorbidity.number.csv"))
AQI <- read.csv(file.path(derived_dir, "basic files/AQI.csv"))
PRS <- read.csv(file.path(raw_dir, "basic files/PRS.csv"))
p.basica <- merge(p.basic, p.comorbid, by = "Participant.ID")
extra <- merge(AQI, PRS, by = "Participant.ID")
p.need <- merge(p.basica, extra, by = "Participant.ID")

p.need <- p.need %>%
  mutate(
    multimorbidity = factor(
      case_when(
        multimorbidity == 0 ~ "level0",
        multimorbidity == 1 ~ "level1",
        multimorbidity >= 2 ~ "level2"
      ),
      levels = c("level0", "level1", "level2")
    )
  )
# Step 1: Replace "" and "Prefer not to answer" with "Missing"
p.need$Smoking.status...Instance.0[
  p.need$Smoking.status...Instance.0 %in% c("", "Prefer not to answer")
] <- "Missing"

# Step 2: Set factor levels, including "Missing"
p.need$Smoking.status...Instance.0 <- factor(
  p.need$Smoking.status...Instance.0,
  levels = c("Never", "Previous", "Current", "Missing")
)

# Step 1: Replace "" and "Prefer not to answer" with "Missing"
p.need$Alcohol.drinker.status...Instance.0[
  p.need$Alcohol.drinker.status...Instance.0 %in% c("", "Prefer not to answer")
] <- "Missing"

# Step 2: Set factor levels, including "Missing"
p.need$Alcohol.drinker.status...Instance.0 <- factor(
  p.need$Alcohol.drinker.status...Instance.0,
  levels = c("Never", "Previous", "Current", "Missing")
)

# Create the 'group' column in p.need
p.need$group <- NA  # initialize with NA

# Assign "psoriasis" if in incidence but not in descriptive_data
p.need$group[p.need$Participant.ID %in% filtered.incidencewith2dietaryrecall$Participant.ID] <- "psoriasis"

# Assign "non-psoriasis" if in control but not in descriptive_data
p.need$group[p.need$Participant.ID %in% filtered.controlwith2dietaryrecall$Participant.ID] <- "non-psoriasis"

# Convert "missing" to NA
p.need$AQI[p.need$AQI == "missing"] <- NA

# Convert to numeric (will turn all other values to numeric, NA remains NA)
p.need$AQI <- as.numeric(p.need$AQI)

description.DQI <- CreateTableOne(data = p.need,
                                   vars = c("Ethnic.background", "Sex", "Age.at.recruitment", "Summed.MET.minutes.per.week.for.all.activity...Instance.0", "Smoking.status...Instance.0", "Alcohol.drinker.status...Instance.0", "AQI", "multimorbidity", "Z.Combined.IMD", "BMI", "Standard.PRS.for.psoriasis..PSO."),
                                   factorVars = c("Ethnic.background", "Sex", "Smoking.status...Instance.0", "Alcohol.drinker.status...Instance.0", "multimorbidity"),
                                   strata = "group")

print(description.DQI, quote = FALSE, noSpaces = TRUE, printToggle = FALSE)
description.DQI
write.csv(print(description.DQI), file.path(table_dir, "general_population.csv"))

# Create the 'group' column in p.need
p.need$group <- NA  # initialize with NA

# Assign "psoriasis" if in incidence but not in descriptive_data
p.need$group[
  p.need$Participant.ID %in% filtered.incidencewith2dietaryrecall$Participant.ID &
  !(p.need$Participant.ID %in% descriptive_data$Participant.ID)
] <- "psoriasis"

# Assign "non-psoriasis" if in control but not in descriptive_data
p.need$group[
  p.need$Participant.ID %in% filtered.controlwith2dietaryrecall$Participant.ID &
  !(p.need$Participant.ID %in% descriptive_data$Participant.ID)
] <- "non-psoriasis"

# Convert "missing" to NA
p.need$AQI[p.need$AQI == "missing"] <- NA

# Convert to numeric (will turn all other values to numeric, NA remains NA)
p.need$AQI <- as.numeric(p.need$AQI)

description.DQI <- CreateTableOne(data = p.need,
                                   vars = c("Ethnic.background", "Sex", "Age.at.recruitment", "Summed.MET.minutes.per.week.for.all.activity...Instance.0", "Smoking.status...Instance.0", "Alcohol.drinker.status...Instance.0", "AQI", "multimorbidity", "Z.Combined.IMD", "BMI", "Standard.PRS.for.psoriasis..PSO."),
                                   factorVars = c("Ethnic.background", "Sex", "Smoking.status...Instance.0", "Alcohol.drinker.status...Instance.0", "multimorbidity"),
                                   strata = "group")

print(description.DQI, quote = FALSE, noSpaces = TRUE, printToggle = FALSE)
description.DQI
write.csv(print(description.DQI), file.path(table_dir, "excluded_population.csv"))

# Optional baseline food frequency questionnaire ----
# Baseline FFQ ----
# select included participants
ffq.inc <- read.csv(file.path(raw_dir, "basic files/FFQ.csv"), header = T)

# Select the 1st instance (instance 0) from baseline
ffq.0 <- ffq.inc[,2:30]
# Ffq.1 <- ffq.inc[,31:59]
# Ffq.2 <- ffq.inc[,60:88]
# Ffq.3 <- ffq.inc[,89:117]

# Load the FFQ variable names file
ffq.names <- read.csv(file.path(raw_dir, "basic files/FFQ_variable_titles.csv"), header = T)

print(ffq.names)

colnames(ffq.0)<- ffq.names$ffq.names

# Select intake data
ffq.intake.data <- dplyr::select(ffq.0,c(
  "Cooked vegetable intake" ,
  "Salad / raw vegetable intake" ,
  "Fresh fruit intake" ,
  "Dried fruit intake",
  "Oily fish intake",
  "Non-oily fish intake",
  "Processed meat intake",
  "Poultry intake",
  "Beef intake" ,
  "Lamb/mutton intake",
  "Pork intake",
  "Cheese intake" ,
  "Bread intake",
  "Cereal intake",
  "Tea intake" ,
  "Coffee intake",
  "Water intake"
) )

table.ffq <- CreateTableOne(data = ffq.intake.data,
                            vars = names(ffq.intake.data),
                            factorVars =names(ffq.intake.data))

table.ffq.print <- print(table.ffq, quote = F, noSpaces = T, printToggle = F,catDigits = 2)

table.ffq.print

# Function to convert variables to numeric, replacing non-numeric values with NA
convert.to.numeric <- function(x) {
  as.numeric(ifelse(is.na(as.numeric(x)), NA, x))
}

# Select the data need to be converted
ffq.intake.data.num <- dplyr::select(ffq.intake.data,c(
  "Cooked vegetable intake",
  "Salad / raw vegetable intake",
  "Fresh fruit intake" ,
  "Dried fruit intake",
  "Bread intake" ,
  "Cereal intake",
  "Tea intake" ,
  "Coffee intake" ,
  "Water intake"
))

# Apply the function to all columns of ffq.intake.data and save into another dataframe
ffq.intake.data.num <- ffq.intake.data.num %>%
  mutate_if(is.character, convert.to.numeric)

# Calculate summary statistics for the numeric values in each column
ffq.numeric.summary <- sapply(ffq.intake.data.num, function(x) summary(x, na.rm = TRUE))

# Count the occurrences of non-numeric values in each column
ffq.non.numeric.counts <- sapply(ffq.intake.data.num, function(x) table(is.na(x)))

print(ffq.numeric.summary)
print(ffq.non.numeric.counts)

# Cooked vegetables
ffq.categories <- data.frame(Participant.ID= ffq.inc$Participant.ID)

# Define a function to transform FFQ intake into categories
transform.ffq.categories <- function(breaks, labels, ffq.intake.num, ffq.intake.original) {
  #create categories using cut()
  ffq.categories <- cut(ffq.intake.num, breaks = breaks, labels= labels, include.lowest = TRUE)
  #set "less than 1 into "0-1"
  ffq.intake.original[ffq.intake.original== "Less than one"] <- "0-1"
  #remove do not know and prefer not to answer
  ffq.intake.original[ffq.intake.original==  "Do not know" |
                        ffq.intake.original == "Prefer not to answer"] <- NA
  #transform to character to allow replacement
  ffq.categories <- as.character(ffq.categories)

  #merge the categorical data
  ffq.categories [is.na(ffq.categories)]<- ffq.intake.original[is.na(ffq.categories)]

  return(ffq.categories)
}

# Define breaks and lables

breaks.1 <- c(-1, 1, 3, 60)# Define the ranges for the categories (0-1, 2-3, 4+)
labels.1 <-  c("0-1", "2-3", "4 and above")

# cooked vegetables
ffq.categories$Cooked.vegetables <- transform.ffq.categories(breaks.1,labels.1, ffq.intake.data.num$`Cooked vegetable intake`, ffq.intake.data$`Cooked vegetable intake`)

# raw vegetables
ffq.categories$Raw.vegetables <- transform.ffq.categories(breaks.1,labels.1, ffq.intake.data.num$`Salad / raw vegetable intake`, ffq.intake.data$`Salad / raw vegetable intake`)

# fresh fruit
ffq.categories$Fresh.fruit <- transform.ffq.categories(breaks.1,labels.1, ffq.intake.data.num$`Fresh fruit intake`, ffq.intake.data$`Fresh fruit intake`)

# dried fruit
breaks.2 <- c(-1, 0, 1, 100)# Define the ranges for the categories (0-1, 2-3, 4+)
labels.2 <-  c("0", "0-1", "2 and above")

ffq.categories$Dried.fruit <- transform.ffq.categories(breaks.2,labels.2, ffq.intake.data.num$`Dried fruit intake`, ffq.intake.data$`Dried fruit intake`)
# Change overlapping labels
ffq.categories$Dried.fruit[ffq.categories$Dried.fruit == "0-1"] <- "up to 1"

# bread
breaks.3 <- c(-1, 1, 7, 14, 200)# Define the ranges for the categories
labels.3 <-  c("0-1", "0-7", "8-14" ,"15 and above")

ffq.categories$Bread <- transform.ffq.categories(breaks.3,labels.3, ffq.intake.data.num$`Bread intake`, ffq.intake.data$`Bread intake`)
# Change overlapping labels
ffq.categories$Bread[ffq.categories$Bread == "0-1"] <- "0-7"

# cereal
breaks.4 <- c(-1, 0, 6, 100)# Define the ranges for the categories
labels.4 <-  c("0","up to 6", "7 and above")

ffq.categories$Cereal <- transform.ffq.categories(breaks.4,labels.4, ffq.intake.data.num$`Cereal intake`, ffq.intake.data$`Cereal intake`)
# Change overlapping labels
ffq.categories$Cereal[ffq.categories$Cereal == "0-1"] <- "up to 6"

# Tea
breaks.5 <- c(-1, 0, 2, 5 ,100)# Define the ranges for the categories
labels.5 <-  c("0","up to 2","3-5", "6 and above")

ffq.categories$Tea <- transform.ffq.categories(breaks.5,labels.5, ffq.intake.data.num$`Tea intake`, ffq.intake.data$`Tea intake`)
# Change overlapping labels
ffq.categories$Tea[ffq.categories$Tea == "0-1"] <- "up to 2"

# Coffee
ffq.categories$Coffee <- transform.ffq.categories(breaks.5,labels.5, ffq.intake.data.num$`Coffee intake`, ffq.intake.data$`Coffee intake`)
# Change overlapping labels
ffq.categories$Coffee[ffq.categories$Coffee == "0-1"] <- "up to 2"

# Water
ffq.categories$Water <- transform.ffq.categories(breaks.5,labels.5, ffq.intake.data.num$`Water intake`, ffq.intake.data$`Water intake`)
# Change overlapping labels
ffq.categories$Water[ffq.categories$Water == "0-1"] <- "up to 2"

# Add other foods
ffq.categories$Oily.fish <- ffq.intake.data$`Oily fish intake`
ffq.categories$Non.oily.fish <- ffq.intake.data$`Non-oily fish intake`
ffq.categories$Processed.meat <- ffq.intake.data$`Processed meat intake`
ffq.categories$Poultry <- ffq.intake.data$`Poultry intake`
ffq.categories$Beef <- ffq.intake.data$`Beef intake`
ffq.categories$Lamb.mutton <- ffq.intake.data$`Lamb/mutton intake`
ffq.categories$Pork <- ffq.intake.data$`Pork intake`
ffq.categories$Cheese <- ffq.intake.data$`Cheese intake`

# Remove "do not know" and "prefer not to answer", 5-6 and 7+ together
replace.do.not.know <- function(col) {
  col[ col %in% c("Do not know", "Prefer not to answer", "")] <- NA
  col[col %in%  c("Never", "Less than once a week")] <- "Less than once a week or never"
  col[ col %in% c("5-6 times a week", "Once or more daily")] <- "More than 4 times a week"
  return(col)
}

ffq.categories[-1] <- apply(ffq.categories[-1], 2, replace.do.not.know)

write.csv(ffq.categories, file.path(derived_dir, "basic files/baselineFFQ.csv"), row.names = FALSE)

# describe the pattern of ffq
table.ffq.grouped <- CreateTableOne(data = ffq.categories,
                                    vars = names(ffq.categories)[-1],
                                    factorVars =names(ffq.categories)[-1])

table.ffq.grouped.print <- print(table.ffq.grouped, quote = F, noSpaces = T, printToggle = F,catDigits = 2)

table.ffq.grouped.print

ffq.habit.data <- dplyr::select(ffq.0, c(
  "Age when last ate meat",
  "Never eat eggs, dairy, wheat, sugar",
  "Milk type used",
  "Spread type",
  "Non-butter spread type details",
  "Bread type" ,
  "Cereal type" ,
  "Salt added to food",
  "Coffee type" ,
  "Hot drink temperature",
  "Major dietary changes in the last 5 years",
  "Variation in diet"
))

# Describe using tableone
ffq.habit.baseline <- CreateTableOne(data = ffq.habit.data,
                                       vars = names(ffq.habit.data ),
                                       factorVars =names(ffq.habit.data))
print(ffq.habit.baseline, catDigits = 2)

# Set age when last ate meat as numeric and summarise
ffq.habit.data$age.last.ate.meat.numeric <- as.numeric(ffq.habit.data$`Age when last ate meat`)
summary(ffq.habit.data$age.last.ate.meat.numeric, na.rm = TRUE)

# Separate the Never eat eggs, dairy, wheat, sugar
never.eat <- as.data.frame(ffq.habit.data$`Never eat eggs, dairy, wheat, sugar`)
names(never.eat) <- "never.eat.exp"

never.eat<- never.eat %>%
  separate_rows(never.eat.exp,sep = "\\|")

# Count the number of occurrences of each category
never.eat.counts <- never.eat %>%
  count(never.eat.exp)

p <- nrow(ffq.0)

never.eat.counts$percentage <- round(never.eat.counts$n/p*100,2)

print(never.eat.counts)

# Create a subset of the dataset with only relevant bread categories
ffq.specific <- ffq.inc[, c(1, 19:22, 25:26)]

# Identify all columns that contain "intake" in their names
intake_columns <- grep("intake", names(ffq.specific), value = TRUE)

# Loop through each intake column and apply the conditions
for (col in intake_columns) {
  # Convert "Prefer not to answer" to NA
  ffq.specific[[col]][ffq.specific[[col]] == "Prefer not to answer"] <- NA

  # Convert numeric values less than 1 to 0.5
  ffq.specific[[col]] <- as.numeric(ffq.specific[[col]])  # Ensure numeric conversion
  ffq.specific[[col]][ffq.specific[[col]] < 1] <- 0.5
}

# Define the bread categories
bread_types <- c("Brown", "Other type of bread", "Do not know", "Prefer not to answer", "White", "Wholemeal or wholegrain")

# Create separate columns for each bread type
for (bread in bread_types) {
  bread_col_name <- gsub(" ", "_", bread)  # Replace spaces with underscores for column names

  ffq.specific[[bread_col_name]] <- ifelse(ffq.specific$Bread.type...Instance.0 == bread,
                                         ffq.specific$Bread.intake...Instance.0,
                                         ifelse(!is.na(ffq.specific$Bread.intake...Instance.0), 0, NA))
}

ffq.specific$bread_not_clear <- ffq.specific$Do_not_know + ffq.specific$Prefer_not_to_answer

# Define the cereal categories
cereal_types <- c("Biscuit cereal (e.g. Weetabix)", "Bran cereal (e.g. All Bran, Branflakes)", "Do not know", "Prefer not to answer", "Other (e.g. Cornflakes, Frosties)", "Muesli")

# Create separate columns for each cereal type
for (cereal in cereal_types) {
  cereal_col_name <- gsub(" ", "_", cereal)  # Replace spaces with underscores for column names

  ffq.specific[[cereal_col_name]] <- ifelse(ffq.specific$Cereal.type...Instance.0 == cereal,
                                         ffq.specific$Cereal.intake...Instance.0,
                                         ifelse(!is.na(ffq.specific$Cereal.intake...Instance.0), 0, NA))
}

ffq.specific$cereal_not_clear <- ffq.specific$Do_not_know + ffq.specific$Prefer_not_to_answer

# Define the coffee categories
coffee_types <- c("Decaffeinated coffee (any type)", "Other type of coffee", "Do not know", "Prefer not to answer", "Instant coffee", "Ground coffee (include espresso, filter etc)")

# Create separate columns for each coffee type
for (coffee in coffee_types) {
  coffee_col_name <- gsub(" ", "_", coffee)  # Replace spaces with underscores for column names

  ffq.specific[[coffee_col_name]] <- ifelse(ffq.specific$Coffee.type...Instance.0 == coffee,
                                         ffq.specific$Coffee.intake...Instance.0,
                                         ifelse(!is.na(ffq.specific$Coffee.intake...Instance.0), 0, NA))
}

ffq.specific$coffee_not_clear <- ffq.specific$Do_not_know + ffq.specific$Prefer_not_to_answer

ffq.specific <- ffq.specific[, c(1, 8:9, 12:24)]

# Print a preview

FFQ <- read.csv(file.path(derived_dir, "basic files/baselineFFQ.csv"))
standard <- read.csv(file.path(derived_dir, "24hr/dietaryscorewithst.csv"))
FFQ <- merge(FFQ, ffq.specific, by = "Participant.ID")

FFQ <- FFQ %>%
  mutate(group = case_when(
    !Participant.ID %in% descriptive_data$Participant.ID &
      Participant.ID %in% filtered.incidencewith2dietaryrecall$Participant.ID ~ "psoriasis",

    !Participant.ID %in% descriptive_data$Participant.ID &
      Participant.ID %in% filtered.controlwith2dietaryrecall$Participant.ID ~ "non-psoriasis",

    Participant.ID %in% standard$Participant.ID ~ NA_character_,

    TRUE ~ NA_character_
  ))

#FFQ <- merge(FFQ, descriptive_data[, c(1,2)], by = "Participant.ID")
# Filter out rows where group is NA
FFQ <- FFQ[!is.na(FFQ$group), ]

FFQ$group <- factor(FFQ$group, levels = c("psoriasis", "non-psoriasis"))
FFQ[, c(2:18)] <- lapply(FFQ[, c(2:18)], as.factor)
vars.list <- colnames(FFQ)[2:18]
vars <- colnames(FFQ)[2:33]

description.FFQ <- CreateTableOne(data = FFQ,
                                  vars = vars,
                                  factorVars = vars.list,
                                  strata = "group")
print(description.FFQ, quote = FALSE, noSpaces = TRUE, printToggle = FALSE)
description.FFQ

write.csv(print(description.FFQ), file.path(table_dir, "description.FFQ.csv"))

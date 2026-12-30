# 03_diet_quality_indices.R

# Score inputs ----
# Load and filter psoriasis demographic data
participants.recall.over1 <- read.csv(file.path(raw_dir, "24hr/participants.recall.over1.csv"))
demographics <- read.csv(file.path(raw_dir, "basic files/demographics.csv"))
filtered.incidence <- read.csv(file.path(derived_dir, "basic files/4907incidence.csv"))
p.demographics <- demographics %>%
  filter(Participant.ID %in% filtered.incidence$Participant.ID) %>%
  mutate(group = "psoriasis") # Filter participants based on incidence data

# Load and filter non-psoriasis demographic data
demographics <- read.csv(file.path(raw_dir, "basic files/demographics.csv"))
filtered.control <- read.csv(file.path(derived_dir, "basic files/484895control.csv"))
n.demographics <- demographics %>%
  filter(Participant.ID %in% filtered.control$Participant.ID) %>%
  mutate(group = "non-psoriasis") # Filter participants based on control data

# Combine psoriasis and non-psoriasis demographic data
demographics <- rbind(p.demographics, n.demographics) %>%
  filter(Participant.ID %in% participants.recall.over1$Participant.ID)
demographics <- demographics[order(demographics$Participant.ID), ]

# Read mean WebQ intakes for both groups
p.24h.foodgroups.average <- read.csv(file.path(derived_dir, "24hr/average 24hrecall foodgroups.csv")) %>%
  filter(Participant.ID %in% demographics$Participant.ID)
p.24h.nutrients.average <- read.csv(file.path(derived_dir, "24hr/average 24hrecall nutrients.csv")) %>%
  filter(Participant.ID %in% demographics$Participant.ID)
p.24h.foods.average <- read.csv(file.path(derived_dir, "24hr/average 24hrecall individual foods.csv")) %>%
  filter(Participant.ID %in% demographics$Participant.ID)

# Scoring uses parallel rows. Fail before any misaligned assignment.
for (tbl in list(p.24h.foodgroups.average, p.24h.foods.average, p.24h.nutrients.average)) {
  if (anyDuplicated(tbl$Participant.ID) ||
      !identical(as.character(tbl$Participant.ID), as.character(demographics$Participant.ID)))
    stop("Check matching participant IDs and row order across the WebQ exports.")
}
p.24h.foodgroups.average <- p.24h.foodgroups.average[, c(2:94, 1)]

p.24h.nutrients.average <- p.24h.nutrients.average[, c(2:64, 1)]

p.24h.foods.average <- p.24h.foods.average[, c(2:201, 1)]

p.24h.foods.average <- cbind(
  p.24h.foods.average[, 1:139],
  Vegetarian.alternatives.intake = NA,
  p.24h.foods.average[, 140:ncol(p.24h.foods.average)]
)

p.24h.foods.average[, 1:201] <- lapply(
  p.24h.foods.average[, 1:201],
  function(x) {
    if (is.numeric(x)) {
      x[is.na(x)] <- 0
    }
    x
  }
)

participants.recall.over2 <- read.csv(file.path(raw_dir, "24hr/participants.recall.over2.csv"))

# LCDS ----
# Select the variables into a separate dataset for LCDS evaluation ----
diet.LCDS <- data.frame(matrix(ncol = 2, nrow = nrow(demographics)))

# Select Participant ID and another variable (column 20) from the baseline dataset
diet.LCDS[, c(1:2)] <- demographics[, c(1, 27)]

# Rename the column to "Participant.ID"
names(diet.LCDS) <- c("Participant.ID", "group")

# LCDS Components

# carbohydrate intake
diet.LCDS$carbohydrate.intake <- p.24h.nutrients.average$Carbohydrate * 4 * 4 / p.24h.nutrients.average$Energy * 100

# protein intake
diet.LCDS$protein.intake <- p.24h.nutrients.average$Protein * 4 * 4 / p.24h.nutrients.average$Energy * 100

# fat intake
diet.LCDS$fat.intake <- p.24h.nutrients.average$Fat * 4 * 9 / p.24h.nutrients.average$Energy * 100

# animal protein intake
diet.LCDS$animal.protein.intake <- p.24h.nutrients.average$Animal.protein * 4 * 4 / p.24h.nutrients.average$Energy * 100

# animal fat intake
diet.LCDS$animal.fat.intake <- p.24h.nutrients.average$Animal.fat * 4 * 9 / p.24h.nutrients.average$Energy * 100

# vegetable protein intake
diet.LCDS$vegetable.protein.intake <- p.24h.nutrients.average$Vegetable.protein * 4 * 4 / p.24h.nutrients.average$Energy * 100

# vegetable fat intake
diet.LCDS$vegetable.fat.intake <- p.24h.nutrients.average$Vegetable.fat * 4 * 9 / p.24h.nutrients.average$Energy * 100

# Assign points based on intake levels

# Assign points for Carbohydrate Intake
diet.LCDS <- diet.LCDS %>%
  mutate(carbohydrate.points = case_when(
    carbohydrate.intake < 29.3 ~ 10,
    carbohydrate.intake >= 29.3 & carbohydrate.intake <= 35.3 ~ 9,
    carbohydrate.intake > 35.3 & carbohydrate.intake <= 38.7 ~ 8,
    carbohydrate.intake > 38.7 & carbohydrate.intake <= 41.1 ~ 7,
    carbohydrate.intake > 41.1 & carbohydrate.intake <= 43.2 ~ 6,
    carbohydrate.intake > 43.2 & carbohydrate.intake <= 45.1 ~ 5,
    carbohydrate.intake > 45.1 & carbohydrate.intake <= 47.0 ~ 4,
    carbohydrate.intake > 47.0 & carbohydrate.intake <= 49.0 ~ 3,
    carbohydrate.intake > 49.0 & carbohydrate.intake <= 51.5 ~ 2,
    carbohydrate.intake > 51.5 & carbohydrate.intake <= 56.0 ~ 1,
    carbohydrate.intake > 56.0 ~ 0,
    TRUE ~ NA))

# Assign points for Protein Intake
diet.LCDS <- diet.LCDS %>%
  mutate(protein.points = case_when(
    protein.intake < 14.1 ~ 0,
    protein.intake >= 14.1 & protein.intake <= 15.6 ~ 1,
    protein.intake > 15.6 & protein.intake <= 16.6 ~ 2,
    protein.intake > 16.6 & protein.intake <= 17.3 ~ 3,
    protein.intake > 17.3 & protein.intake <= 18.0 ~ 4,
    protein.intake > 18.0 & protein.intake <= 18.7 ~ 5,
    protein.intake > 18.7 & protein.intake <= 19.4 ~ 6,
    protein.intake > 19.4 & protein.intake <= 20.3 ~ 7,
    protein.intake > 20.3 & protein.intake <= 21.5 ~ 8,
    protein.intake > 21.5 & protein.intake <= 24.0 ~ 9,
    protein.intake > 24.0 ~ 10,
    TRUE ~ NA))

# Assign points for Fat Intake
diet.LCDS <- diet.LCDS %>%
  mutate(fat.points = case_when(
    fat.intake < 26.0 ~ 0,
    fat.intake >= 26.0 & fat.intake <= 29.5 ~ 1,
    fat.intake > 29.5 & fat.intake <= 31.6 ~ 2,
    fat.intake > 31.6 & fat.intake <= 33.2 ~ 3,
    fat.intake > 33.2 & fat.intake <= 34.7 ~ 4,
    fat.intake > 34.7 & fat.intake <= 36.1 ~ 5,
    fat.intake > 36.1 & fat.intake <= 37.7 ~ 6,
    fat.intake > 37.7 & fat.intake <= 39.5 ~ 7,
    fat.intake > 39.5 & fat.intake <= 42.0 ~ 8,
    fat.intake > 42.0 & fat.intake <= 46.9 ~ 9,
    fat.intake > 46.9 ~ 10,
    TRUE ~ NA))

# Assign points for Animal Protein Intake
diet.LCDS <- diet.LCDS %>%
  mutate(animal.protein.points = case_when(
    animal.protein.intake < 9.6 ~ 0,
    animal.protein.intake >= 9.6 & animal.protein.intake <= 11.1 ~ 1,
    animal.protein.intake > 11.1 & animal.protein.intake <= 12.1 ~ 2,
    animal.protein.intake > 12.1 & animal.protein.intake <= 12.9 ~ 3,
    animal.protein.intake > 12.9 & animal.protein.intake <= 13.6 ~ 4,
    animal.protein.intake > 13.6 & animal.protein.intake <= 14.3 ~ 5,
    animal.protein.intake > 14.3 & animal.protein.intake <= 15.1 ~ 6,
    animal.protein.intake > 15.1 & animal.protein.intake <= 16.1 ~ 7,
    animal.protein.intake > 16.1 & animal.protein.intake <= 17.4 ~ 8,
    animal.protein.intake > 17.4 & animal.protein.intake <= 20.2 ~ 9,
    animal.protein.intake > 20.2 ~ 10,
    TRUE ~ NA))

# Assign points for Animal Fat Intake
diet.LCDS <- diet.LCDS %>%
  mutate(animal.fat.points = case_when(
    animal.fat.intake < 14.3 ~ 0,
    animal.fat.intake >= 14.3 & animal.fat.intake <= 17.1 ~ 1,
    animal.fat.intake > 17.1 & animal.fat.intake <= 18.8 ~ 2,
    animal.fat.intake > 18.8 & animal.fat.intake <= 20.3 ~ 3,
    animal.fat.intake > 20.3 & animal.fat.intake <= 21.8 ~ 4,
    animal.fat.intake > 21.8 & animal.fat.intake <= 23.3 ~ 5,
    animal.fat.intake > 23.3 & animal.fat.intake <= 25.0 ~ 6,
    animal.fat.intake > 25.0 & animal.fat.intake <= 27.3 ~ 7,
    animal.fat.intake > 27.3 & animal.fat.intake <= 30.6 ~ 8,
    animal.fat.intake > 30.6 & animal.fat.intake <= 37.3 ~ 9,
    animal.fat.intake > 37.3 ~ 10,
    TRUE ~ NA))

# Assign points for Vegetable Protein Intake
diet.LCDS <- diet.LCDS %>%
  mutate(vegetable.protein.points = case_when(
    vegetable.protein.intake < 2.6 ~ 0,
    vegetable.protein.intake >= 2.6 & vegetable.protein.intake <= 3.2 ~ 1,
    vegetable.protein.intake > 3.2 & vegetable.protein.intake <= 3.6 ~ 2,
    vegetable.protein.intake > 3.6 & vegetable.protein.intake <= 3.8 ~ 3,
    vegetable.protein.intake > 3.8 & vegetable.protein.intake <= 4.1 ~ 4,
    vegetable.protein.intake > 4.1 & vegetable.protein.intake <= 4.3 ~ 5,
    vegetable.protein.intake > 4.3 & vegetable.protein.intake <= 4.6 ~ 6,
    vegetable.protein.intake > 4.6 & vegetable.protein.intake <= 4.8 ~ 7,
    vegetable.protein.intake > 4.8 & vegetable.protein.intake <= 5.2 ~ 8,
    vegetable.protein.intake > 5.2 & vegetable.protein.intake <= 5.9 ~ 9,
    vegetable.protein.intake > 5.9 ~ 10,
    TRUE ~ NA))

# Assign points for Vegetable Fat Intake
diet.LCDS <- diet.LCDS %>%
  mutate(vegetable.fat.points = case_when(
    vegetable.fat.intake < 5.0 ~ 0,
    vegetable.fat.intake >= 5.0 & vegetable.fat.intake <= 7.7 ~ 1,
    vegetable.fat.intake > 7.7 & vegetable.fat.intake <= 9.3 ~ 2,
    vegetable.fat.intake > 9.3 & vegetable.fat.intake <= 10.5 ~ 3,
    vegetable.fat.intake > 10.5 & vegetable.fat.intake <= 11.5 ~ 4,
    vegetable.fat.intake > 11.5 & vegetable.fat.intake <= 12.5 ~ 5,
    vegetable.fat.intake > 12.5 & vegetable.fat.intake <= 13.5 ~ 6,
    vegetable.fat.intake > 13.5 & vegetable.fat.intake <= 14.7 ~ 7,
    vegetable.fat.intake > 14.7 & vegetable.fat.intake <= 16.2 ~ 8,
    vegetable.fat.intake > 16.2 & vegetable.fat.intake <= 19.2 ~ 9,
    vegetable.fat.intake > 19.2 ~ 10,
    TRUE ~ NA))

# Calculate LCDS scores
diet.LCDS <- diet.LCDS %>%
  mutate(low.carbohydrate.score = carbohydrate.points + protein.points + fat.points) %>%
  mutate(animal.based.score = carbohydrate.points + animal.protein.points + animal.fat.points) %>%
  mutate(vegetable.based.score = carbohydrate.points + vegetable.protein.points + vegetable.fat.points)

write.csv(diet.LCDS, file.path(derived_dir, "diet indices/LCDSscore.csv"), row.names = FALSE)

# Select participants to be included in the LCDS score analysis ----
diet.LCDS.select <- diet.LCDS %>%
  filter(Participant.ID %in% participants.recall.over2$Participant.ID)

write.csv(diet.LCDS.select, file.path(derived_dir, "diet indices/LCDSscoreselected.csv"), row.names = FALSE)

# describe the LCDS scores
describe(diet.LCDS.select$low.carbohydrate.score)
describe(diet.LCDS.select$animal.based.score)
describe(diet.LCDS.select$vegetable.based.score)

# aMed ----
# Select the variables into a separate dataset for aMed evaluation ----
diet.quality.amed <- data.frame(matrix(ncol = 3, nrow = nrow(demographics)))

# Select Participant ID, Sex, and group from the baseline dataset
diet.quality.amed[,1:3] <- demographics[,c(1, 3, 27)]

# Rename the columns in the new dataframe to match the original names from the baseline dataset
names(diet.quality.amed) <- colnames(demographics[,c(1, 3, 27)])

# Save the calculated sums of food groups into the new dataframe
# Fruit intake
diet.quality.amed$Fruits <- rowSums(p.24h.foods.average[c(5:8,183:201)], na.rm = TRUE)

# vegetable intake
diet.quality.amed$Vegetables <- rowSums(p.24h.foods.average[c(150:171,173:182)], na.rm = TRUE)

# legume intake
diet.quality.amed$Legumes <- rowSums(p.24h.foods.average[c(145:146,172)], na.rm = TRUE)

# nut intake
diet.quality.amed$Nuts <- rowSums(p.24h.foods.average[c(84:88)], na.rm = TRUE)

# whole grain intake
diet.quality.amed$Wholegrains <- rowSums(p.24h.foods.average[c(32:34,37:38,47,98, 100, 103, 104)], na.rm = TRUE)

# fish intake
diet.quality.amed$Fish <- rowSums(p.24h.foods.average[c(131:139)], na.rm = TRUE)

# red and processed meat intake
diet.quality.amed$Red.and.processed.meat <- rowSums(p.24h.foods.average[c(121:124, 127:130)], na.rm = TRUE)

# Calculate the ratio of Monounsaturated to Saturated fatty acids (MUFA:SFA)
diet.quality.amed$MUFA.SFA.ratio <- p.24h.nutrients.average$Monounsaturated.fatty.acids / p.24h.nutrients.average$Saturated.fatty.acids

# alcohol intake
diet.quality.amed$Alcohol <- p.24h.nutrients.average$Alcohol

# Rearrange order
diet.quality.amed <- diet.quality.amed %>%
  relocate("Red.and.processed.meat", .after = "MUFA.SFA.ratio")

# Calculate AMED score separately for men and women
# Subset the data for males and females
diet.quality.amed.male <- subset(diet.quality.amed, Sex == "Male")   # For men
diet.quality.amed.female <- subset(diet.quality.amed, Sex == "Female")  # For women

# Function to score data based on median values
score.based.on.median <- function(data, median.values) {
  scores <- apply(data[, 4:10], 1, function(row) {
    ifelse(row > median.values, 1, 0)
  })
  return(as.data.frame(t(scores)))
}

# Calculate medians for the male group
male.medians <- c(fruits.median = median(diet.quality.amed.male$Fruits, na.rm = TRUE),
                   vegetables.median= median(diet.quality.amed.male$Vegetables, na.rm = TRUE),
                   legumes.median= median(diet.quality.amed.male$Legumes, na.rm = TRUE),
                   nuts.median = median(diet.quality.amed.male$Nuts, na.rm = TRUE),
                   wholegrains.median = median(diet.quality.amed.male$Wholegrains, na.rm = TRUE),
                   fish.median = median(diet.quality.amed.male$Fish, na.rm = TRUE),
                   MUFA.SFA.ratio.median = median(diet.quality.amed.male$MUFA.SFA.ratio, na.rm = TRUE)
)  # Note: Alcohol was based on absolute values, not the median of the population

# Calculate medians for the female group
female.medians <- c(fruits.median = median(diet.quality.amed.female$Fruits, na.rm = TRUE),
                   vegetables.median= median(diet.quality.amed.female$Vegetables, na.rm = TRUE),
                   legumes.median= median(diet.quality.amed.female$Legumes, na.rm = TRUE),
                   nuts.median = median(diet.quality.amed.female$Nuts, na.rm = TRUE),
                   wholegrains.median = median(diet.quality.amed.female$Wholegrains, na.rm = TRUE),
                   fish.median = median(diet.quality.amed.female$Fish, na.rm = TRUE),
                   MUFA.SFA.ratio.median = median(diet.quality.amed.female$MUFA.SFA.ratio, na.rm = TRUE)
)  # Note: Alcohol was based on absolute values, not the median of the population

# Score male and female groups separately based on their respective median values
male.scores <- score.based.on.median(diet.quality.amed.male, male.medians)
female.scores <- score.based.on.median(diet.quality.amed.female, female.medians)

# Score for Red.and.processed.meat consumption for men
male.scores$Red.and.processed.meat <- ifelse(
  diet.quality.amed.male$Red.and.processed.meat < median(diet.quality.amed.male$Red.and.processed.meat, na.rm = TRUE),
  1, 0
)

# Score for Red.and.processed.meat consumption for women
female.scores$Red.and.processed.meat <- ifelse(
  diet.quality.amed.female$Red.and.processed.meat < median(diet.quality.amed.female$Red.and.processed.meat, na.rm = TRUE),
  1, 0
)

# Score for alcohol consumption for men
male.scores$Alcohol <- ifelse(
  diet.quality.amed.male$Alcohol <= 25,
  1, 0
)

# Score for alcohol consumption for women
female.scores$Alcohol <- ifelse(
  diet.quality.amed.female$Alcohol <= 15,
  1, 0
)

# Calculate the total AMED score for men and women
male.scores$aMED.score <- rowSums(male.scores[, 1:9])
female.scores$aMED.score <- rowSums(female.scores[, 1:9])

# Reassign Participant IDs back to the male and female scores dataframes
male.scores$Participant.ID <- diet.quality.amed.male$Participant.ID
female.scores$Participant.ID <- diet.quality.amed.female$Participant.ID

# Combine the male and female scores into a single dataframe
total.scores <- rbind(male.scores, female.scores)

# Describe the AMED scores
describe(total.scores$aMED.score)

# Calculate the AMED score excluding alcohol
male.scores$aMED.score.alcohol <- rowSums(male.scores[, 1:8])
female.scores$aMED.score.alcohol <- rowSums(female.scores[, 1:8])

# Reassign Participant IDs back to the subsets
male.scores$Participant.ID <- diet.quality.amed.male$Participant.ID
female.scores$Participant.ID <- diet.quality.amed.female$Participant.ID

# Combine the data excluding alcohol scores
total.scores <- rbind(male.scores, female.scores)
total.scores$group <- diet.quality.amed$group

write.csv(total.scores, file.path(derived_dir, "diet indices/amedscore.csv"), row.names = FALSE)

# Select participants to be included in the AMED score analysis
male.scores.select <- male.scores %>%
  filter(Participant.ID %in% participants.recall.over2$Participant.ID)
female.scores.select <- female.scores %>%
  filter(Participant.ID %in% participants.recall.over2$Participant.ID)

# Calculate the total AMED score for men and women
male.scores.select$aMED.score <- rowSums(male.scores.select[, 1:9])
female.scores.select$aMED.score <- rowSums(female.scores.select[, 1:9])

# Combine the male and female scores into a single dataframe
total.scores.select <- rbind(male.scores, female.scores)

# Calculate the AMED score excluding alcohol
male.scores.select$aMED.score.alcohol <- rowSums(male.scores.select[, 1:8])
female.scores.select$aMED.score.alcohol <- rowSums(female.scores.select[, 1:8])

# Combine the data excluding alcohol scores
total.scores.select <- rbind(male.scores.select, female.scores.select)

# Describe the AMED data
describe(total.scores.select$aMED.score)
describe(total.scores.select$aMED.score.alcohol)

write.csv(total.scores.select, file.path(derived_dir, "diet indices/amedscoreselected.csv"), row.names = FALSE)

# EWS ----
# Select the variables into a separate dataset for Eatwell evaluation ----
diet.quality.eatwell <- data.frame(matrix(ncol = 4, nrow = nrow(demographics)))

# Select and assign Participant ID, age at baseline, sex, and group from the baseline dataset to the new dataframe
diet.quality.eatwell[,1:4] <- demographics[,c(1:3, 27)]

# Rename the columns in the new dataframe to match the original variable names
names(diet.quality.eatwell) <- colnames(demographics[,c(1:3, 27)])

# Fruits and Vegetables ----
# List of selected fruit and vegetable variables
fruit.n.vegetable.list <- names(p.24h.foodgroups.average)[c(2, 5, 8, 15, 48, 77,
                                                            26, 52, 60, 63, 82, 51, 85,
                                                            19, 23, 29)]
fruit.n.vegetable.list
# Note: Vegetable dips (e.g., hummus, guacamole) are not included

# Calculate portions for dried fruit (30g = 1 portion)
dried.fruit.portion <- p.24h.foodgroups.average$Dried.fruit / 30

# Calculate portions for fruit juice (max 1 portion if >150ml)
fruit.juice.portion <- p.24h.foodgroups.average$Fruit.juice / 150
fruit.juice.portion[fruit.juice.portion > 1] <- 1  # Cap portions larger than 1 to 1

# Calculate portions for beans and legumes (max 1 portion if >80g)
beans.portion <- p.24h.foodgroups.average$Legumes.and.pulses / 80
beans.portion[beans.portion > 1] <- 1  # Cap portions larger than 1 to 1

# Calculate portions for other fruits and vegetables excluding dried fruit, fruit juice, and beans
fruit.n.vegetable.list[1:13]  # Check included variables
fruit.n.vegetables.portion <- rowSums(p.24h.foodgroups.average[fruit.n.vegetable.list[1:13]], na.rm = TRUE) / 80 + dried.fruit.portion + fruit.juice.portion + beans.portion  # Total portions

# Merge fruit and vegetable portions into the eatwell dataset
diet.quality.eatwell$Fruits.and.vegetables.portion <- fruit.n.vegetables.portion

# Other Nutritional Aspects ----
# Add oily fish intake
diet.quality.eatwell$Oily.fish <- p.24h.foodgroups.average$Oily.fish

# Add total fish intake
diet.quality.eatwell$Total.fish <- p.24h.foodgroups.average$Oily.fish +
                                   p.24h.foodgroups.average$Shellfish +
                                   p.24h.foodgroups.average$White.fish.and.tinned.tuna +
                                   p.24h.foodgroups.average$Breaded.battered.fish

# Add red and processed meatintake
diet.quality.eatwell$Red.and.processed.meat <- p.24h.foodgroups.average$Beef +
                                               p.24h.foodgroups.average$Lamb +
                                               p.24h.foodgroups.average$Pork +
                                               p.24h.foodgroups.average$Other.meat..offal +
                                               p.24h.foodgroups.average$Processed.meat

# Add fiber intake
diet.quality.eatwell$Fibre <- p.24h.nutrients.average$Englyst.fibre

# Add sodium intake
diet.quality.eatwell$Sodium <- p.24h.nutrients.average$Sodium

# Add free sugar intake
diet.quality.eatwell$Free.sugar <- p.24h.nutrients.average$Free.sugar

# Criteria Based on Age and Sex ----
# Add saturated fatty acids intake
diet.quality.eatwell$Saturated.fatty.acids <- p.24h.nutrients.average$Saturated.fatty.acids

# Add total fat intake
diet.quality.eatwell$Fat <- p.24h.nutrients.average$Fat

# Carbohydrate and Portein ----
# The following lines for carbohydrate and protein are commented out as they are not included in the analysis
# diet.quality.eatwell$`Carbohydrate in food energy %` <- p.24h.nutrients.average$`Carbohydrate` * 4 / (p.24h.nutrients.average$Energy.kcal - p.24h.nutrients.average$Energy.from.beverages.kcal) * 100
# diet.quality.eatwell$`protein in energy %` <- p.24h.nutrients.average$`Protein` * 4 / p.24h.nutrients.average$Energy.kcal * 100

# Assign scores according to the criteria ----
# Add criteria for fruits and vegetables (5 portions or more = 1, else = 0)
diet.quality.eatwell$criteria.fruit.n.veg <- ifelse(diet.quality.eatwell$Fruits.and.vegetables.portion >= 5, 1, 0)

# Add criteria for oily fish (20g or more = 1, else = 0)
diet.quality.eatwell$criteria.oily.fish <- ifelse(diet.quality.eatwell$Oily.fish >= 20, 1, 0)

# Add criteria for total fish (40g or more = 1, else = 0)
diet.quality.eatwell$criteria.total.fish <- ifelse(diet.quality.eatwell$Total.fish >= 40, 1, 0)

# Add criteria for red and processed meat (70g or less = 1, else = 0)
diet.quality.eatwell$criteria.red.meat <- ifelse(diet.quality.eatwell$Red.and.processed.meat <= 70, 1, 0)

# Add criteria for fiber intake (30g or more = 1, else = 0)
diet.quality.eatwell$criteria.fibre <- ifelse(diet.quality.eatwell$Fibre >= 30, 1, 0)

# Add criteria for sodium intake (2363mg or less = 1, else = 0)
diet.quality.eatwell$criteria.sodium <- ifelse(diet.quality.eatwell$Sodium <= 2363, 1, 0)

# Add criteria for free sugar intake (30g or less = 1, else = 0)
diet.quality.eatwell$criteria.free.sugar <- ifelse(diet.quality.eatwell$Free.sugar <= 30, 1, 0)

# The following lines for alcohol, carbohydrate energy, and protein energy are commented out
# diet.quality.eatwell$criteria.alcohol <- ifelse(diet.quality.eatwell$Alcohol <= 16, 1, 0)
# diet.quality.eatwell$criteria.carbohydrate.energy <- ifelse(diet.quality.eatwell$`Carbohydrate in food energy %` >= 50, 1, 0)
# diet.quality.eatwell$criteria.protein.energy <- ifelse((diet.quality.eatwell$`protein in energy %` >= 14.5 & diet.quality.eatwell$`protein in energy %` <= 15.5), 1, 0)

# Separate by Age and Sex to assign criteria ----
# Set criteria for saturated fat based on sex
diet.quality.eatwell <- diet.quality.eatwell %>%
  mutate(criteria.saturated.fat = ifelse(
    (Sex == "Male" & Saturated.fatty.acids <= 30) |
      (Sex == "Female" & Saturated.fatty.acids <= 20),
    1, 0
  ))

# Set criteria for total fat based on age and sex
diet.quality.eatwell <- diet.quality.eatwell %>%
  mutate(criteria.total.fat = ifelse(
    (Age.at.recruitment < 65 & Sex == "Male" & Fat <= 97) |
      (Age.at.recruitment < 65 & Sex == "Female" & Fat <= 78) |
      (Age.at.recruitment >= 65 & Age.at.recruitment < 75 & Sex == "Male" & Fat <= 91) |
      (Age.at.recruitment >= 65 & Age.at.recruitment < 75 & Sex == "Female" & Fat <= 74) |
      (Age.at.recruitment >= 75 & Sex == "Male" & Fat <= 89) |
      (Age.at.recruitment >= 75 & Sex == "Female" & Fat <= 72),
    1, 0))

# Check the Eatwell guide score data

# Calculate the total number of criteria met
diet.quality.eatwell <- diet.quality.eatwell %>%
  mutate(Eatwell.score =
           criteria.fruit.n.veg + criteria.oily.fish + criteria.total.fish +
           criteria.red.meat + criteria.fibre +
           criteria.sodium + criteria.free.sugar +
           criteria.saturated.fat + criteria.total.fat)
           # criteria.alcohol
           # criteria.protein.energy + criteria.carbohydrate.energy

write.csv(diet.quality.eatwell, file.path(derived_dir, "diet indices/eatwellscore.csv"), row.names = FALSE)

### Select participants with >= 2 24-hour recalls to be included
diet.quality.eatwell.select <- diet.quality.eatwell %>%
  filter(Participant.ID %in% participants.recall.over2$Participant.ID)

write.csv(diet.quality.eatwell.select, file.path(derived_dir, "diet indices/eatwellscoreselected.csv"), row.names = FALSE)

# Describe the distribution of the number of criteria met by participants
library(psych)
describe(diet.quality.eatwell.select$Eatwell.score)

# BEWS ----
# Select the variables into a separate dataset for alternative Eatwell evaluation ----
diet.binary.eatwell <- data.frame(matrix(ncol = 3, nrow = nrow(demographics)))

# Select Participant ID, sex, and group from the baseline dataset
diet.binary.eatwell[, 1:3] <- demographics[,c(1, 3, 27)]

# Rename the columns to match the original variable names
names(diet.binary.eatwell) <- colnames(demographics[,c(1, 3, 27)])

# Fruit and Vegetables ----
# Define the list of fruit and vegetable food groups to include
fruit.n.vegetable.list <- names(p.24h.foodgroups.average)[c(2, 5, 8, 15, 48, 77,
                                                            26, 52, 60, 63, 82, 51, 85,
                                                            19, 23, 29)]
fruit.n.vegetable.list
# Note: Vegetable dips (hummus and guacamole) are not included

# Calculate dried fruit portions (30g as one portion)
dried.fruit.portion <- p.24h.foodgroups.average$Dried.fruit / 30

# Calculate fruit juice portions, with >150ml considered as 1 portion
fruit.juice.portion <- p.24h.foodgroups.average$Fruit.juice / 150
fruit.juice.portion[fruit.juice.portion > 1] <- 1  # Any portion larger than 1 is considered as 1

# Calculate beans and legumes portions, with >80g considered as 1 portion
beans.portion <- p.24h.foodgroups.average$Legumes.and.pulses / 80
beans.portion[beans.portion > 1] <- 1  # Any portion larger than 1 is considered as 1

# Calculate total portions of fresh fruit and vegetables (excluding dried fruit, fruit juice, and beans)
fruit.n.vegetables.portion <- rowSums(p.24h.foodgroups.average[fruit.n.vegetable.list[1:13]], na.rm = TRUE) / 80 + dried.fruit.portion + fruit.juice.portion + beans.portion

# Merge fruits and vegetables into the diet quality dataframe
diet.binary.eatwell$Fruits.and.vegetables.portion <- fruit.n.vegetables.portion

# Other Nutritional Aspects ----
# Add oily fish intake
diet.binary.eatwell$Oily.fish <- p.24h.foodgroups.average$Oily.fish
diet.binary.eatwell$Nonoily.fish <- p.24h.foodgroups.average$Shellfish +
                                  p.24h.foodgroups.average$White.fish.and.tinned.tuna +
                                  p.24h.foodgroups.average$Breaded.battered.fish

# Add total fish intake
diet.binary.eatwell$Total.fish <- p.24h.foodgroups.average$Oily.fish +
                                  p.24h.foodgroups.average$Shellfish +
                                  p.24h.foodgroups.average$White.fish.and.tinned.tuna +
                                  p.24h.foodgroups.average$Breaded.battered.fish

# Add red and processed meat intake
diet.binary.eatwell$Red.and.processed.meat <- p.24h.foodgroups.average$Beef +
                                              p.24h.foodgroups.average$Lamb +
                                              p.24h.foodgroups.average$Pork +
                                              p.24h.foodgroups.average$Other.meat..offal +
                                              p.24h.foodgroups.average$Processed.meat

# Add fiber intake
diet.binary.eatwell$Fibre <- p.24h.nutrients.average$Englyst.fibre

# Add sodium intake
diet.binary.eatwell$Sodium <- p.24h.nutrients.average$Sodium

# Add free sugar intake
diet.binary.eatwell$Free.sugar <- p.24h.nutrients.average$Free.sugar * 4 * 4 / p.24h.nutrients.average$Energy * 100

# Add saturated fatty acids intake
diet.binary.eatwell$Saturated.fatty.acids <- p.24h.nutrients.average$Saturated.fatty.acids * 9 * 4 / p.24h.nutrients.average$Energy * 100

# Add total fat intake
diet.binary.eatwell$Fat <- p.24h.nutrients.average$Fat * 9 * 4 / p.24h.nutrients.average$Energy * 100

# Add carbohydrate intake
diet.binary.eatwell$Carbohydrate <- p.24h.nutrients.average$Carbohydrate * 4 * 4 / p.24h.nutrients.average$Energy * 100

# Add protein intake
diet.binary.eatwell$Protein <- p.24h.nutrients.average$Protein * 4 * 4 / p.24h.nutrients.average$Energy * 100

# Add water intake
diet.binary.eatwell$Water <- p.24h.foods.average$Drinking.water.intake

# Add total kilocalories to the diet quality dataframe
diet.binary.eatwell$Kilocalories <- p.24h.nutrients.average$Energy / 4

# Assign criteria ----
# Assign criteria for fruit and vegetable intake
diet.binary.eatwell$criteria.fruit.n.veg <- ifelse(diet.binary.eatwell$Fruits.and.vegetables.portion >= 5, 1, 0)

# Assign criteria for fish intake
diet.binary.eatwell$criteria.fish <- ifelse(diet.binary.eatwell$Oily.fish >= 20, 1, 0)
diet.binary.eatwell <- diet.binary.eatwell %>%
  mutate(criteria.fish = case_when(
    Total.fish >= 20 & !is.na(Oily.fish) ~ 1,  # 1 point for >= 20g/d of fish
    Total.fish >= 20 & is.na(Oily.fish) ~ 0.5,  # 0.5 points if oily fish is NOT consumed but total fish is >= 20g/d
    Total.fish < 20 ~ 0,  # 0 points for <20g/d of fish
    TRUE ~ NA))

diet.binary.eatwell$criteria.oily.fish.10 <- ifelse(diet.binary.eatwell$Oily.fish >= 10, 1, 0)
diet.binary.eatwell$criteria.nonoily.fish.10 <- ifelse(diet.binary.eatwell$Nonoily.fish >= 10, 1, 0)
diet.binary.eatwell$criteria.fish.20 <- ifelse(diet.binary.eatwell$Total.fish >= 20, 1, 0)

diet.binary.eatwell$criteria.oily.fish.20 <- ifelse(diet.binary.eatwell$Oily.fish >= 20, 1, 0)
diet.binary.eatwell$criteria.nonoily.fish.20 <- ifelse(diet.binary.eatwell$Nonoily.fish >= 20, 1, 0)
diet.binary.eatwell$criteria.fish.40 <- ifelse(diet.binary.eatwell$Total.fish >= 40, 1, 0)

# Assign criteria for red and processed meat intake
diet.binary.eatwell$criteria.red.meat <- ifelse(diet.binary.eatwell$Red.and.processed.meat <= 70, 1, 0)

# Assign criteria for fiber intake
diet.binary.eatwell$criteria.fibre <- ifelse(diet.binary.eatwell$Fibre >= 22.6, 1, 0)

# Assign criteria for sodium intake
diet.binary.eatwell$criteria.sodium <- ifelse(diet.binary.eatwell$Sodium <= 2363, 1, 0)

# Assign criteria for free sugar intake
diet.binary.eatwell$criteria.free.sugar <- ifelse(diet.binary.eatwell$Free.sugar <= 5, 1, 0)

# Assign criteria for SFA intake
diet.binary.eatwell$criteria.SFA <- ifelse(diet.binary.eatwell$Saturated.fatty.acids <= 11, 1, 0)

# Assign criteria for total fat intake
diet.binary.eatwell$criteria.total.fat <- ifelse(diet.binary.eatwell$Fat <= 35, 1, 0)

# Assign criteria for carbohydrate intake
diet.binary.eatwell$criteria.carbohydrate <- ifelse(diet.binary.eatwell$Carbohydrate >= 50, 1, 0)

# Assign criteria for protein intake
diet.binary.eatwell$criteria.protein <- ifelse(diet.binary.eatwell$Protein >= 14.5 & diet.binary.eatwell$Protein <= 15.5, 1, 0)

# Assign criteria for water intake
diet.binary.eatwell$criteria.water <- ifelse(diet.binary.eatwell$Water >= 6, 1, 0)

# Criteria by gender ----
# Assign criteria for kilocalorie intake
diet.binary.eatwell <- diet.binary.eatwell %>%
  mutate(criteria.kilocalories = ifelse(
    (Sex == "Male" & Kilocalories >= 2250 & Kilocalories <= 2750) |
    (Sex == "Female" & Kilocalories >= 1800 & Kilocalories <= 2200),
    1, 0))

# Calculate the sum of criteria met for each participant
diet.binary.eatwell <- diet.binary.eatwell %>%
  mutate(BEWS =
           criteria.fruit.n.veg + criteria.fish +
           criteria.red.meat + criteria.fibre +
           criteria.sodium + criteria.free.sugar +
           criteria.SFA + criteria.total.fat +
           criteria.carbohydrate + criteria.protein +
           criteria.water + criteria.kilocalories)

# Save the dataset with the number of criteria met
write.csv(diet.binary.eatwell, file.path(derived_dir, "diet indices/BEWSscore.csv"), row.names = FALSE)

# Filter participants with at least 2 recalls
diet.binary.eatwell.select <- diet.binary.eatwell %>%
  filter(Participant.ID %in% participants.recall.over2$Participant.ID)

# Save the dataset with the number of criteria met
write.csv(diet.binary.eatwell.select, file.path(derived_dir, "diet indices/BEWSscoreselected.csv"), row.names = FALSE)

# Describe the distribution of the number of criteria met
library(psych)
describe(diet.binary.eatwell.select$BEWS)

# GEWS ----
# Select the variables into a separate dataset for alternative Eatwell evaluation ----
diet.graded.eatwell <- data.frame(matrix(ncol = 3, nrow = nrow(demographics)))

# Select Participant ID, sex, and group from the baseline dataset
diet.graded.eatwell[, 1:3] <- demographics[,c(1, 3, 27)]

# Rename the columns to match the original variable names
names(diet.graded.eatwell) <- colnames(demographics[,c(1, 3, 27)])

# Fruit and Vegetables ----
# Define the list of fruit and vegetable food groups to include
fruit.n.vegetable.list <- names(p.24h.foodgroups.average)[c(2, 5, 8, 15, 48, 77,
                                                            26, 52, 60, 63, 82, 51, 85,
                                                            19, 23, 29)]

# Calculate dried fruit portions (30g as one portion)
dried.fruit.portion <- p.24h.foodgroups.average$Dried.fruit / 30

# Calculate fruit juice portions, with >150ml considered as 1 portion
fruit.juice.portion <- p.24h.foodgroups.average$Fruit.juice / 150
fruit.juice.portion[fruit.juice.portion > 1] <- 1  # Any portion larger than 1 is considered as 1

# Calculate beans and legumes portions, with >80g considered as 1 portion
beans.portion <- p.24h.foodgroups.average$Legumes.and.pulses / 80
beans.portion[beans.portion > 1] <- 1  # Any portion larger than 1 is considered as 1

# Calculate total portions of fresh fruits and vegetables (excluding dried fruit, fruit juice, and beans)
fruit.n.vegetables.portion <- rowSums(p.24h.foodgroups.average[fruit.n.vegetable.list[1:13]], na.rm = TRUE) / 80 +
                              dried.fruit.portion + fruit.juice.portion + beans.portion

# Merge fruit and vegetables into the diet quality dataframe
diet.graded.eatwell$Fruits.and.vegetables.portion <- fruit.n.vegetables.portion

# Other Nutritional Aspects ----
# Add oily fish intake
diet.graded.eatwell$Oily.fish <- p.24h.foodgroups.average$Oily.fish

# Calculate and add total fish intake
diet.graded.eatwell$Total.fish <- p.24h.foodgroups.average$Oily.fish +
                                  p.24h.foodgroups.average$Shellfish +
                                  p.24h.foodgroups.average$White.fish.and.tinned.tuna +
                                  p.24h.foodgroups.average$Breaded.battered.fish

# Calculate and add red and processed meat intake
diet.graded.eatwell$Red.and.processed.meat <- p.24h.foodgroups.average$Beef +
                                              p.24h.foodgroups.average$Lamb +
                                              p.24h.foodgroups.average$Pork +
                                              p.24h.foodgroups.average$Other.meat..offal +
                                              p.24h.foodgroups.average$Processed.meat

# Add fiber intake
diet.graded.eatwell$Fibre <- p.24h.nutrients.average$Englyst.fibre

# Add sodium intake
diet.graded.eatwell$Sodium <- p.24h.nutrients.average$Sodium

# Add free sugar intake
diet.graded.eatwell$Free.sugar <- p.24h.nutrients.average$Free.sugar * 4 * 4 / p.24h.nutrients.average$Energy * 100

# Add saturated fatty acids intake
diet.graded.eatwell$Saturated.fatty.acids <- p.24h.nutrients.average$Saturated.fatty.acids * 9 * 4 / p.24h.nutrients.average$Energy * 100

# Add total fat intake
diet.graded.eatwell$Fat <- p.24h.nutrients.average$Fat * 9 * 4 / p.24h.nutrients.average$Energy * 100

# Add carbohydrate intake
diet.graded.eatwell$Carbohydrate <- p.24h.nutrients.average$Carbohydrate * 4 * 4 / p.24h.nutrients.average$Energy * 100

# Add protein intake
diet.graded.eatwell$Protein <- p.24h.nutrients.average$Protein * 4 * 4 / p.24h.nutrients.average$Energy * 100

# Add water intake
diet.graded.eatwell$Water <- p.24h.foods.average$Drinking.water.intake

# Add kilocalorie intake
diet.graded.eatwell$Kilocalories <- p.24h.nutrients.average$Energy / 4

# Assign Criteria ----
# Assign points for fruit and vegetable intake
diet.graded.eatwell <- diet.graded.eatwell %>%
  mutate(criteria.fruit.n.veg = case_when(
    Fruits.and.vegetables.portion >= 400 / 80 ~ 5,
    Fruits.and.vegetables.portion >= 350 / 80 & Fruits.and.vegetables.portion < 400 / 80 ~ 4,
    Fruits.and.vegetables.portion >= 300 / 80 & Fruits.and.vegetables.portion < 350 / 80 ~ 3,
    Fruits.and.vegetables.portion >= 250 / 80 & Fruits.and.vegetables.portion < 300 / 80 ~ 2,
    Fruits.and.vegetables.portion >= 200 / 80 & Fruits.and.vegetables.portion < 250 / 80 ~ 1,
    Fruits.and.vegetables.portion < 200 / 80 ~ 0,
    TRUE ~ NA))

# Assign points for total fish intake
diet.graded.eatwell <- diet.graded.eatwell %>%
  mutate(total.fish = case_when(
    Total.fish >= 20 ~ 5,
    Total.fish >= 17.5 & Total.fish < 20 ~ 4,
    Total.fish >= 15 & Total.fish < 17.5 ~ 3,
    Total.fish >= 12.5 & Total.fish < 15 ~ 2,
    Total.fish >= 10 & Total.fish < 12.5 ~ 1,
    Total.fish < 10 ~ 0,
    TRUE ~ NA))

# Assign points for oily fish intake
diet.graded.eatwell <- diet.graded.eatwell %>%
  mutate(oily.fish = case_when(
    Oily.fish >= 10 ~ 5,
    Oily.fish >= 8.75 & Oily.fish < 10 ~ 4,
    Oily.fish >= 7.5 & Oily.fish < 8.75 ~ 3,
    Oily.fish >= 6.25 & Oily.fish < 7.5 ~ 2,
    Oily.fish >= 5 & Oily.fish < 6.25 ~ 1,
    Oily.fish < 5 ~ 0,
    TRUE ~ NA))

# Calculate the average fish score (including both total and oily fish)
diet.graded.eatwell <- diet.graded.eatwell %>%
  mutate(criteria.fish = (total.fish + oily.fish) / 2)

# Assign points for red and processed meat intake
diet.graded.eatwell <- diet.graded.eatwell %>%
  mutate(criteria.red.meat = case_when(
    Red.and.processed.meat <= 70 ~ 5,
    Red.and.processed.meat < 78.5 & Red.and.processed.meat > 70 ~ 4,
    Red.and.processed.meat < 87.5 & Red.and.processed.meat >= 78.5 ~ 3,
    Red.and.processed.meat < 96.25 & Red.and.processed.meat >= 87.5 ~ 2,
    Red.and.processed.meat < 105 & Red.and.processed.meat >= 96.25 ~ 1,
    Red.and.processed.meat >= 105 ~ 0,
    TRUE ~ NA))

# Assign points for fiber intake
diet.graded.eatwell <- diet.graded.eatwell %>%
  mutate(criteria.fibre = case_when(
    Fibre >= 22.6 ~ 5,
    Fibre >= 19.775 & Fibre < 22.6 ~ 4,
    Fibre >= 16.95 & Fibre < 19.775 ~ 3,
    Fibre >= 14.125 & Fibre < 16.95 ~ 2,
    Fibre >= 11.3 & Fibre < 14.125 ~ 1,
    Fibre < 11.3 ~ 0,
    TRUE ~ NA))

# Assign points for sodium intake
diet.graded.eatwell <- diet.graded.eatwell %>%
  mutate(criteria.sodium = case_when(
    Sodium <= 2363 ~ 5,
    Sodium > 2363 & Sodium <= 2658.375 ~ 4,
    Sodium > 2658.375 & Sodium <= 2953.65 ~ 3,
    Sodium > 2953.65 & Sodium <= 3249.025 ~ 2,
    Sodium > 3249.025 & Sodium <= 3544.5 ~ 1,
    Sodium > 3544.5 ~ 0,
    TRUE ~ NA))

# Assign points for free sugar intake
diet.graded.eatwell <- diet.graded.eatwell %>%
  mutate(criteria.free.sugar = case_when(
    Free.sugar <= 5 ~ 5,
    Free.sugar > 5 & Free.sugar <= 5.625 ~ 4,
    Free.sugar > 5.625 & Free.sugar <= 6.25 ~ 3,
    Free.sugar > 6.25 & Free.sugar <= 6.875 ~ 2,
    Free.sugar > 6.875 & Free.sugar <= 7.5 ~ 1,
    Free.sugar > 7.5 ~ 0,
    TRUE ~ NA))

# Assign points for saturated fatty acid (SFA) intake
diet.graded.eatwell <- diet.graded.eatwell %>%
  mutate(criteria.SFA = case_when(
    Saturated.fatty.acids <= 11 ~ 5,
    Saturated.fatty.acids > 11 & Saturated.fatty.acids <= 12.375 ~ 4,
    Saturated.fatty.acids > 12.375 & Saturated.fatty.acids <= 13.75 ~ 3,
    Saturated.fatty.acids > 13.75 & Saturated.fatty.acids <= 15.125 ~ 2,
    Saturated.fatty.acids > 15.125 & Saturated.fatty.acids <= 16.5 ~ 1,
    Saturated.fatty.acids > 16.5 ~ 0,
    TRUE ~ NA))

# Assign points for total fat intake
diet.graded.eatwell <- diet.graded.eatwell %>%
  mutate(criteria.total.fat = case_when(
    Fat <= 35 ~ 5,
    Fat > 35 & Fat <= 39.375 ~ 4,
    Fat > 39.375 & Fat <= 43.75 ~ 3,
    Fat > 43.75 & Fat <= 48.125 ~ 2,
    Fat > 48.125 & Fat <= 52.5 ~ 1,
    Fat > 52.5 ~ 0,
    TRUE ~ NA))

# Assign points for carbohydrate intake
diet.graded.eatwell <- diet.graded.eatwell %>%
  mutate(criteria.carbohydrate = case_when(
    Carbohydrate >= 50 ~ 5,
    Carbohydrate >= 43.75 & Carbohydrate < 50 ~ 4,
    Carbohydrate >= 37.5 & Carbohydrate < 43.75 ~ 3,
    Carbohydrate >= 31.25 & Carbohydrate < 37.5 ~ 2,
    Carbohydrate >= 25 & Carbohydrate < 31.25 ~ 1,
    Carbohydrate < 25 ~ 0,
    TRUE ~ NA))

# Assign points for protein intake
diet.graded.eatwell <- diet.graded.eatwell %>%
  mutate(criteria.protein = case_when(
    Protein >= 14.5 & Protein <= 15.5 ~ 5,
    (Protein >= 12.5 & Protein < 14.5) | (Protein > 15.5 & Protein <= 17.5) ~ 4,
    (Protein >= 10.5 & Protein < 12.5) | (Protein > 17.5 & Protein <= 19.5) ~ 3,
    (Protein >= 8.5 & Protein < 10.5) | (Protein > 19.5 & Protein <= 21.5) ~ 2,
    (Protein >= 6.5 & Protein < 8.5) | (Protein > 21.5 & Protein <= 23.5) ~ 1,
    Protein > 23.5 | Protein < 6.5 ~ 0,
    TRUE ~ NA))

# Assign points for water intake
diet.graded.eatwell <- diet.graded.eatwell %>%
  mutate(criteria.water = case_when(
    Water >= 6 ~ 5,
    Water >= 5.25 & Water < 6 ~ 4,
    Water >= 4.5 & Water < 5.25 ~ 3,
    Water >= 3.75 & Water < 4.5 ~ 2,
    Water >= 3 & Water < 3.75 ~ 1,
    Water < 3 ~ 0,
    TRUE ~ NA))

# Separate by Gender ----
# Assign points for kilocalorie intake
diet.graded.eatwell <- diet.graded.eatwell %>%
  mutate(
    criteria.kilocalories = case_when(
      Sex == "Male" & Kilocalories < 2750 ~ 5,
      Sex == "Male" & Kilocalories >= 2750 & Kilocalories < 3000 ~ 4,
      Sex == "Male" & Kilocalories >= 3000 & Kilocalories < 3250 ~ 3,
      Sex == "Male" & Kilocalories >= 3250 & Kilocalories < 3500 ~ 2,
      Sex == "Male" & Kilocalories >= 3500 & Kilocalories < 3750 ~ 1,
      Sex == "Male" & Kilocalories >= 3750 ~ 0,
      Sex == "Female" & Kilocalories < 2200 ~ 5,
      Sex == "Female" & Kilocalories >= 2200 & Kilocalories < 2400 ~ 4,
      Sex == "Female" & Kilocalories >= 2400 & Kilocalories < 2600 ~ 3,
      Sex == "Female" & Kilocalories >= 2600 & Kilocalories < 2800 ~ 2,
      Sex == "Female" & Kilocalories >= 2800 & Kilocalories < 3000 ~ 1,
      Sex == "Female" & Kilocalories >= 3000 ~ 0,
      TRUE ~ NA))

# Calculate the sum of criteria met for each participant
diet.graded.eatwell <- diet.graded.eatwell %>%
  mutate(GEWS =
           criteria.fruit.n.veg + criteria.fish +
           criteria.red.meat + criteria.fibre +
           criteria.sodium + criteria.free.sugar +
           criteria.SFA + criteria.total.fat +
           criteria.carbohydrate + criteria.protein +
           criteria.water + criteria.kilocalories)

# Save the dataset with the number of criteria met
write.csv(diet.graded.eatwell, file.path(derived_dir, "diet indices/GEWSscore.csv"), row.names = FALSE)

# Filter participants with at least 2 recalls ----
diet.graded.eatwell.select <- diet.graded.eatwell %>%
  filter(Participant.ID %in% participants.recall.over2$Participant.ID)

# Save the dataset with the number of criteria met
write.csv(diet.graded.eatwell.select, file.path(derived_dir, "diet indices/GEWSscoreselected.csv"), row.names = FALSE)

# Describe the distribution of the number of criteria met
library(psych)
describe(diet.graded.eatwell.select$GEWS)

# HDI ----
# Select the variables into a separate dataset for HDI evaluation ----
diet.HDI <- data.frame(matrix(ncol = 2, nrow = nrow(demographics)))

# Select Participant ID and group (column 20) from the baseline dataset
diet.HDI[, 1:2] <- demographics[, c(1, 27)]

# Rename the columns to match the original variable names
names(diet.HDI) <- c("Participant.ID", "group")

# Add Components into Dataset ----
# Add Saturated Fatty Acids (SFA) intake
diet.HDI$SFA <- p.24h.nutrients.average$Saturated.fatty.acids * 9 * 4 / p.24h.nutrients.average$Energy * 100

# Add Polyunsaturated Fatty Acids (PUFA) intake
diet.HDI$PUFA <- (p.24h.nutrients.average$n.3.fatty.acids + p.24h.nutrients.average$n.6.fatty.acids) * 9 * 4 / p.24h.nutrients.average$Energy * 100

# Add Protein intake
diet.HDI$protein <- p.24h.nutrients.average$Protein * 4 * 4 / p.24h.nutrients.average$Energy * 100

# Add Total Carbohydrates intake
diet.HDI$CHO <- p.24h.nutrients.average$Carbohydrate * 4 * 4 / p.24h.nutrients.average$Energy * 100

# Add Dietary Fibre intake
diet.HDI$dietary.fibre <- p.24h.nutrients.average$Englyst.fibre

# Add Fruit and Vegetables intake
diet.HDI$fruit.n.veg <- rowSums(p.24h.foodgroups.average[c(2, 5, 8, 15, 48, 77, 26, 52, 60, 63, 82, 51, 85, 19)], na.rm = TRUE)

# Add Pulses and Nuts (using legumes and pulses data)
diet.HDI$pulse.nuts <- rowSums(p.24h.foodgroups.average[c(29, 40, 64, 83)], na.rm = TRUE)

# Add Free Sugars intake
diet.HDI$total.sugars <- p.24h.nutrients.average$Free.sugar * 4 * 4 / p.24h.nutrients.average$Energy * 100

# Add Fish consumption
diet.HDI$fish <- p.24h.foodgroups.average$Oily.fish +
  p.24h.foodgroups.average$Shellfish +
  p.24h.foodgroups.average$White.fish.and.tinned.tuna +
  p.24h.foodgroups.average$Breaded.battered.fish

# Add Red Meat and Meat Products consumption
diet.HDI$meat <- p.24h.foodgroups.average$Beef +
  p.24h.foodgroups.average$Lamb +
  p.24h.foodgroups.average$Pork +
  p.24h.foodgroups.average$Other.meat..offal +
  p.24h.foodgroups.average$Processed.meat

# Add Calcium intake
diet.HDI$calcium <- p.24h.nutrients.average$Calcium

# Assign Criteria ----
# Assign criteria for Saturated Fatty Acids (SFA) intake
diet.HDI$criteria.SFA <- ifelse(diet.HDI$SFA <= 10, 1, 0)

# Assign criteria for Polyunsaturated Fatty Acids (PUFA) intake
diet.HDI$criteria.PUFA <- ifelse(diet.HDI$PUFA >= 6 & diet.HDI$PUFA <= 10, 1, 0)

# Assign criteria for Protein intake
diet.HDI$criteria.protein <- ifelse(diet.HDI$protein >= 10 & diet.HDI$protein <= 15, 1, 0)

# Assign criteria for Carbohydrates intake
diet.HDI$criteria.CHO <- ifelse(diet.HDI$CHO >= 50 & diet.HDI$CHO <= 70, 1, 0)

# Assign criteria for Dietary Fibre intake
diet.HDI$criteria.dietary.fibre <- ifelse(diet.HDI$dietary.fibre >= 18 & diet.HDI$dietary.fibre <= 32, 1, 0)

# Assign criteria for Fruit and Vegetables intake
diet.HDI$criteria.fruit.n.veg <- ifelse(diet.HDI$fruit.n.veg >= 400, 1, 0)

# Assign criteria for Pulses and Nuts intake
diet.HDI$criteria.pulse.nuts <- ifelse(diet.HDI$pulse.nuts >= 30, 1, 0)

# Assign criteria for Total Sugars intake
diet.HDI$criteria.total.sugars <- ifelse(diet.HDI$total.sugars <= 10, 1, 0)

# Assign criteria for Fish consumption
diet.HDI$criteria.fish <- ifelse(diet.HDI$fish >= 32, 1, 0)

# Assign criteria for Red Meat and Meat Products consumption
diet.HDI$criteria.red.meat <- ifelse(diet.HDI$meat <= 90, 1, 0)

# Assign criteria for Calcium intake
diet.HDI$criteria.calcium <- ifelse(diet.HDI$calcium >= 700, 1, 0)

# Calculate the sum of all criteria met for each participant (HDI score)
diet.HDI <- diet.HDI %>%
  mutate(HDI = criteria.SFA + criteria.PUFA + criteria.protein + criteria.CHO +
           criteria.dietary.fibre + criteria.fruit.n.veg + criteria.pulse.nuts +
           criteria.total.sugars + criteria.fish + criteria.red.meat + criteria.calcium)

# Save the dataset with the HDI score
write.csv(diet.HDI, file.path(derived_dir, "diet indices/HDIscore.csv"), row.names = FALSE)

# Filter Participants with at least 2 Recalls ----
diet.HDI.select <- diet.HDI %>%
  filter(Participant.ID %in% participants.recall.over2$Participant.ID)

# Save the dataset with the HDI score
write.csv(diet.HDI.select, file.path(derived_dir, "diet indices/HDIscoreselected.csv"), row.names = FALSE)

# Describe the distribution of the HDI scores
library(psych)
describe(diet.HDI.select$HDI)

# aHEI ----
# Select the variables into a separate dataset for aHEI evaluation ----
diet.aHEI <- data.frame(matrix(ncol = 3, nrow = nrow(demographics)))

# Select Participant ID, sex, and group from the baseline dataset
diet.aHEI[,1:3] <- demographics[,c(1, 3, 27)]

# Rename the columns to match the original variable names
names(diet.aHEI) <- colnames(demographics[,c(1, 3, 27)])

# Add Components into Dataset ----
# Add total vegetable intake
diet.aHEI$vegetables <- rowSums(p.24h.foods.average[c(150:154, 156:171, 173:182)], na.rm = TRUE)

# Add total fruit intake
diet.aHEI$fruits <- rowSums(p.24h.foods.average[c(183:201)], na.rm = TRUE)

# Add Sugar-Sweetened Beverages (SSB) and fruit juice intake
diet.aHEI$SSB.fruit.juice <- rowSums(p.24h.foods.average[c(3:8, 21, 23)], na.rm = TRUE)

# Add nuts and legumes intake
diet.aHEI$nuts.legumes <- rowSums(p.24h.foods.average[c(84:88, 145:146, 155, 172)], na.rm = TRUE)

# Add red and processed meat intake
diet.aHEI$red.processed.meat <- rowSums(p.24h.foods.average[c(121:124, 127:130)], na.rm = TRUE)

# Add trans fat intake as a percentage of total energy
diet.aHEI$trans.fat <- p.24h.nutrients.average$Trans.fatty.acids * 9 * 4 / p.24h.nutrients.average$Energy * 100

# Add long-chain fatty acids (EPA+DHA) intake based on oily fish intake
#The cutoff for optimal intake per ref (250 mg/d) is ~2 4-oz servings of fish /wk. Per Perez et al, a
# Serving of fish was assumed 100g (3.6 oz). We applied the cutoff for optimal intake as 2 servings per week.
diet.aHEI$long.chain.fatty.acids <- ifelse(is.na(p.24h.foods.average$Oily.fish.intake), 0, p.24h.foods.average$Oily.fish.intake * 125)

# Add Polyunsaturated Fatty Acids (PUFA) intake as a percentage of total energy
diet.aHEI$PUFA <- (p.24h.nutrients.average$n.3.fatty.acids + p.24h.nutrients.average$n.6.fatty.acids) * 4 * 9 / p.24h.nutrients.average$Energy * 100

# Add sodium intake
diet.aHEI$sodium <- p.24h.nutrients.average$Sodium

# Add whole grains intake (modified per Wang et al. 2014)
# Https://www.mdpi.com/2072-6643/15/1/32 in supplementary table
diet.aHEI$whole.grains <- rowSums(p.24h.foodgroups.average[c(11, 39, 41, 92:93)], na.rm = TRUE)

# Add alcohol intake
diet.aHEI$alcohol <- rowSums(p.24h.foods.average[c(25:31)], na.rm = TRUE)

# Assign Scores for Components ----
# Assign scores for vegetable intake
diet.aHEI$vegetable.score <- ifelse((diet.aHEI$vegetables / 5) * 10 > 10, 10,
                                    ifelse((diet.aHEI$vegetables / 5) * 10 < 0, 0,
                                           (diet.aHEI$vegetables / 5) * 10))

# Assign scores for fruit intake
diet.aHEI$fruit.score <- ifelse((diet.aHEI$fruits / 4) * 10 > 10, 10,
                                ifelse((diet.aHEI$fruits / 4) * 10 < 0, 0,
                                       (diet.aHEI$fruits / 4) * 10))

# Assign scores for SSB and fruit juice intake
diet.aHEI$SSB.fruit.juice.score <- ifelse(diet.aHEI$SSB.fruit.juice >= 1, 0,
                                          ifelse(diet.aHEI$SSB.fruit.juice == 0, 10,
                                                 (1 - diet.aHEI$SSB.fruit.juice) * 10))

# Assign scores for nuts and legumes intake
diet.aHEI$nuts.legumes.score <- ifelse(diet.aHEI$nuts.legumes >= 1, 10,
                                       ifelse(diet.aHEI$nuts.legumes == 0, 0,
                                              diet.aHEI$nuts.legumes * 10))

# Assign scores for red and processed meat intake
diet.aHEI$red.processed.meat.score <- ifelse(diet.aHEI$red.processed.meat >= 1.5, 0,
                                             ifelse(diet.aHEI$red.processed.meat == 0, 10,
                                                    (1.5 - diet.aHEI$red.processed.meat) / 1.5 * 10))

# Assign scores for trans fat intake
diet.aHEI$trans.fat.score <- ifelse(diet.aHEI$trans.fat >= 4, 0,
                                    ifelse(diet.aHEI$trans.fat <= 0.5, 10,
                                           (4 - diet.aHEI$trans.fat) / 3.5 * 10))

# Assign scores for long-chain (n-3) fats (EPA+DHA)
diet.aHEI$long.chain.fatty.acids.score <- ifelse(diet.aHEI$long.chain.fatty.acids >= 250, 10, ifelse(diet.aHEI$long.chain.fatty.acids == 0, 0, diet.aHEI$long.chain.fatty.acids / 250 * 10))

# Assign scores for Polyunsaturated Fats (PUFA)
diet.aHEI$PUFA.score <- ifelse(diet.aHEI$PUFA >= 10, 10,
                               ifelse(diet.aHEI$PUFA <= 2, 0,
                                      (diet.aHEI$PUFA - 2) / 8 * 10))

# Assign scores for sodium intake using deciles
sodium.deciles <- quantile(diet.aHEI$sodium, probs = seq(0, 1, by = 1/11), na.rm = TRUE)
diet.aHEI <- diet.aHEI %>%
  mutate(sodium.score = case_when(
    sodium <= sodium.deciles[12] & sodium >= sodium.deciles[11] ~ 0 ,
    sodium < sodium.deciles[11] & sodium >= sodium.deciles[10] ~ 1,
    sodium < sodium.deciles[10] & sodium >= sodium.deciles[9] ~ 2,
    sodium < sodium.deciles[9] & sodium >= sodium.deciles[8] ~ 3,
    sodium < sodium.deciles[8] & sodium >= sodium.deciles[7] ~ 4,
    sodium < sodium.deciles[7] & sodium >= sodium.deciles[6] ~ 5,
    sodium < sodium.deciles[6] & sodium >= sodium.deciles[5] ~ 6,
    sodium < sodium.deciles[5] & sodium >= sodium.deciles[4] ~ 7,
    sodium < sodium.deciles[4] & sodium >= sodium.deciles[3] ~ 8,
    sodium < sodium.deciles[3] & sodium >= sodium.deciles[2] ~ 9,
    sodium < sodium.deciles[2] & sodium >= sodium.deciles[1] ~ 10,
    TRUE ~ NA))

# Assign Scores for Components Separated by Gender ----
# Assign scores for whole grains intake, separated by gender
diet.aHEI <- diet.aHEI %>%
  mutate(whole.grains.score = case_when(
    # Assign scores for females
    Sex == "Female" & whole.grains >= 75 ~ 10,
    Sex == "Female" & whole.grains == 0 ~ 0,
    Sex == "Female" & whole.grains < 75 ~ whole.grains / 75 * 10,
    # Assign scores for males
    Sex == "Male" & whole.grains >= 90 ~ 10,
    Sex == "Male" & whole.grains == 0 ~ 0,
    Sex == "Male" & whole.grains < 90 ~ whole.grains / 90 * 10,
    whole.grains == 0 ~ 0,
    TRUE ~ NA))

# Assign scores for alcohol intake, separated by gender
diet.aHEI <- diet.aHEI %>%
  mutate(alcohol.score = case_when(
    # Assign scores for females
    Sex == "Female" & alcohol >= 2.5 ~ 0,
    Sex == "Female" & alcohol <= 1.5 ~ 10,
    Sex == "Female" & alcohol < 2.5 & alcohol > 1.5 ~ 10 - (alcohol - 1.5) * 10 / 1,
    # Assign scores for males
    Sex == "Male" & alcohol >= 3.5 ~ 0,
    Sex == "Male" & alcohol <= 2.0 ~ 10,
    Sex == "Male" & alcohol < 3.5 & alcohol > 2.0 ~ 10 - (alcohol - 2.0) * 10 / 1.5,
    TRUE ~ NA))

# Calculate the sum of all criteria scores (total aHEI score)
diet.aHEI <- diet.aHEI %>%
  mutate(aHEI =
         vegetable.score + fruit.score + SSB.fruit.juice.score +
         nuts.legumes.score + red.processed.meat.score + trans.fat.score +
         long.chain.fatty.acids.score + PUFA.score + sodium.score +
         whole.grains.score + alcohol.score)

# Calculate the aHEI score without alcohol
diet.aHEI <- diet.aHEI %>%
  mutate(aHEInonalc =
           vegetable.score + fruit.score + SSB.fruit.juice.score +
           nuts.legumes.score + red.processed.meat.score + trans.fat.score +
           long.chain.fatty.acids.score + PUFA.score + sodium.score +
           whole.grains.score)

write.csv(diet.aHEI, file.path(derived_dir, "diet indices/aHEIscore.csv"), row.names = FALSE)

# Filter Participants with at least 2 Recalls ----
diet.aHEI.select <- diet.aHEI %>%
  filter(Participant.ID %in% participants.recall.over2$Participant.ID)

write.csv(diet.aHEI.select, file.path(derived_dir, "diet indices/aHEIscoreselected.csv"), row.names = FALSE)

# Describe the distribution of the total aHEI scores using the 'psych' package
library(psych)
describe(diet.aHEI.select$aHEI)
describe(diet.aHEI.select$aHEInonalc)

# DASH ----
# Select the variables into a separate dataset for DASH evaluation ----
diet.DASH <- data.frame(matrix(ncol = 2, nrow = nrow(demographics)))

# Select Participant ID and group from the baseline dataset
diet.DASH[,c(1:2)] <- demographics[,c(1, 27)]

# Rename the columns to match the original variable names
names(diet.DASH) <- c("Participant.ID", "group")

# Add DASH Components into Dataset ----
# Add total fruit intake
diet.DASH$fruits <- rowSums(p.24h.foods.average[c(5:8, 183:201)], na.rm = TRUE)

# Add total vegetable intake
diet.DASH$vegetables <- rowSums(p.24h.foods.average[c(150:154, 156:171, 173:182)], na.rm = TRUE)

# Add nuts and legumes intake
diet.DASH$nuts.legumes <- rowSums(p.24h.foods.average[c(84:88, 145:146, 155, 172)], na.rm = TRUE)

# Add whole grains intake
diet.DASH$whole.grains <- rowSums(p.24h.foods.average[c(32:34,37:38,47,98, 100, 103, 104)], na.rm = TRUE)

# Add low-fat dairy products intake, calculated from an additional dataset
appendixfood <- read.csv(file.path(raw_dir, "24hr/appendixtofoods.csv"))
appendixfood <- appendixfood %>% filter(Participant.ID %in% p.24h.nutrients.average$Participant.ID)

# Replace "half" with 0.5 and "6+" with 6 in the Milk intake columns, and convert to numeric
appendixfood <- appendixfood %>%
  mutate(across(starts_with("Milk.intake"), ~ gsub("half", "0.5", .))) %>%
  mutate(across(starts_with("Milk.intake"), ~ gsub("6\\+", "6", .))) %>%
  mutate(across(starts_with("Milk.intake"), as.numeric)) %>%
  mutate(across(starts_with("Milk.intake"), ~ ifelse(
    get(paste0("Type.milk.consumed...Instance.", sub("Milk.intake...Instance.", "", cur_column()))) %in% c("semiskimmed", "skimmed"),
    ., NA)))

# Calculate averages for semiskimmed milk consumption (instances 0 to 4)
appendixfood <- appendixfood %>%
  rowwise() %>%
  mutate(semiskimmed.mean = mean(
    c(ifelse(`Type.milk.consumed...Instance.0` == "semiskimmed", `Milk.intake...Instance.0`, 0),
      ifelse(`Type.milk.consumed...Instance.1` == "semiskimmed", `Milk.intake...Instance.1`, 0),
      ifelse(`Type.milk.consumed...Instance.2` == "semiskimmed", `Milk.intake...Instance.2`, 0),
      ifelse(`Type.milk.consumed...Instance.3` == "semiskimmed", `Milk.intake...Instance.3`, 0),
      ifelse(`Type.milk.consumed...Instance.4` == "semiskimmed", `Milk.intake...Instance.4`, 0)),
    na.rm = TRUE)) %>% ungroup()

# Calculate averages for skimmed milk consumption (instances 0 to 4)
appendixfood <- appendixfood %>%
  rowwise() %>%
  mutate(skimmed.mean = mean(
    c(ifelse(`Type.milk.consumed...Instance.0` == "skimmed", `Milk.intake...Instance.0`, 0),
      ifelse(`Type.milk.consumed...Instance.1` == "skimmed", `Milk.intake...Instance.1`, 0),
      ifelse(`Type.milk.consumed...Instance.2` == "skimmed", `Milk.intake...Instance.2`, 0),
      ifelse(`Type.milk.consumed...Instance.3` == "skimmed", `Milk.intake...Instance.3`, 0),
      ifelse(`Type.milk.consumed...Instance.4` == "skimmed", `Milk.intake...Instance.4`, 0)),
    na.rm = TRUE)) %>% ungroup()

# Merge the milk data with the main dietary data
appendix <- merge(appendixfood[,c(1, 87:88)], p.24h.foods.average[, c(60, 105, 109, 111, 202)], by = "Participant.ID")

# Add the total low-fat dairy intake to the DASH dataset
diet.DASH$low.fat.dairy <- rowSums(appendix[c(2:7)], na.rm = TRUE)

# Add sodium intake
diet.DASH$sodium <- p.24h.nutrients.average$Sodium

# Add sweetened beverages (SSB) and fruit juice intake
diet.DASH$SSB.fruit.juice <- rowSums(p.24h.foods.average[c(3:4, 21, 23)], na.rm = TRUE)

# Add red and processed meat intake
diet.DASH$red.processed.meat <- rowSums(p.24h.foods.average[c(121:124, 127:130)], na.rm = TRUE)

# Assign Points Based on DASH Components ----
# Assign points for fruit intake
diet.DASH$fruits.score <- ifelse(diet.DASH$fruits <= 0.7, 1,
                                 ifelse(diet.DASH$fruits <= 1.4, 2,
                                        ifelse(diet.DASH$fruits <= 2.1, 3,
                                               ifelse(diet.DASH$fruits <= 2.8, 4, 5))))

# Assign points for vegetable intake
diet.DASH$vegetables.score <- ifelse(diet.DASH$vegetables <= 1.1, 1,
                                     ifelse(diet.DASH$vegetables <= 2.2, 2,
                                            ifelse(diet.DASH$vegetables <= 3.3, 3,
                                                   ifelse(diet.DASH$vegetables <= 4.4, 4, 5))))

# Assign points for nuts and legumes intake
diet.DASH$nuts.legumes.score <- ifelse(diet.DASH$nuts.legumes <= 0.3, 1,
                                       ifelse(diet.DASH$nuts.legumes <= 0.6, 2,
                                              ifelse(diet.DASH$nuts.legumes <= 0.9, 3,
                                                     ifelse(diet.DASH$nuts.legumes <= 1.2, 4, 5))))

# Assign points for whole grains intake
diet.DASH$whole.grains.score <- ifelse(diet.DASH$whole.grains <= 0.5, 1,
                                       ifelse(diet.DASH$whole.grains <= 1, 2,
                                              ifelse(diet.DASH$whole.grains <= 1.5, 3,
                                                     ifelse(diet.DASH$whole.grains <= 2, 4, 5))))

# Assign points for low-fat dairy intake
diet.DASH$low.fat.dairy.score <- ifelse(diet.DASH$low.fat.dairy <= 0.5, 1,
                                        ifelse(diet.DASH$low.fat.dairy <= 1, 2,
                                               ifelse(diet.DASH$low.fat.dairy <= 1.5, 3,
                                                      ifelse(diet.DASH$low.fat.dairy <= 2, 4, 5))))

# Assign points for sodium intake (reverse scoring)
diet.DASH$sodium.score <- ifelse(diet.DASH$sodium >= 2676, 1,
                                 ifelse(diet.DASH$sodium >= 2080, 2,
                                        ifelse(diet.DASH$sodium >= 1484, 3,
                                               ifelse(diet.DASH$sodium >= 1041, 4, 5))))

# Assign points for sweetened beverages (SSB) and fruit juice intake (reverse scoring)
diet.DASH$SSB.fruit.juice.score <- ifelse(diet.DASH$SSB.fruit.juice >= 1.2, 1,
                                          ifelse(diet.DASH$SSB.fruit.juice >= 0.9, 2,
                                                 ifelse(diet.DASH$SSB.fruit.juice >= 0.6, 3,
                                                        ifelse(diet.DASH$SSB.fruit.juice >= 0.3, 4, 5))))

# Assign points for red and processed meat intake (reverse scoring)
diet.DASH$red.processed.meat.score <- ifelse(diet.DASH$red.processed.meat >= 1.8, 1,
                                             ifelse(diet.DASH$red.processed.meat >= 1.35, 2,
                                                    ifelse(diet.DASH$red.processed.meat >= 0.9, 3,
                                                           ifelse(diet.DASH$red.processed.meat >= 0.45, 4, 5))))

# Calculate the sum of all criteria scores (total DASH score)
diet.DASH <- diet.DASH %>%
  mutate(DASH =
           fruits.score + vegetables.score + nuts.legumes.score +
           whole.grains.score + low.fat.dairy.score + sodium.score +
           SSB.fruit.juice.score + red.processed.meat.score)

write.csv(diet.DASH, file.path(derived_dir, "diet indices/DASHscore.csv"), row.names = FALSE)

# Filter Participants with at least 2 Recalls ----
diet.DASH.select <- diet.DASH %>%
  filter(Participant.ID %in% participants.recall.over2$Participant.ID)

write.csv(diet.DASH.select, file.path(derived_dir, "diet indices/DASHscoreselected.csv"), row.names = FALSE)

# Describe the distribution of the total DASH scores
library(psych)
describe(diet.DASH.select$DASH)

# PDI ----
# Select the variables into a separate dataset for PDI evaluation ----
diet.PDI <- data.frame(matrix(ncol = 2, nrow = nrow(demographics))) # Set up a blank dataframe to save the data
diet.PDI[, 1:2] <- demographics[, c(1, 27)] # Select Participant ID and group
names(diet.PDI) <- c("Participant.ID", "group") # Rename the dataframe columns to match the original variable names

# Add PDI Components into Dataset ----
# Healthy components:

# Whole grains
names(p.24h.foods.average[c(32:34, 37:38, 47, 98, 100, 103, 104)])
diet.PDI$wholegrains <- rowSums(p.24h.foods.average[c(32:34, 37:38, 47, 98, 100, 103, 104)], na.rm = TRUE)

# Fruits
names(p.24h.foods.average[c(183:201)])
diet.PDI$fruits <- rowSums(p.24h.foods.average[c(183:201)], na.rm = TRUE)

# Vegetables
names(p.24h.foods.average[c(150:154, 156:171, 173:182)])
diet.PDI$vegetables <- rowSums(p.24h.foods.average[c(150:154, 156:171, 173:182)], na.rm = TRUE)

# Nuts
names(p.24h.foods.average[c(84:88)])
diet.PDI$nuts <- rowSums(p.24h.foods.average[c(86:87)], na.rm = TRUE)

# Legumes
names(p.24h.foods.average[c(142, 145:146, 155, 172)])
diet.PDI$legumes <- rowSums(p.24h.foods.average[c(142, 145:146, 155, 172)], na.rm = TRUE)

# Vegetable oils
diet.PDI$vegetable.oils <- ifelse(is.na(p.24h.foodgroups.average$Olive.oil..drizzling.dunking), 0, p.24h.foodgroups.average$Olive.oil..drizzling.dunking)

# Tea and coffee
names(p.24h.foods.average[c(10:19)])
diet.PDI$coffee.tea <- rowSums(p.24h.foods.average[c(10:19)], na.rm = TRUE)

# Less healthy components:

# Fruit juices
names(p.24h.foods.average[c(5:8)])
diet.PDI$fruit.juices <- rowSums(p.24h.foods.average[c(5:8)], na.rm = TRUE)

# Refined grains
names(p.24h.foods.average[c(35:36, 40:45, 53:54, 57, 59, 90:91, 93, 97, 99, 101:102)])
diet.PDI$refined.grains <- rowSums(p.24h.foods.average[c(35:36, 40:45, 53:54, 57, 59, 90:91, 93, 97, 99, 101:102)], na.rm = TRUE)

# Potatoes
names(p.24h.foods.average[c(89, 147:149)])
diet.PDI$potatoes <- rowSums(p.24h.foods.average[c(89, 147:149)], na.rm = TRUE)

# Sugar-sweetened beverages (SSB)
names(p.24h.foods.average[c(3:4, 21, 23)])
diet.PDI$SSB <- rowSums(p.24h.foods.average[c(3:4, 21, 23)], na.rm = TRUE)

# Sweets and desserts
names(p.24h.foods.average[c(49:51, 55, 58, 62:68, 70:76, 78:83)])
diet.PDI$sweets.desserts <- rowSums(p.24h.foods.average[c(49:51, 55, 58, 62:68, 70:76, 78:83)], na.rm = TRUE)

# Animal-based foods:

# Dairy
names(p.24h.foods.average[c(9, 20:21, 60:63, 69, 105:115)])
diet.PDI$dairy <- rowSums(p.24h.foods.average[c(9, 20:21, 60:63, 69, 105:115)], na.rm = TRUE)

# Eggs
names(p.24h.foods.average[c(116:120)])
diet.PDI$egg <- rowSums(p.24h.foods.average[c(116:120)], na.rm = TRUE)

# Fish and seafood
names(p.24h.foods.average[c(131:139)])
diet.PDI$fish.seafood <- rowSums(p.24h.foods.average[c(131:139)], na.rm = TRUE)

# Meat
names(p.24h.foods.average[c(121:130)])
diet.PDI$meat <- rowSums(p.24h.foods.average[c(121:130)], na.rm = TRUE)
diet.PDI$processed.meat <- rowSums(p.24h.foods.average[c(121:124, 127:130)], na.rm = TRUE)
diet.PDI$poultry <- rowSums(p.24h.foods.average[c(125:126)], na.rm = TRUE)

# Miscellaneous animal-based foods
appendixfood <- read.csv(file.path(raw_dir, "24hr/appendixtofoods.csv"))

# Replace "half" with 0.5 and "4+" with 4, and convert to numeric
appendixfood <- appendixfood %>%
  mutate(across(starts_with("Homemade.soup"), ~ gsub("half", "0.5", .))) %>%
  mutate(across(starts_with("Homemade.soup"), ~ gsub("4\\+", "4", .))) %>%
  mutate(across(starts_with("Homemade.soup"), as.numeric)) %>%
  mutate(across(starts_with("Homemade.soup"), ~ ifelse(
    get(paste0("Ingredients.in.homemade.soup...Instance.", sub("Homemade.soup.intake...Instance.", "", cur_column()))) %in% "Meat",
    ., NA)))

# Calculate averages for homemade soup with meat (instances 0 to 4)
appendixfood <- appendixfood %>%
  rowwise() %>%
  mutate(homemade.soup.mean = mean(
    c(ifelse(`Ingredients.in.homemade.soup...Instance.0` == "Meat", `Homemade.soup.intake...Instance.0`, 0),
      ifelse(`Ingredients.in.homemade.soup...Instance.1` == "Meat", `Homemade.soup.intake...Instance.1`, 0),
      ifelse(`Ingredients.in.homemade.soup...Instance.2` == "Meat", `Homemade.soup.intake...Instance.2`, 0),
      ifelse(`Ingredients.in.homemade.soup...Instance.3` == "Meat", `Homemade.soup.intake...Instance.3`, 0),
      ifelse(`Ingredients.in.homemade.soup...Instance.4` == "Meat", `Homemade.soup.intake...Instance.4`, 0)),
    na.rm = TRUE)) %>% ungroup() %>%
  filter(Participant.ID %in% p.24h.nutrients.average$Participant.ID)

appendixfood <- appendixfood %>%
  mutate(across(starts_with("Canned.soup"), ~ gsub("half", "0.5", .))) %>%
  mutate(across(starts_with("Canned.soup"), ~ gsub("4\\+", "4", .))) %>%
  mutate(across(starts_with("Canned.soup"), as.numeric)) %>%
  mutate(across(starts_with("Canned.soup"), ~ ifelse(
    get(paste0("Ingredients.in.canned.soup...Instance.", sub("Canned.soup.intake...Instance.", "", cur_column()))) %in% "Meat",
    ., NA)))

# Calculate averages for canned soup with meat (instances 0 to 4)
appendixfood <- appendixfood %>%
  rowwise() %>%
  mutate(canned.soup.mean = mean(
    c(ifelse(`Ingredients.in.canned.soup...Instance.0` == "Meat", `Canned.soup.intake...Instance.0`, 0),
      ifelse(`Ingredients.in.canned.soup...Instance.1` == "Meat", `Canned.soup.intake...Instance.1`, 0),
      ifelse(`Ingredients.in.canned.soup...Instance.2` == "Meat", `Canned.soup.intake...Instance.2`, 0),
      ifelse(`Ingredients.in.canned.soup...Instance.3` == "Meat", `Canned.soup.intake...Instance.3`, 0),
      ifelse(`Ingredients.in.canned.soup...Instance.4` == "Meat", `Canned.soup.intake...Instance.4`, 0)),
    na.rm = TRUE)) %>% ungroup() %>%
  filter(Participant.ID %in% p.24h.nutrients.average$Participant.ID)

names(p.24h.foods.average[c(52, 56, 202)])
appendix <- merge(appendixfood[, c(1, 87, 88)], p.24h.foods.average[, c(52,56, 202)], by = "Participant.ID")

diet.PDI$miscellaneous.animal.based.foods <- rowSums(appendix[,c(3:5)], na.rm = TRUE)

# Define healthy and less healthy food groups
healthy.plant.foods <- c("wholegrains", "fruits", "vegetables", "nuts", "legumes", "vegetable.oils", "coffee.tea")
less.healthy.plant.foods <- c("fruit.juices", "refined.grains", "potatoes", "SSB", "sweets.desserts")
animal.foods <- c("dairy", "egg", "fish.seafood", "meat", "miscellaneous.animal.based.foods")
# "animal.fat",
# Function to calculate quartiles
calculate.scores <- function(data, food.groups, reverse = FALSE) {
  scores <- data.frame(matrix(ncol = length(food.groups), nrow = nrow(data)))
  colnames(scores) <- food.groups

  for (food in food.groups) {

    scores[[food]] <- rep(1, nrow(data))

    nonzero_idx <- which(data[[food]] != 0)

    if (length(nonzero_idx) > 0) {

      quartile_scores <- ntile(data[[food]][nonzero_idx], 4)
      scores[[food]][nonzero_idx] <- quartile_scores + 1
    }

    if (reverse) {
      scores[[food]] <- 6 - scores[[food]]
    }
  }
  return(scores)
}

healthy.scoresg <- calculate.scores(diet.PDI, healthy.plant.foods)
unhealthy.scoresg <- calculate.scores(diet.PDI, less.healthy.plant.foods)
animal.scoresg <- calculate.scores(diet.PDI, animal.foods)
all.scores <- cbind(healthy.scoresg, unhealthy.scoresg, animal.scoresg)

# General PDI
healthy.scoresp <- calculate.scores(diet.PDI, healthy.plant.foods)
unhealthy.scoresp <- calculate.scores(diet.PDI, less.healthy.plant.foods)
animal.scoresp <- calculate.scores(diet.PDI, animal.foods, reverse = TRUE)
all.scores$general.PDI <- rowSums(healthy.scoresp) + rowSums(unhealthy.scoresp) + rowSums(animal.scoresp)

# Healthy PDI (hPDI)
healthy.scoresh <- calculate.scores(diet.PDI, healthy.plant.foods)
unhealthy.scoresh <- calculate.scores(diet.PDI, less.healthy.plant.foods, reverse = TRUE)
animal.scoresh <- calculate.scores(diet.PDI, animal.foods, reverse = TRUE)
all.scores$hPDI <- rowSums(healthy.scoresh) + rowSums(unhealthy.scoresh) + rowSums(animal.scoresh)

# Unhealthy PDI (uPDI)
healthy.scoresu <- calculate.scores(diet.PDI, healthy.plant.foods, reverse = TRUE)
unhealthy.scoresu <- calculate.scores(diet.PDI, less.healthy.plant.foods)
animal.scoresu <- calculate.scores(diet.PDI, animal.foods, reverse = TRUE)
all.scores$uPDI <- rowSums(healthy.scoresu) + rowSums(unhealthy.scoresu) + rowSums(animal.scoresu)
all.scores$Participant.ID <- diet.PDI$Participant.ID
all.scores$group <- diet.PDI$group

all.scores$plant.components <- rowSums(all.scores[c(1:12)], na.rm = TRUE)
all.scores$healthy.plant.components <- rowSums(all.scores[c(1:7)], na.rm = TRUE)
all.scores$unhealthy.plant.components <- rowSums(all.scores[c(8:12)], na.rm = TRUE)
all.scores$meat.components <- rowSums(all.scores[c(13:17)], na.rm = TRUE)

write.csv(all.scores, file.path(derived_dir, "diet indices/PDIscore.csv"), row.names = FALSE)

# Filter Participants with at least 2 Recalls ----
diet.PDI.select <- all.scores %>%
  filter(Participant.ID %in% participants.recall.over2$Participant.ID)

write.csv(diet.PDI.select, file.path(derived_dir, "diet indices/PDIscoreselected.csv"), row.names = FALSE)

# Describe the PDI, hPDI, and uPDI scores
library(psych)
describe(diet.PDI.select$general.PDI)
describe(diet.PDI.select$hPDI)
describe(diet.PDI.select$uPDI)

# DII ----
# Select the variables into a separate dataset for DII evaluation ----
diet.DII <- data.frame(matrix(ncol = 2, nrow = nrow(demographics)))
# Select Participant ID and group
diet.DII[, 1:2] <- demographics[, c(1, 27)]
# Rename the dataframe columns to match the original variable names
names(diet.DII) <- c("Participant.ID", "group")

# DII Components ----
# Function to calculate DII score
calculate.DII <- function(intake, mean, sd, effect.score) {
  z.score <- (intake - mean) / sd
  percentile <- pnorm(z.score)
  centered.percentile <- (percentile * 2) - 1
  DII.score <- centered.percentile * effect.score
  return(DII.score)
}

# Energy
diet.DII$energy <- calculate.DII(p.24h.nutrients.average$Energy / 4, 2056, 338, 0.18)

# Alcohol
diet.DII$alcohol <- calculate.DII(p.24h.nutrients.average$Alcohol, 13.98, 3.72, -0.278)

# Caffeine calculation: This section calculates caffeine intake based on various beverages and chocolate consumption

# Caffeine #1 cup coffee = 240ml
#Instant coffee: https://fdc.nal.usda.gov/fdc-app.html#/food-details/174130/nutrients (26 mg/100 ml)
#Filtered coffee: https://fdc.nal.usda.gov/fdc-app.html#/food-details/171890/nutrients (40 mg/100 ml)
#Cappuccino: https://fdc.nal.usda.gov/fdc-app.html#/food-details/2346034/nutrients (36 mg/100 ml)
#Latte: https://fdc.nal.usda.gov/fdc-app.html#/food-details/2345946/nutrients (36 mg/100 ml)
#Espresso: https://fdc.nal.usda.gov/fdc-app.html#/food-details/171891/nutrients (212 mg/100 ml)
#Standard tea: https://fdc.nal.usda.gov/fdc-app.html#/food-details/173227/nutrients (20 mg/100 ml)
#Rooibos tea: 0 mg/ml
#Green tea: https://fdc.nal.usda.gov/fdc-app.html#/food-details/171917/nutrients (12mg/100ml)
#Herbal tea: 0mg/ml
#Other tea: 5.4mg/100ml
# 914649	Beverages, tea, hibiscus, brewed: 0mg/100ml
# 14185	Beverages, tea, Oolong, brewed: 16mg/100ml
# 14545	Beverages, tea, herb, brewed, chamomile: 0mg/100ml
# 14376	Beverages, tea, instant, lemon, diet: 11mg/100ml
# 14381	Beverages, tea, herb, other than chamomile, brewed: 0mg/100ml

# 1bar = 100g 1handful = 28g 1biscuit = 10g
# Chocolate.bar.caffeine.intake https://fdc.nal.usda.gov/fdc-app.html#/food-details/2345888/nutrients 20mg/100g bar
# White.chocolate.caffeine.intake 0mg/100g
# Milk.chocolate.caffeine.intake https://fdc.nal.usda.gov/fdc-app.html#/food-details/167587/nutrients 20mg/100g bar
# Dark.chocolate.caffeine.intake 69.7mg/100g bar
# Https://fdc.nal.usda.gov/fdc-app.html#/food-details/170271/nutrients 43mg/100g
# Https://fdc.nal.usda.gov/fdc-app.html#/food-details/170272/nutrients 86mg/100g
# Https://fdc.nal.usda.gov/fdc-app.html#/food-details/170273/nutrients 80mg/100g
# Chocolate.covered.raisin.caffeine.intake https://fdc.nal.usda.gov/fdc-app.html#/food-details/2345908/nutrients 10mg/100g bar
# Chocolate.sweet.caffeine.intake https://fdc.nal.usda.gov/fdc-app.html#/food-details/2345888/nutrients 20mg/100g handful
# Chocolate.covered.biscuits.caffeine.intake https://fdc.nal.usda.gov/fdc-app.html#/food-details/2345892/nutrients 10mg/100g
# Chocolate.biscuits.caffeine.intake https://fdc.nal.usda.gov/fdc-app.html#/food-details/172714/nutrients 10mg/100g biscuit

# Hot chocolate https://fdc.nal.usda.gov/fdc-app.html#/food-details/2340854/nutrients 3mg/100ml
# Low-calorie hot chocolate
#11514310: Hot chocolate / Cocoa, made with no sugar added dry mix and water 2mg
#11514350: Hot chocolate / Cocoa, made with no sugar added dry mix and fat-free milk 2mg
#11514340: Hot chocolate / Cocoa, made with no sugar added dry mix and low-fat milk 2mg
#11514360: Hot chocolate / Cocoa, made with no sugar added dry mix and non-dairy milk 2mg

# Calculate caffeine intake from different sources
caffeine.intake <- p.24h.foods.average %>%
  mutate(
    instant.coffee.caffeine.intake = ifelse(is.na(Instant.coffee.intake), NA, Instant.coffee.intake * 26 * 2.4 / 1000),
    filtered.coffee.caffeine.intake = ifelse(is.na(Filtered.coffee.intake), NA, Filtered.coffee.intake * 40 * 2.4 / 1000),
    cappuccino.caffeine.intake = ifelse(is.na(Cappuccino.intake), NA, Cappuccino.intake * 36 * 2.4 / 1000),
    latte.caffeine.intake = ifelse(is.na(Latte.intake), NA, Latte.intake * 36 * 2.4 / 1000),
    espresso.coffee.caffeine.intake = ifelse(is.na(Espresso.intake), NA, Espresso.intake * 212 * 2.4 / 1000),
    hot.chocolate.caffeine.intake = ifelse(is.na(Hot.chocolate.intake), NA, Hot.chocolate.intake * 3 * 2.4 / 1000),
    low.calorie.hot.chocolate.caffeine.intake = ifelse(is.na(Low.calorie.hot.chocolate.intake), NA, Low.calorie.hot.chocolate.intake * 2 * 2.4 / 1000),
    chocolate.bar.caffeine.intake = ifelse(is.na(Chocolate.bar.intake), NA, Chocolate.bar.intake * 20),
    milk.chocolate.caffeine.intake = ifelse(is.na(Milk.chocolate.intake), NA, Milk.chocolate.intake * 20),
    dark.chocolate.caffeine.intake = ifelse(is.na(Dark.chocolate.intake), NA, Dark.chocolate.intake * 69.7),
    chocolate.covered.raisin.caffeine.intake = ifelse(is.na(Chocolate.covered.raisin.intake), NA, Chocolate.covered.raisin.intake * 10),
    chocolate.covered.biscuits.caffeine.intake = ifelse(is.na(Chocolate.covered.biscuits.intake), NA, Chocolate.covered.biscuits.intake * 10),
    chocolate.sweet.caffeine.intake = ifelse(is.na(Chocolate.sweet.intake), NA, Chocolate.sweet.intake * 20 / 100 * 28),
    chocolate.biscuits.caffeine.intake = ifelse(is.na(Chocolate.biscuits.intake), NA, Chocolate.biscuits.intake * 10 / 100 * 10),
    standard.tea.caffeine.intake = ifelse(is.na(Standard.tea.intake), NA, Standard.tea.intake * 20 * 2.4 / 1000),
    green.tea.caffeine.intake = ifelse(is.na(Green.tea.intake), NA, Green.tea.intake * 12 * 2.4 / 1000),
    other.tea.caffeine.intake = ifelse(is.na(Other.tea.intake), NA, Other.tea.intake * 5.4 * 2.4 / 1000)
  ) %>%
  mutate(
    total.caffeine.intake = apply(cbind(instant.coffee.caffeine.intake,
                                        filtered.coffee.caffeine.intake,
                                        cappuccino.caffeine.intake,
                                        latte.caffeine.intake,
                                        espresso.coffee.caffeine.intake,
                                        hot.chocolate.caffeine.intake,
                                        low.calorie.hot.chocolate.caffeine.intake,
                                        chocolate.bar.caffeine.intake,
                                        milk.chocolate.caffeine.intake,
                                        dark.chocolate.caffeine.intake,
                                        chocolate.covered.raisin.caffeine.intake,
                                        chocolate.covered.biscuits.caffeine.intake,
                                        chocolate.sweet.caffeine.intake,
                                        chocolate.biscuits.caffeine.intake,
                                        standard.tea.caffeine.intake,
                                        green.tea.caffeine.intake,
                                        other.tea.caffeine.intake), 1,
                                  function(row) if (all(is.na(row))) NA else sum(row, na.rm = TRUE))
  )

diet.DII$caffeine <- calculate.DII(caffeine.intake$total.caffeine.intake, 8.05, 6.67, -0.110)

# Green/Black tea
# Https://pubmed.ncbi.nlm.nih.gov/16648021/
#1 cup of tea equaling to 3.21 g of tea
tea.sum <- rowSums(p.24h.foods.average[, c(15:19)], na.rm = TRUE)
tea.sum[apply(p.24h.foods.average[, c(15:19)], 1, function(row) all(is.na(row)))] <- NA
diet.DII$tea <- calculate.DII(tea.sum * 3.21, 1.69, 1.53, -0.536)

# Garlic
#According to the United States Department of Agriculture (USDA) database, one clove of garlic was about 3 g
diet.DII$garlic <- calculate.DII(p.24h.foods.average$Garlic.intake *3, 4.35, 2.90, -0.412)

# Onion
#According to the United States Department of Agriculture (USDA) database,a whole onion was approximately 148 g
diet.DII$onion <- calculate.DII(p.24h.foods.average$Onion.intake * 148, 35.9, 18.4, -0.301)

# Pepper
#According to the United States Department of Agriculture (USDA) database, one pepper was around 120 g
diet.DII$pepper <- calculate.DII(p.24h.foods.average$Sweet.pepper.intake * 120, 10.00, 7.07, -0.131)

# Total fat
diet.DII$total.fat <- calculate.DII(p.24h.nutrients.average$Fat, 71.4, 19.4, 0.298)

# Protein
diet.DII$protein <- calculate.DII(p.24h.nutrients.average$Protein, 79.4, 13.9, 0.021)

# Carbohydrate
diet.DII$carbohydrate <- calculate.DII(p.24h.nutrients.average$Carbohydrate, 272.2, 40.0, 0.097)

# Fibre
diet.DII$fibre <- calculate.DII(p.24h.nutrients.average$Englyst.fibre, 18.8, 4.9, -0.663)

# Saturated fat
diet.DII$saturated.fat <- calculate.DII(p.24h.nutrients.average$Saturated.fatty.acids, 28.6, 8.0, 0.373)

# MUFA (Monounsaturated fatty acids)
diet.DII$monounsaturated.fat <- calculate.DII(p.24h.nutrients.average$Monounsaturated.fatty.acids, 27.0, 6.1, -0.009)

# n-3 fatty acids
diet.DII$n.3.fat <- calculate.DII(p.24h.nutrients.average$n.3.fatty.acids, 1.06, 1.06, -0.436)

# n-6 fatty acids
diet.DII$n.6.fat <- calculate.DII(p.24h.nutrients.average$n.6.fatty.acids, 10.80, 7.50, -0.159)

# PUFA (Polyunsaturated fatty acids)
diet.DII$polyunsaturated.fat <- calculate.DII((p.24h.nutrients.average$n.3.fatty.acids + p.24h.nutrients.average$n.6.fatty.acids), 13.88, 3.76, -0.337)

# Cholesterol
diet.DII$cholesterol <- calculate.DII(p.24h.nutrients.average$Cholesterol, 279.4, 51.2, 0.110)

# Trans fat
diet.DII$trans.fat <- calculate.DII(p.24h.nutrients.average$Trans.fatty.acids, 3.15, 3.75, 0.229)

# Iron
diet.DII$iron <- calculate.DII(p.24h.nutrients.average$Iron, 13.35, 3.71, 0.032)

# Magnesium
diet.DII$magnesium <- calculate.DII(p.24h.nutrients.average$Magnesium, 310.1, 139.4, -0.484)

# Selenium
diet.DII$selenium <- calculate.DII(p.24h.nutrients.average$Selenium, 67.0, 25.1, -0.191)

# Zinc
diet.DII$zinc <- calculate.DII(p.24h.nutrients.average$Zinc, 9.84, 2.19, -0.313)

# Vitamin A
diet.DII$vitamin.A <- calculate.DII(p.24h.nutrients.average$Vitamin.A.retinol.equivalents, 983.9, 518.6, -0.401)

# Vitamin B12
diet.DII$vitamin.B12 <- calculate.DII(p.24h.nutrients.average$Vitamin.B12, 5.15, 2.70, 0.106)

# Vitamin B6
diet.DII$vitamin.B6 <- calculate.DII(p.24h.nutrients.average$Vitamin.B6, 1.47, 0.74, -0.365)

# Vitamin C
diet.DII$vitamin.C <- calculate.DII(p.24h.nutrients.average$Vitamin.C, 118.2, 43.46, -0.424)

# Vitamin D
diet.DII$vitamin.D <- calculate.DII(p.24h.nutrients.average$Vitamin.D, 6.26, 2.21, -0.446)

# Vitamin E
diet.DII$vitamin.E <- calculate.DII(p.24h.nutrients.average$Vitamin.E, 8.73, 1.49, -0.419)

# Riboflavin
diet.DII$riboflavin <- calculate.DII(p.24h.nutrients.average$Riboflavin, 1.70, 0.79, -0.068)

# Niacin
diet.DII$niacin <- calculate.DII(p.24h.nutrients.average$Niacin.equivalent, 25.90, 11.77, -0.246)

# Thiamin
diet.DII$thiamin <- calculate.DII(p.24h.nutrients.average$Thiamin, 1.70, 0.66, -0.098)

# Folate
diet.DII$folate <- calculate.DII(p.24h.nutrients.average$Folate, 273.0, 70.7, -0.190)

# Beta-carotene
diet.DII$beta.carotene <- calculate.DII(p.24h.nutrients.average$Beta.carotene, 3718, 1720, -0.584)

# Sum the individual DII scores to get the overall DII score for each participant
diet.DII <- diet.DII %>%
  mutate(overall.DII.score = rowSums(dplyr::select(diet.DII, 3:35), na.rm = TRUE))

# Classify the DII scores into categories
diet.DII <- diet.DII %>%
  mutate(category = cut(overall.DII.score,
                        breaks = c(-Inf, -1, 1, Inf),
                        labels = c("very/moderately anti-inflammatory",
                                   "neutral",
                                   "very/moderately pro-inflammatory")))

# Use original intake to show the intake in the dataset
diet.DII$energy <- p.24h.nutrients.average$Energy / 4
diet.DII$alcohol <- p.24h.nutrients.average$Alcohol
diet.DII$caffeine <- caffeine.intake$total.caffeine.intake
diet.DII$tea <- tea.sum * 3.21
diet.DII$garlic <- p.24h.foods.average$Garlic.intake * 3
diet.DII$onion <- p.24h.foods.average$Onion.intake * 148
diet.DII$pepper <- p.24h.foods.average$Sweet.pepper.intake * 120
diet.DII$total.fat <- p.24h.nutrients.average$Fat
diet.DII$protein <- p.24h.nutrients.average$Protein
diet.DII$carbohydrate <- p.24h.nutrients.average$Carbohydrate
diet.DII$fibre <- p.24h.nutrients.average$Englyst.fibre
diet.DII$saturated.fat <- p.24h.nutrients.average$Saturated.fatty.acids
diet.DII$monounsaturated.fat <- p.24h.nutrients.average$Monounsaturated.fatty.acids
diet.DII$n.3.fat <- p.24h.nutrients.average$n.3.fatty.acids
diet.DII$n.6.fat <- p.24h.nutrients.average$n.6.fatty.acids
diet.DII$polyunsaturated.fat <- (p.24h.nutrients.average$n.3.fatty.acids + p.24h.nutrients.average$n.6.fatty.acids)
diet.DII$cholesterol <- p.24h.nutrients.average$Cholesterol
diet.DII$trans.fat <- p.24h.nutrients.average$Trans.fatty.acids
diet.DII$iron <- p.24h.nutrients.average$Iron
diet.DII$magnesium <- p.24h.nutrients.average$Magnesium
diet.DII$selenium <- p.24h.nutrients.average$Selenium
diet.DII$zinc <- p.24h.nutrients.average$Zinc
diet.DII$vitamin.A <- p.24h.nutrients.average$Vitamin.A.retinol.equivalents
diet.DII$vitamin.B12 <- p.24h.nutrients.average$Vitamin.B12
diet.DII$vitamin.B6 <- p.24h.nutrients.average$Vitamin.B6
diet.DII$vitamin.C <- p.24h.nutrients.average$Vitamin.C
diet.DII$vitamin.D <- p.24h.nutrients.average$Vitamin.D
diet.DII$vitamin.E <- p.24h.nutrients.average$Vitamin.E
diet.DII$riboflavin <- p.24h.nutrients.average$Riboflavin
diet.DII$niacin <- p.24h.nutrients.average$Niacin.equivalent
diet.DII$thiamin <- p.24h.nutrients.average$Thiamin
diet.DII$folate <- p.24h.nutrients.average$Folate
diet.DII$beta.carotene <- p.24h.nutrients.average$Beta.carotene

write.csv(diet.DII, file.path(derived_dir, "diet indices/DIIscore.csv"), row.names = FALSE)

# Filter Participants with at least 2 Recalls ----
diet.DII.select <- diet.DII %>%
  filter(Participant.ID %in% participants.recall.over2$Participant.ID)

write.csv(diet.DII.select, file.path(derived_dir, "diet indices/DIIscoreselected.csv"), row.names = FALSE)

# Describe the overall DII score
library(psych)
describe(diet.DII.select$overall.DII.score)

# Merge scores ----
# Load necessary dietary score data from CSV files
eatwellscore <- read.csv(file.path(derived_dir, "diet indices/eatwellscore.csv"))
amedscore <- read.csv(file.path(derived_dir, "diet indices/amedscore.csv"))
LCDSscore <- read.csv(file.path(derived_dir, "diet indices/LCDSscore.csv"))
binaryaEatwellscore <- read.csv(file.path(derived_dir, "diet indices/BEWSscore.csv"))
gradedaEatwellscore <- read.csv(file.path(derived_dir, "diet indices/GEWSscore.csv"))
PDIscore <- read.csv(file.path(derived_dir, "diet indices/PDIscore.csv"))
HDIscore <- read.csv(file.path(derived_dir, "diet indices/HDIscore.csv"))
aHEIscore <- read.csv(file.path(derived_dir, "diet indices/aHEIscore.csv"))
DASHscore <- read.csv(file.path(derived_dir, "diet indices/DASHscore.csv"))
DIIscore <- read.csv(file.path(derived_dir, "diet indices/DIIscore.csv"))

# Merge datasets based on 'Participant.ID'
score1 <- merge(eatwellscore[, c(1,4,23)], amedscore[, c(11, 10, 12)], by = "Participant.ID")
score2 <- merge(LCDSscore[, c(1, 17:19, 10:16)], binaryaEatwellscore[, c(1, 36, 18:35)], by = "Participant.ID")
score3 <- merge(gradedaEatwellscore[,c(1, 31)], PDIscore[, c(21, 18:20, 23:26, 1:17)], by = "Participant.ID")
score4 <- merge(HDIscore[,c(1, 25)], aHEIscore[,c(1, 26:27)], by = "Participant.ID")
score5 <- merge(DASHscore[,c(1, 19)], DIIscore[,c(1, 36)], by = "Participant.ID")
score6 <- merge(score1, score2, by = "Participant.ID")
score7 <- merge(score3, score4, by = "Participant.ID")
score8 <- merge(score6, score7, by = "Participant.ID")
score9 <- merge(score8, score5, by = "Participant.ID")
bread <- read.csv(file.path(raw_dir, "flavonoid/processed bread data.csv"))
p.24h.foods.average <- read.csv(file.path(derived_dir, "24hr/average 24hrecall individual foods.csv"))
p.24h.foods.average <- p.24h.foods.average[, c(2:201, 1)]
p.24h.foods.average <- cbind(
  p.24h.foods.average[, 1:139],
  Vegetarian.alternatives.intake = NA,
  p.24h.foods.average[, 140:ncol(p.24h.foods.average)]
)
append <- merge(bread[, c(1:11)], p.24h.foods.average[, c(35:36, 40:45, 53:54, 57, 59, 90:91, 93, 97, 99, 101:102, 202)], by = "Participant.ID")

# Final merge to create a comprehensive dataset with all dietary scores
dietaryscore <- merge(score9, append, by = "Participant.ID")

# Display column names of the merged dataset

# Keep the scoring population for the three alternative case definitions.
dietaryscore.all <- dietaryscore

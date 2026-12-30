# 02_dietary_intake_preparation.R

# If combined WebQ extracts already exist, start at Nutrients.

# Recall inputs ----
# Load the nutrients intake data
nutrient1 <- read.csv(file.path(raw_dir, "nutrients1.csv"), header = T)
nutrient2 <- read.csv(file.path(raw_dir, "nutrients2.csv"), header = T)
nutrient <- merge(nutrient1, nutrient2, by = "Participant.ID")
nutrient <- nutrient %>%
  relocate("Alcohol....Instance.2", .before = "Animal.fat....Instance.2") %>%
  relocate("Alpha.carotene....Instance.2", .before = "Animal.fat....Instance.2")

write.csv(nutrient, file.path(derived_dir, "24hr/24hrnutrient.csv"), row.names = FALSE)

# Load the foods intake data
food0 <- read.csv(file.path(raw_dir, "food0.csv"), header = T)
food1 <- read.csv(file.path(raw_dir, "food1.csv"), header = T)
food2 <- read.csv(file.path(raw_dir, "food2.csv"), header = T)
food3 <- read.csv(file.path(raw_dir, "food3.csv"), header = T)
food4 <- read.csv(file.path(raw_dir, "food4.csv"), header = T)
foodleft <- read.csv(file.path(raw_dir, "foodleft.csv"), header = T)
food <- merge(food0, food1, by = "Participant.ID")
food <- merge(food, food2, by = "Participant.ID")
food <- merge(food, food3, by = "Participant.ID")
food <- merge(food, food4, by = "Participant.ID")
food <- merge(food, foodleft, by = "Participant.ID")
food <- food %>%
  relocate("Plum.intake...Instance.0", .before = "Typical.diet.yesterday...Instance.1") %>%
  relocate("Other.fruit.intake...Instance.0", .before = "Typical.diet.yesterday...Instance.1") %>%
  relocate("Plum.intake...Instance.1", .before = "Typical.diet.yesterday...Instance.2") %>%
  relocate("Other.fruit.intake...Instance.1", .before = "Typical.diet.yesterday...Instance.2") %>%
  relocate("Plum.intake...Instance.2", .before = "Typical.diet.yesterday...Instance.3") %>%
  relocate("Other.fruit.intake...Instance.2", .before = "Typical.diet.yesterday...Instance.3") %>%
  relocate("Plum.intake...Instance.3", .before = "Typical.diet.yesterday...Instance.4") %>%
  relocate("Other.fruit.intake...Instance.3", .before = "Typical.diet.yesterday...Instance.4")

write.csv(food, file.path(derived_dir, "24hr/24hrfood.csv"), row.names = FALSE)

# Load the food group intake data
foodgroup1 <- read.csv(file.path(raw_dir, "foodgroup1.csv"), header = T)
foodgroup2 <- read.csv(file.path(raw_dir, "foodgroup2.csv"), header = T)
foodgroup3 <- read.csv(file.path(raw_dir, "foodgroup3.csv"), header = T)
foodgroup4 <- merge(foodgroup1, foodgroup2, by = "Participant.ID")
foodgroup <- merge(foodgroup3, foodgroup4, by = "Participant.ID")
foodgroup <- foodgroup %>%
  relocate("Plant.based.spread.normal...Instance.2", .after = "Plant.based.spread.lower.fat...Instance.2")

write.csv(foodgroup, file.path(derived_dir, "24hr/24hrfoodgroup.csv"), row.names = FALSE)

# Nutrients ----
nutrient <- read.csv(file.path(derived_dir, "24hr/24hrnutrient.csv"))
demographics <- read.csv(file.path(raw_dir, "basic files/demographics.csv"))

nutrient <- merge(nutrient, demographics[, c(1,3)], by = "Participant.ID")
rm(demographics)
nutrient$Energy.standard....Instance.0 <- nutrient$Energy....Instance.0 / 4.184
nutrient$Energy.standard....Instance.1 <- nutrient$Energy....Instance.1 / 4.184
nutrient$Energy.standard....Instance.2 <- nutrient$Energy....Instance.2 / 4.184
nutrient$Energy.standard....Instance.3 <- nutrient$Energy....Instance.3 / 4.184
nutrient$Energy.standard....Instance.4 <- nutrient$Energy....Instance.4 / 4.184

# Define column ranges for each instance
instance_ranges <- list(
  instance_0 = 2:64,
  instance_1 = 65:127,
  instance_2 = 128:190,
  instance_3 = 191:253,
  instance_4 = 254:316
)

# Iterate over each instance range and apply the condition
for (instance_name in names(instance_ranges)) {
  # Extract the column indices for this instance
  cols_to_check <- instance_ranges[[instance_name]]

  # Extract the instance number from the instance name
  instance_number <- str_extract(instance_name, "\\d+$")

  # Construct the corresponding Energy.standard column name
  standard_col <- paste0("Energy.standard....Instance.", instance_number)

  # Apply the condition directly to the specified columns
  nutrient[, cols_to_check] <- apply(nutrient[, cols_to_check], 2, function(column) {
    ifelse(
      (nutrient$Sex == "Male" & nutrient[[standard_col]] >= 800 & nutrient[[standard_col]] <= 4000) |
      (nutrient$Sex == "Female" & nutrient[[standard_col]] >= 500 & nutrient[[standard_col]] <= 3500),
      column,
      NA
    )
  })
}

write.csv(nutrient, file.path(derived_dir, "filtered.nutrient.csv"), row.names = FALSE)
nutrient.filtered <- nutrient[, c(1:316)]

# Create a new dataframe to store the averages
averaged_nutrient <- nutrient.filtered

# Loop through column groups (2 to 64 for the first instance column)
for (i in 2:64) {
  # Identify the columns to average
  columns_to_average <- c(i, i + 63, i + 126, i + 189, i + 252)

  # Generate a name for the new averaged column
  new_col_name <- paste0(names(nutrient.filtered)[i], "_average")

  # Calculate the average and store it in the new column
  averaged_nutrient[[new_col_name]] <- rowMeans(nutrient.filtered[, columns_to_average], na.rm = TRUE)
}

averaged_nutrient <- averaged_nutrient[, c(1, 317:379)]
colnames(averaged_nutrient) <- gsub("\\.\\.\\.\\.Instance\\.0_average$", "", colnames(averaged_nutrient))

write.csv(averaged_nutrient, file.path(derived_dir, "24hr/average 24hrecall nutrients.csv"), row.names = FALSE)

# Add a new column `diet.time` to count the non-NA instances for each participant
nutrient.filtered <- nutrient.filtered %>%
  rowwise() %>%
  mutate(
    diet.time = sum(
      !is.na(c_across(matches("Instance\\.\\d+$")))
    )
  ) %>%
  ungroup()

table(nutrient.filtered$diet.time)

# Assign values to the new column diet.number based on the conditions for diet.time
nutrient.filtered$diet.number <- with(nutrient.filtered,
  ifelse(diet.time == 0, 0,
    ifelse(diet.time == 63, 1,
      ifelse(diet.time %in% c(188, 126), 2,
        ifelse(diet.time == 189, 3,
          ifelse(diet.time == 252, 4,
            ifelse(diet.time == 315, 5, NA)
          )
        )
      )
    )
  )
)

write.csv(nutrient.filtered[, c(1,318)], file.path(derived_dir, "diet.numbers.csv"), row.names = FALSE)

# Food groups ----
nutrient <- read.csv(file.path(derived_dir, "filtered.nutrient.csv"))
foodgroup <- read.csv(file.path(derived_dir, "24hr/24hrfoodgroup.csv"))

foodgroup <- merge(foodgroup, nutrient[, c(1, 317:322)], by = "Participant.ID")
rm(nutrient)

# Define column ranges for each instance
instance_ranges <- list(
  instance_0 = 2:94,
  instance_1 = 95:187,
  instance_2 = 188:280,
  instance_3 = 281:373,
  instance_4 = 374:466
)

# Iterate over each instance range and apply the condition
for (instance_name in names(instance_ranges)) {
  # Extract the column indices for this instance
  cols_to_check <- instance_ranges[[instance_name]]

  # Extract the instance number from the instance name
  instance_number <- str_extract(instance_name, "\\d+$")

  # Construct the corresponding Energy.standard column name
  standard_col <- paste0("Energy.standard....Instance.", instance_number)

  # Apply the condition directly to the specified columns
  foodgroup[, cols_to_check] <- apply(foodgroup[, cols_to_check], 2, function(column) {
    ifelse(
      (foodgroup$Sex == "Male" & foodgroup[[standard_col]] >= 800 & foodgroup[[standard_col]] <= 4000) |
      (foodgroup$Sex == "Female" & foodgroup[[standard_col]] >= 500 & foodgroup[[standard_col]] <= 3500),
      column,
      NA
    )
  })
}

write.csv(foodgroup, file.path(derived_dir, "filtered.foodgroup.csv"), row.names = FALSE)
foodgroup.filtered <- foodgroup[, c(1:466)]
rm(foodgroup)

# Create a new dataframe to store the averages
averaged_foodgroup <- foodgroup.filtered

# Loop through column groups (2 to 64 for the first instance column)
for (i in 2:94) {
  # Identify the columns to average
  columns_to_average <- c(i, i + 93, i + 186, i + 279, i + 372)

  # Generate a name for the new averaged column
  new_col_name <- paste0(names(foodgroup.filtered)[i], "_average")

  # Calculate the average and store it in the new column
  averaged_foodgroup[[new_col_name]] <- rowMeans(foodgroup.filtered[, columns_to_average], na.rm = TRUE)
}

averaged_foodgroup <- averaged_foodgroup[, c(1, 467:559)]
colnames(averaged_foodgroup) <- gsub("\\.\\.\\.Instance\\.0_average$", "", colnames(averaged_foodgroup))

write.csv(averaged_foodgroup, file.path(derived_dir, "24hr/average 24hrecall foodgroups.csv"), row.names = FALSE)

# Foods ----
nutrient <- read.csv(file.path(derived_dir, "filtered.nutrient.csv"))
food <- read.csv(file.path(derived_dir, "24hr/24hrfood.csv"))

food <- merge(food[, c(-2, -203, -404, -605, -806)], nutrient[, c(1, 317:322)], by = "Participant.ID")
rm(nutrient)

replace_block <- function(df, cols) {
  cols <- names(df)[cols]

  has_answer <- df %>%
    transmute(
      has = if_any(all_of(cols), ~ {
        z <- trimws(as.character(.x))
        z2 <- tolower(z)
        !(is.na(z) | z == "" | z2 %in% c("na", "n/a", "."))
      })
    ) %>% pull(has)

  df %>%
    mutate(across(all_of(cols), ~ {
      x <- trimws(as.character(.x))
      xl <- tolower(x)

      blank <- is.na(x) | x == "" | xl %in% c("na", "n/a", ".")
      x[ blank &  has_answer] <- "0"
      x[ blank & !has_answer] <- NA_character_

      xl <- tolower(x)
      x[xl == "half"] <- "0.5"
      x[xl == "quarter"] <- "0.25"
      x <- gsub("\\+", "", x)

      as.numeric(x)
    }))
}

food <- food %>%
  replace_block(2:201) %>%
  replace_block(202:401) %>%
  replace_block(402:601) %>%
  replace_block(602:801) %>%
  replace_block(802:1001)

# Define column ranges for each instance
instance_ranges <- list(
  instance_0 = 2:201,
  instance_1 = 202:401,
  instance_2 = 402:601,
  instance_3 = 602:801,
  instance_4 = 802:1001
)

# Iterate over each instance range and apply the condition
for (instance_name in names(instance_ranges)) {
  # Extract the column indices for this instance
  cols_to_check <- instance_ranges[[instance_name]]

  # Extract the instance number from the instance name
  instance_number <- str_extract(instance_name, "\\d+$")

  # Construct the corresponding Energy.standard column name
  standard_col <- paste0("Energy.standard....Instance.", instance_number)

  # Apply the condition directly to the specified columns
  food[, cols_to_check] <- apply(food[, cols_to_check], 2, function(column) {
    ifelse(
      (food$Sex == "Male" & food[[standard_col]] >= 800 & food[[standard_col]] <= 4000) |
      (food$Sex == "Female" & food[[standard_col]] >= 500 & food[[standard_col]] <= 3500),
      column,
      NA
    )
  })
}

write.csv(food, file.path(derived_dir, "filtered.food.csv"), row.names = FALSE)

food.filtered <- food[, c(1:1001)]
rm(food)

rm(averaged_foodgroup)
rm(foodgroup.filtered)
# Create a new dataframe to store the averages
averaged_food <- food.filtered

# Loop through column groups (2 to 64 for the first instance column)
for (i in 2:201) {
  # Identify the columns to average
  columns_to_average <- c(i, i + 200, i + 400, i + 600, i + 800)

  # Generate a name for the new averaged column
  new_col_name <- paste0(names(food.filtered)[i], "_average")

  # Calculate the average and store it in the new column
  averaged_food[[new_col_name]] <- rowMeans(food.filtered[, columns_to_average], na.rm = TRUE)
}

averaged_food <- averaged_food[, c(1, 1002:1201)]
colnames(averaged_food) <- gsub("\\.\\.\\.Instance\\.0_average$", "", colnames(averaged_food))

write.csv(averaged_food, file.path(derived_dir, "24hr/average 24hrecall individual foods.csv"), row.names = FALSE)

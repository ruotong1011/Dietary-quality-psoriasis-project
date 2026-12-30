# 07_food_component_analysis.R

# Component summaries ----
library(dplyr)

ds <- dietaryscorewithhealth %>%
  mutate(PDI_quart = ntile(general.PDI, 4),
         hPDI_quart = ntile(hPDI, 4),
         uPDI_quart = ntile(uPDI, 4))

diet_comp <- ds %>%
  group_by(PDI_quart) %>%
  summarise(
    healthy_mean    = mean(healthy.plant.components,    na.rm = TRUE),
    healthy_sd    = sd(healthy.plant.components,    na.rm = TRUE),
    unhealthy_mean  = mean(unhealthy.plant.components,  na.rm = TRUE),
    unhealthy_sd    = sd(unhealthy.plant.components,    na.rm = TRUE),
    animal_mean     = mean(meat.components,             na.rm = TRUE),
    animal_sd    = sd(meat.components,    na.rm = TRUE),
    .groups = "drop"
  )
diet_comp

hdiet_comp <- ds %>%
  group_by(hPDI_quart) %>%
  summarise(
    healthy_mean    = mean(healthy.plant.components,    na.rm = TRUE),
    healthy_sd    = sd(healthy.plant.components,    na.rm = TRUE),
    unhealthy_mean  = mean(unhealthy.plant.components,  na.rm = TRUE),
    unhealthy_sd    = sd(unhealthy.plant.components,    na.rm = TRUE),
    animal_mean     = mean(meat.components,             na.rm = TRUE),
    animal_sd    = sd(meat.components,    na.rm = TRUE),
    .groups = "drop"
  )
hdiet_comp

udiet_comp <- ds %>%
  group_by(uPDI_quart) %>%
  summarise(
    healthy_mean    = mean(healthy.plant.components,    na.rm = TRUE),
    healthy_sd    = sd(healthy.plant.components,    na.rm = TRUE),
    unhealthy_mean  = mean(unhealthy.plant.components,  na.rm = TRUE),
    unhealthy_sd    = sd(unhealthy.plant.components,    na.rm = TRUE),
    animal_mean     = mean(meat.components,             na.rm = TRUE),
    animal_sd    = sd(meat.components,    na.rm = TRUE),
    .groups = "drop"
  )
udiet_comp

diet_comp$Index  <- "PDI"
hdiet_comp$Index <- "hPDI"
udiet_comp$Index <- "uPDI"

combined_comp <- bind_rows(
  diet_comp %>% rename(Quartile = PDI_quart),
  hdiet_comp %>% rename(Quartile = hPDI_quart),
  udiet_comp %>% rename(Quartile = uPDI_quart)
) %>%
  select(Index, Quartile, healthy_mean, unhealthy_mean, animal_mean, healthy_sd, unhealthy_sd, animal_sd)

combined_comp

food_cols <- c("wholegrains", "fruits", "vegetables", "nuts", "legumes",
               "vegetable.oils", "coffee.tea",
               "fruit.juices", "refined.grains", "potatoes", "SSB", "sweets.desserts",
               "dairy", "egg", "fish.seafood", "meat", "miscellaneous.animal.based.foods")

zero_prop <- colMeans(diet.PDI[food_cols] == 0, na.rm = TRUE)

library(dplyr)
zero_summary <- data.frame(
  food = names(zero_prop),
  zero_percent = round(100 * zero_prop, 1)
) %>%
  arrange(desc(zero_percent))

zero_summary
write.csv(combined_comp, file.path(table_dir, "component_means.csv"), row.names = FALSE)
write.csv(zero_summary, file.path(table_dir, "zero_intake.csv"), row.names = FALSE)

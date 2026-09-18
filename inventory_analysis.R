if(!require(dplyr)) install.packages("dplyr")
if(!require(ggplot2)) install.packages("ggplot2")
if(!require(car)) install.packages("car")

library(dplyr)
library(ggplot2)
library(car)

set.seed(42)
n_samples <- 150
plant_types <- c("Monstera", "Ficus", "Calathea", "Philodendron")

raw_data <- data.frame(
  Plant_ID = 1:n_samples,
  Species = sample(plant_types, n_samples, replace = TRUE),
  Label_Type = factor(c(rep("Standard", 75), rep("Anthro", 75))),
  Price = round(runif(n_samples, 50, 120), 2)
)

raw_data$Days_In_Inventory <- ifelse(
  raw_data$Label_Type == "Standard",
  round(rnorm(75, mean = 24, sd = 5)),
  round(rnorm(75, mean = 18, sd = 4.5))
)

raw_data$Days_In_Inventory[c(12, 45)] <- NA
raw_data$Days_In_Inventory[c(88)] <- 65

clean_data <- raw_data %>% filter(!is.na(Days_In_Inventory))

Q1 <- quantile(clean_data$Days_In_Inventory, 0.25)
Q3 <- quantile(clean_data$Days_In_Inventory, 0.75)
IQR_value <- Q3 - Q1
lower_bound <- Q1 - 1.5 * IQR_value
upper_bound <- Q3 + 1.5 * IQR_value

final_data <- clean_data %>%
  filter(Days_In_Inventory >= lower_bound & Days_In_Inventory <= upper_bound)






summary_stats <- final_data %>%
  group_by(Label_Type) %>%
  summarise(
    Count = n(),
    Mean_Days = round(mean(Days_In_Inventory), 2),
    Median_Days = median(Days_In_Inventory),
    SD = round(sd(Days_In_Inventory), 2)
  )

print(summary_stats)

inventory_plot <- ggplot(final_data, aes(x = Label_Type, y = Days_In_Inventory, fill = Label_Type)) +
  geom_boxplot(alpha = 0.7) +
  theme_minimal() +
  labs(title = "Days in Inventory by Plant Label Type",
       x = "Label Type",
       y = "Days in Inventory") +
  scale_fill_manual(values = c("#4C9A2A", "#768692"))

print(inventory_plot)





print("--- Assumption: Normality (Shapiro-Wilk) ---")
shapiro_standard <- shapiro.test(final_data$Days_In_Inventory[final_data$Label_Type == "Standard"])
shapiro_anthro <- shapiro.test(final_data$Days_In_Inventory[final_data$Label_Type == "Anthro"])
print(shapiro_standard)
print(shapiro_anthro)

print("--- Assumption: Homogeneity of Variance (Levene's Test) ---")
levene_test <- leveneTest(Days_In_Inventory ~ Label_Type, data = final_data)
print(levene_test)


print("--- Hypothesis Test: Independent Samples Directional t-test ---")
t_test_result <- t.test(Days_In_Inventory ~ Label_Type,
                        data = final_data,
                        var.equal = TRUE,
                        alternative = "less")
print(t_test_result)

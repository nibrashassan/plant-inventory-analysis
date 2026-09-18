
if(!require(dplyr)) install.packages("dplyr")
if(!require(ggplot2)) install.packages("ggplot2")
if(!require(car)) install.packages("car")


library(dplyr)
library(ggplot2)
library(car)


set.seed(42) 

n_samples <- 150
plant_types <- c("Monstera", "Ficus", "Calathea", "Philodendron")


data <- data.frame(
  Plant_ID = 1:n_samples,
  Species = sample(plant_types, n_samples, replace = TRUE),
  Label_Type = c(rep("Standard", 75), rep("Anthro", 75)),
  Price = round(runif(n_samples, 50, 120), 2)
)

data$Days_In_Inventory <- ifelse(
  data$Label_Type == "Standard",
  rnorm(75, mean = 24, sd = 5),
  rnorm(75, mean = 18, sd = 4.5)
)


data$Days_In_Inventory[c(12, 45)] <- NA
data$Days_In_Inventory[c(88)] <- 65

clean_data <- data %>% filter(!is.na(Days_In_Inventory))

Q1 <- quantile(clean_data$Days_In_Inventory, 0.25)
Q3 <- quantile(clean_data$Days_In_Inventory, 0.75)
IQR <- Q3 - Q1
lower_bound <- Q1 - 1.5 * IQR
upper_bound <- Q3 + 1.5 * IQR

final_data <- clean_data %>% 
  filter(Days_In_Inventory >= lower_bound & Days_In_Inventory <= upper_bound)

final_data$Days_In_Inventory <- round(final_data$Days_In_Inventory)

summary_stats <- final_data %>%
  group_by(Label_Type) %>%
  summarise(
    Count = n(),
    Mean_Days = mean(Days_In_Inventory),
    Median_Days = median(Days_In_Inventory),
    SD = sd(Days_In_Inventory)
  )

print(summary_stats)

ggplot(final_data, aes(x = Label_Type, y = Days_In_Inventory, fill = Label_Type)) +
  geom_boxplot(alpha = 0.7) +
  theme_minimal() +
  labs(title = "Days in Inventory by Plant Label Type",
       x = "Label Type",
       y = "Days in Inventory") +
  scale_fill_manual(values = c("#4C9A2A", "#768692"))




shapiro_standard <- shapiro.test(final_data$Days_In_Inventory[final_data$Label_Type == "Standard"])
shapiro_anthro <- shapiro.test(final_data$Days_In_Inventory[final_data$Label_Type == "Anthro"])

print(shapiro_standard)
print(shapiro_anthro)

levene_test <- leveneTest(Days_In_Inventory ~ Label_Type, data = final_data)
print(levene_test)

t_test_result <- t.test(Days_In_Inventory ~ Label_Type, 
                        data = final_data, 
                        var.equal = TRUE, 
                        alternative = "less")

print(t_test_result)
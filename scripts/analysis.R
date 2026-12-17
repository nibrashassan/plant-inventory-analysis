required_pkgs <- c("dplyr", "ggplot2", "car")
for (pkg in required_pkgs) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
  library(pkg, character.only = TRUE)
}

CONTROL_GROUP <- "ctrl"
TREATMENT_GROUP <- "trt2"
ALPHA <- 0.05
REMOVE_OUTLIERS <- FALSE

data("PlantGrowth", package = "datasets")
raw_data <- PlantGrowth

write.csv(raw_data, "data/PlantGrowth.csv", row.names = FALSE)

print("Raw Dataset Overview: datasets::PlantGrowth")
print(paste("Total observations:", nrow(raw_data), "| Variables:", ncol(raw_data)))
str(raw_data)
print(table(raw_data$group))
print("Missing values per column:")
print(colSums(is.na(raw_data)))
print(paste("Exact duplicate rows:", sum(duplicated(raw_data))))

clean_all <- raw_data %>%
  dplyr::filter(!is.na(weight), !is.na(group)) %>%
  distinct()

clean_data <- clean_all %>%
  dplyr::filter(group %in% c(CONTROL_GROUP, TREATMENT_GROUP)) %>%
  mutate(group = factor(group, levels = c(TREATMENT_GROUP, CONTROL_GROUP)))

iqr_bounds <- clean_data %>%
  group_by(group) %>%
  summarise(
    Q1 = as.numeric(quantile(weight, 0.25)),
    Q3 = as.numeric(quantile(weight, 0.75)),
    IQR_val = Q3 - Q1,
    Lower = Q1 - 1.5 * IQR_val,
    Upper = Q3 + 1.5 * IQR_val,
    .groups = "drop"
  )

print("Within-Group IQR Outlier Bounds:")
print(as.data.frame(iqr_bounds), row.names = FALSE)

flagged_data <- clean_data %>%
  left_join(iqr_bounds, by = "group") %>%
  mutate(is_outlier = weight < Lower | weight > Upper)

print(paste("IQR-flagged observations:", sum(flagged_data$is_outlier)))
if (sum(flagged_data$is_outlier) > 0) {
  print(flagged_data %>%
          dplyr::filter(is_outlier) %>%
          dplyr::select(group, weight, Lower, Upper))
}

if (REMOVE_OUTLIERS) {
  final_data <- flagged_data %>%
    dplyr::filter(!is_outlier) %>%
    dplyr::select(weight, group)
} else {
  final_data <- clean_data
}

print(paste("Final observations retained:", nrow(final_data)))

summary_stats <- final_data %>%
  group_by(group) %>%
  summarise(
    Count = n(),
    Mean = mean(weight),
    Median = median(weight),
    SD = sd(weight),
    IQR = IQR(weight),
    Min = min(weight),
    Q1 = as.numeric(quantile(weight, 0.25)),
    Q3 = as.numeric(quantile(weight, 0.75)),
    Max = max(weight),
    SE = SD / sqrt(Count),
    CI_Low = Mean - qt(1 - ALPHA / 2, df = Count - 1) * SE,
    CI_High = Mean + qt(1 - ALPHA / 2, df = Count - 1) * SE,
    .groups = "drop"
  )

print("Descriptive Statistics:")
print(as.data.frame(summary_stats %>%
                      mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)

group_colors <- setNames(c("seagreen", "slategray"), c(TREATMENT_GROUP, CONTROL_GROUP))

p_box <- ggplot(final_data, aes(x = group, y = weight, fill = group)) +
  geom_boxplot(alpha = 0.72, width = 0.45, outlier.shape = NA) +
  geom_jitter(width = 0.10, size = 2.4, alpha = 0.75, color = "gray20") +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 3.2, fill = "white") +
  scale_fill_manual(values = group_colors) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none") +
  labs(
    title = "Dried Plant Weight by Experimental Group",
    subtitle = "White diamonds indicate group means; points show individual plants",
    x = "Experimental Group",
    y = "Dried Weight (dataset units)",
    caption = "Source: R built-in dataset PlantGrowth (Dobson, 1983)"
  )
ggsave("outputs/fig2_boxplot_weight.png", p_box, width = 7, height = 4.8, dpi = 300)
print(p_box)

print("Assumption 1: Normality (Shapiro-Wilk Test)")
t_vals <- final_data$weight[final_data$group == TREATMENT_GROUP]
c_vals <- final_data$weight[final_data$group == CONTROL_GROUP]

shapiro_trt <- shapiro.test(t_vals)
shapiro_ctrl <- shapiro.test(c_vals)

print(paste("Shapiro-Wilk for", TREATMENT_GROUP))
print(shapiro_trt)
print(paste("Shapiro-Wilk for", CONTROL_GROUP))
print(shapiro_ctrl)

p_qq <- ggplot(final_data, aes(sample = weight, color = group)) +
  stat_qq(size = 2.2) +
  stat_qq_line(color = "black", linewidth = 0.8) +
  facet_wrap(~ group, scales = "free") +
  scale_color_manual(values = group_colors) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none") +
  labs(
    title = "Normal Q-Q Plots by Experimental Group",
    x = "Theoretical Quantiles",
    y = "Sample Quantiles",
    caption = "Points close to the black reference line support normality"
  )
ggsave("outputs/fig3_qq_normality.png", p_qq, width = 7.5, height = 4.2, dpi = 300)
print(p_qq)

print("Assumption 2: Homogeneity of Variance (Levene's Test)")
levene_res <- leveneTest(weight ~ group, data = final_data, center = median)
print(levene_res)

levene_p <- levene_res[["Pr(>F)"]][1]
var_ratio <- max(var(t_vals), var(c_vals)) / min(var(t_vals), var(c_vals))
use_equal_var <- levene_p >= ALPHA

print(sprintf("Variance ratio (larger / smaller): %.3f", var_ratio))
print(sprintf("Selected test: %s (var.equal = %s)",
              ifelse(use_equal_var, "Student's Two-Sample t-test", "Welch's Two-Sample t-test"),
              use_equal_var))


print("Hypothesis Test: Independent Samples Directional t-test (One-Tailed)")
print(sprintf("Comparison: mean(%s) - mean(%s) | alternative = greater | alpha = %.2f",
              TREATMENT_GROUP, CONTROL_GROUP, ALPHA))

t_test_res <- t.test(
  weight ~ group,
  data = final_data,
  var.equal = use_equal_var,
  alternative = "greater",
  conf.level = 1 - ALPHA
)
print(t_test_res)

n1 <- length(t_vals)
n2 <- length(c_vals)
s_pooled <- sqrt(((n1 - 1) * var(t_vals) + (n2 - 1) * var(c_vals)) / (n1 + n2 - 2))
cohens_d <- (mean(t_vals) - mean(c_vals)) / s_pooled
d_label <- ifelse(abs(cohens_d) >= 0.8, "large",
                  ifelse(abs(cohens_d) >= 0.5, "medium",
                         ifelse(abs(cohens_d) >= 0.2, "small", "negligible")))
print(sprintf("Effect Size (Cohen's d): %.3f (%s effect)", cohens_d, d_label))

if (shapiro_trt$p.value < ALPHA || shapiro_ctrl$p.value < ALPHA) {
  print("Sensitivity Check: Mann-Whitney U (Wilcoxon Rank-Sum) Test")
  print(wilcox.test(weight ~ group, data = final_data,
                    alternative = "greater", exact = FALSE))
}

t_obs <- unname(t_test_res$statistic)
df_val <- unname(t_test_res$parameter)
p_val <- t_test_res$p.value
t_crit <- qt(1 - ALPHA, df = df_val)

p_ci <- ggplot(summary_stats, aes(x = group, y = Mean, color = group)) +
  geom_errorbar(aes(ymin = CI_Low, ymax = CI_High), width = 0.16, linewidth = 1) +
  geom_point(size = 4.2) +
  geom_text(aes(label = sprintf("%.2f", Mean)), hjust = -0.35, color = "black", size = 3.8) +
  scale_color_manual(values = group_colors) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none") +
  labs(
    title = "Group Means with 95% Two-Sided Confidence Intervals",
    subtitle = sprintf("One-tailed t(%g) = %.3f, p = %s, Cohen's d = %.2f (%s)",
                       df_val, t_obs, format.pval(p_val, digits = 4), cohens_d, d_label),
    x = "Experimental Group",
    y = "Mean Dried Weight (dataset units)",
    caption = ifelse(p_val < ALPHA,
                     sprintf("Decision: Reject H0 at alpha = %.2f", ALPHA),
                     sprintf("Decision: Fail to reject H0 at alpha = %.2f", ALPHA))
  )
ggsave("outputs/fig4_mean_ci.png", p_ci, width = 7, height = 4.8, dpi = 300)
print(p_ci)

x_max <- max(4.2, abs(t_obs) + 1.4)
t_grid <- data.frame(t_val = seq(-x_max, x_max, length.out = 1000))
t_grid$density <- dt(t_grid$t_val, df = df_val)
y_peak <- max(t_grid$density)

p_tdist <- ggplot(t_grid, aes(x = t_val, y = density)) +
  geom_line(color = "darkslategray", linewidth = 0.9) +
  geom_area(data = subset(t_grid, t_val >= t_crit), fill = "indianred3", alpha = 0.45) +
  geom_vline(xintercept = t_crit, linetype = "dotted", color = "firebrick", linewidth = 0.85) +
  geom_vline(xintercept = t_obs, linetype = "dashed", color = "steelblue4", linewidth = 1) +
  annotate("label", x = t_crit, y = y_peak * 0.25,
           label = sprintf("t_crit = %.2f\n(alpha = %.2f)", t_crit, ALPHA),
           hjust = 1.08, fill = "white", color = "firebrick", size = 3.2) +
  annotate("label", x = t_obs, y = y_peak * 0.80,
           label = sprintf("Observed t = %.2f\np = %s", t_obs, format.pval(p_val, digits = 4)),
           hjust = ifelse(t_obs >= 0, -0.05, 1.05),
           fill = "white", color = "steelblue4", fontface = "bold", size = 3.5) +
  theme_minimal(base_size = 12) +
  labs(
    title = sprintf("One-Tailed t-Distribution Under H0 (df = %g)", df_val),
    subtitle = "Shaded upper tail = rejection region; dashed line = observed t-statistic",
    x = "t-value",
    y = "Probability Density",
    caption = "Observed t inside the shaded upper tail leads to rejecting H0"
  )
ggsave("outputs/fig5_t_distribution.png", p_tdist, width = 8, height = 4.6, dpi = 300)
print(p_tdist)

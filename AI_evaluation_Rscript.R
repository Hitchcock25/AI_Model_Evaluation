
####Evaluation of Conservation AI's UK Mammals model using pre- and post-trained models to classify three
#species from a camera trap dataset####

# ---------- Load Libraries ----------
library(tidyverse)
library(yardstick)

# ---------- Load dataset ----------
filepath <- "E:/Write up/Publications/RemoteSensing/AI_evaluation_dataset_final.csv"
df <- read_csv(filepath)

# ---------- Reshape dataset into long format ----------
df_long <- bind_rows(
  df %>%
    transmute(
      Image = Image,
      class_hv = Human_Species1,
      class_cv = AI_Species1,
      Confidence_cv = AI_Confidence1,
      Test = "Test 1"
    ),
  df %>%
    transmute(
      Image = Image,
      class_hv = Human_Species2,
      class_cv = AI_Species2,
      Confidence_cv = AI_Confidence2,
      Test = "Test 2"
    )
)

# ---------- Filter to species of interest ----------
species_of_interest <- c("Hedgehog", "Fox", "Badger")
df_long_filtered <- df_long %>% filter(class_hv %in% species_of_interest)

# ---------- Selected confidence thresholds ----------
thresholds <- c(0.65, 0.75, 0.85, 0.95)

# ---------- Function to compute metrics ----------
compute_metrics <- function(data, conf_threshold = 0, species_filter = species_of_interest) {
  
  data <- data %>%
    mutate(class_cv_thresh = ifelse(Confidence_cv < conf_threshold, 
                                    "No CV Result", 
                                    as.character(class_cv))) %>%
    filter(class_hv %in% species_filter)
  
  all_levels <- union(unique(data$class_hv), unique(data$class_cv_thresh))
  
  data <- data %>%
    mutate(
      class_hv = factor(class_hv, levels = all_levels),
      class_cv_thresh = factor(class_cv_thresh, levels = all_levels)
    )
  
  cm <- yardstick::conf_mat(data, truth = class_hv, estimate = class_cv_thresh)
  
  tab <- cm$table
  precision <- diag(tab) / rowSums(tab)
  recall <- diag(tab) / colSums(tab)
  f1 <- 2 * precision * recall / (precision + recall)
  
  tibble(
    species = rownames(tab),
    precision = round(precision, 2),
    recall = round(recall, 2),
    F1 = round(f1, 2),
    conf_threshold = conf_threshold
  )
}

# ---------- Compute metrics ----------
metrics_test1_df <- map_df(thresholds, ~compute_metrics(filter(df_long_filtered, Test == "Test 1"), .x)) %>%
  mutate(Test = "Test 1")

metrics_test2_df <- map_df(thresholds, ~compute_metrics(filter(df_long_filtered, Test == "Test 2"), .x)) %>%
  mutate(Test = "Test 2")

# ---------- Combine metrics ----------
metrics_combined <- bind_rows(metrics_test1_df, metrics_test2_df)

# ---------- Filter summary table to species of interest ----------
summary_table <- metrics_combined %>%
  filter(species %in% species_of_interest, conf_threshold %in% thresholds) %>%
  select(Test, conf_threshold, species, precision, recall, F1) %>%
  arrange(Test, species, conf_threshold)

# View summary table
summary_table
print(summary_table, n = nrow(summary_table))


# ---------- Function to plot Precision–Recall ----------
plot_precision_recall <- function(metrics_df, title = NULL) {
  df <- metrics_df %>%
    filter(species %in% species_of_interest, conf_threshold %in% thresholds) %>%
    droplevels()
  
  ggplot(df, aes(x = recall, y = precision, colour = species,
                 group = interaction(species, conf_threshold))) +
    geom_line() +
    geom_point(aes(size = conf_threshold)) +
    scale_color_manual(values = c("Hedgehog" = "green", "Fox" = "orange", "Badger" = "blue")) +
    scale_size_continuous(range = c(1,3), breaks = thresholds) +  # <-- only show desired thresholds
    labs(title = title, x = "Recall", y = "Precision", colour = "Species", size = "Confidence Threshold") +
    xlim(0,1) + ylim(0,1) +
    theme_minimal()
}

# Example plots:
plot_precision_recall(metrics_test1_df, title = "Precision–Recall Curves - Test 1")
plot_precision_recall(metrics_test2_df, title = "Precision–Recall Curves - Test 2")




# ------------------------------------------------------------------LINE GRAPHS----------------------------------------------------------#

# ---------- Filter metrics to species of interest and selected thresholds ----------
metrics_filtered <- metrics_combined %>%
  filter(species %in% species_of_interest, conf_threshold %in% thresholds)

# ---------- 1) Per-species F1-score plot ----------
ggplot(metrics_filtered, aes(x = factor(conf_threshold), y = F1, 
                             colour = species, group = interaction(species, Test))) +
  geom_line(aes(linetype = Test), size = 1) +
  geom_point(aes(shape = Test), size = 3) +
  scale_color_manual(values = c("Hedgehog" = "green", "Fox" = "orange", "Badger" = "blue")) +
  labs(
    title = "F1-Scores per Species",
    x = "Confidence Threshold",
    y = "F1-Score",
    colour = "Species",
    shape = "Test",
    linetype = "Test"
  ) +
  ylim(0, 1) +
  theme_minimal()


# ---------- 2) Average F1-score across species ----------
metrics_avg <- metrics_filtered %>%
  group_by(Test, conf_threshold) %>%
  summarise(avg_F1 = mean(F1, na.rm = TRUE), .groups = "drop")

ggplot(metrics_avg, aes(x = factor(conf_threshold), y = avg_F1, group = Test, colour = Test)) +
  geom_line(size = 1) +
  geom_point(size = 3) +
  scale_color_manual(values = c("Test 1" = "purple", "Test 2" = "brown")) +
  labs(
    title = "Average F1-Scores Across Fox, Hedgehog, Badger",
    x = "Confidence Threshold",
    y = "Average F1-Score",
    colour = "Test"
  ) +
  ylim(0, 1) +
  theme_minimal()



# ------------------------------------------------------------------BAR CHARTS----------------------------------------------------------#

# ---------- Filter metrics ----------
# Convert conf_threshold to factor
# Recode Test column
# Recode Test column and set factor levels to control bar order
metrics_filtered <- metrics_filtered %>%
  mutate(
    Test = recode(Test,
                  "Test 1" = "Pre-trained AI model",
                  "Test 2" = "Post-trained AI model"),
    
    # IMPORTANT: control bar order (left → right)
    Test = factor(Test, levels = c("Pre-trained AI model", "Post-trained AI model")),
    
    conf_threshold = factor(conf_threshold, levels = c(0.65, 0.75, 0.85, 0.95)),
    species = factor(species, levels = c("Hedgehog", "Fox", "Badger"))
  )

ggplot(metrics_filtered, aes(x = conf_threshold, y = F1, fill = Test)) +
  geom_col(position = position_dodge(width = 0.8)) +
  facet_grid(. ~ species, scales = "free_x", space = "free") +
  scale_fill_manual(values = c(
    "Pre-trained AI model"  = "lightblue",
    "Post-trained AI model" = "darkblue"
  )) +
  labs(
    title = "F1-Scores per Species and Confidence Threshold",
    x = "Confidence Threshold",
    y = "F1-Score",
    fill = "AI model version"
  ) +
  ylim(0, 1) +
  theme_minimal() +
  theme(
    strip.text = element_text(size = 12),
    axis.text.x = element_text(size = 10)
  )



# ---------- 2) Average F1-score across species ----------
# Rename test levels
metrics_avg <- metrics_filtered %>%
  mutate(
    Test = recode(Test,
                  "Test 1" = "Pre-trained AI model",
                  "Test 2" = "Post-trained AI model"),
    
    # CONTROL BAR ORDER HERE (Left → Right)
    Test = factor(Test, levels = c("Pre-trained AI model", "Post-trained AI model"))
  ) %>%
  group_by(Test, conf_threshold) %>%
  summarise(avg_F1 = mean(F1, na.rm = TRUE), .groups = "drop")

# Plot
ggplot(metrics_avg, aes(x = factor(conf_threshold), y = avg_F1, fill = Test)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.8) +
  scale_fill_manual(values = c(
    "Pre-trained AI model"  = "lightblue",
    "Post-trained AI model" = "darkblue"
  )) +
  labs(
    title = "Average F1-Scores Across Hedgehog, Fox, Badger",
    x = "Confidence Threshold",
    y = "Average F1-Score",
    fill = "AI model version"
  ) +
  ylim(0, 1) +
  theme_minimal()






# ------------------------------------------------------SIGNIFICANCE TESTING--------------------------------------------------#

# ---------- Load packages ----------
# Only install packages if needed
packages <- c("dplyr", "ggpubr", "PairedData", "BSDA", "irr", "DescTools", "boot")
for (pkg in packages) {
  if (!require(pkg, character.only = TRUE)) install.packages(pkg)
  library(pkg, character.only = TRUE)
}

# ---------- Load data ----------

# ---------- Convert to factors ----------
df$Human_Species1_Coded <- as.factor(df$Human_Species1_Coded)
df$AI_Species1_Coded    <- as.factor(df$AI_Species1_Coded)

df$Human_Species2_Coded <- as.factor(df$Human_Species2_Coded)
df$AI_Species2_Coded    <- as.factor(df$AI_Species2_Coded)

# ---------- Run Cohen's kappa test ----------
# 1) Pre-trained test agreement
kappa_pre <- kappa2(df[, c("Human_Species1_Coded", "AI_Species1_Coded")], 
                    weight = "unweighted")  # unweighted Cohen's kappa
print("Cohen's Kappa (Pre-trained):")
print(kappa_pre)

# 2) Post-trained test agreement
kappa_post <- kappa2(df[, c("Human_Species2_Coded", "AI_Species2_Coded")], 
                     weight = "unweighted")
print("Cohen's Kappa (Post-trained):")
print(kappa_post)

# ---------Computing difference between test results------------

# Convert coded columns to factors
cols <- c("Human_Species1_Coded", "AI_Species1_Coded",
          "Human_Species2_Coded", "AI_Species2_Coded")
df[cols] <- lapply(df[cols], as.factor)

# Function to compute kappa difference
kappa_diff <- function(data, indices) {
  d <- data[indices, ]  # subset bootstrap sample
  k_pre <- kappa2(d[, c("Human_Species1_Coded", "AI_Species1_Coded")], weight="unweighted")$value
  k_post <- kappa2(d[, c("Human_Species2_Coded", "AI_Species2_Coded")], weight="unweighted")$value
  return(k_post - k_pre)
}

# Run bootstrap - make sure the first argument is your DATAFRAME, not 'data'
set.seed(123)
boot_results <- boot(df, statistic = kappa_diff, R = 1000)

# 95% confidence interval
boot_ci <- boot.ci(boot_results, type = "perc")
print(boot_results)
print(boot_ci)


# ---------- McNemar's Test ----------
# Create contingency table for paired categorical data

cTab <- table(df$Test1_Coded, df$Test2_Coded)
mcnemar.test(cTab)


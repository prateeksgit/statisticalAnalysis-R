library(dplyr)
library(tidyr)
library(ggplot2)
library(rstatix)
library(car)

setwd("/Users/pratik/Documents/Analysis")

data_raw <- read.csv("Scores.csv",
                     sep = ";",
                     dec = ",",
                     stringsAsFactors = FALSE)
# Check structure
str(data_raw)
head(data_raw)

# Rename columns for easier handling
colnames(data_raw) <- c("row_num", "student_id", "gender", 
                         "parental_education", "subject", "score")

# Remove the row number column
data_raw <- data_raw[, -1]

# Check for missing values
sum(is.na(data_raw))

# --- 3. Reshape Data to Wide Format ---
# Each student gets one row with math_score and language_score
data_wide <- data_raw %>%
  pivot_wider(names_from = subject, values_from = score) %>%
  rename(math_score = math, language_score = language)

# Verify: should have 486 rows
nrow(data_wide)

# Set parental education as ordered factor
data_wide$parental_education <- factor(data_wide$parental_education,
  levels = c("high school", "associate's degree", 
             "bachelor's degree", "master's degree"),
  ordered = TRUE)

# Check structure
str(data_wide)
summary(data_wide)

# --- 4. Descriptive Statistics ---

# 4a. Overall summary
overall_summary <- data_wide %>%
  summarise(
    n = n(),
    mean_math = mean(math_score),
    sd_math = sd(math_score),
    median_math = median(math_score),
    min_math = min(math_score),
    max_math = max(math_score),
    Q1_math = quantile(math_score, 0.25),
    Q3_math = quantile(math_score, 0.75),
    mean_lang = mean(language_score),
    sd_lang = sd(language_score),
    median_lang = median(language_score),
    min_lang = min(language_score),
    max_lang = max(language_score),
    Q1_lang = quantile(language_score, 0.25),
    Q3_lang = quantile(language_score, 0.75)
  )
print(overall_summary)

# 4b. Summary by gender
gender_summary <- data_wide %>%
  group_by(gender) %>%
  summarise(
    n = n(),
    mean_math = round(mean(math_score), 2),
    sd_math = round(sd(math_score), 2),
    median_math = median(math_score),
    mean_lang = round(mean(language_score), 2),
    sd_lang = round(sd(language_score), 2),
    median_lang = median(language_score),
    .groups = "drop"
  )
print(gender_summary)

# 4c. Summary by parental education
education_summary <- data_wide %>%
  group_by(parental_education) %>%
  summarise(
    n = n(),
    mean_math = round(mean(math_score), 2),
    sd_math = round(sd(math_score), 2),
    median_math = median(math_score),
    mean_lang = round(mean(language_score), 2),
    sd_lang = round(sd(language_score), 2),
    median_lang = median(language_score),
    .groups = "drop"
  )
print(education_summary)

# --- 5. Statistical Graphics ---

# Figure 1: Boxplot of scores by gender (for both subjects)
data_long_plot <- data_wide %>%
  pivot_longer(cols = c(math_score, language_score),
               names_to = "subject",
               values_to = "score") %>%
  mutate(subject = ifelse(subject == "math_score", "Mathematics", "Language"))

fig1 <- ggplot(data_long_plot, aes(x = gender, y = score, fill = gender)) +
  geom_boxplot(alpha = 0.7, outlier.shape = 21) +
  facet_wrap(~subject) +
  scale_fill_manual(values = c("female" = "#E69F00", "male" = "#56B4E9")) +
  labs(title = "Figure 1: Distribution of Scores by Gender and Subject",
       x = "Gender", 
       y = "Score",
       fill = "Gender") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom",
        plot.title = element_text(face = "bold", size = 11))
print(fig1)
ggsave("figure1_boxplot_gender.pdf", fig1, width = 7, height = 5)

# Figure 2: Boxplot of scores by parental education
fig2 <- ggplot(data_long_plot, aes(x = parental_education, y = score, 
                                    fill = parental_education)) +
  geom_boxplot(alpha = 0.7, outlier.shape = 21) +
  facet_wrap(~subject) +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "Figure 2: Distribution of Scores by Parental Education and Subject",
       x = "Parental Level of Education",
       y = "Score",
       fill = "Education Level") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 20, hjust = 1),
        plot.title = element_text(face = "bold", size = 11))
print(fig2)
ggsave("figure2_boxplot_education.pdf", fig2, width = 8, height = 5)

# --- 6. Hypothesis Tests ---

# ============================================================
# RESEARCH QUESTION 1: Gender differences (two groups)
# Method: Welch's two-sample t-test
# ============================================================

# 6a. Check normality (Shapiro-Wilk) - for justification
shapiro_math_female <- shapiro.test(data_wide$math_score[data_wide$gender == "female"])
shapiro_math_male <- shapiro.test(data_wide$math_score[data_wide$gender == "male"])
shapiro_lang_female <- shapiro.test(data_wide$language_score[data_wide$gender == "female"])
shapiro_lang_male <- shapiro.test(data_wide$language_score[data_wide$gender == "male"])

cat("Shapiro-Wilk Tests for Normality:\n")
cat("Math - Female: W =", round(shapiro_math_female$statistic, 4), 
    ", p =", round(shapiro_math_female$p.value, 4), "\n")
cat("Math - Male: W =", round(shapiro_math_male$statistic, 4), 
    ", p =", round(shapiro_math_male$p.value, 4), "\n")
cat("Lang - Female: W =", round(shapiro_lang_female$statistic, 4), 
    ", p =", round(shapiro_lang_female$p.value, 4), "\n")
cat("Lang - Male: W =", round(shapiro_lang_male$statistic, 4), 
    ", p =", round(shapiro_lang_male$p.value, 4), "\n")

# 6b. Welch's t-test for Mathematics scores
t_test_math <- t.test(math_score ~ gender, data = data_wide)
print(t_test_math)

# 6c. Welch's t-test for Language scores
t_test_lang <- t.test(language_score ~ gender, data = data_wide)
print(t_test_lang)

# 6d. Effect sizes (Cohen's d)
cohen_d_math <- data_wide %>% cohens_d(math_score ~ gender)
cohen_d_lang <- data_wide %>% cohens_d(language_score ~ gender)
print(cohen_d_math)
print(cohen_d_lang)

# ============================================================
# RESEARCH QUESTION 2: Parental education differences (four groups)
# Method: One-way ANOVA + post-hoc tests
# ============================================================

# 6e. Check homogeneity of variances (Levene's test)
levene_math <- leveneTest(math_score ~ parental_education, data = data_wide)
levene_lang <- leveneTest(language_score ~ parental_education, data = data_wide)
cat("\nLevene's Test - Math: F =", round(levene_math$`F value`[1], 4), 
    ", p =", round(levene_math$`Pr(>F)`[1], 4), "\n")
cat("Levene's Test - Language: F =", round(levene_lang$`F value`[1], 4), 
    ", p =", round(levene_lang$`Pr(>F)`[1], 4), "\n")

# 6f. One-way ANOVA (or Welch's ANOVA if variances unequal)
# Standard ANOVA
anova_math <- aov(math_score ~ parental_education, data = data_wide)
summary(anova_math)

anova_lang <- aov(language_score ~ parental_education, data = data_wide)
summary(anova_lang)

# Welch's ANOVA (robust to unequal variances)
welch_anova_math <- oneway.test(math_score ~ parental_education, data = data_wide)
welch_anova_lang <- oneway.test(language_score ~ parental_education, data = data_wide)
print(welch_anova_math)
print(welch_anova_lang)

# 6g. Post-hoc: Tukey HSD (if standard ANOVA) or Games-Howell (if Welch)
tukey_math <- TukeyHSD(anova_math)
tukey_lang <- TukeyHSD(anova_lang)
print(tukey_math)
print(tukey_lang)

# Games-Howell (does not assume equal variances)
gh_math <- games_howell_test(data_wide, math_score ~ parental_education)
gh_lang <- games_howell_test(data_wide, language_score ~ parental_education)
print(gh_math)
print(gh_lang)

# --- 7. Additional: Effect size for ANOVA (Eta-squared) ---
eta_sq_math <- data_wide %>% 
  anova_test(math_score ~ parental_education) %>%
  get_anova_table()
print(eta_sq_math)

eta_sq_lang <- data_wide %>% 
  anova_test(language_score ~ parental_education) %>%
  get_anova_table()
print(eta_sq_lang)

# --- 8. Save results for report ---
cat("\n========== SUMMARY OF RESULTS ==========\n")
cat("\n--- Research Question 1: Gender ---\n")
cat("Math t-test: t =", round(t_test_math$statistic, 3), 
    ", df =", round(t_test_math$parameter, 1),
    ", p =", round(t_test_math$p.value, 4), "\n")
cat("Language t-test: t =", round(t_test_lang$statistic, 3), 
    ", df =", round(t_test_lang$parameter, 1),
    ", p =", round(t_test_lang$p.value, 4), "\n")
cat("\n--- Research Question 2: Parental Education ---\n")
cat("Math Welch ANOVA: F =", round(welch_anova_math$statistic, 3),
    ", p =", round(welch_anova_math$p.value, 4), "\n")
cat("Language Welch ANOVA: F =", round(welch_anova_lang$statistic, 3),
    ", p =", round(welch_anova_lang$p.value, 4), "\n")



rm(list = ls())

library(rio)
library(dplyr)
library(ggplot2)
library(janitor)
library(stargazer)
library(scales)

folder <- path.expand("~/CMIE/cmie-project/DATASETS")
graph_folder <- file.path(folder, "Results", "Graphs")
table_folder <- file.path(folder, "Results", "Tables")
dir.create(graph_folder, recursive = TRUE, showWarnings = FALSE)
dir.create(table_folder, recursive = TRUE, showWarnings = FALSE)

DATA <- import(file.path(folder, "WOMEN_DATA_FINAL.rds"))

dim(DATA)
table(DATA$YEAR)


education_order <- c("No schooling / pre-school",
                     "Primary (1-5)",
                     "Middle (6-8)",
                     "Secondary (9-10)", 
                     "Higher secondary (11-12)", 
                     "Graduate and above")

source_note <- "Source: CMIE Consumer Pyramids (People of India), Jan-Apr 2023-2025. Women aged 15-59, survey-weighted."


summary_variables <- DATA |>
  select(AGE, IS_URBAN,
         IS_EMPLOYED,
         HOUSEWORK_HOURS,
         PAID_WORK_HOURS,
         TOTAL_WORK_HOURS,
         HOUSEHOLD_INCOME_AVERAGE) |>
  mutate(across(everything(), as.numeric))

summary_names <- c("Age (years)", "Urban (1 = yes)", "Employed (1 = yes)", "Housework hours a day",
                   "Paid work hours a day", "Paid + unpaid hours a day", "Household income (Rs a month)")

stargazer(as.data.frame(summary_variables), type = "text",
          summary.stat = c("n", "mean", "sd", "min", "max"), covariate.labels = summary_names,
          out = file.path(table_folder, "table_0_summary_statistics.txt"))
quantile(DATA$HOUSEWORK_HOURS, c(0.25, 0.5, 0.75, 0.95), na.rm = TRUE)




weighted.mean(DATA$IS_EMPLOYED, DATA$WEIGHT_ADJUSTED)       

table_education <- DATA |> group_by(EDUCATION_GROUP) |>
  summarise(WOMEN = n(), EMPLOYED_PERCENT = round(100 * weighted.mean(IS_EMPLOYED, WEIGHT_ADJUSTED), 1))
table_marital <- DATA |> group_by(MARITAL_GROUP) |>
  summarise(WOMEN = n(), EMPLOYED_PERCENT = round(100 * weighted.mean(IS_EMPLOYED, WEIGHT_ADJUSTED), 1))
table_social <- DATA |> filter(!is.na(SOCIAL_GROUP)) |> group_by(SOCIAL_GROUP) |>
  summarise(WOMEN = n(), EMPLOYED_PERCENT = round(100 * weighted.mean(IS_EMPLOYED, WEIGHT_ADJUSTED), 1))
table_income <- DATA |> filter(!is.na(INCOME_QUINTILE)) |> group_by(INCOME_QUINTILE) |>
  summarise(WOMEN = n(), EMPLOYED_PERCENT = round(100 * weighted.mean(IS_EMPLOYED, WEIGHT_ADJUSTED), 1))
table_year <- DATA |> group_by(YEAR) |>
  summarise(WOMEN = n(), EMPLOYED_PERCENT = round(100 * weighted.mean(IS_EMPLOYED, WEIGHT_ADJUSTED), 1))

table_education
table_marital
table_social
table_income
table_year

write.csv(table_education, file.path(table_folder, "table_1a_employment_by_education.csv"), row.names = FALSE)
write.csv(table_marital, file.path(table_folder, "table_1b_employment_by_marital_status.csv"), row.names = FALSE)
write.csv(table_social, file.path(table_folder, "table_1c_employment_by_social_group.csv"), row.names = FALSE)
write.csv(table_income, file.path(table_folder, "table_1d_employment_by_income_group.csv"), row.names = FALSE)
write.csv(table_year, file.path(table_folder, "table_1e_employment_by_year.csv"), row.names = FALSE)

table_status_education <- DATA |> tabyl(EDUCATION_GROUP, EMPLOYMENT_GROUP) |>
  adorn_percentages("row") |> adorn_pct_formatting(digits = 1)
table_status_education
write.csv(table_status_education, file.path(table_folder, "table_2_employment_status_by_education.csv"), row.names = FALSE)



DATA |>
  group_by(EDUCATION_GROUP) |>
  summarise(EMPLOYMENT_RATE = weighted.mean(IS_EMPLOYED, WEIGHT_ADJUSTED)) |>
  ggplot(aes(x = EDUCATION_GROUP, y = EMPLOYMENT_RATE)) +
  geom_col(fill = "orange") +
  geom_text(aes(label = percent(EMPLOYMENT_RATE, accuracy = 0.1)), vjust = -0.5) +
  scale_x_discrete(limits = education_order) +
  scale_y_continuous(labels = percent) +
  labs(title = "Women's employment by education", x = NULL, y = "Share of women employed",
       caption = source_note) +
  theme_minimal() + theme(axis.text.x = element_text(angle = 25, hjust = 1))
ggsave(file.path(graph_folder, "01_employment_by_education.png"), width = 9, height = 5.5, dpi = 300)

DATA |>
  group_by(MARITAL_GROUP) |>
  summarise(EMPLOYMENT_RATE = weighted.mean(IS_EMPLOYED, WEIGHT_ADJUSTED)) |>
  ggplot(aes(x = MARITAL_GROUP, y = EMPLOYMENT_RATE)) +
  geom_col(fill = "orange") +
  geom_text(aes(label = percent(EMPLOYMENT_RATE, accuracy = 0.1)), vjust = -0.5) +
  scale_y_continuous(labels = percent) +
  labs(title = "Women's employment by marital status", x = NULL, y = "Share of women employed",
       caption = source_note) +
  theme_minimal()
ggsave(file.path(graph_folder, "02_employment_by_marital_status.png"), width = 9, height = 5.5, dpi = 300)

DATA |>
  filter(!is.na(SOCIAL_GROUP)) |>
  group_by(SOCIAL_GROUP) |>
  summarise(EMPLOYMENT_RATE = weighted.mean(IS_EMPLOYED, WEIGHT_ADJUSTED)) |>
  ggplot(aes(x = SOCIAL_GROUP, y = EMPLOYMENT_RATE)) +
  geom_col(fill = "orange") +
  geom_text(aes(label = percent(EMPLOYMENT_RATE, accuracy = 0.1)), vjust = -0.5) +
  scale_y_continuous(labels = percent) +
  labs(title = "Women's employment by social group", x = NULL, y = "Share of women employed",
       caption = source_note) +
  theme_minimal()
ggsave(file.path(graph_folder, "03_employment_by_social_group.png"), width = 9, height = 5.5, dpi = 300)


DATA |>
  filter(!is.na(INCOME_QUINTILE)) |>
  group_by(INCOME_QUINTILE) |>
  summarise(EMPLOYMENT_RATE = weighted.mean(IS_EMPLOYED, WEIGHT_ADJUSTED)) |>
  ggplot(aes(x = INCOME_QUINTILE, y = EMPLOYMENT_RATE)) +
  geom_col(fill = "orange") +
  geom_text(aes(label = percent(EMPLOYMENT_RATE, accuracy = 0.1)), vjust = -0.5) +
  scale_y_continuous(labels = percent) +
  labs(title = "Women's employment by household income group", x = "Household income group (within year)",
       y = "Share of women employed", caption = source_note) +
  theme_minimal()
ggsave(file.path(graph_folder, "04_employment_by_income_group.png"), width = 9, height = 5.5, dpi = 300)


DATA |>
  group_by(EDUCATION_GROUP, MARITAL_GROUP) |>
  summarise(EMPLOYMENT_RATE = weighted.mean(IS_EMPLOYED, WEIGHT_ADJUSTED), .groups = "drop") |>
  ggplot(aes(x = EDUCATION_GROUP, y = EMPLOYMENT_RATE, fill = MARITAL_GROUP)) +
  geom_col(position = "dodge") +
  scale_x_discrete(limits = education_order) +
  scale_y_continuous(labels = percent) +
  scale_fill_manual(values = c("darkcyan", "orange", "navy")) +
  labs(title = "Employment by education and marital status", x = NULL,
       y = "Share of women employed", fill = "Marital status", caption = source_note) +
  theme_minimal() + theme(axis.text.x = element_text(angle = 25, hjust = 1), legend.position = "bottom")
ggsave(file.path(graph_folder, "05_employment_by_education_and_marital_status.png"), width = 9, height = 5.5, dpi = 300)


DATA |>
  group_by(EDUCATION_GROUP, YEAR) |>
  summarise(EMPLOYMENT_RATE = weighted.mean(IS_EMPLOYED, WEIGHT_ADJUSTED), .groups = "drop") |>
  ggplot(aes(x = EDUCATION_GROUP, y = EMPLOYMENT_RATE, fill = factor(YEAR))) +
  geom_col(position = "dodge") +
  scale_x_discrete(limits = education_order) +
  scale_y_continuous(labels = percent) +
  scale_fill_manual(values = c("grey60", "darkcyan", "orange")) +
  labs(title = "Employment by education, in each year", x = NULL,
       y = "Share of women employed", fill = "Year", caption = source_note) +
  theme_minimal() + theme(axis.text.x = element_text(angle = 25, hjust = 1), legend.position = "bottom")
ggsave(file.path(graph_folder, "06_employment_by_education_and_year.png"), width = 9, height = 5.5, dpi = 300)


DATA |>
  group_by(AGE) |>
  summarise(EMPLOYMENT_RATE = weighted.mean(IS_EMPLOYED, WEIGHT_ADJUSTED)) |>
  ggplot(aes(x = AGE, y = EMPLOYMENT_RATE)) +
  geom_point(colour = "orange", size = 2) +
  geom_smooth(method = "loess", colour = "navy") +
  scale_y_continuous(labels = percent) +
  labs(title = "Women's employment by age", x = "Age (years)", y = "Share of women employed",
       caption = source_note) +
  theme_minimal()
ggsave(file.path(graph_folder, "07_employment_by_age.png"), width = 9, height = 5.5, dpi = 300)

ggplot(DATA, aes(x = EDUCATION_GROUP, fill = EMPLOYMENT_GROUP)) +
  geom_bar(position = "fill") +
  scale_x_discrete(limits = education_order) +
  scale_y_continuous(labels = percent) +
  scale_fill_manual(values = c("orange", "darkcyan", "grey60")) +
  labs(title = "Employment status by education", x = NULL, y = "Share of women",
       fill = NULL, caption = source_note) +
  theme_minimal() + theme(axis.text.x = element_text(angle = 25, hjust = 1), legend.position = "bottom")
ggsave(file.path(graph_folder, "08_employment_status_by_education.png"), width = 9, height = 5.5, dpi = 300)

DATA |>
  filter(!is.na(SOCIAL_GROUP)) |>
  count(SOCIAL_GROUP) |>
  mutate(SHARE = n / sum(n)) |>
  ggplot(aes(x = "", y = n, fill = SOCIAL_GROUP)) +
  geom_col(width = 1) +
  coord_polar("y") +
  geom_text(aes(label = percent(SHARE, accuracy = 0.1)), position = position_stack(vjust = 0.5)) +
  scale_fill_manual(values = c("navy", "orange", "darkcyan", "grey60")) +
  labs(title = "Social group shares in the sample", fill = "Social group") +
  theme_void()
ggsave(file.path(graph_folder, "09_social_group_shares.png"), width = 7, height = 6, dpi = 300)


table_hours <- DATA |>
  filter(IN_MAIN_HOUSEWORK_SAMPLE == 1, !is.na(TOTAL_WORK_HOURS)) |>
  group_by(EMPLOYMENT_GROUP) |>
  summarise(WOMEN = n(),
            HOUSEWORK = round(weighted.mean(HOUSEWORK_HOURS, WEIGHT_ADJUSTED), 2),
            PAID_WORK = round(weighted.mean(PAID_WORK_HOURS, WEIGHT_ADJUSTED), 2),
            TOTAL_WORK = round(weighted.mean(TOTAL_WORK_HOURS, WEIGHT_ADJUSTED), 2))
table_hours
write.csv(table_hours, file.path(table_folder, "table_3_hours_by_employment_status.csv"), row.names = FALSE)

DATA |>
  filter(IN_MAIN_HOUSEWORK_SAMPLE == 1, !is.na(HOUSEWORK_HOURS)) |>
  ggplot(aes(x = EMPLOYMENT_GROUP, y = HOUSEWORK_HOURS, fill = EMPLOYMENT_GROUP)) +
  geom_boxplot() +
  scale_fill_manual(values = c("orange", "darkcyan", "grey60")) +
  labs(title = "Unpaid housework hours by employment status (2023-2024)", x = NULL,
       y = "Housework hours a day", caption = source_note) +
  theme_minimal() + theme(legend.position = "none")
ggsave(file.path(graph_folder, "10_housework_hours_boxplot.png"), width = 9, height = 5.5, dpi = 300)

DATA |>
  filter(IN_MAIN_HOUSEWORK_SAMPLE == 1, !is.na(HOUSEWORK_HOURS)) |>
  ggplot(aes(x = HOUSEWORK_HOURS, fill = factor(IS_EMPLOYED))) +
  geom_density(alpha = 0.5) +
  scale_fill_manual(values = c("navy", "orange"), labels = c("Not employed", "Employed")) +
  labs(title = "Distribution of housework hours (2023-2024)", x = "Housework hours a day",
       y = "Density", fill = NULL, caption = source_note) +
  theme_minimal() + theme(legend.position = "bottom")
ggsave(file.path(graph_folder, "11_housework_hours_density.png"), width = 9, height = 5.5, dpi = 300)

average_hours <- DATA |>
  filter(IN_MAIN_HOUSEWORK_SAMPLE == 1, !is.na(TOTAL_WORK_HOURS)) |>
  group_by(IS_EMPLOYED) |>
  summarise(HOUSEWORK = weighted.mean(HOUSEWORK_HOURS, WEIGHT_ADJUSTED),
            PAID_WORK = weighted.mean(PAID_WORK_HOURS, WEIGHT_ADJUSTED))

burden <- data.frame(
  GROUP = factor(c("Not employed", "Not employed", "Employed", "Employed"),
                 levels = c("Not employed", "Employed")),
  TYPE = c("Paid work", "Unpaid housework", "Paid work", "Unpaid housework"),
  HOURS = c(average_hours$PAID_WORK[1], average_hours$HOUSEWORK[1],
            average_hours$PAID_WORK[2], average_hours$HOUSEWORK[2]))

ggplot(burden, aes(x = GROUP, y = HOURS, fill = TYPE)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = round(HOURS, 1)), position = position_stack(vjust = 0.5), colour = "white") +
  scale_fill_manual(values = c("navy", "orange")) +
  labs(title = "Paid work plus unpaid housework (2023-2024)", x = NULL,
       y = "Hours a day (weighted average)", fill = NULL, caption = source_note) +
  theme_minimal() + theme(legend.position = "bottom")
ggsave(file.path(graph_folder, "12_double_burden.png"), width = 7, height = 5.5, dpi = 300)


DATA |>
  filter(!is.na(LOG_HOUSEHOLD_INCOME)) |>
  ggplot(aes(x = LOG_HOUSEHOLD_INCOME, fill = factor(IS_EMPLOYED))) +
  geom_density(alpha = 0.5) +
  scale_fill_manual(values = c("navy", "orange"), labels = c("Not employed", "Employed")) +
  labs(title = "Household income of employed and non-employed women",
       x = "Log of average monthly household income", y = "Density", fill = NULL,
       caption = source_note) +
  theme_minimal() + theme(legend.position = "bottom")
ggsave(file.path(graph_folder, "13_household_income_density.png"), width = 9, height = 5.5, dpi = 300)



reg_1 <- lm(IS_EMPLOYED ~ EDUCATION_GROUP, data = DATA, weights = WEIGHT_ADJUSTED)

reg_2 <- lm(IS_EMPLOYED ~ EDUCATION_GROUP + MARITAL_GROUP + SOCIAL_GROUP + INCOME_QUINTILE +
              AGE + AGE_SQUARED + IS_URBAN + factor(YEAR),
            data = DATA, weights = WEIGHT_ADJUSTED)

reg_3 <- lm(HOUSEWORK_HOURS ~ IS_EMPLOYED + MARITAL_GROUP + EDUCATION_GROUP + SOCIAL_GROUP +
              INCOME_QUINTILE + AGE + AGE_SQUARED + IS_URBAN + factor(YEAR),
            data = filter(DATA, IN_MAIN_HOUSEWORK_SAMPLE == 1), weights = WEIGHT_ADJUSTED)

cut_99 <- quantile(DATA$HOUSEWORK_HOURS[DATA$IN_MAIN_HOUSEWORK_SAMPLE == 1], 0.99, na.rm = TRUE)
reg_3_without_top_1_percent <- lm(HOUSEWORK_HOURS ~ IS_EMPLOYED + MARITAL_GROUP + EDUCATION_GROUP +
                                    SOCIAL_GROUP + INCOME_QUINTILE + AGE + AGE_SQUARED + IS_URBAN + factor(YEAR),
                                  data = filter(DATA, IN_MAIN_HOUSEWORK_SAMPLE == 1, HOUSEWORK_HOURS <= cut_99),
                                  weights = WEIGHT_ADJUSTED)

reg_4 <- lm(TOTAL_WORK_HOURS ~ IS_EMPLOYED + MARITAL_GROUP + EDUCATION_GROUP + SOCIAL_GROUP +
              INCOME_QUINTILE + AGE + AGE_SQUARED + IS_URBAN + factor(YEAR),
            data = filter(DATA, IN_MAIN_HOUSEWORK_SAMPLE == 1), weights = WEIGHT_ADJUSTED)

reg_2_age_18_59 <- lm(IS_EMPLOYED ~ EDUCATION_GROUP + MARITAL_GROUP + SOCIAL_GROUP + INCOME_QUINTILE +
                        AGE + AGE_SQUARED + IS_URBAN + factor(YEAR),
                      data = filter(DATA, AGE >= 18), weights = WEIGHT_ADJUSTED)

reg_2_year_2023 <- lm(IS_EMPLOYED ~ EDUCATION_GROUP + MARITAL_GROUP + SOCIAL_GROUP + INCOME_QUINTILE +
                        AGE + AGE_SQUARED + IS_URBAN, data = filter(DATA, YEAR == 2023), weights = WEIGHT_ADJUSTED)
reg_2_year_2024 <- lm(IS_EMPLOYED ~ EDUCATION_GROUP + MARITAL_GROUP + SOCIAL_GROUP + INCOME_QUINTILE +
                        AGE + AGE_SQUARED + IS_URBAN, data = filter(DATA, YEAR == 2024), weights = WEIGHT_ADJUSTED)
reg_2_year_2025 <- lm(IS_EMPLOYED ~ EDUCATION_GROUP + MARITAL_GROUP + SOCIAL_GROUP + INCOME_QUINTILE +
                        AGE + AGE_SQUARED + IS_URBAN, data = filter(DATA, YEAR == 2025), weights = WEIGHT_ADJUSTED)

education_names <- c("No schooling / pre-school", "Middle", "Secondary",
                     "Higher secondary", "Graduate and above")
names_employment <- c(education_names, "Married", "Widowed or divorced", "ST", "SC", "OBC",
                      "Income group Q2", "Income group Q3", "Income group Q4", "Income group Q5 (highest)",
                      "Age", "Age squared", "Urban", "Year 2024", "Year 2025")
names_housework <- c("Employed", "Married", "Widowed or divorced", education_names, "ST", "SC", "OBC",
                     "Income group Q2", "Income group Q3", "Income group Q4", "Income group Q5 (highest)",
                     "Age", "Age squared", "Urban", "Year 2024")
names_by_year <- names_employment[1:17]          

stopifnot(length(names_employment) == length(coef(reg_2)) - 1,
          length(names_housework) == length(coef(reg_3)) - 1,
          length(names_by_year) == length(coef(reg_2_year_2023)) - 1)

note <- "Comparison group: Primary education, unmarried, General, income group Q1, rural, 2023."

stargazer(reg_1, reg_2, type = "text", omit.stat = c("f", "ser"), covariate.labels = names_employment,
          dep.var.labels = "Employed (1 = yes)", column.labels = c("Model 1", "Model 2"), notes = note,
          intercept.bottom = TRUE, out = file.path(table_folder, "table_4_employment_models.txt"))
stargazer(reg_1, reg_2, type = "html", omit.stat = c("f", "ser"), covariate.labels = names_employment,
          dep.var.labels = "Employed (1 = yes)", column.labels = c("Model 1", "Model 2"), notes = note,
          intercept.bottom = TRUE, out = file.path(table_folder, "table_4_employment_models.html"))

stargazer(reg_3, reg_3_without_top_1_percent, reg_4, type = "text", omit.stat = c("f", "ser"),
          covariate.labels = names_housework, notes = note, intercept.bottom = TRUE,
          column.labels = c("Housework", "Housework, no top 1%", "Paid + unpaid work"),
          dep.var.labels = c("Housework hours", "Housework hours", "Paid + unpaid hours"),
          out = file.path(table_folder, "table_5_hours_models.txt"))
stargazer(reg_3, reg_3_without_top_1_percent, reg_4, type = "html", omit.stat = c("f", "ser"),
          covariate.labels = names_housework, notes = note, intercept.bottom = TRUE,
          column.labels = c("Housework", "Housework, no top 1%", "Paid + unpaid work"),
          dep.var.labels = c("Housework hours", "Housework hours", "Paid + unpaid hours"),
          out = file.path(table_folder, "table_5_hours_models.html"))

stargazer(reg_2, reg_2_age_18_59, type = "text", omit.stat = c("f", "ser"), covariate.labels = names_employment,
          column.labels = c("Age 15-59", "Age 18-59"), dep.var.labels = "Employed (1 = yes)", notes = note,
          intercept.bottom = TRUE, out = file.path(table_folder, "table_6_age_check.txt"))
stargazer(reg_2, reg_2_age_18_59, type = "html", omit.stat = c("f", "ser"), covariate.labels = names_employment,
          column.labels = c("Age 15-59", "Age 18-59"), dep.var.labels = "Employed (1 = yes)", notes = note,
          intercept.bottom = TRUE, out = file.path(table_folder, "table_6_age_check.html"))

stargazer(reg_2_year_2023, reg_2_year_2024, reg_2_year_2025, type = "text", omit.stat = c("f", "ser"),
          covariate.labels = names_by_year, column.labels = c("2023", "2024", "2025"),
          dep.var.labels = "Employed (1 = yes)", notes = note, intercept.bottom = TRUE,
          out = file.path(table_folder, "table_7_by_year.txt"))
stargazer(reg_2_year_2023, reg_2_year_2024, reg_2_year_2025, type = "html", omit.stat = c("f", "ser"),
          covariate.labels = names_by_year, column.labels = c("2023", "2024", "2025"),
          dep.var.labels = "Employed (1 = yes)", notes = note, intercept.bottom = TRUE,
          out = file.path(table_folder, "table_7_by_year.html"))



coefficients_table <- summary(reg_2)$coefficients
t_critical <- qt(0.975, reg_2$df.residual)

coefficient_plot_data <- data.frame(
  GROUP = factor(names_employment[1:14], levels = names_employment[1:14]),
  ESTIMATE = coefficients_table[2:15, "Estimate"],
  STD_ERROR = coefficients_table[2:15, "Std. Error"])
coefficient_plot_data$LOWER <- coefficient_plot_data$ESTIMATE - t_critical * coefficient_plot_data$STD_ERROR
coefficient_plot_data$UPPER <- coefficient_plot_data$ESTIMATE + t_critical * coefficient_plot_data$STD_ERROR

ggplot(coefficient_plot_data, aes(x = GROUP, y = ESTIMATE)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "red") +
  geom_errorbar(aes(ymin = LOWER, ymax = UPPER), width = 0.25, colour = "navy") +
  geom_point(size = 3, colour = "orange") +
  scale_y_continuous(labels = percent) +
  labs(title = "What is associated with women's employment? (Model 2)", x = NULL,
       y = "Difference in chance of employment (percentage points)",
       caption = "Bars = 95% confidence interval. Comparison group: Primary education, unmarried, General, income group Q1.") +
  theme_minimal() + theme(axis.text.x = element_text(angle = 40, hjust = 1))
ggsave(file.path(graph_folder, "14_regression_coefficients.png"), width = 10, height = 6.5, dpi = 300)

reg_2_plain <- lm(IS_EMPLOYED ~ EDUCATION_GROUP + MARITAL_GROUP + SOCIAL_GROUP + INCOME_QUINTILE +
                    AGE + AGE_SQUARED + IS_URBAN + factor(YEAR), data = DATA)
y <- reg_2_plain$model$IS_EMPLOYED               
n <- length(y)
k <- length(coef(reg_2_plain))
RSS <- sum(resid(reg_2_plain)^2)
TSS <- sum((y - mean(y))^2)
r_squared_table <- data.frame(
  MEASURE = c("RSS", "TSS", "R-squared = 1 - RSS/TSS", "Adjusted R-squared", "R-squared from lm()"),
  VALUE = round(c(RSS, TSS, 1 - RSS / TSS, 1 - (RSS / (n - k)) / (TSS / (n - 1)),
                  summary(reg_2_plain)$r.squared), 4))
r_squared_table
write.csv(r_squared_table, file.path(table_folder, "table_8_r_squared_by_hand.csv"), row.names = FALSE)

set.seed(123)
rows <- sample(1:n, 20000)
data.frame(FITTED = fitted(reg_2_plain)[rows], RESIDUAL = resid(reg_2_plain)[rows]) |>
  ggplot(aes(x = FITTED, y = RESIDUAL)) +
  geom_point(alpha = 0.2) +
  geom_smooth(method = "lm", se = FALSE, colour = "orange") +
  labs(title = "Residuals against fitted values (Model 2)", x = "Fitted values", y = "Residuals",
       caption = "Random sample of 20,000 women. Two bands appear because employment is 0 or 1.") +
  theme_minimal()
ggsave(file.path(graph_folder, "15_residual_plot.png"), width = 9, height = 5.5, dpi = 300)

b <- coefficients_table["EDUCATION_GROUPGraduate and above", "Estimate"]
se <- coefficients_table["EDUCATION_GROUPGraduate and above", "Std. Error"]
t_value <- b / se
test_table <- data.frame(
  STEP = c("Null hypothesis", "Estimate (percentage points)", "Standard error (percentage points)",
           "t value", "Critical t (5%)", "p-value", "95% interval, lower (pp)", "95% interval, upper (pp)"),
  RESULT = c("No difference from Primary", round(100 * b, 2), round(100 * se, 2), round(t_value, 2),
             round(t_critical, 2), "below 0.001", round(100 * (b - t_critical * se), 2),
             round(100 * (b + t_critical * se), 2)))
test_table
write.csv(test_table, file.path(table_folder, "table_9_hypothesis_test_graduate.csv"), row.names = FALSE)


correlation_variables <- DATA |>
  mutate(EDUCATION_NUMBER = as.numeric(factor(EDUCATION_GROUP, levels = education_order))) |>
  select(IS_EMPLOYED, AGE, IS_URBAN, EDUCATION_NUMBER, LOG_HOUSEHOLD_INCOME) |>
  mutate(across(everything(), as.numeric))

correlation_table <- round(cor(correlation_variables, use = "pairwise.complete.obs"), 3)
colnames(correlation_table) <- c("Employed", "Age", "Urban", "Education (1-6)", "Log income")
rownames(correlation_table) <- colnames(correlation_table)
correlation_table
write.csv(correlation_table, file.path(table_folder, "table_10_correlations.csv"))

x <- DATA$AGE
y <- DATA$IS_EMPLOYED
covariance <- sum((x - mean(x)) * (y - mean(y))) / (length(x) - 1)
c(covariance = covariance, correlation = covariance / (sd(x) * sd(y)))

employed_women <- DATA |>
  filter(IN_MAIN_HOUSEWORK_SAMPLE == 1, IS_EMPLOYED == 1, !is.na(PAID_WORK_HOURS), !is.na(HOUSEWORK_HOURS))
set.seed(123)
employed_women[sample(1:nrow(employed_women), 5000), ] |>
  ggplot(aes(x = PAID_WORK_HOURS, y = HOUSEWORK_HOURS)) +
  geom_point(alpha = 0.3, colour = "navy") +
  geom_smooth(method = "lm", colour = "orange") +
  labs(title = "Paid and unpaid hours of employed women", x = "Paid work (hours a day)",
       y = "Housework (hours a day)", caption = "Random sample of 5,000 employed women, 2023-2024.") +
  theme_minimal()
ggsave(file.path(graph_folder, "16_paid_and_unpaid_hours.png"), width = 9, height = 5.5, dpi = 300)



hours_data <- DATA |>
  filter(IN_MAIN_HOUSEWORK_SAMPLE == 1, !is.na(HOUSEWORK_HOURS)) |>
  select(IS_EMPLOYED, HOUSEWORK_HOURS)

observed_gap <- mean(hours_data$HOUSEWORK_HOURS[hours_data$IS_EMPLOYED == 0]) -
  mean(hours_data$HOUSEWORK_HOURS[hours_data$IS_EMPLOYED == 1])

set.seed(123)
B <- 200
gap_boot <- numeric(B)
for (i in 1:B) {
  row_numbers <- sample(1:nrow(hours_data), nrow(hours_data), replace = TRUE)
  sample_data <- hours_data[row_numbers, ]
  gap_boot[i] <- mean(sample_data$HOUSEWORK_HOURS[sample_data$IS_EMPLOYED == 0]) -
    mean(sample_data$HOUSEWORK_HOURS[sample_data$IS_EMPLOYED == 1])
}
boot_interval <- quantile(gap_boot, c(0.025, 0.975))
observed_gap
boot_interval
sd(gap_boot)

png(file.path(graph_folder, "17_bootstrap_housework_gap.png"), width = 1800, height = 1200, res = 200)
hist(gap_boot, col = "orange", border = "white", main = "Bootstrap distribution of the housework gap",
     xlab = "Gap in hours a day (not employed minus employed)")
abline(v = boot_interval, col = "navy", lwd = 2, lty = 2)
dev.off()

set.seed(123)
random_sample <- sample(DATA$IS_EMPLOYED, 20000, replace = TRUE)
running_average <- cumsum(random_sample) / (1:20000)
png(file.path(graph_folder, "18_law_of_large_numbers.png"), width = 1800, height = 1200, res = 200)
plot(running_average, type = "l", col = "navy", lwd = 2, xlab = "Sample size",
     ylab = "Running employment rate", main = "Law of large numbers")
abline(h = mean(DATA$IS_EMPLOYED), col = "red", lwd = 2)
dev.off()

housework <- hours_data$HOUSEWORK_HOURS
set.seed(123)
means_30 <- replicate(5000, mean(sample(housework, 30, replace = TRUE)))
means_500 <- replicate(5000, mean(sample(housework, 500, replace = TRUE)))

png(file.path(graph_folder, "19_central_limit_theorem.png"), width = 2400, height = 1200, res = 200)
par(mfrow = c(1, 2))
hist(means_30, breaks = 30, probability = TRUE, col = "grey70", border = "white",
     main = "Sample means, n = 30", xlab = "Average housework hours")
curve(dnorm(x, mean(housework), sd(housework) / sqrt(30)), add = TRUE, col = "red", lwd = 2)
hist(means_500, breaks = 30, probability = TRUE, col = "grey70", border = "white",
     main = "Sample means, n = 500", xlab = "Average housework hours")
curve(dnorm(x, mean(housework), sd(housework) / sqrt(500)), add = TRUE, col = "red", lwd = 2)
dev.off()

clt_table <- data.frame(SAMPLE_SIZE = c(30, 500),
                        SD_OF_SAMPLE_MEANS = round(c(sd(means_30), sd(means_500)), 3),
                        STANDARD_ERROR = round(sd(housework) / sqrt(c(30, 500)), 3))
clt_table
write.csv(clt_table, file.path(table_folder, "table_11_central_limit_theorem.csv"), row.names = FALSE)


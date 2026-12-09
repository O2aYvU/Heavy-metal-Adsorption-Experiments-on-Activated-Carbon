#import packages
install.packages(c("readxl", "dplyr", "ggplot2"))
library(readxl)
library(dplyr)
library(ggplot2)
#import and select the excel file
file <- file.choose()
ads <- read_excel(file.choose())
#inspect the datasets
names(ads)
head(ads)
summary(ads)
# statistical summary of the heavy metals(metal summary object)
install.packages("writexl")
library(writexl)
metal_summary <- ads %>%
  group_by(`Heavy metal`) %>%
  summarise(
    Number = sum(!is.na(`Adsorption capacity (mg/g)`)),
    Mean = mean(`Adsorption capacity (mg/g)`,
                na.rm = TRUE),
    SD = sd(`Adsorption capacity (mg/g)`,
            na.rm = TRUE),
    Minimum = min(`Adsorption capacity (mg/g)`,
                  na.rm = TRUE),
    Maximum = max(`Adsorption capacity (mg/g)`,
                  na.rm = TRUE),
    .groups = "drop"
  )
print(metal_summary)
#export the table to excel
library(writexl)

write_xlsx(
  metal_summary,
  "Metal_Summary_Statistics.xlsx"
)
getwd()
#plot mean adsorptive capacity(bar graph)
ggplot(metal_summary,
       aes(x = `Heavy metal`, y = Mean)) +
  geom_col(fill = "steelblue") +
  geom_errorbar(
    aes(ymin = pmax(0, Mean - SD),
        ymax = Mean + SD),
    width = 0.2
  ) +
  labs(
    title = "Mean Adsorption Capacity by Heavy Metal",
    x = "Heavy Metal",
    y = "Mean Adsorption Capacity (mg/g)"
  ) +
  theme_classic(base_size = 14)
#Group adsorption capacity by pH
ph_summary <- ads %>%
  mutate(
    pH_Group = cut(
      pH,
      breaks = c(0, 3, 5, 7, 9, 14),
      include.lowest = TRUE
    )
  ) %>%
  group_by(pH_Group) %>%
  summarise(
    Number = n(),
    Mean_Capacity = mean(
      `Adsorption capacity (mg/g)`,
      na.rm = TRUE
    ),
    .groups = "drop"
  )
#effect of pH on adsorption capacities
library(readxl)
library(dplyr)
library(ggplot2)
names(ads)
#plot individual pH values against adsorption capacities
ggplot(ads,
       aes(x = pH,
           y = `Adsorption capacity (mg/g)`)) +
  geom_point(alpha = 0.4, color = "steelblue") +
  geom_smooth(method = "loess",
              se = TRUE,
              color = "red") +
  labs(
    title = "Relationship Between pH and Adsorption Capacity",
    x = "pH",
    y = "Adsorption Capacity (mg/g)"
  ) +
  theme_classic(base_size = 14)
#compare pH effects for individual heavy metals
ggplot(ads,
       aes(x = pH,
           y = `Adsorption capacity (mg/g)`)) +
  geom_point(alpha = 0.4, color = "steelblue") +
  geom_smooth(method = "loess",
              se = FALSE,
              color = "red") +
  facet_wrap(~ `Heavy metal`, scales = "free_y") +
  labs(
    title = "pH and Adsorption Capacity by Heavy Metal",
    x = "pH",
    y = "Adsorption Capacity (mg/g)"
  ) +
  theme_bw(base_size = 12)
#export the summary table, Run once only
install.packages("writexl")
library(writexl)
write_xlsx(ph_summary, "pH_Adsorption_Summary.xlsx")
#calculate summary statistics by contact time
contact_summary <- ads %>%
  group_by(`Contact time (min)`) %>%
  summarise(
    Number = sum(!is.na(`Adsorption capacity (mg/g)`)),
    Mean = mean(`Adsorption capacity (mg/g)`,
                na.rm = TRUE),
    SD = sd(`Adsorption capacity (mg/g)`,
            na.rm = TRUE),
    Minimum = min(`Adsorption capacity (mg/g)`,
                  na.rm = TRUE),
    Maximum = max(`Adsorption capacity (mg/g)`,
                  na.rm = TRUE),
    .groups = "drop"
  )

print(contact_summary)
#plot time against adsorption capacity
ggplot(ads,
       aes(x = `Contact time (min)`,
           y = `Adsorption capacity (mg/g)`)) +
  
  geom_point(color = "steelblue", alpha = 0.4) +
  
  geom_smooth(method = "loess",
              color = "red",
              se = TRUE) +
  
  labs(
    title = "Effect of Contact Time on Adsorption Capacity",
    x = "Contact Time (min)",
    y = "Adsorption Capacity (mg/g)"
  ) +
  
  theme_classic(base_size = 14)
#compare the relationship among heavy metals
ggplot(ads,
       aes(x = `Contact time (min)`,
           y = `Adsorption capacity (mg/g)`)) +
  
  geom_point(color = "steelblue", alpha = 0.4) +
  
  geom_smooth(method = "loess",
              color = "red",
              se = FALSE) +
  
  facet_wrap(~ `Heavy metal`,
             scales = "free_y") +
  
  labs(
    title = "Contact Time and Adsorption Capacity by Heavy Metal",
    x = "Contact Time (min)",
    y = "Adsorption Capacity (mg/g)"
  ) +
  
  theme_bw(base_size = 12)
#correlation for each heavy metal
correlation_summary <- ads %>%
  group_by(`Heavy metal`) %>%
  summarise(
    Number = sum(complete.cases(
      `Contact time (min)`,
      `Adsorption capacity (mg/g)`
    )),
    Correlation = cor(
      `Contact time (min)`,
      `Adsorption capacity (mg/g)`,
      method = "spearman",
      use = "complete.obs"
    ),
    .groups = "drop"
  )

print(correlation_summary)
#summary statistics
library(writexl)

write_xlsx(
  contact_summary,
  "Contact_Time_Summary.xlsx"
)
#new graph of pH on adsorption capacity
ph_data <- data.frame(
  pH = c("0–3", ">3–5", ">5–7", ">7–9"),
  Cd = c(20.86, 31.19, 40.29, 41.74),
  Cr = c(31.33, 31.22, 13.90, 4.76),
  Pb = c(17.98, 18.11, 29.30, 19.69),
  Ni = c(8.96, 22.64, 36.82, 37.33)
)
install.packages("tidyr")
library(tidyr)

print(ph_data)
#Convert the data into a format suitable for plotting
ph_long <- ph_data %>%
  pivot_longer(
    cols = c(Cd, Cr, Pb, Ni),
    names_to = "Metal",
    values_to = "Mean_Capacity"
  )

ph_long$Metal <- factor(
  ph_long$Metal,
  levels = c("Cd", "Cr", "Pb", "Ni"),
  labels = c("Cd(II)", "Cr(VI)", "Pb(II)", "Ni(II)")
)

ph_long$pH <- factor(
  ph_long$pH,
  levels = c("0–3", ">3–5", ">5–7", ">7–9")
)
install.packages("tidyr")
library(tidyr)
#draw the graph
ggplot(
  ph_long,
  aes(
    x = pH,
    y = Mean_Capacity,
    color = Metal,
    group = Metal
  )
) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3.5) +
  scale_color_manual(
    values = c(
      "Cd(II)" = "#4F94F8",
      "Cr(VI)" = "#63C37D",
      "Pb(II)" = "#F48750",
      "Ni(II)" = "#FFD34F"
    )
  ) +
  scale_y_continuous(
    breaks = seq(0, 45, 15),
    limits = c(0, 46)
  ) +
  labs(
    title = "Mean Adsorption Capacity by pH Range and Metal",
    subtitle = "Comparison of Heavy-Metal Adsorption Across pH Ranges",
    x = "pH Range",
    y = "Mean Adsorption Capacity (mg/g)",
    color = NULL
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    axis.text = element_text(color = "black")
  )
#Save the graph
p <- ggplot(
  ph_long,
  aes(x = pH, y = Mean_Capacity,
      color = Metal, group = Metal)
) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3.5) +
  scale_color_manual(
    values = c(
      "Cd(II)" = "#4F94F8",
      "Cr(VI)" = "#63C37D",
      "Pb(II)" = "#F48750",
      "Ni(II)" = "#FFD34F"
    )
  ) +
  labs(
    x = "pH Range",
    y = "Mean Adsorption Capacity (mg/g)",
    color = "Heavy Metal"
  ) +
  theme_classic(base_size = 14) +
  theme(legend.position = "bottom")

ggsave(
  "pH_Adsorption_Capacity.png",
  plot = p,
  width = 10,
  height = 6,
  dpi = 300
)
#save in the folder
getwd()
#mean adsorption capacity across contact-time intervals for each metal.
library(dplyr)
library(ggplot2)

# Group contact time into intervals
contact_grouped <- ads %>%
  mutate(
    Time_Group = cut(
      `Contact time (min)`,
      breaks = c(0, 30, 60, 120, 180, 240, 300, 400),
      labels = c(
        "0–30", ">30–60", ">60–120",
        ">120–180", ">180–240",
        ">240–300", ">300–400"
      ),
      include.lowest = TRUE
    )
  ) %>%
  group_by(`Heavy metal`, Time_Group) %>%
  summarise(
    Number = sum(!is.na(`Adsorption capacity (mg/g)`)),
    Mean_Capacity = mean(
      `Adsorption capacity (mg/g)`,
      na.rm = TRUE
    ),
    SD = sd(
      `Adsorption capacity (mg/g)`,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  filter(Number > 0)

# Display summary table
print(contact_grouped)
#Draw the graph
p_contact <- ggplot(
  contact_grouped,
  aes(
    x = Time_Group,
    y = Mean_Capacity,
    color = `Heavy metal`,
    group = `Heavy metal`
  )
) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 3) +
  labs(
    title = "Mean Adsorption Capacity by Contact Time and Metal",
    x = "Contact Time (min)",
    y = "Mean Adsorption Capacity (mg/g)",
    color = "Heavy Metal"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(
      angle = 35, hjust = 1
    )
  )

print(p_contact)
#effect of initial metal concentration on adsorption
conc_data <- ads %>%
  transmute(
    Metal = `Heavy metal`,
    Initial_Conc = as.numeric(`Initial concentration (mg/L)`),
    Capacity = as.numeric(`Adsorption capacity (mg/g)`)
  ) %>%
  filter(
    !is.na(Metal),
    !is.na(Initial_Conc),
    !is.na(Capacity),
    Initial_Conc > 0
  )

summary(conc_data)
#overall oncentration against adsorption capacity
ggplot(conc_data,
       aes(x = Initial_Conc, y = Capacity)) +
  geom_point(
    color = "steelblue",
    alpha = 0.4
  ) +
  geom_smooth(
    method = "loess",
    color = "red",
    se = TRUE
  ) +
  labs(
    title = "Effect of Initial Metal Concentration on Adsorption Capacity",
    x = "Initial Metal Concentration (mg/L)",
    y = "Adsorption Capacity (mg/g)"
  ) +
  theme_classic(base_size = 14)
#effects of initial concentration on individual adsorption capacities
ggplot(conc_data,
       aes(x = Initial_Conc, y = Capacity)) +
  geom_point(
    color = "steelblue",
    alpha = 0.4
  ) +
  geom_smooth(
    method = "loess",
    color = "red",
    se = FALSE
  ) +
  facet_wrap(~ Metal, scales = "free_x") +
  labs(
    title = "Initial Concentration and Adsorption Capacity by Heavy Metal",
    x = "Initial Metal Concentration (mg/L)",
    y = "Adsorption Capacity (mg/g)"
  ) +
  theme_bw(base_size = 12)
#Grouped mean adsorption capacities
summary(conc_data$Initial_Conc)

quantile(
  conc_data$Initial_Conc,
  probs = c(0, 0.25, 0.5, 0.75, 1),
  na.rm = TRUE
)
conc_grouped <- conc_data %>%
  mutate(
    Conc_Group = factor(
      ntile(Initial_Conc, 4),
      levels = 1:4,
      labels = c("Q1", "Q2", "Q3", "Q4")
    )
  ) %>%
  group_by(Metal, Conc_Group) %>%
  summarise(
    Number = n(),
    Mean_Capacity = mean(Capacity),
    SD = sd(Capacity),
    Min_Conc = min(Initial_Conc),
    Max_Conc = max(Initial_Conc),
    .groups = "drop"
  )
ggplot(conc_grouped,
       aes(x = Conc_Group,
           y = Mean_Capacity,
           color = Metal,
           group = Metal)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 3) +
  labs(
    title = "Mean Adsorption Capacity by Initial Concentration Group",
    x = "Initial Concentration Group (Lowest to Highest)",
    y = "Mean Adsorption Capacity (mg/g)",
    color = "Heavy Metal"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")
#One way anova
anova_model <- aov(
  `Adsorption capacity (mg/g)` ~ `Heavy metal`,
  data = ads
)

summary(anova_model)
#Import the anova table
anova_table <- as.data.frame(summary(anova_model)[[1]])

View(anova_table)
install.packages("writexl")
library(writexl)
anova_table <- data.frame(
  Source = trimws(rownames(anova_table)),
  anova_table,
  row.names = NULL
)
write_xlsx(anova_table,
           "~/Desktop/ANOVA_Results.xlsx")
#Welch Anova
oneway.test(
  `Adsorption capacity (mg/g)` ~ `Heavy metal`,
  data = ads,
  var.equal = FALSE
)
#Post-hoc Analysis
TukeyHSD(anova_model)
#Rename the exact columns
library(dplyr)

ads <- ads %>%
  rename(
    Metal = `Heavy metal`,
    Capacity = `Adsorption capacity (mg/g)`
  )
#Convert the metal variable into a factor
ads$Metal <- as.factor(ads$Metal)
#run the anova again
anova_model <- aov(Capacity ~ Metal, data = ads)

summary(anova_model)
#Turkey test
tukey_results <- TukeyHSD(anova_model)

tukey_results
#plot turkey results
plot(tukey_results, las = 1)
par(mar = c(5, 12, 4, 2))

plot(tukey_results,
     las = 1,
     cex.axis = 0.8)
par(mar = c(5, 12, 4, 2))

plot(tukey_results,
     las = 1,
     cex.axis = 0.8,
     col = "#176E73",
     main = "Tukey HSD Pairwise Comparisons",
     xlab = "Difference in adsorption capacity (mg/g)")
#correct the original turkey plot
par(mar = c(5, 14, 4, 2))

plot(tukey_results, las = 1)
#Better turkey plot using ggplot2
library(ggplot2)

tukey_data <- as.data.frame(tukey_results$Metal)

tukey_data$Comparison <- rownames(tukey_data)

tukey_data$Significance <- ifelse(
  tukey_data$`p adj` < 0.05,
  "Significant",
  "Not significant"
)
#improved graph
"Not significant" = "#999999")
) +
  labs(
    title = "Tukey HSD Pairwise Comparisons",
    subtitle = "95% family-wise confidence intervals",
    x = "Difference in mean adsorption capacity (mg/g)",
    y = NULL,
    color = NULL
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(
      size = 18, face = "bold"
    ),
    plot.subtitle = element_text(size = 12),
    axis.text = element_text(size = 11),
    axis.title = element_text(size = 13),
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    plot.margin = margin(15, 20, 15, 20)
  )
#correlation analysis
#contact time
cor.test(
  ads$`Contact time (min)`,
  ads$`Adsorption capacity (mg/g)`,
  method = "spearman",
  exact = FALSE
)
#correlation
names(ads)
ph_test <- cor.test(
  ads$pH,
  ads$Capacity,
  method = "spearman",
  exact = FALSE
)

#contact time test
time_test <- cor.test(
  ads$`Contact time (min)`,
  ads$Capacity,
  method = "spearman",
  exact = FALSE
)
#initial concentration test
conc_test <- cor.test(
  ads$`Initial concentration (mg/L)`,
  ads$Capacity,
  method = "spearman",
  exact = FALSE
)
#confirm that the objects has been created
exists("ph_test")
exists("time_test")
exists("conc_test")
#correlation table
correlation_table <- data.frame(
  Variable = c("pH",
               "Contact time",
               "Initial metal concentration"),
  
  Rho = c(ph_test$estimate,
          time_test$estimate,
          conc_test$estimate),
  
  S_statistic = c(ph_test$statistic,
                  time_test$statistic,
                  conc_test$statistic),
  
  P_value = c(ph_test$p.value,
              time_test$p.value,
              conc_test$p.value)
)

View(correlation_table)
#export to excel
library(writexl)

write_xlsx(
  correlation_table,
  "~/Desktop/Correlation_Results.xlsx"
)
#multiple regression analysis
names(ads)
#prepare the dataset
library(dplyr)

reg_data <- ads %>%
  transmute(
    Capacity = Capacity,
    Metal = as.factor(Metal),
    pH = pH,
    Contact_Time = `Contact time (min)`,
    Initial_Conc = `Initial concentration (mg/L)`
  )

reg_data <- na.omit(reg_data)

View(reg_data)
str(reg_data)

nrow(reg_data)
#multiple regression model
regression_model <- lm(
  Capacity ~ pH + Contact_Time +
    Initial_Conc + Metal,
  data = reg_data
)

summary(regression_model)
#overall significance of each variable
drop1(regression_model, test = "F")
#regression assumptions
par(mfrow = c(2, 2))

plot(regression_model)

par(mfrow = c(1, 1))
#Check for multicollinearity
install.packages("car")

library(car)

vif(regression_model)
#export to excel
install.packages("broom")

library(broom)
library(writexl)
#Create the regression coefficient table:
regression_table <- tidy(
  regression_model,
  conf.int = TRUE
)

View(regression_table)
#Create the model performance table:
model_summary <- glance(regression_model)

View(model_summary)
#Export both tables into one Excel workbook with separate worksheets:
write_xlsx(
  list(
    "Regression Coefficients" = regression_table,
    "Model Summary" = model_summary
  ),
  "~/Desktop/Multiple_Regression_Results.xlsx"
)
#Generate the regression diagnostic plots
par(mfrow = c(2, 2))

plot(regression_model)

par(mfrow = c(1, 1))
install.packages(c("car", "lmtest", "writexl"))
library(car)
library(lmtest)
library(writexl)
#Test for linearity
plot(regression_model, which = 1)
#Statistical approach: Ramsey RESET test
linearity_test <- resettest(
  regression_model,
  power = 2:3,
  type = "fitted"
)

linearity_test
plot(regression_model, which = 2)
#Statistical approach: Shapiro–Wilk test
normality_test <- shapiro.test(
  residuals(regression_model)
)

normality_test
#Test for homoscedasticity
plot(regression_model, which = 3)
#Statistical approach: Breusch–Pagan test
variance_test <- bptest(regression_model)

variance_test
#Test for multicollinearity
vif_results <- vif(regression_model)

vif_results
#Assess independence of observations
table(ads$Reference)
length(unique(na.omit(ads$Reference)))
#Identify influential observations
plot(regression_model, which = 4)
threshold <- 4 / nobs(regression_model)
length(influential_points)
#Combine assumption test results into a table
assumption_table <- data.frame(
  
  Assumption = c(
    "Linearity / model specification",
    "Normality",
    "Homoscedasticity"
  ),
  
  Test = c(
    "Ramsey RESET",
    "Shapiro-Wilk",
    "Breusch-Pagan"
  ),
  
  Statistic = c(
    linearity_test$statistic,
    normality_test$statistic,
    variance_test$statistic
  ),
  
  P_value = c(
    linearity_test$p.value,
    normality_test$p.value,
    variance_test$p.value
  )
)
#statistical decision:
assumption_table$Decision <- ifelse(
  assumption_table$P_value < 0.05,
  "Evidence of violation",
  "No significant evidence of violation"
)

View(assumption_table)
#separate table for multicollinearity
vif_table <- as.data.frame(vif_results)

vif_table <- data.frame(
  Predictor = rownames(vif_table),
  vif_table,
  row.names = NULL
)

View(vif_table)
#Export the results to Excel
write_xlsx(
  list(
    "Assumption Tests" = assumption_table,
    "Multicollinearity" = vif_table
  ),
  "~/Desktop/Regression_Assumption_Tests.xlsx"
)
#Mixed effects regression
install.packages(c(
  "lme4",
  "lmerTest",
  "performance",
  "broom.mixed",
  "writexl"
))
#loadpackages
library(lme4)
library(lmerTest)
library(performance)
library(broom.mixed)
library(writexl)
library(dplyr)
install.packages("Matrix")
#Prepare the dataset
names(ads)
mixed_data <- ads %>%
  transmute(
    Capacity = Capacity,
    Metal = as.factor(Metal),
    pH = pH,
    Contact_Time = `Contact time (min)`,
    Initial_Conc = `Initial concentration (mg/L)`,
    Study = interaction(Reference, Year, drop = TRUE)
  )

mixed_data <- droplevels(na.omit(mixed_data))

View(mixed_data)
#structure of the dataset:
str(mixed_data)

nrow(mixed_data)

nlevels(mixed_data$Study)

table(mixed_data$Study)
#mixed-effects regression model
mixed_model <- lmer(
  Capacity ~ pH + Contact_Time +
    Initial_Conc + Metal +
    (1 | Study),
  data = mixed_data,
  REML = TRUE
)

summary(mixed_model)
(1 | Study)
levels(mixed_data$Metal)
#statistical significance of each predictor
mixed_anova <- anova(
  mixed_model,
  type = 3,
  ddf = "Satterthwaite"
)

mixed_anova
#marginal and conditional R²
r2_results <- r2_nakagawa(mixed_model)

r2_results
#intraclass correlation coefficient (ICC)
icc_results <- icc(mixed_model)

icc_results
#Compare multiple linear regression and mixed-effects regression
linear_comparison <- lm(
  Capacity ~ pH + Contact_Time +
    Initial_Conc + Metal,
  data = mixed_data
)

mixed_comparison <- update(
  mixed_model,
  REML = FALSE
)
AIC(linear_comparison, mixed_comparison)

BIC(linear_comparison, mixed_comparison)
#Combine the results into a table
comparison_table <- data.frame(
  Model = c(
    "Multiple linear regression",
    "Mixed-effects regression"
  ),
  
  AIC = c(
    AIC(linear_comparison),
    AIC(mixed_comparison)
  ),
  
  BIC = c(
    BIC(linear_comparison),
    BIC(mixed_comparison)
  ),
  
  Log_Likelihood = c(
    as.numeric(logLik(linear_comparison)),
    as.numeric(logLik(mixed_comparison))
  )
)

View(comparison_table)
#mixed-effects regression assumptions
plot(mixed_model)
#Normality of residuals
qqnorm(residuals(mixed_model))

qqline(
  residuals(mixed_model),
  col = "red"
)
#Normality of random effects
study_effects <- ranef(mixed_model)$Study[, 1]

qqnorm(study_effects)

qqline(study_effects, col = "red")
#Check for singularity
isSingular(mixed_model)
check_model(mixed_model)
#Check mixed-effects regression assumptions
plot(mixed_model)
#normaility of residuals
qqnorm(residuals(mixed_model))

qqline(
  residuals(mixed_model),
  col = "red"
)
check_model(mixed_model)
#Generate and export all statistical tables
#Fixed effects table
fixed_table <- broom.mixed::tidy(
  mixed_model,
  effects = "fixed",
  conf.int = TRUE
)

View(fixed_table)
#Random-effects variance table
random_table <- as.data.frame(
  VarCorr(mixed_model)
)

View(random_table)
#Model performance table
performance_table <- data.frame(
  Parameter = c(
    "Number of observations",
    "Number of studies",
    "Marginal R-squared",
    "Conditional R-squared",
    "Adjusted ICC"
  ),
  
  Value = c(
    nobs(mixed_model),
    nlevels(mixed_data$Study),
    r2_results$R2_marginal,
    r2_results$R2_conditional,
    icc_results$ICC_adjusted
  )
)

View(performance_table)
#Anova table
mixed_anova_table <- data.frame(
  Predictor = rownames(mixed_anova),
  as.data.frame(mixed_anova),
  row.names = NULL
)

View(mixed_anova_table)
#Export everything into Excel
write_xlsx(
  list(
    "Fixed Effects" = fixed_table,
    "Random Effects" = random_table,
    "Model Performance" = performance_table,
    "Model Comparison" = comparison_table,
    "ANOVA" = mixed_anova_table
  ),
  "~/Desktop/Mixed_Effects_Regression.xlsx"
)
summary(mixed_model)

mixed_anova

r2_nakagawa(mixed_model)

icc(mixed_model)

comparison_table
install.packages("performance")

library(performance)

# Comprehensive model diagnostics
check_model(mixed_model)

# Normality of residuals
check_normality(mixed_model)

# Homogeneity of residual variance
check_heteroscedasticity(mixed_model)

# Multicollinearity
check_collinearity(mixed_model)

# Random-effects singularity
check_singularity(mixed_model)
library(performance)

normality_mixed <- check_normality(mixed_model)

variance_mixed <- check_heteroscedasticity(mixed_model)

collinearity_mixed <- check_collinearity(mixed_model)

singularity_mixed <- check_singularity(mixed_model)
normality_mixed

variance_mixed

collinearity_mixed

singularity_mixed
normality_p <- as.numeric(normality_mixed)

variance_p <- as.numeric(variance_mixed)

mixed_diagnostic_table <- data.frame(
  
  Assumption = c(
    "Normality of residuals",
    "Homoscedasticity",
    "Random-effects singularity"
  ),
  
  Test = c(
    "Shapiro-Wilk",
    "Heteroscedasticity test",
    "Singularity check"
  ),
  
  P_value = c(
    normality_p,
    variance_p,
    NA_real_
  ),
  
  Decision = c(
    ifelse(normality_p < 0.05,
           "Violated", "No violation detected"),
    
    ifelse(variance_p < 0.05,
           "Violated", "No violation detected"),
    
    ifelse(as.logical(singularity_mixed),
           "Singular", "Not singular")
  )
)

View(mixed_diagnostic_table)
#create multicollinearity table
mixed_vif_table <- as.data.frame(
  collinearity_mixed
)

View(mixed_vif_table)
#export both tables into excel
library(writexl)

write_xlsx(
  list(
    "Mixed Model Diagnostics" = mixed_diagnostic_table,
    "Multicollinearity" = mixed_vif_table
  ),
  "~/Desktop/Mixed_Model_Diagnostics.xlsx"
)
#save the diagnostic figure
diagnostic_plot <- check_model(mixed_model)

plot(diagnostic_plot)
#alternatively
png(
  "~/Desktop/Mixed_Model_Diagnostics.png",
  width = 3600,
  height = 3000,
  res = 300
)

plot(diagnostic_plot)

dev.off()
library(performance)
exists("mixed_model")
plot(diagnostic_plot)
#residual vrs fitted plot
plot(mixed_model)
#Normal Q–Q plot of study-level random effects
library(lme4)

study_effects <- ranef(mixed_model)$Study[, 1]

qqnorm(
  study_effects,
  main = "Normal Q-Q Plot of Study Random Effects"
)

qqline(study_effects, col = "red")

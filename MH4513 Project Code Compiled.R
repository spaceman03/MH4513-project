# Load the necessary libraries
library(broom)
library(cowplot)
library(dplyr)
library(ggplot2)
library(knitr)
library(survival)
library(survminer)

# Load the dataset
leadership<-read.delim("leadership.dat", sep="\t", header = TRUE)
head(leadership)

# 1. Data Cleaning and Preparation --------------------------------------------

# Check for null values in the leadership dataset
null_values <- colSums(is.na(leadership))
# Display the null values
print(null_values)

# Remove rows where all variables are NULL
leadership <- leadership[complete.cases(leadership), ]
row.names(leadership) <- NULL

# Verify that null values have been removed
print(colSums(is.na(leadership)))

# Count remaining rows (=438)
num_data_points <- nrow(leadership)
print(num_data_points)

leadership$status <- ifelse(leadership$lost %in% c(0, 2), 0, 1)

summary(leadership$years)

leadership$log_pop <- log(leadership$pop)
leadership$log_land <- log(leadership$land)

censored_data <- subset(leadership, status == 0)  # Censored (still in power)
event_data <- subset(leadership, status == 1)     # Event occurred (1 or 3)

# Check the summary of both subsets
summary(censored_data$years)
summary(event_data$years)

ggplot(data = leadership, aes(x = factor(lost,
                                         labels = c("Still in Power (0)", "Constitutional Exit (1)", "Natural Death (2)", "Nonconstitutional Exit (3)")))) +
  geom_bar(fill = "skyblue", color = "black") +
  geom_text(stat = "count", aes(label = ..count..), vjust = -0.5, fontface = "bold") +
  labs(
    title = "Count of Leadership Outcomes (lost)",
    x = "Exit Type",
    y = "Frequency"
  ) +
  ylim(0, max(table(leadership$lost)) * 1.05) +
  theme(
    axis.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    plot.title = element_text(face = "bold")
  )

ggplot(data = leadership, aes(x = factor(status,
                                         labels = c("Censored (0)", "Event (1)")), fill=factor(status))) +
  geom_bar(color = "black") +
  geom_text(stat = "count", aes(label = ..count..), vjust = -0.5, fontface = "bold") +
  labs(
    title = "Count of Leadership Outcomes",
    x = "Exit Status",
    y = "Frequency"
  ) +
  scale_fill_manual(values = c("orange", "skyblue")) +
  ylim(0, max(table(leadership$status)) * 1.05) +
  theme(
    axis.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    plot.title = element_text(face = "bold"),
    legend.position = "none"
  )

# loginc boxplot
ggplot(leadership, aes(x = factor(status), y = loginc, fill = factor(status))) +
  geom_boxplot(color = "black") +
  labs(
    title = " Natural Logged GNP by Censor Status",
    x = "Status",
    y = "Natural Logged GNP"
  ) +
  scale_x_discrete(labels = c("Censored (0)", "Event (1)")) +
  scale_fill_manual(values = c("orange", "skyblue")) +
  theme(
    axis.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    legend.position = "none"
  )

# hist plot of year of entry by status
ggplot(leadership, aes(x = start, fill = factor(status))) +
  geom_histogram(binwidth = 2, color = "black") +
  scale_fill_manual(values = c("orange", "skyblue"), labels = c("Censored (0)", "Event (1)")) +
  labs(
    title = "Histogram of Year of Entry by Status",
    x = "Year of Entry",
    y = "Count",
    fill = "Status",
    
  ) +
  theme(
    axis.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    plot.title = element_text(face = "bold"),
    legend.position = c(0.85, 0.8),    
    legend.background = element_rect(fill = "white", color = "black")
  )

# hist plot of age by status
ggplot(leadership, aes(x = age, fill = factor(status))) +
  geom_histogram(binwidth = 5, color = "black") +
  scale_fill_manual(values = c("orange", "skyblue"), labels = c("Censored (0)", "Event (1)")) +
  labs(
    title = "Histogram of Age by Status",
    x = "Age",
    y = "Count",
    fill = "Status",
    
  ) +
  theme(
    axis.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    plot.title = element_text(face = "bold"),
    legend.position = c(0.85, 0.8),   
    legend.background = element_rect(fill = "white", color = "black")
  )

# density plot of years by cca and naive
ggplot() +
  geom_density(data = leadership, aes(x = years, color = "All Data"), fill = NA, linewidth = 1) +
  geom_density(data = event_data, aes(x = years, color = "Exact Obs"), fill = "skyblue", alpha = 0.4) +
  labs(
    title = "Density Plot of Time in Power: All vs Exact Obs",
    x = "Time in Power (years)",
    y = "Density",
    color = "Dataset"
  ) +
  theme(
    axis.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    plot.title = element_text(face = "bold")
  )


# density plot of years by status
ggplot(leadership, aes(x = years, fill = factor(status))) +
  geom_density(alpha = 0.5) +
  scale_fill_manual(values = c("orange", "skyblue"), labels = c("Censored", "Event")) +
  labs(
    title = "Density of Time in Power by Status",
    x = "Time in Power (Years)",
    y = NULL,
    fill = "Status"
  ) +
  theme_minimal() +
  theme(
    axis.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    plot.title = element_text(face = "bold"),
    legend.position = c(0.85, 0.8),  
    legend.background = element_rect(fill = "white", color = "black")
  )

# manner bar plot
ggplot(leadership, aes(x = factor(manner, levels = c(0, 1), labels = c("Constitutional", "Nonconstitutional")),
                       fill = factor(status))) +
  geom_bar(color = "black") +
  geom_text(stat = "count", aes(label = ..count..), 
            position = position_stack(vjust = 0.35), vjust = -0.5, fontface = "bold") +
  scale_fill_manual(
    values = c("orange", "skyblue"),
    labels = c("Censored (0)", "Event (1)")
  ) +
  labs(
    title = "Count of Means of Entry by status",
    x = "Means of Entry",
    y = "Count",
    fill = "Status"
  ) +
  theme(
    axis.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    plot.title = element_text(face = "bold"),
    legend.position = c(0.85, 0.8),  
    legend.background = element_rect(fill = "white", color = "black")
  )

# conflict bar plot
ggplot(leadership, aes(x = factor(conflict, levels = c(0, 1), labels = c("Low", "Medium/High")),
                       fill = factor(status))) +
  geom_bar(color = "black") +
  geom_text(stat = "count", aes(label = ..count..), 
            position = position_stack(vjust = 0.35), vjust = -0.5, fontface = "bold") +
  scale_fill_manual(
    values = c("orange", "skyblue"),
    labels = c("Censored (0)", "Event (1)")
  ) +
  #ylim(0, max(table(leadership$military)) * 1.05) +
  labs(
    title = "Count of Ethnic Conflict by status",
    x = "Level of Ethnic Conflict",
    y = "Count",
    fill = "Status"
  ) +
  theme(
    axis.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    plot.title = element_text(face = "bold"),
    legend.position = c(0.15, 0.8), 
    legend.background = element_rect(fill = "white", color = "black")
  )

# region bar plot
ggplot(leadership, aes(x = factor(region, levels = c(0, 1, 2, 3), labels = c("Middle East", "Africa", "Asia", "Latin America")),
                       fill = factor(status))) +
  geom_bar(color = "black") +
  geom_text(stat = "count", aes(label = ..count..), 
            position = position_stack(vjust = 0.35), vjust = -0.5, fontface = "bold") +
  scale_fill_manual(
    values = c("orange", "skyblue"),
    labels = c("Censored (0)", "Event (1)")
  ) +
  labs(
    title = "Count of Region by status",
    x = "Region",
    y = "Count",
    fill = "Status"
  ) +
  theme(
    axis.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    plot.title = element_text(face = "bold"),
    legend.position = c(0.14, 0.8), 
    legend.background = element_rect(fill = "white", color = "black")
  )

# military bar plot
ggplot(leadership, aes(x = factor(military, levels = c(0, 1), labels = c("Civilian", "Military")),
                       fill = factor(status))) +
  geom_bar(color = "black") +
  geom_text(stat = "count", aes(label = ..count..), 
            position = position_stack(vjust = 0.35), vjust = -0.5, fontface = "bold") +
  scale_fill_manual(
    values = c("orange", "skyblue"),
    labels = c("Censored (0)", "Event (1)")
  ) +
  labs(
    title = "Count of Military Background by status",
    x = "Military Background",
    y = "Count",
    fill = "Status"
  ) +
  theme(
    axis.text = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    plot.title = element_text(face = "bold"),
    legend.position = c(0.85, 0.8), 
    legend.background = element_rect(fill = "white", color = "black")
  )


# 2. Kaplan-Meier Survival Estimates -----------------------------------------

# Overall Kaplan-Meier survival model
km_overall <- survfit(Surv(years, status) ~ 1, data = leadership, conf.type='log-log')
summary(km_overall)
ggsurvplot(km_overall, 
           data = leadership, 
           title = "Overall Kaplan-Meier Survival Estimate for Time in Power",
           xlab = "Years in Power", 
           ylab = "Probability of Remaining in Power")



# 3. Nonparametric Testing ----------------------------------------------------

# Hypothesis Testing

# Hypothesis: Manner of entry (manner)
# manner: 0=constitutional; 1=nonconstitutional
# H0: S0(t) = S1(t); H1: S0(t) > S1(t)

# Fit the Kaplan-Meier survival model by manner
labels = c("0=constitutional", "1=nonconstitutional")
fit1 <- survfit(Surv(years, status) ~ manner, data = leadership, conf.type='log-log')
summary(fit1)
ggsurvplot(fit1,
           data=leadership,
           legend.title = "Manner of Entry",
           legend.labs = labels,
           title = "KM Survival Estimate Stratified by Manner of Entry",
           xlab = "Years in Power",
           ylab = "Probability of Remaining in Power",
           pval=TRUE)

# Perform the Log-Rank Test (Nonparametric Hypothesis Testing)
logrank_manner <- survdiff(Surv(years, status) ~ manner, data = leadership)
logrank_manner

# Compute the one-sided test statistic C based on group 1
# O-E > 0
C <- sqrt(logrank_manner$chisq)
C
# Critical value
Z_alpha <- qnorm(0.95)
Z_alpha

# Since C = 2.16 > 1.64, we reject H0: S0(t) = S1(t) in favour of 
# H1: S0(t) > S1(t) and conclude that the number of years in power of leaders
# who entered in a constitutional manner is significantly higher than that of
# leaders who entered in a nonconstitutional manner.


# Hypothesis: Military background (military)
# military: 0=civilian; 1=military
# H0: S0(t) = S1(t); H1: S0(t) > S1(t)

# Fit the Kaplan-Meier survival model by military
labels = c("0=civilian", "1=military")
fit2 <- survfit(Surv(years, status) ~ military, data = leadership, conf.type='log-log')
summary(fit2)
ggsurvplot(fit2,
           data=leadership,
           legend.title = "Background of Leader",
           legend.labs = labels,
           title = "KM Survival Estimate Stratified by Background of Leader",
           xlab = "Years in Power",
           ylab = "Probability of Remaining in Power",
           pval=TRUE)

# Perform the Log-Rank Test (Nonparametric Hypothesis Testing)
logrank_military <- survdiff(Surv(years, status) ~ military, data = leadership)
logrank_military

# Since p-value = 0.6 > 0.05, we do not reject H0: S0(t) = S1(t) and conclude  
# that there is no significant difference in survival functions between leaders  
# from civilian and military background.

# Hypothesis Test: Ethnic Conflict (conflict)
# conflict: 0=low; 1=medium or high
# H0: S0(t) = S1(t); H1: S0(t) != S1(t)

# Fit the Kaplan-Meier survival model by conflict
conflict_labels <- c("0 = Low Conflict", "1 = Medium/High Conflict")
fit_conflict <- survfit(Surv(years, status) ~ conflict, data = leadership, conf.type = 'log-log')
summary(fit_conflict)

# Plot the K-M estimate
ggsurvplot(fit_conflict,
           data = leadership,
           legend.title = "Conflict Level",
           legend.labs = conflict_labels,
           title = "KM Survival Estimate Stratified by Conflict Level",
           xlab = "Years in Power",
           ylab = "Probability of Remaining in Power",
           pval = TRUE)

# Perform the Log-Rank Test  (Nonparametric Hypothesis Testing)
logrank_conflict <- survdiff(Surv(years, status) ~ conflict, data = leadership)
logrank_conflict

# Since p-value = 0.8 > 0.05, we do not reject H0: S0(t) = S1(t) and conclude  
# that there is no significant difference in survival functions between leaders
# with low ethnic conflict and medium/high ethnic conflict.


# Hypothesis: Region (region)
# region: 0=Middle East; 1=Africa; 2=Asia; 3=Latin America
# H0: S0(t) = S1(t) = S2(t) = S3(t)
# H1: At least one Si(t) is different

# Fit the Kaplan-Meier survival model by region
labels = c("0=Middle East", "1=Africa", "2=Asia", "3=Latin America")
fit3 <- survfit(Surv(years, status) ~ region, data = leadership, conf.type='log-log')
summary(fit3)
ggsurvplot(fit3,
           data=leadership,
           legend.title = "Region",
           legend.labs = labels,
           title = "KM Survival Estimate Stratified by Region",
           xlab = "Years in Power",
           ylab = "Probability of Remaining in Power",
           pval=TRUE)

# Perform the Log-Rank Test (Nonparametric Hypothesis Testing)
logrank_region <- survdiff(Surv(years, status) ~ region, data = leadership)
logrank_region

# Since the p-value = 1e-06 < 0.05, we reject H0: S0(t) = S1(t) = S2(t) = S3(t) 
# and conclude that there is a significant difference in the number of years in
# power in at least one region.

# H0: S0(t) = S1(t) = S2(t)
# H1: At least one Si(t) is different
logrank_region <- survdiff(Surv(years, status) ~ region, data = leadership, 
                           subset = (region %in% c(0,1,2)))
logrank_region

# Since the p-value = 0.3 > 0.05, we do not reject H0: S0(t) = S1(t) = S2(t)
# and conclude that there is no significant difference in the number of years in
# power among Middle East, Africa and Asia.

# Pairwise comparisons using Log-Rank Test

# Middle East (0) vs Latin America (3)
# H0: S0(t) = S3(t); H1: S0(t) > S3(t)
test03 <- survdiff(Surv(years, status) ~ region, data = leadership, 
                   subset = (region %in% c(0,3)))
test03

# Compute the one-sided test statistic C based on group 3
# O-E > 0
c03 <- sqrt(test03$chisq)
c03
# Critical value
Z_alpha <- qnorm(0.95)
Z_alpha

# Since c03 = 3.80 > 1.64, we reject H0: S0(t) = S3(t) in favour of 
# H1: S0(t) > S3(t) and conclude that Middle East has a significantly higher 
# number of years in power than Latin America.

# Africa (1) vs Latin America (3)
# H0: S1(t) = S3(t); H1: S1(t) > S3(t)
test13 <- survdiff(Surv(years, status) ~ region, data = leadership, 
                   subset = (region %in% c(1,3)))
test13
# Compute the one-sided test statistic C based on group 3
# O-E > 0
c13 <- sqrt(test13$chisq)
c13
# Critical value
Z_alpha <- qnorm(0.95)
Z_alpha

# Since c13 = 5.19 > 1.64, we reject H0: S1(t) = S3(t) in favour of 
# H1: S1(t) > S3(t) and conclude that Africa has a significantly higher number 
# of years in power than Latin America.

# Asia (2) vs Latin America (3)
# H0: S2(t) = S3(t); H1: S2(t) > S3(t)
test23 <- survdiff(Surv(years, status) ~ region, data = leadership, 
                   subset = (region %in% c(2,3)))
test23
# Compute the one-sided test statistic C based on group 3
# O-E > 0
c23 <- sqrt(test23$chisq)
c23
# Critical value
Z_alpha <- qnorm(0.95)
Z_alpha

# Since c23 = 2.93 > 1.64, we reject H0: S2(t) = S3(t) in favour of
# H1: S2(t) > S3(t) and conclude that Asia has a significantly higher number
# of years in power than Latin America.


# Hypothesis: Age (age)

# Clean the age column
summary(leadership$age)
# Drop columns with age = NA
leadership_age <- leadership[!is.na(leadership$age), ]
summary(leadership_age$age)

# Define the Age Groups
attach(leadership_age)
catage <- rep(1, length(age))
catage[age<40] <- catage[age<40]+0
catage[age>=40&age<50] <- catage[age>=40&age<50]+1
catage[age>=50&age<60] <- catage[age>=50&age<60]+2
catage[age>=60] <- catage[age>=60]+3
detach(leadership_age)
# Add the age group column to the dataset
leadership_age <- cbind(leadership_age, catage)
head(leadership_age)

# catage: 1=<40; 2=40-49; 3=50-59; 4=60+
# H0: S1(t) = S2(t) = S3(t) = S4(t)
# H1: At least one Si(t) is different

# Fit the Kaplan-Meier survival model by age group
labels = c("1=<40", "2=40-49", "3=50-59", "4=60+")
fit_age <- survfit(Surv(years, status) ~ catage, data = leadership_age, conf.type='log-log')
summary(fit_age)
ggsurvplot(fit_age,
           data=leadership_age,
           legend.title = "Age Group",
           legend.labs = labels,
           title = "KM Survival Estimate Stratified by Age Group",
           xlab = "Years in Power",
           ylab = "Probability of Remaining in Power",
           pval=TRUE)

# Perform Log-Rank Test
logrank_age <- survdiff(Surv(years, status) ~ catage, data = leadership_age)
logrank_age

# Since the p-value = 0.01 < 0.05, we reject H0: S1(t) = S2(t) = S3(t) = S4(t)
# and conclude that there is a significant difference in the survival functions 
# (years in power) across at least one of the age group.

# Age Group 1 (<40) vs Age Group 2 (40-49)
# H0: S1(t) = S2(t) = S3(t)
# H1: At least one Si(t) is different
test123 <- survdiff(Surv(years, status) ~ catage, data = leadership_age, 
                   subset = catage!=1)
test123

# Since p-value = 0.2 > 0.05, we do not reject H0: S1(t) = S2(t) = S3(t) and 
# conclude that there is no significant difference in the number of years in 
# power among Age Group 1,Age Group 2 and Age Group 3.

# Pairwise comparisons using Log-Rank Test

# Age Group 1 (<40) vs Age Group 4 (60+)
# H0: S1(t) = S4(t); H1: S1(t) > S4(t)
test14 <- survdiff(Surv(years, status) ~ catage, data = leadership_age, 
                   subset = (catage %in% c(1,4)))
test14
# Compute the one-sided test statistic C based on group 4
# O-E > 0
c14 <- sqrt(test14$chisq)
c14
# Critical value
Z_alpha <- qnorm(0.95)
Z_alpha

# Since c14 = 2.46 > 1.64, we reject H0: S1(t) = S4(t) in favour of
# H1: S1(t) > S4(t) and conclude that Age Group 1 has a significantly higher
# number of years in power than Age Group 4.

# Age Group 2 (40-49) vs Age Group 4 (60+)
# H0: S2(t) = S4(t); H1: S2(t) > S4(t)
test24 <- survdiff(Surv(years, status) ~ catage, data = leadership_age, 
                   subset = (catage %in% c(2,4)))
test24
# Since p-value = 0.1 > 0.05, we do not reject H0: S2(t) = S4(t) and 
# conclude that there is no significant difference in the number of years in 
# power between Age Group 2 and Age Group 4.

# Age Group 3 (50-59) vs Age Group 4 (60+)
# H0: S3(t) = S4(t); H1: S3(t) > S4(t)
test34 <- survdiff(Surv(years, status) ~ catage, data = leadership_age, 
                   subset = (catage %in% c(3,4)))
test34
# Since p-value = 0.9 > 0.05, we do not reject H0: S3(t) = S4(t) and
# conclude that there is no significant difference in the number of years in
# power between Age Group 3 and Age Group 4.


# Hypothesis: Population (pop)

summary(leadership$pop)
leadership_pop <- leadership
# Define the Population Groups (Selected based on quartiles)
attach(leadership_pop)
catpop <- rep(1, length(pop))
catpop[pop<2.4] <- catpop[pop<2.4]+0
catpop[pop>=2.4&pop<6.7] <- catpop[pop>=2.4&pop<6.7]+1
catpop[pop>=6.7&pop<24] <- catpop[pop>=6.7&pop<24]+2
catpop[pop>=24] <- catpop[pop>=24]+3
detach(leadership_pop)
# Add the population group column to the dataset
leadership_pop <- cbind(leadership_pop, catpop)
head(leadership_pop)

# catpop: 1=<2.4; 2=2.4-6.7; 3=6.7-24; 4=24+
# H0: S1(t) = S2(t) = S3(t) = S4(t)
# H1: At least one Si(t) is different

# Fit the Kaplan-Meier survival model by population group
labels = c("1=<40", "2=40-49", "3=50-59", "4=60+")
fit_pop <- survfit(Surv(years, status) ~ catpop, data = leadership_pop, conf.type='log-log')
summary(fit_pop)
ggsurvplot(fit_pop,
           data=leadership_pop,
           legend.title = "Population Group",
           legend.labs = labels,
           title = "KM Survival Estimate Stratified by Population Group",
           xlab = "Years in Power",
           ylab = "Probability of Remaining in Power",
           pval=TRUE)

# Perform Log-Rank Test
logrank_pop <- survdiff(Surv(years, status) ~ catpop, data = leadership_pop)
logrank_pop

# Since the p-value = 5e-06 < 0.05, we reject H0: S1(t) = S2(t) = S3(t) = S4(t)
# and conclude that there is a significant difference in the survival functions 
# (years in power) across at least one of the population group.


# Hypothesis: Land Area (land)

summary(leadership$land)
leadership_land <- leadership
# Define the Land Area Groups (Selected based on quartiles)
attach(leadership_land)
catland <- rep(1, length(land))
catland[land<49] <- catland[land<49]+0
catland[land>=49&land<236] <- catland[land>=49&land<236]+1
catland[land>=236&land<801] <- catland[land>=236&land<801]+2
catland[land>=801] <- catland[land>=801]+3
detach(leadership_land)
# Add the land area group column to the dataset
leadership_land <- cbind(leadership_land, catland)
head(leadership_land)

# catland: 1=<49; 2=49-236; 3=236-801; 4=801+
# H0: S1(t) = S2(t) = S3(t) = S4(t)
# H1: At least one Si(t) is different
# Fit the Kaplan-Meier survival model by land area group
labels = c("1=<49", "2=49-236", "3=236-801", "4=801+")
fit_land <- survfit(Surv(years, status) ~ catland, data = leadership_land, conf.type='log-log')
summary(fit_land)
ggsurvplot(fit_land,
           data=leadership_land,
           legend.title = "Land Area Group",
           legend.labs = labels,
           title = "KM Survival Estimate Stratified by Land Area Group",
           xlab = "Years in Power",
           ylab = "Probability of Remaining in Power",
           pval=TRUE)
# Perform Log-Rank Test
logrank_land <- survdiff(Surv(years, status) ~ catland, data = leadership_land)
logrank_land

# Since the p-value = 0.08 > 0.05, we do not reject H0: S1(t) = S2(t) = S3(t) = S4(t)
# and conclude that there is no significant difference in the survival functions 
# (years in power) across the land area group.


# Hypothesis: Literacy Rate (literacy)

summary(leadership$literacy)
leadership_literacy <- leadership
# Define the Literacy Rate Groups (Selected based on quartiles)
attach(leadership_literacy)
catlit <- rep(1, length(literacy))
catlit[literacy<35] <- catlit[literacy<35]+0
catlit[literacy>=35&literacy<65] <- catlit[literacy>=35&literacy<65]+1
catlit[literacy>=65&literacy<85] <- catlit[literacy>=65&literacy<85]+2
catlit[literacy>=85] <- catlit[literacy>=85]+3
detach(leadership_literacy)
# Add the literacy rate group column to the dataset
leadership_literacy <- cbind(leadership_literacy, catlit)
head(leadership_literacy)

# catlit: 1<35; 2=35-65; 3=65-85; 4=85+
# H0: S1(t) = S2(t) = S3(t) = S4(t)
# H1: At least one Si(t) is different
# Fit the Kaplan-Meier survival model by literacy rate group
labels = c("1<35", "2=35-65", "3=65-85", "4=85+")
fit_lit <- survfit(Surv(years, status) ~ catlit, data = leadership_literacy, conf.type='log-log')
summary(fit_lit)
ggsurvplot(fit_lit,
           data=leadership_literacy,
           legend.title = "Literacy Rate Group",
           legend.labs = labels,
           title = "KM Survival Estimate Stratified by Literacy Rate Group",
           xlab = "Years in Power",
           ylab = "Probability of Remaining in Power",
           pval=TRUE)

# Perform Log-Rank Test
logrank_lit <- survdiff(Surv(years, status) ~ catlit, data = leadership_literacy)
logrank_lit

# Since the p-value = 0.1 > 0.05, we do not reject H0: S1(t) = S2(t) = S3(t) = S4(t)
# and conclude that there is no significant difference in the survival functions
# (years in power) across the literacy rate group.


# Hypothesis: Log Income per Capita (loginc)

summary(leadership$loginc)
leadership_loginc <- leadership
# Define the Log Income per Capita Groups (Selected based on quartiles)
attach(leadership_loginc)
catinc <- rep(1, length(loginc))
catinc[loginc<5.136] <- catinc[loginc<5.136]+0
catinc[loginc>=5.136&loginc<5.858] <- catinc[loginc>=5.136&loginc<5.858]+1
catinc[loginc>=5.858&loginc<6.579] <- catinc[loginc>=5.858&loginc<6.579]+2
catinc[loginc>=6.579] <- catinc[loginc>=6.579]+3
detach(leadership_loginc)
# Add the log income per capita group column to the dataset
leadership_loginc <- cbind(leadership_loginc, catinc)
head(leadership_loginc)

# catinc: 1=<5.136; 2=5.136-5.858; 3=5.858-6.579; 4=6.579+
# H0: S1(t) = S2(t) = S3(t) = S4(t)
# H1: At least one Si(t) is different
# Fit the Kaplan-Meier survival model by log income per capita group
labels = c("1=<5.136", "2=5.136-5.858", "3=5.858-6.579", "4=6.579+")
fit_inc <- survfit(Surv(years, status) ~ catinc, data = leadership_loginc, conf.type='log-log')
summary(fit_inc)
ggsurvplot(fit_inc,
           data=leadership_loginc,
           legend.title = "Log Income per Capita Group",
           legend.labs = labels,
           title = "KM Survival Estimate Stratified by Log Income per Capita Group",
           xlab = "Years in Power",
           ylab = "Probability of Remaining in Power",
           pval=TRUE)

# Perform Log-Rank Test
logrank_inc <- survdiff(Surv(years, status) ~ catinc, data = leadership_loginc)
logrank_inc

# Since the p-value = 0.02 < 0.05, we reject H0: S1(t) = S2(t) = S3(t) = S4(t)
# and conclude that there is a significant difference in the survival functions
# (years in power) across at least one of the log income per capita group.

# H0: S1(t) = S2(t) = S3(t)
# H1: At least one Si(t) is different
test123_inc <- survdiff(Surv(years, status) ~ catinc, data = leadership_loginc, 
                   subset = catinc!=4)
test123_inc

# Since p-value = 0.06 > 0.05, we do not reject H0: S1(t) = S2(t) = S3(t) and
# conclude that there is no significant difference in the number of years in
# power among Log Income per Capita Group 1, Group 2 and Group 3.

# Pairwise comparisons using Log-Rank Test

# Log Income per Capita Group 1 (<5.136) vs Group 4 (6.579+)
# H0: S1(t) = S4(t); H1: S1(t) > S4(t)
test14_inc <- survdiff(Surv(years, status) ~ catinc, data = leadership_loginc, 
                   subset = (catinc %in% c(1,4)))
test14_inc
# Since p-value = 0.9 > 0.05, we do not reject H0: S1(t) = S4(t) and conclude
# that there is no significant difference in the number of years in power
# between Log Income per Capita Group 1 and Group 4.

# Log Income per Capita Group 2 (5.136-5.858) vs Group 4 (6.579+)
test24_inc <- survdiff(Surv(years, status) ~ catinc, data = leadership_loginc, 
                       subset = (catinc %in% c(2,4)))
test24_inc
# Compute the one-sided test statistic C based on group 4
# O-E < 0
c24_inc <- -sqrt(test24_inc$chisq)
c24_inc
# Critical value
Z_alpha <- qnorm(0.05, 0, 1)
Z_alpha

# Since c24_inc = -2.20 < -1.64, we reject H0: S2(t) = S4(t) in favour of
# H1: S2(t) < S4(t) and conclude that Log Income per Capita Group 2 has a
# significantly lower number of years in power than Group 4.

# Log Income per Capita Group 3 (5.858-6.579) vs Group 4 (6.579+)
test34_inc <- survdiff(Surv(years, status) ~ catinc, data = leadership_loginc, 
                       subset = (catinc %in% c(3,4)))
test34_inc
# Compute the one-sided test statistic C based on group 4
# O-E < 0
c34_inc <- -sqrt(test34_inc$chisq)
c34_inc
# Critical value
Z_alpha <- qnorm(0.05, 0, 1)
Z_alpha

# Since c34_inc = -2.49 < -1.64, we reject H0: S3(t) = S4(t) in favour of
# H1: S3(t) < S4(t) and conclude that Log Income per Capita Group 3 has a
# significantly lower number of years in power than Group 4.


# Hypothesis: GNP Growth (growth)

summary(leadership$growth)
leadership_growth <- leadership

# Define the GNP Growth Groups (Selected based on quartiles)
attach(leadership_growth)
catgrowth <- rep(1, length(growth))
catgrowth[growth<0.5] <- catgrowth[growth<0.5]+0
catgrowth[growth>=0.5&growth<1.7] <- catgrowth[growth>=0.5&growth<1.7]+1
catgrowth[growth>=1.7&growth<3.4] <- catgrowth[growth>=1.7&growth<3.4]+2
catgrowth[growth>=3.4] <- catgrowth[growth>=3.4]+3
detach(leadership_growth)
# Add the log income per capita group column to the dataset
leadership_growth <- cbind(leadership_growth, catgrowth)
head(leadership_growth)

# catgrowth: 1=<0.5; 2=0.5-1.7; 3=1.7-3.4; 4=3.4+
# H0: S1(t) = S2(t) = S3(t) = S4(t)
# H1: At least one Si(t) is different

# Fit the Kaplan-Meier survival model by GNP growth group
labels = c("1=<0.5", "2=0.5-1.7", "3=1.7-3.4", "4=3.4+")
fit_growth <- survfit(Surv(years, status) ~ catgrowth, data = leadership_growth, conf.type='log-log')
summary(fit_growth)
ggsurvplot(fit_growth,
           data=leadership_growth,
           legend.title = "GNP Growth Group",
           legend.labs = labels,
           title = "KM Survival Estimate Stratified by GNP Growth Group",
           xlab = "Years in Power",
           ylab = "Probability of Remaining in Power",
           pval=TRUE)

# Perform Log-Rank Test
logrank_growth <- survdiff(Surv(years, status) ~ catgrowth, data = leadership_growth)
logrank_growth

# Since the p-value = 0.2 > 0.05, we do not reject H0: S1(t) = S2(t) = S3(t) = S4(t)
# and conclude that there is no significant difference in the survival functions
# (years in power) across the GNP growth group.


# 4. Parametric Survival Models -----------------------------------------------

# Impute 0 values in 'years' with 0.5
leadership$years_imputed <- ifelse(leadership$years==0, 0.5, leadership$years)
leadership

# ----- Parametric tests -----
# 1. Fit parametric models and compute MLE of parameters
# Exponential
Ereg<-survreg(Surv(years_imputed,status)~1, dist="exponential", data=leadership)
summary(Ereg)
exp(-Ereg$coef) #lambda^
# Weibull
Wreg<-survreg(Surv(years_imputed,status)~1, dist="weibull", data=leadership)
summary(Wreg)
exp(-Wreg$coef) #lambda^
1/Wreg$scale #gamma^
# Lognormal
LNreg<-survreg(Surv(years_imputed,status)~1, dist="lognormal", data=leadership)
summary(LNreg)
LNreg$coef #mu^
LNreg$scale^2 #(sigma^2)^
# Log-coefficients# Log-logistic
LLreg<-survreg(Surv(years_imputed,status)~1, dist="loglogistic", data=leadership)
summary(LLreg)
exp(-LLreg$coef/LLreg$scale) #alpha^
1/LLreg$scale #gamma^

# Plot KME with estimated S(t) of fitted models
km.s <- survfit(Surv(years_imputed,status)~1, data=leadership)
plot(0, 0, xlim=c(0, 27), ylim=c(0, 1), xlab="Time(years)", ylab="Survival probability", pch=" ") #create blank figure
lines(km.s, conf.int=FALSE, lty=1, lwd=1.5)

x <- seq(0, 27, by=0.5)
eLambda <- exp(-Ereg$coef)
sExp <- exp(-eLambda*x) #estimated S(t) of Exp
lines(x, sExp, lty=2, col="red", lwd=1.5)

wLambda <- exp(-Wreg$coef)
wGamma <- 1/Wreg$scale
sWei <- exp(-(wLambda*x)^wGamma) #estimated S(t) of Weibull
lines(x, sWei, lty=3, col="blue", lwd=1.5)

mu <- LNreg$coef
sigma <- LNreg$scale
sLN <- 1-pnorm((log(x)-mu)/sigma) #estimated S(t) of LN
lines(x, sLN, lty=4, col="green", lwd=1.5)

alpha <- exp(-(LLreg$coef)/LLreg$scale)
gamma <- 1/LLreg$scale
sLL <- 1/(1+alpha*(x^gamma))
lines(x, sLL, lty=5, col="purple", lwd=1.5)

legend("topright", c("KM Estimate", "Exponential", "Weibull", "Lognormal", "Log-logistic"), lty=c(1:5), lwd=rep(1.5, 5), col=c("black", "red", "blue", "green", "purple"), cex=0.8)

# 2. Model selection
# a) Goodness of fit check: Hazard plots of fitted models
par(mfrow=c(2, 2), oma=c(0, 0, 3, 0)) #figure layout
st <- summary(km.s)$surv
tx <- summary(km.s)$time
# Exponential
plot(tx, -log(st), xlab="Time t", ylab="-Log S(t)", pch=1, main="Exponential")
lines(tx, -log(st), lty=1, col="red")
# Weibull
plot(log(tx), log(-log(st)), xlab="Log(t)", ylab="Log(-log S(t))", pch=1, main="Weibull")
lines(log(tx), log(-log(st)), lty=1, col="blue")
# Lognormal
plot(log(tx), qnorm(1-st), xlab="Log(t)", ylab="Standard z-value", pch=1, main="Lognormal")
lines(log(tx), qnorm(1-st), lty=1, col="green")
# Log-logistic
plot(log(tx), log(1/st-1), xlab="Log(t)", ylab="Log(1/S(t)-1)", pch=1, main="Log-logistic")
lines(log(tx), log(1/st-1), lty=1, col="purple")
mtext("Hazard Plots", outer=TRUE, cex=1.5, font=2)
par(mfrow=c(1, 1)) #return layout to normal

# b) Cox-Snell residual plots
csplot <- function(S.t) {
  cs.r <- -log(S.t) #CS residuals r
  #KME of CS residuals
  km.r <- survfit(Surv(cs.r, status)~1, conf.type="plain", data=leadership)
  summary(km.r)
  S.r <- summary(km.r)$surv #KME of S(r)
  res <- summary(km.r)$time
  
  #Plot of -log(S_R(r)) vs. r and reference y=x line
  plot(res, -log(S.r), xlab="Cox-Snell residuals r", ylab="-Log(KM S(r))", pch=1, type="b", xlim=c(0, max(res)), ylim=c(0, max(-log(S.r))))
  lines(c(0, max(res)), c(0, max(res)), lty=2, col="red")
}
# Exponential model
se.t <- exp(-eLambda*leadership$years) #Estimated S(t)
csplot(se.t)
# Weibull model
sw.t <- exp(-(wLambda*leadership$years)^wGamma)
csplot(sw.t)
# Log-normal model
sLN.t <- 1-pnorm((log(leadership$years)-mu)/sigma)
csplot(sLN.t)
# Log-logistic model
sLL.t <- 1/(1+alpha*(leadership$years^gamma))
csplot(sLL.t)

# c) Create a table of AIC and BIC
BIc<-BIC(Ereg, Wreg, LNreg,LLreg)[, 2]
cbind(AIC(Ereg, Wreg, LNreg,LLreg),BIc)

# 3. Hypothesis tests
# Compare distribution of two samples
# Manner of entry
km.e <- survfit(Surv(years_imputed,status)~factor(manner), data=leadership)
summary(km.e)
ggsurvplot(km.e, data=leadership, pval=TRUE)
survdiff(Surv(years_imputed,status)~factor(manner), data=leadership)

LLfit0 <- survreg(Surv(years_imputed,status)~1, dist="loglogistic", data=leadership)
summary(LLfit0)
LLfit1 <- survreg(Surv(years_imputed[manner==0],cens[manner==0])~1, dist="loglogistic", data=leadership)
summary(LLfit1)
LLfit2 <- survreg(Surv(years_imputed[manner==1],cens[manner==1])~1, dist="loglogistic", data=leadership)
summary(LLfit2)
# Likelihood ratio test
LLfit0$loglik
LLfit1$loglik
LLfit2$loglik
X.L <- 2*(LLfit1$loglik[1]+LLfit2$loglik[1]-LLfit0$loglik[1])
X.L
1-pchisq(X.L, 2)
# Plot hazard functions
t <- seq(0, 27, by=0.2)
alpha1 <- exp(-(LLfit1$coef)/LLfit1$scale)
gamma1 <- 1/LLfit1$scale
h1 <- (alpha1*gamma1*t^(gamma1-1))/(1+alpha1*t^gamma1)
alpha2 <- exp(-(LLfit2$coef)/LLfit2$scale)
gamma2 <- 1/LLfit2$scale
h2 <- (alpha2*gamma2*t^(gamma2-1))/(1+alpha2*t^gamma2)
plot(0, 0, type="n", xlab="Time", ylab="Hazard rate", 
     xlim=range(t), ylim=range(c(h1, h2)), pch=" ")
lines(t, h1, col="red", lwd=1.5)
lines(t, h2, col="blue", lwd=1.5)
legend("topright", c("Constitutional", "Non-constitutional"),
       lty=rep(1, 2), lwd=rep(1.5, 2),
       col=c("red", "blue"), cex=0.8)
title("Log-logistic Hazard Functions by Manner of Entry")


# 5. Regression Models --------------------------------------------------------
# a. Semiparametric: Cox Proportional Hazards Model----------------------------

# Create the Survival Object
surv_obj <- Surv(leadership$years, leadership$status)
surv_obj

## We test H1, H2, and H3 (economic/social factors)
cox_model <- coxph(
  Surv(years, status) ~ manner + military + age + loginc + growth + conflict + factor(region), 
  data = leadership
)

# Display a Tidy Model Summary Table
summary(cox_model)
cox_summary <- tidy(cox_model, exponentiate = TRUE)
print(kable(cox_summary, digits = 3, 
            caption = "Table 1: Multivariate Cox Proportional Hazards Model Results"))

# Check Proportional Hazards Assumption
ph_check <- cox.zph(cox_model)
print(ph_check)

# Plot the scaled Schoenfeld residuals
ggcoxzph(ph_check, ggtheme = theme_minimal())

# Plot the adjusted curves for 'manner'
ggadjustedcurves(
  cox_model,
  variable = "manner",            # The variable you want to plot
  data = leadership,
  palette = c("#0072B2", "#D55E00"), # Set custom colors
  ggtheme = theme_minimal(),
  title = "Adjusted Survival Curves by Manner of Entry",
  legend.title = "Manner of Entry"
) +
  labs(
    y = "Predicted Survival Probability",
    x = "Years in Power"
  )

# b. Parametric: Accelerated Failure Time (AFT) Models ------------------------
# Create Data for Plotting
km_fit <- survfit(Surv(years, status) ~ 1, data = leadership)

plot_data <- data.frame(
  time = km_fit$time,
  surv = km_fit$surv
) %>%
  filter(surv > 0 & surv < 1 & time > 0) %>% # Filter out 0s for log
  mutate(
    log_time = log(time),
    log_log_surv = log(-log(surv))
  )

# Create the Log-Log Plot
ggplot(plot_data, aes(x = log_time, y = log_log_surv)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  labs(
    title = "Graphical Check for AFT Distribution",
    subtitle = "log(-log(S(t))) vs. log(t)",
    x = "log(Time)",
    y = "log(-log(Survival))"
  ) +
  theme_minimal()

# Fit AFT Models
data_clean <- leadership %>%
  mutate(
    # Add a small constant (e.g., 0.1) to all 0-year tenures
    years_adj = ifelse(years == 0, 0.1, years), 
  ) %>%
  na.omit()

aft_exp <- survreg(
  Surv(years_adj, status) ~ manner + military + age + loginc + growth + conflict + region, 
  data = data_clean, dist = "exponential"
)

aft_weibull <- survreg(
  Surv(years_adj, status) ~ manner + military + age + loginc + growth + conflict + region, 
  data = data_clean, dist = "weibull"
)

aft_loglogistic <- survreg(
  Surv(years_adj, status) ~ manner + military + age + loginc + growth + conflict + region, 
  data = data_clean, dist = "loglogistic"
)

# Compare Models with AIC
aic_table <- data.frame(
  Model = c("Exponential", "Weibull", "Log-Logistic"),
  AIC = c(AIC(aft_exp), AIC(aft_weibull), AIC(aft_loglogistic))
)
print(kable(aic_table, digits = 2, caption = "Table 2: AFT Model Comparison"))

# Summarize the Best Model (Weibull)
summary(aft_weibull)


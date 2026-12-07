# Group 6, Report 2: Is internet use associated with loneliness? (ESS 11, Switzerland)
# ess = all respondents with recodes | analysis = the one sample | m1-m4 = the four models

library(tidyverse)

# ("Some of the time"), every column in ess11 is read as text
ess <- read_csv("ESS11_CHData.csv", col_types = cols(.default = col_character()))


##### ------- 1: recodes (new variables, originals untouched) ------- #####
# answers that are not real answers (Refusal, Don't know, Not applicable) become NA

lonely_levels <- c("None or almost none of the time", "Some of the time",
                   "Most of the time", "All or almost all of the time")
main_groups   <- c("Paid work", "Retired", "Education")

ess <- ess %>%
  mutate(lonely    = as.integer(factor(fltlnl, levels = lonely_levels)),  # DV: 1 = none ... 4 = all
         net_min   = suppressWarnings(as.numeric(netustm)),               # IV: minutes online per day
         net_hours = net_min / 60,                                        # IV in hours, for the models
         age       = suppressWarnings(as.numeric(agea)),                  # control: age in years
         activity  = ifelse(mnactic %in% main_groups, mnactic, "Other"),  # categorical: 4 groups
         activity  = ifelse(mnactic == "Don't know", NA, activity),
         activity  = factor(activity, levels = c(main_groups, "Other")))  # paid work first = baseline

table(ess$fltlnl, ess$lonely, useNA = "ifany")      # check: every answer maps to one number
table(ess$mnactic, ess$activity, useNA = "ifany")   # check: every answer lands in one group


##### ------- 2: one analysis sample ------- #####
# respondents with a valid answer on all four variables. every model uses it

analysis <- ess %>%
  select(idno, lonely, net_hours, age, activity) %>%
  drop_na()

nrow(analysis)                                                   # N of every model
sum(!is.na(ess$lonely) & !is.na(ess$net_min)) - nrow(analysis)   # respondents lost against Report 1


##### ------- 3: four models ------- #####

# 3.1 Model 1: lonely on internet use alone
m1 <- lm(lonely ~ net_hours, data = analysis)
summary(m1)                                # residual standard error = conditional SD
confint(m1)                                # 95% confidence interval of the slope
cor(analysis$net_hours, analysis$lonely)   # r
# Report 1 for comparison: the same IV split at its mean, Welch t-test on the Report 1 sample
t.test(lonely ~ net_min > mean(net_min, na.rm = TRUE), data = ess)

# 3.2 Model 2: + age
m2 <- lm(lonely ~ net_hours + age, data = analysis)
summary(m2)
cor(analysis$net_hours, analysis$age)      # how strongly the two predictors are related

# 3.3 Model 3: + activity (one dummy per group except the baseline, paid work)
m3 <- lm(lonely ~ net_hours + age + activity, data = analysis)
summary(m3)

# 3.4 Model 4: + interaction of internet use with age
# * expectation: the slope of hours is steeper for younger than for older people,
# because heavy use at a young age may replace meeting friends in person
m4 <- lm(lonely ~ net_hours + age + activity + net_hours:age, data = analysis)
summary(m4)
# slope of net_hours at age 30, 47 and 65 (one SD below the mean age, the mean, one SD above)
coef(m4)["net_hours"] + coef(m4)["net_hours:age"] * c(30, 47, 65)


##### ------- 4: model comparison (Ole) ------- #####


##### ------- 5: adjusted means and standardised coefficients, from Model 3 (Ole) ------- #####


##### ------- 6: plots (Marlo) ------- #####

# Both figures use the same complete-case sample as the four models. Jitter
# separates overlapping answers visually; the fitted lines use unjittered data.
dir.create("figures", showWarnings = FALSE)
ink <- "#1a1a1a"
red <- "#ce332b"
plot_theme <- theme_classic(base_size = 10) +
  theme(text = element_text(colour = ink),
        axis.title = element_text(size = 9),
        axis.text = element_text(size = 8, colour = ink),
        axis.line = element_line(linewidth = 0.3),
        axis.ticks = element_line(linewidth = 0.3),
        legend.position = "bottom", legend.title = element_blank())

set.seed(6)
p1 <- ggplot(analysis, aes(net_hours, lonely)) +
  geom_jitter(width = 0.06, height = 0.08, size = 0.7, alpha = 0.17,
              colour = ink) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              colour = red, linewidth = 0.7) +
  scale_y_continuous(breaks = 1:4, limits = c(0.85, 4.15)) +
  labs(x = "Internet use on a typical day (hours)",
       y = "Loneliness in the past week (1–4)") + plot_theme

# Model 4 predictions hold activity at its baseline, paid work. The three
# ages match those used in section 3.4, and all lines use the observed x range.
age_values <- c(30, 47, 65)
prediction_data <- expand.grid(net_hours = seq(min(analysis$net_hours),
                                                 max(analysis$net_hours), length.out = 100),
                               age = age_values, activity = levels(analysis$activity)[1])
prediction_data$activity <- factor(prediction_data$activity, levels = levels(analysis$activity))
prediction_data$fit <- predict(m4, newdata = prediction_data)
prediction_data$age_label <- factor(prediction_data$age, levels = age_values,
                                    labels = paste("Age", age_values))
set.seed(6)
p4 <- ggplot(analysis, aes(net_hours, lonely)) +
  geom_jitter(width = 0.06, height = 0.08, size = 0.7, alpha = 0.12,
              colour = ink) +
  geom_line(data = prediction_data, aes(y = fit, colour = age_label, linetype = age_label),
            linewidth = 0.7) +
  scale_colour_manual(values = c(red, ink, "#777777")) +
  scale_linetype_manual(values = c("solid", "dashed", "dotted")) +
  scale_y_continuous(breaks = 1:4) +
  labs(x = "Internet use on a typical day (hours)",
       y = "Loneliness in the past week (1–4)") + plot_theme

# Base R's SVG device keeps the figures vector-based without an extra package.
ggsave("figures/model1.svg", p1, device = grDevices::svg, width = 6.3, height = 2.5)
ggsave("figures/model4.svg", p4, device = grDevices::svg, width = 6.3, height = 2.8)

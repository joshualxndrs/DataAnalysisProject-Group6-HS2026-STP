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

models <- list(m1 = m1, m2 = m2, m3 = m3, m4 = m4)

# 4.1 upper panel with coefficient (standard error)
coef_panel <- lapply(models, function(m) as_tibble(coef(summary(m)), rownames = "term")) %>%
  bind_rows(.id = "model") %>%
  mutate(cell = sprintf("%.4f (%.4f)", Estimate, `Std. Error`)) %>%
  select(model, term, cell) %>%
  pivot_wider(names_from = model, values_from = cell)
print(as.data.frame(coef_panel))
#                term              m1               m2               m3               m4
# 1       (Intercept) 1.2877 (0.0278)  1.4272 (0.0655)  1.3129 (0.0785)  1.2721 (0.1055)
# 2         net_hours 0.0062 (0.0054)  0.0012 (0.0058)  0.0037 (0.0058)  0.0137 (0.0183)
# 3               age            <NA> -0.0025 (0.0011) -0.0015 (0.0015) -0.0006 (0.0022)
# 4   activityRetired            <NA>             <NA>  0.0542 (0.0642)  0.0380 (0.0700)
# 5 activityEducation            <NA>             <NA>  0.2300 (0.0799)  0.2248 (0.0804)
# 6     activityOther            <NA>             <NA>  0.3032 (0.0590)  0.3007 (0.0592)
# 7     net_hours:age            <NA>             <NA>             <NA> -0.0002 (0.0004)

# 4.2 F test of each model against the one before it
m0      <- lm(lonely ~ 1, data = analysis)
f_tests <- list(anova(m0, m1), anova(m1, m2), anova(m2, m3), anova(m3, m4))
f_tests
# [[1]]
# Analysis of Variance Table
#
# Model 1: lonely ~ 1
# Model 2: lonely ~ net_hours
#   Res.Df    RSS Df Sum of Sq      F Pr(>F)
# 1   1203 458.58
# 2   1202 458.07  1   0.50563 1.3268 0.2496
#
# [[2]]
# Analysis of Variance Table
#
# Model 1: lonely ~ net_hours
# Model 2: lonely ~ net_hours + age
#   Res.Df    RSS Df Sum of Sq      F  Pr(>F)
# 1   1202 458.07
# 2   1201 455.97  1    2.1005 5.5325 0.01883 *
# ---
# Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
#
# [[3]]
# Analysis of Variance Table
#
# Model 1: lonely ~ net_hours + age
# Model 2: lonely ~ net_hours + age + activity
#   Res.Df    RSS Df Sum of Sq      F    Pr(>F)
# 1   1201 455.97
# 2   1198 443.92  3    12.051 10.841 4.982e-07 ***
# ---
# Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
#
# [[4]]
# Analysis of Variance Table
#
# Model 1: lonely ~ net_hours + age + activity
# Model 2: lonely ~ net_hours + age + activity + net_hours:age
#   Res.Df    RSS Df Sum of Sq     F Pr(>F)
# 1   1198 443.92
# 2   1197 443.80  1   0.12419 0.335 0.5629

# 4.3 lower panel with fit and F test
fit_panel <- mapply(function(m, f) c(N      = nobs(m),
                                     R2     = summary(m)$r.squared,
                                     adj_R2 = summary(m)$adj.r.squared,
                                     AIC    = AIC(m),
                                     BIC    = BIC(m),
                                     F      = f$F[2],
                                     df1    = f$Df[2],
                                     df2    = f$Res.Df[2],
                                     P      = f$`Pr(>F)`[2]),
                    models, f_tests)
round(fit_panel, 4)
#               m1        m2        m3        m4
# N      1204.0000 1204.0000 1204.0000 1204.0000
# R2        0.0011    0.0057    0.0320    0.0322
# adj_R2    0.0003    0.0040    0.0279    0.0274
# AIC    2259.2857 2255.7522 2229.5032 2231.1663
# BIC    2274.5660 2276.1258 2265.1570 2271.9135
# F         1.3268    5.5325   10.8406    0.3350
# df1       1.0000    1.0000    3.0000    1.0000
# df2    1202.0000 1201.0000 1198.0000 1197.0000
# P         0.2496    0.0188    0.0000    0.5629


##### ------- 5: adjusted means and standardised coefficients, from Model 3 (Ole) ------- #####

# 5.1 raw and adjusted mean of lonely for each activity group
group_means <- analysis %>%
  group_by(activity) %>%
  summarise(n = n(), mean_hours = mean(net_hours), mean_age = mean(age), raw_mean = mean(lonely)) %>%
  mutate(adjusted_mean = predict(m3, newdata = tibble(net_hours = mean(analysis$net_hours),
                                                      age       = mean(analysis$age),
                                                      activity  = activity)))
print(as.data.frame(group_means), digits = 4)
#    activity   n mean_hours mean_age raw_mean adjusted_mean
# 1 Paid work 773      4.499    43.36    1.264         1.256
# 2   Retired 228      1.548    72.56    1.263         1.310
# 3 Education  79      5.270    20.23    1.532         1.486
# 4     Other 124      3.920    43.67    1.565         1.559
colMeans(analysis[c("net_hours", "age")])
# net_hours       age
#  3.931049 47.403654

# 5.2 standardised coefficients of net_hours and age
coef(m3)[c("net_hours", "age")] * c(sd(analysis$net_hours), sd(analysis$age)) / sd(analysis$lonely)
#   net_hours         age
#  0.01949705 -0.04349090
sapply(analysis[c("net_hours", "age", "lonely")], sd)
#  net_hours        age     lonely
#  3.2812207 17.7876507  0.6174102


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

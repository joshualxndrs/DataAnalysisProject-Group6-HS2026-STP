# Group 6, Report 2: Is internet use associated with loneliness? (ESS 11, Switzerland)
#
# How to read this script: it runs from top to bottom, one section per part of the report.
#   ess      = all respondents, with our recoded variables added
#   analysis = the one sample every model uses
#   m1 to m4 = the four models
# A line that only names an object (e.g. nrow(analysis)) prints it. %>% means "and then".

library(tidyverse)

# Read every column as text, so the answers keep their ESS labels (e.g. "Some of the time").
ess <- read_csv("ESS11_CHData.csv", col_types = cols(.default = col_character()))


##### ------- 1: recodes (new variables, originals untouched) ------- #####
# answers that are not real answers (Refusal, Don't know, Not applicable) become NA (missing)

lonely_levels <- c("None or almost none of the time", "Some of the time",
                   "Most of the time", "All or almost all of the time")
main_groups   <- c("Paid work", "Retired", "Education")
other_groups  <- c("Community or military service", "Housework, looking after children, others",
                   "Other", "Permanently sick or disabled", "Unemployed, looking for job",
                   "Unemployed, not looking for job")

# as.numeric() turns text into a number and anything else into NA; suppressWarnings() hides its note
ess <- ess %>%
  mutate(lonely    = match(fltlnl, lonely_levels),            # DV: 1 = none ... 4 = all of the time
         net_min   = suppressWarnings(as.numeric(netustm)),   # IV: minutes online per day
         net_hours = net_min / 60,                            # IV in hours, for the models
         age       = suppressWarnings(as.numeric(agea)),      # control: age in years
         # categorical: three main groups, the six small groups together as "Other", the rest NA
         activity  = case_when(mnactic %in% main_groups  ~ mnactic,
                               mnactic %in% other_groups ~ "Other"),
         activity  = factor(activity, levels = c(main_groups, "Other")))  # first level = baseline

table(ess$fltlnl, ess$lonely, useNA = "ifany")      # check: every answer maps to one number
table(ess$mnactic, ess$activity, useNA = "ifany")   # check: every answer lands in one group


##### ------- 2: one analysis sample ------- #####
# respondents with a valid answer on all four variables. every model uses this sample

analysis <- ess %>%
  select(idno, lonely, net_hours, age, activity) %>%
  drop_na()                                          # drop every row that has an NA

n_report1 <- sum(!is.na(ess$lonely) & !is.na(ess$net_min))   # respondents in the Report 1 t-test
nrow(analysis)                                       # N of every model
n_report1
n_report1 - nrow(analysis)                           # respondents lost against Report 1


##### ------- 3: four models ------- #####
# lm(y ~ x1 + x2) fits a regression; summary() shows coefficients, standard errors, tests and R2;
# coef(m)["name"] picks one coefficient

# 3.1 Model 1: lonely on internet use alone
m1 <- lm(lonely ~ net_hours, data = analysis)
summary(m1)                                # "Residual standard error" is the conditional SD
confint(m1)                                # 95% confidence interval of the slope
cor(analysis$net_hours, analysis$lonely)   # r
# Report 1 for comparison: the same IV split at its mean, Welch t-test on the Report 1 sample
above_mean <- ess$net_min > mean(ess$net_min, na.rm = TRUE)
t.test(ess$lonely ~ above_mean)

# 3.2 Model 2: + age
m2 <- lm(lonely ~ net_hours + age, data = analysis)
summary(m2)
cor(analysis$net_hours, analysis$age)      # how strongly the two predictors are related
slope_change <- coef(m2)["net_hours"] - coef(m1)["net_hours"]
slope_change                               # change of the internet-use slope from Model 1 to 2
slope_change / coef(m1)["net_hours"]       # the same as a share of the Model 1 slope

# 3.3 Model 3: + activity (R makes one dummy per group except the baseline, paid work)
m3 <- lm(lonely ~ net_hours + age + activity, data = analysis)
summary(m3)

# 3.4 Model 4: + interaction of internet use with age (net_hours:age)
# expectation: the slope of hours is steeper for younger than for older people,
# because heavy use at a young age may replace meeting friends in person
m4 <- lm(lonely ~ net_hours + age + activity + net_hours:age, data = analysis)
summary(m4)
# slope of hours at a given age = coefficient of hours + interaction x age.
# ages 30, 47 and 65 = one SD below the mean age, the mean, one SD above
ages <- c(30, 47, 65)
slopes_by_age <- coef(m4)["net_hours"] + coef(m4)["net_hours:age"] * ages
slopes_by_age
# is zero an observed value? the two main coefficients of Model 4 refer to age 0 and to 0 hours
range(analysis$age)
range(analysis$net_hours)


##### ------- 4: model comparison (Ole) ------- #####
# one table: a column per model, a row per coefficient, then the rows on fit

# 4.1 F test of each model against the one before it (Model 1 against a model with no predictor)
m0 <- lm(lonely ~ 1, data = analysis)
f1 <- anova(m0, m1); f2 <- anova(m1, m2); f3 <- anova(m2, m3); f4 <- anova(m3, m4)
f1; f2; f3; f4

# 4.2 the column of one model: "coefficient (standard error)" for each term, then fit and F test
terms <- names(coef(m4))                       # Model 4 has every term
model_column <- function(m, f) {               # m = a model, f = its F test from 4.1
  est   <- coef(summary(m))                    # one row per term: estimate, standard error, t, p
  cells <- setNames(rep("", length(terms)), terms)   # "" = the term is not in this model
  cells[rownames(est)] <- sprintf("%.4f (%.4f)", est[, "Estimate"], est[, "Std. Error"])
  p <- f$`Pr(>F)`[2]
  c(cells, nobs(m),
    sprintf("%.4f", summary(m)$r.squared), sprintf("%.4f", summary(m)$adj.r.squared),
    sprintf("%.1f", AIC(m)), sprintf("%.1f", BIC(m)),
    sprintf("%.2f (%.0f, %.0f)", f$F[2], f$Df[2], f$Res.Df[2]),     # F (df1, df2)
    ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
}

# 4.3 the four columns side by side, with a label for each row
model_table <- tibble(
  term = c("Intercept", "Internet hours", "Age", "Retired", "Education", "Other", "Hours x age",
           "N", "R2", "Adjusted R2", "AIC", "BIC", "F vs previous", "F test p"),
  m1 = model_column(m1, f1), m2 = model_column(m2, f2),
  m3 = model_column(m3, f3), m4 = model_column(m4, f4))
print(as.data.frame(model_table))
dir.create("figures", showWarnings = FALSE)        # the folder for tables and figures
write_csv(model_table, "figures/model_table.csv")  # Table 4 of the report


##### ------- 5: adjusted means and standardised coefficients, from Model 3 (Ole) ------- #####

# 5.1 raw and adjusted mean of lonely for each activity group.
# adjusted = what Model 3 predicts for the group at the overall mean hours and mean age
colMeans(analysis[c("net_hours", "age")])
group_means <- analysis %>%
  group_by(activity) %>%
  summarise(n = n(), mean_hours = mean(net_hours), mean_age = mean(age),
            youngest = min(age), oldest = max(age), raw_mean = mean(lonely)) %>%
  mutate(adjusted_mean = predict(m3, newdata = tibble(net_hours = mean(analysis$net_hours),
                                                      age       = mean(analysis$age),
                                                      activity  = activity)))
print(as.data.frame(group_means), digits = 4)

# 5.2 standardised coefficient = coefficient x SD of the predictor / SD of lonely
sapply(analysis[c("net_hours", "age", "lonely")], sd)
std_hours <- coef(m3)["net_hours"] * sd(analysis$net_hours) / sd(analysis$lonely)
std_age   <- coef(m3)["age"]       * sd(analysis$age)       / sd(analysis$lonely)
c(std_hours, std_age)

# 5.3 the numbers of the small tables beside the text, written to two files for the report
group_means %>%
  transmute(activity, n, raw_mean = sprintf("%.3f", raw_mean),
            adjusted_mean = sprintf("%.3f", adjusted_mean)) %>%
  write_csv("figures/group_means.csv")                                  # Table 5

fmt <- function(x, digits) sprintf(paste0("%.", digits, "f"), x)        # a number as text
s1 <- coef(summary(m1))["net_hours", ]   # Model 1 slope: estimate, standard error, t, p
s2 <- coef(summary(m2))["net_hours", ]   # the same for Model 2
numbers <- c(
  m1_slope = fmt(s1[1], 5), m1_se = fmt(s1[2], 5), m1_t = fmt(s1[3], 2), m1_p = fmt(s1[4], 3),
  m1_df = df.residual(m1),
  m1_ci_lo = fmt(confint(m1)["net_hours", 1], 5), m1_ci_hi = fmt(confint(m1)["net_hours", 2], 5),
  m1_r  = fmt(cor(analysis$net_hours, analysis$lonely), 3),
  m1_r2 = fmt(summary(m1)$r.squared, 4), m1_sd = fmt(sigma(m1), 3),     # sigma = conditional SD
  m2_slope = fmt(s2[1], 5), m2_se = fmt(s2[2], 5), m2_t = fmt(s2[3], 2), m2_p = fmt(s2[4], 3),
  m2_r2 = fmt(summary(m2)$r.squared, 4), slope_change = fmt(slope_change, 5),
  slope_30 = fmt(slopes_by_age[1], 4), slope_47 = fmt(slopes_by_age[2], 4),
  slope_65 = fmt(slopes_by_age[3], 4),
  std_hours = fmt(std_hours, 4), std_age = fmt(std_age, 4))
numbers
write.csv(data.frame(name = names(numbers), value = numbers), "figures/numbers.csv", row.names = FALSE)


##### ------- 6: plots (Marlo) ------- #####
# both figures show every respondent of the analysis sample as one point. loneliness has only
# four values, so geom_jitter() moves each point a little to keep the points apart;
# the lines are computed from the real values. set.seed() makes the jitter the same every run

ink  <- "#1a1a1a"
red  <- "#b2182b"
grey <- "#666666"

# each figure is saved at the exact size of its place in the report
figure_width <- 5.82    # inches, the text and figure columns together
line_height  <- 0.153   # inches, one line of text in the report

# the look, shared by both figures: only the axis numbers are drawn (the captions name the variables)
plot_theme <- theme_void() +
  theme(axis.text = element_text(colour = grey, size = 7),
        legend.position = "none",
        plot.margin = margin(4, 2, 0, 0))
hours_axis  <- scale_x_continuous(breaks = seq(0, 18, 2), labels = paste0(seq(0, 18, 2), "h"))
lonely_axis <- scale_y_continuous(breaks = 1:4, limits = c(0.7, 4.3), expand = c(0, 0))

# the figures are SVG files: written with the svglite package if it is installed, else with base R
svg_device <- if (requireNamespace("svglite", quietly = TRUE)) svglite::svglite else grDevices::svg
save_fig <- function(p, file, lines) {   # p = a plot, lines = its height in lines of the report
  ggsave(file.path("figures", file), p, device = svg_device,
         width = figure_width, height = lines * line_height)
}

# Figure 1: the points, the Model 1 line (method = "lm") and its 95% confidence band (se = TRUE)
set.seed(6)
p1 <- ggplot(analysis, aes(net_hours, lonely)) +
  geom_jitter(width = 0.06, height = 0.12, size = 0.8, alpha = 0.3, stroke = 0, colour = ink) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE,
              colour = red, fill = red, alpha = 0.2, linewidth = 0.6) +
  hours_axis + lonely_axis + plot_theme
save_fig(p1, "model1.svg", lines = 8)

# Figure 2: the points and three Model 4 lines, for a person in paid work aged 30, 47 and 65.
# a straight line needs two points, so each line is predicted at the lowest and the highest hours
line_data <- expand.grid(net_hours = range(analysis$net_hours), age = ages)   # every combination
line_data$activity <- factor("Paid work", levels = levels(analysis$activity))
line_data$fit <- predict(m4, newdata = line_data)
line_data$age <- factor(line_data$age)             # as groups, so each age gets its own line
set.seed(6)
p4 <- ggplot(analysis, aes(net_hours, lonely)) +
  geom_jitter(width = 0.06, height = 0.12, size = 0.8, alpha = 0.2, stroke = 0, colour = ink) +
  geom_line(data = line_data, aes(y = fit, colour = age, linetype = age), linewidth = 0.6) +
  scale_colour_manual(values = c(red, ink, grey)) +                    # age 30, 47, 65
  scale_linetype_manual(values = c("solid", "dashed", "dotted")) +
  hours_axis + lonely_axis + plot_theme
save_fig(p4, "model4.svg", lines = 8)

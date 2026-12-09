# Group 6, Report 2: Is internet use associated with loneliness? (ESS 11, Switzerland)
#
# How to read this script: it runs from top to bottom, one section per part of the report.
#   ess      = all respondents, with our recoded variables added
#   analysis = the one sample every model uses
#   model1 to model4 = the four regression models
# A line that only names an object (e.g. nrow(analysis)) prints it. %>% means "and then".

library(tidyverse)

# Read every column as text, so the answers keep their ESS labels (e.g. "Some of the time").
ess <- read_csv("ESS11_CHData.csv", col_types = cols(.default = col_character()))


##### ------- 1: recodes (new variables, originals untouched) ------- #####
# answers that are not real answers (Refusal, Don't know, Not applicable) become NA (missing)

loneliness_answers <- c("None or almost none of the time", "Some of the time",
                        "Most of the time", "All or almost all of the time")
main_groups  <- c("Paid work", "Retired", "Education")
other_groups <- c("Community or military service", "Housework, looking after children, others",
                  "Other", "Permanently sick or disabled", "Unemployed, looking for job",
                  "Unemployed, not looking for job")

# as.numeric() turns text into a number and anything else into NA; suppressWarnings() hides its note
ess <- ess %>%
  mutate(loneliness     = match(fltlnl, loneliness_answers),       # DV: 1 = none ... 4 = all of the time
         minutes_online = suppressWarnings(as.numeric(netustm)),   # IV: minutes online per day
         hours_online   = minutes_online / 60,                     # IV in hours, for the models
         age            = suppressWarnings(as.numeric(agea)),      # control: age in years
         # categorical: three main groups, the six small groups together as "Other", the rest NA
         activity       = case_when(mnactic %in% main_groups  ~ mnactic,
                                    mnactic %in% other_groups ~ "Other"),
         activity       = factor(activity, levels = c(main_groups, "Other")))  # first level = baseline

table(ess$fltlnl, ess$loneliness, useNA = "ifany")   # check: every answer maps to one number
table(ess$mnactic, ess$activity, useNA = "ifany")    # check: every answer lands in one group


##### ------- 2: one analysis sample ------- #####
# respondents with a valid answer on all four variables. every model uses this sample

analysis <- ess %>%
  select(idno, loneliness, hours_online, age, activity) %>%
  drop_na()                                          # drop every row that has an NA

# respondents in the Report 1 t-test: a valid answer on loneliness and on minutes online
n_report1 <- sum(!is.na(ess$loneliness) & !is.na(ess$minutes_online))
nrow(analysis)                                       # N of every model
n_report1
n_report1 - nrow(analysis)                           # respondents lost against Report 1


##### ------- 3: four models ------- #####
# lm(y ~ x1 + x2) fits a regression; summary() shows coefficients, standard errors, tests and R2;
# coef(model)["name"] picks one coefficient

# 3.1 Model 1: loneliness on internet use alone
model1 <- lm(loneliness ~ hours_online, data = analysis)
summary(model1)                                   # "Residual standard error" is the conditional SD
confint(model1)                                   # 95% confidence interval of the slope
cor(analysis$hours_online, analysis$loneliness)   # r
# Report 1 for comparison: the same IV split at its mean, Welch t-test on the Report 1 sample
above_mean <- ess$minutes_online > mean(ess$minutes_online, na.rm = TRUE)
t.test(ess$loneliness ~ above_mean)

# 3.2 Model 2: + age
model2 <- lm(loneliness ~ hours_online + age, data = analysis)
summary(model2)
cor(analysis$hours_online, analysis$age)          # how strongly the two predictors are related
slope_change <- coef(model2)["hours_online"] - coef(model1)["hours_online"]
slope_change                                      # change of the internet-use slope from Model 1 to 2
slope_change / coef(model1)["hours_online"]       # the same as a share of the Model 1 slope

# 3.3 Model 3: + activity (R makes one dummy per group except the baseline, paid work)
model3 <- lm(loneliness ~ hours_online + age + activity, data = analysis)
summary(model3)

# 3.4 Model 4: + interaction of internet use with age (hours_online:age)
# expectation: the slope of hours is steeper for younger than for older people,
# because heavy use at a young age may replace meeting friends in person
model4 <- lm(loneliness ~ hours_online + age + activity + hours_online:age, data = analysis)
summary(model4)
# slope of hours at a given age = coefficient of hours + interaction x age.
# ages 30, 47 and 65 = one SD below the mean age, the mean, one SD above
ages <- c(30, 47, 65)
slopes_by_age <- coef(model4)["hours_online"] + coef(model4)["hours_online:age"] * ages
slopes_by_age
# is zero an observed value? the two main coefficients of Model 4 refer to age 0 and to 0 hours
range(analysis$age)
range(analysis$hours_online)


##### ------- 4: model comparison (Ole) ------- #####
# one table: a column per model, a row per coefficient, then the rows on fit

# 4.1 F test of each model against the one before it (Model 1 against a model with no predictor)
model0  <- lm(loneliness ~ 1, data = analysis)
f_test1 <- anova(model0, model1)
f_test2 <- anova(model1, model2)
f_test3 <- anova(model2, model3)
f_test4 <- anova(model3, model4)
f_test1; f_test2; f_test3; f_test4             # print the four tests

# 4.2 the column of one model: 7 cells "coefficient (standard error)", then 7 cells on fit.
# sprintf("%.4f", x) writes the number x as text with 4 decimals
model_column <- function(model, f_test) {      # a model and its F test from 4.1
  estimates <- coef(summary(model))            # one row per term: estimate, standard error, t, p
  cells <- sprintf("%.4f (%.4f)", estimates[, "Estimate"], estimates[, "Std. Error"])
  empty <- rep("", 7 - length(cells))          # the terms a smaller model lacks are its last rows
  p_value <- f_test$`Pr(>F)`[2]                # row 2 of an anova table holds the F test
  p_text  <- if (p_value < 0.001) "<0.001" else sprintf("%.3f", p_value)
  c(cells, empty,
    nobs(model),                                                                 # N
    sprintf("%.4f", summary(model)$r.squared),                                   # R2
    sprintf("%.4f", summary(model)$adj.r.squared),                               # adjusted R2
    sprintf("%.1f", AIC(model)),
    sprintf("%.1f", BIC(model)),
    sprintf("%.2f (%.0f, %.0f)", f_test$F[2], f_test$Df[2], f_test$Res.Df[2]),   # F (df1, df2)
    p_text)
}

# 4.3 the four columns side by side, with a label for each row
model_table <- tibble(
  term = c("Intercept", "Internet hours", "Age", "Retired", "Education", "Other", "Hours x age",
           "N", "R2", "Adjusted R2", "AIC", "BIC", "F vs previous", "F test p"),
  model1 = model_column(model1, f_test1), model2 = model_column(model2, f_test2),
  model3 = model_column(model3, f_test3), model4 = model_column(model4, f_test4))
print(as.data.frame(model_table))
dir.create("figures", showWarnings = FALSE)        # the folder for tables and figures
write_csv(model_table, "figures/model_table.csv")  # Table 4 of the report


##### ------- 5: adjusted means and standardised coefficients, from Model 3 (Ole) ------- #####

# 5.1 raw and adjusted mean of loneliness for each activity group.
# adjusted = what Model 3 predicts for the group at the overall mean hours and mean age
colMeans(analysis[c("hours_online", "age")])
group_means <- analysis %>%
  group_by(activity) %>%                             # one row per activity group
  summarise(n = n(), mean_hours = mean(hours_online), mean_age = mean(age),
            youngest = min(age), oldest = max(age), raw_mean = mean(loneliness))
groups_at_means <- tibble(activity     = group_means$activity,          # each of the four groups
                          hours_online = mean(analysis$hours_online),   # at the overall mean hours
                          age          = mean(analysis$age))            # and the overall mean age
group_means$adjusted_mean <- predict(model3, newdata = groups_at_means)
print(as.data.frame(group_means), digits = 4)

# 5.2 standardised coefficient = coefficient x SD of the predictor / SD of loneliness
sd_hours      <- sd(analysis$hours_online)
sd_age        <- sd(analysis$age)
sd_loneliness <- sd(analysis$loneliness)
c(sd_hours, sd_age, sd_loneliness)
standardised_hours <- coef(model3)["hours_online"] * sd_hours / sd_loneliness
standardised_age   <- coef(model3)["age"]          * sd_age   / sd_loneliness
c(standardised_hours, standardised_age)

# 5.3 the numbers of the small tables beside the text, written to two files for the report
group_means %>%
  transmute(activity, n, raw_mean = sprintf("%.3f", raw_mean),
            adjusted_mean = sprintf("%.3f", adjusted_mean)) %>%
  write_csv("figures/group_means.csv")                                # Table 5

as_text <- function(x, decimals) sprintf(paste0("%.", decimals, "f"), x)   # a number as text
slope1 <- coef(summary(model1))["hours_online", ]   # 1 = estimate, 2 = standard error, 3 = t, 4 = p
slope2 <- coef(summary(model2))["hours_online", ]   # the same for Model 2
numbers <- c(
  m1_slope = as_text(slope1[1], 5), m1_se = as_text(slope1[2], 5),        # Table 1: Model 1 slope
  m1_t     = as_text(slope1[3], 2), m1_p  = as_text(slope1[4], 3),
  m1_df    = df.residual(model1),
  m1_ci_lo = as_text(confint(model1)["hours_online", 1], 5),
  m1_ci_hi = as_text(confint(model1)["hours_online", 2], 5),
  m1_r     = as_text(cor(analysis$hours_online, analysis$loneliness), 3),
  m1_r2    = as_text(summary(model1)$r.squared, 4),
  m1_sd    = as_text(sigma(model1), 3),                                   # sigma() = conditional SD
  m2_slope = as_text(slope2[1], 5), m2_se = as_text(slope2[2], 5),        # Table 2: Model 2 slope
  m2_t     = as_text(slope2[3], 2), m2_p  = as_text(slope2[4], 3),
  m2_r2    = as_text(summary(model2)$r.squared, 4),
  slope_change = as_text(slope_change, 5),
  slope_30  = as_text(slopes_by_age[1], 4),                               # Table 3: slope at each age
  slope_47  = as_text(slopes_by_age[2], 4),
  slope_65  = as_text(slopes_by_age[3], 4),
  std_hours = as_text(standardised_hours, 4),                             # Table 6
  std_age   = as_text(standardised_age, 4))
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
hours_axis      <- scale_x_continuous(breaks = seq(0, 18, 2), labels = paste0(seq(0, 18, 2), "h"))
loneliness_axis <- scale_y_continuous(breaks = 1:4, limits = c(0.7, 4.3), expand = c(0, 0))

# the figures are SVG files: written with the svglite package if it is installed, else with base R
if (requireNamespace("svglite", quietly = TRUE)) {
  svg_device <- svglite::svglite
} else {
  svg_device <- grDevices::svg
}
save_fig <- function(plot, file, lines) {   # lines = the height in lines of the report
  ggsave(file.path("figures", file), plot, device = svg_device,
         width = figure_width, height = lines * line_height)
}

# Figure 1: the points, the Model 1 line (method = "lm") and its 95% confidence band (se = TRUE)
set.seed(6)
figure1 <- ggplot(analysis, aes(hours_online, loneliness)) +
  geom_jitter(width = 0.06, height = 0.12, size = 0.8, alpha = 0.3, stroke = 0, colour = ink) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE,
              colour = red, fill = red, alpha = 0.2, linewidth = 0.6) +
  hours_axis + loneliness_axis + plot_theme
save_fig(figure1, "model1.svg", lines = 8)

# Figure 2: the points and three Model 4 lines, for a person in paid work aged 30, 47 and 65.
# a straight line needs two points, so each line is predicted at the lowest and the highest hours
# expand.grid() gives every combination: 2 values of hours x 3 ages = 6 points
line_points <- expand.grid(hours_online = range(analysis$hours_online), age = ages)
line_points$activity <- factor("Paid work", levels = levels(analysis$activity))
line_points$fit <- predict(model4, newdata = line_points)
line_points$age <- factor(line_points$age)             # as groups, so each age gets its own line
set.seed(6)
figure2 <- ggplot(analysis, aes(hours_online, loneliness)) +
  geom_jitter(width = 0.06, height = 0.12, size = 0.8, alpha = 0.2, stroke = 0, colour = ink) +
  geom_line(data = line_points, aes(y = fit, colour = age, linetype = age), linewidth = 0.6) +
  scale_colour_manual(values = c(red, ink, grey)) +                    # age 30, 47, 65
  scale_linetype_manual(values = c("solid", "dashed", "dotted")) +
  hours_axis + loneliness_axis + plot_theme
save_fig(figure2, "model4.svg", lines = 8)

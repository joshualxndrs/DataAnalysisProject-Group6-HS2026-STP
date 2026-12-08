# Group 6, Report 2: Is internet use associated with loneliness? (ESS 11, Switzerland)
# ess = all respondents with recodes | analysis = the one sample | m1-m4 = the four models

library(tidyverse)

# Read all columns as text to preserve the ESS response labels.
ess <- read_csv("ESS11_CHData.csv", col_types = cols(.default = col_character()))


##### ------- 1: recodes (new variables, originals untouched) ------- #####
# answers that are not real answers (Refusal, Don't know, Not applicable) become NA

lonely_levels <- c("None or almost none of the time", "Some of the time",
                   "Most of the time", "All or almost all of the time")
main_groups   <- c("Paid work", "Retired", "Education")
other_groups  <- c("Community or military service", "Housework, looking after children, others",
                   "Other", "Permanently sick or disabled", "Unemployed, looking for job",
                   "Unemployed, not looking for job")

ess <- ess %>%
  mutate(lonely    = as.integer(factor(fltlnl, levels = lonely_levels)),  # DV: 1 = none ... 4 = all
         net_min   = suppressWarnings(as.numeric(netustm)),               # IV: minutes online per day
         net_hours = net_min / 60,                                        # IV in hours, for the models
         age       = suppressWarnings(as.numeric(agea)),                  # control: age in years
         # Only named valid responses enter Other; missing or unexpected labels stay NA.
         activity  = case_when(mnactic %in% main_groups ~ mnactic,
                               mnactic %in% other_groups ~ "Other",
                               .default = NA_character_),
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

# 4.2 F test of each model against the one before it
m0      <- lm(lonely ~ 1, data = analysis)
f_tests <- list(anova(m0, m1), anova(m1, m2), anova(m2, m3), anova(m3, m4))
f_tests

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

# Export the complete table for the Typst report. F tests compare each model
# with its predecessor (Model 1 is compared with the intercept-only model).
dir.create("figures", showWarnings = FALSE)
# The CSV holds plain text only (empty cell = term not in the model); report2.typ sets the typography.
coefficient_labels <- c("Intercept", "Internet hours", "Age", "Retired", "Education",
                        "Other", "Hours x age")
table_coefficients <- coef_panel %>%
  mutate(term = coefficient_labels,
         across(starts_with("m"), ~replace_na(.x, "")))
format_fit <- function(x) {
  c(as.character(x["N"]), sprintf("%.4f", x["R2"]),
    sprintf("%.4f", x["adj_R2"]), sprintf("%.1f", x["AIC"]),
    sprintf("%.1f", x["BIC"]), sprintf("%.2f (%.0f, %.0f)", x["F"], x["df1"], x["df2"]),
    ifelse(x["P"] < 0.001, "<0.001", sprintf("%.3f", x["P"])))
}
fit_rows <- as_tibble(as.data.frame(apply(fit_panel, 2, format_fit))) %>%
  mutate(term = c("N", "R2", "Adjusted R2", "AIC", "BIC", "F vs previous", "F test p"),
         .before = 1)
write_csv(bind_rows(table_coefficients, fit_rows), "figures/model_table.csv")


##### ------- 5: adjusted means and standardised coefficients, from Model 3 (Ole) ------- #####

# 5.1 raw and adjusted mean of lonely for each activity group
group_means <- analysis %>%
  group_by(activity) %>%
  summarise(n = n(), mean_hours = mean(net_hours), mean_age = mean(age), raw_mean = mean(lonely)) %>%
  mutate(adjusted_mean = predict(m3, newdata = tibble(net_hours = mean(analysis$net_hours),
                                                      age       = mean(analysis$age),
                                                      activity  = activity)))
print(as.data.frame(group_means), digits = 4)
# Export the group sizes and the two means for Table 2 of the report.
group_means %>%
  transmute(activity, n, raw_mean = sprintf("%.3f", raw_mean),
            adjusted_mean = sprintf("%.3f", adjusted_mean)) %>%
  write_csv("figures/group_means.csv")
# Check age overlap for interpreting comparisons at a common age.
analysis %>% group_by(activity) %>%
  summarise(n = n(), youngest = min(age), oldest = max(age)) %>% print()
colMeans(analysis[c("net_hours", "age")])

# 5.2 standardised coefficients of net_hours and age
coef(m3)[c("net_hours", "age")] * c(sd(analysis$net_hours), sd(analysis$age)) / sd(analysis$lonely)
sapply(analysis[c("net_hours", "age", "lonely")], sd)


##### ------- 6: plots (Marlo) ------- #####

# All figures use the same respondents as the four models. Jitter
# separates overlapping answers visually; the fitted lines use unjittered data.
dir.create("figures", showWarnings = FALSE)
ink  <- "#1a1a1a"
red  <- "#b2182b"
grey <- "#666666"

# Each figure is saved at the exact size of its slot in the report (report2.typ).
figure_width <- 2.14    # inches, the figure column
line_height  <- 0.153   # inches, one line of text in the report

# Font: the report's font, read from Report/fonts so the figures match the text.
# Without that file the system sans-serif is used.
font_file <- "../../Report/fonts/ABCArealVariable.ttf"
if (file.exists(font_file)) systemfonts::register_font("ABC Areal", plain = font_file)
font <- if (file.exists(font_file)) "ABC Areal" else "sans"

# Theme: only the axis numbers are drawn; the captions in the report name the variables.
plot_theme <- theme_void(base_family = font) +
  theme(axis.text = element_text(colour = grey, size = 7),
        legend.position = "none",
        plot.margin = margin(4, 2, 0, 0))
hours_axis <- scale_x_continuous(breaks = seq(0, 15, 5), labels = paste0(seq(0, 15, 5), "h"))
lonely_axis <- scale_y_continuous(breaks = 1:4, limits = c(0.7, 4.3), expand = c(0, 0))

# svglite writes SVG files on every system; base R's svg device is the fallback.
svg_device <- if (requireNamespace("svglite", quietly = TRUE)) svglite::svglite else grDevices::svg
save_fig <- function(p, file, lines) {   # height in lines of the report
  ggsave(file.path("figures", file), p, device = svg_device,
         width = figure_width, height = lines * line_height)
}

# Figure 1: every respondent, with the Model 1 line and its 95% confidence band.
set.seed(6)
p1 <- ggplot(analysis, aes(net_hours, lonely)) +
  geom_jitter(width = 0.06, height = 0.12, size = 0.6, alpha = 0.25, stroke = 0,
              colour = ink) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE,
              colour = red, fill = red, alpha = 0.2, linewidth = 0.5) +
  hours_axis + lonely_axis + plot_theme
save_fig(p1, "model1.svg", lines = 8)

# Figure 2: Model 4 predictions hold activity at its baseline, paid work. The three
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
  geom_jitter(width = 0.06, height = 0.12, size = 0.6, alpha = 0.18, stroke = 0,
              colour = ink) +
  geom_line(data = prediction_data, aes(y = fit, colour = age_label, linetype = age_label),
            linewidth = 0.5) +
  scale_colour_manual(values = c(red, ink, grey)) +                    # age 30, 47, 65
  scale_linetype_manual(values = c("solid", "dashed", "dotted")) +
  hours_axis + lonely_axis + plot_theme
save_fig(p4, "model4.svg", lines = 8)

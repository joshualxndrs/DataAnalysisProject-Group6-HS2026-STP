// THE TEXT OF THE REPORT. This is the only file to edit when writing.
//
// Each section is a #let name = [ ... ]; write full sentences inside the brackets.
// The layout (report2.typ) places each section on the grid, with its small table beside it.
// Run report2.R from this directory to regenerate the figures and the table, then compile
// from this directory: typst compile --root ../.. --font-path ../../Report/fonts report2.typ
// Every number in the text is printed by report2.R. After a change, check the page count.

#let title = [Is people's internet use associated \ with their feeling of loneliness?]   // the research question is the title
#let authors = [Gabriele Pizzi, Clara Roth, Ole Handschug, Joshua Silalahi]

// 1 VARIABLES: what is kept from Report 1 and the one analysis sample
#let sample = [
  This report keeps the research question, the data and both variables of
  Report 1. The data are the European Social Survey, Round 11, for
  Switzerland. Loneliness is the item `fltlnl`, measured on a scale from
  1 to 4. Internet use is the item `netustm`, the time online on a typical
  day, converted here from minutes to hours. All four models use the same 1,204
  respondents, each with a valid answer on every variable. The t-test of
  Report 1 used 1,210 respondents, so six are lost.
]

// the continuous control: why, confounder or mediator, expectation, limitation
#let control = [
  Age in years (`agea`) is the continuous control. Time online may vary with
  age through work, education and familiarity with technology, and loneliness
  may vary with age through health and social networks. Age is treated as a confounder, because a respondent's age stays the same at every level of internet
  use, so age lies outside the path from internet use to loneliness. Adjustment for age was expected to change the association found in
  Report 1. The limitation of age is that it represents these circumstances
  only roughly, since respondents of the same age differ widely in health and
  social networks.
]

// the categorical variable: why, confounder or mediator, expectation, limitation
#let categorical = [
  Main activity in the past seven days (`mnactic`) is the categorical
  variable. Main activity enters the models as four groups, which are paid
  work, retired, education and Other. Work, education and retirement may shape
  both the hours online and the opportunities for social contact, so activity
  is treated as a confounder. The survey observes each respondent once, so
  the order of activity and internet use remains an assumption. Adjustment
  for activity was expected to change the slope of internet use and probably
  to reduce it. The limitation of the measure is the Other group, which combines housework, unemployment, permanent illness or disability and two smaller categories, so its coefficient is an average over these different circumstances.
]

// the interaction of internet use with age: the expectation stated in advance
#let interaction = [
  The interaction is between internet use and age, because an hour online may
  mean something different at different stages of life. The slope of internet
  use was expected to be more positive at younger ages, where heavy use might
  replace contact in person.
]

// 2 MODEL 1: equation, slope, test, interval, r, r², conditional SD; comparison with Report 1
#let model1 = [
  Model 1 predicts loneliness as 1.2877 + 0.00625 × hours online per day. Each
  additional hour therefore corresponds to 0.00625 points on the scale from 1
  to 4. The slope is 1.15 times its standard error, and its 95% confidence interval includes zero (Table 1). The correlation r is 0.033 and the
  conditional standard deviation is 0.617 points, so hours online explain
  about 0.1% of the variation in loneliness (Figure 1). Report 1
  pointed the same way, since respondents above the mean of internet time
  reported 0.02 points more loneliness (t = 0.63, p = 0.527). The regression
  adds the change per hour, because it uses the hours of every respondent,
  whereas the t-test compared only two groups.
]

// 3 MODEL 2: partial slope, its change, the pattern from the readings
#let model2 = [
  With age held constant, the slope of internet use is 0.00122 points per hour
  (p = 0.834), and R² is 0.0057 (Table 2). The slope falls by 0.00503 points
  from Model 1, about 80% of its value. Hours online and age correlate at
  −0.37 and the age coefficient is negative, so younger respondents are on average online for longer and slightly lonelier. The fall therefore fits the pattern of
  a spurious association produced by a confounder. Both slopes are small
  against their standard errors, so chance remains a possible explanation of
  the fall. The answer to the research question moves closer to a slope of
  zero.
]

// 4 MODEL 3: baseline and why, each dummy as a difference, what a new baseline changes
#let model3 = [
  Paid work is the baseline because it is the largest group, with 773 of the
  1,204 respondents. At the same age and the same hours online, predicted
  loneliness is 0.054 points higher for retired respondents than for
  respondents in paid work, 0.230 points higher for respondents in education
  and 0.303 points higher for the Other group. A different baseline would
  change the intercept and the three dummy coefficients, because each dummy
  would then measure a difference from the new baseline. The fitted values,
  R², the slopes of hours and age, and the difference between any two groups
  would stay the same.
]

// 5 MODEL 4: the interaction and its test, slopes at three ages, the two coefficients at zero
#let model4 = [
  The interaction between hours online and age is −0.000239 (SE 0.000413,
  t(1197) = −0.58, p = 0.563). The slope per additional hour therefore falls
  from 0.0065 at age 30 to 0.0025 at age 47 and −0.0018 at age 65 (Table 3,
  Figure 2). Age 47 is close to the sample mean of 47.4 years, and ages 30 and 65 lie about one standard deviation below and above it. The slopes run in the expected
  direction, steeper at younger ages, and the interaction is small against its
  standard error, so the support for the expectation is weak. In Model 4 the
  coefficient of hours is the slope at age zero. The observed ages run from 15
  to 90, so age zero lies outside the data and this coefficient is an
  extrapolation. The coefficient of age is the slope of age at zero hours
  online. Zero hours is a possible answer, and the lowest answer in this
  sample is four minutes, so this coefficient is also an extrapolation, by a
  small margin.
]

// 6 COMPARISON: the model kept, the F tests against the ranking criteria, where they disagree
#let comparison = [
  The model kept is Model 3, because activity is the only addition that every
  statistic in Table 4 supports. The F test is the only significance test
  among these statistics. The F test shows that the activity dummies improve
  on Model 2 (F(3, 1198) = 10.84, p < 0.001) and that the improvement from the
  interaction stays within the range of chance (F(1, 1197) = 0.33, p = 0.563). AIC, BIC
  and adjusted R² rank the models and agree with the tests, since Model 3 has
  the lowest AIC, the lowest BIC and the highest adjusted R². R² also rises from Model 3 to Model 4, because R² rises or stays level with every added term. The
  statistics disagree on age. The F test (p = 0.019) and AIC favour adding
  age, whereas BIC, which penalises each parameter more heavily, ranks Model 2
  slightly below Model 1. Age stays in the model because the F test is the
  only test of that step. The choice of Model 3 rests on fit and parsimony, and
  its coefficients remain associations.
]

// 7 FURTHER READINGS of Model 3
#let adjusted_means = [
  Table 5 gives the adjusted means of Model 3 at the overall means of 3.93
  hours online and 47.4 years. Adjustment raises the mean of the retired group
  from 1.263 to 1.310 and lowers the mean of the education group from 1.532 to
  1.486. The raw and adjusted means differ because the groups differ in age
  and in hours online, and the adjusted means set both to the same values for
  every group. The common age of 47.4 lies outside the observed ages of the
  retired group (59 to 90) and of the education group (15 to 41), so the
  adjusted means of these two groups extrapolate beyond the data. The adjusted
  means come from Model 3 because Model 3 has one slope of hours for all
  respondents, whereas the slope of hours in Model 4 changes with age.
]

#let standardised = [
  The standardised coefficients of Model 3 are 0.0195 for hours online and
  −0.0435 for age, so age has the larger partial association in absolute size. The
  coefficients in their original units measure a change per hour and a change
  per year, so their sizes become comparable only after standardisation. The
  dummy variables and the interaction keep their original units, because a
  dummy coefficient already reads as the gap between two groups, and one
  standard deviation of a variable coded 0 or 1, or of a product of two
  variables, lacks such a reading.
]

// 8 INTERPRETATION: the preferred model in the units of the variables, and against Report 1
#let interpretation = [
  Model 3 shows an association close to zero. At the same age and activity,
  one additional hour online per day corresponds to 0.0037 points more
  loneliness on the scale from 1 to 4 (p = 0.529). Five additional hours
  correspond to less than 0.02 points. The answer is the same as in Report 1.
  The answer now rests on more information, because the regression uses the hours in full and holds age and activity constant.
]

// 9 LIMITATIONS: specific to this analysis
#let limitations = [
  The loneliness item is one question about the past week with four answer
  categories. About three quarters of respondents choose the lowest category,
  so the item leaves little variation to explain. Internet time is
  self-reported, includes use at work and was asked only of respondents who
  are online most days or every day, so the estimates describe regular
  internet users. Six respondents of the Report 1 sample are lost to missing
  answers on age or activity. Health and social ties are absent from the models and
  may be related to both variables. Poor health may limit social contact and change
  internet use, which would make health a confounder. Internet use may also
  change social ties, and in that case adjustment for social ties would remove
  part of the association under study. The survey observes each respondent
  once, so the estimates are associations at one point in time, and the order
  of events and any causal effect remain open.
]

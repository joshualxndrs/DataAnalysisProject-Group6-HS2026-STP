// THE TEXT OF THE REPORT. This is the only file to edit when writing.
//
// Each section is a #let name = [ ... ]; write full sentences inside the brackets.
// The layout (report2.typ) places the sections on the grid, with the figures and the table between them.
// Run report2.R from this directory to regenerate the figures and the table, then compile
// from this directory: typst compile --root ../.. --font-path ../../Report/fonts report2.typ
// Every number in the text is printed by report2.R. After a change, check the page count.

#let title = [Is people's internet use associated \ with their feeling of loneliness?]   // the research question is the title
#let authors = [Gabriele Pizzi, Clara Roth, Ole Handschug, Joshua Silalahi]

// 1 VARIABLES: what is kept from Report 1 and the one analysis sample
#let sample = [
  The analysis keeps the question, the data and both variables of Report 1,
  which are the European Social Survey Round 11 for Switzerland, the loneliness
  item `fltlnl` on its scale from 1 to 4, and the daily internet time
  `netustm`, converted here to hours. All four models are fitted to the same
  1,204 respondents with a valid answer on every variable, six fewer than
  the 1,210 of the Report 1 t-test.
]

// the continuous control: why, confounder or mediator, expectation, limitation
#let control = [
  Age in years (`agea`) is the continuous control, because time online may
  vary across age groups with work, education and familiarity with technology,
  while health and social networks, which bear on loneliness, change over the
  life course. Age is treated as a confounder, since time online cannot alter
  a respondent's age and age therefore cannot lie on the path from internet
  use to loneliness. Adjustment for age was expected to change the association
  found in Report 1. The limitation of age is that it stands in for these
  circumstances only roughly, since respondents of the same age differ widely
  in health and social networks.
]

// the categorical variable: why, confounder or mediator, expectation, limitation
#let categorical = [
  Main activity in the past seven days (`mnactic`) is the categorical
  variable, entered as paid work, retirement, education and a residual group
  named Other. Activity is treated as a confounder because work, education and
  retirement may shape both the hours spent online and the opportunities for
  social contact, although a survey that observes each respondent once cannot
  establish whether activity precedes internet use. Adjustment for activity
  was expected to change the internet-use slope and probably to reduce it. The
  limitation of the measure is the breadth of the Other group, which combines
  housework, unemployment and permanent illness or disability, so that its
  coefficient describes none of these circumstances on its own.
]

// the interaction of internet use with age: the expectation stated in advance
#let interaction = [
  The interaction joins internet use with age, because an hour online
  plausibly means something different at different stages of life. The slope
  of loneliness on hours was expected to be more strongly positive at younger
  ages, where heavy use might replace contact in person.
]

// 2 MODEL 1: equation, slope, test, interval, r, r², conditional SD; comparison with Report 1
#let model1 = [
  Model 1 predicts loneliness as 1.2877 + 0.00625 × hours online per day, so
  that each additional hour corresponds to 0.00625 points on the scale from 1
  to 4 (SE 0.00542, t(1202) = 1.15, p = 0.250, 95% CI −0.00439 to 0.01689).
  The correlation r is 0.033, r² is 0.0011 and the conditional standard
  deviation is 0.617 points (Figure 1). The regression points the same way as
  the t-test of Report 1, where respondents above the mean of internet time
  reported 0.02 points more loneliness (t = 0.63, p = 0.527). The regression
  adds an estimate of the change per hour, because it uses the hours of every
  respondent, whereas the split at the mean reduced those hours to two groups.
]

// 3 MODEL 2: partial slope, its change, the pattern from the readings
#let model2 = [
  With age held constant, the partial slope of internet use is 0.00122 points
  per hour (SE 0.00582, t(1201) = 0.21, p = 0.834) and R² rises to 0.0057. The
  slope therefore falls by 0.00503 points, about 80% of its Model 1 value,
  once age enters the model. Hours online and age correlate at −0.37 and the
  age coefficient is negative, so that younger respondents are both online for
  longer and slightly lonelier, which is the pattern of a spurious association
  produced by a confounder. Both slopes are too imprecise to separate
  confounding from chance, and the answer to the research question moves
  further towards no association.
]

// 4 MODEL 3: baseline and why, each dummy as a difference, what a new baseline changes
#let model3 = [
  Paid work is the baseline because it is the largest group, with 773 of the
  1,204 respondents. At the same age and the same hours online, predicted
  loneliness is 0.054 points higher for retired respondents than for those in
  paid work, 0.230 points higher for respondents in education and 0.303 points
  higher for the Other group. A different baseline would change the intercept
  and the three dummy coefficients, each of which would then measure a
  difference from the new baseline, while the fitted values, R², the slopes of
  hours and age and the difference between any two groups would stay the same.
]

// 5 MODEL 4: the interaction and its test, slopes at three ages, the two coefficients at zero
#let model4 = [
  The interaction between hours online and age is −0.000239 (SE 0.000413,
  t(1197) = −0.58, p = 0.563). The slope per additional hour is therefore
  0.0065 at age 30, 0.0025 at age 47 and −0.0018 at age 65, ages chosen
  because 47 is the sample mean and 30 and 65 lie about one standard deviation
  below and above it (Figure 2). The direction matches the expectation of a
  steeper slope among the young, although an interaction this imprecise gives
  the expectation no support. The coefficient of hours in Model 4 is the slope
  at age zero, which lies outside the observed ages of 15 to 90 and therefore
  describes no respondent. The coefficient of age is the slope of age at zero
  hours online, a value that could occur and that no respondent in this sample
  reports, so that this coefficient is an extrapolation as well.
]

// 6 COMPARISON: the model kept, the F tests against the ranking criteria, where they disagree
#let comparison = [
  Model 3 is the model to keep, because activity is the one addition that
  every statistic in Table 1 supports. The F test, the only significance test
  among these statistics, shows that the activity dummies improve on Model 2
  (F(3, 1198) = 10.84, p < 0.001) and that the interaction adds nothing
  detectable to Model 3 (F(1, 1197) = 0.33, p = 0.563). The ranking criteria
  agree, since Model 3 has the lowest AIC, the lowest BIC and the highest
  adjusted R², while the rise in R² from Model 3 to Model 4 is the rise that
  any added term produces. The statistics disagree on the addition of age,
  which the F test (p = 0.019) and AIC favour and which BIC, with its heavier
  penalty per parameter, ranks slightly below Model 1. Age stays in the model
  because the F test is the only test of that step. The choice rests on fit
  and parsimony and carries no causal interpretation.
]

// 7 FURTHER READINGS of Model 3
#let adjusted_means = [
  At the overall means of 3.93 hours online and 47.4 years, Model 3 gives
  adjusted means of 1.256 for paid work, 1.310 for the retired, 1.486 for
  education and 1.559 for Other, against raw means of 1.264, 1.263, 1.532 and
  1.565. The two sets differ because the groups differ in age and in hours
  online, which the adjusted means hold at a common value. The common age lies
  outside the observed ages of the retired (59 to 90) and of the respondents
  in education (15 to 41), so that both adjusted means extrapolate the model
  beyond the data. The adjusted means come from Model 3 because Model 3 is
  additive, with one slope of hours for every respondent, whereas the slope of
  hours in Model 4 changes with age.
]

#let standardised = [
  The standardised coefficients of Model 3 are 0.0195 for hours online and
  −0.0435 for age, so that age has the larger partial association. The
  unstandardised coefficients cannot answer that question, because one is a
  change per hour and the other a change per year. The dummies and the
  interaction are left unstandardised, because a standard deviation of a
  variable coded 0 or 1, or of a product of two variables, describes no
  difference that a respondent could show.
]

// 8 INTERPRETATION: the preferred model in the units of the variables, and against Report 1
#let interpretation = [
  Model 3 answers the research question with an association close to zero. One
  additional hour online per day goes with 0.0037 points more loneliness on
  the scale from 1 to 4 at the same age and activity (p = 0.529), so that even
  five additional hours correspond to less than 0.02 points. The answer
  matches that of Report 1 and now rests on more of the data, because the
  regression uses the hours in full and holds age and activity constant.
]

// 9 LIMITATIONS: specific to this analysis
#let limitations = [
  The loneliness item is a single question about the past week with four
  answer categories, of which about three quarters of respondents choose the
  lowest, so that a linear model finds little variance to explain. Internet
  time is self-reported, includes use at work and was asked only of
  respondents who are online most days or every day, so that the estimates
  describe regular internet users. The requirement of complete answers removes
  six respondents of the Report 1 sample. Health and existing social ties are
  unmeasured and plausibly related to both variables. Poor health may limit
  contact and change internet use, which would make health a confounder,
  whereas internet use may itself alter social ties, in which case adjustment
  for those ties would remove part of the association under study. The survey
  observes each respondent once, so that none of these estimates establishes
  the order of events or a causal effect.
]

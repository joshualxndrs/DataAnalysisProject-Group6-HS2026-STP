// Write the report here, between the square brackets of each section.
// Replace the prompts with full sentences. Keep the section names unchanged:
// report2.typ places each section in the layout beside the appropriate figures.
// Run report2.R from this directory to regenerate the plots. Then compile from
// this directory: typst compile --root ../.. --font-path ../../Report/fonts report2.typ
// Review the compiled PDF for page count and layout before submission.

#let variables = [
  Write about loneliness (`fltlnl`), internet use (`netustm`), age and main
  activity. Explain the choice and limitations of age and activity, whether
  each is a confounder or mediator, and the expected interaction. State the
  common sample size and loss relative to Report 1.
]

#let model1 = [
  Write the prediction equation and report the slope, standard error, test,
  95% confidence interval, correlation, R² and conditional standard deviation.
  Compare the direction with the Report 1 t-test and explain what regression adds.
]

#let model2 = [
  Report the internet-use partial slope, standard error, test and R². Describe
  how much the slope changed when age was added and interpret the change.
]

#let model3 = [
  Explain the paid-work baseline and interpret each activity coefficient
  relative to it, holding internet use and age constant. Explain what would
  change and what would stay the same with another baseline.
]

#let model4 = [
  Report the interaction coefficient, standard error and test. Give the
  internet-use slopes at ages 30, 47 and 65 and explain the main coefficients
  at zero, including whether those zero values occur or could occur.
]

#let comparison = [
  Insert the four-model comparison table here, including coefficients and
  standard errors, N, R², adjusted R², AIC, BIC and sequential F tests.
  Then defend the preferred model and discuss any disagreement between criteria.
]

#let further_readings = [
  Compare Model 3 adjusted and raw activity means and explain why the adjusted
  means come from Model 3. Compare standardized coefficients for internet use
  and age, and explain why the dummies and interaction are not standardized.
]

#let interpretation = [
  Explain the preferred model in plain language and in the variables' units.
  Compare the answer with Report 1 and discuss at least two specific limitations.
]

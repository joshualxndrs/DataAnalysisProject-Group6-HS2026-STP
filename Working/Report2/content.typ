// THE TEXT OF THE REPORT. This is the only file to edit when writing.
//
// Each section is a #let name = [ ... ]; write full sentences inside the brackets.
// The layout (report2.typ) places each section beside its figure or table.
// Run report2.R from this directory to regenerate the figures and tables, then compile
// from this directory: typst compile --root ../.. --font-path ../../Report/fonts report2.typ
// Every number in the text is printed by report2.R. After a change, check the page count.

#let title = [Is people's internet use associated \ with their feeling of loneliness?]   // the research question is the title
#let authors = [Gabriele Pizzi, Clara Roth, Ole Handschug, Joshua Silalahi]

// 1 VARIABLES: what is kept from Report 1 and the one analysis sample
#let sample = [
  We use ESS 11 Switzerland and retain Report 1’s loneliness item (`fltlnl`,
  1–4) and typical daily internet time (`netustm`), expressed here in hours.
  All four models use the same 1,204 respondents with complete responses, six fewer than the
  paired sample in Report 1.
]

// the continuous control: why, confounder or mediator, expectation, limitation
#let control = [
  Age (`agea`) is a plausible confounder because internet use may vary with
  work, education and familiarity with technology across age groups. Age is
  also related to life circumstances, including health and social networks,
  which may be associated with loneliness. Internet use cannot change a
  respondent's age, so age is not a mediator of this association. We expect
  adjustment for age to change the association. A limitation is that age is
  only a rough proxy for these circumstances: people of the same age can differ
  greatly in health, social networks and familiarity with technology.
]

// the categorical variable: why, confounder or mediator, expectation, limitation
#let categorical = [
  Main activity (`mnactic`) is another plausible confounder: work, education
  and retirement may shape both time online and opportunities for social
  contact; we treat activity as a confounder rather than a consequence of use,
  although the survey cannot establish the causal order. We expect adjustment
  for activity to change, potentially
  attenuate, the internet-use association if it reflects these differences.
  A limitation of this activity measure is its broad categories: “Other”
  combines housework, unemployment and permanent illness or disability, so
  its coefficient cannot describe any one of these circumstances.
]

// the interaction of internet use with age: the expectation stated in advance
#let interaction = [
  We expected a stronger positive internet-use slope at younger ages, where
  heavy use might replace in-person contact.
]

#let model1 = [
  Model 1 predicts loneliness = 1.2877 + 0.00625 × daily hours online. The
  slope is 0.00625 (SE 0.00542; t(1202) = 1.15, p = 0.250; 95% CI −0.00439
  to 0.01689). The correlation is 0.033, R² is 0.0011, and the conditional
  standard deviation is 0.617. As in Report 1, the estimated association is
  positive but small and not statistically significant. Unlike the mean-split
  t-test, regression uses the hours within each group and estimates a linear
  change per hour.
]

#let model2 = [
  Controlling for age, the internet-use slope is 0.00122 (SE 0.00582;
  t(1201) = 0.21, p = 0.834); R² is 0.0057. It falls by 0.00503 points per
  hour from Model 1, about 80% of the original estimate. This attenuation is
  consistent with age confounding part of the association, rather than proof
  of it: both estimates are imprecise and other explanations remain possible.
]

#let model3 = [
  Paid work is the baseline because it is the largest activity group and a
  useful reference. At the same age and internet use, predicted loneliness is
  0.054 points higher for retired respondents, 0.230 higher for those in
  education and 0.303 higher for the heterogeneous Other group. These
  comparisons rely on the model's assumption that activity differences are
  constant across age and internet use; overlap between groups is limited.
  Changing the baseline would change the intercept and dummy coefficients,
  but not fitted values, overall fit or differences between any two groups.
]

#let model4 = [
  The hours-by-age interaction is −0.000239 (SE 0.000413; t(1197) = −0.58,
  p = 0.563). The slopes per additional hour are 0.0065 at age 30, 0.0025 at
  47 and −0.0018 at 65. These ages approximate the mean and one standard
  deviation either side. The estimated pattern is in the expected direction,
  but the interaction is imprecise. The internet-use coefficient is its slope
  at age zero, outside the observed age range of 15–90; it is not a meaningful
  adult comparison. The age coefficient is its slope at zero hours, a possible
  value but absent from this sample, so it also requires extrapolation.
]

#let comparison = [
  Provisionally, we prefer Model 3: adding activity improves fit over Model 2
  (F(3, 1198) = 10.84, p < 0.001), while adding the interaction does not
  (F(1, 1197) = 0.335, p = 0.563). Model 3 has the lowest AIC and BIC and
  highest adjusted R² of the four; the small increase in ordinary R² for Model 4
  does not outweigh its extra parameter. These criteria favour fit and
  parsimony, not a causal interpretation. At the Model 1-to-2 step, AIC and
  the F test favour adding age, whereas BIC slightly favours Model 1. We give
  more weight to the joint evidence across all four models, including the
  activity F test and Model 3’s lower AIC and BIC, rather than BIC's modest
  preference between the first two models alone.
]

// 7 FURTHER READINGS of Model 3
#let adjusted_means = [
  At the overall mean hours and age, Model 3’s adjusted means are 1.256 for
  paid work, 1.310 retired, 1.486 education and 1.559 Other; the corresponding
  raw means are 1.264, 1.263, 1.532 and 1.565. Adjustment changes the means
  because the groups differ in age and internet use. The common age of 47.4
  lies outside the observed ranges of the retired group (59–90) and education
  group (15–41), so their adjusted means at that age extrapolate beyond
  observed ages.
  Model 3 gives these adjusted means in the additive model before adding the
  interaction. Model 4 can also give adjusted means at specified ages and
  hours, but its internet-use slope depends on age. Because its interaction
  does not involve activity, activity differences remain constant in both models.
]

#let standardised = [
  The standardised partial coefficients are 0.0195 for internet use and
  −0.0435 for age; age has the larger absolute standardised association.
  Unstandardised coefficients use different units, making their magnitudes
  unsuitable for this comparison. We do not standardise dummies or the
  interaction: their coefficients have different interpretations from a
  one-standard-deviation change in a quantitative predictor.
]

#let interpretation = [
  In our provisional Model 3, one additional hour online is associated with
  0.0037 points higher predicted loneliness on the 1–4 scale, holding age and
  activity constant. This small estimate does not establish a meaningful
  association. Our answer remains similar to Report 1’s small, uncertain
  group difference, but now uses the full hours measure and accounts for two
  additional variables.
]

#let limitations = [
  Loneliness is a single, coarse four-category measure for the past week;
  internet time is self-reported, includes work, and was asked only of frequent
  users, so the findings do not represent infrequent users. Requiring complete
  responses also excludes six respondents from the Report 1 paired sample.
  Health and social ties may be related to both internet use and loneliness,
  but their causal roles are difficult to establish. Poor health might limit
  social contact and change internet use, making it a plausible confounder;
  however, current health might itself be influenced by internet use or
  loneliness. Similarly, existing social ties might shape both internet use
  and loneliness, while internet use might also change those ties, which could
  then relate to loneliness. In the latter case, adjusting for social ties
  could remove part of the association we want to study. This cross-sectional
  survey cannot establish the order of these relationships. Socioeconomic
  circumstances are another possible unmeasured influence. Our estimates do
  not establish causation.
]

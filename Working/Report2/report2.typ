// THE LAYOUT of Report 2: the grid of Report 1. Small tables stand beside the text that reads them;
// the figures and the model table run across the text and figure columns.
// The text lives in content.typ (edit that file to write); the tables and figures come from report2.R.
//
// Build: run report2.R from this directory first (it writes the figures and tables to figures/),
// then compile from this directory:
//   typst compile --root ../.. --font-path ../../Report/fonts report2.typ
// Fonts: ABC Areal for text, ABC Areal Mono for variable names and labels, read from Report/fonts.
// If that folder is empty Typst falls back to Arial and Courier New.

#import "content.typ": *

// grid: unit X = page width / 135, which is the x-height of the text. one line = 2.5X.
// 12X margins; labels take 13X, text 57X, figures 35X, with 3X gutters.
#let X = 595.28pt / 135
#let u = 2.5 * X
#let gut = 3 * X
#let margin = 12 * X
#let col-a = 13 * X
#let col-b = 57 * X
#let col-c = 35 * X
#let wide = col-b + gut + col-c          // text and figure columns together
#let lines = 66
#let text-size = X / 0.519             // ABC Areal's x-height is 0.519 em
#let small-size = 5 / 6 * text-size
#let title-size = 1.5 * u / 0.716
#let drop = 0.6 * X                    // the baseline sits this far above the bottom of its line

#let ink = rgb("#1a1a1a")
#let grey = luma(42%)
#let red = rgb("#b2182b")              // the same red as in the figures
#let sans = ("ABC Areal", "Arial")
#let mono = ("ABC Areal Mono", "Courier New")

#set page(paper: "a4",
  // the body is exactly `lines` lines tall; 297mm is A4, the 0.01pt keeps rounding from breaking the last row
  margin: (left: margin, right: margin, top: margin, bottom: 297mm - margin - lines * u - 0.01pt),
  footer-descent: 0pt,
  footer: text(size: small-size, fill: grey, font: mono,
    grid(columns: (col-a, col-b, col-c), column-gutter: gut, row-gutter: 0pt,
      grid.cell(colspan: 3, v(u)),                            // one empty line between the body and the credits
      [Authors], authors,
      [Data Analysis for Public Policy \ ETH Zürich, HS2026 #h(1fr) #context counter(page).display("1/1", both: true)])))
#set text(font: sans, size: text-size, fill: ink, top-edge: u - drop, bottom-edge: -drop, lang: "en")
#set par(leading: 0pt, spacing: 0pt)
#set block(spacing: 0pt)
#show raw: set text(font: mono, size: 1.25em)
#show grid.cell: it => block(breakable: false, it)   // a section stays on one page

#let tag(body) = text(font: mono, fill: grey, size: small-size, body)   // labels in the left column
#let small(body) = text(size: small-size, number-width: "tabular", body)
#let note(body) = small(text(fill: grey, body))
#let r(body) = text(fill: red, body)
#let fig(caption, file, height) = grid.cell(colspan: 2, small({   // across text and figure columns; height in lines
  block(width: wide, caption)
  block(image("figures/" + file, width: wide, height: height * u, fit: "contain"))
}))
#let rule = table.hline(stroke: 0.4pt)

// the tables that report2.R writes. the CSV holds plain text; the typography is set here.
#let minus(s) = if s.starts-with("-") { "−" + s.slice(1) } else { s }          // a real minus sign
#let thousands(s) = if s.len() > 3 { s.slice(0, -3) + "," + s.slice(-3) } else { s }
#let model-rows = csv("figures/model_table.csv").slice(1)
#let n-models = thousands(model-rows.at(7).at(1))
#let group-rows = csv("figures/group_means.csv").slice(1)
// n.name gives a number from numbers.csv as text, e.g. n.m1_slope
#let n = {
  let d = (:)
  for row in csv("figures/numbers.csv").slice(1) { d.insert(row.at(0), minus(row.at(1))) }
  d
}
// a small table for the figure column: the first cells are its header row
#let tbl(columns, ..cells) = small(table(columns: columns, stroke: none, inset: 0pt,
  align: (x, y) => if x == 0 { left } else { right }, ..cells))
#let term-labels = ("R2": [R²], "Adjusted R2": [Adjusted R²], "Hours x age": [Hours × age],
  "F vs previous": [F against previous (df)], "F test p": [p of that F test])
#let model-row(row) = {
  let cells = row.slice(1).map(minus)
  if row.at(0) == "N" { cells = cells.map(thousands) }
  (term-labels.at(row.at(0), default: row.at(0)), ..cells)
}
#let model-table = small(table(
  columns: (1.3fr, 1fr, 1fr, 1fr, 1fr), stroke: none, inset: 0pt,
  align: (left, right, right, right, right),
  [Coefficient (standard error)], [Model 1], [Model 2], [Model 3], [Model 4], rule,
  ..model-rows.slice(0, 7).map(model-row).flatten(), rule,
  ..model-rows.slice(7).map(model-row).flatten(), rule,
))

#grid(
  columns: (col-a, col-b, col-c),
  column-gutter: gut,
  row-gutter: u,                                      // one empty line between rows

  // title
  tag[Report 2 \ Group 6],
  grid.cell(colspan: 2, text(size: title-size, top-edge: 2 * u - drop, bottom-edge: -drop, title)),

  // 1 variables
  small[1 Variables \ #tag[Sample]],
  sample,
  tbl((1fr, 1fr),
    [Variable], [Role], rule,
    [`fltlnl`], [Dependent],
    [`netustm`], [Independent],
    [`agea`], [Control],
    [`mnactic`], [Categorical], rule),

  tag[Control \ `agea`],
  control,
  [],

  tag[Categorical \ `mnactic`],
  categorical,
  [],

  tag[Interaction \ × `agea`],
  interaction,
  [],

  // 2 to 5, the four models
  small[2 Model 1 \ #tag[`netustm`]],
  model1,
  tbl((1.6fr, 1fr),
    [Table 1 Slope of hours], [Model 1], rule,
    [Slope], n.m1_slope,
    [Standard error], n.m1_se,
    [t (df #n.m1_df)], n.m1_t,
    [p], n.m1_p,
    [95% CI, lower], n.m1_ci_lo,
    [95% CI, upper], n.m1_ci_hi,
    [r], n.m1_r,
    [r²], n.m1_r2,
    [Conditional SD], n.m1_sd, rule),

  tag[Figure 1],
  fig([Points show each respondent's loneliness (1–4, jittered) by hours online. #r[The line] is the Model 1 fit with its 95% confidence band.], "model1.svg", 8),

  small[3 Model 2 \ #tag[#sym.plus `agea`]],
  model2,
  tbl((1.4fr, 1fr, 1fr),
    [Table 2 Slope], [Model 1], [Model 2], rule,
    [Slope], n.m1_slope, n.m2_slope,
    [Standard error], n.m1_se, n.m2_se,
    [t], n.m1_t, n.m2_t,
    [p], n.m1_p, n.m2_p,
    [R²], n.m1_r2, n.m2_r2, rule,
    [Change of slope], [], n.slope_change),

  small[4 Model 3 \ #tag[#sym.plus `mnactic`]],
  model3,
  [],

  small[5 Model 4 \ #tag[#sym.plus interaction]],
  model4,
  tbl((1.6fr, 1fr),
    [Table 3 Slope of hours], [Model 4], rule,
    [At age 30], n.slope_30,
    [At age 47], n.slope_47,
    [At age 65], n.slope_65, rule),

  tag[Figure 2],
  fig([Lines show the Model 4 fit for paid work at #r[age 30], age 47 (dashed) and #text(fill: grey)[age 65 (dotted)] over the same respondents.], "model4.svg", 8),

  // table 1 across the text and figure columns
  tag[Table 4],
  grid.cell(colspan: 2, {
    model-table
    block(width: wide, note[Each F test compares a model with the one before it, and Model 1 is compared with the intercept-only model.])
  }),

  // 6 comparison
  small[6 Comparison],
  comparison,
  [],

  // 7 two further readings of Model 3
  small[7 Model 3 \ #tag[Adjusted \ means]],
  adjusted_means,
  tbl((1.5fr, 0.8fr, 1fr, 1fr),
    [Table 5 Means], [N], [Raw], [Adjusted], rule,
    ..group-rows.flatten(), rule),

  tag[Standardised coefficients],
  standardised,
  tbl((1.6fr, 1fr),
    [Table 6 Standardised], [Model 3], rule,
    [Hours online], n.std_hours,
    [Age], n.std_age, rule),

  // 8 and 9, interpretation and limitations
  small[8 Interpretation],
  interpretation,
  [],

  small[9 Limitations],
  limitations,
  [],
)

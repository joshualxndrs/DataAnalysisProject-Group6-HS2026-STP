// THE LAYOUT of Report 2: the grid of Report 1, with figures and tables beside the text that reads them.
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
#let fig(caption, file, height) = small({                    // height in lines
  block(width: col-c, caption)
  block(image("figures/" + file, width: col-c, height: height * u, fit: "contain"))
})
#let rule = table.hline(stroke: 0.4pt)

// the tables that report2.R writes. the CSV holds plain text; the typography is set here.
#let minus(s) = if s.starts-with("-") { "−" + s.slice(1) } else { s }          // a real minus sign
#let thousands(s) = if s.len() > 3 { s.slice(0, -3) + "," + s.slice(-3) } else { s }
#let model-rows = csv("figures/model_table.csv").slice(1)
#let group-rows = csv("figures/group_means.csv").slice(1)
#let n-models = thousands(model-rows.at(7).at(1))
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
#let group-table = small(table(
  columns: (1.5fr, 0.8fr, 1fr, 1fr), stroke: none, inset: 0pt,
  align: (left, right, right, right),
  [Table 2], [N], [Raw], [Adjusted], rule,
  ..group-rows.flatten(), rule,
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
  note[European Social Survey Round 11 \ Switzerland, 2023 \ N #n-models respondents in every model],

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
  fig([Figure 1 Self-reported loneliness (1–4) by hours online per day, jittered. #r[Model 1 line], 95% confidence band], "model1.svg", 8),

  small[3 Model 2 \ #tag[#sym.plus `agea`]],
  model2,
  [],

  small[4 Model 3 \ #tag[#sym.plus `mnactic`]],
  model3,
  [],

  small[5 Model 4 \ #tag[#sym.plus interaction]],
  model4,
  fig([Figure 2 Model 4 lines for paid work at #r[age 30], age 47 (dashed) and #text(fill: grey)[age 65 (dotted)]], "model4.svg", 8),

  // table 1 across the text and figure columns
  tag[Table 1],
  grid.cell(colspan: 2, {
    model-table
    block(width: wide, note[Each F test compares a model with the one before it; Model 1 is compared with the model that has only an intercept.])
  }),

  // 6 comparison
  small[6 Comparison],
  comparison,
  [],

  // 7 two further readings of Model 3
  small[7 Model 3 \ #tag[Adjusted \ means]],
  adjusted_means,
  {
    group-table
    block(width: col-c, note[Mean self-reported loneliness by main activity. Adjusted: Model 3 at the overall mean hours and age.])
  },

  tag[Standardised coefficients],
  standardised,
  [],

  // 8 and 9, interpretation and limitations
  small[8 Interpretation],
  interpretation,
  [],

  small[9 Limitations],
  limitations,
  [],
)

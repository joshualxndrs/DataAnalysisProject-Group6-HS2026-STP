// Report 2 layout. Run report2.R from this directory first, then compile:
// typst compile --root ../.. --font-path ../../Report/fonts report2.typ
// Replace the bracketed editorial prompts with the group's own full sentences.
// The report is a draft until the comparison table and interpretations are filled.
#import "content.typ": *
#let ink = rgb("#1a1a1a")
#let grey = luma(42%)
#let red = rgb("#ce332b")
#set page(paper: "a4", margin: (x: 19mm, y: 20mm),
  footer: text(font: "ABC Areal Mono", size: 7pt, fill: grey)[
    Group 6 #h(1fr) Data Analysis for Public Policy · ETH Zürich, HS2026 #h(1fr) #context counter(page).display()
  ])
#set text(font: ("ABC Areal", "Arial"), size: 9pt, fill: ink, lang: "en")
#set par(leading: 3pt, spacing: 5pt)
#show raw: set text(font: ("ABC Areal Mono", "Courier New"), size: 0.9em)
#let tag(body) = text(font: "ABC Areal Mono", size: 7pt, fill: grey, body)
#let section(label, body) = grid(columns: (24mm, 1fr), column-gutter: 5mm,
  tag(label), body)
#let prompt(body) = text(fill: grey, style: "italic", body)
#let figure-block(caption, path) = block(above: 5pt, below: 8pt)[
  #text(size: 8pt)[#caption]
  #image(path, width: 100%)
]

#grid(columns: (24mm, 1fr), column-gutter: 5mm,
  tag[Report 2 \ Group 6],
  text(size: 18pt)[Is people's internet use associated with their feeling of loneliness?])
#v(5pt)
#section([Authors], [Gabriele Pizzi, Clara Roth, Ole Handschug, Joshua Silalahi])
#section([Data], [European Social Survey, Round 11, Switzerland, 2023. The four models use the same complete-case sample.])
#section([1 Variables], variables)
#section([2 Model 1], model1)
#figure-block([Figure 1  Loneliness and internet use. Points are jittered; the red line is the Model 1 fit.], "figures/model1.svg")
#section([3 Model 2], model2)
#section([4 Model 3], model3)
#section([5 Model 4], model4)
#figure-block([Figure 2  Model 4 fitted lines at ages 30, 47 and 65, holding activity at paid work. Points are jittered.], "figures/model4.svg")
#section([6 Comparison], comparison)
#section([7 Model 3], further_readings)
#section([8 Interpretation], interpretation)

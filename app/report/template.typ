// WAV station report: pandoc template for the Typst writer.
//
// rmarkdown knits station_report.Rmd to markdown, pandoc turns it into Typst
// using this template, and render_station_report() (src/reports.R) compiles the
// result with the typst CLI. Document-specific values (title, running header)
// are passed in by the Rmd through `#show: report.with(...)`.
//
// Fonts: Red Hat Text (body) and Red Hat Display (headings), UW brand fonts.
// The .ttf files live in report/fonts and are passed to typst with --font-path.
//
// NOTE: this file is a pandoc template, so a literal dollar sign must be
// written as two dollar signs. Avoid Typst math mode here.

// Palette ---------------------------------------------------------------------

#let wav-blue = rgb("#0070b3") // WAV logo blue, 5.2:1 on white
#let wav-cyan = rgb("#06a7e1") // WAV logo light blue (decorative only)
#let wav-green = rgb("#3f9a72") // WAV logo green (decorative only)
#let ink = rgb("#1f2328")
#let ink-2 = rgb("#3d4752") // headings
#let muted = rgb("#5c6670") // header/footer/captions, 5.9:1 on white
#let rule = rgb("#c9d1d9")
#let tint = rgb("#eef5fa") // table header and callout fill

#let body-font = ("Red Hat Text",)
#let display-font = ("Red Hat Display", "Red Hat Text")

// Helpers emitted by pandoc's Typst writer ------------------------------------

#let horizontalrule = line(length: 100%, stroke: 0.5pt + rule)

#show terms.item: it => block(breakable: false)[
  #text(weight: "bold")[#it.term]
  #block(inset: (left: 1.5em, top: -0.4em))[#it.description]
]

// Report building blocks ------------------------------------------------------

// Title block on page 1: logo, program name, report title and station
#let report-title(year: none, station: none, subtitle: none) = {
  grid(
    columns: (1.5in, 1fr),
    column-gutter: 14pt,
    align: horizon,
    image("wav-logo-cobranded.png", alt: "Water Action Volunteers logo", width: 100%),
    {
      set par(spacing: 0.35em)
      text(font: display-font, weight: "bold", size: 24pt, fill: wav-blue)[Water Action Volunteers]
      parbreak()
      text(
        size: 9.5pt,
        fill: muted,
      )[UW–Madison Division of Extension and Wisconsin DNR]
    },
  )
  v(4pt)
  line(length: 100%, stroke: 2pt + gradient.linear(wav-blue, wav-cyan, wav-green))
  v(8pt)
  text(
    font: display-font,
    weight: "semibold",
    size: 11pt,
    fill: wav-green,
    tracking: 0.04em,
  )[#upper[#year Fieldwork Report]]
  {
    show heading: it => block(above: 8pt, below: 8pt, text(
      font: display-font,
      weight: "black",
      size: 20pt,
      fill: ink,
      it.body,
    ))
    heading(level: 1, station)
  }
  if subtitle != none { text(size: 11pt, fill: muted, subtitle) }
  v(4pt)
}

// Two-column list of labels and values (station information)
#let info-list(..pairs) = {
  set text(size: 9.5pt)
  grid(
    columns: (auto, 1fr),
    column-gutter: 12pt,
    row-gutter: 6.5pt,
    ..pairs.pos().map(((k, v)) => (text(fill: muted, k), v)).flatten(),
  )
}

// Highlighted interpretation sentence after a chart
#let callout(body) = block(
  width: 100%,
  fill: tint,
  stroke: (left: 3pt + wav-blue),
  inset: (x: 10pt, y: 8pt),
  radius: (right: 3pt),
  above: 1em,
  breakable: false,
)[#text(weight: "semibold", fill: ink-2)[Interpretation: ]#body]

// A full-width figure
#let fig(src, alt: none) = block(
  width: 100%,
  above: 0.8em,
  below: 0.8em,
  image(src, alt: alt, width: 100%),
)

// One page per measurement: heading, chart, then summary table and text in
// `body`. The chart is scaled down (never below `min-height`) when the table
// and text would otherwise spill onto another page.
#let chart-page(title: none, src: none, alt: none, ratio: 1.4, min-height: 2.6in, body) = {
  pagebreak(weak: true)
  heading(level: 1, title)
  layout(size => {
    let rest = measure(block(width: size.width, body)).height
    // heading above is already placed; gap allows for figure spacing and rounding
    let avail = (size.height - rest - 0.6in - 2.5em).to-absolute()
    let h = calc.max(min-height, calc.min(size.width / ratio, avail))
    block(width: 100%, above: 0.6em, below: 0.8em, align(center, image(src, alt: alt, height: h)))
    body
  })
}

// Document setup --------------------------------------------------------------

#let report(
  title: none,
  header-left: none,
  header-right: none,
  doc,
) = {
  set document(
    title: title,
    author: "Water Action Volunteers, UW-Madison Division of Extension",
    keywords: ("stream monitoring", "water quality", "Wisconsin"),
  )
  set text(font: body-font, size: 10pt, fill: ink, lang: "en", region: "us", hyphenate: false)
  set par(leading: 0.62em, spacing: 0.95em, justify: false)

  set page(
    paper: "us-letter",
    margin: (x: 0.75in, top: 0.85in, bottom: 0.8in),
    header: context {
      if here().page() > 1 {
        set text(size: 8pt, fill: muted)
        grid(
          columns: (1fr, auto),
          column-gutter: 12pt,
          header-left, header-right,
        )
        v(-3pt)
        line(length: 100%, stroke: 0.5pt + rule)
      }
    },
    footer: context {
      set text(size: 8pt, fill: muted)
      grid(
        columns: (1fr, auto),
        [Water Action Volunteers · wav.extension.wisc.edu],
        [Page #counter(page).display() of #counter(page).final().first()],
      )
    },
  )

  // headings
  set heading(numbering: none)
  show heading: set text(font: display-font, fill: ink-2)
  show heading.where(level: 1): it => block(above: 0pt, below: 0.9em, width: 100%, {
    text(size: 17pt, weight: "bold", fill: wav-blue, it.body)
    v(-0.45em)
    line(length: 100%, stroke: 0.75pt + rule)
  })
  show heading.where(level: 2): set text(size: 12.5pt, weight: "bold")
  show heading.where(level: 2): set block(above: 1.3em, below: 0.65em)

  // lists
  set list(indent: 0.5em, body-indent: 0.6em, spacing: 0.75em, marker: text(fill: wav-blue)[•])

  // links
  show link: set text(fill: wav-blue)
  show link: underline.with(stroke: 0.5pt + wav-blue.lighten(40%), offset: 2pt)

  // tables (from kable via pandoc)
  set table(
    inset: (x: 5pt, y: 4pt),
    stroke: (_, y) => if y == 0 { (bottom: 0.8pt + ink-2) } else { (bottom: 0.4pt + rule) },
    fill: (_, y) => if y == 0 { tint },
  )
  show table: set text(size: 8.5pt, number-type: "lining")
  show table.cell.where(y: 0): set text(weight: "semibold", fill: ink-2)
  show table.cell.where(y: 0): set par(leading: 0.45em)
  show figure.where(kind: table): set figure.caption(position: top)
  show figure.where(kind: table): set block(breakable: true)
  show figure: set block(above: 1em, below: 1em)
  show figure.caption: set text(size: 9pt, weight: "semibold", fill: ink-2)
  show figure.caption: set align(left)

  doc
}

// Pandoc template START >>>
$if(smart)$
$else$
#set smartquote(enabled: false)

$endif$
$for(header-includes)$
$header-includes$

$endfor$
$for(include-before)$
$include-before$

$endfor$
$body$
$for(include-after)$

$include-after$
$endfor$
// <<< END pandoc template

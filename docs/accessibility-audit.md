# Accessibility Audit & Remediation Log

**Project:** WAV Stream Monitoring Data Dashboard (R Shiny) and station PDF reports
**Branch:** `accessibility-audit`
**Started:** 2026-11-19
**Standard:** WCAG 2.1 Level AA

## Why WCAG 2.1 AA

- The [UW–Madison Digital Accessibility policy](https://digitalaccessibility.wisc.edu/ada-rule-extension/) and the [UW System policy](https://www.wisconsin.edu/uw-policies/uw-system-administrative-policies/accessibility-of-web-content-and-mobile-applications/accessibility-of-web-content-and-mobile-applications-guidance/) both require WCAG 2.1 Level AA. UW–Madison Extension follows the campus policy.
- On 2026-04-20, DOJ moved the ADA Title II digital accessibility compliance date from 2026-04-24 to **2027-04-26**. UW–Madison's formal enforcement starts on that date, but the Office of Compliance already acts on complaints. Both downloadable PDFs and the web app are in scope.

> TODO (owner): confirm with Extension Communications whether Extension has its own accessibility checklist on top of campus policy (for example, rules for brand colors or PDF documents). Neither turned up in the public guidance, so this audit uses campus policy plus WCAG 2.1 AA.

---

## Method

| Check | Tool / approach |
|---|---|
| Automated rules | **axe-core 4.10** run in headless Chrome (via `chromote`) against the running app, across 11 UI states (initial load plus every tab in both tab sets), with WCAG 2.0/2.1/2.2 A and AA and best-practice tags |
| Keyboard | Scripted Tab-order walk; focus visibility checked with computed `outline`; activation of the custom controls; focus kept after state changes |
| Screen reader semantics | Accessible names, roles, live regions, and heading outline, inspected in the DOM |
| Color | Contrast ratios computed for every theme and caption color (WCAG relative luminance) |
| Code review | Manual review of every UI module, the plot helpers, and the report Rmd |
| PDF | `pdfinfo` (tagging and metadata), visual review of the rendered pages, and inspection of the generated LaTeX (later Typst) source |

Automated tools catch roughly 30–40% of WCAG issues, so most of the findings below come from manual review.

The audit scripts aren't committed. They used dev-only packages (`chromote`, `pdftools`) kept outside the renv library. The report render harness *is* committed: `app/test/render_test_report.R`.

---

## Results summary

| | Before | After |
|---|---|---|
| axe-core violations (distinct rules) | **9** (color-contrast ×12 nodes, html-has-lang, label ×2 critical, page-has-heading-one, region ×7, heading-order, empty-table-header, aria-allowed-role, presentation-role-conflict) | **0** across all 11 states |
| Keyboard-operable "Select station" buttons | 0 (they were `<a onclick>` with no `href`, so not focusable) | All |
| Plot download buttons keyboard-operable | No | Yes |
| Charts with a text alternative | 0 | All plotly charts (`role="img"` plus a description that points to the data table) |
| PDF title / language / author metadata | None | Yes |
| PDF figure alt text | None | All figures |
| PDF structure tagging | Untagged | **Tagged PDF/UA-1** via Typst, checked by typst at compile time (headings, tables with header rows, lists, figures with alt text, `en-US`). Falls back to a tagged PDF without the UA-1 claim, or untagged with typst < 0.14 (see [PDF reports](#pdf-reports)) |

---

## Web app findings & fixes

Status: ✅ fixed · ⚠️ partially fixed / mitigated · ⏳ open

### Perceivable

| # | WCAG | Finding | Fix | Status |
|---|---|---|---|---|
| W1 | 1.4.3 | Flatly theme link color `#18bc9c` was 2.4:1 on white and 2.1:1 on the gray wells. | `bs_theme(link-color = "#11745a")`, a darker WAV teal (5.7:1 on white, 5.0:1 on wells). | ✅ |
| W2 | 1.4.3 | Default/secondary buttons used white on `#95a5a6` (2.6:1): Zoom, Select, Clear list, Download plot. | `bs_theme(secondary = "#5d6d6e")` (5.4:1). | ✅ |
| W3 | 1.4.3, 1.4.1 | `colorize()` drew caption words in the plot colors: orange 2.0:1, deepskyblue 2.1:1, lightsteelblue 1.8:1, gold 1.4:1. | `colorize()` now shows a color swatch followed by the word in normal dark text. Meaning still comes through the color *name*. | ✅ |
| W4 | 1.4.3 | Footer text `grey` was 3.9:1; the error notice `red` on pink was 3.4:1. | Footer is now `#595959` (7:1); notices use `#b00020` / `#1e6b1e`. | ✅ |
| W5 | 1.4.1 | Map station types were shown by marker color only. The only key was colored words in the text above the map. | Added a Leaflet legend ("Station type") in station-type mode. Station type is also listed in the station details. | ✅ |
| W6 | 1.1.1 | Plotly charts are SVG with no text alternative. | New `plotly_a11y()` helper sets `role="img"` and a data-driven `aria-label` (station, year, ranges, and the phosphorus interpretation), and points to the equivalent table. Landscape pie charts list every class and percentage. | ✅ |
| W7 | 1.1.1 | WAV logo `<img>` had no `alt`. | Added `alt="Water Action Volunteers logo. Visit the WAV website."` | ✅ |
| W8 | 1.1.1 | Leaflet pin markers were focusable `<img alt="">`. | Added `alt` ("Station 123", "Selected station 123"). | ✅ |
| W9 | 1.3.1 | No `<h1>`, and heading levels skipped (h2 → h4). | The page title is the single `h1`. Tab headings are h2/h3/h4, with visual size kept via Bootstrap `.h3`/`.h4` classes. Markdown headings were promoted one level. | ✅ |
| W10 | 1.3.1 | Several inputs were labelled by a separate `<div>`/`<strong>` that wasn't connected to the input: year buttons, "Show data for", "Show observations in", temperature units, annotations, landscape scale, "Stations with data from", station selector, measure dropdown. | All now use the input's real `label` (visually hidden where the design has no visible label). An `.inline-label` CSS class keeps the side-by-side layout. | ✅ |
| W11 | 1.3.1 | No landmarks; content was outside regions. | Added `<main>`, labelled `<nav>` in the header, labelled `<section>`s for station selection and data, and labelled regions for the map and map options. Replaced `sidebarLayout()`, which emits an invalid `<form role="complementary">`. | ✅ |
| W12 | 1.3.1 | The recent-stations table had empty header cells (arrow and row-number columns). Emoji ✅/❌ are read inconsistently. | Columns are now labelled ("Current"), row names are removed, and icons are `aria-hidden` with "Yes"/"No"/"Current station" as visually hidden text. | ✅ |
| W13 | 3.1.1 | `<html>` had no `lang`. | `fluidPage(lang = "en")`. | ✅ |

### Operable

| # | WCAG | Finding | Fix | Status |
|---|---|---|---|---|
| W14 | 2.1.1 | "Select" station buttons (Recent and Station Lists tables) were `<a onclick>` with no `href`, so keyboard users couldn't reach them. | New `build_stn_select_btn()` renders a `<button>` with a unique name ("Select station 33223: Yellow River - 17th St"). | ✅ |
| W15 | 2.1.1 | "Download plot" was also `<a onclick>` with no `href`. | Now a `<button>`. | ✅ |
| W16 | 2.1.1 | The notice and report-error close controls were `<div onclick>`. The "Toggle watersheds" and "Hide my location" links in the map popup had no `href`. | Changed to `<button>`s with `aria-label`s. | ✅ |
| W17 | 2.4.1 | No way to bypass the header. | Added a "Skip to main content" link as the first tab stop. | ✅ |
| W18 | 2.4.7 | The accordion focus ring was `rgba(0,0,0,.1)` (invisible), and the white header links had no visible focus. | Global two-tone `:focus-visible` outline (3px dark plus a white halo), inverted on the red header. Verified on every tab stop. | ✅ |
| W19 | 2.4.3 | The bookmark button was re-rendered by `renderUI` on every press, so keyboard focus jumped to the top of the page. | The button is static now. Server code toggles its class, `aria-pressed`, and title. | ✅ |
| W20 | 2.4.4 | Link text "click here" / "Click here". | Changed to "show watershed boundaries on the map" and "NLCD land cover class legend and descriptions". | ✅ |
| W21 | 2.1.1 | **The map itself requires a pointer**: circle markers are SVG paths and aren't focusable. | Mitigated, as the WCAG equivalent-alternative approach allows: every station can be selected with the station selector (searchable), the Station Lists tab, the prev/next/random buttons, and the Recent tab. A screen-reader description on the map region says so. Leaflet's own controls (zoom, layers, pan with arrow keys) are keyboard operable, and the easy-buttons and layers toggle now have accessible names. | ⚠️ |
| W22 | 2.5.3 / 4.1.2 | Icon-only buttons (prev/next/random/bookmark, the map easy-buttons, the layers toggle) were named only by `title` or not at all. | Added `aria-label`s, plus `aria-hidden` on the icons. | ✅ |
| W23 | 2.3.3 (AAA, best practice) | Accordion and other animations ignored reduced-motion settings. | Added a `prefers-reduced-motion` CSS rule that disables transitions and smooth scrolling. (The first version also shortened `animation-duration`, which made infinite loading spinners spin extremely fast. See R1.) | ✅ |

### Understandable / Robust

| # | WCAG | Finding | Fix | Status |
|---|---|---|---|---|
| W24 | 4.1.3 | Station changes, filter counts, and report progress were visual only. | A polite live region (`#sr-announcer`) announces "Selected station …". The "Showing N of M stations" count is a live region. Report generation announces "Creating…" and "Downloaded". The URL notice uses `role="status"`/`"alert"`. | ✅ |
| W25 | 3.2.5 (AAA) / G201 | External links open new tabs without warning. | `scripts.js` appends visually hidden "(opens in new tab)" text and `rel="noopener"` to every `target=_blank` link, including links in dynamically rendered and markdown content. | ✅ |
| W26 | 4.1.2 | The bookmark toggle state was conveyed only by a gold background. | Added `aria-pressed`. | ✅ |
| W27 | 3.3.2 | The thermistor help text said to use the plotly camera icon, but the modebar is disabled. | Text now points to the "Download plot" button. Also fixed the typo "because exposed". | ✅ |

### Baseline data table redesign (December 2026)

The baseline table on the Baseline Data tab was rebuilt after the audit (section headings, source icons, validation badges, a "Data validation" panel). On 2026-12-22 axe-core 4.10 was run on both views with both accordion panels open (station 10058986, 2024): **0 violations** after fixing W33. The DOM text of badge and macroinvertebrate cells was checked, and the table was walked with the keyboard. A real screen-reader pass is still open (L7).

| # | WCAG | Design | Status |
|---|---|---|---|
| W28 | 1.3.1 | Sections are real table structure. In the "Columns" view (one row per parameter) each section is a RowGroup row, a `<th scope="row" colspan>`. In the "Rows" view (one row per visit) sections are a first header row of `<th colspan>` cells above the column labels. | ✅ (DOM checked) |
| W29 | 1.1.1, 1.3.1 | Icons carry text: the source icons (volunteer, SWIMS, dashboard) and the macroinvertebrate check or dash are `aria-hidden` with the same words as visually hidden text ("Found", "Not found"). | ✅ (DOM checked: a flagged cell's text is "120 cm (note: …)", a macroinvertebrate cell's is "Not found") |
| W30 | 1.4.1, 1.4.11 | Validation badges aren't color only: "!" means changed or removed and "?" means unusual or incomplete. Badge glyph and border contrast: `#a14800` on `#fde3c8` is 4.9:1, `#7a5c00` on `#fff3c4` is 5.6:1. | ✅ (contrast computed) |
| W31 | 1.3.1, 2.1.1 | Badge notes are in the hover text (`title`) on the badge, which is mouse only. Screen readers get the note as visually hidden text after the badge ("(note: …)"). Keyboard users get the same notes as text in the "Data validation (n issues)" accordion panel below the table, with links to each fieldwork on SWIMS. | ⚠️ (equivalent alternative) |
| W32 | 1.3.1, 2.1.1 | Column descriptions are hover text on the column labels, which is mouse only. The same descriptions are listed as text in the "Column definitions" accordion panel. | ⚠️ (equivalent alternative) |
| W33 | 2.1.1 (axe `scrollable-region-focusable`) | The "Column definitions" glossary scrolls (max height 500px) but had nothing focusable, so keyboard users couldn't scroll it. | The scroll container (now in `html_table()`, also used for the validation notes) has `tabindex="0"`, `role="region"` and `aria-label="Column definitions"`. | ✅ |
| W34 | 2.4.7, 1.3.2 | In tables that scroll sideways, tabbing through the sortable column headers scrolled the header row but not the body, so the columns no longer lined up under their headers (Rows view: header at 2,150px, body at 0px after 20 tabs). | `scripts.js` keeps the body's `scrollLeft` in step when a header cell gets focus. Applies to every DataTable with `scrollX`. Verified: the positions match. | ✅ |

### Known limitations / open items (web)

| # | Item | Notes |
|---|---|---|
| L1 | ⏳ Plotly legend toggles and hover tooltips are mouse-only. | They're supplementary: the same data is in the summary and data tables. The `role="img"` description covers the chart. Revisit if plotly adds keyboard legend support. |
| L2 | ⏳ DataTables: wide tables scroll horizontally (1.4.10 Reflow at 320px). | Allowed for data tables under the 1.4.10 exception for content that needs two-dimensional layout. The FixedColumns extension keeps the first column visible. |
| L3 | ⏳ Map circle-marker colors against the basemap (1.4.11 non-text contrast). | Markers have a black outline. Color isn't the only cue (legend plus station details), but some basemaps reduce contrast. Consider a thicker outline. |
| L4 | ⏳ Manual screen-reader pass. | Semantics were verified in the DOM. A full pass with NVDA + Chrome and VoiceOver + Safari is still recommended before sign-off. |
| L5 | ⏳ 200% zoom / text-spacing pass. | No fixed-height text containers were found in code review. Still needs a visual check. |
| L6 | ⏳ Google Analytics (`gtag`). | Not an accessibility issue, but check that the privacy notice requirements in campus policy are met. |
| L7 | ⏳ Screen-reader pass on the redesigned baseline table. | axe and keyboard checks are done (W28–W34). Still to do: listen with NVDA or VoiceOver to the section rows, badges and macroinvertebrate cells, and check whether the "Rows" view's section header cells need `scope="colgroup"` (axe doesn't flag them). The Rows view has one tab stop per sortable column header (about 40 before the panels). That's standard DataTables behavior, but slow to get past. |

---

## PDF reports

### Findings (before)

`pdfinfo` on a sample report (station 413814, 2025):

```
Tagged: no      Metadata Stream: no     PDF version: 1.7    (no Title / Author / Lang)
```

| # | Requirement | Finding | Fix | Status |
|---|---|---|---|---|
| P1 | PDF/UA structure, WCAG 1.3.1 | Untagged PDF: no headings, lists, tables, or reading order for assistive technology. | Reports are rendered with **Typst**, which tags the PDF (headings, lists, tables with `table.header` rows, figures, reading order; page headers and footers are artifacts). `render_station_report()` (in `src/reports.R`) compiles with `--pdf-standard ua-1` and, if that check fails, compiles again without it. (First fixed with LuaLaTeX tagging, replaced by Typst on 2026-11-29.) | ✅ local · ⏳ production (needs typst 0.14+, see P1 notes) |
| P2 | 1.1.1 | Figures (header logo, location map, 8 plot types) had no alt text. | `report_fig()` and `chart_page_start()` include each figure with `image(alt: …)`; the logo has alt text too. Alt text is generated from the data (date ranges, min–max values, phosphorus median and CI) and points to the summary table that follows. | ✅ |
| P3 | 2.4.2 / PDF/UA | No document title; viewers showed the file name. | `template.typ` sets the document title (from the Rmd), author and keywords. | ✅ verified with `pdfinfo` |
| P4 | 1.4.1 | The air vs water temperature plot used color only (orange vs lightsteelblue, which also had low contrast). | Shapes are now circle vs triangle, and water is drawn in `steelblue`. | ✅ |
| P5 | 3.1.1 | No document language. | `set text(lang: "en", region: "us")` in `template.typ`. | ✅ |

### P1 notes: Typst rendering (replaced LaTeX on 2026-11-29)

The reports were first made accessible with LuaLaTeX tagging, which needed TeX Live 2025+ on the server (a request went to DoIT on 2026-11-19). They're now rendered with **Typst**, so the server doesn't need LaTeX:

- `render_station_report()` knits the Rmd, pandoc converts it to Typst with `app/report/template.typ`, and the typst CLI compiles the PDF with the fonts in `app/report/fonts` (Red Hat Text and Red Hat Display, the UW brand fonts).
- **Typst ≥ 0.14** tags PDFs by default. The report is compiled with `--pdf-standard ua-1`, which makes typst *check* PDF/UA-1 rules (document title, alt text on every image, language, no links in page artifacts) and fail if any is broken. If that check fails, the app logs the reason and compiles again without the standard, so a report is always produced. Typst older than 0.14 gives untagged PDFs.
- **Where typst comes from:** `find_typst()` checks `TYPST_PATH`, then `typst` on the PATH, then the copy bundled with Quarto (`QUARTO_PATH`, `quarto` on the PATH, or `/opt/quarto/*/bin/quarto`, which is where Posit Connect installs it). On a Connect server that means a Quarto release that bundles typst 0.14 or newer (check with `quarto typst --version`). The app logs `Using typst <version>: <path>` on the first report.
- **Local status: ✅ verified 2026-11-29** with typst 0.15.1 (bundled with Quarto 1.10): `render_test_report.R` prints `PDF/UA-1: TRUE` for four stations, and `pdfinfo` shows `Tagged: yes`, a title and an author. Rendering a full report takes about 12 s (vs about 30 s with LuaLaTeX).
- **Validate** with [veraPDF](https://verapdf.org/) (PDF/UA-1 profile) or PAC, and spot-check with a screen reader. Neither was available in this session.

---

## Bugs found during the audit (fixed)

| # | Where | Bug | Impact |
|---|---|---|---|
| B1 | `global.R` `get_phos_exceedance_text()` | The function ended on `if (n < 6) {…}`, so it **returned NULL whenever ≥ 6 samples** were collected. | The phosphorus interpretation was missing from the Nutrient tab *and* from PDF reports for every properly sampled station. |
| B2 | `src/reports.R` `build_report_baseline_table()` | `\n` was inserted into column names, which broke the markdown pipe table. | **The "Baseline stream monitoring measurements" table printed as raw `\|...\|` text** in every PDF report. |
| B3 | `src/reports.R` `build_report_fieldwork_comments()` | `gsub(..., .)` used the magrittr `.` inside a native `\|>` pipe. | **The "Additional fieldwork details" section printed `Error: object '.' not found`** in every report. |
| B4 | same | `na.omit(com1, com2)`: the second argument is ignored. | `additional_comments` never appeared. |
| B5 | `server.R` startup | A `?stn=` bookmark for a station without data in the 4 default map years was filtered out, so no station loaded. | **722 of 1,539 stations (47%) couldn't be opened from a shared or bookmarked link.** The year filter now widens automatically. |
| B6 | `server.R` | The bad-URL notice used the undefined variable `query`. | Visiting with an invalid `?stn=` errored instead of showing the notice. |
| B7 | `global.R` `set_page_title()` | The station name was injected into single-quoted JS. | 29 stations with `'` in their names (e.g. "US 300' of CTH 95") silently failed to update the page title. |
| B8 | `src/3.5__stn_report.R` | Report error messages were injected into single-quoted JS and set with `innerHTML`. | Error messages with quotes broke, and there was HTML injection from error text. Now uses JSON-encoding + `textContent`. |
| B9 | `src/2.3__station_list.R` | KML/GeoJSON downloads used `StationId`/`Longitude` columns that no longer exist (`clean_names()` is commented out). | **The KML and GeoJSON station-list downloads errored.** |
| B10 | nutrient and thermistor tabs | `downloadHandler(filename = sprintf(...))` was a value, not a function: a promise forced once and then reused. | After the first download, CSV filenames kept the first station's ID and year. |
| B11 | `src/1.1__map.R` | `between()` was called on `input$map_bounds` before the map rendered (NULL → `logical(0)` → `if` error). | Possible error on a fast station change at startup. Now `req()`'d. |
| B12 | `src/plotly.R` `macro_add_missing_years()` | Hard-coded `2015:2025`. | Years after 2025 with no sample weren't shown as gaps. |
| B13 | `src/plotly.R` nutrient plot | The legend said "Lower/Upper **90%** CI"; text everywhere else says 80%. | Inconsistent labelling. The label now says 80%. |
| B16 | `global.R` `get_phos_estimate()` | **The "80%" phosphorus CI was actually a 60% CI.** A two-sided interval used `qt(0.80, df)`; an 80% interval needs `qt(0.90, df)`. Fixed by owner decision (2026-11-19). | Intervals were too narrow, so stations were labelled "clearly exceeds/meets" too often. With the fix, **233 of 2,075 nutrient station-years (11%) change interpretation**: 145 from "clearly exceed" and 88 from "clearly meet" move to the "may exceed / may meet" categories. Example (n = 6): 0.0359–0.0504 becomes 0.0324–0.0558. |
| B17 | `src/3.4__watershed_info.R` | Used `case_match()`, deprecated in dplyr 1.2. | Replaced with `recode_values()` (same `from ~ to` syntax). Verified identical output. |
| B14 | `src/reports.R` `build_report_summary()` | "Report downloaded on …" was only added when baseline data existed. | Missing date on nutrient-only and thermistor-only reports. |
| B15 | `src/reports.R` | `build_link()` ignored its `title` argument (always used `href`). | Minor. |

## Questions for the owner (not changed)

| # | Question |
|---|---|
| ~~Q1~~ | ~~Phosphorus CI is 60%, not 80%.~~ **Resolved:** switched to `qt(0.90)` (see B16). Consider a CHANGELOG entry, since published interpretations change for 11% of station-years. |
| Q2 | Are the new link teal (`#11745a`) and button gray (`#5d6d6e`) acceptable under Extension brand guidance? Both pass AA. |

## Structural improvements (suggested, not done)

- **Map circle-marker edges look soft.** This was confirmed as *pre-existing*: `main` and this branch render pixel-identical markers. The cause is the 0.5 px black outline (`weight = 0.5`) on radius 4–8 SVG circles, which anti-aliases across partial pixels. Options: `weight = 1` with a softer outline color (e.g. `#333`), or slightly larger radii.
- **Server-side selectize** for the 1,539-station `selectInput` (Shiny warns about it at runtime). It would speed up load and the selectize a11y plugin.
- **Report table widths:** pandoc's relative column widths wrap short dates ("May / 25"). Consider `kableExtra`/explicit column specs.
- **`test/test_station_report.R`** uses old function names (`buildReportSummary`, `makeReportPlots`…) and no longer runs. `test/render_test_report.R` replaces its rendering use.
- Add the axe-core check to a repeatable script or CI job (for example `shinytest2` + `axe-core`) so regressions are caught.

---

## Work log

**2026-11-19**
- Created branch `accessibility-audit`.
- Reviewed all UI modules, plot helpers, and the report Rmd.
- Baseline axe-core scan: 9 rule violations. Rendered a baseline PDF: untagged, no metadata, and 3 broken sections found (B1–B3).
- Implemented web fixes W1–W27, then re-ran axe: 0 violations in all 11 states. Scripted keyboard checks confirmed:
  - The skip link is the first tab stop.
  - Every stop shows a 3px focus outline.
  - "Select" buttons are reachable buttons with unique names and select the station.
  - The bookmark toggle keeps focus and updates `aria-pressed`.
  - Selections are announced through the live region.
  - All radio groups have accessible names.
- Fixed bugs B1–B15 and verified B1–B5, B7, and B9 directly. Before/after PDFs were compared visually.
- PDF:
  - Added metadata, alt text, table header tagging, and the tagged-render-with-fallback path.
  - Installed MiKTeX `pdfmanagement` (owner approved). The local tagged build is blocked by older `tagpdf`/`latex-lab`. Updating MiKTeX packages beyond the approved one was not done; the owner needs to update.
  - Verified the untagged fallback output and the generated tagged `.tex`.

**2026-11-19 (round 2, after owner review)**
- **R1 (regression, fixed):** loading spinners "spun wildly". The cause was my `prefers-reduced-motion` rule setting `animation-duration: 0.01ms`. On a machine with OS animations reduced, infinite spinner animations then ran at extreme speed. The rule now only disables transitions and smooth scrolling.
- **Replaced shinycssloaders with native Shiny busy indicators:** `useBusyIndicators(spinners = TRUE, pulse = TRUE)` and `busyIndicatorOptions(spinner_color = "#30a67d")`. Removed `with_spinner()` and all its uses. Ran `renv::snapshot()` to drop `shinycssloaders` from `app/renv.lock`; this also recorded R 4.6.2, the local R version. Verified with emulated reduced motion: the indicators use 0.25 s fade-ins with normal timing.
- **R2 (regression, fixed):** the Macroinvertebrate plot errored with "NA/NaN argument". My B12 fix computed `max(c(df$year, ...))`, which included the `NA` year of the "All time" column. Added `na.rm = TRUE`. Verified both macro modes for 10 stations, and all 4 baseline plot types in the browser for 2 stations.
- **Phosphorus CI switched to a true two-sided 80% interval (B16).**
- **`case_match()` → `recode_values()` (B17).**
- **Bold text:** no WCAG requirement calls for heavier text. Two things got bolder in round 1. The page title became an `h1`, which the CSS gives weight 700 (it was an `h2` at 600); that is now set back to 600. And several input labels that used to be plain or italic text ("Choose year:", "Landscape scale:") are now real `<label>`s, which use the theme's `.control-label` weight of 600. That's needed for the labels to be programmatic, but the weight is just styling and can be reduced if preferred.
- **Map marker anti-aliasing:** pre-existing, not caused by this work (see Structural improvements).
- **Two more contrast issues** found with a station that has every data type:
  - Red/teal words in `md/nutrient_info.md` now use swatches.
  - Flatly's teal on secondary `nav-tabs` (the thermistor data tables) now uses the accessible link color.
  - Re-scanned stations 683299 and 413814 across 15 states each (all tabs plus all 4 baseline plot types): **0 violations, no Shiny output errors.**
- Root `.gitignore` ignores `*.*`; added `!docs/*.md` so this log can be committed.

**2026-11-19 (round 3)**
- Owner updated MiKTeX, and tagged PDF rendering now works locally. Independently re-rendered station 413814 / 2025 and verified the structure tree (see P1 notes).
- Committed on `accessibility-audit` and merged to `main` (owner request). **Before deploying:** ask DoIT about TeX Live on connect.doit.wisc.edu. Until it supports tagging, production reports use the untagged fallback.

**2026-11-19 (round 4: production failure)**
- **R3 (regression, fixed):** report downloads failed on Connect. Both attempts errored with `Package babel Error: You haven't specified a language option`.
  - Cause: I had put `lang: en-US` in the Rmd YAML, which makes pandoc load `babel` in *both* the tagged and the untagged render. The server's TeX lacks `babel-english`, so the "safety net" had a new dependency. MiKTeX's auto-install hid this locally.
  - Fix: `lang` now goes only into the tagged-mode metadata file. The untagged render is back to the original package set. The PDF language for untagged renders is set with `\AddToHook{package/hyperref/after}{\hypersetup{pdflang=en-US}}`, guarded by `\ifdefined\AddToHook` so very old LaTeX ignores it. (An `\AtBeginDocument` version ran too late for hyperref to write `/Lang`.)
  - Verified: the untagged `.tex` contains no babel and no `\DocumentMetadata`, and the PDF has `/Lang(en-US)` plus title metadata. The tagged render still works (`Tagged: yes`, PDF 2.0, `/Lang (en-US)`).
- Added the `WAV_PDF_TAGGING` env var kill switch and the `LaTeX setup:` diagnostic log line.
- Hardened `report_fig()` to use `pdf()` when R lacks cairo support.
- **Lesson:** anything the fallback depends on must be tested on the target server's TeX (or a minimal TinyTeX), not only on a machine that auto-installs packages.

**2026-12-22 (baseline table redesign)**
- Documented the redesigned baseline data table (W28–W32) and computed the badge contrast.
- Ran axe-core 4.10 through `chromote` against the running app (station 10058986, 2024) in both table views with both accordion panels open. 1 violation (W33, the glossary's scroll region), fixed. Re-run: 0 violations.
- Keyboard walk: the download links, view buttons, sortable headers, fieldwork links, accordion buttons and validation table are all reachable, with the 3px focus outline. Found and fixed W34 (header and body scroll out of step).
- Badges and macroinvertebrate icons aren't focusable, as intended: their notes are in the "Data validation" panel.

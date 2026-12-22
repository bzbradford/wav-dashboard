# WAV Dashboard

R Shiny dashboard for Water Action Volunteers (WAV) stream monitoring data, run by UW-Madison Division of Extension. Volunteers submit data to the Wisconsin DNR's SWIMS database; this repo pulls SWIMS exports, validates and reshapes them, and serves them in the app (deployed on Posit Connect at connect.doit.wisc.edu/wav-dashboard).

## Layout

- `data prep/`: SWIMS exports → clean CSVs. Main script `data_prep.R`, helpers in `functions.R`. Raw SWIMS query exports go in `data prep/swims/*.xlsx`.
- `data prep/data-validation/`: volunteer data-quality follow-up (issue catalog, email drafts).
- `data/`: outputs of the prep scripts that the app reads (`baseline_data.csv`, `baseline_flags.csv`, `stn_list.csv`, `tp_data.csv`, `macro_*.csv`, `therm_*`, `shp/*.fgb`).
- `app/`: the Shiny app. `setup.R` loads `../data`, does the slow preprocessing and saves `.RData`; `global.R`, `server.R`, `ui.R`, modules in `src/`. Uses renv. Release notes go in `app/CHANGELOG.md`.
- `landcover/`, `thermistors/`: separate R projects that also write into `data/`.
- `docs/accessibility-audit.md`: WCAG 2.1 AA audit of the app.

Each subfolder is its own RStudio/Positron project, so scripts use paths relative to that folder (eg `data_prep.R` writes `../data/...` via `data_dir()`).

## Pipeline

1. Drop new SWIMS exports into `data prep/swims/`, set `MAX_DATE` at the top of `data_prep.R` (and in `app/setup.R`), then source `data_prep.R`.
2. `data_prep.R` writes straight into `../data/`. Those files are gitignored, so overwriting them can't be undone. Don't run the whole script just to test something. Instead, load `data prep/.RData` (a saved workspace from the last full run) and run only the section you changed, with `data_dir()` pointed at a scratch folder.
3. Run `app/setup.R` to rebuild the app's `.RData`, then run or deploy the app. Deploying new app code with old data can fail, so run the steps in this order.

`app/baseline_columns.csv` is the contract between `baseline_data.csv` and the app. It has one row per column, in table order, with `label`, `section`, `source` (volunteer, swims, dashboard or station: shown as an icon), `show` (FALSE = downloads only), `units` and `description` (hover text and the "Column definitions" glossary). Blank cells get defaults. `read_col_dict()` in `setup.R` checks it against the data and stops with every problem listed, so when `data_prep.R` adds, drops or renames a column, update this file too. `data_prep.R` also writes `baseline_flags.csv` (fsn, col, status, msg: one row per cell with a validation note), which the app uses for the badges in its table and the "Data validation" panel.

## Data validation (`data_prep.R`, "Data validation" section)

- Rules are in the `validation_rules` tribble and applied by `validate_measures()` in `functions.R`. `min`/`max` is the expected range (outside it the value is kept but flagged). `hard_min`/`hard_max` is the physically possible range (outside it the value is removed). `zero_ok` says whether exactly 0 is acceptable. `fix` is an automatic correction applied first and then re-checked: `f_to_c`, `ms_to_us`, `cap_tube` (transparency capped at the tube length; text like ">120" or "clear" is read as the tube length by `tube_text()`), or `am_to_pm` (`start_hour` before 5 AM is moved to PM, since SWIMS fills in AM).
- It runs in two passes. Measured values are cleaned first, including each transparency trial (`transparency_rep1`/`rep2`). Then `transparency` is the mean of the cleaned trials, and `calc_do_*` (DO saturation consistency, from the APHA equation) is computed from the cleaned temperature and DO, and checked.
- A 12:00:00 AM start time is SWIMS's blank and is treated as not recorded. The cleaned start time is exported as `time` (text, eg "9:30 AM").
- Each fieldwork gets a `data_validation` message string, which the app shows in its table.
- The "Validation report" section writes `data-validation/validation_issues.csv` (one row per volunteer-fixable problem, in plain language, with SWIMS links) and `data-validation/dropped_fieldwork.csv` (for staff). Derived fields are merged so one mistake appears once: streamflow comes from entered or corrected flow, and DO checks become a single "do_consistency" issue. "NaN" or "Infinity" in a field SWIMS calculates means inputs are missing, so it's reported as `flow_calculation` with the missing inputs named. Blank float times are accepted when average depth is under 4 inches (`NO_FLOAT_MAX_DEPTH_FT`), too shallow to float a ball.
- Each time `validation_issues.csv` changes, `data_prep.R` also saves a dated copy in `data-validation/history/`, to track how many issues volunteers fix. `data-validation/issue_progress.R` compares two snapshots (default: the latest two), matching issues on fsn + measure, and prints resolved/edited/unchanged/new counts overall and by measure, year, group, whether the issue was drafted into an email (`drafted_log.csv`), and across all snapshots. The December 2026 checks (start time, transparency per trial) took the count from about 2,500 to 3,700 issues, and transparency issues moved from `transparency` to `transparency_rep1`/`rep2`. A comparison across that change shows a one-off jump in "new" issues (and transparency as resolved plus new), and the 6 transparency issues drafted before it no longer match `drafted_log.csv`.
- `data-validation/volunteer_emails.R` turns the issues CSV into one email per monitoring group (`group_seq_no`), addressed to the members' emails from `swims/wav_all_ip_groups.xlsx`. Sourcing it asks whether to skip issues already drafted (`drafted_log.csv`), always writes and opens a preview (HTML page plus summary CSVs), then asks whether to create the drafts in Outlook through Microsoft365R.
- The emails are sent by Katy Bradford (WAV program manager) from her own work mailbox. Microsoft365R works there, but drafting into the shared WAV mailbox gives a 403 error.

## Environment and conventions

- Windows. Use R 4.6.2: `C:/Users/quack/AppData/Local/Programs/R/R-4.6.2/bin/Rscript.exe`. The `Rscript` on PATH is an old R 3.0.1 and won't load the tidyverse.
- Code style: tidyverse with the native pipe `|>`. Formatted with Air, which column-aligns `tribble()` calls. Interactive checks go in `if (FALSE) { ... }` blocks.
- SWIMS links: `swims_fw_url()`/`swims_stn_url()` (plus `*_link()` HTML versions) are in `data_prep.R`. The app has its own copy of the `*_link()` functions in `app/global.R`.
- Dates and times: SWIMS exports local (Central) time with no time zone, and one hour late during daylight saving time. Read them with `swims_time()` in `functions.R`, never as UTC.
- Downloads: the app writes CSVs with `write_download_csv()` (`app/global.R`), which adds a UTF-8 byte order mark so Excel shows °C and µS/cm, and converts date-times to Wisconsin time.
- `.gitignore` ignores every file with an extension except `*.R`, `*.Rproj`, `docs/*.md` and this file, so data and CSVs aren't tracked. `app/.gitignore` undoes that inside `app/` (`!*.*`), so every app file is tracked unless `app/.gitignore` lists it (`.RData`, `tmp`, ...). Elsewhere, a new non-R file has to be force-added or given its own `!` rule. `submitter_list.csv` and the `data-validation/` outputs contain volunteer names and emails: don't commit them or send them to outside services.
- `fsn` = SWIMS fieldwork_seq_no, one fieldwork event (station visit). The app renames it to `fieldwork_seq_no`.

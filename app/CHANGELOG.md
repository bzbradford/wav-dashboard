**Dec 2026**

- Fix visit dates and times. SWIMS exports times without a time zone (and one hour late during daylight saving time), and they were being shifted 5-6 hours earlier, so about 800 visits (2.6%) showed up a day early. Start times now peak at 9-10 AM as expected
- Add a start time check: SWIMS fills in AM when the hour is picked, so start times before 5 AM are changed to PM and noted in the data_validation column, times after 10 PM are flagged, and a 12:00 AM start (SWIMS's blank) is treated as not recorded. The baseline data now has a `time` column
- Transparency is now the average of the two transparency trials, which are shown as their own columns. About 650 visits with only one trial now have a transparency value, text entries like ">120" or "clear" are read as the tube length, and averages from 2023 on are no longer rounded down to the nearest 0.5 cm
- Remove the empty current_stream_conditions column
- Redesign the baseline data table: columns follow the SWIMS form order (visit, baseline, streamflow, macroinvertebrates, comments, then data validation), with plain-language names and grouped under section headings. Station columns and other bookkeeping columns are left out of the table but kept in the CSV downloads, and columns with no data for the selected year are hidden
- Icons show where each value comes from (entered by the volunteer, calculated by SWIMS, or calculated by the dashboard). Hover a column name for its description, or open "Column definitions" below the table for the full list, including the columns that are only in the downloads
- Values with a validation note get a small round badge after the value, in both table views: an orange "!" when the value was changed or removed, a yellow "?" when it's unusual or incomplete. Hover the badge for the note.
- Parameters with no values are now shown in the table instead of hidden, except the macroinvertebrate section, which is left out when there was no macroinvertebrate sampling
- A "Data validation (n issues)" panel below the table lists every validation note for the station and years shown, with links to the fieldwork on SWIMS
- In the "Columns" view, section names stay in view when scrolling sideways and date headings don't wrap
- In the "Rows" view, numbers sort as numbers, column names don't wrap, short values stay on one line and comment columns are wider, so rows are shorter
- Macroinvertebrates found are shown with a green check, and ones not found with a dash (blank means no macroinvertebrate sampling that visit). In the "Rows" view they sort found, then not found, then blank
- CSV downloads open in Excel with the right characters (°C, µS/cm) and show date-times in Wisconsin time
- Remove the extra scrollbar above the data tables
- Keyboard fixes: the "Column definitions" list can be scrolled with the keyboard, and tabbing through the column headers of a wide table now scrolls the table with them
- The station ID above the baseline data table links to the station on SWIMS
- The station sequence number is no longer shown on the Station Details and Station Lists tabs or in map popups (it's still in the station list downloads)
- Column names, units and descriptions for the baseline data are kept in `baseline_columns.csv`. setup.R stops with a list of problems if it doesn't match the data, so a new SWIMS column can't appear or disappear unnoticed
- Fix some issues with the station search bar. Now you can search for any station even if it isn't shown on the map, and a search with no results will stay open instead of kicking you out of the search bar. Also improved the recent station list by switching from DataTables to plain HTML.
- The calculated DO saturation (calc_do_sat) and its difference from the reported saturation (calc_do_sat_diff) now sit next to DO saturation in the baseline data table, with units. The intermediate calc_do_sat_conc column was removed
- Hovering a DO bar on the baseline chart shows the % saturation calculated from DO and water temperature when none was reported, and shows both reported and calculated values when they differ by more than 20 points. Reported values were often capped at 150%, the top of the saturation chart volunteers use
- DO saturation up to 250% is no longer flagged as suspect, since afternoon readings in plant-rich streams can be that high
- When the float method is selected and a streamflow was also entered by hand, the dashboard now shows the streamflow SWIMS calculated from the float measurements (38 visits). It used to show the entered value
- New validation notes for streamflow: when it couldn't be calculated because measurements are missing (about 2,100 visits, back to 2015), and when the flow method doesn't match what was entered (about 170 visits)
- Values that are far from what's usual at a site for the time of year now get a validation note, for sites with at least 10 visits. Sites that naturally vary a lot are given more room, and a value has to be outside the range of the site's other visits. This covers water temperature, dissolved oxygen, pH, conductance, and the streamflow measurements
- Average stream depths over 4 ft are flagged as suspect (it was 6 ft), since they're often inches or tenths of a foot entered as feet. Streamflow is flagged above 200 cfs for the float method, 3,000 cfs for a meter or USGS gauge, and 300 cfs if no method was selected
- When DO saturation doesn't match the value calculated from DO and water temperature, the value that's most likely wrong now gets the note too, not just the difference. DO saturation entered without DO in mg/L is also noted
- The baseline data has a new column, the streamflow recalculated by the dashboard from the width, depths, length and float times. SWIMS streamflows that don't match it are noted. SWIMS seems not to have recalculated them after a measurement was changed
- Corrected the descriptions of the two streamflows calculated by SWIMS
- Volunteers are no longer asked to fill in missing float times when the stream's average depth is under 4 inches, too shallow to float a tennis ball
- The dashboard starts about 2 seconds faster and uses less memory

**Nov 2026**

- Station PDF reports are now rendered with Typst instead of LaTeX, so the server no longer needs a TeX installation (it needs typst, which comes with Quarto)
- New report layout using the UW brand fonts Red Hat Text and Red Hat Display; each chart page scales its chart so the table and text fit on the same page
- Reports are tagged PDF/UA-1 for screen readers when typst 0.14 or newer is available

**Aug 2026**

- Add data thru Aug 5
- Add additional dissolved oxygen validation:
  - calc_do_sat_conc = mg/L at reported water temp for 100% saturation. Calculated from water temperature using the APHA polynomial equation
  - calc_do_sat = reported mg/L / theoretical mg/L
  - calc_do_sat_diff = reported saturation - saturation calculated from the reported mg/L. This value should be small (<20%)
  - These validation columns appear at the end/bottom of the baseline data table. Values outside of an expected range will trigger notes in the "Data Validation" column

**May 2026**

- Add links to SWIMS pages for fieldwork and stations

**Feb 2026**

- Add data validation checks, warnings about invalid or out of range values are shown in the `data_validation` column in the baseline data table view
- Update branding per new Extension guidelines

**Dec 2025**

- Add macroinvertebrate data and plot
- Update plot arrangement and interface on baseline tab
- Improve data downloads
- Refactor underlying code
- Bug fixes

**Aug 2025**

- Add 2025 data through early August.
- Migrate to bslib and bootstrap 5 styles and make theme adjustments.

**Jan 2025**

- Add trend plots to the baseline tab. These include a scatterplot by date and boxplots by month or year, and an observation heatmap plot.
- Add interpretive ranges to the baseline trend plots.

**Dec 2024**

- Update baseline, total phosphorus, and thermistor temperature logger data for 2024 from WAV and Milwaukee Riverkeeper
- Improve nutrient plot by adjusting column widths
- Set watersheds to lazy load on the map

**Aug & Nov 2024**

- Update baseline and nutrient data

**Feb 2024**

- Add buttons to download entire baseline and nutrient datasets
- Some cosmetic improvements to download sections
- Improve thermistor plot behavior across deployment gaps when showing multiple years
- Fix mean temperature calculation for report's thermistor plot
- Improve station lists tab with more data columns, download buttons, and station selection buttons

**Jan 2024**

- Final adjustments for PDF report generation.
- Modify some app language and interpretations to match the station reports.
- Add natural community interpretation to thermistor page.
- Combine UI for the thermistor monthly, daily, and hourly data tables.
- Switch air/water temp to default to Fahrenheit.

**Dec 2023**

- Develop downloadable PDF reports feature, pending install of pdf engine on server
- Final update of baseline, nutrient, and thermistor data for the year

**Nov 2023**

- Add user location feature - house icon and popup with watershed information
- Station points are now colored based on which station types are shown
- Can select stations with data from most recent 4 years + all prior (as a group)
- Add stream depth to baseline data summary table
- Added ability to screenshot entire page and download as PNG. Cannot render the map correctly at this time so the map is excluded from the rendered image.
- Allow the last selected station to remain selected when no stations are available on the map due to filters. The station selection list and data tabs remain populated even when the map has all stations cleared out.

**Oct 2023**

- Fix issue with recently viewed station selection buttons not working properly.
- When currently selected station is no longer available due to map selections, the nearest available station is selected, not a random one.
- The Next/Prev station buttons now go to the next closest station to the East or West.
- The map doesn't re-center on a station unless it is clicked or is off screen.
- Added satellite imagery as a basemap option on the map.
- Added a landscape composition comparison plot on the watersheds/landscape tab and ability to download an image of the landscape plots.
- Added baseline monitoring data collected between 2015 and the present date to the dashboard.
- Some tweaks to the baseline data chart to improve readability when many years are displayed. Also enabled selecting a discrete date range.
- Added more station watershed and location context information to the watershed information tab.

**May 2023**

- Added a 'bookmarking' toggle, where if enabled, the station id is shown in the browser address bar, and the station title is shown in the page title. This allows sharing or bookmarking a specific station to easily select that station when loading the dashboard.

**Apr 2024**

- Added the watershed info tab, which gives a summary of the names and spatial extents of the watersheds in which a site is located. Users can also view landscape data for the watershed surrounding the currently selected station and compare it to the Wisconsin average, for subwatersheds, watersheds, and subbasins.

**Mar 2023**

- Added language to the total phosphorus plot matching the DNR's exceedance criteria based on the confidence limit and median observation.

**Feb 2023**

- Added monthly water temperature summary to thermistor page.

**Dec 2022**

- Added additional 2022 baseline data exported from the DNR SWIMS database.
- Added a station data summary showing min/max values for baseline parameters.
- Added nutrient data for 2022, which included 112 stations.
- Added arrow indicating current selection to the recent stations list and button to clear the list.
- Removed detailed popups from map when first clicking a point; click the point again once selected to bring up the detailed popup.

**Nov 2022**

- Added thermistor data for 2022. 50 thermistors were deployed, generally starting in early May and recovered in mid-October for an average deployment length of 165 days.
- Added this changelog section to track updates and additions to the dashboard.

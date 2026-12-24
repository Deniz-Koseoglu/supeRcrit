## Run Database

The Run Database records your extraction runs (SFE, SWE or other processes) in one place: what was extracted, under which conditions, with which result. It gives you traceability from raw-material lot to extract, and over time it becomes a data set for comparing conditions and training models.

### Recording a run

**Add Run** opens a form. Fields marked * are required: **Date**, **Raw Material**, **Process**, **Mass Loaded (g)**, **Pressure (bar)** and **Temperature (°C)**. The other fields are optional:

- **Operator**, **Lot / Batch**, **Part Used** (leaves, seeds, roots ...), **Particle Size (mm)**, **Moisture (%)** and **Pretreatment** describe the raw material.
- **Solvent Flow** with its **Flow Unit** (kg/h, g/min, mL/min, L/h), **Co-solvent** and **Co-solvent (%)**, and **Extraction Time (min)** describe the process.
- **Total Yield (%)**, **Separator Conditions**, **Extract Appearance**, **Analytical Results** and **Notes** describe the result. Write analytical results as free text, e.g. `carnosic acid=12.3 %; carnosol=2.1 %`.

Valid ranges are checked when you save (for example pressure 1–1000 bar, temperature 0–400 °C, yields and percentages 0–100). The form lists every problem before anything is saved.

**Yield basis.** The total yield and the curve yields are **percent of the raw material as loaded** (wet basis: extract mass / loaded mass × 100). This is the basis the kinetic modules use for the "%" response unit.

### Extraction curve

A run can carry an extraction curve: **time (min)** and **cumulative yield (%)**, optionally with **cumulative solvent (kg)** as a third column.

- **Paste** two or three columns straight from Excel into the curve box. A header line is ignored; tab, semicolon or space separated values may use a decimal comma.
- Or **upload** a CSV / TXT file with the same columns.

A preview plot and a short summary (points, final yield) appear next to the box. Times must be unique and not negative, and yields between 0 and 100 %.

### Edit, Duplicate, Delete

Select a row in the table, then:

- **Edit** changes the run (its Run ID and creation time are kept, the modification time is updated).
- **Duplicate** opens a copy dated today, ready for a repeat run with the same conditions.
- **Delete** removes the selected runs after confirmation (several rows can be selected).

### Browsing and filtering

The table has a filter box above every column (text search, value ranges, process list) and a global search. Click a row to see all of its fields and its curve below the table. The status line shows how many runs there are, how many pass the filters and how many are selected.

### Summary

The **Summary** tab plots the total yield against **pressure**, **temperature** or **S/F** (kg solvent per kg raw material), coloured by raw material, process, operator or lot. It uses the runs that pass the table filters. The curve overlay shows the curves of the runs selected in the table, against time or S/F.

S/F is taken from the last value of the curve's cumulative solvent column when there is one; otherwise it is flow × extraction time. Mass flows (kg/h, g/min) are always converted; volumetric flows (mL/min, L/h) only for SWE (water, 1 kg/L), because the density of pumped CO₂ is not known.

### Import and export

- **Import** reads a CSV file with the template columns or a JSON file exported from this module. **Download CSV Template** gives the exact column names and one example row (replace it with your own runs). Comma or semicolon separated files and decimal commas are accepted. In the `curve` column a curve is written as `time:yield` pairs separated by `;` (or `time:yield:solvent_kg`), e.g. `0:0;30:3.6;60:5.0`.
- Runs whose **uid** is already in the database are updated; all others are added with a new Run ID if theirs is taken. Rows that fail validation are skipped and listed in an import report.
- **Export ▾ → Export CSV** writes the runs with the same columns as the template (so a CSV export can be edited and imported again). **Export JSON** includes the curves as arrays. **Export ▾ → Export PDF** creates a report with the run tables, the extraction curves and yield vs pressure.
- **Export / report scope** chooses which runs are exported: the selected runs, the runs that pass the table filters, or all runs.

### Sending a curve to the kinetic modules

Select a single run that has a curve and press **Send to Two-Site Desorption** or **Send to Broken-and-Intact Cells**. The app switches to that module and loads the curve into its Manual Input table (Time, Yield and, when present, the solvent in grams with *Use Solvent Data* switched on). The response unit is set to % and the run's pressure, temperature, loaded mass and flow (plus moisture and particle diameter in Broken-and-Intact Cells) are copied. Check the remaining model inputs, then fit the model as usual.

### Where the data is stored

Runs are saved automatically after every change, in `run_db.rds` in your supeRcrit user data folder (subfolder `run_db`). The previous version is kept as `run_db.rds.bak`. When a project file (.scproj) is saved, the runs are stored in it too. Opening a project shows the project's runs without touching your database; a banner then offers **Save into my database** (merge them in) or **Back to my database**.

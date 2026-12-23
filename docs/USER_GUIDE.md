# RStone user guide

How to record lithic data with RStone, check it and take a first look at it as it comes in, from installing the app to publishing the dataset. Read it once before your first session. The team rules in [section 9](#9-working-as-a-team) are what keep everyone's data consistent.

- Analysts recording data: sections 1–4 and 10–11.
- Project leads: everything, plus the [schema reference](SCHEMA_REFERENCE.md).

Contents:

1. [Install and start](#1-install-and-start)
2. [The data entry screen](#2-the-data-entry-screen)
3. [Recording](#3-recording)
4. [Fixing and managing records](#4-fixing-and-managing-records)
5. [Bag counts: pieces counted per bag](#5-bag-counts-pieces-counted-per-bag)
6. [Checking and exploring your data](#6-checking-and-exploring-your-data)
7. [Settings](#7-settings)
8. [Exporting and sharing](#8-exporting-and-sharing)
9. [Working as a team](#9-working-as-a-team)
10. [Where your data lives and how it's protected](#10-where-your-data-lives-and-how-its-protected)
11. [Troubleshooting](#11-troubleshooting)
12. [Keyboard shortcuts](#12-keyboard-shortcuts)
13. [Glossary](#13-glossary)

## 1. Install and start

### What you need

- **R**, version 4.2 or later: <https://cran.r-project.org/>. RStone runs in R, so this is the one thing to install first.
- A current web browser: Chrome, Edge, Firefox or Safari. RStone opens in it.
- **RStudio**, optional but useful if you'll work with the R code RStone gives you: <https://posit.co/download/rstudio-desktop/>. It also brings Quarto, which renders the Quarto report from the Report builder.
- Git, only if you'll push data to GitHub from the app: <https://git-scm.com/downloads>

RStone runs entirely on your computer. It needs an internet connection only the first time, to install the R packages it uses. After that it works offline; when there is a connection, it looks up whether a newer version has been released (see [About RStone](#about-rstone)).

### Install, once per computer

There's no installer to run: RStone is a folder that you download and start from.

1. **Install R.** On <https://cran.r-project.org/>, choose *Download R for Windows* and then *base*, or *Download R for macOS* and the file for your Mac (Apple silicon for M1 and later, Intel for older Macs). Run the file you get and keep the suggested settings.
2. **Download RStone:** [RStone, latest version (zip)](https://github.com/ArmandoFalcucci/RStone/archive/refs/heads/main.zip). You get `RStone-main.zip`. A fixed version, as cited in a paper, is on [Zenodo](https://doi.org/10.5281/zenodo.25384280).
3. **Extract the zip.** On Windows, right-click it and choose *Extract All…*; double-clicking only shows what's inside, and RStone can't start from there. On macOS, double-click it.
4. **Put the folder where you keep project files**, and rename it if you like, for example after your site. The folder is the project: the app, your schema and your data all live in it. Avoid a folder that OneDrive, Dropbox or Google Drive syncs while you record (see [section 9](#9-working-as-a-team)).

### Start a session

Double-click **Start RStone** in the RStone folder. On Windows the file may show as `Start RStone.bat`; on macOS it's `Start RStone.command`.

A window opens. The first time, it installs the R packages RStone needs, which takes a few minutes. Then RStone opens in your web browser. Keep the window open while you work, and close it when you're done to stop RStone. There's nothing to save on exit: every record is written to disk the moment it's completed.

The first time you start it, your computer may ask whether to trust the file, since it comes from the internet:

- **Windows:** if it says *Windows protected your PC*, click *More info* and then *Run anyway*. If it asks whether to run the file, choose *Run*.
- **macOS:** if it says the file can't be opened or verified, open *System Settings → Privacy & Security*, scroll down and click *Open Anyway*. On older macOS, Control-click the file and choose *Open*.

**From RStudio:** double-click `RStone.Rproj` in the folder, or choose **File → Open Project…** and pick it, so R works from the RStone folder. Then run:

```r
source("start.R")
```

This does the same as Start RStone. To stop, press Esc in the Console or the red **Stop** button. If you're used to R, `source("install.R")` once and `shiny::runApp()` each time still work.

### Updating to a new version

When a new version has been released, RStone says so at the bottom of the menu, with a link to this section. It never updates by itself, so you choose the moment: between sessions is better than during one.

Download the new zip as above, extract it, and copy everything inside it into your RStone folder, replacing the files there. Your records, counts, settings and backups stay as they are, because the zip doesn't contain any. One thing to watch: the update replaces `schemas/default.cfg` and its menus in `schemas/menus/default/`. If you changed `default.cfg` and record with it, copy it and that folder somewhere safe before updating, and put them back afterwards. Schemas with names of your own are never replaced, which is why `schemas/README.md` suggests giving yours its own name from the start.

### The first launch

A welcome dialog asks for:

- **Site / project name**, shown in the header.
- **Analyst name**, written next to every change in the audit log. Use your real name, the same way every time.
- **Data file**, the CSV your records go into. The suggested `data/data.csv` is fine; a name after your site, such as `data/abri-sud.csv`, helps when you keep several projects.
- **Variable schema**, the list of questions. Start with `default.cfg` or the schema your project lead gives you.

You can change all of these later in **Settings**. If you close the dialog with *Cancel*, Data entry has an **Open the welcome dialog** button to bring it back.

### The example project

To try RStone before setting up a project, choose **Open the example project** in the welcome dialog. It opens 60 made-up pieces (flakes, blades, bladelets, cores, tools and debris) recorded with `default.cfg`, and 16 bags of counted chips and debris in Bag counts, so every part of the app has something to show. Look at the charts in **Explore & check**, open a record from **Data quality**, or record a few pieces yourself to get a feel for the keyboard.

The example works on copies, `data/example-data.csv` and the folder `data/example-counts/`, and keeps its own audit log, `data/example-audit.log`. The original in `examples/` stays as it is, and nothing you do in the example reaches your own data or your project's `audit.log`. To start the example afresh, or to clear it away once you have your own project, delete the files and the folder in `data/` whose names start with `example-`. When you're ready to record for real, go to **Settings → Run welcome setup** and start your own project. [examples/README.md](../examples/README.md) lists what the example data contain.

If the schema has a mistake that would stop questions from working (a condition naming a field that doesn't exist, a menu file that's missing, and so on), a dialog lists it as soon as the project opens. See [Checking a schema](SCHEMA_REFERENCE.md#17-checking-a-schema-errors-and-warnings).

## 2. The data entry screen

![Data entry screen](images/data-entry.png)

- **The question** (centre): one question at a time, with its answer box or buttons. A short help sentence may appear under the question, and **Required** marks questions that can't be skipped.
- **The section strip** (above the question): one segment per section. Filled segments are done (click one to go back to it), the labelled segment is where you are, and hatched segments don't apply to this record.
- **This record** (right): every answer you've given so far, with the record's ID in its title. On a long record the list scrolls by itself so the answer you just gave, marked with a bar on the left, or the one you're typing, is always in view. You can still scroll up to look at earlier answers. Click any answer to change it.
- **Last saved:** the record you just saved, with **Edit** and **New from this**.
- **Today:** records entered today, in this session, and your typical time per record.
- **The header:** site, record count, analyst, and the time of the last save. If a save failed, the header says *Last save failed*.

## 3. Recording

### Answering

| Question type | How to answer |
|---|---|
| Menu (buttons) | Press the key shown on the button (`1`–`9`, `0`, then `a`, `b`, …) or click it. The answer is saved and the next question appears. Arrow keys move between buttons; Enter picks the highlighted one. When nothing is chosen yet, the first button is highlighted, so Enter picks it, unless Settings → Data entry says Enter does nothing (see below). |
| Menu (dropdown) | Start typing to filter the list, then press Enter to pick the highlighted option, or use the arrow keys. Enter with nothing typed keeps the current answer; with no answer yet it picks the first option, unless Settings → Data entry says Enter does nothing. Esc closes the list (and clears what you typed); a second Esc skips the question. |
| Text | Type, then press Enter. |
| Number | Type the value, then press Enter. `12.5` and `12,5` are both fine and are stored as `12.5`. A mouse-wheel scroll can't change the number. |
| Notes | Type; Shift+Enter starts a new line, Enter moves on. |
| Image | Click **Choose image…**. The file is copied to `data/images/` and named after the record ID. You can also type a path. |

When a menu option has a definition, it appears under the buttons as you move between them. Read it when you're unsure; it's how the team keeps to the same criteria.

Some questions have a **View figure** button under them, for example drawings of the categories to choose from. It opens the figure over the screen; click the figure to see it at full size. Press Esc, choose *Close* or click outside it to go back to the question where you left it.

Digital calipers that plug in by USB and type their reading like a keyboard work directly: put the cursor in the number box and press the caliper's data button. If your caliper interface also sends Enter after each reading, RStone moves to the next question by itself.

### Moving around

- **Next:** Enter, or the **Next** button.
- **Back one question:** Shift+Enter, or **Back**.
- **Skip** a question that isn't required: Esc, or **Skip**.
- **Change an earlier answer:** click it in **This record**, or click a filled segment of the section strip. After you answer, Next takes you straight back to where you were, so you don't have to step through everything in between.

Press `?` at any time to see every shortcut. Each press answers one question: holding a key down doesn't repeat, and a second Enter pressed before the next question appears is ignored.

### Red errors and yellow warnings

![A soft-check warning](images/soft-warning.png)

- Red is an error: the answer can't be accepted. It may be a required question left empty, a number outside its allowed range, an ID in the wrong format, or an ID that already exists. Correct it to continue.
- Yellow is a warning (a soft check): the value is unusual but might be right, for example *"Thickness is larger than width (6.1 vs 5.8)"*. If it was a slip, correct it. If it's genuinely right (a crested bladelet with a triangular section, say), press Enter again, or choose the same menu answer again, to keep it. Only a press made after the warning appears counts, so a quick double press can't keep a value you haven't seen the warning for. Kept warnings are listed in Data quality for review, so nobody has to remember them.

### IDs

Every record has a unique ID. A duplicate is refused straight away, so you can never overwrite a record by accident. After a save, the ID box either keeps the last ID for you to edit, or moves to the next number. Your project lead chooses which in Settings → Data entry.

### Carried values

Questions like square, unit or bag are usually the same from one piece to the next, so their answers are carried over. Depending on Settings → Data entry:

- **Ask me to confirm each one:** the carried answer is pre-selected and you press Enter to confirm it.
- **Accept them automatically:** each new record starts at the first question that needs a new answer (normally the ID). When the bag changes, click the carried value in **This record** to change it.

### Saving

There's no Save button. When you answer the last question that applies, the record is saved and a **Saved A-050** confirmation appears (with a sound if switched on). The next record then starts.

If a save can't be completed (most often because the CSV is open in Excel), a red message says why and your answers stay on screen. Fix the cause, then press Next again.

### Starting from an existing record

To record a piece similar to the last one, press **Ctrl+D** (it works straight after a save, with the cursor in the ID box), or **New from this** in the Last saved panel. RStone starts a new record with the same answers and the next ID (when the ID ends in digits). Photos and other images aren't copied, because they belong to the piece. Every question is asked again, so check each one.

The **New record** button (left) abandons the record in progress and starts the next one the same way as after a save: carried values are kept, and the ID follows your ID setting.

### Tablet mode

Settings → Appearance → **Tablet / touch mode** gives larger buttons and an on-screen number pad for measurements.

## 4. Fixing and managing records

### Editing

- **The record you just saved:** **Edit** in the Last saved panel, or **Edit last record** in the sidebar.
- **Any record:** in **View records**, click its row, then **Edit**.

The edit dialog shows every field. If you change the ID, image files named after it are renamed too. If a soft check fails, the warning appears at the top of the dialog; choose **Save changes** again to keep the values. Every edit is written to the audit log together with the values before the change.

### View records

![View records](images/view-records.png)

- **Filter:** pick a field, then one or more values. Add more conditions with **Add condition**; all of them must hold. Pick **(blank)** to find records where a field is empty. **Clear all** removes every condition.
- **Search:** the box above the table searches every column.
- **Select:** click a row. **Edit**, **Duplicate** and **Delete** become available. Click more rows to select several, to change them together; click a selected row again to unselect it.
- **Delete** shows the record and asks you to confirm. The deleted values are written to the audit log, and the backups keep the file as it was. See [section 10](#10-where-your-data-lives-and-how-its-protected) for recovery.
- **Fill in a question** goes through earlier records one at a time and asks one question for each: use it after a question is added to the schema, to answer it for the pieces already recorded. Choose the question; RStone counts the records where it's still empty and applies (within the current filter), then Data entry shows that question for each record in turn, with the record's other answers beside it. Answer with the usual keys; each answer is saved at once. Esc leaves a record as it is, Shift+Enter goes back, *Stop* ends it. A summary shows how many were answered.
- **Change several records** sets one question to one answer for the rows you selected, or, with none selected, for every record that matches the filter: *Photographed = Yes* for the pieces just photographed, or a missing unit for a whole bag. By default only records where the question is asked (its conditions are met) are changed, and the dialog says how many that is before you confirm. With no rows selected and no filter, it warns you that every record will change. A backup is kept and each change is in the audit log.
- **Columns** chooses which columns appear and in what order, whether headings show the questions (the default; hover over one to see its field name) or the field names, whether option labels or stored codes are shown, rows per page, compact rows, and whether the first column stays visible while scrolling. The layout is saved for the project.

## 5. Bag counts: pieces counted per bag

Which pieces are recorded one by one and which are counted per bag is decided by the project's sampling strategy: by size, by class, by excavation unit, or a mix of these. A common choice is to record blanks, cores and tools individually and to count chips, debris and small flake fragments. **Bag counts** is for the pieces the strategy counts. For each bag you type the counts into a grid, raw materials down the side and categories across the top, with the totals kept as you type, and its weight.

Bag counts is off until you need it. Switch it on in **Settings → Bag counts → Show Bag counts in the menu**, and **Bag counts** appears in the menu under View records. The counts have a file of their own, `counts/bags.csv`, so your records are never touched from here. What is counted is described in the folder `counts/setup/`. RStone makes it to fit the schema you record with:

- **bag fields:** the questions the schema carries over from one piece to the next (square, layer, unit, bag…), as these are usually the same for a whole bag. One with *BAG* in its name is the bag number; otherwise a *Bag number* field is added;
- **raw materials,** the rows of the grid: the schema's raw materials (its `RAWMATERIAL` question);
- **categories,** the columns: chips, debris and flake fragments, each with and without cortex, from `examples/counts-setup/`.

Change it in the **Setup** tab to suit your project, and check there that it matches your schema (see [Setup](#setup-what-is-counted) and [Match your schema](#match-your-schema) below).

### Counting a bag

![Counting a bag: the bag fields, the grid with its totals, and this bag's totals on the right.](images/bag-counts.png)

1. Type the **bag number** and press Enter. In **square** and **layer**, start typing and press Enter to pick from the list. The lists offer the values already used in your records as well as the counts, so the two are spelled the same way. Enter moves on to the grid.
2. **Type the counts.** Typing replaces the count in a cell. Enter moves to the next cell, then to the next row; the arrow keys move around. `+` or Space adds 1 and `−` takes 1 away, to count piece by piece from the keyboard; holding a key down doesn't repeat. **Tally mode** does the same with the mouse: each click on a cell adds 1, and Shift+click takes 1 away.
3. Row, column and bag totals update as you type, and **This bag** (right) shows the totals by category and raw material.
4. Type the **bag weight** in grams (a decimal point or comma both work) and any **notes**.
5. **Save bag**, or `Ctrl` + `S`. The grid clears, square and layer stay for the next bag, and the next bag number is suggested and selected, ready to type over.

Before saving, RStone asks when something looks wrong:

- a square or layer that's in neither the list nor the records yet: add it, or go back and pick the existing spelling;
- a bag with no pieces counted (save it anyway to record a bag with no lithics), or no weight;
- a weight for a raw material with no pieces counted, when raw materials are weighed separately. The weight cell also turns amber as you type, so a count in the wrong row shows up straight away;
- raw-material weights that don't add up to the bag weight.

**A bag number that's already saved** is never overwritten. You choose: open the saved bag, replace it, or **add these counts to it**, for a bag counted in two sittings.

**To fix a bag,** go to the **Bags** tab, click it and choose **Edit**. It opens in the grid; Save replaces it, and its number can be changed too.

### The other tabs

- **Bags:** every bag with its total, its pieces per raw material, weight, notes, analyst and time. Search and sort, **Edit**, **Delete** (the bag's values stay in the audit log), and **Replace a value**, which changes a value in every bag at once: every layer written `III a` to `IIIa`, for example.
- **Summary:** totals by any bag field, raw material, category or category attribute, with a chart, filters and a CSV download. The table can have one row per group, with percentages and weights where they can honestly be summed (by bag field, bag weights; by raw material, when raw materials are weighed separately), or be a **cross table**, with the last of *Totals by* across the top and totals both ways. The chart shows pieces, or *Percent of each bar*, which makes groups of different sizes easy to compare. **Add the table to the report** and **Add the chart to the report** send them to the Report builder (see [Counts and records together](#counts-and-records-together)).
- **Bring in counts:** counts you already have, as a table with one row per piece (CSV or Excel), the long table often made from a counting spreadsheet in R. Match its columns to the bag fields, raw material and category, and RStone shows what it found before anything is written: pieces and bags, raw materials or categories not in the setup, and bags written with two different squares or layers. Choose what happens to bags that are already saved (skip, replace, or add the counts to them). A second box fills in bag weights and notes from another table, matched by bag number.
- **Setup:** what is counted, described below.

### Setup: what is counted

- **Options**, saved as soon as they change: weigh each raw material separately (a weight column in the grid); suggest the next bag number after saving; ask before saving a bag without a weight; and the pattern of the piece IDs in the one-row-per-piece export, `{BAG}_count_{N}` by default.
- **Bag fields:** one row per field. *type* is text, list or number; *options* are a list's values, separated by `|`; *required*, a value is needed; *carry*, kept for the next bag; *key*, the bag number (exactly one field); *pattern*, a regular expression the value must match.
- **Raw materials** are the rows of the grid, and **categories** its columns. A category's *group* puts columns under one heading (Chip: no cortex, cortex). Every column after *group* is an attribute, written for each piece of that category in the one-row-per-piece export. **Add an attribute column** adds one.

Double-click a cell to change it and press Enter, then **Save setup**, as with **Apply & save** in the Schema tab: the tables are checked together before they're saved, and until then the grid uses the saved setup. A note next to the button says when there are changes to save. **Undo changes** goes back to the saved setup. Codes, the short names stored in the counts file, can't be removed or renamed in these tables once a bag has counts for them, but labels can change at any time. To change a code that has counts, use **Match your schema**, which changes the counts file too.

### Match your schema

Counts and records add up together only where they use the same names and codes. The **Match your schema** box at the top of Setup checks this against the schema in use, and fixes what doesn't match, one click each:

- **Bag fields** and **category attributes** should be named like questions of the schema (`UNIT`, `LITHICARTIFACTCLASS`). One that isn't can be renamed to any question the counts don't use yet.
- **Raw materials** should have the schema's codes. One that doesn't can be changed to a schema raw material; its counts in every bag go with it. If that raw material is already a row of the grid, the counts are added to that row. Raw materials of the schema that aren't rows yet can be added to the grid in one go.
- **Attribute values** should be options of their question: `FlakeFrag` rather than `Flake fragment`, for example. One that isn't can be changed to an option.

Where RStone sees a likely match (`Indet` for `Indeterminate`, say), it's chosen already and marked *likely*; check it before you click. Changes are saved straight away, in the setup and, where needed, in the counts file, and each one goes to the audit log. Save or undo any changes to the tables first.

Not everything has to match. A category the schema has no class for, such as chips under 1 cm, can stay as it is: its pieces are listed on their own line when counted and recorded pieces are totalled together.

### Counts and records together

Counts and records meet where they use the same names. A bag field called `LAYER` and a schema question called `LAYER` are the same thing to RStone; so are a category attribute called `ARTIFACTCLASS` and the schema's `ARTIFACTCLASS`, and the raw-material codes of the grid and of the schema. [Match your schema](#match-your-schema) checks and fixes this.

- **Summary → Add the pieces recorded one by one** totals counted and recorded pieces together, by whatever they share, with *Recording* (counted or recorded) to tell them apart. As a cross table, by artifact class and recording, for example, this is the composition table of the whole assemblage.
- **Summary → Add the table to the report** or **Add the chart to the report** sends the table or the chart, as it's set up, to the Report builder. This is the chart of the whole assemblage, counted and recorded pieces together, that *Build your own* can't draw, since it uses the records only. The report gets it with the R code that makes it from the counts file and the records, so it's always made from the data as they are when the report is made, and a filter is stated under it. It's also in the PDF handout, and its R code can be downloaded on its own.
- **Explore & check → Data quality** has a **Bag counts and records** box that lists values that look like one value spelled two ways, such as `SU-I` in the counts and `SU-1` in the records, so that totals don't split them. It also says when a raw material of the counts isn't one of the schema.
- **Export & Git → Bag counts → One row per piece** gives every counted piece a row with an ID, its bag fields, raw material and category attributes, the same columns as the records. The box shows the R code to put the two tables together.

## 6. Checking and exploring your data

**Explore & check** is for checking your data and analysing it while you record, not only once recording is over: run Data quality at the end of each session, and look at the charts as the assemblage grows. Every chart, table and test can be downloaded as an R script that makes the same result from the data file, so a first look can grow into the analysis you publish. The filter at the top of Overview also applies to Build your own and to every chart sent to the report. Data quality always checks the whole dataset.

- **Overview:** a bar chart for each question you pick, and the measurements in separate panels with a table of n, mean, SD, median, quartiles and range. *Choose what to display* picks the questions and measurements; the choice is kept for the project. Download it as a PDF report, the measurements table as CSV, or an R script that makes every chart and table on the page.
- **Build your own:** choose a chart type (bar chart, stacked or grouped bars, proportions, box plot, violin plot, density, histogram, scatter plot) and the questions or measurements to show. *Colour by* splits the chart into groups, and *Separate panels by* draws one panel per answer. Under the chart, a table gives the counts or the summary statistics behind it, and *Show an exploratory test* adds a quick test (see below). Download the chart as PNG (300 dpi) or PDF (vector, for publication), the table as CSV, or the R script. **Add to report** sends the chart to the Report builder. The quick presets set up common views.
- **Data quality:** run this at the end of every session. Click any record ID (or a row of the first list) to open that record and fix it there. **Records to review** lists every record that needs a look:
  - a required answer missing (only where the question was actually asked)
  - a menu value not in the menu
  - a number out of range or not a number
  - a text that doesn't match its pattern
  - a duplicate ID
  - a value kept despite a soft check (*Check: …*)

  **Questions left blank** shows the questions that were asked but not answered (skipped with Esc, for instance), with the records where they were left blank. A question is only counted for the records it applies to, and not for records entered before it was added to the schema. Tick *Show every question* to see all of them, answered or not.

  **Measurements** gives the range and median of each measurement, and the records far from the rest (beyond 1.5 × the interquartile range). These are worth a look, not necessarily mistakes. Both lists can be downloaded as CSV.

  With Bag counts switched on, **Bag counts and records** lists values of a bag field that look like one value spelled two ways in the counts and the records (see [section 5](#counts-and-records-together)).
- **Report builder:** the charts you added, and the tables and charts from Bag counts → Summary, in report order. Untick one to leave it out, use the arrows to reorder, and add section headings. Under each item, **Write a paragraph about it** adds your text (the pen changes the title too). An **Introduction** for the whole report can be written on the right, under the title. Then download:
  - **Quarto report (.qmd):** a document to finish in RStudio (see below).
  - **PDF handout:** a cover page, contents, the introduction, and each chart or table on its own page with its test and your paragraph.

  Each chart and table in the report keeps its settings and its filter, not a picture, so the report always uses the data as they are when you make it.

### Charts, tests and R code

Every chart, table and test in Explore & check is made by R code, and the R script you download is that same code. Run it from the RStone folder and it makes exactly the chart, table and test you saw, from your data file, with the same filter. The script lists the option labels it uses and the small functions that draw the charts, so it runs anywhere R, ggplot2 and dplyr are installed, without RStone.

- Answers appear with their labels, in the order of the schema. Up to eight groups each get their own colour, from a palette chosen to stay distinct for colour-blind readers; scatter plots also give each group its own marker shape. With more than eight groups, the seven most frequent keep their colour and the rest are shown together as *Other*.
- In the app, charts without groups take the highlight colour of Settings → Appearance, and the group colours are fixed. To change them for a publication, change the R code: in the Quarto report or a downloaded script, the group colours are the line `rs_palette <- c(...)` near the top, and changing it recolours every chart, the Bag counts charts included. A single chart can also take any ggplot2 colour scale, such as `p + ggplot2::scale_fill_viridis_d()`.
- Every chart gives the number of records it uses (*n*) and the filter, if there is one.
- The exploratory tests are quick checks, not a planned analysis. For two questions: the chi-square test, or Fisher's exact test when some expected counts are below 5 (its p-value by simulation, with a fixed seed so it's the same every time), with Cramér's V. For a measurement across groups: the Kruskal-Wallis test with epsilon-squared. For two measurements: Spearman's rank correlation, with Pearson's r for comparison. Each test is run on its own, without correction for multiple comparisons.

### The Quarto report

The Quarto report is a text file that combines your writing with the R code for each chart, its test and its table.

1. Save the `.qmd` file in your RStone folder, so it finds the data file (and the counts file, for tables from Bag counts).
2. Open it in RStudio. Notes in the text (`<!-- ... -->`) show where to write: an introduction, and a paragraph under each chart. The introduction and paragraphs you wrote in the Report builder are already there.
3. Click **Render**. It makes a web page (HTML) with the figures, tests and tables, a section on data and methods, and references, including R, ggplot2 and RStone. For a Word file, choose *Render DOCX* from the Render menu.

The report is yours to change: rewrite the text, reorder sections, delete a table. For a PDF, save the Word file as PDF, or install a LaTeX distribution (`quarto install tinytex` in a terminal) and add `pdf: default` under `format:` at the top of the file.

## 7. Settings

Throughout RStone, ticks and choices are saved as soon as you change them. Things that are checked before they're used wait for a button: the site and data file (**Save settings**), the counts file (**Use this file**), the schema (**Apply & save**) and the Bag counts setup tables (**Save setup**). Records and bags are saved with **Save** and **Save bag**.

### Appearance

Changes apply straight away and are saved for the project:

- light or dark theme
- highlight colour: presets named after raw materials, or any custom colour
- text size
- roomy or compact spacing
- tablet / touch mode
- keyboard key hints on answer buttons
- a project logo shown top left

### Data entry

- **Answers with a short list of options appear as:** buttons, a dropdown, or buttons up to six options and a dropdown for longer lists.
- **After saving a record, the next ID is:** kept the same (you edit it) or auto-incremented.
- **Values carried over from the last record:** ask me to confirm each one, or accept them automatically.
- **Enter, on a list with nothing chosen yet:** picks the first option (fastest), or does nothing until you choose one with its key, the arrow keys or a click. The second is safer: a habitual Enter can't record the first option by accident, for example "Complete" on a broken flake. Enter still keeps an answer that's already there (a carried value, one copied with Ctrl+D, or yours when you go back), and the option keys work the same, so it costs no extra key presses.
- **When a record is saved:** show a confirmation, show it and play a sound, or nothing.

### Site and data file

The site name, your analyst name, and the data file path. **Save settings** applies them. **Run welcome setup** shows the first-launch dialog again, filled in with the current site, data file and schema. *Start* replaces this computer's settings (including appearance and table layout); *Cancel* leaves them as they are. Your data isn't touched either way.

### Schema file

- **Active schema** and **Load selected schema** switch between schemas in `schemas/`. Finish the record in progress first: loading a schema restarts it.
- **Upload a CFG schema file** adds a schema. It's checked first, and never overwrites one with the same name. If it needs menu files you haven't copied into `schemas/` yet, RStone says so; loading it lists exactly what's missing.
- **Import an XLSForm** converts an ODK or KoboToolbox form into a new schema and shows what couldn't be converted. See the [schema reference](SCHEMA_REFERENCE.md#15-importing-an-xlsform-odk-kobotoolbox).

### Bring in existing data

Moving to RStone from E5, E4 or a spreadsheet doesn't mean typing your records again.

1. Load the schema that goes with the data. For E5 or E4, upload your `.cfg` under **Schema file** and load it. RStone reads E5 schemas as they are, menus and conditions included.
2. Under **Bring in existing data**, choose the file: E5's database (`.json`), an E4 table (`.dbf`), or a spreadsheet (`.csv`, `.txt`, `.xlsx`). In a CSV the columns can be separated by commas, semicolons or tabs, and files saved by older Windows programs are read correctly.
3. RStone matches the file's columns to the schema's questions by name (capitals and spaces don't matter) and shows what it found before writing anything:
   - how many records it read, and how many questions have a column;
   - columns that aren't questions in the schema, which are left out (to keep one, add it as a question in the Schema tab and bring the file in again);
   - questions with no column, which stay empty;
   - things to look at: records without an ID, the same ID on more than one record, answers that aren't one of a menu's options, and numbers that can't be read.
4. **Bring in** writes the records to a new data file (the name is yours to change) and switches the project to it. Your current data file isn't changed, and RStone never writes over an existing file.

Records go in as they are, problems included, so nothing is lost. **Data quality** lists them afterwards, and you fix them there like any other record. The audit log notes the import, with the number of records and the file they came from.

Once the data is in, the Schema tab is where you make it easier to read: give menu codes clearer labels and definitions, and group questions into sections. Labels change what you see, not the codes stored in the file, so existing records stay valid.

### Bag counts

**Show Bag counts in the menu** switches Bag counts on or off (see [section 5](#5-bag-counts-pieces-counted-per-bag)). Switching it off only hides it: the counts and their setup stay as they are. **Counts file** is where the counts are saved, `counts/bags.csv` unless you change it; the setup is kept in a `setup` folder next to it. Choose **Use this file** after changing it. A file that doesn't exist yet is created with the first bag, and a folder without a setup gets the one in `examples/counts-setup/`.

### About RStone

The version of RStone and of R you're using, which are worth giving when you ask for help, and links to the [Feedback](https://armandofalcucci.github.io/RStone/feedback.html) page.

**Tell me when a new version of RStone is released** is on to begin with. When RStone opens, it looks up the number of the latest release on GitHub and shows a line at the bottom of the menu if yours is older. Nothing is downloaded, and nothing about your project is sent. Without an internet connection it does nothing.

### Audit log

The most recent activity: every save, edit and deletion, changes to several records at once, imports, and every change to the bag counts, with time, record or bag, and analyst.

## 8. Exporting and sharing

The **Export & Git** tab:

- **Download CSV / JSON / audit log:** copies of the files.
- **Codebook (HTML, printable):** every field with its question, help, when it's asked, its rules, and each option's code, label, definition and count. Print it (or save it as PDF from the browser) for training, the lab bench, and publication supplements.
- **Data package (.zip):** the CSV, the codebook, the schema files and a `datapackage.json` in the [Frictionless Data](https://frictionlessdata.io) standard, ready for a repository such as Zenodo.
- **Bag counts** (when switched on): one row per counted piece, to put next to the records (column names as in RStone or in lower case); the counts per bag, raw material and category; the counts and weights per bag and raw material; the bags as stored; and the R code to put counts and records together.
- **Cite RStone:** the reference and a BibTeX entry, with buttons to copy them. The same reference is in every report, R script, codebook and data package.
- **Pull from GitHub / Commit & push:** for projects kept in a Git repository (see `DISTRIBUTION.md`). *Commit & push* sends the data file, its JSON copy, the audit log and the `schemas/` folder (and, with Bag counts switched on, the counts file and its setup folder), with a message giving the record count and your analyst name. It needs Git installed and the folder set up as a repository with a remote. The first push of a new branch connects it to the remote by itself. If anything fails (no network, a rejected push), a red message says *not pushed*, with the likely reason in plain words when RStone recognises it, and Git's own explanation appears under the buttons; nothing is reported as pushed unless it was. *Pull* also reloads the schema and the bag counts, in case the pull brought changes to them.

## 9. Working as a team

These rules keep the data consistent when several people record:

1. One schema per project, with one keeper. One person (the project lead) edits the schema. Everyone else records with it.
2. Announce schema changes and bump `VERSION=`. Every record stores the schema version it was entered with, and every version is archived. Never rename or recode an existing option mid-project: add a new one instead. The [schema reference](SCHEMA_REFERENCE.md#12-schema-versions-and-changing-a-schema-mid-project) lists which changes are safe.
3. Write your conventions into the schema. Measurement conventions go in `HELP=`, category criteria in the menu file's `definition` column, and the "usually wrong" cases in soft checks. Then every analyst sees the same guidance at the moment of recording, and the codebook documents it.
4. Set your analyst name in Settings, spelled the same way every time.
5. Never edit the CSV by hand, and don't keep it open in Excel while recording. Use View records to edit. To look at the data in Excel, use a downloaded copy.
6. End every session with Data quality. Fix what it lists while the bags are still out.
7. Back up off the computer at the end of each day: *Commit & push*, or copy the project folder to a shared drive.

### Several people on one dataset

- Several windows on one computer, or several computers using one data file on a shared network drive, are both safe. Every save re-reads the file and applies only that one change, so nobody overwrites anyone else's work. Each window refreshes within a few seconds when someone else saves.
- Don't share a data file through a cloud-synced folder. Dropbox, OneDrive, Google Drive and similar services copy files between computers with a delay. If two computers record into the same synced file, the service can't merge their changes and makes "conflicted copies". Use them for backups, or give each computer its own data file.
- Separate copies of the project (for example one Git repository per analyst) must be merged afterwards. Agree on ID ranges in advance so IDs never collide (`A-0001`… for one analyst, `B-0001`… for another).

### Training a new analyst

Give them the printed codebook, sections 2–4 of this guide, and ten practice records in a copy of the project. Check those records together in Data quality.

## 10. Where your data lives and how it's protected

| File or folder | What it is | In Git? |
|---|---|---|
| `data/<site>.csv` | Your records: one row per record, codes as stored. | yes |
| `data/<site>.json` | The same records as JSON, updated with every save. | yes |
| `data/images/` | Uploaded images. | yes (optional) |
| `audit.log` | Every change: time, action, record, analyst, and the old values for edits and deletions. | yes |
| `counts/bags.csv` | Bag counts, if you use them: one row per bag. | yes |
| `counts/setup/` | What is counted: bag fields, raw materials, categories, options. | yes |
| `schemas/` | Your schemas, `menus/` (option lists), `figures/` (images shown with questions) and `history/` (every schema version used). | yes |
| `backups/` | The last 50 versions of the CSV, one per save, and of the counts file. | no (local) |
| `backups/daily/` | Each file as it was before the first change of each day. Never pruned. | no (local) |
| `config.json` | This computer's settings: site, analyst, file paths, appearance. | no |
| `log/rstone.log` | Technical log. Include it when reporting a problem. | no |

### What happens on every save

1. The data file is locked so only one save happens at a time.
2. The file is read fresh from disk, and only this one change is applied.
3. The previous version goes to `backups/`.
4. The new file is written to a temporary copy, checked, then swapped into place.
5. The lock is released.

If any step fails, nothing is changed and you see why. Saving a bag follows the same steps on the counts file.

### Recovering a mistake

- **A deleted or wrongly edited record:** open `audit.log` in a text editor and search for the record ID. The *delete* or *update* line holds the previous values, which you can re-enter.
- **Something bigger:** close RStone, copy the file you need from `backups/` or `backups/daily/`, rename it to your data file's name, and put it in `data/`. Keep a copy of the current file first.

## 11. Troubleshooting

| What you see | What to do |
|---|---|
| Can't find the installer | There isn't one: download the zip, extract it, and double-click **Start RStone** in the folder (see [section 1](#1-install-and-start)). |
| *R was not found on this computer* | Install R from <https://cran.r-project.org/>, then double-click Start RStone again. |
| *This file has to be in the RStone folder* | The zip wasn't extracted. Right-click it, choose *Extract All…*, and start RStone from the extracted folder. |
| *These R packages couldn't be installed* | The first start needs the internet. Connect and start RStone again; it carries on where it stopped. On a university or company network that blocks downloads, try from another network. |
| *NOT saved: … Is it open in another program (e.g. Excel)?* | Close the CSV in Excel or wherever it's open, then press Next or Save again. Your answers are still on screen. |
| *NOT saved…* with the project in OneDrive, Dropbox or Google Drive | The sync app was copying the file at that moment. Press Next again. To avoid it, set the folder to *Always keep on this device*, and never record on two computers at once (see [section 9](#9-working-as-a-team)). |
| *Locked by another process* | Another RStone is saving. Wait a moment and retry. If no other RStone is running, delete the `.lock` file next to the CSV. |
| A question you expected isn't asked | Its conditions aren't met by your earlier answers. Click the deciding answer in This record to check it. |
| A value is refused in red | Read the message: it's out of range, the wrong format, or a duplicate ID. |
| A yellow warning appears | Correct the value, or press Enter again to keep it. |
| *The data file can't be read* | The CSV was damaged or edited outside RStone. The message says what's wrong: the line with the wrong number of columns, a quote mark that's never closed, binary characters, or text that isn't UTF-8 (a CSV re-saved from Excel as plain *CSV*). RStone won't write to the file until it reads cleanly, so nothing in it is lost. Fix that line in a text editor, or restore the last good copy from `backups/` (see [Recovering a mistake](#recovering-a-mistake)), then reload the page. |
| *Check the schema before recording* | The schema has a mistake that would stop some questions from working. The dialog names the field and the problem. Fix it in the Schema tab (**Validate** shows the list again), or ask your project lead. |
| *The schema file … wasn't found* | The schema named in this computer's settings has been moved or renamed, so `default.cfg` opened instead. Don't record until you've put the file back or chosen the right one in Settings → **Active schema**. |
| The wrong site or data file opens | Settings → fix the paths → **Save settings**, or **Run welcome setup**. |
| Schema changes don't show | Schema tab → **Apply & save**, or Settings → **Load selected schema**. |
| Changes to the Bag counts setup tables don't show in the grid | Bag counts → Setup → **Save setup**. The note next to the button says when there are changes to save. |
| *could not find function* when starting | Run `source("install.R")` again. |
| *RStone has lost its connection to R* | Click **Reload**. Saved records are safe; answers to a record that wasn't saved yet may need to be given again. If RStone doesn't come back, R has stopped (its window or RStudio was closed, or the computer slept): start RStone again. |
| RStone opens the welcome dialog, or can't find its schema or data, though it worked before | R is working from another folder, so RStone doesn't see its settings. Open `RStone.Rproj`, or `setwd()` to the RStone folder, and start again. |
| The data package download fails | Install the zip package: `install.packages("zip")`. |
| XLSForm import says it needs readxl | `install.packages("readxl")`. |

If this doesn't help, click **Report a problem** in the app's menu, or use the [Feedback](https://armandofalcucci.github.io/RStone/feedback.html) page, which also takes questions and suggestions. Describe what you did just before the problem, and add the last lines of `log/rstone.log`. What you post there is public, so check that the lines don't show anything you'd rather keep private, such as file names or record IDs.

## 12. Keyboard shortcuts

| Keys | Action |
|---|---|
| `Enter` | Next question (keep a warned value: press again). On a list with nothing chosen: the first option, unless switched off in Settings → Data entry |
| `Shift` + `Enter` | Back one question, also with a dropdown list open (in notes: new line) |
| `Esc` | Skip (questions that aren't required); close a figure. In a dropdown, the first Esc closes the list |
| `1`–`9`, `0`, `a`, `b`, … | Choose the option showing that key |
| Arrow keys | Move between options |
| `Ctrl` + `D` | New record from the last one, with the next ID |
| `?` | Show or hide the shortcut list |

In Bag counts:

| Keys | Action |
|---|---|
| `0`–`9` | Type a count (replaces what's in the cell) |
| `+` or Space, `−` | Add 1, take 1 away |
| `Enter`, `Shift` + `Enter` | Next cell, previous cell |
| Arrow keys | Move around the grid |
| `Ctrl` + `S` | Save the bag |

## 13. Glossary

- **Schema:** the list of questions and their rules, in a `.cfg` file. See the [schema reference](SCHEMA_REFERENCE.md).
- **Field:** one question, and one column in the data file.
- **Code / label / definition:** for a menu option, the value stored in the data (code), the text analysts see (label), and the criteria for choosing it (definition).
- **Condition:** a rule that decides whether a question is asked.
- **Required:** a question that can't be skipped when it's asked.
- **Soft check:** a rule that warns about an unusual value but lets you keep it.
- **Carried value:** an answer pre-filled from the previous record.
- **Schema version:** the `SCHEMAVERSION` stored with each record, identifying exactly which schema it was entered with.
- **Codebook:** the printable description of every field and option, generated from the schema and the data.
- **Data package:** the zip of data, codebook and schema in the Frictionless Data standard, for publication.
- **Bag counts:** pieces counted per bag, by raw material and category, where the sampling strategy counts them rather than records them one by one. See [section 5](#5-bag-counts-pieces-counted-per-bag).
- **Bag field:** something recorded once for a whole bag in Bag counts, such as its number, square or layer.
- **Category:** a column of the counting grid (chips without cortex, for example), with attributes written for each of its pieces in the export.

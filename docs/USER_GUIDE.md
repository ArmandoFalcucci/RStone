# RStone user guide

How to record lithic data with RStone, check it and take a first look at it as it comes in, from installing the app to publishing the dataset. Read it once before your first session. The team rules in [section 8](#8-working-as-a-team) are what keep everyone's data consistent.

- Analysts recording data: sections 1–4 and 10–11.
- Project leads: everything, plus the [schema reference](SCHEMA_REFERENCE.md).

Contents:

1. [Install and start](#1-install-and-start)
2. [The data entry screen](#2-the-data-entry-screen)
3. [Recording](#3-recording)
4. [Fixing and managing records](#4-fixing-and-managing-records)
5. [Checking and exploring your data](#5-checking-and-exploring-your-data)
6. [Settings](#6-settings)
7. [Exporting and sharing](#7-exporting-and-sharing)
8. [Working as a team](#8-working-as-a-team)
9. [Where your data lives and how it's protected](#9-where-your-data-lives-and-how-its-protected)
10. [Troubleshooting](#10-troubleshooting)
11. [Keyboard shortcuts](#11-keyboard-shortcuts)
12. [Glossary](#12-glossary)

## 1. Install and start

### What you need

- R 4.2 or later, and RStudio (recommended): <https://posit.co/download/rstudio-desktop/>
- A current web browser: Chrome, Edge, Firefox or Safari.
- Git, only if you'll push data to GitHub from the app: <https://git-scm.com/downloads>
- Quarto, only to render the Quarto report from the Report builder. It comes with RStudio, so there's nothing extra to install.

RStone runs entirely on your computer. It doesn't need an internet connection once installed.

### Install, once per computer

1. Put the RStone folder where you keep project files. The folder is the project: the app, your schema and your data all live in it.
2. Double-click `RStone.Rproj` in the folder, or in RStudio choose **File → Open Project…** and pick it. RStudio then works from the RStone folder, which is where RStone looks for its settings, schema and data. Then run:

   ```r
   source("install.R")
   ```

   This installs the R packages RStone needs and lists each one as `[ok]`.

### Start a session

Open `RStone.Rproj`, then run:

```r
shiny::runApp()
```

If R was working from another folder, RStone can't find its files: open `RStone.Rproj` again, or run `setwd()` with the path of the RStone folder first.

RStone opens in an RStudio window or the Viewer pane, depending on your RStudio settings. For more room, click **Open in Browser** at the top of it.

To stop, close the browser tab and press the red **Stop** button in RStudio. There's nothing to save on exit: every record is written to disk the moment it's completed.

### The first launch

A welcome dialog asks for:

- **Site / project name**, shown in the header.
- **Analyst name**, written next to every change in the audit log. Use your real name, the same way every time.
- **Data file**, the CSV your records go into. The suggested `data/data.csv` is fine; a name after your site, such as `data/abri-sud.csv`, helps when you keep several projects.
- **Variable schema**, the list of questions. Start with `default.cfg` or the schema your project lead gives you.

You can change all of these later in **Settings**. If you close the dialog with *Cancel*, Data entry has an **Open the welcome dialog** button to bring it back.

### The example project

To try RStone before setting up a project, choose **Open the example project** in the welcome dialog. It opens 60 made-up pieces (flakes, blades, bladelets, cores, tools and debris) recorded with `default.cfg`, so every part of the app has something to show. Look at the charts in **Explore & check**, open a record from **Data quality**, or record a few pieces yourself to get a feel for the keyboard.

The example works on a copy, `data/example-data.csv`, and keeps its own audit log, `data/example-audit.log`. The original in `examples/` stays as it is, and nothing you do in the example reaches your own data or your project's `audit.log`. To start the example afresh, or to clear it away once you have your own project, delete the files in `data/` whose names start with `example-`. When you're ready to record for real, go to **Settings → Run welcome setup** and start your own project. [examples/README.md](../examples/README.md) lists what the example data contain.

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
- **Delete** shows the record and asks you to confirm. The deleted values are written to the audit log, and the backups keep the file as it was. See [section 9](#9-where-your-data-lives-and-how-its-protected) for recovery.
- **Fill in a question** goes through earlier records one at a time and asks one question for each: use it after a question is added to the schema, to answer it for the pieces already recorded. Choose the question; RStone counts the records where it's still empty and applies (within the current filter), then Data entry shows that question for each record in turn, with the record's other answers beside it. Answer with the usual keys; each answer is saved at once. Esc leaves a record as it is, Shift+Enter goes back, *Stop* ends it. A summary shows how many were answered.
- **Change several records** sets one question to one answer for the rows you selected, or, with none selected, for every record that matches the filter: *Photographed = Yes* for the pieces just photographed, or a missing unit for a whole bag. By default only records where the question is asked (its conditions are met) are changed, and the dialog says how many that is before you confirm. With no rows selected and no filter, it warns you that every record will change. A backup is kept and each change is in the audit log.
- **Columns** chooses which columns appear and in what order, whether headings show the questions (the default; hover over one to see its field name) or the field names, whether option labels or stored codes are shown, rows per page, compact rows, and whether the first column stays visible while scrolling. The layout is saved for the project.

## 5. Checking and exploring your data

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
- **Report builder:** the charts you added, in report order. Untick one to leave it out, use the arrows to reorder, add section headings, and click the pen to change a chart's title or write a paragraph about it. Then download:
  - **Quarto report (.qmd):** a document to finish in RStudio (see below).
  - **PDF handout:** a cover page, contents, and each chart on its own page with its test and your paragraph.

  Each chart in the report keeps its settings and its filter, not a picture, so the report always uses the data as they are when you make it.

### Charts, tests and R code

Every chart, table and test in Explore & check is made by R code, and the R script you download is that same code. Run it from the RStone folder and it makes exactly the chart, table and test you saw, from your data file, with the same filter. The script lists the option labels it uses and the small functions that draw the charts, so it runs anywhere R, ggplot2 and dplyr are installed, without RStone.

- Answers appear with their labels, in the order of the schema. Up to eight groups each get their own colour, from a palette chosen to stay distinct for colour-blind readers; scatter plots also give each group its own marker shape. With more than eight groups, the seven most frequent keep their colour and the rest are shown together as *Other*.
- Every chart gives the number of records it uses (*n*) and the filter, if there is one.
- The exploratory tests are quick checks, not a planned analysis. For two questions: the chi-square test, or Fisher's exact test when some expected counts are below 5 (its p-value by simulation, with a fixed seed so it's the same every time), with Cramér's V. For a measurement across groups: the Kruskal-Wallis test with epsilon-squared. For two measurements: Spearman's rank correlation, with Pearson's r for comparison. Each test is run on its own, without correction for multiple comparisons.

### The Quarto report

The Quarto report is a text file that combines your writing with the R code for each chart, its test and its table.

1. Save the `.qmd` file in your RStone folder, so it finds the data file.
2. Open it in RStudio. Notes in the text (`<!-- ... -->`) show where to write: an introduction, and a paragraph under each chart. Paragraphs you wrote in the Report builder are already there.
3. Click **Render**. It makes a web page (HTML) with the figures, tests and tables, a section on data and methods, and references, including R, ggplot2 and RStone. For a Word file, choose *Render DOCX* from the Render menu.

The report is yours to change: rewrite the text, reorder sections, delete a table. For a PDF, save the Word file as PDF, or install a LaTeX distribution (`quarto install tinytex` in a terminal) and add `pdf: default` under `format:` at the top of the file.

## 6. Settings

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

### Audit log

The most recent activity: every save, edit and deletion, changes to several records at once, and imports, with time, record and analyst.

## 7. Exporting and sharing

The **Export & Git** tab:

- **Download CSV / JSON / audit log:** copies of the files.
- **Codebook (HTML, printable):** every field with its question, help, when it's asked, its rules, and each option's code, label, definition and count. Print it (or save it as PDF from the browser) for training, the lab bench, and publication supplements.
- **Data package (.zip):** the CSV, the codebook, the schema files and a `datapackage.json` in the [Frictionless Data](https://frictionlessdata.io) standard, ready for a repository such as Zenodo.
- **Cite RStone:** the reference and a BibTeX entry, with buttons to copy them. The same reference is in every report, R script, codebook and data package.
- **Pull from GitHub / Commit & push:** for projects kept in a Git repository (see `DISTRIBUTION.md`). *Commit & push* sends the data file, its JSON copy, the audit log and the `schemas/` folder, with a message giving the record count and your analyst name. It needs Git installed and the folder set up as a repository with a remote. The first push of a new branch connects it to the remote by itself. If anything fails (no network, a rejected push), a red message says *not pushed* and Git's own explanation appears under the buttons; nothing is reported as pushed unless it was. *Pull* also reloads the schema, in case the pull brought schema changes.

## 8. Working as a team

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

## 9. Where your data lives and how it's protected

| File or folder | What it is | In Git? |
|---|---|---|
| `data/<site>.csv` | Your records: one row per record, codes as stored. | yes |
| `data/<site>.json` | The same records as JSON, updated with every save. | yes |
| `data/images/` | Uploaded images. | yes (optional) |
| `audit.log` | Every change: time, action, record, analyst, and the old values for edits and deletions. | yes |
| `schemas/` | Your schemas, `menus/` (option lists), `figures/` (images shown with questions) and `history/` (every schema version used). | yes |
| `backups/` | The last 50 versions of the CSV, one per save. | no (local) |
| `backups/daily/` | The CSV as it was before the first change of each day. Never pruned. | no (local) |
| `config.json` | This computer's settings: site, analyst, file paths, appearance. | no |
| `log/rstone.log` | Technical log. Include it when reporting a problem. | no |

### What happens on every save

1. The data file is locked so only one save happens at a time.
2. The file is read fresh from disk, and only this one change is applied.
3. The previous version goes to `backups/`.
4. The new file is written to a temporary copy, checked, then swapped into place.
5. The lock is released.

If any step fails, nothing is changed and you see why.

### Recovering a mistake

- **A deleted or wrongly edited record:** open `audit.log` in a text editor and search for the record ID. The *delete* or *update* line holds the previous values, which you can re-enter.
- **Something bigger:** close RStone, copy the file you need from `backups/` or `backups/daily/`, rename it to your data file's name, and put it in `data/`. Keep a copy of the current file first.

## 10. Troubleshooting

| What you see | What to do |
|---|---|
| *NOT saved: … Is it open in another program (e.g. Excel)?* | Close the CSV in Excel or wherever it's open, then press Next or Save again. Your answers are still on screen. |
| *NOT saved…* with the project in OneDrive, Dropbox or Google Drive | The sync app was copying the file at that moment. Press Next again. To avoid it, set the folder to *Always keep on this device*, and never record on two computers at once (see [section 8](#8-working-as-a-team)). |
| *Locked by another process* | Another RStone is saving. Wait a moment and retry. If no other RStone is running, delete the `.lock` file next to the CSV. |
| A question you expected isn't asked | Its conditions aren't met by your earlier answers. Click the deciding answer in This record to check it. |
| A value is refused in red | Read the message: it's out of range, the wrong format, or a duplicate ID. |
| A yellow warning appears | Correct the value, or press Enter again to keep it. |
| *The data file can't be read* | The CSV was damaged or edited outside RStone. The message says what's wrong: the line with the wrong number of columns, a quote mark that's never closed, binary characters, or text that isn't UTF-8 (a CSV re-saved from Excel as plain *CSV*). RStone won't write to the file until it reads cleanly, so nothing in it is lost. Fix that line in a text editor, or restore the last good copy from `backups/` (see [Recovering a mistake](#recovering-a-mistake)), then reload the page. |
| *Check the schema before recording* | The schema has a mistake that would stop some questions from working. The dialog names the field and the problem. Fix it in the Schema tab (**Validate** shows the list again), or ask your project lead. |
| *The schema file … wasn't found* | The schema named in this computer's settings has been moved or renamed, so `default.cfg` opened instead. Don't record until you've put the file back or chosen the right one in Settings → **Active schema**. |
| The wrong site or data file opens | Settings → fix the paths → **Save settings**, or **Run welcome setup**. |
| Schema changes don't show | Schema tab → **Apply & save**, or Settings → **Load selected schema**. |
| *could not find function* when starting | Run `source("install.R")` again. |
| *RStone has lost its connection to R* | Click **Reload**. Saved records are safe; answers to a record that wasn't saved yet may need to be given again. If RStone doesn't come back, R has stopped (RStudio was closed, or the computer slept): open `RStone.Rproj` and run `shiny::runApp()` again. |
| RStone opens the welcome dialog, or can't find its schema or data, though it worked before | R is working from another folder, so RStone doesn't see its settings. Open `RStone.Rproj`, or `setwd()` to the RStone folder, and start again. |
| The data package download fails | Install the zip package: `install.packages("zip")`. |
| XLSForm import says it needs readxl | `install.packages("readxl")`. |

When asking for help, include `log/rstone.log` and describe what you did just before the problem.

## 11. Keyboard shortcuts

| Keys | Action |
|---|---|
| `Enter` | Next question (keep a warned value: press again). On a list with nothing chosen: the first option, unless switched off in Settings → Data entry |
| `Shift` + `Enter` | Back one question, also with a dropdown list open (in notes: new line) |
| `Esc` | Skip (questions that aren't required); close a figure. In a dropdown, the first Esc closes the list |
| `1`–`9`, `0`, `a`, `b`, … | Choose the option showing that key |
| Arrow keys | Move between options |
| `Ctrl` + `D` | New record from the last one, with the next ID |
| `?` | Show or hide the shortcut list |

## 12. Glossary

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

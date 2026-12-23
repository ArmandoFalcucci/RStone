# <img src="www/rstone-logo.svg" alt="" height="56" align="top"> RStone

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25384280.svg)](https://doi.org/10.5281/zenodo.25384280)

RStone records lithic attributes piece by piece, and lets you analyse them as the data come in: you can check, chart and test the assemblage at the end of every session, not only once recording is over. It is written in R, runs on your own computer, and every chart, table and test it shows comes with the R code that reproduces it. RStone is being tested on real assemblages, so things may still change.

**[Download RStone (zip)](https://github.com/ArmandoFalcucci/RStone/archive/refs/heads/main.zip)**, then follow the three steps in [Getting started](#getting-started). It's free, for Windows and macOS.

**Documentation:** [armandofalcucci.github.io/RStone](https://armandofalcucci.github.io/RStone/), with the user guide and the schema reference.

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/images/data-entry-dark.png">
  <img alt="The data entry screen" src="docs/images/data-entry.png">
</picture>

**Recording.** The app asks one question at a time and skips the ones that don't apply to the piece in hand, so there are no platform questions for a chip, for example. Most answers take a single key press. Everything entered so far for the piece is listed beside the question, and any answer can be clicked and changed. Records are saved to a plain CSV file (with a JSON copy) in the project folder, which you can back up, open anywhere and keep under Git.

**Counting.** Pieces that a project's sampling strategy counts rather than records one by one, often chips, debris and small flake fragments, are counted and weighed per bag, by raw material and category, in a grid that keeps the totals as you type. This part, **Bag counts**, is switched on in Settings. The counts have a file of their own, line up with the schema's names and codes, and give the composition of the whole assemblage, counted and recorded pieces together, in the app and in the report.

**Checking and first analysis.** Next to data entry, **Explore & check** works on the records as they stand:

- a data quality check lists rule breaks, skipped questions and unusual measurements, and each record opens with a click to fix it
- charts, summary tables and exploratory tests with effect sizes, for any question or measurement and any subset of the records
- a report builder turns the charts you choose into a Quarto document (your text, with the R code for every figure, table and test) that renders as a web page or a Word file, or into a PDF handout

The exported R code reproduces exactly what the app shows, so a first look at the data can grow into the analysis you publish.

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/images/explore-dark.png">
  <img alt="A chart, its table and an exploratory test in Build your own" src="docs/images/explore.png">
</picture>

**The schema.** The questions are defined in a text file, the schema, which you can edit in the app or in a text editor. `schemas/default.cfg` records the attributes most lithic studies have in common, and uses every kind of setting a schema can have. It's both a worked example and a starting point to adapt to your own recording system.

The idea of conditional, one-question-at-a-time entry and the CFG schema format come from [E5](https://github.com/surf3s/E5) by Shannon McPherron. RStone is a separate program written in R and doesn't contain any E5 code (see [Credits](#credits)).

## Getting started

There's no installer to run: RStone is a folder that you download and start from.

1. **Install R**, version 4.2 or later, from <https://cran.r-project.org/>. RStudio is optional.
2. **Download RStone:** [RStone, latest version (zip)](https://github.com/ArmandoFalcucci/RStone/archive/refs/heads/main.zip). Extract it (on Windows, right-click and choose *Extract All…*) and put the folder where you keep project files.
3. **Double-click Start RStone** in the folder (`Start RStone.command` on macOS). The first time, it installs the R packages RStone needs, which takes a few minutes. Then RStone opens in your web browser.

In RStudio, you can instead open `RStone.Rproj` and run `source("start.R")`. The [user guide](https://armandofalcucci.github.io/RStone/USER_GUIDE.html#1-install-and-start) has the details, including what to do if your computer asks whether to trust the file, and how to update.

On the first run a dialog asks for the site name, your name, the data file and the schema. Press `?` in the app to see the keyboard shortcuts.

To look around before setting up a project of your own, choose **Open the example project** in that dialog. It opens 60 made-up pieces recorded with `default.cfg` and 16 bags of counted chips and debris, so the charts, the data quality check, the plot builder and Bag counts have something to show. See [examples/README.md](examples/README.md) for what to look at.

## Documentation

The documentation is online at [armandofalcucci.github.io/RStone](https://armandofalcucci.github.io/RStone/). The same website comes with the app: open `docs/index.html` in your browser, or click **User guide** in the app's sidebar, which works offline. It is built with [Quarto](https://quarto.org) from the same `.md` files GitHub shows; after editing them, run `quarto render docs` to update it.

- [User guide](docs/USER_GUIDE.md): recording, editing, checking and exploring data, settings, exports, team rules, backups and troubleshooting. Read it before the first session.
- [Schema reference](docs/SCHEMA_REFERENCE.md): everything a schema can contain, for whoever designs the questions. [`schemas/default.cfg`](schemas/default.cfg) uses every setting, and [section 14](docs/SCHEMA_REFERENCE.md#14-a-complete-example-the-default-schema) walks through it.
- [DISTRIBUTION.md](DISTRIBUTION.md): keeping each project in its own Git repository, and getting updates to the app.

## Feedback

Questions, suggestions and problems are welcome, small ones too. The [Feedback](https://armandofalcucci.github.io/RStone/feedback.html) page says where each goes, and **Report a problem** in the app's menu opens the form with your versions filled in.

## Features

Recording:

- skip logic, and values carried over from the previous piece (square, unit, bag and so on)
- short codes in the data (`CHT`) and readable labels on screen (`Chert`), with a definition for each option so that everyone applies the same criteria
- optional help text and figures with a question, e.g. drawings of the categories or how a measurement is taken
- hard rules (required answers, ranges, patterns, unique IDs) and soft checks for values that are usually mistakes, such as a width larger than the length; a soft check can be overridden when the value is right
- decimal point or comma, USB calipers that type their reading, and a tablet mode with large buttons and a number pad

Counting per bag (Bag counts, switched on in Settings):

- a grid per bag, with raw materials as rows and categories as columns, live totals, and keys to type a count or add one at a time; a tally mode counts piece by piece with the mouse
- a setup made to fit your schema (its carried-over questions as bag fields, its raw materials as rows), and a *Match your schema* panel that checks names and codes against the schema and fixes them in one click, counts included
- bag fields (bag number, square, layer and so on) that offer the values already used in the records, so both are spelled the same way, and a check in Data quality for values that are spelled two ways
- checks before saving: a new value, a bag without pieces or without a weight, raw-material weights that don't add up to the bag weight, a bag number that's already saved (open it, replace it or add to it)
- totals by any bag field, raw material or category, with or without the pieces recorded one by one, as a list, a cross table or a chart (pieces or percentages), sent to the report with the R code that makes them, and an export with one row per piece to join with the records
- existing counts brought in from a long table (one row per piece) or a spreadsheet, and bag weights from another file
- the same safe saving, backups, audit log and Commit & push as the records

Keeping the data safe:

- every save locks the file, reads it again and applies only that one change, so two windows, or two people working on a shared drive, can't overwrite each other's records
- each write is checked before it replaces the file. If a save fails (most often because the CSV is open in Excel), you are told and the answers stay on screen
- a damaged data file is refused, with the line that is wrong, and never written over
- the last 50 versions are kept as backups, plus one copy per day, and an audit log records every change, including the old values of edited and deleted records

Checking and using the data:

- a records table with filters, editing, duplication, deletion and editing many records at once
- a question added partway through a project can be answered for the earlier records, one key press each
- each record stores the version of the schema it was entered with, and every version is archived
- a data quality panel (rule breaks, missing and skipped answers, duplicate IDs, unusual measurements, overridden warnings), where each record opens with a click
- charts, summary tables and exploratory tests (with effect sizes) for any question or measurement, in a colour-blind-safe palette, as PNG or vector PDF. Each comes with the R code that makes it, and that code reproduces exactly what the app shows
- a report builder that writes a Quarto document (your text plus the code for every figure, table and test, rendered to HTML or Word) or a PDF handout
- export to CSV and JSON, figures at 300 dpi, PDF reports, a printable codebook, and a data package in the [Frictionless Data](https://frictionlessdata.io) format for repositories such as Zenodo
- import of ODK and KoboToolbox forms (XLSForm) as schemas
- existing records brought in from E5, E4 or a spreadsheet (CSV, Excel), matched to your schema and checked before anything is written
- commit and push to GitHub from the app

## Files

```
app.R              interface and start-up
helpers.R          schema parsing, validation, saving, backups, audit log
Start RStone.*     double-click to start RStone (Windows .bat, macOS .command)
start.R            starts RStone, installing the R packages the first time
install.R          installs the R packages
modules/           page layouts and server code for each tab, filters, the code
                   behind every chart, table and test, the codebook, the XLSForm import and
                   bringing in data from E5, E4 or spreadsheets
schemas/           your schemas; menus/ (option lists), figures/, and history/
                   (a copy of every schema version used, written by the app)
examples/          example data (60 made-up pieces and 16 bags of counts), an XLSForm to try the
                   import with, and counts-setup/, where a new Bag counts setup starts from
docs/              user guide and schema reference, as .md files and as a website (index.html)
www/               stylesheet, browser code and fonts
assets/            optional project logo
data/              your records: the CSV, its JSON copy and images/
counts/            your bag counts and their setup, if you use Bag counts
tests/testthat/    unit tests
```

The app also creates `config.json` (this computer's settings), `audit.log`, `backups/` and `log/` when it runs. `config.json`, `backups/` and `log/` are kept out of Git by `.gitignore`. Section 10 of the [user guide](docs/USER_GUIDE.md#10-where-your-data-lives-and-how-its-protected) explains each file and how to recover from a mistake.

## Data format

- `data/<site>.csv` is the main file: one row per piece, one column per question. Text is stored exactly as typed (a value of `NA` stays `NA`); only empty cells count as missing. Columns that aren't in the current schema are kept.
- `data/<site>.json` holds the same records as JSON.
- `audit.log` has one JSON line per change, for records and bags alike.
- `counts/bags.csv`, if you use Bag counts: one row per bag, with its bag fields, one column for each raw material and category (`N__Flint__chip`), the bag weight and notes. What is counted is described in `counts/setup/`.

All writes to the records go through `modify_data_file()` in `helpers.R`, and all writes to the counts through `modify_bags()` in `modules/counts.R`, with the same lock, check and backup.

## Tests

```r
testthat::test_dir("tests/testthat")
```

The tests cover schema parsing and checking, conditions and validation, saving, editing and deleting (including two windows working on the same file), damaged data files, figures, the codebook and data package, the XLSForm import, bringing in data from E5, E4 and spreadsheets, and Bag counts (saving, adding to and editing bags, the long tables, bringing in counts, and counts next to records).

## Citation

If you use RStone in your research, please cite it:

> Falcucci, A. (2026). RStone: a Shiny app for recording and analysing lithic assemblages (version 2.1) [Computer software]. Zenodo. https://doi.org/10.5281/zenodo.25384280

```bibtex
@software{falcucci_rstone_2026,
  author  = {Falcucci, Armando},
  title   = {{RStone}: a {Shiny} app for recording and analysing lithic assemblages},
  version = {2.1},
  year    = {2026},
  publisher = {Zenodo},
  doi     = {10.5281/zenodo.25384280},
  url     = {https://github.com/ArmandoFalcucci/RStone}
}
```

That DOI stands for all versions of RStone and always leads to the latest; name the version you used, as above. Each version also has a DOI of its own, listed on the [Zenodo page](https://doi.org/10.5281/zenodo.25384280) (version 2.0 is [10.5281/zenodo.25384281](https://doi.org/10.5281/zenodo.25384281), version 2.1 is [10.5281/zenodo.25489131](https://doi.org/10.5281/zenodo.25489131)).

The same reference is in [`CITATION.cff`](CITATION.cff) (GitHub shows it under "Cite this repository"), in the **Export & Git** tab, and in every report, R script, codebook and data package RStone makes, so it travels with the data and the figures.

## Credits

The configuration-file format and the conditional data-entry approach come from E5 by Shannon P. McPherron (Max Planck Institute for Evolutionary Anthropology), released under the MIT License: <https://github.com/surf3s/E5>. E5 descends from E4 (Shannon McPherron and Harold L. Dibble) and Entrer Trois (with Simon Holdaway).

RStone was written by Armando Falcucci in R and Shiny, without using E5 code. From E5 it takes the schema format and the idea of asking only the questions that apply; the data checks, the analysis with the R code behind it, the reports, the schema editor, schema versions and the safeguards on the data file are RStone's own. It extends the CFG format with sections, numeric ranges, patterns, conditional requirements, option files with labels and definitions, figures and soft checks. It was built with the help of Claude (Anthropic).

[`NOTICE.md`](NOTICE.md) lists third-party credits and includes the E5 license.

## License

MIT, see [`LICENSE`](LICENSE). You can use, change and share RStone, also commercially, as long as the copyright notice and license go with it.

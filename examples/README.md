# Examples

## example-data.csv

Sixty made-up pieces recorded with [`schemas/default.cfg`](../schemas/default.cfg), so you can try every part of RStone before recording anything yourself. The data are invented and don't come from any real site or collection.

To open them, choose **Open the example project** in the welcome dialog. It appears on the first run, and later under **Settings → Run welcome setup**. RStone copies the file to `data/example-data.csv` and works on the copy, so this original stays as it is. Changes made in the example are logged in `data/example-audit.log`, not in your project's `audit.log`. To start the example afresh, or to clear it away once you have your own project, delete the files in `data/` whose names start with `example-`. This folder can stay: it's small, and the welcome dialog needs it to open the example again.

### What's in it

- 26 flakes, 8 blades, 6 bladelets, 9 retouched tools, 6 cores and 5 pieces of debris, from two squares (C4 and D4) and two layers (II and III), entered over two days.
- The attributes vary roughly as they might in a real assemblage, and every record follows the schema's conditions: debris has no platform questions, flakes have no core questions, and tools made on blades have the blade questions as well as the retouch ones.
- A few notes, for example a flake (EX-0002) that refits onto a core (EX-0014).

### What to look at

- **Explore & check → Overview:** a chart for every list and the spread of each measurement. Add a filter, for example *Artifact class is Blade*, and everything follows it.
- **Build your own:** for example raw material against artifact class as a stacked bar chart, or length against width as a scatter plot. Each plot comes with the R code that reproduces it.
- **Data quality**, where a few slips were planted on purpose:
  - EX-0023, a crested bladelet thicker than it is wide, and EX-0013, a core heavier than 500 g, were kept despite a soft-check warning. Both values are right, as their notes say. This is what a kept warning looks like.
  - Platform thickness was left blank on EX-0005 and EX-0054, as if skipped with Esc.
  - EX-0037 is a flake of 153 g: a slipped decimal point, it should be 15.3 g. No check catches it, but **Measurements** lists it among the cores as far from the rest. Click its ID to open the record and correct it.
- **View records:** filters, editing several records at once, and **Fill in a question**.
- **Data entry:** press **New record** and record a piece yourself. Square and layer are carried over from the last record, and the side panel lists every answer as you go.

## lithic-form-xlsform-example.xlsx

A recording form made as an XLSForm, the format used by ODK and KoboToolbox, to try the import with. Import it in **Settings**, under *Schema file*. See [Importing an XLSForm](../docs/SCHEMA_REFERENCE.md#15-importing-an-xlsform-odk-kobotoolbox) in the schema reference.

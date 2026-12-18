# RStone schema reference

The schema is the list of questions RStone asks, in order, with the rules for each one. It's a plain-text `.cfg` file in the `schemas/` folder. This page describes every setting a schema can contain.

If you're recording rather than designing the schema, you only need the [user guide](USER_GUIDE.md).

Contents:

1. [How a schema file is laid out](#1-how-a-schema-file-is-laid-out)
2. [Project settings](#2-project-settings)
3. [Field settings: the complete list](#3-field-settings-the-complete-list)
4. [Field types](#4-field-types)
5. [Menus: codes, labels and definitions](#5-menus-codes-labels-and-definitions)
6. [Sections](#6-sections)
7. [Conditions: when a question is asked](#7-conditions-when-a-question-is-asked)
8. [Required and conditionally required](#8-required-and-conditionally-required)
9. [Soft checks: warnings that can be overridden](#9-soft-checks-warnings-that-can-be-overridden)
10. [Record IDs](#10-record-ids)
11. [Columns RStone adds](#11-columns-rstone-adds)
12. [Schema versions and changing a schema mid-project](#12-schema-versions-and-changing-a-schema-mid-project)
13. [Editing a schema in the app](#13-editing-a-schema-in-the-app)
14. [A complete example: the default schema](#14-a-complete-example-the-default-schema)
15. [Importing an XLSForm (ODK, KoboToolbox)](#15-importing-an-xlsform-odk-kobotoolbox)
16. [Compatibility with E5](#16-compatibility-with-e5)
17. [Checking a schema: errors and warnings](#17-checking-a-schema-errors-and-warnings)

## 1. How a schema file is laid out

```ini
; A comment
[RStone]                 ; project settings (optional)
TABLE=Trial-Cave
VERSION=1.0

[*Context*]              ; a section heading

[ID]                     ; a field: one block per question
TYPE=TEXT
PROMPT=Specimen ID
REQUIRED=True
UNIQUE=True
```

The rules:

- **One block per field.** A block starts with the field name in square brackets and continues until the next `[...]` line. Questions are asked in the order the blocks appear.
- **Settings are `KEY=value`**, one per line. Keys can be written in any case (`Prompt=` works).
- **Field names** become the column names in the data file and are stored in capitals (`[MaxLength]` becomes `MAXLENGTH`). Use letters, digits and underscores only, with no spaces, and start with a letter.
- **Comments.** A line starting with `#` is ignored. On any line, everything after `;` is ignored, so **never use `;` inside a prompt, help text or menu option**. Use a comma instead. The Schema tab's forms take care of this for you: a `;` typed in a prompt, help text or caption is saved as a comma, and a menu option containing `;` is refused with an explanation.
- **True/false settings** take `True` or `False`. `Yes` isn't recognised.
- **Unknown keys are ignored**, so a schema written for E5 loads even if it has settings RStone doesn't use.
- Save the file as **UTF-8** so accented characters display correctly.

## 2. Project settings

An optional block at the top, named `[RStone]`. `[E5]`, `[META]`, `[CONFIG]`, `[SCHEMA]` and `[SETTINGS]` also work.

| Key | What it does | Example |
|---|---|---|
| `TABLE=` | Project or table name, suggested as the site name. | `TABLE=Trial-Cave` |
| `DATABASE=` | Data file suggested at first launch. | `DATABASE=data/trial-cave.csv` |
| `VERSION=` | Your version number for the schema. Saved with each record (see [§12](#12-schema-versions-and-changing-a-schema-mid-project)). | `VERSION=2.1` |
| `DESCRIPTION=` | One-line description. Shown in the codebook and data package. | `DESCRIPTION=Lithic attributes, 2026 season` |
| `AUTHOR=` | Who maintains the schema. Shown in the codebook and data package. | `AUTHOR=A. Falcucci` |

## 3. Field settings: the complete list

| Key | Applies to | What it does | Example |
|---|---|---|---|
| `TYPE=` | all | What kind of answer. See [§4](#4-field-types). Default `TEXT`. | `TYPE=MENU` |
| `PROMPT=` | all | The question shown to the analyst. Default: the field name. | `PROMPT=Raw material` |
| `HELP=` | all | One sentence shown under the question, and printed in the codebook. | `HELP=Along the axis of percussion` |
| `MENU=` | MENU | Options separated by commas. An option containing a comma goes in double quotes. | `MENU=Plain,Faceted,"Absent, broken"` |
| `MENU_FILE=` | MENU | Options from a file, optionally with codes, labels and definitions. See [§5](#5-menus-codes-labels-and-definitions). | `MENU_FILE=menus/RAWMATERIAL.csv` |
| `REQUIRED=True` | all | Must be answered whenever the question is asked. | `REQUIRED=True` |
| `REQUIRED_IF=` | all | Required only when one condition holds. See [§8](#8-required-and-conditionally-required). | `REQUIRED_IF=RAWMATERIAL OTH` |
| `CONDITION1=`, `CONDITION2=`… | all | Ask the question only when the conditions hold. See [§7](#7-conditions-when-a-question-is-asked). | `CONDITION1=BLANK Flake,Blade` |
| `MIN=` / `MAX=` | NUMERIC | Lowest and highest accepted values. Values outside are refused. | `MIN=0` |
| `PATTERN=` | any | A regular expression the answer must match: an ID format, or how numbers are written. See [below](#a-pattern-and-its-message). | `PATTERN=^EX-[0-9]{4}$` |
| `PATTERN_MESSAGE=` | with `PATTERN=` | What the analyst reads when an answer doesn't match. Without it, they see the pattern itself. | `PATTERN_MESSAGE=Write the ID as EX-0001` |
| `CHECK1=`, `CHECK2=`… | any | A soft check: warns but lets the analyst keep the value, optionally only `IF` another answer holds. See [§9](#9-soft-checks-warnings-that-can-be-overridden). | `CHECK1=WIDTH <= LENGTH \| Width is larger than length` |
| `CARRY=True` | all | Pre-fill the answer from the previous record (square, unit, bag…). | `CARRY=True` |
| `UNIQUE=True` | one field | Marks the record ID. No two records may share it. See [§10](#10-record-ids). | `UNIQUE=True` |
| `FIGURE=` | all | An image analysts can open while answering, e.g. drawings of the categories. See [below](#a-figure-with-a-question). | `FIGURE=figures/TECHNICALCATEGORY.png` |
| `FIGURE_CAPTION=` | with `FIGURE=` | Text under the figure: what it shows and where it comes from. | `FIGURE_CAPTION=Redrawn after Soriano et al. 2007` |

The numbered settings (`CONDITION1`, `CHECK1`…) are read in number order. A single `CHECK=` without a number also works.

### A pattern and its message

`PATTERN=` refuses any answer that doesn't match a regular expression. Two common uses:

```ini
[ID]
PATTERN=^EX-[0-9]{4}$
PATTERN_MESSAGE=Write the ID as EX followed by four digits, e.g. EX-0042

[MASS]
TYPE=NUMERIC
PATTERN=^[0-9]+([.][0-9]+)?$
PATTERN_MESSAGE=Write the number in full, with digits on both sides of the decimal point: 0.3, not .3 or 3.
```

The second keeps measurements written the same way: `0.3` is accepted, `.3` and `3.` are refused. A decimal comma is turned into a point before the check, so `0,3` is accepted too. `[.]` stands for the point itself (a bare `.` in a pattern means any character).

Write `PATTERN_MESSAGE=` in words the analyst can act on: what to type, with an example. Without it, the analyst sees *Doesn't match pattern:* followed by the expression.

### A figure with a question

`FIGURE=` adds a **View figure** button under the question. It opens the image in a pop-up over the screen, with the caption under it. Clicking the image shows it at full size. Esc, *Close* or a click outside closes it, and the analyst carries on where they were. Use it for drawings of the categories, a measuring convention, or a reference photo.

```ini
[TECHNICALCATEGORY]
TYPE=MENU
PROMPT=Technical category
MENU_FILE=menus/TECHNICALCATEGORY.csv
FIGURE=figures/TECHNICALCATEGORY.png
FIGURE_CAPTION=Redrawn after Soriano et al. 2007
```

- **The image** can be PNG, JPG, GIF, SVG or WebP. Keep it in `schemas/figures/`; the path is relative to the `schemas` folder, like a menu file.
- **The easy way:** in the Schema tab, open the question in **Edit field** (or **Add field**), choose the image under *Figure shown with this question* and save. RStone copies it to `schemas/figures/<FIELD>.<ext>` and writes the two lines for you. To replace it, choose another image; to remove it, tick *Remove the figure*.
- **The codebook** prints each figure with its question, and the **data package** includes the image files.
- A figure changes nothing in the data, so adding or replacing one doesn't create a new schema version.
- If you use a figure from a publication, check that you may reuse it, and credit it in the caption. Drawing your own version is usually simpler.

## 4. Field types

| `TYPE=` | Asked as | Stored as | Notes |
|---|---|---|---|
| `TEXT` | A one-line text box. | The text as typed. | Use `PATTERN=` to enforce a format. |
| `NUMERIC` | A text box for numbers. | A number with a decimal point. | Accepts `12.5` or `12,5` (stored as `12.5`). Anything else is refused. `INSTRUMENT` is treated as `NUMERIC`. |
| `MENU` | Buttons with key hints, or a dropdown (Settings → Data entry). | The option's code. | See [§5](#5-menus-codes-labels-and-definitions). |
| `BOOLEAN` | A menu with `True` and `False`. | `True` or `False`. | For Yes/No wording, use `TYPE=MENU` with `MENU=Yes,No`. |
| `NOTE` | A large text box. | The text. | Enter moves on; Shift+Enter starts a new line. |
| `IMAGE` | A file upload plus a path box. | The file path. | Uploads are copied to `data/images/` and named after the record ID (plus the field name if there are several image fields). |
| `DATETIME` | Not asked. | Date and time of saving. | Filled in automatically on every save. |

## 5. Menus: codes, labels and definitions

### Short lists: `MENU=`

```ini
[BLANK]
TYPE=MENU
PROMPT=Blank type
MENU=Flake,Blade,Bladelet,Core,Chunk
```

The text of each option is stored in the data. Put an option that contains a comma in double quotes: `MENU=Complete,"Proximal, nearly complete",Distal`. Avoid commas in options that conditions refer to, because condition values are also separated by commas (see [§7](#7-conditions-when-a-question-is-asked)).

### Codes, labels and definitions: `MENU_FILE=`

For anything that needs definitions or stable short codes, put the options in a CSV file, conventionally in `schemas/menus/`, with a header row:

```csv
code,label,definition
FLT,Flint,"Fine-grained siliceous rock from chalk, glassy lustre"
CHT,Chert,
OTH,Other,Any other material. Describe it in the next question.
```

```ini
[RAWMATERIAL]
TYPE=MENU
PROMPT=Raw material
MENU_FILE=menus/RAWMATERIAL.csv
```

- **`code`** is what's saved in the data file. Keep codes short, stable and free of spaces and commas. Conditions and checks refer to codes.
- **`label`** (optional) is what analysts see everywhere in the app: buttons, the record panel, the table, filters, charts and dialogs. You can change a label at any time without touching the data.
- **`definition`** (optional) appears under the options while the analyst moves between them, and is printed in the codebook. This is how a team applies the same criteria.

The first column may also be headed `value` or `name`. The definition column may be headed `description`. Wrap a value in double quotes if it contains a comma. A file without a header row is read the E5 way: one option per line, each stored as typed.

You don't have to write the file by hand. In the **Schema** tab, type options one per line as `code | label | definition`, and RStone writes `schemas/menus/<FIELD>.csv` for you.

### Which one to use

Both work, and one schema can mix them: a menu file for the lists that need labels or definitions, `MENU=` for the rest. `schemas/default.cfg` does exactly that: Raw material, Artifact class, Platform type, Termination, Tool type and Core type use files in `schemas/menus/default/`, and every other menu is a `MENU=` line.

- **`MENU=` (the E5 way):** everything stays in the `.cfg` file, and analysts see the options exactly as they're stored. Use it when the stored values already read well (`Yes,No`, `Quartz,Chert`).
- **`MENU_FILE=`:** one more file per list, but analysts see readable labels and definitions while the data keeps short codes.

In the Schema tab (**Add field** or **Edit field**), the options box decides for you:

- **One plain option per line** (`Chert`) goes into the `.cfg` as `MENU=`. No file is created.
- **If any line has a label or a definition** (`CHT | Chert | Fine-grained…`), the options go to a menu file and the `.cfg` gets a `MENU_FILE=` line. A question that already has a menu file keeps it, wherever it is, and every save rewrites that file. A new list goes to `schemas/menus/<FIELD>.csv`.
- **Several schemas in one RStone folder** can each have a question with the same name. Keep their menu files apart in a subfolder per schema (`menus/default/`, `menus/mysite/`), so one schema's list never replaces another's.

**To switch a question back to the one-file way**, open it in **Edit field**, keep only the code on each line (delete the ` | label | definition` parts) and save. The options move into the `.cfg` as `MENU=`, and analysts see the codes. The old CSV is no longer used, and you can delete it.

In **Schema file**, a question with a menu file shows only its `MENU_FILE=` line, not its options. Edit those in **Edit field**.

A menu file without a header row (one option per line, the E5 layout) also still works: each line is stored as typed.

## 6. Sections

A line `[*Name*]` starts a section, and every field after it belongs to that section until the next one.

```ini
[*Measurements*]
[LENGTH]
...
```

Sections appear as the strip above the question. Filled segments are done (click one to go back), the labelled segment is where you are, and hatched segments don't apply to the current record. The codebook is also organised by section.

## 7. Conditions: when a question is asked

A condition names a field, optionally `NOT`, then one or more values separated by commas:

```ini
CONDITION1=BLANK Flake                ; asked when BLANK is Flake
CONDITION1=BLANK Flake,Blade,Bladelet ; asked when BLANK is any of these
CONDITION1=BLANK NOT Core,Chunk       ; asked when BLANK is anything else
```

- Values are the stored **codes** (for a menu file, the `code` column), and they must match exactly, including capitals: `SpokeShave` and `Spokeshave` are different. A value that isn't one of the field's options is flagged as a warning when the schema is checked, because the question would never be asked for it.
- Several conditions combine with **and**. End a line with `OR` to combine it with the next line using **or**. An `OR` chain is evaluated first, then the **and** between chains:

  ```ini
  CONDITION1=BLANK Flake
  CONDITION2=CORTEX 0% OR
  CONDITION3=CORTEX 1-50%
  ; asked when BLANK is Flake and (CORTEX is 0% or CORTEX is 1-50%)
  ```

- **An unanswered field never satisfies a condition, not even a `NOT` condition.** A question that depends on something left empty isn't asked.
- While recording, if an earlier answer changes so that a question no longer applies, its answer is cleared automatically, so old answers never linger in fields that weren't asked. (The edit dialog shows every field and doesn't clear anything.)

The **yes/no gate** is a handy pattern for optional long answers:

```ini
[HASNOTES]
TYPE=MENU
PROMPT=Add a note?
MENU=Yes,No

[NOTES]
TYPE=NOTE
PROMPT=Notes
CONDITION1=HASNOTES Yes
```

## 8. Required and conditionally required

- `REQUIRED=True`: the question can't be skipped when it's asked. If it isn't asked because its conditions don't hold, it's simply left empty.
- `REQUIRED_IF=` uses the syntax of **one** condition. The question is required only when that condition holds: `REQUIRED_IF=RAWMATERIAL OTH`.
- If no field in the schema is required, the first field is treated as required.

Errors (a missing required answer, a number out of range, a pattern mismatch, a duplicate ID) appear in red under the question and must be fixed before moving on. If a required answer turns out to be missing when the record is saved, RStone takes you straight to it.

## 9. Soft checks: warnings that can be overridden

Some values are usually mistakes but are occasionally right: a width larger than the length on a side-struck flake, thickness larger than width on a chunk. A soft check catches these while the piece is still in your hand, without blocking genuine exceptions.

```ini
[WIDTH]
TYPE=NUMERIC
PROMPT=Width (mm)
CHECK1=WIDTH <= LENGTH | Width is larger than length

[WEIGHT]
TYPE=NUMERIC
PROMPT=Weight (g)
CHECK1=WEIGHT > 0 | A weight of zero is unusual

[KIND]
TYPE=MENU
MENU=A,B
CHECK1=KIND != 'B' | B is rare at this site
```

The format is `FIELD operator VALUE | message`:

- **Operators:** `<`, `<=`, `>`, `>=`, `=`, `!=`.
- **The value** is another field's name, a number, or text in single quotes.
- **The message** after `|` is shown to the analyst. Leave it out and RStone writes one for you.
- Numbers are compared as numbers; a decimal comma is understood. Text can only be compared with `=` or `!=`.
- **IF, optional:** a check can apply to some pieces only. Add `IF` and a second comparison before the `|`, and the check runs only on records where that comparison holds:

  ```ini
  CHECK1=PORTION = 'Complete' IF CLASS = 'CompFlake' | A complete flake should have Portion = Complete
  ```

  This catches two answers that contradict each other, which conditions can't do: a complete flake recorded as proximal would otherwise go on to be asked the questions for complete flakes.
- **A check is skipped while either value is empty** (and while a value in its IF is empty). It runs as soon as both values are known, whichever of the two questions is answered second, and again if you go back and change either one.

**What the analyst sees.** A yellow note under the question, for example *"Width is larger than length (52.1 vs 23.4). Press Enter again to keep this value, or correct it."* Pressing Enter (or Next) again, or choosing the same menu answer again, keeps the value. In the edit dialog, the warning appears at the top, and choosing **Save changes** a second time keeps the values.

**Afterwards.** Every record that kept a value despite a check is listed in **Explore & check → Data quality** as *Check: …*, so the exceptions can be reviewed together.

Checks don't block anything, so adding or removing one mid-project is always safe and doesn't start a new schema version.

## 10. Record IDs

- The field marked `UNIQUE=True` is the record ID. If none is marked, the first field is used. Mark **only one** field: only the first `UNIQUE` field is enforced.
- A duplicate ID is refused as soon as it's entered, and again when the record is saved, so a record can never be overwritten by accident.
- What the ID box holds after a save is set in **Settings → Data entry**: *kept the same* (you edit it) or *auto-incremented* (`EX-0041` becomes `EX-0042`; leading zeros are kept).
- `Ctrl+D` and *New from this* start the copy with the next number when the ID ends in digits (otherwise the ID box starts empty).
- Use `PATTERN=` to enforce your ID format, for example `PATTERN=^EX-[0-9]{4}$`.

## 11. Columns RStone adds

Don't declare these; they're added automatically.

| Column | Contents |
|---|---|
| `DATEOFDATAENTRY` | When the record was saved, as `YYYY-MM-DD HH:MM:SS` on the computer's clock. |
| `SCHEMAVERSION` | The schema version the record was entered with (see [§12](#12-schema-versions-and-changing-a-schema-mid-project)). Empty for records saved with early versions of RStone, which didn't store it. |

## 12. Schema versions and changing a schema mid-project

Every saved record, and every record changed in the edit dialog, stores `SCHEMAVERSION`, such as `1.0@3f9a2c1d`: your `VERSION=` if you set one, then a fingerprint of the schema's meaning (fields, prompts, types, options, labels, conditions, ranges, patterns, required, ID). The fingerprint changes when any of these changes. It doesn't change for comments, layout, help text, definitions or soft checks.

Each version is archived the first time it's loaded, in `schemas/history/<schema>@<fingerprint>.json` (with all options, labels and definitions) plus a copy of the `.cfg`. Records entered months ago can always be interpreted. Data quality also uses the archive to avoid flagging a record as missing a question that was added after it was entered (only for records that have a schema version stored).

Changing a schema during a project is sometimes necessary. Some changes are safe; others change what existing data means.

| Change | Safe? | What happens |
|---|---|---|
| Add a question | Yes | Old records have it empty. Answer it for them with **Fill in a question** in View records (see below). Data quality doesn't flag the earlier records for it, as long as they have a schema version stored. |
| Add a menu option | Yes | |
| Change a prompt, help text, label or definition | Yes | The data is unchanged. (A prompt or label change gives a new fingerprint, so the archive keeps both wordings.) |
| Add, remove or edit a soft check | Yes | |
| Remove a question | Yes | Its column and data are kept in the file, just no longer asked. |
| Make a range or pattern stricter | Careful | Old records outside it are listed in Data quality. |
| Change a condition | Careful | Old records follow the old rule. Say so in the schema `DESCRIPTION` or project notes. |
| **Rename or recode an option** | **No** | Old records keep the old code, which is no longer in the menu. Add a new option instead, and if needed change the old records to it with **Change several records** in View records. To show an option more clearly without changing its code, change its label instead: that is always safe. |
| **Rename a field** | **No** | The data stays in the old column. Add a new field instead. |

For any change, bump `VERSION=`, tell the team, and finish any record in progress first: applying a schema restarts the current record.

**Answering a new question for records you already have.** In View records, filter to the records you want (or none for all), then choose **Fill in a question**. Pick the question; by default RStone goes through only the records where it's still empty and where it applies (its conditions are met), and tells you how many that is. Data entry then shows that one question for each record in turn, with the record's other answers beside it. Answer with the usual buttons and keys: the answer is saved straight away and the next record opens. Esc (*Skip*) leaves a record as it is, Shift+Enter goes back one, and *Stop* ends it early. Each answer is in the audit log as *fill-in*. Fill in and Change several records change only that one answer, so the record keeps the schema version it was entered with.

## 13. Editing a schema in the app

The **Schema** tab has five tabs. The first three are forms for one question at a time, and most changes are made there: what the question is on the left, when it is asked on the right. **Schema file** has the whole file as text, for bigger changes. Use whichever you prefer: the forms write the same text you would type.

- **Edit field:** pick a question from the list, grouped by section, and change any of the settings listed under *Add field*. Under its conditions, **In the schema file** shows the question's lines as they are saved now. Saving rewrites the field's menu file, if it has one, or moves its options into the `.cfg` when they're plain (see [§5](#which-one-to-use)). Settings the form doesn't show (`REQUIRED_IF`, `UNIQUE`, comments) are kept, and so is the section. If nothing has changed, the file is left exactly as it is; saves keep the file's line endings, so a schema made on Windows stays a Windows file. *Reset to current* goes back to what is saved.
- **Add field:** the question as analysts will see it, the field name (the column in the data file), the type of answer (a menu, a short text, a number, a note, true or false, or an image) and **Place it**: at the start of any section, after any question, or at the end. Then the optional settings: help text, a figure with its caption, menu options as `code | label | definition`, the minimum and maximum for a number, a pattern for a text or a number, soft checks, required, carried over, and conditions.
- **When to ask it,** in both forms: each row reads as a sentence. Pick a question, then *is* or *is not*, then its answers; for a menu question the answers are picked from its options, so they can't be mistyped. *Is not* means the question has an answer, and not one of these. Between rows, choose *and* or *or*. Under the rows, **In words** spells out the rule as RStone will apply it: rows joined by *or* form a group, and every group must hold, so "A or B, and C" means (A or B) and C. The rows are written as `CONDITION1`, `CONDITION2`… exactly as in [§7](#7-conditions-when-a-question-is-asked).
- **Reorder / delete:** pick a question, then *Move up* and *Move down* one step at a time (at the edge of a section the question moves into the next section), or *Move to* a place chosen from the same list as *Place it*. *Delete question* removes it from the schema; its lines in the file are shown beside the list first. Deleting a field doesn't delete its data.
- **Schema file:** the whole `.cfg` file as text, for comments, changes to several questions at once, or settings the forms don't show. It has line numbers, long lines fold at the edge of the window (a folded part has no number of its own), and question headers, settings, comments and the `NOT`/`OR`/`IF` of conditions are in colour. **Ctrl+F** finds and **Ctrl+H** replaces. *Validate* checks it without saving; *Apply & save* checks it, saves it and reloads it.
- **Info:** a summary of the loaded schema.

Every save is checked first (see [§17](#17-checking-a-schema-errors-and-warnings)), so a schema with errors is never written. That includes changes that would break another field: deleting a field that another field's condition uses is refused, with the condition named. Warnings are shown after saving, and under the text in **Schema file**. You can also edit the file in any text editor; reload it in Settings → Schema file → *Load selected schema*, and any problems are listed as it loads.

## 14. A complete example: the default schema

[`schemas/default.cfg`](../schemas/default.cfg) records the attributes most lithic studies have in common, and between them its 32 questions use every kind of setting. Comments in the file say what each part shows. A complete flake gets 21 questions, a core 16.

| Section | Questions | What it shows |
|---|---|---|
| Context | Specimen ID, Square, Layer | Project settings in `[RStone]`, including `VERSION=`. A unique ID with `PATTERN=` and help text. Square and layer carried over with `CARRY=True`. |
| Raw material | Raw material, Describe the raw material, Burnt? | A menu file with codes, labels and definitions. A question asked only when the answer is *Other*, and required when it's asked. |
| Class | Artifact class, Blank of the tool | A question asked only for retouched tools. |
| Completeness and cortex | Completeness, Cortex cover | `OR`: completeness is asked for flakes, blades and bladelets, and for tools made on one. |
| Dorsal face | Number of dorsal scars, Dorsal scar pattern | An `OR` chain combined with **and** a `NOT` condition (not for fully cortical pieces). A numeric range. A condition on a number (`NOT 0,1`). |
| Platform and termination | Platform type, Platform width, Platform thickness, Bulb of percussion, Termination | Conditions that follow an earlier answer. Soft checks against measurements taken later. A figure with a caption, opened from the question. |
| Retouch | Tool type, Retouch position, Retouch location, Retouch extent | Questions asked only for retouched tools. |
| Core | Core type, Number of scars on the core, Main products | Questions asked only for cores. |
| Measurements | Length, Width, Thickness, Mass | `REQUIRED_IF`: length is required only for complete pieces. A pattern with its message: numbers written in full (`0.3`, not `.3`). Soft checks, including an upper limit that catches a slipped decimal point. |
| Documentation | Photographed?, Photo, Add a note?, Notes | An image field, and the yes/no gate in front of a notes box. |

The menu files are in [`schemas/menus/default/`](../schemas/menus/default) and the figure is [`schemas/figures/TERMINATION.svg`](../schemas/figures/TERMINATION.svg). The definitions are short working definitions in common use. Replace them with your project's own criteria.

Two settings aren't used, because a plain menu reads better here: `TYPE=BOOLEAN` (see [§4](#4-field-types)) and a menu option in double quotes (see [§5](#5-menus-codes-labels-and-definitions)).

To adapt the schema, save a copy under your project's name first (`schemas/mysite.cfg`), with its menu files in their own folder (`schemas/menus/mysite/`), and change the copy. The example data in `examples/example-data.csv` follow `default.cfg` as it's distributed. They're opened from the welcome dialog: see the [user guide](USER_GUIDE.md#the-example-project).

## 15. Importing an XLSForm (ODK, KoboToolbox)

**Settings → Schema file → import an XLSForm** converts a form designed as an XLSForm into a new schema with its own data file. Your current schema and data aren't touched.

| XLSForm | Becomes |
|---|---|
| `text`, `barcode` | `TEXT` (`NOTE` with the `multiline` appearance) |
| `integer`, `decimal`, `range` | `NUMERIC` (a range's start and end become `MIN`/`MAX`) |
| `select_one list` + the `choices` sheet | `MENU` with a menu file. Choice `name` becomes the code, `label` the label, and an optional `definition` or `description` column the definition. |
| `image` | `IMAGE` |
| `date` | `TEXT` with a `YYYY-MM-DD` pattern |
| `label`, `hint`, `required` | `PROMPT`, `HELP`, `REQUIRED` |
| `relevant` | `CONDITION` lines: comparisons with `=`, `!=`, `selected()`, `not()`, joined by `and`, or by `or` (in brackets when mixed with `and`) |
| `constraint`: `. >= 0 and . <= 500` | `MIN` / `MAX` |
| `constraint`: `regex(., '...')` | `PATTERN`, with the `constraint_message` as its `PATTERN_MESSAGE` |
| `constraint`: `. <= ${other}` | a soft check, with the `constraint_message` as its message |
| `begin_group` / `end_group` | sections |
| `settings` sheet: `form_id`, `form_title`, `version` | `TABLE`, `DESCRIPTION`, `VERSION` |

A question named like an ID (`id`, `specimen_id`, `catalogue_no`, `find_number`…) becomes the record ID. Otherwise an `ID` field is added first.

Anything that can't be converted is listed in the import notes rather than lost silently: `select_multiple` becomes text, while calculations, repeats, notes, device metadata and more complex expressions are skipped. One difference to remember: in ODK a `!=` condition is true when the other question is empty, but in RStone it isn't (see [§7](#7-conditions-when-a-question-is-asked)).

An example form is in [`examples/lithic-form-xlsform-example.xlsx`](../examples/lithic-form-xlsform-example.xlsx).

## 16. Compatibility with E5

RStone reads the CFG format of E5 by Shannon McPherron (<https://github.com/surf3s/E5>): blocks, `TYPE`, `PROMPT`, `MENU`, `MENU_FILE` (one per line), `CONDITION`s with `NOT`/`OR`, `CARRY`, `UNIQUE` and `REQUIRED`. E5's other settings are ignored. RStone adds sections, `HELP`, quoted menu options, menu files with codes/labels/definitions, `MIN`/`MAX`, `PATTERN` (with `PATTERN_MESSAGE`), `REQUIRED_IF`, `CHECK`s, and the `VERSION`/`DESCRIPTION`/`AUTHOR` project settings.

## 17. Checking a schema: errors and warnings

RStone checks a schema whenever it's validated, saved, uploaded or loaded.

**Errors** are mistakes that would stop questions from working. *Validate* lists them all, *Apply & save* and the Add / Edit / Reorder / Delete field forms refuse to save while there are any, and if a schema with errors is loaded (for example after editing it in a text editor), a dialog lists them before anyone records.

| Error | What it means and how to fix it |
|---|---|
| *Schema has no field definitions* | Add at least one `[FIELD]` block. |
| *X is defined more than once* | Two blocks have the same name, and the second would silently replace the first. Rename or remove one. |
| *X: CONDITION1 refers to Y, which isn't a field in this schema* | A misspelt or deleted field: the question would never be asked. Correct the name, or remove the condition. The same for `REQUIRED_IF`. |
| *X: CONDITION1=… should be a field name then its values* | Write it as `FIELD value1,value2`, for example `BLANK Flake,Blade`. |
| *X: CONDITION1 refers to the field itself* | A question can't depend on its own answer. |
| *X: PATTERN=… isn't a valid regular expression* | Data entry would fail on this question. Check the brackets; see [§10](#10-record-ids) for examples. |
| *X: PATTERN_MESSAGE= is the message for a PATTERN=, and there's no PATTERN= here* | Add the `PATTERN=`, or remove the message. |
| *X: MIN=… isn't a number* / *MIN is larger than MAX* | Correct the range. |
| *X is a MENU with no options* | Add `MENU=` or `MENU_FILE=`, or change the type. |
| *X: the menu file … wasn't found* | Check the path, relative to `schemas/`, and that the file was copied along with the `.cfg`. |
| *X: menu option 'Y' is listed twice* | Remove the duplicate from `MENU=` or the menu file. |
| *X: CHECK refers to unknown field 'Y'* | Correct the field name in the check. Field names aren't case-sensitive. |
| *Field X: can't read the check '…'* | Write it as `FIELD <= OTHERFIELD \| message`, with one of `< <= > >= = !=`. |
| *[X Y]: a field name can't contain spaces, commas, quotes or '='* | Use letters, digits and underscores, for example `EDGE_ANGLE`. |
| *SCHEMAVERSION is filled in by RStone* | Rename the field. |

**Warnings** are probably typos, but might be intended. They're listed by *Validate*, under the editor after saving, and in a notification when the schema loads. They don't block anything.

| Warning | What it means |
|---|---|
| *X: CONDITION1 uses Y, which is not an option of Z* | The question is never asked for that value. Usually a typo or a difference in capitals (conditions use the codes, exactly). |
| *X: TYPE=… isn't a known type* | The question is asked as a text answer. Known types are in [§4](#4-field-types). |

Other messages:

| Message | Fix |
|---|---|
| *Figure file not found: …* (in the pop-up and the codebook) | Check the `FIGURE=` path, relative to `schemas/`, or choose the image again in Edit field. |
| *A figure must be a PNG, JPG, GIF, SVG or WebP image* | Save the figure in one of those formats and choose it again. |
| *The option '…' contains a semicolon* (Add / Edit field) | Use a comma, a dash or a slash instead: in a `.cfg` file a `;` starts a comment. |

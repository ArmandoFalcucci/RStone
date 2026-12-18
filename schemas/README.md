# Schemas

This folder holds your schemas: the `.cfg` files that define the questions RStone asks.

- `default.cfg`: the attributes most lithic studies have in common, in 32 questions. It uses every kind of setting a schema can have, with comments saying what each part shows, so it's also the worked example for the [schema reference](../docs/SCHEMA_REFERENCE.md#14-a-complete-example-the-default-schema).
- `menus/`: option lists, one CSV per list, with a code, a label and a definition for each option. `menus/default/` holds the six lists `default.cfg` uses: raw material, artifact class, platform type, termination, tool type and core type.
- `figures/`: images analysts can open with a question (`FIGURE=`), such as drawings of the categories. `TERMINATION.svg` is the one `default.cfg` shows with its termination question.
- `history/`: one archived copy of every schema version that records were entered with. RStone writes it automatically. Don't edit or delete these files: they document your data.

To make your own schema, save a copy of `default.cfg` under your project's name (for example `mysite.cfg`), put its menu files in their own folder (`menus/mysite/`), and change the copy. That way an update to RStone never overwrites your schema, and the example data still match `default.cfg`.

You can edit a schema in the app (**Schema** tab, then **Validate** and **Apply & save**) or in any text editor. Switch between schemas in **Settings → Schema file**.

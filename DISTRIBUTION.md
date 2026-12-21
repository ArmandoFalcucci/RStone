# Setting up RStone for your own project

Each project is one copy of the RStone folder: the app, the schema and the data together, in one Git repository. For a second site or season, make a second copy in its own folder. Copies don't share anything.

## Setting up a project

You need R 4.2 or later (RStudio recommended), [Git](https://git-scm.com/downloads), and an account on GitHub or another Git host such as GitLab or your institution's server.

1. Get the code. In a terminal, or the Terminal tab in RStudio:

   ```bash
   git clone https://github.com/ArmandoFalcucci/RStone.git MyProject
   cd MyProject
   ```

2. Install the R packages, in R from inside `MyProject/`:

   ```r
   source("install.R")
   ```

3. Point the copy at your own repository. Create an empty repository on GitHub (no README, no license, nothing in it), keep it private while the data are unpublished, then:

   ```bash
   git remote set-url origin https://github.com/YOU/MyProject.git
   git push -u origin main
   ```

   From now on, pushes from this folder go to your repository, not to RStone's.

4. Start the app with `shiny::runApp()`. The welcome dialog asks for:

   - the site name, e.g. "Trial Cave" or "Site X 2024"
   - your name as analyst, which goes into the audit log
   - the data file: the suggested `data/data.csv` is fine, though a name after the site (`data/sitex.csv`) helps when you have several projects
   - the schema: start from `default.cfg` and adapt it in the Schema tab, or upload your own. `default.cfg` uses every setting, and the [schema reference](docs/SCHEMA_REFERENCE.md) explains them.

   *Start* creates `config.json` and an empty data file, and you can begin recording. Everyone who records should read the [user guide](docs/USER_GUIDE.md) first, especially the team rules.

## Committing your work

After each session, use **Commit & push** in the Export & Git tab. It commits the data file and its JSON copy, `audit.log` and the `schemas/` folder (including `schemas/history/`, the archive of every schema version used), and, if you use Bag counts, the counts file and its setup folder, with a message giving the record count and your name, and pushes.

From a terminal, the same thing is:

```bash
git add -A
git commit -m "Unit 3: 47 flakes"
git push
```

`git add -A` also picks up `data/images/`. To keep images out of Git, uncomment the `data/images/` line in `.gitignore`.

These stay on your computer and are never committed:

- `config.json`, this computer's settings. The app recreates it from the welcome dialog. To keep it in your own repository anyway, add it once with `git add -f config.json`.
- `log/`, the technical log
- `captured_plots.rds`, the charts waiting in the Report builder
- `backups/`, the last 50 versions of the data file plus a daily copy in `backups/daily/`
- `*.lock` and `*.tmp.*` files, used while saving

## Getting updates to the app

To take a newer version of RStone without touching your data, add the RStone repository once as `upstream`, then merge from it whenever you want to update:

```bash
git remote add upstream https://github.com/ArmandoFalcucci/RStone.git   # once

git fetch upstream
git merge upstream/main
```

Your data, audit log and your own schemas aren't part of the RStone repository, so they merge without trouble. A conflict can only come up in a file you both changed, usually `schemas/default.cfg` if you edited it in place. To avoid that, save your schema under its own name. If you don't want updates, skip this.

## Working on more than one computer

Clone your project repository on the second computer, run `source("install.R")` once there, then `shiny::runApp()`. Commit and push on one computer before you pull and continue on the other. The audit log records the time and analyst of each change, so you can always see who did what.

Don't record on two computers at once into the same file through Git or a synced folder (Dropbox, OneDrive and so on): the changes can't be merged. The [user guide](docs/USER_GUIDE.md#several-people-on-one-dataset) explains the options for several people on one dataset.

## Several projects

Clone RStone again into a new folder and point it at a new repository:

```bash
git clone https://github.com/ArmandoFalcucci/RStone.git SiteX-2024
cd SiteX-2024
git remote set-url origin https://github.com/YOU/SiteX-2024.git
git push -u origin main
```

Each project has its own `config.json`, data, audit log and backups.

## Starting from a zip

If you downloaded RStone as a zip instead of cloning it, you can set up Git from RStudio. Once per computer:

```r
install.packages("usethis")
usethis::use_git_config(user.name = "Your Name", user.email = "you@example.com")
usethis::create_github_token()   # opens GitHub: generate a token and copy it
gitcreds::gitcreds_set()         # paste the token
```

Then once per project, with the project open:

```r
usethis::use_git()                    # makes the folder a Git repository (answer yes to the commit)
usethis::use_github(private = TRUE)   # creates a private repository on GitHub and pushes
```

## Inside a project that's already on GitHub

If your research project already has a repository, RStone can sit in a subfolder of it, for example `lithics/`:

1. In your local copy of that repository, unzip RStone into `lithics/` and copy your schema into `lithics/schemas/`.
2. Commit the subfolder once, from RStudio's Git tab or with `git add lithics`, `git commit -m "Add RStone"` and `git push`.
3. Start RStone from an R project made in the subfolder, or from the main project with `shiny::runApp("lithics")`.

**Commit & push** then commits the data, audit log and schemas into that repository and pushes them. RStone's own `.gitignore` keeps `config.json`, `backups/` and `log/` out. Don't run `usethis::use_git()` or `use_github()` in this case, since the repository already exists.

## Leaving RStone

Nothing is locked into the app. The data are a CSV that opens in Excel, R or Python, with a JSON copy; the schema is a text file; the audit log is one JSON object per line. If you move to another tool, take the `data/` folder with you.

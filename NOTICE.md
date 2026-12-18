# Third-party notices

RStone is not affiliated with or endorsed by the authors of the projects below.

## E5

RStone uses the configuration-file (CFG) format and the conditional data-entry approach of E5 by Shannon P. McPherron (Max Planck Institute for Evolutionary Anthropology).

- Project: <https://github.com/surf3s/E5>
- License: MIT
- Copyright (c) 2024 Shannon P. McPherron

E5 builds on E4 (Shannon McPherron with Harold L. Dibble) and on Entrer Trois (with Simon Holdaway). The idea of a schema-driven sequence of questions, where a question is skipped when its conditions aren't met, comes from this line of programs.

RStone was written separately in R and Shiny and contains no E5 code. It adds to the CFG syntax: sections (`[*Section Name*]`), numeric ranges (`MIN=`, `MAX=`), patterns (`PATTERN=`), conditional requirements (`REQUIRED_IF=`), option files (`MENU_FILE=`) with labels and definitions, help text, figures and soft checks.

The E5 license:

```
MIT License

Copyright (c) 2024 Shannon P. McPherron

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in all
copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
SOFTWARE.
```

## R packages

RStone needs these packages from CRAN. None of their code is included in this repository; `install.R` installs them.

- GPL: shiny, shinydashboard, shinyWidgets, DT, base64enc, rmarkdown, foreign
- MIT: shinyjs, ggplot2, dplyr, readr, tidyr, scales, rlang, later, jsonlite, readxl, zip, testthat, shinyAce (which includes the Ace editor, under a BSD license)

The exact license of each package is on its CRAN page, `https://cran.r-project.org/package=NAME`.

## Fonts

`www/fonts/` contains Atkinson Hyperlegible Next and Atkinson Hyperlegible Mono (Copyright 2020-2024 The Atkinson Hyperlegible Next Project Authors, designed for the Braille Institute of America), under the SIL Open Font License 1.1. The license texts are in `www/fonts/OFL-AtkinsonHyperlegibleNext.txt` and `www/fonts/OFL-AtkinsonHyperlegibleMono.txt`. The font files are unmodified copies from Fontsource.

## Schemas and example data included

`schemas/default.cfg`, its menu files in `schemas/menus/default/` and the drawing `schemas/figures/TERMINATION.svg` were written and drawn for RStone. The menu definitions are short working definitions in common use. The example data in `examples/example-data.csv` are invented: 60 made-up pieces, not from any real site or collection. Use all of these, change them or replace them with your own.

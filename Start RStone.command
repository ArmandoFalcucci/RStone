#!/bin/bash
# Starts RStone. Double-click this file.
# The first time, it installs the R packages RStone needs, which takes a few minutes.
cd "$(dirname "$0")" || exit 1

pause_and_exit() { echo; read -n 1 -s -r -p "Press any key to close this window."; echo; exit "${1:-1}"; }

if [ ! -f "start.R" ]; then
  echo "This file has to be in the RStone folder, next to start.R and app.R."
  pause_and_exit 1
fi

RSCRIPT="$(command -v Rscript)"
for p in /Library/Frameworks/R.framework/Resources/bin/Rscript /usr/local/bin/Rscript /opt/homebrew/bin/Rscript; do
  [ -z "$RSCRIPT" ] && [ -x "$p" ] && RSCRIPT="$p"
done
if [ -z "$RSCRIPT" ]; then
  echo "R was not found on this computer."
  echo "Install R from https://cran.r-project.org/ and then double-click Start RStone again."
  pause_and_exit 1
fi

"$RSCRIPT" start.R || { echo; echo "RStone stopped with the message above."; pause_and_exit 1; }

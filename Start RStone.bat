@echo off
rem Starts RStone. Double-click this file.
rem The first time, it installs the R packages RStone needs, which takes a few minutes.
title RStone
cd /d "%~dp0"

if not exist "start.R" (
  echo This file has to be in the RStone folder, next to start.R and app.R.
  echo If you opened it from inside the zip file, extract the zip first:
  echo right-click the zip file, choose Extract All, and start RStone from the extracted folder.
  echo.
  pause
  exit /b 1
)

set "RSCRIPT="
set "RHOME="
for /f "tokens=2,*" %%a in ('reg query "HKCU\SOFTWARE\R-core\R" /v InstallPath 2^>nul ^| find "InstallPath"') do set "RHOME=%%b"
if not defined RHOME for /f "tokens=2,*" %%a in ('reg query "HKLM\SOFTWARE\R-core\R" /v InstallPath 2^>nul ^| find "InstallPath"') do set "RHOME=%%b"
if defined RHOME if exist "%RHOME%\bin\Rscript.exe" set "RSCRIPT=%RHOME%\bin\Rscript.exe"
if not defined RSCRIPT for %%r in ("%ProgramFiles%\R" "%LOCALAPPDATA%\Programs\R") do for /f "delims=" %%d in ('dir /b /ad "%%~r\R-*" 2^>nul') do if exist "%%~r\%%d\bin\Rscript.exe" set "RSCRIPT=%%~r\%%d\bin\Rscript.exe"
if not defined RSCRIPT for /f "delims=" %%p in ('where Rscript.exe 2^>nul') do if not defined RSCRIPT set "RSCRIPT=%%p"

if not defined RSCRIPT (
  echo R was not found on this computer.
  echo Install R from https://cran.r-project.org/ and then double-click Start RStone again.
  echo.
  pause
  exit /b 1
)

"%RSCRIPT%" "start.R"
if errorlevel 1 (
  echo.
  echo RStone stopped with the message above.
  pause
)

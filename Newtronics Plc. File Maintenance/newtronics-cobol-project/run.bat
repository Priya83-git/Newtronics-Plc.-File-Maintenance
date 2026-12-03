@echo off
set COB_CC=%LOCALAPPDATA%\GnuCOBOL\mingw64\bin\gcc.exe
set PATH=%LOCALAPPDATA%\GnuCOBOL\bin;%LOCALAPPDATA%\GnuCOBOL\mingw64\bin;%PATH%
cobc.exe -x init_master.cob -o init_master.exe
cobc.exe -x newtronics_maint.cob -o newtronics_maint.exe
cobc.exe -x -free print_results.cob -o print_results.exe
.\init_master.exe
.\newtronics_maint.exe
.\print_results.exe
echo === STOCK ARCHIVE FILE ===
type ARCHIVE.DAT
echo === ERROR FILE ===
type ERROR.DAT

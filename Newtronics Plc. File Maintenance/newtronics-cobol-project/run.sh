#!/usr/bin/env bash
set -e
echo "Compiling COBOL programs with GnuCOBOL (cobc)..."
cobc -x -free init_master.cob -o init_master
cobc -x -free newtronics_maint.cob -o newtronics_maint
cobc -x -free print_results.cob -o print_results

echo "1. Initializing Indexed Master Files..."
./init_master

echo "2. Running Newtronics File Maintenance Program..."
./newtronics_maint

echo "3. Output Reports:"
./print_results
echo "=== STOCK ARCHIVE FILE ==="
cat ARCHIVE.DAT || true
echo "=== ERROR FILE ==="
cat ERROR.DAT || true

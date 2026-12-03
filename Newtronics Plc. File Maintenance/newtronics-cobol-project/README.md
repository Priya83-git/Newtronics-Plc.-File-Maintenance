# Newtronics Plc. File Maintenance Program (COBOL)

Complete COBOL solution implementing the Newtronics Plc. batch file maintenance specification, complete with sample test data and build scripts for **GnuCOBOL (`cobc`)**.

## Project Files
- `newtronics_maint.cob` — Main file maintenance program featuring:
  - Internal `SORT` with `INPUT PROCEDURE` (pre-sort validation & contained sub-program check-digit calculation) and `OUTPUT PROCEDURE` (indexed master file updates).
  - Contained sub-program `CHECK-DIGIT-PROG` (no global data) using modulus 11 weights `7, 6, 5, 4, 3, 2`.
  - Indexed `STOCK.IDX` (primary key `StockNumber`, alternate key with duplicates `SupplierNumber`) and `SUPPLIER.IDX` (primary key `SupplierNumber`, alternate key with duplicates `SupplierName`).
  - Sequential `ARCHIVE.DAT` and `ERROR.DAT`.
- `init_master.cob` — Utility program to create and populate initial `STOCK.IDX` and `SUPPLIER.IDX` indexed files.
- `print_results.cob` — Utility program to display the contents of the indexed master files after execution.
- `TRANS.DAT` — Unsorted, unvalidated sample transaction test file covering valid inserts, updates, deletions, archive moves, and error cases.
- `run.sh` / `run.bat` — One-click compile and run scripts for Linux/macOS and Windows.

## How to Run

### Prerequisites
Install **GnuCOBOL** (`cobc`):
- **Ubuntu/Debian:** `sudo apt-get install gnucobol`
- **macOS (Homebrew):** `brew install gnucobol`
- **Windows:** Install GnuCOBOL (via MSYS2 `pacman -S mingw-w64-x86_64-gnucobol` or GnuCOBOL Windows binaries) and ensure `cobc` is in your `PATH`.

### Quick Start
- **Linux / macOS:**
  ```bash
  chmod +x run.sh
  ./run.sh
  ```
- **Windows:**
  Double-click `run.bat` or run `run.bat` in Command Prompt.

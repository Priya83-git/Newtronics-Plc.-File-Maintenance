       IDENTIFICATION DIVISION.
       PROGRAM-ID. PRINT-RESULTS.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT STOCK-MASTER ASSIGN TO "STOCK.IDX"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS SEQUENTIAL
               RECORD KEY IS SM-STOCK-NUM
               ALTERNATE RECORD KEY IS SM-SUPP-NUM WITH DUPLICATES.
           SELECT SUPP-MASTER ASSIGN TO "SUPPLIER.IDX"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS SEQUENTIAL
               RECORD KEY IS SUP-NUM
               ALTERNATE RECORD KEY IS SUP-NAME WITH DUPLICATES.

       DATA DIVISION.
       FILE SECTION.
       FD  STOCK-MASTER.
       01  STOCK-MASTER-REC.
           05  SM-STOCK-NUM            PIC 9(7).
           05  SM-QTY-IN-STOCK         PIC 9(5).
           05  SM-PRICE                PIC 9(4)V99.
           05  SM-REORDER-LEVEL        PIC 9(3).
           05  SM-REORDER-QTY          PIC 9(5).
           05  SM-SUPP-NUM             PIC X(4).

       FD  SUPP-MASTER.
       01  SUPP-MASTER-REC.
           05  SUP-NUM                 PIC X(4).
           05  SUP-NAME                PIC X(20).
           05  SUP-ADDR                PIC X(40).

       WORKING-STORAGE SECTION.
       01  WS-EOF                      PIC X VALUE 'N'.

       PROCEDURE DIVISION.
       REPORT-PARA.
           DISPLAY "=== SUPPLIER MASTER FILE ==="
           OPEN INPUT SUPP-MASTER
           MOVE 'N' TO WS-EOF
           PERFORM UNTIL WS-EOF = 'Y'
               READ SUPP-MASTER NEXT RECORD
                   AT END MOVE 'Y' TO WS-EOF
                   NOT AT END
                       DISPLAY SUP-NUM " | " SUP-NAME " | " SUP-ADDR
               END-READ
           END-PERFORM
           CLOSE SUPP-MASTER

           DISPLAY "=== STOCK MASTER FILE ==="
           OPEN INPUT STOCK-MASTER
           MOVE 'N' TO WS-EOF
           PERFORM UNTIL WS-EOF = 'Y'
               READ STOCK-MASTER NEXT RECORD
                   AT END MOVE 'Y' TO WS-EOF
                   NOT AT END
                       DISPLAY SM-STOCK-NUM " | QTY:" SM-QTY-IN-STOCK
                               " | PRC:" SM-PRICE " | LVL:" SM-REORDER-LEVEL
                               " | RQTY:" SM-REORDER-QTY " | SUP:" SM-SUPP-NUM
               END-READ
           END-PERFORM
           CLOSE STOCK-MASTER
           STOP RUN.

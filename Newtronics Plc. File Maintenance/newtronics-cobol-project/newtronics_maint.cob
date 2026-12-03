       IDENTIFICATION DIVISION.
       PROGRAM-ID. NEWTRONICS-MAINT.
       AUTHOR. STUDENT.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT TRANS-FILE ASSIGN TO "TRANS.DAT"
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT SORT-WORK ASSIGN TO "SORTWORK.TMP".
           SELECT STOCK-MASTER ASSIGN TO "STOCK.IDX"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS RANDOM
               RECORD KEY IS SM-STOCK-NUM
               ALTERNATE RECORD KEY IS SM-SUPP-NUM WITH DUPLICATES
               FILE STATUS IS WS-STOCK-STATUS.
           SELECT SUPP-MASTER ASSIGN TO "SUPPLIER.IDX"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS RANDOM
               RECORD KEY IS SUP-NUM
               ALTERNATE RECORD KEY IS SUP-NAME WITH DUPLICATES
               FILE STATUS IS WS-SUPP-STATUS.
           SELECT STOCK-ARCHIVE ASSIGN TO "ARCHIVE.DAT"
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT ERROR-FILE ASSIGN TO "ERROR.DAT"
               ORGANIZATION IS LINE SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD  TRANS-FILE.
       01  TRANS-REC.
           05  TR-TYPE                 PIC X.
           05  TR-REST                 PIC X(59).

       SD  SORT-WORK.
       01  SORT-REC.
           05  SR-TYPE                 PIC 9.
           05  SR-KEY                  PIC X(7).
           05  SR-DATA                 PIC X(52).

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

       FD  STOCK-ARCHIVE.
       01  ARCHIVE-REC.
           05  AR-STOCK-NUM            PIC 9(7).
           05  AR-QTY-IN-STOCK         PIC 9(5).
           05  AR-PRICE                PIC 9(4)V99.
           05  AR-REORDER-LEVEL        PIC 9(3).
           05  AR-REORDER-QTY          PIC 9(5).
           05  AR-SUPP-NUM             PIC X(4).

       FD  ERROR-FILE.
       01  ERROR-REC                   PIC X(60).

       WORKING-STORAGE SECTION.
       01  WS-FILE-STATUS.
           05  WS-STOCK-STATUS         PIC XX.
           05  WS-SUPP-STATUS          PIC XX.

       01  WS-FLAGS.
           05  WS-EOF-TRANS            PIC X VALUE 'N'.
               88  EOF-TRANS           VALUE 'Y'.
           05  WS-EOF-SORT             PIC X VALUE 'N'.
               88  EOF-SORT            VALUE 'Y'.
           05  WS-VALID-FLAG           PIC X VALUE 'Y'.
               88  IS-VALID            VALUE 'Y'.
               88  NOT-VALID           VALUE 'N'.
           05  WS-CD-VALID             PIC X VALUE 'N'.

       01  WS-WORK-TRANS.
           05  WT-TYPE                 PIC X.
           05  WT-TYPE-NUM REDEFINES WT-TYPE PIC 9.
           05  WT-STOCK-NUM            PIC X(7).
           05  WT-STOCK-NUM-N REDEFINES WT-STOCK-NUM PIC 9(7).
           05  WT-REST                 PIC X(52).

       01  WS-INSERT-STOCK REDEFINES WS-WORK-TRANS.
           05  FILLER                  PIC X(8).
           05  WIS-QTY                 PIC X(5).
           05  WIS-QTY-N REDEFINES WIS-QTY PIC 9(5).
           05  WIS-PRICE               PIC X(6).
           05  WIS-PRICE-N REDEFINES WIS-PRICE PIC 9(4)V99.
           05  WIS-REORDER-LVL         PIC X(3).
           05  WIS-REORDER-LVL-N REDEFINES WIS-REORDER-LVL PIC 9(3).
           05  WIS-REORDER-QTY         PIC X(5).
           05  WIS-REORDER-QTY-N REDEFINES WIS-REORDER-QTY PIC 9(5).
           05  WIS-SUPP-NUM            PIC X(4).
           05  FILLER                  PIC X(29).

       01  WS-ADJ-LVL REDEFINES WS-WORK-TRANS.
           05  FILLER                  PIC X(8).
           05  WAL-REORDER-LVL         PIC X(3).
           05  WAL-REORDER-LVL-N REDEFINES WAL-REORDER-LVL PIC 9(3).
           05  FILLER                  PIC X(49).

       01  WS-ADJ-QTY REDEFINES WS-WORK-TRANS.
           05  FILLER                  PIC X(8).
           05  WAQ-REORDER-QTY         PIC X(5).
           05  WAQ-REORDER-QTY-N REDEFINES WAQ-REORDER-QTY PIC 9(5).
           05  FILLER                  PIC X(47).

       01  WS-ADJ-PRICE REDEFINES WS-WORK-TRANS.
           05  FILLER                  PIC X(8).
           05  WAP-PRICE               PIC X(6).
           05  WAP-PRICE-N REDEFINES WAP-PRICE PIC 9(4)V99.
           05  FILLER                  PIC X(46).

       01  WS-SUPP-TRANS REDEFINES WS-WORK-TRANS.
           05  FILLER                  PIC X.
           05  WST-SUPP-NUM            PIC X(4).
           05  WST-SUPP-NAME           PIC X(20).
           05  WST-SUPP-ADDR           PIC X(35).

       PROCEDURE DIVISION.
       MAIN-PARA.
           OPEN OUTPUT ERROR-FILE
           SORT SORT-WORK
               ON ASCENDING KEY SR-KEY
               ON ASCENDING KEY SR-TYPE
               INPUT PROCEDURE IS INPUT-PROC
               OUTPUT PROCEDURE IS OUTPUT-PROC
           CLOSE ERROR-FILE
           DISPLAY "NEWTRONICS FILE MAINTENANCE COMPLETED."
           STOP RUN.

       INPUT-PROC.
           OPEN INPUT TRANS-FILE
           PERFORM UNTIL EOF-TRANS
               READ TRANS-FILE
                   AT END
                       SET EOF-TRANS TO TRUE
                   NOT AT END
                       PERFORM VALIDATE-INPUT-REC
               END-READ
           END-PERFORM
           CLOSE TRANS-FILE.

       VALIDATE-INPUT-REC.
           SET IS-VALID TO TRUE
           MOVE TRANS-REC TO WS-WORK-TRANS
           IF WT-TYPE NOT NUMERIC OR WT-TYPE-NUM < 1 OR WT-TYPE-NUM > 7
               SET NOT-VALID TO TRUE
           END-IF

           IF IS-VALID AND WT-TYPE-NUM >= 1 AND WT-TYPE-NUM <= 5
               IF WT-STOCK-NUM NOT NUMERIC
                   SET NOT-VALID TO TRUE
               ELSE
                   CALL "CHECK-DIGIT-PROG" USING WT-STOCK-NUM-N
                                                 WS-CD-VALID
                   IF WS-CD-VALID NOT = 'Y'
                       SET NOT-VALID TO TRUE
                   END-IF
               END-IF
           END-IF

           IF IS-VALID
               EVALUATE WT-TYPE-NUM
                   WHEN 1 THRU 5
                       MOVE WT-TYPE-NUM TO SR-TYPE
                       MOVE WT-STOCK-NUM TO SR-KEY
                       MOVE WT-REST TO SR-DATA
                   WHEN 6 THRU 7
                       MOVE WT-TYPE-NUM TO SR-TYPE
                       MOVE WST-SUPP-NUM TO SR-KEY
                       MOVE TRANS-REC(6:52) TO SR-DATA
               END-EVALUATE
               RELEASE SORT-REC
           ELSE
               WRITE ERROR-REC FROM TRANS-REC
           END-IF.

       OUTPUT-PROC.
           OPEN I-O STOCK-MASTER
           OPEN I-O SUPP-MASTER
           OPEN OUTPUT STOCK-ARCHIVE
           PERFORM UNTIL EOF-SORT
               RETURN SORT-WORK
                   AT END
                       SET EOF-SORT TO TRUE
                   NOT AT END
                       PERFORM PROCESS-SORTED-REC
               END-RETURN
           END-PERFORM
           CLOSE STOCK-MASTER
                 SUPP-MASTER
                 STOCK-ARCHIVE.

       PROCESS-SORTED-REC.
           INITIALIZE WS-WORK-TRANS
           MOVE SR-TYPE TO WT-TYPE-NUM
           IF WT-TYPE-NUM >= 1 AND WT-TYPE-NUM <= 5
               MOVE SR-KEY TO WT-STOCK-NUM
               MOVE SR-DATA TO WT-REST
           ELSE
               MOVE SR-KEY(1:4) TO WST-SUPP-NUM
               MOVE SR-DATA TO TRANS-REC(6:52)
               MOVE WT-TYPE TO TRANS-REC(1:1)
               MOVE WST-SUPP-NUM TO TRANS-REC(2:4)
               MOVE TRANS-REC TO WS-WORK-TRANS
           END-IF

           EVALUATE WT-TYPE-NUM
               WHEN 1
                   PERFORM DO-DELETE-STOCK
               WHEN 2
                   PERFORM DO-INSERT-STOCK
               WHEN 3
                   PERFORM DO-ADJ-LVL
               WHEN 4
                   PERFORM DO-ADJ-QTY
               WHEN 5
                   PERFORM DO-ADJ-PRICE
               WHEN 6
                   PERFORM DO-DELETE-SUPP
               WHEN 7
                   PERFORM DO-INSERT-SUPP
           END-EVALUATE.

       DO-DELETE-STOCK.
           MOVE WT-STOCK-NUM-N TO SM-STOCK-NUM
           READ STOCK-MASTER
           IF WS-STOCK-STATUS NOT = "00"
               WRITE ERROR-REC FROM WS-WORK-TRANS
           ELSE
               IF SM-QTY-IN-STOCK = 0
                   WRITE ARCHIVE-REC FROM STOCK-MASTER-REC
                   DELETE STOCK-MASTER RECORD
               ELSE
                   WRITE ERROR-REC FROM WS-WORK-TRANS
               END-IF
           END-IF.

       DO-INSERT-STOCK.
           MOVE WT-STOCK-NUM-N TO SM-STOCK-NUM
           READ STOCK-MASTER
           IF WS-STOCK-STATUS = "00"
               WRITE ERROR-REC FROM WS-WORK-TRANS
           ELSE
               MOVE WIS-SUPP-NUM TO SUP-NUM
               READ SUPP-MASTER
               IF WS-SUPP-STATUS NOT = "00"
                   WRITE ERROR-REC FROM WS-WORK-TRANS
               ELSE
                   IF WIS-QTY NUMERIC AND WIS-PRICE NUMERIC
                      AND WIS-REORDER-LVL NUMERIC
                      AND WIS-REORDER-QTY NUMERIC
                       INITIALIZE STOCK-MASTER-REC
                       MOVE WT-STOCK-NUM-N TO SM-STOCK-NUM
                       MOVE WIS-QTY-N TO SM-QTY-IN-STOCK
                       MOVE WIS-PRICE-N TO SM-PRICE
                       MOVE WIS-REORDER-LVL-N TO SM-REORDER-LEVEL
                       MOVE WIS-REORDER-QTY-N TO SM-REORDER-QTY
                       MOVE WIS-SUPP-NUM TO SM-SUPP-NUM
                       WRITE STOCK-MASTER-REC
                   ELSE
                       WRITE ERROR-REC FROM WS-WORK-TRANS
                   END-IF
               END-IF
           END-IF.

       DO-ADJ-LVL.
           MOVE WT-STOCK-NUM-N TO SM-STOCK-NUM
           READ STOCK-MASTER
           IF WS-STOCK-STATUS NOT = "00"
               WRITE ERROR-REC FROM WS-WORK-TRANS
           ELSE
               IF WAL-REORDER-LVL NUMERIC
                   MOVE WAL-REORDER-LVL-N TO SM-REORDER-LEVEL
                   REWRITE STOCK-MASTER-REC
               ELSE
                   WRITE ERROR-REC FROM WS-WORK-TRANS
               END-IF
           END-IF.

       DO-ADJ-QTY.
           MOVE WT-STOCK-NUM-N TO SM-STOCK-NUM
           READ STOCK-MASTER
           IF WS-STOCK-STATUS NOT = "00"
               WRITE ERROR-REC FROM WS-WORK-TRANS
           ELSE
               IF WAQ-REORDER-QTY NUMERIC
                   MOVE WAQ-REORDER-QTY-N TO SM-REORDER-QTY
                   REWRITE STOCK-MASTER-REC
               ELSE
                   WRITE ERROR-REC FROM WS-WORK-TRANS
               END-IF
           END-IF.

       DO-ADJ-PRICE.
           MOVE WT-STOCK-NUM-N TO SM-STOCK-NUM
           READ STOCK-MASTER
           IF WS-STOCK-STATUS NOT = "00"
               WRITE ERROR-REC FROM WS-WORK-TRANS
           ELSE
               IF WAP-PRICE NUMERIC
                   MOVE WAP-PRICE-N TO SM-PRICE
                   REWRITE STOCK-MASTER-REC
               ELSE
                   WRITE ERROR-REC FROM WS-WORK-TRANS
               END-IF
           END-IF.

       DO-DELETE-SUPP.
           MOVE WST-SUPP-NUM TO SUP-NUM
           READ SUPP-MASTER
           IF WS-SUPP-STATUS NOT = "00"
               WRITE ERROR-REC FROM WS-WORK-TRANS
           ELSE
               MOVE WST-SUPP-NUM TO SM-SUPP-NUM
               READ STOCK-MASTER KEY IS SM-SUPP-NUM
               IF WS-STOCK-STATUS = "00"
                   WRITE ERROR-REC FROM WS-WORK-TRANS
               ELSE
                   DELETE SUPP-MASTER RECORD
               END-IF
           END-IF.

       DO-INSERT-SUPP.
           MOVE WST-SUPP-NUM TO SUP-NUM
           READ SUPP-MASTER
           IF WS-SUPP-STATUS = "00"
               WRITE ERROR-REC FROM WS-WORK-TRANS
           ELSE
               MOVE WST-SUPP-NUM TO SUP-NUM
               MOVE WST-SUPP-NAME TO SUP-NAME
               MOVE WST-SUPP-ADDR TO SUP-ADDR
               WRITE SUPP-MASTER-REC
           END-IF.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. CHECK-DIGIT-PROG.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-FILE-STATUS.
           05  WS-STOCK-STATUS         PIC XX.
           05  WS-SUPP-STATUS          PIC XX.
       01  WS-CALC.
           05  WS-SUM                  PIC 9(4) VALUE 0.
           05  WS-REM                  PIC 99   VALUE 0.
           05  WS-CALC-CD              PIC 99   VALUE 0.
       LINKAGE SECTION.
       01  LS-STOCK-NUM.
           05  LS-D1                   PIC 9.
           05  LS-D2                   PIC 9.
           05  LS-D3                   PIC 9.
           05  LS-D4                   PIC 9.
           05  LS-D5                   PIC 9.
           05  LS-D6                   PIC 9.
           05  LS-CD                   PIC 9.
       01  LS-VALID-FLAG               PIC X.

       PROCEDURE DIVISION USING LS-STOCK-NUM LS-VALID-FLAG.
       CHECK-PARA.
           COMPUTE WS-SUM = (LS-D1 * 7) + (LS-D2 * 6) + (LS-D3 * 5)
                          + (LS-D4 * 4) + (LS-D5 * 3) + (LS-D6 * 2)
           DIVIDE WS-SUM BY 11 GIVING WS-CALC-CD REMAINDER WS-REM
           SUBTRACT WS-REM FROM 11 GIVING WS-CALC-CD
           IF WS-CALC-CD = 10 OR WS-CALC-CD = 11
               MOVE 'N' TO LS-VALID-FLAG
           ELSE
               IF WS-CALC-CD = LS-CD
                   MOVE 'Y' TO LS-VALID-FLAG
               ELSE
                   MOVE 'N' TO LS-VALID-FLAG
               END-IF
           END-IF
           EXIT PROGRAM.
       END PROGRAM CHECK-DIGIT-PROG.

       END PROGRAM NEWTRONICS-MAINT.

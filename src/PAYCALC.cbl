       IDENTIFICATION DIVISION.
       PROGRAM-ID. PAYCALC.
       AUTHOR. PAYBOOK-TEAM.
      ******************************************************************
      *  PAYCALC - MASTER PAYROLL DRIVER                                *
      *                                                                 *
      *  READS EMPMAST (VSAM KSDS), DRIVES OVERTIME, TAX, AND NET PAY   *
      *  CALCULATIONS, WRITES PAYHIST AND THE PAYROLL REGISTER.         *
      *                                                                 *
      *  CALL CONVENTIONS:                                              *
      *      CALL 'OVRTIM'  USING EMP-RECORD HOURS-INPUT  WS-GROSS      *
      *      CALL 'TAXCALC' USING EMP-RECORD WS-GROSS     WS-TAX-OUT    *
      *      CALL 'PAYUTIL' USING WS-FUNC    WS-IN        WS-OUT        *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT EMPMAST ASSIGN TO 'EMPMAST'
                  ORGANIZATION IS INDEXED
                  ACCESS MODE  IS SEQUENTIAL
                  RECORD KEY   IS EMP-ID
                  FILE STATUS  IS WS-FILE-STATUS.
           SELECT PAYHIST ASSIGN TO 'PAYHIST'
                  ORGANIZATION IS SEQUENTIAL
                  ACCESS MODE  IS SEQUENTIAL
                  FILE STATUS  IS WS-FILE-STATUS.
           SELECT TAXTBL  ASSIGN TO 'TAXTBL'
                  ORGANIZATION IS SEQUENTIAL
                  ACCESS MODE  IS SEQUENTIAL
                  FILE STATUS  IS WS-FILE-STATUS.
           SELECT HOURSIN ASSIGN TO 'HOURSIN'
                  ORGANIZATION IS SEQUENTIAL
                  ACCESS MODE  IS SEQUENTIAL
                  FILE STATUS  IS WS-FILE-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  EMPMAST
           RECORD CONTAINS 250 CHARACTERS.
           COPY EMPREC.

       FD  PAYHIST
           RECORD CONTAINS 80 CHARACTERS.
           COPY PAYREC.

       FD  TAXTBL
           RECORD CONTAINS 25 CHARACTERS.
       01  TAX-IN-REC.
           05  TAX-IN-STATUS           PIC X(01).
           05  TAX-IN-FLOOR            PIC 9(7)V99.
           05  TAX-IN-CEIL             PIC 9(7)V99.
           05  TAX-IN-BASE             PIC 9(7)V99.
           05  TAX-IN-PCT              PIC V9999.

       FD  HOURSIN
           RECORD CONTAINS 30 CHARACTERS.
       01  HOURS-IN-REC.
           05  HRS-EMP-ID              PIC X(09).
           05  HRS-PERIOD-END          PIC 9(06).
           05  HRS-REG                 PIC 999V99.
           05  HRS-OT                  PIC 999V99.
           05  FILLER                  PIC X(05).

       WORKING-STORAGE SECTION.
           COPY CONST.
           COPY TAXBRK.

       01  WS-FILE-STATUS              PIC X(02).
           88  WS-FS-OK                    VALUE '00'.
           88  WS-FS-EOF                   VALUE '10'.

       01  WS-COUNTERS                 COMP-3.
           05  WS-EMP-COUNT            PIC 9(7) VALUE 0.
           05  WS-PROCESSED            PIC 9(7) VALUE 0.
           05  WS-SKIPPED              PIC 9(7) VALUE 0.

       01  WS-GROSS                    PIC 9(7)V99 COMP-3.
       01  WS-TAX-OUT.
           05  WS-FED-WH               PIC 9(7)V99 COMP-3.
           05  WS-STATE-WH             PIC 9(7)V99 COMP-3.
           05  WS-OASDI                PIC 9(7)V99 COMP-3.
           05  WS-MEDICARE             PIC 9(7)V99 COMP-3.

       01  WS-NET                      PIC 9(7)V99 COMP-3.
       01  WS-PRETAX                   PIC 9(7)V99 COMP-3 VALUE 0.
       01  WS-POSTTAX                  PIC 9(7)V99 COMP-3 VALUE 0.

       01  WS-CHECK-SEQ                PIC 9(9) COMP-3 VALUE 100000000.

       01  WS-CURRENT-DATE.
           05  WS-CD-YY                PIC 9(02).
           05  WS-CD-MM                PIC 9(02).
           05  WS-CD-DD                PIC 9(02).

       01  WS-EOF-FLAG                 PIC X(01) VALUE 'N'.
           88  WS-EOF                      VALUE 'Y'.

       01  WS-FUNC                     PIC X(08).
       01  WS-IN                       PIC X(30).
       01  WS-OUT                      PIC X(30).

       PROCEDURE DIVISION.
       MAIN-CONTROL SECTION.
       0000-MAIN.
           PERFORM 1000-INIT
           PERFORM 2000-LOAD-TAXTBL
           PERFORM 3000-PROCESS-EMPLOYEES UNTIL WS-EOF
           PERFORM 9000-TERM
           STOP RUN.

       1000-INIT.
      *    OPEN ALL FILES, GET RUN DATE, ZERO ACCUMULATORS.
           OPEN INPUT  EMPMAST
           OPEN INPUT  TAXTBL
           OPEN INPUT  HOURSIN
           OPEN OUTPUT PAYHIST

           ACCEPT WS-CURRENT-DATE FROM DATE
           MOVE 0 TO WS-EMP-COUNT WS-PROCESSED WS-SKIPPED.

       2000-LOAD-TAXTBL.
      *    LOAD GRADUATED BRACKET TABLE FROM TAXTBL.                    *
      *    EXPECTS BRACKETS ALREADY GROUPED BY FILING STATUS.           *
           SET BRK-IDX TO 1
           MOVE 'N' TO WS-EOF-FLAG
           PERFORM UNTIL WS-EOF
               READ TAXTBL
                   AT END SET WS-EOF TO TRUE
                   NOT AT END
                       MOVE TAX-IN-STATUS TO WS-BRK-STATUS(BRK-IDX)
                       MOVE TAX-IN-FLOOR  TO WS-BRK-FLOOR(BRK-IDX)
                       MOVE TAX-IN-CEIL   TO WS-BRK-CEIL(BRK-IDX)
                       MOVE TAX-IN-BASE   TO WS-BRK-BASE-TAX(BRK-IDX)
                       MOVE TAX-IN-PCT    TO WS-BRK-PCT(BRK-IDX)
                       SET BRK-IDX UP BY 1
               END-READ
           END-PERFORM
           MOVE 'N' TO WS-EOF-FLAG.

       3000-PROCESS-EMPLOYEES.
      *    DRIVE EMPMAST. FOR EACH ACTIVE EMPLOYEE LOOK UP THIS         *
      *    PERIOD'S HOURS, COMPUTE GROSS / TAX / NET, WRITE PAYHIST.    *
           READ EMPMAST NEXT RECORD
               AT END SET WS-EOF TO TRUE
               NOT AT END
                   ADD 1 TO WS-EMP-COUNT
                   IF EMP-ACTIVE
                       PERFORM 3100-GET-HOURS
                       PERFORM 3200-CALC-GROSS
                       PERFORM 3300-CALC-TAXES
                       PERFORM 3400-CALC-NET
                       PERFORM 3500-WRITE-PAYHIST
                       PERFORM 3600-UPDATE-YTD
                       ADD 1 TO WS-PROCESSED
                   ELSE
                       ADD 1 TO WS-SKIPPED
                   END-IF
           END-READ.

       3100-GET-HOURS.
      *    PULL HOURS FOR THIS EMP FROM HOURSIN.                        *
      *    HOURSIN IS PRE-SORTED BY EMP-ID MATCHING EMPMAST ORDER.      *
           READ HOURSIN
               AT END
                   MOVE 0 TO HRS-REG HRS-OT
               NOT AT END
                   IF HRS-EMP-ID NOT = EMP-ID
                       MOVE 0 TO HRS-REG HRS-OT
                   END-IF
           END-READ.

       3200-CALC-GROSS.
      *    GROSS = REG-HOURS * RATE  +  OT-HOURS * RATE * 1.5           *
      *    SALARIED EMPLOYEES: ANNUAL / PAY PERIODS PER YEAR.           *
           IF EMP-HOURLY
               COMPUTE WS-GROSS =
                   HRS-REG * EMP-RATE
                 + HRS-OT  * EMP-RATE * WS-OT-MULT
           ELSE
               EVALUATE TRUE
                   WHEN EMP-WEEKLY
                       COMPUTE WS-GROSS ROUNDED =
                           EMP-ANN-SALARY / WS-PERIODS-WEEKLY
                   WHEN EMP-BIWEEKLY
                       COMPUTE WS-GROSS ROUNDED =
                           EMP-ANN-SALARY / WS-PERIODS-BIWEEKLY
                   WHEN EMP-SEMI-MONTHLY
                       COMPUTE WS-GROSS ROUNDED =
                           EMP-ANN-SALARY / WS-PERIODS-SEMIMTH
                   WHEN EMP-MONTHLY
                       COMPUTE WS-GROSS ROUNDED =
                           EMP-ANN-SALARY / WS-PERIODS-MONTHLY
               END-EVALUATE
           END-IF.

       3300-CALC-TAXES.
      *    DELEGATE TO TAXCALC. PASSES EMP RECORD AND PERIOD GROSS.     *
           CALL 'TAXCALC' USING EMP-RECORD WS-GROSS WS-TAX-OUT.

       3400-CALC-NET.
      *    NET = GROSS - ALL TAXES - DEDUCTIONS.                        *
      *    PRETAX REDUCES TAXABLE WAGES (HANDLED IN TAXCALC ALREADY).   *
           COMPUTE WS-NET =
               WS-GROSS
             - WS-FED-WH - WS-STATE-WH
             - WS-OASDI  - WS-MEDICARE
             - WS-PRETAX - WS-POSTTAX.

       3500-WRITE-PAYHIST.
           MOVE EMP-ID         TO PAY-EMP-ID
           MOVE WS-CURRENT-DATE TO PAY-PERIOD-END
           MOVE HRS-REG        TO PAY-REG-HOURS
           MOVE HRS-OT         TO PAY-OT-HOURS
           MOVE WS-GROSS       TO PAY-GROSS
           MOVE WS-FED-WH      TO PAY-FED-WH
           MOVE WS-STATE-WH    TO PAY-STATE-WH
           MOVE WS-OASDI       TO PAY-OASDI
           MOVE WS-MEDICARE    TO PAY-MEDICARE
           MOVE WS-PRETAX      TO PAY-PRETAX-DED
           MOVE WS-POSTTAX     TO PAY-POSTTAX-DED
           MOVE WS-NET         TO PAY-NET
           ADD  1 TO WS-CHECK-SEQ
           MOVE WS-CHECK-SEQ   TO PAY-CHECK-NUM
           MOVE SPACES         TO PAY-FLAGS
           WRITE PAY-RECORD.

       3600-UPDATE-YTD.
      *    ACCUMULATE YTD TOTALS BACK ONTO THE EMPLOYEE RECORD.         *
           ADD WS-GROSS    TO EMP-YTD-GROSS
           ADD WS-OASDI    TO EMP-YTD-FICA
           ADD WS-MEDICARE TO EMP-YTD-FICA
           ADD WS-FED-WH   TO EMP-YTD-FED-WH
           ADD WS-STATE-WH TO EMP-YTD-STATE-WH
           REWRITE EMP-RECORD.

       9000-TERM.
           CLOSE EMPMAST PAYHIST TAXTBL HOURSIN
           DISPLAY 'PAYCALC: EMPLOYEES READ      = ' WS-EMP-COUNT
           DISPLAY 'PAYCALC: EMPLOYEES PROCESSED = ' WS-PROCESSED
           DISPLAY 'PAYCALC: EMPLOYEES SKIPPED   = ' WS-SKIPPED.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. TAXCALC.
      ******************************************************************
      *  TAXCALC - FEDERAL/STATE WITHHOLDING + FICA + MEDICARE          *
      *                                                                 *
      *  USES PERCENTAGE METHOD ON ANNUALIZED WAGES (PUB 15-T).         *
      *  STATE WITHHOLDING APPROXIMATED AS 5% OF FEDERAL TAXABLE        *
      *  (PLACEHOLDER -- REPLACE WITH STATE-SPECIFIC TABLES IN PROD).   *
      *                                                                 *
      *  LINKAGE:                                                       *
      *      EMP-RECORD  - INPUT  EMP MASTER                            *
      *      LK-GROSS    - INPUT  PERIOD GROSS                          *
      *      LK-TAX-OUT  - OUTPUT FED/STATE/OASDI/MEDICARE              *
      ******************************************************************
       ENVIRONMENT DIVISION.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
           COPY CONST.
           COPY TAXBRK.

       01  WS-ANNUAL-WAGE              PIC 9(9)V99 COMP-3.
       01  WS-ANNUAL-TAX               PIC 9(9)V99 COMP-3.
       01  WS-PERIOD-FED               PIC 9(7)V99 COMP-3.
       01  WS-EXEMPTION-AMT            PIC 9(7)V99 COMP-3 VALUE 4300.00.
       01  WS-TAXABLE                  PIC 9(7)V99 COMP-3.
       01  WS-PERIODS                  PIC 99 COMP-3.
       01  WS-FOUND                    PIC X(01).
       01  I                           PIC 99 COMP.

       LINKAGE SECTION.
           COPY EMPREC.
       01  LK-GROSS                    PIC 9(7)V99 COMP-3.
       01  LK-TAX-OUT.
           05  LK-FED-WH               PIC 9(7)V99 COMP-3.
           05  LK-STATE-WH             PIC 9(7)V99 COMP-3.
           05  LK-OASDI                PIC 9(7)V99 COMP-3.
           05  LK-MEDICARE             PIC 9(7)V99 COMP-3.

       PROCEDURE DIVISION USING EMP-RECORD LK-GROSS LK-TAX-OUT.
       0000-MAIN.
           PERFORM 1000-DETERMINE-PERIODS
           PERFORM 2000-COMPUTE-FED
           PERFORM 3000-COMPUTE-STATE
           PERFORM 4000-COMPUTE-FICA
           PERFORM 5000-COMPUTE-MEDICARE
           GOBACK.

       1000-DETERMINE-PERIODS.
      *    SET ANNUALIZATION DIVISOR FROM EMP PAY FREQUENCY.            *
           EVALUATE TRUE
               WHEN EMP-WEEKLY        MOVE 52 TO WS-PERIODS
               WHEN EMP-BIWEEKLY      MOVE 26 TO WS-PERIODS
               WHEN EMP-SEMI-MONTHLY  MOVE 24 TO WS-PERIODS
               WHEN EMP-MONTHLY       MOVE 12 TO WS-PERIODS
               WHEN OTHER             MOVE 26 TO WS-PERIODS
           END-EVALUATE.

       2000-COMPUTE-FED.
      *    ANNUALIZE PERIOD GROSS, REDUCE BY EXEMPTION ALLOWANCES,      *
      *    LOOK UP IN GRADUATED BRACKET TABLE, DE-ANNUALIZE.            *
           COMPUTE WS-ANNUAL-WAGE = LK-GROSS * WS-PERIODS

           COMPUTE WS-TAXABLE =
               WS-ANNUAL-WAGE - (EMP-EXEMPTIONS * WS-EXEMPTION-AMT)

      *    LINEAR SCAN ON BRACKETS FOR THIS FILING STATUS.              *
           MOVE 'N' TO WS-FOUND
           MOVE 0   TO WS-ANNUAL-TAX
           PERFORM VARYING I FROM 1 BY 1
                   UNTIL I > WS-BRACKET-COUNT
                      OR WS-FOUND = 'Y'
               IF WS-BRK-STATUS(I) = EMP-FILING-STATUS
                  AND WS-TAXABLE >= WS-BRK-FLOOR(I)
                  AND WS-TAXABLE <  WS-BRK-CEIL(I)
                   COMPUTE WS-ANNUAL-TAX =
                       WS-BRK-BASE-TAX(I)
                     + (WS-TAXABLE - WS-BRK-FLOOR(I))
                       * WS-BRK-PCT(I)
                   MOVE 'Y' TO WS-FOUND
               END-IF
           END-PERFORM

      *    DE-ANNUALIZE TO PERIOD WITHHOLDING.                          *
           COMPUTE LK-FED-WH ROUNDED = WS-ANNUAL-TAX / WS-PERIODS.

       3000-COMPUTE-STATE.
      *    PLACEHOLDER FLAT 5% ON FEDERAL TAXABLE WAGES.                *
           COMPUTE LK-STATE-WH = WS-TAXABLE * .05 / WS-PERIODS.

       4000-COMPUTE-FICA.
      *    OASDI 6.2% UP TO WAGE BASE. STOP ONCE YTD GROSS HITS BASE.   *
           IF EMP-YTD-GROSS >= WS-OASDI-WAGE-BASE
               MOVE 0 TO LK-OASDI
           ELSE
               COMPUTE LK-OASDI ROUNDED = LK-GROSS * WS-OASDI-RATE
           END-IF.

       5000-COMPUTE-MEDICARE.
      *    MEDICARE 1.45% NO CAP, +0.9% ADDITIONAL OVER 200K YTD.       *
           COMPUTE LK-MEDICARE ROUNDED = LK-GROSS * WS-MEDICARE-RATE
           IF EMP-YTD-GROSS > WS-ADDL-MED-THRESHOLD
               COMPUTE LK-MEDICARE = LK-MEDICARE
                   + LK-GROSS * WS-ADDL-MEDICARE-RATE
           END-IF.

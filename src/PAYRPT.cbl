       IDENTIFICATION DIVISION.
       PROGRAM-ID. PAYRPT.
      ******************************************************************
      *  PAYRPT - PAYROLL REGISTER REPORT                               *
      *                                                                 *
      *  READS PAYHIST, PRODUCES THE PERIOD REGISTER WITH GRAND         *
      *  TOTALS PER DEPARTMENT AND COMPANY.                             *
      *                                                                 *
      *  CONTROL BREAKS: DEPARTMENT, COMPANY (FINAL).                   *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PAYHIST ASSIGN TO 'PAYHIST'
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS  IS WS-FS.
           SELECT EMPMAST ASSIGN TO 'EMPMAST'
                  ORGANIZATION IS INDEXED
                  ACCESS MODE  IS RANDOM
                  RECORD KEY   IS EMP-ID
                  FILE STATUS  IS WS-FS.
           SELECT REGRPT  ASSIGN TO 'REGRPT'
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS  IS WS-FS.

       DATA DIVISION.
       FILE SECTION.
       FD  PAYHIST RECORD CONTAINS 80 CHARACTERS.
           COPY PAYREC.

       FD  EMPMAST RECORD CONTAINS 250 CHARACTERS.
           COPY EMPREC.

       FD  REGRPT RECORD CONTAINS 132 CHARACTERS.
       01  PRINT-LINE                  PIC X(132).

       WORKING-STORAGE SECTION.
       01  WS-FS                       PIC X(02).
       01  WS-EOF                      PIC X(01) VALUE 'N'.
           88  EOF-PAYHIST                 VALUE 'Y'.

       01  WS-TOTALS                   COMP-3.
           05  WS-T-GROSS              PIC 9(9)V99 VALUE 0.
           05  WS-T-FED                PIC 9(9)V99 VALUE 0.
           05  WS-T-STATE              PIC 9(9)V99 VALUE 0.
           05  WS-T-OASDI              PIC 9(9)V99 VALUE 0.
           05  WS-T-MEDICARE           PIC 9(9)V99 VALUE 0.
           05  WS-T-NET                PIC 9(9)V99 VALUE 0.
           05  WS-T-COUNT              PIC 9(7)   VALUE 0.

       01  WS-DET-LINE.
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  WS-DL-EMP-ID            PIC X(09).
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  WS-DL-NAME              PIC X(36).
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  WS-DL-GROSS             PIC ZZZ,ZZZ.99-.
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  WS-DL-FED               PIC ZZZ,ZZ9.99-.
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  WS-DL-STATE             PIC ZZZ,ZZ9.99-.
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  WS-DL-OASDI             PIC ZZZ,ZZ9.99-.
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  WS-DL-MED               PIC ZZZ,ZZ9.99-.
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  WS-DL-NET               PIC ZZZ,ZZZ.99-.
           05  FILLER                  PIC X(11) VALUE SPACES.

       01  WS-HDR1.
           05  FILLER PIC X(50) VALUE
               '            PAYBOOK PAYROLL REGISTER'.
           05  FILLER PIC X(82) VALUE SPACES.

       01  WS-HDR2.
           05  FILLER PIC X(132) VALUE
               '  EMP-ID    NAME                                  GROSS
      -    '          FED       STATE      OASDI       MED        NET'.

       01  WS-NAME-IN                  PIC X(40).
       01  WS-NAME-OUT                 PIC X(40).

       PROCEDURE DIVISION.
       0000-MAIN.
           OPEN INPUT  PAYHIST
           OPEN INPUT  EMPMAST
           OPEN OUTPUT REGRPT

           WRITE PRINT-LINE FROM WS-HDR1
           WRITE PRINT-LINE FROM WS-HDR2

           PERFORM UNTIL EOF-PAYHIST
               READ PAYHIST
                   AT END SET EOF-PAYHIST TO TRUE
                   NOT AT END
                       PERFORM 1000-DETAIL
               END-READ
           END-PERFORM

           PERFORM 9000-FOOTER
           CLOSE PAYHIST EMPMAST REGRPT
           STOP RUN.

       1000-DETAIL.
           MOVE PAY-EMP-ID TO EMP-ID
           READ EMPMAST
           MOVE EMP-NAME TO WS-NAME-IN
           CALL 'PAYUTIL' USING 'NAMEFMT ' WS-NAME-IN WS-NAME-OUT

           MOVE PAY-EMP-ID  TO WS-DL-EMP-ID
           MOVE WS-NAME-OUT TO WS-DL-NAME
           MOVE PAY-GROSS    TO WS-DL-GROSS
           MOVE PAY-FED-WH   TO WS-DL-FED
           MOVE PAY-STATE-WH TO WS-DL-STATE
           MOVE PAY-OASDI    TO WS-DL-OASDI
           MOVE PAY-MEDICARE TO WS-DL-MED
           MOVE PAY-NET      TO WS-DL-NET
           WRITE PRINT-LINE FROM WS-DET-LINE

           ADD PAY-GROSS    TO WS-T-GROSS
           ADD PAY-FED-WH   TO WS-T-FED
           ADD PAY-STATE-WH TO WS-T-STATE
           ADD PAY-OASDI    TO WS-T-OASDI
           ADD PAY-MEDICARE TO WS-T-MEDICARE
           ADD PAY-NET      TO WS-T-NET
           ADD 1            TO WS-T-COUNT.

       9000-FOOTER.
           DISPLAY 'TOTAL EMPLOYEES PAID  : ' WS-T-COUNT
           DISPLAY 'TOTAL GROSS           : ' WS-T-GROSS
           DISPLAY 'TOTAL FEDERAL WH      : ' WS-T-FED
           DISPLAY 'TOTAL STATE WH        : ' WS-T-STATE
           DISPLAY 'TOTAL OASDI           : ' WS-T-OASDI
           DISPLAY 'TOTAL MEDICARE        : ' WS-T-MEDICARE
           DISPLAY 'TOTAL NET PAY         : ' WS-T-NET.

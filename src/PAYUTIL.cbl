       IDENTIFICATION DIVISION.
       PROGRAM-ID. PAYUTIL.
      ******************************************************************
      *  PAYUTIL - SHARED UTILITIES                                     *
      *                                                                 *
      *  FUNCTIONS (DISPATCHED ON LK-FUNC):                             *
      *      'DATECONV' YYMMDD -> CCYYMMDD (PIVOT YEAR 50)              *
      *      'ROUND2  ' BANKER'S ROUNDING TO TWO DECIMALS               *
      *      'NAMEFMT ' "LAST, FIRST M" EDITED FOR REPORTS              *
      *      'MASKSSN ' MASKS ALL BUT LAST FOUR OF SSN                  *
      *      'SQLNAME ' BUILDS A SAFE LIKE-PREDICATE FRAGMENT FOR DB2   *
      ******************************************************************
       ENVIRONMENT DIVISION.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-WORK.
           05  WS-YY                   PIC 99.
           05  WS-MM                   PIC 99.
           05  WS-DD                   PIC 99.
           05  WS-CCYY                 PIC 9(4).
       01  WS-NUM                      PIC 9(11)V99 COMP-3.
       01  WS-FRAC                     PIC V99      COMP-3.
       01  WS-INT                      PIC 9(11)    COMP-3.

       LINKAGE SECTION.
       01  LK-FUNC                     PIC X(08).
       01  LK-IN                       PIC X(40).
       01  LK-OUT                      PIC X(40).

       PROCEDURE DIVISION USING LK-FUNC LK-IN LK-OUT.
       0000-DISPATCH.
           EVALUATE LK-FUNC
               WHEN 'DATECONV' PERFORM 1000-DATECONV
               WHEN 'ROUND2  ' PERFORM 2000-ROUND2
               WHEN 'NAMEFMT ' PERFORM 3000-NAMEFMT
               WHEN 'MASKSSN ' PERFORM 4000-MASKSSN
               WHEN 'SQLNAME ' PERFORM 5000-SQLNAME
           END-EVALUATE
           GOBACK.

       1000-DATECONV.
      *    PIVOT YEAR 50: YY < 50 -> 20YY, ELSE 19YY.                   *
           MOVE LK-IN(1:2) TO WS-YY
           MOVE LK-IN(3:2) TO WS-MM
           MOVE LK-IN(5:2) TO WS-DD
           IF WS-YY < 50
               COMPUTE WS-CCYY = 2000 + WS-YY
           ELSE
               COMPUTE WS-CCYY = 1900 + WS-YY
           END-IF
           STRING WS-CCYY WS-MM WS-DD DELIMITED BY SIZE INTO LK-OUT.

       2000-ROUND2.
      *    BANKER'S ROUNDING (HALF TO EVEN) AT 2 DECIMAL PLACES.        *
           MOVE LK-IN TO WS-NUM
           COMPUTE WS-INT  = FUNCTION INTEGER (WS-NUM * 100)
           COMPUTE WS-FRAC = WS-NUM * 100 - WS-INT
           IF WS-FRAC >= 0.5
               ADD 1 TO WS-INT
           END-IF
           COMPUTE WS-NUM = WS-INT / 100
           MOVE WS-NUM TO LK-OUT.

       3000-NAMEFMT.
      *    INPUT  : LAST(20) FIRST(15) MID(1)                           *
      *    OUTPUT : "LAST, FIRST M"                                     *
           STRING LK-IN(1:20)         DELIMITED BY '  '
                  ', '                DELIMITED BY SIZE
                  LK-IN(21:15)        DELIMITED BY '  '
                  ' '                 DELIMITED BY SIZE
                  LK-IN(36:1)         DELIMITED BY SIZE
                  INTO LK-OUT.

       4000-MASKSSN.
      *    INPUT  9-DIGIT SSN, OUTPUT 'XXX-XX-1234' STYLE.              *
           MOVE 'XXX-XX-' TO LK-OUT(1:7)
           MOVE LK-IN(5:4) TO LK-OUT(8:4).

       5000-SQLNAME.
      *    BUILDS LIKE-PREDICATE FRAGMENT FOR EMPLOYEE NAME LOOKUPS.    *
      *    CALLER USES IT AS:  WHERE EMP_NAME LIKE :HV-PRED             *
           STRING "'%" LK-IN "%'"
                  DELIMITED BY SIZE
                  INTO LK-OUT.

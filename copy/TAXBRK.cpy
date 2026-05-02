      ******************************************************************
      *  TAXBRK.CPY - GRADUATED FEDERAL TAX BRACKET TABLE               *
      *  LOADED FROM TAXTBL AT START OF RUN.                            *
      *  BRACKETS ARE ANNUALIZED; APPLY TO TAXABLE WAGES.               *
      *  SEPARATE TABLES FOR EACH FILING STATUS.                        *
      ******************************************************************
       01  WS-TAX-TABLE.
           05  WS-BRACKET-COUNT        PIC 99 VALUE 7.
           05  WS-BRACKET OCCURS 8 TIMES INDEXED BY BRK-IDX.
               10  WS-BRK-STATUS       PIC X(01).
               10  WS-BRK-FLOOR        PIC 9(7)V99 COMP-3.
               10  WS-BRK-CEIL         PIC 9(7)V99 COMP-3.
               10  WS-BRK-BASE-TAX     PIC 9(7)V99 COMP-3.
               10  WS-BRK-PCT          PIC V9999   COMP-3.

       01  WS-BRACKET-LOOKUP.
           05  WS-LK-INDEX             PIC 99.
           05  WS-LK-FOUND             PIC X(01).
               88  WS-LK-HIT               VALUE 'Y'.
               88  WS-LK-MISS              VALUE 'N'.

      ******************************************************************
      *  EMPREC.CPY - EMPLOYEE MASTER RECORD                            *
      *  FIXED 250-BYTE RECORD, KEYED ON EMP-ID                         *
      *  ALL MONEY FIELDS COMP-3 PACKED DECIMAL                         *
      ******************************************************************
       01  EMP-RECORD.
           05  EMP-ID                  PIC X(09).
           05  EMP-NAME.
               10  EMP-LAST            PIC X(20).
               10  EMP-FIRST           PIC X(15).
               10  EMP-MID             PIC X(01).
           05  EMP-SSN                 PIC 9(09).
           05  EMP-ADDR.
               10  EMP-STREET          PIC X(30).
               10  EMP-CITY            PIC X(20).
               10  EMP-STATE           PIC X(02).
               10  EMP-ZIP             PIC 9(05).
           05  EMP-STATUS              PIC X(01).
               88  EMP-ACTIVE              VALUE 'A'.
               88  EMP-TERMINATED          VALUE 'T'.
               88  EMP-LEAVE               VALUE 'L'.
           05  EMP-TYPE                PIC X(01).
               88  EMP-HOURLY              VALUE 'H'.
               88  EMP-SALARIED            VALUE 'S'.
           05  EMP-FILING-STATUS       PIC X(01).
               88  EMP-SINGLE              VALUE 'S'.
               88  EMP-MARRIED-JOINT       VALUE 'M'.
               88  EMP-HEAD-HH             VALUE 'H'.
           05  EMP-EXEMPTIONS          PIC 9(02).
           05  EMP-RATE                PIC 9(3)V99   COMP-3.
           05  EMP-ANN-SALARY          PIC 9(7)V99   COMP-3.
           05  EMP-PAY-FREQ            PIC X(01).
               88  EMP-WEEKLY              VALUE 'W'.
               88  EMP-BIWEEKLY            VALUE 'B'.
               88  EMP-SEMI-MONTHLY        VALUE 'S'.
               88  EMP-MONTHLY             VALUE 'M'.
      *    YTD ACCUMULATORS - UPDATED EACH PERIOD
           05  EMP-YTD-GROSS           PIC 9(7)V99   COMP-3.
           05  EMP-YTD-FICA            PIC 9(7)V99   COMP-3.
           05  EMP-YTD-FED-WH          PIC 9(7)V99   COMP-3.
           05  EMP-YTD-STATE-WH        PIC 9(7)V99   COMP-3.
           05  EMP-HIRE-DATE.
               10  EMP-HIRE-YY         PIC 9(02).
               10  EMP-HIRE-MM         PIC 9(02).
               10  EMP-HIRE-DD         PIC 9(02).
           05  EMP-DIRECT-DEP.
               10  EMP-ROUTING         PIC 9(09).
               10  EMP-ACCOUNT         PIC X(17).
           05  FILLER                  PIC X(20).

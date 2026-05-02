      ******************************************************************
      *  PAYREC.CPY - PER-PERIOD PAYROLL DETAIL ROW                     *
      *  WRITTEN TO PAYHIST EACH RUN.                                   *
      ******************************************************************
       01  PAY-RECORD.
           05  PAY-EMP-ID              PIC X(09).
           05  PAY-PERIOD-END.
               10  PAY-PER-YY          PIC 9(02).
               10  PAY-PER-MM          PIC 9(02).
               10  PAY-PER-DD          PIC 9(02).
           05  PAY-REG-HOURS           PIC 999V99 COMP-3.
           05  PAY-OT-HOURS            PIC 999V99 COMP-3.
           05  PAY-GROSS               PIC 9(7)V99 COMP-3.
           05  PAY-FED-WH              PIC 9(7)V99 COMP-3.
           05  PAY-STATE-WH            PIC 9(7)V99 COMP-3.
           05  PAY-OASDI               PIC 9(7)V99 COMP-3.
           05  PAY-MEDICARE            PIC 9(7)V99 COMP-3.
           05  PAY-PRETAX-DED          PIC 9(7)V99 COMP-3.
           05  PAY-POSTTAX-DED         PIC 9(7)V99 COMP-3.
           05  PAY-NET                 PIC 9(7)V99 COMP-3.
           05  PAY-CHECK-NUM           PIC 9(09).
           05  PAY-FLAGS               PIC X(04).

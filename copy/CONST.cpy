      ******************************************************************
      *  CONST.CPY - SHARED PAYROLL CONSTANTS                           *
      *  RATES KEPT HERE SO TAX YEAR CHANGES TOUCH ONE COPYBOOK ONLY.   *
      *  VALUES REFLECT THE 2024 STATUTORY RATES.                       *
      ******************************************************************
       01  WS-RATES.
      *    OASDI (SOCIAL SECURITY) - 6.2% UP TO WAGE BASE
           05  WS-OASDI-RATE           PIC V9999  VALUE .0620.
           05  WS-OASDI-WAGE-BASE      PIC 9(6)V99 VALUE 168600.00.
      *    HI (MEDICARE) - 1.45% NO LIMIT, +0.9% ADDITIONAL OVER 200K
           05  WS-MEDICARE-RATE        PIC V9999  VALUE .0145.
           05  WS-ADDL-MEDICARE-RATE   PIC V9999  VALUE .0090.
           05  WS-ADDL-MED-THRESHOLD   PIC 9(6)V99 VALUE 200000.00.
      *    FUTA / SUTA (EMPLOYER ONLY - INFORMATIONAL HERE)
           05  WS-FUTA-RATE            PIC V9999  VALUE .0060.
      *    OVERTIME PREMIUM MULTIPLIER (FLSA STANDARD 1.5X)
           05  WS-OT-MULT              PIC 9V99   VALUE 1.50.
           05  WS-OT-THRESHOLD         PIC 99V99  VALUE 40.00.
      *    PAY PERIODS PER YEAR
           05  WS-PERIODS-WEEKLY       PIC 99     VALUE 52.
           05  WS-PERIODS-BIWEEKLY     PIC 99     VALUE 26.
           05  WS-PERIODS-SEMIMTH      PIC 99     VALUE 24.
           05  WS-PERIODS-MONTHLY      PIC 99     VALUE 12.

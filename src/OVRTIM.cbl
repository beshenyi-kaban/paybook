       IDENTIFICATION DIVISION.
       PROGRAM-ID. OVRTIM.
      ******************************************************************
      *  OVRTIM - OVERTIME COMPUTATION                                  *
      *                                                                 *
      *  GIVEN A WORKWEEK'S WORTH OF DAILY HOURS, SPLITS TOTAL INTO     *
      *  STRAIGHT TIME AND OVERTIME PER FLSA (>40 HRS / WEEK) AND       *
      *  APPLIES STATE DAILY-OVERTIME RULES (CA: >8/DAY, >12 = 2X).     *
      *                                                                 *
      *  CALL OVRTIM USING DAILY-HOURS-TBL EMP-STATE                    *
      *                    OUT-REG OUT-OT OUT-DOUBLE                    *
      ******************************************************************
       ENVIRONMENT DIVISION.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-WEEK-TOTAL               PIC 999V99 COMP-3.
       01  WS-DAY-OT                   PIC 99V99  COMP-3.
       01  WS-DAY-DBL                  PIC 99V99  COMP-3.
       01  I                           PIC 99 COMP.

       LINKAGE SECTION.
       01  LK-DAILY.
           05  LK-DAY OCCURS 7 TIMES   PIC 99V99 COMP-3.
       01  LK-STATE                    PIC X(02).
       01  LK-OUT-REG                  PIC 999V99 COMP-3.
       01  LK-OUT-OT                   PIC 999V99 COMP-3.
       01  LK-OUT-DBL                  PIC 999V99 COMP-3.

       PROCEDURE DIVISION USING LK-DAILY LK-STATE
                                LK-OUT-REG LK-OUT-OT LK-OUT-DBL.
       0000-MAIN.
           MOVE 0 TO WS-WEEK-TOTAL LK-OUT-OT LK-OUT-DBL

           PERFORM VARYING I FROM 1 BY 1 UNTIL I > 7
               ADD LK-DAY(I) TO WS-WEEK-TOTAL
           END-PERFORM

      *    CALIFORNIA DAILY OVERTIME: ADD UP DAILY EXCESS OVER 8 HRS,   *
      *    AND DOUBLE TIME FOR HOURS WORKED OVER 12 IN A SINGLE DAY.    *
           IF LK-STATE = 'CA'
               PERFORM VARYING I FROM 1 BY 1 UNTIL I > 7
                   IF LK-DAY(I) > 8.00
                       COMPUTE WS-DAY-OT = LK-DAY(I) - 8.00
                       ADD WS-DAY-OT TO LK-OUT-OT
                   END-IF
                   IF LK-DAY(I) > 12.00
                       COMPUTE WS-DAY-DBL = LK-DAY(I) - 12.00
                       ADD WS-DAY-DBL TO LK-OUT-DBL
                   END-IF
               END-PERFORM
           END-IF

      *    FLSA WEEKLY OVERTIME: HOURS OVER 40 ARE OT.                  *
           IF WS-WEEK-TOTAL > 40.00
               COMPUTE LK-OUT-OT = LK-OUT-OT + (WS-WEEK-TOTAL - 40.00)
           END-IF

           COMPUTE LK-OUT-REG =
               WS-WEEK-TOTAL - LK-OUT-OT - LK-OUT-DBL

           GOBACK.

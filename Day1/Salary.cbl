       IDENTIFICATION DIVISION.
       PROGRAM-ID. Salary.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 WS-NAME        PIC X(30).
       01 IN-HOURS       PIC X(20).
       01 IN-RATE        PIC X(20).
       01 WS-HOURS       PIC 9(3)V99.
       01 WS-RATE        PIC 9(5)V99.
       01 WS-GROSS       PIC 9(7)V99.
       01 WS-TAX-RATE    PIC 9V99 VALUE 0.15.
       01 WS-TAX         PIC 9(7)V99.
       01 WS-NET         PIC 9(7)V99.
       01 DS-GROSS       PIC ZZ,ZZZ,ZZ9.99.
       01 DS-TAX         PIC ZZ,ZZZ,ZZ9.99.
       01 DS-NET         PIC ZZ,ZZZ,ZZ9.99.

       PROCEDURE DIVISION.
           DISPLAY "Enter employee name: ".
           ACCEPT WS-NAME.
           DISPLAY "Enter hours worked (e.g., 40.00): ".
           ACCEPT IN-HOURS.
           DISPLAY "Enter hourly rate (e.g., 35.50): ".
           ACCEPT IN-RATE.

           COMPUTE WS-HOURS = FUNCTION NUMVAL(IN-HOURS).
           COMPUTE WS-RATE  = FUNCTION NUMVAL(IN-RATE).

           IF WS-HOURS > 40
               COMPUTE WS-GROSS =
                   40 * WS-RATE +
                   (WS-HOURS - 40) * WS-RATE * 1.5
           ELSE
               COMPUTE WS-GROSS = WS-HOURS * WS-RATE
           END-IF.

           COMPUTE WS-TAX = WS-GROSS * WS-TAX-RATE.
           COMPUTE WS-NET = WS-GROSS - WS-TAX.

           MOVE WS-GROSS TO DS-GROSS.
           MOVE WS-TAX   TO DS-TAX.
           MOVE WS-NET   TO DS-NET.

           DISPLAY "Employee Name: " WS-NAME.
           DISPLAY "Gross Salary:  " DS-GROSS.
           DISPLAY "Tax (15%):     " DS-TAX.
           DISPLAY "Net Salary:    " DS-NET.
           STOP RUN.

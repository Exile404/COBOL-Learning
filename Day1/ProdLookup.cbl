       IDENTIFICATION DIVISION.
       PROGRAM-ID. PRODLOOKUP.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 IN-CODE               PIC X(3).
       01 PROD-TABLE.
          05 PROD-ENTRY OCCURS 4 TIMES INDEXED BY P-IX.
             10 PROD-CODE       PIC X(3).
             10 PROD-NAME       PIC X(20).

       PROCEDURE DIVISION.
           *> INITIALIZE ROWS
           MOVE "A01" TO PROD-CODE(1)  MOVE "WIDGET ALPHA"  TO PROD-NAME(1).
           MOVE "B02" TO PROD-CODE(2)  MOVE "WIDGET BETA"   TO PROD-NAME(2).
           MOVE "C03" TO PROD-CODE(3)  MOVE "WIDGET GAMMA"  TO PROD-NAME(3).
           MOVE "D04" TO PROD-CODE(4)  MOVE "WIDGET DELTA"  TO PROD-NAME(4).

           DISPLAY "ENTER PRODUCT CODE (E.G., B02): ".
           ACCEPT IN-CODE.

           SET P-IX TO 1.
           SEARCH PROD-ENTRY
              AT END
                 DISPLAY "NOT FOUND."
              WHEN PROD-CODE(P-IX) = IN-CODE
                 DISPLAY "FOUND: " PROD-NAME(P-IX)
           END-SEARCH.

           STOP RUN.

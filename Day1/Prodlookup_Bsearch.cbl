       IDENTIFICATION DIVISION.
       PROGRAM-ID. PRODLOOKUP_BSEARCH.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 IN-CODE               PIC X(3).
       01 SRCH-CODE             PIC X(3).
       01 PROD-TABLE.
          05 PROD-ENTRY OCCURS 4 TIMES
             ASCENDING KEY IS PROD-CODE
             INDEXED BY P-IX.
             10 PROD-CODE       PIC X(3).
             10 PROD-NAME       PIC X(20).
             10 PROD-PRICE      PIC 9(5)V99.
       01 DS-PRICE              PIC ZZ,ZZ9.99.

       PROCEDURE DIVISION.
           MOVE "A01" TO PROD-CODE(1).
           MOVE "WIDGET ALPHA" TO PROD-NAME(1).
           MOVE 1299 TO PROD-PRICE(1).

           MOVE "B02" TO PROD-CODE(2).
           MOVE "WIDGET BETA" TO PROD-NAME(2).
           MOVE 899 TO PROD-PRICE(2).

           MOVE "C03" TO PROD-CODE(3).
           MOVE "WIDGET GAMMA" TO PROD-NAME(3).
           MOVE 1499 TO PROD-PRICE(3).

           MOVE "D04" TO PROD-CODE(4).
           MOVE "WIDGET DELTA" TO PROD-NAME(4).
           MOVE 499 TO PROD-PRICE(4).

           DISPLAY "ENTER PRODUCT CODE (E.G., B02): ".
           ACCEPT IN-CODE.
           MOVE FUNCTION UPPER-CASE(IN-CODE) TO SRCH-CODE.

           SEARCH ALL PROD-ENTRY
              AT END
                 DISPLAY "NOT FOUND."
              WHEN PROD-CODE(P-IX) = SRCH-CODE
                 MOVE PROD-PRICE(P-IX) TO DS-PRICE
                 DISPLAY "FOUND: " PROD-NAME(P-IX) "  PRICE: " DS-PRICE
           END-SEARCH.

           STOP RUN.

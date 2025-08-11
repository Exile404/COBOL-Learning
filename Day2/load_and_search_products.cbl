       IDENTIFICATION DIVISION.
       PROGRAM-ID. LOAD_AND_SEARCH_PRODUCTS.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PRODUCTS-FILE ASSIGN TO "products.txt"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-FS.

       DATA DIVISION.
       FILE SECTION.
       FD  PRODUCTS-FILE.
       01  PRODUCT-REC                PIC X(200).

       WORKING-STORAGE SECTION.
       01  WS-FS                      PIC XX VALUE "00".
           88 FS-OK                   VALUE "00".
           88 FS-EOF                  VALUE "10".

       01  MAX-ROWS                   PIC 9(3) VALUE 100.
       01  N-ITEMS                    PIC 9(3) VALUE 0.

       01  PROD-TABLE.
           05 PROD-ENTRY OCCURS 100 TIMES
              ASCENDING KEY IS PROD-CODE
              INDEXED BY P-IX.
              10 PROD-CODE            PIC X(3).
              10 PROD-NAME            PIC X(30).
              10 PROD-PRICE           PIC 9(5)V99.

       01  CODE-TEXT                  PIC X(20).
       01  NAME-TEXT                  PIC X(50).
       01  PRICE-TEXT                 PIC X(20).

       01  TMP-CODE                   PIC X(3).
       01  TMP-NAME                   PIC X(30).
       01  TMP-PRICE                  PIC 9(5)V99.

       01  I                          PIC 9(3).
       01  J                          PIC 9(3).

       01  SEARCH-IN                  PIC X(20).
       01  SRCH-CODE                  PIC X(3).
       01  DS-PRICE                   PIC ZZ,ZZ9.99.

       PROCEDURE DIVISION.
           OPEN INPUT PRODUCTS-FILE
           IF NOT FS-OK
              DISPLAY "OPEN FAILED. STATUS=" WS-FS
              STOP RUN
           END-IF

           *> LOAD CSV LINES INTO TABLE
           PERFORM UNTIL FS-EOF
              READ PRODUCTS-FILE
                 AT END
                    SET FS-EOF TO TRUE
                 NOT AT END
                    IF N-ITEMS < MAX-ROWS
                       UNSTRING PRODUCT-REC
                          DELIMITED BY ","
                          INTO CODE-TEXT
                               NAME-TEXT
                               PRICE-TEXT
                       END-UNSTRING
                       ADD 1 TO N-ITEMS
                       MOVE FUNCTION UPPER-CASE(FUNCTION TRIM(CODE-TEXT))
                            TO PROD-CODE(N-ITEMS)
                       MOVE FUNCTION TRIM(NAME-TEXT)
                            TO PROD-NAME(N-ITEMS)
                       COMPUTE PROD-PRICE(N-ITEMS)
                            = FUNCTION NUMVAL(PRICE-TEXT)
                    END-IF
              END-READ
           END-PERFORM

           CLOSE PRODUCTS-FILE

           *> BUBBLE SORT FIRST N-ITEMS BY PROD-CODE
           IF N-ITEMS > 1
              MOVE 1 TO I
              PERFORM UNTIL I >= N-ITEMS
                 MOVE 1 TO J
                 PERFORM UNTIL J > N-ITEMS - I
                    IF PROD-CODE(J) > PROD-CODE(J + 1)
                       MOVE PROD-CODE(J)       TO TMP-CODE
                       MOVE PROD-NAME(J)       TO TMP-NAME
                       MOVE PROD-PRICE(J)      TO TMP-PRICE

                       MOVE PROD-CODE(J + 1)   TO PROD-CODE(J)
                       MOVE PROD-NAME(J + 1)   TO PROD-NAME(J)
                       MOVE PROD-PRICE(J + 1)  TO PROD-PRICE(J)

                       MOVE TMP-CODE           TO PROD-CODE(J + 1)
                       MOVE TMP-NAME           TO PROD-NAME(J + 1)
                       MOVE TMP-PRICE          TO PROD-PRICE(J + 1)
                    END-IF
                    ADD 1 TO J
                 END-PERFORM
                 ADD 1 TO I
              END-PERFORM
           END-IF

           DISPLAY "LOADED ITEMS: " N-ITEMS

           *> SINGLE LOOKUP (PRESS ENTER TO EXIT)
           DISPLAY "ENTER CODE TO SEARCH (E.G., B02) OR JUST ENTER TO EXIT: "
           ACCEPT SEARCH-IN
           IF SEARCH-IN NOT = SPACES
              MOVE FUNCTION UPPER-CASE(FUNCTION TRIM(SEARCH-IN)) TO SRCH-CODE
              SEARCH ALL PROD-ENTRY
                 WHEN PROD-CODE(P-IX) = SRCH-CODE
                    MOVE PROD-PRICE(P-IX) TO DS-PRICE
                    DISPLAY "FOUND: CODE=" PROD-CODE(P-IX)
                            " NAME=" PROD-NAME(P-IX)
                            " PRICE=" DS-PRICE
              END-SEARCH
           END-IF

           STOP RUN.

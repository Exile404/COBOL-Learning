       IDENTIFICATION DIVISION.
       PROGRAM-ID. UPDATE_PRODUCTS_IDX.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT IDX-FILE ASSIGN TO "products.dat"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS IDX-CODE
               FILE STATUS IS WS-FS-IDX.

       DATA DIVISION.
       FILE SECTION.
       FD  IDX-FILE.
       01  IDX-REC.
           05 IDX-CODE           PIC X(3).
           05 IDX-NAME           PIC X(30).
           05 IDX-PRICE          PIC 9(5)V99.

       WORKING-STORAGE SECTION.
       01  WS-FS-IDX             PIC XX VALUE "00".
           88 FSIDX-OK           VALUE "00".
       01  IN-CODE               PIC X(20).
       01  SRCH-CODE             PIC X(3).
       01  IN-NAME               PIC X(50).
       01  IN-PRICE              PIC X(20).
       01  NEW-PRICE             PIC 9(5)V99.
       01  DS-PRICE              PIC ZZ,ZZ9.99.

       PROCEDURE DIVISION.
           OPEN I-O IDX-FILE
           IF NOT FSIDX-OK
              DISPLAY "OPEN FAILED STATUS=" WS-FS-IDX
              STOP RUN
           END-IF

           PERFORM WITH TEST AFTER UNTIL IN-CODE = SPACES
              DISPLAY "ENTER CODE TO UPDATE (E.G., B02) OR JUST ENTER TO EXIT: "
              ACCEPT IN-CODE
              IF IN-CODE = SPACES
                 EXIT PERFORM
              END-IF

              MOVE FUNCTION UPPER-CASE(FUNCTION TRIM(IN-CODE)) TO SRCH-CODE
              MOVE SRCH-CODE TO IDX-CODE

              READ IDX-FILE RECORD KEY IS IDX-CODE
                 INVALID KEY
                    DISPLAY "NOT FOUND: " SRCH-CODE
                 NOT INVALID KEY
                    MOVE IDX-PRICE TO DS-PRICE
                    DISPLAY "CURRENT  NAME: " IDX-NAME
                    DISPLAY "CURRENT PRICE: " DS-PRICE

                    DISPLAY "NEW NAME (BLANK=KEEP): "
                    ACCEPT IN-NAME
                    IF FUNCTION TRIM(IN-NAME) NOT = SPACES
                       MOVE FUNCTION TRIM(IN-NAME) TO IDX-NAME
                    END-IF

                    DISPLAY "NEW PRICE (E.G., 12.99; BLANK=KEEP): "
                    ACCEPT IN-PRICE
                    IF FUNCTION TRIM(IN-PRICE) NOT = SPACES
                       COMPUTE NEW-PRICE = FUNCTION NUMVAL(IN-PRICE)
                       MOVE NEW-PRICE TO IDX-PRICE
                    END-IF

                    REWRITE IDX-REC
                       INVALID KEY
                          DISPLAY "REWRITE FAILED STATUS=" WS-FS-IDX
                    END-REWRITE

                    MOVE IDX-PRICE TO DS-PRICE
                    DISPLAY "UPDATED.  NAME: " IDX-NAME "  PRICE: " DS-PRICE
              END-READ
           END-PERFORM

           CLOSE IDX-FILE
           STOP RUN.

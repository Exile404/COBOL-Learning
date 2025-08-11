       IDENTIFICATION DIVISION.
       PROGRAM-ID. DELETE_PRODUCTS_IDX.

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
       01  CONFIRM               PIC X VALUE SPACE.
       01  DS-PRICE              PIC ZZ,ZZ9.99.

       PROCEDURE DIVISION.
           OPEN I-O IDX-FILE
           IF NOT FSIDX-OK
              DISPLAY "OPEN FAILED STATUS=" WS-FS-IDX
              STOP RUN
           END-IF

           PERFORM WITH TEST AFTER UNTIL IN-CODE = SPACES
              DISPLAY "ENTER CODE TO DELETE (E.G., B02) OR JUST ENTER TO EXIT: "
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
                    DISPLAY "FOUND: CODE=" IDX-CODE
                            " NAME=" IDX-NAME
                            " PRICE=" DS-PRICE
                    DISPLAY "CONFIRM DELETE? (Y/N): "
                    ACCEPT CONFIRM
                    IF FUNCTION UPPER-CASE(CONFIRM) = "Y"
                       DELETE IDX-FILE
                          INVALID KEY
                             DISPLAY "DELETE FAILED STATUS=" WS-FS-IDX
                       END-DELETE
                       DISPLAY "DELETED: " SRCH-CODE
                    ELSE
                       DISPLAY "CANCELLED."
                    END-IF
              END-READ
           END-PERFORM

           CLOSE IDX-FILE
           STOP RUN.

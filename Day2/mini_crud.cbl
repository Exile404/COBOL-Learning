       IDENTIFICATION DIVISION.
       PROGRAM-ID. PRODUCTS_CRUD_MENU.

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
       01  CHOICE                PIC X VALUE SPACE.
       01  IN-CODE               PIC X(20).
       01  SRCH-CODE             PIC X(3).
       01  IN-NAME               PIC X(50).
       01  IN-PRICE              PIC X(20).
       01  NEW-PRICE             PIC 9(5)V99.
       01  WS-POS                PIC S9(4) VALUE 0.
       01  DS-PRICE              PIC ZZ,ZZ9.99.

       PROCEDURE DIVISION.
           *> OPEN I-O; CREATE IF MISSING
           OPEN I-O IDX-FILE
           IF NOT FSIDX-OK
              OPEN OUTPUT IDX-FILE
              IF NOT FSIDX-OK
                 DISPLAY "OPEN (CREATE) FAILED. STATUS=" WS-FS-IDX
                 STOP RUN
              END-IF
              CLOSE IDX-FILE
              OPEN I-O IDX-FILE
              IF NOT FSIDX-OK
                 DISPLAY "RE-OPEN I-O FAILED. STATUS=" WS-FS-IDX
                 STOP RUN
              END-IF
           END-IF

           PERFORM UNTIL CHOICE = "E"
              DISPLAY " "
              DISPLAY "=== PRODUCTS MENU ==="
              DISPLAY "C) CREATE   R) READ   U) UPDATE   D) DELETE   L) LIST   E) EXIT"
              DISPLAY "CHOICE: "
              ACCEPT CHOICE
              MOVE FUNCTION UPPER-CASE(CHOICE) TO CHOICE

              EVALUATE CHOICE
                 WHEN "C"
                    PERFORM DO-CREATE
                 WHEN "R"
                    PERFORM DO-READ
                 WHEN "U"
                    PERFORM DO-UPDATE
                 WHEN "D"
                    PERFORM DO-DELETE
                 WHEN "L"
                    PERFORM DO-LIST
                 WHEN "E"
                    CONTINUE
                 WHEN OTHER
                    DISPLAY "INVALID CHOICE."
              END-EVALUATE
           END-PERFORM

           CLOSE IDX-FILE
           STOP RUN.

       DO-CREATE.
           DISPLAY "ENTER NEW CODE (E.G., B02): "
           ACCEPT IN-CODE
           MOVE FUNCTION UPPER-CASE(FUNCTION TRIM(IN-CODE)) TO SRCH-CODE
           IF SRCH-CODE = SPACES
              DISPLAY "CODE REQUIRED."
              EXIT PARAGRAPH
           END-IF
           MOVE SRCH-CODE TO IDX-CODE

           DISPLAY "ENTER NAME: "
           ACCEPT IN-NAME
           MOVE FUNCTION TRIM(IN-NAME) TO IDX-NAME

           PERFORM UNTIL WS-POS = 0
              DISPLAY "ENTER PRICE (E.G., 12.99): "
              ACCEPT IN-PRICE
              COMPUTE WS-POS = FUNCTION TEST-NUMVAL(IN-PRICE)
              IF WS-POS NOT = 0
                 DISPLAY "INVALID NUMBER. TRY AGAIN."
              END-IF
           END-PERFORM
           COMPUTE NEW-PRICE = FUNCTION NUMVAL(IN-PRICE)
           MOVE NEW-PRICE TO IDX-PRICE

           WRITE IDX-REC
              INVALID KEY
                 IF WS-FS-IDX = "02"
                    DISPLAY "DUPLICATE KEY: " IDX-CODE
                 ELSE
                    DISPLAY "WRITE FAILED. STATUS=" WS-FS-IDX
                 END-IF
           END-WRITE.

       DO-READ.
           DISPLAY "ENTER CODE TO READ: "
           ACCEPT IN-CODE
           MOVE FUNCTION UPPER-CASE(FUNCTION TRIM(IN-CODE)) TO SRCH-CODE
           IF SRCH-CODE = SPACES
              DISPLAY "CODE REQUIRED."
              EXIT PARAGRAPH
           END-IF
           MOVE SRCH-CODE TO IDX-CODE

           READ IDX-FILE RECORD KEY IS IDX-CODE
              INVALID KEY
                 DISPLAY "NOT FOUND: " SRCH-CODE
              NOT INVALID KEY
                 MOVE IDX-PRICE TO DS-PRICE
                 DISPLAY "CODE=" IDX-CODE "  NAME=" IDX-NAME "  PRICE=" DS-PRICE
           END-READ.

       DO-UPDATE.
           DISPLAY "ENTER CODE TO UPDATE: "
           ACCEPT IN-CODE
           MOVE FUNCTION UPPER-CASE(FUNCTION TRIM(IN-CODE)) TO SRCH-CODE
           IF SRCH-CODE = SPACES
              DISPLAY "CODE REQUIRED."
              EXIT PARAGRAPH
           END-IF
           MOVE SRCH-CODE TO IDX-CODE

           READ IDX-FILE RECORD KEY IS IDX-CODE
              INVALID KEY
                 DISPLAY "NOT FOUND: " SRCH-CODE
              NOT INVALID KEY
                 MOVE IDX-PRICE TO DS-PRICE
                 DISPLAY "CURRENT NAME : " IDX-NAME
                 DISPLAY "CURRENT PRICE: " DS-PRICE

                 DISPLAY "NEW NAME (BLANK=KEEP): "
                 ACCEPT IN-NAME
                 IF FUNCTION TRIM(IN-NAME) NOT = SPACES
                    MOVE FUNCTION TRIM(IN-NAME) TO IDX-NAME
                 END-IF

                 DISPLAY "NEW PRICE (BLANK=KEEP): "
                 ACCEPT IN-PRICE
                 IF FUNCTION TRIM(IN-PRICE) NOT = SPACES
                    COMPUTE WS-POS = FUNCTION TEST-NUMVAL(IN-PRICE)
                    IF WS-POS = 0
                       COMPUTE NEW-PRICE = FUNCTION NUMVAL(IN-PRICE)
                       MOVE NEW-PRICE TO IDX-PRICE
                    ELSE
                       DISPLAY "INVALID PRICE. KEEPING OLD."
                    END-IF
                 END-IF

                 REWRITE IDX-REC
                    INVALID KEY
                       DISPLAY "REWRITE FAILED. STATUS=" WS-FS-IDX
                 END-REWRITE
                 MOVE IDX-PRICE TO DS-PRICE
                 DISPLAY "UPDATED: NAME=" IDX-NAME " PRICE=" DS-PRICE
           END-READ.

       DO-DELETE.
           DISPLAY "ENTER CODE TO DELETE: "
           ACCEPT IN-CODE
           MOVE FUNCTION UPPER-CASE(FUNCTION TRIM(IN-CODE)) TO SRCH-CODE
           IF SRCH-CODE = SPACES
              DISPLAY "CODE REQUIRED."
              EXIT PARAGRAPH
           END-IF
           MOVE SRCH-CODE TO IDX-CODE

           READ IDX-FILE RECORD KEY IS IDX-CODE
              INVALID KEY
                 DISPLAY "NOT FOUND: " SRCH-CODE
              NOT INVALID KEY
                 MOVE IDX-PRICE TO DS-PRICE
                 DISPLAY "FOUND: CODE=" IDX-CODE " NAME=" IDX-NAME " PRICE=" DS-PRICE
                 DISPLAY "CONFIRM DELETE? (Y/N): "
                 ACCEPT CHOICE
                 MOVE FUNCTION UPPER-CASE(CHOICE) TO CHOICE
                 IF CHOICE = "Y"
                    DELETE IDX-FILE
                       INVALID KEY
                          DISPLAY "DELETE FAILED. STATUS=" WS-FS-IDX
                    END-DELETE
                    DISPLAY "DELETED: " SRCH-CODE
                 ELSE
                    DISPLAY "CANCELLED."
                 END-IF
           END-READ.

       DO-LIST.
           MOVE SPACES TO IDX-CODE
           START IDX-FILE KEY IS GREATER THAN OR EQUAL TO IDX-CODE
              INVALID KEY
                 DISPLAY "NO RECORDS."
           END-START
           MOVE "00" TO WS-FS-IDX
           PERFORM UNTIL WS-FS-IDX = "10"
              READ IDX-FILE NEXT RECORD
                 AT END
                    MOVE "10" TO WS-FS-IDX
                 NOT AT END
                    MOVE IDX-PRICE TO DS-PRICE
                    DISPLAY "CODE=" IDX-CODE "  NAME=" IDX-NAME "  PRICE=" DS-PRICE
              END-READ
           END-PERFORM.

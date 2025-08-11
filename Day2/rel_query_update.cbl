       IDENTIFICATION DIVISION.
       PROGRAM-ID. REL_QUERY_UPDATE.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT REL-FILE ASSIGN TO "products.rel"
               ORGANIZATION IS RELATIVE
               ACCESS MODE IS DYNAMIC
               RELATIVE KEY IS WS-RRN
               FILE STATUS IS WS-FS-REL.

       DATA DIVISION.
       FILE SECTION.
       FD  REL-FILE.
       01  REL-REC.
           05 REL-CODE            PIC X(3).
           05 REL-NAME            PIC X(30).
           05 REL-PRICE           PIC 9(5)V99.

       WORKING-STORAGE SECTION.
       01  WS-FS-REL              PIC XX VALUE "00".
           88 FSREL-OK            VALUE "00".
       01  WS-RRN                 PIC 9(5) VALUE 0.
       01  IN-RRN                 PIC X(10).
       01  IN-NAME                PIC X(50).
       01  IN-PRICE               PIC X(20).
       01  NEW-PRICE              PIC 9(5)V99.
       01  WS-POS                 PIC S9(4) VALUE 0.
       01  CHOICE                 PIC X VALUE SPACE.
       01  DS-PRICE               PIC ZZ,ZZ9.99.

       PROCEDURE DIVISION.
           OPEN I-O REL-FILE
           IF NOT FSREL-OK
              DISPLAY "OPEN FAILED: " WS-FS-REL
              STOP RUN
           END-IF

           PERFORM WITH TEST AFTER UNTIL IN-RRN = SPACES
              DISPLAY "ENTER RECORD NUMBER (1..N) OR JUST ENTER TO EXIT: "
              ACCEPT IN-RRN
              IF IN-RRN = SPACES
                 EXIT PERFORM
              END-IF

              COMPUTE WS-RRN = FUNCTION NUMVAL(IN-RRN)

              READ REL-FILE
                 INVALID KEY
                    DISPLAY "NO RECORD AT RRN=" WS-RRN
                 NOT INVALID KEY
                    MOVE REL-PRICE TO DS-PRICE
                    DISPLAY "RRN=" WS-RRN
                    DISPLAY "  CODE : " REL-CODE
                    DISPLAY "  NAME : " REL-NAME
                    DISPLAY "  PRICE: " DS-PRICE
                    DISPLAY "ACTION? (R=READ ONLY, U=UPDATE, D=DELETE): "
                    ACCEPT CHOICE
                    MOVE FUNCTION UPPER-CASE(CHOICE) TO CHOICE

                    IF CHOICE = "U"
                       DISPLAY "NEW NAME (BLANK=KEEP): "
                       ACCEPT IN-NAME
                       IF FUNCTION TRIM(IN-NAME) NOT = SPACES
                          MOVE FUNCTION TRIM(IN-NAME) TO REL-NAME
                       END-IF

                       DISPLAY "NEW PRICE (BLANK=KEEP): "
                       ACCEPT IN-PRICE
                       IF FUNCTION TRIM(IN-PRICE) NOT = SPACES
                          COMPUTE WS-POS = FUNCTION TEST-NUMVAL(IN-PRICE)
                          IF WS-POS = 0
                             COMPUTE NEW-PRICE = FUNCTION NUMVAL(IN-PRICE)
                             MOVE NEW-PRICE TO REL-PRICE
                          ELSE
                             DISPLAY "INVALID PRICE. KEEPING OLD."
                          END-IF
                       END-IF

                       REWRITE REL-REC
                          INVALID KEY
                             DISPLAY "REWRITE FAILED: " WS-FS-REL
                       END-REWRITE
                       MOVE REL-PRICE TO DS-PRICE
                       DISPLAY "UPDATED: NAME=" REL-NAME " PRICE=" DS-PRICE
                    END-IF

                    IF CHOICE = "D"
                       DISPLAY "CONFIRM DELETE? (Y/N): "
                       ACCEPT CHOICE
                       IF FUNCTION UPPER-CASE(CHOICE) = "Y"
                          DELETE REL-FILE
                             INVALID KEY
                                DISPLAY "DELETE FAILED: " WS-FS-REL
                          END-DELETE
                          DISPLAY "DELETED RRN=" WS-RRN
                       ELSE
                          DISPLAY "CANCELLED."
                       END-IF
                    END-IF
              END-READ
           END-PERFORM

           CLOSE REL-FILE
           STOP RUN.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. REL_LIST_ALL.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT REL-FILE ASSIGN TO "products.rel"
               ORGANIZATION IS RELATIVE
               ACCESS MODE IS DYNAMIC
               RELATIVE KEY IS WS-RRN
               FILE STATUS IS WS-FS.

       DATA DIVISION.
       FILE SECTION.
       FD  REL-FILE.
       01  REL-REC.
           05 REL-CODE            PIC X(3).
           05 REL-NAME            PIC X(30).
           05 REL-PRICE          PIC 9(5)V99.

       WORKING-STORAGE SECTION.
       01  WS-FS                 PIC XX VALUE "00".
           88 FS-OK              VALUE "00".
           88 FS-EOF             VALUE "10".
       01  WS-RRN                PIC 9(9) VALUE 1.
       01  DS-PRICE              PIC ZZ,ZZ9.99.

       PROCEDURE DIVISION.
           OPEN INPUT REL-FILE
           IF NOT FS-OK
              DISPLAY "OPEN FAILED " WS-FS
              STOP RUN
           END-IF

           *> position before first record (RRN=1)
           START REL-FILE KEY IS GREATER THAN OR EQUAL TO WS-RRN
              INVALID KEY
                 DISPLAY "NO RECORDS."
                 CLOSE REL-FILE
                 STOP RUN
           END-START

           MOVE "00" TO WS-FS
           PERFORM UNTIL FS-EOF
              READ REL-FILE NEXT RECORD
                 AT END
                    SET FS-EOF TO TRUE
                 NOT AT END
                    MOVE REL-PRICE TO DS-PRICE
                    DISPLAY "CODE=" REL-CODE
                            "  NAME=" REL-NAME
                            "  PRICE=" DS-PRICE
              END-READ
           END-PERFORM

           CLOSE REL-FILE
           STOP RUN.

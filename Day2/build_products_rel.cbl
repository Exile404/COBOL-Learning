       IDENTIFICATION DIVISION.
       PROGRAM-ID. BUILD_PRODUCTS_REL.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT IN-FILE ASSIGN TO "products.txt"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-FS-IN.
           SELECT REL-FILE ASSIGN TO "products.rel"
               ORGANIZATION IS RELATIVE
               ACCESS MODE IS DYNAMIC
               RELATIVE KEY IS WS-RRN
               FILE STATUS IS WS-FS-REL.

       DATA DIVISION.
       FILE SECTION.
       FD  IN-FILE.
       01  IN-REC                 PIC X(200).

       FD  REL-FILE.
       01  REL-REC.
           05 REL-CODE            PIC X(3).
           05 REL-NAME            PIC X(30).
           05 REL-PRICE           PIC 9(5)V99.

       WORKING-STORAGE SECTION.
       01  WS-FS-IN               PIC XX VALUE "00".
           88 FSIN-OK             VALUE "00".
           88 FSIN-EOF            VALUE "10".
       01  WS-FS-REL              PIC XX VALUE "00".
           88 FSREL-OK            VALUE "00".
       01  WS-RRN                 PIC 9(5) VALUE 0.
       01  CODE-TEXT              PIC X(20).
       01  NAME-TEXT              PIC X(50).
       01  PRICE-TEXT             PIC X(20).

       PROCEDURE DIVISION.
           OPEN INPUT IN-FILE
           IF NOT FSIN-OK
              DISPLAY "OPEN INPUT FAILED: " WS-FS-IN
              STOP RUN
           END-IF

           OPEN OUTPUT REL-FILE
           IF NOT FSREL-OK
              DISPLAY "OPEN REL OUTPUT FAILED: " WS-FS-REL
              STOP RUN
           END-IF

           PERFORM UNTIL FSIN-EOF
              READ IN-FILE
                 AT END
                    SET FSIN-EOF TO TRUE
                 NOT AT END
                    UNSTRING IN-REC
                       DELIMITED BY ","
                       INTO CODE-TEXT
                            NAME-TEXT
                            PRICE-TEXT
                    END-UNSTRING
                    ADD 1 TO WS-RRN
                    MOVE FUNCTION UPPER-CASE(FUNCTION TRIM(CODE-TEXT)) TO REL-CODE
                    MOVE FUNCTION TRIM(NAME-TEXT)                       TO REL-NAME
                    COMPUTE REL-PRICE = FUNCTION NUMVAL(PRICE-TEXT)
                    WRITE REL-REC
                       INVALID KEY
                          DISPLAY "WRITE FAILED AT RRN=" WS-RRN " STATUS=" WS-FS-REL
                    END-WRITE
              END-READ
           END-PERFORM

           CLOSE IN-FILE
           CLOSE REL-FILE
           DISPLAY "DONE: WROTE " WS-RRN " RECORDS TO products.rel"
           STOP RUN.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. BUILD_PRODUCTS_IDX.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT IN-FILE ASSIGN TO "products.txt"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-FS-IN.
           SELECT IDX-FILE ASSIGN TO "products.dat"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS IDX-CODE
               FILE STATUS IS WS-FS-IDX.

       DATA DIVISION.
       FILE SECTION.
       FD  IN-FILE.
       01  IN-REC                PIC X(200).

       FD  IDX-FILE.
       01  IDX-REC.
           05 IDX-CODE           PIC X(3).
           05 IDX-NAME           PIC X(30).
           05 IDX-PRICE          PIC 9(5)V99.

       WORKING-STORAGE SECTION.
       01  WS-FS-IN              PIC XX VALUE "00".
           88 FSIN-OK            VALUE "00".
           88 FSIN-EOF           VALUE "10".
       01  WS-FS-IDX             PIC XX VALUE "00".
           88 FSIDX-OK           VALUE "00".
           88 FSIDX-DUP          VALUE "02".
       01  CODE-TEXT             PIC X(20).
       01  NAME-TEXT             PIC X(50).
       01  PRICE-TEXT            PIC X(20).
       01  LN                    PIC 9(4) VALUE 0.

       PROCEDURE DIVISION.
           OPEN INPUT IN-FILE
           IF NOT FSIN-OK
              DISPLAY "OPEN INPUT FAILED STATUS=" WS-FS-IN
              STOP RUN
           END-IF

           OPEN OUTPUT IDX-FILE
           IF NOT FSIDX-OK
              DISPLAY "OPEN INDEXED FAILED STATUS=" WS-FS-IDX
              STOP RUN
           END-IF

           PERFORM UNTIL FSIN-EOF
              READ IN-FILE
                 AT END
                    SET FSIN-EOF TO TRUE
                 NOT AT END
                    ADD 1 TO LN
                    UNSTRING IN-REC
                        DELIMITED BY ","
                        INTO CODE-TEXT
                             NAME-TEXT
                             PRICE-TEXT
                    END-UNSTRING
                    MOVE FUNCTION UPPER-CASE(FUNCTION TRIM(CODE-TEXT)) TO IDX-CODE
                    MOVE FUNCTION TRIM(NAME-TEXT)                       TO IDX-NAME
                    COMPUTE IDX-PRICE = FUNCTION NUMVAL(PRICE-TEXT)
                    WRITE IDX-REC
                       INVALID KEY
                          IF WS-FS-IDX = "02"
                             DISPLAY "DUPLICATE KEY AT LINE " LN ": " IDX-CODE
                          ELSE
                             DISPLAY "WRITE FAILED STATUS=" WS-FS-IDX
                          END-IF
                    END-WRITE
              END-READ
           END-PERFORM

           CLOSE IN-FILE
           CLOSE IDX-FILE
           DISPLAY "DONE. CREATED products.dat (and index sidecar)."
           STOP RUN.

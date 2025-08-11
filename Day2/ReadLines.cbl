       IDENTIFICATION DIVISION.
       PROGRAM-ID. READLINES.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PRODUCTS-FILE ASSIGN TO "products.csv"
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
       01  WS-LINE                    PIC X(200).
       01  LN                         PIC 9(4) VALUE 0.

       PROCEDURE DIVISION.
           OPEN INPUT PRODUCTS-FILE
           IF NOT FS-OK
              DISPLAY "OPEN FAILED. STATUS=" WS-FS
              STOP RUN
           END-IF

           PERFORM UNTIL FS-EOF
              READ PRODUCTS-FILE
                 AT END
                    SET FS-EOF TO TRUE
                 NOT AT END
                    ADD 1 TO LN
                    MOVE PRODUCT-REC TO WS-LINE
                    DISPLAY "LINE " LN ": " WS-LINE
              END-READ
           END-PERFORM

           CLOSE PRODUCTS-FILE
           STOP RUN.

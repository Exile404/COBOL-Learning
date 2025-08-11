       IDENTIFICATION DIVISION.
       PROGRAM-ID. WRITE_PRODUCTS.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT IN-FILE  ASSIGN TO "products.txt"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-FS-IN.
           SELECT OUT-FILE ASSIGN TO "products_out.txt"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-FS-OUT.

       DATA DIVISION.
       FILE SECTION.
       FD  IN-FILE.
       01  IN-REC                      PIC X(200).
       FD  OUT-FILE.
       01  OUT-REC                     PIC X(200).

       WORKING-STORAGE SECTION.
       01  WS-FS-IN                    PIC XX VALUE "00".
           88 FSIN-OK                  VALUE "00".
           88 FSIN-EOF                 VALUE "10".
       01  WS-FS-OUT                   PIC XX VALUE "00".
           88 FSOUT-OK                 VALUE "00".

       01  PROD-CODE                   PIC X(3).
       01  PROD-NAME                   PIC X(30).
       01  PRICE-TEXT                  PIC X(20).
       01  PROD-PRICE                  PIC 9(5)V99.
       01  DS-PRICE                    PIC ZZ,ZZ9.99.

       PROCEDURE DIVISION.
           OPEN INPUT IN-FILE
           OPEN OUTPUT OUT-FILE

           IF NOT FSIN-OK
              DISPLAY "OPEN INPUT FAILED. STATUS=" WS-FS-IN
              STOP RUN
           END-IF
           IF NOT FSOUT-OK
              DISPLAY "OPEN OUTPUT FAILED. STATUS=" WS-FS-OUT
              STOP RUN
           END-IF

           PERFORM UNTIL FSIN-EOF
              READ IN-FILE
                 AT END
                    SET FSIN-EOF TO TRUE
                 NOT AT END
                    UNSTRING IN-REC
                       DELIMITED BY ","
                       INTO PROD-CODE
                            PROD-NAME
                            PRICE-TEXT
                    END-UNSTRING
                    MOVE FUNCTION TRIM(PROD-CODE) TO PROD-CODE
                    MOVE FUNCTION TRIM(PROD-NAME) TO PROD-NAME
                    COMPUTE PROD-PRICE = FUNCTION NUMVAL(PRICE-TEXT)
                    MOVE PROD-PRICE TO DS-PRICE
                    STRING
                       "CODE=" PROD-CODE
                       " NAME=" PROD-NAME
                       " PRICE=" DS-PRICE
                       DELIMITED BY SIZE
                       INTO OUT-REC
                    END-STRING
                    WRITE OUT-REC
              END-READ
           END-PERFORM

           CLOSE IN-FILE
           CLOSE OUT-FILE
           DISPLAY "WROTE: products_out.txt"
           STOP RUN.

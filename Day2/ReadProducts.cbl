       IDENTIFICATION DIVISION.
       PROGRAM-ID. READ_PRODUCTS.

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

       *> FIELDS EXTRACTED FROM CSV
       01  PROD-CODE                  PIC X(3).
       01  PROD-NAME                  PIC X(30).
       01  PRICE-TEXT                 PIC X(20).

       *> NUMERIC + DISPLAY FOR PRICE
       01  PROD-PRICE                 PIC 9(5)V99.
       01  DS-PRICE                   PIC ZZ,ZZ9.99.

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
                    UNSTRING PRODUCT-REC
                       DELIMITED BY ","
                       INTO PROD-CODE
                            PROD-NAME
                            PRICE-TEXT
                    END-UNSTRING
                    MOVE FUNCTION TRIM(PROD-CODE) TO PROD-CODE
                    MOVE FUNCTION TRIM(PROD-NAME) TO PROD-NAME
                    COMPUTE PROD-PRICE = FUNCTION NUMVAL(PRICE-TEXT)
                    MOVE PROD-PRICE TO DS-PRICE
                    DISPLAY "CODE: " PROD-CODE
                            "  NAME: " PROD-NAME
                            "  PRICE: " DS-PRICE
              END-READ
           END-PERFORM

           CLOSE PRODUCTS-FILE
           STOP RUN.

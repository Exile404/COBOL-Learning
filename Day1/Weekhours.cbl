       IDENTIFICATION DIVISION.
       PROGRAM-ID. WEEKHOURS_OK.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 IN-HOURS            PIC X(20).
       01 HOURS-BY-DAY        OCCURS 7 TIMES PIC 9(3)V99.
       01 D                   PIC 9 VALUE 1.
       01 TOTAL-HOURS         PIC 9(4)V99 VALUE 0.
       01 AVG-HOURS           PIC 9(3)V99 VALUE 0.
       01 TMP-HOURS           PIC 9(3)V99 VALUE 0.
       01 WS-POS              PIC S9(4) VALUE 0.
       01 OK-FLAG             PIC X VALUE "N".
          88 INPUT-OK         VALUE "Y".
          88 INPUT-NOT-OK     VALUE "N".
       01 DS-TOTAL            PIC Z,ZZ9.99.
       01 DS-AVG              PIC Z,ZZ9.99.

       PROCEDURE DIVISION.
           PERFORM VARYING D FROM 1 BY 1 UNTIL D > 7
              MOVE "N" TO OK-FLAG
              PERFORM UNTIL INPUT-OK
                 DISPLAY "HOURS FOR DAY " D " (0-24): "
                 ACCEPT IN-HOURS
                 COMPUTE WS-POS = FUNCTION TEST-NUMVAL(IN-HOURS)
                 IF WS-POS = 0
                    COMPUTE TMP-HOURS = FUNCTION NUMVAL(IN-HOURS)
                    IF TMP-HOURS >= 0 AND TMP-HOURS <= 24
                       MOVE TMP-HOURS TO HOURS-BY-DAY(D)
                       SET INPUT-OK TO TRUE
                    ELSE
                       DISPLAY "HOURS MUST BE BETWEEN 0 AND 24. PLEASE RE-ENTER."
                    END-IF
                 ELSE
                    DISPLAY "INVALID NUMBER. PLEASE RE-ENTER."
                 END-IF
              END-PERFORM
           END-PERFORM

           MOVE 0 TO TOTAL-HOURS
           PERFORM VARYING D FROM 1 BY 1 UNTIL D > 7
              COMPUTE TOTAL-HOURS = TOTAL-HOURS + HOURS-BY-DAY(D)
           END-PERFORM

           COMPUTE AVG-HOURS ROUNDED = TOTAL-HOURS / 7
           MOVE TOTAL-HOURS TO DS-TOTAL
           MOVE AVG-HOURS   TO DS-AVG

           DISPLAY "TOTAL HOURS THIS WEEK: " DS-TOTAL
           DISPLAY "AVERAGE PER DAY:      " DS-AVG
           STOP RUN.

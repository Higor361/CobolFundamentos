      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CICLOS2.
       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.
       77 CONTADOR         PIC 9 VALUES 0.
       PROCEDURE DIVISION.
       MAIN-PROCEDURE.
           DISPLAY "BOM DIA.".
           ADD 1 TO CONTADOR.
           IF(CONTADOR<5) THEN
               GO MAIN-PROCEDURE
           END-IF.
           STOP RUN.
       END PROGRAM CICLOS2.
